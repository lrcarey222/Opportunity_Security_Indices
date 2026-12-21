"""Download and geometry helpers shared by grid_infrastructure.py and freight_logistics.py.

* arcgis_layer(): pages an ArcGIS REST FeatureServer layer (resultOffset) into cached JSON pages.
* overpass_state(): one Overpass API query per state, cached as JSON, with mirror fallback.
* counties_of(): vectorised point-in-county on data/interim/us_counties.geojson, with a
  nearest-centroid fallback for points just outside every polygon (offshore, coastline slivers).
* seg_table() / resample(): line segment midpoints + lengths, and ~2 km resampling of polylines.
"""
from __future__ import annotations

import json
import sys
import time
from pathlib import Path

import numpy as np
import requests

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from common import INTERIM, counties, haversine_km, to_ecef_km  # noqa: E402

UA = {"User-Agent": "aiz-landscape-pilot/0.1 (research)"}
OVERPASS = [
    "https://overpass-api.de/api/interpreter",
    "https://overpass.kumi.systems/api/interpreter",
    "https://maps.mail.ru/osm/tools/overpass/api/interpreter",
    "https://overpass.private.coffee/api/interpreter",
]

STATES = ["AL", "AK", "AZ", "AR", "CA", "CO", "CT", "DE", "DC", "FL", "GA", "HI", "ID", "IL", "IN", "IA",
          "KS", "KY", "LA", "ME", "MD", "MA", "MI", "MN", "MS", "MO", "MT", "NE", "NV", "NH", "NJ", "NM",
          "NY", "NC", "ND", "OH", "OK", "OR", "PA", "RI", "SC", "SD", "TN", "TX", "UT", "VT", "VA", "WA",
          "WV", "WI", "WY"]


def log(*a):
    print(*a, flush=True)


def get_json(url, params=None, tries=4, timeout=180):
    last = None
    for i in range(tries):
        try:
            r = requests.get(url, params=params, headers=UA, timeout=timeout)
            r.raise_for_status()
            d = r.json()
            if isinstance(d, dict) and "error" in d:
                raise RuntimeError(str(d["error"])[:300])
            return d
        except Exception as e:  # noqa: BLE001
            last = e
            time.sleep(5 * (i + 1))
    raise RuntimeError(f"failed {url}: {last}")


def arcgis_layer(base: str, out_dir: Path, where="1=1", out_fields="*", page=2000,
                 oid="OBJECTID", extra=None) -> list[dict]:
    """All features (esri JSON, WGS84) of an ArcGIS layer; pages are cached in out_dir."""
    out_dir.mkdir(parents=True, exist_ok=True)
    done = out_dir / "_complete.json"
    if not done.exists():
        n = get_json(f"{base}/query", {"where": where, "returnCountOnly": "true", "f": "json"})["count"]
        log(f"{base}: {n} features")
        off = 0
        while off < n:
            p = out_dir / f"page_{off:07d}.json"
            if not p.exists():
                params = {"where": where, "outFields": out_fields, "outSR": 4326, "f": "json",
                          "resultOffset": off, "resultRecordCount": page, "orderByFields": oid,
                          "geometryPrecision": 6, **(extra or {})}
                d = get_json(f"{base}/query", params)
                p.write_text(json.dumps(d), encoding="utf-8")
                log(f"  page {off} -> {len(d.get('features', []))}")
            off += page
        done.write_text(json.dumps({"count": n, "where": where, "base": base,
                                    "retrieved": time.strftime("%Y-%m-%d")}), encoding="utf-8")
    feats = []
    for p in sorted(out_dir.glob("page_*.json")):
        feats.extend(json.loads(p.read_text(encoding="utf-8")).get("features", []))
    return feats


def overpass_state(st: str, body: str, out_dir: Path, out="out center tags;", timeout=600,
                   first_endpoint: int = 0) -> dict:
    """One Overpass query for a state (ISO3166-2 area). body uses `(area.a)` as the area filter."""
    out_dir.mkdir(parents=True, exist_ok=True)
    p = out_dir / f"{st}.json"
    if p.exists() and p.stat().st_size > 50:
        return json.loads(p.read_text(encoding="utf-8"))
    q = (f'[out:json][timeout:{timeout}];area["ISO3166-2"="US-{st}"]["admin_level"="4"]->.a;'
         f"({body});{out}")
    eps = OVERPASS[first_endpoint:] + OVERPASS[:first_endpoint]
    last = None
    for attempt in range(3):
        for ep in eps:
            try:
                r = requests.post(ep, data={"data": q}, headers=UA, timeout=timeout + 60)
                if r.status_code != 200:
                    raise RuntimeError(f"HTTP {r.status_code}: {r.text[:200]}")
                d = r.json()
                if d.get("remark") and "error" in d["remark"].lower():
                    raise RuntimeError(d["remark"][:200])
                if not d.get("elements"):
                    raise RuntimeError("no elements")
                p.write_text(json.dumps(d), encoding="utf-8")
                log(f"  {st}: {len(d['elements'])} elements via {ep}")
                return d
            except Exception as e:  # noqa: BLE001
                last = e
                log(f"  {st}: {ep} failed: {str(e)[:150]}")
                time.sleep(10)
        time.sleep(30 * (attempt + 1))
    raise RuntimeError(f"Overpass failed for {st}: {last}")


# ---------------------------------------------------------------- county assignment
_CTY = None


def _county_index():
    global _CTY
    if _CTY is None:
        from scipy.spatial import cKDTree
        from shapely.geometry import shape
        from shapely.strtree import STRtree

        gj = json.loads((INTERIM / "us_counties.geojson").read_text(encoding="utf-8"))
        geoms = [shape(f["geometry"]) for f in gj["features"]]
        fips = np.array([f["properties"]["county_fips"] for f in gj["features"]])
        c = counties()
        _CTY = (STRtree(geoms), fips, cKDTree(to_ecef_km(c["lat"], c["lon"])), c["county_fips"].to_numpy())
    return _CTY


def counties_of(lat, lon, max_fallback_km=40.0):
    """Vectorised common.county_of(); points outside every polygon fall back to the nearest county
    polygon when within ~max_fallback_km (piers, coastline slivers, offshore), else None (outside the
    50 states + DC: Canada, Mexico, territories)."""
    import shapely

    tree, fips, kd, cfips = _county_index()
    lat = np.asarray(lat, dtype=float)
    lon = np.asarray(lon, dtype=float)
    out = np.full(len(lat), None, dtype=object)
    if len(lat) == 0:
        return out
    pts = shapely.points(lon, lat)
    pi, gi = tree.query(pts, predicate="intersects")
    order = np.argsort(pi, kind="stable")
    pi, gi = pi[order], gi[order]
    first = np.unique(pi, return_index=True)[1]
    out[pi[first]] = fips[gi[first]]
    miss = np.where(pd_isnull(out))[0]
    if len(miss):
        # nearest county polygon (distance in degrees ~ km / 111; fine for a coastline tolerance)
        qi, gj = tree.query_nearest(pts[miss], max_distance=max_fallback_km / 111.0, all_matches=False)
        out[miss[qi]] = fips[gj]
    return out


def pd_isnull(a):
    return np.array([x is None for x in a], dtype=bool)


# ---------------------------------------------------------------- line geometry helpers
def seg_table(paths):
    """paths: iterable of (feature_index, [[lon, lat], ...]). Returns per-segment arrays:
    feature index, midpoint lat, midpoint lon, length km."""
    fi, la, lo, km = [], [], [], []
    for i, pth in paths:
        a = np.asarray(pth, dtype=float)
        if a.ndim != 2 or len(a) < 2:
            continue
        L = haversine_km(a[:-1, 1], a[:-1, 0], a[1:, 1], a[1:, 0])
        fi.append(np.full(len(L), i))
        la.append((a[:-1, 1] + a[1:, 1]) / 2)
        lo.append((a[:-1, 0] + a[1:, 0]) / 2)
        km.append(L)
    if not fi:
        e = np.array([])
        return e, e, e, e
    return np.concatenate(fi), np.concatenate(la), np.concatenate(lo), np.concatenate(km)


def resample(pth, step_km=2.0):
    """Points about every step_km along a polyline [[lon, lat], ...] (both ends included).
    Returns an array of [lat, lon]."""
    a = np.asarray(pth, dtype=float)
    if a.ndim != 2 or len(a) == 0:
        return np.empty((0, 2))
    if len(a) == 1:
        return a[:, ::-1]
    L = haversine_km(a[:-1, 1], a[:-1, 0], a[1:, 1], a[1:, 0])
    cum = np.concatenate([[0], np.cumsum(L)])
    total = cum[-1]
    n = max(int(np.ceil(total / step_km)), 1)
    s = np.linspace(0, total, n + 1)
    return np.column_stack([np.interp(s, cum, a[:, 1]), np.interp(s, cum, a[:, 0])])
