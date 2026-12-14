"""OpenStreetMap industrial land -> county metrics, industrial-land clusters and brownfield points.

source_id: osm_industrial_land   (Property readiness: framework Phase 1 "Industrially Zoned Land")

There is no national public zoning dataset, so this builds a national *land-use* proxy from OSM:

1. download  - Overpass API requests by state area, grouped into regional multi-state requests
               (REGIONS; the public server was at capacity, so fewer admissions matter), cached as
               data/raw/osm_industrial_land/R-<region>__<states>.json or US-XX.json (resumable).
               Pulls ways and multipolygon relations tagged landuse=industrial, landuse=port,
               industrial=port, landuse=brownfield (``out geom``), plus place=city|town nodes for
               naming. A failed region falls back to single states, then bbox tiles (area filter AND
               bbox), then ``out bb`` (bounding boxes, area ~ bbox x 0.6). Multipolygon relations are
               also fetched for all states in one request (REL-multipolygons.json).
2. polygons  - shapely polygons; area in acres with common.to_xy_km around each polygon's own
               centroid; slivers < 1 acre dropped; mines/oil-gas/quarries/test ranges and solar/wind
               farms tagged landuse=industrial are set aside (see classify / QA_EXTRACTIVE).
3. clusters  - industrial/port polygons whose edges are within ~150 m join one cluster
               (75 m buffer in a metric projection; connected components of the overlap graph,
               per request). Cluster acres = sum of unbuffered member areas.
4. outputs   - county metrics (tag P), point layers 'industrial_cluster' (>= 20 acres) and
               'brownfield', and the source manifest.

Usage:  python scripts/fetch/osm_industrial_land.py [--download-only] [--build-only] [--states WA,OR]
"""
from __future__ import annotations

import argparse
import json
import math
import re
import sys
import time
from pathlib import Path

import numpy as np
import pandas as pd
import requests

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from common import (INTERIM, SQM_PER_ACRE, counties, raw_dir, to_ecef_km, to_xy_km,  # noqa: E402
                    write_county_metrics, write_points, write_source)

SOURCE_ID = "osm_industrial_land"
UA = "aiz-landscape-pilot/0.1 (research)"
ENDPOINTS = [
    "https://overpass-api.de/api/interpreter",
    "https://overpass.kumi.systems/api/interpreter",
    "https://maps.mail.ru/osm/tools/overpass/api/interpreter",
]
STATES = ["AL", "AK", "AZ", "AR", "CA", "CO", "CT", "DE", "DC", "FL", "GA", "HI", "ID", "IL", "IN", "IA",
          "KS", "KY", "LA", "ME", "MD", "MA", "MI", "MN", "MS", "MO", "MT", "NE", "NV", "NH", "NJ", "NM",
          "NY", "NC", "ND", "OH", "OK", "OR", "PA", "RI", "SC", "SD", "TN", "TX", "UT", "VT", "VA", "WA",
          "WV", "WI", "WY"]
MIN_ACRES = 1.0          # drop slivers
JOIN_M = 150.0           # polygons whose edges are within this distance join a cluster
POINT_MIN_ACRES = 20.0   # cluster point layer threshold
BB_AREA_FACTOR = 0.6     # bbox fallback: area ~ bbox area x 0.6
VINTAGE = "OSM snapshot " + time.strftime("%Y-%m-%d")

SELECTORS = [
    '["landuse"="industrial"]',
    '["landuse"="port"]',
    '["industrial"="port"]',
    '["landuse"="brownfield"]',
]


# ----------------------------------------------------------------------------------------------
# download
# ----------------------------------------------------------------------------------------------
REGIONS = {  # multi-state requests: far fewer queue admissions on the busy public server
    "PAC": ["WA", "OR", "AK", "HI"], "MTN": ["MT", "WY", "CO", "NM", "AZ", "UT", "NV", "ID"],
    "MWW": ["MN", "IA", "MO", "KS", "NE", "SD", "ND", "OK"], "MWE": ["OH", "MI", "IN", "IL", "WI"],
    "SCN": ["AL", "MS", "TN", "KY", "LA", "AR"], "SE": ["VA", "WV", "NC", "SC", "GA", "FL"],
    "NE1": ["CT", "MA", "VT", "NH", "ME", "NY", "RI"], "NE2": ["NJ", "PA", "DE", "DC", "MD"],
    "TX": ["TX"], "CA": ["CA"],
}


def _area_stmt(states: list[str]) -> str:
    if len(states) == 1:
        return f'area["ISO3166-2"="US-{states[0]}"][admin_level=4]->.a;\n'
    return f'area["ISO3166-2"~"^US-({"|".join(states)})$"][admin_level=4]->.a;\n'


def build_query(st, out: str = "geom", bbox: tuple | None = None, with_places: bool = True,
                timeout: int = 300, maxsize: int = 536870912) -> str:
    states = [st] if isinstance(st, str) else list(st)
    bb = f"({bbox[0]:.5f},{bbox[1]:.5f},{bbox[2]:.5f},{bbox[3]:.5f})" if bbox else ""
    parts = []
    for s in SELECTORS:
        parts.append(f'  way{s}(area.a){bb};')
        parts.append(f'  relation{s}["type"="multipolygon"](area.a){bb};')
    q = (f'[out:json][timeout:{timeout}][maxsize:{maxsize}];\n' + _area_stmt(states) + '(\n'
         + "\n".join(parts) + f'\n);\nout {"tags bb" if out == "bb" else "geom"} qt;\n')
    # NB 'out geom' (body verbosity) is needed for relations: 'out tags geom' drops relation members,
    # so the first national pull got way geometry only; relations were re-fetched (REL_FILE below).
    if with_places:
        q += 'node["place"~"^(city|town)$"](area.a);\nout qt;\n'
    return q


def cache_files() -> dict[str, list[str]]:
    """Cached responses -> the states each one covers (from the file name)."""
    out = {}
    for f in sorted(raw_dir(SOURCE_ID).glob("*.json")):
        if f.name.startswith("US-"):
            out[f.name] = [f.stem[3:]]
        elif f.name.startswith("R-"):
            out[f.name] = f.stem.split("__")[1].split("-")
    return out


def covered_states() -> set[str]:
    return {s for v in cache_files().values() for s in v}


REL_FILE = "REL-multipolygons.json"  # supplementary: all multipolygon relations, with member geometry


def rel_query(states: list[str]) -> str:
    return ('[out:json][timeout:300][maxsize:536870912];\n' + _area_stmt(states) + '(\n'
            '  relation["landuse"~"^(industrial|port|brownfield)$"]["type"="multipolygon"](area.a);\n'
            '  relation["industrial"="port"]["type"="multipolygon"](area.a);\n);\nout geom qt;\n')


def download_relations(log) -> None:
    """Multipolygon relations for all states with member geometry (one request; per region on failure)."""
    fp = raw_dir(SOURCE_ID) / REL_FILE
    if fp.exists():
        return
    log("relations: all states, one request")
    js = None
    try:
        js = post(rel_query(STATES), log, tries=4)
    except RuntimeError as e:
        log(f"  relations: runtime error -> per region ({e})")
    if js is None:
        els = []
        for reg, members in REGIONS.items():
            try:
                rj = post(rel_query(members), log, tries=4)
            except RuntimeError as e:
                log(f"  relations {reg}: runtime error {e}")
                rj = None
            if rj is None:
                log(f"  relations {reg}: FAILED")
                return
            els += rj.get("elements", [])
            time.sleep(3)
        js = {"elements": els}
    js["_meta"] = {"states": STATES, "mode": "geom", "tiles": 1, "relations_only": True}
    fp.write_text(json.dumps(js), encoding="utf-8")


def post(query: str, log, tries: int = 6) -> dict | None:
    """POST to Overpass with exponential backoff (the public server answers 502/504/429 when at
    capacity); returns parsed JSON or None. Raises RuntimeError on server runtime errors (timeout /
    out of memory) so the caller can tile. Mirrors are tried only after the main server fails
    repeatedly (at the time of writing they were unreachable or returned 504)."""
    wait = 20
    for attempt in range(tries):
        ep = ENDPOINTS[0] if attempt < tries - 2 else ENDPOINTS[1 + (attempt % 2)]
        try:
            t0 = time.time()
            r = requests.post(ep, data={"data": query}, headers={"User-Agent": UA}, timeout=600)
            dt = time.time() - t0
            if r.status_code == 200:
                js = r.json()
                rem = js.get("remark", "") or ""
                if "runtime error" in rem or "out of memory" in rem.lower() or "timed out" in rem:
                    raise RuntimeError(rem[:300])
                log(f"    {ep.split('/')[2]} ok {len(r.content)/1e6:.1f} MB in {dt:.0f}s, "
                    f"{len(js.get('elements', []))} elements")
                return js
            log(f"    {ep.split('/')[2]} HTTP {r.status_code} after {dt:.0f}s; backoff {wait}s")
            if r.status_code == 400:
                log(r.text[:500])
                return None
        except RuntimeError:
            raise
        except Exception as e:  # network errors, JSON decode errors (truncated output)
            log(f"    {ep.split('/')[2]} error {type(e).__name__}: {str(e)[:200]}; backoff {wait}s")
        time.sleep(wait)
        wait = min(wait * 2, 240)
    return None


def state_bbox(st: str) -> tuple:
    gj = json.loads((INTERIM / "us_counties.geojson").read_text(encoding="utf-8"))
    cf = counties()
    fips = set(cf.loc[cf["state"] == st, "county_fips"])
    from shapely.geometry import shape
    xs, ys = [], []
    for f in gj["features"]:
        if f["properties"]["county_fips"] in fips:
            b = shape(f["geometry"]).bounds
            if st == "AK":  # ignore Aleutians across the antimeridian for tiling purposes
                b = (max(b[0], -180), b[1], min(b[2], -129), b[3])
            xs += [b[0], b[2]]
            ys += [b[1], b[3]]
    return (min(ys) - 0.05, min(xs) - 0.05, max(ys) + 0.05, max(xs) + 0.05)  # s, w, n, e


def download_state(st: str, log) -> None:
    d = raw_dir(SOURCE_ID)
    fp = d / f"US-{st}.json"
    if fp.exists():
        return
    log(f"{st}: single request")
    js = None
    try:
        js = post(build_query(st), log)
    except RuntimeError as e:
        log(f"  {st}: server runtime error -> tiling ({e})")
    if js is not None:
        js["_meta"] = {"state": st, "mode": "geom", "tiles": 1}
        fp.write_text(json.dumps(js), encoding="utf-8")
        return
    # tile fallback
    s, w, n, e = state_bbox(st)
    for k in (2, 3, 4):
        elements, ok = {}, True
        lat_e = np.linspace(s, n, k + 1)
        lon_e = np.linspace(w, e, k + 1)
        places = None
        for i in range(k):
            for j in range(k):
                bb = (lat_e[i], lon_e[j], lat_e[i + 1], lon_e[j + 1])
                log(f"  {st}: tile {i},{j} of {k}x{k}")
                try:
                    tj = post(build_query(st, bbox=bb, with_places=False), log, tries=2)
                except RuntimeError as ex:
                    log(f"  {st}: tile runtime error {ex}")
                    tj = None
                if tj is None:
                    ok = False
                    break
                for el in tj.get("elements", []):
                    elements[(el["type"], el["id"])] = el
                time.sleep(2)
            if not ok:
                break
        if ok:
            pj = post(f'[out:json][timeout:300];area["ISO3166-2"="US-{st}"][admin_level=4]->.a;'
                      f'node["place"~"^(city|town)$"](area.a);out qt;', log)
            els = list(elements.values()) + (pj.get("elements", []) if pj else [])
            fp.write_text(json.dumps({"elements": els, "_meta": {"state": st, "mode": "geom", "tiles": k * k}}),
                          encoding="utf-8")
            return
    # bbox fallback
    log(f"  {st}: geometry failed; falling back to out bb")
    js = post(build_query(st, out="bb"), log)
    if js is not None:
        js["_meta"] = {"state": st, "mode": "bb", "tiles": 1}
        fp.write_text(json.dumps(js), encoding="utf-8")
    else:
        log(f"  {st}: FAILED entirely")


def download(states: list[str]) -> None:
    logf = raw_dir(SOURCE_ID) / "download.log"

    def log(msg):
        line = time.strftime("%H:%M:%S ") + msg
        print(line, flush=True)
        with open(logf, "a", encoding="utf-8") as fh:
            fh.write(line + "\n")

    want = set(states)
    for reg, members in REGIONS.items():
        todo = [s for s in members if s in want and s not in covered_states()]
        if not todo:
            continue
        if len(todo) > 1:
            log(f"region {reg}: {','.join(todo)}")
            try:
                js = post(build_query(todo, timeout=300, maxsize=536870912), log, tries=4)
            except RuntimeError as e:
                log(f"  region {reg}: runtime error -> per-state ({e})")
                js = None
            if js is not None:
                js["_meta"] = {"states": todo, "mode": "geom", "tiles": 1}
                fp = raw_dir(SOURCE_ID) / f"R-{reg}__{'-'.join(todo)}.json"
                fp.write_text(json.dumps(js), encoding="utf-8")
                time.sleep(3)
                continue
        for st in todo:
            try:
                download_state(st, log)
            except Exception as e:  # keep going; the build reports missing states
                log(f"{st}: unexpected {type(e).__name__}: {e}")
            time.sleep(3)
    if want == set(STATES):
        download_relations(log)
    log(f"download loop finished; missing: {sorted(want - covered_states())}")


# ----------------------------------------------------------------------------------------------
# geometry
# ----------------------------------------------------------------------------------------------
def _poly_from_way(el):
    from shapely.geometry import Polygon
    g = el.get("geometry")
    if not g or len(g) < 4:
        return None
    coords = [(p["lon"], p["lat"]) for p in g]
    if coords[0] != coords[-1]:
        return None  # unclosed way: not an area
    try:
        p = Polygon(coords)
        if not p.is_valid:
            p = p.buffer(0)
        return p if not p.is_empty else None
    except Exception:
        return None


def _poly_from_rel(el):
    from shapely.geometry import LineString
    from shapely.ops import polygonize, unary_union
    outer, inner = [], []
    for m in el.get("members", []):
        if m.get("type") != "way" or not m.get("geometry"):
            continue
        pts = [(p["lon"], p["lat"]) for p in m["geometry"] if p]
        if len(pts) < 2:
            continue
        (inner if m.get("role") == "inner" else outer).append(LineString(pts))
    if not outer:
        return None
    try:
        o = unary_union(list(polygonize(unary_union(outer))))
        if o.is_empty:
            return None
        if inner:
            i = unary_union(list(polygonize(unary_union(inner))))
            if not i.is_empty:
                o = o.difference(i)
        return o if not o.is_empty else None
    except Exception:
        return None


def _acres(geom) -> float:
    """Area in acres via a local equirectangular projection around the polygon's own centroid."""
    import shapely
    c = geom.centroid
    lat0, lon0 = c.y, c.x
    try:
        g = shapely.transform(geom, lambda xy: to_xy_km(xy[:, 1], xy[:, 0], lat0, lon0))
        return g.area * 1e6 / SQM_PER_ACRE
    except Exception:
        return float("nan")


def _bb_acres(b) -> float:
    s, w, n, e = b["minlat"], b["minlon"], b["maxlat"], b["maxlon"]
    lat0 = (s + n) / 2
    xy = to_xy_km(np.array([s, n]), np.array([w, e]), lat0, (w + e) / 2)
    return abs(xy[1, 0] - xy[0, 0]) * abs(xy[1, 1] - xy[0, 1]) * 1e6 / SQM_PER_ACRE * BB_AREA_FACTOR


EXTRACTIVE_SUBTAGS = {"mine", "mining", "wellsite", "well_site", "oil", "natural_gas", "gas", "oil_and_gas",
                      "quarry", "oil_field", "gas_field", "fracking"}
EXTRACTIVE_NAME = re.compile(r"\b(mine|mines|mining|oil ?field|gas ?field|tailings|quarry|gravel pit|sand pit|"
                             r"gold project|well ?pad|proving grounds?)\b", re.I)
TEST_RANGE_SUBTAGS = {"proving_ground", "test_track", "test_site"}
SOLAR_WIND_NAME = re.compile(r"\b(solar|wind) (farm|project|facility|energy (center|centre|facility|project)|"
                             r"park|plant|ranch|station|array|power (plant|project|station))\b", re.I)
# Manual QA: the largest polygons nationally were reviewed by name/location. These carry only
# landuse=industrial (no name/subtag) but sit on known extractive sites, so they are reclassified.
QA_EXTRACTIVE = {
    "w1150287246": "unnamed 44k-acre polygon over the Jonah/Pinedale gas field, Sublette Co WY",
    "w1053102009": "unnamed 10.8k-acre polygon over the Mission/Sierrita copper mines, Pima Co AZ",
    "w406680958": "unnamed 2k-acre polygon at the Red Dog zinc mine, Northwest Arctic AK",
    "w391341760": "unnamed 17k-acre polygon over the Coalinga oil field, Fresno Co CA",
    "w55878061": "8.9k-acre polygon over the Kern River oil field (cogeneration leases), Kern Co CA",
    "w1323723776": "unnamed 3.7k-acre polygon over the Newark salt evaporation ponds, Alameda Co CA",
}


def classify(tags: dict) -> str | None:
    """brownfield | port | industrial | extractive (mines, oil/gas fields, well sites, quarries, test
    ranges tagged landuse=industrial) | solar_wind (solar/wind farms tagged landuse=industrial) | None.
    extractive and solar_wind are excluded from the industrial metrics and clusters."""
    lu = tags.get("landuse")
    sub = (tags.get("industrial") or "").lower()
    if lu == "brownfield":
        return "brownfield"
    if lu == "port" or sub == "port":
        return "port"
    if lu == "industrial":
        name = tags.get("name") or ""
        src = ((tags.get("plant:source") or "") + ";" + (tags.get("generator:source") or "")).lower()
        if ("solar" in src or "wind" in src) or SOLAR_WIND_NAME.search(name):
            return "solar_wind"
        if (sub in EXTRACTIVE_SUBTAGS or sub in TEST_RANGE_SUBTAGS or tags.get("resource")
                or "oil_and_gas" in (tags.get("description") or "")
                or (EXTRACTIVE_NAME.search(name) and "substation" not in name.lower())):
            return "extractive"
        return "industrial"
    return None


def cluster_state(df: pd.DataFrame, mode: str) -> np.ndarray:
    """Cluster label per polygon: edges within JOIN_M metres join (buffer JOIN_M/2 in a local metric
    projection around the state centre, then connected components via STRtree intersections)."""
    from scipy.sparse import coo_matrix
    from scipy.sparse.csgraph import connected_components
    from shapely.geometry import box
    from shapely.strtree import STRtree
    n = len(df)
    if n == 0:
        return np.array([], dtype=int)
    lat0, lon0 = float(df["lat"].mean()), float(df["lon"].mean())

    import shapely

    def proj(c):
        return to_xy_km(c[:, 1], c[:, 0], lat0, lon0) * 1000
    half = JOIN_M / 2
    geoms = []
    for _, r in df.iterrows():
        if r["geom"] is not None:
            g = shapely.transform(r["geom"], proj)
        else:  # bb mode: square of equal area around the centre
            xy = to_xy_km(np.array([r["lat"]]), np.array([r["lon"]]), lat0, lon0)[0] * 1000
            s = math.sqrt(r["acres"] * SQM_PER_ACRE) / 2
            g = box(xy[0] - s, xy[1] - s, xy[0] + s, xy[1] + s)
        geoms.append(g.buffer(half, resolution=4))
    tree = STRtree(geoms)
    a, b = tree.query(geoms, predicate="intersects")
    m = coo_matrix((np.ones(len(a)), (a, b)), shape=(n, n))
    _, lab = connected_components(m, directed=False)
    return lab


# ----------------------------------------------------------------------------------------------
# build
# ----------------------------------------------------------------------------------------------
def load_file(fname: str) -> tuple[pd.DataFrame, pd.DataFrame, str, list[str]]:
    """Polygons (one row per OSM element, geometry in 'geom') and place nodes from one cached response."""
    fp = raw_dir(SOURCE_ID) / fname
    js = json.loads(fp.read_text(encoding="utf-8"))
    meta = js.get("_meta", {})
    mode = meta.get("mode", "geom")
    states = meta.get("states") or [meta.get("state")]
    rows, places = [], []
    for el in js.get("elements", []):
        tags = el.get("tags", {})
        if el["type"] == "node":
            if tags.get("place") in ("city", "town"):
                places.append({"name": tags.get("name"), "lat": el["lat"], "lon": el["lon"], "place": tags["place"]})
            continue
        kind = classify(tags)
        if kind == "industrial" and f"{el['type'][0]}{el['id']}" in QA_EXTRACTIVE:
            kind = "extractive"
        if kind is None:
            continue
        if mode == "bb":
            b = el.get("bounds")
            if not b:
                continue
            a = _bb_acres(b)
            rows.append({"osm_id": f"{el['type'][0]}{el['id']}", "kind": kind, "name": tags.get("name"), "sub": tags.get("industrial"), "ntags": len(tags),
                         "acres": a, "lat": (b["minlat"] + b["maxlat"]) / 2, "lon": (b["minlon"] + b["maxlon"]) / 2,
                         "geom": None})
            continue
        g = _poly_from_way(el) if el["type"] == "way" else _poly_from_rel(el)
        if g is None:
            continue
        a = _acres(g)
        if not np.isfinite(a):
            continue
        c = g.representative_point()
        rows.append({"osm_id": f"{el['type'][0]}{el['id']}", "kind": kind, "name": tags.get("name"), "sub": tags.get("industrial"), "ntags": len(tags),
                     "acres": a, "lat": c.y, "lon": c.x, "geom": g})
    df = pd.DataFrame(rows, columns=["osm_id", "kind", "name", "sub", "ntags", "acres", "lat", "lon", "geom"])
    df["src"] = fname
    return df, pd.DataFrame(places, columns=["name", "lat", "lon", "place"]), mode, states


_CTY = None


def counties_of(lat, lon) -> tuple[np.ndarray, np.ndarray]:
    """Vectorised equivalent of common.county_of (point in county polygon), falling back to the
    nearest county centroid for points outside every county (offshore, bays). Returns (fips, inside)."""
    global _CTY
    import shapely
    from scipy.spatial import cKDTree
    from shapely.geometry import shape
    from shapely.strtree import STRtree
    if _CTY is None:
        gj = json.loads((INTERIM / "us_counties.geojson").read_text(encoding="utf-8"))
        geoms = [shape(f["geometry"]) for f in gj["features"]]
        fips = np.array([f["properties"]["county_fips"] for f in gj["features"]], dtype=object)
        cf = counties()
        _CTY = (STRtree(geoms), fips, cKDTree(to_ecef_km(cf["lat"].values, cf["lon"].values)),
                cf["county_fips"].values)
    tree, fips, ctree, cfips = _CTY
    lat, lon = np.asarray(lat, dtype=float), np.asarray(lon, dtype=float)
    out = np.full(len(lat), None, dtype=object)
    if len(lat) == 0:
        return out, np.zeros(0, dtype=bool)
    pi, gi = tree.query(shapely.points(lon, lat), predicate="intersects")
    out[pi] = fips[gi]
    inside = np.array([o is not None for o in out])
    if (~inside).any():
        _, i = ctree.query(to_ecef_km(lat[~inside], lon[~inside]))
        out[~inside] = cfips[i]
    return out, inside


def build(states: list[str] | None = None) -> dict:
    from scipy.spatial import cKDTree
    cf = counties()
    st_of = cf.set_index("county_fips")["state"]
    files = cache_files()
    if states:
        files = {f: s for f, s in files.items() if set(s) & set(states)}
    polys, places, modes = [], [], {}
    for fname, fstates in files.items():
        df, pl, mode, _ = load_file(fname)
        n_raw = len(df)
        df = df[df["acres"] >= MIN_ACRES].reset_index(drop=True)
        df["file_states"] = ",".join(fstates)
        print(f"{fname}: {n_raw} polygons, {len(df)} >= {MIN_ACRES} ac, mode={mode}, places={len(pl)}", flush=True)
        for s_ in fstates:
            modes[s_] = mode
        polys.append(df)
        places.append(pl)
    relp = raw_dir(SOURCE_ID) / REL_FILE
    if relp.exists():
        df, _, _, _ = load_file(REL_FILE)
        n_raw = len(df)
        df = df[df["acres"] >= MIN_ACRES].reset_index(drop=True)
        df["file_states"] = ",".join(STATES)
        print(f"{REL_FILE}: {n_raw} relation polygons, {len(df)} >= {MIN_ACRES} ac", flush=True)
        polys.append(df)
    poly = pd.concat(polys, ignore_index=True)
    places = pd.concat(places, ignore_index=True).drop_duplicates(["name", "lat", "lon"]).reset_index(drop=True)
    fips, inside = counties_of(poly["lat"].values, poly["lon"].values)
    poly["county_fips"] = fips
    poly["in_county"] = inside
    poly["st_of_county"] = poly["county_fips"].map(st_of)
    # supplementary relation polygons join the request (and so the clustering) of their state
    state_file = {s_: f for f, ss in files.items() for s_ in ss}
    isrel = poly["src"] == REL_FILE
    poly.loc[isrel, "src"] = poly.loc[isrel, "st_of_county"].map(state_file)
    poly = poly[poly["src"].notna()].reset_index(drop=True)
    # A polygon straddling a border can come back from two requests: keep it once, preferably from
    # the request whose states include the state of its county.
    poly["_own"] = [s in fs.split(",") for s, fs in zip(poly["st_of_county"], poly["file_states"])]
    poly = (poly.sort_values("_own", ascending=False, kind="stable").drop_duplicates("osm_id")
            .sort_index().reset_index(drop=True))
    n_outside = int((~poly["in_county"]).sum())
    ptree = cKDTree(to_ecef_km(places["lat"].values, places["lon"].values)) if len(places) else None
    all_clusters = []
    for fname, grp in poly.groupby("src"):
        ind = grp[grp["kind"].isin(["industrial", "port"])].reset_index(drop=True)
        if len(ind) == 0:
            continue
        mode = "bb" if ind["geom"].isna().all() else "geom"
        ind["cl"] = cluster_state(ind, mode)
        ind["wlat"] = ind["lat"] * ind["acres"]
        ind["wlon"] = ind["lon"] * ind["acres"]
        ind["port_ac"] = np.where(ind["kind"] == "port", ind["acres"], 0.0)
        agg = ind.groupby("cl").agg(acres=("acres", "sum"), largest_parcel_acres=("acres", "max"),
                                    n_polygons=("acres", "size"), port_acres=("port_ac", "sum"),
                                    wlat=("wlat", "sum"), wlon=("wlon", "sum"))
        agg["lat"] = agg["wlat"] / agg["acres"]
        agg["lon"] = agg["wlon"] / agg["acres"]
        # county of the largest member, used where the weighted centroid falls outside all counties
        big = ind.loc[ind.groupby("cl")["acres"].idxmax(), ["cl", "county_fips"]].set_index("cl")["county_fips"]
        cfips, cin = counties_of(agg["lat"].values, agg["lon"].values)
        agg["county_fips"] = np.where(cin, cfips, big.reindex(agg.index).values)
        named = ind.dropna(subset=["name"]).sort_values("acres", ascending=False)
        names = named.groupby("cl")["name"].apply(lambda s: "; ".join(pd.unique(s)[:3]))
        agg["member_names"] = names.reindex(agg.index).fillna("")
        agg["nearest_place"], agg["nearest_place_km"] = None, np.nan
        if ptree is not None:
            dkm, pi = ptree.query(to_ecef_km(agg["lat"].values, agg["lon"].values))
            agg["nearest_place"] = places["name"].values[pi]
            agg["nearest_place_km"] = np.round(dkm, 1)
        agg["mode"] = mode
        all_clusters.append(agg.drop(columns=["wlat", "wlon"]).reset_index(drop=True))
    clusters = pd.concat(all_clusters, ignore_index=True)
    clusters["state"] = clusters["county_fips"].map(st_of)
    clusters = clusters.sort_values(["state", "acres"], ascending=[True, False]).reset_index(drop=True)
    clusters["cluster_id"] = [f"{s}-IC{i:05d}" for s, i in
                              zip(clusters["state"], clusters.groupby("state").cumcount() + 1)]
    clusters["equiv_radius_km"] = np.sqrt(clusters["acres"] * SQM_PER_ACRE / math.pi) / 1000
    front = ["cluster_id", "state", "county_fips", "acres", "largest_parcel_acres", "n_polygons", "port_acres",
             "lat", "lon", "equiv_radius_km", "member_names", "nearest_place", "nearest_place_km", "mode"]
    clusters = clusters[front]
    poly = poly.drop(columns=["geom", "_own"])
    missing = sorted(set(STATES) - set(modes))
    return {"poly": poly, "clusters": clusters, "modes": modes, "missing": missing, "n_outside": n_outside}


def write_outputs(res: dict) -> None:
    cf = counties()
    poly, cl = res["poly"], res["clusters"]
    allc = pd.Index(cf["county_fips"], name="county_fips")
    ind = poly[poly["kind"].isin(["industrial", "port"])]
    bf = poly[poly["kind"] == "brownfield"]
    # Cross-border clusters are counted once (in the county of their centroid) for cluster metrics;
    # acres/polygon counts use each polygon's own county.
    m = pd.DataFrame(index=allc)
    m["prop_osm_industrial_acres"] = ind.groupby("county_fips")["acres"].sum()
    m["prop_osm_industrial_polygons"] = ind.groupby("county_fips").size()
    m["prop_osm_port_acres"] = ind[ind["kind"] == "port"].groupby("county_fips")["acres"].sum()
    m["prop_largest_cluster_acres"] = cl.groupby("county_fips")["acres"].max()
    m["prop_clusters_ge_50ac"] = cl[cl["acres"] >= 50].groupby("county_fips").size()
    m["prop_clusters_ge_250ac"] = cl[cl["acres"] >= 250].groupby("county_fips").size()
    m["prop_acres_in_clusters_ge_50ac"] = cl[cl["acres"] >= 50].groupby("county_fips")["acres"].sum()
    m["prop_osm_brownfield_acres"] = bf.groupby("county_fips")["acres"].sum()
    m["prop_osm_brownfield_polygons"] = bf.groupby("county_fips").size()
    ex = poly[poly["kind"] == "extractive"]
    sw = poly[poly["kind"] == "solar_wind"]
    m["prop_osm_extractive_acres"] = ex.groupby("county_fips")["acres"].sum()
    m = m.fillna(0)
    # counties in states without any downloaded data are unknown, not zero
    miss_states = set(STATES) - set(res["modes"])
    res["missing"] = sorted(miss_states)
    bb_states = {s for s, md in res["modes"].items() if md == "bb"}
    m = m[~m.index.map(cf.set_index("county_fips")["state"]).isin(miss_states)]
    units = {"prop_osm_industrial_acres": "acres", "prop_osm_industrial_polygons": "count",
             "prop_osm_port_acres": "acres", "prop_largest_cluster_acres": "acres",
             "prop_clusters_ge_50ac": "count", "prop_clusters_ge_250ac": "count",
             "prop_acres_in_clusters_ge_50ac": "acres", "prop_osm_brownfield_acres": "acres",
             "prop_osm_brownfield_polygons": "count", "prop_osm_extractive_acres": "acres"}
    notes = {
        "prop_osm_industrial_acres": "Mapped OSM landuse=industrial + port polygons (>=1 ac) by polygon location; land USE not zoning",
        "prop_osm_industrial_polygons": "Count of OSM industrial/port polygons >=1 ac",
        "prop_osm_port_acres": "Subset of industrial acres tagged landuse=port or industrial=port",
        "prop_largest_cluster_acres": "Largest industrial-land cluster (polygons within 150 m merged) with centroid in county; 0 if none",
        "prop_clusters_ge_50ac": "Industrial-land clusters >=50 ac (centroid county)",
        "prop_clusters_ge_250ac": "Industrial-land clusters >=250 ac (centroid county)",
        "prop_acres_in_clusters_ge_50ac": "Acres in clusters >=50 ac (centroid county; a cross-county cluster is counted wholly in its centroid county)",
        "prop_osm_brownfield_acres": "OSM landuse=brownfield polygons >=1 ac (sparsely mapped; not EPA brownfields)",
        "prop_osm_brownfield_polygons": "Count of OSM landuse=brownfield polygons >=1 ac",
        "prop_osm_extractive_acres": "landuse=industrial polygons that are mines, oil/gas fields, well sites or quarries "
                                     "(industrial=mine|oil|wellsite|... or name match); excluded from the industrial "
                                     "acres and clusters; context only",
    }
    long = m.reset_index().melt(id_vars="county_fips", var_name="metric_id", value_name="value")
    long["value"] = long["value"].round(2)
    long["unit"] = long["metric_id"].map(units)
    long["vintage"] = VINTAGE
    long["tag"] = "P"
    st_of = cf.set_index("county_fips")["state"]
    long["notes"] = long["metric_id"].map(notes)
    isbb = long["county_fips"].map(st_of).isin(bb_states)
    long.loc[isbb, "notes"] = long.loc[isbb, "notes"] + " [state used bbox fallback: area ~ bbox x 0.6]"
    write_county_metrics(SOURCE_ID, long)

    # points
    cpts = cl[cl["acres"] >= POINT_MIN_ACRES].copy()
    cpts["point_id"] = cpts["cluster_id"]
    cpts["layer"] = "industrial_cluster"
    cpts["name"] = [n.split("; ")[0] if n else (f"Industrial land near {p}" if p else "Industrial land cluster")
                    for n, p in zip(cpts["member_names"], cpts["nearest_place"])]
    for c in ("acres", "largest_parcel_acres", "port_acres", "equiv_radius_km"):
        cpts[c] = cpts[c].round(2)
    cpts["lat"] = cpts["lat"].round(5)
    cpts["lon"] = cpts["lon"].round(5)
    bpts = bf.copy()
    bpts["point_id"] = "BF-" + bpts["osm_id"]
    bpts["layer"] = "brownfield"
    bpts["name"] = bpts["name"].fillna("Brownfield (OSM)")
    bpts["acres"] = bpts["acres"].round(2)
    bpts["osm_ref"] = bpts["osm_id"]
    bpts["state"] = bpts["st_of_county"]
    bpts["lat"] = bpts["lat"].round(5)
    bpts["lon"] = bpts["lon"].round(5)
    cols = ["point_id", "layer", "name", "lat", "lon", "county_fips", "state", "acres", "largest_parcel_acres",
            "n_polygons", "port_acres", "equiv_radius_km", "member_names", "nearest_place", "nearest_place_km",
            "osm_ref", "mode"]
    pts = pd.concat([cpts, bpts], ignore_index=True)
    for c in cols:
        if c not in pts.columns:
            pts[c] = pd.NA
    write_points(SOURCE_ID, pts[cols])

    # full cluster table (all sizes) as an extra interim table
    cl.to_csv(INTERIM / f"{SOURCE_ID}__clusters.csv", index=False)
    res["n_points_cluster"] = len(cpts)
    res["n_points_brownfield"] = len(bpts)
    res["n_clusters_lt20"] = int((cl["acres"] < POINT_MIN_ACRES).sum())
    res["metrics"] = long

    bb_note = (f" States using the bounding-box fallback (area = bbox x 0.6): {', '.join(sorted(bb_states))}."
               if bb_states else " All states used full polygon geometry (no bounding-box fallback).")
    miss_note = f" States with no data (download failed): {', '.join(res['missing'])}." if res["missing"] else ""
    write_source(
        SOURCE_ID,
        name="OpenStreetMap industrial, port and brownfield land use (Overpass API)",
        publisher="OpenStreetMap contributors (via Overpass API, overpass-api.de)",
        url="https://www.openstreetmap.org/ ; https://overpass-api.de/api/interpreter",
        license="ODbL 1.0 (c) OpenStreetMap contributors",
        vintage=VINTAGE,
        tag="P",
        geography="All US counties (50 states + DC); polygons and clusters located by point-in-county",
        method=("Overpass API (overpass-api.de) requests by state area (ISO3166-2=US-XX, admin_level=4), grouped "
                "into regional multi-state requests because the public server was at capacity (falls back to "
                "single states, then bbox tiles, then 'out bb'); cached raw responses: "
                + "; ".join(sorted(cache_files())) + f"; plus {REL_FILE} (all multipolygon relations re-fetched in one "
                "request with member geometry). Ways and multipolygon relations tagged "
                "landuse=industrial, landuse=port, industrial=port and landuse=brownfield, with full geometry, "
                "plus place=city|town nodes for naming. Polygons built in shapely (relations: outer minus inner "
                "rings), area in acres from a local equirectangular projection around each polygon "
                "(common.to_xy_km); slivers < 1 acre dropped. landuse=industrial polygons that are extractive or "
                "test ranges (industrial=mine|oil|wellsite|natural_gas|quarry|proving_ground..., a resource=* "
                "tag, or a name such as 'Mine', 'Oil Field', 'Quarry', 'Tailings', 'Proving Ground') are "
                "excluded from the industrial metrics and clusters and reported separately as "
                "prop_osm_extractive_acres; after manual review of the largest polygons nationally, "
                f"{len(QA_EXTRACTIVE)} unnamed polygons on known extractive sites were also reclassified ("
                + "; ".join(f"{k}: {v}" for k, v in QA_EXTRACTIVE.items()) + "). Industrial+port polygons whose "
                "edges lie within ~150 m are merged into 'industrial land clusters' (75 m buffer in a metric "
                "projection, connected components within each request); cluster acres are the sum of unbuffered "
                "member areas. Counties: polygons by representative point in county polygon (nearest county "
                "centroid if offshore); clusters by acre-weighted centroid (largest member's county if that "
                "falls outside). A polygon returned by two requests is kept once. Point layers: "
                "industrial_cluster (clusters >= 20 acres; smaller clusters are only in the clusters table) and "
                "brownfield (every OSM brownfield polygon >= 1 acre). Totals: "
                f"{len(ind):,} industrial/port polygons ({ind['acres'].sum():,.0f} ac); excluded "
                f"{len(ex):,} extractive/test-range polygons ({ex['acres'].sum():,.0f} ac) and {len(sw):,} solar/wind "
                f"farm polygons tagged landuse=industrial ({sw['acres'].sum():,.0f} ac); {len(bf):,} brownfield "
                f"polygons ({bf['acres'].sum():,.0f} ac); {len(cl):,} clusters, {int((cl['acres'] >= 50).sum()):,} "
                f">= 50 ac, {int((cl['acres'] >= 250).sum()):,} >= 250 ac."
                + bb_note + miss_note),
        limitations=[
            "OSM maps land USE, not zoning: industrially zoned but vacant/greenfield land is generally absent, and "
            "some mapped industrial land may be zoned otherwise. No national public zoning dataset exists; the "
            "National Zoning Atlas covers only some jurisdictions and focuses on residential zoning.",
            "Mapping completeness varies by place: urban areas and states with active mapping communities or "
            "imports are better mapped; rural counties may show 0 because nothing has been mapped, not because no "
            "industrial land exists. Treat low values as 'unknown/low', not 'none'.",
            "Acres are mapped land-use areas (often including existing plants, yards, rail sidings), not vacant "
            "or developable land, and not parcel boundaries. Mappers draw industrial areas at varying "
            "granularity (one big polygon vs many small ones), so polygon counts are not comparable across places.",
            "Clusters are a geometric proxy for zone nuclei (polygons within ~150 m); they may bridge across "
            "roads/rivers or split one estate. A cluster crossing a county line is attributed wholly to its "
            "centroid county in the cluster metrics; acre metrics use each polygon's own county.",
            "landuse=brownfield is sparsely and inconsistently mapped in OSM (and means land being redeveloped, "
            "not necessarily a contaminated EPA brownfield); use EPA ACRES/Cleanups data for brownfields.",
            "Ports: landuse=port / industrial=port are inconsistently used; many port terminals are tagged only "
            "landuse=industrial.",
            "Extractive/test-range exclusion is heuristic (tags, names and a manual review of the largest "
            "polygons): unnamed mines, oil/gas fields or well pads tagged only landuse=industrial can remain and "
            "inflate acres in some rural (especially Western and oil-patch) counties; conversely large single-site "
            "plants (power stations, refineries, federal sites such as Hanford) are kept as industrial land even "
            "though they are not available for new tenants.",
            "Industrial land use includes utilities (power plants, water/wastewater works, substations), rail "
            "yards and storage/logistics, not only manufacturing.",
            "Point-in-time snapshot of a crowd-sourced database; values change as OSM is edited.",
        ],
    )


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--download-only", action="store_true")
    ap.add_argument("--build-only", action="store_true")
    ap.add_argument("--states", default="")
    a = ap.parse_args()
    states = [s.strip().upper() for s in a.states.split(",") if s.strip()] or STATES
    if not a.build_only:
        download(states)
    if a.download_only:
        return
    res = build(states if a.states else None)
    write_outputs(res)
    print(f"clusters: {len(res['clusters'])}; points: {res['n_points_cluster']} clusters >= {POINT_MIN_ACRES} ac "
          f"({res['n_clusters_lt20']} smaller dropped), {res['n_points_brownfield']} brownfields; "
          f"modes: {res['modes']}; missing: {res['missing']}; polygons outside counties: {res['n_outside']}")


if __name__ == "__main__":
    main()
