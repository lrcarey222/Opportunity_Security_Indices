"""Shared helpers for the Europe Phase 1 prototype (eu/).

Paths are relative to eu/. Geometry and OSM helpers are imported from the US pilot's scripts so both
use the same clustering, classification and distance conventions.
"""
from __future__ import annotations

import json
import os
import shutil
import sys
import tempfile
import time
from datetime import date
from pathlib import Path

import numpy as np
import pandas as pd
import requests
import yaml

EU = Path(__file__).resolve().parents[1]
ROOT = EU.parent                      # the US pilot
sys.path.insert(0, str(ROOT / "scripts"))
sys.path.insert(0, str(ROOT / "scripts" / "fetch"))

CONFIG = yaml.safe_load((EU / "config" / "framework_eu.yml").read_text(encoding="utf-8"))
COUNTRIES: list[str] = CONFIG["countries"]
_DATA = (Path(os.environ["AIZ_DATA_ROOT"]) / "eu") if os.environ.get("AIZ_DATA_ROOT") else EU  # see scripts/common.py
RAW = _DATA / "data" / "raw"
INTERIM = _DATA / "data" / "interim"
OUTPUTS = EU / "outputs"
for _d in (RAW, INTERIM, OUTPUTS):
    _d.mkdir(parents=True, exist_ok=True)

UA = "aiz-landscape-eu-prototype/0.1 (research)"
EUROSTAT = "https://ec.europa.eu/eurostat/api/dissemination/statistics/1.0/data/"
NUTS3_GEOJSON_URL = ("https://gisco-services.ec.europa.eu/distribution/v2/nuts/geojson/"
                     "NUTS_RG_03M_2024_4326_LEVL_{lvl}.geojson")
NUTS_XLSX_URL = ("https://ec.europa.eu/eurostat/documents/345175/629341/NUTS2021-NUTS2024.xlsx/"
                 "2b35915f-9c14-6841-8197-353408c4522d?t=1717505289640")


def log(*a) -> None:
    print(time.strftime("%H:%M:%S"), *a, flush=True)


def raw_dir(source_id: str) -> Path:
    d = RAW / source_id
    d.mkdir(parents=True, exist_ok=True)
    return d


def download(url: str, dest: Path, timeout: int = 300) -> Path:
    if dest.exists() and dest.stat().st_size > 0:
        return dest
    r = requests.get(url, headers={"User-Agent": UA}, timeout=timeout)
    r.raise_for_status()
    dest.write_bytes(r.content)
    return dest


def read_excel_safe(path: Path, **kw):
    """Read an xlsx through a temp copy: files in this OneDrive folder can be locked by the sync client
    ('Bad file descriptor' / 'zip file cannot be opened')."""
    with tempfile.TemporaryDirectory() as td:
        tmp = Path(td) / path.name
        shutil.copyfile(path, tmp)
        return pd.read_excel(tmp, **kw)


def eurostat(dataset: str, cache: Path, **params) -> pd.DataFrame:
    """Eurostat dissemination API (JSON-stat 2.0) -> long DataFrame, one column per dimension + value.
    Cached as the raw JSON."""
    if not cache.exists():
        q = [("format", "JSON"), ("lang", "EN")]
        for k, v in params.items():
            for x in (v if isinstance(v, (list, tuple)) else [v]):
                q.append((k, x))
        r = requests.get(EUROSTAT + dataset, params=q, headers={"User-Agent": UA}, timeout=300)
        r.raise_for_status()
        cache.write_bytes(r.content)
    d = json.loads(cache.read_text(encoding="utf-8"))
    ids, size = d["id"], d["size"]
    cats = [[c for c, _ in sorted(d["dimension"][i]["category"]["index"].items(), key=lambda x: x[1])]
            for i in ids]
    rows = []
    for k, v in d.get("value", {}).items():
        k = int(k)
        idx = []
        for s in reversed(size):
            idx.append(k % s)
            k //= s
        idx = idx[::-1]
        rows.append({**{ids[j]: cats[j][idx[j]] for j in range(len(ids))}, "value": v})
    return pd.DataFrame(rows)


def write_source(source_id: str, **meta) -> Path:
    meta = {"source_id": source_id, "retrieved": date.today().isoformat(), **meta}
    p = INTERIM / f"{source_id}__source.json"
    p.write_text(json.dumps(meta, indent=2, ensure_ascii=False), encoding="utf-8")
    return p


def nuts3_frame() -> pd.DataFrame:
    return pd.read_csv(INTERIM / "geo_nuts3.csv", dtype=str, keep_default_na=False).assign(
        population=lambda d: pd.to_numeric(d.population, errors="coerce"),
        lat=lambda d: pd.to_numeric(d.lat), lon=lambda d: pd.to_numeric(d.lon))


_N3 = None


def nuts3_of(lat, lon) -> np.ndarray:
    """NUTS3 code containing each point (pilot countries only); None outside. Points within 5 km of a
    pilot region (coastal plants, ports on reclaimed land) snap to the nearest region."""
    global _N3
    import shapely
    from shapely.geometry import shape
    from shapely.strtree import STRtree
    if _N3 is None:
        gj = json.loads((INTERIM / "eu_nuts3.geojson").read_text(encoding="utf-8"))
        geoms = [shape(f["geometry"]) for f in gj["features"]]
        ids = np.array([f["properties"]["nuts3"] for f in gj["features"]], dtype=object)
        _N3 = (STRtree(geoms), geoms, ids)
    tree, geoms, ids = _N3
    lat, lon = np.asarray(lat, dtype=float), np.asarray(lon, dtype=float)
    out = np.full(len(lat), None, dtype=object)
    if not len(lat):
        return out
    pts = shapely.points(lon, lat)
    pi, gi = tree.query(pts, predicate="intersects")
    out[pi] = ids[gi]
    miss = np.where(out == None)[0]  # noqa: E711
    if len(miss):
        (inp, tgt), d = tree.query_nearest(pts[miss], return_distance=True, all_matches=False)
        # distance is in degrees; 1 degree is ~70 km of longitude at 50N, more of latitude (conservative)
        ok = d * 70 <= 5
        out[miss[inp[ok]]] = ids[tgt[ok]]
    return out
