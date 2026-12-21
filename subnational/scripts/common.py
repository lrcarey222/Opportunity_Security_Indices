"""Shared helpers for the AIZ landscape assessment scripts.

Every fetch script imports this module for paths, the county frame, and the writers that keep
interim files in the conventions described in docs/data_conventions.md.
"""
from __future__ import annotations

import json
import math
import os
from datetime import date
from pathlib import Path

import pandas as pd
import yaml

ROOT = Path(__file__).resolve().parents[1]
CONFIG = ROOT / "config"
PATHS = yaml.safe_load((CONFIG / "paths.yml").read_text(encoding="utf-8"))
# Data (raw caches, interim tables, the SQLite db) is not tracked in git. AIZ_DATA_ROOT points at a folder that
# holds data/ and db/ (and eu/data/), e.g. a local copy of the original AIZ-Landscape-Assessment folder; unset,
# data lives inside this module. Outputs stay in the module (small result files are tracked).
DATA_ROOT = Path(os.environ["AIZ_DATA_ROOT"]) if os.environ.get("AIZ_DATA_ROOT") else ROOT
RAW = DATA_ROOT / PATHS["raw"]
INTERIM = DATA_ROOT / PATHS["interim"]
OUTPUTS = ROOT / PATHS["outputs"]
DB_PATH = DATA_ROOT / PATHS["db"]
# The Subnational Electro-Industrial Readiness System, read in place: EIG_ROOT, else paths.yml (relative to ROOT).
EIG = Path(os.environ["EIG_ROOT"]).resolve() if os.environ.get("EIG_ROOT") else (ROOT / PATHS["eig_repo"]).resolve()

EARTH_R_KM = 6371.0088
SQM_PER_ACRE = 4046.8564224


def raw_dir(source_id: str) -> Path:
    d = RAW / source_id
    d.mkdir(parents=True, exist_ok=True)
    return d


def counties() -> pd.DataFrame:
    """The county frame (geo_counties.csv), built by scripts/build_geography.py."""
    return pd.read_csv(INTERIM / "geo_counties.csv", dtype={"county_fips": str, "cbsa_code": str})


def write_county_metrics(source_id: str, df: pd.DataFrame) -> Path:
    """Long-format county metrics: county_fips, metric_id, value, unit, vintage, tag, notes."""
    need = ["county_fips", "metric_id", "value", "unit", "vintage", "tag"]
    missing = [c for c in need if c not in df.columns]
    if missing:
        raise ValueError(f"{source_id}: county metrics missing columns {missing}")
    out = df.copy()
    out["county_fips"] = out["county_fips"].astype(str).str.zfill(5)
    bad = set(out["county_fips"]) - set(counties()["county_fips"])
    if bad:
        raise ValueError(f"{source_id}: county_fips not in the national frame: {sorted(bad)[:5]}")
    if "notes" not in out.columns:
        out["notes"] = ""
    out["source_id"] = source_id
    cols = ["county_fips", "metric_id", "value", "unit", "source_id", "vintage", "tag", "notes"]
    p = INTERIM / f"{source_id}__county_metrics.csv"
    out[cols].to_csv(p, index=False)
    return p


def write_points(source_id: str, df: pd.DataFrame) -> Path:
    """Point layer: point_id, layer, name, lat, lon, county_fips, plus any attribute columns."""
    need = ["point_id", "layer", "name", "lat", "lon", "county_fips"]
    missing = [c for c in need if c not in df.columns]
    if missing:
        raise ValueError(f"{source_id}: points missing columns {missing}")
    out = df.copy()
    out["county_fips"] = out["county_fips"].astype("string").str.zfill(5)
    out.insert(0, "source_id", source_id)
    p = INTERIM / f"{source_id}__points.csv"
    out.to_csv(p, index=False)
    return p


def write_evidence(source_id: str, df: pd.DataFrame) -> Path:
    """Qualitative (R) evidence rows: geo_id, dimension_id, finding, direction, source_name, source_url, source_date."""
    need = ["geo_id", "dimension_id", "finding", "direction", "source_name", "source_url"]
    missing = [c for c in need if c not in df.columns]
    if missing:
        raise ValueError(f"{source_id}: evidence missing columns {missing}")
    out = df.copy()
    out.insert(0, "source_id", source_id)
    p = INTERIM / f"{source_id}__evidence.csv"
    out.to_csv(p, index=False)
    return p


def write_source(source_id: str, **meta) -> Path:
    """Source manifest entry. Expected keys: name, publisher, url, license, vintage, tag,
    geography, method, limitations. retrieved defaults to today."""
    meta = {"source_id": source_id, "retrieved": date.today().isoformat(), **meta}
    p = INTERIM / f"{source_id}__source.json"
    p.write_text(json.dumps(meta, indent=2), encoding="utf-8")
    return p


def haversine_km(lat1, lon1, lat2, lon2):
    import numpy as np

    lat1, lon1, lat2, lon2 = map(np.radians, (lat1, lon1, lat2, lon2))
    a = np.sin((lat2 - lat1) / 2) ** 2 + np.cos(lat1) * np.cos(lat2) * np.sin((lon2 - lon1) / 2) ** 2
    return 2 * EARTH_R_KM * np.arcsin(np.sqrt(a))


def to_ecef_km(lat, lon):
    """3-D Earth-centred coordinates in km. Euclidean (chord) distance between two points equals the
    great-circle distance to within 0.1% below ~500 km, so a scipy cKDTree on these gives fast,
    correct nearest-neighbour queries anywhere in the US."""
    import numpy as np

    la, lo = np.radians(np.asarray(lat, dtype=float)), np.radians(np.asarray(lon, dtype=float))
    return np.column_stack([EARTH_R_KM * np.cos(la) * np.cos(lo), EARTH_R_KM * np.cos(la) * np.sin(lo),
                            EARTH_R_KM * np.sin(la)])


def to_xy_km(lat, lon, lat0: float, lon0: float):
    """Local equirectangular projection around (lat0, lon0); use for areas of small polygons."""
    import numpy as np

    lat = np.asarray(lat, dtype=float)
    lon = np.asarray(lon, dtype=float)
    x = np.radians(lon - lon0) * EARTH_R_KM * math.cos(math.radians(lat0))
    y = np.radians(lat - lat0) * EARTH_R_KM
    return np.column_stack([x, y])


_COUNTY_SHAPES = None


def county_of(lat: float, lon: float) -> str | None:
    """County FIPS containing a point, from data/interim/us_counties.geojson (None if outside the 50 states + DC)."""
    global _COUNTY_SHAPES
    from shapely.geometry import Point, shape
    from shapely.strtree import STRtree

    if _COUNTY_SHAPES is None:
        gj = json.loads((INTERIM / "us_counties.geojson").read_text(encoding="utf-8"))
        geoms = [shape(f["geometry"]) for f in gj["features"]]
        fips = [f["properties"]["county_fips"] for f in gj["features"]]
        _COUNTY_SHAPES = (STRtree(geoms), geoms, fips)
    tree, geoms, fips = _COUNTY_SHAPES
    if lat is None or lon is None or (isinstance(lat, float) and math.isnan(lat)):
        return None
    p = Point(lon, lat)
    for i in tree.query(p):
        if geoms[i].covers(p):
            return fips[i]
    return None
