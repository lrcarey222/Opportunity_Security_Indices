"""Tracked geography for the Explorer's "Where in the US" page (needs the local AIZ data: AIZ_DATA_ROOT).

Writes outputs/explorer_geo/:
  candidates_geo.csv  candidate_id, candidate_name, state, settlement_type, population, lat, lon (population-weighted
                      centroid from the db), n_counties, county_fips (|-separated)
  us_states.geojson   state outlines dissolved from the county boundaries in data/interim/us_counties.geojson,
                      simplified to ~2 km (public-domain US Census cartographic boundaries); parts east of the
                      180th meridian (the western Aleutians) are dropped

scripts/export_explorer.py reads these with the stage-fit outputs, so the Explorer export runs from tracked files.
Rerun only when the candidate geography changes (scripts/build_geography.py).
"""
from __future__ import annotations

import json
import sqlite3
import sys
from pathlib import Path

import pandas as pd
from shapely.geometry import MultiPolygon, Polygon, mapping, shape
from shapely.geometry.polygon import orient
from shapely.ops import unary_union

sys.path.insert(0, str(Path(__file__).resolve().parent))
from common import DB_PATH, INTERIM, OUTPUTS  # noqa: E402

OUT = OUTPUTS / "explorer_geo"


def main() -> None:
    OUT.mkdir(exist_ok=True)
    con = sqlite3.connect(DB_PATH)
    g = pd.read_sql("select candidate_id, candidate_name, state, settlement_type, population, lat, lon, n_counties, "
                    "county_fips from geo_candidate order by candidate_id", con)
    g[["lat", "lon"]] = g[["lat", "lon"]].astype(float).round(4)
    g.to_csv(OUT / "candidates_geo.csv", index=False)

    gj = json.loads((INTERIM / "us_counties.geojson").read_text(encoding="utf-8"))
    by_state: dict[str, list] = {}
    for f in gj["features"]:
        fips = str(f["properties"]["county_fips"]).zfill(5)
        by_state.setdefault(fips[:2], []).append(shape(f["geometry"]))
    st = pd.read_sql("select distinct state, state_fips from geo_candidate", con)
    name_of = dict(zip(st.state_fips.astype(str).str.zfill(2), st.state))
    feats = []
    for sfips, geoms in sorted(by_state.items()):
        if sfips not in name_of:
            continue
        geom = unary_union([x.buffer(0) for x in geoms])
        # the western Aleutians sit east of the 180th meridian (positive longitudes): they break the Albers USA
        # inset, so keep only Alaska's parts west of it
        if hasattr(geom, "geoms"):
            parts = [g for g in geom.geoms if g.centroid.x < 0]
            geom = unary_union(parts) if parts else geom
        geom = geom.simplify(0.02, preserve_topology=True)
        # d3-geo reads rings spherically: outer rings must run clockwise (the reverse of RFC 7946), or a state is
        # drawn as the whole globe minus the state
        polys = list(geom.geoms) if hasattr(geom, "geoms") else [geom]
        polys = [orient(g, sign=-1.0) for g in polys if isinstance(g, Polygon)]
        geom = MultiPolygon(polys) if len(polys) > 1 else polys[0]
        feats.append({"type": "Feature", "id": sfips, "properties": {"state": name_of[sfips]},
                      "geometry": json.loads(json.dumps(mapping(geom)), parse_float=lambda v: round(float(v), 3))})
    (OUT / "us_states.geojson").write_text(json.dumps({"type": "FeatureCollection", "features": feats},
                                                      separators=(",", ":")), encoding="utf-8")
    print(f"candidates: {len(g)}; states: {len(feats)}; "
          f"states file {(OUT / 'us_states.geojson').stat().st_size // 1024} KB")


if __name__ == "__main__":
    main()
