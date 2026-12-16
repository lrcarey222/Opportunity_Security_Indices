"""Tracked geography for the Explorer's "Where in the US" page (needs the local AIZ data: AIZ_DATA_ROOT).

Writes outputs/explorer_geo/:
  candidates_geo.csv  candidate_id, candidate_name, state, settlement_type, population, lat, lon (population-weighted
                      centroid from the db), n_counties, county_fips (|-separated)
  us_states.geojson   state outlines dissolved from the county boundaries in data/interim/us_counties.geojson,
                      simplified to ~2 km (public-domain US Census cartographic boundaries); parts east of the
                      180th meridian (the western Aleutians) are dropped
  region_metrics.csv  the indicators the stage-fit evidence reads, by candidate: QCEW jobs and location quotients
                      (comp_naics_*), manufacturing jobs, the high-voltage network (km of >= 230 / >= 345 kV lines,
                      substations), generation and the interconnection queue (EIA-860M, LBNL), heavy-industry
                      emissions (GHGRP), the largest industrial-land cluster and Phase 1 eligible clusters (OSM)
  aiz_ratings.csv     the AIZ assessment's Phase 2 ratings, long: candidate_id, dimension_id, dimension_name, group
                      (Fit / Readiness), points (0 Low, 1 Moderate, 2 High), rating, confidence, drivers
  aiz_summary.csv     per candidate: fit_total, readiness_total, overall_fit, overall_readiness, priority_tier,
                      archetype, binding_constraint
  hv_lines.geojson    transmission lines >= 230 kV in service (EIA U.S. Energy Atlas, Electric Power Transmission
                      Lines; HIFLD-derived, public), simplified to ~1 km, with their voltage

scripts/export_explorer.py reads these with the stage-fit outputs, so the Explorer export runs from tracked files.
Rerun only when the candidate geography changes (scripts/build_geography.py).
"""
from __future__ import annotations

import json
import sqlite3
import sys
from pathlib import Path

import pandas as pd
from shapely.geometry import LineString, MultiPolygon, Polygon, mapping, shape
from shapely.geometry.polygon import orient
from shapely.ops import unary_union

sys.path.insert(0, str(Path(__file__).resolve().parent))
from common import DB_PATH, INTERIM, OUTPUTS, RAW  # noqa: E402

METRICS = [
    "people_mfg_emp", "people_mfg_lq", "people_total_emp",
    *[f"comp_naics_{c}_{k}" for c in ("325", "331", "332", "333", "335", "3344", "3353", "3359", "3361", "3363",
                                      "3364", "2211", "23821") for k in ("emp", "lq")],
    "power_tx_km_ge230kv", "power_tx_km_ge345kv", "power_substations_ge230kv", "power_substations_ge345kv",
    "power_gen_operating_mw", "power_gen_storage_mw", "power_gen_wind_solar_mw",
    "power_queue_active_storage_mw", "power_queue_active_solar_wind_mw", "power_queue_active_mw",
    "power_ind_price_mean_cents_kwh", "decarb_ghgrp_ind_chemicals_tco2e", "decarb_ghgrp_ind_metals_tco2e",
]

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
    # indicators by candidate (long -> wide), plus the Phase 1 land measures
    cm = pd.read_sql("select candidate_id, metric_id, value from candidate_metric", con)
    w = cm[cm.metric_id.isin(METRICS)].pivot_table(index="candidate_id", columns="metric_id", values="value")
    p1 = pd.read_sql("select candidate_id, largest_cluster_acres, eligible_clusters_near_hv230_n from phase1_screening", con)
    w = w.reindex(g.candidate_id).join(p1.set_index("candidate_id"))
    w.round(3).reset_index().rename(columns={"index": "candidate_id"}).to_csv(OUT / "region_metrics.csv", index=False)

    # the AIZ Phase 2 ratings (Fit and Readiness; the supplementary policy dimension is not scored in Phase 3)
    rt = pd.read_sql("select candidate_id, dimension_id, dimension_name, \"group\", points, rating, confidence, drivers "
                     "from rating where \"group\" in ('Fit', 'Readiness')", con)
    rt["dimension_name"] = rt.dimension_name.str.replace("\ufffd", "-", regex=False)
    rt.to_csv(OUT / "aiz_ratings.csv", index=False)
    sm = pd.read_sql("select candidate_id, fit_total, readiness_total, overall_fit, overall_readiness, priority_tier, "
                     "archetype, binding_constraint from candidate_comparison", con)
    sm.to_csv(OUT / "aiz_summary.csv", index=False)

    # transmission lines >= 230 kV
    lines = []
    for page in sorted((RAW / "grid_infrastructure" / "eia_atlas_tx_lines").glob("page_*.json")):
        for f in json.loads(page.read_text(encoding="utf-8"))["features"]:
            a, geo = f["attributes"], f.get("geometry") or {}
            kv = a.get("VOLTAGE")
            if not kv or kv < 230 or str(a.get("STATUS", "")).upper() != "IN SERVICE":
                continue
            for path in geo.get("paths", []):
                if len(path) < 2:
                    continue
                ls = LineString(path).simplify(0.01)
                lines.append({"type": "Feature", "properties": {"kv": int(kv)},
                              "geometry": {"type": "LineString", "coordinates": [[round(x, 3), round(y, 3)] for x, y in ls.coords]}})
    (OUT / "hv_lines.geojson").write_text(json.dumps({"type": "FeatureCollection", "features": lines}, separators=(",", ":")),
                                          encoding="utf-8")
    print(f"region metrics: {w.shape}; hv lines: {len(lines)} ({(OUT / 'hv_lines.geojson').stat().st_size // 1024} KB)")
    print(f"candidates: {len(g)}; states: {len(feats)}; "
          f"states file {(OUT / 'us_states.geojson').stat().st_size // 1024} KB")


if __name__ == "__main__":
    main()
