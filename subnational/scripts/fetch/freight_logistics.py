"""freight_logistics: rail mainlines (BTS/FRA North American Rail Network), USACE principal ports and
cargo docks, and BTS rail intermodal (TOFC/COFC) terminals for every county in the 50 states + DC.

Outputs (data/interim/):
  freight_logistics__county_metrics.csv   prop_* metrics, all counties (0 where none)
  freight_logistics__points.csv           layers 'rail_vertex' (~2 km along mainlines), 'port',
                                          'cargo_dock', 'intermodal_terminal'
  freight_logistics__source.json

Usage: python scripts/fetch/freight_logistics.py
"""
from __future__ import annotations

import json
import re
import sys
from pathlib import Path

import numpy as np
import pandas as pd

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
sys.path.insert(0, str(Path(__file__).resolve().parent))
from common import counties, raw_dir, write_county_metrics, write_points, write_source  # noqa: E402
from _infra_helpers import _county_index, arcgis_layer, counties_of, log, resample, seg_table  # noqa: E402

SOURCE_ID = "freight_logistics"
RAW = raw_dir(SOURCE_ID)
NARN = ("https://services.arcgis.com/xOi1kZaI0eWDREZv/arcgis/rest/services/"
        "NTAD_North_American_Rail_Network_Lines/FeatureServer/0")
NARN_FIELDS = ("OBJECTID,FRAARCID,STATEAB,STCNTYFIPS,COUNTRY,RROWNER1,RROWNER2,TRKRGHTS1,TRKRGHTS2,"
               "TRKRGHTS3,SUBDIV,PASSNGR,STRACNET,TRACKS,NET,KM")
PORTS = "https://services7.arcgis.com/n1YM8pTrFmm7L4hs/arcgis/rest/services/Principal_Ports/FeatureServer/0"
DOCKS = "https://services7.arcgis.com/n1YM8pTrFmm7L4hs/arcgis/rest/services/Docks/FeatureServer/0"
DOCK_FIELDS = ("OBJECTID,LATITUDE,LONGITUDE,LOC_DOCK,NAV_UNIT_NAME,FAC_TYPE,STATE,PORT_NAME,WTWY_NAME,"
               "OPERATORS,OWNERS,PURPOSE,RAILWAY_NOTE,COMMODITIES,DEPTH_MAX,BERTHING_TOTAL")
IMT = ("https://services.arcgis.com/xOi1kZaI0eWDREZv/arcgis/rest/services/"
       "NTAD_Intermodal_Freight_Facilities_Rail_TOFC_COFC/FeatureServer/0")
STEP_KM = 2.0
# Class I railroads (STB) as reporting marks used in NARN owner / trackage-rights fields; subsidiaries
# of CN (GTW, IC, WC, DWP, BLE, EJE) and CPKC (CPRS, SOO, DME, KCS, KCSM) are included.
CLASS1 = {"BNSF", "UP", "CSXT", "NS", "CPKC", "CPRS", "CP", "SOO", "DME", "KCS", "CN", "GTW", "IC", "WC", "DWP",
          "BLE", "EJE", "CCP"}


def esri_poly(geom):
    """Esri rings -> shapely (Multi)Polygon: clockwise rings are shells, counter-clockwise are holes."""
    from shapely.geometry import Polygon
    from shapely.ops import unary_union

    shells, holes = [], []
    for r in (geom or {}).get("rings", []):
        a = np.asarray(r, dtype=float)
        if len(a) < 4:
            continue
        x, y = a[:, 0], a[:, 1]
        signed = 0.5 * np.sum(x[:-1] * y[1:] - x[1:] * y[:-1])
        (shells if signed < 0 else holes).append(Polygon(a).buffer(0))
    if not shells:
        return None
    g = unary_union(shells)
    if holes:
        g = g.difference(unary_union(holes))
    return g


def build():
    cty = counties()
    allf = cty["county_fips"].tolist()
    metrics = {}   # metric_id -> (Series by county, unit, vintage, note)
    point_frames = []

    # ---------------------------------------------------------------- rail mainlines
    feats = arcgis_layer(NARN, RAW / "narn_mainline_us", where="NET='M' AND COUNTRY='US'", out_fields=NARN_FIELDS)
    rl = pd.DataFrame([{**f["attributes"], "fid": k, "gpaths": (f.get("geometry") or {}).get("paths") or []}
                       for k, f in enumerate(feats)])
    log(f"NARN mainline (US) arcs: {len(rl)}; attribute km {rl['KM'].sum():,.0f}")
    own_cols = ["RROWNER1", "RROWNER2", "TRKRGHTS1", "TRKRGHTS2", "TRKRGHTS3"]
    rl["class1"] = rl[own_cols].apply(lambda r: any(str(v).strip().upper() in CLASS1 for v in r if v), axis=1)
    log("top owners:", rl.groupby("RROWNER1")["KM"].sum().sort_values(ascending=False).head(15).round(0).to_dict())
    fi, la, lo, km = seg_table((r.fid, p) for r in rl.itertuples() for p in r.gpaths)
    seg = pd.DataFrame({"fid": fi.astype(int), "lat": la, "lon": lo, "km": km})
    seg["county_fips"] = counties_of(seg["lat"].to_numpy(), seg["lon"].to_numpy(), max_fallback_km=5)
    seg = seg.merge(rl[["fid", "class1", "STRACNET"]], on="fid", how="left")
    log(f"rail segments {len(seg)}; geometric km {seg['km'].sum():,.0f}; unassigned {seg['county_fips'].isna().sum()}")
    seg = seg[seg["county_fips"].notna()]
    vint_rail = "BTS NTAD North American Rail Network Lines (FRA), updated 2026-10-19"
    metrics["prop_rail_km_mainline"] = (seg.groupby("county_fips")["km"].sum(), "km", vint_rail,
                                        "km of US mainline track (NARN NET='M', all owners incl. short lines and passenger), segment-midpoint county")
    metrics["prop_rail_km_class1"] = (seg[seg["class1"]].groupby("county_fips")["km"].sum(), "km", vint_rail,
                                      "km of mainline owned by or with trackage rights for a Class I railroad (BNSF, UP, CSX, NS, CPKC, CN incl. subsidiaries)")
    vrows = []
    for r in rl.itertuples():
        n = 0
        for p in r.gpaths:
            for a, b in resample(p, STEP_KM):
                vrows.append((f"rlv_{r.FRAARCID}_{n}", a, b, r.RROWNER1, bool(r.class1), r.SUBDIV))
                n += 1
    rv = pd.DataFrame(vrows, columns=["point_id", "lat", "lon", "owner", "class1", "subdivision"])
    rv["county_fips"] = counties_of(rv["lat"].to_numpy(), rv["lon"].to_numpy(), max_fallback_km=5)
    rv = rv[rv["county_fips"].notna()].drop_duplicates(["point_id"])
    rv = rv.assign(layer="rail_vertex", name=rv["owner"].fillna("") + " mainline")
    log(f"rail_vertex points: {len(rv)}")
    point_frames.append(rv[["point_id", "layer", "name", "lat", "lon", "county_fips", "owner", "class1", "subdivision"]])

    # ---------------------------------------------------------------- principal ports (USACE, CY2023 tonnage)
    import shapely

    pf = arcgis_layer(PORTS, RAW / "usace_principal_ports", out_fields="*")
    tree, cfips, _, _ = _county_index()
    prow = []
    for f in pf:
        a = f["attributes"]
        g = esri_poly(f.get("geometry"))
        if g is None or g.is_empty:
            continue
        rp = g.representative_point()
        over = cfips[tree.query(g, predicate="intersects")]
        prow.append({"port_code": a["PORT"], "name": a["PORTNAME"], "rank": a["RANK"], "port_type": a["TYPE"],
                     "total_tons": a["TOTAL"], "domestic_tons": a["DOMESTIC"], "foreign_tons": a["FOREIGN_"],
                     "import_tons": a["IMPORTS"], "export_tons": a["EXPORTS"], "lat": rp.y, "lon": rp.x,
                     "overlap_counties": ";".join(sorted(over))})
    ports = pd.DataFrame(prow)
    ports["county_fips"] = counties_of(ports["lat"].to_numpy(), ports["lon"].to_numpy(), max_fallback_km=40)
    # if the representative point is in water, take the overlapping county nearest to it
    log(f"principal ports: {len(ports)}; outside 50 states + DC: {ports['county_fips'].isna().sum()} "
        f"({', '.join(ports.loc[ports.county_fips.isna(), 'name'].astype(str).head(8))})")
    ports = ports[ports["county_fips"].notna()].copy()
    ports = ports.assign(point_id="port_" + ports["port_code"].astype(str), layer="port")
    vint_port = "USACE Waterborne Commerce Statistics Center, Principal Ports, CY2023 tonnage"
    metrics["prop_ports_n"] = (ports.groupby("county_fips").size(), "count", vint_port,
                               "USACE principal ports (top ~150 by tonnage) whose representative point lies in the county")
    metrics["prop_port_tonnage_kt"] = (ports.groupby("county_fips")["total_tons"].sum() / 1000.0, "thousand short tons",
                                       vint_port, "CY2023 total tonnage of principal ports, credited to the county of the port's representative point (port areas can span several counties)")
    ov = ports.assign(c=ports["overlap_counties"].str.split(";")).explode("c")
    ov = ov[ov["c"].isin(allf)]
    metrics["prop_port_area_present"] = (ov.groupby("c").size().clip(upper=1), "flag", vint_port,
                                         "1 if any USACE principal-port area polygon intersects the county; aggregate with max")
    point_frames.append(ports[["point_id", "layer", "name", "lat", "lon", "county_fips", "port_code", "rank",
                               "port_type", "total_tons", "domestic_tons", "foreign_tons", "import_tons",
                               "export_tons", "overlap_counties"]])

    # ---------------------------------------------------------------- cargo docks (USACE navigation facilities)
    df = arcgis_layer(DOCKS, RAW / "usace_docks", where="FAC_TYPE='Dock'", out_fields=DOCK_FIELDS)
    dk = pd.DataFrame([f["attributes"] for f in df])
    purpose = dk["PURPOSE"].fillna("").str.lower()
    cargo = purpose.str.contains(r"receipt|shipment|cargo|handling|loading|unloading|transfer") & \
        ~purpose.str.contains(r"not used")
    rail_note = dk["RAILWAY_NOTE"].fillna("").str.lower()
    dk["rail_served"] = rail_note.ne("") & ~rail_note.str.contains(r"^none|no railway|no rail")
    log(f"USACE docks: {len(dk)}; cargo-handling by purpose: {int(cargo.sum())}; purpose missing: "
        f"{int(purpose.eq('').sum())}; rail note values (top): {rail_note.value_counts().head(5).to_dict()}")
    dk = dk[cargo].copy()
    dk["lat"], dk["lon"] = pd.to_numeric(dk["LATITUDE"]), pd.to_numeric(dk["LONGITUDE"])
    dk = dk[dk["lat"].notna()]
    dk["county_fips"] = counties_of(dk["lat"].to_numpy(), dk["lon"].to_numpy(), max_fallback_km=15)
    log(f"cargo docks outside 50 states + DC: {dk['county_fips'].isna().sum()}")
    dk = dk[dk["county_fips"].notna()]
    vint_dock = "USACE Navigation Facilities (Docks), WCSC port and waterway facilities, layer edited 2026"
    metrics["prop_cargo_docks_n"] = (dk.groupby("county_fips").size(), "count", vint_dock,
                                     "USACE dock facilities whose stated purpose is receipt/shipment/handling of cargo (incl. barge terminals on inland waterways)")
    metrics["prop_cargo_docks_rail_n"] = (dk[dk["rail_served"]].groupby("county_fips").size(), "count", vint_dock,
                                          "cargo docks with a railway connection noted in the USACE record")
    # operator text carries phone numbers; keep only the operator names
    dk["OPERATORS"] = (dk["OPERATORS"].fillna("").str.replace(r"Phone:[^|]*", "", regex=True)
                       .str.replace(r"Current Operator:\s*", "", regex=True)
                       .str.split(r"\s*\|\s*").map(lambda xs: "; ".join(dict.fromkeys(x.strip() for x in xs if x.strip()))))
    dk = dk.assign(point_id="dock_" + dk["OBJECTID"].astype(str), layer="cargo_dock",
                   name=dk["NAV_UNIT_NAME"].fillna(""))
    point_frames.append(dk.rename(columns={"PURPOSE": "purpose", "PORT_NAME": "port_name", "WTWY_NAME": "waterway",
                                           "DEPTH_MAX": "depth_max_ft", "OPERATORS": "operator"})[
        ["point_id", "layer", "name", "lat", "lon", "county_fips", "port_name", "waterway", "operator", "purpose",
         "depth_max_ft", "rail_served"]])

    # ---------------------------------------------------------------- rail intermodal terminals
    it = pd.DataFrame([f["attributes"] for f in arcgis_layer(IMT, RAW / "bts_intermodal_tofc_cofc", out_fields="*")])
    it["lat"], it["lon"] = pd.to_numeric(it["LAT"]), pd.to_numeric(it["LON"])
    it["county_fips"] = counties_of(it["lat"].to_numpy(), it["lon"].to_numpy(), max_fallback_km=5)
    it = it[it["county_fips"].notna()]
    vint_imt = "BTS NTAD Intermodal Freight Facilities - Rail TOFC/COFC, updated 2022-07"
    metrics["prop_intermodal_terminals_n"] = (it.groupby("county_fips").size(), "count", vint_imt,
                                              "rail trailer/container-on-flatcar intermodal terminals")
    it = it.assign(point_id="imt_" + it["OBJECTID"].astype(str), layer="intermodal_terminal", name=it["TERMINAL"])
    point_frames.append(it.rename(columns={"RAIL_CO": "railroad"})[["point_id", "layer", "name", "lat", "lon",
                                                                    "county_fips", "railroad"]])

    # ---------------------------------------------------------------- write
    rows = []
    for mid, (s, unit, vint, note) in metrics.items():
        s = s.reindex(allf).fillna(0)
        for f, v in s.items():
            rows.append((f, mid, round(float(v), 2), unit, vint, "P", note))
    m = pd.DataFrame(rows, columns=["county_fips", "metric_id", "value", "unit", "vintage", "tag", "notes"])
    write_county_metrics(SOURCE_ID, m)
    pts = pd.concat(point_frames, ignore_index=True)
    pts["lat"], pts["lon"] = pts["lat"].round(6), pts["lon"].round(6)
    write_points(SOURCE_ID, pts)
    stats = {k: {"counties_nonzero": int((v[0].reindex(allf).fillna(0) > 0).sum()),
                 "total": round(float(v[0].sum()), 1)} for k, v in metrics.items()}
    stats["points"] = pts["layer"].value_counts().to_dict()
    (RAW / "build_stats.json").write_text(json.dumps(stats, indent=2), encoding="utf-8")
    log(json.dumps(stats, indent=2))

    write_source(
        SOURCE_ID,
        name="Freight logistics: rail mainlines, principal ports, cargo docks and rail intermodal terminals",
        publisher="U.S. DOT Bureau of Transportation Statistics (NTAD) / Federal Railroad Administration; "
                  "U.S. Army Corps of Engineers Waterborne Commerce Statistics Center",
        url=f"{NARN} ; {PORTS} ; {DOCKS} ; {IMT}",
        license="U.S. government public domain",
        vintage=f"{vint_rail}; {vint_port}; {vint_dock}; {vint_imt}",
        tag="P",
        geography="county (50 states + DC); points for ~2 km rail mainline vertices, ports, cargo docks, intermodal terminals",
        method=(
            "Rail: NARN arcs with NET='M' (main line) and COUNTRY='US' paged via ArcGIS REST; each polyline segment "
            "assigned to the county containing its midpoint (the NARN STCNTYFIPS field still uses pre-2022 Connecticut "
            "counties, so it was not used) and km summed; Class I = owner or trackage-rights holder is a Class I "
            "reporting mark. Mainlines resampled every ~2 km into rail_vertex (for distance-to-rail from industrial land). "
            "Ports: USACE principal-port polygons (CY2023 tonnage), represented by an interior point; n and tonnage "
            "credited to that point's county (nearest county within 40 km if the point is in water); a separate flag marks "
            "every county a port area touches. Cargo docks: USACE navigation facilities with FAC_TYPE='Dock' and a "
            "stated purpose of receipt/shipment/handling of cargo. Intermodal: BTS TOFC/COFC terminal points."),
        limitations=(
            "Track presence is not service: whether a site can get rail service (a spur, switching frequency, carrier "
            "willingness, car supply) needs railroad / short-line engagement (S); industry leads, sidings and yards (NARN "
            "NET I/S/Y) are excluded from mainline km. Short lines count as mainline but Class I km is shown separately. "
            "Principal ports are only the ~150 largest by tonnage and port areas are statistical polygons that can span "
            "several counties (tonnage is credited to one county); berth availability, channel depth, terminal capacity "
            "and port-authority land are not in these files. The USACE dock purpose field is free text and missing for "
            "~28% of docks, so cargo-dock counts are lower bounds; rail-served is inferred from a free-text note. The "
            "intermodal terminal list was last updated in 2022. Highway access (Interstate interchanges, truck "
            "routes) is not included in this source."),
    )


if __name__ == "__main__":
    build()
