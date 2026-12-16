"""Export the technology x stage fit for the Explorer's "Where in the US" page (/countries/USA/places).

Reads tracked files only, so it runs anywhere (CI included):
  outputs/sector_fit/<tech>_candidate_stage.csv, <tech>_node_homes.csv, <tech>_plants.csv
  outputs/explorer_geo/candidates_geo.csv, us_states.geojson   (scripts/export_geo.py)
  config/sector_fit/<tech>.yml                                  (stage names and notes)

Writes dashboard/public/data/subnational/ (the contract is dashboard/src/subnational/contract.ts):
  manifest.json              version, provenance, credits, the hashed file names
  places.<hash>.json         technologies -> stages (US choice, counts, notes), regions (columnar), cells (one per
                             technology x stage x region, columnar), plants (columnar; grid-storage and solar-farm
                             projects are counted in cells but not listed)
  us-states.<hash>.json      state outlines (GeoJSON)
  hv-lines.<hash>.json       transmission lines >= 230 kV (GeoJSON; loaded only when the map shows them)
  aiz-drivers.<hash>.json    the AIZ ratings' drivers and confidence, by dimension (loaded when a region opens)
  deploy-plants.<hash>.json  EIA-860M battery and solar plants of the Deployment steps (columnar; loaded only when the
                             map shows them)

Run after scripts/sector_fit.py for every technology (and after each posture re-export).
"""
from __future__ import annotations

import hashlib
import json
import subprocess
from datetime import datetime, timezone
from pathlib import Path

import numpy as np
import pandas as pd
import yaml

MOD = Path(__file__).resolve().parents[1]           # subnational/
REPO = MOD.parent
OUT = REPO / "dashboard" / "public" / "data" / "subnational"
SF = MOD / "outputs" / "sector_fit"
GEO = MOD / "outputs" / "explorer_geo"
TECHS = [("batteries", "Batteries"), ("solar", "Solar"), ("electric_grid", "Electric Grid")]
LABELS = ["Established", "Emerging", "Ready", "Partial", "Site only", "Weak", "Not covered"]
VERSION = 1
# the region indicators the drawer shows (outputs/explorer_geo/region_metrics.csv), short key -> column
INDICATORS = {
    "mfg_emp": "people_mfg_emp", "mfg_lq": "people_mfg_lq",
    "tx230_km": "power_tx_km_ge230kv", "tx345_km": "power_tx_km_ge345kv",
    "subs230": "power_substations_ge230kv", "subs345": "power_substations_ge345kv",
    "gen_mw": "power_gen_operating_mw", "storage_mw": "power_gen_storage_mw", "wind_solar_mw": "power_gen_wind_solar_mw",
    "q_storage_mw": "power_queue_active_storage_mw", "q_wind_solar_mw": "power_queue_active_solar_wind_mw",
    "price_ind": "power_ind_price_mean_cents_kwh", "chem_tco2e": "decarb_ghgrp_ind_chemicals_tco2e",
    "metals_tco2e": "decarb_ghgrp_ind_metals_tco2e", "largest_cluster_ac": "largest_cluster_acres",
    "clusters_near_hv": "eligible_clusters_near_hv230_n",
}
AIZ_DIMS = [("fit_competitiveness", "Competitiveness"), ("fit_decarbonization", "Decarbonization"),
            ("fit_feasibility", "Feasibility"), ("fit_catalytic", "Catalytic"), ("fit_demonstration", "Demonstration"),
            ("rdy_people", "People"), ("rdy_property", "Property"), ("rdy_power", "Power"),
            ("rdy_permitting", "Permitting"), ("rdy_partner", "Partner")]
CREDITS = [
    "Plants: Clean Investment Monitor (Rhodium Group and MIT CEEPR); EPA Greenhouse Gas Reporting Program.",
    "Battery cell capacity: NAATBatt Lithium-Ion Battery Supply Chain Database, credit DOE / National Laboratory of "
    "the Rockies (NLR) / Alliance for Energy Innovation / NAATBatt International (region totals only).",
    "Mines and deposits: U.S. Geological Survey (active mines and mineral plants, 2003; MRDS).",
    "Generation and storage plants: EIA-860M (August 2026). Transmission lines: EIA U.S. Energy Atlas (HIFLD-derived).",
    "AIZ Fit and Readiness ratings: the AIZ Landscape Assessment national pilot (screening grade, public data).",
    "Industry specialisation: BLS QCEW. Industrial land: OpenStreetMap contributors (ODbL). Boundaries: US Census.",
]


def _num(s: pd.Series, nd: int = 1) -> list:
    return [None if pd.isna(v) else (round(float(v), nd) if nd else int(v)) for v in s]


def _str(s: pd.Series) -> list:
    return ["" if pd.isna(v) else str(v) for v in s]


def _write(obj: dict, stem: str) -> str:
    b = json.dumps(obj, separators=(",", ":"), ensure_ascii=False).encode("utf-8")
    name = f"{stem}.{hashlib.sha256(b).hexdigest()[:8]}.json"
    (OUT / name).write_bytes(b)
    return name


def main() -> None:
    OUT.mkdir(parents=True, exist_ok=True)
    for old in OUT.glob("*.json"):
        old.unlink()
    geo = pd.read_csv(GEO / "candidates_geo.csv", dtype={"county_fips": str})
    reg_idx = {c: i for i, c in enumerate(geo.candidate_id)}
    first = pd.read_csv(SF / f"{TECHS[0][0]}_candidate_stage.csv")
    tier = first.drop_duplicates("candidate_id").set_index("candidate_id")
    regions = {
        "id": geo.candidate_id.tolist(), "name": geo.candidate_name.tolist(), "state": geo.state.tolist(),
        "settlement": geo.settlement_type.tolist(), "population": _num(geo.population, 0),
        "lat": _num(geo.lat, 4), "lon": _num(geo.lon, 4),
        "tier": [("" if pd.isna(tier.priority_tier.get(c)) else tier.priority_tier.get(c)) for c in geo.candidate_id],
        "ind": {},
        "shortlisted": [bool(tier.phase1_shortlisted.get(c)) if c in tier.index else False for c in geo.candidate_id],
    }
    rm = pd.read_csv(GEO / "region_metrics.csv").set_index("candidate_id").reindex(geo.candidate_id)
    for k, col in INDICATORS.items():
        regions["ind"][k] = _num(rm[col], 2) if col in rm else [None] * len(geo)
    # the AIZ Phase 2 ratings: points (0-2) in the places file, drivers and confidence in a lazy file
    rt = pd.read_csv(GEO / "aiz_ratings.csv")
    sm = pd.read_csv(GEO / "aiz_summary.csv").set_index("candidate_id").reindex(geo.candidate_id)
    names = rt.drop_duplicates("dimension_id").set_index("dimension_id")
    wide = rt.pivot_table(index="candidate_id", columns="dimension_id", values="points").reindex(geo.candidate_id)
    aiz = {"dims": [{"id": d, "short": sh, "name": names.dimension_name.get(d, sh), "group": names.group.get(d, "")}
                    for d, sh in AIZ_DIMS],
           "points": {d: _num(wide[d], 0) for d, _ in AIZ_DIMS},
           "fit_total": _num(sm.fit_total, 0), "readiness_total": _num(sm.readiness_total, 0),
           "overall_fit": _str(sm.overall_fit), "overall_readiness": _str(sm.overall_readiness),
           "archetype": _str(sm.archetype), "binding": _str(sm.binding_constraint)}
    drv_w = rt.pivot_table(index="candidate_id", columns="dimension_id", values="drivers", aggfunc="first").reindex(geo.candidate_id)
    conf_w = rt.pivot_table(index="candidate_id", columns="dimension_id", values="confidence", aggfunc="first").reindex(geo.candidate_id)
    aiz_drivers = {"version": VERSION, "drivers": {d: _str(drv_w[d]) for d, _ in AIZ_DIMS},
                   "confidence": {d: _str(conf_w[d]) for d, _ in AIZ_DIMS}}
    techs, cells, plants = [], [], []
    posture = {}
    for ti, (tid, tname) in enumerate(TECHS):
        cfg = yaml.safe_load((MOD / "config" / "sector_fit" / f"{tid}.yml").read_text(encoding="utf-8"))
        d = pd.read_csv(SF / f"{tid}_candidate_stage.csv")
        h = pd.read_csv(SF / f"{tid}_node_homes.csv").set_index("stage")
        p = pd.read_csv(SF / f"{tid}_plants.csv") if (SF / f"{tid}_plants.csv").exists() else pd.DataFrame()
        stages = [s for s in cfg["stages"] if s.get("report") is not False]
        st_out = []
        for si, s in enumerate(stages):
            g = d[d.stage == s["id"]]
            r0 = g.iloc[0]
            hr = h.loc[s["id"]]
            st_out.append({
                "id": s["id"], "name": s["name"], "osi_stage": s["osi_stage"], "osi_node": s["osi_node"],
                "us_choice": None if pd.isna(r0.get("us_choice")) else r0["us_choice"],
                "us_variant": None if pd.isna(r0.get("us_variant")) else r0["us_variant"],
                "choice_means": "" if pd.isna(hr.choice_means) else hr.choice_means,
                "us_confidence": None if pd.isna(r0.get("us_confidence")) else r0["us_confidence"],
                "us_need": None if pd.isna(r0.get("us_need")) else round(float(r0["us_need"]), 3),
                "us_prize": None if pd.isna(r0.get("us_prize")) else round(float(r0["us_prize"]), 3),
                "us_position": None if pd.isna(r0.get("us_position")) else round(float(r0["us_position"]), 3),
                "covered": bool(r0.covered), "plant_data": bool(r0.get("plant_data", True)),
                "capacity_unit": None if pd.isna(r0.get("capacity_unit")) else r0["capacity_unit"],
                "site_bar_acres": None if pd.isna(r0.get("site_bar_acres")) else int(r0["site_bar_acres"]),
                "adjacent_rule": "" if pd.isna(r0.get("adjacent_rule")) else r0["adjacent_rule"],
                "note": " ".join(str(s.get("note", "")).split()),
                "home_gap": "" if pd.isna(hr.home_gap) else hr.home_gap,
                "naics": [str(c) for c in s.get("naics", [])],
                "signals": [{"label": x["label"], "min": x.get("min", 0)} for x in s.get("signals", [])],
                "capacity_from": s.get("capacity_from", "naatbatt" if r0.get("capacity_unit") == "GWh/yr" else None),
                "has_site": s.get("site", True) is not False,
                "counts": {lab: int((g.label == lab).sum()) for lab in LABELS if (g.label == lab).any()},
            })
            if not posture and pd.notna(r0.get("posture_bundle")):
                posture = {"bundle": r0["posture_bundle"], "commit": str(r0.get("posture_commit", ""))}
            g = g.assign(r=g.candidate_id.map(reg_idx)).dropna(subset=["r"])
            cells.append(pd.DataFrame({
                "t": ti, "s": si, "r": g.r.astype(int), "l": g.label.map({k: i for i, k in enumerate(LABELS)}),
                "e": g.evidence_score, "po": g.plants_operating_n, "pp": g.plants_pipeline_n,
                "xo": g.capex_operating_musd, "xp": g.capex_pipeline_musd,
                "go": g.capacity_operating, "gp": g.capacity_pipeline,
                "a": g.adjacent_plants_n, "si": g.specialised_industries, "ls": g.local_signals,
                "ly": g.layers_present, "lq": g.max_relevant_lq, "fs": g.fitting_sites_n,
                "fa": g.largest_fitting_site_acres, "sd": g.get("sources_differ", pd.Series(index=g.index, dtype=object)),
                "hv": g.fitting_sites_near_hv_n, "sv": g.signal_value, "nd": g.naics_detail,
                "cp": g.get("score_plants"), "cw": g.get("score_workforce"), "cn": g.get("score_neighbours"),
                "cs": g.get("score_site"), "cg": g.get("score_signal")}))
            if len(p):
                q = p[p.stage == s["id"]].drop_duplicates("point_id")
                q = q.assign(r=q.candidate_id.map(reg_idx))
                plants.append(pd.DataFrame({"t": ti, "s": si, "r": q.r, "name": q["name"], "company": q.company,
                                            "status": q.status, "o": q.status_group == "operating", "capex": q.capex_musd,
                                            "lat": q.lat, "lon": q.lon, "layer": q.layer, "source": q.source,
                                            "mwo": q.get("cap_op"), "mwp": q.get("cap_pl")}))
        techs.append({"id": tid, "name": tname, "osi_tech": cfg["osi_tech"], "stages": st_out})
    c = pd.concat(cells, ignore_index=True)
    cells_col = {
        "t": c.t.astype(int).tolist(), "s": c.s.astype(int).tolist(), "r": c.r.astype(int).tolist(),
        "l": c.l.astype(int).tolist(), "e": _num(c.e, 0), "po": _num(c.po, 0), "pp": _num(c.pp, 0),
        "xo": _num(c.xo, 0), "xp": _num(c.xp, 0), "go": _num(c.go, 1), "gp": _num(c.gp, 1), "a": _num(c.a, 0),
        "si": _str(c.si), "ls": _str(c.ls), "ly": _str(c.ly), "lq": _num(c.lq, 2), "fs": _num(c.fs, 0),
        "fa": _num(c.fa, 0), "sd": _str(c.sd), "hv": _num(c.hv, 0), "sv": _num(c.sv, 1), "nd": _str(c.nd),
        "cp": _num(c.cp, 0), "cw": _num(c.cw, 0), "cn": _num(c.cn, 0), "cs": _num(c.cs, 0), "cg": _num(c.cg, 0)}
    allp = pd.concat(plants, ignore_index=True) if plants else pd.DataFrame()
    # deployment plants (EIA-860M, ~9,000) go to their own file, loaded only when the map shows them
    dep_sel = allp.apply(lambda r: techs[int(r.t)]["stages"][int(r.s)]["id"] == "deployment", axis=1) if len(allp) else []
    dpl = allp[dep_sel] if len(allp) else allp
    pl = allp[~dep_sel] if len(allp) else allp

    def plant_cols(pl):
        return {
            "t": pl.t.astype(int).tolist(), "s": pl.s.astype(int).tolist(),
            "r": [-1 if pd.isna(v) else int(v) for v in pl.r], "name": _str(pl["name"]), "company": _str(pl.company),
            "status": _str(pl.status), "operating": [bool(v) for v in pl.o], "capex": _num(pl.capex, 0),
            "lat": _num(pl.lat, 3), "lon": _num(pl.lon, 3), "layer": _str(pl.layer), "source": _str(pl.source),
            "mwo": _num(pl.mwo, 1), "mwp": _num(pl.mwp, 1)}
    plants_col = plant_cols(pl)
    cfg0 = yaml.safe_load((MOD / "config" / "sector_fit" / f"{TECHS[0][0]}.yml").read_text(encoding="utf-8"))
    rules = {"naics_lq_min": cfg0["naics_lq_min"], "naics_min_emp": cfg0["naics_min_emp"],
             "capacity_min_for_label": cfg0.get("capacity_min_for_label", 1.0), "site_max_miles_hv": cfg0["site_max_miles_hv"]}
    places = {"version": VERSION, "labels": LABELS, "rules": rules, "techs": techs, "regions": regions, "cells": cells_col,
              "plants": plants_col, "aiz": aiz, "credits": CREDITS}
    states = json.loads((GEO / "us_states.geojson").read_text(encoding="utf-8"))
    hv = json.loads((GEO / "hv_lines.geojson").read_text(encoding="utf-8"))
    files = {"places": _write(places, "places"), "states": _write(states, "us-states"), "hv_lines": _write(hv, "hv-lines"),
             "deploy_plants": _write({"version": VERSION, "plants": plant_cols(dpl)}, "deploy-plants"),
             "aiz_drivers": _write(aiz_drivers, "aiz-drivers")}
    try:
        commit = subprocess.run(["git", "rev-parse", "--short=8", "HEAD"], cwd=REPO, capture_output=True,
                                text=True).stdout.strip()
    except OSError:
        commit = ""
    manifest = {"version": VERSION, "created": datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ"),
                "git_commit": commit, "posture": posture, "regions": len(geo), "cells": len(c),
                "plants": len(pl), "deploy_plants": len(dpl), "files": files, "credits": CREDITS}
    (OUT / "manifest.json").write_text(json.dumps(manifest, indent=2, ensure_ascii=False) + "\n", encoding="utf-8")
    sizes = {k: (OUT / v).stat().st_size // 1024 for k, v in files.items()}
    print(f"wrote {OUT}: {len(geo)} regions, {len(c)} cells, {len(pl)} plants; sizes KB {sizes}")


if __name__ == "__main__":
    main()
