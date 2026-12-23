"""Technology x supply-chain-stage fit for every US candidate geography (batteries, solar, electric grid).

Connects the Opportunity Security Indices nodes (technology x six stages, e.g. batteries:assembly) to local
clusters, and joins the US national choice for each node from the OSI posture bundle. For each candidate and
stage it reports four kinds of evidence, set in config/sector_fit/<tech>.yml:

* plants: facilities in the stage, by status (operating vs pipeline = under construction + announced; cancelled
  and retired dropped), from
    - the Clean Investment Monitor (CIM; sized by capex, as Bruegel's European Clean Tech Tracker sizes plants by
      investment where capacity is missing),
    - EPA GHGRP reporters (operating heavy-industry plants, by NAICS), and
    - USGS mines and mineral plants / deposits (data/interim/usgs_minerals.csv, scripts/fetch/usgs_minerals.py);
  plus capacity (GWh/yr) from data/interim/plant_capacity.csv (NAATBatt cell and module/pack plants, placed by
  their own coordinates; scripts/fetch/plant_capacity.py), summed per candidate and stage;
* specialisation: QCEW location quotients of the stage's industries above a jobs floor, plus optional metric
  signals (e.g. a chemical complex, queued storage);
* adjacency: plants of neighbouring stages within a stage-specific distance (10 mi for supplier-park stages,
  150 mi for regional pull), following the December 2026 co-location check;
* site: an industrial-land cluster at least as large as the clusters this stage's existing plants sit in
  (an empirical bar, written to <tech>_site_requirements.csv); distance to >= 230 kV is reported, not required.

Labels: Established (operating plant), Emerging (pipeline only), Ready (fitting site + local signal +
neighbouring-stage plants), Partial (site + one of the two), Site only, Weak; Not covered where a stage has no
plant source. A 0-100 evidence score ranks candidates within a stage (relative, screening grade).

The US choice per stage (Secure, Preserve, Catch Up, Partner, Watch, and at Deployment & Use the High / Medium /
Low deployment priority; the AIB Explorer's terms, content/vocabulary.ts CHOICE_NAME) comes
from dashboard/public/data/posture/posture-detail-USA.*.json in this repository. <tech>_node_homes.csv lists, for
each stage, the choice and the candidates best placed to host it.

Reads db/aiz_landscape.sqlite. Writes outputs/sector_fit/<tech>_candidate_stage.csv, <tech>_plants.csv,
<tech>_site_requirements.csv, <tech>_node_homes.csv and <tech>_summary.md.
"""
from __future__ import annotations

import argparse
import glob
import json
import os
import re
import sqlite3
import sys
from pathlib import Path

import numpy as np
import pandas as pd
import yaml

sys.path.insert(0, str(Path(__file__).resolve().parent))
from common import CONFIG, DB_PATH, INTERIM, OUTPUTS, ROOT, haversine_km  # noqa: E402

KM_PER_MI = 1.609344
LABELS = ["Established", "Emerging", "Ready", "Partial", "Site only", "Weak", "Not covered"]
# OSI posture bundle: the subnational module sits inside the Opportunity_Security_Indices repository
OSI_ROOT = Path(os.environ["OSI_ROOT"]) if os.environ.get("OSI_ROOT") else ROOT.parent
CHOICE = {"compete_preserve": "Preserve", "compete_catch_up": "Catch Up", "compete_partner": "Partner",
          "deploy_high": "High deployment priority", "deploy_medium": "Medium deployment priority",
          "deploy_low": "Low deployment priority"}
CHOICE_MEANS = {
    "Secure": "high fence: keep the capability at home or with trusted partners; domestic hosts matter most",
    "Preserve": "a strong position worth keeping: expand where it already is",
    "Catch Up": "a high prize with a credible pathway: build new domestic capacity",
    "Partner": "rely on trusted partners rather than duplicate at home: few domestic hosts needed",
    "High deployment priority": "at least two of the security, demand and climate cases for deploying more are strong",
    "Medium deployment priority": "one of the security, demand and climate cases is strong",
    "Low deployment priority": "none of the security, demand and climate cases is strong",
    "Watch": "low domestic priority",
    "Not assessed": "need or prize not measured",
}


def us_posture(osi_tech: str) -> pd.DataFrame:
    hits = sorted(glob.glob(str(OSI_ROOT / "dashboard" / "public" / "data" / "posture" / "posture-detail-USA.*.json")))
    if not hits:
        print(f"no US posture bundle under {OSI_ROOT}; the posture columns stay empty")
        return pd.DataFrame(columns=["stage_osi"])
    doc = json.loads(Path(hits[-1]).read_text(encoding="utf-8"))
    rows = []
    for c in doc["cells"]:
        if c["tech"] != osi_tech:
            continue
        post, var = c.get("posture"), c.get("variant") or ""
        if post == "secure":
            ch = "Secure"
        elif post == "compete":
            ch = CHOICE.get(var, "Compete")
        elif post == "deploy":
            # schema 3 (PR #422): the Deploy priority at Deployment & Use, Watch at the producing stages
            ch = CHOICE.get(var, "Watch")
        else:
            ch = "Not assessed"
        rows.append({"stage_osi": c["stage"], "us_choice": ch, "us_variant": var,
                     "us_choice_floor": var == "deploy_floor", "us_confidence": c.get("confidence"),
                     "us_need": c.get("need"), "us_prize": (c.get("prize") or {}).get("value"),
                     "us_position": c.get("cp"), "us_top_supplier": c.get("top_supplier"),
                     "posture_bundle": Path(hits[-1]).name, "posture_commit": doc.get("git_commit")})
    return pd.DataFrame(rows)


# ------------------------------------------------------------------------------------------------- plants
def _county_to_candidate(con) -> dict:
    out = {}
    for cid, fips in con.execute("select candidate_id, county_fips from geo_candidate"):
        for f in str(fips).split("|"):
            out[f] = cid
    return out


def load_plants(con, cfg: dict, cfg_dir: Path) -> pd.DataFrame:
    """Facilities assigned to the technology's layers (one row per facility x layer)."""
    keep = set(cfg["statuses"]["operating"]) | set(cfg["statuses"]["pipeline"])
    comp_layer, comp_conf = {}, {}
    if cfg.get("materials_companies"):
        comp = pd.read_csv(cfg_dir / cfg["materials_companies"])
        comp_layer, comp_conf = dict(zip(comp.company, comp.layer)), dict(zip(comp.company, comp.confidence))
    rules = cfg["layers"]
    rows = []

    def add(L, base, basis):
        rows.append({**base, "layer": L["id"], "stage": L["stage"], "layer_basis": basis})

    # CIM
    cim_rules = [L for L in rules if L.get("source", "cim") == "cim"]
    for pid, name, lat, lon, cid, attrs in con.execute(
            "select point_id, name, lat, lon, candidate_id, attrs from asset_point where layer='cim_facility'"):
        a = json.loads(attrs)
        if a.get("status") not in keep:
            continue
        tech, sub, company = a.get("technology"), str(a.get("subcategory") or ""), a.get("company")
        base = {"point_id": pid, "source": "CIM", "name": name, "company": company, "technology": tech,
                "subcategory": sub, "status": a["status"],
                "status_group": "operating" if a["status"] in cfg["statuses"]["operating"] else "pipeline",
                "capex_musd": a.get("capex_musd_2024") or 0.0, "lat": lat, "lon": lon, "candidate_id": cid}
        for L in cim_rules:
            if "materials_layer" in L:
                if tech == "Batteries" and re.search(r"\b(EAM|AAM)\b", sub) \
                        and comp_layer.get(company, "unclassified") == L["materials_layer"]:
                    add(L, base, f"company list ({comp_conf.get(company, 'not listed')})")
            elif tech == L["technology"] and re.search(L["subcategory"], sub) \
                    and (not L.get("segment") or a.get("segment") == L["segment"]):
                add(L, base, "CIM subcategory")
    # EPA GHGRP (operating heavy-industry plants)
    gh_rules = [L for L in rules if L.get("source") == "ghgrp"]
    if gh_rules:
        for pid, name, lat, lon, cid, attrs in con.execute(
                "select point_id, name, lat, lon, candidate_id, attrs from asset_point where layer='ghgrp_facility'"):
            a = json.loads(attrs)
            naics = str(int(a["naics"])) if a.get("naics") else ""
            for L in gh_rules:
                if re.match(L["naics"], naics):
                    add(L, {"point_id": pid, "source": "EPA GHGRP", "name": name, "company": None,
                            "technology": None, "subcategory": f"NAICS {naics}", "status": "Operating",
                            "status_group": "operating", "capex_musd": 0.0,
                            "tco2e": a.get("direct_emissions_tco2e"), "lat": lat, "lon": lon, "candidate_id": cid},
                        f"GHGRP NAICS {naics}")
    # USGS mines, mineral plants and deposits
    us_rules = [L for L in rules if L.get("source") == "usgs"]
    usgs = INTERIM / "usgs_minerals.csv"
    if us_rules and usgs.exists():
        u = pd.read_csv(usgs, dtype={"county_fips": str})
        c2c = _county_to_candidate(con)
        for r in u.itertuples(index=False):
            for L in us_rules:
                if re.search(L["commodity"], str(r.commodity)) and re.search(L.get("site_type", "."), str(r.site_type)):
                    st = r.status_group if r.status_group in ("operating", "pipeline", "deposit") else None
                    if st is None:
                        continue
                    add(L, {"point_id": f"usgs:{r.site_id}", "source": r.source, "name": r.name, "company": None,
                            "technology": None, "subcategory": f"{r.commodity} ({r.site_type})", "status": r.status,
                            "status_group": st, "capex_musd": 0.0, "lat": r.lat, "lon": r.lon,
                            "candidate_id": c2c.get(str(r.county_fips).zfill(5))}, f"USGS {r.source}")
    # EIA-860M generating plants (deployment): one row per plant, with its operating and planned MW
    eia_rules = [L for L in rules if L.get("source") == "eia"]
    if eia_rules:
        for pid, name, lat, lon, cid, attrs in con.execute(
                "select point_id, name, lat, lon, candidate_id, attrs from asset_point where layer='generator_plant'"):
            a = json.loads(attrs)
            tech = str(a.get("primary_technology") or "")
            op = float(a.get("operating_mw") or 0)
            pl = float(a.get("planned_mw") or 0) + float(a.get("under_construction_mw") or 0)
            if op <= 0 and pl <= 0:
                continue
            for L in eia_rules:
                if re.search(L["technology"], tech):
                    add(L, {"point_id": f"eia:{a.get('plant_id')}", "source": "EIA-860M", "name": name,
                            "company": a.get("entity_name"), "technology": tech, "subcategory": tech,
                            "status": "Operating" if op > 0 else "Planned", "status_group": "operating" if op > 0 else "pipeline",
                            "capex_musd": 0.0, "cap_op": op, "cap_pl": pl, "lat": lat, "lon": lon, "candidate_id": cid},
                        f"EIA-860M primary technology ({a.get('vintage', '')})")
    p = pd.DataFrame(rows)
    if p.empty:
        return p
    for k in ("cap_op", "cap_pl"):
        if k not in p:
            p[k] = np.nan
    p = p.drop_duplicates(["point_id", "layer"])
    unlisted = sorted(set(p.loc[p.layer_basis.str.contains("not listed"), "company"]))
    if unlisted:
        print(f"materials companies missing from {cfg.get('materials_companies')} (filed as unclassified): {unlisted}")
    return p


def site_requirements(p: pd.DataFrame, zones: pd.DataFrame, cfg: dict) -> pd.DataFrame:
    """Size of the industrial cluster each existing plant sits in, by stage -> the stage's site bar."""
    out = []
    base = p[p.status.isin(["Operating", "Under Construction"])].drop_duplicates(["point_id", "stage"]) \
        if len(p) else p
    for st in cfg["stages"]:
        if st.get("site", True) is False or st.get("covered", True) is False or st.get("report") is False:
            continue
        g = base[base.stage == st["id"]] if len(base) else base
        if st.get("site_layer") and len(base):
            g = base[(base.stage == st["id"]) & (base.layer == st["site_layer"])]
        acres = []
        for _, r in g.iterrows():
            d_km = haversine_km(r.lat, r.lon, zones.lat.values, zones.lon.values)
            edge_mi = np.clip(d_km - zones.equiv_radius_km.values, 0, None) / KM_PER_MI
            i = int(np.argmin(edge_mi))
            if edge_mi[i] <= cfg["plant_match_miles"]:
                acres.append(float(zones.acres.values[i]))
        a = pd.Series(acres, dtype=float)
        bar = float(a.quantile(cfg["site_percentile"])) if len(a) >= 5 else float(st.get("site_bar_acres", 100.0))
        out.append({"stage": st["id"], "site_layer": st.get("site_layer", "all"), "plants_operating_or_building": len(g),
                    "plants_in_mapped_cluster": len(a),
                    "cluster_acres_p25": a.quantile(0.25) if len(a) else np.nan,
                    "cluster_acres_median": a.median() if len(a) else np.nan,
                    "site_bar_acres": round(max(bar, 20.0)),
                    "bar_basis": (f"p{int(cfg['site_percentile'] * 100)} of {len(a)} plant sites"
                                  if len(a) >= 5 else f"fewer than 5 matched plants: {st.get('site_bar_acres', 100)} ac "
                                  + ("(config)" if "site_bar_acres" in st else "(Phase 1)"))})
    return pd.DataFrame(out)


def pct_rank(s: pd.Series) -> pd.Series:
    s = s.fillna(0)
    return s.rank(pct=True, method="average") * (s > 0)


def _adjacent(st: dict, default_miles: float) -> list[tuple[str, float]]:
    out = []
    for a in st.get("adjacent", []):
        out.append((a, default_miles) if isinstance(a, str) else (a["stage"], float(a.get("miles", default_miles))))
    return out


# ------------------------------------------------------------------------------------------------- main
def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("--tech", default="batteries")
    a = ap.parse_args()
    cfg_dir = CONFIG / "sector_fit"
    cfg = yaml.safe_load((cfg_dir / f"{a.tech}.yml").read_text(encoding="utf-8"))
    out_dir = OUTPUTS / "sector_fit"
    out_dir.mkdir(exist_ok=True)

    con = sqlite3.connect(DB_PATH)
    cand = pd.read_sql("select candidate_id, candidate_name, state, settlement_type, population, lat, lon "
                       "from geo_candidate", con)
    cand[["lat", "lon", "population"]] = cand[["lat", "lon", "population"]].astype(float)
    comp = pd.read_sql("select candidate_id, shortlisted, priority_tier from candidate_comparison", con)
    cand = cand.merge(comp, on="candidate_id", how="left")
    zones = pd.read_sql("select zone_id, candidate_id, lat, lon, acres, equiv_radius_km, mi_hv_230 "
                        "from industrial_zone", con)
    cm = pd.read_sql("select candidate_id, metric_id, value from candidate_metric", con)
    cmw = cm.pivot_table(index="candidate_id", columns="metric_id", values="value")
    p = load_plants(con, cfg, cfg_dir)
    # USGS deposits are a resource signal, not plants
    dep = p[p.status_group == "deposit"] if len(p) else p
    p = p[p.status_group != "deposit"] if len(p) else p
    req = site_requirements(p, zones, cfg)
    # plant capacities (NAATBatt; plant rows stay in data/interim, only candidate totals are written out)
    capt = pd.DataFrame()
    if (INTERIM / "plant_capacity.csv").exists():
        layer_stage = {L["id"]: L["stage"] for L in cfg["layers"]}
        capt = pd.read_csv(INTERIM / "plant_capacity.csv")
        # capacities belong to one technology (NAATBatt: Batteries); layer ids repeat across technologies
        # (battery cells vs solar cells), so match the technology first
        tech_col = capt["technology"] if "technology" in capt else pd.Series("Batteries", index=capt.index)
        capt = capt[(tech_col == cfg["technology"]) & capt.layer.isin(layer_stage)].assign(stage=lambda d: d.layer.map(layer_stage))
        capt = capt.dropna(subset=["candidate_id"])
    bar = dict(zip(req.stage, req.site_bar_acres))
    post = us_posture(cfg["osi_tech"])

    def metric(cid, m):
        return cmw.at[cid, m] if (cid in cmw.index and m in cmw) else np.nan

    rows = []
    clat, clon = cand.lat.values, cand.lon.values
    pu = p.drop_duplicates(["point_id", "stage"]) if len(p) else p
    for st in cfg["stages"]:
        if st.get("report") is False:
            continue
        sid = st["id"]
        sp = pu[pu.stage == sid] if len(pu) else pu
        no_plants = st.get("plant_source") == "none"   # judged on workforce, signals and site only
        covered = st.get("covered", True) is not False and (len(sp) > 0 or no_plants or (len(dep) > 0 and (dep.stage == sid).any()))
        own = (sp.groupby(["candidate_id", "status_group"])
               .agg(n=("point_id", "count"), capex=("capex_musd", "sum"))
               .unstack(fill_value=0)) if len(sp) else pd.DataFrame()
        lay = (p[p.stage == sid].groupby("candidate_id").layer.agg(lambda s: ", ".join(sorted(set(s))))
               if len(p) else pd.Series(dtype=str))
        dep_n = dep[dep.stage == sid].drop_duplicates("point_id").groupby("candidate_id").size() if len(dep) else pd.Series(dtype=int)
        cs = capt[capt.stage == sid] if len(capt) else capt
        if len(cs) and st.get("capacity_layers"):      # e.g. cells only: packs are built from cells
            cs = cs[cs.layer.isin(st["capacity_layers"])]
        cap_by = (cs.groupby(["candidate_id", "status_group"]).capacity.sum().unstack(fill_value=0)
                  if len(cs) else pd.DataFrame())
        cap_unit = cs.capacity_unit.iloc[0] if len(cs) else None
        if st.get("capacity_from") == "plants" and len(sp):   # e.g. EIA-860M megawatts at Deployment & Use
            cap_by = sp.groupby("candidate_id")[["cap_op", "cap_pl"]].sum(min_count=1).rename(
                columns={"cap_op": "operating", "cap_pl": "pipeline"})
            cap_unit = st.get("capacity_unit", "MW")
        # neighbouring-stage plants within each stage-specific distance of the candidate centroid
        adj_capex = np.zeros(len(cand))
        adj_n = np.zeros(len(cand), dtype=int)
        adj_desc = []
        for astage, miles in _adjacent(st, cfg["adjacency_miles"]):
            adj_desc.append(f"{astage} <= {miles:g} mi")
            for _, r in (pu[pu.stage == astage] if len(pu) else pu).iterrows():
                m = haversine_km(r.lat, r.lon, clat, clon) <= miles * KM_PER_MI
                adj_capex[m] += r.capex_musd
                adj_n[m] += 1
        for i, c in cand.iterrows():
            cid = c.candidate_id
            hits, mx, detail = [], 0.0, []
            for code in st.get("naics", []):
                lq, emp = metric(cid, f"comp_naics_{code}_lq"), metric(cid, f"comp_naics_{code}_emp")
                detail.append(f"{code}|{'' if pd.isna(lq) else round(float(lq), 2)}|{'' if pd.isna(emp) else int(emp)}")
                if pd.notna(lq) and pd.notna(emp) and emp >= cfg["naics_min_emp"]:
                    mx = max(mx, min(float(lq), 5.0))
                    if lq >= cfg["naics_lq_min"]:
                        hits.append(f"{code} (LQ {lq:.1f}, {emp:,.0f} jobs)")
            sig_hits, sig_val = [], np.nan
            if int(dep_n.get(cid, 0)):
                sig_hits.append(f"USGS deposits ({int(dep_n.get(cid, 0))})")
                sig_val = float(dep_n.get(cid, 0))
            for s in st.get("signals", []):
                v = metric(cid, s["metric"])
                sig_val = v if pd.isna(sig_val) else sig_val
                if pd.notna(v) and v >= s.get("min", 0) and v > 0:
                    sig_hits.append(f"{s['label']} ({v:,.0f})")
            g = lambda col, sg: float(own.at[cid, (col, sg)]) if (len(own) and cid in own.index and (col, sg) in own.columns) else 0.0  # noqa: E731
            use_site = st.get("site", True) is not False and covered
            if use_site:
                fit = zones[(zones.candidate_id == cid) & (zones.acres >= bar.get(sid, 100))]
            r = {"candidate_id": cid, "candidate_name": c.candidate_name, "state": c.state,
                 "settlement_type": c.settlement_type, "population": c.population,
                 "phase1_shortlisted": c.shortlisted, "priority_tier": c.priority_tier,
                 "technology": cfg["technology"], "stage": sid, "stage_osi": st["osi_stage"], "stage_name": st["name"],
                 "osi_node": st["osi_node"], "covered": covered, "plant_data": not no_plants,
                 "plants_operating_n": int(g("n", "operating")), "capex_operating_musd": g("capex", "operating"),
                 "plants_pipeline_n": int(g("n", "pipeline")), "capex_pipeline_musd": g("capex", "pipeline"),
                 "capacity_operating": (float(cap_by.at[cid, "operating"]) if cid in cap_by.index and "operating" in cap_by else np.nan),
                 "capacity_pipeline": (float(cap_by.at[cid, "pipeline"]) if cid in cap_by.index and "pipeline" in cap_by else np.nan),
                 "capacity_unit": cap_unit, "layers_present": lay.get(cid, ""),
                 "specialised_industries": "; ".join(hits), "local_signals": "; ".join(sig_hits),
                 "naics_detail": ";".join(detail),
                 "max_relevant_lq": mx, "signal_value": sig_val,
                 "adjacent_rule": "; ".join(adj_desc),
                 "adjacent_plants_n": int(adj_n[i]), "adjacent_capex_musd": float(adj_capex[i]),
                 "site_bar_acres": bar.get(sid, np.nan) if use_site else np.nan,
                 "fitting_sites_n": len(fit) if use_site else np.nan,
                 "largest_fitting_site_acres": (fit.acres.max() if use_site and len(fit) else np.nan),
                 "fitting_sites_near_hv_n": (int((fit.mi_hv_230 <= cfg["site_max_miles_hv"]).sum()) if use_site else np.nan)}
            for m in st.get("extra_metrics", []):
                r[m] = metric(cid, m)
            rows.append(r)
    df = pd.DataFrame(rows)

    site_ok = df.fitting_sites_n.fillna(1) > 0   # stages without a site test count as fitting
    signal_ok = (df.specialised_industries != "") | (df.local_signals != "")
    has_adj = df.adjacent_rule != ""
    adj_ok = df.adjacent_plants_n > 0
    # stages without an adjacency rule: Ready on site + signal; no Partial
    ready = site_ok & signal_ok & (adj_ok | ~has_adj)
    partial = site_ok & has_adj & (signal_ok | adj_ok)
    # NAATBatt capacity counts as plant evidence too: CIM and NAATBatt sometimes place or date a plant differently
    cmin = cfg.get("capacity_min_for_label", 1.0)   # pilot lines below this do not make a candidate Established
    cap_op = df.capacity_operating.fillna(0) >= cmin
    cap_pl = df.capacity_pipeline.fillna(0) >= cmin
    df["sources_differ"] = np.select(
        [cap_op & (df.plants_operating_n == 0), (df.plants_operating_n > 0) & df.capacity_unit.notna() & ~cap_op & cap_pl],
        ["NAATBatt operating capacity, no CIM operating plant", "CIM operating, NAATBatt pipeline only"], "")
    df["label"] = np.select(
        [~df.covered, (df.plants_operating_n > 0) | cap_op, (df.plants_pipeline_n > 0) | cap_pl,
         ready, partial, site_ok & df.fitting_sites_n.notna()],
        ["Not covered", "Established", "Emerging", "Ready", "Partial", "Site only"], "Weak")
    parts = []
    for sid, g in df.groupby("stage"):
        own_size = (g.capex_operating_musd + 0.5 * g.capex_pipeline_musd + (g.plants_operating_n + 0.5 * g.plants_pipeline_n)
                    + g.capacity_operating.fillna(0) + 0.5 * g.capacity_pipeline.fillna(0))
        comps = {"score_plants": pct_rank(np.log1p(own_size)),
                 "score_workforce": pct_rank(g.max_relevant_lq.where(g.max_relevant_lq >= 1, 0)),
                 "score_neighbours": pct_rank(np.log1p(g.adjacent_capex_musd + g.adjacent_plants_n))}
        if g.fitting_sites_n.notna().any():
            comps["score_site"] = pct_rank(g.largest_fitting_site_acres)
        if g.signal_value.notna().any():
            comps["score_signal"] = pct_rank(g.signal_value)
        part = pd.DataFrame({k: (v * 100).round(0) for k, v in comps.items()}, index=g.index)
        part["evidence_score"] = (sum(comps.values()) / len(comps) * 100).round(1)
        parts.append(part)
    df = df.join(pd.concat(parts))
    df.loc[df.label == "Not covered", "evidence_score"] = np.nan
    if len(post):
        df = df.merge(post, on="stage_osi", how="left")
    df["label_order"] = df.label.map({k: i for i, k in enumerate(LABELS)})
    df = df.sort_values(["stage", "label_order", "evidence_score"], ascending=[True, True, False]) \
        .drop(columns="label_order")
    df["rank_in_stage"] = df.groupby("stage").cumcount() + 1

    t = a.tech
    df.round({"capex_operating_musd": 1, "capex_pipeline_musd": 1, "adjacent_capex_musd": 1, "capacity_operating": 2,
              "capacity_pipeline": 2, "max_relevant_lq": 2, "largest_fitting_site_acres": 0, "us_need": 3,
              "us_prize": 3, "us_position": 3}).to_csv(out_dir / f"{t}_candidate_stage.csv", index=False)
    if len(p):
        p.round({"capex_musd": 1, "lat": 5, "lon": 5}).to_csv(out_dir / f"{t}_plants.csv", index=False)
    if len(dep):
        (dep.groupby(["candidate_id", "stage", "layer"]).size().rename("usgs_deposits_n").reset_index()
         .to_csv(out_dir / f"{t}_deposits_by_candidate.csv", index=False))
    req.round(0).to_csv(out_dir / f"{t}_site_requirements.csv", index=False)
    homes = node_homes(df, cfg)
    homes.to_csv(out_dir / f"{t}_node_homes.csv", index=False)
    summary(df, p, req, homes, cfg, out_dir / f"{t}_summary.md")
    print(df.pivot_table(index="stage", columns="label", values="candidate_id", aggfunc="count", fill_value=0)
          .reindex(index=[s["id"] for s in cfg["stages"] if s.get("report") is not False])
          .reindex(columns=[x for x in LABELS if x in set(df.label)], fill_value=0).to_string())
    print(homes[["stage", "us_choice", "established_n", "emerging_n", "ready_n", "home_gap"]].to_string(index=False))


def node_homes(df: pd.DataFrame, cfg: dict) -> pd.DataFrame:
    """Per stage: the US choice and the candidates best placed to host it."""
    out = []
    for st in cfg["stages"]:
        if st.get("report") is False:
            continue
        g = df[df.stage == st["id"]]
        ch = g.us_choice.iloc[0] if "us_choice" in g and g.us_choice.notna().any() else "Not assessed"
        cnt = g.label.value_counts()
        top = lambda lab, k: "; ".join(g[g.label == lab].head(k).candidate_name)  # noqa: E731
        est, emg, rdy = int(cnt.get("Established", 0)), int(cnt.get("Emerging", 0)), int(cnt.get("Ready", 0))
        domestic = ch in ("Secure", "Preserve", "Catch Up")
        if not g.covered.any():
            gap = "no plant data"
        elif not g.plant_data.any():
            gap = "no plant data: workforce, signals and site only"
        elif domestic and est + emg == 0 and rdy == 0:
            gap = "domestic choice, no hosts found"
        elif domestic and est == 0:
            gap = "domestic choice, no operating plant yet"
        elif ch == "Partner" and est + emg >= 10:
            gap = "Partner choice, but a sizeable domestic base exists"
        else:
            gap = ""
        out.append({"stage": st["id"], "stage_osi": st["osi_stage"], "osi_node": st["osi_node"], "us_choice": ch,
                    "us_variant": g.us_variant.iloc[0] if "us_variant" in g else None,
                    "choice_means": CHOICE_MEANS.get(ch, ""),
                    "us_confidence": g.us_confidence.iloc[0] if "us_confidence" in g else None,
                    "established_n": est, "emerging_n": emg, "ready_n": rdy,
                    "top_established": top("Established", 8), "top_emerging": top("Emerging", 8),
                    "top_ready": top("Ready", 8), "home_gap": gap})
    return pd.DataFrame(out)


def summary(df, p, req, homes, cfg, path: Path) -> None:
    order = [s["id"] for s in cfg["stages"] if s.get("report") is not False]
    counts = (df.pivot_table(index="stage", columns="label", values="candidate_id", aggfunc="count", fill_value=0)
              .reindex(index=order).reindex(columns=[x for x in LABELS if x in set(df.label)], fill_value=0))
    lines = [f"# {cfg['technology']}: technology x stage fit for US candidate geographies", "",
             "Screening grade. Labels: **Established** (operating plant in the stage), **Emerging** (under "
             "construction or announced only), **Ready** (no plant, but a fitting site, a local signal and "
             "neighbouring-stage plants), **Partial** (site plus one of the two), **Site only**, **Weak**, "
             "**Not covered** (no plant source). The evidence score (0-100) ranks candidates within a stage. "
             f"Method: scripts/sector_fit.py and docs/sector_fit.md; stage map: config/sector_fit/{cfg['file_stem']}.yml.", "",
             "## US choice and best-placed hosts", "",
             "US choice per node from the OSI posture bundle (AIB Explorer terms). Secure, Preserve and Catch Up "
             "need domestic hosts; Partner relies on trusted partners; Watch is a low domestic priority. At Deployment & Use "
             "the choice is a deployment priority (High / Medium / Low): it says nothing about where equipment is made.", "",
             homes[["stage", "us_choice", "established_n", "emerging_n", "ready_n", "top_established", "top_emerging",
                    "top_ready", "home_gap"]].to_markdown(index=False), "",
             "## Candidates by label", "", counts.reset_index().to_markdown(index=False), ""]
    if len(p):
        pu = p.drop_duplicates(["point_id", "stage"])
        plants = (pu.groupby(["stage", "source", "status_group"]).agg(n=("point_id", "count"),
                                                                        capex_bn=("capex_musd", "sum"))
                  .assign(capex_bn=lambda d: (d.capex_bn / 1000).round(1)).reset_index())
        lines += ["## Plants by stage and source", "", plants.to_markdown(index=False), ""]
        if df.capacity_unit.notna().any():
            cap = (df[df.capacity_unit.notna()].groupby(["stage", "capacity_unit"])
                   .agg(operating=("capacity_operating", "sum"), pipeline=("capacity_pipeline", "sum"),
                        candidates_operating=("capacity_operating", lambda x: int((x > 0).sum())))
                   .round(1).reset_index())
            lines += ["## Plant capacity (NAATBatt)", "",
                      "Cell and module/pack nameplate capacity from the NAATBatt Lithium-Ion Battery Supply Chain "
                      "Database. Credit: DOE / National Laboratory of the Rockies (NLR) / Alliance for Energy "
                      "Innovation / NAATBatt International. Plant-level rows are not redistributed here.", "",
                      cap.to_markdown(index=False), ""]
    lines += ["## Site bar by stage", "", req.round(0).to_markdown(index=False), ""]
    for st in cfg["stages"]:
        if st.get("report") is False:
            continue
        g = df[(df.stage == st["id"])]
        lines += [f"## {st['name']}", ""]
        if st.get("note"):
            lines += [st["note"].strip(), ""]
        if (g.label == "Not covered").all():
            continue
        top = g[g.label.isin(["Established", "Emerging", "Ready"])].head(15)
        cols = ["rank_in_stage", "candidate_name", "label", "evidence_score", "plants_operating_n", "plants_pipeline_n",
                "capex_operating_musd", "capex_pipeline_musd", "capacity_operating", "capacity_pipeline",
                "layers_present", "specialised_industries", "local_signals", "adjacent_plants_n", "priority_tier"]
        top = top[[c for c in cols if c in top and (top[c].notna().any() if top[c].dtype != object else True)]]
        lines += [top.round(1).to_markdown(index=False), ""]
    path.write_text("\n".join(lines), encoding="utf-8")


if __name__ == "__main__":
    main()
