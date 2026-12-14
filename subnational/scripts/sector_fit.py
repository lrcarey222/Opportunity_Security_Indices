"""Technology x supply-chain-stage fit for every US candidate geography (first technology: batteries).

Connects the Opportunity Security Indices nodes (technology x six stages, e.g. batteries:assembly) to local
clusters. For each candidate and stage it reports four kinds of evidence, set in config/sector_fit/<tech>.yml:

* plants: Clean Investment Monitor facilities in the stage, split by status as in Bruegel's European Clean Tech
  Tracker (operating vs pipeline = under construction + announced; cancelled and retired dropped), sized by
  capex because CIM has no capacity figure;
* specialisation: QCEW location quotients of the stage's industries, counted only above a jobs floor;
* adjacency: plants of neighbouring stages (suppliers and customers) within a distance of the candidate;
* site: an industrial-land cluster at least as large as the clusters this stage's existing plants sit in (an
  empirical bar, written to <tech>_site_requirements.csv); distance to >= 230 kV is reported, not required.

Each candidate x stage gets a label: Established (an operating plant), Emerging (pipeline plants only), Ready
(no plant, but a fitting site, a local signal and neighbouring-stage plants), Partial (fitting site and one of
the two), Site only, or Weak. Stages without plant data are "Not covered". A 0-100 evidence score ranks candidates within a stage;
it is relative (percentile ranks), screening grade, and not comparable across stages.

Reads db/aiz_landscape.sqlite (asset_point, industrial_zone, geo_candidate, candidate_metric,
candidate_comparison). Writes outputs/sector_fit/<tech>_candidate_stage.csv, <tech>_plants.csv,
<tech>_site_requirements.csv and <tech>_summary.md.
"""
from __future__ import annotations

import argparse
import json
import re
import sqlite3
import sys
from pathlib import Path

import numpy as np
import pandas as pd
import yaml

sys.path.insert(0, str(Path(__file__).resolve().parent))
from common import CONFIG, DB_PATH, OUTPUTS, haversine_km  # noqa: E402

KM_PER_MI = 1.609344
LABELS = ["Established", "Emerging", "Ready", "Partial", "Site only", "Weak", "Not covered"]


def load_plants(con, cfg: dict, cfg_dir: Path) -> pd.DataFrame:
    """CIM facilities assigned to the technology's layers (one row per facility x layer)."""
    comp = pd.read_csv(cfg_dir / cfg["materials_companies"])
    comp_layer = dict(zip(comp.company, comp.layer))
    comp_conf = dict(zip(comp.company, comp.confidence))
    keep = set(cfg["statuses"]["operating"]) | set(cfg["statuses"]["pipeline"])
    rows = []
    for pid, name, lat, lon, cid, attrs in con.execute(
            "select point_id, name, lat, lon, candidate_id, attrs from asset_point where layer='cim_facility'"):
        a = json.loads(attrs)
        if a.get("status") not in keep:
            continue
        tech, sub, company = a.get("technology"), str(a.get("subcategory") or ""), a.get("company")
        for L in cfg["layers"]:
            if "materials_layer" in L:
                hit = (tech == "Batteries" and re.search(r"\b(EAM|AAM)\b", sub)
                       and comp_layer.get(company, "unclassified") == L["materials_layer"])
                basis = f"company list ({comp_conf.get(company, 'not listed')})"
            else:
                hit = tech == L["technology"] and re.search(L["subcategory"], sub)
                basis = "CIM subcategory"
            if hit:
                rows.append({"point_id": pid, "name": name, "company": company, "technology": tech,
                             "subcategory": sub, "status": a["status"],
                             "status_group": "operating" if a["status"] in cfg["statuses"]["operating"] else "pipeline",
                             "capex_musd": a.get("capex_musd_2024") or 0.0, "lat": lat, "lon": lon,
                             "candidate_id": cid, "layer": L["id"], "stage": L["stage"], "layer_basis": basis})
    p = pd.DataFrame(rows).drop_duplicates(["point_id", "layer"])
    unlisted = sorted(set(p.loc[p.layer_basis.str.contains("not listed"), "company"]))
    if unlisted:
        print(f"materials companies missing from {cfg['materials_companies']} (filed as unclassified): {unlisted}")
    return p


def site_requirements(p: pd.DataFrame, zones: pd.DataFrame, cfg: dict) -> pd.DataFrame:
    """Size of the industrial cluster each existing plant sits in, by stage -> the stage's site bar."""
    zx = np.radians(zones[["lat", "lon"]].to_numpy(float))
    out = []
    base = p[p.status.isin(["Operating", "Under Construction"])].drop_duplicates(["point_id", "stage"])
    for st in cfg["stages"]:
        if st.get("site", True) is False or st.get("covered", True) is False:
            continue
        g = base[base.stage == st["id"]]
        if st.get("site_layer"):
            g = base[(base.stage == st["id"]) & (base.layer == st["site_layer"])]
        acres = []
        for _, r in g.iterrows():
            d_km = haversine_km(r.lat, r.lon, zones.lat.values, zones.lon.values)
            edge_mi = np.clip(d_km - zones.equiv_radius_km.values, 0, None) / KM_PER_MI
            i = int(np.argmin(edge_mi))
            if edge_mi[i] <= cfg["plant_match_miles"]:
                acres.append(float(zones.acres.values[i]))
        a = pd.Series(acres, dtype=float)
        bar = float(a.quantile(cfg["site_percentile"])) if len(a) >= 5 else 100.0
        out.append({"stage": st["id"], "site_layer": st.get("site_layer", "all"), "plants_operating_or_building": len(g), "plants_in_mapped_cluster": len(a),
                    "cluster_acres_p25": a.quantile(0.25) if len(a) else np.nan,
                    "cluster_acres_median": a.median() if len(a) else np.nan,
                    "site_bar_acres": round(max(bar, 20.0)),
                    "bar_basis": (f"p{int(cfg['site_percentile'] * 100)} of {len(a)} plant sites"
                                  if len(a) >= 5 else "fewer than 5 matched plants: Phase 1's 100 ac")})
    del zx
    return pd.DataFrame(out)


def pct_rank(s: pd.Series) -> pd.Series:
    s = s.fillna(0)
    return s.rank(pct=True, method="average") * (s > 0)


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
    req = site_requirements(p, zones, cfg)
    bar = dict(zip(req.stage, req.site_bar_acres))

    rows = []
    clat, clon = cand.lat.values, cand.lon.values
    adj_km = cfg["adjacency_miles"] * KM_PER_MI
    pu = p.drop_duplicates(["point_id", "stage"])
    for st in cfg["stages"]:
        sid = st["id"]
        covered = st.get("covered", True) is not False
        sp = pu[pu.stage == sid]
        own = sp.groupby(["candidate_id", "status_group"]).agg(n=("point_id", "count"), capex=("capex_musd", "sum")) \
            .unstack(fill_value=0) if len(sp) else pd.DataFrame()
        lay = p[p.stage == sid].groupby("candidate_id").layer.agg(lambda s: ", ".join(sorted(set(s))))
        # neighbouring-stage plants within adjacency_miles of each candidate centroid
        ap_ = pu[pu.stage.isin(st.get("adjacent", []))]
        adj_capex = np.zeros(len(cand))
        adj_n = np.zeros(len(cand), dtype=int)
        for _, r in ap_.iterrows():
            m = haversine_km(r.lat, r.lon, clat, clon) <= adj_km
            adj_capex[m] += r.capex_musd
            adj_n[m] += 1
        # specialisation
        spec_txt, spec_max = [], []
        for cid in cand.candidate_id:
            hits, mx = [], 0.0
            for code in st.get("naics", []):
                lq = cmw.at[cid, f"comp_naics_{code}_lq"] if cid in cmw.index and f"comp_naics_{code}_lq" in cmw else np.nan
                emp = cmw.at[cid, f"comp_naics_{code}_emp"] if cid in cmw.index and f"comp_naics_{code}_emp" in cmw else np.nan
                if pd.notna(lq) and pd.notna(emp) and emp >= cfg["naics_min_emp"]:
                    mx = max(mx, min(float(lq), 5.0))
                    if lq >= cfg["naics_lq_min"]:
                        hits.append(f"{code} (LQ {lq:.1f}, {emp:,.0f} jobs)")
            spec_txt.append("; ".join(hits))
            spec_max.append(mx)
        # site
        use_site = st.get("site", True) is not False and covered
        fit = zones[zones.acres >= bar.get(sid, 100)]
        big = fit.groupby("candidate_id").acres.agg(["max", "count"]) if use_site else pd.DataFrame(columns=["max", "count"])
        big_hv = fit[fit.mi_hv_230 <= cfg["site_max_miles_hv"]].groupby("candidate_id").size() if use_site else pd.Series(dtype=int)
        for i, c in cand.iterrows():
            cid = c.candidate_id
            g = lambda col, sg: float(own.at[cid, (col, sg)]) if (len(own) and cid in own.index and (col, sg) in own.columns) else 0.0  # noqa: E731
            r = {"candidate_id": cid, "candidate_name": c.candidate_name, "state": c.state,
                 "settlement_type": c.settlement_type, "population": c.population,
                 "phase1_shortlisted": c.shortlisted, "priority_tier": c.priority_tier,
                 "technology": cfg["technology"], "stage": sid, "stage_name": st["name"], "osi_node": st["osi_node"],
                 "covered": covered,
                 "plants_operating_n": int(g("n", "operating")), "capex_operating_musd": g("capex", "operating"),
                 "plants_pipeline_n": int(g("n", "pipeline")), "capex_pipeline_musd": g("capex", "pipeline"),
                 "layers_present": lay.get(cid, ""),
                 "specialised_industries": spec_txt[i], "max_relevant_lq": spec_max[i],
                 "adjacent_plants_n": int(adj_n[i]), "adjacent_capex_musd": float(adj_capex[i]),
                 "site_bar_acres": bar.get(sid, np.nan) if use_site else np.nan,
                 "fitting_sites_n": int(big["count"].get(cid, 0)) if use_site else np.nan,
                 "largest_fitting_site_acres": big["max"].get(cid, np.nan) if use_site else np.nan,
                 "fitting_sites_near_hv_n": int(big_hv.get(cid, 0)) if use_site else np.nan,
                 "signal_metric_value": (cmw.at[cid, st["signal_metric"]] if st.get("signal_metric") and cid in cmw.index
                                         and st["signal_metric"] in cmw else np.nan)}
            for m in st.get("extra_metrics", []):
                r[m] = cmw.at[cid, m] if (cid in cmw.index and m in cmw) else np.nan
            rows.append(r)
    df = pd.DataFrame(rows)

    site_ok = df.fitting_sites_n.fillna(1) > 0   # stages without a site test count as fitting
    signal_ok = (df.specialised_industries != "") | (df.signal_metric_value.fillna(0) > 0)
    adj_ok = df.adjacent_plants_n > 0
    df["label"] = np.select(
        [~df.covered & (df.plants_operating_n + df.plants_pipeline_n == 0),
         df.plants_operating_n > 0, df.plants_pipeline_n > 0,
         site_ok & signal_ok & adj_ok, site_ok & (signal_ok | adj_ok), site_ok & df.fitting_sites_n.notna()],
        ["Not covered", "Established", "Emerging", "Ready", "Partial", "Site only"], "Weak")
    # relative evidence score within stage
    parts = []
    for sid, g in df.groupby("stage"):
        own_capex = g.capex_operating_musd + 0.5 * g.capex_pipeline_musd
        comps = [pct_rank(np.log1p(own_capex)), pct_rank(g.max_relevant_lq.where(g.max_relevant_lq >= 1, 0)),
                 pct_rank(np.log1p(g.adjacent_capex_musd))]
        if g.fitting_sites_n.notna().any():
            comps.append(pct_rank(g.largest_fitting_site_acres))
        if g.signal_metric_value.notna().any():
            comps.append(pct_rank(g.signal_metric_value))
        parts.append((sum(comps) / len(comps) * 100).round(1).rename("evidence_score"))
    df = df.join(pd.concat(parts))
    df["label_order"] = df.label.map({k: i for i, k in enumerate(LABELS)})
    df = df.sort_values(["stage", "label_order", "evidence_score"], ascending=[True, True, False]) \
        .drop(columns="label_order")
    df["rank_in_stage"] = df.groupby("stage").cumcount() + 1

    t = a.tech
    df.round({"capex_operating_musd": 1, "capex_pipeline_musd": 1, "adjacent_capex_musd": 1,
              "max_relevant_lq": 2, "largest_fitting_site_acres": 0}).to_csv(out_dir / f"{t}_candidate_stage.csv", index=False)
    p.round({"capex_musd": 1, "lat": 5, "lon": 5}).to_csv(out_dir / f"{t}_plants.csv", index=False)
    req.round(0).to_csv(out_dir / f"{t}_site_requirements.csv", index=False)
    summary(df, p, req, cfg, out_dir / f"{t}_summary.md")
    print(df.pivot_table(index="stage", columns="label", values="candidate_id", aggfunc="count", fill_value=0)
          .reindex(columns=[x for x in LABELS if x in set(df.label)]).to_string())


def summary(df: pd.DataFrame, p: pd.DataFrame, req: pd.DataFrame, cfg: dict, path: Path) -> None:
    order = [s["id"] for s in cfg["stages"]]
    counts = (df.pivot_table(index="stage", columns="label", values="candidate_id", aggfunc="count", fill_value=0)
              .reindex(index=order).reindex(columns=[x for x in LABELS if x in set(df.label)], fill_value=0))
    pu = p.drop_duplicates(["point_id", "stage"])
    plants = (pu.groupby(["stage", "status_group"]).agg(n=("point_id", "count"), capex_bn=("capex_musd", "sum"))
              .assign(capex_bn=lambda d: (d.capex_bn / 1000).round(1)).unstack(fill_value=0).reindex(order))
    plants.columns = [f"{a}_{b}" for a, b in plants.columns]
    lines = [f"# {cfg['technology']}: technology x stage fit for US candidate geographies", "",
             "Screening grade. Labels: **Established** (operating plant in the stage), **Emerging** (under "
             "construction or announced only), **Ready** (no plant, but a fitting site, a local signal - a "
             "specialised industry or, for storage, queued projects - and neighbouring-stage plants within "
             f"{cfg['adjacency_miles']} miles), **Partial** (site plus one of the two), **Site only**, **Weak**. The evidence score (0-100) is a relative rank "
             "within a stage. Method: scripts/sector_fit.py; stage map: config/sector_fit/"
             f"{cfg['technology'].lower()}.yml.", "",
             "## Candidates by label", "", counts.reset_index().to_markdown(index=False), "",
             "## Plants by stage (CIM, 2024 USD)", "", plants.reset_index().to_markdown(index=False), "",
             "## Site bar by stage", "", req.round(0).to_markdown(index=False), ""]
    for st in cfg["stages"]:
        g = df[(df.stage == st["id"])]
        lines += [f"## {st['name']}", ""]
        if st.get("note"):
            lines += [st["note"].strip(), ""]
        if (g.label == "Not covered").all():
            continue
        top = g[g.label.isin(["Established", "Emerging", "Ready"])].head(15)
        cols = ["rank_in_stage", "candidate_name", "label", "evidence_score", "plants_operating_n", "plants_pipeline_n",
                "capex_operating_musd", "capex_pipeline_musd", "layers_present", "specialised_industries",
                "adjacent_plants_n", "priority_tier"]
        lines += [top[cols].round(1).to_markdown(index=False), ""]
    path.write_text("\n".join(lines), encoding="utf-8")


if __name__ == "__main__":
    main()
