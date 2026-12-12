"""Export the assessment from the database: CSVs, the Excel workbook and Markdown profiles.

outputs/
  aiz_candidate_comparison.xlsx      the workbook (comparison, tiers, ratings, screening, zones, gaps, metrics, sources)
  candidate_comparison.csv           Phase 3 table, all candidates
  phase1_screening.csv               Phase 1 longlist with eligibility flags
  ratings_long.csv                   candidate x dimension ratings with drivers and confidence
  focal_zones.csv                    top industrial-land clusters per shortlisted candidate
  data_gaps_engagement.csv           data gaps and recommended engagement
  profiles/<candidate_id>.md         standardized regional opportunity profiles (Tier 1 + researched)
  priority_tiers.md                  summary of the tiers
"""
from __future__ import annotations

import json
import re
import sqlite3
import sys
from pathlib import Path

import pandas as pd
import yaml
from openpyxl import Workbook
from openpyxl.styles import Alignment, Font, PatternFill
from openpyxl.utils import get_column_letter

sys.path.insert(0, str(Path(__file__).resolve().parent))
from common import CONFIG, DB_PATH, INTERIM, OUTPUTS  # noqa: E402

FW = yaml.safe_load((CONFIG / "framework.yml").read_text(encoding="utf-8"))
DIMS = {d["id"]: d for d in FW["dimensions"]}
FIT = [d["id"] for d in FW["dimensions"] if d["group"] == "Fit"]
RDY = [d["id"] for d in FW["dimensions"] if d["group"] == "Readiness"]
SHORT = {"fit_competitiveness": "Industrial Competitiveness & Growth Potential", "fit_decarbonization": "Sector Decarbonization Potential",
         "fit_feasibility": "Implementation Feasibility", "fit_catalytic": "AIZ Catalytic Potential",
         "fit_demonstration": "Demonstration Value", "rdy_people": "People", "rdy_property": "Property",
         "rdy_power": "Power", "rdy_permitting": "Permitting", "rdy_partner": "Partner",
         "sup_policy_finance": "Policy, Regulatory & Financing Environment"}
FILL = {"High": "C6EFCE", "Moderate": "FFEB9C", "Low": "FFC7CE", "Tier 1": "63BE7B", "Tier 2": "FFD966",
        "Tier 3": "F4B183", "Not shortlisted": "D9D9D9"}
LBL = {0: "Low", 1: "Moderate", 2: "High"}


def q(con, sql):
    return pd.read_sql(sql, con)


def style_sheet(ws, df, widths=None, rating_cols=(), wrap_cols=()):
    hdr = Font(bold=True, color="FFFFFF")
    for j, c in enumerate(df.columns, 1):
        cell = ws.cell(row=1, column=j, value=c)
        cell.font = hdr
        cell.fill = PatternFill("solid", fgColor="1F3864")
        cell.alignment = Alignment(wrap_text=True, vertical="top")
    for i, row in enumerate(df.itertuples(index=False), 2):
        for j, v in enumerate(row, 1):
            if isinstance(v, float) and pd.isna(v):
                v = None
            cell = ws.cell(row=i, column=j, value=v)
            col = df.columns[j - 1]
            if col in wrap_cols:
                cell.alignment = Alignment(wrap_text=True, vertical="top")
            if col in rating_cols and isinstance(v, str):
                key = next((k for k in FILL if v.startswith(k)), None)
                if key:
                    cell.fill = PatternFill("solid", fgColor=FILL[key])
    ws.freeze_panes = "C2" if len(df.columns) > 3 else "A2"
    ws.auto_filter.ref = f"A1:{get_column_letter(len(df.columns))}{len(df) + 1}"
    for j, c in enumerate(df.columns, 1):
        w = (widths or {}).get(c)
        if w is None:
            sample = df[c].head(200).map(lambda v: 0 if v is None or (isinstance(v, float) and pd.isna(v)) else len(str(v))).astype(float)
            w = min(max(10, int(sample.quantile(0.9)) + 2 if len(sample) else 10, len(c) * 0.9), 60)
        ws.column_dimensions[get_column_letter(j)].width = w


def comparison_table(comp: pd.DataFrame, zones: pd.DataFrame) -> pd.DataFrame:
    out = pd.DataFrame({"Rank": comp.rank_overall, "Candidate ID": comp.candidate_id, "Candidate Geography": comp.candidate_name,
                        "State": comp.state})
    for d in FIT:
        out[SHORT[d]] = comp[d].map(lambda v: f"{LBL[int(v)]} ({int(v)})")
    out["OVERALL FIT"] = comp.apply(lambda r: f"{r.overall_fit} ({int(r.fit_total)}/10)", axis=1)
    for d in RDY:
        out[SHORT[d]] = comp[d].map(lambda v: f"{LBL[int(v)]} ({int(v)})")
    out["OVERALL READINESS"] = comp.apply(lambda r: f"{r.overall_readiness} ({int(r.readiness_total)}/10)", axis=1)
    out["Priority"] = comp.priority_tier
    out["Confidence"] = comp.overall_confidence
    out["Binding / weakest readiness dimension(s)"] = comp.binding_constraint
    out["Archetype"] = comp.archetype
    if not zones.empty:
        fz = zones.sort_values("zone_rank").groupby("candidate_id").apply(
            lambda g: "; ".join(f"{(p if isinstance(p, str) and p else 'cluster')} ({a:,.0f} ac, {h:.1f} mi to >=230 kV)"
                                for p, a, h in zip(g.nearest_place, g.acres, g.mi_hv_230)), include_groups=False)
        out["Focal industrial zones (OSM clusters)"] = comp.candidate_id.map(fz)
    out["Settlement"] = comp.settlement_type
    out["Population"] = comp.population
    return out


def profile_md(cid, comp_r, rat, zones, ev, metrics, eng):
    name = comp_r.candidate_name
    lines = [f"# {name}", "",
             f"`{cid}` · {comp_r.state} · {comp_r.settlement_type} · population {int(comp_r.population):,}", "",
             f"**Priority: {comp_r.priority_tier}** (rank {int(comp_r.rank_overall)}) · Fit **{comp_r.overall_fit} "
             f"({int(comp_r.fit_total)}/10)** · Readiness **{comp_r.overall_readiness} ({int(comp_r.readiness_total)}/10)** · "
             f"overall confidence {comp_r.overall_confidence}", "",
             f"Archetype: {comp_r.archetype}. Weakest readiness: {comp_r.binding_constraint}.", ""]
    summ = ev[(ev.geo_id == cid) & (ev.dimension_id == "summary")] if not ev.empty else pd.DataFrame()
    if len(summ):
        lines += ["## Summary", "", summ.iloc[0].finding, ""]
    lines += ["## Preliminary ratings", "",
              "| Component | Key findings | Opportunities / constraints | Rating | Confidence | Basis |",
              "|---|---|---|---|---|---|"]
    for d in RDY + FIT + ["sup_policy_finance"]:
        r = rat[(rat.candidate_id == cid) & (rat.dimension_id == d)]
        if r.empty:
            continue
        r = r.iloc[0]
        e = ev[(ev.geo_id == cid) & (ev.dimension_id == d)] if not ev.empty else pd.DataFrame()
        opp = "<br>".join(f"{'+' if x.direction == '+' else '−' if x.direction == '-' else '·'} {x.finding}"
                          + (f" ([source]({x.source_url}))" if isinstance(x.source_url, str) and x.source_url.startswith("http") else "")
                          for x in e.head(4).itertuples()) if len(e) else ""
        label = SHORT[d] + (" *(not scored)*" if d.startswith("sup") else "")
        lines.append(f"| {label} | {str(r.drivers).replace('|', '/')} | {opp.replace('|', '/')} | {r.rating} | {r.confidence} | {r.basis} |")
    lines.append("")
    z = zones[zones.candidate_id == cid] if not zones.empty else pd.DataFrame()
    if len(z):
        lines += ["## Focal industrial zones (Phase 1 asset mapping)", "",
                  "| Zone | Near | Named OSM sites | Acres | Largest parcel (ac) | mi to >=230 kV | mi to rail | mi to port |", "|---|---|---|---|---|---|---|---|"]
        for x in z.sort_values("zone_rank").itertuples():
            names = x.member_names if isinstance(x.member_names, str) else ''
            lines.append(f"| {x.zone_id} | {x.nearest_place or ''} | {names.replace('|', '/')} | {x.acres:,.0f} | {x.largest_parcel_acres or 0:,.0f} | "
                         f"{x.mi_hv_230:.1f} | {x.mi_rail_mainline:.1f} | {x.mi_port:.1f} |")
        lines.append("")
    fzn = ev[(ev.geo_id == cid) & (ev.dimension_id == "focal_zone")] if not ev.empty else pd.DataFrame()
    if len(fzn):
        lines += ["**Research note on focal sites:** " + fzn.iloc[0].finding, ""]
    iv = ev[(ev.geo_id == cid) & (ev.dimension_id == "intervention")] if not ev.empty else pd.DataFrame()
    if len(iv):
        lines += ["## Potential AIZ interventions", ""] + [f"- {x.finding}" for x in iv.itertuples()] + [""]
    lines += ["## Key metrics", "", "| Metric | Value |", "|---|---|"]
    for k, v in metrics.items():
        lines.append(f"| {k} | {v} |")
    lines.append("")
    g = rat[(rat.candidate_id == cid)]
    lines += ["## Data gaps and engagement", ""]
    for r in g.itertuples():
        if r.confidence == "Low" or r.dimension_id in ("rdy_power", "rdy_permitting", "rdy_partner"):
            lines.append(f"- **{SHORT[r.dimension_id]}** ({r.confidence} confidence): {r.data_gaps}")
    st = ev[(ev.geo_id == cid) & (ev.dimension_id == "stakeholder")] if not ev.empty else pd.DataFrame()
    if len(st):
        lines += ["", "**Stakeholders to engage (research):** " + "; ".join(st.finding)]
    if eng:
        lines += ["", "Serving utilities (EIA-861): " + "; ".join(eng)]
    src = ev[(ev.geo_id == cid)] if not ev.empty else pd.DataFrame()
    urls = src.dropna(subset=["source_url"]).drop_duplicates("source_url") if len(src) else src
    if len(urls):
        lines += ["", "## Sources (research)", ""] + [f"- [{x.source_name}]({x.source_url})" for x in urls.itertuples()]
    return "\n".join(lines) + "\n"


def main() -> None:
    con = sqlite3.connect(DB_PATH)
    OUTPUTS.mkdir(exist_ok=True)
    comp = q(con, "select * from candidate_comparison")
    rat = q(con, "select * from rating")
    scr = q(con, "select * from phase1_screening")
    zones = q(con, "select * from zone_focus")
    gaps = q(con, "select * from data_gap")
    metric = q(con, "select * from metric")
    tables = {r[0] for r in con.execute("select name from sqlite_master where type='table'")}
    src = q(con, "select * from source") if "source" in tables else pd.DataFrame()
    ev = q(con, "select * from evidence") if "evidence" in tables else pd.DataFrame()
    cm = q(con, "select * from candidate_metric")

    short = comp[comp.shortlisted == 1].copy()
    ct = comparison_table(short, zones)
    comp.to_csv(OUTPUTS / "candidate_comparison.csv", index=False)
    scr.to_csv(OUTPUTS / "phase1_screening.csv", index=False)
    rat.to_csv(OUTPUTS / "ratings_long.csv", index=False)
    zones.to_csv(OUTPUTS / "focal_zones.csv", index=False)
    gaps.to_csv(OUTPUTS / "data_gaps_engagement.csv", index=False)

    wb = Workbook()
    ws = wb.active
    ws.title = "README"
    counts = short.priority_tier.value_counts()
    readme = [
        ["AIZ Landscape Assessment — national pilot candidate comparison"],
        [f"Framework version {FW['version']}. Public-data, screening-grade ratings; see the Data_Gaps sheet for what needs commercial data or stakeholder engagement."],
        [""],
        ["Phase 1 longlist", f"{len(scr):,} candidate geographies (CBSA/metro division x state, plus non-metro remainders by PEA x state)"],
        ["Phase 1 shortlist", f"{int(scr.shortlisted.sum()):,} pass industrial land + >=230 kV proximity + industrial opportunity screens"],
        ["Tier 1 – Priority Pilot Candidates", int(counts.get("Tier 1", 0))],
        ["Tier 2 – Emerging Opportunities", int(counts.get("Tier 2", 0))],
        ["Tier 3 – Long-Term or Lower-Priority", int(counts.get("Tier 3", 0))],
        [""],
        ["Scoring", "Low = 0, Moderate = 1, High = 2 per submetric; Fit and Readiness each out of 10; High 8-10, Moderate 4-7, Low 0-3."],
        ["Tiers", "Tier 1 = High Fit and Moderate-to-High Readiness; Tier 2 = Moderate Fit and Moderate-to-High Readiness; Tier 3 = Low Fit or Low Readiness."],
        ["Confidence", "Capped per dimension: Permitting, Partner and Demonstration Value are Low at most from public data alone."],
        ["Basis", "'public data (screening)' or 'public data + research (R)' where Phase 2 desk research adjusted a rating."],
        ["Database", "db/aiz_landscape.sqlite holds every table; docs/methodology.md documents the method."],
    ]
    for r in readme:
        ws.append(r)
    ws["A1"].font = Font(bold=True, size=14)
    ws.column_dimensions["A"].width = 38
    ws.column_dimensions["B"].width = 120

    sheets = {
        "Candidate_Comparison": (ct, list(ct.columns[4:16]) + ["Priority"], ["Focal industrial zones (OSM clusters)"]),
        "Ratings_Detail": (rat[rat.candidate_id.isin(short.candidate_id)][
            ["candidate_id", "dimension_name", "group", "rating", "points", "confidence", "basis", "public_rating",
             "method", "drivers", "data_gaps"]].merge(comp[["candidate_id", "candidate_name", "rank_overall"]], on="candidate_id")
            .sort_values(["rank_overall", "group"]), ["rating", "public_rating"], ["drivers", "data_gaps", "method"]),
        "Phase1_Screening": (scr.sort_values(["shortlisted", "population"], ascending=[False, False]), [], ["screening_rationale"]),
        "Focal_Zones": (zones.merge(comp[["candidate_id", "candidate_name", "priority_tier", "rank_overall"]], on="candidate_id")
                        .sort_values(["rank_overall", "zone_rank"]), ["priority_tier"], []),
        "Data_Gaps": (gaps, [], ["gap", "recommended_engagement"]),
        "Metric_Dictionary": (metric, [], ["notes"]),
    }
    tiers = pd.DataFrame(FW["tiers"])[["id", "name", "rule", "description", "next_step"]]
    tiers["count (shortlist)"] = tiers.id.map(counts).fillna(0).astype(int)
    tiers["top candidates"] = tiers.id.map(lambda t: "; ".join(short[short.priority_tier == t].head(15).candidate_name))
    sheets = {"Candidate_Comparison": sheets["Candidate_Comparison"], "Priority_Tiers": (tiers, ["id"], ["description", "next_step", "top candidates"]),
              **{k: v for k, v in sheets.items() if k != "Candidate_Comparison"}}
    if not src.empty:
        sheets["Sources"] = (src, [], ["limitations", "method"])
    if not ev.empty:
        sheets["Evidence"] = (ev, [], ["finding"])
    for title, (df, rcols, wcols) in sheets.items():
        ws = wb.create_sheet(title)
        style_sheet(ws, df.reset_index(drop=True), rating_cols=rcols, wrap_cols=wcols)
    try:
        wb.save(OUTPUTS / "aiz_candidate_comparison.xlsx")
    except PermissionError:
        print("WARNING: aiz_candidate_comparison.xlsx is open in another program; close it and re-run to update "
              "the workbook (CSVs, profiles and tier summary are still written)")

    # profiles: Tier 1 plus any candidate with research evidence
    prof_dir = OUTPUTS / "profiles"
    prof_dir.mkdir(exist_ok=True)
    for old_md in prof_dir.glob('*.md'):  # profiles are regenerated each run
        old_md.unlink()
    researched = set(ev[ev.source_id == "phase2_research"].geo_id) if not ev.empty and "source_id" in ev else set()
    targets = short[(short.priority_tier == "Tier 1") | short.candidate_id.isin(researched)]
    util = pd.read_csv(INTERIM / "eia_861__utility_county.csv", dtype=str) if (INTERIM / "eia_861__utility_county.csv").exists() else pd.DataFrame()
    geo = q(con, "select county_fips, candidate_id from geo_county")
    key_metrics = {"people_mfg_emp": "Manufacturing jobs (QCEW 2024)", "people_mfg_lq": "Manufacturing LQ",
                   "comp_mfg_emp_growth_2019_2024_pct": "Mfg job growth 2019-24 (%)",
                   "decarb_cim_mfg_capex_musd": "Clean-tech mfg investment, CIM ($M)", "comp_cim_pipeline_capex_musd": "Clean investment pipeline ($M)",
                   "decarb_ghgrp_industrial_tco2e": "Heavy-industry emissions (tCO2e)", "zone_largest_cluster_acres": "Largest industrial cluster (ac)",
                   "zone_min_mi_hv230_eligible": "Min distance from an eligible (>=100 ac) cluster to >=230 kV (mi)", "power_ind_price_mean_cents_kwh": "Industrial price (c/kWh)",
                   "power_queue_active_mw": "Active interconnection queue (MW)", "people_community_colleges_n": "Community/technical colleges"}
    for r in targets.itertuples():
        mv = cm[cm.candidate_id == r.candidate_id].set_index("metric_id").value
        metrics = {lbl: (f"{mv[k]:,.1f}" if k in mv and pd.notna(mv[k]) else "n/a") for k, lbl in key_metrics.items()}
        eng = []
        if not util.empty:
            cf = geo[geo.candidate_id == r.candidate_id].county_fips
            u = util[util.county_fips.isin(cf)]
            if "ind_sales_mwh" in u:
                u = u.assign(s=pd.to_numeric(u.ind_sales_mwh, errors="coerce")).sort_values("s", ascending=False)
            eng.append(", ".join(u.utility_name.drop_duplicates().head(5)))
        (prof_dir / f"{r.candidate_id}.md").write_text(profile_md(r.candidate_id, r, rat, zones, ev, metrics, eng), encoding="utf-8")

    # tier summary
    md = ["# AIZ priority tiers — national pilot", "",
          f"{len(scr):,} candidate geographies screened; {int(scr.shortlisted.sum())} shortlisted.", ""]
    for t in FW["tiers"]:
        s = short[short.priority_tier == t["id"]]
        md += [f"## {t['id']} – {t['name']} ({len(s)})", "", f"*{t['rule']}.* {t['description']} Next step: {t['next_step']}", "",
               "| Rank | Candidate | Fit | Readiness | Weakest readiness | Archetype | Confidence |", "|---|---|---|---|---|---|---|"]
        for x in s.head(60).itertuples():
            md.append(f"| {x.rank_overall} | {x.candidate_name} | {x.overall_fit} ({int(x.fit_total)}) | "
                      f"{x.overall_readiness} ({int(x.readiness_total)}) | {x.binding_constraint} | {x.archetype} | {x.overall_confidence} |")
        if len(s) > 60:
            md.append(f"| … | {len(s) - 60} more in candidate_comparison.csv | | | | | |")
        md.append("")
    (OUTPUTS / "priority_tiers.md").write_text("\n".join(md), encoding="utf-8")
    print(f"exported: {len(short)} shortlisted, {len(targets)} profiles; tiers {counts.to_dict()}")


if __name__ == "__main__":
    main()
