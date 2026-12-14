"""Phase 1 screening, Phase 2 ratings and Phase 3 comparison/tiers, written into the AIZ database.

Reads candidate_metric, industrial_zone, state_context and pea_context from db/aiz_landscape.sqlite
(built by build_db.py) and config/framework.yml. Writes tables:

  phase1_screening      every candidate: eligibility flags, values and rationale, shortlist flag
  rating                candidate x dimension: points, rating, confidence, method, drivers, gaps
  candidate_comparison  Phase 3 table in the framework's layout, with tier and rank
  zone_focus            the top industrial-land clusters (zone nuclei) of each shortlisted candidate
  data_gap              dimension- and candidate-level data gaps with recommended engagement
  research_adjustment   (read if present) evidence-based rating changes from Phase 2 research

Ratings are public-data, screening-grade. Each carries a confidence capped by the dimension's
`confidence_ceiling` (framework.yml) because several criteria are stakeholder-dependent (S).
"""
from __future__ import annotations

import json
import sqlite3
import sys
from pathlib import Path

import numpy as np
import pandas as pd
import yaml

sys.path.insert(0, str(Path(__file__).resolve().parent))
from common import CONFIG, DB_PATH, INTERIM  # noqa: E402

FW = yaml.safe_load((CONFIG / "framework.yml").read_text(encoding="utf-8"))
DIMS = {d["id"]: d for d in FW["dimensions"]}
FIT = [d["id"] for d in FW["dimensions"] if d["group"] == "Fit"]
RDY = [d["id"] for d in FW["dimensions"] if d["group"] == "Readiness"]
LABEL = {0: "Low", 1: "Moderate", 2: "High"}
CONF_ORDER = ["Low", "Medium", "High"]
HI, MOD = FW["relative_cutoffs"]["high"], FW["relative_cutoffs"]["moderate"]


def cap_conf(conf: str, dim: str) -> str:
    ceil = DIMS[dim]["confidence_ceiling"] if dim in DIMS else "Medium"
    return CONF_ORDER[min(CONF_ORDER.index(conf), CONF_ORDER.index(ceil))]


class Frame:
    """Wide candidate metrics with safe access (missing metric -> all-NaN series)."""

    def __init__(self, wide: pd.DataFrame):
        self.w = wide

    def __call__(self, metric: str, fill=np.nan) -> pd.Series:
        if metric in self.w.columns:
            return pd.to_numeric(self.w[metric], errors="coerce").fillna(fill) if not pd.isna(fill) \
                else pd.to_numeric(self.w[metric], errors="coerce")
        return pd.Series(fill, index=self.w.index, dtype=float)

    def has(self, metric: str) -> bool:
        return metric in self.w.columns and self.w[metric].notna().any()


def pct(s: pd.Series, ref: pd.Index) -> pd.Series:
    """Percentile of each candidate's value within the reference set (ties averaged)."""
    s = pd.to_numeric(s, errors="coerce")
    r = s.loc[ref].dropna().sort_values()
    if r.empty:
        return pd.Series(np.nan, index=s.index)
    vals = r.values
    lo = np.searchsorted(vals, s.values, side="left")
    hi = np.searchsorted(vals, s.values, side="right")
    out = (lo + hi) / 2 / len(vals)
    return pd.Series(np.where(s.notna(), out, np.nan), index=s.index)


def composite(parts: dict[str, tuple[pd.Series, float]], ref: pd.Index):
    """Weighted mean of available component percentiles; returns index, coverage share, component pcts."""
    pcs = {k: pct(s, ref) for k, (s, w) in parts.items()}
    W = pd.DataFrame({k: w for k, (s, w) in parts.items()}, index=next(iter(pcs.values())).index)
    P = pd.DataFrame(pcs)
    avail = P.notna()
    wsum = (W * avail).sum(axis=1)
    idx = (P.fillna(0) * W).sum(axis=1) / wsum.replace(0, np.nan)
    coverage = wsum / W.iloc[0].sum()
    return idx, coverage, P


def relative_rating(idx: pd.Series, ref: pd.Index) -> pd.Series:
    p = pct(idx, ref)
    return pd.Series(np.select([p >= HI, p >= MOD], [2, 1], 0), index=idx.index).where(idx.notna(), np.nan)


def drivers_text(P: pd.DataFrame, names: dict[str, str], cid: str, k: int = 2) -> str:
    row = P.loc[cid].dropna()
    if row.empty:
        return "no component data"
    hi = row.sort_values(ascending=False).head(k)
    lo = row.sort_values().head(1)
    s = "strengths: " + ", ".join(f"{names.get(i, i)} (p{int(v * 100)})" for i, v in hi.items())
    if len(row) > k:
        s += "; weakest: " + ", ".join(f"{names.get(i, i)} (p{int(v * 100)})" for i, v in lo.items())
    return s


def load():
    con = sqlite3.connect(DB_PATH)
    cand = pd.read_sql("select * from geo_candidate", con).set_index("candidate_id")
    cm = pd.read_sql("select candidate_id, metric_id, value from candidate_metric", con)
    wide = cm.pivot_table(index="candidate_id", columns="metric_id", values="value", aggfunc="first")
    wide = wide.reindex(cand.index)
    tables = {r[0] for r in con.execute("select name from sqlite_master where type='table'")}
    zones = pd.read_sql("select * from industrial_zone", con) if "industrial_zone" in tables else pd.DataFrame()
    state = pd.read_sql("select * from state_context", con) if "state_context" in tables else pd.DataFrame()
    pea = pd.read_sql("select * from pea_context", con) if "pea_context" in tables else pd.DataFrame()
    return con, cand, Frame(wide), zones, state, pea


def state_series(state: pd.DataFrame, cand: pd.DataFrame, table: str, field: str) -> pd.Series:
    """A state-level field mapped onto candidates (by two-letter state)."""
    if state.empty:
        return pd.Series(np.nan, index=cand.index)
    d = state[(state.table == table) & (state.field == field)]
    if d.empty:
        return pd.Series(np.nan, index=cand.index)
    m = d.assign(st=d.state.str.replace("state:", "", regex=False).str.upper()).set_index("st").value
    m = m[~m.index.duplicated()]
    return pd.to_numeric(cand.state.map(m), errors="coerce")


def find_state_field(state: pd.DataFrame, patterns: list[str]) -> tuple[str, str] | None:
    if state.empty:
        return None
    pairs = state[["table", "field"]].drop_duplicates()
    for pat in patterns:
        hit = pairs[pairs.field.str.contains(pat, case=False, regex=True)]
        if len(hit):
            return hit.iloc[0].table, hit.iloc[0].field
    return None


def main() -> None:
    con, cand, M, zones, state, pea = load()
    ids = cand.index
    rows = []  # ratings

    def put(dim, cid, pts, conf, method, drivers, gaps, index=np.nan):
        rows.append({"candidate_id": cid, "dimension_id": dim, "group": DIMS[dim]["group"] if dim in DIMS else "Supplementary",
                     "dimension_name": DIMS[dim]["name"] if dim in DIMS else "Policy, Regulatory, and Financing Environment",
                     "points": None if pd.isna(pts) else int(pts), "rating": None if pd.isna(pts) else LABEL[int(pts)],
                     "confidence": cap_conf(conf, dim), "index_value": None if pd.isna(index) else round(float(index), 3),
                     "method": method, "drivers": drivers, "data_gaps": gaps, "basis": "public data (screening)"})

    # ------------------------------------------------------------ Phase 1
    p1 = FW["phase1"]
    land_ok = (M("zone_largest_cluster_acres", 0) >= p1["industrial_land"]["pilot_min_contiguous_acres"]) | \
              (M("prop_osm_industrial_acres", 0) >= p1["industrial_land"]["pilot_min_total_acres"])
    infra_ok = M("zone_clusters_eligible_near_hv230_n", 0) >= 1
    o = p1["industrial_opportunity"]["pilot_any_of"]
    opp_ok = (M("people_mfg_emp", 0) >= o["mfg_emp_min"]) | \
             ((M("people_mfg_lq", 0) >= o["mfg_lq_min"]) & (M("people_mfg_emp", 0) >= o.get("mfg_lq_with_emp_min", 0))) | \
             (M("decarb_cim_mfg_capex_musd", 0) >= o["cim_mfg_capex_musd_min"]) | \
             (M("decarb_ghgrp_industrial_tco2e", 0) >= o["ghgrp_industrial_tco2e_min"])
    short = land_ok & infra_ok & opp_ok
    scr = pd.DataFrame({
        "candidate_id": ids, "candidate_name": cand.candidate_name, "state": cand.state,
        "settlement_type": cand.settlement_type, "population": pd.to_numeric(cand.population),
        "industrial_acres_osm": M("prop_osm_industrial_acres").round(0),
        "largest_cluster_acres": M("zone_largest_cluster_acres").round(0),
        "eligible_clusters_near_hv230_n": M("zone_clusters_eligible_near_hv230_n", 0),
        "min_mi_hv230_from_eligible_cluster": M("zone_min_mi_hv230_eligible").round(2),
        "mfg_emp": M("people_mfg_emp"), "mfg_lq": M("people_mfg_lq").round(2),
        "cim_mfg_capex_musd": M("decarb_cim_mfg_capex_musd").round(0),
        "ghgrp_industrial_tco2e": M("decarb_ghgrp_industrial_tco2e").round(0),
        "pass_industrial_land": land_ok, "pass_critical_infrastructure": infra_ok,
        "pass_industrial_opportunity": opp_ok, "shortlisted": short,
    })

    def rationale(r):
        why = []
        why.append("land: " + ("pass" if r.pass_industrial_land else
                               f"fail (largest cluster {r.largest_cluster_acres if pd.notna(r.largest_cluster_acres) else 0:.0f} ac)"))
        why.append("infrastructure: " + ("pass" if r.pass_critical_infrastructure else
                                         f"fail (no >={p1['critical_infrastructure']['pilot_cluster_min_acres']} ac cluster within "
                                         f"{p1['critical_infrastructure']['pilot_max_miles']} mi of >=230 kV)"))
        why.append("opportunity: " + ("pass" if r.pass_industrial_opportunity else "fail (thin manufacturing base, "
                                                                                 "no major clean-tech or heavy-industry anchor)"))
        return "; ".join(why)
    scr["screening_rationale"] = scr.apply(rationale, axis=1)
    scr = scr.reset_index(drop=True)
    ref = scr.loc[scr.shortlisted, "candidate_id"].values
    ref = pd.Index(ref)
    print(f"Phase 1: {len(scr)} longlist, land {land_ok.sum()}, infra {infra_ok.sum()}, opp {opp_ok.sum()}, "
          f"shortlist {short.sum()}")

    # ------------------------------------------------------------ state & PEA context
    st_exec = M("feas_eig_execution_score")
    f_policy = find_state_field(state, [r"^eig_policy_intent_index$", r"policy_intent.*score", r"intent_score"])
    f_regease = find_state_field(state, [r"^eig_subpillar_permitting_rules$", r"subpillar_permitting", r"reg_ease",
                                         r"regulat.*ease", r"permit.*score",
                                         r"regulatory.*score", r"reg_friction"])
    f_nepa = find_state_field(state, [r"^has_state_nepa$", r"nepa", r"sepa", r"environmental_policy_act"])
    f_cert = find_state_field(state, [r"^certified_sites_program$", r"certified_sites", r"site_cert"])
    f_coord = find_state_field(state, [r"^coordinated_permitting$", r"one_stop", r"expedited"])
    s_policy = state_series(state, cand, *f_policy) if f_policy else pd.Series(np.nan, index=ids)
    s_regease = state_series(state, cand, *f_regease) if f_regease else pd.Series(np.nan, index=ids)
    if f_regease and "friction" in f_regease[1].lower():
        s_regease = -s_regease  # friction -> ease
    s_nepa = state_series(state, cand, *f_nepa) if f_nepa else pd.Series(np.nan, index=ids)
    s_cert = state_series(state, cand, *f_cert) if f_cert else pd.Series(np.nan, index=ids)
    s_coord = state_series(state, cand, *f_coord) if f_coord else pd.Series(np.nan, index=ids)
    print("state fields used:", f_policy, f_regease, f_nepa, f_cert, f_coord)
    states_ref = cand.loc[ref, "state"].unique() if len(ref) else cand.state.unique()
    def state_pct(s):
        per_state = s.groupby(cand.state).first()
        r = per_state.loc[[x for x in states_ref if x in per_state.index]].dropna()
        return cand.state.map(per_state.rank(pct=True) if r.empty else per_state.apply(
            lambda v: np.nan if pd.isna(v) else (r < v).mean() + (r == v).mean() / 2))
    p_policy, p_regease, p_exec = state_pct(s_policy), state_pct(s_regease), pct(st_exec, ref)

    # ------------------------------------------------------------ Fit: competitiveness
    names = {"scale": "manufacturing jobs", "spec": "manufacturing LQ", "growth": "mfg job growth 2019-24",
             "invest": "clean-mfg investment since 2022", "position": "readiness-system position (PEA)",
             "momentum": "readiness-system momentum (PEA)", "innov": "R1/R2 research universities",
             "gdp": "manufacturing GDP"}
    idx, cov, P = composite({
        "scale": (np.log1p(M("people_mfg_emp")), 0.22), "spec": (M("people_mfg_lq"), 0.13),
        "growth": (M("comp_mfg_emp_growth_2019_2024_pct").clip(-50, 100), 0.12),
        "invest": (np.log1p(M("comp_cim_announced_since_2022_capex_musd", 0)), 0.18),
        "gdp": (np.log1p(M("comp_mfg_gdp_musd")), 0.10),
        "position": (M("comp_eig_position_score"), 0.10), "momentum": (M("comp_eig_momentum_score"), 0.05),
        "innov": (M("people_research_universities_n", 0), 0.10)}, ref)
    rat = relative_rating(idx, ref)
    for cid in ids:
        conf = "High" if cov[cid] >= 0.8 else "Medium" if cov[cid] >= 0.5 else "Low"
        put("fit_competitiveness", cid, rat[cid], conf, "relative composite (national percentile among shortlist)",
            drivers_text(P, names, cid), "anchor employers, supply chains, market opportunities (R/S)", idx[cid])

    # ------------------------------------------------------------ Fit: decarbonization
    if not pea.empty and "top_sector_score" in pea:
        pmap = pea.set_index("pea_id")
        top_sector = pd.to_numeric(cand.pea_main.map(pmap.top_sector_score), errors="coerce")
        top_sector_name = cand.pea_main.map(pmap.top_sector).fillna("")
    else:
        top_sector = pd.Series(np.nan, index=ids)
        top_sector_name = pd.Series("", index=ids)
    names_d = {"cim_mfg": "clean-tech manufacturing investment", "cim_ei": "industrial decarb/clean-fuels investment",
               "ghg": "heavy-industry emissions (abatement opportunity)", "electro": "electro-industrial mfg jobs",
               "sector": "best clean-tech sector fit (PEA)"}
    idx_d, cov_d, P_d = composite({
        "cim_mfg": (np.log1p(M("decarb_cim_mfg_capex_musd", 0)), 0.30),
        "cim_ei": (np.log1p(M("decarb_cim_energy_industry_capex_musd", 0)), 0.12),
        "ghg": (np.log1p(M("decarb_ghgrp_industrial_tco2e", 0)), 0.23),
        "electro": (np.log1p(M("comp_electro_mfg_emp")), 0.20),
        "sector": (top_sector, 0.15)}, ref)
    rat_d = relative_rating(idx_d, ref)
    for cid in ids:
        conf = "High" if cov_d[cid] >= 0.8 else "Medium" if cov_d[cid] >= 0.5 else "Low"
        put("fit_decarbonization", cid, rat_d[cid], conf, "relative composite (national percentile among shortlist)",
            drivers_text(P_d, names_d, cid), "process-level abatement pathways, supplier capabilities (R/S)", idx_d[cid])

    # ------------------------------------------------------------ Readiness: People
    pe = DIMS["rdy_people"]
    emp, lq = M("people_mfg_emp"), M("people_mfg_lq")
    trades = M("people_skilled_trades_completions")
    ctc = M("people_community_colleges_n", 0)
    training_ok = (ctc >= 1) & (trades.fillna(0) >= pe["pilot_training_min_completions"])
    base_hi = (emp >= pe["pilot_high_mfg_emp"]) | ((lq >= pe["pilot_high_alt"]["mfg_lq_min"]) &
                                                   (emp >= pe["pilot_high_alt"]["mfg_emp_min"]))
    hi = base_hi & training_ok
    mod = (emp >= pe["pilot_moderate_mfg_emp"]) | ((lq >= 1.0) & (emp >= 500)) | base_hi
    pts_people = pd.Series(np.select([hi, mod], [2, 1], 0), index=ids)
    for cid in ids:
        e = emp[cid]
        dr = (f"{'n/a' if pd.isna(e) else f'{e:,.0f}'} manufacturing jobs (LQ {lq[cid]:.2f}); "
              f"{int(ctc[cid])} community/technical colleges; "
              f"{'n/a' if pd.isna(trades[cid]) else f'{trades[cid]:,.0f}'} skilled-trades awards/yr")
        gaps = "labor coalitions, apprenticeship pipelines, community priorities & opposition (S)"
        conf = "Medium" if pd.notna(e) and pd.notna(trades[cid]) else "Low"
        put("rdy_people", cid, pts_people[cid], conf, "rubric: manufacturing workforce concentration + training", dr, gaps)

    # ------------------------------------------------------------ Readiness: Property
    pr = DIMS["rdy_property"]
    served = M("zone_clusters_ge250ac_freight_utility_n", 0)
    served_big = M("zone_largest_served_cluster_acres", 0)
    big = (M("zone_largest_cluster_acres", 0) >= pr["pilot_moderate_contiguous_acres"]).astype(int)
    prop_hi = (served >= 1) & ((served >= pr.get("pilot_high_min_served_sites", 2)) |
                               (served_big >= pr.get("pilot_high_single_site_acres", 500)))
    pts_prop = pd.Series(np.select([prop_hi, big >= 1], [2, 1], 0), index=ids)
    for cid in ids:
        dr = (f"largest industrial cluster {M('zone_largest_cluster_acres', 0)[cid]:,.0f} ac; "
              f"{int(served[cid])} cluster(s) >= {pr['pilot_high_contiguous_acres']} ac with rail/port <= "
              f"{pr['pilot_freight_max_miles']} mi and >=115 kV substation <= {pr['pilot_utility_max_miles']} mi; "
              f"{int(M('zone_clusters_eligible_n', 0)[cid])} cluster(s) >= {FW['phase1']['critical_infrastructure']['pilot_cluster_min_acres']} ac; "
              f"EPA brownfield sites {M('prop_epa_brownfield_sites_n', 0)[cid]:,.0f}")
        put("rdy_property", cid, pts_prop[cid], "Medium", "rubric: large contiguous industrial land with utilities & freight",
            dr, "vacancy, ownership, site-prep and remediation cost, parcel zoning (C/S)")

    # ------------------------------------------------------------ Readiness: Power
    pw = DIMS["rdy_power"]
    price = M("power_ind_price_mean_cents_kwh")
    price_p = pct(price, M.w.index)  # national, all candidates
    phi, pmod = M("zone_clusters_power_high_n", 0), M("zone_clusters_power_moderate_n", 0)
    raw = pd.Series(np.select([phi >= 1, pmod >= 1], [2, 1], 0), index=ids).astype(float)
    hv345 = M("zone_clusters_near_hv345_n", 0) >= 1
    if not pea.empty and "execution_subpillar_interconnection" in pea:
        icx = pd.to_numeric(cand.pea_main.map(pea.set_index("pea_id").execution_subpillar_interconnection),
                            errors="coerce")
    else:
        icx = pd.Series(np.nan, index=ids)
    icx_p = pct(icx, ref)
    retired = M("power_gen_retired_since_2020_mw", 0) + M("cat_coal_planned_retirement_mw", 0)
    expensive = price_p > pw["pilot_price_downgrade_pctile"] / 100
    very_exp = price_p > 0.95
    pw_pts = (raw + np.where(hv345, 0.5, 0) + np.where(icx_p >= 2 / 3, 0.5, np.where(icx_p < 1 / 3, -0.5, 0))
              - np.where(very_exp, 1.0, np.where(expensive, 0.5, 0)))
    pts_power = pd.Series(np.select([pw_pts >= 2.5, pw_pts >= 1.0], [2, 1], 0), index=ids)
    for cid in ids:
        dmin = M("zone_min_mi_hv230_eligible")[cid]
        dr = (f"nearest >=230 kV from an eligible industrial cluster: {'n/a' if pd.isna(dmin) else f'{dmin:.1f} mi'}; "
              f"industrial price {'n/a' if pd.isna(price[cid]) else f'{price[cid]:.1f} c/kWh'} "
              f"(national p{'?' if pd.isna(price_p[cid]) else int(price_p[cid] * 100)}); "
              f"active queue {M('power_queue_active_mw', 0)[cid]:,.0f} MW; "
              f"retired capacity since 2020 {M('power_gen_retired_since_2020_mw', 0)[cid]:,.0f} MW")
        dr += (f"; >=345 kV within 3 mi: {'yes' if hv345[cid] else 'no'}; PEA interconnection execution "
               f"p{'?' if pd.isna(icx_p[cid]) else int(icx_p[cid] * 100)}")
        if expensive[cid]:
            dr += "; penalty for high industrial price"
        if pts_power[cid] == 2:
            dr += "; HIGH IS PROXIMITY-ONLY: capacity unverified (desk research downgraded 4 of 6 such ratings it checked)"
        put("rdy_power", cid, pts_power[cid], "Low" if pts_power[cid] == 2 else "Medium",
            f"points ({pw_pts[cid]:+.1f}): proximity to >=230 kV (core), 345 kV backbone, interconnection execution, "
            "price", dr,
            "substation headroom, large-load interconnection timeline and cost, utility upgrade plans (S)", pw_pts[cid])

    # ------------------------------------------------------------ Readiness: Permitting
    naa = M("permit_nonattainment_current", 0)
    sev = M("permit_nonattainment_ozone_severity", 0)
    perm = pd.Series(0.0, index=ids)
    perm += np.where(naa >= 1, -0.5, 1.0)
    perm += np.where(sev >= 3, -1.0, 0.0)
    perm += np.where(s_coord.fillna(0) >= 1, 0.5, 0) + np.where(s_cert.fillna(0) >= 1, 0.5, 0)
    perm += np.where(p_regease >= 2 / 3, 1.0, np.where(p_regease < 1 / 3, -1.0, 0.0))
    perm += np.where(s_nepa.fillna(0) >= 1, -0.5, 0)
    perm += np.where(land_ok, 0.5, 0)  # established industrial land use -> zoning likely compatible somewhere
    pts_perm = pd.Series(np.select([perm >= 2.0, perm > -0.25], [2, 1], 0), index=ids)
    for cid in ids:
        parts = [("in nonattainment" if naa[cid] >= 1 else "attainment area") +
                 (f" (ozone severity {int(sev[cid])})" if sev[cid] >= 1 else ""),
                 f"state regulatory ease p{'?' if pd.isna(p_regease[cid]) else int(p_regease[cid] * 100)}",
                 "state environmental policy act" if s_nepa.fillna(0)[cid] >= 1 else "no state mini-NEPA",
                 "state coordinated permitting" if s_coord.fillna(0)[cid] >= 1 else "",
                 "state certified-sites program" if s_cert.fillna(0)[cid] >= 1 else "",
                 f"tribal land {M('permit_tribal_land_share', 0)[cid]:.0%} of area" if M('permit_tribal_land_share', 0)[cid] > 0.05 else ""]
        put("rdy_permitting", cid, pts_perm[cid], "Low", f"points ({perm[cid]:+.1f}): air status, state regime, land use",
            "; ".join(p for p in parts if p),
            "local approval timelines, zoning at candidate sites, wetlands/floodplain/critical areas, agency openness to coordinated review (S)",
            perm[cid])

    # ------------------------------------------------------------ Readiness: Partner
    fed = M("cat_federal_hub_present", 0) + (M("cat_idp_awards_n", 0) > 0)
    edd = M("partner_edd_member", 0)
    ports = M("prop_ports_n", 0)
    gjf = M("partner_gjf_awards_n_5yr", 0)
    part = pd.Series(0.0, index=ids)
    part += np.where(p_policy >= 2 / 3, 1.0, np.where(p_policy < 1 / 3, -0.5, 0.0))
    part += np.where(p_exec >= 2 / 3, 0.5, np.where(p_exec < 1 / 3, -0.5, 0.0))
    part += np.where(fed >= 1, 1.0, 0) + np.where(edd >= 1, 0.5, 0) + np.where(ports >= 1, 0.5, 0)
    part += np.where(gjf >= 5, 0.5, 0) + np.where(s_cert.fillna(0) >= 1, 0.5, 0)
    pts_part = pd.Series(np.select([part >= 2.5, part >= 1.0], [2, 1], 0), index=ids)
    for cid in ids:
        parts = [f"state policy intent p{'?' if pd.isna(p_policy[cid]) else int(p_policy[cid] * 100)}",
                 f"state execution p{'?' if pd.isna(p_exec[cid]) else int(p_exec[cid] * 100)}",
                 "federal place-based designation/award" if fed[cid] >= 1 else "",
                 "EDD member" if edd[cid] >= 1 else "", f"{int(ports[cid])} port(s)" if ports[cid] >= 1 else "",
                 f"{int(gjf[cid])} subsidy deals (5 yr)" if gjf[cid] >= 1 else ""]
        put("rdy_partner", cid, pts_part[cid], "Low", f"points ({part[cid]:+.1f}): state commitment, regional capacity",
            "; ".join(p for p in parts if p), "identified public champion, interagency coordination, committed funds (S)",
            part[cid])

    # ------------------------------------------------------------ research adjustments feed derived dimensions
    adj_path = INTERIM / "research_adjustments.csv"
    adj_map = {}
    if adj_path.exists():
        _a = pd.read_csv(adj_path, dtype=str)
        for a in _a.itertuples():
            if a.proposed_rating in LABEL.values():
                adj_map[(a.candidate_id, a.dimension_id)] = {v: k for k, v in LABEL.items()}[a.proposed_rating]

    def override(dim, pts):
        pts = pts.copy()
        for (cid, d), v in adj_map.items():
            if d == dim and cid in pts.index:
                pts[cid] = v
        return pts

    pts_people, pts_prop, pts_power = override("rdy_people", pts_people), override("rdy_property", pts_prop), \
        override("rdy_power", pts_power)
    pts_perm, pts_part = override("rdy_permitting", pts_perm), override("rdy_partner", pts_part)

    # ------------------------------------------------------------ Fit: feasibility
    R = pd.DataFrame({"rdy_people": pts_people, "rdy_property": pts_prop, "rdy_power": pts_power,
                      "rdy_permitting": pts_perm, "rdy_partner": pts_part})
    n_low = (R == 0).sum(axis=1)
    feas_hi = (n_low == 0) & (p_exec.fillna(0.5) >= 0.5) & (pts_part >= 1)
    feas_lo = (n_low >= 2) | ((p_exec.fillna(0.5) < 0.25) & (pts_part == 0))
    pts_feas = pd.Series(np.select([feas_hi, feas_lo], [2, 0], 1), index=ids)
    for cid in ids:
        lows = [DIMS[d]["name"].split(" –")[0] for d in RDY if R.loc[cid, d] == 0]
        dr = (f"{n_low[cid]} Low readiness dimension(s){': ' + ', '.join(lows) if lows else ''}; "
              f"state execution p{'?' if pd.isna(p_exec[cid]) else int(p_exec[cid] * 100)}")
        put("fit_feasibility", cid, pts_feas[cid], "Medium", "rule: count of unresolved (Low) readiness constraints + state delivery capacity",
            dr, "local capacity, timeline/budget to clear the binding constraint (S)")

    # ------------------------------------------------------------ Fit: catalytic
    names_c = {"pipeline": "announced/under-construction clean investment", "projects": "number of clean-tech projects",
               "siteprep": "brownfield & retired-plant sites", "stack": "incentive stacking (energy community/OZ)",
               "momentum": "readiness-system momentum (PEA)"}
    infra3 = R[["rdy_property", "rdy_power", "rdy_permitting"]]
    fixable = (infra3 == 1).any(axis=1)
    all_ready = (infra3 == 2).all(axis=1)
    addl = pd.Series(np.where(all_ready, 0.0, np.where(fixable, 1.0, 0.5)), index=ids)
    names_c["additionality"] = "shared, fixable constraint (additionality)"
    idx_c, cov_c, P_c = composite({
        "pipeline": (np.log1p(M("comp_cim_pipeline_capex_musd", 0)), 0.25),
        "projects": (M("decarb_cim_mfg_n", 0) + M("comp_tracker_projects_n", 0), 0.15),
        "additionality": (addl, 0.20),
        "siteprep": (np.log1p(M("prop_osm_brownfield_acres", 0) + M("prop_epa_brownfield_sites_n", 0) * 5 +
                              M("power_gen_retired_since_2020_mw", 0)), 0.20),
        "stack": (M("cat_energy_community_msa", 0) + (M("cat_coal_closure_tracts_n", 0) > 0) +
                  (M("cat_oz_tracts_n", 0) > 0) * 0.5, 0.10),
        "momentum": (M("comp_eig_momentum_score"), 0.10)}, ref)
    pts_cat = relative_rating(idx_c, ref)
    for cid in ids:
        dr = drivers_text(P_c, names_c, cid)
        if fixable[cid]:
            dr += "; shared, fixable constraint (Moderate property/power/permitting) an AIZ could resolve"
        if all_ready[cid]:
            dr += "; property, power and permitting already High (lower additionality)"
        put("fit_catalytic", cid, pts_cat[cid], "Medium" if cov_c[cid] >= 0.6 else "Low",
            "relative composite + additionality adjustment", dr,
            "shared infrastructure needs and costs across firms, regulatory coordination opportunities (R/S)", idx_c[cid])

    # ------------------------------------------------------------ Fit: demonstration
    settle = cand.settlement_type
    energy_comm = (M("cat_energy_community_msa", 0) >= 1) | (M("cat_coal_closure_tracts_n", 0) > 0) | \
                  (M("cat_coal_retired_since_2015_mw", 0) > 0)
    near_port = M("prop_ports_n", 0) >= 1
    big_site = M("zone_largest_cluster_acres", 0) >= 250
    # archetypes, first match wins (a coal-transition label needs coal-specific evidence, not the broad
    # statistical-area energy-community flag, which covers most metros)
    coal_transition = (M("cat_coal_closure_direct_tracts_n", 0) >= 2) | (M("cat_coal_retired_since_2015_mw", 0) >= 300) | \
                      (M("cat_coal_planned_retirement_mw", 0) >= 300)
    rules = [
        ("Port & heavy-industry complex", near_port & (M("decarb_ghgrp_industrial_tco2e", 0) >= 1e6)),
        ("Large-metro advanced-manufacturing core", settle.isin(["Large metro"]) & (M("people_mfg_emp", 0) >= 50000)),
        ("Coal-transition community", coal_transition & ~settle.isin(["Large metro"])),
        ("Grid-constrained growth corridor", (M("comp_cim_pipeline_capex_musd", 0) >= 1000) & (pts_power <= 1)),
        ("Rural/small-metro large-site corridor", settle.isin(["Micropolitan", "Rural"]) & big_site),
    ]
    arche = pd.Series("Diversified industrial region", index=ids)
    assigned = pd.Series(False, index=ids)
    for label, mask in rules:
        hit = mask.fillna(False) & ~assigned
        arche[hit] = label
        assigned |= hit
    share = arche.map(arche.loc[ref].value_counts(normalize=True)).fillna(0)
    disadv = M("people_disadvantaged_pop_share")
    dis_hi = disadv >= disadv.loc[ref].median() if disadv.notna().any() else pd.Series(False, index=ids)
    demo = (np.where(share >= 0.12, 1.0, 0.5) + np.where((infra3 == 1).any(axis=1), 0.5, 0) +
            np.where(energy_comm | dis_hi.fillna(False), 0.5, 0) + np.where(pts_part >= 1, 0.5, 0) +
            np.where(settle.isin(["Metro", "Micropolitan"]), 0.5, 0.25))
    demo = pd.Series(demo, index=ids)
    pts_demo = relative_rating(demo, ref).fillna(0).astype(int)
    for cid in ids:
        dr = (f"archetype: {arche[cid]} ({share[cid]:.0%} of shortlist); "
              + ("energy-transition community; " if energy_comm[cid] else "")
              + ("above-median disadvantaged population share; " if bool(dis_hi.fillna(False)[cid]) else "")
              + f"settlement: {settle[cid]}")
        put("fit_demonstration", cid, pts_demo[cid], "Low", f"points ({demo[cid]:.1f}): transferability of archetype, "
            "common challenge, policy relevance", dr, "learning agenda, peer-region interest, replicability (R/S)", demo[cid])

    # ------------------------------------------------------------ Supplementary: policy & finance
    sup = (np.where(p_policy >= 2 / 3, 1.0, np.where(p_policy < 1 / 3, -0.5, 0)) + np.where(fed >= 1, 0.5, 0) +
           np.where(energy_comm, 0.5, 0) + np.where(M("cat_oz_tracts_n", 0) > 0, 0.5, 0) +
           np.where(p_regease >= 2 / 3, 0.5, 0))
    sup = pd.Series(sup, index=ids)
    pts_sup = pd.Series(np.select([sup >= 2.0, sup >= 0.75], [2, 1], 0), index=ids)
    for cid in ids:
        put("sup_policy_finance", cid, pts_sup[cid], "Low", f"points ({sup[cid]:.1f}); not scored in Phase 3",
            f"state policy intent p{'?' if pd.isna(p_policy[cid]) else int(p_policy[cid] * 100)}; "
            f"{'energy community; ' if energy_comm[cid] else ''}{int(M('cat_oz_tracts_n', 0)[cid])} OZ tracts",
            "state/local financing tools, utility programs (R/S)")

    rating = pd.DataFrame(rows)

    # ------------------------------------------------------------ research adjustments (Phase 2)
    adj_path = INTERIM / "research_adjustments.csv"
    rating["public_rating"] = rating["rating"]
    rating["public_points"] = rating["points"]
    if adj_path.exists():
        adj = pd.read_csv(adj_path, dtype=str)
        adj = adj[adj.proposed_rating.isin(LABEL.values())]
        for _, a in adj.iterrows():
            m = (rating.candidate_id == a.candidate_id) & (rating.dimension_id == a.dimension_id)
            if m.any():
                newp = {v: k for k, v in LABEL.items()}[a.proposed_rating]
                rating.loc[m, ["points", "rating", "basis"]] = [newp, a.proposed_rating, "public data + research (R)"]
                rating.loc[m, "drivers"] = rating.loc[m, "drivers"] + " | research: " + str(a.rationale)[:400]
                if isinstance(a.get("confidence"), str) and a.confidence in CONF_ORDER:
                    rating.loc[m, "confidence"] = cap_conf(a.confidence, a.dimension_id) \
                        if a.dimension_id in DIMS else a.confidence
        print(f"applied {len(adj)} research adjustments")

    # ------------------------------------------------------------ Phase 3
    wide = rating.pivot(index="candidate_id", columns="dimension_id", values="points")
    conf_w = rating.pivot(index="candidate_id", columns="dimension_id", values="confidence")
    fit_tot = wide[FIT].sum(axis=1)
    rdy_tot = wide[RDY].sum(axis=1)
    band = lambda t: "High" if t >= 8 else "Moderate" if t >= 4 else "Low"  # noqa: E731
    comp = pd.DataFrame(index=wide.index)
    comp["candidate_name"] = cand.candidate_name
    comp["state"] = cand.state
    comp["settlement_type"] = cand.settlement_type
    comp["population"] = pd.to_numeric(cand.population)
    for d in FIT:
        comp[d] = wide[d]
    comp["fit_total"] = fit_tot
    comp["overall_fit"] = fit_tot.apply(band)
    for d in RDY:
        comp[d] = wide[d]
    comp["readiness_total"] = rdy_tot
    comp["overall_readiness"] = rdy_tot.apply(band)
    comp["shortlisted"] = scr.set_index("candidate_id").shortlisted
    def tier(r):
        if not r.shortlisted:
            return "Not shortlisted"
        if r.overall_fit == "High" and r.overall_readiness in ("High", "Moderate"):
            return "Tier 1"
        if r.overall_fit == "Moderate" and r.overall_readiness in ("High", "Moderate"):
            return "Tier 2"
        return "Tier 3"
    comp["priority_tier"] = comp.apply(tier, axis=1)
    conf_score = conf_w[FIT + RDY].apply(lambda c: c.map({"Low": 0, "Medium": 1, "High": 2})).mean(axis=1)
    comp["overall_confidence"] = np.select([conf_score >= 1.4, conf_score >= 0.7], ["High", "Medium"], "Low")
    comp["n_low_confidence_dims"] = (conf_w[FIT + RDY] == "Low").sum(axis=1)
    comp["archetype"] = arche
    comp["binding_constraint"] = R.apply(lambda r: ", ".join(DIMS[d]["name"].split(" –")[0] for d in RDY if r[d] == 0)
                                         or ", ".join(DIMS[d]["name"].split(" –")[0] for d in RDY if r[d] == 1)
                                         or "none", axis=1)
    comp["tie_break"] = (pct(idx, ref).fillna(0) + pct(idx_d, ref).fillna(0) + pct(idx_c, ref).fillna(0)) / 3
    tier_order = {"Tier 1": 0, "Tier 2": 1, "Tier 3": 2, "Not shortlisted": 3}
    comp["_t"] = comp.priority_tier.map(tier_order)
    comp = comp.sort_values(["_t", "fit_total", "readiness_total", "tie_break"], ascending=[True, False, False, False])
    comp["rank_overall"] = np.arange(1, len(comp) + 1)
    comp["rank_in_tier"] = comp.groupby("priority_tier").cumcount() + 1
    comp = comp.drop(columns="_t").reset_index().rename(columns={"index": "candidate_id"})
    print(comp.priority_tier.value_counts().to_dict())

    # ------------------------------------------------------------ zone focus
    zf = pd.DataFrame()
    if not zones.empty:
        z = zones[zones.candidate_id.isin(ref)].copy()
        z["eligible"] = (z.acres >= FW["phase1"]["critical_infrastructure"]["pilot_cluster_min_acres"]) & \
                        (z.mi_hv_230 <= FW["phase1"]["critical_infrastructure"]["pilot_max_miles"])
        z = z.sort_values(["candidate_id", "eligible", "acres"], ascending=[True, False, False])
        zf = z.groupby("candidate_id").head(3).copy()
        zf["zone_rank"] = zf.groupby("candidate_id").cumcount() + 1

    # ------------------------------------------------------------ data gaps
    gap_rows = []
    gaps_cfg = yaml.safe_load((CONFIG / "data_gaps.yml").read_text(encoding="utf-8")) if (CONFIG / "data_gaps.yml").exists() else {"gaps": []}
    for g in gaps_cfg.get("gaps", []):
        gap_rows.append({"scope": "all candidates", "candidate_id": "", **g})
    for _, r in rating[rating.candidate_id.isin(ref) & (rating.confidence == "Low")].iterrows():
        gap_rows.append({"scope": "candidate", "candidate_id": r.candidate_id, "dimension_id": r.dimension_id,
                         "gap": f"Low-confidence rating ({r.rating}); {r.data_gaps}", "tag": "S",
                         "recommended_engagement": "", "priority": "High" if comp.set_index("candidate_id").loc[
                             r.candidate_id, "priority_tier"] == "Tier 1" else "Medium"})
    # gaps reported by the data-collection agents (data_layer__gaps.csv) and Phase 2 research (phase2_research__gaps.csv)
    for gp in sorted(INTERIM.glob("*__gaps.csv")):
        gx = pd.read_csv(gp, dtype=str).fillna("")
        for r in gx.itertuples():
            cid = getattr(r, "candidate_id", "") or ""
            gap_rows.append({"scope": "candidate" if cid else "all candidates", "candidate_id": cid,
                             "dimension_id": r.dimension_id, "gap": r.gap, "tag": getattr(r, "tag", ""),
                             "recommended_engagement": getattr(r, "recommended_engagement", "") or
                             getattr(r, "recommended_source_or_engagement", ""),
                             "priority": getattr(r, "priority", "") or ("High" if cid else "Medium"),
                             "reported_by": gp.stem.replace("__gaps", "")})
    gaps = pd.DataFrame(gap_rows)
    gaps["reported_by"] = gaps.get("reported_by", pd.Series("", index=gaps.index)).fillna("framework/assess")

    for name, df in {"phase1_screening": scr, "rating": rating, "candidate_comparison": comp,
                     "zone_focus": zf, "data_gap": gaps}.items():
        if df.empty and len(df.columns) == 0:
            con.execute(f"DROP TABLE IF EXISTS {name}")
            continue
        df.to_sql(name, con, index=False, if_exists="replace")
    con.commit()
    con.close()


if __name__ == "__main__":
    main()
