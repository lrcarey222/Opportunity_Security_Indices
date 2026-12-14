"""State policy, incentives and legislation from the Electro-Industrial readiness system (read in place).

Writes data/interim/state_policy__state.csv (one row per state + DC) for 'Proactive State Partner'
and 'Policy, Regulatory & Financing Environment', plus county aggregates of Good Jobs First
subsidy awards (licensed source -> tag C, aggregates only) and state evidence rows.

Inputs (../Electro-Industrial-Geos):
  outputs/policy_intent.csv               readiness-system policy-intent sub-index (v1.1.0)
  outputs/incentives_by_sector_year.csv   electro-industrial subsidies by state/sector/year
  data/raw/Good Jobs First/gjf_complete.csv  subsidy awards (licensed; aggregated here)
  data/raw/climate_leg.csv                state climate/energy bills (Quorum-style export; licensed)
  data/raw/50 State Gap Analysis.xlsx     SPOT-style state clean-energy policy checklist
  data/policy/grease_policies.csv         GREASE inventory (currently empty -> recorded as gap)
Run: python scripts/fetch/state_policy.py
"""
from __future__ import annotations

import sys
import warnings
from pathlib import Path

import numpy as np
import pandas as pd

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
sys.path.insert(0, str(Path(__file__).resolve().parent))
from common import EIG, INTERIM, write_county_metrics, write_evidence, write_source  # noqa: E402
from _partner_helpers import counties  # noqa: E402

warnings.filterwarnings("ignore")
SID = "state_policy"

STATE_NAMES = {
    "Alabama": "AL", "Alaska": "AK", "Arizona": "AZ", "Arkansas": "AR", "California": "CA", "Colorado": "CO",
    "Connecticut": "CT", "Delaware": "DE", "District of Columbia": "DC", "Florida": "FL", "Georgia": "GA",
    "Hawaii": "HI", "Idaho": "ID", "Illinois": "IL", "Indiana": "IN", "Iowa": "IA", "Kansas": "KS",
    "Kentucky": "KY", "Louisiana": "LA", "Maine": "ME", "Maryland": "MD", "Massachusetts": "MA",
    "Michigan": "MI", "Minnesota": "MN", "Mississippi": "MS", "Missouri": "MO", "Montana": "MT",
    "Nebraska": "NE", "Nevada": "NV", "New Hampshire": "NH", "New Jersey": "NJ", "New Mexico": "NM",
    "New York": "NY", "North Carolina": "NC", "North Dakota": "ND", "Ohio": "OH", "Oklahoma": "OK",
    "Oregon": "OR", "Pennsylvania": "PA", "Rhode Island": "RI", "South Carolina": "SC", "South Dakota": "SD",
    "Tennessee": "TN", "Texas": "TX", "Utah": "UT", "Vermont": "VT", "Virginia": "VA", "Washington": "WA",
    "West Virginia": "WV", "Wisconsin": "WI", "Wyoming": "WY",
}

# 50 State Gap Analysis: section header -> (column, first question answered "Yes" means policy exists)
GAP_FLAGS = {
    "Renewable Portfolio Standard": "gap_rps",
    "Energy Efficiency Resource Standard": "gap_eers",
    "Combined Heat and Power": "gap_chp_policy",
    "Commercial Property Assessed Clean Energy": "gap_cpace",
    "Green/Infrastructure Bank": "gap_green_bank",
    "Revolving Loan Funds": "gap_revolving_loan_fund",
    "State Energy / Climate Plan": "gap_energy_plan",
    "Emissions Standard": "gap_ghg_target",
    "Grid Modernization Plan": "gap_grid_mod_plan",
    "Interconnection": "gap_interconnection_std",
}
EIG_URL = "https://github.com/ (internal) Electro-Industrial-Geos readiness system"


def gap_analysis() -> pd.DataFrame:
    x = pd.ExcelFile(EIG / "data/raw/50 State Gap Analysis.xlsx")
    rows = []
    for sh in x.sheet_names:
        d = x.parse(sh, header=None)
        name = sh.replace("_", " ").title().replace("Of", "of")
        st = STATE_NAMES.get(name)
        rec = {"state": st}
        yes = tot = 0
        prev_header = None
        for _, r in d.iloc[2:].iterrows():
            q, a = r[0], r[1]
            if pd.isna(a) and pd.notna(q):
                prev_header = str(q).strip()
                continue
            if pd.isna(q) and pd.isna(a):
                continue
            ans = str(a).strip().lower()
            if ans in ("yes", "no", "partial"):
                tot += 1
                yes += 1 if ans == "yes" else 0.5 if ans == "partial" else 0
            if prev_header in GAP_FLAGS:
                rec[GAP_FLAGS[prev_header]] = int(ans == "yes")
                prev_header = None
            else:
                prev_header = None
        rec["gap_yes_share"] = yes / tot if tot else np.nan
        rows.append(rec)
    return pd.DataFrame(rows)


def legislation() -> pd.DataFrame:
    c = pd.read_csv(EIG / "data/raw/climate_leg.csv", encoding="latin-1")
    c["state"] = c.statename.map(STATE_NAMES)
    issues = c[[f"issue_type_{i}" for i in range(1, 7)]].astype(str)
    c["energy_climate"] = issues.apply(lambda r: any(v in ("Energy", "Climate") for v in r), axis=1)
    c["enacted"] = c.statustype.eq("Enacted")
    g = c.groupby("state").agg(leg_bills_n=("bill_id", "size"), leg_enacted_n=("enacted", "sum"),
                               leg_energy_climate_n=("energy_climate", "sum"))
    g["leg_energy_climate_enacted_n"] = c[c.enacted & c.energy_climate].groupby("state").size()
    return g.fillna(0).astype(int).reset_index()


def gjf(frame: pd.DataFrame):
    g = pd.read_csv(EIG / "data/raw/Good Jobs First/gjf_complete.csv")
    g["state"] = g.Location.map(STATE_NAMES)
    g = g[g.state.notna()]
    yr_max = int(g.Year.max())
    g5 = g[g.Year >= yr_max - 4]
    st = g5.groupby("state").agg(gjf_awards_n_5yr=("subs_m", "size"), gjf_awards_musd_5yr=("subs_m", "sum"))
    # County match on county name within state (GJF county text, e.g. "Onondaga", "Multi County")
    fc = frame[["county_fips", "state", "county_name"]].copy()
    fc["key"] = fc.county_name.str.lower().str.replace(r" (county|parish|borough|census area|city and borough|municipality|planning region)$", "", regex=True).str.replace(".", "", regex=False).str.strip()
    g5 = g5.copy()
    g5["key"] = g5.County.astype(str).str.lower().str.replace(r" (county|parish)$", "", regex=True).str.replace(".", "", regex=False).str.strip()
    mg = g5.merge(fc, on=["state", "key"], how="left")
    matched = mg[mg.county_fips.notna()]
    cty = matched.groupby("county_fips").agg(n=("subs_m", "size"), musd=("subs_m", "sum"))
    share_matched = len(matched) / len(g5)
    return st.reset_index(), cty, yr_max, share_matched


def main() -> None:
    frame = counties()
    states = pd.DataFrame({"state": sorted(frame.state.unique())})
    pi = pd.read_csv(EIG / "outputs/policy_intent.csv").drop(columns=["state"]).rename(columns={"abbr": "state"})
    pi = pi[["state", "intent_index", "spot_score", "dev_policy_count", "legislation_index", "incentives_gdp", "data_vintage"]]
    pi = pi.rename(columns={"intent_index": "eig_policy_intent_index", "spot_score": "eig_spot_score",
                            "dev_policy_count": "eig_dev_policy_score", "legislation_index": "eig_legislation_index",
                            "incentives_gdp": "eig_incentives_gdp", "data_vintage": "eig_vintage"})
    pi["eig_policy_intent_rank"] = pi.eig_policy_intent_index.rank(ascending=False, method="min")
    inc = pd.read_csv(EIG / "outputs/incentives_by_sector_year.csv")
    inc["state"] = inc.state.map(STATE_NAMES)
    inc_t = inc.groupby("state").agg(eig_incentives_musd_total=("subs_m", "sum"))
    for sec in ["EVs", "Semiconductors", "Batteries", "Solar", "Wind", "Grid"]:
        s = inc[inc.sector.str.contains(sec, case=False)].groupby("state").subs_m.sum()
        if len(s):
            inc_t[f"eig_incentives_musd_{sec.lower()}"] = s
    inc_t = inc_t.reset_index()
    gst, gcty, gyr, gshare = gjf(frame)
    leg = legislation()
    gap = gap_analysis()
    grease = pd.read_csv(EIG / "data/policy/grease_policies.csv")
    out = (states.merge(pi, on="state", how="left").merge(inc_t, on="state", how="left")
           .merge(gst, on="state", how="left").merge(leg, on="state", how="left").merge(gap, on="state", how="left"))
    out["grease_policies_n"] = len(grease) if len(grease) else np.nan  # inventory empty in readiness system
    for c in ["eig_incentives_musd_total", "gjf_awards_n_5yr", "gjf_awards_musd_5yr"]:
        out[c] = out[c].fillna(0)
    out.to_csv(INTERIM / f"{SID}__state.csv", index=False)
    print("state table", out.shape, "GREASE rows", len(grease))

    # County aggregates of GJF awards (tag C, licensed)
    df = frame[["county_fips"]].copy()
    df["n"] = df.county_fips.map(gcty.n).fillna(0)
    df["musd"] = df.county_fips.map(gcty.musd).fillna(0)
    vint = f"Good Jobs First Subsidy Tracker extract, award years {gyr-4}-{gyr}"
    note = (f"electro-industrial sector awards only; county matched by name ({gshare:.0%} of awards matched); "
            "zeros include unmatched/statewide awards - treat as lower bound")
    m = pd.concat([
        pd.DataFrame({"county_fips": df.county_fips, "metric_id": "partner_gjf_awards_n_5yr", "value": df.n,
                      "unit": "awards", "vintage": vint, "tag": "C", "notes": note}),
        pd.DataFrame({"county_fips": df.county_fips, "metric_id": "partner_gjf_awards_musd_5yr", "value": df.musd.round(3),
                      "unit": "USD million", "vintage": vint, "tag": "C", "notes": note}),
    ], ignore_index=True)
    write_county_metrics(SID, m)
    print("GJF county awards matched:", int(df.n.sum()), "counties with awards:", int((df.n > 0).sum()))

    # Evidence rows per state
    ev = []
    q = out.eig_policy_intent_index.quantile([1 / 3, 2 / 3]).values
    for _, r in out.iterrows():
        if pd.notna(r.eig_policy_intent_index):
            band = "top third" if r.eig_policy_intent_index >= q[1] else "bottom third" if r.eig_policy_intent_index < q[0] else "middle third"
            ev.append({"geo_id": r.state, "dimension_id": "sup_policy_finance",
                       "finding": (f"Readiness-system policy-intent index {r.eig_policy_intent_index:.2f} (rank {int(r.eig_policy_intent_rank)} of 50; {band})."),
                       "direction": "+" if band == "top third" else "-" if band == "bottom third" else "0",
                       "source_name": "Electro-Industrial readiness system, outputs/policy_intent.csv (v1.1.0)",
                       "source_url": "../Electro-Industrial-Geos/outputs/policy_intent.csv", "source_date": str(r.eig_vintage)})
        if pd.notna(r.get("gap_yes_share")):
            flags = [k.replace("gap_", "") for k in GAP_FLAGS.values() if r.get(k) == 1]
            ev.append({"geo_id": r.state, "dimension_id": "sup_policy_finance",
                       "finding": (f"State clean-energy policy checklist: {r.gap_yes_share:.0%} of items 'Yes'; has: "
                                   f"{', '.join(flags) if flags else 'none of the tracked core policies'}."),
                       "direction": "+" if r.gap_yes_share >= 0.6 else "-" if r.gap_yes_share < 0.3 else "0",
                       "source_name": "50 State Gap Analysis workbook (SPOT for Clean Energy-style checklist) in readiness system",
                       "source_url": "https://www.spotforcleanenergy.org/", "source_date": ""})
        if r.gjf_awards_n_5yr > 0:
            ev.append({"geo_id": r.state, "dimension_id": "rdy_partner",
                       "finding": (f"{int(r.gjf_awards_n_5yr)} electro-industrial subsidy awards totalling ${r.gjf_awards_musd_5yr:,.0f}M "
                                   f"recorded {gyr-4}-{gyr} (Good Jobs First extract; coverage varies by state disclosure)."),
                       "direction": "+", "source_name": "Good Jobs First Subsidy Tracker (licensed extract, aggregated)",
                       "source_url": "https://subsidytracker.goodjobsfirst.org/", "source_date": str(gyr)})
    ev.append({"geo_id": "DC", "dimension_id": "sup_policy_finance",
               "finding": "District of Columbia is not covered by the readiness-system policy tables (policy intent, gap analysis, legislation).",
               "direction": "0", "source_name": "Electro-Industrial readiness system", "source_url": "../Electro-Industrial-Geos/outputs/policy_intent.csv", "source_date": ""})
    write_evidence(SID, pd.DataFrame(ev))
    write_source(
        SID, name="State policy intent, incentives, legislation and clean-energy policy checklist (readiness system)",
        publisher="RMI Electro-Industrial readiness system (compiling SPOT for Clean Energy, Good Jobs First, Quorum-style legislation export, DSIRE)",
        url="../Electro-Industrial-Geos (outputs/policy_intent.csv, outputs/incentives_by_sector_year.csv, data/raw/...)",
        license="Mixed: RMI internal derived indices; Good Jobs First and legislation export treated as licensed (aggregates only); SPOT states its data should not be used to score or rank states",
        vintage="policy_intent v1.1.0 (data vintage 2026-05-31); GJF awards 2021-2024; legislation export ~2023-2024 sessions",
        tag="P",
        geography="state (county aggregates for GJF awards)",
        method=("Joined readiness-system state tables; counted legislation by status and Energy/Climate issue tags; "
                "parsed the 50-state checklist into existence flags for 10 core policies plus share of 'Yes' answers; "
                "aggregated GJF electro-industrial awards for the latest 5 award years by state and by county (name match)."),
        limitations=("GREASE policy inventory and review-coverage files in the readiness system are empty (headers only), "
                     "so no GREASE domain counts can be produced - gap. Policy-intent inputs are partly missing "
                     "(DSIRE count and incentives_gdp are NA for many states). SPOT's site states its data should not be "
                     "used to score or rank states; the readiness system accepted this conflict - flag before publishing "
                     "any ranking using gap_yes_share/eig_spot_score. GJF covers only electro-industrial sectors and "
                     "depends on state disclosure (CO, OK over-represented); ~half of awards lack a county, so county "
                     "values are lower bounds. Legislation export provenance is unconfirmed (likely Quorum). None of these "
                     "measure state agency delivery capacity or willingness to partner on an AIZ (stakeholder engagement)."),
    )


if __name__ == "__main__":
    main()
