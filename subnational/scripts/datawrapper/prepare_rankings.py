"""Prepare a reference series of Datawrapper charts: rankings and descriptive statistics of the measures
behind the AIZ ratings. Companion to prepare_explainer.py (the step-by-step method series).

Writes outputs/datawrapper/R<NN>_<slug>.csv and outputs/datawrapper/charts_rankings.json. Every number in
the copy is computed from the database and the claims the copy makes are asserted.

    python scripts/datawrapper/prepare_rankings.py
    python scripts/datawrapper/build_explainer.py --spec charts_rankings.json
"""
from __future__ import annotations

import json
import re
import sqlite3
import sys
from pathlib import Path

import numpy as np
import pandas as pd

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
sys.path.insert(0, str(ROOT / "scripts"))
sys.path.insert(0, str(HERE))
from common import DB_PATH, OUTPUTS  # noqa: E402
from prepare_explainer import ARCH, SOURCE, TIER, TIER_LBL  # noqa: E402

OUT = OUTPUTS / "datawrapper"
SPEC = OUT / "charts_rankings.json"
# bars on white need more contrast than map fills: a mid grey for "Not shortlisted" in bar charts
TIER_BARS = {**TIER, "Not shortlisted": "#8f8d87"}
SHORT_TIERS = [TIER_LBL["Tier 1"], TIER_LBL["Tier 2"], TIER_LBL["Tier 3"]]
DOT = {TIER_LBL["Tier 1"]: "#184f95", TIER_LBL["Tier 2"]: "#3987e5", TIER_LBL["Tier 3"]: "#86b6ef",
       "Not shortlisted": "#8f8d87"}
SETTLE = {"Large metro": "Large metros (1M+ people)", "Metro": "Other metros", "Micropolitan": "Micropolitan areas",
          "Rural": "Rural groupings"}
HML = {0: "L", 1: "M", 2: "H"}
STATE = {"AL": "Alabama", "AK": "Alaska", "AZ": "Arizona", "AR": "Arkansas", "CA": "California", "CO": "Colorado",
         "CT": "Connecticut", "DE": "Delaware", "DC": "District of Columbia", "FL": "Florida", "GA": "Georgia",
         "HI": "Hawaii", "ID": "Idaho", "IL": "Illinois", "IN": "Indiana", "IA": "Iowa", "KS": "Kansas",
         "KY": "Kentucky", "LA": "Louisiana", "ME": "Maine", "MD": "Maryland", "MA": "Massachusetts",
         "MI": "Michigan", "MN": "Minnesota", "MS": "Mississippi", "MO": "Missouri", "MT": "Montana",
         "NE": "Nebraska", "NV": "Nevada", "NH": "New Hampshire", "NJ": "New Jersey", "NM": "New Mexico",
         "NY": "New York", "NC": "North Carolina", "ND": "North Dakota", "OH": "Ohio", "OK": "Oklahoma",
         "OR": "Oregon", "PA": "Pennsylvania", "RI": "Rhode Island", "SC": "South Carolina", "SD": "South Dakota",
         "TN": "Tennessee", "TX": "Texas", "UT": "Utah", "VT": "Vermont", "VA": "Virginia", "WA": "Washington",
         "WV": "West Virginia", "WI": "Wisconsin", "WY": "Wyoming"}

# the measures behind the ratings: (metric id or derived key, label, unit, rating, source, scale, higher_is_better)
MEASURES = [
    ("people_mfg_emp", "Manufacturing jobs", "jobs", "Competitiveness", "BLS QCEW 2024", 1, True),
    ("people_mfg_lq", "Manufacturing specialization", "location quotient, 1 = US average", "Competitiveness",
     "BLS QCEW 2024", 1, True),
    ("comp_mfg_emp_growth_2019_2024_pct", "Manufacturing job growth, 2019–24", "%", "Competitiveness",
     "BLS QCEW 2019–24", 1, True),
    ("comp_mfg_gdp_musd", "Manufacturing GDP", "$M", "Competitiveness", "BEA 2024", 1, True),
    ("comp_cim_announced_since_2022_capex_musd", "Clean-manufacturing investment announced since 2022", "$M",
     "Competitiveness", "Clean Investment Monitor, Q2 2026", 1, True),
    ("people_research_universities_n", "Research universities (R1/R2)", "count", "Competitiveness", "IPEDS 2024",
     1, True),
    ("comp_eig_position_score", "Readiness-system position score (economic area)", "0–100", "Competitiveness",
     "Electro-Industrial Readiness System", 1, True),
    ("comp_eig_momentum_score", "Readiness-system momentum score (economic area)", "0–100", "Competitiveness",
     "Electro-Industrial Readiness System", 1, True),
    ("decarb_cim_mfg_capex_musd", "Clean-tech manufacturing investment, all stages", "$M", "Decarbonization",
     "Clean Investment Monitor, Q2 2026", 1, True),
    ("decarb_cim_energy_industry_capex_musd", "Industrial decarbonization and clean-fuels investment", "$M",
     "Decarbonization", "Clean Investment Monitor, Q2 2026", 1, True),
    ("decarb_ghgrp_industrial_tco2e", "Heavy-industry greenhouse-gas emissions", "thousand t CO2e/yr",
     "Decarbonization", "EPA GHGRP 2023", 1e-3, True),
    ("comp_electro_mfg_emp", "Jobs in electrification-related manufacturing", "jobs", "Decarbonization",
     "BLS QCEW 2024", 1, True),
    ("pea_top_sector", "Best clean-tech sector fit (economic area)", "0–100", "Decarbonization",
     "Electro-Industrial Readiness System", 1, True),
    ("comp_cim_pipeline_capex_musd", "Clean investment announced or under construction", "$M", "Catalytic potential",
     "Clean Investment Monitor, Q2 2026", 1, True),
    ("decarb_cim_mfg_n", "Clean-tech manufacturing facilities", "count", "Catalytic potential",
     "Clean Investment Monitor, Q2 2026", 1, True),
    ("prop_epa_brownfield_sites_n", "EPA brownfield sites", "count", "Catalytic potential", "EPA ACRES 2026", 1, True),
    ("power_gen_retired_since_2020_mw", "Power-plant capacity retired since 2020", "MW", "Catalytic potential",
     "EIA-860M Aug 2026", 1, True),
    ("people_skilled_trades_completions", "Skilled-trades certificates and degrees a year", "awards", "People",
     "IPEDS 2024", 1, True),
    ("people_community_colleges_n", "Community and technical colleges", "count", "People", "IPEDS 2024", 1, True),
    ("zone_largest_cluster_acres", "Largest industrial-land cluster", "acres", "Property", "OpenStreetMap, Nov 2026",
     1, True),
    ("zone_clusters_ge250ac_freight_utility_n", "Industrial clusters of 250+ acres near freight and a substation",
     "count", "Property", "OpenStreetMap, BTS, USACE", 1, True),
    ("zone_total_cluster_acres", "Industrial land in clusters of 20+ acres", "acres", "Property",
     "OpenStreetMap, Nov 2026", 1, True),
    ("zone_acres_eligible_near_hv230", "Industrial land near high-voltage power", "acres", "Power",
     "OpenStreetMap, EIA, Nov 2026", 1, True),
    ("power_ind_price_mean_cents_kwh", "Industrial electricity price", "¢/kWh", "Power", "EIA-861 2024", 1, False),
]


def short_name(name: str) -> str:
    """'Austin-Round Rock-San Marcos, TX' -> 'Austin'; keeps '(GA portion)' and non-metro area labels."""
    if name.startswith("Non-metro"):
        return name
    base = re.split(r"[-/]", name.split(",")[0])[0].strip()
    m = re.search(r"\((\w\w) portion\)", name)
    if m and base.endswith("County"):
        return f"{base}, {m.group(1)}"
    return f"{base} ({m.group(1)} portion)" if m else base


def pct_all(s: pd.Series) -> pd.Series:
    """National percentile (0-100) among all candidates with data, ties averaged."""
    s = pd.to_numeric(s, errors="coerce")
    v = np.sort(s.dropna().values)
    lo, hi = np.searchsorted(v, s.values, "left"), np.searchsorted(v, s.values, "right")
    return pd.Series(np.where(s.notna(), (lo + hi) / 2 / len(v) * 100, np.nan), index=s.index)


def rnd(x: float) -> float:
    if pd.isna(x):
        return np.nan
    a = abs(x)
    return round(x) if a >= 100 else round(x, 1) if a >= 10 else round(x, 2)


def of(k: int, n: int) -> str:
    return f"All {n}" if k == n else f"{k} of the {n}"


def listing(names: list[str]) -> str:
    return ", ".join(names[:-1]) + " and " + names[-1] if len(names) > 1 else names[0]


def main() -> None:
    OUT.mkdir(parents=True, exist_ok=True)
    for old in OUT.glob("R[0-9][0-9]_*.csv"):
        old.unlink()
    con = sqlite3.connect(DB_PATH)
    comp = pd.read_sql("select * from candidate_comparison", con).set_index("candidate_id")
    cm = pd.read_sql("select candidate_id, metric_id, value from candidate_metric", con)
    W = cm.pivot_table(index="candidate_id", columns="metric_id", values="value", aggfunc="first")
    geo = pd.read_sql("select candidate_id, pea_main from geo_candidate", con).set_index("candidate_id")
    pea = pd.read_sql("select pea_id, top_sector_score from pea_context", con).set_index("pea_id")
    idx = (pd.read_sql("select candidate_id, dimension_id, index_value from rating where dimension_id in "
                       "('fit_competitiveness','fit_decarbonization','fit_catalytic')", con)
           .pivot(index="candidate_id", columns="dimension_id", values="index_value"))
    W = W.reindex(comp.index)
    W["pea_top_sector"] = pd.to_numeric(geo.pea_main.map(pea.top_sector_score), errors="coerce")
    X = pd.DataFrame({m: pd.to_numeric(W[m], errors="coerce") * sc for m, _, _, _, _, sc, _ in MEASURES})
    tier = comp.priority_tier.where(comp.shortlisted == 1, "Not shortlisted").fillna("Not shortlisted")
    tier_lbl = tier.map(TIER_LBL)
    short = comp[comp.shortlisted == 1]
    t1 = comp[comp.priority_tier == "Tier 1"]
    n_short, n_t1, n_all = len(short), len(t1), len(comp)
    assert set(tier_lbl.dropna()) <= set(TIER) and tier_lbl.notna().all()
    charts = []

    def add(slug, df, spec):
        n = len(charts) + 1
        fn = f"R{n:02d}_{slug}.csv"
        df.to_csv(OUT / fn, index=False)
        charts.append({"n": n, "state_key": f"R{n:02d}_{slug}", "slug": slug, "csv": fn, "source_name": SOURCE, **spec})

    def top20(values: pd.Series, pool: pd.Index, label: str, fmt: str):
        v = values.loc[pool].dropna().sort_values(ascending=False).head(20)
        df = pd.DataFrame({"Region": comp.candidate_name[v.index].values, label: v.round(1).values,
                           "Priority tier": tier_lbl[v.index].values})
        assert df.Region.is_unique
        return v, df, {"type": "d3-bars", "label_col": "Region", "value_col": label, "color_col": "Priority tier",
                       "categories": {k: c for k, c in TIER_BARS.items() if k in set(df["Priority tier"])},
                       "value_format": fmt}

    # R1 ------------------------------------------------------------ the full shortlist ranking
    rk = short.sort_values("rank_overall")
    assert rk.rank_overall.tolist() == list(range(1, n_short + 1))
    dims = [("fit_competitiveness", "Compet."), ("fit_decarbonization", "Decarb."), ("fit_feasibility", "Feasib."),
            ("fit_catalytic", "Catalytic"), ("fit_demonstration", "Demo."), ("rdy_people", "People"),
            ("rdy_property", "Property"), ("rdy_power", "Power"), ("rdy_permitting", "Permit."),
            ("rdy_partner", "Partner")]
    r1 = pd.DataFrame({"Rank": rk.rank_overall.astype(int), "Region": rk.candidate_name,
                       "Tier": rk.priority_tier.str.replace("Tier ", "", regex=False).astype(int),
                       "Fit": rk.fit_total.astype(int), "Readiness": rk.readiness_total.astype(int),
                       **{lab: rk[d].map(HML) for d, lab in dims}})
    assert r1[[lab for _, lab in dims]].isin(["H", "M", "L"]).all().all()
    add("shortlist_ranking", r1, {
        "type": "tables", "title": f"All {n_short} shortlisted regions, ranked, with their ten ratings",
        "intro": ("Search for a region or sort by any column. Tier 1 needs High Fit (8+ of 10) and at least Moderate "
                  "Readiness (4+); within tiers, regions are ranked by Fit, then Readiness, then their "
                  "competitiveness, decarbonization and catalytic ratings."),
        "notes": ("H High, M Moderate, L Low. Fit ratings: Compet. competitiveness and growth; Decarb. decarbonization "
                  "potential; Feasib. implementation feasibility; Catalytic potential; Demo. demonstration value. "
                  "Readiness ratings: People, Property, Power, Permit. permitting, Partner state partner. Each rating "
                  "scores 0, 1 or 2. Many regions share scores, so small rank differences mean little."),
        "searchable": True, "rows_per_page": 20, "heat_cols": [lab for _, lab in dims],
        "heat_map": {"H": "#184f95", "M": "#3987e5", "L": "#86b6ef"}, "sort_by": "Rank", "sort_dir": "asc"})

    # R2-R4 --------------------------------------------------------- top 20 on each relative composite
    comp_specs = [
        ("fit_competitiveness", "Competitiveness", "competitiveness and growth",
         "manufacturing jobs, specialization and growth, clean-manufacturing investment since 2022, manufacturing "
         "GDP, research universities and the readiness system's position and momentum scores"),
        ("fit_decarbonization", "Decarbonization", "decarbonization potential",
         "clean-tech manufacturing and industrial-decarbonization investment, heavy-industry emissions, jobs in "
         "electrification-related manufacturing and the economic area's best clean-tech sector fit"),
        ("fit_catalytic", "Catalytic", "catalytic potential",
         "the clean-investment pipeline, the number of clean-tech projects, brownfield and retired power-plant "
         "sites, incentive stacking, readiness-system momentum, and whether the region has a shared, fixable "
         "constraint a zone could resolve"),
    ]
    for dim, short_lbl, long_lbl, inputs in comp_specs:
        score = idx[dim] * 100
        v, df, spec = top20(score, short.index, "Score (0–100)", "0")
        leaders = [short_name(comp.candidate_name[i]) for i in v.index[:3]]
        n_t1_top = int((tier[v.index] == "Tier 1").sum())
        missed = [i for i in v.index if tier[i] != "Tier 1"]
        n_demo_low = int((comp.loc[missed, "fit_demonstration"] == 0).sum())
        n_lm = int((comp.loc[missed, "settlement_type"] == "Large metro").sum())
        lm = comp[comp.settlement_type == "Large metro"]
        lm_low = int((lm.fit_demonstration == 0).sum())
        assert n_lm >= len(missed) * 0.75 and n_demo_low >= len(missed) * 0.75 and lm_low > len(lm) * 0.75
        hi_cut = float(score.loc[short.index][short[dim] == 2].min())
        assert (short.loc[v.index, dim] == 2).all()  # the top 20 all rate High
        add(f"top20_{short_lbl.lower()}", df, {
            **spec, "title": f"{short_lbl}: {listing(leaders)} score highest; {n_t1_top} of the top 20 are Tier 1",
            "intro": (f"The 20 shortlisted regions with the highest {long_lbl} score. The score is a weighted average "
                      f"of each region's percentile rank among the {n_short} shortlisted regions on {inputs}. "
                      f"A score of {hi_cut:.0f} or more rates High."),
            "notes": (f"Topping one rating doesn't guarantee Tier 1, which needs a Fit total of 8+ across all five Fit "
                      f"ratings. {of(n_lm, len(missed))} top-20 regions outside Tier 1 are large metros, and "
                      f"{of(n_demo_low, len(missed)).replace('All', 'all')} rate Low on Demonstration value, which favours mid-sized "
                      "and smaller places, and types of region common across the country, as models for others "
                      f"({lm_low} of the {len(lm)} large metros rate Low on it).")})

    # R5 ------------------------------------------------------------ tiers by state
    st = short.groupby(["state", "priority_tier"]).size().unstack(fill_value=0).reindex(
        columns=["Tier 1", "Tier 2", "Tier 3"], fill_value=0)
    st["tot"] = st.sum(axis=1)
    st = st.sort_values(["Tier 1", "tot"], ascending=False)
    r5 = pd.DataFrame({"State": st.index.map(STATE), **{TIER_LBL[t]: st[t].values for t in ["Tier 1", "Tier 2", "Tier 3"]}})
    lead = st["Tier 1"].head(3)
    assert lead.iloc[2] > st["Tier 1"].iloc[3]  # no tie at third place
    none = sorted(STATE[s] for s in set(comp.state) - set(st.index))
    add("tiers_by_state", r5, {
        "type": "d3-bars-stacked",
        "title": (f"{STATE[lead.index[0]]} has the most Tier 1 regions ({lead.iloc[0]}), then "
                  f"{STATE[lead.index[1]]} ({lead.iloc[1]}) and {STATE[lead.index[2]]} ({lead.iloc[2]})"),
        "intro": (f"Shortlisted regions in each state by priority tier. {int((st['Tier 1'] > 0).sum())} states have at "
                  f"least one Tier 1 region; {STATE[st.tot.idxmax()]} has the most shortlisted regions "
                  f"({int(st.tot.max())})."),
        "notes": (f"Metros that cross state lines are split, so each part counts in its own state. {listing(none)} "
                  "have no shortlisted regions."),
        "series_colors": {TIER_LBL[t]: TIER[TIER_LBL[t]] for t in ["Tier 1", "Tier 2", "Tier 3"]}})

    # R6 ------------------------------------------------------------ tiers by type of region
    tt = pd.crosstab(comp.settlement_type, tier).reindex(index=list(SETTLE), columns=["Tier 1", "Tier 2", "Tier 3",
                                                                                     "Not shortlisted"], fill_value=0)
    r6 = pd.DataFrame({"Type of region": [f"{SETTLE[s]} ({tt.loc[s].sum():,})" for s in tt.index],
                       **{TIER_LBL[c]: tt[c].values for c in tt.columns}})
    small = tt.loc[["Micropolitan", "Rural"]]
    small_out = small["Not shortlisted"].sum() / small.values.sum()
    assert tt.loc["Large metro", "Not shortlisted"] == 0 and 0.75 <= small_out < 0.85
    add("tiers_by_region_type", r6, {
        "type": "d3-bars-stacked", "percentages": True,
        "title": "Every large metro passes the screens; about four in five micropolitan and rural areas don't",
        "intro": (f"Share of each type of candidate region in each priority tier (number of regions in brackets). "
                  f"{tt.loc['Large metro', 'Tier 1']} of the {n_t1} Tier 1 regions are large metros and "
                  f"{tt.loc['Metro', 'Tier 1']} are other metros."),
        "notes": ("The first-stage screens use absolute thresholds – acres of industrial land, manufacturing jobs, "
                  "dollars invested, tons emitted – which favour bigger places. Smaller places can still qualify "
                  "through specialization (manufacturing's share of local jobs) or a single large investment."),
        "series_colors": {TIER_LBL[t]: TIER_BARS[TIER_LBL[t]] for t in ["Tier 1", "Tier 2", "Tier 3", "Not shortlisted"]}})

    # R7 ------------------------------------------------------------ measures by tier (median national percentile)
    P = X.apply(pct_all)
    for m, *_, better in MEASURES:
        if not better:
            P[m] = 100 - P[m]
    med = P.groupby(tier_lbl).median().T
    lab = {m: l + (" (lower price ranks higher)" if not b else "") for m, l, _, _, _, _, b in MEASURES}
    r7 = pd.DataFrame({"Rating": [r for _, _, _, r, _, _, _ in MEASURES], "Measure": [lab[m] for m, *_ in MEASURES],
                       **{c: med[c].round(0).values for c in DOT}})
    gap = (med[TIER_LBL["Tier 1"]] - med["Not shortlisted"]).sort_values(ascending=False)
    t1_vs_t3_lq = med.loc["people_mfg_lq", TIER_LBL["Tier 1"]] - med.loc["people_mfg_lq", TIER_LBL["Tier 3"]]
    scale = {"people_mfg_emp", "comp_mfg_gdp_musd", "zone_total_cluster_acres", "zone_acres_eligible_near_hv230",
             "zone_largest_cluster_acres", "people_skilled_trades_completions", "decarb_ghgrp_industrial_tco2e",
             "comp_electro_mfg_emp", "prop_epa_brownfield_sites_n", "comp_cim_announced_since_2022_capex_musd",
             "decarb_cim_mfg_capex_musd", "comp_cim_pipeline_capex_musd", "decarb_cim_mfg_n",
             "zone_clusters_ge250ac_freight_utility_n"}
    small_gap = ["people_mfg_lq", "comp_mfg_emp_growth_2019_2024_pct", "power_ind_price_mean_cents_kwh"]
    assert set(gap.index[:5]) <= scale and t1_vs_t3_lq < 0 and (gap[small_gap] < 15).all() and gap.iloc[4] > 50
    add("measures_by_tier", r7, {
        "type": "d3-dot-plot", "label_col": "Measure", "group_col": "Rating",
        "title": ("Tier 1 regions stand out on scale – industry, land and workforce – far more than on "
                  "specialization, growth or power prices"),
        "intro": (f"Median national percentile of the regions in each tier, among all {n_all:,} candidate regions "
                  "(100 = highest). The biggest gaps between Tier 1 and regions that didn't make the shortlist are in "
                  f"{lab[gap.index[0]].lower()}, {lab[gap.index[1]].lower()} and {lab[gap.index[2]].lower()} "
                  f"({gap.iloc[2]:.0f}+ points); for manufacturing specialization, job growth and electricity price "
                  f"the gap is under 15."),
        "notes": ("Many measures are zero for most regions (no clean investment, no heavy industry), so ties share a "
                  "percentile. Tier 1 regions are less specialized in manufacturing than Tier 3 regions: they are "
                  "bigger, more diverse economies. Economic-area scores come from the Electro-Industrial Readiness "
                  "System and are shared by every region in the same area."),
        "categories": DOT})

    # R8 ------------------------------------------------------------ descriptive statistics table
    rows = []
    for m, label, unit, rating, src, _, _ in MEASURES:
        s = X[m]
        rows.append({"Rating": rating, "Measure": label if unit in ("jobs", "count", "awards") else f"{label} ({unit})", "Source": src,
                     "Regions above zero": int((s > 0).sum()),
                     "10th percentile": rnd(s.quantile(0.1)), "Median": rnd(s.median()),
                     "90th percentile": rnd(s.quantile(0.9)), "Highest": rnd(s.max()),
                     "Tier 1 median": rnd(s[tier == "Tier 1"].median()),
                     "Not shortlisted median": rnd(s[tier == "Not shortlisted"].median())})
    r8 = pd.DataFrame(rows)
    n_zero_med = int((r8.Median == 0).sum())
    add("measure_statistics", r8, {
        "type": "tables", "title": "The measures behind the ratings: how they vary across candidate regions",
        "intro": (f"Distribution of each measure across the {n_all:,} candidate regions, with the median for Tier 1 "
                  f"regions and for regions that didn't make the shortlist. {n_zero_med} measures have a median of "
                  "zero: most regions have no clean-tech investment, heavy industry or research university."),
        "notes": ("Manufacturing job counts are missing where BLS suppresses county data to protect employers, and job "
                  "growth only where both years are published. Readiness-system scores are for the economic area "
                  "containing the region. Commercial project-tracker and subsidy data used in some ratings are not "
                  "shown. Permitting and State partner ratings rest on yes/no and statewide measures, not shown here."),
        "searchable": True, "rows_per_page": 25})

    # R9 ------------------------------------------------------------ histogram of manufacturing jobs
    bins = [-np.inf, 1000, 2000, 5000, 10000, 25000, 50000, np.inf]
    blabels = ["Under 1,000", "1,000–1,999", "2,000–4,999", "5,000–9,999", "10,000–24,999", "25,000–49,999", "50,000+"]
    emp = X["people_mfg_emp"]
    b = pd.cut(emp, bins, labels=blabels, right=False).astype(object).where(emp.notna(), "Not published")
    h = pd.crosstab(b, tier_lbl).reindex(index=["Not published"] + blabels, columns=list(DOT), fill_value=0)
    r9 = h.reset_index().rename(columns={"index": "Manufacturing jobs", "people_mfg_emp": "Manufacturing jobs"})
    r9.columns = ["Manufacturing jobs"] + list(DOT)
    under5 = int((emp < 5000).sum())
    t1_5k = int((emp[tier == "Tier 1"] >= 5000).sum())
    assert under5 > n_all / 2 and t1_5k >= n_t1 - 5
    add("mfg_jobs_histogram", r9, {
        "type": "stacked-column-chart",
        "title": f"Most candidate regions have under 5,000 manufacturing jobs; {t1_5k} of the {n_t1} Tier 1 regions have more",
        "intro": (f"Number of candidate regions by manufacturing employment, coloured by priority tier. {under5:,} of "
                  f"{n_all:,} regions have fewer than 5,000 manufacturing jobs, the first-stage threshold for an "
                  "industrial base on scale alone."),
        "notes": ("Smaller places can pass the industrial-base screen through specialization (manufacturing's share of "
                  "local jobs at least 1.25 times the national share, with 2,000+ such jobs), $250M+ of clean-tech "
                  "manufacturing investment, or 1 million+ tons a year of heavy-industry emissions. Not published: "
                  "BLS suppressed the counts."),
        "series_colors": DOT})

    # R10-R13 -------------------------------------------------------- top 20 on headline measures (all regions)
    meas_specs = [
        ("people_mfg_emp", "Manufacturing jobs", "Manufacturing jobs", "0,0",
         "manufacturing jobs, 2024 annual average", "BLS Quarterly Census of Employment and Wages."),
        ("comp_cim_announced_since_2022_capex_musd", "Clean-manufacturing investment", "Investment ($M)", "$0,0",
         "announced clean-manufacturing investment since 2022, in millions of 2024 dollars",
         "Clean Investment Monitor (Rhodium Group and MIT CEEPR), Q2 2026: manufacturing facilities announced "
         "since 2022, including some since cancelled."),
        ("decarb_ghgrp_industrial_tco2e", "Heavy-industry emissions", "Emissions (thousand t CO2e)", "0,0",
         "greenhouse-gas emissions from heavy industry, thousand tons of CO2-equivalent a year",
         "EPA Greenhouse Gas Reporting Program, 2023: industrial facilities (refining, chemicals, metals, minerals, "
         "pulp and paper, food, other manufacturing), excluding power plants."),
        ("zone_acres_eligible_near_hv230", "Industrial land near high-voltage power", "Acres", "0,0",
         "acres of mapped industrial land in clusters of 100+ acres within 3 miles of a 230-kilovolt or larger "
         "substation or line",
         "OpenStreetMap land use (not zoning or vacancy); EIA transmission lines; OpenStreetMap substations. Nearness "
         "to power lines doesn't mean grid capacity is available."),
    ]
    for m, short_lbl, col, fmt, what, note in meas_specs:
        v, df, spec = top20(X[m], comp.index, col, fmt)
        leaders = [short_name(comp.candidate_name[i]) for i in v.index[:3]]
        n_t1_top = int((tier[v.index] == "Tier 1").sum())
        n_out = int((tier[v.index] == "Not shortlisted").sum())
        extra = f"; {n_out} didn't make the shortlist" if n_out else ""
        add(f"top20_{re.sub(r'[^a-z]+', '_', short_lbl.lower()).strip('_')}", df, {
            **spec, "title": f"{short_lbl}: {listing(leaders)} lead; {n_t1_top} of the top 20 are Tier 1",
            "intro": f"The 20 candidate regions with the most {what}, coloured by priority tier{extra}.",
            "notes": note})

    # R14 ----------------------------------------------------------- every region's measures (searchable)
    r14 = pd.DataFrame({
        "Region": comp.candidate_name, "Priority tier": tier.values,
        "Type": comp.settlement_type.map({"Large metro": "Large metro", "Metro": "Metro",
                                          "Micropolitan": "Micropolitan", "Rural": "Rural grouping"}),
        "Population": comp.population.round(-2).astype("Int64"),
        "Mfg jobs": X["people_mfg_emp"].round().astype("Int64"),
        "Mfg specialization (LQ)": X["people_mfg_lq"].round(2),
        "Mfg job growth 2019–24 (%)": X["comp_mfg_emp_growth_2019_2024_pct"].round(1),
        "Clean-mfg investment since 2022 ($M)": X["comp_cim_announced_since_2022_capex_musd"].round().astype("Int64"),
        "Heavy-industry emissions (kt CO2e)": X["decarb_ghgrp_industrial_tco2e"].round().astype("Int64"),
        "Industrial land near HV power (acres)": X["zone_acres_eligible_near_hv230"].round(-1).astype("Int64"),
        "Largest industrial cluster (acres)": X["zone_largest_cluster_acres"].round(-1).astype("Int64"),
        "Industrial power price (¢/kWh)": X["power_ind_price_mean_cents_kwh"].round(1),
        "Skilled-trades awards a year": X["people_skilled_trades_completions"].round().astype("Int64"),
        "_t": tier.map({"Tier 1": 1, "Tier 2": 2, "Tier 3": 3, "Not shortlisted": 4}).values,
        "_r": comp.rank_overall.values}).sort_values(["_t", "_r"]).drop(columns=["_t", "_r"])
    add("measures_all_regions", r14, {
        "type": "tables", "title": f"Look up any of the {n_all:,} candidate regions",
        "intro": ("Key measures behind the ratings for every candidate region. Search by name or state, or sort by "
                  "any column to rank the regions on it."),
        "notes": ("Blank: not published or no data. Mfg specialization is manufacturing's share of local private jobs "
                  "relative to the national share (1.0 = national average). Industrial land near HV power: acres in "
                  "100+ acre clusters within 3 miles of a 230 kV+ substation or line. Emissions exclude power plants."),
        "searchable": True, "rows_per_page": 20, "sticky_first": True})

    SPEC.write_text(json.dumps(charts, indent=1, ensure_ascii=False), encoding="utf-8")
    for c in charts:
        n = len(pd.read_csv(OUT / c["csv"]))
        print(f"{c["state_key"]:32s} {c['type']:20s} {n:5d} rows  {c['title']}")


if __name__ == "__main__":
    main()
