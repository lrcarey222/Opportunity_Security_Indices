"""Prepare the datasets and chart specs for a Datawrapper explainer series on the AIZ methodology.

Writes outputs/datawrapper/NN_<slug>.csv for each chart and outputs/datawrapper/charts.json (title, type,
intro, notes, colours and settings). Nothing here talks to Datawrapper; build_explainer.py does that.
Every number in the copy is computed from the database, and the claims the copy makes are asserted.

    python scripts/datawrapper/prepare_explainer.py
"""
from __future__ import annotations

import json
import sqlite3
import sys
from pathlib import Path

import numpy as np
import pandas as pd

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
from common import DB_PATH, INTERIM, OUTPUTS  # noqa: E402

OUT = OUTPUTS / "datawrapper"
SOURCE = ("RMI analysis of BLS QCEW, BEA, EIA, EPA, Clean Investment Monitor, OpenStreetMap, LBNL and "
          "other public data; Subnational Electro-Industrial Readiness System")

# validated palettes (dataviz validator, light mode, --ordinal)
TIER_LBL = {"Tier 1": "Tier 1 – priority pilot candidates", "Tier 2": "Tier 2 – emerging opportunities",
            "Tier 3": "Tier 3 – longer term", "Not shortlisted": "Not shortlisted"}
TIER = {TIER_LBL["Tier 1"]: "#184f95", TIER_LBL["Tier 2"]: "#3987e5", TIER_LBL["Tier 3"]: "#86b6ef",
        "Not shortlisted": "#e4e3df"}
RATING = {"High": "#184f95", "Moderate": "#3987e5", "Low": "#86b6ef"}
SETTLE = {"Large metro (1M+ people)": "#8a3510", "Metro": "#c0501f", "Micropolitan": "#eb6834",
          "Rural grouping (outside metro and micro areas)": "#f29c76"}
LAND = {"No power-ready land mapped": "#e4e3df", "Under 250 acres": "#86b6ef", "250–1,000 acres": "#3987e5",
        "1,000–5,000 acres": "#1c5cab", "5,000+ acres": "#0d366b"}
BAR = "#2a78d6"

# Connecticut planning regions / Alaska split -> legacy county FIPS, for basemaps that predate them
LEGACY_PAIRS = [("09110", "09003"), ("09110", "09013"), ("09120", "09001"), ("09130", "09007"), ("09170", "09009"),
                ("09150", "09015"), ("09160", "09005"), ("09180", "09011"), ("02063", "02261")]
DIM_LABEL = {
    "fit_competitiveness": "Competitiveness & growth", "fit_decarbonization": "Decarbonization potential",
    "fit_feasibility": "Implementation feasibility", "fit_catalytic": "Catalytic potential",
    "fit_demonstration": "Demonstration value", "rdy_people": "People (workforce)",
    "rdy_property": "Property (land & sites)", "rdy_power": "Power (nearness to the grid)",
    "rdy_permitting": "Permitting", "rdy_partner": "State partner"}
CONSTRAINT_LBL = {"Proactive State Partner": "State partner", "People": "People", "Property": "Property",
                  "Power": "Power", "Permitting": "Permitting"}
ARCH = {"Grid-constrained growth corridor": "Investment corridor, power not rated High",
        "Port & heavy-industry complex": "Port & heavy-industry complex",
        "Large-metro advanced-manufacturing core": "Large-metro manufacturing core",
        "Coal-transition community": "Coal-transition community",
        "Rural/small-metro large-site corridor": "Rural or small-metro large-site corridor",
        "Diversified industrial region": "Diversified industrial region"}
LBL = {0: "Low", 1: "Moderate", 2: "High"}


def with_legacy(df: pd.DataFrame) -> pd.DataFrame:
    """Add rows keyed by legacy FIPS so the map also works on pre-2022 county basemaps."""
    extra = [df[df.fips == new].iloc[[0]].assign(fips=old) for new, old in LEGACY_PAIRS
             if (df.fips == new).any() and not (df.fips == old).any()]
    return pd.concat([df] + extra, ignore_index=True)


def constraints(b: str) -> str:
    parts = [p.strip() for p in str(b).split(",") if p.strip()]
    if parts == ["none"]:
        return "None (all High)"
    return ", ".join(CONSTRAINT_LBL.get(p, p) for p in parts)


def main() -> None:
    OUT.mkdir(parents=True, exist_ok=True)
    for old in OUT.glob("[0-9][0-9]_*.csv"):
        old.unlink()
    con = sqlite3.connect(DB_PATH)
    comp = pd.read_sql("select * from candidate_comparison", con)
    scr = pd.read_sql("select * from phase1_screening", con)
    gc = pd.read_sql("select county_fips, county_name, state, candidate_id from geo_county", con)
    zones = pd.read_sql("select county_fips, acres, mi_hv_230 from industrial_zone", con)
    rating = pd.read_sql("select candidate_id, dimension_id, rating, public_rating from rating", con)
    log = pd.read_csv(INTERIM / "phase2_research__adjustment_log.csv")
    for c in ("acres", "mi_hv_230"):
        zones[c] = pd.to_numeric(zones[c], errors="coerce")
    short = comp[comp.shortlisted == 1].copy()
    t1 = comp[comp.priority_tier == "Tier 1"].copy()
    n_short, n_t1 = len(short), len(t1)
    charts = []

    def add(slug, df, spec):
        n = len(charts) + 1
        fn = f"{n:02d}_{slug}.csv"
        df.to_csv(OUT / fn, index=False)
        charts.append({"n": n, "slug": slug, "csv": fn, "source_name": SOURCE, **spec})

    # 1 ------------------------------------------------------------- longlist map
    settle_map = {"Large metro": "Large metro (1M+ people)", "Metro": "Metro", "Micropolitan": "Micropolitan",
                  "Rural": "Rural grouping (outside metro and micro areas)"}
    d = gc.merge(comp[["candidate_id", "candidate_name", "settlement_type"]], on="candidate_id", how="left")
    m1 = pd.DataFrame({"fips": d.county_fips, "County": d.county_name + ", " + d.state,
                       "Candidate region": d.candidate_name, "Region type": d.settlement_type.map(settle_map)})
    vc = comp.settlement_type.value_counts()
    add("candidate_regions_map", with_legacy(m1), {
        "type": "d3-maps-choropleth", "basemap_hint": "counties", "key": "fips", "value": "Region type",
        "title": f"Step 1: Every US county belongs to one of {len(comp):,} candidate regions",
        "intro": ("To find where an Advanced Industrial Zone (AIZ) could work, we start from places people already "
                  "recognize: metro and micropolitan areas, split at state lines so each has a single state partner. "
                  "Counties outside them are grouped by economic area within each state. That gives "
                  f"{vc.get('Large metro', 0)} large metros, {vc.get('Metro', 0)} other metros, "
                  f"{vc.get('Micropolitan', 0)} micropolitan areas and {vc.get('Rural', 0)} rural groupings."),
        "notes": ("Metro and micropolitan areas are the federal government's 2023 definitions (metropolitan divisions "
                  "where they exist). Rural groupings use FCC Partial Economic Areas, regions the FCC defines from "
                  "commuting and trade ties."),
        "categories": SETTLE,
        "tooltip": {"title": "{{ candidate_region }}", "body": "{{ county }} · {{ region_type }}",
                    "fields": {"candidate_region": "Candidate region", "county": "County", "region_type": "Region type"}}})

    # 2 ------------------------------------------------------------- the three screens (nested funnel)
    land = scr.pass_industrial_land.astype(bool)
    infra = scr.pass_critical_infrastructure.astype(bool)
    sl = scr.shortlisted.astype(bool)
    assert (infra <= land).all() and (sl <= infra).all()  # each bar is a subset of the one above
    funnel = pd.DataFrame({"Screen": ["All candidate regions", "…with a large block of industrial land",
                                      "…and some of it near high-voltage power", "…and a real industrial base (the shortlist)"],
                           "Candidate regions": [len(scr), int(land.sum()), int(infra.sum()), int(sl.sum())]})
    add("three_screens", funnel, {
        "type": "d3-bars", "title": f"Step 2: Three screens narrow {len(scr):,} regions to a shortlist of {int(sl.sum())}",
        "intro": ("The first screen asks three yes/no questions. Is there enough industrial land? Is some of it within "
                  "a few miles of high-voltage power lines or substations? And is there a real industrial base to "
                  "build on? Each bar keeps only the regions that also passed the steps above it."),
        "notes": ("Industrial land is existing industrial and port land use mapped in OpenStreetMap (not zoning, and "
                  "not necessarily vacant): a cluster of 100+ contiguous acres, or 500+ acres in total. Federal labs, "
                  "test ranges and military depots are removed. Near power means a 100+ acre cluster within 3 miles "
                  "of a 230-kilovolt or larger substation or transmission line. A real industrial base means at least "
                  "one of: 5,000+ manufacturing jobs; manufacturing's share of local jobs at least 1.25 times the "
                  "national share, with 2,000+ such jobs; $250M+ of clean-tech manufacturing investment; or 1 million+ "
                  "tons a year of greenhouse-gas emissions from heavy industry."),
        "bar_color": BAR})

    # 3 ------------------------------------------------------------- power-ready industrial land map
    elig = zones[(zones.acres >= 100) & (zones.mi_hv_230 <= 3)].groupby("county_fips").acres.sum()
    a = gc.county_fips.map(elig).fillna(0)
    bins = pd.cut(a, [0, 1e-9, 250, 1000, 5000, np.inf], labels=list(LAND), right=False)
    m3 = pd.DataFrame({"fips": gc.county_fips, "County": gc.county_name + ", " + gc.state,
                       "Acres": a.round(-1).astype(int), "Power-ready industrial land": bins.astype(str)})
    assert m3["Power-ready industrial land"].isin(LAND).all()
    n_cty = int((a > 0).sum())
    add("power_ready_land_map", with_legacy(m3), {
        "type": "d3-maps-choropleth", "basemap_hint": "counties", "key": "fips", "value": "Power-ready industrial land",
        "title": "Big industrial sites near high-voltage power are concentrated, not everywhere",
        "intro": (f"Acres of mapped industrial land, in clusters of 100+ acres, within 3 miles of a 230-kilovolt or "
                  f"larger substation or transmission line. {n_cty:,} of 3,144 counties have any."),
        "notes": ("Land use, not zoning or vacancy: the acres include existing plants, rail yards and utilities, and show "
                  "where industrial land and big power lines coincide, not that grid capacity is available. Clusters "
                  "are counted in the county of their center. OpenStreetMap is crowd-sourced, so some rural counties "
                  "show none because nothing has been mapped."),
        "categories": LAND,
        "tooltip": {"title": "{{ county }}", "body": "{{ acres }} acres",
                    "fields": {"county": "County", "acres": "Acres"}}})

    # 4 ------------------------------------------------------------- the ten ratings (table)
    t4 = pd.DataFrame([
        ["Fit", DIM_LABEL["fit_competitiveness"], "Manufacturing jobs, specialization and growth; clean-manufacturing investment since 2022; manufacturing GDP; research universities", "Well"],
        ["Fit", DIM_LABEL["fit_decarbonization"], "Clean-tech manufacturing and industrial-decarbonization investment; heavy-industry emissions; jobs in electrification-related manufacturing", "Well"],
        ["Fit", DIM_LABEL["fit_feasibility"], "How many readiness ratings are Low, plus the state's track record of delivering", "Partly"],
        ["Fit", DIM_LABEL["fit_catalytic"], "Investment pipeline; brownfields and retired power plants; incentive stacking; and whether a shared, fixable constraint exists that a zone could resolve", "Partly"],
        ["Fit", DIM_LABEL["fit_demonstration"], "How common the region's type is, whether it faces common challenges, energy-transition relevance, settlement size", "Poorly (needs engagement)"],
        ["Readiness", DIM_LABEL["rdy_people"], "Manufacturing workforce and aligned technical training", "Partly"],
        ["Readiness", DIM_LABEL["rdy_property"], "Large mapped industrial land clusters near rail or a port and a high-voltage (115 kV+) substation", "Partly"],
        ["Readiness", DIM_LABEL["rdy_power"], "Distance from industrial land to 230 kV+ and 345 kV+ lines and substations; interconnection track record; industrial electricity price", "Partly (a High rating: poorly)"],
        ["Readiness", DIM_LABEL["rdy_permitting"], "Air-quality status; state regulatory climate and permitting programs", "Poorly (needs engagement)"],
        ["Readiness", DIM_LABEL["rdy_partner"], "State policy intent and delivery capacity; federal place-based awards; regional development organizations", "Poorly (needs engagement)"],
    ], columns=["Group", "Rating", "What public data measures", "How well public data can measure it"])
    add("ten_ratings_table", t4, {
        "type": "tables", "title": "Step 3: Ten ratings, each Low, Moderate or High",
        "intro": ("Each shortlisted region gets five Fit ratings (would an AIZ matter here?) and five Readiness ratings "
                  "(could one get built here soon?). Some can be measured well from public data; others need "
                  "conversations with utilities, agencies and local leaders."),
        "notes": ("Competitiveness, decarbonization, catalytic and demonstration ratings are ranked within the shortlist: "
                  "roughly the top 30% are High and the bottom 35% Low. A High Power rating rests on nearness to the "
                  "grid alone, so it is treated as unverified until the utility confirms capacity.")})

    # 5 ------------------------------------------------------------- rating distribution (stacked bars)
    rows = []
    for dmn, lab in DIM_LABEL.items():
        v = short[dmn].map(LBL).value_counts()
        grp = "Fit" if dmn.startswith("fit") else "Readiness"
        rows.append([f"{grp}: {lab}", int(v.get("Low", 0)), int(v.get("Moderate", 0)), int(v.get("High", 0))])
    t5 = pd.DataFrame(rows, columns=["Rating", "Low", "Moderate", "High"])
    rdy = t5[t5.Rating.str.startswith("Readiness")].set_index("Rating")
    prop_low = int(rdy.loc[f"Readiness: {DIM_LABEL['rdy_property']}", "Low"])
    power_low = int(rdy.loc[f"Readiness: {DIM_LABEL['rdy_power']}", "Low"])
    partner_high = int(rdy.loc[f"Readiness: {DIM_LABEL['rdy_partner']}", "High"])
    assert prop_low == 0 and power_low <= 0.02 * n_short and partner_high == rdy.High.min()
    add("rating_distribution", t5, {
        "type": "d3-bars-stacked",
        "title": "Shortlisted regions rarely fall short on land or power; a visible state partner is the rarest strength",
        "intro": (f"Number of the {n_short} shortlisted regions at each level. Every one already passed the land and "
                  f"power screens, so almost none rate Low on Property ({prop_low}) or Power ({power_low}). Only "
                  f"{partner_high} rate High on State partner."),
        "notes": ("Competitiveness, decarbonization and catalytic ratings are ranked within the shortlist (bottom 35% "
                  "Low, top 30% High), so those three bars are identical by design."),
        "series_colors": RATING})

    # 6 ------------------------------------------------------------- what research changed
    pub = rating.set_index(["candidate_id", "dimension_id"])
    r = log.copy()
    r["accept"] = r.accept.astype(str).str.lower() == "true"
    r["public_now"] = [pub.loc[(a_, b_), "public_rating"] for a_, b_ in zip(r.candidate_id, r.dimension_id)]
    r["final_now"] = [pub.loc[(a_, b_), "rating"] for a_, b_ in zip(r.candidate_id, r.dimension_id)]
    names = comp.set_index("candidate_id").candidate_name
    why = {
        ("VA-M40060", "rdy_power"): "The region's prime industrial park, which already hosts a Google data center, depends on new 230 kV lines not finished until late 2028",
        ("NV-M39900", "rdy_power"): "NV Energy says it lacks the power to serve a data-center developer's projects at the Tahoe-Reno Industrial Center right away",
        ("KS-M28140", "rdy_power"): "A grid-operator study found $574–600M of upgrades, including new 345 kV lines, needed to serve new loads near De Soto",
        ("AZ-M38060", "rdy_power"): "Phoenix's main utilities (APS and SRP) told regulators large-load requests exceed what they can serve",
        ("AL-M13820", "rdy_permitting"): "EPA warned Jefferson County may not meet the new 2024 fine-particle (PM2.5) air standard, which would make permits for big new sources harder",
        ("GA-M29300", "rdy_people"): "Federal college data count a local technical-college campus under its main campus in another county, so the region's training was missed",
        ("AZ-M38060", "rdy_partner"): "The evidence showed strong deal-making, already counted, rather than zone-style coordination across agencies",
    }

    def change(x):
        if not x.accept:
            return f"{x.public_now} (proposal to raise rejected)" if x.proposed_rating > x.public_now else \
                f"{x.public_now} (proposal rejected)"
        if x.public_now == x.final_now:
            return f"{x.final_now} (confirmed; public data now agrees)"
        return f"{x.public_now} → {x.final_now}"
    t6 = pd.DataFrame({"Region": r.candidate_id.map(names), "Rating": r.dimension_id.map(DIM_LABEL),
                       "Change": r.apply(change, axis=1),
                       "Why": [why[(a_, b_)] for a_, b_ in zip(r.candidate_id, r.dimension_id)]})
    n_acc = int(r.accept.sum())
    power_cut = r[r.accept & (r.dimension_id == "rdy_power") & (r.public_now != r.final_now)]
    power_conf = r[r.accept & (r.dimension_id == "rdy_power") & (r.public_now == r.final_now)]
    assert len(power_cut) == 3 and list(power_conf.candidate_id) == ["KS-M28140"]
    researched = sorted(set(pd.read_csv(INTERIM / "phase2_research__evidence.csv").geo_id))
    no_prop = [names[c] for c in researched if c not in set(r.candidate_id)]
    add("research_checks", t6, {
        "type": "tables",
        "title": "Step 4: Checking the ratings – desk research on eight Tier 1 regions mostly found grid limits",
        "intro": (f"For eight of the {n_t1} Tier 1 regions, AI research agents gathered cited public evidence and "
                  f"proposed rating changes; a separate adversarial review re-checked the sources against the rubric and "
                  f"accepted {n_acc} of {len(r)}. Three lowered Power from High to Moderate (Richmond, Reno, Phoenix). "
                  "In Kansas City, research reached the Moderate rating that public data now also gives. The common "
                  "thread: data-center demand is taking grid capacity that nearness to power lines can't reveal."),
        "notes": (f"Ratings move at most one step and need specific, cited evidence. {' and '.join(no_prop)} were also "
                  "researched; no changes were proposed. No researched region changed tier. Because research only "
                  "ever lowered Power, every High Power rating based on nearness alone is flagged as unverified.")})

    # 7 ------------------------------------------------------------- Fit x Readiness bubbles
    g = short.groupby(["fit_total", "readiness_total"]).agg(n=("candidate_id", "size"), tier=("priority_tier", "first"),
                                                           names=("candidate_name", lambda s: "; ".join(list(s)[:3])))
    assert short.groupby(["fit_total", "readiness_total"]).priority_tier.nunique().max() == 1
    g = g.reset_index()
    t7 = pd.DataFrame({"Fit (out of 10)": g.fit_total.astype(int), "Readiness (out of 10)": g.readiness_total.astype(int),
                       "Regions": g.n.astype(int), "Priority tier": g.tier.map(TIER_LBL),
                       "Examples": g.names + np.where(g.n > 3, "; …", "")})
    tc = short.priority_tier.value_counts()
    add("fit_readiness_bubbles", t7, {
        "type": "d3-scatter-plot",
        "title": f"Step 5: Only {n_t1} of {n_short} shortlisted regions pair High Fit with at least Moderate Readiness",
        "intro": ("Each rating scores 0, 1 or 2, so Fit and Readiness each run from 0 to 10. Tier 1 needs High Fit "
                  "(8+) and at least Moderate Readiness (4+). Tier 2 is Moderate Fit (4–7) with Moderate or High "
                  f"Readiness. Everything else is Tier 3. Counts: Tier 1 {tc.get('Tier 1', 0)}, "
                  f"Tier 2 {tc.get('Tier 2', 0)}, Tier 3 {tc.get('Tier 3', 0)}."),
        "notes": "Each circle is one combination of scores, sized by how many regions share it.",
        "x": "Fit (out of 10)", "y": "Readiness (out of 10)", "color": "Priority tier", "size": "Regions",
        "categories": {k: v for k, v in TIER.items() if k != "Not shortlisted"},
        "tooltip": {"title": "{{ regions }} region(s): Fit {{ fit }}, Readiness {{ readiness }}",
                    "body": "{{ priority_tier }}<br>{{ examples }}",
                    "fields": {"regions": "Regions", "fit": "Fit (out of 10)", "readiness": "Readiness (out of 10)",
                               "priority_tier": "Priority tier", "examples": "Examples"}}})

    # 8 ------------------------------------------------------------- tier map
    d = gc.merge(comp[["candidate_id", "candidate_name", "priority_tier", "rank_overall", "fit_total",
                       "readiness_total", "archetype", "shortlisted"]], on="candidate_id", how="left")
    details = [f"{t} · rank {int(rk)}<br>Fit {int(f)}/10 · Readiness {int(rd)}/10<br>{ARCH.get(ar, ar)}"
               if s == 1 else "Did not pass the first-stage screens"
               for s, t, rk, f, rd, ar in zip(d.shortlisted, d.priority_tier, d.rank_overall, d.fit_total,
                                              d.readiness_total, d.archetype)]
    m8 = pd.DataFrame({"fips": d.county_fips, "Region": d.candidate_name,
                       "Priority tier": d.priority_tier.map(TIER_LBL), "Details": details})
    west = {"WA", "OR", "CA", "NV", "ID", "MT", "WY", "UT", "CO", "AZ", "NM", "AK", "HI"}
    n_west = int(t1.state.isin(west).sum())
    assert n_west <= 6
    add("priority_tiers_map", with_legacy(m8), {
        "type": "d3-maps-choropleth", "basemap_hint": "counties", "key": "fips", "value": "Priority tier",
        "title": f"The result: {n_t1} Tier 1 regions in {t1.state.nunique()} states – a list for closer study, not picks",
        "intro": ("On public data, Tier 1 regions combine High Fit with at least Moderate Readiness. They cluster in the "
                  f"industrial Midwest, the Southeast and the Gulf Coast, with {n_west} in the West."),
        "notes": ("Screening-grade ratings from public data, plus desk research for eight Tier 1 regions. The next step "
                  "is conversations with states, utilities and local leaders – not site selection."),
        "categories": TIER,
        "tooltip": {"title": "{{ region }}", "body": "{{ details }}",
                    "fields": {"region": "Region", "details": "Details"}}})

    # 9 ------------------------------------------------------------- Tier 1 table
    researched_set = set(researched)
    t9 = pd.DataFrame({"Rank": t1.rank_overall.astype(int),
                       "Region": t1.candidate_name + np.where(t1.candidate_id.isin(researched_set), " *", ""),
                       "Fit": t1.fit_total.astype(int), "Readiness": t1.readiness_total.astype(int),
                       "Weakest readiness rating(s)": t1.binding_constraint.map(constraints)})
    t1_power_hi = int((t1.rdy_power == 2).sum())
    add("tier1_table", t9, {
        "type": "tables", "title": f"The {n_t1} Tier 1 regions: High Fit and at least Moderate Readiness",
        "intro": "Ranked by Fit, then Readiness, then the strength of their competitiveness, decarbonization and catalytic ratings.",
        "notes": ("Fit and Readiness are out of 10. Weakest readiness ratings are those rated Low or, where none is Low, "
                  f"those rated Moderate. * Desk-researched. {t1_power_hi} of the {n_t1} rate High on Power from nearness "
                  "to the grid alone; capacity is unconfirmed. Many regions share scores, so small rank differences "
                  "mean little."),
        "searchable": True, "rows_per_page": 15})

    # 10 ------------------------------------------------------------ Tier 1 by type
    t10 = t1.archetype.map(ARCH).value_counts().rename_axis("Type").reset_index(name="Tier 1 regions")
    top3 = list(t10.Type.head(3))
    assert set(top3) == {"Diversified industrial region", "Port & heavy-industry complex", "Coal-transition community"}
    add("tier1_types", t10, {
        "type": "d3-bars", "title": "Tier 1 spans diversified industrial regions, ports and coal communities",
        "intro": (f"Diversified industrial regions, port and heavy-industry complexes and coal-transition communities make "
                  f"up {int(t10['Tier 1 regions'].head(3).sum())} of the {n_t1} Tier 1 regions. That variety matters for "
                  "what a pilot could show other places."),
        "notes": ("Each region gets one type, checked in this order: port and heavy industry (a port plus 1 million+ tons "
                  "a year of heavy-industry greenhouse-gas emissions); large-metro manufacturing core (1M+ people and "
                  "50,000+ manufacturing jobs); coal transition (not large metros; 300+ MW of coal power retired since "
                  "2015 or due to retire, or two or more census tracts federally designated as hit by coal closures); "
                  "investment corridor ($1B+ of announced clean investment but Power not rated High); rural or "
                  "small-metro large-site corridor (a 250+ acre cluster); otherwise diversified."),
        "bar_color": BAR})

    # 11 ------------------------------------------------------------ weakest readiness in Tier 1
    cnt = {}
    for b in t1.binding_constraint:
        for x in [y.strip() for y in str(b).split(",") if y.strip() and y.strip() != "none"]:
            cnt[CONSTRAINT_LBL.get(x, x)] = cnt.get(CONSTRAINT_LBL.get(x, x), 0) + 1
    t11 = (pd.Series(cnt).sort_values(ascending=False).rename_axis("Readiness rating")
           .reset_index(name="Tier 1 regions where it is weakest"))
    assert list(t11["Readiness rating"].head(3)) == ["State partner", "Permitting", "Power"]
    n_all_high = int((t1.binding_constraint == "none").sum())
    add("tier1_weakest", t11, {
        "type": "d3-bars", "title": "Where Tier 1 ratings are weakest: state partners, permitting and power",
        "intro": (f"Number of the {n_t1} Tier 1 regions in which each readiness rating is lowest. These are also the "
                  "areas public data sees least clearly, so a low rating can mean missing information as much as a real "
                  "barrier. That is why engagement with states, agencies and utilities should start here."),
        "notes": (f"A region counts under more than one rating when they tie. {n_all_high} regions rate High on all "
                  "five. State partner ratings rest largely on statewide data, so regions in one state usually share "
                  "a rating."),
        "bar_color": BAR})

    # 12 ------------------------------------------------------------ what public data can't tell us
    t12 = pd.DataFrame([
        ["Power", "Whether substations can take big new loads, and how long a connection would take, as data centers compete for the same capacity",
         "Utilities, grid operators, state utility commissions"],
        ["Property", "Which industrial land is actually zoned, vacant and for sale, and what it would cost to prepare",
         "Local planners, port authorities, commercial parcel data"],
        ["Permitting", "Local approval timelines and track record; pending air-quality designations",
         "County and city planning departments, state environmental agencies, EPA"],
        ["State partner", "Whether there is a public champion willing to convene partners and commit money",
         "Governors' offices, state economic-development agencies, regional development districts"],
        ["People", "Union and apprenticeship pipelines, and community priorities or opposition",
         "Building trades, workforce boards, community organizations, tribal governments"],
        ["Catalytic potential", "Which infrastructure needs firms share, and what fixing them together would cost",
         "Joint sessions with utilities, ports, developers and anchor firms"],
    ], columns=["Rating", "What public data can't show", "Who can tell us"])
    add("data_gaps", t12, {
        "type": "tables", "title": "What public data can't tell us yet – and who can",
        "intro": ("The public-data ratings are a starting point. The questions that matter most for a pilot are ones "
                  "only conversations, or commercial data, can answer."),
        "notes": "The full list of data gaps and recommended engagement is in the assessment workbook."})

    (OUT / "charts.json").write_text(json.dumps(charts, indent=1, ensure_ascii=False), encoding="utf-8")
    for c in charts:
        n = len(pd.read_csv(OUT / c["csv"]))
        print(f"{c['n']:02d} {c['type']:20s} {n:5d} rows  {c['title']}")


if __name__ == "__main__":
    main()
