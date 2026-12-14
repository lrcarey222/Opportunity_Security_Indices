# AIZ Landscape Assessment — national pilot methodology

This pilot encodes the *AIZ Landscape Assessment Framework* (three phases, five Fit and five
Readiness submetrics, three priority tiers) as a reproducible database for every US county, and
builds on the Subnational Electro-Industrial Readiness System (`../Electro-Industrial-Geos`, V2).
Everything is configurable in `config/framework.yml`; the framework's `[PLACEHOLDER]` thresholds
are filled with pilot values that a reviewer should tune.

## Candidate geographies (the longlist)

The framework asks for candidates "consistent with well-understood regional identities, metro
areas, or commuter zones", and makes a *state* partner central. The national longlist therefore
uses:

* every **CBSA** (2023 OMB metro and micro areas) — or its **metropolitan division** in the 13
  CBSAs OMB splits — **split at state lines**, so each candidate has one state partner
  (`ST-M<code>`, e.g. `WA-M28420` Kennewick-Richland);
* **non-metro counties grouped by FCC Partial Economic Area within each state**
  (`ST-R<pea>`), the commuting-based regions the readiness system already scores.

That gives 1,366 candidates covering all 3,144 counties of the 50 states and DC. The AIZ itself
is a sub-regional zone, so Phase 1 also identifies **industrial-land clusters** ("zone nuclei")
inside each candidate; the profiles name the focal clusters.

All metrics are gathered at county level and rolled up to candidates: sums for counts, acres,
MW, dollars and emissions; employment-weighted means for location quotients and wages;
population-weighted means for prices and PEA/state scores; maxima for flags. Shares and growth
rates are **recomputed as ratios of candidate sums** (e.g. manufacturing job growth = sum of
2019-24 change / sum of 2019 base), because averaging small-county rates explodes (the QA pass
found county growth rates above 1,000%).

## Phase 1 — national industrial & geographic screening

| screen | framework question | pilot rule (framework placeholder) | source |
|---|---|---|---|
| Industrially zoned land | plausible concentration of land suitable for industry? | a contiguous industrial cluster >= **100 ac** *or* >= **500 ac** mapped industrial land (">= X contiguous acres or > X total acres") | OpenStreetMap industrial and port land use, clustered (polygons within ~150 m) |
| Critical infrastructure | near energy infrastructure that could support new demand? | a >= 100 ac cluster within **3 miles** of a **>= 230 kV** substation or line ("within X miles of a >= 150 kV substation or line"; US voltages step from 161 to 230 kV, and 161 kV is regional) | OSM substations; EIA Energy Atlas (HIFLD-derived) transmission lines |
| Industrial opportunity (Step 2) | credible industrial opportunity? | any of: >= 5,000 manufacturing jobs; manufacturing LQ >= 1.25 with >= 2,000 jobs; >= $250M clean-tech manufacturing investment; >= 1 Mt CO2e heavy-industry emissions | BLS QCEW 2024, Clean Investment Monitor, EPA GHGRP 2023 |

Candidates passing all three form the **shortlist**. Distances run from a cluster's edge,
approximated as centroid distance minus the radius of a circle of equal area.

**Restricted-site screen.** OSM tags many single-owner federal, laboratory, defense and test sites as
industrial land (the Transportation Technology Center in Pueblo, Los Alamos, Hanford, Stennis, Army
depots, proving grounds). These are not open to new industrial tenants, so clusters whose named
members are all such sites are dropped, and clusters whose largest named member is one have that
parcel removed (54 clusters dropped, 14 trimmed, about 149,000 acres). Oil and gas fields, mines and
solar/wind farms were already excluded at collection. Power-plant land is kept, because retiring
plant sites are themselves AIZ opportunities.

**Calibration.** The first national run used looser placeholders (50 ac, >= 1,000 manufacturing
jobs or LQ >= 1.0) and shortlisted 592 of 1,366 candidates, with 150 in Tier 1, too many to
distinguish priorities. The thresholds above shortlist 479 (land 1,030, infrastructure 668,
opportunity 754 pass individually).

**Correction (November 2026).** An earlier build measured distance to >= 230 kV *substations* only:
transmission-line voltages were read from an empty column, so lines never entered the screen or the
Power rating. With lines included, as the framework intends, the shortlist grew from 408 to 479 and
Tier 1 from 60 to 67; 57 of the earlier 60 Tier 1 candidates remain Tier 1.

## Phase 2 — ratings (Low 0 / Moderate 1 / High 2)

Ratings come in two layers:

1. **Public-data ratings** for every candidate (screening grade), described below.
2. **Research adjustments** (tag R) for a sample of Tier 1 candidates: desk research on anchor
   employers, sites, utility constraints, public champions and recent investments, which may move
   a rating one step with a cited rationale. These are recorded in `research_adjustments.csv`,
   keep the public rating alongside (`public_rating`), and pass an adversarial review before being
   applied. Readiness adjustments feed the derived Fit dimensions (Feasibility, Catalytic,
   Demonstration) before Phase 3 totals are computed.

Readiness dimensions follow the framework's rubric (core criterion). Fit dimensions without an
absolute rubric are **relative**: a weighted composite of national percentiles among shortlisted
candidates, High at the 70th percentile and above, Moderate from the 35th.

| dimension | public-data method | main sources |
|---|---|---|
| Industrial Competitiveness & Growth | composite: mfg jobs (scale), mfg LQ, mfg job growth 2019-24, clean-mfg investment since 2022, mfg GDP, readiness-system position and momentum (PEA), research universities/labs | QCEW, BEA CAGDP2, CIM, readiness system, IPEDS |
| Sector Decarbonization Potential | composite: clean-tech mfg investment, industrial decarbonization/clean-fuels investment, heavy-industry emissions (abatement opportunity), electro-industrial mfg jobs, best clean-tech sector fit (PEA) | CIM, GHGRP, QCEW, readiness system |
| Implementation Feasibility | rule: High if no readiness dimension is Low, state delivery capacity is at or above the median and Partner >= Moderate; Low if two or more readiness dimensions are Low or state capacity is in the bottom quartile with a Low Partner rating | derived; readiness-system execution |
| AIZ Catalytic Potential | relative composite: clean investment pipeline (25%), number of clean-tech projects (15%), **additionality** (20%: 1 where a shared, fixable constraint exists, i.e. Property, Power or Permitting Moderate; 0 where all three are already High, so business as usual would likely proceed; 0.5 otherwise), brownfield and retired-plant sites (20%), incentive stacking (10%), momentum (10%) | CIM, EPA, EIA-860M, DOE energy communities, OZ |
| Demonstration Value | relative points: how common the candidate's archetype is among shortlisted candidates, whether it faces common fixable challenges, energy-transition or disadvantaged-community relevance, state partner capacity, settlement size (mid-size metros and micropolitan areas score highest, as the most transferable) | derived |
| People | rubric: High = >= 10,000 mfg jobs (or LQ >= 1.25 with >= 4,000) **and** training aligned (a community/technical college and >= 150 skilled-trades awards a year); Moderate = >= 2,000 mfg jobs or a specialized smaller base | QCEW, IPEDS |
| Property | rubric: High = **two or more** clusters >= 250 ac (or one >= 500 ac) with rail mainline or port within 2 mi and a >= 115 kV substation within 3 mi (site choice for multiple tenants); Moderate = a cluster >= 50 ac | OSM, BTS NTAD rail, USACE ports, substations |
| Power | points around the proximity rubric: 2 = eligible cluster within 2 mi of >= 230 kV, 1 = within 5 mi of >= 115 kV; +0.5 eligible cluster within 3 mi of >= 345 kV backbone; ±0.5 readiness-system PEA interconnection execution (top/bottom third of shortlist); −0.5 industrial price above the 85th national percentile (−1 above the 95th); High >= 2.5, Moderate >= 1.0. A public-data High is **proximity-only** and carries Low confidence (see Phase 2 research) | substations/lines, readiness system, EIA-861 |
| Permitting | points: attainment status (and ozone severity), state regulatory ease (readiness system), state environmental policy act, state coordinated-permitting or certified-sites programs, established industrial land use | EPA Green Book, readiness system, state research |
| Partner | points: state policy intent and execution (readiness system), federal place-based designations/awards, EDD membership, ports, recent state/local incentive deal-making, state certified-sites program | readiness system, EDA/DOE, Good Jobs First |

`Policy, Regulatory, and Financing Environment` appears in the framework's illustrative profile but
not in its Phase 3 scoring table; it is rated in the profiles and excluded from totals, so the team
can decide whether it belongs.

### Confidence

Each rating carries a confidence (High/Medium/Low) from data coverage, capped by what public data
can show for that dimension (`confidence_ceiling`): Competitiveness and Decarbonization can reach
High; Feasibility, Catalytic, People, Property and Power at most Medium (headroom, vacancy, coalitions
are stakeholder questions); Permitting, Partner and Demonstration at most Low until engagement.

## Phase 2 desk research (pilot sample)

Eight Tier 1 candidates were researched, chosen to span archetypes and regions: Richmond VA, Reno NV,
Toledo OH, Kansas City (KS portion), Beaumont-Port Arthur TX, LaGrange GA, Birmingham AL and
Phoenix AZ. One research agent per candidate gathered 24-28 cited findings, focal-site notes,
interventions, stakeholder organizations and candidate-specific data gaps (all in the `evidence` and
`data_gap` tables and in the profiles). An adversarial reviewer then judged every proposed rating
change against the rubric, applied one standard across candidates, and spot-checked sources.

* 7 changes proposed, **6 accepted**: Power High → Moderate for Richmond, Reno, Kansas City KS and
  Phoenix (location-specific evidence that large loads need major transmission upgrades or wait for
  capacity, driven by data-center demand on the same utilities; Kansas City's public-data Power rating
  has since fallen to Moderate on its own after the method change below, so research there confirms
  rather than changes it); Permitting High → Moderate for
  Birmingham (EPA Region 4's Sept 2026 letter flags Jefferson County for the 2024 PM2.5 standard);
  People Moderate → High for LaGrange (a technical-college campus that IPEDS attributes to another
  county). Rejected: Partner Moderate → High for Phoenix (evidence showed deal-making capacity already
  captured, not interagency AIZ-type leadership).
* The reviewer also proposed harmonizing Beaumont-Port Arthur's Power rating downward, but this was
  not applied: the researcher did not propose it and its key source could not be verified.
* 5 findings whose sources could not be verified or did not say what was claimed were dropped.
* Research lowered the Readiness totals of five regions but moved none of them to a different tier
  (checked by re-scoring without the adjustments). Research and review were run by AI research
  agents with every source cited; the team should spot-check before citing findings externally.

**Method change prompted by the review.** Research corrected Power in one direction only, so
researched candidates would carry a capacity penalty that unresearched candidates escape. Two
changes apply to every candidate: the "retired generation = freed capacity" bonus was removed
(retired plants' interconnection rights are typically re-used by new gas or data centers, or
retirements deferred), and every public-data Power High is labelled *proximity-only, capacity
unverified* with Low confidence. A national large-load capacity-stress indicator is the main open
data gap (`config/data_gaps.yml`). Research that finds a constraint can also raise Catalytic
Potential through the additionality term; this is intended by the framework but should be read with
care.

## Phase 3 — comparison and tiers

Fit and Readiness are each summed out of 10 (High 8-10, Moderate 4-7, Low 0-3). Tiers follow the
framework: **Tier 1** = High Fit and Moderate-to-High Readiness; **Tier 2** = Moderate Fit and
Moderate-to-High Readiness; **Tier 3** = Low Fit or Low Readiness. Candidates that fail Phase 1 are
"Not shortlisted". Within a tier, candidates are ordered by Fit, then Readiness, then the mean of
the competitiveness, decarbonization and catalytic composites.

### Archetypes

Each shortlisted candidate gets one archetype (first match wins), used for Demonstration Value and for
reading the tiers: **Port & heavy-industry complex** (a port and >= 1 Mt heavy-industry emissions);
**Large-metro advanced-manufacturing core** (>= 1M people and >= 50,000 manufacturing jobs);
**Coal-transition community** (>= 300 MW coal retired since 2015 or scheduled to retire, or >= 2
directly affected coal-closure tracts; not large metros); **Grid-constrained growth corridor**
(>= $1B clean-investment pipeline but Power not High); **Rural/small-metro large-site corridor**
(micropolitan or rural with a >= 250 ac cluster); otherwise **Diversified industrial region**.

## Results (pilot run, November 2026)

| | count |
|---|---|
| Longlist (candidate geographies) | 1,366 |
| Shortlist (pass Phase 1) | 479 |
| Tier 1 – Priority Pilot Candidates | 67 |
| Tier 2 – Emerging Opportunities | 270 |
| Tier 3 – Long-Term or Lower-Priority | 142 |

Tier 1 spans 26 states: diversified industrial regions (21), port and heavy-industry complexes (16),
coal-transition communities (15), grid-constrained growth corridors (8), large-metro manufacturing
cores (6) and one rural large-site corridor. The weakest readiness dimension is most often Proactive
State Partner (51 of 67), then Permitting (32) and Power (27), the stakeholder-dependent dimensions
where public data is weakest. 35 of the 67 rate High on Power from proximity alone.

## Known limitations

* OpenStreetMap shows industrial land **use**, not zoning or vacancy, and its completeness varies.
* Proximity to high-voltage infrastructure is not capacity: substation headroom and
  load-interconnection timelines are the single most important gap for Power.
* QCEW suppresses small cells; electro-industrial subsector employment is understated in rural
  counties.
* PEA- and state-level context (readiness system, state policy) is shared by every candidate in
  that PEA or state.
* Relative cutoffs make Fit ratings a ranking among shortlisted candidates, not an absolute bar.
* Announced clean-tech investment (CIM) overstates what is proceeding after the 2025 federal policy
  changes; research found paused, cancelled or repurposed projects in most researched candidates.
* Attainment status will change when 2024 PM2.5 designations are made (due February 2027).
* "State regulatory ease" is a weak proxy where a local agency issues air permits (e.g. Jefferson
  County AL, Washoe NV, Maricopa AZ).
* OSM focal clusters can be power-plant footprints or built-out districts; the research notes in
  each profile name the more plausible AIZ sites.
* People High is common among Tier 1 candidates (the rubric thresholds are low), so it separates
  candidates little at the top.
* Partner mixes state clean-industry policy intent with delivery capacity; the team should rule on
  which the framework intends (see `config/data_gaps.yml`).
