# J. Anchor role of US auto manufacturing

How important are US auto manufacturing capabilities to the wider economy and to future competitiveness? This output answers that dimension by dimension. Each part measures one channel through which an anchor industry can matter. Nothing is combined into a score, and none of it identifies a causal effect.

| Part | Question | Files | Script |
|---|---|---|---|
| J1 | For which US supplier industries is the auto industry the largest buyer of their intermediate sales? | `J1_*`, `README_J1.md` | `scripts/capability_space/diag_anchor_customers.R` |
| J2 | Where is the auto industry a large share of a county's manufacturing jobs? | `J2_*` (below) | `scripts/capability_space/diag_anchor_regions.R` |
| J3 | How many of the registry capabilities named by other technologies' mappings (AI-drafted, unreviewed) are also named by the auto pilot, and how many needs fall outside the registry? | `J3_*`, `README_J3.md` | `scripts/capability_space/diag_option_value.R` |
| J4 | What happened in counties around assembly-plant openings and closures? | `J4_*` (below) | `scripts/capability_space/diag_anchor_events.R` |
| J5 | How large a share of US business R&D does the auto industry perform and fund, and how R&D-intensive is it? | `J5_*`, `README_J5.md` | `scripts/capability_space/diag_anchor_rd.R` |
| J6 | How large a buyer of production equipment (metalworking machinery, tooling, robots) is the auto industry? | `J6*`, `README_J6.md` | `scripts/capability_space/diag_anchor_capex.R` |

The literature on anchor exit and the industrial commons is in the Evidence Base (eight studies added 2026-12-20; links in `data/capability_space/literature/links_anchor.csv`; Outputs H and I).

## J1 in one line

On the domestic basis (sales of US-produced output; BEA 2017 Use table minus BEA's import matrix), motor vehicles are the largest buying industry group for 14 commodities. Twelve are manufacturing supplier industries:
- other engine equipment (51% of domestic intermediate sales);
- nonferrous foundries (49%);
- custom roll forming (39%);
- industrial speed changers and drives (36%);
- fluid power machinery (36%);
- storage batteries (36%);
- hoses and belting (34%);
- leather products (33%);
- tires (25%);
- other rubber products (21%);
- glass (16%);
- carpets (51%).

The other two are not supplier industries in the intended sense: a wholesale margin row (423100) and computers (334111), whose intermediate use is about 2% of their total use. On the all-origin basis the count is 16. Machine tools and special dies, jigs and fixtures go mostly into equipment investment (71-75% of their use), which the intermediate table does not attribute to buyers, so their intermediate shares (11-13%) understate autos' role as a customer. Details and limits are in `README_J1.md`.

## J5 in one line

On NCSES BERD, autos (NAICS 3361-63) performed $31.8 billion of domestic R&D in 2024: 4.2% of all industries' and 7.9% of manufacturing's (4.9-5.9% of all industries in 2013-2019, before and after the 2018 coverage break). Among 58 non-overlapping industry rows autos rank 7-8, bounded by withheld rows and the published parent totals. About 11.7 of every 100 auto employees work in R&D (all industries 9.2). BEA's separate funder-basis measure (R&D investment) gives motor vehicles 16.8% of business R&D investment in 1959 and 4.4% in 2025. The two measures are never combined. Details and limits are in `README_J5.md`.

## J6 in one line

Autos are the largest investing industry in BEA's metalworking-machinery asset type in every year since 1990 except 2007-2009, with 23.1% of all-industry investment in 2024. In the 1997 capital flow table (the only benchmark) autos bought 34.1% of metal-cutting machine tools and 23.8% of special dies, tools, jigs and fixtures. On Census ACES, autos bought 15-22% of all US robotic equipment in 2019-2022 (22-34% of manufacturing's), the largest manufacturing line each year. These are capital purchases that J1's intermediate-sales view does not see. BEA's industry-by-asset detail is partly modelled; details and limits are in `README_J6.md`.

## J2. Regional dependence (county auto employment, bounded)

**What is shown.**
- **Bounds instead of values.** County employment in NAICS 3361-3363 is withheld for most counties that host an assembly plant, in both CBP and QCEW, because one employer dominates the cell. CBP still publishes establishment counts by employment-size class, so each county's auto employment is bracketed:
  - lower bound = Σ establishments × class lower limit, where the pre-2017 "1 to 4" class counts from 0 because it includes establishments with no mid-March employees;
  - upper bound = Σ establishments × class upper limit, capped by the county's manufacturing (or, failing that, total) employment;
  - where CBP reports the employment cell itself, it is used exactly;
  - a missing establishment count leaves the county unbounded above, never zero.
- **Files:**
  - `J2_county_auto_employment_bounds.csv`: county x year intervals and the implied shares of manufacturing and of all employment.
  - `J2_dependence_summary.csv`: per year and threshold (10%, 25%, 50%), counties where autos are *certainly* at least that share (the lower bound meets it); counties where that still holds after a 5% margin for CBP noise infusion (`counties_certain_margin`; CBP employment is noise-infused from 2007); *possibly* (only the upper bound does); and *unknown* (county manufacturing total withheld). Also the floor of auto employment in the certain counties.
  - `J2_county_dependence.png`.
- **Checks:**
  - `J2_leaf_class_sum_check.csv`: after aggregate classes are dropped, the remaining size classes sum exactly to CBP's published establishment total in every cell compared, 2006-2016.
  - `J2_national_bracket_check.csv`: a coverage check. County intervals must bracket the national CBP total; the intervals are wide, so this catches missing counties, not small arithmetic errors.
  - Only years that pass are summarized: 1998-2011 and 2014-2016. CBP published no county size classes for 2012-2013, and from 2017 only for disclosable cells, about two dozen county rows a year for 3361. These years are listed in `J2_years_not_bounded.csv`.

**Descriptive results (2016).** The certain counts, with the count that clears CBP's noise by 5% in brackets:

| Autos' share of county manufacturing jobs | Counties certain (after margin) |
|---|---|
| At least 10% | 412 (398) |
| At least 25% | 158 (144) |
| At least 50% | 33 (21) |

The 158 counties at 25%+ held at least 288,000 auto jobs, against about 902,000 nationally in CBP (3361-3363), so at least 32% of US auto employment sits in counties where autos are a quarter or more of manufacturing jobs.

**Commuting zones (labour markets).**
- **Method.** Counties are mapped to the USDA ERS 2020 commuting zones (`data/capability_space/concordances/county_cz2020.csv`).
  - The 2020 boundaries are held fixed for every year.
  - Legacy CBP county codes map through documented Census changes; three Alaska splits are partial.
  - A CZ's manufacturing denominator sums *every* member county and is unknown if any member's total is withheld.
- **Files:** `J2_cz_auto_employment_bounds.csv`, `J2_cz_dependence_summary.csv`, `J2_cz_certain_25pct_latest.csv`.
- **2016:** autos were certainly at least 10% of manufacturing jobs in 66 CZs (64 after the noise margin), and at least 25% in 10 (9). The ten 25% CZs:
  - Jackson MI;
  - South Bend-Elkhart (largely RVs, see below);
  - Columbia TN;
  - Detroit (34-54%);
  - Clarksville TN-KY;
  - Concordia KS;
  - Columbus IN;
  - Lansing;
  - Bardstown KY;
  - Vincennes IN.

  No CZ is certainly 50%+. Those ten CZs held at least 171,000 auto jobs.

**Sensitivity without NAICS 3362** (`J2_sensitivity_excluding_3362.csv`). Bodies and trailers include recreational vehicles and truck trailers. With vehicle assembly and parts only (3361+3363):

| 2016, certainly at least | Counties | Commuting zones |
|---|---|---|
| 10% of manufacturing jobs | 316 | 49 |
| 25% of manufacturing jobs | 119 | 7 |
| 50% of manufacturing jobs | 18 | 0 |

**Comparisons across years.** These are affected by two changes in the data:
- in 2007-2014 the county manufacturing total is withheld for 170-184 counties (grey in the chart);
- 2014-2016 publish 1,000+ employees as one open class, so intervals are wider.

**What this does not show.**
- **Exact levels:** interval widths are reported, not hidden.
- **2017 onward:** not covered by this method.
- **Dependence on its own:** dependence measures exposure, not the effect of losing the plant (J4).

## J4. County outcomes around assembly-plant openings and closures (descriptive event study)

**Events.**
- **Data.** Openings and closures of the 96 curated US light-vehicle assembly plants, with counties from `data/capability_space/curated/assembly_plants_county.csv` (checked against CBP county 3361 establishments).
- **Clean events.** An event is clean when no other plant event occurred in the county within 5 years and its base year falls inside CBP 1998-2023.
- **Corrections and exclusions:**
  - Buffalo's light-vehicle assembly ended in 1958, not 2007, and Van Nuys closed in 1992. Both are sourced in the plant list and fall outside the window.
  - Dearborn Truck (2004) and Lansing Delta Township (2006) are same-site or adjacent-county replacements (`assembly_plant_event_exclusions.csv`).
- **Events used:** 14 closures and 10 openings (`J4_events.csv`).
- **Outcomes:** all-industry employment, manufacturing employment, manufacturing establishments, auto-parts (3363) establishments, and non-auto manufacturing establishments (manufacturing minus 3361-3363, which excludes the plant itself). The last two stop in 2016, because from 2017 CBP does not publish county cells with fewer than 3 establishments.

**Five comparison designs** (J4b, `J4_design_comparison.csv`). None is pooled with another, and all are descriptive.

| Design | How the comparison is built |
|---|---|
| (a) Same-state | Event county vs the median of same-state counties that never hosted an assembly plant or any NAICS 3361 establishment (`J4_event_*`). Pre-trends are visible: closure counties were already declining relative to these comparisons. |
| (b) Matched, national | Each event county vs the 10 comparison counties nationwide with the closest pre-period index path (rel. years -5 to -2). Candidates must be of similar size (0.25x-4x the event county's base-year level); ties go to closer size; counties in the event's own commuting zone are excluded. Pre-event gaps are near zero by construction. |
| (c) Matched, same Census region | As (b), with matches restricted to the event's Census region. |
| (d) Commuting zones | CZ-clean events (no other plant event in the CZ within 5 years) vs 10 pre-trend-matched comparison CZs. These comparison CZs are all non-metro, while most event CZs are metro areas, so this is a weak comparison. CZ manufacturing employment is mostly unknown because a member county is withheld. |
| (e) Composition check | As (b), but only for events that are also CZ-clean. It separates the design from the event set. |

Matched units per event are in `J4_matched_matches.csv`. Events that could not be matched are in `J4_matched_dropped.csv` with the reason: events before 2003 lack the pre-period, and a base-year value may be missing.

**Placebo** (`J4_placebo_summary.csv`). Pseudo-events in similar-size comparison counties at the real event years are matched exactly as in (b). The grey band in J4b is the 5-95% range of the median of the same number of placebo events. Real medians inside the band are indistinguishable from what similar counties show anyway.

**Descriptive results (design (b) unless stated).**

*Closures (about 12-13 events with data)*
- **All-industry employment** was 3-5 index points below matched counties at one to five years (-3.1, -4.1, -4.8). This is outside the placebo band (for example [-2.9, +3.8] at three years). It holds in every matched design (-3.4 to -4.5 at three years) and includes the plant's own jobs.
- **Manufacturing employment** fell about 9 points in the first year, outside the band [-4.8, +4.3]. Later years (-6 to -9) are mostly inside a wider band.
- **Non-auto manufacturing establishments** (spillover to other manufacturers) give a mixed picture. The gap is inside the placebo band at one, two, three and five years (-0.6, -3.3, -2.6 at one, three and five) but below it at four years (-4.6) and at six to eight years (-5.2, -4.8, -5.8, on 9 events by year eight). For CZ-clean events only (design (e)) the gap is about 0 through five years and inside the band in every year (-4.5 at eight years). The earlier, larger same-state reading (-1.4 at three years in 12 of 13 events) reflected the pre-trend and four metro closures with other plant events nearby.
- **Auto-parts establishments** show no consistent change.

*Openings (8 events at one year, 4-5 later)*
- **Manufacturing employment** was +27 to +42 points above matched counties at one to five years, far outside the placebo band.
- **All-industry employment** was +6.7 at one year (outside the band) and +5 to +9 later.
- **Non-auto manufacturing establishments** did not rise.

**Reading.** At county level, closing an assembly plant is followed by a total-employment shortfall of a few percent that exceeds what similar counties show by chance. This includes the plant's own jobs. Openings are followed by large manufacturing gains. The evidence on spillover to other local manufacturers' establishment counts is mixed: it depends on which of about a dozen events are kept. The literature (Gathmann et al. 2020; Jofre-Monseny et al. 2018) remains the main evidence on spillovers.

**What this does not show.**
- **No causal effect.** Siting and closures are not random; matching on pre-trends removes only what the pre-period predicts.
- **Thin event sets** with wide dispersion; establishment counts say nothing about size.
- **Employment caveats.** County employment can be withheld (never imputed) and is noise-infused from 2007.
- **Better designs exist.** Runner-up sites for openings (Greenstone, Hornbeck and Moretti 2010) or FSRDC plant microdata are needed for causal estimates.
