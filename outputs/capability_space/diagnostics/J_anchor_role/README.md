# J. Anchor role of US auto manufacturing

How important are US auto manufacturing capabilities to the wider economy and to future competitiveness? This output answers that dimension by dimension. Each part measures one channel through which an anchor industry can matter. Nothing is combined into a score, and none of it identifies a causal effect.

| Part | Question | Files | Script |
|---|---|---|---|
| J1 | For which US supplier industries is the auto industry the largest buyer of their intermediate sales? | `J1_*`, `README_J1.md` | `scripts/capability_space/diag_anchor_customers.R` |
| J2 | Where is the auto industry a large share of a county's manufacturing jobs? | `J2_*` (below) | `scripts/capability_space/diag_anchor_regions.R` |
| J3 | How many of the registry capabilities named by other technologies' mappings (AI-drafted, unreviewed) are also named by the auto pilot, and how many needs fall outside the registry? | `J3_*`, `README_J3.md` | `scripts/capability_space/diag_option_value.R` |
| J4 | What happened in counties around assembly-plant openings and closures? | `J4_*` (below) | `scripts/capability_space/diag_anchor_events.R` |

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

The 158 counties at 25%+ held at least 288,000 auto jobs, against about 902,000 nationally in CBP (3361-3363), so at least a third of US auto employment sits in counties where autos are a quarter or more of manufacturing jobs.

**Comparisons across years.** These are affected by two changes in the data:
- in 2007-2014 the county manufacturing total is withheld for 170-184 counties (grey in the chart);
- 2014-2016 publish 1,000+ employees as one open class, so intervals are wider.

**What this does not show.**
- **Exact levels:** interval widths are reported, not hidden.
- **Commuting zones:** counties are not labour markets, and no county-to-CZ crosswalk is in the module yet (backlog).
- **2017 onward:** not covered by this method.
- **Dependence on its own:** dependence measures exposure, not the effect of losing the plant (J4).

## J4. County outcomes around assembly-plant openings and closures (descriptive event study)

**What is shown.**
- **Data.** Openings and closures of the 96 curated US light-vehicle assembly plants, with counties from `data/capability_space/curated/assembly_plants_county.csv` (checked against CBP county 3361 establishments).
- **Clean events.** An event is clean when no other plant event occurred in the county within 5 years and its base year falls inside CBP 1998-2023.
- **Curated exclusions** (`assembly_plant_event_exclusions.csv`): Buffalo's 2007 closure is unverified as a light-vehicle assembly closure; Dearborn Truck (2004) and Lansing Delta Township (2006) are same-site or adjacent-county replacements.
- **Events used:** 14 closures and 10 openings. `J4_events.csv` lists every event with its status.
- **Comparison.** Each county's outcome is indexed to the year before the event (= 100) and compared with the median index of the same state's comparison counties over the same calendar years. Comparison counties are real counties that never hosted a listed plant (including both candidate counties of the one plant whose county is undetermined) and never had any NAICS 3361 establishment.
- **Files:** `J4_event_paths.csv` (per event), `J4_event_summary.csv` (median, mean, interquartile range of the gap; events with data and share negative at each year), `J4_event_study.png`.
- **Outcomes:**
  - all-industry employment;
  - manufacturing employment;
  - manufacturing establishments;
  - auto-parts (3363) establishments;
  - non-auto manufacturing establishments (manufacturing minus 3361-3363), which excludes the plant itself.

  The last two stop in 2016. Through 2016 an absent county cell is a published zero; from 2017 CBP does not publish cells with fewer than 3 establishments.

**Descriptive results.** Medians across events, with the number of events with data at that year.

*Closures (14 events)*
- **Non-auto manufacturing establishments** fell relative to comparison counties: -1.4 index points three years after closure (negative in 12 of 13 events) and -2.4 after eight (8 of 10).
- **Manufacturing employment** was about 10-12 points lower from the first year on (negative in 13 of 14 at +1 and 13 of 13 at +8). This includes the plant's own jobs.
- **All-industry employment** was -2.4 at +1 (11 of 14 negative) and -3.0 at +3, then back to about 0 by +8 (6 of 13 negative).
- **Auto-parts establishments** show no consistent change: median -0.3 at +3, with an interquartile range of -50 to +27.

*Pre-trends are not flat.* Closure counties were already declining relative to their comparison counties: non-auto manufacturing establishments went from +4.9 five years before to 0 the year before, and manufacturing employment from +15.7. After the closure, manufacturing employment drops and then levels off, and the non-auto establishment gap widens only slowly. On this design, the closure's own effect cannot be separated from a county already in decline.

*Openings (10 events)*
- **Employment:** all-industry employment rose relative to comparison counties, +6.6 at one year to +18.3 at five (no negative event among 7 at +3 and +5). Manufacturing employment rose 15-29 points over one to five years. Both followed a pre-opening decline: manufacturing employment was -14 five years before.
- **Non-auto establishments:** non-auto manufacturing establishments did not rise (-2.3 at +3, 6 events).

**What this does not show.**
- **No causal effect.** Plant siting and closure decisions are not random. Comparison counties are matched only on state. There are few events, with wide dispersion.
- **Not labour markets.** Effects can spill past county lines, and commuting zones are not used.
- **Employment caveats.** County employment can be withheld (status kept, never imputed) and is noise-infused from 2007. Establishment counts say nothing about size.
- **Better designs exist.** Winner and runner-up site comparisons (Greenstone, Hornbeck and Moretti 2010) or plant-level microdata (FSRDC) are needed for causal claims. The added literature (Gathmann et al. 2020; Jofre-Monseny et al. 2018) uses such designs for European closures.
