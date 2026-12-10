# Figure 5: One technology, multiple yards

## Charts

- `fig05a_component_yards_concept` (version A, 6.5 in). Headline: *Strategic priorities differ within technologies, not just between them* Components of battery storage, grid equipment, solar PV and nuclear laid out in the paper's three yards (plus a hatched 'not placed in the paper' column); a small lettered square gives the OSI engine's US yard wherever it differs from the paper or the paper is silent.
  Caption: Components of battery storage, grid equipment, solar PV and nuclear placed in the three yards by the paper, with the OSI engine's US yard where it differs.
  Source: NEIS Center, Three Yards for Three Different Problems (discussion draft, Oct 2026), as curated in OSI yards_fences_assessments.csv; OSI strategic-position engine (layer units and stage rows), canonical run of Dec 5 2026.
- `fig05b_component_yards_matrix` (version B, appendix width 9 in). Headline: *The OSI engine finds at least two yards in every technology, but it agrees with the paper on only 9 of 19 component placements* Six technologies x five stages (Extraction, Refining & processing, Components, Assembly & equipment, Deployment) with a separate shaded band for digitally active control layers. Each capability layer carries two squares: the paper's placement (left) and the engine's US yard (right); the 'Rest of stage' unit is the technology-stage cell after its listed layers (engine only).
  Caption: Component-level yards for six technologies across five supply-chain stages and a cross-cutting band of digitally active control layers: the paper's placement beside the OSI engine's US yard.
  Source: NEIS Center, Three Yards for Three Different Problems (discussion draft, Oct 2026), as curated in OSI yards_fences_assessments.csv; OSI strategic-position engine (layer units and stage rows), canonical run of Dec 5 2026.

## Finding

- Within-technology spread holds in the engine for all six technologies, and in the paper for battery storage, grid equipment and solar only (the paper places nuclear components in one yard and places a single EV/wind component). Engine yards per technology for the United States (layers + stage remainders): Battery storage 2 (paper 3); Grid equipment 3 (paper 3); Electric vehicles 3 (paper 1); Nuclear 2 (paper 1); Solar PV 2 (paper 2); Wind 2 (paper 1). The paper places components of battery storage in all three yards and of grid equipment in all three (counting battery power conversion, filed under Electric Grid); it places nuclear components only in the small yard, and places just one EV/wind component (NdFeB magnets, filed under Wind).
- But the two sources do not put the same components in the same yards. Of 19 paper-vs-engine comparisons (18 distinct components; NdFeB magnets compared twice because the engine assesses them for EVs and for wind) they agree on 9 and differ on 10:
  - Anode graphite (Batteries, Refining): paper medium, engine small (secure via the coercive chokepoint route, which does not rest on the import share; coercive share of US imports of the stage basket 15.2%).
  - Enclosures & balance of system (Batteries, Assembly): paper large, engine medium (preserve; coercive share of US imports of the stage basket 58.8%).
  - Conventional modules (Solar, Assembly): paper large, engine medium (preserve; coercive share of US imports of the stage basket 21.1%).
  - Rare-earth separation (Wind, Refining): paper small, engine medium (catch_up; coercive share of US imports of the stage basket 19.7%).
  - NdFeB magnets (Wind, Components): paper small, engine medium (preserve; coercive share of US imports of the stage basket 14.0%).
  - Utility inverter firmware (Electric Grid, Assembly): paper small, engine large (watch; coercive share of US imports of the stage basket 17.4%).
  - Grid control (SCADA, EMS) (Electric Grid, Assembly): paper small, engine large (watch; coercive share of US imports of the stage basket 17.4%).
  - HALEU enrichment (Nuclear, Refining): paper small, engine medium (catch_up; coercive share of US imports of the stage basket 20.2%).
  - LEU enrichment (Nuclear, Refining): paper small, engine medium (catch_up, borderline; coercive share of US imports of the stage basket 20.2%).
  - Reactor control & safety I&C (Nuclear, Assembly): paper small, engine large (watch; coercive share of US imports of the stage basket 2.8%).
- Control layers are where the disagreement is sharpest: 3 of 5 placed control layers differ, all in the same direction (paper small, engine large for the US). The engine gives the small yard to the US's battery BMS firmware and fleet gateway (agreeing with the paper) but the large yard (its Watch residual) to grid inverter firmware, grid control software and reactor I&C, because the US coercive import share of the carrying stage basket is below the engine's 25% vendor-share threshold (grid 17.4%, inside the 15-25% marginal band; nuclear 2.8%), so its digital Secure test fails, and need and strategic industrial value are low. The same engine gives all three of these layers the small yard in Japan and India, the two grid layers (not reactor I&C) in Australia, and none in Germany. All control layers in the small yard, of 11 shown: JPN 9, DEU 2, IND 9, AUS 8.
- Why it matters: the claim that policy must distinguish components within a technology is supported by both sources. Which components are security-critical, however, is not settled by the data: for the United States the engine's import-based Secure test does not reproduce the paper's judgement that grid and reactor control software is a small-yard (security) problem, and it lifts conventional modules and battery enclosures out of the large yard on competitiveness grounds (US position and prize) rather than security.
- Effect on the framework: **qualifies**. The 'multiple yards within one technology' point is robust; the specific placements are judgement-dependent and country-dependent, and the engine's large yard for US control layers is a residual (it records 'Not a large yard: digitally active' as its own large-yard test), not a positive commodity finding.
- Strongest example: battery storage. Paper: BMS firmware and fleet gateway small, cells/cathode/anode/power conversion medium, enclosures large. Engine (US): firmware and gateway small, anode graphite and lithium chemicals small (coercive chokepoint), cells and cathode medium, enclosures medium.

## Method

- Inputs (vintage register data/inputs_used/fig05.csv): `repo/data/reference/yards_fences_assessments.csv` (21 curated components; `paper_placement`, `confidence`; main f300635d); `posture_outputs/strategic_posture_layers_tbl.rds` (engine layer units: `yard`, `strategic_choice`, `choice_possible`, `large_yard_case`, `security_rationale`, `coercive_import_share`, `choice_reason`); `posture_outputs/strategic_position_tbl.rds` (stage rows: `yard` = the remainder's own yard, `yard_rollup` = the cell roll-up); `repo/diagnostics/strategic_position/yf_paper_reproduction.csv` (cross-check). Canonical posture run c1bbb369 (PR #385, 2026-12-05; 2024 trade, 64-economy trusted network).
- No yard is re-derived. Paper yard = `paper_placement` (blank = not placed). Engine yard = the engine's `yard` column written by R/strategic_position/yard_rollup.R: Secure = small; Preserve, Catch Up, Partner, Accelerate at Deployment = medium; Watch = large (checked in the script). Borderline = `choice_possible` lists more than one choice.
- Matching: engine layer `layer_id` = curated `component_id`; units of the six technologies (Batteries, Electric Vehicles, Solar, Wind, Electric Grid, Nuclear) at five stages; Recovery omitted. Control band = engine `layer_type == control`. Comparison classes: agree, differ, paper_not_placed (in table, blank placement), not_in_paper_table (engine layer the paper does not list), stage_row (engine only).
- Version A groups follow the paper's examples; `bess-pcs` is shown under battery storage (the paper's BESS power-electronics example) although the curated table files it under Electric Grid. EVs and wind are not in version A because the paper places only one of their components (magnets).
- Country context columns (JPN, DEU, IND, AUS engine yards) travel in the plotted-data CSV of version B; they are not drawn.

## Caveats

- Paper placements are expert judgement curated from a discussion draft; cathode, anode, HALEU, LEU and next-gen PV carry low confidence in the curated table; transformers, cells/wafers and electric drive units are not placed.
- The engine's large yard is its Watch residual; a positive large-yard (commodity) case holds for only 4 of the 32 US layers shown (enclosures, conventional modules, racking, cables).
- The engine's control-layer Secure test reads the coercive share of the country's imports of the carrying stage basket (trade concentration, 2024), not the installed base of foreign inverters, controllers or vendor remote access; it is a proxy, and it is the main reason the US result differs from the paper.
- Engine yards are for the United States and change by country (see Finding). Engine yards are observed-data-driven classifications with curated node attributes (docs/yf_node_attributes.md); paper placements are judgement. Neither is ground truth.
- NdFeB magnets: the paper places them once (filed under Wind); the comparison is made against both the EV and the wind engine unit (agree for EVs, differ for wind).

## Discrepancies

- Recorded, not resolved, in the charts (bold labels in B, squares in A) and listed under Finding. Main themes: (1) grid/reactor control layers small (paper) vs large (engine, US); (2) enrichment (HALEU, LEU) and rare-earth separation small (paper) vs medium (engine: Catch Up on a credible pathway; LEU borderline); (3) conventional modules and battery enclosures large (paper) vs medium (engine: Preserve on US position and prize, with a positive large-yard case the engine overrides); (4) anode graphite medium (paper, low confidence) vs small (engine, coercive chokepoint).
- Large power transformers: the paper treats them as a capacity constraint and does not place them; the engine gives them the medium yard for the US (Preserve, borderline). Consistent with SPEC section 7: a capacity problem rather than a coercive vulnerability.
- Reproduction diagnostic (main f300635d) vs canonical run for US layer yards: no mismatches.
- The reproduction diagnostic's modal engine yard across all assessed economies is large for 19 of its 22 rows (vs 5 of 22 for the United States); the cross-country mode is not used here.

## QC

- Script stopifnot checks: every plotted engine yard equals its row in strategic_posture_layers_tbl (USA); every plotted paper yard equals the curated `paper_placement`; every engine yard follows the documented choice -> yard map; every technology spans >= 2 engine yards (headline of B).
- Headline counts recomputed in the script from the plotted data: B 9 agree / 19 compared; A 8 differ / 16 placed. Control layers: 3 differ / 5 compared.
- US layer yards cross-checked against diagnostics/strategic_position/yf_paper_reproduction.csv `yard_USA`.
- Both grounds of both versions inspected at publication size for clipping, overlap and the 7 pt minimum; letters (S/M/L) give redundant encoding of yard colour.

## Status

Requires targeted validation (both versions): NEIS should confirm the paper placements (several low confidence) and decide how the report presents the US control-layer disagreement before either version is used. Layout and rendering are publication quality.

## Placement

Version A: technology scope section (or the large-yard solar discussion). Version B: appendix (component method) as a full-page exhibit.

## QC review

Independent reviewer, 2026-12-09. Checked and changed:
- Re-derived independently (own R one-off reading the curated CSV and the layers / position .rds directly, not the builder functions): 32 US layer units at the five stages; 19 paper-vs-engine comparisons over 18 distinct components, 9 agree / 10 differ; control layers 5 compared / 3 differ; version A 16 placed / 8 differ; engine yards per technology (layers + stage rows) Batteries 2, Grid 3, EVs 3, Nuclear 2, Solar 2, Wind 2; paper spans as stated; coercive import shares 17.4% (grid assembly), 2.8% (nuclear assembly), 15.2% (battery refining), 58.8% (battery assembly); large_yard_case TRUE for 4 of 32 layers (enclosures, cables, modules, racking); control layers in the small yard JPN 9, DEU 2, IND 9, AUS 8 of 11; reproduction diagnostic modal large 19 of 22 vs US 5 of 22. All match figures/data CSVs and the notes.
- Definitions spot-checked in source: choice -> yard map in R/strategic_position/yard_rollup.R (sp_yard_of_choice; matches the chart note); the control-layer Secure test in R/strategic_position/posture_engine.R (sp_test_digital: vendor share threshold 0.25, marginal 0.15 from config/strategic_position.yml, with self-supply and immaterial-imports overrides). Engine decision traces for grid firmware, SCADA and reactor I&C confirm secure_override = no, then low need and low SIV -> Watch.
- Changed: headline of B overclaimed ('Every technology spans at least two yards' read as true of both sources; the paper places nuclear components in one yard only). Rewritten to attribute the span to the engine.
- Changed: Finding bullet 1 said within-technology spread 'holds in both sources'; now says the paper shows it for battery storage, grid and solar only.
- Changed: version A caveat and the control-layer bullet said Australia gives the small yard to the same control layers; Australia gives reactor I&C the large yard. Now stated per country (JPN/IND all three; AUS the two grid layers; DEU none). 'Below the Secure line' made precise (25% threshold; grid's 17.4% is in the marginal band).
- Changed: the anode-graphite discrepancy line cited the 15.2% import share as if it drove the small yard; the engine reaches Secure there via the coercive-chokepoint route, now stated.
- Methodology: yards are ordinal and drawn as categories with letters (S/M/L) for colourblind redundancy; unplaced/unassessed are hatched, not zero; borderline engine choices outlined; disagreements bolded/marked, not resolved; trade concentration (import share) is labelled as such and the notes say it is not an installed-base measure; one vintage (canonical run c1bbb369) throughout; no cross-country mixing in the plotted yards.
- Selection: version A drops EVs and wind (the paper places only magnets) and keeps every placed component of the four technologies shown, including the 8 disagreements; not cherry-picked. Version B shows every engine layer of the six technologies.
- Visual: all four PNGs read. Clean, no clipping or overlap; text >= 7 pt; colours from YF_YARD; navy-ground contrast adequate. Version A headline still breaks with a single-word second line (SPEC wording kept; an editor may shorten to 'Priorities differ within technologies, not just between them'). B is 9 in appendix width; at 6.5 in its labels would fall below 7 pt, so it should not be shrunk to text width.
