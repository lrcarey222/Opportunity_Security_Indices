# Yards & Fences charts: methodology

Compiled from the Method, Caveats and Discrepancies sections of notes/figNN.md by scripts/90_build_gallery.R. Shared rules, data vintage and code layout: PLAN.md. Input roots: config.yml.

## Figure 1. Three yards, variable fences

### Method

- No measured data. Text from: the SPEC Figure 1 table (objective, policy question, test of success, verbatim); the Explorer / Draw the Fence vocabulary (yard names, 'narrowly defined / more expansive / default for most mature technologies' from the SPEC, gate and fence wording from dashboard/src/content/vocabulary.ts, dashboard/src/fence/components/kit.tsx and dashboard/src/fence/content/policy.ts); and 15 instrument abbreviations from `config/posture_policy_design.csv` (main f300635d), each checked to be an exact item of the named variant's fence, gate or build list (`fig01_check_sources()`; table in data/processed/fig01_instrument_check.csv).
- Usual heights and gate openness in version A follow OSI's policy-design levels: Secure variants fence `high`, gate `selective`; Compete variants fence `moderate`, gate `open`; Watch (`deploy`) fence `low`, gate `wide_open`.
- Intensity examples (version B): Low = `deploy` fence instruments (genuine trade remedies, forced-labour restrictions, safety standards); Moderate = `compete_catch_up` / `compete_preserve` (sunset tariffs or content rules, performance-based procurement, conditional investment screening); High = `secure_control` / `secure_input` (trusted-source requirements, export controls on process technology, phased adversary-source limits).
- Yard widths: A 0.78 / 1.30 / 1.86 in, B 0.22 / 0.40 / 0.62 in. Chosen only to read narrow / wider / widest; not derived from any count. (For reference only, not plotted: docs/strategic_position.md reports, for the 2026-10-30 run (not the c1bbb369 vintage pinned for this report), 206 high, 2,446 medium and 6,585 low fence cells across all economies; the ordering agrees with the drawing but the ratios are not represented and should not be.)
- The plotted-data CSV (figures/data/<id>.csv) is the diagram's text table: version, section, yard, field, text, source.


### Caveats

- Conceptual diagram: yard widths and fence heights are illustrative, not measured counts of technologies or a score.
- The usual fence heights shown (high / moderate / low) are OSI's current policy-design defaults, which tie fence height to the yard; the paper's refinement treats height as a separate choice, so OSI's rule is shown as a starting point, not a requirement.
- Instrument examples are abbreviations of OSI policy-design text (verified against the CSV); they illustrate each intensity level and are not a complete toolkit.
- Explorer places Accelerate at Deployment & Use in the medium yard (medium fence); this diagram follows the paper's three objectives and does not show that mapping.


### Discrepancies

- **Fence height follows the yard (OSI) vs separate choice (paper).** OSI's policy design enforces Secure = high, Compete/Accelerate = moderate, Watch = low (`ppd_read_check()`); the paper's refinement says height is the minimum effective intervention for the objective and analytically distinct from placement. Recorded, not resolved: if the paper's refinement stands, `ppd_read_check()` and the Explorer's `YARD_AND_FENCE` labels ('Small yard / High fence' ...) describe a default, not a rule.
- **Accelerate in the medium yard.** The Explorer's medium yard includes 'Accelerate at Deployment & Use' (vocabulary.ts `YARD_CHOICES`), i.e. a deployment objective with a medium fence; the paper's table puts deployment in the large yard. The diagram follows the paper's three objectives.
- **Wording.** The Draw the Fence large-yard question (dashboard/src/fence/components/kit.tsx; also decision gate 4 in AssessView.tsx) is 'Would insisting on domestic production cost more than the strategic benefit it creates?'; the SPEC/paper wording 'Is domestic production worth its additional cost?' is used. The small-yard question in Draw the Fence ('Could foreign control ... create acute harm that markets cannot remedy in time?') is broader than the SPEC's 'Can a foreign actor disrupt a critical function?' (it includes chokepoint inputs as well as control); the SPEC wording is used.


## Figure 2. Concentration is not vulnerability

### Method

- Inputs: data/reference/yards_fences_assessments.csv (main f300635d) for consequence, substitutability, qualification and reconstitution time, digitally_active, paper_placement, confidence; data/reference/posture_node_attributes.csv for each layer's primary measure; posture_outputs/strategic_posture_layers_tbl.rds (canonical run c1bbb369, Dec 5 2026; USA rows) for coercive_top_share / coercive_top_iso3, supply_basis and the OSI yard; processed/geo_alignment_tbl.rds through sp_coercive_pairs() (R/strategic_position/supply_structure.R) for the U.S. coercive set; the published Sector bundle (dashboard/public/data/sector, trade.sub_exports, 2024, EU as members) for HS6 sub-component exports. Full file list with md5: data/inputs_used/fig02.csv.
- X, production: the posture engine's own coercion leg, coercive_top_share = largest single potentially coercive producer's share of world production or refining (IEA Critical Minerals 2026 refining; IEA manufacturing capacity), used only where the layer's primary measure is production. HALEU uses the curated override (0.9, Russia) and is drawn as a diamond marked as an assessment.
- X, trade: the same definition (largest single coercive supplier) applied to world exports of the HS6 sub-component the Y&F tool maps to the component. China's share was asserted equal to the bundle's own china column (max abs difference 0).
- Y: curated consequence (severe / high / moderate / low), plotted as ordered groups. No numeric severity score is created. Qualification / reconstitution time is printed as the curated ordinal category.
- Matrix bands: under 25%, 25-50%, 50% or more on the measure OSI's coercion test reads for the layer (production or assessment where present, else trade). 50% is the posture engine's coercive-dominance threshold; the bands are display bins, not a new metric.
- Digitally active layers (digitally_active == yes) never get a trade value: they appear only in the separate panel / column, described by consequence, time to harm, remote-command path and separability.
- New calculation: only the trade-side 'largest coercive supplier share' on HS6 sub-components (a re-application of the existing definition to an existing bundle measure).


### Caveats

- Consequence, substitutability and qualification/reconstitution times are curated ordinal judgements (confidence low to moderate), not measurements.
- Production and export shares are different measures: China's dominance of processing is often invisible in export data (rare-earth compound exports are led by Myanmar, whose output is processed in China).
- Magnets are judged on rare-earth refining (the input), as in the OSI engine; magnet trade (HS 8505.11/.19/.90) includes ferrite and electromagnets.
- HALEU's 90% is a curated assessment (Russia the only commercial-scale supplier), not data; HS 2844.20 does not separate HALEU from LEU.
- Transformer exports cover HS 8504.21-.34 (all sizes); large units alone (HS 8504.23, reporter data) give a similar China share (27%).
- Racking trade (HS 7308.90, 7610.90) is generic steel and aluminium structures: it overstates any racking-specific concentration.
- Potentially coercive = OSI rule for the United States (China, Hong Kong, Macao, Russia, plus the opposite UN-voting bloc, which includes Myanmar and Indonesia). Non-aligned suppliers are not counted.
- World supply shares measure leverage, not U.S. dependence: the OSI engine's coercion test also requires U.S. own exposure (the coercive share of U.S. imports of the node, or of its embedded downstream use where larger) to reach 25%. U.S. import shares of 14-20% are why it places rare-earth separation, wind magnets, HALEU and LEU in the medium yard; graphite anode passes on embedded use, not on direct imports (15%).
- Magnets appear twice in the OSI layer table for the United States: the wind-generator layer (plotted; medium yard, coercive share of U.S. imports 14%) and the EV drive-motor layer (small yard, 32%). The OSI glyph shows the wind layer, matching the curated component.
- The 50% line is the engine's default coercion threshold (config/strategic_position.yml coercion: 0.5); where the largest coercive supplier already applies export controls to the node, the engine passes the world leg at the 40% marginal line instead. No plotted component falls between 40% and 50% on its banded measure, so no band changes.
- The x-axis is the largest single potentially coercive supplier, as in the engine; all potentially coercive suppliers together hold more (e.g. rare-earth compound exports: Myanmar 35%, all coercive 64%; PV module exports: China 57%, all coercive 75%). The U.S. coercive set has 51 economies, including Vietnam and Kazakhstan.
- Five components sit within two points of the 25% band edge (cathode 24.9%, transformers 25.4%, drive units 25.9%, LEU 26.5%, cables 26.7%); their matrix column is not robust to the choice of trade measure (see Discrepancies).
- LEU enrichment has no production-side (enrichment capacity) measure in OSI; HS 2844.20 exports mix assays and say little about enrichment-services dependence. Its 27% is the weakest reading on the chart.
- Battery cells, inverters, cables, drive units, cathode and PV cells/wafers are read on exports only; OSI has no production-concentration measure for these layers, and production concentration can differ from export concentration.
- Indonesia counts as potentially coercive under the OSI UN-voting-bloc rule (it leads cathode-precursor exports at 25%); this is the OSI classification, not a judgement that Indonesia coerces.
- Spec examples: all nine named examples (rare-earth separation, magnets, HALEU, LEU, large power transformers, battery cells, graphite anode, conventional modules, passive racking) had enough evidence to plot, with HALEU on assessment only and LEU on a weak trade proxy. Lacking a component-level measure: battery enclosures and next-generation PV (omitted). Existing trusted alternative capacity and indirect upstream exposure are not plotted (no component-level field).


### Discrepancies

- Paper vs OSI yard, physical components:
  - Rare-earth separation: paper small, OSI (USA) medium
  - NdFeB permanent magnets: paper small, OSI (USA) medium
  - HALEU enrichment: paper small, OSI (USA) medium
  - LEU enrichment: paper small, OSI (USA) medium
  - Graphite anode materials: paper medium, OSI (USA) small
  - Conventional PV modules: paper large, OSI (USA) medium
- Paper vs OSI yard, control layers:
  - Utility-scale inverter firmware: paper small, OSI (USA) large
  - Grid control (SCADA, EMS, DERMS): paper small, OSI (USA) large
  - Reactor control and safety I&C: paper small, OSI (USA) large
- NdFeB magnets: OSI has two U.S. layers - wind generators (medium, plotted) and EV drive motors (small, coercive share of U.S. imports 32%). The paper's small-yard call matches the EV layer, not the wind layer.
- Conventional PV modules: paper large yard; OSI medium; China holds 80% of module manufacturing capacity but consequence is moderate.
- LEU vs HALEU: the paper groups both in the small yard; on data LEU's coercive exposure is about 27% (exports, Russia) while HALEU's 90% is an assessment.
- Large power transformers: not placed by the paper; high consequence but China holds only 25% of world exports - a capacity constraint rather than a coercive vulnerability (consistent with the assessment notes).

- Trade-read layers: the HS6 sub-component export reading plotted here differs from the engine's own coercive_top_share (Atlas export share of the layer scope or stage basket). Engine vs plotted:
  - LEU enrichment: engine 22%, plotted 27% (band Under 25% vs 25% to 50%)
  - Large power transformers: engine 23%, plotted 25% (band Under 25% vs 25% to 50%)
  - Battery cells: engine 57%, plotted 60% (band 50% or more vs 50% or more)
  - Power conversion (inverters): engine 23%, plotted 38% (band Under 25% vs 25% to 50%)
  - Cables and conductors: engine 23%, plotted 27% (band Under 25% vs 25% to 50%)
  - Electric drive units: engine 21%, plotted 26% (band Under 25% vs 25% to 50%)
  - PV cells and wafers: engine 26%, plotted 44% (band 25% to 50% vs 25% to 50%)
  - Passive racking and mounting: engine 29%, plotted 30% (band 25% to 50% vs 25% to 50%)
  On the engine's reading, LEU, large power transformers, inverters, cables and drive units would sit under 25%, not 25-50%. The headline counts (50% or more) are the same on either reading.


## Figure 3. Cooperation versus new productive capacity

### Method

- **Inputs** (logged with md5 in `data/inputs_used/fig03.csv`):
  - `posture_outputs/aib/allied_trade_stress_test.csv`: AIB run of the canonical posture rebuild, main c1bbb369,
    2026-12-05; 2024 Comtrade; 64-economy scope.
  - `posture_outputs/aib/aib_node_classification.csv`.
  - `aib_current/allied_trade_stress_test.csv`: Explorer bundle, current trade, Nov 2026; used only for the
    discrepancy check.
  - `repo/config/aib.yml`: thresholds and headline settings, asserted in the script.
- **Scenario** (docs/aib_methodology.md section 5; R/aib):
  - Coalition / demand scope: the 64-economy trusted network (`demand_scope = coalition`, 31 core + 28 partner + 5
    treat-as-allied). Only its traded demand is restored.
  - Disrupted supplier: China, with Hong Kong and Macao re-exports (`trade.reexport_hubs`), losing 100% of its exports
    (`china_100`).
  - Disruption assumption: `hold`. China keeps buying, so third countries' sales to China stay with China.
  - Supply scenario: `reallocation`. Candidate exporters may redirect observed exports from buyers outside the scope.
  - Candidate partners: global (any economy except China with >= USD 1m and >= 0.05% of world exports in the node),
    not only trusted partners.
  - Demand denominator: the scope's observed 2024 imports of the node's HS6 codes (USD, importer-reported, CIF/FOB
    adjusted). Domestic production consumed at home is outside the model.
  - Time horizon: none. A static one-year (2024) reallocation, not a time path.
  - "Production constrained" means: where IEA/GCIM production or capacity shares cover >= 80% of world output,
    exporters the data do not list as producers keep their current shipments but cannot expand or redirect. Shares are
    not converted to trade values. "Trade only" lets every candidate's observed exports bound its supply.
  - States: A static; B existing relationships only, each at most 2x its observed size
    (`existing_relationship_growth`); C any candidate to any importer. `coordination_dividend` = C - B (AIB
    definition). The chart's "existing partners ship more" = B - A. The four segments sum to 1, and the script asserts
    this identity.
- **Selection (3A).** Each SPEC candidate that the AIB models as a node:
  - rare-earth separation -> `rare-earth-oxides-and-compounds`;
  - permanent magnets;
  - anode -> `synthetic-graphite-anode-grade`;
  - Li-ion cells & packs;
  - solar modules;
  - grid equipment -> transformers;
  - nuclear fuel cycle -> uranium conversion & enrichment.

  Added to cover all three outcomes: grain-oriented electrical steel (the transformer input, a capacity case), and
  overhead conductors and wind towers (the two exposed nodes with the largest recovery). Cathode materials and wafers
  are in 3B, where their mode contrast matters. The examples span resilient (1), coordination (3) and capacity (6)
  cases. They are not chosen as the worst cases: transformers sit in the coordination group despite their prominence
  as a supply concern.
- **3B.** Every node where `physically_constrained` is TRUE (18), showing optimized coverage under both supply modes,
  sorted by the difference.
- **New calculations.** None beyond differences of AIB coverage states and the grouping by AIB thresholds
  (`classification.low_exposure` 0.15, `build_gap` 0.10).


### Caveats

- **Recovered supply is not spare capacity.** It is reallocation of observed exports. Under hold, all of it is
  diversion from buyers outside the 64 economies (`optimized_diversion` equals the recovered share).
- **Traded demand only.** Coverage omits domestic production consumed at home.
- **Not a forecast.** There is no time horizon, and gaps are model results, not shortage forecasts.
- **Hold vs release.** Under the release sensitivity (China also stops buying), the rare-earth oxides gap falls from
  38% to 11% and cathode materials from 36% to 0%. Magnets, anode graphite, Li-ion cells and PV modules keep gaps of
  52% or more, so their capacity verdict is robust; the rare-earth-oxide and cathode verdicts depend on the hold
  assumption.
- **Growth bound.** The split between "existing partners ship more" and "new relationships" depends on the 2x growth
  bound (`allied_trade_growth_sensitivity.csv`; overhead conductors are COORDINATE under one of the four tested bounds,
  the tightest by row order, and LOW INTERVENTION under the other three). Their sum, and the gap, do not.
- **AIB classes vs chart groups.** The AIB class of the three "coordination" nodes is LOW INTERVENTION, because
  existing relationships already restore >= 90%. The chart's group is a description of the bars, not a new class.
- **Rare-earth oxides.** The HS code mixes concentrates and separated oxides. China holds 84% of rare-earth refining
  against 16% of 2846.90 exports (docs/aib_methodology.md section 4), so trade exposure understates dependence.
- **Uranium.** The shock tests China only. It says nothing about Russian enrichment supply, and HS codes do not separate
  LEU from HALEU. The "little exposure" result must not be read as fuel-cycle security.
- **Data quality.** Several nodes are "Usable with caution": wind towers, rare-earth oxides, anode graphite, PV
  modules, wafers, cathodes.
- **3B scope.** The physical rule decides who can supply, not how much. Exposure is still trade-measured, so
  polysilicon dependence embodied in wafers and cells is not captured.


### Discrepancies

- **Posture run vs Explorer.** The posture run (2024 trade) and the Explorer's current-trade run (Nov 2026) disagree on
  the grid nodes. In the Explorer run, transformers (17% gap), overhead conductors (19%) and wind towers (15%) all keep
  gaps above the 10% build threshold and would fall in the capacity group. Exposure is also higher there (23-33% vs
  17-20%). The coordination group of 3A is therefore vintage-sensitive. Recorded, not resolved; the figure uses the
  pinned posture run (PLAN.md).
- **Paper vs OSI on transformers.** The paper treats large power transformers as a capacity constraint. OSI treats them
  as low exposure to China in traded value: 17% exposure, mostly recoverable by trade. Both can hold, because the AIB
  measures Chinese supply risk, not domestic lead times or non-Chinese capacity limits. The HS code also mixes all
  transformer sizes, not only LPTs.
- **Grain-oriented electrical steel.** The transformer input is a capacity case (28% gap), with Russia among the
  large non-Chinese exporters (methodology section 7).
- **Wafers.** The AIB wafer node mixes solar and semiconductor wafers under HS 3818.00. The node's resilience is an
  artefact under trade-only (93% coverage) and disappears with GCIM capacity (75%). The paper should cite the
  production-constrained figure.


## Figure 4. Strategic industrial value versus US competitive position

### Method

- Input: `posture_outputs/strategic_position_tbl.rds` (canonical posture run, supply-depth rebuild main c1bbb369, 2026-12-05: 2024 trade, 2022-24 trade benchmark, 64-economy trusted network), USA rows, stages Extraction, Refining, Components, Assembly, Recovery. Thresholds from `config/strategic_position.yml` `decision_framework` (read via yf_in, not hard-coded). Register: `data/inputs_used/fig04.csv`.
- x = `cp_contender_pct`: Competitive Position score placed among the node's contenders (economies with >= 0.5% of world supply) - the column the rule reads (`decision_engine.R` `sp_choice_high_cp()`); cp_high = >= 0.75 ("top quarter of contenders"). Nodes with no contenders measured (Batteries recycling) are drawn in a "Position not measured" strip, never at 0.
- y = `strategic_industrial_value` (the prize, `strategic_value.R`): `siv_score` = equal-weight mean of `siv_market`, `siv_commons`, `siv_option`, mapped so the score bar 0.3658 = value 0.60; if neither commons nor option reaches 0.5 the value is capped at 0.59 (`siv_cap = market_only`). prize_high = value >= 0.60.
- Bubble area = world exports of the node's HS6 basket, recovered as `trade_benchmark_exports / trade_benchmark_share` of the US row (2022-24 benchmark). A trade proxy for market size, not production value; baskets overlap across technologies.
- Colour + shape = stored `strategic_choice` (never recomputed). Explorer vocabulary (`dashboard/src/content/vocabulary.ts` CHOICE_NAME / CHOICE_ACTION): Secure, Preserve, Catch Up, Partner, Watch ("keep open, buy competitively"). Accelerate exists only at Deployment & Use and so does not appear. No "Leap ahead" choice exists in the engine; the future-option family is the nearest concept and is shown in 4C only.
- **Deployment & Use excluded**: its choices are Accelerate / Watch, a deployment-policy question about using the technology, not making it; mixing it in would confuse the manufacturing competitiveness reading.
- **Fossil (coal, oil, gas) excluded** from all three charts: the paper's yards are about clean-energy industrial strategy, and the fossil nodes would add Preserve dots (gas components/assembly, oil assembly) and a Partner (oil recovery) that are not part of the argument. They are retained in `data/processed/fig04_usa_nodes.csv` with role `fossil`.
- **Secure / small-yard overrides**: Secure stage rows (battery refining, EV refining) are plotted with an orange triangle at their measured value and position, labelled as overrides decided before value and position. Non-Secure stages that contain a Secure component layer (`yard_children`) carry an orange ring: battery assembly (BMS firmware, communications gateway), EV components (sintered NdFeB magnets), grid refining (grain-oriented electrical steel).
- **Not assessed** (supply-chain need not measured): geothermal components/assembly, green hydrogen extraction-assembly, wind extraction - shown hollow grey in 4A, omitted in 4B/4C. Recovery nodes other than batteries have neither position nor need and are not shown.
- Reference lines: prize bar 0.60 and top quarter 0.75, explicitly labelled as two of the rule's thresholds, not quadrant boundaries.
- Curated set (4B/4C, 17): six Preserve manufacturing nodes, both Secure, both Catch Up, all three Partner, and four Watch (two large-yard, one capped top-quarter, one capped extraction). Chosen to cover every choice and every deciding condition, not to flatter the framework; 4A shows all nodes.


### Caveats

- Choices depend on more than the plotted axes (need 0.67, pathway, large-yard case, cap, contender status, capability floor, Secure override).
- Competitive Position is a cross-country percentile among contenders built from broad HS6-based and capacity evidence; it does not isolate the strategically sensitive product inside a node (e.g. modules within Solar Assembly, LEU vs HALEU within Nuclear Refining).
- Industrial commons and future option are curated ordinal attributes (yes 1 / partly 0.5 / no 0; Unknown counted 0) averaged as numbers: proxies for learning potential, **not measured knowledge spillovers**. Equal weights are a calibration choice. They describe the node and are identical for every country, so the y-axis varies across countries only through the market family.
- Unknown counted 0 means thinly documented nodes score low for lack of evidence, not for an assessed low value (solar components).
- Several choices are borderline (`decision_borderline`: grid components/assembly, nuclear refining/components, wind refining on SIV; battery/EV/nuclear extraction and solar assembly on the large-yard case).
- Bubble area is world exports of an overlapping basket; production concentration is not shown here.


### Discrepancies

Recorded, not resolved.
1. **Conventional solar modules vs aggregate Solar Assembly.** Paper: conventional c-Si modules large yard. OSI US stage row Solar Assembly = Preserve (95th percentile, SIV 0.65, borderline on the large-yard case); the pv-modules layer is medium for the US (`yf_paper_reproduction.csv`; modal across countries is large). The aggregate stage overstates the competitiveness case for modules.
2. **Solar Components capped on Unknown.** The stage attribute row leaves process knowledge, workforce/suppliers, adjacent innovation Unknown (counted 0, `siv_commons_n` = 0), so the value is capped and the node is Watch despite a top-quarter position; the pv-cells-wafers layer row codes them partly/partly/yes (layer USA yard medium, SIV 0.79). The stage choice is an evidence-coding artefact more than an assessment.
3. **LEU vs HALEU.** Paper: enrichment small yard. OSI US Nuclear Refining = Catch Up (medium; layers nuc-leu and nuc-haleu medium for the US, "differ" vs paper).
4. **NdFeB magnets.** Secure layer inside EV Components (agrees with paper small), but the same magnets are medium inside Wind Components for the US (paper small: "differ"); no ring on wind components.
5. **Grid refining / electrical steel.** Stage is Watch via the large-yard case, but holds a Secure GOES layer - the stage chart understates the security issue the paper raises for grid hardware.
6. Large power transformers (Grid Assembly layer) have no paper placement in the reproduction table; the stage is Preserve.


## Figure 5. One technology, multiple yards

### Method

- Inputs (vintage register data/inputs_used/fig05.csv): `repo/data/reference/yards_fences_assessments.csv` (21 curated components; `paper_placement`, `confidence`; main f300635d); `posture_outputs/strategic_posture_layers_tbl.rds` (engine layer units: `yard`, `strategic_choice`, `choice_possible`, `large_yard_case`, `security_rationale`, `coercive_import_share`, `choice_reason`); `posture_outputs/strategic_position_tbl.rds` (stage rows: `yard` = the remainder's own yard, `yard_rollup` = the cell roll-up); `repo/diagnostics/strategic_position/yf_paper_reproduction.csv` (cross-check). Canonical posture run c1bbb369 (PR #385, 2026-12-05; 2024 trade, 64-economy trusted network).
- No yard is re-derived. Paper yard = `paper_placement` (blank = not placed). Engine yard = the engine's `yard` column written by R/strategic_position/yard_rollup.R: Secure = small; Preserve, Catch Up, Partner, Accelerate at Deployment = medium; Watch = large (checked in the script). Borderline = `choice_possible` lists more than one choice.
- Matching: engine layer `layer_id` = curated `component_id`; units of the six technologies (Batteries, Electric Vehicles, Solar, Wind, Electric Grid, Nuclear) at five stages; Recovery omitted. Control band = engine `layer_type == control`. Comparison classes: agree, differ, paper_not_placed (in table, blank placement), not_in_paper_table (engine layer the paper does not list), stage_row (engine only).
- Version A groups follow the paper's examples; `bess-pcs` is shown under battery storage (the paper's BESS power-electronics example) although the curated table files it under Electric Grid. EVs and wind are not in version A because the paper places only one of their components (magnets).
- Country context columns (JPN, DEU, IND, AUS engine yards) travel in the plotted-data CSV of version B; they are not drawn.


### Caveats

- Paper placements are expert judgement curated from a discussion draft; cathode, anode, HALEU, LEU and next-gen PV carry low confidence in the curated table; transformers, cells/wafers and electric drive units are not placed.
- The engine's large yard is its Watch residual; a positive large-yard (commodity) case holds for only 4 of the 32 US layers shown (enclosures, conventional modules, racking, cables).
- The engine's control-layer Secure test reads the coercive share of the country's imports of the carrying stage basket (trade concentration, 2024), not the installed base of foreign inverters, controllers or vendor remote access; it is a proxy, and it is the main reason the US result differs from the paper.
- Engine yards are for the United States and change by country (see Finding). Engine yards are observed-data-driven classifications with curated node attributes (docs/yf_node_attributes.md); paper placements are judgement. Neither is ground truth.
- NdFeB magnets: the paper places them once (filed under Wind); the comparison is made against both the EV and the wind engine unit (agree for EVs, differ for wind).


### Discrepancies

- Recorded, not resolved, in the charts (bold labels in B, squares in A) and listed under Finding. Main themes: (1) grid/reactor control layers small (paper) vs large (engine, US); (2) enrichment (HALEU, LEU) and rare-earth separation small (paper) vs medium (engine: Catch Up on a credible pathway; LEU borderline); (3) conventional modules and battery enclosures large (paper) vs medium (engine: Preserve on US position and prize, with a positive large-yard case the engine overrides); (4) anode graphite medium (paper, low confidence) vs small (engine, coercive chokepoint).
- Large power transformers: the paper treats them as a capacity constraint and does not place them; the engine gives them the medium yard for the US (Preserve, borderline). Consistent with SPEC section 7: a capacity problem rather than a coercive vulnerability.
- Reproduction diagnostic (main f300635d) vs canonical run for US layer yards: no mismatches.
- The reproduction diagnostic's modal engine yard across all assessed economies is large for 19 of its 22 rows (vs 5 of 22 for the United States); the cross-country mode is not used here.


## Figure 6. Tariff exposure among trusted and coercive suppliers

### Method

- Input: `outputs/trade_fence_explainer/data/05_yards_fences_audit.csv` (explainer build; build_info: data month 2026-08, snapshot 2026-12-04, tri commit a9063f35, open 5 / high 15). TRI columns `tri_trusted`, `tri_coercive`, `tri_china`, `tri_nonaligned` = scripts/28 headline measure `collected_2026-08_adcvd`: Census calculated duty for August 2026 + AD/CVD deposits in force 3 Nov 2026 (all-others / country-wide rates, line cap 100%), 2024 import weights, Waugh TRI (uniform tariff with the same welfare cost).
- Tariff vintage: **Aug 2026 observed + AD/CVD only**. The `*_dec4` statutory snapshot columns are not plotted (no mixing); they are quoted as a sensitivity in caveats.
- Supplier groups: the posture engine's `sp_coercive_pairs()` rule (docs/us_trade_restrictiveness.md): coercive = China, Hong Kong, Macao, Russia and the China-leaning UN-voting bloc; trusted = the US-leaning bloc (OSI trusted network); non-aligned = the rest (Mexico, Taiwan, India among them). China is a subset of coercive in 6a.
- Posture: USA rows of the canonical `posture_outputs/strategic_position_tbl.rds` (2026-12-05 rebuild) joined on tech x stage (see notes/fig07.md for the diff against the audit's posture).
- Row rule (fixed before plotting, `F06_ROWS` in R/fig06_tariff_exposure.R): the SPEC's ten candidate steps (Batteries refining/components/assembly, Solar components/assembly, Wind components/assembly, Grid refining/assembly, Nuclear components) plus Wind refining, the only other Partner-choice step with non-thin imports. Deployment cells are excluded because they are scored on the same HS6 basket as Assembly (would repeat a row). Rows sorted by trusted TRI. No row selected or dropped on its value.
- Trusted share of 2024 imports (6a right column) = `w_total` Trusted / All suppliers from `tri_outputs/us_trade_restrictiveness_cells.rds` for the same measure.
- Code: R/fig06_tariff_exposure.R (pure), scripts/lib_fig67.R (shared IO for 6 and 7), scripts/06_partner_tariff_exposure.R.


### Caveats

- TRI is a welfare-equivalent uniform tariff; it is not a statutory rate, collected duties, a consumer-price effect, an effective rate of protection or pass-through.
- Fixed 2024 import weights: goods already priced out of trade by 2025-26 tariffs keep their 2024 weight; lines with no Aug 2026 trade take their partner's HS8/HS6 rate.
- AD/CVD at all-others / country-wide deposit rates; company-specific rates and circumvention rulings are not seen.
- Most trusted-partner TRI in several steps comes from Section 232 metals duties (a national-security instrument applied to all origins); readers should not infer the tariffs target partners.
- Non-aligned is a heterogeneous residual (includes USMCA partner Mexico, whose qualifying goods enter duty-free) and must not be read as coercive or as partners.
- The coercive group can pay more than China alone (Solar assembly: coercive 63.7% vs China 44.0%) because it includes other bloc members subject to AD/CVD; values are not additive across panels.
- Dec 4 2026 statutory snapshot raises trusted values in four of the 11 rows (Solar components 8.3 -> 12.0%, Solar assembly 18.5 -> 27.6%, Wind assembly 21.8 -> 34.0%, Grid assembly 12.1 -> 18.6%); the observed August values are the conservative choice.


### Discrepancies

- Posture: Batteries refining is Secure / small yard in the 2026-12-05 posture but Catch Up / medium yard in the audit build (Nov 2026). The chart shows the current posture; TRI values are unchanged.
- SPEC lists Battery refining as a partnership/diversification candidate; in the current OSI posture it is a Secure (small yard) step, i.e. a security rationale with an open gate for trusted producers. Kept, labelled Secure.
- Grid refining and Solar components are Watch (large yard) in OSI: the rationale is affordable access (open to all), not partnership specifically.


## Figure 7. Strategic priorities versus actual tariff policy (tariff alignment audit)

### Method

- Audit: `outputs/trade_fence_explainer/data/05_yards_fences_audit.csv` (explainer build, snapshot 2026-12-04, tri commit a9063f35). TRI values reproduce `tri_outputs/us_trade_restrictiveness_cells.rds` measure `collected_2026-08_adcvd` exactly (asserted).
- **Classification logic (unchanged, sourced, not copied):** `tri_posture_verdict()` in R/strategic_position/trade_restrictiveness.R, thresholds from config/us_trade_restrictiveness.yml (open 5, high 15):
  - Secure: "In line" if coercive TRI >= 15 and trusted TRI < 5; "No tariff fence" if coercive TRI < 5 (or missing); otherwise "Partial fence".
  - Watch: "In line" if all-supplier TRI < 5, else "Fence above recommendation".
  - Preserve, Catch Up, Partner, Accelerate: "In line" if trusted TRI < 5 (missing trusted = 0), else "Taxes trusted partners".
  - `tfe_verdict4()` (R/trade_fence_explainer/explainer_data.R) maps to four categories: In line -> Aligned; Taxes trusted partners; Fence above recommendation; No tariff fence + Partial fence -> Fence below recommendation / missing.
  - Only cells with traded goods (`in_basket`) get a verdict; cells with no posture are "Not assessed".
- **The assumption behind the verdict:** the recommended tariff fence is not an independent judgement; it is read off the strategic choice, which OSI derives from the yard (fence follows the yard: Secure = high fence on coercive suppliers, Compete choices = open gate for trusted, Watch = low fence for all; policy_design.R `ppd_read_check()` enforces it). The paper now separates yard placement from intervention intensity, so every verdict here is labelled PROVISIONAL and 7d gives the descriptive alternative.
- **Posture re-join (documented, not a rewrite):** the audit's posture columns come from the Nov 2026 explainer build. The canonical posture is the 2026-12-05 `strategic_position_tbl.rds`. `f67_current_audit()` keeps the audit's TRI values (one vintage) and its own verdict as `verdict4_audit`, joins the current USA posture, and re-runs the same two functions with the same thresholds. Both verdict sets are in figures/data/fig07a_tariff_alignment.csv (`verdict4`, `verdict4_audit`, `verdict_changed`).
- USA posture differences, audit build vs 2026-12-05 (data/processed/fig07_posture_diff_usa.csv), in assessed cells:
  - Batteries refining: compete / Catch Up / moderate / medium -> secure / Secure / high / small (verdict Taxes trusted partners -> Fence below / missing, "Partial fence").
  - Electric grid components: deploy / Watch / low / large -> compete / Preserve / moderate / medium (verdict Fence above -> Taxes trusted partners).
  - Catch Up -> Preserve, same yard and verdict test: Grid assembly, Nuclear components, Nuclear assembly, Gas assembly, Oil assembly.
  - Outside the audit's assessed cells: Recovery cells blank in the audit are `not_assessed` in the table (coding only); Geothermal deployment is now Watch / large (no traded-goods basket, so no verdict).
  - Net effect on counts: Aligned 12 -> 12, Taxes trusted 17 -> 17, Above 16 -> 15, Below 1 -> 2.
- Summary counts: cells with a verdict, 46 (= the audit's assessed set). Shares = count / 46.
- Trade weights: `tfe_dollar_weighted()` (the explainer's own function) on `tri_outputs/us_trade_restrictiveness_goods.rds` and the HS6 master basket, run for the current verdicts and the audit verdicts; with the audit verdicts it reproduces the explainer's 06_dollar_weighted_misalignment.csv to the dollar (asserted). Bases: gross, gross_no_deployment, dedup_equal_split (headline), dedup_deployment (sensitivity). Table in data/processed/fig07_dollar_weighted.csv.
- Threshold sensitivity (open line; high fixed at 15): 5% -> 12 / 17 / 15 / 2; 10% -> 16 / 13 / 15 / 2; 15% -> 25 / 8 / 11 / 2 (data/processed/fig07_threshold_sensitivity.csv).
- Dec 4 2026 statutory snapshot with the current posture gives the same counts as August observed (12 / 17 / 15 / 2); not plotted (no vintage mixing).
- 7d: one observation per producing step (Deployment excluded from medians, drawn hollow), unweighted medians; small yard (2 steps) labelled instead of a median.
- Code: R/fig06_tariff_exposure.R (shared prep `f67_*`), R/fig07_tariff_alignment.R (pure builders), scripts/lib_fig67.R, scripts/07_tariff_alignment.R.


### Caveats

- Verdicts are provisional: the recommended fence is derived from yard/choice by rule, not from a minimum-effective-intervention judgement.
- This is a TARIFF alignment audit, not an industrial-policy alignment assessment. Tariffs are one fence type: export controls, investment screening, procurement rules, cybersecurity requirements and bans can fence where TRI is low, and a "missing" tariff fence may be appropriate (EV refining).
- TRI is not a statutory rate, collected duty, consumer-price effect, effective rate of protection or pass-through.
- Thresholds 5% and 15% are audit config values; the taxes-trusted count falls from 17 to 13 at a 10% open line.
- Deployment cells repeat the Assembly basket (same goods), so 9 Deployment verdicts are not independent observations; cell counts include them as the audit does, trade-weighted totals do not double count.
- Watch "above" verdicts use all-supplier TRI, which mixes tariffs on coercive suppliers into a test the framework writes as "open to all"; 14 of 15 are also above 5% for trusted partners.
- The audit's own `verdict_reason` for "Partial fence" reads "Coercive suppliers pay X%, below the high band" even when the coercive TRI is above the high band and the failure is on the trusted side (Batteries refining, 43%). The chart footnote (†) states the correct reason; the function is not changed.
- Trade-weighted shares depend on how shared HS6 codes are attributed (see Finding).


### Discrepancies

- Posture vintage: the published explainer audit (Nov 2026) and this figure (2026-12-05 posture) differ in two verdicts (Batteries refining, Grid components); the explainer's 05b_verdict_summary.csv shows 12 / 17 / 16 / 1, this figure 12 / 17 / 15 / 2.
- Paper vs OSI: the paper treats fence height as separate from yard; OSI's audit derives the expected tariff fence from the yard. Recorded, not resolved.
- Grid: OSI places Grid refining and extraction in the large yard (Watch); a paper reading of "security-sensitive grid controls" would sit in a small yard at component/layer level, which this tech x stage audit cannot see (corner marks flag cells where a layer sits in another yard).
- Battery components vs deployment: components are Preserve (medium), deployment Accelerate (medium by OSI mapping); both tax trusted partners (7% and 9%).


## Figure 8. The affordability cost of protection (exploratory)

### Method

- Inputs (all logged with md5 in data/inputs_used/fig08.csv; measured values in data/processed/fig08_measured_inputs.csv):
  - BNEF LCOE Data Viewer, 2026-08-11 release (`raw/2026-08-11 - LCOE Data.xlsb`, flattened once to `raw_cache/bnef_lcoe/2026-08-11 - LCOE Data__Raw LCOE data.csv` by scripts/utils/bnef_lcoe.R): US Capex for PV fixed-axis and PV tracking, 2024, 2025 real US$/kW. Historical 2024 values are identical across Low/Mid/High scenarios (checked in script, then collapsed).
  - BNEF Energy Transition Supply Chains 2025 (`raw/BNEF_Energy Transition Supply Chains 2025.xlsx`, sheet Figure 17, "Solar module, onshore wind turbine and battery pack prices"): global crystalline-silicon module spot price, nominal US$/W, annual 2019-2024 (BNEF, PV Infolink).
  - IEA relative production costs (`raw/Relative_Costs_IEA.csv`, 2023, China = 100; the existing OSI "IEA relative equipment cost" input): Solar PV rows for the US (114.3) and EU (140.8), drawn as context lines only.
- Definitions: reference share = module price (US$/W) x 1000 / capex (US$/kW); capex change = module share x module premium. The premium is applied to modules only; balance of system, soft costs, financing and tax credits are held unchanged.
- Assumptions (labelled as such on the charts): module shares 20/30/40%; premia 0-100% (8a) and 10/25/50/100% (8b).
- Three stylised scenarios (open sourcing / limited domestic floor / extensive localisation) were NOT built: no measured price premium for any sourcing scenario exists in the repository (see Missing inputs).
- Repository search (2026-12-09): stages raw root (all LCOE / cost / price / solar / BNEF / IRENA / LBNL / NREL file names), processed outputs (`cost_competitiveness_tbl.rds`, `lcoe_competitiveness_tbl.rds`, `energy_prices_tbl.rds`: LCOE and relative-cost indices, no capex breakdown), all 75 figure sheets of BNEF ETSC 2025 (only a world module spot price; the tariff sheets 61/72/75 give tariff rates, which the spec forbids converting into pass-through), docs/sources.md and docs/*.md. No LBNL Utility-Scale Solar, NREL ATB / PV cost benchmark, IRENA cost database, SEIA/Wood Mackenzie or US module price series is present.

### Missing inputs (research-ready prototype)

1. US delivered module price (e.g. US DDP utility module price series) versus the world spot price: the observed premium of the current US policy regime.
2. US module (and equipment) share of utility PV installed cost: NREL PV system cost benchmark or LBNL Utility-Scale Solar component breakdown.
3. Cost of US-made modules with and without 45X credits, and of US cells/wafers, to price the "limited floor" (domestic module assembly) and "extensive localisation" (cells, wafers, polysilicon) scenarios.
4. Capacity factor and WACC (e.g. NREL ATB) to translate capex changes into LCOE (the BNEF extract has capex, O&M and LCOE but no CF or WACC).
5. A defensible deployment response (price elasticity of US solar additions or a deployment model) before any deployment-loss estimate.
With 1-3 the script can plot the three scenarios as points on chart 8a; with 4 it can add an LCOE axis.


### Caveats

- Sensitivity, not an estimate: shares and premia are assumptions; only the reference share is derived from measured data.
- The reference share mixes a world module spot price with US capex; the US delivered module price and the US module share of capex are not in the repository. The US share is very likely higher than the reference.
- Premium applies to modules only and is fully paid by the project; no change to balance of system, soft costs, financing or tax credits.
- IEA gaps are manufacturing production costs relative to China (2023), not prices, and not a forecast of any policy's price effect. Chinese prices in 2024 were below many producers' costs (BNEF ETSC overcapacity sheets), so cost gaps and price gaps differ.
- No tariff pass-through is inferred and no deployment effect is estimated.
- Capex only: financing scales with capex, so the LCOE effect is the capex change times the capital-recovery share of LCOE (smaller only by the O&M share); not computed here.
- The reference share divides a nominal 2024 module price by capex in 2025 real dollars; the deflator gap (a few percent of the share, i.e. about 0.3 percentage point) is not corrected.
- DC/AC basis (added at QC): the module price is per watt DC; the BNEF capex unit is "$ per kilowatt" with no stated DC/AC basis in the extract. If capex is per kW AC, the reference share is understated by the DC/AC ratio (typically about 1.2-1.35 for US utility PV), i.e. roughly 12-14% rather than 10-11%. The "about 1% per 10%" headline would then be about 1.2-1.4%.
- Hybrid reference (added at QC): world spot price over a US capex that already embeds 2024 US (above-world) module prices; at true open-market module prices US capex would be lower, so the reference is a lower bound on the open-market module share.


### Discrepancies

- **Paper headline vs evidence.** The proposed headline ("The strategic benefits of manufacturing protection must be weighed against its deployment costs") is a normative statement the data cannot test: neither benefits nor deployment costs are measured. The charts use descriptive headlines about the capex arithmetic instead.
- **Size of the affordability cost.** At the measured open-market reference share the capex effect of module protection is small (about 1% per 10% premium). If the paper implies module protection is a large deployment cost, that holds only with a large premium AND a module share well above the open-market reference, or through deployment volumes; neither is evidenced in the repository. Recorded, not resolved.
- **Production cost vs price.** OSI's IEA relative-cost input (US +14% vs China) is a production-cost gap; the observed US-world module price gap under current trade measures is larger (not measured here). The two should not be used interchangeably in the paper.


## Figure 9. Industrial capabilities evolve over time (exploratory)

### Method

- Inputs (logged with size, mtime and md5 in `data/inputs_used/fig09.csv`):
  - `raw/hs92_country_product_year_6.csv` - Atlas of Economic Complexity HS92 6-digit country x product x year,
    Harvard Dataverse doi:10.7910/DVN/T4CHWJ V18 (released 2026-04-22), 1995-2024, reconciled exporter/importer values in
    current USD. Rows for the four codes are cached in `data/processed/fig09_atlas_extract.rds`, keyed on file size + mtime.
  - `raw/hs92_product_year_6.csv` - Atlas world totals, used only for QC.
  - `processed/coalition_tbl.rds` - canonical coalition table (posture run c1bbb369, 2026-12-05) for supplier groups.
  - `repo/data/reference/energy_hs6_master.csv` - OSI basket note on HS 8541.40 (PV share of HS2022 successors).
  - `raw/comtrade_energy_trade.csv` - Comtrade reporter exports of narrow HS2022/HS2012 codes, coverage QC only.
- Products (HS92 codes, chosen because their definition is continuous 1995-2024 in the Atlas HS92 panel):
  8541.40 photosensitive semiconductor devices incl. PV cells and modules; 8507.80 other accumulators (Li-ion, which
  became 8507.60 in HS2012, plus NiMH etc.); 8504.23 liquid-dielectric transformers > 10 MVA; 8504.40 static converters.
- Share of world exports = exporter's value / sum of all Atlas exporters' values for that HS6 x year (Hong Kong and
  other hubs included in the world total). Ratio of same-year current dollars; no deflator needed for a share.
- Chart A: five fixed economies, every year; a missing Atlas row for a focus economy would be zero, but QC confirms none
  is missing. Chart B: top 3 by share in four snapshot years. Supplier group: US; China; coalition `tier` core/partner =
  trusted; otherwise `bloc == "China-leaning"` = other potentially coercive; else non-aligned. Applied to every year.
- No RCA, production share or real-value series was built: RCA would need a second (total-exports) denominator that adds
  little for the message, and no consistent 1995-2024 production series exists in the repo. The task's suggested
  `atlas_cache/atlas_cells.rds` (Chart of the Day) and the root SITC3 Comtrade rds were not needed: the raw Atlas HS92
  file is the same source at full 6-digit detail, and SITC3 has no clean code for PV, Li-ion or large transformers.


### Caveats

- Exports measure where goods ship from, not engineering capability, firm ownership or learning. Foreign-owned plants
  count for the host economy (Korean-owned battery plants in Hungary/Poland, Chinese-owned solar plants in Southeast
  Asia); that ownership context is not measured by these data.
- HS92 codes are broader than the technologies: 8541.40 includes LEDs and photodiodes (PV was 76% of its HS2022
  successors' world exports in 2023 per the OSI basket note); 8507.80 includes NiMH and other accumulators (in the
  1990s NiMH was probably a large part of Japan's share; not separable in HS92); 8504.40 is general-purpose power electronics.
- Value shares are not volume or capacity shares; module prices fell steeply after 2010, so value shares can move
  without volumes moving.
- Re-exports are not removed. Hong Kong's share is small (at most 5.6% in static converters, 4.4% in batteries, 3.4% in solar, 0.3% in transformers).
- 1995 world markets were small (batteries $1.7bn, PV $3.1bn, large transformers $1.0bn vs $104bn, $66bn, $8.8bn in
  2024), so early shares rest on small bases; large transformers are lumpy, project-driven trade (Japan's 1997-98 spike).
- Wind is not shown: HS92 has no wind-turbine code (8502.31 exists from HS1996 and maps back into 8502.30).
- Supplier groups are today's classification applied retroactively. Taiwan is outside the 64-economy network in the
  canonical coalition table (tier none, bloc Nonaligned) and is shown as non-aligned; Vietnam is a network partner
  with a China-leaning UN-vote bloc and is shown as trusted, per the tier rule.


### Discrepancies

- Spec's proposed headline "Today's industrial leaders were not always competitive" is supported for China (all four
  products) and Korea (transformers), but the US is the opposite case: it was a top-3 exporter of solar (1995, 2005)
  and static converters (every snapshot) and is no longer a leader in solar. The data show leadership shifting mostly
  towards China, which is a less comforting lesson than generic churn. The US did lead one product, static converters,
  in 1996-2001 before China overtook it in 2002.
- Taiwan's OSI classification (outside the trusted network) may differ from how the paper treats Taiwan; recorded,
  not changed.
- Coverage QC: 2024 Comtrade reporter exports of Li-ion 8507.60 equal 104% of Atlas world 8507.80 (reporter vs
  reconciled values differ by a few percent); narrow PV 8541.42-43 equal 67% of Atlas 8541.40.


## Figure 10. Complementary allied industrial capabilities (exploratory)

### Method

- Inputs (vintage register in `data/inputs_used/fig10.csv`):
  - `posture_outputs/aib/aib_inputs.rds` (exporter_metrics: 2024 world export shares by node; production: IEA 2025 mine/refinery output listings and CIM 2025 operating capacity shares), `aib_results.rds` (meta$demand_iso = the 64-economy demand scope) and `aib_node_classification.csv` (residual_gap, node_classification, data_quality, supply_chain) of the canonical posture run (supply-depth rebuild, main c1bbb369, 2026-12-05; 2024 trade; 64-economy trusted network).
  - Cross-check: the Explorer's current-trade AIB run (`aib_current/aib_inputs.rds`, `aib_node_classification.csv`, Nov 2026).
  - `processed/geo_alignment_tbl.rds` and `processed/coalition_tbl.rds`; `config/aib_strategic_layer.yml` (`allied.treat_as_allied`).
  - `posture_outputs/strategic_position_tbl.rds` (US, Batteries: `strategic_choice`, `yard` by six-stage `supply_chain`; competitive position printed for QC only).
  - `raw/GCIM_Investment_Capacity_aggregated.xlsx` (sheet mfg_ind_capacity; CIM Global 2026 release, Q4 2025 data; Batteries / Cells, GWh).
  - `processed/cm_fdi_projects_tbl.rds` (destination USA, tech Batteries, index_use).
- Nodes: the 11 battery-chain nodes of the AIB electro-industrial dictionary from ores to Li-ion cells & packs. Six-stage labels are the AIB run's own `supply_chain` (the script stops if they differ). One measure per node so supplier-group rows add up: production listing where the AIB run has one (IEA 2025 mine output: lithium, cobalt, natural graphite; IEA 2025 refinery output: lithium chemicals, nickel, cobalt, synthetic graphite; CIM 2025 operating capacity: cells), otherwise 2024 world export share (cathode materials, foil/electrolyte, separators/parts). Cathode reads exports because CIM's EAM listing names only China, Korea and the US.
- Supplier groups (US perspective), precedence: USA > China (CHN, HKG, MAC) > trusted network (the run's 64-economy demand scope = coalition core + partner tiers + `treat_as_allied`; checked identical) > potentially coercive to the US (`sp_coercive_pairs()`: coercive powers CHN/HKG/MAC/RUS plus the opposite UN-voting bloc) > non-aligned (everything else). Trusted wins over the bloc rule (user decision 2026-11-25: the 64-economy network is allied everywhere); the four trusted members the bloc rule calls potentially coercive (ARE, IDN, OMN, VNM) are reported, and those with >= 10% of a node (Indonesia) are marked ‡.
- Partner rows: trusted-network members (excl. US) with >= 10% of world supply of at least one node, ordered by the chain position of their largest share. Display bins are ordinal classes of the continuous share; every cell prints the exact share.
- Missing: an economy absent from a partial IEA listing is "n/l" (unknown, bounded by the node's 'not attributed' share), never 0. Export shares and CIM listings are complete listings, where absence = 0.
- Gap row: AIB `residual_gap` = share of the trusted network's 2024 node imports not restored after optimised re-routing of all non-Chinese existing trade when China's exports stop (headline shock china_100); cobalt ores are INSUFFICIENT DATA (n/a).
- Choice row: OSI `strategic_choice` and `yard` for USA x Batteries x stage, mapped to nodes by the node's six-stage label.
- Chart B, capacity: CIM categories Current operational (operating 2025), Operational yet to come online (ramping), Under construction, Announced (each to 2030); Paused excluded. Country names -> ISO3 (countrycode with custom matches), grouped as above. New calculation: sums by group and status only.
- Chart B, capital: `capital_usd_m x attribution_weight` (foreign parent's share; JV shares with US partners are not foreign capital), statuses Completed/Operational = built, Under Construction, Announced; Cancelled and Paused excluded; 11 projects without disclosed capital are not counted. Top five parent economies shown; other trusted parents pooled.


### Caveats

- Mixed measures across columns (physical output, operating capacity, export share); columns are not comparable with each other, only rows within a column.
- Export-share columns (cathode, foil/electrolyte, separators) understate China where its output is consumed at home; China holds most cathode plant capacity.
- IEA listings name main producers only; 'not attributed' is 2-12% in the mining and refining columns.
- The trusted network includes DR Congo (66% of cobalt ore) and Indonesia (45% of nickel intermediates, 15% of cobalt ore), which the OSI bloc rule would class as potentially coercive (Indonesia) or whose ore flows mostly to Chinese refiners; the trusted-network share of those columns is sensitive to the classification.
- The gap row is a re-routing scenario on 2024 trade with no new capacity, not a forecast; it is a trade measure, so domestic production consumed at home is outside it.
- The OSI choice row is a different layer (technology x stage cell built on basket codes and the competitive-position / need / prize engine) from the AIB nodes; it is shown for orientation, not as a node-level verdict.
- Chart B: CIM tracks a fixed set of economies (27 trusted partners, the US and China have cell plants in it); it lists no plants in other potentially coercive or non-aligned economies, which is a coverage limit, not a measured zero. The 27 trusted partners include Indonesia and Vietnam (trusted members the OSI bloc rule would class as potentially coercive). Capacity is nameplate, not output; announced and under-construction capacity will not all be built. Capital is disclosed capital only. AESC is filed under China (parent Envision) and Stellantis under the Netherlands, as in the CM-FDI table.
- Single-year snapshot; no time dimension (see Figure 9 for how capabilities move).


### Discrepancies

- **Paper vs OSI: battery refining materials.** `yards_fences_assessments.csv` places cathode active materials (`bess-cathode`) and anode materials (`bess-anode`) in the **medium** yard; OSI's choice for the US in Batteries x Refining is **Secure (small yard)** in the canonical posture run. The heatmap supports the OSI concern for anode graphite (China 94%, gap 62%) more than for cathodes (trusted 73% of exports, gap 36%), but the cathode export measure understates China. Recorded, not resolved.
- **Paper vs OSI: cells.** Paper places battery cells (`bess-cells`) in the medium yard; OSI's US choice at Assembly is Preserve (medium yard). Consistent.
- **Posture run vs Explorer run (AIB residual gap, 2024 trade vs current trade):** cathode 36% vs 57%; natural graphite 51% vs 34%; lithium chemicals 51% vs 31%; anode graphite 62% vs 51%; foil/electrolyte 14% vs 28%; cells 60% vs 69%; separators 37% vs 38%; node classes identical. The chart uses the posture run (the pinned vintage); quoting a gap in text should name the run.
- **Competitive position percentile vs supply share.** OSI's six-stage `competitive_position_percentile` puts the US in the top 1-6% of 219 economies at every battery stage (Extraction 0.94, Refining 0.97, Components 0.99, Assembly 0.99) while the US holds 6% or less of world supply in every node. The percentile is a rank on a multi-family score, not a share; the chart therefore uses shares and does not plot the percentile.
- **Proposed headline.** The SPEC's "The industrial base available to the United States extends beyond its borders" holds for ores and some components, not for refining, anodes or cells; the published headline states both.


## Input vintage register

Every file each figure script read (via yf_in), with size, timestamp and md5.

| Figure | Root | File | Bytes | Modified | md5 |
|---|---|---|---:|---|---|
| fig01 | repo | `config/posture_policy_design.csv` | 36793 | 2026-12-09 10:42 | `c5b52388dd` |
| fig02 | repo | `data/reference/yards_fences_assessments.csv` | 13965 | 2026-12-09 10:42 | `62877b39fa` |
| fig02 | repo | `data/reference/posture_node_attributes.csv` | 158579 | 2026-12-09 10:42 | `e8b1ea034f` |
| fig02 | posture_outputs | `strategic_posture_layers_tbl.rds` | 1507226 | 2026-12-02 17:21 | `12a02833e4` |
| fig02 | processed | `geo_alignment_tbl.rds` | 395955 | 2026-12-02 17:07 | `47bd50fdd4` |
| fig02 | repo | `dashboard/public/data/sector/manifest.json` | 72716 | 2026-12-09 10:42 | `f2b505f38a` |
| fig02 | repo | `dashboard/public/data/sector/sector-meta.0f70b356.osb` | 115104 | 2026-12-09 10:42 | `0f70b35615` |
| fig02 | repo | `dashboard/public/data/sector/sector-trade-wind.fcc73b67.osb` | 416954 | 2026-12-09 10:42 | `fcc73b6748` |
| fig02 | repo | `dashboard/public/data/sector/sector-trade-nuclear.1465a51d.osb` | 113715 | 2026-12-09 10:42 | `1465a51d20` |
| fig02 | repo | `dashboard/public/data/sector/sector-trade-electric-grid.5c1326e2.osb` | 462154 | 2026-12-09 10:42 | `5c1326e255` |
| fig02 | repo | `dashboard/public/data/sector/sector-trade-batteries.9ff207be.osb` | 312758 | 2026-12-09 10:42 | `9ff207be16` |
| fig02 | repo | `dashboard/public/data/sector/sector-trade-electric-vehicles.2eb06ac8.osb` | 454621 | 2026-12-09 10:42 | `2eb06ac863` |
| fig02 | repo | `dashboard/public/data/sector/sector-trade-solar.e1cffc26.osb` | 454414 | 2026-12-09 10:42 | `e1cffc26a3` |
| fig03 | posture_outputs | `aib/allied_trade_stress_test.csv` | 4894332 | 2026-12-02 17:07 | `a9d145144c` |
| fig03 | posture_outputs | `aib/aib_node_classification.csv` | 69876 | 2026-12-02 17:07 | `8ffc44f293` |
| fig03 | aib_current | `allied_trade_stress_test.csv` | 4912707 | 2026-11-25 17:59 | `ce8eda67ac` |
| fig03 | repo | `config/aib.yml` | 22941 | 2026-12-09 10:42 | `27d01f54c1` |
| fig04 | posture_outputs | `strategic_position_tbl.rds` | 5212374 | 2026-12-02 17:21 | `e896a6073b` |
| fig04 | repo | `config/strategic_position.yml` | 56417 | 2026-12-09 10:42 | `323e01b077` |
| fig05 | repo | `data/reference/yards_fences_assessments.csv` | 13965 | 2026-12-09 10:42 | `62877b39fa` |
| fig05 | posture_outputs | `strategic_posture_layers_tbl.rds` | 1507226 | 2026-12-02 17:21 | `12a02833e4` |
| fig05 | posture_outputs | `strategic_position_tbl.rds` | 5212374 | 2026-12-02 17:21 | `e896a6073b` |
| fig05 | repo | `diagnostics/strategic_position/yf_paper_reproduction.csv` | 13521 | 2026-12-09 10:42 | `4d65e41801` |
| fig06 | repo | `outputs/trade_fence_explainer/data/05_yards_fences_audit.csv` | 19357 | 2026-12-09 10:42 | `9faa31f93c` |
| fig06 | repo | `outputs/trade_fence_explainer/data/build_info.csv` | 342 | 2026-12-09 10:42 | `b6f9832bd5` |
| fig06 | repo | `config/us_trade_restrictiveness.yml` | 3066 | 2026-12-09 10:42 | `d5c4fedbb1` |
| fig06 | posture_outputs | `strategic_position_tbl.rds` | 5212374 | 2026-12-02 17:21 | `e896a6073b` |
| fig06 | tri_outputs | `us_trade_restrictiveness_cells.rds` | 48807 | 2026-11-09 12:40 | `5451077a4c` |
| fig07 | posture_outputs | `strategic_position_tbl.rds` | 5212374 | 2026-12-02 17:21 | `e896a6073b` |
| fig07 | repo | `outputs/trade_fence_explainer/data/05_yards_fences_audit.csv` | 19357 | 2026-12-09 10:42 | `9faa31f93c` |
| fig07 | repo | `outputs/trade_fence_explainer/data/build_info.csv` | 342 | 2026-12-09 10:42 | `b6f9832bd5` |
| fig07 | repo | `config/us_trade_restrictiveness.yml` | 3066 | 2026-12-09 10:42 | `d5c4fedbb1` |
| fig07 | tri_outputs | `us_trade_restrictiveness_cells.rds` | 48807 | 2026-11-09 12:40 | `5451077a4c` |
| fig07 | tri_outputs | `us_trade_restrictiveness_goods.rds` | 15341335 | 2026-11-09 12:40 | `0f3ddc85cf` |
| fig07 | repo | `data/reference/energy_hs6_master.csv` | 89155 | 2026-12-09 10:42 | `47490b0950` |
| fig07 | repo | `outputs/trade_fence_explainer/data/06_dollar_weighted_misalignment.csv` | 13513 | 2026-12-09 10:42 | `fd75b4a5c2` |
| fig08 | raw | `../raw_cache/bnef_lcoe/2026-08-11 - LCOE Data__Raw LCOE data.csv` | 2021698 | 2026-10-27 00:38 | `632ff9f085` |
| fig08 | raw | `BNEF_Energy Transition Supply Chains 2025.xlsx` | 2265530 | 2026-10-26 19:48 | `10fbcadaef` |
| fig08 | raw | `Relative_Costs_IEA.csv` | 1960 | 2026-10-26 19:48 | `fae0139b37` |
| fig09 | raw | `hs92_country_product_year_6.csv` | 1014979406 | 2026-10-29 15:50 | `1a4d55307e` |
| fig09 | raw | `hs92_product_year_6.csv` | 5617888 | 2026-10-29 15:52 | `432abeddc2` |
| fig09 | processed | `coalition_tbl.rds` | 13472 | 2026-12-02 17:07 | `1a946f7c00` |
| fig09 | repo | `data/reference/energy_hs6_master.csv` | 89155 | 2026-12-09 10:42 | `47490b0950` |
| fig09 | raw | `comtrade_energy_trade.csv` | 21129390 | 2026-10-30 13:22 | `42692b2d70` |
| fig10 | posture_outputs | `aib/aib_inputs.rds` | 24328458 | 2026-12-02 17:07 | `9ec9ab9afe` |
| fig10 | posture_outputs | `aib/aib_results.rds` | 2730660 | 2026-12-02 17:07 | `8ec5114403` |
| fig10 | posture_outputs | `aib/aib_node_classification.csv` | 69876 | 2026-12-02 17:07 | `8ffc44f293` |
| fig10 | aib_current | `aib_inputs.rds` | 24361736 | 2026-11-25 17:22 | `982a0dcad6` |
| fig10 | aib_current | `aib_node_classification.csv` | 69678 | 2026-11-25 18:47 | `99901f3539` |
| fig10 | processed | `geo_alignment_tbl.rds` | 395955 | 2026-12-02 17:07 | `47bd50fdd4` |
| fig10 | processed | `coalition_tbl.rds` | 13472 | 2026-12-02 17:07 | `1a946f7c00` |
| fig10 | processed | `cm_fdi_projects_tbl.rds` | 281715 | 2026-12-02 17:07 | `254ba99a1f` |
| fig10 | repo | `config/aib_strategic_layer.yml` | 9747 | 2026-12-09 10:42 | `599e6491a0` |
| fig10 | posture_outputs | `strategic_position_tbl.rds` | 5212374 | 2026-12-02 17:21 | `e896a6073b` |
| fig10 | raw | `GCIM_Investment_Capacity_aggregated.xlsx` | 606096 | 2026-10-26 19:48 | `07b0464db6` |

