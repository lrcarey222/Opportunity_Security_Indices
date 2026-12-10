# Figure 2: Concentration is not vulnerability

## Charts

- **fig02a_concentration_vs_consequence** (version A, dot plot; recommended main version). Headline: Six of 14 physical components have a potentially coercive supplier with half or more of world supply; only three also carry high or severe consequences
  Caption: Exposure to potentially coercive suppliers against the ordinal consequence of disruption for 14 physical components; production or refining (filled) and world-export (hollow) shares shown separately; five digitally active control layers listed in a separate panel, off the trade axis.
- **fig02b_concentration_matrix** (version B, categorical matrix; alternative). Headline: Only three of 14 physical components sit where high or severe consequence meets a dominant coercive supplier
  Caption: Ordinal consequence rows by banded exposure (under 25%, 25-50%, 50% or more), with control layers in their own column.
- Source note (both): NEIS Center, Three Yards for Three Different Problems (discussion draft, Oct 2026), as curated in OSI yards_fences_assessments.csv; IEA Critical Minerals Dataset 2026 and Energy Technology Perspectives (production); UN Comtrade via the OSI Sector bundle, 2024 (exports); OSI strategic-position engine, canonical run of Dec 5 2026 (OSI yard for the United States).

## Finding

Concentration and consequence rarely coincide. 6 of 14 physical components have a potentially coercive supplier with 50% or more of world supply (Rare-earth separation, NdFeB permanent magnets, HALEU enrichment, Battery cells, Graphite anode materials, Conventional PV modules), but only 3 of them (Rare-earth separation, NdFeB permanent magnets, HALEU enrichment) also carry high or severe consequences, and HALEU's position rests on a curated assessment rather than data. Battery cells, graphite anode and conventional modules are concentrated but moderate in consequence; large power transformers and LEU enrichment are high-consequence but their largest coercive supplier holds only about a quarter of world exports, so their case rests on capacity (transformers) or a single supplier (Russia, LEU) rather than on concentration.

Why it matters: it supports the paper's points 1 and 2 (concentration alone and criticality alone do not establish a small-yard case). Strongest example: rare-earth separation and magnets - severe consequence, China 84% of world rare-earth refining, no substitute (separation), more than three years to rebuild.

Framework effect: reinforces the 'concentration is not vulnerability' argument, but qualifies the paper's placements. The OSI engine for the United States puts rare-earth separation, magnets, HALEU and LEU in the medium yard, not the small yard, because its coercion test also requires U.S. own exposure (coercive share of U.S. imports, or of embedded downstream use) to reach 25%, and U.S. imports of these nodes are only 14-20% coercive; it puts graphite anode (on embedded use) and EV-motor magnets (32% of U.S. imports) in the small yard. For control layers the paper places all five in the small yard; OSI places grid control, utility inverter firmware and reactor I&C in the large yard because its digital test also requires 25% of the carrying hardware to come from potentially coercive suppliers (U.S. grid hardware 17%, reactor hardware 3%), while BMS firmware and storage gateways pass (59%). The paper judges command access alone.

## Method

- Inputs: data/reference/yards_fences_assessments.csv (main f300635d) for consequence, substitutability, qualification and reconstitution time, digitally_active, paper_placement, confidence; data/reference/posture_node_attributes.csv for each layer's primary measure; posture_outputs/strategic_posture_layers_tbl.rds (canonical run c1bbb369, Dec 5 2026; USA rows) for coercive_top_share / coercive_top_iso3, supply_basis and the OSI yard; processed/geo_alignment_tbl.rds through sp_coercive_pairs() (R/strategic_position/supply_structure.R) for the U.S. coercive set; the published Sector bundle (dashboard/public/data/sector, trade.sub_exports, 2024, EU as members) for HS6 sub-component exports. Full file list with md5: data/inputs_used/fig02.csv.
- X, production: the posture engine's own coercion leg, coercive_top_share = largest single potentially coercive producer's share of world production or refining (IEA Critical Minerals 2026 refining; IEA manufacturing capacity), used only where the layer's primary measure is production. HALEU uses the curated override (0.9, Russia) and is drawn as a diamond marked as an assessment.
- X, trade: the same definition (largest single coercive supplier) applied to world exports of the HS6 sub-component the Y&F tool maps to the component. China's share was asserted equal to the bundle's own china column (max abs difference 0).
- Y: curated consequence (severe / high / moderate / low), plotted as ordered groups. No numeric severity score is created. Qualification / reconstitution time is printed as the curated ordinal category.
- Matrix bands: under 25%, 25-50%, 50% or more on the measure OSI's coercion test reads for the layer (production or assessment where present, else trade). 50% is the posture engine's coercive-dominance threshold; the bands are display bins, not a new metric.
- Digitally active layers (digitally_active == yes) never get a trade value: they appear only in the separate panel / column, described by consequence, time to harm, remote-command path and separability.
- New calculation: only the trade-side 'largest coercive supplier share' on HS6 sub-components (a re-application of the existing definition to an existing bundle measure).

## Caveats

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

## Discrepancies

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

## QC

Each label below was printed from the plotted tables (data/processed/fig02_tables.rds; figures/data/fig02a_*.csv, fig02b_*.csv) and checked against the source rows of strategic_posture_layers_tbl.rds, the Sector bundle and yards_fences_assessments.csv. China trade shares are asserted equal to the bundle's china column; the component count is asserted (14); headline counts are computed from the plotted table.
- Rare-earth separation: 84% CHN (IEA refining output; Rare Earths refining); 35% MMR (World exports (HS6); Rare-Earth Compounds (HS 2846.90)). Consequence severe; qualify/rebuild 1–3 yr / >3 yr; substitutability impossible; confidence moderate; paper small, OSI medium.
- NdFeB permanent magnets: 84% CHN (IEA refining output; Rare Earths refining); 50% CHN (World exports (HS6); Permanent Magnets & Magnet Parts (HS 8505.11, 8505.19, 8505.90)). Consequence severe; qualify/rebuild 1–3 yr / >3 yr; substitutability hard; confidence moderate; paper small, OSI medium.
- HALEU enrichment: 90% RUS (Curated assessment; HALEU enrichment capacity (curated)). Consequence high; qualify/rebuild >3 yr / >3 yr; substitutability impossible; confidence low; paper small, OSI medium.
- LEU enrichment: 27% RUS (World exports (HS6); Nuclear Fuel Cycle (HS 2844.20)). Consequence high; qualify/rebuild 3–12 mo / >3 yr; substitutability impossible; confidence low; paper small, OSI medium.
- Large power transformers: 25% CHN (World exports (HS6); Transformers (HS 8504.21 and 6 more)). Consequence high; qualify/rebuild 1–3 yr / 1–3 yr; substitutability hard; confidence low; paper none, OSI medium.
- Battery cells: 60% CHN (World exports (HS6); Battery Cells (HS 8507.60)). Consequence moderate; qualify/rebuild 3–12 mo / 1–3 yr; substitutability moderate; confidence moderate; paper medium, OSI medium.
- Graphite anode materials: 94% CHN (IEA refining output; Graphite refining); 54% CHN (World exports (HS6); Anode Materials (HS 3801.10, 3801.90)). Consequence moderate; qualify/rebuild 1–3 yr / 1–3 yr; substitutability hard; confidence low; paper medium, OSI small.
- Cathode materials: 25% IDN (World exports (HS6); Cathode Materials & Battery Precursors (HS 2820.10 and 8 more)). Consequence moderate; qualify/rebuild 1–3 yr / 1–3 yr; substitutability hard; confidence low; paper medium, OSI medium.
- Power conversion (inverters): 38% CHN (World exports (HS6); Power Converters & Parts (HS 8504.40)). Consequence moderate; qualify/rebuild 3–12 mo / 1–3 yr; substitutability moderate; confidence moderate; paper medium, OSI medium.
- Cables and conductors: 27% CHN (World exports (HS6); Grid Cables & Accessories (HS 7413.00 and 8 more)). Consequence moderate; qualify/rebuild 3–12 mo / 6–12 mo; substitutability moderate; confidence moderate; paper large, OSI large.
- Electric drive units: 26% CHN (World exports (HS6); Electric Drive Units & Motors (HS 8501.10 and 9 more)). Consequence moderate; qualify/rebuild 3–12 mo / 1–3 yr; substitutability moderate; confidence low; paper none, OSI medium.
- Conventional PV modules: 80% CHN (IEA manufacturing capacity; module manufacturing capacity); 57% CHN (World exports (HS6); Solar Modules (HS 8501.71 and 3 more)). Consequence moderate; qualify/rebuild 3–12 mo / 1–3 yr; substitutability moderate; confidence moderate; paper large, OSI medium.
- PV cells and wafers: 44% CHN (World exports (HS6); Solar Cells (HS 8541.42)). Consequence moderate; qualify/rebuild 3–12 mo / 1–3 yr; substitutability moderate; confidence low; paper none, OSI medium.
- Passive racking and mounting: 30% CHN (World exports (HS6); Racking, Mounting & Trackers (HS 7308.90, 7610.90)). Consequence low; qualify/rebuild <3 mo / <6 mo; substitutability easy; confidence high; paper large, OSI large.
- BMS firmware and remote updates: consequence high, harm in days, remote command yes, separability partial; paper small, OSI small.
- Storage gateways and fleet cloud: consequence high, harm in days, remote command yes, separability separable; paper small, OSI small.
- Utility-scale inverter firmware: consequence severe, harm in days, remote command yes, separability Unknown; paper small, OSI large.
- Grid control (SCADA, EMS, DERMS): consequence severe, harm in days, remote command yes, separability separable; paper small, OSI large.
- Reactor control and safety I&C: consequence severe, harm in days, remote command limited, separability separable; paper small, OSI large.

## Status

Requires targeted validation (curated ordinal judgements with low-to-moderate confidence; LEU and battery-cell exposure rely on trade proxies; paper-vs-OSI yard disagreements to be resolved by the authors).

## Placement

Small yard section. Use 2A as the main exhibit (it keeps production and trade measures distinct and shows qualification time); 2B as a simpler alternative for slides.

## QC review

Independent reviewer, 2026-12-09. Checked:
- Re-derived every plotted share with a separate one-off R script (not the figure functions): USA rows of strategic_posture_layers_tbl.rds for production/assessment shares and OSI yards; the Sector bundle decoded and shares recomputed as exporter value / sub-component world total (W) over the U.S. coercive set from sp_coercive_pairs(). All 14 components' top coercive supplier and share, the China column, paper placements, consequence, substitutability and qualify/rebuild categories match figures/data/*.csv. Headline counts (6 at 50% or more; 3 of them high or severe) reproduce.
- Definitions spot-checked in code: coercive_top_share (R/strategic_position/supply_structure.R, largest coercive supplier's world share; used by sp_test_physical in posture_engine.R with coercion 0.5/0.4 and coercive_import_share 0.25/0.15 from config/strategic_position.yml); coercive_import_share / coercive_embedded_share for the own-exposure leg (graphite anode passes via embedded 90%; U.S. import shares REE 20%, wind magnets 14%, HALEU/LEU 20%, EV magnets 32%); digital_vendor_share 0.25 for control layers (grid 17%, reactor 3%, batteries 59%). All claims in Finding and Discrepancies confirmed.
- Methodology: consequence plotted as ordinal groups (no score); production (filled) and export (hollow) marks kept separate; HALEU marked as assessment; control layers off the trade axis; unknown separability and times shown as 'unknown'; non-aligned suppliers not counted; excluded components (enclosures, next-gen PV) reported. The excluded pair are low/moderate consequence, so omitting them does not flatter the headline.
- Changed: (1) 2A headline said 'components are concentrated in potentially coercive hands' - now states the measured condition (a coercive supplier with half or more of world supply) and 'physical components'. (2) Labels rounded across band edges: cathode 24.9% was labelled '25%' in the 'Under 25%' column and magnet exports 49.7% as '50%' on the 50% line; labels now use one decimal within one point of 25% or 50%. (3) 2A meta finding claimed transformers and LEU are 'supplied mainly by trusted or non-coercive producers' - not shown by the data plotted; replaced with the measured shares (largest coercive about 25%, all coercive 30% and 33% of world exports). (4) Added the engine's own coercive_top_share and band to both data CSVs and a discrepancy listing where the HS6 reading differs (inverters 38% vs 23%, PV cells 44% vs 26%, etc.): the 25-50% column is sensitive to the measure. (5) Added caveats on the export-control 40% line, on largest-single vs all-coercive share and the breadth of the coercive set (51 economies incl. Vietnam), and on components near the 25% edge. (6) 'all eight named examples' -> nine.
- Visual: white and navy PNGs read at 6.5 in; no clipped or overlapping text, labels >= 7 pt, yard colours from YF_YARD with S/M/L letters as redundant encoding; navy ground contrast adequate.
- Files: png/svg for both grounds, pdf (final run without YF_SKIP_PDF), figures/data CSVs, meta JSON, data/inputs_used/fig02.csv.
