# Yards & Fences charts: QC report

Compiled from the QC sections of notes/figNN.md (builder checks, then an independent reviewer's adversarial pass) by scripts/90_build_gallery.R.

## Figure 1. Three yards, variable fences

### QC

- Instrument check: 15 of 15 abbreviations matched an exact item of the named OSI variant (0 problems). Variant levels used: deploy (fence low, gate wide_open); compete_catch_up (fence moderate, gate open); compete_preserve (fence moderate, gate open); secure_control (fence high, gate selective); secure_input (fence high, gate selective).
- SPEC table text (objective, policy question, test of success) compared verbatim with SPEC section 5 Figure 1.
- No numbers are plotted. Both PNGs per version inspected at 6.5 in on the white and navy grounds for clipping, overlap and the 7 pt minimum.


### Status

Publication-ready (both versions), subject to NEIS choosing A or B and to the editorial decision on whether OSI's 'fence follows the yard' defaults should be shown as the solid fence (version A) at all.


### QC review

Independent reviewer, 2026-12-09. Checked:
- Instruments: own R one-off (not fig01_check_sources()) split each named variant's list in config/posture_policy_design.csv (md5 c5b52388...) and confirmed all 15 OSI texts are exact items, and every variant's fence_level/gate_level matches the check table (secure_* high/selective, compete_* moderate/open, deploy low/wide_open; deploy_accelerate is moderate/open, covered by the Accelerate discrepancy).
- SPEC table: all 9 objective / policy question / test-of-success strings in both CSVs are verbatim in SPEC section 5. The scope labels (Narrowly defined / More expansive / The default for most mature technologies) are from the SPEC prose below the table, not the table: source label corrected.
- The three 'usual fence' phrases in version A are paraphrases of OSI fence_posture text, not verbatim items; the source label previously listed one mixed set of variants for all three rows. Now a per-yard paraphrase attribution.
- Definitions read from code: ppd_read_check() in R/strategic_position/policy_design.R does enforce secure high, compete and deploy_accelerate moderate, deploy low; YARD_AND_FENCE and YARD_CHOICES in dashboard/src/content/vocabulary.ts match the discrepancy text. The 'Would insisting...' question is in Draw the Fence kit.tsx, not vocabulary.ts: attribution corrected.
- The fence-count reference (206 / 2,446 / 6,585) is from the 2026-10-30 run in docs/strategic_position.md, not the pinned c1bbb369 vintage: wording corrected (still not plotted).
- Claims: no numbers plotted; headlines are framework statements (A uses the SPEC's proposed headline). The version B affordability wedge said cost 'rises with intensity' as a rule; softened to 'generally rise', since builds also cost money independent of fence height. Intensity scale is an ordinal three-level scale drawn on a continuum, as the SPEC asks; levels are labelled, no numeric axis. No yard widths derived from counts.
- Visual: in version A the fence mid-rail sat almost on top of the dashed alternative height in the medium yard (and crossed the large yard's build); fences now have a single top rail so the dashed heights read cleanly. Small-caps labels (column headers, band labels, yard names in B) were 6.4-6.6 pt, below the 7 pt rule: raised to 7 pt. Added a closing full stop to the dashed-lines callout. White and navy PNGs re-inspected after the final run.
- Files: png/svg/pdf on both grounds, figures/data and meta JSON, data/inputs_used/fig01.csv present after final run (without YF_SKIP_PDF).

## Figure 2. Concentration is not vulnerability

### QC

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


### Status

Requires targeted validation (curated ordinal judgements with low-to-moderate confidence; LEU and battery-cell exposure rely on trade proxies; paper-vs-OSI yard disagreements to be resolved by the authors).


### QC review

Independent reviewer, 2026-12-09. Checked:
- Re-derived every plotted share with a separate one-off R script (not the figure functions): USA rows of strategic_posture_layers_tbl.rds for production/assessment shares and OSI yards; the Sector bundle decoded and shares recomputed as exporter value / sub-component world total (W) over the U.S. coercive set from sp_coercive_pairs(). All 14 components' top coercive supplier and share, the China column, paper placements, consequence, substitutability and qualify/rebuild categories match figures/data/*.csv. Headline counts (6 at 50% or more; 3 of them high or severe) reproduce.
- Definitions spot-checked in code: coercive_top_share (R/strategic_position/supply_structure.R, largest coercive supplier's world share; used by sp_test_physical in posture_engine.R with coercion 0.5/0.4 and coercive_import_share 0.25/0.15 from config/strategic_position.yml); coercive_import_share / coercive_embedded_share for the own-exposure leg (graphite anode passes via embedded 90%; U.S. import shares REE 20%, wind magnets 14%, HALEU/LEU 20%, EV magnets 32%); digital_vendor_share 0.25 for control layers (grid 17%, reactor 3%, batteries 59%). All claims in Finding and Discrepancies confirmed.
- Methodology: consequence plotted as ordinal groups (no score); production (filled) and export (hollow) marks kept separate; HALEU marked as assessment; control layers off the trade axis; unknown separability and times shown as 'unknown'; non-aligned suppliers not counted; excluded components (enclosures, next-gen PV) reported. The excluded pair are low/moderate consequence, so omitting them does not flatter the headline.
- Changed: (1) 2A headline said 'components are concentrated in potentially coercive hands' - now states the measured condition (a coercive supplier with half or more of world supply) and 'physical components'. (2) Labels rounded across band edges: cathode 24.9% was labelled '25%' in the 'Under 25%' column and magnet exports 49.7% as '50%' on the 50% line; labels now use one decimal within one point of 25% or 50%. (3) 2A meta finding claimed transformers and LEU are 'supplied mainly by trusted or non-coercive producers' - not shown by the data plotted; replaced with the measured shares (largest coercive about 25%, all coercive 30% and 33% of world exports). (4) Added the engine's own coercive_top_share and band to both data CSVs and a discrepancy listing where the HS6 reading differs (inverters 38% vs 23%, PV cells 44% vs 26%, etc.): the 25-50% column is sensitive to the measure. (5) Added caveats on the export-control 40% line, on largest-single vs all-coercive share and the breadth of the coercive set (51 economies incl. Vietnam), and on components near the 25% edge. (6) 'all eight named examples' -> nine.
- Visual: white and navy PNGs read at 6.5 in; no clipped or overlapping text, labels >= 7 pt, yard colours from YF_YARD with S/M/L letters as redundant encoding; navy ground contrast adequate.
- Files: png/svg for both grounds, pdf (final run without YF_SKIP_PDF), figures/data CSVs, meta JSON, data/inputs_used/fig02.csv.

## Figure 3. Cooperation versus new productive capacity

### QC

- Every bar segment and number in 3A is computed from the stress-test row for the node (filter: subsector, china_100,
  hold, reallocation, production_constrained; one row per node, asserted). The script asserts that the segments sum to
  1 (tolerance 1e-6).
- Printed values were checked against an independent read of the CSV (scratch script):
  - magnets: static 0.350, optimized 0.363, gap 0.637;
  - Li-ion: static 0.389, gap 0.603;
  - PV modules: static 0.466, gap 0.528;
  - transformers: static 0.829, existing 0.930, optimized 0.939, gap 0.061;
  - overhead conductors: static 0.798, existing 0.907, optimized 1.000;
  - wind towers: static 0.832, existing 0.933, optimized 1.000;
  - GOES: static 0.651, existing 0.716, gap 0.284;
  - rare-earth oxides: static 0.601, gap 0.382;
  - anode graphite: static 0.368, gap 0.622;
  - uranium: static 0.978, optimized 1.000.

  These match the methodology doc's validation table (magnets 36.3% / 63.7%, oxides 61.8% / 38.2%, anode 37.8% /
  62.2%, wafers 74.5% / 25.5%; trade-only wafers 93.4%).
- 3B differences come from the same filter with `supply_constraint` = trade_only. Labels are rounded points: wafers
  18.9 -> 19, cobalt 12.5 -> 13, lithium minerals 9.2 -> 9, oxides 4.4 -> 4, polysilicon 4.2 -> 4.
- Group counts (24 / 8 / 42 of 74) and the count of exposed nodes with a dividend >= 5 points (4) are printed by the
  script.
- The release-sensitivity caveat numbers are computed in the script, not typed.
- Both grounds were inspected at 6.5 in: no clipped or overlapping text; the column headers sit inside the card margin.


### Status

Requires targeted validation. The model numbers reproduce, but the coordination group is vintage-sensitive (see
Discrepancies) and the rare-earth-oxide verdict depends on the hold semantics. Validate the grid-node results against
the current-trade run before publication, or state the vintage in the caption.


## Figure 4. Strategic industrial value versus US competitive position

### QC

- Stored `strategic_choice` reproduced by the canonical rule (`sp_choice_rule` logic) from stored need_high, prize_high, cp_high, pathway_credible, large_yard_case on all 35 assessed non-Secure US producing nodes (script stops otherwise).
- Config thresholds (prize 0.60, CP 0.75, score bar 0.3658, cap 0.59) reproduce stored prize_high on every assessed node and the capped value on every capped node above the score bar.
- siv_score = weighted mean of the three families on every US producing node to 1e-9, so 4C segments sum exactly to the plotted score.
- Bubble denominator checked against the sum of `trade_benchmark_exports` across all economies in each node: median ratio 0.999, range 0.85-1.16 (the benchmark excludes re-export hubs from its denominator).
- Counts in headlines/subtitles (24 assessed, 7 not assessed, 11 of 12, 17 of 24) are computed in the script from the plotted data. Full table: `data/processed/fig04_usa_nodes.csv`; QC log `data/processed/fig04_qc.txt`.
- Visual check: all six PNGs (white + navy) inspected at 6.5 in; labels hand-placed, no overlaps; 4C choice labels sit on a ground-coloured box right of the prize bar.


### Status

Requires targeted validation (discrepancies 1-2 change the reading of the solar example; confirm with the authors whether the stage level or the layer level is the intended unit before publishing 4B).


### QC review

Independent reviewer, 2026-12-09. The checks used a standalone R one-off that read `strategic_position_tbl.rds` directly, without the figure's builder functions.

**Checked (all passed unless noted)**
- Plotted values. In `figures/data/fig04a_*.csv`, x (`cp_contender_pct`), y (`strategic_industrial_value`), bubble size (benchmark exports / share) and choice all match the source table for all 31 rows (max abs diff < 1e-12). In 4C, the market, commons and option values match the source for all 17 nodes.
- Counts. 24 assessed nodes plus 7 not assessed with a measured position. The 24 split into Secure 2, Preserve 11, Catch Up 2, Partner 3 and Watch 6. Among component and assembly nodes, 11 of 12 assessed are Preserve. All 11 Preserve nodes have cp >= 0.75 and SIV >= 0.60. Solar components is cp 0.91 and SIV 0.59 (capped). 4B uses 17 of 24 nodes. 4C's market range is 0.44-0.94.
- Labels. Every 4B note matches the stored fields:
  - Battery and EV refining: `security_rationale` = coercive_chokepoint.
  - Nuclear refining and battery recycling: prize_high, not cp_high, pathway yes.
  - Battery and EV extraction: need_high and capped.
  - Wind refining: need 0.94, SIV 0.592, uncapped.
  - Grid refining: large_yard_case.
  - Solar components: cp_high and capped.
- Definitions against the R source. `sp_choice_high_cp()` in `decision_engine.R` reads cp_contender_pct >= cp_t with contender status and the capability floor. In `strategic_value.R`, commons and option count Unknown as 0, the market family is io_node_prize plus home-market growth, and the market-only cap applies when neither commons nor option reaches the gate. Commons and option have exactly one distinct value per node across all countries, so the 4C note "same for every country" holds.
- Discrepancies. Spot-checked in `posture_node_attributes.csv` and `yf_paper_reproduction.csv`:
  - The solar:components stage row has pk, ws and adj all Unknown; the pv-cells-wafers row codes them partly/partly/yes.
  - pv-modules is medium for USA with modal yard large.
  - nuc-leu and nuc-haleu are medium and marked "differ".
  - ree-magnets is Secure in EV Components and medium/watch in Wind Components ("differ").
  - grid-transformers has no paper placement.
- Methodology. No quadrants are drawn: thresholds appear as labelled reference lines. Unknown is not drawn as 0 (position-not-measured strip, hollow not-assessed points). Commons and option are labelled curated proxies, not spillovers. Bubble size is labelled a trade proxy. There is a single vintage (one posture run plus config). Deployment and fossil exclusions are explained.
- Selection. The curated set includes every Secure, Catch Up and Partner node, 4 of 6 Watch and 6 of 11 Preserve, so Preserve is under-represented. The 4B caveat and subtitle ("17 of 24") disclose this, and 4A shows all nodes. The selection does not flatter the framework: it keeps the solar-components counter-example and the grid-refining Secure layer.

**Changed**
- 4A headline: "upstream" was inaccurate for battery recycling (a Recovery node). It is now "Eleven of twelve US clean-tech manufacturing nodes are Preserve; Catch Up, Partner and Secure sit in minerals, refining and recycling", with the counts computed in the script. The meta finding no longer says "nearly all": all 11 Preserve nodes are top quarter and above the bar.
- 4C headline overclaimed that next-generation options "decide" which nodes clear the bar. In none of the 17 nodes does the option family change the outcome: battery and nuclear assembly have commons 1.0 anyway, and solar components' option of 0.375 is below the gate. The headline is now "Market growth lifts every node; the curated industrial-commons score decides which can clear the prize bar". The 4C meta finding was also corrected: the old text said battery assembly was the only node with all three families material, but nuclear assembly (0.375) and solar components (0.375) also have non-zero options.
- 4C label: "(value capped: market only)" now appears only where the cap binds (score >= bar). Nuclear extraction (score 0.27) no longer carries it.
- Node labels: "Batteries assembly" and "EVs components" now read "Battery assembly" and "EV components" (grammar).
- All six PNGs were re-rendered and inspected on both grounds. The final run was done without YF_SKIP_PDF, so the PDFs and meta JSON are regenerated.

**Remaining**
- In 4A the green-hydrogen components hollow point sits partly under the battery assembly bubble. This is cosmetic and the data are real.
- 4A's headline runs to three lines at 6.5 in.
- The solar stage-versus-layer question (discrepancies 1-2) is still open for the authors.

## Figure 5. One technology, multiple yards

### QC

- Script stopifnot checks: every plotted engine yard equals its row in strategic_posture_layers_tbl (USA); every plotted paper yard equals the curated `paper_placement`; every engine yard follows the documented choice -> yard map; every technology spans >= 2 engine yards (headline of B).
- Headline counts recomputed in the script from the plotted data: B 9 agree / 19 compared; A 8 differ / 16 placed. Control layers: 3 differ / 5 compared.
- US layer yards cross-checked against diagnostics/strategic_position/yf_paper_reproduction.csv `yard_USA`.
- Both grounds of both versions inspected at publication size for clipping, overlap and the 7 pt minimum; letters (S/M/L) give redundant encoding of yard colour.


### Status

Requires targeted validation (both versions): NEIS should confirm the paper placements (several low confidence) and decide how the report presents the US control-layer disagreement before either version is used. Layout and rendering are publication quality.


### QC review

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

## Figure 6. Tariff exposure among trusted and coercive suppliers

### QC

- `scripts/lib_fig67.R` asserts that the audit's `tri_all/trusted/coercive/china/nonaligned` equal the scripts/28 TRI cells (`collected_2026-08_adcvd`) for every cell (max abs diff < 1e-6, no NA mismatch); the run passes.
- Every % label is `sprintf("%.0f%%", value)` of the plotted column in figures/data/fig06a_*.csv / fig06b_*.csv; the 11 rows were checked by hand against 05_yards_fences_audit.csv (e.g. Wind assembly 21.78 / 42.48, Solar assembly 18.50 / 63.67, Grid refining 41.28 / 41.92).
- Headline counts (7-41%, 10 of 11, 9 of 11, 3) are computed in the script from the plotted table, not typed.
- Visual check of both grounds at 6.5 in: no overlaps; close pairs (grid refining 41/42) labelled on opposite sides.
- PDFs: Edge headless timed out under contention from parallel runs; only fig06a (white) PDF was written. PNG/SVG complete; rerun scripts/06 without YF_SKIP_PDF when idle.


### Status

Requires targeted validation (Section 232 attribution per row and the Dec 4 sensitivity should be confirmed by the trade team before publication; the numbers themselves reproduce the published explainer).


### QC review

Independent reviewer, 2026-12-09. Own one-off R (not the builder's functions) re-read the audit CSV, the canonical posture rds and the scripts/28 TRI cells and recomputed every number.

Checked:
- Audit input: the repo copy of 05_yards_fences_audit.csv and the tri-worktree copy (later commit, extra pb/ph columns, same build_info) agree on every TRI column, verdict4, choice and yard for all 54 cells. Same vintage.
- All 11 plotted rows, trusted/coercive/China/non-aligned values, and the trusted import shares (17-83%) match figures/data/fig06a/b CSVs.
- Headline counts reproduce: trusted 7.2-41.3%; coercive > trusted in 10 of 11; median coercive/trusted ratio 2.45; China highest of the three groups in 9 of 11; trusted > non-aligned in 3 (grid refining, wind assembly, wind components).
- Section 232 shares (audit_s232_tri_sq_share_trusted in 07_why_allies_pay.csv): Wind assembly 0.988, Solar assembly 0.952, Batteries refining 0.950, Grid assembly 0.814. Matches "81-99%". Dec 4 values for the four rows match the *_dec4 columns. Not plotted, so no vintage mixing.
- Definitions spot-checked against source: tri_posture_verdict() in R/strategic_position/trade_restrictiveness.R (missing trusted TRI set to 0 for gate choices; Secure test thresholds) and the TRI measure name collected_2026-08_adcvd in the scripts/28 cells.
- Selection honesty: the rows are the SPEC's ten candidates plus Wind refining. Leaving out other open-gate clean-energy steps does not flatter the claim. EV components (12%), EV assembly (14%), grid components (20%) and solar refining (20%) also tax trusted partners. Trusted TRI under 5% occurs mainly in fossil and mineral extraction and refining. The old note said "Rows: steps whose US choice wants trusted supply open", which read as an exhaustive set.
- Visual: both grounds of 6a and 6b at 6.5 in. No clipping or overlaps. Labels are at least 7 pt. Colours follow YF_GROUP. Shape and column-header redundancy is present. Blue-ground contrast is fine.

Changed:
- 6a headline. It was "US tariffs also fall on the partners needed to diversify supply ... in 11 key steps". "Needed to diversify supply" is not shown by the data, and two rows are Watch (open to all) rather than partnership. It is now "US tariffs also fall on trusted partners: they face 7-41% tariff restrictiveness in each of 11 clean-energy steps where the US posture keeps the gate open to them".
- Note on both charts: states the actual row rule and the range for the open-gate clean-energy steps not shown (computed in the script, with an assertion).
- PDFs: the scripts' Edge step times out at 60 s under machine contention (168 Edge processes). Missing PDFs were printed from the final SVGs with the same Edge recipe and a longer timeout, using a one-off outside the repo. The meta JSON `files` lists only the PDFs that existed at render time.

Not changed (left for the author): whether to cite August observed or Dec 4 statutory. Also the coercive > China anomaly (Solar assembly 64% vs 44%), whose drivers have not been identified.

## Figure 7. Strategic priorities versus actual tariff policy (tariff alignment audit)

### QC

- TRI columns asserted equal to the scripts/28 cells for all supplier groups (max abs diff ~5e-14, no NA mismatch).
- Dollar-weighted function reproduces the published explainer table with the audit verdicts (max abs diff < $1, asserted).
- Counts in headlines/captions computed from `f67_verdict_counts()`; with the audit posture they reproduce 05b_verdict_summary.csv (12 / 17 / 16 / 1).
- Panel values are `sprintf("%.0f")` of plotted columns in figures/data/fig07*.csv; spot-checked Solar deployment 39% (all suppliers, Watch), Gas assembly 33% (trusted, Preserve), Batteries refining 43% (coercive, Secure).
- Visual check of all four charts on both grounds at publication size (6.5 in; 7b at 9 in). 7a is 10.6 in tall: a full-page exhibit.
- PDFs: the Edge headless step timed out under contention from parallel figure runs; only fig07a (both grounds) and fig06a (white) PDFs were written on the last full run. PNG and SVG are complete; rerun `scripts/07_tariff_alignment.R` (and 06) without YF_SKIP_PDF when the machine is idle.


### Status

- 7a, 7c: Requires targeted validation (provisional normative verdict; needs sign-off on the fence-follows-yard assumption and thresholds).
- 7b: Requires targeted validation (appendix).
- 7d: Requires targeted validation; recommended over 7a/7c as the main-text claim if the paper wants to avoid the normative verdict.


### QC review

Independent reviewer, 2026-12-09. Own one-off R re-implemented the verdict rule from the docs text, not by sourcing tri_posture_verdict(). It was applied to the audit TRI joined to the USA rows of the canonical 2026-12-05 strategic_position_tbl.rds (66 rows, no duplicate keys).

Checked:
- Counts: Aligned 12, Taxes trusted 17, Above 15, Below/missing 2, of 46. These match figures/data/fig07a with zero cell-level verdict mismatches. 17 of the 22 gate-choice cells and 15 of the 22 Watch cells are misaligned. 14 of the 15 "above" cells also charge trusted partners at least 5%; the exception is Grid extraction (trusted 0, coercive 25, all 12.4). Below: EV refining (coercive 2.9) and Batteries refining (trusted 21.3, coercive 42.9).
- Posture diff: 7 assessed cells changed (Batteries refining, Grid components, and Catch Up -> Preserve for Grid assembly, Nuclear components, Nuclear assembly, Gas assembly and Oil assembly). Recovery recoding and Geothermal deployment are outside the assessed set. All are as documented. The published audit reproduces 12/17/16/1 (05b_verdict_summary.csv).
- Coercive > trusted in 38 of 43 cells where both are measured. 7d: large yard n = 15 producing steps, median trusted 1.1%, median coercive 27.0%, 7 of 15 at 5% or more. 11 of the 15 are extraction or refining, and 8 of those 11 are at 0-1.1%. Large-yard components and assembly (n = 4) have a median of 10.5%. Medium yard n = 20, median 12.0% trusted and 35.4% coercive. All Watch cells are large yard (now asserted in the script).
- Audit copies: the repo and tri-worktree copies agree on every TRI and verdict field.
- Definitions spot-checked in the source: tri_posture_verdict() (Watch tests tri_all; gate choices treat missing trusted TRI as 0) and the tfe_verdict4() mapping as described.
- Methodology: "none" (no imports from a group) stays missing, not 0. Choice and yard are ordinal and drawn as categories. There is one tariff vintage. Deployment repeats the Assembly basket; it is counted in cell counts as the audit does, which the notes disclose, and kept out of trade-weighted totals and 7d medians.

Changed:
- 7a headline. It was "US tariffs line up with the strategic posture in only 12 of 46 ...; most misalignment taxes trusted partners or fences large-yard goods", a normative claim with no qualifier. It is now "On a provisional test, US tariffs match the posture's tariff fence in only 12 of 46 assessed steps; 17 tax trusted partners and 15 exceed the low fence of the large yard".
- 7d headline. It was "large-yard steps are more open to trusted partners (median 1% vs 12%), but 7 of 15 still exceed 5%; coercive ... 27% / 35%" (four lines). That read a stage-composition effect as a yard effect. It is now "trusted partners pay a median TRI of 12% in the medium yard and 1% in the large yard, but large-yard components and assembly pay 11%".
- 7b panels B/C: cells with no traded goods were labelled "n/a", which contradicts the footnote ("n/a = no posture, – = no traded goods"). They now read "–" (R/fig07_tariff_alignment.R, f07_panel_tri).
- PDFs: same as Figure 6. The scripts' 60 s Edge timeout failed under contention, so the missing PDFs were printed from the final SVGs with the same recipe and a longer timeout.

Not changed / open: 7a is a full-page exhibit (10.6 in). The audit's verdict_reason text for "Partial fence" is wrong for Batteries refining; the footnote corrects it and the shared function is untouched. Trade-weighted shares are attribution-sensitive, so cell counts are recommended.

## Figure 8. The affordability cost of protection (exploratory)

### QC

- Every plotted value is exact arithmetic (share x premium), checked in script: line ends at +100% equal the share; heatmap cells equal premium x share (data in figures/data/fig08a_capex_sensitivity.csv, fig08b_capex_sensitivity_heatmap.csv).
- Reference share recomputed: 0.1018 x 1000 / 965.4 = 0.1055 (fixed-axis); 0.1018 x 1000 / 1056.8 = 0.0964 (tracking). Headline "about 1%" asserted in script (round(100 x 0.1 x share) == 1 for both).
- Module price 2024 cross-checked against the sheet's own index column (40.4 vs 2019 = 100; recomputed 40.4).
- BNEF release header read programmatically ("Key cost metrics (2025 real)"); capex identical across scenarios for 2024 (asserted).
- IEA labels: US 114.3 -> +14%, EU 140.8 -> +41% (data/processed/fig08_measured_inputs.csv).
- PNGs inspected at 6.5 in on white and navy grounds: no clipping or overlap; end labels moved clear of the dashed line ends; heatmap text contrast checked by pixel (dark navy text on light cells on the navy ground).
- Full log: data/processed/fig08_qc.txt.


### Status

Exploratory or follow-up research. Arithmetic is exact and the measured anchor is sourced, but the quantities that decide the answer (US delivered module premium, US module share, deployment response) are missing.


### QC review

Independent reviewer, 2026-12-09.

Checked:
- Re-derived every input from the raw files with a separate R one-off (not the builder's functions). BNEF LCOE extract: US Capex 2024 PV fixed-axis $965.36/kW and PV tracking $1,056.76/kW, identical across Low/Mid/High; header "Key cost metrics (2025 real)"; unit "$ per kilowatt". ETSC 2025 Figure 17: module $/W 2019-2024 = 0.2518, 0.2030, 0.2414, 0.2598, 0.1803, 0.1018; the sheet note says "average spot price for crystalline silicon modules"; the index column matches (2024 = 40.4). Reference shares 0.1055 and 0.0964 match. IEA Solar PV 2023: US 114.33, EU 140.76 (labels +14%, +41% correct).
- figures/data: every row satisfies capex_change = share x premium (max error 3e-16). Heatmap labels (+1.1/2.6/5.3/11% on the reference row; 2/5/10/20, 3/7.5/15/30, 4/10/20/40 elsewhere) all match. In the notes, 14% x reference = 1.38-1.51%; 40% x 14.3% = 5.7%.
- Definitions: the rule (capex change = share x premium) is a stated assumption, not an OSI metric. The IEA input matches the OSI "IEA relative equipment cost" file (Relative_Costs_IEA.csv), and it is correctly called a production cost, not a price. No OSI metric is redefined.
- SPEC rules: assumptions and measured values are separated on the chart (dashed vs solid orange, "Assumed" axis titles, source line). There is no tariff pass-through and no deployment-loss estimate. The three scenarios are honestly reported as not built. Vintages are mixed (2024 nominal price, 2025 real capex, 2023 IEA), but this is disclosed.
- Selection: the shares 20/30/40% are a neutral bracket above the reference, not chosen to flatter the paper. The exhibit in fact tempers the paper's "deployment cost" framing, and this is recorded in Discrepancies.
- Visual: all four PNGs read at 6.5 in. Direct labels; no clipping or overlaps; text is at least 7 pt. Heatmap text contrast was checked by crop on the navy ground (dark text on the light +30/+40% cells). Colours follow the YF_SEQ ramp plus the accent orange. Lines are told apart by luminance and direct labels, not hue alone.

Fixed:
- **Data export bug.** The 8a CSV silently dropped the +15/30/60/85% premium rows (a floating-point `%in%` against `seq(0, 1, 0.05)`): 85 rows instead of 105. Replaced it with an integer test and added a stopifnot (21 rows per series).
- **Headlines.** Both headlines were rewritten to say "priced at the world spot price". Neither is now stated as a fact about US capex, because the reference share is a world spot price divided by a US capex.
  - 8a: "Priced at the world spot price, modules are about a tenth of US solar capex, so each 10% module premium would add about 1%".
  - 8b: "At the world module spot price, doubling the module price would add about a tenth to US solar capex; at higher module shares, two to four times that".
- **New caveats** (script meta and notes):
  - DC/AC basis: the module is priced per W DC, and the BNEF capex basis is unstated. If capex is per kW AC, the share is about 12-14% and the effect about 1.2-1.4% per 10% premium.
  - The reference is a hybrid lower bound on the open-market share.
- **Notes:**
  - "+1.5%" is corrected to "+1.4-1.5%".
  - The unsupported claim that "most US capex is balance of system, labour, interconnection and soft costs" is softened. The extract has no breakdown.
- **PDFs.** Only fig08a (white) existed. The Edge headless step failed for the other three, with about 160 msedge processes from parallel agents. Re-ran the full script without YF_SKIP_PDF, then produced the missing PDFs by calling yf_svg_to_pdf on the final SVGs. All four PDFs now exist. Meta JSON lists PDF paths only where the render-time step succeeded; the next run_all will record them all.

Remaining:
- DC/AC basis of BNEF capex: unresolved.
- No US delivered module price.
- The 8b headline wraps to three lines (acceptable).

## Figure 9. Industrial capabilities evolve over time (exploratory)

### QC

- World totals: sum of Atlas country rows vs Atlas product-year file, max abs relative difference 0
  (`data/processed/fig09_world_totals_check.csv`).
- Computed shares vs the Atlas `global_market_share` column: max abs difference 0.00005 pp.
- Every focus economy has an Atlas row for every product-year (0 missing).
- Headline/caption numbers (JPN peaks 38.5% 2003 / 62.3% 1997; CHN 2024 47.0% / 55.2%; US 1995 vs 2024 shares) are
  computed in the script from the plotted table and printed at run time; 9B labels are drawn directly from
  `figures/data/fig09b_top_exporters.csv`. The script `stopifnot()`s the first three checks.
- Both grounds inspected at 6.5 in: no clipped or overlapping labels; body text >= 7 pt.


### Status

Exploratory or follow-up research (both charts).


### QC review

Independent reviewer, 2026-12-09.

Checked:
- Re-derived every share from the raw Atlas HS92 file (`raw/hs92_country_product_year_6.csv`) with a separate
  data.table one-off, not the builder's functions. All 600 rows of `figures/data/fig09a_export_share_history.csv`
  match (max abs difference 5e-14 pp; no focus-economy rows missing). All 16 top-3 cells in 9B match the independent
  ranking and shares. Notes and meta numbers confirmed: JPN peaks 38.5% (2003) and 62.3% (1997); CHN 2024 47.0% and
  55.2%; US solar 12.6% in 1995, 22.2% peak in 1998, 3.1% in 2024; US 1995/2024 2.3%/0.6% (transformers),
  10.1%/6.2% (converters), 5.6%/4.6% (batteries); Korea transformers 3.3% in 1995, 16.8% peak in 2010, 9.9% in 2024;
  1995/2024 world totals.
- Supplier groups: checked against `coalition_tbl.rds` (tier/bloc): TWN none/Nonaligned is shown as non-aligned;
  VNM partner/China-leaning is shown as trusted; TUR and MYS are partners. The rule in `fig09_group()` matches the table.
- Methodology: export shares only, labelled as such; production vs trade and capability caveats are present; no
  ordinal or quadrant devices; one vintage (Atlas V18); groups are today's classification applied to past years (disclosed).
- Visual: inspected white and blue PNGs for both charts at 6.5 in. No clipping or overlaps; text >= 7 pt.

Changed:
- 9B headline overclaimed. "Japan led all four products in 1995" rests on leads of 0.09 pp (static converters) and
  0.44 pp (transformers), which are within reconciliation noise and were hidden because both labels read "12%".
  New headline: "Japan topped all four products in 1995, two of them narrowly; China tops all four in 2024". Cells
  where whole-percent rounding would tie now show one decimal (1995 converters, 2015 batteries, 2015 converters,
  2024 transformers). This changes `R/fig09_capabilities_history.R::fig09_plot_leaders` (labels only).
- 9B meta finding was wrong. It said Japan led batteries in 2005 (China did, at 38% vs 30%) and named Thailand and
  Poland as new top-three exporters (neither is in any top-three snapshot cell). Rewritten from the plotted table.
- 9B note now says that the snapshot years hide intermediate leaders (US static converters 1996-2001; Korea
  transformers 2007-12 and 2014). Without this, the four snapshots overstate a simple Japan-to-China story. The
  Findings and Discrepancies sections above now say the same.
- Corrected the Hong Kong re-export maximum in Caveats (batteries peak at 4.4%, not within 0-3.7%).
- Final render run without YF_SKIP_PDF.

Not changed (residual):
- In 9B the US (blue) and trusted (teal) squares are close in hue. Country names carry the identity, so colour is
  redundant, but a colourblind reader cannot tell the groups apart from the square alone.
- Blue-ground PDFs depend on the shared Edge step; several other figures also lack them.
- Choosing 8504.23 and 8504.40 as the "grid" products is reasonable, but neither is clean-energy-specific. Wind is
  absent and cannot be added from HS92.

## Figure 10. Complementary allied industrial capabilities (exploratory)

### QC

- Group rows sum to 100% for every node (script `stopifnot`, tolerance 1e-6); every economy cell equals the source listing value (`all.equal` against `fig10_node_shares()` output).
- CIM operating cell capacity shares recomputed from the workbook equal the AIB run's production listing for Li-ion cells (max abs difference < 1e-6).
- Trusted list from the AIB run (64) is identical to coalition core + partner + `treat_as_allied` from the config.
- Node six-stage labels checked against `aib_node_classification.csv`.
- FDI total ($69.1bn) checked against a direct sum of capital x attribution weight over the four statuses (difference < 1e-9).
- Headline and finding numbers are computed in the script from the plotted tables (84% = China cell row; 2.4 = all-status China / (US + trusted); 68% = (Japan + Korea) / total foreign-attributed capital).
- Both PNGs per chart inspected at 6.5 in on the white and navy grounds; stage header wrap ("Compo-nents") added so the one-column Components and Assembly headers do not collide; cobalt column relabelled "Cobalt interm." to stop label crowding.


### Status

Exploratory or follow-up research. Chart A is close to publication quality but rests on mixed measures and on the trusted-network classification of DR Congo and Indonesia, which NEIS should confirm before publication; Chart B's capacity panel depends on CIM's country coverage.


## Input vintage register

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

