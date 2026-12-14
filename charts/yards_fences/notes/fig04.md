# Figure 4: Strategic industrial value vs US competitive position

## Charts

| id | version | headline | status |
|---|---|---|---|
| `fig04a_value_vs_position` | A (comprehensive: 24 assessed clean-energy producing-stage nodes + 7 not assessed, hollow) | Eleven of twelve US clean-tech manufacturing nodes are Preserve; Catch Up, Partner and Secure sit in minerals, refining and recycling | Requires targeted validation |
| `fig04b_value_vs_position_curated` | B (curated, 17 observations) | Value and position do not settle the choice alone: need, a credible base and security also decide | Requires targeted validation |
| `fig04c_siv_decomposition` | Companion (SIV decomposition, same 17 nodes) | Market growth lifts every node; the curated industrial-commons score decides which can clear the prize bar | Requires targeted validation |

Captions (also in `figures/meta/*.json`):
- 4A: every assessed US clean-energy producing-stage node by Competitive Position among contenders (x) and Strategic Industrial Value (y); colour + shape = stored strategic choice; bubble area = world exports of the node's HS6 basket; orange ring = the stage is not Secure but holds a Secure component layer.
- 4B: seventeen nodes chosen to show every choice and the condition behind it (two-line labels name the deciding condition).
- 4C: equal-weight contributions of market, industrial commons and future option to the SIV score; right label = choice (and "value capped: market only" where the cap binds, i.e. the score is at or above the bar).

Source note: NEIS Center analysis of the Opportunity & Security Indices strategic position run (Dec 2026): Competitive Position, Strategic Industrial Value (IEA WEO 2025, Clean Investment Monitor, curated node attributes) and UN Comtrade 2022-24 benchmark exports.

## Finding

- **Key finding.** For the United States, 11 of 12 assessed clean-energy component and assembly nodes are **Preserve**: the US sits in the top quarter of contenders and above the prize bar in all of them except solar components. The Catch Up, Partner and Secure choices sit in **minerals, refining and recycling**: Secure (battery refining, EV refining - security overrides), Catch Up (nuclear refining/enrichment, battery recycling - high value, weaker position, credible base), Partner (battery and EV minerals, wind/rare-earth refining - high need, value capped or below the bar), Watch (grid, solar and nuclear extraction, grid and solar refining - large-yard / commodity cases; solar components - value capped).
- **Why it matters.** The chart supports the paper's medium-yard logic that value and capability are separate questions: a top-quarter position does not make solar components a priority (value capped as market-only), and a large market does not decide anything on its own (grid extraction and nuclear extraction are among the largest bubbles and are Watch). It also shows partnership, not replication, is the output for high-need minerals and rare-earth refining.
- **Reinforces / qualifies / challenges.** *Qualifies.* The two plotted axes do not reproduce the choices: need, a credible-pathway test, the large-yard case, a market-only cap and the security override all move nodes (e.g. battery extraction and EV extraction have values just under the bar and are Partner because need is high; Wind refining at 0.59 is Partner for the same reason; battery refining is Secure at the 31st percentile regardless of value). There is no clean quadrant story, and the chart says so. The data also show that, at the stage level, the US "medium yard" is mostly a Preserve story, with little Catch Up (2 nodes) - a narrower competitiveness agenda than a reader might infer from the paper's emphasis on building capabilities.
- **Strongest example.** Solar: assembly (modules) is Preserve at the 95th percentile and SIV 0.65, while solar components (cells, wafers) - also top quarter - is Watch because its value is capped. This is the inverse of what many readers would expect and is driven by an Unknown-coded attribute row (see Discrepancies).

## Method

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

## Caveats

- Choices depend on more than the plotted axes (need 0.67, pathway, large-yard case, cap, contender status, capability floor, Secure override).
- Competitive Position is a cross-country percentile among contenders built from broad HS6-based and capacity evidence; it does not isolate the strategically sensitive product inside a node (e.g. modules within Solar Assembly, LEU vs HALEU within Nuclear Refining).
- Industrial commons and future option are curated ordinal attributes (yes 1 / partly 0.5 / no 0; Unknown counted 0) averaged as numbers: proxies for learning potential, **not measured knowledge spillovers**. Equal weights are a calibration choice. They describe the node and are identical for every country, so the y-axis varies across countries only through the market family.
- Unknown counted 0 means thinly documented nodes score low for lack of evidence, not for an assessed low value (solar components).
- Several choices are borderline (`decision_borderline`: grid components/assembly, nuclear refining/components, wind refining on SIV; battery/EV/nuclear extraction and solar assembly on the large-yard case).
- Bubble area is world exports of an overlapping basket; production concentration is not shown here.

## Discrepancies

Recorded, not resolved.
1. **Conventional solar modules vs aggregate Solar Assembly.** Paper: conventional c-Si modules large yard. OSI US stage row Solar Assembly = Preserve (95th percentile, SIV 0.65, borderline on the large-yard case); the pv-modules layer is medium for the US (`yf_paper_reproduction.csv`; modal across countries is large). The aggregate stage overstates the competitiveness case for modules.
2. **Solar Components capped on Unknown.** The stage attribute row leaves process knowledge, workforce/suppliers, adjacent innovation Unknown (counted 0, `siv_commons_n` = 0), so the value is capped and the node is Watch despite a top-quarter position; the pv-cells-wafers layer row codes them partly/partly/yes (layer USA yard medium, SIV 0.79). The stage choice is an evidence-coding artefact more than an assessment.
3. **LEU vs HALEU.** Paper: enrichment small yard. OSI US Nuclear Refining = Catch Up (medium; layers nuc-leu and nuc-haleu medium for the US, "differ" vs paper).
4. **NdFeB magnets.** Secure layer inside EV Components (agrees with paper small), but the same magnets are medium inside Wind Components for the US (paper small: "differ"); no ring on wind components.
5. **Grid refining / electrical steel.** Stage is Watch via the large-yard case, but holds a Secure GOES layer - the stage chart understates the security issue the paper raises for grid hardware.
6. Large power transformers (Grid Assembly layer) have no paper placement in the reproduction table; the stage is Preserve.

## QC

- Stored `strategic_choice` reproduced by the canonical rule (`sp_choice_rule` logic) from stored need_high, prize_high, cp_high, pathway_credible, large_yard_case on all 35 assessed non-Secure US producing nodes (script stops otherwise).
- Config thresholds (prize 0.60, CP 0.75, score bar 0.3658, cap 0.59) reproduce stored prize_high on every assessed node and the capped value on every capped node above the score bar.
- siv_score = weighted mean of the three families on every US producing node to 1e-9, so 4C segments sum exactly to the plotted score.
- Bubble denominator checked against the sum of `trade_benchmark_exports` across all economies in each node: median ratio 0.999, range 0.85-1.16 (the benchmark excludes re-export hubs from its denominator).
- Counts in headlines/subtitles (24 assessed, 7 not assessed, 11 of 12, 17 of 24) are computed in the script from the plotted data. Full table: `data/processed/fig04_usa_nodes.csv`; QC log `data/processed/fig04_qc.txt`.
- Visual check: all six PNGs (white + navy) inspected at 6.5 in; labels hand-placed, no overlaps; 4C choice labels sit on a ground-coloured box right of the prize bar.

## Status

Requires targeted validation (discrepancies 1-2 change the reading of the solar example; confirm with the authors whether the stage level or the layer level is the intended unit before publishing 4B).

## Placement

Medium yard. 4B in the main text, 4C as its companion; 4A in the appendix / online companion.

## QC review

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
