# Yards & Fences: proposed headlines, captions and source notes

Compiled by scripts/90_build_gallery.R from each chart's metadata. The on-chart title is the proposed headline unless noted.

## Figure 1. Three yards, variable fences

### `fig01a_three_yards_metaphor` (A)

**Headline:** Three strategic objectives require different approaches to industrial policy

**Subtitle:** Small, medium and large yards answer different policy questions. The yard sets the objective; fence height, the intensity of intervention, is adjustable in every yard.

**Caption:** The three yards of clean energy industrial strategy. Each yard answers a different policy question with its own test of success. Fence height (the intensity of intervention) is drawn adjustable: it is set at the minimum effective level for the objective, gates admit trusted sourcing, technology transfer and investment, and affordability constrains all three.

**Notes on chart:** Note: Conceptual framework. Yard widths are illustrative (narrowly defined, more expansive, the default for most mature technologies), not counts of technologies. Solid fences show OSI's usual height for each yard; dashed lines show the same fence set higher or lower.

**Source note:** Source: NEIS Center, Yards & Fences framework. Instrument examples from the Opportunity & Security Indices policy design (config/posture_policy_design.csv).

**Status:** Publication-ready. **Vintage:** Conceptual; vocabulary from the Explorer and Draw the Fence (main f300635d); instruments from config/posture_policy_design.csv (main f300635d)

### `fig01b_objectives_and_intensity` (B)

**Headline:** The yard sets the objective; the fence height sets how hard policy intervenes

**Subtitle:** Three strategic objectives, each with its own policy question and test of success, and a separate continuum of intervention intensity that applies to all of them.

**Caption:** Yard placement identifies the strategic objective (security, competitiveness or deployment); fence height is a separate choice along a continuum of intervention intensity, set at the minimum effective level. Protection and promotion work together, selective gates admit trusted sourcing, technology transfer and investment, affordability constrains every yard, and both placement and height are reassessed over time.

**Notes on chart:** Note: Conceptual framework. Intensity levels follow OSI's fence levels (low, moderate, high); the instruments under each level are examples abbreviated from OSI's policy design, not a complete toolkit.

**Source note:** Source: NEIS Center, Yards & Fences framework. Instrument examples from the Opportunity & Security Indices policy design (config/posture_policy_design.csv).

**Status:** Publication-ready. **Vintage:** Conceptual; vocabulary from the Explorer and Draw the Fence (main f300635d); instruments from config/posture_policy_design.csv (main f300635d)

## Figure 2. Concentration is not vulnerability

### `fig02a_concentration_vs_consequence` (A (scatter / dot plot))

**Headline:** Six of 14 physical components have a potentially coercive supplier with half or more of world supply; only three also carry high or severe consequences

**Subtitle:** Largest potentially coercive supplier's share of world supply, by component, grouped by the curated consequence of losing it (ordinal). Filled: production or refining; hollow: world exports, 2024. Colour: the paper's provisional yard.

**Caption:** Exposure to potentially coercive suppliers against the ordinal consequence of disruption for 14 physical components, with production and export measures shown separately, and five digitally active control layers listed apart.

**Notes on chart:** Note: Qualify / rebuild = time to qualify alternative supply / to rebuild capacity (curated; 'unknown' where not established). Squares: S, M, L = small, medium, large yard in the paper and in the OSI engine for the United States; dash = not placed. Magnets' filled mark is rare-earth refining, the input the OSI engine judges them on; OSI glyph = wind magnets (EV-motor magnets: small). HALEU's 90% is an assessment, not data. Potentially coercive suppliers follow the OSI rule for the United States: the largest here are China, Russia, Myanmar and Indonesia. Not shown for lack of a component-level measure: battery enclosures and next-generation PV.

**Source note:** Source: NEIS Center, Three Yards for Three Different Problems (discussion draft, Oct 2026), as curated in OSI yards_fences_assessments.csv; IEA Critical Minerals Dataset 2026 and Energy Technology Perspectives (production); UN Comtrade via the OSI Sector bundle, 2024 (exports); OSI strategic-position engine, canonical run of Dec 5 2026 (OSI yard for the United States).

**Status:** Requires targeted validation. **Vintage:** Consequence, times and paper placements: yards_fences_assessments.csv (main f300635d). Production shares and OSI yards: canonical posture run c1bbb369 (Dec 5 2026; IEA Critical Minerals 2026, IEA ETP capacity). Export shares: published Sector bundle, HS6 sub-components, 2024.

### `fig02b_concentration_matrix` (B (categorical matrix))

**Headline:** Only three of 14 physical components sit where high or severe consequence meets a dominant coercive supplier

**Subtitle:** Components by the curated consequence of disruption (ordinal rows) and the largest potentially coercive supplier's share of world supply (columns: production or refining where OSI measures it, else world exports, 2024).

**Caption:** Categorical version of Figure 2: ordinal consequence by banded exposure to potentially coercive suppliers, with control layers in their own column.

**Notes on chart:** Note: Squares show the yard in the paper (left) and in the OSI engine for the United States (right); S, M, L = small, medium, large; dash = not placed. The shaded cell is the small-yard candidate zone. Control layers are judged on remote-command access, not trade. OSI glyph for magnets = wind layer (EV-motor magnets: small). HALEU's 90% is a curated assessment, not data. Battery enclosures and next-generation PV are omitted: no component-level measure. Potentially coercive suppliers follow the OSI rule for the United States (China, Russia, Myanmar and Indonesia lead here).

**Source note:** Source: NEIS Center, Three Yards for Three Different Problems (discussion draft, Oct 2026), as curated in OSI yards_fences_assessments.csv; IEA Critical Minerals Dataset 2026 and Energy Technology Perspectives (production); UN Comtrade via the OSI Sector bundle, 2024 (exports); OSI strategic-position engine, canonical run of Dec 5 2026 (OSI yard for the United States).

**Status:** Requires targeted validation. **Vintage:** Consequence, times and paper placements: yards_fences_assessments.csv (main f300635d). Production shares and OSI yards: canonical posture run c1bbb369 (Dec 5 2026; IEA Critical Minerals 2026, IEA ETP capacity). Export shares: published Sector bundle, HS6 sub-components, 2024.

## Figure 3. Cooperation versus new productive capacity

### `fig03a_coordination_vs_capacity` (A)

**Headline:** Coordinating trade closes some supply gaps; magnets, batteries and solar need new capacity

**Subtitle:** Share of the trusted network's 2024 imports still supplied if China's exports stop, and how the rest is or is not replaced

**Caption:** Coverage of the 64-economy trusted network's traded demand after a full stop of Chinese exports (AIB headline scenario: hold, reallocation, production-constrained). Grey: supply from other countries that continues unchanged; blues: supply recovered by redirecting other suppliers' observed exports (existing relationships up to 2x, then new relationships); orange: residual gap. Groups use the AIB classification thresholds (exposure < 15%; residual gap >= 10%).

**Notes on chart:** Note: Scenario: all exports from China (with Hong Kong and Macao re-exports) to the 64-economy trusted network stop; China keeps buying. Bars are shares of the network's observed 2024 imports of each product (domestic production used at home is outside the model). Suppliers anywhere except China may redirect observed exports to the network; existing relationships may at most double; where production data exist (marked *), only listed producers may expand. Recovered supply is drawn from buyers outside the network, not new production. A single-year snapshot with no time path: gaps are model results, not shortage forecasts.

**Source note:** Source: NEIS Center Allied Industrial Base model (OSI), UN Comtrade 2024 bilateral trade, IEA and GCIM production and capacity shares.

**Status:** Requires targeted validation. **Vintage:** AIB stress test of the canonical posture run (supply-depth rebuild, main c1bbb369, 2026-12-05): 2024 Comtrade trade, 64-economy trusted network

### `fig03b_trade_vs_production_constrained` (B)

**Headline:** Trade data alone overstate what partners can supply in wafers, cobalt and lithium ores

**Subtitle:** Share of the trusted network's 2024 imports supplied after China's exports stop and trade is reallocated, by whether production data limit who can expand

**Caption:** Coverage of the trusted network's traded demand after a full stop of Chinese exports: before adaptation (grey), after reallocation using trade data only (hollow) and after reallocation where production data decide who can supply (filled).

**Notes on chart:** Note: Same scenario as Figure 3A, for the 18 nodes with credible production or capacity data (IEA, GCIM; at least 80% of world output). 'Trade data only' lets any exporter redirect its observed exports; 'production data applied' freezes exporters that the production data do not list as producers at their current shipments (e.g. semiconductor wafers from Japan, Taiwan and Korea filed under the same HS code as solar wafers). Labels give the difference in points where it is 3 or more.

**Source note:** Source: NEIS Center Allied Industrial Base model (OSI), UN Comtrade 2024 bilateral trade, IEA and GCIM production and capacity shares.

**Status:** Requires targeted validation. **Vintage:** AIB stress test of the canonical posture run (supply-depth rebuild, main c1bbb369, 2026-12-05): 2024 Comtrade trade, 64-economy trusted network

## Figure 4. Strategic industrial value versus US competitive position

### `fig04a_value_vs_position` (A (comprehensive))

**Headline:** Eleven of twelve US clean-tech manufacturing nodes are Preserve; Catch Up, Partner and Secure sit in minerals, refining and recycling

**Subtitle:** US Strategic Industrial Value (the prize) against Competitive Position among each node's contenders; 24 assessed clean-energy producing-stage nodes, 7 not assessed (hollow)

**Caption:** Every assessed US clean-energy producing-stage node by Competitive Position among contenders and Strategic Industrial Value; colour and shape give the stored strategic choice.

**Notes on chart:** Note: Each bubble is a US technology x supply-chain-stage node (clean-energy technologies; Deployment & Use and coal, oil and gas excluded, see methodology). Dashed lines are two of the rule's thresholds, not quadrant boundaries: the choice also reads supply-chain need (0.67), a credible-pathway test, the large-yard case, a market-only cap on the value (0.59), contender status and a capability floor. Secure is a security override decided before value and position. Bubble area: world exports of the node's HS6 basket, 2022-24 average (a trade proxy for market size; baskets are broad and overlap across technologies). Orange ring: the stage itself is not Secure but contains a Secure component layer (small yard inside a larger one). Hollow grey: not assessed (supply-chain need not measured: geothermal, green hydrogen, wind extraction). Recovery & recycling nodes other than batteries have no position measure and no need score and are not shown.

**Source note:** Source: NEIS Center analysis of the Opportunity & Security Indices strategic position run (Dec 2026): Competitive Position, Strategic Industrial Value (IEA WEO 2025, Clean Investment Monitor, curated node attributes) and UN Comtrade 2022-24 benchmark exports.

**Status:** Requires targeted validation. **Vintage:** OSI canonical posture run (supply-depth rebuild, main c1bbb369, 2026-12-05): 2024 trade, 2022-24 trade benchmark, IEA WEO 2025 STEPS demand growth, curated node attributes (data/reference/posture_node_attributes.csv)

### `fig04b_value_vs_position_curated` (B (curated, 17 observations))

**Headline:** Value and position do not settle the choice alone: need, a credible base and security also decide

**Subtitle:** Selected US clean-energy nodes: Strategic Industrial Value (the prize) against Competitive Position among each node's contenders (17 of 24 assessed nodes)

**Caption:** Seventeen US nodes chosen to show each choice and the conditions behind it: Preserve where value and position are both high; Catch Up, Partner and Secure upstream; Watch where the value is capped or the node is a commodity.

**Notes on chart:** Note: Selected US technology x supply-chain-stage nodes; the full set is in the comprehensive version. Dashed lines are two of the rule's thresholds, not quadrant boundaries: the choice also reads supply-chain need (0.67), a credible-pathway test, the large-yard case, a market-only cap on the value (0.59), contender status and a capability floor. Secure is a security override decided before value and position. Bubble area: world exports of the node's HS6 basket, 2022-24 average (a trade proxy for market size; baskets are broad and overlap across technologies). Orange ring: the stage itself is not Secure but contains a Secure component layer (small yard inside a larger one).

**Source note:** Source: NEIS Center analysis of the Opportunity & Security Indices strategic position run (Dec 2026): Competitive Position, Strategic Industrial Value (IEA WEO 2025, Clean Investment Monitor, curated node attributes) and UN Comtrade 2022-24 benchmark exports.

**Status:** Requires targeted validation. **Vintage:** OSI canonical posture run (supply-depth rebuild, main c1bbb369, 2026-12-05): 2024 trade, 2022-24 trade benchmark, IEA WEO 2025 STEPS demand growth, curated node attributes (data/reference/posture_node_attributes.csv)

### `fig04c_siv_decomposition` (Companion (decomposition))

**Headline:** Market growth lifts every node; the curated industrial-commons score decides which can clear the prize bar

**Subtitle:** Strategic Industrial Value score of the selected US nodes, split into its three equal-weight families; label = strategic choice

**Caption:** The three families of Strategic Industrial Value for the curated nodes: the market family is material everywhere; the commons family (with the 0.5 gate) separates the nodes that clear the bar.

**Notes on chart:** Note: Market = IEA WEO 2025 world demand growth to 2035 (with Clean Investment Monitor capex momentum and US home-market growth). Industrial commons (process knowledge, workforce and suppliers, adjacent innovation) and future option (four leap-ahead tests, only for curated leap candidates) are curated node attributes scored yes 1 / partly 0.5 / no 0, Unknown 0: proxies for learning and spillover potential, not measured knowledge spillovers. A node clears the prize bar at a score of 0.366 unless neither commons nor option reaches 0.5, when the value is capped at 0.59 (market only). Commons and option describe the node, not the US: they are the same for every country.

**Source note:** Source: NEIS Center analysis of the Opportunity & Security Indices strategic position run (Dec 2026): Competitive Position, Strategic Industrial Value (IEA WEO 2025, Clean Investment Monitor, curated node attributes) and UN Comtrade 2022-24 benchmark exports.

**Status:** Requires targeted validation. **Vintage:** OSI canonical posture run (supply-depth rebuild, main c1bbb369, 2026-12-05): 2024 trade, 2022-24 trade benchmark, IEA WEO 2025 STEPS demand growth, curated node attributes (data/reference/posture_node_attributes.csv)

## Figure 5. One technology, multiple yards

### `fig05a_component_yards_concept` (A)

**Headline:** Strategic priorities differ within technologies, not just between them

**Subtitle:** The paper's placement of components of four technologies. The OSI engine's yard for the United States is shown where it differs: on 8 of 16 placed components.

**Caption:** Components of battery storage, grid equipment, solar PV and nuclear placed in the three yards by the paper, with the OSI engine's US yard where it differs.

**Notes on chart:** Note: The paper places battery storage components in all three yards and nuclear components only in the small yard. The OSI engine's yards come from its own tests (an acute vulnerability, strategic industrial value, competitive position, need) for the United States; a component with no square gets the same yard from both. Cells, wafers and large power transformers were not placed in the paper (transformers: a capacity problem rather than coercive leverage). An outlined square marks a borderline engine choice.

**Source note:** Source: NEIS Center, Three Yards for Three Different Problems (discussion draft, Oct 2026), as curated in OSI yards_fences_assessments.csv; OSI strategic-position engine (layer units and stage rows), canonical run of Dec 5 2026.

**Status:** Requires targeted validation. **Vintage:** Paper placements: NEIS discussion draft (Oct 2026) via data/reference/yards_fences_assessments.csv (main f300635d). Engine: canonical posture run c1bbb369 (PR #385, 2026-12-05; 2024 trade, 64-economy trusted network).

### `fig05b_component_yards_matrix` (B)

**Headline:** The OSI engine finds at least two yards in every technology, but it agrees with the paper on only 9 of 19 component placements

**Subtitle:** Capability layers and stage remainders of six technologies on the supply chain, with digitally active control layers in their own band. Each unit: the paper's yard (left square) and the OSI engine's yard for the United States (right).

**Caption:** Component-level yards for six technologies across five supply-chain stages and a cross-cutting band of digitally active control layers: the paper's placement beside the OSI engine's US yard.

**Notes on chart:** Note: 'Rest of stage' is the technology-stage cell after its listed layers (the paper does not place it). Hatched: not placed by the paper (or not assessed by the engine); outlined: the engine's choice is borderline. Engine yards map its choices: Secure = small; Preserve, Catch Up, Partner, Accelerate at deployment = medium; Watch = large. NdFeB magnets appear twice because the engine assesses them per technology. Recovery is omitted. Wind extraction is not assessed by the engine.

**Source note:** Source: NEIS Center, Three Yards for Three Different Problems (discussion draft, Oct 2026), as curated in OSI yards_fences_assessments.csv; OSI strategic-position engine (layer units and stage rows), canonical run of Dec 5 2026.

**Status:** Requires targeted validation. **Vintage:** Paper placements: NEIS discussion draft (Oct 2026) via data/reference/yards_fences_assessments.csv (main f300635d). Engine: canonical posture run c1bbb369 (PR #385, 2026-12-05; 2024 trade, 64-economy trusted network).

## Figure 6. Tariff exposure among trusted and coercive suppliers

### `fig06a_trusted_vs_coercive` (A)

**Headline:** US tariffs also fall on trusted partners: they face 7-41% tariff restrictiveness in each of 11 clean-energy steps where the US posture keeps the gate open to them

**Subtitle:** Trade Restrictiveness Index (TRI, %): the uniform tariff with the same welfare cost as the actual tariffs on the step's imports, by supplier group. August 2026 observed duties + AD/CVD, 2024 import weights. Trusted partners vs potentially coercive suppliers.

**Caption:** Tariff restrictiveness on US imports from trusted partners and from potentially coercive suppliers, in 11 supply-chain steps where the US strategic choice relies on partners or open access (Aug 2026 observed + AD/CVD).

**Notes on chart:** Note: TRI is not a statutory rate, collected duty, consumer-price effect, effective protection or pass-through. Trusted = OSI trusted network; potentially coercive = China, Russia and the China-leaning bloc (OSI rule); non-aligned = neither (e.g. Mexico, Taiwan, India). Rows: the ten clean-energy steps named in the report brief plus Wind refining (the other Partner step with material imports); in each the US choice (OSI, 2026-12-05) keeps trusted supply open: Preserve and Partner (gate open to trusted producers), Watch (open to all), Secure (closed to coercive, open to trusted). Steps of this kind not shown (EV components and assembly, grid components, solar refining) also charge trusted partners 12-20%; trusted TRI under 5% is found mainly in fossil and mineral extraction and refining (Figure 7). Deployment omitted (same goods as Assembly).

**Source note:** Source: NEIS Center analysis of US Census imports and calculated duties (via Trade War Tracker, M. Waugh), Federal Register AD/CVD orders, and the OSI strategic position table (USA, 2026-12-05).

**Status:** Requires targeted validation. **Vintage:** TRI: Census calculated duty, August 2026 (latest monthly Census in the tracker) + AD/CVD deposits in force 3 Nov 2026, 2024 import weights (Trade War Tracker method; scripts/28). US posture: canonical strategic_position_tbl.rds (2026-12-05 rebuild, main c1bbb369). Audit file: trade-fence explainer build (snapshot 2026-12-04; tri commit a9063f35).

### `fig06b_trusted_china_nonaligned` (B)

**Headline:** China faces the most restrictive US tariffs in 9 of 11 steps, but trusted partners pay more than non-aligned suppliers in 3

**Subtitle:** Trade Restrictiveness Index (TRI, %): the uniform tariff with the same welfare cost as the actual tariffs on the step's imports, by supplier group. August 2026 observed duties + AD/CVD, 2024 import weights. Trusted partners vs China vs non-aligned suppliers (China is part of the coercive group in 6a).

**Caption:** Tariff restrictiveness on US imports from trusted partners, China and non-aligned suppliers in the same 11 steps (Aug 2026 observed + AD/CVD).

**Notes on chart:** Note: TRI is not a statutory rate, collected duty, consumer-price effect, effective protection or pass-through. Trusted = OSI trusted network; potentially coercive = China, Russia and the China-leaning bloc (OSI rule); non-aligned = neither (e.g. Mexico, Taiwan, India). Rows: the ten clean-energy steps named in the report brief plus Wind refining (the other Partner step with material imports); in each the US choice (OSI, 2026-12-05) keeps trusted supply open: Preserve and Partner (gate open to trusted producers), Watch (open to all), Secure (closed to coercive, open to trusted). Steps of this kind not shown (EV components and assembly, grid components, solar refining) also charge trusted partners 12-20%; trusted TRI under 5% is found mainly in fossil and mineral extraction and refining (Figure 7). Deployment omitted (same goods as Assembly).

**Source note:** Source: NEIS Center analysis of US Census imports and calculated duties (via Trade War Tracker, M. Waugh), Federal Register AD/CVD orders, and the OSI strategic position table (USA, 2026-12-05).

**Status:** Requires targeted validation. **Vintage:** TRI: Census calculated duty, August 2026 (latest monthly Census in the tracker) + AD/CVD deposits in force 3 Nov 2026, 2024 import weights (Trade War Tracker method; scripts/28). US posture: canonical strategic_position_tbl.rds (2026-12-05 rebuild, main c1bbb369). Audit file: trade-fence explainer build (snapshot 2026-12-04; tri commit a9063f35).

## Figure 7. Strategic priorities versus actual tariff policy (tariff alignment audit)

### `fig07a_tariff_alignment` (A (publication, two panels))

**Headline:** On a provisional test, US tariffs match the posture's tariff fence in only 12 of 46 assessed steps; 17 tax trusted partners and 15 exceed the low fence of the large yard

**Subtitle:** A tariff alignment audit (not an overall industrial-policy assessment): does observed tariff restrictiveness match the tariff fence each US posture implies? TRI = Trade Restrictiveness Index, %, August 2026 observed duties + AD/CVD, 2024 import weights.

**Caption:** Tariff alignment audit: US strategic posture and the provisional verdict on observed tariff restrictiveness, 46 assessed technology x stage steps.

**Notes on chart:** Note: verdicts are PROVISIONAL. The audit tests each cell's TRI against the fence the posture implies, and that fence follows the yard (OSI design rule): Secure = high tariff on potentially coercive suppliers (>=15%) and low on trusted (<5%); Preserve, Catch Up, Partner, Accelerate = trusted partners <5%; Watch = all suppliers <5%. Tariffs are one fence type: a 'missing' tariff fence may be fine where export controls, investment screening, procurement or cyber rules act. † Batteries refining is Secure in the 2026-12-05 posture (Catch Up in the audit build): coercive suppliers pay 43% but trusted partners 21%, so the audit's Secure test files it 'partial fence' (below); it also taxes trusted partners. Rows: technologies with a traded-goods basket (geothermal and green hydrogen have none). Deployment is scored on the Assembly basket (the same goods). Hatched: n/a = no posture, – = no traded goods (missing, not zero). Corner mark: a sensitive layer inside the step sits in another yard. Value in B: TRI on trusted partners (gate choices), coercive suppliers (Secure) or all suppliers (Watch).

**Source note:** Source: NEIS Center analysis of US Census imports and calculated duties (via Trade War Tracker, M. Waugh), Federal Register AD/CVD orders, and the OSI strategic position table (USA, 2026-12-05).

**Status:** Requires targeted validation. **Vintage:** TRI: Census calculated duty, August 2026 (latest monthly Census in the tracker) + AD/CVD deposits in force 3 Nov 2026, 2024 import weights (Trade War Tracker method; scripts/28). US posture: canonical strategic_position_tbl.rds (2026-12-05 rebuild, main c1bbb369). Audit file: trade-fence explainer build (snapshot 2026-12-04; tri commit a9063f35).

### `fig07b_tariff_alignment_appendix` (B (appendix, four panels, 9 in))

**Headline:** Tariff alignment audit, full detail: posture, tariff restrictiveness on trusted and potentially coercive suppliers, and the provisional verdict

**Subtitle:** United States, every technology x supply-chain step with a traded-goods basket. TRI = Trade Restrictiveness Index, %, August 2026 observed duties + AD/CVD, 2024 import weights. B and C: darker = more restrictive (scale capped at 50%); 'none' = no imports from that group.

**Caption:** Appendix: US strategic posture, tariff restrictiveness on trusted and potentially coercive suppliers, and the provisional tariff alignment verdict, by technology and stage.

**Notes on chart:** Note: verdicts are PROVISIONAL. The audit tests each cell's TRI against the fence the posture implies, and that fence follows the yard (OSI design rule): Secure = high tariff on potentially coercive suppliers (>=15%) and low on trusted (<5%); Preserve, Catch Up, Partner, Accelerate = trusted partners <5%; Watch = all suppliers <5%. Tariffs are one fence type: a 'missing' tariff fence may be fine where export controls, investment screening, procurement or cyber rules act. † Batteries refining is Secure in the 2026-12-05 posture (Catch Up in the audit build): coercive suppliers pay 43% but trusted partners 21%, so the audit's Secure test files it 'partial fence' (below); it also taxes trusted partners. Rows: technologies with a traded-goods basket (geothermal and green hydrogen have none). Deployment is scored on the Assembly basket (the same goods). Hatched: n/a = no posture, – = no traded goods (missing, not zero). Corner mark in A: a sensitive layer inside the step sits in another yard. Value in D: the TRI the verdict test reads (trusted for gate choices, coercive for Secure, all for Watch).

**Source note:** Source: NEIS Center analysis of US Census imports and calculated duties (via Trade War Tracker, M. Waugh), Federal Register AD/CVD orders, and the OSI strategic position table (USA, 2026-12-05).

**Status:** Requires targeted validation. **Vintage:** TRI: Census calculated duty, August 2026 (latest monthly Census in the tracker) + AD/CVD deposits in force 3 Nov 2026, 2024 import weights (Trade War Tracker method; scripts/28). US posture: canonical strategic_position_tbl.rds (2026-12-05 rebuild, main c1bbb369). Audit file: trade-fence explainer build (snapshot 2026-12-04; tri commit a9063f35).

### `fig07c_tariff_alignment_compact` (C (compact standalone))

**Headline:** Tariff alignment audit: 12 of 46 assessed US supply-chain steps are aligned with the posture's tariff fence

**Subtitle:** Provisional verdict for each US technology x stage step; value = the TRI the test reads. TRI = Trade Restrictiveness Index, %, August 2026 observed duties + AD/CVD, 2024 import weights.

**Caption:** Tariff alignment audit (provisional): 12 aligned, 17 taxing trusted partners, 15 above and 2 below the posture's tariff fence, of 46 assessed US steps.

**Notes on chart:** Note: verdicts are PROVISIONAL. The audit tests each cell's TRI against the fence the posture implies, and that fence follows the yard (OSI design rule): Secure = high tariff on potentially coercive suppliers (>=15%) and low on trusted (<5%); Preserve, Catch Up, Partner, Accelerate = trusted partners <5%; Watch = all suppliers <5%. Tariffs are one fence type: a 'missing' tariff fence may be fine where export controls, investment screening, procurement or cyber rules act. † Batteries refining is Secure in the 2026-12-05 posture (Catch Up in the audit build): coercive suppliers pay 43% but trusted partners 21%, so the audit's Secure test files it 'partial fence' (below); it also taxes trusted partners. Rows: technologies with a traded-goods basket (geothermal and green hydrogen have none). Deployment is scored on the Assembly basket (the same goods). Hatched: n/a = no posture, – = no traded goods (missing, not zero).

**Source note:** Source: NEIS Center analysis of US Census imports and calculated duties (via Trade War Tracker, M. Waugh), Federal Register AD/CVD orders, and the OSI strategic position table (USA, 2026-12-05).

**Status:** Requires targeted validation. **Vintage:** TRI: Census calculated duty, August 2026 (latest monthly Census in the tracker) + AD/CVD deposits in force 3 Nov 2026, 2024 import weights (Trade War Tracker method; scripts/28). US posture: canonical strategic_position_tbl.rds (2026-12-05 rebuild, main c1bbb369). Audit file: trade-fence explainer build (snapshot 2026-12-04; tri commit a9063f35).

### `fig07d_tariff_exposure_by_yard` (D (descriptive alternative, no verdict))

**Headline:** Without a verdict: trusted partners pay a median TRI of 12% in the medium yard and 1% in the large yard, but large-yard components and assembly pay 11%

**Subtitle:** Tariff restrictiveness on each US technology x stage step, grouped by the step's yard; one dot per step. Descriptive: no recommended fence is assumed. TRI = Trade Restrictiveness Index, %, August 2026 observed duties + AD/CVD, 2024 import weights.

**Caption:** Tariff restrictiveness on trusted partners and potentially coercive suppliers by the step's yard (descriptive; no verdict).

**Notes on chart:** Note: shapes mark the yard (triangle small, circle medium, square large); hollow = Deployment step (same goods as Assembly, left out of the medians). Shaded band: under 5%. Medium yard includes Accelerate at Deployment (OSI mapping); the small yard has two steps, labelled. Large-yard steps at 0-1% are mostly fossil and mineral extraction and refining. Tariffs are one fence type among several. Steps: every technology x stage with a traded-goods basket and an assessed yard (geothermal and green hydrogen have no basket).

**Source note:** Source: NEIS Center analysis of US Census imports and calculated duties (via Trade War Tracker, M. Waugh), Federal Register AD/CVD orders, and the OSI strategic position table (USA, 2026-12-05).

**Status:** Requires targeted validation. **Vintage:** TRI: Census calculated duty, August 2026 (latest monthly Census in the tracker) + AD/CVD deposits in force 3 Nov 2026, 2024 import weights (Trade War Tracker method; scripts/28). US posture: canonical strategic_position_tbl.rds (2026-12-05 rebuild, main c1bbb369). Audit file: trade-fence explainer build (snapshot 2026-12-04; tri commit a9063f35).

## Figure 8. The affordability cost of protection (exploratory)

### `fig08a_capex_sensitivity` (A)

**Headline:** Priced at the world spot price, modules are about a tenth of US solar capex, so each 10% module premium would add about 1%

**Subtitle:** Change in total installed capital cost of a US utility-scale solar project for an assumed module price premium. Dashed lines: assumed module shares of capex. Orange: reference share from measured 2024 prices

**Caption:** Arithmetic sensitivity of US utility-scale solar capex to an assumed module price premium, for assumed module cost shares, with a reference share derived from 2024 measured prices.

**Notes on chart:** Note: Arithmetic sensitivity: capex change = module share x module premium, with balance of system, soft costs and financing unchanged. Reference share = world crystalline-silicon module spot price ($0.102/W, 2024) / BNEF US utility PV capex (fixed-axis $965/kW, tracking $1057/kW, 2024; 2025 real $); the US delivered module price and the US module share are not measured here. Dotted: IEA 2023 PV production-cost gap vs China (a cost, not a price). Not an estimate of any policy's price effect, of tariff pass-through or of deployment losses.

**Source note:** Source: NEIS Center analysis. Measured reference: BloombergNEF LCOE Data Viewer (Aug 2026) and Energy Transition Supply Chains 2025 (BNEF, PV Infolink); IEA relative production costs (2023). All other values are assumptions.

**Status:** Exploratory or follow-up research. **Vintage:** BNEF LCOE Data Viewer 2026-08-11 release (2025 real $; US utility PV capex 2024); BNEF Energy Transition Supply Chains 2025 (Apr 2025; module spot price 2024, nominal); IEA relative production costs (2023) via Relative_Costs_IEA.csv

### `fig08b_capex_sensitivity_heatmap` (B)

**Headline:** At the world module spot price, doubling the module price would add about a tenth to US solar capex; at higher module shares, two to four times that

**Subtitle:** Change in total installed capital cost of a US utility-scale solar project, by assumed module price premium and module share of capex. Orange outline: reference share from measured 2024 prices (fixed-axis)

**Caption:** Two-way sensitivity of US utility-scale solar capex to assumed module price premium and module share of capex.

**Notes on chart:** Note: capex change = module share x module premium (balance of system, soft costs and financing unchanged). Reference share = world module spot price ($0.102/W) / BNEF US fixed-axis utility PV capex ($965/kW, 2025 real $), 2024; other rows and all premia are assumptions. Not an estimate of any policy's price effect, tariff pass-through or deployment losses.

**Source note:** Source: NEIS Center analysis. Measured reference: BloombergNEF LCOE Data Viewer (Aug 2026) and Energy Transition Supply Chains 2025 (BNEF, PV Infolink). All other values are assumptions.

**Status:** Exploratory or follow-up research. **Vintage:** BNEF LCOE Data Viewer 2026-08-11 release (2025 real $; US utility PV capex 2024); BNEF Energy Transition Supply Chains 2025 (Apr 2025; module spot price 2024, nominal); IEA relative production costs (2023) via Relative_Costs_IEA.csv

## Figure 9. Industrial capabilities evolve over time (exploratory)

### `fig09a_export_share_history` (A)

**Headline:** Export leadership in clean-energy equipment changed hands within two decades

**Subtitle:** Share of world exports, by exporting economy, 1995-2024 (%, current-dollar values)

**Caption:** Japan supplied about a third of world exports of solar cells and modules and over half of rechargeable-battery exports around 2000; by 2024 China held roughly half of both and Japan about 4%. The US share fell sharply in solar (13% in 1995 to 3%) and fell in transformers and static converters; in batteries it was roughly flat (6% to 5%).

**Notes on chart:** Note: * HS92 codes broader than the technology: 8541.40 includes LEDs and photodiodes; 8507.80 includes NiMH and other non-lead-acid accumulators; 8504.40 covers all static converters. Same five economies in every panel; panels have their own scales. Export shares show where goods ship from, not engineering capability or firm ownership.

**Source note:** Source: Harvard Growth Lab, Atlas of Economic Complexity (HS92, 1995-2024); NEIS analysis.

**Status:** Exploratory or follow-up research. **Vintage:** Atlas of Economic Complexity HS92 6-digit (Harvard Dataverse doi:10.7910/DVN/T4CHWJ V18, released 2026-04-22), 1995-2024; trusted network = canonical coalition table (posture run c1bbb369, 2026-12-05)

### `fig09b_top_exporters` (B)

**Headline:** Japan topped all four products in 1995, two of them narrowly; China tops all four in 2024

**Subtitle:** Three largest exporters of each product and their share of world exports, selected years (%)

**Caption:** Top three exporters of four clean-energy products in 1995, 2005, 2015 and 2024 (Atlas HS92).

**Notes on chart:** Note: * HS92 code broader than the technology (see Figure 9A). Square colour = today's OSI supplier group, applied to every year. One decimal shown where whole percentages would tie. Snapshot years hide intermediate leaders: the US led static converters in 1996-2001 and Korea led large transformers in 2007-12 and 2014 (Figure 9A). Export location is not firm nationality: Vietnam, Malaysia and Hungary host large foreign-owned (Chinese, Korean) plants.

**Source note:** Source: Harvard Growth Lab, Atlas of Economic Complexity (HS92, 1995-2024); NEIS analysis.

**Status:** Exploratory or follow-up research. **Vintage:** Atlas of Economic Complexity HS92 6-digit (Harvard Dataverse doi:10.7910/DVN/T4CHWJ V18, released 2026-04-22), 1995-2024; trusted network = canonical coalition table (posture run c1bbb369, 2026-12-05)

## Figure 10. Complementary allied industrial capabilities (exploratory)

### `fig10a_battery_allied_capabilities` (A)

**Headline:** Trusted partners mine most battery lithium and cobalt, but China refines most of both and holds 84% of cell capacity

**Subtitle:** Share of world supply by battery-chain node (%), latest year: the US, trusted partners with 10% or more of a node, and supplier groups; OSI's strategic choice for the US at each stage

**Caption:** Share of world supply by battery-chain node (%), latest year: the US, trusted partners with 10% or more of a node, and supplier groups; OSI's strategic choice for the US at each stage

**Notes on chart:** Note: One measure per column (bottom row): IEA 2025 mine or refinery output; 2025 operating cell capacity (CIM); or 2024 world export share where no output data exist (cathode exports understate China's plant share). n/l = not in the IEA listing (at most the 'not attributed' share), not zero. Trusted network = the 64 economies of the AIB coalition, incl. the US; potentially coercive = OSI rule (Russia and the China-leaning UN-voting bloc), China shown separately; non-aligned is neither. ‡ Trusted-network member that the OSI bloc rule would class as potentially coercive. Gap = share of the network's 2024 imports of the node not restored by re-routing all other existing trade if China's exports stop (AIB headline scenario; n/a = too little data). Top row: OSI's choice for the US in the Batteries technology x stage cell (Secure = small yard, others medium yard), a different layer from the AIB nodes. Snapshot of existing supply, not a capacity forecast.

**Source note:** Source: NEIS Center analysis (OSI Allied Industrial Base model and strategic position) of UN Comtrade, IEA critical-minerals and Rhodium Group/MIT CEEPR Clean Investment Monitor data.

**Status:** Exploratory or follow-up research. **Vintage:** AIB inputs of the canonical posture run (supply-depth rebuild, main c1bbb369, 2026-12-05): 2024 Comtrade trade, IEA critical-minerals 2025 mine and refinery output, CIM Global 2026 release (Q4 2025 data) operating cell capacity; 64-economy trusted network; OSI strategic choices of the same run; CIM Global capacity pipeline to 2030; CM-FDI project table of the same run

### `fig10b_battery_capacity_pipeline` (B)

**Headline:** Allied firms are building US cell plants, but China's cell capacity, built and planned, is 2.4 times the allied total

**Subtitle:** Li-ion cell manufacturing capacity by status (2025 operating; pipeline to 2030) for China, the US and its trusted partners (the allied total), and the foreign capital behind US battery plants

**Caption:** Li-ion cell manufacturing capacity by status (2025 operating; pipeline to 2030) for China, the US and its trusted partners (the allied total), and the foreign capital behind US battery plants

**Notes on chart:** Note: Capacity covers the 27 trusted partners, the US and China in which CIM tracks cell plants; CIM lists no plants in other potentially coercive or non-aligned economies, a coverage limit rather than a measured zero. Paused capacity excluded. Announced capacity (hollow) is not built and may not be. Capital = disclosed project capital x the foreign parent's ownership share (joint ventures with US partners count only the foreign share); 11 projects without disclosed capital are not counted. Built = completed or operational. Includes all battery-chain plants (mostly cells and packs).

**Source note:** Source: NEIS Center analysis of Rhodium Group/MIT CEEPR Clean Investment Monitor (Global, 2026 release) and the OSI critical-minerals FDI project table (company announcements).

**Status:** Exploratory or follow-up research. **Vintage:** AIB inputs of the canonical posture run (supply-depth rebuild, main c1bbb369, 2026-12-05): 2024 Comtrade trade, IEA critical-minerals 2025 mine and refinery output, CIM Global 2026 release (Q4 2025 data) operating cell capacity; 64-economy trusted network; OSI strategic choices of the same run; CIM Global capacity pipeline to 2030; CM-FDI project table of the same run

