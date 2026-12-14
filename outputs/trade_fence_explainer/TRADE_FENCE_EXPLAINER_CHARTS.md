# Trade fence explainer: charts and findings

Observed trade and tariffs: US Census data through **August 2026**; trade comparisons use **January-August 2024 vs
January-August 2026** (September 2026 needs a Census API key; see DATA_GAPS 1). Statutory snapshot: measures legally in force
on **4 December 2026** (`data/dec4_2026_policy_snapshot.csv`). Code: `scripts/trade_fence_explainer/`, `R/trade_fence_explainer/`.
Method, sources and refresh: [README.md](README.md). Gaps: [DATA_GAPS.md](DATA_GAPS.md). Review sheet: [contact_sheet.html](contact_sheet.html).

## Thesis

US electro-industrial trade is being actively reorganized. Different policy tools are producing different forms of
adjustment: rising imports with a falling China share in most clean-energy technologies, rerouting through new third
countries in solar, diversification by origin but not clearly by ownership in batteries, growing domestic module (not
cell) capacity, and significant barriers facing trusted suppliers. The question is not whether the United States now has
an industrial trade policy. It is whether those interventions are producing the supply-chain structure the United States
actually wants. Yards & Fences provides the framework for answering that question.

What the data do **not** support: a general contraction of electro-industrial trade, or broad regionalization (North
America's share of clean-energy imports is flat or falling outside batteries).

## Recommended publication sequence

| # | Section | Figure | Data |
|---|---|---|---|
| 1 | What America trades | [00a_electro_industrial_trade_overview.png](00a_electro_industrial_trade_overview.png) | `data/00a_*.csv` |
| 2 | How US supply chains are changing | [00b_trade_rewiring.png](00b_trade_rewiring.png) with [00c_policy_timeline.png](00c_policy_timeline.png) | `data/00b_*.csv`, `data/00_policy_timeline.csv` |
| 2c | Global context: world exports since 2020 | [00d_world_export_growth.png](00d_world_export_growth.png) | `data/00d_*.csv` |
| 2d | Global context: distortive policies since 2010 | [00e_global_distortive_policies.png](00e_global_distortive_policies.png) | `data/00e_*.csv` |
| 3 | The fence has risen sharply | [01_fence_rising.png](01_fence_rising.png) | `data/01_fence_rising.csv` |
| 4 | Where the tariff wall sits | [02_tariff_map.png](02_tariff_map.png) | `data/02_tariff_map.csv` |
| 5 | The fence uses more than tariffs | [04_multi_tool_fence.png](04_multi_tool_fence.png) | `data/04_multi_tool_fence.csv` |
| 6a | Is the US defending where it's vulnerable? | [05c_secure_lens.png](05c_secure_lens.png) | `data/05c_secure_lens.csv` |
| 6b | Is the US developing industries where it could be competitive? | [05d_compete_lens.png](05d_compete_lens.png) | `data/05d_compete_lens.csv` |
| 6c | Is the US encouraging deployment where it's demanded? | [05e_deploy_lens.png](05e_deploy_lens.png) | `data/05e_deploy_lens.csv` |
| 6d | What US trade interventions say they are for | [09_stated_objectives.png](09_stated_objectives.png) | `data/09_*.csv` |
| 6 | Does the fence match the strategy? | [05_yards_fences_audit.png](05_yards_fences_audit.png) paired with [06_dollar_weighted_misalignment.png](06_dollar_weighted_misalignment.png) | `data/05*.csv`, `data/06*.csv` |
| 7 | Why trusted partners are getting caught | [07_why_allies_pay.png](07_why_allies_pay.png) | `data/07_why_allies_pay.csv` |
| 8 | What happens when the fence rises | [08_trade_response.png](08_trade_response.png) | `data/08*.csv` |

Supporting, sidebar and social: [03_who_gets_through_gate.png](03_who_gets_through_gate.png) (sidebar),
[05b_verdict_summary.png](05b_verdict_summary.png) (social), [analysis/fence_change_vs_diversification.png](analysis/fence_change_vs_diversification.png) (analysis only).

---

### 1 — What America trades in the electro-industrial stack (new, 00a)

**Question:** What are the scale and structure of US electro-industrial trade, and where is the US most dependent on imports?

**Finding:** In January-August 2026 the US imported $193bn of clean-energy and grid goods and exported $76bn (2.5 to 1); across
all nine technologies, including fuels, imports ($358bn) and exports ($360bn) balance because the US is a large net exporter of
oil ($207bn exports vs $149bn imports) and gas. Imports are largest in electric vehicles ($118bn), grid ($82bn) and solar ($75bn).
Relative to exports, imports are highest in batteries (3.5 to 1), nuclear (3.2 to 1) and EVs (2.9 to 1). 55% of clean-energy and
grid imports are assembled goods and 27% components; the US runs surpluses in extraction and fuel refining.

**Why it matters for Yards & Fences:** The fences act on a trade base that is concentrated at assembly and components, where
the US is weakest, while upstream raw materials are mostly a US export strength.

**Suggested article headline:** America's electro-industrial trade deficit sits in a few technologies, and mostly at assembly.

**Caveats:** Technology totals overlap (shared products such as static converters, switchgear and cable count in each); stage
totals count each product once. Several strategically important flows are economically small: nuclear ($5.2bn imports), rare-earth
compounds ($0.2bn), permanent magnets ($0.3bn), graphite ($0.4bn), EV refining (rare-earth oxides and metals, $0.2bn). A deficit
is not itself a weakness. Exports come from Census data as reported to UN Comtrade (HS6); imports from Census HS10 lines.
Geothermal and green hydrogen have no traded basket.

**Files:** [PNG](00a_electro_industrial_trade_overview.png), [SVG](00a_electro_industrial_trade_overview.svg), [data/00a_electro_industrial_trade_overview.csv](data/00a_electro_industrial_trade_overview.csv),
[data/00a_trade_by_technology.csv](data/00a_trade_by_technology.csv), [data/00a_trade_by_stage.csv](data/00a_trade_by_stage.csv); `scripts/trade_fence_explainer/03_build_trade_overview.R`.

### 2 — US electro-industrial trade is being rewired, not simply reduced (new, 00b + 00c)

**Question:** How have the scale and geography of US electro-industrial imports changed between 2024 and 2026?

**Finding:** Imports grew in five of six clean-energy and grid technologies (grid +38%, wind +22%, solar and EVs +4%) and China's
share fell in all six. Batteries are the clear case of diversification through contraction: imports fell 4% while China's share
fell from 54% to 29% (battery assembly 72% to 39%), Southeast Asia's share of battery assembly rose from 4% to 14%, and supplier
concentration halved (HHI 0.31 to 0.14; effective number of suppliers 3.3 to 7.2). Grid concentration also fell (HHI 0.11 to 0.08)
as copper cathode imports tripled. Rare-earth compounds (72% Chinese) and magnets (67%) remain concentrated. Mexico is the top
supplier in EVs, solar, wind and grid, but North America's share of clean-energy imports is flat or falling except in batteries.

**Why it matters for Yards & Fences:** Diversification away from China is real and broad, but much of it is to third countries,
and in the most dependent products (rare earths, magnets) it has barely started.

**Suggested article headline:** America is buying more clean-energy goods, and fewer of them from China.

**Caveats:** A falling China share is not a success by itself (rerouting, Chinese-owned plants abroad and smaller markets all
lower it). China = imports recorded from China (Hong Kong and Macao are not separable). Concentration is measured over the 30
named partners (84% of imports), so HHI is a lower bound. The timeline is context only: trade changes cannot be attributed to
individual measures from these descriptive charts. The 2025 IEEPA steps in the timeline come from the Trade War Tracker registry.

**Files:** [00b PNG](00b_trade_rewiring.png), [SVG](00b_trade_rewiring.svg), [data/00b_trade_rewiring.csv](data/00b_trade_rewiring.csv),
[data/00b_trade_diversification_metrics.csv](data/00b_trade_diversification_metrics.csv), [data/00b_monthly_imports.csv](data/00b_monthly_imports.csv);
timeline [00c PNG](00c_policy_timeline.png), [SVG](00c_policy_timeline.svg), [data/00_policy_timeline.csv](data/00_policy_timeline.csv).

### 2c — The global market the fences sit in (new, 00d)

**Question:** How fast has world trade in each of the nine technologies grown since 2020?

**Finding:** In current dollars, world exports of every technology are above their pre-pandemic level. Against the 12 months to
January 2020 (= 100), the 12 months to December 2025 stand at: batteries 248, electric vehicles 230, solar 178, grid 170, gas
170, nuclear 159, wind 155, oil 120 and coal 107. The clean-energy baskets grew fastest and, apart from batteries, are at or near
their highs; batteries peaked at 285 in mid-2023 and fell back as cell prices dropped. The fuel lines follow prices: oil, gas and
coal peaked in early 2023 (12 months of 2022 prices) and have since fallen back, coal almost to its 2020 level.

**Why it matters for Yards & Fences:** The US fences rise against a world market for these goods that has roughly doubled in
batteries and EVs. A fence that keeps the US out of the fastest-growing supply also keeps US buyers away from its falling prices.

**Suggested article headline:** World trade in batteries and electric vehicles has more than doubled since 2020.

**Caveats:** Current US dollars, not volumes: price falls (modules, cells) hold the solar and battery lines down and fuel prices
drive the fuel lines. The world total is a balanced panel of 50 reporters (93% of candidates' clean-energy and grid exports in the
base year) and ends in December 2025, the latest month the panel reaches. China's 2025 exports are estimated from 52 partners'
reports of imports from China, scaled to China's own 2024 figures. Hong Kong (re-exports) is left out and Taiwan does not report;
Russia, the UAE and Qatar stop reporting, so the fuel lines cover reporting exporters only. Technology baskets overlap.

**Files:** [00d PNG](00d_world_export_growth.png), [SVG](00d_world_export_growth.svg), [data/00d_world_exports_index.csv](data/00d_world_exports_index.csv),
[data/00d_world_exports_panel.csv](data/00d_world_exports_panel.csv); `scripts/trade_fence_explainer/fetch_comtrade_world.R`, `03_build_trade_overview.R`.

### 2d — Distortive policies worldwide in electro-industrial sectors (new, 00e)

**Question:** How much more do governments intervene in electro-industrial trade and industry than a decade ago?

**Finding:** Interventions that Global Trade Alert assesses as distortive and that name electro-industrial products run at
about 2.6 times their early-2010s rate: 217 a year in 2010-14, 565 in 2022-24 (5,339 in 2010-2025). The rise holds under
every scope rule tested (2.6 times on the stricter "focused" scope; similar on state acts). Domestic subsidies make up most
of the rise; import tariffs and barriers jumped in 2025 (156, provisional, against 67 in 2024), and sanctions spiked in 2022
(Russia). The United States (155 in 2025), the European Union (160) and "other economies" (326) account for most entries.
2025 (761, provisional) and January-5 October 2026 (653 against 522 in the same months of 2025) run higher still.

**Why it matters for Yards & Fences:** The US fences are part of a global wave of intervention in the same industries; allies
and rivals are subsidising and protecting the stages the US is trying to build.

**Suggested article headline:** Distortive measures touching electro-industrial goods are running at 2.6 times their early-2010s rate.

**Caveats:** Counts, not trade-weighted; 42% of entries are firm-specific grants, loans or deals. The first-draft rule
(any HS6 match) was half noise; documented misfit families are removed (Chinese listed-company firm-year subsidy rows,
which GTA has documented only to 2024; Buy America steel conditions on transport and water grants; general car support;
chip, broadband and aircraft-engine entries) and 14 reviewed sector-targeted measures added, but roughly a quarter of the
residual may still be incidental, so quote the ratio, not the level. Counts also reflect GTA's monitoring effort (NIPO
began in 2023; earlier entries come from the main GTA database; coverage of Chinese provinces has grown since 2022), and
recent years keep rising as GTA documents more (2025: 682 in February to 761 in October 2026). Do not read a China decline
into the chart: Chinese firm-level subsidies are documented late. Licence: a public chart is derived use of the GTA
subscription data (DATA_GAPS).

**Files:** [00e PNG](00e_global_distortive_policies.png), [SVG](00e_global_distortive_policies.svg), `data/00e_*.csv`;
`scripts/trade_fence_explainer/05_build_nipo_timeseries.R`; Datawrapper chLtW (by type) and D5j1q (by government).

### 3 — The fence has risen sharply, including against allies (existing chart 1)

**Question:** How much has US trade restrictiveness increased since 2024, and against whom?

**Finding:** On all goods, the Trade Restrictiveness Index on trusted suppliers rose from 2.1% (2024) to 12.3% (August 2026),
+10.2 points (×5.8); on China from 15.7% to 28.4%, +12.7 points (×1.8); on all suppliers from 6.6% to 15.6%. Trusted suppliers
now face a slightly higher index than nonaligned ones (11.9%). On the 4 December regime (modelled) trusted suppliers reach 14.0%.

**Why it matters for Yards & Fences:** The gate is meant to stay open to trusted producers; the floor under them has risen
almost as far in points as the fence on China, and much further in proportion.

**Suggested article headline:** The US raised the fence against China, and sharply raised the floor under its allies.

**Caveats:** TRI weighs dispersion as well as level; it is not an average tariff. Census duty excludes AD/CVD. Percentage-point
changes are in the CSV (`change_points`). Vietnam and Indonesia are "coercive" under the project's UN-voting rule.

**Files:** [01_fence_rising.png](01_fence_rising.png), [.svg](01_fence_rising.svg), [data/01_fence_rising.csv](data/01_fence_rising.csv).

### 4 — Where the tariff wall sits (existing chart 2)

**Question:** Which technologies and supply-chain stages face high or low tariff restrictions?

**Finding:** The highest walls stand at solar assembly (39%, with AD/CVD), gas assembly (36%), oil assembly (34%) and grid refining
(33%); batteries sit at 24-29% from refining to assembly. Crude oil, gas and nuclear fuel extraction, fuel refining and battery
recovery are essentially open (0-1%).

**Why it matters for Yards & Fences:** The tariff wall is highest where chart 1 shows US imports concentrate (assembly and
metal-intensive equipment), not where the framework finds coercive control.

**Suggested article headline:** America's tariff walls stand around assembly, not extraction.

**Caveats:** Deployment repeats the Assembly basket. Thin cells (under $0.5bn) in italics. AD/CVD capped at 100% per line.

**Files:** [02_tariff_map.png](02_tariff_map.png), [.svg](02_tariff_map.svg), [data/02_tariff_map.csv](data/02_tariff_map.csv).

### 5 — The fence uses more than tariffs (existing chart 4, now "policy intensity")

**Question:** What instruments make up the US electro-industrial trade regime?

**Finding:** Measured as the relative intensity of each tool, at the assembly stage tariffs rank Low (grid) or Medium (solar,
batteries) against the whole economy, while domestic-market rules rank High in all three chains (local-content incentives and
public purchasing for grid and solar; public purchasing and local-content rules for batteries). Capital and technology controls
rank High for grid assembly and solar components. Ten High/Medium bands rest on a single measure (seven in batteries).

**Why it matters for Yards & Fences:** Different chains are fenced through different instruments, so tariff-only audits miss
much of the fence.

**Suggested article headline:** America's trade fence is mostly not made of tariffs.

**Caveats:** Bands compare each tool with itself, not tools with each other: a High procurement cell means products unusually
often named by procurement rules, not market closure equal to a High tariff. For non-tariff tools the bands count NIPO measures,
not economic restrictiveness. Proclamation 11052 (4 December) adds a 15% tariff and price floors on solar wafers, cells and modules.

**Files:** [04_multi_tool_fence.png](04_multi_tool_fence.png), [.svg](04_multi_tool_fence.svg), [data/04_multi_tool_fence.csv](data/04_multi_tool_fence.csv).

### 6 — Does the fence match the strategy? (existing charts 5 and 6, paired)

**Question:** Does actual tariff policy match the posture Yards & Fences recommends, by cell and by dollar?

**Finding:** Of 46 assessed cells, 12 are aligned, 17 tax trusted partners, 16 sit above the recommended height and 1 is below
it; the counts are unchanged on the 4 December regime. The count depends on the open-gate line: 12 of 46 aligned at 5%, 16 at
10%, 25 at 15%. In dollars, outside oil, gas and coal only 3% of 2024 imports sit behind an aligned fence and 84% ($233bn) in cells
that tax trusted partners; for clean-energy imports from trusted partners, 80% ($98bn of $122bn) sit in such cells.

**Why it matters for Yards & Fences:** Misalignment remains substantial under every threshold tested, and in dollar terms it
covers most of the clean-energy trade with the partners the US wants inside the gate.

**Suggested article headline:** Most clean-energy imports from allies sit behind the wrong fence.

**Caveats:** Verdicts use the audit's lines (open 5%, high 15%); the alternatives are shown on chart 5. Dollar weights split shared
codes equally and leave Deployment out (gross cell sum $1,109bn in the CSV).

**Files:** [05_yards_fences_audit.png](05_yards_fences_audit.png), [.svg](05_yards_fences_audit.svg), [data/05_yards_fences_audit.csv](data/05_yards_fences_audit.csv),
[data/05_threshold_sensitivity.csv](data/05_threshold_sensitivity.csv); [06_dollar_weighted_misalignment.png](06_dollar_weighted_misalignment.png), [.svg](06_dollar_weighted_misalignment.svg),
[data/06_dollar_weighted_misalignment.csv](data/06_dollar_weighted_misalignment.csv), [data/06_dollar_weighted_by_tech.csv](data/06_dollar_weighted_by_tech.csv).

### 6a-6c — The posture question in three lenses (new, 05c-05e)

Chart 5 asks whether each fence matches the posture as a whole. These three charts take the posture apart into the
three questions behind it, each comparing one posture-engine measure for the US with the tariff fence (Trade
Restrictiveness Index on the 4 December 2026 regime). One point per technology x stage, coloured by the Yards & Fences
choice, sized by 2024 imports; dashed lines at the engine's threshold and the audit's high fence (15%). They can lead
section 6, with chart 5 and chart 6 as the summary.

**6a. Is the US defending where it's vulnerable?** ([05c_secure_lens.png](05c_secure_lens.png)) Supply-chain need (the engine's
vulnerability percentile: import dependence, supplier concentration, exposure to China and opposite-bloc suppliers, lack of
trusted alternatives) against the fence on coercive suppliers. US need is recomputed on January-August 2026 trade (the engine's
2024 trade measures moved by their 2024-26 change, re-ranked against other economies on 2024 trade; README). On 2026 trade US
need is high in 12 producing stages (15 on 2024 trade). Where coercive suppliers sell into them, 6 face a high fence (grid
refining and extraction, battery and EV extraction, solar extraction, wind refining) and 5 do not: EV refining (graphite and rare
earths), the one stage the engine marks Secure, at 2.9%; nuclear refining (0%; Russian enriched uranium is banned by statute
instead, which the index cannot see); oil recovery, battery recovery and coal refining. Battery assembly (need 0.89 to 0.64), EV
components (0.73 to 0.57) and solar refining (0.71 to 0.57) fell below the line as their imports diversified (battery assembly's
China share 72% to 39%), so their high fences now guard less exposed stages: 20 high-fence stages sit where need is low. Nuclear,
coal and gas extraction are not plotted: no 2024 imports from coercive suppliers. EV refining's need rises from 0.90 to 0.98 on
a rank effect (US net trade in the basket moved from a small surplus to a small deficit); it is high on either basis.
*Headline:* The fence is highest where the US is least exposed, and lowest on the graphite and rare earths it most needs to secure.

**6b. Is the US developing industries where it could be competitive?** ([05d_compete_lens.png](05d_compete_lens.png)) Strategic
Industrial Value (the engine's prize: market, industrial commons, future option; it belongs to the technology and stage, so it is
nearly the same for the US and its allies) against the fence on all suppliers. 13 of the 17 high-value producing stages face a
high fence, all of them Preserve or Catch Up stages where the US has a strong position or a credible path. But the fence is not
selective: 10 of the 20 lower-value stages are fenced as high too (grid refining 33%, oil and grid components 25-26%, solar
components and refining), and in 8 of the 13 protected high-value stages trusted partners also pay 15% or more, although Yards &
Fences builds these industries with allies. The four high-value stages without protection are nuclear assembly and refining,
battery recovery and EV refining.
*Headline:* America protects the industries it could win, and many it could not, and charges its allies at the gate.

**6c. Is the US encouraging deployment where it's demanded?** ([05e_deploy_lens.png](05e_deploy_lens.png)) Demand
adequacy (one of the three families of deployment need: growth in electricity demand and in the technology's own
generation under IEA current policies, EV sales-share growth, oil-use growth; the US's percentile among economies within
each technology) against the fence on each technology's deployment equipment (its Assembly basket, all suppliers). The US
ranks in the top 40% of economies (0.6 or more) for nuclear (0.82), wind (0.67), gas (0.65), batteries (0.63) and solar (0.63);
the equipment to deploy all but nuclear faces fences of 28-41% (solar the highest, 41%). Only nuclear (11%) combines strong
demand with a low fence. Electric vehicles rank last of 55 economies (EV share of new-car sales falls from 10% to 8% by 2035
under current policies). The colour is still the engine's choice on all three families: on deployment need as a whole
(adding the target gap and system need) only batteries (0.64) and gas (0.62) reach Accelerate; `posture_lenses.deploy_x:
deployment_need` redraws the chart on that measure. Nuclear's high rank partly reflects that most economies have no nuclear
generation to grow (US nuclear output is flat, 815 to 834 TWh).
*Headline:* Where US demand is growing, the equipment to meet it is taxed.

**Caveats (all three):** tariffs and AD/CVD only (bans, quotas, export controls and minimum prices are in chart 4); one
country's posture engine run (inputs as of 2026-11-04, the same run as chart 5; QC P1); thresholds are the engine's (need 0.67,
value 0.6, deployment 0.6) and the audit's 15% high fence; deployment need is a relative ranking among economies, not a forecast.

**Files:** [05c PNG](05c_secure_lens.png), [05d PNG](05d_compete_lens.png), [05e PNG](05e_deploy_lens.png) (and SVGs);
[data/05c_secure_lens.csv](data/05c_secure_lens.csv), [data/05d_compete_lens.csv](data/05d_compete_lens.csv),
[data/05e_deploy_lens.csv](data/05e_deploy_lens.csv); `scripts/trade_fence_explainer/07_build_posture_lenses.R`.

### 6d — What US trade interventions say they are for (new, 09)

**Question:** What objective does each US trade intervention state, and how does that line up with the three posture lenses?

**Finding:** Of the 38 measures in force on 4 December 2026, 15 state national security (every Section 232 action, the
Russian uranium ban, the DPAS black-mass order, the securities-investment ban), 15 industrial competitiveness (AD/CVD,
the China and Brazil 301 actions) and 8 something else (polysilicon partner caps and administration, the China 301
exclusions extended pending talks, Canada 338 retaliation, the forced-labour 301 action and the Serbian copper withhold
release order). None states affordability or deployment; those aims survive only as carve-outs (supply-availability
exemptions in the forced-labour and Brazil 301 actions, which cover polysilicon and wafers; DOE waivers to the uranium
ban). Section 232 metals reach every technology; competitiveness measures concentrate on solar, wind, grid, oil and gas
and, through the 2024 China 301 increases, batteries and EVs. The Section 232 wind proclamation (no tariff yet) frames
wind itself as a grid and security risk.

**Why it matters for Yards & Fences:** The posture engine asks for Deploy (Accelerate) at battery and gas deployment and
for open gates where the US should build with allies; no instrument in force is built for that purpose, so deployment
relief exists only by exception.

**Suggested article headline:** America's trade fences are justified by security and competitiveness, never by deployment.

**Caveats:** Stated aims are not effects (a security tariff can still protect an industry, and every tariff raises
deployment costs). Section 232 proclamations also name the industrial base (recorded as a secondary aim); the polysilicon
price floors are counted as Security although their own rationale sentences are industrial. Coverage counts a measure
for a technology when it names its products or reaches 1% of a stage's 2024 imports, not by its tariff weight.
Proclamation 11032's relief for downstream users of metals (agricultural equipment, residential HVAC) is not counted: its
text never mentions price or affordability.

**Files:** [09_stated_objectives.png](09_stated_objectives.png), [.svg](09_stated_objectives.svg), `data/09_*.csv`,
`data/reference/trade_fence_explainer/intervention_objectives.csv` (quotes and sources); Datawrapper cHEeM.

### 7a-7c — What explains US tariffs? (new, 10a-10c)

**Question:** Did US tariffs on electro-industrial goods rise more in 2025-26, or do they stand higher now, where
geopolitical conflict, supply-chain vulnerability, industrial competition, market access (reciprocity), deployment need,
the balance of trade or investment leverage predicts?

**Finding:**
- **No explanation passes the strict test.** The test is Holm-adjusted bootstrap and permutation tests, and the result
  must survive dropping China and the most influential partners.
- **What varies is the product.** Which technology x stage a pair belongs to explains 58% of the variation in 2025-26
  increases; which supplier, 9%. Within a product, most of the difference between partners is which HS10 lines they
  ship, not how the US treated them.
- **Reciprocity is suggestive only.** Partners with higher tariffs on US goods saw slightly larger partner-specific
  increases: +1.3 index points per s.d., p 0.04, not significant after Holm.
- **Competition runs the other way.** Partners with a stronger competitive position in a product saw smaller increases:
  −2.5 per s.d.
- **China's wall is old and new.**
  - In 2024 it was already 13.3 points above other partners within products.
  - In 2025-26 it had the largest partner-specific increase (+4.2, from the four-year-review steps).
  - Net of product mix, its total increase was +1.8 within products.

**Suggested article headline:** America's new tariffs follow product lists, not partners' politics, deficits or
investment pledges.

**Caveats:**
- About 21 policy units (supplier explanations) and 35 cells (product explanations). Nulls mean effects above 2-6.5
  index points per s.d. are unlikely, not that there is no effect.
- One cross-section; associations, not motives.
- The statutory rates are rebuilt with three approximate corrections (Section 232 metals, the expired Section 201
  safeguard, China's four-year review).
- The analysis changed twice under independent review.
  - The reciprocity result appeared in R1 ("Supported").
  - It disappeared when China's retaliatory tariffs were counted.
  - It came back weaker on the partner-specific part ("Suggestive", Holm 0.24).
  - The bridge table and `regression/REPORT.md` say why.

**Files:** [10a](10a_tri_variance_explained.png), [10b](10b_tri_explanation_tests.png), [10c](10c_tri_effects.png) (each
also as .svg), `data/10*.csv`, `regression/` (plan, report, every table); Datawrapper EjvLW, GnhuY, CUEYu (unpublished).

### 7d — Which instruments make the differences (new, 10d)

**Question:** If not the six explanations, what does explain the differences in the 2025-26 increases between products
and suppliers?

**Finding:**
- **Section 232 decides which products are taxed.** Without the 2025-26 Section 232 actions, the average added tariff
  falls from 21.5 to 4.4 points for the electric grid and from 7.5 to 0.4 for refining. The spread between products
  shrinks by 84%.
- **Raw materials and fuels stay near zero.** They are outside the Section 232 lists and exempt from the forced-labour
  action.
- **Between suppliers, a common forced-labour baseline is adjusted by deal status.** Partners on the 12.5% default tier
  come out above average; those on the 10% tier or with caps come out below.
- **Three named targets carry their own instruments.** China (the four-year review: 30.0 points added, 19.1 without
  the 2025-26 Section 301 actions), Brazil and Russia.
- **Mexico's and Canada's increases are almost all Section 232.**

**Suggested article headline:** America's 2025-26 tariffs follow legal lists and deals: Section 232 picks the
products, deals set the partners.

**Caveats:** Descriptive, not a test. The forced-labour duty does not stack on Section 232 goods, so the two
counterfactuals are not additive. Which products get Section 232 findings is itself a policy judgement.

**Files:** [10d_instrument_decomposition.png](10d_instrument_decomposition.png), [.svg](10d_instrument_decomposition.svg),
`data/10d_instrument_decomposition.csv`, `regression/instrument_*.csv`, `regression/partner_specific_premia.csv`;
Datawrapper hmhYi (products), EGcyV (suppliers), unpublished.

### 7 — Why trusted partners are getting caught (existing chart 7)

**Question:** Which policies explain the tariff burden on trusted suppliers?

**Finding:** On the 4 December regime the trusted-partner TRI is 34% in wind assembly, 28% solar assembly, 19% grid assembly, 21%
battery refining, 36% oil and 37% gas assembly. Switching off Section 232 (metals, autos, polysilicon) roughly halves it in five of
six cells. Section 338 duties on Canada add a further 6-12 points in wind, solar and grid assembly since September; the coverage is
now verified line by line against HTSUS Revision 23, chapter 99 U.S. note 51(b)(3), and note 51(c) confirms the duty stacks on
Section 232. AD/CVD adds about 7 points in oil and gas assembly; the Section 301 forced-labour duty under 1 point.

**Why it matters for Yards & Fences:** The fences trusted partners face in wind, grid and solar build-out were set for steel,
aluminium and copper, and for a dispute with Canada, not for those industries.

**Suggested article headline:** Steel, aluminium and copper tariffs explain most of what allies pay for clean-energy equipment.

**Caveats:** Counterfactuals, not an additive decomposition. The 338 effect is modelled (it started after the latest Census month).
The statutory rates carry the TRI regression's corrections (Section 232 metals, the expired Section 201 safeguard, China's
four-year review). They cancel in the change to 4 December, so the trusted-partner values are unchanged; only the all-supplier
index without Section 301 (China's steps now come out; battery refining 27.6 to 27.2) and the engine-only columns move. The
"half or more" count is knife-edge: without Section 232 wind, solar and oil assembly fall by 50.6%, 50.5% and 50.02%.

**Files:** [07_why_allies_pay.png](07_why_allies_pay.png), [.svg](07_why_allies_pay.svg), [data/07_why_allies_pay.csv](data/07_why_allies_pay.csv),
[data/reference/trade_fence_explainer/s338_hts_check.csv](../../data/reference/trade_fence_explainer/s338_hts_check.csv).

### 8 — What happens when the fence rises (existing chart 8)

**Question:** Did restrictions suppress imports, substitute domestic production, or shift sourcing?

**Finding:** Solar: crystalline-silicon module imports fell 76% (January-August, $9.6bn in 2024 to $2.3bn in 2026) and moved
twice, from Vietnam, Thailand, Malaysia and Cambodia to Indonesia, Laos and India, and in 2026 (estimated split) to Africa and the
Philippines. US module capacity (not output) rose from 14.5 GW to about 66 GW; cell capacity is about 3 GW. Batteries: between
January-August 2022 and January-August 2026, lithium-ion imports grew from $8.2bn to $11.0bn while imports from China fell from
$5.6bn to $4.3bn, so China's share fell from 68% to 39%. Most of the shift went to Japan (8% to 18%) and Korea (9% to 14%), where
battery output comes mainly from domestic, non-Chinese producers. Malaysia (2% to 7%), Thailand (0% to 3%) and Vietnam (2% to 4%) also gained,
and there most battery-manufacturing FDI has Chinese parents: 14 of 16 projects in Malaysia (70% of disclosed capital), 9 of 12 in
Thailand (95%), 3 of 4 in Vietnam.

**Why it matters for Yards & Fences:** The same family of fences produced rerouting in solar and origin diversification in
batteries; neither is the same as building the missing domestic stages (cells) or diversifying ownership.

**Suggested article headline:** Battery imports diversified away from China by origin more than by ownership.

**Caveats:** Country splits outside the tracker's 30 partners are estimates (labelled "est."; the aggregate decline is exact).
Capacity is nameplate, not production. No evidence of deliberate origin circumvention is claimed. CM-FDI covers projects since
about 2017, not installed capacity, and does not say which plants made these shipments. Panel B compares 2022 with 2026 (the
solar panel and section 2 use 2024): January-August 2022 is before the Inflation Reduction Act and the 2024-26 Section 301
increases on Chinese lithium-ion batteries. The Datawrapper version is a table with an explicit ownership column.

**Files:** [08_trade_response.png](08_trade_response.png), [.svg](08_trade_response.svg), [data/08a_solar_trade_response.csv](data/08a_solar_trade_response.csv),
[data/08b_battery_trade_response.csv](data/08b_battery_trade_response.csv), [data/08b_battery_ownership.csv](data/08b_battery_ownership.csv).

---

### Sidebar — Who gets through the gate (existing chart 3)

All goods, not the electro-industrial basket, with UN-voting blocs that need explaining (Vietnam and Indonesia coercive; India,
Mexico, Malaysia, Thailand nonaligned). China paid an effective 21.9% in June-August 2026; trusted partners 6.2%, more than
nonaligned (4.1%). Best used as a sidebar to section 3. Files: [03_who_gets_through_gate.png](03_who_gets_through_gate.png), `data/03_*.csv`.

### Social — Verdict summary (05b)

Four bars, 12 / 17 / 16 / 1. Files: [05b_verdict_summary.png](05b_verdict_summary.png), `data/05b_verdict_summary.csv`.

### Analysis — Fence change vs coercive dependence (not for publication)

Across 37 producing-stage cells the change in all-supplier TRI (2024 rates to August 2026) and the change in coercive-supplier
share are barely related (correlation -0.07 unweighted, -0.36 weighted by 2024 imports). 19 cells raised the fence by 10 points or
more; only 6 of them also cut the coercive share by 5 points or more, while 13 show little diversification. The relationship is too
weak to support an article claim. Files: [analysis/fence_change_vs_diversification.png](analysis/fence_change_vs_diversification.png),
[data/fence_change_vs_diversification.csv](data/fence_change_vs_diversification.csv).

---

## What the November 25 USTR action changes

On 25 November 2026 USTR made affirmative determinations in 14 of the 16 Section 301 investigations into structural excess
capacity (none for Mexico or Norway) and **proposed** country-specific tariffs: determination -> proposed action -> **not in
force** (comments due 5 January 2027, hearings from 25 January 2027). The package keeps three states apart: observed policy
(August 2026 Census duty), current statutory policy (4 December 2026, unchanged) and the proposals, modelled as separate
scenarios (`proposal_base`: each notice's headline "up to" rate; `proposal_high`: the alternative rate if commitments are judged
unsatisfactory; `proposal_deal`: India 17%, Singapore 10%, Vietnam 20% if they reach agreements). Rules, sources and every
assumption: `R/trade_fence_explainer/ustr_proposal.R`, `ustr_301_excess_capacity_2026-11-25.csv` (rates, netting, exemptions,
dates, agreements, URLs), `ustr_301_excess_capacity_hts.csv` (30,620 annex provisions, parsed from the 14 notices and reconciled
to every code in each annex text) and DATA_GAPS.md rows 28-35.

The design matters more than the headline rates. Five framework partners (EU, Japan, Korea, Switzerland, Taiwan) get 15% "net of
MFN and existing Section 301", an all-in rate that tops up today's forced-labour duty (whose caps are 10% for the EU and Taiwan,
12.5% for Japan, Korea and Switzerland); the others get 18-35% net of existing Section 301 (Vietnam 35%, India 25%, Singapore 20%,
Bangladesh, Cambodia, Indonesia, Malaysia and Thailand 18%). Thirteen notices exempt goods already under the listed Section 232
actions and a common annex of 2,122 HTS provisions (raw materials, supply-disruption goods, insufficient US supply), plus 44-156
economy-specific provisions for seven of them; together these cover 65% of the target economies' 2024 imports (46% annex, 19%
Section 232). **China** is treated differently: 20% net of only the forced-labour duty (so the 2018 and four-year-review Section 301
tariffs stack), no Section 232 carve-out, and the common annex taxed at 10% rather than exempted (Annex A, 41% of China's imports;
the US-China Board of Trade 30-for-30 list, 7.5%, is exempt).

**Does it materially change the headline TRI for trusted partners?** No. On all US goods (duty only) the trusted-supplier index
would go from 14.0% (4 December) to 14.5% (+0.6 points; 15.6% in the high case); nonaligned 12.0% to 13.9%; coercive 24.9% to 37.6%;
China 28.4% to 40.8% (62.6% in the high case); all suppliers 16.3% to 21.3%. Partners without a determination (Mexico, Canada, the
UK, Israel, Australia, Brazil) do not move.

**Which technologies and stages are most affected?** The proposals would add 2 points or more to the all-supplier index in 22 of 37
producing-stage cells: most in battery assembly (+8.3), EV refining (+8.2), coal, EV and nuclear components (+5.7 to +6.0) and battery
and EV extraction (+5.7). Almost all of it falls on China (+8 to +10 points per cell), Vietnam, Indonesia and India. The
trusted-partner index rises by a point or more only in nuclear components (+2.8), nuclear assembly (+2.5), coal components (+2.4) and
solar extraction (+1.2); the median trusted cell moves by 0.02 points. The proposals do not broaden the fence away from today's
Section 232, metals-intensive pattern for allies in this stack: those goods are carved out, and framework partners already pay
close to 15% on most of the rest.

**Which Yards & Fences verdicts change?** None at the 5% (and 10%) open-gate line: 12 aligned, 17 tax trusted partners, 16 fence above
the recommendation, 1 below, exactly as on 4 December. At the 15% line two cells lose alignment (grid extraction, a Watch cell, as its
all-supplier index passes 15%; nuclear components, a Catch Up cell, as the trusted index reaches 15.0%). The high case fixes the one
missing Secure fence (EV refining: graphite and rare earths, as China's 40% rate takes the coercive index over 15%).
`05_ustr_proposal_verdict_counts.csv`, `05_ustr_proposal_verdict_changes.csv` (empty for the base case),
`05_ustr_proposal_verdict_changes_high.csv`.

**How much trusted-partner import value is newly fenced?** In the electro-industrial basket, $11.8bn of $338bn (3.5%) of 2024
trusted-partner imports would newly face a duty, adding 0.1 points on average. Across all goods it is $248bn of $1.32tn (18.7%),
mostly EU goods outside this stack, adding 0.8 points on average. The dollar-weighted audit does not move: 80% of clean-energy and
grid imports from trusted partners sit in cells that tax them, under both regimes (`06_ustr_proposal_dollar_weighted.csv`).

**Does the China/trusted gap widen or narrow?** It widens sharply: from 14 to 26 points on all goods (to 47 in the high case), and
in the electro-industrial cells China's index rises 8-10 points while trusted partners' barely moves. On this measure the proposal is
a sharper China (and coercive-supplier) fence, not a higher floor under allies.

**Does partner identity explain more tariff variation?** Yes, much more. On the 4 December regime the product (technology x stage cell) explains two-thirds of the explained variation in the supplier x product tariff index (Shapley shares: product 67%, supplier 33%; product fixed effects alone R-squared 0.38, supplier 0.19). The proposal's increment reverses this: supplier identity explains 77% (supplier fixed effects alone 0.55 against 0.18 for products; within products, supplier identity explains 61% of the remaining variance), and the tariff level under the proposal is close to an even split (54% product, 46% supplier; 33/67 in the high case). The USTR designation itself (target, rate, framework rule) captures about half of that country effect (within-product partial R-squared 0.30, close to the trusted / nonaligned / coercive grouping's 0.32); the rest is country-specific treatment (China's stacking and Annex A, Vietnam's 35%, India's 25%). With 21 policy units the designation terms are not individually significant under cluster-jackknife errors (USTR target: +1.9 points, p = 0.13; wild cluster bootstrap p = 0.02). The proposition holds only in part. The new layer is country-driven, but it is small (+1.25 points on average across supplier x product pairs; 89% of the variance of the proposal level is today's structure), so the tariff structure as a whole stays mostly product-driven, and much of the country effect is China (a China indicator alone explains 42% of the increment's variance; without China the increment splits 58% product / 42% supplier, against 76/24 for today's level). Fair wording: the proposals would make country-level judgments the main driver of the new tariffs, without yet overturning the product-driven structure of US tariffs (11 of the 21 policy units in the sample are targets; Taiwan is not in it) (`regression/ustr_variance_decomposition.csv`, `ustr_increment_models.csv`, REPORT.md section 8).

**Does it make the US tariff architecture more or less aligned with Yards & Fences?** Within the electro-industrial stack, neither:
the verdicts are unchanged because the allied burden comes from Section 232 (which the proposals leave alone) and the new duties fall
mostly on coercive suppliers whose fences were already high. It is more disciplined than today's regime in two respects that Yards &
Fences would recognise: it does not stack on Section 232, and it exempts raw materials and goods the US cannot source elsewhere. It is
less aligned in others: the gate is drawn by economy, not by technology and stage, so the EU, Japan and Korea are taxed while Canada,
the UK and Mexico are not, whatever they supply; polysilicon derivatives (solar wafers, cells, modules) are not exempt; and the
partner rates hinge on bilateral deals rather than on capability or dependence (`ustr_vs_yards_fences_design.csv`).

**Are the product exemptions consistent with Yards & Fences logic?** Partly. The raw-material and supply-disruption criteria mirror the
deployment and vulnerability tests (Extraction and Refining goods are mostly exempt), and the Section 232 carve-out avoids the
redundant stacking the audit criticises. But the exemptions are economy-wide and product-generic: they do not distinguish a trusted
partner's battery cells from a coercive supplier's, which is the distinction Yards & Fences makes.

**Third-country Chinese investment.** 13 of the 14 determinations cite a "failure to address excess capacity, including
non-market-economy imports and FDI"; Malaysia's and Thailand's notices stress surging inputs from China rather than ownership,
Cambodia's cites incentives for NME-linked capacity, Vietnam's NME FDI and transshipment (`ustr_third_country_china_rationale.csv`).
This supports chart 8's point that origin diversification is not ownership diversification, but the notices treat it as an
economy-wide finding, not as a product-level test.

**Charts.** Chart 1 adds a hollow proposal marker; 4b (`02b_ustr_proposal_delta`) is the delta heatmap (the level map under the
proposal is in the appendix, `02c`: the delta is clearer because the level map looks almost identical to chart 2 where trusted
suppliers dominate); the partner-gate sidebar `03b_ustr_partner_gate` shows who is taxed; `05f_ustr_verdict_shift` and the appendix
`06b_ustr_dollar_weighted` show the audit unchanged; chart 7 adds the proposal as a scenario (0.0-0.3 points in its six cells, so its
title stays: the proposal does not broaden the allied burden there); the timeline adds the 25 November event with a hollow marker;
chart 4 notes the new instrument.

## Five strongest empirical findings

Ranked by the strength and clarity of the evidence, not by fit with Yards & Fences.

1. **Trusted suppliers' tariff burden rose almost six-fold and now matches nonaligned suppliers'.** Trusted TRI 2.1% to 12.3%
   (nonaligned 11.9%); effective rates 6.2% vs 4.1%. Direct measurement on Census duty; reproduces the tracker's published TRI to
   2e-15. (Sections 3, sidebar)
2. **US clean-energy trade is growing, not contracting, while China's share falls across the board.** Clean-energy and grid
   imports +7% (January-August 2026 vs 2024), China's share down in all six technologies, most in batteries (54% to 29%). Census
   data reconciled to the total every month; robust to basket overlaps. (Section 2)
3. **Section 232 metals duties, not China policy, drive the allied burden in clean-energy equipment.** Removing 232 roughly halves
   the trusted-partner index in five of six key cells; the audit's 232 tag finds those lines carry 95-99% of the trusted TRI squared
   in wind, gas, oil and solar assembly and battery refining. (Section 7)
4. **Solar module imports fell 76% and rerouted twice, while US cell-making stayed near 3 GW.** The aggregate decline and the exit
   from the four 2025-order countries are exact Census figures; the 2026 African and Philippine shares are estimates. (Section 8)
5. **In dollars, misalignment covers most clean-energy trade with allies.** 84% of clean-energy and grid imports, and 80% of those
   from trusted partners, sit in cells that tax trusted partners; 12 of 46 cells are aligned at the 5% line (16 at 10%, 25 at 15%).
   Depends on the posture engine and the threshold, but holds under every threshold tested. (Section 6)

**Strongest new findings from the 25 November proposals** (modelled on proposed rates, so weaker evidence than the five above; none of them changes that ranking, because the proposals carve out the Section 232 goods behind findings 3 and 5): (a) the proposals would widen the China/trusted gap from 14 to 26 TRI points while adding only 0.6 to trusted suppliers (0.1 in the electro-industrial basket); (b) they would change no Yards & Fences verdict and no dollar share at the 5% line; (c) the new layer is country-driven (77% of the increment's explained variation is supplier identity, much of it China; 42% without China), though too small to overturn the product-driven structure of the whole; (d) the fence is drawn by economy: the EU, Japan and Korea are taxed, Canada, the UK and Mexico are not.

Also well supported but less central: the deficit sits at assembly and components (section 1); rare-earth and magnet dependence
on China is still about 70% (section 2); battery supplier concentration halved (section 2). Weakly supported and left out: any
link between higher fences and lower coercive dependence (analysis).

## What the trade data change about the story

- **The most important new fact:** US clean-energy trade is being rewired, not shrunk. Imports of clean-energy and grid goods grew
  7% between the two January-August windows, and China's share fell in every technology. The fence story is about who supplies the
  US, not whether it imports.
- **Overall direction: expanding, with one contraction.** Grid (+38%, much of it copper cathodes), wind (+22%), solar and EV baskets
  (+4%) grew; batteries (-4%) and crystalline-silicon modules (-76%) shrank. Total basket imports including fuels were flat (-0.1%).
- **China dependence is genuinely declining in batteries and nuclear:** battery imports from China fell from 54% to 29% of the
  total, nuclear-basket imports from 7% to under 1%. (Hong Kong and Macao cannot be separated in these files, so transshipment
  through them cannot be ruled out.)
- **Dependence is shifting through third countries in solar and graphite:** modules moved from Southeast Asia to Indonesia, Laos and
  India and then to Africa and the Philippines (estimated split); graphite moved from China (66%) to Indonesia (53%). Battery
  assembly imports from Southeast Asia rose from 4% to 14%, where most recent battery FDI has Chinese parents.
- **Supplier concentration fell meaningfully only in batteries and grid** (HHI 0.31 to 0.14 and 0.11 to 0.08); elsewhere it barely
  moved, and it rose in oil and gas (Canada).
- **Alongside major interventions:** the largest shifts coincide with the 2024-26 China 301 increases on batteries and the 2025-26
  solar AD/CVD rounds (see the timeline), but these descriptive charts cannot attribute them, and the fence-change analysis finds no
  consistent link between bigger fences and less coercive dependence.
- **Dependencies that remain:** rare-earth compounds and magnets (about 70% Chinese), EV refining (rare-earth oxides and metals, 71%
  Chinese), battery assembly (China still the largest supplier at 39%), and crystalline-silicon cells (about 3 GW of US capacity).
- **Effect on the audit narrative: it complicates and partly strengthens it.** It strengthens the "taxes trusted partners" point,
  because the trade base those fences sit on is growing and increasingly sourced from allies and Mexico. It complicates any claim
  that the fences are failing on China: China's share is falling almost everywhere. And it weakens a tidy reshoring story: the trade
  data show rerouting and origin diversification more than regionalization or domestic substitution.
