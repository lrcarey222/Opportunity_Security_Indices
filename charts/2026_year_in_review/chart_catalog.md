# Editorial chart catalogue

One entry per visualisation for the 2026 year-in-review Substack. The index table lists every rendered chart (from
its metadata); the family sections that follow give the editorial assessment (what it shows, why it matters, the
most interesting finding, the 2026 link, the 2027 question, data quality, originality, publication suitability,
limitations and recommended headline). Recommendations are based on the empirical results, not the proposed
narrative. All files: `figures/<family>/{white,blue}/<id>.png|svg`, PDF on white, data in `figures/<family>/data/<id>.csv`.

## Recommended chart per family

- **1. Hormuz and the electrification response**: `01B_hormuz_country_acceleration` — EV adoption sped up in Australia, Vietnam, Brazil and Korea after Hormuz, but barely moved globally
- **2. The financial and physical economies of AI**: `02A_ai_common_index` — AI spending and valuations have grown many times faster than US electricity use
- **3. Electricity abundance and national competitiveness**: `03C_capacity_additions` — China is building the electricity economy at a scale no one else approaches
- **4. The emerging architecture of international industrial cooperation**: `04D_announcement_to_delivery` — Trillion-dollar pledges, billion-dollar delivery
- **5. Industrial policy strength, spending and strategic prioritization**: `05B_policy_strength_spending_matrix` — The US pairs big budgets with strong design; China spends where the index sees little need

## 1. Hormuz and the electrification response

13 charts. Index:

| Chart | Version | Title | Principal finding |
|---|---|---|---|
| [`01A_hormuz_china_exports_by_region_analytical`](figures/01_hormuz/white/01A_hormuz_china_exports_by_region_analytical.png) | analytical | China's clean-tech export growth after Hormuz, by destination region | Electric cars to Africa: +282% -> +162%; Electric cars to Asia: +94% -> +64%; Electric cars to Europe: +60% -> +82%; Electric cars to Latin America: +210% -> +94%; Electric cars to Middle East: +140% -> +26%; Electric cars to North America: -76% -> +757%; Electric cars to Oceania: +103% -> +177%; Solar PV to Africa: +71% -> +120%; Solar PV to Asia: +25% -> +6%; Solar PV to Europe: +12% -> +6%; Solar PV to Latin America: -27% -> +14%; Solar PV to Middle East: +22% -> -1%; Solar PV to North America: +45% -> +274%; Solar PV to Oceania: +8% -> +47% |
| [`01A_hormuz_electrification_response`](figures/01_hormuz/white/01A_hormuz_electrification_response.png) | publication | Fuel prices spiked after Hormuz; EV shares kept climbing in most markets and China's EV and battery exports hit records | Brent averaged $67/bbl in Dec 2025-Feb 2026 and peaked at a monthly average of $124; European gas rose from $10.9 to $28.6/MMBtu. EV shares in Oct 2026: China 44.9% (Feb 2026) -> 67.6%, EU 27.9% -> 40.4%, Japan 3.2% -> 6.2%, Korea 30.2% -> 26.4%, India 4.2% -> 7.5%, US 5.9% -> 7.6%. China's exports Mar-Oct 2026 vs a year earlier: EVs +81%, Li-ion batteries +43%, solar +17%. |
| [`01A_hormuz_electrification_response_analytical`](figures/01_hormuz/white/01A_hormuz_electrification_response_analytical.png) | analytical | Analytical view: the 2026 shock in physical units and EV shares in 16 markets since 2022 | China's EV share rose from 44.9% in Feb 2026 to 67.6% in Oct 2026 while its EV sales fell year on year in 8 of the 8 months after February: combustion sales fell faster. World excl. China EV share: 12.9% -> 19.4%. |
| [`01A_hormuz_electrification_response_ev`](figures/01_hormuz/white/01A_hormuz_electrification_response_ev.png) | publication | Outside China, EV sales grew faster after Hormuz; in China, combustion sales collapsed | EV sales Mar-Aug 2026 vs a year earlier: World excl. China +28% (Sep 2025-Feb 2026: +23%); China -9% (before: -0%). |
| [`01B_hormuz_country_acceleration`](figures/01_hormuz/white/01B_hormuz_country_acceleration.png) | publication **(recommended)** | EV adoption sped up in Australia, Vietnam, Brazil and Korea after Hormuz, but barely moved globally | World: +2.0 pp YoY before vs +2.3 pp after (acceleration +0.3 pp); World excl. China +0.8 pp. Largest accelerations: Australia +12.0, Vietnam +8.1, Brazil +5.9, Korea +4.4. Reversals: Türkiye -7.9, Thailand -6.6, Indonesia -5.4, Malaysia -0.4. |
| [`01B_hormuz_country_acceleration_3m`](figures/01_hormuz/white/01B_hormuz_country_acceleration_3m.png) | analytical | EV acceleration after Hormuz, three-month comparison windows | World: +0.7 pp YoY before vs +2.1 pp after (acceleration +1.4 pp); World excl. China +1.1 pp. Largest accelerations: Vietnam +19.7, Australia +7.5, Korea +4.6, UK +4.1. Reversals: Thailand -13.8, Indonesia -12.4, Türkiye -2.4, Malaysia -2.2. |
| [`01B_hormuz_country_acceleration_8m`](figures/01_hormuz/white/01B_hormuz_country_acceleration_8m.png) | analytical | EV acceleration after Hormuz, eight-month comparison windows | World: +2.2 pp YoY before vs +2.5 pp after (acceleration +0.3 pp); World excl. China +1.0 pp. Largest accelerations: Australia +13.2, Brazil +6.6, Vietnam +5.3, China +4.9. Reversals: Türkiye -8.5, Thailand -4.3, Indonesia -2.9, US -1.2. |
| [`01B_hormuz_country_acceleration_analytical`](figures/01_hormuz/white/01B_hormuz_country_acceleration_analytical.png) | analytical | The sign of the EV response is stable across windows for most markets; a linear trend flatters Europe | Signs agree across all five specifications (3/6/8-month windows, trend Mar-Aug and Mar-Oct) for 11 of 17 large markets (sensitivity_ranking.csv). EU: +0.3 pp (6-month YoY) vs +5.2 pp (trend). |
| [`01C_hormuz_china_ev_exports_vs_sales`](figures/01_hormuz/white/01C_hormuz_china_ev_exports_vs_sales.png) | publication | Where EV sales grew fastest after Hormuz, Chinese EV exports grew fastest too | Spearman correlation 0.63 across 24 markets between EV-sales growth and growth in Chinese EV-car exports. China's EV car exports to all destinations rose +81% in Mar-Oct 2026 YoY. |
| [`01C_hormuz_exposure_response`](figures/01_hormuz/white/01C_hormuz_exposure_response.png) | publication | More oil-import-dependent economies did not electrify faster after Hormuz | No meaningful relationship: Spearman -0.04, Pearson -0.08 (n = 25). Across 4 exposure definitions x 5 response measures, unweighted Spearman correlations range -0.07 to 0.22 (sensitivity_correlations.csv). Brazil and Colombia (net oil exporters) accelerated as much as Japan and Korea. |
| [`01C_hormuz_exposure_response_hormuz_route`](figures/01_hormuz/white/01C_hormuz_exposure_response_hormuz_route.png) | analytical | Direct exposure to Gulf supply does not predict the EV response either | No meaningful relationship: Spearman -0.06, Pearson -0.02 (n = 25). Across 4 exposure definitions x 5 response measures, unweighted Spearman correlations range -0.07 to 0.22 (sensitivity_correlations.csv). Brazil and Colombia (net oil exporters) accelerated as much as Japan and Korea. |
| [`01D_hormuz_crisis_comparison`](figures/01_hormuz/white/01D_hormuz_crisis_comparison.png) | publication | The 2026 oil shock was bigger than 2022's, and EV-share gains sped up after it rather than slowing | Brent peak index 193 (2026) vs 152 (2022); European gas 270 vs 227. Mean YoY EV-share gain, months -6..-1 -> 1..8: World excl. China 2022 +4.0 -> +2.1 pp, 2026 +2.7 -> +3.5 pp; EU big four 2022 +8.2 -> +1.6, 2026 +8.3 -> +9.8; China 2022 +12.5 -> +13.5, 2026 +4.0 -> +8.9. |
| [`01D_hormuz_crisis_comparison_analytical`](figures/01_hormuz/white/01D_hormuz_crisis_comparison_analytical.png) | analytical | In most markets EV-share growth slowed after the 2022 shock but sped up after 2026's | World: 2022 -1.1, 2026 +0.0; World excl. China: 2022 -1.9, 2026 +0.8; China: 2022 +1.0, 2026 +4.9; EU big four: 2022 -6.7, 2026 +1.6; UK: 2022 -7.3, 2026 +2.5; US: 2022 -0.5, 2026 -1.1; Japan: 2022 +0.9, 2026 +2.3; Korea: 2022 -0.8, 2026 +5.4; India: 2022 +0.2, 2026 +0.4 |

### Chart catalogue

Recommended chart for the family: **01B_hormuz_country_acceleration** (most direct, seasonality-robust test; result
holds across windows for most markets). 01A is the strongest overview but is tall and contains a proxy panel.

**01A_hormuz_electrification_response** (primary, publication)
- Shows: A. Brent, European gas (TTF-based IMF price), Japan LNG import price and US gasoline indexed to Dec 2025-Feb
  2026 = 100 with verified event lines; B. BEV and PHEV share of new car sales in China, EU, US, Japan, Korea, India,
  Southeast Asia (5), Australia; C. China's monthly export value of EVs, Li-ion batteries and solar PV.
- Why it matters: one time axis for shock and response. Finding: EV shares rose in 7 of 8 markets between Feb and Oct
  2026; China's EV and battery exports hit series records ($11.0bn, $11.2bn in Sep 2026).
- 2026 link: 28 Feb onset, 8 Apr ceasefire, 8 Jul truce collapse, Sep tanker war. 2027 question: do gains hold if oil falls below $80?
- Data quality: high (A, B), medium (C proxy). Originality: medium-high. Suitability: medium-high (tall, 10.7 in).
- Limitations: Japan LNG is an oil-indexed contract price, not spot JKM; panel C is shipments by value.
- Headline: "Fuel prices spiked after Hormuz; EV shares kept climbing in most markets and China's EV and battery exports hit records".
  Subhead: "Energy prices, plug-in shares of new car sales and China's clean-tech exports, Jan 2024 to latest month".

**01A_hormuz_electrification_response_ev** (EV-focused alternative, publication)
- Panel C replaced by EV vs combustion sales growth (rolling 3 months, YoY) for China and World excl. China.
- Finding: World excl. China EV sales +28% YoY in Mar-Aug 2026 (vs +23% before); China -9% (vs 0%).
- Headline: "Outside China, EV sales grew faster after Hormuz; in China, combustion sales collapsed". Data quality high.

**01A_hormuz_electrification_response_analytical** (analytical): prices in physical units since 2022, 16 EV markets,
EV vs other sales growth in China, World excl. China, EU, US.

**01A_hormuz_china_exports_by_region_analytical** (analytical): China's export value growth by destination region and
technology (EVs, Li-ion, solar, heat pumps), Sep 2025-Feb 2026 vs Mar-Oct 2026, each YoY. EV exports accelerated only
to Oceania (+103% -> +177%), Europe (+60% -> +82%) and North America (tiny base); slowed elsewhere. Solar to Africa
+71% -> +120%. Heat pumps to Europe accelerated (about +50% -> +95%). Suitability: analytical.

**01B_hormuz_country_acceleration** (publication, RECOMMENDED)
- Shows: per market, YoY change in EV share in Sep 2025-Feb 2026 (circle) and Mar-Aug 2026 (arrow head); right column
  = acceleration (pp).
- Finding: Australia +12.0, Vietnam +8.1, Brazil +5.9, Korea +4.4, China +4.0 (policy-confounded); World +0.3, World
  excl. China +0.8; Türkiye -7.9, Thailand -6.6, Indonesia -5.4.
- Why: seasonality-robust (YoY, whole LNY periods), within-country comparison removes definitional differences.
- 2027: do Australia, Korea, Vietnam and Japan keep their gains when prices normalise? Data quality high; originality
  high; suitability high.
- Limitations: coincident policy changes (flagged for US and China), model launches.
- Headline: "EV adoption sped up in Australia, Vietnam, Brazil and Korea after Hormuz, but barely moved globally".
  Subhead: "Change in EV share of new car sales vs the same months a year earlier, six months before and after 28 Feb 2026".

**01B_hormuz_country_acceleration_3m / _8m** (variants): Dec-Feb vs Mar-May; Jul-Feb vs Mar-Oct. Vietnam +19.7 and
Thailand -13.8 in the 3-month version are driven by monthly volatility; the 8-month ranking is close to the 6-month one.

**01B_hormuz_country_acceleration_analytical**: four specifications side by side (3/6/8-month windows and deviation from
a seasonal linear trend fitted Jan 2023-Feb 2026). Signs agree across all specifications for most large markets; the
linear-trend method gives the EU +5.2 pp vs +0.3 pp for the YoY method because EU adoption was curving upward in 2025.

**01C_hormuz_exposure_response** (publication, supporting)
- Shows: net oil import dependence (2024, EI Statistical Review via OWID) vs 6-month acceleration; bubble = 2025 car
  sales; colour = region. EU as one point; 26 economies.
- Finding: no relationship (Spearman -0.04, Pearson -0.08, n = 25). Exporters Brazil and Colombia accelerated as much
  as Japan and Korea. Car-market-weighted Pearson on the post-shock YoY change is 0.60, but that is driven by China
  (high dependence, share gain from the combustion collapse) and the US (exporter, credit expiry).
- Headline: "More oil-import-dependent economies did not electrify faster after Hormuz". Data quality medium; originality high.

**01C_hormuz_exposure_response_hormuz_route** (variant): x = share of oil+gas consumption met by imports declared as
from the seven Gulf producers inside the strait (UN Comtrade 2024 values). Japan 58%, India 54%, Korea 53%, Thailand
31%, China 21% (understated: relabelled Iranian crude), EU 11%. Spearman -0.06. Misses indirect exposure via Asian
refineries (Australia ~1% direct).

**01C_hormuz_china_ev_exports_vs_sales** (publication variant): destination EV sales growth (units) vs growth of
China's EV-car exports to it (USD), Mar-Oct 2026 YoY. Rank correlation 0.63 (n = 24); Australia (EV sales +147%,
Chinese EV exports +173%), Brazil, Colombia, New Zealand, Ecuador lie along the equal-growth line; Türkiye and Ukraine
fell on both. Headline: "Where EV sales grew fastest after Hormuz, Chinese EV exports grew fastest too". Data quality
medium (value vs units, export timing leads registrations); originality high; suitability medium-high. This is the
best evidence on whether new demand benefited Chinese manufacturers: yes, wherever it grew fast, except in markets
with tariff walls.

**01D_hormuz_crisis_comparison** (publication)
- Shows: Brent and European gas indexed to 3 months before onset, and YoY EV-share change for World excl. China, China,
  EU big four, US, aligned on February 2022 and February 2026 (months -6..+9).
- Finding: 2026 Brent peak index 193 vs 152; EV-share gains slowed after the 2022 onset (World excl. China 4.0 -> 2.1 pp,
  EU big four 8.2 -> 1.6 pp) but sped up after 2026 (World excl. China 2.7 -> 3.5 pp, EU big four 8.3 -> 9.8 pp).
- Limitations: two episodes; 2022 was a gas shock with chip shortages and followed Europe's 2021 subsidy boom.
- Headline: "The 2026 oil shock was bigger than 2022's, and EV-share gains sped up after it rather than slowing".

**01D_hormuz_crisis_comparison_analytical**: acceleration 2022 vs 2026 for nine markets (World, World excl. China,
China, EU4, UK, US, Japan, Korea, India).



## 2. The financial and physical economies of AI

12 charts. Index:

| Chart | Version | Title | Principal finding |
|---|---|---|---|
| [`02A_ai_common_index`](figures/02_ai/white/02A_ai_common_index.png) | publication **(recommended)** | AI spending and valuations have grown many times faster than US electricity use | Since 2022, US data-centre construction spending rose to 711 (2022 = 100; 2026Q3), hyperscaler capex to 407 and semiconductor stocks to 410, while US electricity sales reached 106 and generating capacity 114. |
| [`02A_ai_common_index_analytical`](figures/02_ai/white/02A_ai_common_index_analytical.png) | analytical | The full set: every AI-economy indicator we tracked, 2022 = 100 | Largest gains: data-centre construction 711, hyperscaler capex 407, chip stocks 410; smallest: US dispatchable capacity 99, US generation 108, peak demand 103. |
| [`02A_ai_common_index_sensitivity`](figures/02_ai/white/02A_ai_common_index_sensitivity.png) | analytical | The base period reshuffles the leaders, not the gap between AI spending and the grid | Data-centre construction, hyperscaler capex and chip stocks stay between 344 and 816 under every specification, against 106-146 for the electricity series. A Q1-2022 base puts capex (453) above chip stocks (344) and Virginia commercial sales (146) above chip-equipment sales (142). CPI deflation lowers USD series by about 12%. Finance-lease assets move the MSFT+AMZN capex index from 397 to 408. |
| [`02B_ai_small_multiples`](figures/02_ai/white/02B_ai_small_multiples.png) | publication | Three economies of AI: markets and investment have outrun electricity | Electricity indicators rose 6-30% since 2022 vs 37-611% for investment and 86-310% for equities (latest quarter). |
| [`02B_ai_small_multiples_free`](figures/02_ai/white/02B_ai_small_multiples_free.png) | analytical | On its own scale, US electricity demand is growing again | Electricity indicators rose 6-30% since 2022 vs 37-611% for investment and 86-310% for equities (latest quarter). |
| [`02B_ai_small_multiples_log`](figures/02_ai/white/02B_ai_small_multiples_log.png) | publication | Growth rates compared: electricity grows a few percent a year, AI investment tens of percent | Electricity indicators rose 6-30% since 2022 vs 37-611% for investment and 86-310% for equities (latest quarter). |
| [`02C_ai_country_race`](figures/02_ai/white/02C_ai_country_race.png) | publication | Korea's chip boom, China's power growth: the AI build-out differs by economy | Latest vs 2022 = 100. Tech stocks: Korea 584, Japan 220, US 286, China 103, Europe 191. Chip equipment installed: Korea 140, North America 114, Japan 111, China 179, Europe 55. Electricity demand: China 123, US 107, Korea 100, EU 101, Japan 97. |
| [`02C_ai_country_race_by_indicator`](figures/02_ai/white/02C_ai_country_race_by_indicator.png) | publication | The AI build-out across economies, indicator by indicator | Latest vs 2022 = 100. Tech stocks: Korea 584, Japan 220, US 286, China 103, Europe 191. Chip equipment installed: Korea 140, North America 114, Japan 111, China 179, Europe 55. Electricity demand: China 123, US 107, Korea 100, EU 101, Japan 97. |
| [`02C_ai_datacentre_electricity_regions`](figures/02_ai/white/02C_ai_datacentre_electricity_regions.png) | analytical | US data centres use about twice China's electricity and three times Europe's | US 154 -> 224 TWh (2023-25), China 84 -> 117, Europe 66 -> 72; IEA Base Case 2030: US 426, China 277, Europe 114. |
| [`02D_ai_datacentres_vs_supply`](figures/02_ai/white/02D_ai_datacentres_vs_supply.png) | publication | So far, new US supply has outpaced data-centre demand growth | 2023-2025: US data-centre use rose about 70 TWh (IEA estimate) while total demand rose 259 TWh and solar plus wind generation 193 TWh (dispatchable sources +73 TWh). Capacity entering service: 43.4 GW in 2023, 50.5 GW in 2024, 56.7 GW in 2025, mostly solar and batteries. |
| [`02D_ai_datacentres_vs_supply_scenarios`](figures/02_ai/white/02D_ai_datacentres_vs_supply_scenarios.png) | publication | On LBNL's central path, data centres alone would add as much demand as IEA expects for the whole US | LBNL's reference path adds 413 TWh of data-centre demand 2025-2030, about as much as IEA's forecast for all US demand growth (+426 TWh); IEA's own data-centre Base Case adds 202 TWh. Developers report 93 GW planned for 2027 and 73 GW for 2028 (26% of 2027-30 plans under construction). |
| [`02D_ai_regional_balance`](figures/02_ai/white/02D_ai_regional_balance.png) | publication | Texas built generation to match its demand surge; in the Mid-Atlantic, demand outgrew local supply | Over the four years to Nov 2026, Texas (ERCOT) demand rose 82 TWh and in-region generation 83 TWh; the Mid-Atlantic (PJM) region's demand rose 63 TWh but generation 55 TWh. Virginia led commercial-sales growth (+23.1 TWh, 12 months to Sep 2026 vs four years earlier). |

### Chart catalogue

Every chart is in `figures/02_ai/{white,blue}/<id>.{png,svg}` (plus a .pdf of the white version), with its data in
`figures/02_ai/data/<id>.csv` and its metadata in `figures/02_ai/meta/<id>.json`.

#### 02A_ai_common_index (primary) - RECOMMENDED

- **What it shows:** eight series indexed to 2022 = 100, quarterly from 2022Q1 to 2026Q3, colour-coded by category.
  - Financial (orange): SOX, S&P 500.
  - Investment (blue): Big-4 hyperscaler capex (T4Q), US data-centre construction, world chip-equipment billings (T4Q).
  - Electricity (green): US retail sales (T12M), Virginia commercial sales (T12M), US generating capacity.
- **Why it matters:** it shows on one picture how the money layers of the AI stack have run away from the energy layer.
- **Finding:** data-centre construction 711, SOX 410, hyperscaler capex 407, S&P 500 186, chip equipment 137,
  Virginia commercial sales 130, US capacity 114, US electricity sales 106.
- **2026 link:** Huang's "five-layer cake" (Davos, Jan 2026) is marked on the chart.
- **2027 question:** does US demand growth accelerate as the 2025-26 construction wave is energised?
- **Data quality:** high (official statistics and SEC filings; SEMI hand-entered from SEAJ tables).
- **Originality:** medium-high.
- **Suitability:** high.
- **Limitations:**
  - Mixes prices, flows and stocks.
  - Capex is not AI-specific.
  - Chip equipment runs only to 2026Q2.
- **Why recommended:** the gap is robust to base period and deflation. The like-for-like checks (2D) are needed
  alongside it so readers do not infer a shortage.
- **Headline:** "AI spending and valuations have grown many times faster than US electricity use".
- **Subtitle:** Index 2022 = 100.

#### 02A_ai_common_index_analytical (variant)

- **What it shows:** all 19 series in three stacked panels on a common log axis. It adds:
  - Nasdaq-100 and the Nasdaq CTA AI index
  - hyperscaler capex plus Oracle
  - chip/electronics factory construction and all manufacturing construction
  - commercial sales in 10 data-centre states
  - US generation (Ember), US peak demand, US dispatchable capacity, electric-power construction
- **Finding:** manufacturing construction peaked in 2024 and is falling; dispatchable capacity is 99 and peak demand 103.
- **Use:** analytical only.

#### 02A_ai_common_index_sensitivity (variant)

- **What it shows:** dot plot of each publication series under three specifications: 2022-average base, Q1-2022 base,
  and CPI-deflated.
- **Finding:**
  - The investment and finance leaders stay between 344 and 816 under every specification, while the electricity
    series stay between 106 and 146.
  - The leaders reshuffle: with a Q1-2022 base, capex rises above SOX.
  - CPI deflation (+14% since 2022) lowers USD series by about 13%.
- **Use:** analytical.

#### 02B_ai_small_multiples, 02B_ai_small_multiples_log, 02B_ai_small_multiples_free (variants)

- **What they show:** the 2A series split into three panels: financial, investment and electricity.
  - **Shared linear axis (publication):** the electricity panel is visibly flat.
  - **Shared log axis (publication):** compares growth rates. Electricity grows a few percent a year, investment tens
    of percent.
  - **Independent axes (analytical):** shows that US electricity sales and capacity are rising steadily. Each panel has
    its own scale, so it needs a clear label.
- **Suitability:** high for the shared and log versions; medium for the free-axis version (risk of misreading).
- **Headline (shared):** "Three economies of AI: markets and investment have outrun electricity".

#### 02C_ai_country_race (primary 2C) and 02C_ai_country_race_by_indicator (variant)

- **What they show:** three comparable indicators for each economy (US, China, Japan, Korea, EU/Europe), 2022 = 100,
  log scale:
  - Nasdaq ICB Technology index (USD, price return)
  - SEMI equipment billings by installation location (T4Q)
  - Ember electricity demand (T12M)
- **Finding (latest):**

  | Indicator | Korea | US / North America | Japan | China | EU / Europe |
  |---|---|---|---|---|---|
  | Tech stocks | 584 | 286 | 220 | 103 | 191 |
  | Chip equipment installed | 140 | 114 | 111 | 179 | 55 |
  | Electricity demand | 100 | 107 | 97 | 123 | 101 |

- **Why it matters:** it separates where chips are *made* (equipment located in-country) from who *owns* the firms
  (equities). AI-related physical investment is concentrated in East Asia (plus Taiwan, at $31.5bn in 2025). Only China
  shows fast electricity growth, and that is driven by electrification broadly, not AI.
- **Not forced:** there is no comparable country data on AI/data-centre investment or data-centre electricity for Japan
  or Korea. The IEA does not break them out.
- **Data quality:** medium-high.
- **Originality:** high.
- **Suitability:** medium-high. The by-indicator version reads more easily.
- **Headline:** "Korea's chip boom, China's power growth: the AI build-out differs by economy".
- **Limitations:**
  - "US" uses the SEMI North America region.
  - "EU" uses SEMI Europe and the Nasdaq Europe Technology index (includes UK and Switzerland).
  - USD indices include currency moves (yen weakness depresses Japan).

#### 02C_ai_datacentre_electricity_regions (variant)

- **What it shows:** IEA estimates of data-centre electricity use, filled for 2023-25 and hollow for the 2030 Base Case.
- **Finding:**
  - US: 154 to 224 TWh, reaching 426 in 2030.
  - China: 84 to 117 TWh, reaching 277.
  - Europe: 66 to 72 TWh, reaching 114.
- **Data quality:** medium (modelled estimates).
- **Licence:** IEA Annex A is CC BY-NC-SA 4.0.
- **Suitability:** medium.

#### 02D_ai_datacentres_vs_supply (primary 2D, historical)

- **What it shows:**
  - Panel A (TWh): change from 2023 to 2025 in US data-centre use (IEA), total demand (Ember), and generation by source.
  - Panel B (GW): capacity entering service by technology, 2018 to Jan-Oct 2026 (EIA-860M).
- **Finding:** +70 TWh for data centres against +259 TWh demand and +266 TWh generation (solar +150, coal +62, wind
  +43). Additions were 43, 51 and 57 GW in 2023-25, mostly solar and batteries.
- **Why it matters:** this is the like-for-like test the 2A index cannot give.
- **2027 question:** can firm additions keep up if data-centre load follows LBNL's path?
- **Data quality:** medium-high.
- **Originality:** medium.
- **Suitability:** high.
- **Headline:** "So far, new US supply has outpaced data-centre demand growth".
- **Limitations:**
  - Data-centre TWh are modelled, and LBNL's estimates differ.
  - It covers 2023-2025 only, because there is no 2022 IEA estimate.

#### 02D_ai_datacentres_vs_supply_scenarios (variant)

- **What it shows:**
  - Panel A: LBNL history (solid), the LBNL reference path (dashed) with its compounded-uncertainty band, IEA estimates
    (dots) and the IEA 2030 Base Case (hollow).
  - Panel B: projected growth from 2025 to 2030 in TWh.
  - Panel C: capacity observed 2023-26 against EIA-860M developer plans for 2026-2030 (faded).
- **Finding:**
  - LBNL reference: +413 TWh (2025-30). IEA data-centre Base Case: +202 TWh. IEA forecast for all US demand:
    +426 TWh.
  - Plans: 92.6 GW for 2027 (53% under construction) and 73.3 GW for 2028 (12%). Across 2027-30, 26% of planned GW
    is under construction.
- **Data quality:** medium (projections and digitized LBNL values).
- **Headline:** "On LBNL's central path, data centres alone would add as much demand as IEA expects for the whole US".
- **Limitations:**
  - Plans are not commitments, and later years are under-reported.
  - The IEA total-demand forecast (Feb 2026) predates its Apr 2026 data-centre case.

#### 02D_ai_regional_balance (variant)

- **What it shows:**
  - Panel A: for each of the 13 EIA-930 regions, the change in annual demand against the change in in-region net
    generation. The window is the 12 months to Nov 2026 against the 12 months to Nov 2022.
  - Panel B: the 10 states with the largest growth in commercial-sector sales.
- **Finding:**
  - Texas: demand +82 TWh, generation +83 TWh.
  - Mid-Atlantic (PJM): demand +63 TWh, generation +55 TWh.
  - Northwest: demand +20 TWh, generation +8 TWh.
  - California: demand +12 TWh, generation +3 TWh.
  - Commercial sales growth: TX +27.5 TWh, VA +23.1, OH +18.2, OR +12.4, GA +11.6, AZ +10.4.
  - The Lower 48 as a whole: demand +303 TWh, generation +317 TWh.
- **Originality:** high.
- **Data quality:** medium-high (operational data; some 12-month windows have 364 days).
- **Headline:** "Texas built generation to match its demand surge; in the Mid-Atlantic, demand outgrew local supply".
- **Limitation:** regions trade power, so a gap is a change in net imports, not unserved load.



## 3. Electricity abundance and national competitiveness

15 charts. Index:

| Chart | Version | Title | Principal finding |
|---|---|---|---|
| [`03A_electricity_divergence`](figures/03_abundance/white/03A_electricity_divergence.png) | publication | China built an electricity economy while most rich economies plateaued | Generation per person rose 7.0x in China (1.1 to 7.5 MWh, 2000-2025); China overtook the EU (6.2 MWh in the latest year) in 2022. India rose 2.6x. It fell in the US (13.5 to 13.2), the EU and Japan. Real industrial electricity prices (2017-19 = 100) stood at EU 130 (2025), Japan (FY) 125 (2024), Korea 146 (2025), US 98 (2025) in the latest year. |
| [`03A_electricity_divergence_analytical`](figures/03_abundance/white/03A_electricity_divergence_analytical.png) | analytical | Consumption, industrial electrification and price levels behind the divergence | Industrial electricity shares: US 26%, China 35%, EU 33%, Japan 37%, Korea 47%, India 19%, Australia 31%, Canada 35% (latest). At market FX the US paid $81/MWh in 2024 vs EU $181, Japan $173, Korea $123. |
| [`03B_abundance_arrows`](figures/03_abundance/white/03B_abundance_arrows.png) | publication | Since 2015, real industrial power got dearer in Korea, Japan and the EU and cheaper in the US | US: 12.7->12.9 MWh/person, $89->$81/MWh (real 2024); EU: 6.5->6.2 MWh/person, $141->$181/MWh (real 2024); Japan (FY): 8.1->8.2 MWh/person, $139->$173/MWh (real 2024); Korea: 10.7->12.1 MWh/person, $93->$123/MWh (real 2024) |
| [`03B_abundance_eu_members`](figures/03_abundance/white/03B_abundance_eu_members.png) | analytical | Within Europe, more electricity per person does not buy cheaper industrial power | Spearman rank correlation -0.28 (n = 31): high-generation Nordic states are cheap, but Germany, Italy and Ireland are expensive at moderate generation; abundance alone does not determine price. |
| [`03B_abundance_geography`](figures/03_abundance/white/03B_abundance_geography.png) | publication | The US pairs abundant electricity with the cheapest industrial power among major peers | In 2024 the US combined the highest generation per person among economies with comparable industrial price data (12.9 MWh) with the cheapest industrial power ($81/MWh), against Korea $123, Japan $173 (FY) and the EU $181 (band ID, excl. VAT); China and India lack comparable official industrial price series. |
| [`03B_abundance_geography_latest`](figures/03_abundance/white/03B_abundance_geography_latest.png) | analytical | Latest data: the ranking of industrial power prices is unchanged | US 2025: 13.2 MWh/person, $85/MWh; EU 2025: 6.2 MWh/person, $183/MWh; Japan FY2024: 8.2 MWh/person, $173/MWh; Korea 2025: 12.1 MWh/person, $128/MWh |
| [`03B_abundance_sensitivities`](figures/03_abundance/white/03B_abundance_sensitivities.png) | analytical | Alternative specifications: the US stays among the cheapest; the abundance-price link stays weak | Base: generation per person vs USD price: rho -0.28, US price rank 2 of 31; A. Supply growth vs price: rho 0.03, US price rank 2 of 31; B. Supply relative to industry vs price: rho -0.34, US price rank 2 of 30; C. Electricity-to-gas price ratio: rho -0.15, US price rank 26 of 26; D. Price at purchasing-power parity: rho -0.42, US price rank 1 of 30 |
| [`03C_capacity_additions`](figures/03_abundance/white/03C_capacity_additions.png) | publication **(recommended)** | China is building the electricity economy at a scale no one else approaches | China added a net 1,474 GW of generating capacity 2021-2025, 11.5x the US (128 GW) and 2.3x the other nine economies shown combined (640 GW). Relative to 2021 system size the fastest builders were China (+65%), Brazil (+35%), India (+28%). |
| [`03C_capacity_additions_per_capita`](figures/03_abundance/white/03C_capacity_additions_per_capita.png) | analytical | Per person, China and Australia built fastest | Net capacity added per person 2021-latest: China +1,048 W, Australia +745 W, EU +543 W, Korea +488 W, US +375 W, Brazil +318 W, Canada +216 W, Japan +109 W, Vietnam (to 2024) +104 W, India +82 W. |
| [`03C_generation_growth`](figures/03_abundance/white/03C_generation_growth.png) | publication | Energy, not just capacity: where the new electricity came from | Annual generation grew 2,010 TWh in China between 2021 and 2025 vs 366 TWh in the US; relative to 2021 output the fastest growth was Vietnam (+29%), India (+24%), China (+24%). |
| [`03D_elec_gas_ratio`](figures/03_abundance/white/03D_elec_gas_ratio.png) | publication | Gas, not electricity, still sets the terms of industrial electrification | Industrial electricity cost 5.2x gas per kWh in the US and 2.6x in the EU in 2025 (US 5.3x, EU 3.2x in 2019). Across the EU members and the US, a lower 2022-24 ratio goes with a higher industrial electricity share (Spearman -0.33; -0.17 for total final consumption). |
| [`03D_ratio_tax_sensitivity`](figures/03_abundance/white/03D_ratio_tax_sensitivity.png) | analytical | Taxes and levies tilt the ratio against electricity in several member states | Germany 2025: Excl. VAT (headline) 2.7, Excl. all taxes 2.9, All taxes incl. 2.8; Spain 2025: Excl. VAT (headline) 2.4, Excl. all taxes 2.3, All taxes incl. 2.4; EU 2025: Excl. VAT (headline) 2.6, Excl. all taxes 2.6, All taxes incl. 2.6; France 2025: Excl. VAT (headline) 1.9, Excl. all taxes 2.0, All taxes incl. 1.9; Italy 2025: Excl. VAT (headline) 3.5, Excl. all taxes 3.0, All taxes incl. 3.5; Netherlands 2025: Excl. VAT (headline) 2.4, Excl. all taxes 3.5, All taxes incl. 2.4; Poland 2025: Excl. VAT (headline) 2.6, Excl. all taxes 1.7, All taxes incl. 2.6; Sweden 2025: Excl. VAT (headline) 0.8, Excl. all taxes 1.2, All taxes incl. 0.8 |
| [`03E_industrial_demand`](figures/03_abundance/white/03E_industrial_demand.png) | publication | Industrial output and industrial electricity use have decoupled outside Asia's emerging economies | US MVA +1.6%/yr vs industrial electricity +0.5%/yr; China MVA +4.9%/yr vs industrial electricity +5.0%/yr; EU MVA +1.5%/yr vs industrial electricity -1.0%/yr; Japan MVA +0.3%/yr vs industrial electricity -0.9%/yr; Korea MVA +2.5%/yr vs industrial electricity +0.8%/yr; India MVA +5.6%/yr vs industrial electricity +5.1%/yr; Australia MVA +0.1%/yr vs industrial electricity +0.1%/yr; Canada MVA +0.1%/yr vs industrial electricity +0.3%/yr |
| [`03E_industrial_intensity`](figures/03_abundance/white/03E_industrial_intensity.png) | analytical | Industrial electricity intensity: falling almost everywhere except where industry is getting heavier | US 0.47->0.35; China 1.11->1.01; EU 0.55->0.35; Japan 0.49->0.34; Korea 0.67->0.52; India 1.41->1.23; Australia 0.85->0.94; Canada 1.12->1.12 |
| [`03E_industry_scatter`](figures/03_abundance/white/03E_industry_scatter.png) | publication | Where factories grew fastest, industrial electricity use grew with them | Spearman 0.74 across 21 economies (2015-24); US (1.6%, 0.5%), China (4.9%, 5.0%), EU (1.5%, -1.0%), Japan (0.3%, -0.9%), Korea (2.5%, 0.8%), India (5.6%, 5.1%), Australia (0.1%, 0.1%), Canada (0.1%, 0.3%). |

### Chart catalogue

Figures are in `figures/03_abundance/{white,blue}/*.{png,svg,pdf}`, with data in `figures/03_abundance/data/` and meta
in `figures/03_abundance/meta/`.

#### 03C_capacity_additions (primary 3C) - RECOMMENDED

- **What it shows.**
  - A. Net generating capacity change, end-2021 to end-2025, by technology (GW).
  - B. The same change as a percentage of 2021 capacity.
  - C. Battery and new-type storage shown separately (GW, 2021 vs 2025).
- **Why it matters.** It answers "who is building the electricity economy?" directly, in absolute and relative terms,
  and keeps storage out of the generation count.
- **Finding.**
  - China added 1,474 GW, 11.5x the US and 2.3x the other nine combined. Solar alone is the single largest entry.
  - China is also first relative to size (+65%), ahead of Brazil (+35%) and India (+28%). US +11%, Japan +4%.
  - Storage: China 136 GW at end-2025 (more than 4 GW at end-2021); US 43 GW (5 GW at end-2021).
- **2026 link.** BAAJA's transmission, interconnection and permitting titles target exactly the US build rate this
  chart shows.
- **2027 question.** Does the US build rate (+11% in four years) accelerate if BAAJA or its permitting pieces are
  enacted?
- **Data quality.** High (Ember capacity, CC BY 4.0). Vietnam stops at 2024 and is labelled. China 2021 storage is a
  lower bound.
- **Originality.** Moderate. The relative panel and the separate storage panel are less common than the headline GW
  bar.
- **Publication suitability.** High. It reads at a glance, and the ranking is robust: China is first on all four 3C
  measures (`sens_3C_rankings.csv`).
- **Limitations.**
  - Nameplate capacity, not firm capacity or energy (see 03C_generation_growth).
  - Storage is missing for the EU, India, Japan and Korea (no verified official stock figure). These are shown as
    n/a, not zero.
- **Suggested headline.** "China is building the electricity economy at a scale no one else approaches".
- **Suggested subtitle.** "Net change in installed generating capacity by technology, end-2021 to end-2025, and
  storage".

#### 03A_electricity_divergence (primary 3A)

- **What it shows.** Three panels, 2000-latest, for the six core economies plus Australia and Canada:
  - A. Generation per person.
  - B. Electricity share of total final consumption (TFC).
  - C. Real industrial electricity price index (2017-19 = 100). This panel covers only the US, EU, Japan and Korea;
    the others are labelled "no comparable data".
- **Finding.**
  - China rose 7.0x to 7.5 MWh per person, passing the EU in 2022. India rose 2.6x.
  - The US, EU and Japan are flat or falling.
  - Real prices in the latest year: EU 130, Japan 125 (FY2024), Korea 146, US 98.
- **2026 link.** BAAJA's "affordability" framing against a US price that is flat in real terms.
- **2027 question.** Do the EU's and Korea's real prices return toward 100 as the gas shock fades, or has a higher
  plateau set in?
- **Data quality.** High for A and B. C mixes national price concepts, so it is shown only as an index.
- **Publication suitability.** High. It is a busy three-panel card, but each panel is simple.
- **Suggested headline.** "China built an electricity economy while most rich economies plateaued".

#### 03A_electricity_divergence_analytical (variant)

- **What it shows.**
  - Consumption (demand) per person.
  - Absolute generation in TWh.
  - Industrial electricity share.
  - The real price in 2024 USD.
- **Purpose.** It checks that 3A does not depend on the generation-vs-demand choice or on indexing. The story holds
  on every alternative measure.
- **Not for publication.**

#### 03C_generation_growth (variant)

- **What it shows.** The same layout as the recommended chart, using annual generation (TWh) by source.
- **Finding.**
  - China +2,010 TWh against the US +366 TWh.
  - Relative to 2021 output: Vietnam +29%, India +24%, China +24%.
  - The EU fell 78 TWh and Japan fell 7 TWh.
- **Why it matters.** It corrects the capacity view, because the EU's 245 GW delivered less electricity.
- **Publication suitability.** High, as a companion to the recommended chart.

#### 03C_capacity_additions_per_capita (variant)

- **What it shows.** Watts per person of net additions.
- **Finding.** China leads at 1,048 W per person, then Australia 745, EU 543 and Korea 488; the US is at 375 and
  India at 82.
- **Why it matters.** Australia's per-person build rivals China's.
- **Not for publication.**

#### 03B_abundance_geography (primary 3B)

- **What it shows.** A bubble scatter for the latest common year (2024):
  - x = generation per person;
  - y = industrial price in USD/MWh (reversed, so cheaper is higher);
  - area = manufacturing value added;
  - colour = electricity share of final energy.
  A strip below places economies without comparable prices on the x-axis only.
- **Finding.** The US combines the highest supply per person (12.9 MWh) with the cheapest power ($81). Korea is at
  $123, Japan $173 and the EU $181.
- **Limitations.**
  - Only four economies have comparable industrial prices.
  - Price concepts differ, as set out in the chart note.
- **Publication suitability.** Medium. Four bubbles make a thin scatter; the strip shows what is missing.
- **Suggested headline.** "The US pairs abundant electricity with the cheapest industrial power among major peers".

#### 03B_abundance_geography_latest (variant)

- **What it shows.** Each economy's latest available year: US, EU and Korea 2025; Japan FY2024.
- **Finding.** The ordering is unchanged. US 2025: 13.2 MWh per person, $85/MWh.

#### 03B_abundance_arrows (variant, dynamic)

- **What it shows.** Movement from 2015 to 2024 in generation per person and real price (2024 USD at 2024 FX).
- **Finding.**
  - US: from $89 to $81, while supply per person rose slightly.
  - EU: from $141 to $181.
  - Japan: from $139 to $173.
  - Korea: from $93 to $123, despite supply per person rising from 10.7 to 12.1 MWh.
- **Publication suitability.** High. It is the clearest view of the rich-economy price divergence.
- **Suggested headline.** "Since 2015, real industrial power got dearer in Korea, Japan and the EU and cheaper in
  the US".

#### 03B_abundance_eu_members and 03B_abundance_sensitivities (variants)

- **What they show.**
  - The 3B scatter with the 27 EU members added (grey).
  - Four alternative specifications, with Spearman correlations and the US rank (`sens_3B_specs.csv`).
- **Finding.** The correlation with price is weak to moderate in every specification:

  | Specification | Spearman |
  |---|---|
  | Base | -0.28 |
  | Supply growth | 0.03 |
  | Supply relative to MVA | -0.34 |
  | Price ratio | -0.15 |
  | PPP | -0.42 |

  - US ranking: 2nd cheapest of 31 in USD and cheapest at PPP.
  - On the electricity-to-gas ratio the US ranks last of 26.
- **Not for publication.** The value is as evidence for the "challenges" section.

#### 03D_elec_gas_ratio (primary 3D)

- **What it shows.**
  - A. US and EU industrial electricity-to-gas price ratio, 2008-2025, with a ~3.3 heat-pump break-even line.
  - B. The 2022-24 ratio against the industrial electricity share for the US, the EU and EU members.
- **Finding.**
  - The US was at 5.2x in 2025 and the EU at 2.6x. In 2019 the figures were 5.3x and 3.2x.
  - Cross-section Spearman: -0.33 against the industrial share, -0.17 against the TFC share.
- **2027 question.** If US LNG exports pull Henry Hub up, does the US ratio fall toward the break-even?
- **Data quality.** Medium.
  - US gas is EIA "industrial delivered by utilities", which excludes cheaper direct purchases, so the US ratio is
    understated.
  - Japan, Korea, China and India have no comparable industrial gas price.
- **Publication suitability.** Medium-high. It is the strongest challenge to an "abundance = electrification" story.
- **Suggested headline.** "Gas, not electricity, still sets the terms of industrial electrification".

#### 03D_ratio_tax_sensitivity (variant)

- **What it shows.** EU and member ratios excluding all taxes, excluding VAT, and including all taxes.
- **Finding.** Taxes matter in Germany and Italy.
  - Germany in 2019: 4.3 excluding VAT, but 2.5 excluding all taxes (the EEG levy). By 2025 the gap had closed
    (2.7 against 2.9).
  - Italy in 2019: 4.4 against 3.2.
  - The Netherlands runs the other way: 2.4 against 3.5 in 2025.
  - The EU aggregate (2.6 in 2025 on both bases) and the US-EU gap are unaffected.

#### 03E_industrial_demand (primary 3E)

- **What it shows.** Small multiples of manufacturing value added and industrial electricity consumption, index
  2010 = 100, 2005-2024.
- **Finding.**
  - China and India move together (about +5%/yr each, 2015-24).
  - The EU (MVA +1.5%/yr, electricity -1.0%/yr) and Japan (+0.3% against -0.9%) diverge.
  - The US rose 1.6% against 0.5%.
- **Data quality.**
  - US MVA is spliced (see Methodology).
  - China's MVA is a *proxy* (industry value-added growth), so China's two lines are not independent evidence.
  - The US industrial electricity series dips in 2020 and jumps in 2021. Treat this as a likely IEA
    reporting/reclassification step, not a real 15% swing.
- **Publication suitability.** Medium.
- **Suggested headline.** "Industrial output and industrial electricity use have decoupled outside Asia's emerging
  economies".

#### 03E_industry_scatter (variant)

- **What it shows.** MVA growth against industrial electricity growth, 2015-24, for 21 economies, with an equal-growth
  diagonal.
- **Finding.** Spearman 0.74 (0.86 in 2005-15). Indonesia is the outlier above the line; the EU, Japan and the UK sit
  below it.
- **Publication suitability.** High as an analytical chart.

#### 03E_industrial_intensity (variant)

- **What it shows.** Industrial kWh per USD of MVA (2015 prices), 2000-2024.
- **Finding.** Intensity is falling almost everywhere: US 0.47 to 0.35, EU 0.55 to 0.35, Japan 0.49 to 0.34. Australia
  rose (0.85 to 0.94) and Canada was flat (1.12).
- **Not for publication.**



## 4. The emerging architecture of international industrial cooperation

11 charts. Index:

| Chart | Version | Title | Principal finding |
|---|---|---|---|
| [`04B_industrial_partnership_network`](figures/04_trade/white/04B_industrial_partnership_network.png) | publication | The US is the hub of 2026's new industrial deals, but China cut its own | The US appears in 47 of 76 international records, 37 of them bilateral; Japan, Korea, Australia and India form a dense allied core, while China's links run through managed-trade deals with the US, Canada and the EU and through its own ASEAN, Africa and Egypt arrangements. |
| [`04B_industrial_partnership_network_analytical`](figures/04_trade/white/04B_industrial_partnership_network_analytical.png) | analytical | All 2026 industrial cooperation agreements in the NEIS database | Eighteen US bilateral critical-minerals frameworks form a single-hub star; outside it, ties are mostly allied pairs. |
| [`04B_industrial_partnership_network_circle`](figures/04_trade/white/04B_industrial_partnership_network_circle.png) | analytical | 2026 industrial agreements on a ring, grouped by region | Cross-regional ties dominate: most 2026 agreements link North America or Europe to Asia-Pacific, Latin America and Africa. |
| [`04B_industrial_partnership_network_geo`](figures/04_trade/white/04B_industrial_partnership_network_geo.png) | analytical | Geography of 2026's industrial agreements: an Atlantic-Pacific US web and a China-South axis | Allied minerals frameworks reach Latin America, Central Asia and Africa from Washington; China's 2026 links run to ASEAN, Africa and Egypt. |
| [`04B_industrial_partnership_network_sectors`](figures/04_trade/white/04B_industrial_partnership_network_sectors.png) | analytical | Three different architectures: minerals, nuclear and trade | Minerals agreements radiate from the US; nuclear deals split into a US-led group (Korea, Saudi Arabia, Poland, Slovakia, Hungary) and Russian plant agreements with Vietnam and Kazakhstan; trade deals put the EU and China at the centre, not the US. |
| [`04C_partnership_matrix`](figures/04_trade/white/04C_partnership_matrix.png) | publication | Who signed with whom in 2026: the US row is full, most others are near-empty | The US has bilateral 2026 agreements with 16 of the 19 other actors shown; outside US rows the densest pairs are Japan-Australia and Japan-India. |
| [`04C_partnership_matrix_analytical`](figures/04_trade/white/04C_partnership_matrix_analytical.png) | analytical | Partnership matrices: what is being implemented, and by technology | Implementation is concentrated in a few pairs (US-Japan, US-Australia, US-Korea, Japan-Australia) and in managed-trade deals with China; nuclear and batteries are mostly signed-not-implemented. |
| [`04D_announcement_to_delivery`](figures/04_trade/white/04D_announcement_to_delivery.png) | publication **(recommended)** | Trillion-dollar pledges, billion-dollar delivery | Headline pledges total $940bn; $140bn (15%) is assigned to named projects and $14.9bn (1.6%) is signed finance, of which $10bn is Project Vault's domestic EXIM loan. Only 6 of 76 international agreements have reached financed or built projects. |
| [`04D_announcement_to_delivery_analytical`](figures/04_trade/white/04D_announcement_to_delivery_analytical.png) | analytical | Where 2026 agreements stand, by country, technology, instrument and form | Critical minerals is the largest category but the least implemented (18% implementing or beyond); trade deals and finance agreements are the most implemented. |
| [`04D_delivery_examples`](figures/04_trade/white/04D_delivery_examples.png) | publication | What 2026 agreements actually delivered | Only four minerals projects tied to the frameworks (Arafura, Alcoa gallium, Sunrise scandium, Rincon lithium) reached FID, construction or signed finance in 2026; the largest signed sums finance US gas generation under the Japan initiative. |
| [`04E_post_fta_architecture`](figures/04_trade/white/04E_post_fta_architecture.png) | publication | The new deals are not FTAs, and most of them date from 2025-26 | RTAs entering into force stayed flat (7 so far in 2026 vs a 2022-25 average of 6.5) while NEIS-recorded post-FTA arrangements rose to 62 in 2026, dominated by critical-minerals frameworks; but pre-2025 coverage is incomplete, so the rise is partly a collection artefact. |

### Chart catalogue

Recommended chart for the family: **04D_announcement_to_delivery** (meta `recommended = TRUE`). It answers the
family's core question with the least ambiguity and does not depend on the census being complete.

**04D_announcement_to_delivery** (primary, publication, recommended)
- Shows: A. finance ladder per package on a log scale (headline pledge, projects selected or earmarked, finance
  signed), never summed across stages; B. status of the 76 international agreements by type.
- Finding: US$940bn pledged, US$140bn assigned, US$14.9bn signed (US$4.9bn excluding Project Vault).
- Data quality: high for amounts (government, JBIC, EXIM, EIB, company filings); medium for status coding.
  Originality: high. Suitability: high (10.1 in).
- Headline: "Trillion-dollar pledges, billion-dollar delivery".

**04D_announcement_to_delivery_analytical**: status by participant (top 16), technology, instrument and bilateral vs
plurilateral. Plurilaterals are further along by share (37% vs 28% implementing) because several are trade
arrangements in force.

**04D_delivery_examples** (publication-ready alternative): 21 dated milestones, Feb-Nov 2026, coloured by milestone
type, dot area = disclosed amount (not additive). Good for a "what actually happened" sidebar.

**04B_industrial_partnership_network** (publication): schematic west-to-east network of 24 major economies and
China's partners plus 6 key plurilateral agreement nodes; edge colour = main instrument group, style = status, width =
agreement count, node area = WDI manufacturing value added. Headline: "The US is the hub of 2026's new industrial
deals, but China cut its own". Suitability: medium-high; 31 small partners and 10 plurilaterals are left to the
analytical version (stated in the note).

**04B_industrial_partnership_network_analytical**: all 55 actors and 16 plurilateral nodes, force-directed. Dense
centre; for analysts, not publication.

**04B_industrial_partnership_network_geo**: same data on a world map (capital positions, EU at Brussels).
Limitation: the thick US-Korea investment edge runs across China; straight lines are not routes.

**04B_industrial_partnership_network_circle**: actors on a ring ordered by World Bank region. Analytical only.

**04B_industrial_partnership_network_sectors**: three panels (critical minerals, nuclear, FTAs and managed trade).
Shows minerals as a US star, nuclear as US reactor deals plus Russia's Vietnam and Kazakhstan plant agreements, and
trade as a China-US-EU triangle with ASEAN, Mercosur and GCC spokes.

**04C_partnership_matrix** (publication): country x country matrix of bilateral 2026 agreements (count + letter for
the main instrument) with a "Clubs" column counting plurilateral memberships. Headline: "Who signed with whom in
2026: the US row is full, most others are near-empty". Actors chosen greedily so no row is empty.

**04C_partnership_matrix_analytical**: A. implementation-only matrix (23 of 76); B-D per technology (critical
minerals, nuclear, batteries and EVs). Grid (2 agreements) is described in the note, not drawn.

**04E_post_fta_architecture** (publication): A. WTO RTAs by entry-into-force year and DESTA signatures (DESTA ends
Sep 2025, so 2026 is missing, not zero); B. post-FTA arrangements in the NEIS records by type and first-announcement
year. Headline: "The new deals are not FTAs, and most of them date from 2025-26". Caveat on the chart: NEIS coverage
is thin before 2025; GSP partnership documents (92-171 a year, 2015-2020) show partnership diplomacy is not new.



## 5. Industrial policy strength, spending and strategic prioritization

31 charts. Index:

| Chart | Version | Title | Principal finding |
|---|---|---|---|
| [`05B_policy_strength_spending_matrix`](figures/05_industrial_policy/white/05B_policy_strength_spending_matrix.png) | publication **(recommended)** | The US pairs big budgets with strong design; China spends where the index sees little need | Spending is concentrated: the US alone is 41% of measured spending in these technologies, and the largest bubbles (China EVs, US Solar, US EVs, US Batteries, US Wind) are mostly deployment subsidies. Strength and log spending are positively related (Spearman r = 0.62, n = 126), led by the US; China (central budget, mostly EV deployment) is the big-spend, low-strength exception. 0 pairs score 40+ with no measurable spending (mostly trade, regulatory or mandate-based support). |
| [`05B_policy_strength_spending_matrix_analytical`](figures/05_industrial_policy/white/05B_policy_strength_spending_matrix_analytical.png) | analytical | All 11 technologies, including fossil fuels | Fossil producer support is large where strength is low (Mexico oil $20.4bn a year). |
| [`05B_policy_strength_spending_matrix_pctgdp`](figures/05_industrial_policy/white/05B_policy_strength_spending_matrix_pctgdp.png) | analytical | Relative to GDP, smaller economies' budgets come into view | Largest shares of GDP: China EVs, South Africa Grid, Italy Wind, Germany Wind, Germany Solar. |
| [`05B_policy_strength_spending_matrix_per_trade`](figures/05_industrial_policy/white/05B_policy_strength_spending_matrix_per_trade.png) | analytical | Per dollar of trade, manufacturing support is thin almost everywhere | Highest ratios: Argentina Batteries, France Critical minerals, Argentina Critical minerals, Argentina Nuclear, France Batteries. |
| [`05C_spending_vs_strength`](figures/05_industrial_policy/white/05C_spending_vs_strength.png) | publication | Where governments spend more, policy design also tends to score higher | Spending and strength are positively related (Spearman r = 0.62, n = 126), and the sign survives every variant (r 0.43-0.69). 0 pairs combine strength >= 35 with bottom-third spending; 19 pairs have top-third spending but strength < 20 (China solar, wind, EVs; hydrogen in the US, Germany and France; Italian grid and wind). |
| [`05C_spending_vs_strength_by_country`](figures/05_industrial_policy/white/05C_spending_vs_strength_by_country.png) | analytical | Within countries, money and design often point at different technologies | USA 0.86; CHN 0.29; DEU 0.54; FRA 0.21; ITA 0.18; JPN 0.68; KOR -0.29; IND 0.14; AUS 0.57; CAN 0.75; GBR 0.36; BRA 0.00; MEX 0.52; IDN 0.71; TUR 0.63; ZAF -0.04; ARG 0.00; SAU 0.20 |
| [`05C_spending_vs_strength_by_tech`](figures/05_industrial_policy/white/05C_spending_vs_strength_by_tech.png) | analytical | The spending-strength link differs by technology | Batteries r = 0.67; Solar r = 0.62; Grid r = 0.51; Nuclear r = 0.74; Wind r = 0.37; EVs r = 0.71; Hydrogen r = 0.84 |
| [`05C_spending_vs_strength_money_free`](figures/05_industrial_policy/white/05C_spending_vs_strength_money_free.png) | analytical | Removing every money-based input leaves the picture unchanged | Mean absolute change in pair strength 0.07 points; Spearman r with spending 0.62 vs 0.62. |
| [`05C_spending_vs_strength_pctgdp`](figures/05_industrial_policy/white/05C_spending_vs_strength_pctgdp.png) | analytical | Scaled to GDP, the relationship is no tighter | Spearman r = 0.50. |
| [`05C_spending_vs_strength_per_trade`](figures/05_industrial_policy/white/05C_spending_vs_strength_per_trade.png) | analytical | Relative to the sector's trade, manufacturing support is scattered | Spearman r = 0.47. |
| [`05D_policy_bets_heatmap`](figures/05_industrial_policy/white/05D_policy_bets_heatmap.png) | publication | The US scores highest in seven of eight technologies, on the deepest record set | Highest pairs: US EVs 50, US Batteries 48, US Solar 43, France Batteries 43, US Grid 42. Technology means: Batteries 22, EVs 21, Critical minerals 17, Wind 16, Solar 16, Grid 13, Nuclear 10, Hydrogen 7. Hydrogen and geothermal are weakest. |
| [`05D_priority_tech_stages`](figures/05_industrial_policy/white/05D_priority_tech_stages.png) | publication | Policy is strongest at deployment and thinnest upstream and in recycling | Mean strength by stage (8 clean technologies, 19 countries): Extraction 9, Refining 12, Components 15, Assembly 17, Deployment 24, Recovery 4 |
| [`05D_relative_prioritisation`](figures/05_industrial_policy/white/05D_relative_prioritisation.png) | analytical | Relative to their own average, countries do pick favourites | Most pronounced favourites (strength >= 10): Mexico EVs 2.7x, Russia Nuclear 2.6x, Saudi Arabia Grid 2.3x, South Africa Wind 2.0x, Germany Batteries 1.8x, Korea Batteries 1.8x |
| [`05D_stage_focus`](figures/05_industrial_policy/white/05D_stage_focus.png) | analytical | Deployment carries the largest share of policy strength in most countries | Deployment share highest in Argentina 49%, Mexico 47%, South Africa 45%; lowest in India 23%, US 21%, Russia 10%. |
| [`05D_stage_heatmap_batteries`](figures/05_industrial_policy/white/05D_stage_heatmap_batteries.png) | analytical | Batteries: policy strength by country and supply-chain stage | Strongest cells: US Assembly 81, US Extraction 58, Japan Refining 55 |
| [`05D_stage_heatmap_critical_minerals`](figures/05_industrial_policy/white/05D_stage_heatmap_critical_minerals.png) | analytical | Critical minerals: policy strength by country and supply-chain stage | Strongest cells: US Refining 57, US Extraction 49, Japan Refining 42 |
| [`05D_stage_heatmap_electric_grid`](figures/05_industrial_policy/white/05D_stage_heatmap_electric_grid.png) | analytical | Grid: policy strength by country and supply-chain stage | Strongest cells: US Refining 65, US Deployment 59, US Extraction 48 |
| [`05D_stage_heatmap_nuclear`](figures/05_industrial_policy/white/05D_stage_heatmap_nuclear.png) | analytical | Nuclear: policy strength by country and supply-chain stage | Strongest cells: US Deployment 57, US Refining 53, UK Deployment 51 |
| [`05D_stage_heatmap_solar`](figures/05_industrial_policy/white/05D_stage_heatmap_solar.png) | analytical | Solar: policy strength by country and supply-chain stage | Strongest cells: US Components 78, US Assembly 71, India Assembly 69 |
| [`05E_enacted_vs_all_records`](figures/05_industrial_policy/white/05E_enacted_vs_all_records.png) | analytical | Announced and signed measures add little to measured strength | Largest dependence on non-enacted records: US 3.4 points, Korea 1.3 points, France 1.2 points. |
| [`05E_strength_change_2025_2026`](figures/05_industrial_policy/white/05E_strength_change_2025_2026.png) | analytical | On the record, 2026 barely moved policy strength | 23 records (of 670) are dated between the cutoffs; 37 of 1254 cells move by 1 point or more; largest country gains: US +1.3, Italy +0.9, France +0.9, Mexico +0.8. Country means change by 0.27 points on average. |
| [`05E_strength_change_heatmap`](figures/05_industrial_policy/white/05E_strength_change_heatmap.png) | analytical | Where 2026's recorded measures added strength | Largest cell moves: Mexico Electric Vehicles Assembly +19.3; US Electric Grid Assembly +13.3; Mexico Electric Vehicles Components +13.2; Korea Oil Extraction +12.1; South Africa Electric Vehicles Components +11.9 |
| [`05F_capability_vs_strength`](figures/05_industrial_policy/white/05F_capability_vs_strength.png) | publication | Policy strength mostly reinforces capability that already exists | Capability and strength are positively related (Spearman r = 0.52, n = 133 pairs; cell level r = 0.38, n = 532; with the AIB global percentile r = 0.65). Pairs above mean strength with below-median capability: 19; above both: 39. China is the exception: top capability, low strength by design. |
| [`05F_capability_vs_strength_analytical`](figures/05_industrial_policy/white/05F_capability_vs_strength_analytical.png) | analytical | Cell by cell: preserve, secure and catch-up cells carry the strongest policy | Mean strength by AIB choice: catch_up 21.7, not_assessed 4.1, partner 15.5, preserve 29.6, secure 23.6, watch 9.6 |
| [`05F_need_vs_strength`](figures/05_industrial_policy/white/05F_need_vs_strength.png) | analytical | Almost every high-need cell falls short of strong policy | Of 263 scored high-need cells, 256 are major policy gaps and 7 supported priorities; 9 cells are possible over-support. |
| [`05F_opportunity_vs_strength`](figures/05_industrial_policy/white/05F_opportunity_vs_strength.png) | analytical | Policy strength tracks industrial opportunity only weakly | Spearman r = 0.24 (n = 532). |
| [`05G_concentration_vs_strength`](figures/05_industrial_policy/white/05G_concentration_vs_strength.png) | analytical | Countries spread policy design widely but concentrate their money | Strength HHI ranges 0.15-0.28 (effective number of technologies 3.6-6.5); spending HHI ranges 0.19-0.62. Spearman r between strength HHI and mean strength = -0.72. |
| [`05G_portfolio_shares`](figures/05_industrial_policy/white/05G_portfolio_shares.png) | analytical | Policy design is spread evenly; money goes to deployment-heavy technologies | EVs take the largest spending share in 3 of 11 economies; solar in 4. |
| [`05G_portfolio_similarity`](figures/05_industrial_policy/white/05G_portfolio_similarity.png) | publication | Most major economies rank their technologies alike; Japan and Italy are the outliers | Most similar pairs: Canada-Korea 0.92, Canada-UK 0.92, Australia-Germany 0.89. Least similar: Canada-Italy -0.02, Italy-Japan -0.13, UK-Italy -0.22. Lowest average similarity to the other ten: Japan 0.30, Italy 0.37. Mean off-diagonal 0.47 (all 19 countries). |
| [`05G_portfolio_similarity_analytical`](figures/05_industrial_policy/white/05G_portfolio_similarity_analytical.png) | analytical | Portfolio similarity, all 19 countries | Mean similarity 0.47. |
| [`05H_policy_moments_timeline`](figures/05_industrial_policy/white/05H_policy_moments_timeline.png) | publication | Electro-industrial policy in 2026: 1,107 new industrial policy measures by mid-December, ahead of 2025's pace | 1,107 distortive electro-industrial measures announced 1 Jan-14 Dec 2026 against 941 in the same window of 2025 (1,037 for all of 2025). Excluding India, whose local-content tenders GTA now tracks (9 to 94), 2026 is +6% above 2025. March was the busiest month (163). Twelve curated moments are numbered on the line. |

### Chart catalogue

Common fields for all 5B-5G charts:
- **Data quality:** medium. The datasets are validated NEIS datasets, but the IPS judgements outside the US pilot
  are draft and unreviewed, and record depth is uneven (US 123 records; others 10-55).
- **2026 link:** Moment 5, the 2026 wave of industrial strategies.

#### 05B_policy_strength_spending_matrix (primary) - RECOMMENDED

- **What it shows:** 20 rows by 8 technologies.
  - Rows: the US, China, the EU (EU-level spending only), Germany, France and Italy (indented, with EU-wide
    instruments in their scores), the other G20 members with an IPS set, and Russia.
  - Columns: batteries, solar, grid, nuclear, critical minerals, wind, EVs and hydrogen.
  - Tile colour shows strength (0-60+). The orange bubble's **area** shows spending, as 2021-25 average 2024 USD a
    year.
  - Distinct glyphs mark: "0" for no measurable spending; a bold "0" with an outlined tile for strength 40+ with
    zero spending (no such pair occurs); "?" for spending unknown (Russia, no ledger); and a grey tile for no
    strength score (the EU row).
- **Why it matters:** it separates how well instruments fit binding constraints from how much money is spent, in one
  picture.
- **Finding:** the US is dark and large across the board. China's large EV, solar and wind bubbles sit on
  pale tiles. EU-level money is mainly grid, solar and hydrogen. Spearman r = 0.62.
- **2027 question:** will the 2026 strategies (Japan's Growth Strategy, K-GX, EU IAA) gain funded, operational
  instruments that move strength?
- **Originality:** high. It is the first joint view of NEIS design strength and CEEPR-basis subsidy value at
  technology level.
- **Suitability:** medium-high. It is dense but legible, and the glyph key is essential.
- **Limitations:**
  - Spending covers 2021-25, while strength is a Dec 2026 snapshot. US 2025 includes credits since curtailed by
    OBBBA.
  - Central government only; China excludes provincial support.
  - Critical minerals re-cuts battery, EV and wind minerals stages and is not additive.
  - Italy's Superbonus is moved out of solar (section 5).
- **Headline:** "The US pairs big budgets with strong design; China spends where the index sees little need".
- **Subtitle:** Industrial policy strength (colour) and central-government spending (bubble area), by country and
  technology.

#### 05B_..._pctgdp, 05B_..._per_trade, 05B_..._analytical (variants)

- **What they show:**
  - pctgdp: the same matrix with bubbles as a share of GDP.
  - per_trade: manufacturing-stage support per $100 of the country's trade in the technology (exports plus
    imports, AIB trade benchmark).
  - analytical: all 11 technologies, including gas, oil and coal.
- **Finding:**
  - Relative to GDP, China EVs (0.15%), South Africa grid, Italy wind and Germany wind and solar stand out.
  - Per $100 of trade, manufacturing support is thin almost everywhere. The highest ratios are on tiny trade
    bases (Argentina batteries and minerals).
  - Fossil producer support is large where strength is low; Mexico oil is $20.4bn a year.
- **Limitations:** per-trade is defensible only for producing stages and is noisy on small bases. For the
  analytical variant, fossil strength is scored but fossil ledger coverage is uneven.
- **Headlines:**
  - pctgdp: "Relative to GDP, smaller economies' budgets come into view".
  - per_trade: "Per dollar of trade, manufacturing support is thin almost everywhere".
  - analytical: "All 11 technologies, including fossil fuels".

#### 05C_spending_vs_strength (alternative) and variants _pctgdp, _per_trade, _by_tech, _by_country, _money_free

- **What it shows:** each country-technology pair (7 clean technologies, 18 countries with a ledger) plotted with
  spending on a log x-axis and strength on y. A grey strip marks zero spending. Colour picks out the US, China,
  EU members, Japan, Korea, India and Australia.
- **Finding:** Spearman r = 0.62 (n = 126).
  - By technology: hydrogen 0.84, nuclear 0.74, EVs 0.71, batteries 0.67, solar 0.62, grid 0.51 and wind 0.37.
  - Within countries (n = 7 each, noisy): US 0.86, Canada 0.75 and Japan 0.68; Korea -0.29.
  - Money-free strength gives r = 0.62, and per cent of GDP gives r = 0.50.
  - Divergent pairs are listed in `data/processed/05_industrial_policy/divergence_pairs.csv`.
- **2027 question:** does China's spending shift upstream (refining, recovery) where the index sees need?
- **Originality:** medium-high. **Suitability:** high for analysts and medium for general readers.
- **Limitations:** the cross-section mixes deployment and manufacturing money; within-country correlations rest
  on 7 points each.
- **Headline:** "Where governments spend more, policy design also tends to score higher".

#### 05D_policy_bets_heatmap, 05D_priority_tech_stages, 05D_stage_heatmap_{batteries,solar,electric_grid,nuclear,critical_minerals}, 05D_relative_prioritisation, 05D_stage_focus

- **What they show:**
  - bets: country by technology mean strength.
  - priority_tech_stages: strength by stage for five priority technologies (faceted).
  - stage_heatmap_*: country by stage for each priority technology.
  - relative_prioritisation: each technology's strength as a multiple of the country's own mean.
  - stage_focus: each stage's share of the country's total strength.
- **Finding:**
  - The US scores highest in seven of eight technologies.
  - Technology means: batteries 22, EVs 21, critical minerals 17, wind and solar 16, grid 13, nuclear 10 and
    hydrogen 7.
  - Stage means: 9, 12, 15, 17, 24 and 4, from Extraction to Recovery.
  - Strongest cells: US battery assembly 81, US solar components 78, US solar assembly 71, India solar assembly 69,
    US grid refining 65, US minerals refining 57, Japan battery refining 55 and UK nuclear deployment 51.
  - Relative favourites (strength ≥ 10): Mexico EVs 2.7x, Russia nuclear 2.6x, Saudi grid 2.3x, South Africa wind
    2.0x, and Germany and Korea batteries 1.8x.
- **Why it matters:** it shows where states are actually betting and the thin upstream and recycling coverage.
- **2027 question:** do the 2026 minerals frameworks (Family 4) translate into refining-stage instruments?
- **Originality:** high. **Suitability:** high for priority_tech_stages and bets; the per-technology heatmaps are
  supporting.
- **Limitations:** stage-level scores rest on few records outside the US; "0" means no records, not proven absence.
- **Headlines:**
  - bets: "The US scores highest in seven of eight technologies, on the deepest record set".
  - priority_tech_stages: "Policy is strongest at deployment and thinnest upstream and in recycling".
  - relative_prioritisation: "Relative to their own average, countries do pick favourites".
  - stage_focus: "Deployment carries the largest share of policy strength in most countries".

#### 05E_strength_change_2025_2026, 05E_strength_change_heatmap, 05E_enacted_vs_all_records

- **What they show:** strength recomputed with the IPS engine on records dated up to 1 Dec 2025 and up to
  1 Dec 2026 (record date = the later of announcement and implementation date; undated records count in both).
  The change chart shows country means; the heatmap shows the largest cell moves; the enacted chart shows
  published scores against enacted-only records.
- **Finding:**
  - 23 records are dated in the window; 37 cells move by 1+ point; the mean country change is 0.27.
  - Largest cell moves: Mexico EV assembly +19.3, US grid assembly +13.3 and Korea oil extraction +12.1.
  - Non-enacted records add 3.4 points to the US, 1.3 to Korea and 1.2 to France.
- **2027 question:** which 2026 strategies have become binding instruments by Dec 2027?
- **Data quality:** low-medium as a time series.
- **Suitability:** medium. Publish only with the additions-only caveat.
- **Limitations:**
  - **This is an additions-only reconstruction, not a vintage comparison.** The records were compiled in Nov 2026
    with expired or removed measures screened out. Measures that lapsed in 2026 (for example US credits ended
    by OBBBA) never enter the 2025 state.
  - 458 of 670 records are undated.
  - Fiscal change is not charted, because 2026 ledger years are partial.
- **Headline:** "On the record, 2026 barely moved policy strength".

#### 05F_capability_vs_strength (+ _analytical), 05F_need_vs_strength, 05F_opportunity_vs_strength

- **What they show:**
  - capability: country-technology pairs, AIB competitive-position rank within the 19 countries (x) against
    strength (y).
  - analytical: cells by AIB strategic choice.
  - need: need (AIB, 0-1) against strength, with IPS policy-gap quadrants (need 0.67, strength 60).
  - opportunity: industrial opportunity against strength.
- **Finding:**
  - Capability: r = 0.52 for pairs and 0.38 for cells (n = 532).
  - Mean strength by AIB choice: preserve 29.6, secure 23.6, catch-up 21.7, partner 15.5 and watch 9.6.
  - Need: of 263 high-need cells, 256 are major policy gaps and 7 are supported priorities; 9 cells are possible
    over-support.
  - Opportunity: r = 0.24.
- **2027 question:** do catch-up cells (high need, low capability) gain strength, or does policy keep following
  incumbency?
- **Originality:** high. **Suitability:** high for need_vs_strength, which needs the note that 60 is a high bar.
- **Limitations:**
  - The global AIB percentile puts every G20 economy in the top quartile, so the within-sample rank is primary
    (the global percentile is reported as a sensitivity).
  - "Major gap" depends on the IPS threshold of 60, which few cells reach anywhere.
- **Headlines:**
  - capability: "Policy strength mostly reinforces capability that already exists".
  - need: "Almost every high-need cell falls short of strong policy".
  - opportunity: "Policy strength tracks industrial opportunity only weakly".

#### 05G_portfolio_similarity (+ _analytical), 05G_concentration_vs_strength, 05G_portfolio_shares

- **What they show:**
  - similarity: a clustered heatmap of centred cosine similarity of 7-technology strength profiles (11 major
    economies; analytical shows all 19).
  - concentration: strength HHI and spending HHI against mean strength.
  - shares: each technology's share of strength and of spending by country.
- **Finding:**
  - Mean similarity is 0.47. Most similar: Canada-Korea and Canada-UK (0.92). Least similar: UK-Italy (-0.22) and
    Italy-Japan (-0.13).
  - Japan (0.30) and Italy (0.37) have the lowest average similarity.
  - Strength HHI against mean strength: r = -0.72; strong countries are broad.
  - EVs take the largest spending share in 3 of 11 economies and solar in 4.
- **Why it matters:** it tests the "everyone is chasing the same technologies" claim.
- **2027 question:** do the 2026 strategies narrow portfolios, for example Japan's 17 strategic fields?
- **Originality:** medium-high. **Suitability:** medium; similarity is a technical concept.
- **Limitations:**
  - 7-element profiles are noisy.
  - Similarity is descriptive, not evidence of wasteful duplication.
- **Headlines:**
  - similarity: "Most major economies rank their technologies alike; Japan and Italy are the outliers".
  - concentration: "Countries spread policy design widely but concentrate their money".
  - shares: "Policy design is spread evenly; money goes to deployment-heavy technologies".

#### 05H_policy_moments_timeline

- **Data quality:** medium. Counts are robust to the scope rules but sensitive to GTA's coverage drives and to late
  back-filling. This chart does not use IPS judgements, so the 5B-5G data-quality note does not apply.
- **What it shows:** a running total, by day of year, of GTA NIPO interventions announced in 2026 that GTA assesses
  as distortive and that name electro-industrial HS6 codes, with 2025 as a dashed comparison line.
  - Scope: the same rules as the trade-fence explainer chart 00e (`R/trade_fence_explainer/nipo_timeseries.R`):
    economy-wide lists and multilateral banks excluded, at most 500 HS codes per intervention.
  - Twelve numbered markers call out curated moments, keyed by GTA state act in
    `data/raw/05_industrial_policy/manual/policy_moments_2026.csv`. The script stops if a state act is missing or its
    announcement date disagrees with GTA.
  - Marker colour: blue for subsidies, tax credits and strategies; orange where GTA flags a tariff, trade-defence,
    export-control, localisation or sanctions instrument.
  - The key under the chart gives each moment's date and our own short description. GTA entry titles are not
    reproduced.
- **Finding:**
  - 1,107 measures to 14 December 2026, against 941 in the same window of 2025.
  - Monthly 2026: Jan 55, Feb 95, Mar 163, Apr 117, May 82, Jun 88, Jul 106, Aug 116, Sep 73, Oct 117, Nov 80,
    Dec 15 (partial).
  - India's local-content tenders (9 in 2025, 94 in 2026) explain much of the rise. Excluding India, 2026 (957) is
    +6% above 2025 (903) over the same window, but below 2025's full year (999). The headline therefore claims a
    faster pace, not a higher annual total; the script checks both conditions before writing "ahead of".
  - Subsidies are the largest family (477), then localisation (187) and import tariffs (104).
- **Why it matters:** it puts 2026's industrial-policy moments in the context of the steady flow of measures around
  them.
- **2027 question:** does the 2026 count settle above 2025 once GTA back-fills? 2025 grew from 682 in the February
  2026 extract to 1,037 in the January 2027 extract.
- **Originality:** medium-high. **Suitability:** high; a single line with callouts.
- **Limitations:**
  - Counts, not weighted by trade or money.
  - Recent weeks are incomplete until GTA back-fills.
  - The moments are an editorial selection.
- **Run:** `OPSI_RAW_DIR=<repo>/data/raw Rscript scripts/59_policy_timeline.R` from this folder (about 4 minutes; reads
  the newest and the earliest 2026 NIPO extract). `YIR_NIPO_XLSX` overrides the newest extract.
