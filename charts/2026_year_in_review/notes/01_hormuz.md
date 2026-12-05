# Chart family 1: Hormuz and the electrification response

Research question: did the 2026 energy-security shock accelerate electrification, and how did the response differ
across countries? Data run 2026-12-02; latest observations: prices Nov 2026, EV sales Oct 2026 (India Nov), China
exports Oct 2026.

## 1. Executive summary

- **The shock was larger than 2022's in oil.** Brent averaged $67/bbl in Dec 2025-Feb 2026, peaked at a $124 monthly
  average (daily high $138 on 7 Apr 2026, a second peak of $136 on 2 Oct) and was $98 on 1 Dec. Indexed to the three
  months before onset, Brent peaked at 193 in 2026 vs 152 in 2022; European gas at 270 vs 227 (IMF monthly; EIA/IMF via FRED).
- **EV shares kept rising, but the global rate of increase barely changed.** World EV share (BEV+PHEV) rose 2.0 pp
  year on year in Sep 2025-Feb 2026 and 2.3 pp in Mar-Aug 2026: an acceleration of +0.3 pp (+1.4 pp with 3-month
  windows, +0.3 pp with 8-month windows). World excl. China: +0.8 pp (Ember Monthly EV Sales).
- **Outside China, EV unit sales accelerated; in China they fell.** Mar-Oct 2026 vs a year earlier: World excl. China EV
  sales +29% (7.43m vs 5.75m) against +3% total car sales; China EV sales -10% while total car sales fell 23%. China's
  share jumped from 44.9% (Feb) to 67.6% (Oct) because combustion sales collapsed (after the NEV purchase-tax change), not
  because EV sales grew. World excl. China EV sales (7.4m) almost matched China's (7.8m) over Mar-Oct.
- **Clear accelerators: Australia, Vietnam, Brazil, Korea, (China), UK, Japan.** 6-month acceleration: Australia +12.0 pp
  (H1 share 25.8% vs 12.1%, matching the Electric Vehicle Council's figures), Vietnam +8.1, Brazil +5.9, Korea +4.4,
  China +4.0, UK +2.7, Japan +1.7 (share doubled from 3.2% to 6.2%, EV sales +92%). Reversals: Türkiye -7.9, Thailand
  -6.6, Indonesia -5.4; flat: EU +0.3 (but +5.2 vs a linear trend), US -0.1, India +0.8.
- **Exposure does not predict the response.** Across 25 economies, rank correlation between pre-crisis net oil import
  dependence and EV acceleration is -0.04 (Pearson -0.08); across 4 exposure definitions x 5 response measures the
  unweighted Spearman range is -0.07 to +0.22 (-0.11 to +0.21 excluding China). Net oil exporters Brazil and Colombia accelerated as much as Japan and Korea.
- **Chinese suppliers captured much of the new demand, but their export boom predates Hormuz.** China's exports Mar-Oct
  2026 vs a year earlier: electric cars +81%, lithium-ion batteries +43%, solar PV +17%, heat pumps +58% (nominal USD).
  In Sep 2025-Feb 2026 the same growth rates were +94%, +31%, +16% and +34%: EV-export growth did not accelerate
  (it rose only to Europe, Oceania and, from a tiny base, North America); battery and heat-pump exports did. EV and battery exports set series records in Sep 2026
  ($11.0bn and $11.2bn); solar did not (record is Mar 2023). Across 24 destination markets, growth in EV sales and growth in Chinese EV-car exports to that market are strongly
  rank-correlated (0.63): the markets that switched fastest (Australia, Brazil, Colombia, New Zealand) were supplied
  from China.
- **Compared with 2022, the EV response is stronger.** Mean YoY EV-share gain months 1-8 after onset minus months -6..-1:
  World excl. China -1.9 pp in 2022 vs +0.8 pp in 2026; EU big four -6.7 vs +1.6; China +1.0 vs +4.9; UK -7.3 vs +2.5.

## 2. Analytical summary

The data support a weak version of the hypothesis and contradict the strong one. Electrification indicators kept
rising through the shock, the 2026 response compares favourably with 2022 (when EV-share growth slowed in Europe and
the world excl. China), and the post-shock gains were concentrated in import-dependent markets with cheap Chinese EV
supply (Australia, Vietnam, Korea, Japan, plus Brazil). But the global rate of EV adoption did not visibly step up,
and the cross-country pattern is not explained by oil or Hormuz exposure.

**Surprises**
- China's headline EV share surge (to 67.6%) is a combustion collapse, not EV growth: EV sales were below 2025 levels in
  all 8 months after February. Do not present China's share gain as a Hormuz response.
- Korea's jump happened in February 2026, before the war (share 30.2% in Feb vs 11.6% a year earlier), consistent
  with a domestic subsidy change; Korea's post-crisis share (26.4% in Oct) is below February's.
- Brazil (net oil exporter, ethanol-blend fleet) had one of the largest accelerations: Chinese brand entry and local
  BYD production are the likely drivers, not Hormuz.
- Japan's EV share doubled from a very low base (3.2% -> 6.2%); new kei BEV models coincide with the shock.
- The US is flat-to-negative throughout because the federal credit ended on 30 Sep 2025; the shock did not offset it.
- Solar exports from China barely grew in value; the March spike is the 1 Apr 2026 VAT export-rebate deadline.
- China's EV-car export growth was faster before the shock (+94% YoY, Sep 2025-Feb 2026) than after (+81%); to Latin
  America, the Middle East, Africa and Asia it slowed. The supply push was already under way.

**Evidence that challenges the article hypothesis**
- No exposure-response gradient (1C, all specifications).
- World EV share acceleration is +0.3 pp (6-month windows), within normal month-to-month variation.
- Several fast-growing Southeast Asian markets (Thailand, Indonesia, Malaysia) decelerated after the shock relative to a
  very strong late 2025; Türkiye reversed.
- Alternative explanations: China's purchase-tax change and pull-forward into late 2025; US credit expiry; Korean
  subsidy change (Feb 2026); Chinese brand launches and price cuts in Australia, Brazil and Southeast Asia; new kei BEVs
  in Japan; fuel subsidies and price caps that blunted retail pass-through in several Asian markets.

## 3. Chart catalogue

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

## 4. Methodology

**Sources** (all registered in data/sources_01_hormuz.csv): FRED DCOILBRENTEU (EIA, daily), GASREGW (EIA, weekly),
PNGASEUUSDM and PNGASJPUSDM (IMF Primary Commodity Prices, monthly); Ember Monthly EV Sales (methodology Oct 2026,
CC BY 4.0, 59 countries + EU + World); Ember China Cleantech Exports (Chinese customs, updated 20 Nov 2026); Ember
Monthly Electricity Data (downloaded, solar generation; used only as context); OWID energy dataset (EI Statistical
Review, 2024); UN Comtrade annual imports of HS 2709, 2710, 271111 by partner (2024, 2023 fallback); hand-compiled
verified events (data/raw/01_hormuz/manual/hormuz_events.csv, source URL per row).

**Definitions and transformations**
- Prices: monthly means of daily/weekly observations; the current incomplete month is dropped. Indexed to the mean of
  Dec 2025-Feb 2026 = 100 (1A); to months -3..-1 before onset (1D). All nominal USD.
- EV = BEV + PHEV (PHEV includes EREVs in China); share = EV / all new car registrations in Ember's national series.
  Country scopes differ (US all light-duty vehicles; Korea incl. commercial; Thailand incl. pickups; Indonesia
  wholesales; Malaysia and Vietnam PHEVs within hybrids); comparisons are within-country.
- Aggregates: Southeast Asia (5) = THA+IDN+MYS+VNM+SGP, months where all report; EU big four = DEU+FRA+ITA+ESP (for
  2022, as Ember's EU starts 2023); World excl. China = Ember World estimate minus China. EU is shown as one aggregate,
  never alongside its members.
- Acceleration (1B, 1C): window share = sum EV / sum all over the window; YoY pp change vs the same months a year
  earlier, computed for a pre window ending Feb 2026 and a post window starting Mar 2026; acceleration = post - pre.
  Windows: 3 months (Dec-Feb / Mar-May), 6 months (Sep-Feb / Mar-Aug, main), 8 months (Jul-Feb / Mar-Oct). Windows
  require every month present (missing is never zero).
- Trend deviation: OLS of monthly share on linear time + calendar-month dummies, Jan 2023-Feb 2026; mean residual over
  Mar-Aug (and Mar-Oct) 2026; also without seasonal dummies.
- Exposure (1C): net oil import dependence = (consumption - production)/consumption in TWh, floored at 0. Hormuz-route
  exposure = [oil consumption x net oil dependence x Gulf share of crude+product imports + gas consumption x net gas
  dependence x Gulf share of LNG imports] / (oil + gas consumption); Gulf = SAU, IRQ, KWT, QAT, ARE, IRN, BHR (Oman
  excluded, outside the strait); value shares proxy volumes; EU = sum of member imports.
- Crisis alignment (1D): month 0 = Feb 2022 (24 Feb invasion) and Feb 2026 (28 Feb war).
- Exclusions: Mexico (INEGI omits BYD, Tesla, Chirey, Omoda), Ukraine (wartime market; -25 pp swing dominated the
  scatter) from the cross-country analysis, quarterly-only Canada and South Africa, Taiwan and Nepal in windows lacking
  data.

**Sensitivity analyses** (data/processed/01_hormuz/sensitivity_*.csv, compare_windows.csv, trend_deviation.csv)
- Window length (3/6/8 months): world and world excl. China acceleration between +0.3 and +1.4 pp in all; the sign for
  Australia, Brazil, Korea, China, UK, Japan, India (positive) and Türkiye (negative) is unchanged. Vietnam, Thailand,
  Indonesia and Malaysia magnitudes swing with window length; their signs flip under the trend method. The
  conclusion (modest global change, heterogeneous country response) does not change.
- Method (YoY difference vs seasonal linear trend): agrees in sign for most large markets; the EU and UK look stronger
  under the trend method because their 2023-24 plateau makes the linear trend too flat.
- Exposure definition (oil only, oil+gas, Hormuz-route, Hormuz-route excl. UAE for Fujairah bypass) x response measure
  (3 windows, trend, post-only): Spearman always between -0.07 and +0.22; excluding China gives -0.11 to +0.21.
  Including Ukraine (dropped as a wartime market) gives -0.11 to +0.23: no change in conclusion.
- Sign agreement across the five specifications (sensitivity_ranking.csv): 11 of 17 large markets/aggregates. Not
  robust: US, EU, Malaysia, Thailand, Indonesia and World (all near zero or window-dependent).
- Weighting by car-market size raises correlations only for the post-only level change, driven by China and the US.

**Limitations and vintages**: Ember EV file retrieved 2026-12-02 (to Oct 2026; India to Nov); FRED retrieved
2026-12-02; Ember exports retrieved 2026-12-02 (to Oct 2026); OWID 2024 data; Comtrade 2024. Event dates verified by web
search on 2026-12-02 (Wikipedia timeline cross-checked against IEA, Bloomberg Law, Al Jazeera, Foreign Policy). The
sources disagree on some details (e.g. US blockade end 29 May vs 18 Jun), so only dates with two agreeing sources are
drawn.

## 5. Blockers and substitutes

- Daily TTF and JKM are not freely redistributable: used IMF monthly EU gas (TTF-based) and the IMF Japan LNG import
  price (oil-indexed contracts, lags spot) - labelled as such.
- No comparable monthly solar, storage or heat-pump installation data across countries. Substitute: China's export
  values by destination (Ember, Chinese customs), labelled as shipments, not deployment. Ember monthly solar generation
  was downloaded but not charted: generation reflects capacity built over previous years and weather, so it cannot
  identify a response within 8 months.
- Philippines has no monthly EV series in Ember; Southeast Asia (5) excludes it.
- Brand-level sales (to measure Chinese brands' share of new EV demand) are not freely available; the 1C variant uses
  export values as a proxy.
- Autumn 2026 escalation: only the 6 Sep "tanker war" date is drawn; no single verified closure date for Sep-Oct.

## 6. Questions to watch in 2027

1. Do the markets that accelerated (Australia, Vietnam, Korea, Japan) keep gaining EV share as Brent falls back toward
   $80-100, or was 2026 a fuel-scare pull-forward?
2. Does China's domestic EV volume recover when the purchase tax steps to the full 10% in 2028, and does export growth
   (+81% for EVs in Mar-Oct 2026) keep absorbing the shortfall?
3. Does retail fuel-price pass-through (not structural import exposure) explain which markets switched? This needs
   monthly retail fuel prices by country, a gap in this analysis.

Data gaps: free daily LNG/TTF benchmarks; monthly solar/storage/heat-pump installations; brand-level EV sales by
market; Philippines and Gulf-region EV data.

## 7. Run order

```
Rscript charts/2026_year_in_review/scripts/10_hormuz_data.R      # downloads (cached; YIR_REFRESH=1 to refresh) + processing
Rscript charts/2026_year_in_review/scripts/11_hormuz_analysis.R  # windows, trend, exposure, correlations, 2022 vs 2026 tables
Rscript charts/2026_year_in_review/scripts/12_hormuz_charts.R    # all figures (~15 min); pass chart ids to render a subset
Rscript -e "testthat::test_file('charts/2026_year_in_review/tests/test_01_hormuz.R')"
```
10 needs COMTRADE_API_KEY in the .Renviron named by OPSI_RENVIRON (only on first run or refresh).
