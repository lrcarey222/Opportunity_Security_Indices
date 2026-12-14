# Demand-side purchase and deployment incentives: Japan, Korea, Australia (researched 2026-11-30)

`demand_side.csv`: 159 rows (JPN 119, KOR 26, AUS 14), national government only, local currency (full units), one
row per programme and year with source URL and basis. Used by `scripts/53_chart_subsidy_gdp.R` (grants and tax
expenditures; loans have no subsidy value here and are left out).

**Basis by country**
- **Japan: outturn.** Spending (執行額) from the Cabinet Office RS review-system CSVs
  (`https://rssystem.go.jp/files/{2024|2025|2026}/rs/<file>.zip`, no key), FY2021-FY2025, with project ID and the
  year's initial, supplementary and carried-in budget in the notes. Supplementary budgets are mostly spent the next
  fiscal year, so FY2025 supplementary money (CEV JPY 110bn, みらいエコ住宅2026 JPY 130bn) appears from FY2026. CEV
  FY2021 and industrial efficiency FY2022 are budget minus carry-forward (verify).
- **Korea: mostly budgets from press and NABO reports** (열린재정 was unreachable). The 2024 vehicle-subsidy outturn is
  reported directly; 2023 and 2025 are derived from NABO unused-budget figures; the 2022 vehicle figures are the
  government proposal. Most rows say verify.
- **Australia: Treasury and budget-paper estimates.** TEIS 2025-26 tax-expenditure estimates (EV FBT exemption, Small
  Business Energy Incentive); Cheaper Home Batteries 2025-26 = pre-election profile A$388.0m + MYEFO net change
  A$3,012.7m = A$3,400.7m (a forward estimate, verify); Budget Paper 3 for social-housing upgrades and Community Solar
  Banks.

**Calendar years:** Japan FY t (April-March) -> t; Korea's fiscal year is the calendar year; Australia FY t/t+1
(July-June) -> t.

**Totals (grants plus tax expenditures, loans excluded)**

| | 2021 | 2022 | 2023 | 2024 | 2025 |
|---|---|---|---|---|---|
| JPN (JPY 100m) | 1,021 | 2,400 | 5,783 | 6,693 | 6,303 |
| of which buildings efficiency and heat pumps | 262 | 1,121 | 3,374 | 4,153 | 3,182 |
| of which EVs, charging and hydrogen | 315 | 591 | 1,247 | 1,069 | 1,168 |
| KOR (KRW 100m) | 18,653 | 31,494 | 26,747 | 22,441 | 24,155 |
| of which zero-emission vehicles, charging, H2 stations | 15,642 | 28,280 | 24,277 | 20,020 | 22,132 |
| KOR renewable loans (face value, not counted) | n/a | 6,590 | 4,631 | 3,692 | 4,263 |
| AUS (A$m) | 0 | 290 | 737 | 1,404 | 4,953 |
| of which EV FBT exemption | 0 | 290 | 710 | 1,000 | 1,350 |
| of which Cheaper Home Batteries (forward estimate) | | | | | 3,401 |

**Dropped in the build (already in the ledgers):** Japan's grid-battery rows (SII grant decisions are in the Japan
ledger); Korea's feed-in tariff rows for 2019-2023 (in the Korea ledger from OECD QuIS).

**Excluded at research:** consumer levies and price relief (Japan's FIT/FIP surcharge, electricity, gas and fuel price
subsidies; Australia's Energy Bill Relief Fund), the retailer-funded Small-scale Renewable Energy Scheme, local-government
top-ups to Korea's vehicle subsidies, demonstrations (in RD&D).

**Gaps:** Japan FY2021 is thin and エコカー減税 is not compiled; Korea has no MOTIE outturns, no 2025 hydrogen-station
budget, no energy-efficiency loans or MOLIT green remodelling; Australia has no Cheaper Home Batteries payments to date
(the regulator publishes installations, not dollars), and Community Batteries, SME energy-efficiency grants and CEFC
Household Energy Upgrades Fund deployment by year are not compiled.
