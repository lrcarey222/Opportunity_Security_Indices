# China subsidy-value ledger: summary

`chn_awards.csv` has **189 rows**, with amounts in full CNY (USD where the source is denominated in USD). It is built by
`scratchpad\chn_tools\build_chn.py`, which exec's `build_chn_part2.py`; run it with `python -I build_chn.py <out_dir>`.
Totals come from `totals_chn.py`. Downloaded sources are in `chn\dl\`: MOF attachment, PBOC Q4-2025 MPR, CDB and CEXIM
2024 annual reports, the BU CGEF brief, and 24 company annual reports in `dl\ar\`.

## Row counts

**By status:**

| Status | Rows | Notes |
|---|---|---|
| awarded | 60 | |
| binding | 16 | |
| firm_reported | 48 | 6 firms x 8 years |
| devolved | 32 | |
| consumer_levy | 11 | |
| consumer_relief | 5 | |
| announced | 17 | Memo and QC rows, not counted (see below) |

**By instrument:** grant 92, tax_credit 51, production_payment 17, loan 16, equity 5, other 8.

**Other counts**
- 116 rows carry "verify" and 69 are flagged ESTIMATE.
- 3 rows are 2026 items: the NEV purchase-tax halving, the CERF scope extension and the 2026 trade-in.
- 3 rows are dated before 2018. These are memo rows: the 2016 and 2017 MIIT clearing tranches and the 2017 NKRDP call.
- 6 rows are foreign (CGEF overseas lending, in USD).

**What the 17 "announced" rows are**
- 5 CEEPR QC notes.
- 5 MIIT vehicle-year clearing memos (the cash is already in the MOF rows).
- 2 all-sector SOE capital-injection memos.
- The UHV memo and the NKRDP call memo.
- The 3 2026 items, of which one is the CERF extension.

None of these are subsidy rows.

**Conventions**
- Programme-year rows carry award_date YYYY-12-31; China's fiscal year is the calendar year.
- MOF tables are in 亿元 (yi); they are converted at 1 yi = 100,000,000 CNY.
- Rows derived from a "% of prior year" column say so in the notes.

## Totals by block: counted statuses (awarded + binding), face value, bn CNY

| Block | 2018 | 2019 | 2020 | 2021 | 2022 | 2023 | 2024 | 2025 | 2018-25 |
|---|---|---|---|---|---|---|---|---|---|
| A. NEV purchase subsidies, central cash incl. clearing (节能减排补助资金) | 51.9 | 52.0 | 43.2 | 65.1 | 68.9 | 38.1 | 37.0 | 23.5 | 379.8 |
| B. NEV vehicle purchase-tax exemption | 17.0 | 16.0 | 20.0 | 50.0 | 87.9 | 121.8 | 160.0 | 185.0 | 657.7 |
| C. Car trade-in, central share (NEV + ICE) | - | - | - | - | - | - | 73.5 | 145.1 | 218.6 |
| D. 2022 budget clearance of renewable subsidy arrears | - | - | - | - | 212.0 | - | - | - | 212.0 |
| E. VAT refunds: wind, nuclear, 2018 solar (central half) | 6.3 | 5.7 | 6.2 | 8.0 | 8.8 | 9.9 | 10.9 | 12.2 | 67.9 |
| F. Clean-heating pilots (50% of 大气污染防治资金, est.) | 10.0 | 12.5 | 12.5 | 13.8 | 16.5 | 16.5 | 17.0 | 17.0 | 115.8 |
| G. Fossil producer support (unconventional gas, coal-closure fund) | 16.0 | 15.7 | 14.5 | 8.8 | 10.3 | 5.4 | 4.6 | 4.3 | 79.6 |
| **Grant/tax/production subtotal (A-G)** | **101.2** | **101.9** | **96.5** | **145.6** | **404.4** | **191.8** | **302.9** | **387.0** | **1,731.3** |
| I. Domestic concessional loans, face/stock (CERF balances, CDB, CEXIM 2024) | - | - | - | 85.5 | 309.7 | 541.0 | 698.3 | - | 1,634.5 |
| K. Equity: MOF stakes in national guidance funds (face) | - | 22.5 | 10.0 | - | - | - | - | - | 32.5 |
| **All counted, face value** | 101.2 | 124.4 | 106.5 | 231.1 | 714.1 | 732.8 | 1,001.2 | 387.0 | **3,398.3** |

**Rows in USD (counted)**
- H. RD&D: Mission Innovation 2018 total, **6.3 bn USD**.
- J. Overseas CDB/CEXIM energy loans (foreign): **19.4 bn USD**.

**Parts of the subtotal that need care**
- ICE trade-in (non-EV transport set-aside): 79.7 bn CNY (2024 25.3, 2025 54.4).
- Fossil producer support (block G): 79.6 bn CNY. Part of block F also funds gas switching.
- Block D is the only renewable-deployment budget money. Surcharge-funded feed-in premiums stay out as consumer_levy.

**Indicative subsidy value** (grants and tax at full value; ratios from `chn_ratios.md`)
- Blocks A-G: 1,731.3 bn CNY.
- CERF at 1.0% a year on the balances: +14.7 bn CNY.
- CEXIM at 0.5%: +0.6 bn CNY.
- CDB at 0%: nothing.
- Guidance funds at 15%: +4.9 bn CNY.
- Total: **about 1,751 bn CNY for 2018-2025**, plus 6.3 bn USD of RD&D (2018 only) and about 1.9 bn USD overseas (at 10%).

**What drives it**
- The NEV purchase-tax exemption, 658 bn CNY: 38% of the grant-type total, and largely estimated for 2018-21 and 2024-25.
- Central NEV purchase subsidies: 380 bn CNY.
- Car trade-in: 219 bn CNY (estimated).
- The 2022 arrears clearance: 212 bn CNY (estimated).

## Not counted by default (sensitivities and memos), bn CNY, 2018-2025

| Status | What | 2018-25 |
|---|---|---|
| devolved | Local VAT halves (wind 42.7, nuclear 23.9, solar 1.3) | 67.9 |
| devolved | Local trade-in co-funding (10%) | 24.3 |
| devolved | Hefei NIO equity 2020 | 7.0 |
| devolved | Shale-gas resource tax cut (a local tax) | 3.6 |
| devolved | Local NEV purchase and charging subsidies | no national total (amount blank) |
| **devolved total** | | **102.9** |
| firm_reported | CATL 29.2, BYD 17.7, LONGi 3.1, Tongwei 1.9, Goldwind 1.5, China Northern Rare Earth 1.4 | **54.9** |
| consumer_levy | Renewable surcharge spending (2019-25) | 1,086.8 |
| consumer_levy | Rural-grid repayment levy (2021, 2023, 2024 only) | 69.6 |
| consumer_relief | Fishery fuel-related fund (2018, 2019, 2022) | 23.0 |
| consumer_relief | Oil-price mechanism and residential cross-subsidy | memo, no amount |

**Firm-reported rows: what they measure**
- The amount is the "government grants recognised in P&L" line from each company's non-recurring items table, taken from the
  3-year comparatives in the 2019, 2021, 2023 and 2025 annual reports.
- It mixes all levels of government and is recognised over time, not when cash is received.
- From 2023, BYD and Tongwei moved most grants to "recurring, related to daily activities", which this line excludes.
  - BYD's recurring grants were reported at about 10.4 bn CNY (104.06 yi) for 2024, probably including the VAT
    super-deduction (verify).
  - Tongwei's were 1.01 bn CNY in 2023.
  - Both firms are therefore understated in later years.
- The CATL 2025 report restates 2023 at 5.91 bn against 5.72 bn in the original 2023 report.

## CEEPR RC-2026-10 China comparison (QC)

CEEPR covers China's clean-manufacturing subsidies for 2018-2025, in 2024 USD and at subsidy value. It draws on firm
disclosures that mix all government levels and includes below-market equity. It excludes R&D, demand-side incentives and
land.

| Technology | CEEPR China 2018-25 (bn 2024 USD) | Closest ledger evidence |
|---|---|---|
| Batteries | ~31.6 (derived: 119.7 - 70.3 - 3.85 - 14.0; cross-check 10m USD/GWh x 3,253 GWh = ~32.5) | CATL firm-reported grants 29.2 bn CNY (~4.2 bn USD). CEEPR also counts tax, loans, equity and the rest of the market |
| Electric vehicles | ~70.3 (derived: below-market equity 45.7 = 65%) | BYD non-recurring grants 17.7 bn CNY (~2.5 bn USD). No central manufacturing grants found; central EV support here is demand-side (A, B, C) |
| Rare earths and magnets | 3.85 | China Northern Rare Earth grants 1.4 bn CNY (~0.2 bn USD) |
| Wind equipment | 14.0 | Goldwind grants 1.5 bn CNY (~0.2 bn USD), plus Goldwind VAT refunds booked separately |
| **Total** | **119.7** (annual 5.9 in 2018 rising to 25.2 in 2025) | |

**Reading the comparison**
- The central ledger and CEEPR barely overlap.
  - China's central budget money goes mostly to demand and deployment: NEV purchase, tax exemption, trade-in, arrears and
    heating.
  - CEEPR's manufacturing subsidies come mainly from below-market equity and firm-level grants, which are largely provincial
    and local.
- The devolved and firm_reported rows are the bridge. CEEPR is QC on overlap only, not a scope limit.
- The six firms' reported grants (54.9 bn CNY, about 7.8 bn USD) are a small slice of CEEPR's 119.7 bn USD. Equity
  shortfalls, preferential tax rates and loan-cost gaps explain most of the gap.

## Gaps (largest first)

1. **NEV purchase-tax exemption, 2018-2021 and 2024-2025, are estimates.**
   - Only 2022 (87.9 bn) and 2023 (121.8 bn) are STA figures.
   - The 2024-27 package was officially estimated at 520 bn CNY.
   - Replace the estimates if STA publishes annual figures.
2. **Car trade-in central spending (2024-25) is estimated** from vehicle counts, subsidy rates and the 9:1 split. No outturn
   was found.
3. **The 2022 arrears clearance (212 bn) is inferred** from the surcharge-fund spending jump. Check whether the 2023
   'other government-fund' total (about 2,710 yi) also contained budget transfers.
4. **Central NEV rows use the whole 节能减排补助资金 line.**
   - In 2018-19 it also funded non-NEV items (87.75 yi of one-off projects in 2019).
   - From 2021 it includes fuel-cell demonstration rewards (e.g. 11.42 yi in the 2024 advance notice) and charging rewards.
   - Use the notice attachments to split them; the MOF xlsx for 2024 is in `dl\`.
5. **RD&D:** only 2018 is covered (Mission Innovation, 6.3 bn USD). No series was found for the MOST National Key R&D
   Programme energy special projects, NSFC or CAS in 2019-2025.
6. **Tax concessions not quantified:**
   - High-tech enterprise 15% CIT for energy firms, Western Development 15%.
   - The 2023-27 advanced-manufacturing VAT super-deduction, which applies to battery, PV and wind makers. STA reports
     1,109 bn CNY for all advanced manufacturing in 2024.
   - Large-hydro VAT refunds, coal resource-tax relief, NEV vehicle-and-vessel tax exemption (local).
   - The VAT refund estimates for wind and nuclear are rule-of-thumb only (about 0.015 CNY/kWh).
7. **Loans:**
   - CERF balances for 2021-23 are recalled PBOC MPR figures; 2024 is a Sep figure and 2025 is missing.
   - Coal relending balances were not retrieved.
   - CDB and CEXIM are covered for 2024 only.
   - ADBC green lending is not compiled.
   - CGEF overseas lending is covered to 2023 only and is sovereign-only.
8. **SOE capital injections:** only 2023-24 central totals, as all-sector memos. The energy share and 2018-22 are missing.
9. **Clean heating:** the 50% share of the air-pollution fund is an assumption. The coal-closure fund for 2018-20 is an equal
   split of the 1,000 yi programme at an assumed 65% coal share.
10. **Unconventional gas:** the 2018-19 fund (可再生能源发展专项资金) was mixed with renewables, and the split is unknown.
11. **Devolved coverage is illustrative.** There is no national total for provincial and local NEV, battery or rare-earth
    support. CEEPR excludes land subsidies, as do we.
12. **2018 renewable-surcharge spending** was not retrieved.

## Sources (main)

**MOF final accounts (yss.mof.gov.cn)**
- Central-to-local transfer final-accounts tables for 2019, 2020, 2021, 2022, 2024 and 2025, plus the 2024 budget
  explanation.
- Central government-fund expenditure final accounts for 2020, 2021, 2022 (central level), 2024 and 2025.
- 2024 central state-capital final-accounts explanation.

**MOF notices and MIIT**
- Caijian [2023] 336 with its xlsx attachment, Caijian [2025] 141 and Caijian [2022] 185.
- MIIT 2016-2020 NEV clearing (via Jiemian).

**Tax and trade-in**
- STA via CSIS (Kennedy 2024) and People's Daily: NEV purchase tax 2022 and 2023, cumulative 2014-2023-H1.
- MOFCOM/Xinhua trade-in statistics for 2024 and 2025.

**Banks and lending**
- PBOC Q4-2025 Monetary Policy Report.
- CDB and CEXIM 2024 annual reports (HKMA copies).
- Boston University CGEF briefs (2019, 2020, 2024).

**Companies and research**
- Company annual reports from cninfo: CATL 300750, BYD 002594, LONGi 601012, Tongwei 600438, Goldwind 002202, China
  Northern Rare Earth 600111.
- MIT CEEPR RC-2026-10 (text in `scratchpad\ceepr\paper.txt`).
- CSIS "The Chinese EV Dilemma" (2024).
- Mission Innovation China page.
