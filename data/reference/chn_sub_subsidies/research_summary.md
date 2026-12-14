# China subnational and firm-reported subsidy ledger, 2018-2025: summary

The ledger is `chn_sub_awards.csv`, with **336 rows** and amounts in full CNY. It is built by
`scratchpad\chn_sub_tools\build_sub.py`, which runs `firm_data.py`, `equity_data.py`, `equity_data2.py` and
`programme_data.py`. Run it with `python -I build_sub.py <out_dir>`. Totals come from `totals_sub.py <csv>`.

Downloaded sources are in `scratchpad\chn_sub_dl\`:

- `ar\`: 116 cninfo annual reports for 29 firms. The 24 reports for the six firms covered earlier are reused from
  `chn\dl\ar`.
- `hk\`: 12 HKEX annual reports.
- `sec\`: 20-F filings for NIO, XPeng and Li Auto.
- `all.jsonl` and `oi2.txt`: the extraction outputs.

The central ledger is `osi-worktrees\ausub\data\reference\chn_subsidies\awards_source.csv`. No central row is repeated
here.

## Row counts

| Channel | Status | Rows |
|---|---|---|
| 1. Firm-reported government grants | awarded | 309 (42 firms x up to 8 years) |
| 2. Local equity and loans | awarded | 7 |
| 3. Itemised local programmes | awarded | 11, of which 3 have amounts (2 NEV top-up estimates, 1 fuel-cell matching estimate); 8 have blank amounts because no outturn was found |
| Memo rows | announced | 9 |

**What the 9 memo rows are**

- Zhaoqing loan.
- CALB Hefei buy-back (2026).
- GAC Aion round.
- Gotion Nanjing 2026 and Hefei 2026.
- Hefei placeholder.
- Shenzhen QC row.
- Trade-in local share (already in the central ledger's devolved rows).
- Land and power discounts.

**Other row notes**

- There are no `memo_in_firm_grants` rows. No itemised local programme with an amount was found to be paid to a
  channel-1 firm. The fuel-cell matching row notes a small, unnetted overlap.
- 2026 items: the Gotion and CALB rows are dated 2026 and listed separately as memo.
- Channel-1 basis, one code per firm-year in the notes:
  - PL, total of the grants note: 66 rows.
  - OI, other-income grants: 84 rows.
  - OI+NOI, other income plus non-operating income: 15 rows.
  - OI+OFF, other income plus cost and finance offsets: 2 rows.
  - NR, the non-recurring line only and a lower bound: 104 rows.
  - IFRS, IFRS/US GAAP grant notes for HK- and US-listed firms: 27 rows.
  - IFRS+OFF, grants deducted from costs (CALB): 5 rows.
  - PROXY, other operating income (NIO): 5 rows.
  - CASH, cash grants received (GAC 2020): 1 row.

## Totals, 2018-2025 (counted rows: status awarded, amount present)

USD uses IMF annual average rates: 6.62, 6.91, 6.90, 6.45, 6.73, 7.05, 7.19, 7.18 (2025 verify). USD figures are
nominal, not CEEPR's 2024 dollars.

| Channel / group | Face, bn CNY | Subsidy value, bn CNY | Subsidy value, bn USD |
|---|---|---|---|
| 1. Firm grants: batteries (cells and materials) | 58.12 | 58.12 | 8.30 |
| 1. Firm grants: lithium refining (Ganfeng, Tianqi) | 3.27 | 3.27 | 0.47 |
| 1. Firm grants: EVs (attributable share) | 54.46 | 54.46 | 7.72 |
| 1. Firm grants: solar | 28.51 | 28.51 | 4.08 |
| 1. Firm grants: wind | 4.87 | 4.87 | 0.71 |
| 1. Firm grants: rare earths | 2.86 | 2.86 | 0.41 |
| **Channel 1 subtotal** | **152.09** | **152.09** | **21.69** |
| 2. Local equity and loans (EV 23.21 face, battery 1.91 face) | 25.12 | 0.69 | 0.10 |
| 3. Local NEV purchase top-ups, 2018-19 (estimate) | 11.69 | 11.69 | 1.74 |
| 3. Local fuel-cell demonstration matching, 2024 (estimate) | 1.14 | 1.14 | 0.16 |
| **Total subnational and firm-reported** | **190.0** | **165.6** | **23.7** |

**Channel 1 by year**

| | 2018 | 2019 | 2020 | 2021 | 2022 | 2023 | 2024 | 2025 |
|---|---|---|---|---|---|---|---|---|
| bn CNY | 4.3 | 5.1 | 5.9 | 10.5 | 16.1 | 34.3 | 36.2 | 39.7 |
| bn USD | 0.65 | 0.74 | 0.85 | 1.63 | 2.39 | 4.87 | 5.04 | 5.53 |

The step-up in 2023 comes from three sources:

- BYD: 4.6 bn, then 10.7 bn in 2024 and 12.6 bn in 2025.
- CATL: 6.3 bn, then 8.1 bn and 8.7 bn.
- CALB: 5.6 bn in 2023.

**Channel 1 on other bases, bn CNY**

| Group | Full firm grants, before EV attribution | Non-recurring line only | Cash grants received (where disclosed) |
|---|---|---|---|
| EV | 122.98 | 73.51 | 67.40 |
| Batteries | 58.61 | 45.99 | 22.28 |
| Lithium refining | 3.27 | 3.27 | 4.10 |
| Solar | 29.61 | 20.73 | 32.52 |
| Wind | 4.87 | 3.29 | 1.50 |
| Rare earths | 2.86 | 2.69 | 1.71 |

- Using the non-recurring line only, as the earlier six-firm pass did, would understate the total by about a quarter.
  BYD, SAIC, Tongwei and CATL moved grants to "recurring" from 2023.
- Cash grants are often far above P&L recognition because asset-related grants are deferred:
  - BYD received RMB 10.0 bn in 2022 and 10.4 bn in 2023 against 1.7 bn and 4.6 bn recognised.
  - Jinko received 4.2 bn in 2023.
  - Trina received 1.0-1.6 bn a year from 2020.
- Cash is in the notes for 205 firm-years, but coverage is incomplete. Several large firms are missing: SAIC, CATL
  2020-25, BYD 2024-25 and Geely.

**Largest firms, counted, 2018-25, bn CNY**

| Firm | bn CNY | Note |
|---|---|---|
| CATL | 30.1 | |
| BYD | 27.8 | 0.45-0.80 EV share; full 37.6 |
| Jinko | 10.0 | |
| CALB | 9.5 | |
| SAIC | 5.8 | EV share; full 33.3 |
| EVE | 5.6 | |
| Gotion | 5.4 | |
| Li Auto | 4.4 | |
| LONGi | 4.0 | |
| Tongwei | 3.5 | |
| GAC | 3.4 | EV share |
| XPeng | 3.4 | |
| TCL Zhonghuan | 3.2 | |

**Attribution rules for multi-segment firms.** The shares are in each row's notes and in `firm_data.py`; all are
"verify".

- BYD: 0.45 for 2018-20, 0.70 for 2021, 0.80 for 2022-25. This uses the auto and battery revenue share times the NEV
  share of BYD car sales, rounded up for NEV-heavy itemised grants. The handset arm is excluded.
- SAIC: the NEV share of group wholesale, from 3% in 2018 to 36% in 2025.
- GAC: the NEV (Aion) share of consolidated revenue, from 5% to 45%.
- Great Wall: the NEV share of sales, from 2% to 30%.
- Geely Auto (which consolidates Zeekr): the NEV share of sales, from 5% to 55%.
- Chery: 22% in 2024 and 30% in 2025.
- Seres: from 5% to 95%.
- Tongwei: solar share from 0.60 to 0.90 (the rest is aquafeed).
- TCL Zhonghuan: 0.90.
- Shanshan: 0.80, then 0.60 from 2021, when it added polarisers.

## Combined national and subnational total

From the central ledger summary:

| Item | bn CNY |
|---|---|
| Central counted, indicative subsidy value | about 1,751 |
| Plus this ledger | 165.6 |
| **National and subnational, before optional additions** | **about 1,917** |

The total excludes the central ledger's own devolved and firm_reported rows. Optional additions from the central
ledger's devolved rows, not repeated here:

- Local VAT halves for wind, nuclear and solar generation: 67.9 bn.
- Local trade-in co-funding: 24.3 bn.
- Shale-gas resource-tax cut: 3.6 bn.

**How the ledgers fit together without double counting**

- The central ledger's 48 firm_reported rows (6 firms) and its devolved Hefei-NIO and local-top-up rows are
  superseded by rows here. They are not counted centrally, so nothing is counted twice.
- Central NEV purchase subsidies paid to automakers are booked by firms as revenue, not as grants. They are not in
  channel 1.
- Firm-reported grants include some central money: central R&D project grants and central industrial upgrading funds
  paid to firms. The central ledger does not itemise these firm-level payments, so the overlap is small but nonzero.
- Goldwind's wind VAT refunds are excluded here because the central ledger counts the VAT refund nationally.

## Comparison with CEEPR RC-2026-10 (China, 2018-2025, bn 2024 USD, subsidy value)

| Group | CEEPR | This ledger, bn USD nominal | Coverage |
|---|---|---|---|
| Batteries (cells, modules, packs, active materials) | about 31.6 (derived) | 8.30 firm grants + 0.03 equity | 14 battery firms incl. CATL, BYD-battery via EV row, CALB, EVE, Gotion, Sunwoda and 8 materials firms. Lithium refining (0.47) is outside CEEPR scope. |
| EVs | about 70.3, of which below-market equity 45.7 and the rest about 24.6 | 7.72 firm grants (attributable) + 0.07 equity + 1.74 local NEV top-ups (consumer, outside CEEPR scope) | 10 automakers. Full, unattributed grants are 122.98 bn CNY, about 17.5 bn USD. |
| Wind (nacelles, blades) | 14.0 | 0.71 | Goldwind, Mingyang, Sany Renewable, Windey. Envision is not listed and has no data. |
| Rare earths and magnets | 3.85 | 0.41 | 6 firms (Northern RE, China RE, China RE Nonferrous, Shenghe, JL Mag, Yunsheng). |
| Solar | not covered by CEEPR | 4.08 | 8 firms. |
| **Total, CEEPR groups** | **119.7** (5.9 in 2018 rising to 25.2 in 2025) | **about 17.2** firm grants + equity in battery, EV, wind and rare earths | |

**Reading the comparison**

- **Grants explain only part of CEEPR's total.**
  - Ledger firm grants for battery, EV, wind and rare earths are about USD 17 bn (2018-25), or about 30 bn using
    unattributed EV-firm totals.
  - CEEPR's non-equity China total is about USD 74 bn (119.7 - 45.7).
  - Part of the difference is CEEPR's extrapolation to the uncovered market. Firms outside this sample include SVOLT,
    REPT, Farasis, Hithium, Envision, Changan, BAIC, Dongfeng, Leapmotor and the many magnet makers.
  - The rest is tax benefits: 15% high-tech CIT, the advanced-manufacturing VAT super-deduction (BYD, CATL, LONGi,
    Gotion and others report hundreds of millions to billions a year in other income), and loan-cost gaps.
- **Equity is the largest gap.**
  - CEEPR's EV equity figure (45.7) comes from return-on-capital shortfalls at state-owned carmakers, not from new
    injections.
  - The deal-level local injections here have low ratios because their terms are debt-like: NIO at a guaranteed 8.5%
    or 7.5%, XPeng at 4%.
  - See `chn_sub_ratios.md` for a rough SAIC calculation that shows the order of magnitude CEEPR captures.
- **Wind is the starkest gap.** Listed turbine makers report small grants: about USD 0.7 bn over 8 years. CEEPR's 14.0
  must rest mainly on tax and financing benefits and market extrapolation; this should be checked.
- **Batteries are the closest match.** CATL alone recorded about USD 4.3 bn. Its recent grants (8-9 bn CNY a year)
  match CEEPR's view that support rose every year.

**Annual profile.** Ledger channel 1 rises from USD 0.65 bn (2018) to 5.5 bn (2025). CEEPR rises from 5.9 to 25.2. Both
increase every year, and the ledger's growth is steeper.

## Gaps (largest first)

1. **Local SOE carmaker equity (CEEPR-style return shortfall) is not estimated.** This covers SAIC (Shanghai), GAC
   (Guangzhou), BAIC (Beijing), Chery (Wuhu) and JAC (Anhui). It is likely tens of billions of CNY a year.
2. **Battery, EV and wind firms not covered:**
   - Batteries: SVOLT, REPT, Farasis, Hithium, Envision AESC.
   - EVs: Changan/Avatr, BAIC/Arcfox, Dongfeng/Voyah, Leapmotor, Neta, WM (bankrupt), Chery before 2024, CALB before
     2021.
   - Wind: Envision (unlisted), Dongfang, Shanghai Electric Wind.
   - Rare earths: Xiamen Tungsten, Zhenghai Magnetic, Ningbo Yunsheng 2018.
   - Late listers have no early years: Hunan Yuneng 2018-19, Jinko 2018, Trina 2018, Daqo 2018, Sany 2018-19, XPeng
     2018-19, NIO 2018-20, and Li Auto 2018-22 (Li 2021-22 "others, net" includes VAT refunds and was not entered).
3. **The NR-basis rows are lower bounds.** There are 104 of them, mostly SSE-format reports where the other-income note
   was not parsed. The largest are:
   - CATL 2024-25: other income is 9.97 bn and 10.60 bn including the VAT super-deduction, against 8.13 bn and 8.70 bn
     used.
   - Great Wall 2018-25: cash grants are 2.6-4.3 bn a year.
   - GAC 2018-21, LONGi 2018-22, Trina 2019-23 and TCL Zhonghuan 2018-23.
4. **Local equity coverage is illustrative.** It has 7 counted rows. Not compiled:
   - CATL's local JVs (Yibin, Guizhou, Xiamen, Luoyang).
   - CALB's other city bases (Chengdu, Wuhan, Jiangmen).
   - Gotion's local stakes, the Changzhou (Li Auto) and Chongqing (Seres, Avatr) arrangements, and local stakes in
     solar plants (Leshan, Baotou, Ordos).

   A systematic proxy is the cash-flow line "cash received from minority shareholders' investment in subsidiaries"
   (子公司吸收少数股东投资收到的现金) in the same annual reports. It was not extracted.
5. **Channel 3 outturns are missing.** Local NEV vouchers (2020-23), charging, distributed-PV, storage, hydrogen and
   provincial feed-in top-ups have rows but no amounts. Provincial final accounts (节能环保支出 lines) or DRC reward
   catalogues could fill them; the Shanghai catalogues give kW and rates, not RMB.
   - The 2018-19 local NEV top-ups use the CSIS 15% assumption.
   - The fuel-cell matching row assumes 1:1 everywhere.
6. **EV attribution shares are rough** and drive the EV total. Full firm totals are given in every row note.
7. **Land and electricity discounts** are memo only. Some power discounts appear as grant offsets against cost of
   sales in channel 1 (Tongwei 2021: RMB 703 m).
8. **USD figures are nominal**, not CEEPR's deflated 2024 dollars. The difference is about +5-15% for early years.

## Sources

- **Company annual reports**
  - cninfo (static.cninfo.com.cn) for 35 A-share firms. The URL is in each row: the report that carries the year as
    the current or prior period.
  - HKEX (www1.hkexnews.hk) for Geely Auto, CALB, GCL Tech and Chery.
  - SEC EDGAR 20-F filings for NIO (2020, 2022, 2025), XPeng (2022, 2025) and Li Auto (2020, 2022, 2025).
- **Equity and loans**
  - NIO 20-F for the Series A and B terms; XPeng 20-F note 17 for Guangzhou GET.
  - Caixin and Reuters, and IT Home, for the Tesla Shanghai loans.
  - itiger, 10jqka and eastmoney for the CALB Xiamen and Hefei and Gotion Nanjing and Hefei items.
  - Wallstreetcn and People's Daily for GAC Aion.
- **Local programmes**
  - CSIS (Kennedy, 2024, "The Chinese EV Dilemma") for the local rebate assumption and NIO.
  - Shenzhen finance bureau (2018 final accounts; the 2018 NEV policy notice).
  - Shanghai DRC renewable reward catalogues; Shanghai fuel-cell fund rules (sheitc); MOF fuel-cell demonstration
    notice (gov.cn 2020-09).
  - Shanghai BEV replacement subsidy (The Paper, 2024).
- **QC:** MIT CEEPR RC-2026-10 (text in `scratchpad\ceepr\paper.txt`).

Kiel Institute and Rhodium were not consulted in this pass, for lack of time; they are next for gap 1.
