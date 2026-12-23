# J6. Autos as a buyer of capital equipment

J1 measures how much of each supplier industry's *intermediate* sales the auto industry buys. Machine tools, dies, molds, welding equipment and robots are mostly sold as *capital equipment*: in the 2017 Use table 66-75% of machine tools', dies' and molds' use is equipment investment, which the Use table does not attribute to a buying industry. J6 fills that gap with three published sources. It is descriptive: shares of a single published measure, no scores, no causal reading.

| Part | Question | Source | Files |
|---|---|---|---|
| J6a | What share of US private investment in each equipment asset type is made by motor vehicles and parts (336M = NAICS 3361-3363)? | BEA detailed Fixed Assets, investment by industry and asset type, 1947-2025 | `J6a_fa_asset_shares.csv`, `J6a_fa_asset_shares_summary.csv`, `J6a_fa_asset_shares.png` |
| J6b | In 1997, what share of each capital-goods commodity did autos buy? | BEA 1997 Capital Flow Table (the last one BEA produced) | `J6b_capflow_1997_commodity_shares.csv`, `J6b_capflow_1997.png` |
| J6c | What share of robotic-equipment capital expenditure is made by autos? | Census ACES robotics Tables 2a/2b, 2019-2022 | `J6c_aces_robotics.csv` |
| J6d | How do these compare with J1's intermediate lead-customer shares for machine tools, dies and molds? | J1 output (read only) + J6a + J6b | `J6d_intermediate_vs_capital.csv` |

Script: `scripts/capability_space/diag_anchor_capex.R` (after `scripts/capability_space/fetch_capex.R`). Helpers: `R/capability_space/cs_capex.R`. Source fragments: `config/capability_space/sources/{bea_fixed_assets_detail,bea_capital_flow_1997,census_aces_robotics}.yml`.

## J6a. Investment by asset type (BEA detailed Fixed Assets)

**Method.**
- Investment in private nonresidential fixed assets, current dollars, by 74 BEA industries x NIPA asset type (`detailnonres_inv1.xlsx`, Datasets sheet; fixed-cost 2017 dollars from `detailnonres_inv2.xlsx` are kept as `autos_real_fixed_cost_2017` for the autos row).
- Share = autos' cell / the sum of the 74 published industry cells for that asset type and year (the file has no all-industry total). A share is NA, never imputed, if any cell is missing; none is missing in this vintage.
- `autos_rank_among_industries`: 1 + the number of industries with a larger cell (ties count in autos' favour).
- Production-equipment asset types: the NIPA industrial-equipment group (EI11-EI60) plus non-medical instruments (EP36). EI30 metalworking machinery covers machine tools, dies, molds, welding and other metalworking equipment in one asset type; it is the one closest to the auto industry's production capability.

**Descriptive results (current dollars; vintage 2026-12-21).** Autos' share of all-industry investment, and autos' rank among 74 industries in 2024:

| Asset type | 1997 | 2007 | 2017 | 2024 | 2025 | 2015-2024 | Rank 2024 |
|---|---|---|---|---|---|---|---|
| Metalworking machinery (EI30) | 20.2% | 15.6% | 25.6% | 23.1% | 23.1% | 24.9% | 1 |
| General industrial equipment (EI50) | 6.3% | 2.5% | 5.7% | 5.0% | 5.0% | 5.4% | 5 |
| Nonmedical instruments (EP36) | 3.4% | 0.1% | 3.9% | 2.9% | 2.9% | 3.4% | 9 |
| Other fabricated metals (EI12) | 2.2% | 6.3% | 2.2% | 1.9% | 1.9% | 2.8% | 16 |
| TOTAL EQUIPMENT (EQ00) | 2.1% | 1.5% | 1.8% | 1.4% | 1.3% | 1.7% | 21 |
| Internal combustion engines (EI22) | 2.2% | 0.5% | 1.2% | 0.9% | 0.9% | 1.0% | 9 |
| Special industrial machinery (EI40) | 1.0% | 0.4% | 0.9% | 0.7% | 0.7% | 0.8% | 22 |
| Electric transmission and distribution (EI60) | 2.1% | 0.0% | 0.1% | 0.0% | 0.0% | 0.0% | 23 |
| Steam engines (EI21) | 0.1% | 0.0% | 0.1% | 0.0% | 0.0% | 0.0% | 12 |
| Nuclear fuel (EI11) | 0.0% | 0.0% | 0.0% | 0.0% | 0.0% | 0.0% | n/a |

- Metalworking machinery (EI30): autos invested 5,981 million dollars in 1997, 4,443 in 2007, 8,680 in 2017, 8,690 in 2024 and 8,746 in 2025 (current dollars), against an all-industry sum of 29,562, 28,460, 33,953, 37,585 and 37,821.
- Equipment asset types where autos are the largest investing industry in 2024: Metalworking machinery (EI30, 23.1%); Photocopy and related equipment (EP31, 11.2%).
- EI30 since 1990: autos are the largest investing industry in every year except 2007, 2008, 2009; the share ranges from 14.2% (1992) to 33.2% (2003), and is 22.1%-23.1% in 2020-2025.
- Metalworking machinery is a small part of all private equipment investment (4.9% in 1997, 3.0% in 2017, 2.5% in 2024), so autos' share of total equipment investment (EQ00 row) is small.
- Some rows show what the caveat below means: autos' rank 1 in photocopy and related equipment (EP31) in 2024, non-medical instruments (EP36) at 0.1% in 2007 against 3.4% in 1997 and 3.9% in 2017, and electric transmission equipment (EI60) at 2.1% in 1997 and 0.1% in 2017 are features of BEA's allocation of the detail, not evidence about auto plants.

**Quality caveat (BEA readme, kept in every observation).** BEA does not publish these detailed industry-by-type estimates in its tables "because their quality is significantly less than that of the higher level aggregates"; they are "more likely to be either based on judgmental trends, on trends in the higher level aggregate, or on less reliable source data". Industry allocations are benchmarked to Census capital-expenditure surveys and to capital flow tables, the latest of which is 1997. Treat year-to-year movements in one cell with caution; levels and broad shifts over a decade are the defensible reading. Ownership basis: equipment leased from a lessor is counted under rental and leasing (5320), not under autos.

## J6b. 1997 Capital Flow Table (single benchmark)

**Method.** Sheet 180x123Combined: 180 I-O commodities x 123 using industries, millions of 1997 dollars, producers' prices, equipment, software and structures combined. Autos = 3361 (motor vehicle manufacturing) + 336A (motor vehicle body, trailer and parts manufacturing). Share = autos / the published Total (every Total equals its row sum). Each column is the industry that bought *or leased* the capital in 1997.

**Descriptive results (1997), equipment commodities with the largest auto shares:**
- Metal cutting machine tools (333512): 34.1% (2,134 of 6,260 million dollars); autos rank 1 against single using industries.
- Special tools, dies, jigs, and fixtures (333514): 23.8% (1,863 of 7,819 million dollars); autos rank 1 against single using industries.
- Rolling mill and other metalworking machinery (33351A): 18.0% (628 of 3,483 million dollars); autos rank 2 against single using industries.
- Industrial molds (333511): 16.9% (955 of 5,665 million dollars); autos rank 2 against single using industries.
- Metal forming machine tools (333513): 16.5% (351 of 2,121 million dollars); autos rank 2 against single using industries.
- Welding and soldering equipment (333992): 10.3% (246 of 2,398 million dollars); autos rank 2 against single using industries.
- Conveyors and conveying equipment (333922): 9.7% (489 of 5,062 million dollars); autos rank 1 against single using industries.
- Power-driven handtools (333991): 9.4% (220 of 2,346 million dollars); autos rank 2 against single using industries.

Machine tools and tooling stand out: in 1997 autos bought 34.1% of metal-cutting machine tools and 23.8% of special dies, tools, jigs and fixtures. This table is the only industry-by-commodity capital flow table on a NAICS basis; BEA did not produce a 2002 or later one, so the shares cannot be updated and 1997 commodity codes (333512, 333513) differ from the 2017 I-O code (333517).

## J6c. Robotic equipment (Census ACES, 2019-2022)

| Year | Autos ($m) | Autos RSE (%) | All industries ($m) | Autos' share of all | Autos' share of manufacturing | Autos' rank among published manufacturing lines |
|---|---|---|---|---|---|---|
| 2019 | 1,679 | 6.6 | 7,524 | 22.3% | 33.9% | 1 |
| 2020 | 1,485 | 7.9 | 9,853 | 15.1% | 30.0% | 1 |
| 2021 | 1,923 | 28.9 | 11,536 | 16.7% | 22.4% | 1 |
| 2022 | 1,990 | 21.6 | 12,960 | 15.4% | 27.3% | 1 |

- Largest other manufacturing line each year: 2019 Food manufacturing (311): 644; 2020 Food manufacturing (311): 688; 2021 Other miscellaneous manufacturing (3399): 1,275; 2022 Food manufacturing (311): 1,128.
- Autos' RSE by year: 2019 6.6, 2020 7.9, 2021 28.9, 2022 21.6 (percent). An RSE above 15% gives quality_flag caution. Cells marked D (disclosure), S/X (not published) or Z (positive but under $0.5 million) are kept with distinct statuses and value NA in the observations; the autos, manufacturing and all-industry lines are published numbers in every year.
- Ranks are among the published manufacturing detail lines; the durable- and nondurable-goods aggregates and lines that are not published are not ranked.
- Definitions: ACES asks companies for capital expenditure on robotic equipment as reported on the survey form; the autos line combines 3361-3363 (vehicles, bodies and trailers incl. RVs, parts) and cannot be split. Four years only; Census has not published robotics tables at the same path for 2023 or 2024.

## J6d. Intermediate lead-customer shares (J1) vs capital purchases

| Equipment | J1 2017: motor vehicles' share of intermediate sales (all-origin / domestic) | J1 2017: equipment investment share of total use | CFT 1997: autos' share of investment purchases | FA EI30 1997: autos' share | FA EI30 2017: autos' share |
|---|---|---|---|---|---|
| Machine tools | 10.6% / 10.1% | 71.3% | 29.7% | 20.2% | 25.6% |
| Special dies, tools, jigs and fixtures | 13.4% / 13.4% | 75.0% | 23.8% | 20.2% | 25.6% |
| Industrial molds | 0.3% / 0.3% | 65.9% | 16.9% | 20.2% | 25.6% |

- Autos' share of *investment* purchases in 1997 is 2.8 times their 2017 share of *intermediate* sales for machine tools, 1.8 times for dies, tools, jigs and fixtures, and 64 times for industrial molds (16.9% vs 0.3%). The years differ (1997 vs 2017), so the ratios are rough contrasts, not a time comparison. Because 66-75% of these commodities' use is equipment investment, an intermediate-only reading (J1) leaves most of autos' purchases of tooling out of view.
- The FA EI30 column is the whole metalworking-machinery asset type (the same value in every row) and the only annual series. In 1997 it gives autos 20.2%; the capital flow table gives autos 23.4% of all metalworking-machinery commodities together (3335xx: 5,931 of 25,348 million dollars). The two 1997 figures differ in prices (BEA asset prices vs producers' prices) and in ownership vs use (leased equipment).
- The columns differ in year (1997 vs 2017), prices (producers' prices vs BEA asset prices), basis (commodity output vs asset type) and coverage (intermediate vs investment): read them side by side; do not subtract or combine them.

## Caveats
- **Partly modelled BEA detail (J6a).** See the quality caveat above; the annual series is a BEA allocation, not a survey of auto plants.
- **1997 vintage (J6b).** The commodity detail is a single 1997 benchmark; the auto industry's equipment mix may have changed since, and robotics, electronics and EV-specific equipment are not identified separately in 1997.
- **ACES robotics definitions (J6c).** Company-reported robotic equipment, four years, wide RSEs for autos in 2021-2022.
- **Autos are combined 3361-3363 in every source** (BEA 336M; CFT 3361 + 336A; ACES '3361, 3362, 3363'): vehicle assembly cannot be separated from parts, bodies, trailers and RVs.
- **Ownership and leasing.** BEA Fixed Assets assign leased equipment to the lessor; the 1997 CFT assigns it to the lessee; ACES counts companies' own capital expenditure.
- **Not measured here:** where the equipment was made (imported vs domestic machine tools and robots), equipment stocks, or any effect of auto investment on the equipment industries.

Vintages: bea_fixed_assets_detail 2026-12-21, bea_capital_flow_1997 2026-12-21, census_aces_robotics 2026-12-21.
