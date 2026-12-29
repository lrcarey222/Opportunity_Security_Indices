# Validation log

Spot checks of module observations against independently published figures, made by the acquisition and diagnostic scripts' authors during the build (2026-12-15/16). A check passes when the module value equals the published figure up to rounding. Re-run the relevant fetcher's tests to repeat the structural checks; the figures below were compared by hand.

| # | Source | Check | Module value | Reference | Result |
|---|---|---|---|---|---|
| 1 | `bea_gdp_by_industry` | Value added, motor vehicles, bodies and trailers, and parts (3361MV), 2022 | $167bn | BEA GDP by Industry interactive table, same vintage | pass |
| 2 | `bls_ip_via_fred` | Labor productivity index, NAICS 3361, 2025 | 100.975 | FRED series IPUEN3361L000000000 | pass |
| 3 | `census_cbp` | Michigan, NAICS 3361, employment, 2022 | 41,251 | CBP 2022 published table | pass |
| 4 | `bls_oews` | Employment, NAICS 336100 (latest release) | 284,300 | OEWS industry-specific estimates | pass |
| 5 | `bls_oews` | Mechanical engineers (17-2141) in 336100 | 4,330 | OEWS industry-specific estimates | pass |
| 6 | `census_trade_hs` | US imports of HS 870380 (BEV), 2024; of which China | $22.81bn; $111M | Census USA Trade Online | pass |
| 7 | `census_trade_hs` | US imports of HS 850760 (Li-ion), 2024; of which China | $23.61bn; $16.32bn | Census USA Trade Online | pass |
| 8 | `census_ecn` | Manufacturing shipments, 2022 Economic Census | $7.049T | Economic Census 2022 core statistics | pass |
| 9 | `acs_pums_ind_occ` | Manufacturing employment, 2023 | within 0.1% | ACS table C24030 (2023 1-year) | pass |
| 10 | `uspto_patentsview` | Utility patent grants, 2023 | 312,067 | USPTO PatentsView totals (fetcher spot check in `qa/acquisition_log.tsv`; `qa/uspto_patentsview_validation.csv` holds only schema issues, none) | pass |
| 11 | `cs_derived_bea_io` | Recomputed total requirements vs BEA-published, 2017 | a few percent lower | BEA 2026 total requirements table | documented difference: the recompute uses the 2024 make/use release (the one with a matching domestic table); vintages never mixed (`qa/bea_io_requirements_recompute.csv`, `F_production_network/F2_qa_recomputed_total_vs_api_2017.csv`) |
| 12 | `bea_nipa_industry_employment` | NAICS 3361–3363 FTE vs SIC 1987 series, overlap years 1998–2000 | ratio 1.27–1.29 | Edition overlap (`A_industrial_transformation/A5_edition_overlaps.csv`) | documented: editions kept as separate segments, not spliced |
| 13 | Diagnostics | Output decomposition residual (output − LP − hours) | < 1e-5 | identity | pass |
| 14 | `oecd_stan` | USA value added, ISIC C29, 2017 and 2022 (current USD) | $147.7bn; $154.3bn | Module `bea_gdp_by_industry` 3361MV: $159.1bn; $166.6bn | documented difference: STAN is about 7% lower in both years, and 2017–2022 growth agrees (+4.5% vs +4.7%). The gap is in compensation (−$6.5bn in 2017) and gross operating surplus (−$4.5bn); net production taxes differ by only $0.4bn, so valuation is not the explanation. This fits the C29 vs NAICS 3361–3363 boundary (`concordances/isic4_naics_stan.csv`) and the OECD's earlier national-accounts vintage. Use STAN for cross-country ratios and BEA for US levels |
| 15 | `oecd_stan` | Korea, manufacturing (C) value added and employment, 2022 | KRW 616tn; 4.50M persons | Order of magnitude against Korea's GDP (manufacturing about a quarter) | plausibility only: no independent KOSIS figure checked (KOSIS not acquired) |
| 16 | `bea_capital_flow_1997` | Published Total vs sum of the 123 using-industry cells, every commodity row | 0 rows differ by more than $1m | identity | pass |
| 17 | `nsf_berd` | Autos' rank bounds on domestic R&D performed, 2013/2015/2021/2024 | 4-5; 7; 6-7; 7-8 | Hand check against published parent and total rows (residual = parent minus published sub-rows) | pass after fix 2026-12-21: the first version ignored parent residuals and gave 4-9, 7-12, 6-16, 7-9 |
| 18 | `census_aces_robotics` | Symbol pairing between value (2a) and RSE (2b) tables, 2019-2022 | 2020-2022 value Z / RSE X; 2019 value X / RSE Z | Downloaded tables (no symbol key printed) | documented: 2019 X noted as likely rounds-to-zero; status suppressed and value NA either way |
| 19 | `usgs_mcs` | World mine production shares, 2025: cobalt COD, lithium AUS, nickel IDN, graphite CHN, manganese ZAF | 74.2%; 31.7%; 66.7%; 77.8%; 38.0% | Recomputed from the raw USGS CSV by an independent reviewer | pass |
| 20 | `iea_critical_minerals` | Lithium refining CHN and total; battery-grade graphite US and total; cobalt mining COD and total (kt, 2025) | 235 of 319; 13.1 of 2,266; 210 of 320 | Read from the workbook by an independent reviewer | pass |
| 21 | `census_trade_hs` | US imports of HS 850760, 2013 and 2025; sum of partner rows vs the world row for every battery-chain code and year | $1.67bn, $19.73bn; difference 0 | Recomputed from observations; identity | pass |
| 22 | Battery extension | Observation counts of every pre-existing Census indicator after the industry filter was widened | identical | `qa/coverage.csv` at the previous commit | pass: the extension only adds rows |
| 23 | `uspto_patentsview` panels (Output L) | A1, B1 and B2 first stage recomputed with separate code by independent reviewers; the hardware-only A1 ratios recomputed again after the corrections | batteries 1.77, 0.91; defense 1.66, 0.98; B1 0.54 | Reviewers' own SQL and models | pass. A3 and B3 were read, not re-estimated |
| 24 | Merged build of the grid pilot with outputs J and K (2026-12-23) | Every observation in main's `census_trade_hs`, `census_trade_naics`, `atlas_hs92`, `census_cbp` and `census_ecn`, looked up by id in the rebuilt files | 6.8M observations: none missing; values, statuses and classification versions identical | Main's observation files | pass: the merge only adds rows |
| 25 | Merged build | Auto CSVs of Outputs A, B, D, F, G, H, I, J (except J3) and K against the ones committed on main; grid CSVs against the pilot branch | identical at relative tolerance 1e-8, apart from the grid capability id CAP-PRO-012 | git history | pass; the changes in C, E and J3 are listed in `DIAGNOSTICS.md` |

## 2026-12-21: Census country concordance

`data/capability_space/concordances/trade_census_cty_iso3.csv` had the literal string `NA` as the ISO3 code for 29 territories that the World Bank WDI list used for matching omits. They included Taiwan (5830), Kosovo, Gaza and the West Bank, and the French overseas departments. Their Census trade rows were dropped as missing, so Taiwan never appeared as a US trade partner (found by the grid-pilot work, where Taiwan showed 0% of US imports).

ISO3 codes now come from ISO2 via `countrycode`, with Kosovo as XKX and Gaza and the West Bank as PSE. Namibia's ISO2 is "NA" and is correctly kept as NAM. The trade observations were rebuilt from the 2026-12-18 cache with no new API calls. Check: Taiwan now has 7,512 HS6 rows (US general imports of 850440 static converters from Taiwan: $1.48bn in 2025), and no HS or NAICS observation has a missing partner.

The auto pilot's diagnostics are unaffected: G1 and G2 use Census world totals, so these territories sat in the "Other" residual. No diagnostic reads the partner-level shares or HHI that were affected.

## Structural validation (every build)

`scripts/66_build_capability_space.R` validates each table against `config/capability_space/schema.yml` (types, required fields, vocabularies, foreign keys, primary keys) and checks every observation file for mixed units within an indicator, status/value agreement (a `reported` cell must have a value; a suppressed cell must not), period format, implausible negatives and unregistered indicators. Build of 2026-12-23: 0 errors, 7 warnings (see `COVERAGE_AND_QUALITY.md`).

## Tests

`tests/testthat/test-capability-space-*.R` cover the schema helpers, every fetcher's parsing functions on fixtures, and the diagnostic helpers. They use fixtures only and need no network or acquired data.

## Licensed rows

The 82 Ward's-derived values in `curated_auto_history` (via Atsumi 2017) may be cited but not redistributed. They are kept in the git-ignored `data/capability_space/curated/restricted/auto_history_wards_atsumi2017.csv`, and the G4 diagnostic outputs built from them are git-ignored too. The build reads the file when it is present.

The battery-cell plant rows in `data/capability_space/curated/us_battery_cell_plants_ownership.csv` are kept in git (decision 2026-12-16). They are re-keyed from `outputs/portfolio/pilot_us/battery_chain/research/pipeline_plants.csv`, which is already tracked on main. That plant pipeline is built partly on GCIM Q4-2025. The module adds owner HQ, JV partners and technology licensing from company releases and news. It republishes no GCIM rows beyond what main already holds.

## Credential hygiene

BEA echoes the API UserID in responses. The BEA fetchers scrub it before writing raw files, and about 23 early raw files were scrubbed after the fact. Fifteen git-ignored API exploration responses from 2026-12-15 (`data/raw/capability_space/bea_explore/scratch/`) still held the UserID and were redacted on 2026-12-21; a scan of the raw tree then found no unredacted UserID. No key is written to any committed file; keys are read from the environment (`BEA_KEY`, `CENSUS_API_KEY`, `BLS_KEY`, `USPTO_KEY`) through `cs_key()`.
