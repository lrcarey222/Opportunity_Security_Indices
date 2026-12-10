# South Africa subsidy ledger: methodology (draft, 2026-12-01)

South African national-government support for energy and critical-minerals industrial policy at subsidy value, on the
shared engine and NEIS coverage (`docs/subsidy-comparison-methodology.md`). Built with the generic classifier
(`scripts/utils/subsidy_config/classify_generic.py zaf`), `config/zaf_subsidies/ratios.csv` and `overrides.csv`, and
`scripts/52_build_country_subsidies.R --country zaf`. Fiscal-year rows are dated at 31 March, so calendar 2021-2025
covers FY2020/21 to FY2024/25.

## Sources

`data/reference/zaf_subsidies/awards_source.csv`: 91 researched rows (National Treasury Budget Review tax-expenditure
annex (Annexure B, 2021-2026 editions), Budget Reviews 2023-2026, the 2023 Eskom debt-relief annex, SARS); research
notes in `research_summary.md` and `ratios_evidence.md`. This ledger is thinner than the others: the research agent
finished from partial material, and 20 rows have no amount.

| Block (ZAR bn, FY2017/18-FY2024/25) | Coverage and ratio |
|---|---|
| Eskom | Going-concern equity 158.6 (FY2019/20-2022/23) and Debt Relief Act advances 140.0 (FY2023/24-2024/25), both at 100% (losses every year; interest-free subordinated loans converted to equity). Split 75% coal, 20% grid, 5% nuclear by asset base. The R350bn guarantee framework is a memo item (no double count) |
| Automotive | APDP customs duty forgone 238.4 (general vehicle assembly and components: Transport, non-EV; EV share recorded as 0) |
| Fossil | Diesel refund to primary-sector users 45.9; Central Energy Fund guarantee 3.4 (5%) |
| Clean energy | Enhanced renewable allowance s12BA 5.0 and rooftop solar credit s6C 4.0 (Budget 2023 estimates; s6C flagged as a purchase incentive); energy-efficiency allowance s12L 3.4 |
| Not counted | s12I (general industrial allowance, no energy share), REIPPPP (paid through Eskom tariffs), fuel VAT zero-rating and fuel-levy relief (consumer relief), JET-IP, DBSA EGIP and the World Bank Komati loan (donor money) |

## Results (2018-2025, 2024 USD)

Domestic face value USD 39.2bn, subsidy value USD 38.3bn. In the 2021-2025 comparison South Africa is **1.241% of GDP**:
fossil producer support (Eskom's coal share and the diesel refund) 0.622%, and 0.619% excluding fossil, of which about
0.43% is the general automotive programme (APDP). Clean-energy measures (s12BA, s6C, s12L, Eskom's grid share) are
about 0.19%. NIPO check (December 2026): 64 of 64 national / NFI entries match.

## Limitations

- Eskom equity amounts are Budget statements, not checked against outturns; the debt-relief capital/interest split is
  estimated; the Eskom technology split is indicative.
- No outturn exists for s12BA or s6C (2023 Budget estimates); s12B, s12U and carbon-tax allowances are not costed;
  FY2024/25 tax expenditures are not yet published.
- Missing: INEP and EEDSM grants by year, AIS disbursements, IDC / DBSA / Land Bank energy lending, HySA / SANEDI /
  Mintek / Necsa transfers (so the RD&D segment is empty), Energy Bounce Back guarantees used.
