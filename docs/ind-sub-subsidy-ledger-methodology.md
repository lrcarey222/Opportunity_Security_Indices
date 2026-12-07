# India state subsidy ledger: methodology (draft, 2026-12-07) — PARTIAL

State-government support for energy and critical-minerals industrial policy at subsidy value, added to the Union ledger
as an "India incl. subnational (partial)" bar (`scripts/53`, `partial_sub`). Built with the generic classifier
(`scripts/utils/subsidy_config/classify_generic.py ind_sub`), `config/ind_sub_subsidies/ratios.csv` and `overrides.csv`,
and `scripts/52_build_country_subsidies.R --country ind_sub`. Fiscal-year rows are dated at 31 March, so calendar
2021-2025 covers FY2020-21 to FY2024-25 and FY2025-26 rows (the KUSUM state share, UP rooftop top-up) fall outside the
comparison.

**Why partial.** No state disclosed a rupee payment to any named battery, EV or solar plant (Ola, Tata Agratas,
Reliance, Amara Raja, Exide, First Solar, Waaree, Adani, Premier, ReNew: all conditional with no amount); state EV
disbursements were found only for Delhi, Odisha, Uttar Pradesh, Maharashtra, Goa and Rajasthan; state R&D and support to
coal-state gencos and miners were not quantified. About two-thirds of the counted total is CSEP's modelled all-India
estimate of EV road tax forgone (FY2022-23 estimate, later years projections), not an outturn.

## Sources

`data/reference/ind_sub_subsidies/awards_source.csv`: 62 researched rows (state EV-policy dashboards and assembly
replies, CSEP, PFC performance reports, state budgets); research notes in `research_summary.md` and
`ratios_evidence.md`. 56 rows are flagged "verify".

| Block | Coverage |
|---|---|
| EV demand | All-India state EV road-tax / registration waivers (CSEP model: Rs 565 crore to FY2021-22, 1,035 FY2022-23, then projections), Delhi and Odisha purchase incentives paid (Delhi counted at amounts disbursed), Maharashtra, Goa and other cash incentives |
| Solar | PM-KUSUM state share (Haryana, estimated) and UP rooftop top-up: FY2025-26, outside the window |
| Excluded | Rajasthan's EV SGST reimbursement (ceiling, nothing disbursed); Rajasthan's 26% equity and interest-free loan to the HPCL Barmer refinery (fossil; FY2025-26 onward); Andhra Pradesh's in-principle BPCL refinery package; state tariff subsidies to DISCOMs (Rs 8.7 lakh crore FY2019-24, about 77 times the counted total) and DISCOM loss takeovers, which are consumer relief |

## Results (2021-2025, share of GDP)

India incl. subnational (partial): **0.059% of GDP, 0.052% net** (Union only 0.055% / 0.048%).

## Gaps

EV disbursements for Tamil Nadu, Karnataka, Telangana, Kerala, West Bengal, Andhra Pradesh, Punjab, Haryana, Bihar, Assam
and Gujarat's 2021 policy; any state payment to named plants (company filings on NSE / BSE were not reachable); state
R&D; state Finance Accounts and CAG state-finance audits (support to state gencos and mining companies).
