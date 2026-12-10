# Mexico subsidy ledger: methodology (draft, 2026-12-01)

Mexican federal support for energy and critical-minerals industrial policy at subsidy value, on the shared engine and
NEIS coverage (`docs/subsidy-comparison-methodology.md`). Built with the generic classifier
(`scripts/utils/subsidy_config/classify_generic.py mex`), `config/mex_subsidies/ratios.csv` and `overrides.csv`, and
`scripts/52_build_country_subsidies.R --country mex`.

## Sources

`data/reference/mex_subsidies/awards_source.csv`: 164 researched rows (Cuenta Pública Pemex notes and debt tables, SHCP
tax-expenditure reports (Presupuesto de Gastos Fiscales / Renuncias Recaudatorias), Pemex 20-F, IMCO, Grupo Financiero
Base, CIEP, ASF audits); research notes in `research_summary.md` and `ratios_evidence.md`.

| Block (MXN bn, 2018-2025) | Coverage and ratio |
|---|---|
| Pemex capital contributions | 1,392 (2019-2025) at 100%: negative equity (Ps -2.17trn), going-concern warning, no expected return, mostly debt service. Split 70% upstream / 30% refining (Dos Bocas and refinery share) |
| Pemex tax relief | Stimulus credits against the DUC and extraction duty 326 (100%); DUC rate cuts 2020-24 and the 2025 Derecho Petrolero para el Bienestar 737 (50%: the 65% statutory benchmark overstates support) |
| Other Pemex | FONADIN grant for Deer Park (Texas) 23 (foreign asset, 100%); early collection of federal pagarés 39 (10%) |
| Pemex financing | P-Caps USD 11.35bn (7%), Banobras supplier-payment vehicle 192 (10%), development-bank loans (3%) |
| Power | FONADIN 51% of 13 ex-Iberdrola plants 45 (10%, gas generation) |
| Clean energy and minerals | Renewable tax expenditures 58 (100% deduction, dividend stimulus), EV tax expenditures 22 (ISAN exemption and ISR deduction flagged as purchase incentives; 30% charger credit), FOTEASE, Eco-Crédito, Techos Solares, LitioMx, FIFOMI and small-miner credits, energy research funds, Olinia |
| Not counted (consumer relief) | IEPS fuel-tax stimulus 837, electricity tariff transfers to CFE 622, diesel and other fuel credits 360; 2026 items |

## Results (2018-2025, 2024 USD)

Domestic face value USD 168bn, subsidy value USD 121bn; assets abroad (Deer Park) USD 1.2bn. In the 2021-2025
comparison Mexico is **1.242% of GDP**, of which fossil producer support (Pemex) is about 97%; everything else is about
0.04% of GDP. Manufacturing stages 0.248% (Pemex refining share; the chart cuts this bar). CEEPR scope: nil. NIPO check
(December 2026): 25 of 54 national / NFI entries match.

## Limitations

- Pemex 2025 contributions (Ps 396bn) are from Banco Base, not yet Cuenta Pública 2025; the DUC rate-cut values are
  analyst models (no official SHCP figure); the Pemex 100% ratio has a 0.85 sensitivity (residual refinery value).
- Tax expenditures are SHCP's in-year estimates (2023 uses the 2022 edition's projection).
- Not found: the March 2022 complementary IEPS stimulus to Pemex, Gas Bienestar losses, 2019-20 energy research fund
  transfers, FIFOMI lending outside 2024, FIRA energy lending, Bancomext export finance, budget-funded transmission.
