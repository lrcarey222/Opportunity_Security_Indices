# Argentina subsidy ledger: methodology (draft, 2026-12-01)

Argentine national-government support for energy and critical-minerals industrial policy at subsidy value, on the shared
engine and NEIS coverage (`docs/subsidy-comparison-methodology.md`). Built with the generic classifier
(`scripts/utils/subsidy_config/classify_generic.py arg`), `config/arg_subsidies/ratios.csv` and `overrides.csv`, and
`scripts/52_build_country_subsidies.R --country arg`.

**Exchange rate:** FRED's ARS series was blocked by a bot challenge, so `data/raw/arg_subsidies/fred_CCUSMA02ARA618N.csv`
holds the World Bank official annual rate (PA.NUS.FCRF, 2010-2025) in FRED's layout, plus an approximate 1,450 for 2026
(2026 rows are outside the comparison). Pesos are converted year by year, so inflation (about 100-fold over the window)
does not distort the dollar series.

## Sources

`data/reference/arg_subsidies/awards_source.csv`: 317 researched rows from Presupuesto Abierto accrued spending
(devengado) by named recipient and transfer type, 2018-2026; the Ministry of Economy's Gastos Tributarios series; Boletín
Oficial resolutions; CAMMESA and IEASA; research notes in `research_summary.md` and `ratios_evidence.md`.

| Block (2018-2025) | Coverage and ratio |
|---|---|
| Gas production payments | Res. 46/2017 Vaca Muerta incentive, Plan Gas.Ar and royalty compensation, Plan Gas I-III arrears (paid in bonds, 2019): about USD 6.1bn, at amounts paid |
| Fossil enterprises and gas infrastructure | ENARSA / IEASA capital transfers (mostly the GPNK pipeline), Gasoducto Norte reversal, gas distribution expansion, YCRT coal mine and plant: about USD 5.1bn |
| Power and nuclear | Santa Cruz hydro dams, Yacyretá and Salto Grande, Nucleoeléctrica, Dioxitek; CNEA RA-10, CAREM and fuel-cycle programmes (RD&D); transmission transfers |
| Tax expenditures | Renewables regime (Leyes 26.190 / 27.191) and distributed generation; biofuels; mining regime (Ley 24.196) counted at **30%** (the line covers all metal mining; lithium and copper share assumed) |
| Other | PERMER off-grid solar, household efficiency grants (purchase incentives), UniLiB lithium-cell pilot, BICE renewable lines (5%: the concession is mostly IDB / GCF / AFD money), FODER guarantee fund (memo, 0) |
| Not counted | CAMMESA transfers (all current, covering below-cost tariffs) and ENARSA / IEASA current transfers for imported LNG and fuel (consumer relief, about USD 65bn), fuel-tax relief, HOGAR, Zona Fría; RIGI approvals (conditional; no tax-expenditure line yet); EV import-duty quotas (no cost published) |

## Results (2018-2025, 2024 USD)

Domestic face value USD 21.5bn, subsidy value USD 20.0bn. In the 2021-2025 comparison Argentina is **0.387% of GDP**:
fossil producer support 0.246% (gas production payments and gas infrastructure), **0.141%** excluding fossil (tax
expenditures 0.074%, grants to hydro, nuclear and grids 0.043%, CNEA RD&D 0.024%). NIPO check (December 2026): 57 of
60 national / NFI entries match.

## Limitations

- Plan Gas.Ar is counted as producer support; on a price-gap reading against LNG import parity it is consumer relief,
  which would cut the gas block by about USD 1.8bn.
- ENARSA capital transfers are not split by project in the budget; the mining share (30%) is an assumption.
- Not compiled: MinCyT / Agencia energy calls, BICE disbursements, the value of the FODER guarantee.
