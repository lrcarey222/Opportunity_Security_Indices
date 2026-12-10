# Italy subsidy ledger: methodology (draft, 2026-12-01)

Italian central-government support for energy and critical-minerals industrial policy at subsidy value, on the shared
engine and NEIS coverage (`docs/subsidy-comparison-methodology.md`). Built with the generic classifier
(`scripts/utils/subsidy_config/classify_generic.py ita`), `config/ita_subsidies/ratios.csv` and `overrides.csv`, and
`scripts/52_build_country_subsidies.R --country ita`.

## Sources

`data/reference/ita_subsidies/awards_source.csv`: 126 researched rows (OpenPNRR API, EU TAM exports, ENEA, MIMIT,
Camera, Istat, SACE); research notes in `research_summary.md` and `ratios_evidence.md`. Bill-funded GSE renewable
incentives (EUR 6-12bn a year), FER-X, FER 2, Conto Termico and Energy Release are `consumer_levy` (recorded, not
counted); consumer energy-price relief (about EUR 90bn 2021-23) is noted only. IEA RD&D rows in the research file are
dropped by an override (the comparison adds the IEA series).

| Block (EUR, 2018-2025) | Coverage |
|---|---|
| Building tax credits (demand side) | **Superbonus** EUR 165.8bn by year (2020 0.5, 2021 16.4, 2022 55.9, 2023 81.0, 2024 about 6.7, 2025 5.3: Istat deficit figures for 2020-23, Camera and ENEA estimates for 2024-25) and Ecobonus about 15.3bn (estimate). Superbonus also covers seismic works (Sismabonus), so a share is outside energy |
| Other demand side | Car incentives 4.2bn (allocations), Transizione 5.0 credit 2.5bn, public-housing efficiency fund 1.4bn |
| PNRR energy deployment | Grids 5.5bn, biomethane 2.2bn, agrivoltaics 1.1bn, energy communities 0.8bn, hydrogen valleys 0.6bn (revised-plan allocations, not confirmed awards) |
| Clean-tech manufacturing and batteries | Hydrogen IPCEIs 2.7bn, FIB Teverola 2 (IPCEI) 506m, Midac, 3Sun 90m (its EU Innovation Fund grant is eu_level), Ansaldo Energia equity (0%) |
| Steel | Acciaierie d'Italia: Invitalia equity (0%), EUR 680m convertible shareholder loan (50% placeholder), bridge loans at market terms |
| Finance | SACE Garanzia Green 9.9bn (0%: premiums about 0.46% a year, market-conform); SACE export credit 2.0bn (foreign, fossil, 0%); Invitalia loans at the 13.5% TAM aid element |
| Not counted | Cancelled: PNRR hydrogen for hard-to-abate (2bn), DRI d'Italia (1bn), offshore renewables (675m), ACC Termoli (257m) |

## Results (2018-2025, 2024 USD)

Domestic face value USD 246bn, subsidy value USD 232bn. In the 2021-2025 comparison Italy is **1.875% of GDP**, of
which purchase and deployment incentives (Superbonus and Ecobonus) are 1.70%; without them Italy would be about 0.17%
of GDP. The chart truncates Italy's bar (labelled "axis cut"). CEEPR scope (domestic battery manufacturing): USD 1.49bn.
NIPO check (December 2026): 181 of 241 national / NFI entries match.

## Limitations

- Superbonus 2024-25 and Ecobonus are estimates; the Superbonus energy share is not separated from seismic works.
- PNRR amounts are allocations (Italia Domani and MIMIT blocked automated access); IPCEI company splits are mostly
  unpublished (residual rows are upper bounds); car incentives are allocations.
- SACE 2025 volumes and energy shares are missing; EU TAM coverage of Italy for 2024-25 looks thin.
