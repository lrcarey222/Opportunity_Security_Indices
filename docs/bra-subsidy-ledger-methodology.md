# Brazil subsidy ledger: methodology (draft, 2026-12-01)

Brazilian federal support for energy and critical-minerals industrial policy at subsidy value, on the shared engine and
NEIS coverage (`docs/subsidy-comparison-methodology.md`). Built with the generic classifier
(`scripts/utils/subsidy_config/classify_generic.py bra`), `config/bra_subsidies/ratios.csv` and `overrides.csv`, and
`scripts/52_build_country_subsidies.R --country bra`.

## Sources

`data/reference/bra_subsidies/awards_source.csv`: 557 researched rows (Receita Federal tax-expenditure statements (DGT),
BNDES open data on non-automatic operations, TCU and Inesc for REPETRO, ENBPar); research notes in
`research_summary.md` and `ratios_evidence.md`. Scope is federal: state ICMS incentives (for example Bahia for BYD) are
excluded. Brazil has few direct grants: support runs through tax expenditures and BNDES lending.

| Block (BRL, 2018-2025) | Coverage |
|---|---|
| Fossil tax | REPETRO-SPED (oil and gas equipment tax suspension) R$154bn: TCU and Inesc figures, with 2018, 2019 and 2021 derived from a TCU cumulative and **2022, 2024 and 2025 missing**; REIQ petrochemical feedstocks 7.5bn; LNG PIS/Cofins 5.4bn; PPT gas power 1.9bn |
| Regional income-tax relief (energy share) | SUDENE 75% IRPJ reduction (35% energy share assumed) R$31bn; SUDAM (30% assumed) R$20bn |
| Automotive | Regional automotive regime R$29bn (general vehicle assembly: Transport, not EV); Rota 2030 R$12bn; Programa Mover R$7.3bn (30% EV share assumed). None is in CEEPR's EV scope |
| Other energy tax | Lei do Bem energy share 7.4bn (business R&D; dropped for the IEA RD&D series in the comparison), REIDI energy share 4.9bn, biodiesel 4.5bn, infrastructure debentures 2.5bn, RENUCLEAR 0.5bn |
| BNDES loans | R$159bn contracted (348 rows) at R$10bn subsidy value: TLP 2-6% depending on year (0% from 2023), TJLP 12%, Fundo Clima 23-25%, Mais Inovação and fixed-rate 30-35%, market-indexed and debentures 0% |
| Equity | ENBPar capital for Eletronuclear (Angra 3) at 50%; Eletrobras capitalisation at 0% |
| Not counted | CDE and ANP / ANEEL R&D (consumer levies), fuel PIS/Cofins cuts and Tarifa Social (consumer relief), PHBC hydrogen credits from 2028 (announced), 2026 rows |

## Overrides

`overrides.csv` corrects the generic rules: the regional automotive regime is general vehicle assembly (Transport,
not EV manufacturing); Mover is split 30% EV assembly / 70% Transport with no CEEPR group; Lei do Bem is cross-cutting
energy R&D (not oil); REIQ is oil refining (fossil feedstock relief). An override value `none` now clears a field.

## Results (2018-2025, 2024 USD)

Domestic face value USD 104bn, subsidy value USD 69bn. In the 2021-2025 comparison Brazil is **0.310% of GDP**, almost
all tax expenditures (0.26%). REPETRO's three missing years understate this: at the 2021/2023 average (about R$27bn a
year) they would add roughly 0.15 points (about 0.46% of GDP). CEEPR scope: nil (USD 9m of Mover's EV share is out of
CEEPR scope anyway). NIPO check (December 2026): 549 of 797 national / NFI entries match; unmatched entries are mostly
programme umbrellas (PAC, Nova Indústria Brasil, Mais Inovação calls, BNDES credit lines outside energy).

## Limitations

- REPETRO: derived years and three gaps; the energy shares of SUDENE / SUDAM, Lei do Bem (15%) and REIDI (65%) are
  assumptions; 2024-25 DGT tax values are projections, not outturns.
- BNDES rows are contract values (not disbursements) and the TLP subsidy ratios are estimates from the TLP-Selic spread.
- Treasury transfers to the CDE are taken as nil (ANEEL NT 31/2023 for 2021-23; other years assumed).
