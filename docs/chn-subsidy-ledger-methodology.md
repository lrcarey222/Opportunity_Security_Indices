# China subsidy ledger: methodology (draft, 2026-12-02)

Chinese central-government support for energy and critical-minerals industrial policy at subsidy value, on the shared
engine and NEIS coverage (`docs/subsidy-comparison-methodology.md`). Built with the generic classifier
(`scripts/utils/subsidy_config/classify_generic.py chn`), `config/chn_subsidies/ratios.csv` and `overrides.csv`, and
`scripts/52_build_country_subsidies.R --country chn`. Provincial and local programmes (status `devolved`) and government
grants reported by listed firms (status `firm_reported`, which mix all levels of government) are recorded as a
sensitivity and not counted, as for every other country's subnational support.

## Sources

`data/reference/chn_subsidies/awards_source.csv`: 189 researched rows (MOF central final accounts and fund budgets,
STA tax figures, PBOC monetary policy reports, CDB and CEXIM annual reports, Boston University's Global Energy Finance
database, 24 company annual reports, CEEPR RC-2026-10); research notes in `research_summary.md` and
`ratios_evidence.md`. 69 rows are flagged ESTIMATE and 116 "verify".

| Block (CNY bn, 2018-2025) | Coverage and ratio |
|---|---|
| NEV demand | Central NEV purchase subsidies paid, including clearing of earlier claims, 379.8 (MOF energy-saving and emission-reduction subsidy line; also carries fuel-cell and charging rewards); NEV purchase-tax exemption 657.7 (official for 2022-23, estimated other years); EV share of the 2024-25 car trade-in, central share 138.9 (estimated from vehicle counts, rates and the 9:1 central/local split) |
| Combustion cars | Fuel-car share of the trade-in, 79.7: in the non-EV vehicles and transport segment |
| Renewables | 2022 clearance of renewable subsidy arrears 212.0 (estimated from the jump in fund spending; feed-in support from the electricity surcharge, 1,087 over 2019-25, is a consumer levy and not counted); wind, nuclear and 2018 solar VAT refunds, central half, 67.9 (estimated) |
| Clean heating | Northern clean-heating conversions, 50% of the air-pollution fund assumed, 115.8 (split 60% electric / 40% gas) |
| Fossil | Unconventional gas (shale, coal-bed methane) production subsidies 43.1; coal-capacity closure fund 36.5 |
| Finance | PBOC carbon emission reduction facility at 1% of year-end balances a year (1.75% relending vs 2-2.95% market funding); CDB domestic 0% (yields at or above market); CEXIM green credit 0.5%; MOF stakes in two national guidance funds 15%; CDB/CEXIM overseas energy loans 10% (foreign, split hydro, coal to 2021, grids, gas, renewables) |

## Results (2018-2025, 2024 USD)

Domestic face value USD 511bn (of which loan balances dominate), subsidy value USD 271bn; overseas USD 22bn face, USD
2.2bn subsidy. In the 2021-2025 comparison China is **0.222% of GDP, 0.200% net**: purchase and deployment incentives
0.149% (NEV subsidies, purchase-tax exemption, trade-in), grants 0.041%, tax credits 0.008%, fossil 0.010%, combustion
cars 0.012%. Almost all of it is deployment; **central support to midstream manufacturing is nil**.

**Sensitivity (not counted):** the recorded provincial and local programmes add about 0.012% of GDP and the six firms'
reported grants (CATL, BYD, LONGi, Tongwei, Goldwind, China Northern Rare Earth) about 0.007%. Both are partial.

**CEEPR QC.** CEEPR puts China's battery, EV, wind and rare-earth manufacturing support at USD 119.7bn over 2018-2025
(about 0.08% of GDP a year: EVs about 70bn, batteries about 32bn, wind 14bn, rare earths 3.9bn). Its China figure rests
mainly on below-market equity from local government funds and firm-level grants, almost all outside central government;
the central ledger has nothing in that overlap (`qc_ceepr_overlap.csv`). China's central money goes to demand and
deployment, its manufacturing support to local and equity channels this national comparison does not count.
NIPO check (December 2026): 1,414 of 1,691 national / NFI entries match on title words (a loose test for China).

## Limitations

- Three of the four largest items rest partly on estimates: the purchase-tax exemption outside 2022-23, the trade-in
  central share, and the 2022 arrears clearance.
- RD&D: only a 2018 central figure (Mission Innovation baseline) was found, so the 2021-2025 RD&D segment is empty.
- Not quantified: reduced corporate tax for qualifying firms, the advanced-manufacturing VAT super-deduction, large-hydro
  refunds; PBOC 2021-23 balances are recalled from reports, 2024 is a September figure, 2025 and coal relending balances
  are missing; CDB and CEXIM are 2024 stocks only; central SOE capital injections have no energy share (memo only).
