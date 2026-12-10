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

## Provincial and local support ("China incl. subnational", 2026-12-02)

A separate ledger, `chn_sub` (`data/reference/chn_sub_subsidies/awards_source.csv`, `config/chn_sub_subsidies/`, built
with `scripts/52_build_country_subsidies.R --country chn_sub`), adds subnational support; the chart shows it as a
"China incl. subnational" bar beside the central one (`scripts/53` adds any `<iso>_sub` ledger to its parent).

| Channel (CNY bn, 2018-2025) | Coverage |
|---|---|
| Firm-reported government grants | 309 firm-years for 42 listed firms (batteries and materials, EVs, solar, wind, rare earths): 152.1 bn, taken from the grants note or other income (full totals, including grants moved to "recurring" lines by BYD, SAIC, Tongwei and CATL); 104 firm-years use only the non-recurring line (lower bounds). Multi-segment firms count their EV / battery / solar share only (BYD split 60% vehicles, 40% batteries). These mix all levels of government; central money paid through sales (NEV purchase subsidies) is not in them |
| Local equity and loans | Hefei in NIO (2020 at 0%: redemption floor, exited at a gain; 2024 at 2.5%), Guangzhou GET loans to XPeng (12%), Shanghai state-bank loans to Tesla (2%), Xiamen in CALB and Guangdong in XPeng (10% default): 25.1 bn face, 0.7 bn subsidy |
| Local programmes | Local NEV purchase top-ups 2018-19 (11.7 bn, estimated at 15% of central), fuel-cell local matching (1.1 bn); local VAT halves for wind, solar and nuclear, the local trade-in share and the shale-gas resource-tax cut carried from the central ledger's devolved rows |

**Results.** China incl. subnational is **0.255% of GDP, 0.231% net** (central only: 0.222% / 0.200%); midstream
manufacturing rises from nil to 0.018% net, about Canada's level. CEEPR QC on the battery, EV, wind and rare-earth
manufacturing overlap (2018-2025, 2024 USD): batteries USD 10.2bn vs CEEPR's 31.6bn, EVs 6.5bn vs 70.3bn, wind 0.7bn vs
14.0bn, rare earths 0.4bn vs 3.9bn; all four 17.8bn vs 119.7bn. CEEPR adds what this ledger does not: the return-on-capital
shortfall at state-owned carmakers (45.7bn of its EV figure), the 15% high-tech tax rate, the VAT super-deduction,
loan-cost gaps, and extrapolation to unlisted firms. Wind is the largest relative gap and should be checked.

**Gaps.** SOE-carmaker equity shortfall not estimated; uncovered firms (SVOLT, REPT, Farasis, Hithium, Envision, Changan,
BAIC, Dongfeng, Leapmotor); local equity only illustrative (CATL's local joint ventures, CALB's other bases); no
published outturn for local NEV vouchers, charging, distributed PV, storage or hydrogen programmes.

## Tax breaks for manufacturers and state-owned equity (2026-12-05)

Both China ledgers now carry the two largest manufacturing channels CEEPR counts (`tax_equity_summary.md`):

- **Corporate income tax preferences** of the 42 listed firms, from each firm's income-tax reconciliation: the 15%
  high-tech rate (estimated at 10% of adjusted profit where the note starts at the parent's 15% rate) and the R&D
  additional deduction, capped at 25% of profit and nil in loss years (NIO and XPeng are nil), at each firm's
  EV / battery / solar share. CNY 128.3bn over 2018-2025, split by revenue sharing: 60% central, 40% local. 57 firm-year
  pairs (CNY 6.4bn) are estimates for missing reports.
- **VAT 5% additional deduction** (2023-27, advanced manufacturers) where firms disclose it: CNY 6.5bn, split 50/50. The
  2022 excess-VAT-credit refunds are timing (memo only, not counted).
- **Below-market equity in state-owned manufacturers** (CEEPR's largest China component), shortfall = (10% cost of
  equity x average parent equity - attributable profit) x state share x NEV / battery share, losses counted as forgone
  return: CNY 53.6bn. Central SOEs (Changan, Dongfeng 2018-24, COSCO's stake in SAIC) to the central ledger; local SOEs
  (SAIC, GAC, BAIC BluePark, JAC, CALB 2022-25) to the subnational ledger. Sensitivity: 8% cost of equity CNY 42.8bn, 12%
  CNY 65.0bn; losses floored at zero CNY 36.6bn.

**Results.** China (central) **0.235% of GDP, 0.212% net**, midstream 0.009% net; China incl. subnational **0.281%,
0.257% net**, midstream **0.040%** (above France's 0.035%). CEEPR overlap (2018-2025, 2024 USD): central USD 9.7bn;
including subnational USD 40.2bn vs CEEPR's 119.7bn (batteries 19.1 vs 31.6, EVs 18.2 vs 70.3, wind 1.8 vs 14.0, rare
earths 1.1 vs 3.9). The remaining gap: CEEPR's equity measure (returns on capital against a global sector benchmark, USD
45.7bn for EVs against 7.1bn here), the VAT deduction for firms that do not disclose it (CATL, BYD, Tongwei, EVE, Gotion,
JA, Trina, SAIC, GAC), unlisted firms and SOEs (FAW, BAIC Motor, Chery before 2024, rare-earth and wind SOEs), and wind
(still the largest relative gap).
