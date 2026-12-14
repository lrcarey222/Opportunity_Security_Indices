# Canada subsidy ledger: methodology (draft, 2026-11-30)

Canadian federal support for energy and critical-minerals industrial policy at subsidy value, on the shared engine and
NEIS coverage (`docs/subsidy-comparison-methodology.md`). First country on the generic classifier.

## Sources and build

`data/reference/can_subsidies/awards_source.csv`: 463 researched rows (391 dated 2018-2025, 67 in 2026), with source
URLs; block tags in `notes` ([A ISED SIF], [B Tax], [C CIB] ...). Research notes: `research_summary.md`,
`ratios_evidence.md` in the same folder.

| Block | Coverage |
|---|---|
| ISED Strategic Innovation Fund / Net Zero Accelerator | Battery, EV, green steel, aluminium, hydrogen, SMR contributions; repayable, conditionally repayable or non-repayable per the federal grants registry; Northvolt Six (capital and production incentive) cancelled, nothing disbursed; Umicore cancelled after C$57.6m |
| EV battery production contracts | NextStar (ceiling C$14.6bn) and PowerCo (C$13.2bn) counted at amounts paid: C$97.3m to NextStar (Public Accounts, payee withheld; attribution verify), nothing to PowerCo |
| Tax expenditures | Clean economy ITCs, Clean Technology Manufacturing ITC, mineral exploration credits, accelerated CCA (Finance Canada Report on Federal Tax Expenditures; 2024-25 are projections, and the 2026 edition cut early estimates sharply) |
| Canada Infrastructure Bank | Clean power, transmission, charging, zero-emission buses: commitments by origination year (dates verify) |
| Canada Growth Fund, BDC, EDC | Market-terms equity and notes (0%); no deal-level EDC data, so no assets abroad |
| NRCan, SDTC, Zero Emission Transit Fund, ECCC | Programme awards: SREPs, Clean Fuels Fund, ZEVIP, Energy Innovation, rural and remote communities |
| Demand side | iZEV / iMHZEV rebates, Canada Greener Homes Grant and Loan, Oil to Heat Pump (flagged demand_side) |
| Fossil producer support | Trans Mountain: 2018 purchase equity, Canada Account loan, guarantee (subsidy value, not face) |

Classified by `scripts/utils/subsidy_config/classify_generic.py can`, valued by `config/can_subsidies/ratios.csv`, built by
`scripts/52_build_country_subsidies.R --country can`.

## Subsidy ratios (`config/can_subsidies/ratios.csv`)

| Instrument | Ratio | Basis |
|---|---|---|
| ISED repayable contributions | 15.5% | CEEPR (discounts vs gross repayable portfolio); not re-derived (Public Accounts tables unreachable) |
| Conditionally repayable | 50% | CEEPR recovery assumption |
| CIB loans | 20% | Below-market element 17-23% against a 5.5% market rate; CIB books its own concessionary cost (31.6%) only above a 25% threshold |
| Trans Mountain loan / guarantee / equity | 22.9% / 9.2% / 45% | Canada Account loan at 3.01%; guarantee fee shortfall; equity loss implied by the PBO's 2024 valuation (22-67%) |
| Greener Homes Loan (interest-free) | 26.4% | Ten-year interest-free loan |
| Canada Growth Fund, BDC, EDC | 0% | Market-return mandates |

## Results (2018-2025, 2024 USD)

Domestic face value USD 68.5bn, subsidy value USD 29.8bn (R&D USD 0.9bn in the ledger; the cross-country chart uses
IEA RD&D instead). CEEPR check (battery, EV, rare-earth and wind manufacturing): USD 2.41bn vs CEEPR's USD 2.6bn
(batteries 1.15bn, EVs 1.26bn, wind 11m). In the 2021-2025 comparison Canada is 0.254% of GDP (RD&D 0.058%, grants
0.054%, tax credits 0.041%, purchase incentives 0.040%, loans and equity 0.061%, mostly Trans Mountain).

## Limitations

- Several SIF agreements do not state repayability (FCA/Stellantis, Ultium, Moli, LNG Canada): treated as grants (upper bound).
- CIB amounts are commitments, not drawdowns; Trans Mountain construction loans before 2022 are not quantified.
- Undisclosed SIF agreements (Nemaska, Nouveau Monde Graphite, EcoPro) are missing; 2026 items are listed but outside
  the window.
