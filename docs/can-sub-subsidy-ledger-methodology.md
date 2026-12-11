# Canada provincial subsidy ledger: methodology (draft, 2026-12-05)

Provincial (and a little municipal) support for energy and critical-minerals industrial policy at subsidy value, added
to the federal ledger as a "Canada incl. subnational" bar (`scripts/53` adds any `<iso>_sub` ledger to its parent).
Built with the generic classifier (`scripts/utils/subsidy_config/classify_generic.py can_sub`),
`config/can_sub_subsidies/ratios.csv` and `overrides.csv`, and `scripts/52_build_country_subsidies.R --country can_sub`.
Provincial fiscal years are dated at 31 March, so FY2025-26 rows fall in 2026 (outside the comparison).

## Co-funded deals and the federal ledger

Only provincial shares are here. The federal rows for the NextStar and VW production incentives store the combined
federal-plus-Ontario ceilings (CAD 14.6bn and 13.2bn) as `max_amount`, but production contracts count at amounts paid
(federal CAD 97m and 0), so nothing is double counted; the ceilings should be reset to the federal two-thirds when the
federal ledger is next touched. Other co-funded deals (Ultium, EcoPro, Northvolt, Honda, Stellantis, Umicore, E-One Moli)
split cleanly. Federal money passed through provinces (Site Rehabilitation Program, federal low-carbon funds via
Emissions Reduction Alberta) is excluded.

## Sources

`data/reference/can_sub_subsidies/awards_source.csv`: 216 researched rows (provincial public accounts and budgets,
Quebec auditor general's June 2026 report on Investissement Québec, APMC annual reports, Alberta Energy royalty
statistics, provincial releases); research notes in `research_summary.md` and `ratios_evidence.md`. About 20 rows for
Saskatchewan, the Atlantic provinces and Manitoba are placeholders with no amount.

| Block (CAD, 2018-2025) | Coverage and ratio |
|---|---|
| Alberta fossil (10.5bn) | Sturgeon Refinery net losses booked by the province (about 4.1bn, including a 2.1bn FY2021-22 gain), crude-by-rail (2.2bn), Keystone XL equity (1.5bn at the 1.33bn loss booked), legacy royalty programmes (1.7bn), coal phase-out payments (0.8bn), Petrochemicals Incentive Program |
| Alberta TIER Fund (2.2bn) | Grants via Emissions Reduction Alberta and others, financed by industrial carbon-pricing payments (counted as public funds, like the EU Modernisation Fund); Quest / ACTL carbon capture |
| BC (4.4bn) | Deep-well and infrastructure gas royalty credits (3.8bn, fossil), mining tax credits |
| Quebec (6.5bn) | Investissement Québec battery and minerals loans and equity (1.95bn face; FDE interest-free loans 50%, co-investments 10%, realised losses on Northvolt AB 100%, Northvolt land loan 17%, Lion Electric and Taiga 100%), Roulez vert EV rebates and climate-fund programmes (2.7bn; FY2022-24 estimated from rebate counts), resource and flow-through credits |
| Ontario (4.1bn) | Provincial shares of the NextStar, VW, Honda and Stellantis deals and site works (1.6bn), auto retooling (1.2bn), mining processing allowance |
| Newfoundland | Muskrat Falls rate mitigation, FY2022-23 |
| Scaled or excluded | All-mineral exploration credits and Ontario's processing allowance at a 40% in-scope share (gold dominates); Ontario's Northern Energy Advantage Program (industrial electricity rebate) excluded as energy-cost relief; Ontario electricity price mitigation (CAD 35.7bn) and Newfoundland's rate plan are consumer relief; Hydro-Québec and other ratepayer programmes are consumer levies |

## Results (2021-2025, share of GDP)

Canada incl. subnational: **0.361% of GDP, 0.267% net** (federal only: 0.254% / 0.211%). Fossil support more than
doubles (0.044% to 0.094%, mostly Alberta: Sturgeon, crude-by-rail, Keystone XL, BC gas royalty credits); midstream
manufacturing rises from 0.018% to 0.037% net. CEEPR overlap (2018-2025, 2024 USD): provinces add USD 1.5bn for
batteries and 1.1bn for EVs.

## Gaps

Saskatchewan and Atlantic royalty credits and EV / heat-pump rebates; Alberta's newer royalty incentives (no forgone-
revenue figures), Renewable Electricity Program payments, pre-FY2023-24 petrochemical and CCS payments; BC FY2020-21
royalty credits, actual Go Electric spending and LNG Canada concessions; Quebec climate-fund programmes before FY2024-25;
municipal support beyond St Thomas; possible CAD 20m overlap between Alberta TIER and the CCS line in FY2023-24.
