# United Kingdom subsidy ledger: methodology (draft, 2026-12-01; grant valuation corrected 2026-12-23)

UK government support for energy and critical-minerals industrial policy at subsidy value, on the shared engine and
NEIS coverage (`docs/subsidy-comparison-methodology.md`). Built with the generic classifier
(`scripts/utils/subsidy_config/classify_generic.py gbr`), `config/gbr_subsidies/ratios.csv` and `overrides.csv`, and
`scripts/52_build_country_subsidies.R --country gbr`.

## Sources

`data/reference/gbr_subsidies/awards_source.csv`: 218 researched rows (26 in 2026) from gov.uk, NAO, OBR, NWF and UKEF
accounts and the UK subsidy database export (awards from 2021 above its threshold); research notes in
`research_summary.md` and `ratios_evidence.md`. Statuses `consumer_levy` (CfD rounds, Renewables Obligation, Net Zero
Teesside power, Drax bridging, Sizewell C levy: about GBP 90bn where known) and `devolved` (Scottish schemes) are
recorded, not counted. The research file also carried IEA RD&D totals as rows; an override drops them because the
comparison adds the IEA series itself.

| Block | Coverage (GBP, 2018-2025) |
|---|---|
| Demand side | Renewable Heat Incentive 5.7bn (Exchequer-funded), Public Sector Decarbonisation Scheme 2.9bn, Warm Homes 1.8bn, LAD / Home Upgrade Grant 1.5bn, Social Housing Decarbonisation Fund 1.0bn, heat networks, Plug-in Car Grant 0.8bn, Boiler Upgrade Scheme 0.6bn, chargers (some are allocations, not outturn) |
| Batteries and automotive | AESC (148.5m 2022, 150m 2025), Nissan, Vauxhall / Stellantis, Ford Halewood; Agratas Somerset (380m, 2026) |
| Industry, CCUS, steel | CCUS development grants 630m, Industrial Decarbonisation Challenge, IETF, Advanced Fuels Fund; Tata Port Talbot EAF 500m, British Steel 2025 support 377m |
| Contracts at amounts paid (nil through 2025) | Hydrogen Allocation Round 1 (up to 2.1bn), CCUS transport and storage (Northern Endurance 7bn, Liverpool Bay 6bn), Padeswood and Protos carbon capture |
| Finance at 0% | NWF Sizewell C loan (36.6bn committed, 4.3bn drawn; normal commercial terms per NWF accounts), Sizewell C equity (government a price taker), NWF / UKIB guarantees and equity, Great British Energy equity, UKEF (foreign) |
| Not counted | Announced Track-1 CCUS envelope (21.7bn), BMW Oxford and Urenco HALEU (conditional), Britishvolt and British Steel / Jingye offers (cancelled); energy-price relief (EPG 23.0bn, EBSS 12.0bn, EBRS 6.7bn, fuel-duty cut) noted only |

## Results (2018-2025, 2024 USD)

Domestic face value USD 90.8bn, subsidy value USD 29.3bn; assets abroad (UKEF) USD 12.4bn face, nil subsidy. In the
2021-2025 comparison the UK is 0.158% of GDP. CEEPR scope (domestic manufacturing): batteries USD 0.39bn, EVs 0.19bn
(CEEPR reports Europe including the UK only as a total). NIPO check (December 2026): 192 of 217 national / NFI
entries match.

### Correction of 2026-12-23

The override `local authorit` (5%, meant for NWF lending to local authorities) was matched against program, recipient
and project text, so it also hit 21 grants whose recipient was a local authority, and two Heat Networks Investment
Project loans that have their own ratio. It missed the one NWF loan it was written for (Orkney Islands Council,
Quanterness wind farm). The override now names that borrower. New NWF loans to councils need their own entry.

| Subsidy value, 2024 USD bn | 2018-25 before | 2018-25 after | 2021-25 before | 2021-25 after |
|---|---|---|---|---|
| Buildings efficiency | 15.43 | 20.19 | 11.12 | 15.60 |
| Electric Vehicles | 1.68 | 2.10 | 0.95 | 1.36 |
| Wind | 0.81 | 0.81 | 0.81 | 0.81 |
| All other technologies (unchanged) | 6.19 | 6.19 | 5.38 | 5.38 |
| **Total** | **24.10** | **29.28** | **18.25** | **23.15** |

## Timing of multi-year grants

Multi-year awards and allocations count in full in the year they are awarded, not spread over the years they fund. PSDS
phase 3, SHDF Wave 2.1, HUG2 and the plant grants already follow this rule, as do award rows in the other country ledgers
(the comparison makes one exception, Japan's ten-year Green Innovation Fund). It therefore also holds for Warm Homes: Local
Grant and Social Housing Fund Wave 3 (GBP 1.79bn for FY2025-26 to FY2027-28, dated March 2025). Schemes with published
annual payments (Renewable Heat Incentive, Plug-in Car Grant, Boiler Upgrade Scheme) are dated by payment year.
Annual figures are therefore mostly commitments: 2025 is high because of Warm Homes, 2023 because of PSDS, SHDF and HUG2.

Sensitivity, spreading evenly over the funding years: Warm Homes alone would move USD 1.75bn (2024 USD) out of 2021-25
and lower the UK from 0.158% to 0.148% of GDP. Spreading PSDS phases 1-3 and the on-street chargepoint scheme as well
would move USD 2.57bn and give 0.143%.

## Limitations

- LAD, HUG, SHDF, Warm Homes and PSDS phase 3 are allocations, not outturn. HUG2 (GBP 630m) was reported as
  significantly underspent, so its full value is an upper bound.
- Oil and gas reliefs (Energy Profits Levy allowances, field allowances) have no published cost, so the fossil tax
  block is nil (a derived GBP 0.4-0.7bn a year is in the research notes only).
- Missing years: Renewable Heat Incentive FY24-26, Plug-in Car Grant Jan-Jun 2022, UKEF totals FY22-24 and FY25-26.
- Heat Networks Investment Project loans (15%) and NWF local-authority loans (5%) use placeholder ratios.
- Several NWF deal amounts and dates are marked verify.
