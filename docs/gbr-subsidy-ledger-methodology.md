# United Kingdom subsidy ledger: methodology (draft, 2026-12-01)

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

Domestic face value USD 90.8bn, subsidy value USD 24.1bn; assets abroad (UKEF) USD 12.4bn face, nil subsidy. In the
2021-2025 comparison the UK is 0.130% of GDP. CEEPR scope (domestic manufacturing): batteries USD 0.39bn, EVs 0.19bn
(CEEPR reports Europe including the UK only as a total). NIPO check (December 2026): 192 of 217 national / NFI
entries match.

## Limitations

- Oil and gas reliefs (Energy Profits Levy allowances, field allowances) have no published cost, so the fossil tax
  block is nil (a derived GBP 0.4-0.7bn a year is in the research notes only).
- Missing years: Renewable Heat Incentive FY24-26, Plug-in Car Grant Jan-Jun 2022, UKEF totals FY22-24 and FY25-26.
- Heat Networks Investment Project loans (15%) and NWF local-authority loans (5%) use placeholder ratios.
- Several NWF deal amounts and dates are marked verify.
