# United States state and local subsidy ledger: methodology (draft, 2026-12-04)

State- and locally-funded support for energy and critical-minerals industrial policy at subsidy value, added to the
federal spending tracker as a "United States incl. subnational" bar (`scripts/53` adds any `<iso>_sub` ledger to its
parent). Built with the generic classifier (`scripts/utils/subsidy_config/classify_generic.py usa_sub`),
`config/usa_sub_subsidies/ratios.csv` and `overrides.csv`, and `scripts/52_build_country_subsidies.R --country usa_sub`.

**Federal money passed through states is excluded** (the tracker counts it): NEVI, the State Energy Program,
Weatherization, IRA HOMES/HEAR rebates, Solar for All and other GGRF sub-awards, BIL grid formula grants, DOE loans and
grants, federal 45X/48C/30D credits and the federal share of hydrogen hubs. **Ratepayer-funded programmes** (state RPS,
utility rebates, CT and NY Green Banks, NJ Charge Up, California's Clean Fuel Reward, provisionally NY Drive Clean) are
`consumer_levy`: recorded, not counted.

## Sources

`data/reference/usa_sub_subsidies/awards_source.csv`: 115 researched rows (state economic-development agreements and
releases, Good Jobs First tallies via press copies, state tax-expenditure reports, the Texas Comptroller's Chapter 313
summary, CARB funding plans); research notes in `research_summary.md` and `ratios_evidence.md`. 81 rows are flagged
"verify" (mostly package splits and dates from press tallies).

| Block (USD, 2018-2025, face) | Coverage and ratio |
|---|---|
| Megadeal packages (15.4bn) | Hyundai Metaplant (GA, 1.8bn + 0.29bn), Ford Marshall (MI, about 1.64bn), Rivian (GA 1.48bn; IL 0.83bn), Scout (SC, 1.29bn incl. a 200m loan at 40%), VinFast (NC, 1.25bn), Ford BlueOval City (TN, 0.88bn), Panasonic (KS, 0.83bn + 0.22bn local), Hyundai-SK On (GA, 0.64bn), Gotion (IL, 0.54bn), Ultium, Honda-LGES, StarPlus, LGES Arizona, AESC, Redwood and others: counted at the award value when binding (like other countries' awards; multi-year abatements undiscounted, an upper bound). Cancelled: Gotion Big Rapids (MI), BlueOval SK's Kentucky loan and credits (plant closed December 2025), AESC South Carolina, Natron |
| State tax expenditures (11.6bn) | Fossil severance incentives (Texas high-cost gas, Alaska per-barrel credits, Louisiana, North Dakota stripper wells: 10.4bn, in the fossil segment; Texas FY2023-25 from projections); California CAEATFA sales-tax exclusion (counted in full, covers some non-energy manufacturing: upper bound) and other clean-energy credits |
| Texas Chapter 313 (4.3bn) | School-district value limitations for wind (1.9bn lifetime benefit of 213 active agreements, half assumed in the window) and solar/storage (2.4bn); the state formula backfills most forgone levy |
| Demand side (2.7bn) | California CVRP, Clean Cars 4 All and HVIP (Greenhouse Gas Reduction Fund), other state EV and rooftop-solar rebates and credits |
| Green banks and loans | Colorado Clean Energy Fund capitalisation (10%), Michigan JMIF loan to Our Next Energy (30%) |

## Results (2021-2025, share of GDP)

United States incl. subnational: **0.325% of GDP, 0.305% net** (federal only: 0.305% / 0.290%); state fossil
severance incentives lift the fossil segment from 0.013% to 0.018%, and midstream manufacturing rises from 0.013% to
0.024% net (the megadeals). CEEPR overlap (2018-2025, 2024 USD): state and local adds USD 7.7bn for batteries and 7.7bn
for EVs to the federal USD 15.8bn. Corrected 2026-12-23: the grant part of the Scout package (1.09bn) had been counted at the
40% ratio of its 200m loan; it now counts in full, like the other megadeal packages.

## Gaps

No value found for GM-Samsung (Indiana), Ultium Spring Hill and AESC Smyrna (Tennessee), transformer plants, wind and
offshore-wind factories and ports (beyond Portsmouth), state hydrogen-hub shares, Louisiana ITEP abatements for LNG and
refineries; missing tax-expenditure years for Oklahoma, Colorado, Wyoming / West Virginia coal, Alaska FY2020-25, North
Dakota FY2018-23, Louisiana FY2018-20; CARB plans for FY2020-21, 2022-23, 2024-25; other states' EV rebates and local
abatements outside Texas.
