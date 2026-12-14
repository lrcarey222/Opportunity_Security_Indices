# Saudi Arabia subsidy ledger: methodology (draft, 2026-12-01)

Saudi central-government (and state-fund) support for energy and critical-minerals industrial policy at subsidy value,
on the shared engine and NEIS coverage (`docs/subsidy-comparison-methodology.md`). Built with the generic classifier
(`scripts/utils/subsidy_config/classify_generic.py sau`), `config/sau_subsidies/ratios.csv` and `overrides.csv`, and
`scripts/52_build_country_subsidies.R --country sau`.

**Exchange rate:** FRED's SAR series returned a bot-challenge page, so `data/raw/sau_subsidies/fred_CCUSMA02SAA618N.csv`
holds the 3.75 riyal-per-dollar peg (unchanged since 1986) in FRED's layout.

## Sources

`data/reference/sau_subsidies/awards_source.csv`: 65 researched rows (Aramco, SEC, SIDF and Lucid filings, PIF and
Ministry of Finance statements, IMF); research notes in `research_summary.md` and `ratios_evidence.md`.

| Block (2018-2025) | Coverage and ratio |
|---|---|
| Saudi Electricity Company | 2020 conversion of government liabilities into a perpetual mudaraba instrument (SAR 167.9bn) and the 2025 settlement (SAR 5.7bn) at **5.2%**, the fair-value concession SEC records (a market-hybrid pricing would give about 31%); split 30% gas, 20% oil, 50% grid |
| EVs | Lucid: PIF equity USD 7.5bn (0%: PIF targets commercial returns; the 2026 Series C suggests overpayment, sensitivity about USD 1.6bn), PIF delayed-draw loans USD 2.0bn (20% placeholder), Ministry of Investment capex grants SAR 0.73bn (100%); Hyundai CKD plant (PIF 70%, 0%) |
| Hydrogen and power | NEOM Green Hydrogen: SIDF loan SAR 4.7bn (30%: interest-free with fees of about 0.5-2.1% a year), National Infrastructure Fund loan (10%), NEOM equity (0%); PIF share of the ACWA Power rights issue (0%) |
| Minerals | Manara Minerals 10% of Vale Base Metals (foreign, 0%); SIDF mining and energy approvals (30%) |
| Not counted | Aramco domestic price equalisation (SAR 1,271bn 2018-2025: the government pays Aramco the gap between reference and regulated prices, but the benefit lands as below-market prices for users, so it is consumer relief), the SEC tariff balancing account, the Citizen's Account, industrial feedstock pricing (no official estimate); Lucid's undrawn SIDF loan (conditional) and announced incentive ceilings |

## Results (2018-2025, 2024 USD)

Domestic face value USD 57.0bn, subsidy value USD 3.5bn; assets abroad (Lucid, Vale Base Metals) USD 12.2bn face, USD
0.4bn subsidy. In the 2021-2025 comparison Saudi Arabia is **0.021% of GDP**, the lowest in the comparison: state
support runs through PIF equity at commercial terms and through below-cost domestic energy prices, which this framework
records as consumer relief. Counting the Aramco price equalisation would add roughly 4% of GDP a year. NIPO check
(December 2026): 24 of 25 national / NFI entries match.

## Limitations

- No SIDF energy or mining split for 2018-2021, 2023 or 2025; no PIF amounts for Ceer, EVIQ or the renewable projects;
  no tax-expenditure estimates for special economic zones or customs exemptions; no energy budgets for KACST, KAUST,
  KAPSARC or RDIA (the RD&D segment is empty).
- The SEC concession figure is from a secondary reading of SEC's 2020 statements; PIF's ACWA share, the Hyundai stake
  and the NEOM equity are derived.
