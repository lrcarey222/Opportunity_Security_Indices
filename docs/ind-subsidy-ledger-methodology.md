# India subsidy ledger: methodology (draft, 2026-12-01)

Union (central) government support for energy and critical-minerals industrial policy at subsidy value, on the shared
engine and NEIS coverage (`docs/subsidy-comparison-methodology.md`). Built with the generic classifier
(`scripts/utils/subsidy_config/classify_generic.py ind`), `config/ind_subsidies/ratios.csv` and `overrides.csv`, and
`scripts/52_build_country_subsidies.R --country ind`. State schemes are noted, not counted.

## Sources

`data/reference/ind_subsidies/awards_source.csv`: 332 researched rows, mostly Union Budget "Notes on Demands for
Grants" actuals (MNRE, Heavy Industries, Power, Coal, Petroleum, Atomic Energy, Mines) for FY2018-19 to FY2024-25 and
the FY2025-26 Revised Estimate, plus SECI PLI allocation tables, PIB releases and IEEFA; research notes in
`research_summary.md` and `ratios_evidence.md`. Programme-year rows are dated at the fiscal-year end (31 March), so
calendar 2021-2025 in the comparison covers FY2020-21 to FY2024-25.

| Block (INR crore, FY2018-19 to FY2025-26) | Coverage |
|---|---|
| Deployment grants | Grid solar programme 15,522, off-grid solar 1,504, wind generation-based incentive 7,520, small hydro, bio-energy, hydro enabling support, Green Hydrogen Mission programme spend 346 |
| Demand side | PM Surya Ghar rooftop solar 24,818 (FY2025-26 RE is 17,000 of it), PM-KUSUM 9,772, FAME I and II 10,382, PM E-DRIVE 2,293 |
| Grid | Green Energy Corridor, north-east transmission 6,470, National Electricity Fund interest subsidy 2,706, battery storage VGF 100 |
| Manufacturing | Auto PLI payouts 2,334 (EV makers). Solar-module PLI, battery-cell (ACC) PLI and SIGHT electrolyser / hydrogen awards are ceilings with nothing paid (status conditional: not counted) |
| Nuclear | NPCIL budget equity 49,520 (20% placeholder ratio), BHAVINI prototype fast breeder 880 (100%), DAE projects and R&D |
| Fossil producer support | Coal exploration 4,261, coal gasification programme cash 285 (the Rs 7,150 crore of selected-bidder ceilings are excluded), Assam gas-cracker feedstock subsidy 4,018 (gas refining), strategic petroleum reserve crude, O&M and caverns |
| Finance | IREDA and SECI equity (0%: commercial, dividend-paying), KABIL Argentina lithium (foreign, 20%), IREDA / PFC / REC lending at market rates (note only) |
| Not counted | LPG, kerosene and fertiliser price support (consumer relief, about Rs 14.3 lakh crore), FY2026-27 Budget Estimates, announced ceilings (critical minerals mission 16,300, offshore wind VGF, recycling scheme, 2025 battery VGF tranche) |

## Results (2018-2025, 2024 USD)

Domestic face value USD 17.0bn, subsidy value USD 12.4bn. In the 2021-2025 comparison India is **0.055% of GDP**
(grants 0.026%, purchase incentives 0.015%, RD&D 0.010%, loans and equity 0.005%), the lowest of the countries built so
far. Manufacturing stages: 0.003%. CEEPR scope (EV manufacturing, auto PLI): USD 79m. NIPO check (December 2026): 136 of
178 national / NFI entries match; most unmatched entries are aggregate revised-budget notices (fertiliser and LPG price
support) and a USD 1.5bn multilateral low-carbon loan.

## Limitations

- **No tax expenditures**: the Union Budget's Statement of Revenue Impact of Tax Incentives (customs concessions on
  solar and battery inputs, income-tax deductions) was not extracted, so the tax-credit segment is empty.
- India's big manufacturing schemes (solar PLI, ACC battery PLI, SIGHT) had paid little or nothing by end-2025; the
  ledger counts cash, so their ceilings (over Rs 43,000 crore) do not appear.
- NPCIL's 20% ratio is a placeholder; FY2025-26 values are Revised Estimates; DST / CSIR energy R&D cannot be separated
  from budget heads; distribution reform (RDSS) and ethanol / compressed-biogas schemes were left out of scope.
- India does not report to the IEA RD&D database, so the ledger's own R&D rows (mostly DAE) are the RD&D segment.
