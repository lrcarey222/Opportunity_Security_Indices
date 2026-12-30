# Portfolio allocation model (prototype)

A constrained resource-allocation model. It chooses which policy interventions to fund, which to skip and in what order, under federal budget, resilience, institutional and international constraints. It is a separate downstream consumer of the AIB Explorer's outputs and changes no AIB scoring.

| Document | Contents |
|---|---|
| [PORTFOLIO_MODEL_SPEC.md](PORTFOLIO_MODEL_SPEC.md) | Architecture, MILP formulation, fiscal accounting, validation, limitations |
| [DATA_READINESS.md](DATA_READINESS.md) | Repository audit and data readiness for the US pilot |
| [RESEARCH_BACKLOG.md](RESEARCH_BACKLOG.md) | Prioritised research and data needs |
| [GRAPHITE_NEIS_DECISIONS.md](GRAPHITE_NEIS_DECISIONS.md) | Judgement calls NEIS must make before graphite can be calibrated |
| [BATTERY_CHAIN.md](BATTERY_CHAIN.md) | Linked battery supply chain (lithium, pCAM, NMC/LFP cathode, graphite, NMC/LFP cells): embedded China content, plant-pipeline baselines, current-law options, cell floors and budget curve (provisional) |
| [STOCKPILE_AND_CAR_VALUE.md](STOCKPILE_AND_CAR_VALUE.md) | Settled battery assumptions: what a stockpile really costs, what a lost car is worth, and the cutoff odds that stay a judgement |
| [ALLIED_SUPPLY_CORRECTED.md](ALLIED_SUPPLY_CORRECTED.md) | Correction of 2026-12-28: allied iron phosphate counted as lithium, and purchases that always delivered in full. Limit of 12 US LFP cathode plants removed. 80% of cells costs $24.5bn and needs 14 such plants. That is a best case: about five times the announced capacity that is not Chinese-owned, with iron phosphate supply unchecked |
| [PRECURSOR_COUNTED_ONCE.md](PRECURSOR_COUNTED_ONCE.md) | Correction of 2026-12-23: allied battery precursor was counted twice (figures superseded by the row above) |
| [GOALS.md](GOALS.md) | Optimising for each outcome in normal years and in a cutoff: security, competitiveness, GDP, jobs, trade, affordability, climate, states (provisional) |
| [OUTCOMES.md](OUTCOMES.md) | Investment, jobs (Bartik job accounting) and emissions (production location; transition potential and efficiency) for every scenario (provisional) |
| [MAGNETS_FRONTIER.md](MAGNETS_FRONTIER.md) | Rare-earth magnets pilot: committed DoD-MP capacity, stockpiles, direct vs consumption demand (provisional) |
| [GRAPHITE_FRONTIER.md](GRAPHITE_FRONTIER.md) | First optimiser run on graphite: minimum federal cost of 25/50/80% trusted-supply floors (provisional) |
| [GRAPHITE_ECONOMICS.md](GRAPHITE_ECONOMICS.md) | Graphite plant economics under candidate packages: break-even prices, additionality, national value |
| [GRAPHITE_INPUTS.md](GRAPHITE_INPUTS.md) | Graphite pilot: candidate inputs extracted from repo data, caveats, what is still missing |
| [`config/portfolio/evidence_register.csv`](../../config/portfolio/evidence_register.csv) | Provenance, quality and status of every material parameter |

## Setup

- R ≥ 4.4 with `yaml`, `jsonlite`, `ggplot2` and a MILP solver.
  - **HiGHS (preferred):** `install.packages("highs")`. It is a Linux binary on Posit Package Manager; on Windows it compiles from source, which takes about 30 minutes with Rtools.
  - **GLPK (fallback):** `install.packages(c("Rglpk", "slam"))`. It is bundled in the Windows and macOS binaries; on Linux, install `libglpk-dev` first.
  - `pm_solve_model()` uses HiGHS when it is installed. Set `OPSI_PM_SOLVER=glpk` to force GLPK.
- No Python is needed.

## Commands

Run from the repo root (use the full `Rscript.exe` path on this Windows machine).

```
Rscript scripts/portfolio/make_synthetic_dataset.R        # (re)writes config/portfolio/synthetic/*.csv
Rscript scripts/55_build_portfolio_model.R synthetic       # all scenarios, frontiers, dividend, robustness (~10 min)
Rscript scripts/55_build_portfolio_model.R synthetic --quick   # scenarios only (~1 min)
Rscript scripts/56_build_portfolio_pilot_us.R              # US pilot assembly + gap report
Rscript scripts/57_build_portfolio_graphite_inputs.R       # graphite candidate inputs (env vars: docs/portfolio/GRAPHITE_INPUTS.md)
Rscript scripts/58_build_portfolio_graphite_economics.R    # graphite plant economics under candidate packages
Rscript scripts/59_build_portfolio_graphite_dataset.R [china_parity|protected_premium] [nat_max_plants]  # graphite model dataset
Rscript scripts/55_build_portfolio_model.R pilot_graphite_china_parity                  # graphite floor scenarios
Rscript scripts/60_build_portfolio_magnets_dataset.R [--basis=direct|consumption] [--demand=] [--completion=] [--credit=none|mineral]  # magnets dataset
Rscript scripts/55_build_portfolio_model.R pilot_magnets                                # magnets floor scenarios
Rscript scripts/61_build_portfolio_battery_chain.R [--disruption-years=1|3] [--pipeline=central|slip] [--links=on|off] [--demand=] [--case=]  # battery chain dataset + its scenario file
Rscript scripts/55_build_portfolio_model.R pilot_battery_chain                          # (or _dy3, _slip, _nolinks)
Rscript scripts/61_build_portfolio_battery_chain.R --trade=none|current|excess_capacity   # trade regime datasets (prices, deployment, buyer cost)
Rscript scripts/63_portfolio_trade_sensitivity.R [--workers=4] [--keep]   # one-at-a-time sensitivity of the trade regimes (about 1 hour)
Rscript scripts/64_portfolio_uncertainty.R [--n=100] [--workers=4]   # joint uncertainty: draws of demand, costs, survival and trade parameters (about 1.5 h)
Rscript scripts/65_portfolio_trade_choice.R [--workers=4] [--fresh]   # tariffs as a choice: the regime menu and national cost (about 5-10 min with HiGHS)
Rscript scripts/66_build_political_geo.R            # political profile step 1: plant and EV-plant districts, members' party (docs/portfolio/POLITICAL_PROFILE.md)
Rscript scripts/67_portfolio_political_profile.R    # political profile step 2: who gains, who pays, who is exposed, by state and district
Rscript scripts/68_build_io_multipliers.R           # economic impact step 1: US supply-chain multipliers from BEA tables (OPSI_BEA_IO_DIR; docs/portfolio/ECONOMIC_IMPACT.md)
Rscript scripts/69_portfolio_gdp_jobs.R             # economic impact step 2: GDP, direct and supplier jobs, and the battery trade balance of each solved portfolio
Rscript scripts/82_portfolio_macro_scenarios.R      # net jobs by labour-market slack and plant location; federal cost and leverage by interest rate and lender
Rscript scripts/100_portfolio_goals.R [--workers=6] [--budgets=1000] [--time-limit=300] [--merge]   # the most of each goal, a balance, or targets (docs/portfolio/GOALS.md)
Rscript scripts/101_portfolio_ideal_package.R [--workers=10] [--basis=net,gross,change] [--questions=climate]   # the ideal package per goal, tariffs included (4-5 hours; docs/portfolio/GOALS.md)
Rscript scripts/62_naatbatt_crosscheck.R   # NAATBatt cross-check of the battery plant pipeline (workbook path: OPSI_NAATBATT_XLSX)
Rscript -e "testthat::test_file('tests/testthat/test-portfolio-model.R')"
```

Outputs go to `outputs/portfolio/<dataset>/` (override with `OPSI_PM_OUT_DIR`). Each output file is described in the header of `scripts/55_build_portfolio_model.R`.

## Layout

| Path | Contents |
|---|---|
| `R/portfolio/pm_data.R` | Table schema, type coercion, validation |
| `R/portfolio/pm_scenario.R` | Scenario composition from YAML dimensions, eligibility, per-intervention fiscal and capacity profiles, institutional table |
| `R/portfolio/pm_model.R` | MILP construction |
| `R/portfolio/pm_solve.R` | HiGHS/GLPK solve, extraction, infeasibility diagnosis, constraint report with LP duals, exhaustive enumerator |
| `R/portfolio/pm_econ.R` | Project and equity cash flows, NPV/IRR, credit subsidy cost, price floors, investment response |
| `R/portfolio/pm_analysis.R` | Frontiers, interoperability dividend, robustness, marginal values |
| `R/portfolio/pm_charts.R` | ggplot builders |
| `R/portfolio/pm_pilot.R` | US pilot assembly from repo outputs |
| `R/portfolio/pm_inputs.R` | Candidate-input extractors (credit subsidy rates, GCIM capacity, AIB coverage, Evidence Base priors) |
| `config/portfolio/synthetic/` | **Synthetic** demonstration tables (ids `SYN_*`, partners `PARTNER_A/B/C`) |
| `config/portfolio/scenarios_synthetic.yml` | Scenario dimensions and combined scenarios |
| `config/portfolio/pilot_us/` | Curated capability crosswalk and candidate packages for the US pilot |

The synthetic and empirical inputs sit in separate folders and never mix. Every synthetic output carries `data_status: synthetic` in `run_manifest.json` and an "ILLUSTRATIVE" caption on every chart.

## Key assumptions

All of these are configurable per scenario:
- A 2027–2036 horizon, with starts allowed up to 2032.
- A 3% social discount rate (a normative choice).
- An excess burden of 0.2 per budget-scored dollar.
- Budget cost is FCRA-style budget scoring: loan face value is exposure, not spending.
- Disruptions are stress tests without probabilities.
- Resilience floors are explicit user requirements, never inferred from AIB classifications.
- Weighted objectives exist only as labelled normative scenarios.

## Limitations

These are in brief; see spec §11.
- The synthetic results demonstrate logic only.
- The US pilot has no calibrated quantitative parameters yet, so it produces a gap report, not a portfolio.
- Legal feasibility entries are provisional.
- Literature citations are recalled and await verification.
- Investment-response parameters are illustrative.
- CI installs `highs`, so the solver tests run there (r-tests.yml).
