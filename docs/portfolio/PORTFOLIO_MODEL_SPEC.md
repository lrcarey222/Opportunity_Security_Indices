# US industrial strategy portfolio allocation model: technical specification

Status: prototype v0.1 (2026-12-09). The engine is working and validated on synthetic data. The US pilot is assembled from repo outputs, but no calibrated optimisation has been run, because its core parameters are data gaps.
Code: `R/portfolio/` (pure functions), `scripts/55_build_portfolio_model.R`, `scripts/56_build_portfolio_pilot_us.R`.
Tests: `tests/testthat/test-portfolio-model.R`.

## 1. Purpose and scope

The model asks one question. Given a fiscal budget, institutional capacity and international options, which portfolio of policy interventions delivers the most security, competitiveness, affordability and sustainability? It also asks when an intervention is not justified at all.

It is a downstream consumer of the AIB Explorer. It does not change AIB scoring. An AIB classification (Secure, Preserve, Catch Up, Accelerate, Watch, Partner) tells the model that a capability is strategically relevant. It never creates a claim on public money by itself:

| Concept | Where it lives in the model |
|---|---|
| Strategic significance | `capabilities.aib_posture`, used only to define candidate sets and requirement floors chosen by the user |
| Market or coordination failure | `interventions.market_failure` (documented); a failure with no barrier gets no candidate |
| Investment barrier | `interventions.barrier`, and in the project-economics layer the variable an instrument changes |
| Policy additionality | `interventions.additionality` (with low/high bounds); only additional capacity counts |
| Net social and strategic value | `econ_benefit_pv − resource_cost_pv − mcpf × fiscal_pv`, kept separate from non-monetised outcomes |
| Institutional feasibility | `authority_status` against the institutional scenario, plus institution delivery-capacity constraints |

## 2. Architecture (six layers)

1. **Strategic capability assessment**: `capabilities` table. For the pilot it is built from the US memo facts by `pm_pilot_capabilities()`.
2. **Barrier and instrument diagnosis**: curated intervention packages, with instruments drawn from `config/industrial_policy/instruments.csv` and `config/partnership_instruments.csv`.
3. **Project economics and investment response**: `R/portfolio/pm_econ.R`. It turns a representative plant plus a package into expected fiscal cost and additional capacity.
4. **Portfolio optimisation**: `pm_build_model()` and `pm_solve_model()`, a multi-period mixed-integer linear program solved with HiGHS (the `highs` package; relative MIP gap 10⁻⁶), or GLPK (`Rglpk`) when HiGHS is not installed. `options(pm.solver = "highs" | "glpk")` or the `OPSI_PM_SOLVER` environment variable in scripts forces one. On the battery chain datasets the two give the same portfolios and costs. The exception is `STAGES80_2035` under current duties, where GLPK stops at its 300 s limit and HiGHS proves a solution 0.8% cheaper (2026-12-16).
5. **Institutional and international feasibility**: `pm_eligibility()`, institution rows, compacts and partner participation.
6. **Evaluation, uncertainty and learning**: `R/portfolio/pm_analysis.R` (frontiers, dividend, robustness, marginal values), the evidence register and the review/exit conditions on every intervention.

## 3. Decision unit

The decision unit is a **policy intervention or package applied to one capability**, started in a given year: for example, a separation plant supported by an offtake agreement and a price floor. Each package has a unique `intervention_id` and carries every field listed in spec section 4 of the brief. The `interventions` schema is in `pm_schema()`.

- Packages that support the same physical project share a `project_id`. The model treats them as mutually exclusive, so the same capacity, emissions or value can never be counted twice.
- "No additional intervention" is always feasible: every decision variable can be zero.
- A reformable baseline programme can be modelled as `action = discontinue`. Its fiscal cost and outcomes enter with a negative sign, and it is eligible only in reallocation scenarios.

## 4. Notation

| Symbol | Meaning |
|---|---|
| i ∈ I | candidate intervention (eligible in the scenario) |
| t ∈ T_i | allowed start year, from max(horizon start, earliest_start) to last_start |
| y ∈ Y | horizon year |
| k = 1..K_i | tranche (k = 1 is the base package; k ≥ 2 are optional scale-ups) |
| c | capability; d is a disruption stress case |
| F_{itk,y} | budget-scored federal cost in year y of tranche k started in t (§6) |
| Q_{itk,y} | additional capacity in year y = gross × additionality × ramp × decay^{k−1} |
| V_{itk} | net national value PV = (econ − resource) × delay discount × decay^{k−1} − mcpf × fiscal PV |
| s_d(c, class) | share of a supply class surviving disruption d (domestic, partner, partner:ISO, joint, sourcing, stockpile, adversary) |

## 5. MILP formulation

**Variables**
- z_{it1} ∈ {0,1}: start intervention i in year t.
- z_{itk} ∈ [0,1] for k ≥ 2: scale-up tranches, with z_{itk} ≤ z_{it1}.
- w_{p,y} ∈ {0,1}: both members of interaction p have started by year y.
- c_m ∈ {0,1}: compact m is adopted. The scenario fixes it to 1 (forced) or 0 (off), or leaves it free (optional).
- m ≥ 0: minimum coverage, used only by the max-resilience objective.
- s_r ≥ 0: shortfall, used only in infeasibility diagnosis.

**Constraints**
1. One start: Σ_t z_{it1} ≤ 1.
2. Diminishing returns: z_{itk} ≤ z_{it1}. A tranche costs the same but yields decay^{k−1}, so the response is piecewise-linear and concave.
3. Substitutes and shared projects: Σ_{i∈g,t} z_{it1} ≤ 1 for each `exclusive_group` g and each `project_id`.
4. Prerequisites with lag ℓ: Σ_{j∈R_i} Σ_{t' ≤ t−ℓ} z_{jt'1} ≥ z_{it1}, where R_i is an OR-set of acceptable predecessors.
5. Gateways: trusted capacity of c in year t ≥ g × demand_c × z_{it1}. Example: an import restriction is phased in only once trusted supply covers a share g of demand.
6. Annual budget: Σ F_{itk,y} z_{itk} + Σ_m coordination_m c_m ≤ B_y.
7. Optional exposure cap: Σ (loan face + guarantee exposure + gross equity + price-floor tail × years) z ≤ E.
8. Institutional delivery capacity per institution and year: at most `max_new_starts` starts, and Σ load_i × active_{i,y} ≤ `max_load`.
9. Shared factors (workforce, interconnection) per resource and year: Σ use × active − Σ supply × operating ≤ available_y. Shared infrastructure is a resource that one intervention supplies and others use.
10. Resilience, for each required capability c, each disruption d and each resilience year y:
    Σ_{class} baseline_c,class × s_d(c,class) + Σ s_d(c,class_i) Q_{itk,y} z_{itk} + interaction capacity ≥ floor_c × demand_c.
    Robustness comes from requiring the floor under every listed disruption. No probabilities are used.
11. Compacts. A member must start if its compact is adopted: Σ_t z_{it1} ≥ c_m. A joint-delivery package needs an adopted compact. Partner participation: Σ (partner benefit − partner fiscal) z ≥ partner outside option × c_m.
12. Interaction linearisation: w ≤ active_a, w ≤ active_b, w ≥ active_a + active_b − 1. Conflicts are therefore charged whenever both members are chosen.
13. Competitive capacity (batteries and graphite, 2026-12-18) is the expected additional capacity from supported US plants that, after learning, could stand alone. Standing alone means no CfD, loan or 45X, at the market price the plant faces, with an unsupported break-even (project NPV at WACC = 0) within 10% of that price (`competitiveness.margin`). It is set per intervention (`competitive_share`; `competitive_by_tranche` remains available for programmes whose tranches differ). Under `--trade`, the market price includes duty pass-through, so protection counts; the untariffed regime gives the strict test.
    **Second waves (batteries and graphite, 2026-12-22).** Plants of a programme started together all cost what the first does. Plants that learn are separate rows (`<id>_F<n>` supported, `<id>_U<n>` left to the market with 45X only; columns `follows`, `follows_min_plants`, `follows_max_total`). They can start only once n first-wave plants are finished, and the two waves share the programme's plant limit. Both are measured against the unsupported probability of a first plant with no programme.
14. Epsilon constraints, all optional: net value ≥ ε, fiscal PV ≤ ε, emissions ≥ ε, affordability cost ≤ ε, jobs ≥ ε, competitive capacity ≥ ε.
14. Supply-chain links (optional table `chain_links`: downstream c, input u, intensity a, partner China share h). For each linked c, disruption d and resilience year, continuous variables replace c's supply in constraint 10:
    - e_c ≤ surviving domestic supply of c;
    - y_c ≤ surviving partner and sourcing supply P_c;
    - for each input u: a·y_c − x_{c,u} ≤ a·(1 − h·(1 − s_d(u, embedded)))·P_c, where x is US backfill of partners;
    - material balance on each input: Σ_c a·e_c + Σ_c x_{c,u} ≤ trusted supply of u (itself built the same way if u has inputs).
    - Trusted supply of c is then e_c + y_c + stockpile and other direct supply.
    Without backfill, partner output is limited by its most China-dependent input (min-over-inputs). The `embedded` source class sets the survival of partners' Chinese inputs separately from the adversary's direct supply; for example, survival 1 when China cuts off the US only. Reported stage coverage (`stage_coverage.csv`) comes from a second LP that holds the chosen portfolio fixed and maximises e and y.
15. Committed capacity: an intervention with instruments `existing_policy` is not a choice. It gets one start at its earliest year, fixed on.

**Objectives.** These are alternatives, never mixed silently:
- `max_net_value`: maximise Σ V z + interaction value − compact coordination cost.
- `min_fiscal`: minimise PV budget-scored federal cost, subject to the requirements.
- `max_resilience`: maximise m, where m × demand_c ≤ available supply for every required c, d and y (a maximin coverage).
- `weighted`: user weights over normalised metrics. Labelled **normative** in configuration and outputs.

**Climate term (transition potential).** The emissions avoided because deployment continues during a disruption can enter the optimiser, not just the outputs.
- **Expression:** Σ over stages with a deployment-emissions value of k_c × trusted supply_c, for one disruption and year. The defaults are the scenario's first disruption and last resilience year (`objective.climate_disruption`, `objective.climate_year`).
- **Weight:** k_c = `pm_tp_coef()` = disruption years × forgone share × avoided Mt per unit, floored at 0. The same weights drive the climate and baseline reporting LPs and `transition_potential_mt`, so the optimiser and the report agree.
- **Two uses:**
  - `weights.transition` in the weighted objective;
  - `epsilon.transition_min`, a floor on *net* potential in Mt over the no-new-policy baseline. `pm_run` solves the baseline LP once, stores it as `epsilon.transition_baseline_mt`, and adds it to the row.
- **Trade-off surface:** `pm_frontier_transition()` returns the minimum fiscal cost for each pair of (common cell floor, transition floor). It writes `frontier_cost_transition.csv` when a scenario file has `frontiers.cost_transition`.
- **Caveat:** the potential is conditional on the disruption occurring; it is not probability-weighted.

Every objective carries a tie-break of 10⁻⁶ on fiscal cost, so with equal value the cheaper portfolio, or none, wins. `max_resilience` is solved lexicographically: maximise m, then minimise fiscal PV with m held at its optimum. A tie-break weight alone falls below the solvers' tolerance.

`demand_mult` may be one number or a list by capability (with `default`), for stages growing at different rates.

**Pareto exploration** uses the epsilon-constraint method: `pm_frontier_epsilon()`, the cost-of-resilience curve `pm_frontier_resilience()` and the budget-value curve `pm_frontier_budget()`. No single weight vector is privileged.

**Infeasibility.** `pm_diagnose()` adds shortfall variables only to requirement rows (resilience floors, epsilon floors, forced compact membership, partner participation) and minimises their normalised sum. Its output names each unmet requirement and its size. The portfolio is never reported as if the requirement had been met. If the budget alone makes the problem infeasible (forced commitments cost more than the budget), the budget rows also get a heavily penalised shortfall, and the output says so.

**Duals.** Two kinds of marginal value are reported side by side. `pm_constraint_report()` gives LP duals with the integer decisions fixed at the optimum; these value marginal changes holding the selected portfolio fixed and are not MILP shadow prices. `pm_marginal_values()` gives scenario re-solve values: the change in the optimum when one constraint is relaxed.

## 6. Fiscal accounting

Budget-scored cost per year (`pm_profile()`):
- Upfront, spread over build years: grant + gross equity × (1 − expected recovery) + loan face × credit subsidy rate + guarantee exposure × expected loss rate.
- Annual, during the support period and scaled by ramp-up: production incentive + expected price-floor payments + incremental procurement cost. Tax expenditure (45X) runs for `tax_years` when that optional column is set, not for the whole support period. The 2026-12-12 fix stopped 45X being counted for the 15 years of a CfD.
- A scenario can keep categories off the budget rows with `fiscal: {budget_excludes: [tax_expenditure]}`. 45X is an uncapped entitlement, not appropriated money. Excluded categories are still counted in fiscal PV.
- A price contract is paid for its term only (`floor_years`, 15 years). The sponsor sells at the uncertain market price afterwards, and the strike reflects that (`pm_project_cashflows()`, 2026-12-22).
- 45X follows the calendar phase-down from the year a plant first produces (`credit_phase` in the packages, `pm_package_policy()`). Values that depend on the start year sit in the optional column `by_start` and are applied by `pm_row_at()` (2026-12-22). Supported plants are charged for 45X only beyond what their unsupported probability would claim.
- Administration, from the start year through the support period.

Reported separately and never added to budget cost: loan face value, guarantee exposure, gross equity, price-floor tail liability (p95), and tariff revenue. Tariff revenue nets against cost only if `count_tariff_revenue: true`.

The model keeps five categories apart: (1) federal fiscal expenditure (budget-scored); (2) public financial exposure; (3) private investment mobilised (gross capacity × capex in the project layer); (4) economic resource cost (`resource_cost_pv`); (5) transfers, where subsidies and tariffs move money between actors and are not resource costs. (6) Net national value = benefit − resource cost − excess burden.

`pm_credit_subsidy_rate()` implements the FCRA logic: 1 − PV of expected repayments ÷ face value, discounted at the Treasury rate. `pm_price_floor()` gives the expected and p95 payment on a deterministic lognormal price grid.

The existing-policy baseline for the pilot is `policy_baseline.csv`, built from the federal spending tracker's five ledgers by tech × stage. The tracker's rule that ledgers are never summed carries over. Tagging lines as legally committed or reformable is still a gap (`legally_committed`, `reformable` columns).

### Outcomes beyond cost and coverage (`pm_outcomes.R`, `outcomes.csv`)

These are reported per feasible scenario and never enter the objective. Method and sources: [OUTCOMES.md](OUTCOMES.md).

- **Investment.** Optional intervention columns: `investment` and `investment_private` (expected $m per tranche) and `investment_mult` (per-tranche multipliers for learning). Public finance = investment − private. Only US plants count as US investment.
- **Jobs (after Bartik).** `jobs` holds additional direct operating jobs: expected plants × additionality × a realisation factor. The other measures are derived from it and are never summed:
  - total local jobs, using a commuting-zone multiplier;
  - a national net-jobs range;
  - construction job-years, from investment;
  - earnings gains to original residents for booming, average and distressed sites;
  - fiscal PV per direct job, as a descriptor only.
- **Emissions: two channels, never summed.**
  - *Production location.* `emissions_mt` holds lifetime emissions avoided by producing in the US rather than importing from China.
  - *Transition potential.* Deployment kept going in a disruption relative to the no-new-policy baseline: signed Δ trusted supply × disruption years × forgone share × avoided Mt per unit. Transition efficiency is that potential per $bn of investment and per $bn of federal cost. This follows the method, not the numbers, of a transition-acceleration framework.
  - *Baseline and allocation.* The baseline is a reporting LP: every choice off, committed capacity on, floors relaxed. Scenario and baseline allocate shared inputs by the same rule, weighting flows by avoided emissions per unit.

## 7. Project economics and investment response (`pm_econ.R`)

- **Project-level cash flows** are unlevered, after-tax free cash flows discounted at the after-tax WACC.
- **Equity-level cash flows** are free cash flow plus debt drawn minus debt service, discounted at the cost of equity.
- Financing never enters project cash flows, so it is not double counted. A test asserts that a cheaper loan leaves project cash flows unchanged.
- Each instrument acts through one mechanism:

| Instrument | Mechanism |
|---|---|
| Grant | Lowers net capex |
| Production incentive | Adds revenue per unit |
| Loan or guarantee | Lowers the debt rate |
| Price floor | Pays out on the downside of a price grid and halves revenue CV |
| Offtake | Fixes the price on a share of output and removes that share's CV |
| Tariff | Raises the output price, or input costs for downstream users |
| Infrastructure or workforce | Reduces opex |

- **Investment response.** P(invest) is a logistic function of NPV ÷ capex − θ − λ × revenue CV. Additionality = (P_policy − P_counterfactual) ÷ P_policy. Expected fiscal cost is paid whenever the project proceeds (P_policy). Capacity is additional only for P_policy − P_counterfactual. The counterfactual package is existing policy.
- **Net national value** = (P_policy − P_counterfactual) × social NPV of the unsubsidised, untaxed plant at the social discount rate, plus external benefits. A positive private NPV with support is never treated as a social benefit.
- The behavioural parameters θ, σ and λ are **illustrative** (EV-RESP-LOGIT) and must be estimated before calibrated use.

## 8. Complementarities, conflicts and sequencing

`interactions` rows have a type (complement, conflict, shared_infrastructure, learning or substitute_partial) and deltas on capacity, value, emissions and affordability. Each delta follows the definition interaction = Y(A,B) − Y(A) − Y(B) + Y(∅).

- Necessary prerequisites are rows of `prerequisites` (OR-sets with a lag).
- Gateway conditions are rows of `gateways`.
- Substitutes are handled by `exclusive_group` and `project_id`.
- Shared infrastructure is modelled through `resource_use.supply`.
- Sequencing comes from start-year variables, lead times, ramps and lags.
- The default is no interaction: the pilot carries none until there is evidence for them.

## 9. International interoperability

Each capability can offer domestic, sourcing, partner, joint (compact) and stockpile options. `pm_dividend()` holds requirements, objective, budget and economics fixed and compares these regimes:

| Regime | Allowed options |
|---|---|
| `domestic_only` | Domestic and stockpile options; baseline trade kept |
| `independent` | Adds commercial sourcing and stand-alone partner plants |
| `coordinated` | Adds joint packages and **forced** compacts, which bring reciprocal commitments and coordination costs |
| `coordinated_optional` | Compacts the optimiser may decline |

The dividend is reported per capability family and in total. It covers the fiscal saving against the independent regime, the change in net value and the partner benefit. Feasibility changes are classified as "restores feasibility" or "loses feasibility".

The forced regime can show a negative dividend: a binding reciprocal commitment can cost more than it saves. The optional regime is never worse than independent by construction. The output therefore reports both, so that the cost of commitment is visible.

**Partner participation constraints:**
- Each partner package is ineligible if the partner's net benefit falls below its outside option.
- At the compact level: Σ partner net benefit ≥ the compact's outside option.
- Credibility below the scenario threshold excludes a package.
- Survival factors by `partner:ISO` let correlated upstream dependencies (a partner plant that relies on adversary precursors) be modelled explicitly.

## 10. Validation (Phase 4)

`tests/testthat/test-portfolio-model.R` holds 14 tests and 101 expectations:

| Check | How it is tested |
|---|---|
| Hand-calculated knapsack | Benchmark, with and without excess burden |
| Exhaustive enumeration | Enumeration = MILP on a 3-year instance with prerequisites, a shared project, a resource and start-year choice, at four budgets |
| No intervention | Optimal when nothing adds value or there is no money |
| Monotonicity | A smaller budget never helps; once infeasible it stays infeasible; tighter floors never cost less |
| Logic in solutions | Prerequisite and lag satisfaction, one package per project, capacity bounds |
| Budget reconciliation | By-year cost ≤ budget; categories sum to the yearly total |
| Gateway timing | The gated measure starts only once trusted capacity reaches the threshold |
| Interactions | Conflicts charged whenever both are chosen; complements only when both are |
| Infeasibility diagnosis | Exact shortfall reported |
| Eligibility | Institutional and partner reasons are explicit |
| Partner participation | A forced compact the partner would reject is infeasible |
| Reproducibility | Identical scenarios give identical outputs |
| Pure functions | Validation, fiscal profiles (loan face never scored), NPV/IRR, credit subsidy cost, price floor, separation of project and equity cash flows |

Solver tests need a MILP solver (`highs` or `Rglpk`). CI installs `highs` (r-tests.yml), so they run there. Without a solver they skip, and the pure tests run everywhere.

## 11. Known methodological limitations

- **Linearity and timing**
  - Lifetime metrics are linear in selection. Interaction effects on lifetime value are not discounted by start year.
  - Interaction capacity starts at the longer of the two lead times.
- **Disruption representation**
  - Baseline capacity is constant over the horizon.
  - Disruption survival is static, with no time-to-restore dynamics within a year. Stockpiles are treated as an annual flow of available units.
- **Scenario multipliers.** Economic scenario multipliers (capex, learning, price) are crude scalars applied to fiscal and value fields. They are not re-run through the project-economics layer.
- **Investment response.** The response is logistic with illustrative parameters. No continuous response functions are estimated yet: the prompt's MVP rule applies, using discrete packages.
- **Production-network effects** enter only through explicit prerequisites, interactions, gateways and resources. No input-output multipliers are used (by design).
- **Distribution** of benefits across US regions is recorded only as a `geography` text field.
- **Data and legal assessments**
  - Institutional and legal feasibility is a provisional desk assessment.
  - For the pilot, quantitative parameters are gaps, so no calibrated US result exists.

## 12. Explorer integration path

Phase 5 recommendation. The outputs are flat CSVs keyed by `scenario`, `intervention_id`, `capability_id`, `year` and `constraint`, plus `run_manifest.json`.

1. Add a JSON export step, in the style of `scripts/46_build_policy_module.R`, that writes hashed files to `dashboard/public/data/portfolio/`. The `synthetic` dataset ships only with an "Illustrative" banner.
2. Add a lab route (`/lab/portfolio`, the way the policy module started) with five views: portfolio overview, cost-of-resilience and budget frontiers, interoperability dividend, institutional feasibility, and evidence/sensitivity.
3. Link capability cards on the Sector and Country pages only once a capability has a calibrated (non-gap) run. Until then, show only the data-gap status.

Existing AIB outputs are read and never written, so current workflows stay untouched.
