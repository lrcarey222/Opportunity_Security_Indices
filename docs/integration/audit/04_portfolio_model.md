# Audit 04: Portfolio Allocation Model (PAM)

> **Historical record. Do not quote its figures.** It describes PAM as committed on 22 December 2026, before the integration was built. PAM was corrected on 23 and 28 December and every result was rebuilt. Current figures are in [`BATTERY_CHAIN.md`](../../portfolio/BATTERY_CHAIN.md) and [`ALLIED_SUPPLY_CORRECTED.md`](../../portfolio/ALLIED_SUPPLY_CORRECTED.md).
>
> Faults in section 11 that have been fixed since:
> - **2 (precursor):** counted once since 23 December.
> - **4 (no crisis discount):** since 28 December all allied supply is delivered at 90%. Korean LFP cathode also loses the share made with Chinese iron phosphate, which the table in section 4 files under lithium.
> - **10 (Explorer labels):** now read from the links.
> - **14 (stale side runs):** all rebuilt on 29 December.
>
> Fault 1 (the graphite figure) is still open. The others were not checked again for this note.

Date: 2026-12-22. Scope: what the US battery model does, what it exports, what reads it, and what is missing or wrong for connecting it to the other three modules.

**Basis.** Everything describes the committed state of this worktree, HEAD `eed175df`. While this audit was under way another session began editing `R/portfolio/pm_build.R`, `pm_data.R`, `pm_model.R` and `pm_scenario.R` here, uncommitted (it adds `authority_ends`, `enforce_end_dates` and `contract_years`). Line numbers below are for the committed files; `pm_data.R` after line 83 and `pm_model.R` after line 54 shift by a few lines in the working copy. **[I]** marks my own inference or arithmetic. Everything else was read in the file cited. I ran no solves, builds or tests; I ran three small read-only calculations on committed CSVs.

## 1. Main points

- **The graphite partner baseline is wrong for its label.** The config says 84.3 kt is "2024 non-China imports". The extracted figure is 73.8 kt, and no battery-grade share is known. The only suppliers with anode-like prices, Korea and Japan, sent 8.1 kt.
- **The precursor baseline is not spare supply.** Its 85 kt is precursor already inside partner cathode that the model also counts at the cathode stage.
- **AIB labels are typed in by hand and nothing calculates with them.** Two are wrong against the 2 December 2026 brief: lithium chemicals (typed Partner, brief says Secure) and LFP cells (typed Catch Up, brief says Preserve).
- **Security and fiscal cost can be reported per scenario today.** Capability formation has no measure, competitiveness is a yes/no flag that is zero in all 24 central scenarios, and affordability is zero on every row unless a tariff regime is run.
- **Institutions are nearly unconstrained.** Only two bodies have a limit, and it counts programmes started per year, not plants.
- **A full run is slow.** The central dataset took 6,669 seconds. The memo's CSVs hold 163 solved runs that can be reused.

## 2. Dataset, scenarios and outputs

### Schema

`pm_schema()` (`R/portfolio/pm_data.R:13-68`) defines 12 tables, one CSV each in `config/portfolio/<dataset>/`.

| Table | Rows in `pilot_battery_chain` | Holds |
|---|---|---|
| capabilities | 7 | demand 2030; baseline domestic, partner, adversary; labels |
| interventions | 75 (67 columns) | cost, capacity, additionality, authority per option |
| chain_links | 7 | input per unit of output, partner China share |
| disruptions | 9 | survival by source class in each cutoff |
| outcome_params | 29 | multipliers for jobs, vehicles, emissions, trade effects |
| institutions | 2 | `max_new_starts`, `max_load` |
| resources, resource_use, gateways, compacts, prerequisites, interactions | 0 | in the engine, unused for batteries |

`pm_coerce()` (77-103) adds optional columns and keeps unknown ones without using them. `pm_validate()` (108-171) checks ids, enumerations, shares and chain cycles.

### Scenarios and overrides

- **Composition:** `pm_compose_scenario()` (`pm_scenario.R:28-45`) merges defaults, `base`, one preset for each of five dimensions (fiscal, institutional, international, economic, security), then the scenario's own fields.
- **Row overrides inside a scenario:** `pm_apply_overrides()` (63-78) takes table, id, column and a value or multiplier. Overriding `additionality` also rescales benefits, resource cost, emissions, jobs and affordability, but not investment.
- **Input overrides before the build:** `scripts/61 --override=<yml>` replaces dotted paths in `battery_chain.yml`; `--tag=<suffix>` names the new dataset.
- **Another scenario file:** `OPSI_PM_SCENARIOS` for `scripts/55`. `OPSI_PM_OUT_DIR` moves outputs and `OPSI_PM_SOLVER` picks HiGHS or GLPK.
- **`--override` does not reach graphite plants.** Their rows are copied from a prebuilt dataset, `pilot_graphite_china_parity_learn-central_allied-central` (`scripts/61:241-252`). The memo says so too (appendix A5).

`config/portfolio/pilot_battery_chain/*.csv` is generated. `scripts/61:407` deletes the old CSVs on each build, so hand edits there are lost.

### Output files, `outputs/portfolio/<dataset>/` (all tracked in git)

| File | Fields |
|---|---|
| `scenario_summary.csv` (24 scenarios) | scenario, status, time_limited, net_value_pv, fiscal_pv, fiscal_total_nominal, exposure, emissions_mt, afford_pv, jobs, competitive_capacity, partner_benefit_pv, n_interventions, coverage_min, selected, total_shortfall_share, objective, five preset names |
| `portfolio_<scenario>.csv` | intervention_id, start_year, fiscal_pv, exposure, econ_pv, resource_pv, emissions, jobs, afford_pv, competitive, partner_benefit, partner_fiscal, investment, investment_private, tranches_used, label, capability_id, instruments, delivery, partner_country, institution, authority_status, evidence_quality, param_status, net_value_pv |
| `stage_coverage.csv` | scenario, capability_id, disruption, year, trusted_supply, demand, coverage, climate_supply, baseline_supply |
| `outcomes.csv` | investment (total, private, public finance), jobs (operating, construction, local, net national), earnings, transition potential, EV value at risk, lost and protected; one row per disruption and year, so never sum it |
| `fiscal_by_category.csv` | scenario, intervention_id, capability_id, category, year, amount (nominal $m) |
| `fiscal_by_year.csv` | scenario, year, fiscal, compact_coordination, budget |
| `capacity_by_year.csv` | scenario, capability_id, year, additional_capacity, baseline_domestic, baseline_partner, baseline_adversary, demand_target |
| `constraints_<scenario>.csv` | constraint, group, dir, rhs, activity, slack, binding, lp_dual_fixed_integers |
| `eligibility.csv` | scenario, intervention_id, eligible, reason |
| `institutional_feasibility.csv` | intervention_id, institution, authority, authority_status, env, feasible |
| `infeasibility.csv` | scenario, constraint, group, required, shortfall, share_unmet, note |
| `frontier_cost_transition.csv` | summary fields plus floor, transition_min, transition_potential_mt, cell_coverage_min |
| `run_manifest.json` | dataset, data_status, inputs_checksum, git_commit, solver, r_version, quick, runtime_seconds, note |

In `outputs/portfolio/pilot_us/battery_chain/`: `chain_packages_<dataset>.csv` (P1 as `p_invest`, strike, break-even, competitive flag), `trade_choice*.csv`, `trade_effects_*`, `trade_market_response_*`, `trade_sensitivity*.csv`, `uncertainty_{draws,results,summary}.csv`, `political/` and `research/`.

### Solve times

| Dataset | Seconds | Mode | Commit in manifest |
|---|---|---|---|
| pilot_battery_chain | 6,669 | full, HiGHS | 11afa2d9 |
| _demand-net_zero | 2,780 | full | 6effd515 |
| _slip, _dy3, _nolinks | 2,548, 2,485, 2,399 | full | 6effd515 |
| _trade-current, _trade-none, _trade-excess_capacity | 378, 332, 395 | `--quick` | 6effd515 |
| pilot_magnets | 30 | full | 11afa2d9 |

These are wall times on a shared machine. No scenario in the 11 battery datasets hit the time limit. I found no timing log for the memo runs.

**The manifest commit is misleading for the central run.** It says `11afa2d9`, but the files last changed in `11ae8eaf`, the commit with the five fixes. The run was made on uncommitted code [I].

**Stale side runs.** `_dy3`, `_slip`, `_nolinks`, `_demand-*`, `_progx4`, the per-regime `_trade-*` output folders, `trade_sensitivity*.csv` and the political profile predate the fixes (`BATTERY_CHAIN.md:158`; confirmed by git dates). Do not compare them with the central run.

### Adding a row or a metric

- **An intervention:** add an entry to `programmes`, `allied` or `stockpiles` in `battery_chain.yml` (and a plant, if new), then rebuild with `scripts/61` and solve with `scripts/55`. The five core fields every row needs are earliest_start, lead_time_years, life_years, gross_capacity and additionality.
- **A reporting metric inside the engine:** five places. The `pm_profile()` list (`pm_scenario.R:213-232`); `getp` (`pm_model.R:74-82`); the `metrics` list (`pm_model.R:419-421`); `pm_extract()` totals (`pm_solve.R:281-288`); the fixed name list in `pm_summary_row()` (`pm_analysis.R:7-8`). It becomes an objective or a cap only if it also joins `expr`, the epsilon rows (364-379) and the weights (382-400).
- **A number that does not vary by portfolio:** an `outcome_params` row whose key starts `trade_` and whose capability is `*` is copied to `outcomes.csv` with no code change (`pm_outcomes.R:138-139`).
- **Safest for integration [I]:** compute new columns from `portfolio_<scenario>.csv` joined to `interventions.csv` on `intervention_id`. The uncommitted economy work already does this.

## 3. How each quantity is computed

| Quantity | Where | Today | Per scenario in committed outputs? |
|---|---|---|---|
| P1, chance a supported plant is built | `pm_econ.R:110-112`: logistic of equity NPV over capex, less 0.05 and 0.5 x price volatility, spread 0.1 | the contract price is set so that P1 = 0.90 | no; `p_invest` in `chain_packages_*` |
| P0, same plant with 45X only | same function, support removed | see below | **not exported**; P0 = P1 x (1 - additionality) |
| Additionality | `pm_econ.R:119-145`: (P1 - P0) / P1 | 0.71 for NMC cells, 0.96 or more elsewhere | in `interventions.csv` |
| Baseline investment | not modelled; the baseline is physical supply | none | no |
| Policy-induced investment | `pm_build.R:34-55`: P1 x capex, **not** x additionality | $7,823m in CELLS80_2035 | yes, `outcomes.csv` and `portfolio_*` |
| Coverage by stage | `pm_model.R:225-274` | trusted supply over demand in a cutoff | yes, `stage_coverage.csv` |
| Fiscal PV | `pm_scenario.R:182-222`, 3% discount from 2027 | nine categories | yes |
| Jobs | `scripts/61:264`: jobs per unit x capacity x additionality x 0.75 | 3,118 in CELLS80_2035 | yes |
| EV value lost | `pm_model.R:291-321`, `pm_solve.R:181-189` | $11.3bn with no new money, $4.1bn in CELLS80_2035 | yes |
| Competitive capacity | `pm_build.R:101-122`: 1 if unsupported break-even is within 10% of market price, else 0, times capacity | 0 in all 24 central scenarios | yes, but see faults |
| Buyer cost | `pm_trade.R`, only with `--trade` | zero on every row otherwise | `trade_choice.csv` only |

**P0 and P1 by first plant** (from `chain_packages_pilot_battery_chain.csv` and `interventions.csv`; P0 is my arithmetic):

| Option | P1 | P0 | Competitive flag |
|---|---|---|---|
| LI_DOM_CFD | 0.90 | 0.033 | 1 |
| PCAM_DOM_CFD | 0.90 | 0.001 | 0 |
| CAMN_DOM_CFD | 0.90 | 0.032 | 1 |
| CAML_DOM_CFD | 0.90 | 0.000 | 0 |
| CELLL_DOM_CFD | 0.90 | 0.000 | 0 |
| CELLN_DOM_CFD | 0.90 | 0.262 | 1 |

**Gross against additional investment.** The gap is trivial for the plants the model picks: $7,823m against $7,821m in CELLS80_2035, because LFP plants have P0 near zero. It would be 29% for NMC cells. `_U` rows (plants that follow without support) already use the additional basis, so a total can mix the two.

**Fiscal components, CELLS80_2035, PV $m** [my sum of `fiscal_by_category.csv`]: contract and offtake payments 15,995; extra 45X 1,016; admin 432; loan subsidy 398; equity 74. Total 17,916. The one category `procurement_incremental` holds price contracts, allied premiums and stockpile costs together, so they separate only by intervention.

**45X paid to plants already coming** is outside fiscal PV. The change in it is `credit_change_pv_usd_m`, kept in `outcome_params.csv` and the memo CSVs but not in `outcomes.csv`.

### The five objectives

| Objective | Usable now | Missing |
|---|---|---|
| Security | coverage by stage, worst cell coverage, EV value lost, `ev_value_protected` | `coverage_min` is blank unless the scenario maximises resilience; steps outside PAM (electrolyte, separators, foils) make coverage an upper bound |
| Capability formation | plants and capacity by stage | no measure at all. Learning lowers later plants' costs but is not reported as an outcome |
| Competitiveness | break-even price against market price per option | a graded measure; the flag adds kt and GWh together and covers only new US contract-backed plants |
| Affordability | regime buyer cost in `trade_choice.csv` | a per-portfolio figure. With no tariffs, taxpayers carry the premium and `afford_pv` is 0, so zero means "not computed", not "no effect" [I] |
| Fiscal cost | `fiscal_pv`, by year, by category | contracts, allied premiums and stockpiles split as named components; 45X baseline cost |

## 4. Parameter provenance

Tags are those in the config: [S] sourced, [D] derived, [J] judgement. "None" in the range column means the value is in neither the 100-draw run nor a memo stress case.

| Parameter | Value | Tag | Range tested | Could capability evidence replace it? [I] |
|---|---|---|---|---|
| Learning exponent b | -0.113, about 7.5% per doubling, all stages | [S] for cells; [J] for the rest | none for batteries; -0.2 in graphite variants | yes, by stage. The source is a battery-cell estimate (Barwick et al. 2025) and `graphite_plants.yml` calls its use for anodes a judgement |
| Opex learning | 3% a year for 5 years | [J] | none | yes, from yield and ramp evidence |
| Ramp | 3 years, all plants (`pm_row` default) | untagged | none | yes, launch and ramp-up evidence |
| Build time | 3 years; LFP cells 2 | [D] NMC cells; others untagged | none | partly |
| Completion chance | 0.80 building, 0.30 announced, 0.20 paused, 0.50 pre-decision | [J] | slip case 0.60, 0.10, 0.05 | yes, facility register |
| Trust factor | Chinese-owned 0, licensed 0.5 | [J] | LFP cells dom 80-100 GWh | yes, ownership register |
| Capex: lithium | $1.45bn, 22.5 kt | [S] | none | no |
| Capex: precursor | $480m, 30 kt | [D], capacity [J] | none | partly |
| Capex: NMC cathode | $720m, 30 kt | [D] | +/-25% | partly |
| Capex: LFP cathode | $494m, 30 kt | [S] DOE EA-2229 | +/-25% | no |
| Capex: NMC cells | $3.0bn, 25 GWh | [D] | +/-25% | partly |
| Capex: LFP cells | $1.0bn, 10 GWh | [D] | +/-25% | partly |
| Capex: graphite | $944m synthetic 31.5 kt [S]; $445m natural 33.75 kt [D] | mixed | none | no |
| Variable cost | lithium 5,924/t [S]; precursor 13,300 [J]; NMC cathode 23,500 [J]; LFP cathode 8,500 [J]; NMC cells $70/kWh [D/J]; LFP cells $62/kWh [J]; graphite 4,500 [J] and 4,310 [S] | mixed | +/-15% cathodes and cells only | partly: labour and yield |
| Utilisation | 0.85, 0.80, 0.80, 0.80, 0.70, 0.85 in the order above | NMC cells [D/J]; others untagged | none | yes |
| Market price | lithium 15,000 [D]; precursor 13,000 [D/J]; NMC cathode 25,000 [S]; LFP cathode 8,000 [D/J]; NMC cells $90/kWh [D]; LFP cells $50/kWh [S/D]; graphite 4,000 [D] | mixed | NMC cells +/-10%, LFP cells 40-60, Chinese prices +/-20% | no |
| Cost of capital | debt 8%, equity 13% (lithium 14%), half debt; 9.5% after tax [computed] | [J] in `graphite_plants.yml`, untagged in `battery_chain.yml` | memo: equity +/-3 points, debt +/-2 | partly |
| Investment response | hurdle 0.05, spread 0.1, risk premium 0.5 | [J], never back-tested | memo: spread 0.05 and 0.2, premium 0.25 and 0.75 | no |
| Loan subsidy rate | 7.8% of face value | one observed loan (Novonix) | none | no |
| Partner China share, 1-year | precursor in NMC cathode .25 [D]; lithium in it .45 [D/J]; lithium in LFP cathode .60 [J]; NMC cathode in cells .70 [D]; LFP cathode in cells .90 [J]; graphite in cells .75 [D/J] | mixed | .55-.85, .75-1.0, .60-.90 for the last three | no |
| Crisis survival | Korea and Canada 0.9; precursor 0.8 | [J] | .75-1.0; .65-.95 | no |
| Partner supply | section 5 | mostly [J] | halved in one memo case; not in the draws | partly |

Sources: `config/portfolio/pilot_us/battery_chain.yml` lines 23-53, 57-75, 77-192, 240-242, 402-441; `graphite_plants.yml`; `scripts/pam_memo/01_runs.R`.

## 5. Gross against qualified supply

`baseline.central.<stage>.dom` is expected output in 2030 of trusted US plants: capacity x completion chance x ramp x utilisation x trust factor (`research/pipeline.md`). It is not qualified output. `baseline.central.<stage>.par` is partner supply reaching the US, and is mostly typed in. **The trust factor applies to US plants only.** Partner figures carry no ownership discount.

| Stage | dom 2030 | par 2030 | What par is | Problem |
|---|---|---|---|---|
| Lithium (kt LCE) | 80 | 16 | 2024 imports from Chile and Argentina, HS 283691 and 282520; Comtrade gives 16.1 | all grades. Bessemer City (13.2 kt in dom) converts Argentine carbonate, and `pipeline.md` says not to add it to imports; up to 6.8 kt may count twice [I] |
| Precursor (kt) | 0 | 85 | [J] non-China precursor **inside** US-bound partner cathode | not available to US cathode plants, and already counted as cathode |
| NMC cathode (kt) | 73.9 | 136 | [D/J] 2025 Korean and Japanese shipments, 115 kt, plus Canada 20-25 kt | existing contracted trade, not spare capacity; HS 3824.99 is a mixed code |
| LFP cathode (kt) | 8.8 | 65 | [J] about half of Korea's planned 130 kt | tied to Korean-owned US lines under contract |
| Graphite (kt) | 29.6 | 84.3 | labelled 2024 non-China imports | see below |
| NMC cells (GWh) | 120.6 | 8.0 | [J] 6% of demand | share, not a measurement |
| LFP cells (GWh) | 92.9 | 7.2 | [J] NextStar, Canada, 12 GWh x 0.6 | single plant |

Of the 29.6 kt of US graphite, about 13.5 kt is from plants announced or not yet decided. Syrah (11.25 kt) and Novonix Riverside (20 kt x 0.75) were still awaiting customer qualification in the research note.

### The 84.3 kt graphite figure

US imports in 2024, not from China, from `outputs/portfolio/pilot_us/graphite/us_graphite_import_split_2024.csv` (Comtrade):

| HS code | Tonnes | $ per tonne | China, $ per tonne |
|---|---|---|---|
| 2504.10 natural, powder or flake | 37,959 | 1,253 | 3,654 |
| 3801.10 artificial | 29,845 | 4,946 | 3,294 |
| 3801.90 other preparations | 6,013 | 4,194 | 2,475 |
| **Total** | **73,816** | 2,986 | |

- **73.8 became 84.3 in commit `1224d64d` (2026-12-21).** The comment did not change. The commit message mentions "Canadian partner values", so the extra 10.5 kt is probably planned Canadian anode output, which is not a 2024 import. `data_gaps_2026_12.md:344-346` gives Vianode 15 kt and NMG 6 kt with a 0.9 US share, which do not produce 10.5 without a further factor. No derivation is recorded.
- **How much is battery-grade is unknown.** `GRAPHITE_INPUTS.md:89` says customs 10-digit lines or industry data are needed. `GRAPHITE_FRONTIER.md:13` calls 73.8 an upper bound. `data/reference/adcvd_orders.csv` lists the 10-digit lines for anode material (2504.10.5000, 3801.10.5010, 3801.10.5090), but the repo has no import data at that level.

What the unit values suggest [I]:

| Screen | kt | Share of 73.8 |
|---|---|---|
| Korea and Japan, all three codes ($4,600 to $10,800 a tonne in the graphite lines) | 8.1 | 11% |
| All partner lines at $4,000 a tonne or more | 20.8 | 28% |
| Canada, Madagascar, Mozambique and Mexico flake at $770 to $1,400 | 34.1 | 46% |

The price screen is too generous: high-priced artificial graphite also covers machined, nuclear and electrode-grade stock (for example Germany at $18,540). Spain, France, the UK and Brazil sell at $890 to $2,400, which fits electrode, lubricant and refractory uses. So 8 kt is a reasonable low case and 21 kt a high one, neither measured. Mozambique flake (7.9 kt) feeds Syrah's Louisiana plant, whose output is already in dom.

**A cross-check.** IEA puts 2025 battery-grade supply outside China, the US and Indonesia at 81.7 kt for all buyers (`iea_battery_grade_graphite_supply.csv`). The model gives the US more than all of it.

**Why it matters [I].** With no new money, 2035 graphite coverage is 129.6 / 369.7 = 35%. At 73.8 kt it would be 32%. With 8 to 21 kt it would be 14% to 18%, below the 25% that LFP cathode and LFP cells reach now. Graphite would then probably be the tightest link.

**Allied purchase caps** of 45 and 39 kt come from a partner balance built on older US demand (546 and 684 kt, against 272 and 370 now), so they are out of date.

### What survives a cutoff

I called `pm_survival()` on the committed table. Under `ADV_CUTOFF`, partner baselines and allied purchases (`sourcing`) survive at 1.0 for every stage except precursor (0.8). The 0.9 applies only to joint ventures (`delivery = partner`) with Korea or Canada, although its note reads "share of US-contracted allied output delivered in a crisis". Graphite and lithium partner supply also has no China content attached, since neither has an upstream link.

## 6. AIB labels

Typed at `scripts/61:129-136` and stored twice, as `aib_posture` and `strategic_choice`.

| PAM id | Typed | US brief, 2 December 2026 | Match |
|---|---|---|---|
| US_LI_CHEM | partner | secure (`batteries-refining` / `li-chemicals`) | **no** |
| US_PCAM | catch_up | catch_up (`bess-cathode`, shared) | yes |
| US_CAM_NMC | catch_up | catch_up (`bess-cathode`, shared) | yes |
| US_CAM_LFP | catch_up | catch_up (`bess-cathode`, shared) | yes |
| US_GRAPHITE | secure | secure (`bess-anode`) | yes |
| US_CELLS_NMC | preserve | preserve (`batteries-assembly` / `bess-cells`) | yes |
| US_CELLS_LFP | catch_up | preserve (`bess-cells`, shared) | **no** |

**No calculation reads them.** A search of `R/portfolio`, `R/political`, scripts 55-67 and the tests finds the fields only in the schema (`pm_data.R:16`), in builders that write them, and in `pm_pilot.R`, which reads the real AIB choice for a separate table (`outputs/portfolio/pilot_us/capabilities_derived.csv`, 11 capabilities). That table uses other ids (US_CATHODE, US_CELLS) and is not read by the battery model.

**Stage names disagree too.** PAM files graphite and cathode under Components in the battery dataset and graphite under Refining in the graphite dataset. AIB files both under Refining. Join on ids, never on technology and stage.

## 7. Authority and institutions

- **Status:** `authority_status` is one of existing, incremental, comprehensive. An option is excluded if its status ranks above the scenario's `institutional.env` (`pm_scenario.R:95`). It is typed by policy type in `battery_chain.yml:204-209`, not by option.
- **Limits:** `institutions.csv` gives `DOE_LPO` and `DOD_IBF` four new starts a year each. `DLA`, `DOD_DPA` and `DOS_DFC` have no row, so no limit. `max_load` is empty everywhere.
- **What the limit counts:** first tranches only (`pm_model.R:189-202`). One programme can hold a dozen plants.
- **In use:** materials contracts are `DOD_IBF`, existing. Cell contracts are `DOE_LPO`, incremental, though their authority text cites an Office of Strategic Capital loan. Allied purchases are `DOD_DPA`, existing. Stockpiles are `DLA`, existing. Allied joint ventures are `DOS_DFC`, incremental.
- **Effect:** under existing authority 80% coverage by 2035 is infeasible even with unlimited money, with 17% of the LFP cell requirement unmet; with the existing budget 41% is unmet (`infeasibility.csv`).

**What an Atlas mapping must supply** for each intervention: the PAM institution code; Atlas `program_id` and `authority_id`; a status value; the last usable year; allowed instruments, contract length and loan share; money by year, for `existing_budget_by_year`; and a starts limit, if one can be defended. The Atlas export (`pam_institutional_export.json`, 151 programmes, 39 touching batteries) has the programme, authority and instrument fields. By design it has no status value and no capacity limits, and every record is `descriptive_unreviewed`. `DOD_IBF` and `DLA` are missing from its 17-code crosswalk, which has `DLA_SM`. Audit 03 has the detail.

## 8. Memo runs that can be reused

In `docs/portfolio/pam_battery_memo/data/`, all tracked, built 2026-12-22 on the fixed model:

| File | Rows | Use |
|---|---|---|
| `strategies.csv` | 28 | four tool sets x five annual budgets and two coverage floors |
| `stress.csv` | 105 | 21 cases x 5 scenarios, untariffed |
| `leave_one_out.csv` | 18 | each option family removed |
| `path.csv` | 12 | cheapest portfolio at coverage floors of 30% to 95%, for all tools and for US plants plus stockpile |
| `economics_layers.csv` | 48 | break-even, P1, NPV and WACC for 8 plants under no support, 45X, and 45X plus loan, with and without duties |
| `economics_minimum_support.csv` | 192 | least support by tool and target probability; has `p_baseline` (P0) and `fed_pv_new_m` |
| `response_check.csv` | 80 | P under other response curves |
| `icl_check.csv` | 2 | check against a real plant |
| `atlas_battery_programs.csv` | 39 | Atlas programmes touching batteries |
| `facts.json` | - | every number in the memo text |

The run files share: status, fiscal_pv, coverage_min, investment, investment_private, jobs, resource_pv, cov_nmc, cov_lfp, cov_graphite, cov_cam_lfp, us_cells_added_gwh, ev_value_lost, ev_value_lost_base, tp_mt, loan_face, fiscal_loans, fiscal_cfd, fiscal_tax, fiscal_other, credit_change_pv, selected, shortfall. `selected` encodes the portfolio as `ID:tranches;...`. These files already split fiscal cost better than the main outputs. They lack P0, coverage of lithium, precursor and NMC cathode, competitive capacity and buyer cost.

Two of the 21 cases cannot reach 80% coverage: high demand, and allied supply halved. No stress case varies the learning rate or graphite's battery-grade share.

## 9. Uncommitted economy work, not on this branch

In `C:/Users/LCarey/osi-worktrees/portfolio` (HEAD `11afa2d9`, before the five fixes), untracked: `R/economy/{pm_economy,pm_macro,pm_trade_balance}.R`, `scripts/68_build_io_multipliers.R`, `69_portfolio_gdp_jobs.R`, `80_portfolio_macro_scenarios.R`, `config/portfolio/pilot_us/economy/`, `outputs/portfolio/pilot_us/battery_chain/economy/`, `docs/portfolio/ECONOMIC_IMPACT.md` and a test file.

- **What it adds, all reporting only:** GDP and supplier jobs through BEA 2017 input-output tables (`gdp_jobs.csv`), a battery trade balance (`trade_balance.csv`), net jobs by local labour market (`macro_labour.csv`), and federal cost and private leverage under three interest rates (`macro_rates.csv`).
- **It multiplies output and construction by additionality**, unlike `outcomes.csv`.
- **Its numbers are out of date.** Its headline portfolio costs $12.8bn; the same scenario now costs $17.9bn. It must be rerun before use.
- **Two script numbers clash here:** this branch already has `68_capability_space_extensibility_demo.R` and `80_write_outputs.R`.
- **Construction jobs differ by definition.** Its figure includes suppliers; `outcomes.csv` counts direct jobs only.

## 10. Stage mapping

| PAM id | AIB layer | Capability activity | Atlas | Relation |
|---|---|---|---|---|
| US_LI_CHEM | li-chemicals | BSC-04 (plant also covers BSC-01) | Refining, `lithium-chemicals` | AIB exact, capability partial |
| US_PCAM | bess-cathode | BSC-08 | Refining, `cathode-materials-and-precursors` | broader in all three |
| US_CAM_NMC | bess-cathode | BSC-08 | same | broader |
| US_CAM_LFP | bess-cathode | BSC-08 | same | broader |
| US_GRAPHITE | bess-anode | BSC-09, BSC-07 for the natural route | `synthetic-graphite-anode-grade` | AIB exact, others partial |
| US_CELLS_NMC | bess-cells | ACT-09 | `li-ion-cells-and-packs` | broader |
| US_CELLS_LFP | bess-cells | ACT-09 | same | broader |

Not in PAM: mining (BSC-01 to 03), nickel, cobalt and manganese refining (BSC-05, 06), electrolyte, separators, foils, binders and cans (BSC-10 to 14), packs (ACT-10), recycling (BSC-15, 16), production equipment (BSC-17, 18). The BSC ids are draft and uncommitted in `capspace`.

## 11. Faults

1. Graphite partner supply: 84.3 kt mislabelled, extra 10.5 kt undocumented, not battery-grade.
2. Precursor partner supply is already embedded in partner cathode.
3. Possible double counts: Mozambique flake with Syrah's output; Argentine carbonate with Bessemer City's.
4. Allied purchases and partner baselines take no crisis discount.
5. Allied graphite purchase caps rest on superseded demand.
6. Investment and construction jobs are not multiplied by additionality; operating jobs are.
7. P0 is not exported.
8. `competitive_capacity` adds kt and GWh, and is zero in every central scenario.
9. `afford_pv` is always zero.
10. Two AIB labels are wrong, and all are typed by hand.
11. The starts limit counts programmes, and three of five institutions have none.
12. Overrides do not reach graphite plants.
13. One cell learning rate is used for every stage and is not varied.
14. Side runs, and the results tables in `BATTERY_CHAIN.md`, predate the fixes.
15. The central manifest names the wrong commit.

## 12. Not checked

- Whether the committed central outputs reproduce from the committed code.
- The research notes' outside sources.
- PDF and HTML text of the memo against its data files.
- Test results: 59 `test_that` blocks exist across six `test-portfolio-*.R` files, and I ran none.
