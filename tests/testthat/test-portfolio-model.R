# Portfolio allocation model (R/portfolio/): validation tests. Spec: docs/portfolio/PORTFOLIO_MODEL_SPEC.md s10.
# Solver tests need a MILP solver (highs, preferred, or Rglpk); they skip without one; pure tests always run.

pm_root <- function() normalizePath(test_path("..", ".."), winslash = "/", mustWork = TRUE)
for (f in sort(list.files(file.path(pm_root(), "R", "portfolio"), "\\.R$", full.names = TRUE))) source(f, local = FALSE)

# ---- tiny dataset builder ----
pm_tiny_iv <- function(id, cap = "C1", ...) {
  base <- list(intervention_id = id, label = id, capability_id = cap, project_id = "", action = "add", instruments = "grant",
               delivery = "domestic", partner_country = "", strategic_objective = "", market_failure = "", barrier = "", geography = "",
               institution = "AG", authority = "", authority_status = "existing", exclusive_group = "", evidence_quality = "none",
               param_status = "synthetic", source_ids = "", review_exit = "", earliest_start = 2027, lead_time_years = 0, ramp_years = 1,
               life_years = 20, support_years = 0, gross_capacity = 0, additionality = 1, additionality_low = NA, additionality_high = NA,
               grant = 0, equity_gross = 0, equity_recovery_rate = 0, loan_face = 0, credit_subsidy_rate = 0, guarantee_exposure = 0,
               expected_loss_rate = 0, production_incentive_annual = 0, price_floor_expected_annual = 0, price_floor_tail_annual = 0,
               tax_expenditure_annual = 0, procurement_incremental_annual = 0, admin_annual = 0, tariff_revenue_annual = 0,
               econ_benefit_pv = 0, resource_cost_pv = 0, emissions_mt = 0, jobs = 0, afford_pv = 0, competitive_share = 0,
               partner_benefit_pv = NA, partner_fiscal_pv = NA, partner_outside_pv = NA, partner_credibility = NA,
               n_tranches = 1, tranche_decay = NA, institution_load = 0, learning = FALSE)
  as.data.frame(utils::modifyList(base, list(...)), stringsAsFactors = FALSE)
}
pm_tiny <- function(ivs, caps = NULL, ...) {
  caps <- caps %||% data.frame(capability_id = "C1", label = "C1", family = "f", tech_id = "", stage_id = "", aib_posture = "", strategic_choice = "",
                               unit = "u", evidence_quality = "none", param_status = "synthetic", source_ids = "", demand_target = 100,
                               baseline_domestic = 10, baseline_partner = 0, baseline_adversary = 90, demand_sensitive = FALSE)
  pm_coerce(c(list(capabilities = caps, interventions = do.call(rbind, ivs)), list(...)))
}
pm_sc <- function(budget = 100, start = 2027, end = 2027, ...) {
  pm_merge(pm_default_scenario(), utils::modifyList(list(horizon = list(start = start, end = end, last_start = end), discount_rate = 0, mcpf = 0,
                                                         fiscal = list(budget = budget)), list(...)))
}

# ---- pure tests (run everywhere) ----
test_that("synthetic dataset loads and validates; validation catches broken references", {
  dir <- file.path(pm_root(), "config", "portfolio", "synthetic")
  fs <- list.files(dir, "\\.csv$", full.names = TRUE)
  d <- pm_coerce(stats::setNames(lapply(fs, utils::read.csv, colClasses = "character", na.strings = ""), sub("\\.csv$", "", basename(fs))))
  expect_equal(nrow(pm_validate(d)), 0)
  expect_true(all(d$interventions$param_status == "synthetic"))
  expect_true(all(grepl("^SYN_", d$capabilities$capability_id)))
  bad <- d; bad$prerequisites$requires_any[1] <- "NOPE"; bad$interventions$additionality[1] <- 1.5
  p <- pm_validate(bad)
  expect_true(any(grepl("unknown intervention NOPE", p$problem)))
  expect_true(any(grepl("additionality outside", p$problem)))
})

test_that("profiles: grants spread over build years, loans scored at subsidy cost not face value", {
  r <- pm_tiny_iv("A", grant = 90, lead_time_years = 3, loan_face = 1000, credit_subsidy_rate = 0.1, gross_capacity = 10, additionality = 0.5)
  sc <- pm_sc(start = 2027, end = 2034)
  p <- pm_profile(pm_coerce(list(interventions = r))$interventions[1, ], 2027, sc)
  expect_equal(sum(p$fiscal), 90 + 100)               # grant + 10% subsidy cost, never 1000 face value
  expect_equal(p$fiscal[1:3], rep(190 / 3, 3))
  expect_equal(p$exposure, 1000)
  expect_equal(p$capacity[3], 0); expect_equal(p$capacity[4], 5)   # operates after 3-year lead time; additional = 10 x 0.5
})

test_that("project economics: NPV/IRR, separate project and equity flows, subsidy cost, price floor", {
  expect_equal(pm_npv(c(-100, 110), 0.1), 0, tolerance = 1e-12)
  expect_equal(pm_irr(c(-100, 110)), 0.1, tolerance = 1e-8)
  expect_equal(pm_credit_subsidy_rate(0.04, 10, 0, 0.5, 0.04), 0, tolerance = 1e-10)   # risk-free loan at Treasury rate costs nothing
  expect_gt(pm_credit_subsidy_rate(0.04, 10, 0.03, 0.5, 0.04), 0)
  expect_equal(pm_price_floor(1, 100, 0.2)$expected, 0)
  pf <- pm_price_floor(100, 100, 0.3); expect_gt(pf$expected, 0); expect_gte(pf$tail, pf$expected)
  p <- list(capex = 1000, build_years = 2, life = 20, capacity = 10, utilization = 0.9, price = 20, price_cv = 0.3, var_cost = 8,
            fixed_opex = 30, tax_rate = 0.21, dep_years = 10, debt_share = 0.5, cost_of_debt = 0.07, cost_of_equity = 0.12, loan_tenor = 15)
  a <- pm_project_cashflows(p, list()); b <- pm_project_cashflows(p, list(guarantee_rate = 0.045))
  expect_equal(a$fcf, b$fcf)                       # financing never enters project-level flows
  expect_gt(b$npv_equity, a$npv_equity)            # cheaper debt helps equity
  g <- pm_project_cashflows(p, list(grant_share = 0.3)); expect_gt(g$npv_project, a$npv_project)
  d <- pm_derive_intervention(p, list(grant_share = 0.3), list())
  expect_true(d$additionality >= 0 && d$additionality <= 1)
  expect_equal(d$grant, 300 * d$p_invest_policy)
})

test_that("infeasible-requirement diagnosis and eligibility reasons are explicit", {
  d <- pm_tiny(list(pm_tiny_iv("A", authority_status = "comprehensive"), pm_tiny_iv("B", action = "discontinue", delivery = "baseline"),
                    pm_tiny_iv("P", delivery = "partner", partner_benefit_pv = 10, partner_fiscal_pv = 0, partner_outside_pv = 50)))
  e <- pm_eligibility(d, pm_sc())
  expect_match(e$reason[e$intervention_id == "A"], "comprehensive")
  expect_match(e$reason[e$intervention_id == "B"], "reallocation")
  expect_match(e$reason[e$intervention_id == "P"], "outside option")
  e2 <- pm_eligibility(d, pm_sc(institutional = list(env = "comprehensive")))
  expect_true(e2$eligible[e2$intervention_id == "A"])
})

# ---- solver tests ----
test_that("hand-calculated knapsack benchmark", {
  skip_if_not(pm_solver_available(), "no MILP solver (highs or Rglpk)")
  d <- pm_tiny(list(pm_tiny_iv("A", grant = 60, econ_benefit_pv = 50), pm_tiny_iv("B", grant = 50, econ_benefit_pv = 45),
                    pm_tiny_iv("C", grant = 40, econ_benefit_pv = 30)))
  r <- pm_run(d, pm_sc(budget = 100))
  expect_equal(r$status, "optimal")
  expect_setequal(r$results$portfolio$intervention_id, c("A", "C"))     # 80 beats B+C (75); A+B costs 110
  expect_equal(r$results$totals$net_value_pv, 80)
  r2 <- pm_run(d, pm_sc(budget = 100, mcpf = 0.2))                         # excess burden 0.2 x cost changes the ranking
  expect_equal(r2$results$totals$net_value_pv, max(50 + 30 - 0.2 * 100, 45 + 30 - 0.2 * 90, 50 - 12, 45 - 10))
})

test_that("MILP matches exhaustive enumeration on a multi-year instance with prerequisites, substitutes and resources", {
  skip_if_not(pm_solver_available(), "no MILP solver (highs or Rglpk)")
  ivs <- list(
    pm_tiny_iv("A", grant = 50, econ_benefit_pv = 70, lead_time_years = 1),
    pm_tiny_iv("B", grant = 40, econ_benefit_pv = 55, project_id = "P1"),
    pm_tiny_iv("B2", grant = 30, econ_benefit_pv = 40, project_id = "P1"),
    pm_tiny_iv("C", grant = 60, econ_benefit_pv = 75, lead_time_years = 2, resource_cost_pv = 5),
    pm_tiny_iv("D", grant = 20, econ_benefit_pv = 30, earliest_start = 2028),
    pm_tiny_iv("E", procurement_incremental_annual = 10, support_years = 3, econ_benefit_pv = 35))
  d <- pm_tiny(ivs, prerequisites = data.frame(intervention_id = "C", requires_any = "A", type = "necessary", note = "", min_lag_years = 1, baseline_satisfied = FALSE),
               resources = data.frame(resource_id = "R", label = "", unit = "", year = 2027, available = 1),
               resource_use = data.frame(intervention_id = c("B", "D"), resource_id = "R", use = 1, supply = 0))
  for (b in c(30, 45, 60, 90)) {
    sc <- pm_sc(budget = b, start = 2027, end = 2029); sc$discount_rate <- 0.05
    m <- pm_build_model(d, sc); s <- pm_solve_model(m); en <- pm_enumerate(m)
    expect_equal(s$status == "optimal", en$feasible)
    if (en$feasible) expect_equal(s$objective, en$objective, tolerance = 1e-6, info = paste("budget", b))
  }
})

test_that("no intervention is selected when nothing adds value or there is no money", {
  skip_if_not(pm_solver_available(), "no MILP solver (highs or Rglpk)")
  d <- pm_tiny(list(pm_tiny_iv("A", grant = 10, econ_benefit_pv = 5, resource_cost_pv = 6), pm_tiny_iv("B", grant = 10, econ_benefit_pv = 0)))
  r <- pm_run(d, pm_sc(budget = 1000)); expect_equal(r$status, "optimal"); expect_equal(nrow(r$results$portfolio), 0)
  d2 <- pm_tiny(list(pm_tiny_iv("A", grant = 10, econ_benefit_pv = 50)))
  r2 <- pm_run(d2, pm_sc(budget = 0)); expect_equal(r2$status, "optimal"); expect_equal(nrow(r2$results$portfolio), 0)
})

test_that("monotonicity: less budget never helps; tighter floors never cost less or expand feasibility", {
  skip_if_not(pm_solver_available(), "no MILP solver (highs or Rglpk)")
  dir <- file.path(pm_root(), "config", "portfolio", "synthetic"); fs <- list.files(dir, "\\.csv$", full.names = TRUE)
  d <- pm_coerce(stats::setNames(lapply(fs, utils::read.csv, colClasses = "character", na.strings = ""), sub("\\.csv$", "", basename(fs))))
  cfg <- yaml::read_yaml(file.path(pm_root(), "config", "portfolio", "scenarios_synthetic.yml"))
  base <- pm_compose_scenario(cfg, "S01_central")
  vals <- sapply(c(300, 200, 100, 0), function(b) { s <- base; s$fiscal$budget <- b; r <- pm_run(d, s, duals = FALSE); if (r$status == "optimal") r$solution$objective else -Inf })
  fin <- is.finite(vals)
  expect_true(all(diff(vals[fin]) <= 1e-6))
  expect_true(all(cummax(!fin) == !fin))                                  # once infeasible, a smaller budget stays infeasible
  caps <- c("SYN_MAG", "SYN_GRA", "SYN_GOES", "SYN_XFMR")
  mf <- pm_compose_scenario(cfg, "S03_min_fiscal_for_floors")
  costs <- sapply(c(0.3, 0.5, 0.7, 0.95), function(f) { r <- pm_run(d, pm_set_floors(mf, caps, f), duals = FALSE); if (r$status == "optimal") r$solution$objective else Inf })
  expect_true(all(diff(costs) >= -1e-6))
  expect_true(is.infinite(costs[4]))                                    # 95% floors are infeasible in the synthetic data
})

test_that("prerequisites, sequencing, gateways, substitutes and project de-duplication hold in solutions", {
  skip_if_not(pm_solver_available(), "no MILP solver (highs or Rglpk)")
  dir <- file.path(pm_root(), "config", "portfolio", "synthetic"); fs <- list.files(dir, "\\.csv$", full.names = TRUE)
  d <- pm_coerce(stats::setNames(lapply(fs, utils::read.csv, colClasses = "character", na.strings = ""), sub("\\.csv$", "", basename(fs))))
  cfg <- yaml::read_yaml(file.path(pm_root(), "config", "portfolio", "scenarios_synthetic.yml"))
  for (s in c("S01_central", "S06_incremental_reform", "S07_comprehensive_reform", "S09_trusted_disruption")) {
    r <- pm_run(d, pm_compose_scenario(cfg, s), duals = FALSE); expect_equal(r$status, "optimal")
    p <- r$results$portfolio; st <- stats::setNames(p$start_year, p$intervention_id)
    for (q in seq_len(nrow(d$prerequisites))) {
      id <- d$prerequisites$intervention_id[q]
      if (id %in% names(st)) {
        req <- pm_split(d$prerequisites$requires_any[q])
        expect_true(any(req %in% names(st)), info = paste(s, id))
        expect_true(min(st[intersect(req, names(st))]) <= st[[id]] - d$prerequisites$min_lag_years[q], info = paste(s, id))
      }
    }
    expect_lte(sum(c("MAG_DOM_PF", "MAG_DOM_GRANT", "MAG_DOM_NIB") %in% names(st)), 1)    # one project, one package
    cap <- r$results$capacity; mag <- cap[cap$capability_id == "SYN_MAG", ]
    expect_lte(max(mag$additional_capacity), 35 * 0.8 + 20 + 45 * 0.9 + 15 * 0.6 + 1e-9)
    # budget reconciliation: by-year cost within budget, and categories add up to the yearly total
    fy <- r$results$fiscal_by_year; expect_true(all(fy$fiscal <= fy$budget + 1e-6))
    fc <- r$results$fiscal_by_category
    if (nrow(fc)) { agg <- tapply(fc$amount, fc$year, sum); expect_equal(as.numeric(agg), fy$fiscal[match(as.numeric(names(agg)), fy$year)] - fy$compact_coordination[match(as.numeric(names(agg)), fy$year)], tolerance = 1e-6) }
  }
})

test_that("gateway: a gated restriction cannot start before trusted capacity reaches its threshold", {
  skip_if_not(pm_solver_available(), "no MILP solver (highs or Rglpk)")
  d <- pm_tiny(list(pm_tiny_iv("BUILD", grant = 10, econ_benefit_pv = 1, gross_capacity = 50, lead_time_years = 2),
                    pm_tiny_iv("TARIFF", econ_benefit_pv = 100)),
               gateways = data.frame(intervention_id = "TARIFF", capability_id = "C1", note = "", min_trusted_share = 0.5))
  r <- pm_run(d, pm_sc(budget = 100, start = 2027, end = 2032))
  st <- stats::setNames(r$results$portfolio$start_year, r$results$portfolio$intervention_id)
  expect_true(all(c("BUILD", "TARIFF") %in% names(st)))
  expect_gte(st[["TARIFF"]], st[["BUILD"]] + 2)           # trusted capacity 10 + 50 >= 50 only once BUILD operates
})

test_that("conflicts are charged whenever both interventions are chosen; complements only when both are", {
  skip_if_not(pm_solver_available(), "no MILP solver (highs or Rglpk)")
  ix <- data.frame(interaction_id = "X", a = "A", b = "B", type = "conflict", capability_id = "C1", evidence_quality = "none",
                   param_status = "synthetic", note = "", d_capacity = 0, d_econ_pv = -25, d_emissions = 0, d_afford_pv = 0)
  d <- pm_tiny(list(pm_tiny_iv("A", grant = 1, econ_benefit_pv = 20), pm_tiny_iv("B", grant = 1, econ_benefit_pv = 20)), interactions = ix)
  r <- pm_run(d, pm_sc(budget = 10)); expect_equal(nrow(r$results$portfolio), 1)        # 20 + 20 - 25 < 20
  ix$d_econ_pv <- 10; ix$type <- "complement"; d$interactions <- pm_coerce(list(interactions = ix))$interactions
  r <- pm_run(d, pm_sc(budget = 10)); expect_equal(r$results$totals$net_value_pv, 50)
})

test_that("infeasible floors are reported with the unmet requirement, never silently relaxed", {
  skip_if_not(pm_solver_available(), "no MILP solver (highs or Rglpk)")
  d <- pm_tiny(list(pm_tiny_iv("A", grant = 50, econ_benefit_pv = 10, gross_capacity = 20)),
               disruptions = data.frame(disruption_id = "CUT", capability_id = "*", source_class = "adversary", note = "", survival = 0))
  sc <- pm_sc(budget = 100, security = list(disruptions = "CUT", resilience_years = 2027, floors = list(default = 0, C1 = 0.6)))
  r <- pm_run(d, sc)
  expect_equal(r$status, "infeasible")
  expect_equal(r$diagnosis$constraint, "resilience[C1,CUT,2027]")
  expect_equal(r$diagnosis$shortfall, 60 - 10 - 20, tolerance = 1e-6)
})

test_that("partner participation: a forced compact the partner would reject is infeasible", {
  skip_if_not(pm_solver_available(), "no MILP solver (highs or Rglpk)")
  d <- pm_tiny(list(pm_tiny_iv("J", delivery = "joint", partner_country = "P", grant = 10, econ_benefit_pv = 30, partner_benefit_pv = 40, partner_fiscal_pv = 0, partner_outside_pv = 0)),
               compacts = data.frame(compact_id = "CP", partner_country = "P", members = "J", note = "", coordination_cost_pv = 0, coordination_fiscal_annual = 0, partner_outside_pv = 100))
  sc <- pm_sc(budget = 100, international = list(compacts = list(CP = "forced")))
  r <- pm_run(d, sc); expect_equal(r$status, "infeasible"); expect_match(r$diagnosis$constraint[1], "participation")
  sc$international$compacts$CP <- "off"; r <- pm_run(d, sc)
  expect_equal(r$status, "optimal"); expect_equal(nrow(r$results$portfolio), 0)        # joint delivery needs an active compact
})

test_that("identical scenarios give identical outputs", {
  skip_if_not(pm_solver_available(), "no MILP solver (highs or Rglpk)")
  dir <- file.path(pm_root(), "config", "portfolio", "synthetic"); fs <- list.files(dir, "\\.csv$", full.names = TRUE)
  d <- pm_coerce(stats::setNames(lapply(fs, utils::read.csv, colClasses = "character", na.strings = ""), sub("\\.csv$", "", basename(fs))))
  cfg <- yaml::read_yaml(file.path(pm_root(), "config", "portfolio", "scenarios_synthetic.yml"))
  a <- pm_run(d, pm_compose_scenario(cfg, "S08_reallocation"), duals = FALSE); b <- pm_run(d, pm_compose_scenario(cfg, "S08_reallocation"), duals = FALSE)
  expect_identical(a$results$portfolio, b$results$portfolio); expect_identical(a$results$fiscal_by_year, b$results$fiscal_by_year)
})

test_that("learning: per-plant cost multipliers apply in order and plants are whole", {
  skip_if_not(pm_solver_available(), "no MILP solver (highs or Rglpk)")
  # 3-plant programme; each plant gives 10 units for a grant of 100, but with learning plants 2 and 3 cost 60 and 40.
  iv <- pm_tiny_iv("P", grant = 100, gross_capacity = 10, n_tranches = 3, tranche_decay = 1, lead_time_years = 0)
  d <- pm_tiny(list(iv), disruptions = data.frame(disruption_id = "CUT", capability_id = "*", source_class = "adversary", note = "", survival = 0))
  d$interventions$tranche_cost_mult <- "1;0.6;0.4"
  sc <- pm_sc(budget = 1000, security = list(disruptions = "CUT", resilience_years = 2027, floors = list(default = 0, C1 = 0.25)),
              objective = list(type = "min_fiscal"))
  r <- pm_run(d, sc, duals = FALSE)                                # need 25 - 10 = 15 units -> 2 whole plants
  expect_equal(r$status, "optimal")
  expect_equal(r$results$totals$fiscal_pv, 100 + 60, tolerance = 1e-6)
  m <- pm_build_model(d, sc)
  zt <- m$Z[m$Z$k > 1, "var"]; expect_true(all(m$var$type[zt] == "I"))
  # without learning the extra plants stay continuous
  d$interventions$tranche_cost_mult <- ""
  m2 <- pm_build_model(d, sc); expect_true(all(m2$var$type[m2$Z$var[m2$Z$k > 1]] == "C"))
  expect_equal(pm_run(d, sc, duals = FALSE)$results$totals$fiscal_pv, 150, tolerance = 1e-6)   # 1.5 plants x 100
})

test_that("share-based baselines scale with demand; absolute ones do not", {
  skip_if_not(pm_solver_available(), "no MILP solver (highs or Rglpk)")
  d <- pm_tiny(list(pm_tiny_iv("A", grant = 10, gross_capacity = 100, econ_benefit_pv = 0)),
               disruptions = data.frame(disruption_id = "CUT", capability_id = "*", source_class = "adversary", note = "", survival = 0))
  d$capabilities$demand_sensitive <- TRUE
  sc <- pm_sc(budget = 1000, economic = list(demand_mult = 2), security = list(disruptions = "CUT", resilience_years = 2027, floors = list(default = 0, C1 = 0.1)),
              objective = list(type = "min_fiscal"))
  # demand 100 x 2 = 200, floor 20; domestic baseline 10 -> needs A when fixed, not when it scales to 20
  expect_equal(nrow(pm_run(d, sc, duals = FALSE)$results$portfolio), 1)
  d$capabilities$baseline_scales_with_demand <- TRUE
  expect_equal(nrow(pm_run(d, sc, duals = FALSE)$results$portfolio), 0)
})

test_that("chain links: domestic output is limited by trusted inputs; partner output loses its China-sourced inputs unless backfilled", {
  skip_if_not(pm_solver_available(), "no MILP solver (highs or Rglpk)")
  cap <- function(id, dom, par, adv) data.frame(capability_id = id, label = id, family = "f", tech_id = "", stage_id = "", aib_posture = "", strategic_choice = "",
                                                 unit = "u", evidence_quality = "none", param_status = "synthetic", source_ids = "", demand_target = 100,
                                                 baseline_domestic = dom, baseline_partner = par, baseline_adversary = adv, demand_sensitive = FALSE)
  caps <- rbind(cap("CELL", 80, 20, 0), cap("CAM", 0, 50, 50))
  cut <- data.frame(disruption_id = "CUT", capability_id = "*", source_class = "adversary", note = "", survival = 0)
  iv <- pm_tiny_iv("CAMPLANT", cap = "CAM", grant = 10, gross_capacity = 40)
  sc <- pm_sc(budget = 0, security = list(disruptions = "CUT", resilience_years = 2027, floors = list(default = 0)),
              objective = list(type = "max_resilience", capabilities = c("CELL")))
  # without links every surviving cell counts: 80 + 20 = 100%
  d0 <- pm_tiny(list(iv), caps = caps, disruptions = cut)
  r0 <- pm_run(d0, sc, duals = FALSE)
  expect_equal(r0$results$totals$coverage_min, 1, tolerance = 1e-6)
  # with links (1 CAM per cell; partners take half their CAM from China): domestic cells need trusted CAM (50 in total),
  # partner cells keep 10 of 20 unless the US ships them CAM. Best: 60 either way (e + y <= 50 + 10).
  ln <- data.frame(link_id = "L1", downstream = "CELL", input = "CAM", note = "", intensity = 1, partner_china_share = 0.5)
  d1 <- pm_tiny(list(iv), caps = caps, disruptions = cut, chain_links = ln)
  expect_equal(nrow(pm_validate(d1)), 0)
  r1 <- pm_run(d1, sc, duals = FALSE)
  expect_equal(r1$results$totals$coverage_min, 0.6, tolerance = 1e-6)
  cv <- r1$results$coverage
  expect_equal(cv$coverage[cv$capability_id == "CELL"], 0.6, tolerance = 1e-6)
  # a 40-unit CAM plant lifts cells to 100 (domestic 80 needs 80 CAM: 50 + 40 = 90 >= 80; partner backfill 10)
  sc$fiscal$budget <- 100
  r2 <- pm_run(d1, sc, duals = FALSE)
  expect_equal(r2$results$totals$coverage_min, 1, tolerance = 1e-6)
  expect_equal(r2$results$portfolio$intervention_id, "CAMPLANT")
  # a floor on cells alone now requires the input
  sc3 <- pm_sc(budget = 100, security = list(disruptions = "CUT", resilience_years = 2027, floors = list(default = 0, CELL = 0.9)), objective = list(type = "min_fiscal"))
  expect_equal(pm_run(d1, sc3, duals = FALSE)$results$portfolio$intervention_id, "CAMPLANT")
  expect_equal(nrow(pm_run(d0, sc3, duals = FALSE)$results$portfolio), 0)
  # validation: cycles and bad shares are caught
  bad <- rbind(ln, data.frame(link_id = "L2", downstream = "CAM", input = "CELL", note = "", intensity = 1, partner_china_share = 1.5))
  pr <- pm_validate(pm_tiny(list(iv), caps = caps, disruptions = cut, chain_links = bad))
  expect_true(any(grepl("cycle", pr$problem))); expect_true(any(grepl("partner_china_share", pr$problem)))
})

test_that("chain links: an 'embedded' disruption row lets partners keep their adversary-sourced inputs", {
  skip_if_not(pm_solver_available(), "no MILP solver (highs or Rglpk)")
  cap <- function(id, dom, par, adv) data.frame(capability_id = id, label = id, family = "f", tech_id = "", stage_id = "", aib_posture = "", strategic_choice = "",
                                                 unit = "u", evidence_quality = "none", param_status = "synthetic", source_ids = "", demand_target = 100,
                                                 baseline_domestic = dom, baseline_partner = par, baseline_adversary = adv, demand_sensitive = FALSE)
  cut <- data.frame(disruption_id = "USONLY", capability_id = "*", source_class = c("adversary", "embedded"), note = "", survival = c(0, 1))
  ln <- data.frame(link_id = "L1", downstream = "CELL", input = "CAM", note = "", intensity = 1, partner_china_share = 0.5)
  d <- pm_tiny(list(pm_tiny_iv("X", cap = "CAM")), caps = rbind(cap("CELL", 0, 100, 0), cap("CAM", 0, 0, 100)), disruptions = cut, chain_links = ln)
  sc <- pm_sc(budget = 0, security = list(disruptions = "USONLY", resilience_years = 2027, floors = list(default = 0)),
              objective = list(type = "max_resilience", capabilities = "CELL"))
  expect_equal(pm_run(d, sc, duals = FALSE)$results$totals$coverage_min, 1, tolerance = 1e-6)    # partner cells unaffected
  d$disruptions$survival[2] <- 0
  expect_equal(pm_run(d, sc, duals = FALSE)$results$totals$coverage_min, 0.5, tolerance = 1e-6)  # partners lose their China half
})

test_that("outcomes: investment, baseline supply and transition potential against the no-new-policy baseline", {
  skip_if_not(pm_solver_available(), "no MILP solver (highs or Rglpk)")
  cap <- function(id, dom, par, adv) data.frame(capability_id = id, label = id, family = "f", tech_id = "", stage_id = "", aib_posture = "", strategic_choice = "",
                                                 unit = "u", evidence_quality = "none", param_status = "synthetic", source_ids = "", demand_target = 100,
                                                 baseline_domestic = dom, baseline_partner = par, baseline_adversary = adv, demand_sensitive = FALSE)
  iv <- pm_tiny_iv("CAMPLANT", cap = "CAM", grant = 10, gross_capacity = 40, jobs = 120, emissions_mt = 0.3)
  iv$investment <- 200; iv$investment_private <- 50
  op <- data.frame(key = c("deploy_avoided_mt_per_unit", "forgone_share", "disruption_years", "construction_job_years_per_usd_m"),
                   capability_id = c("CELL", "*", "*", "*"), value = c(0.01, 0.5, 2, 3), note = "")
  d <- pm_tiny(list(iv), caps = rbind(cap("CELL", 80, 20, 0), cap("CAM", 0, 50, 50)),
               disruptions = data.frame(disruption_id = "CUT", capability_id = "*", source_class = "adversary", note = "", survival = 0),
               chain_links = data.frame(link_id = "L1", downstream = "CELL", input = "CAM", note = "", intensity = 1, partner_china_share = 0.5),
               outcome_params = op)
  sc <- pm_sc(budget = 100, security = list(disruptions = "CUT", resilience_years = 2027, floors = list(default = 0, CELL = 0.9)), objective = list(type = "min_fiscal"))
  r <- pm_run(d, sc, duals = FALSE)
  o <- r$results$outcomes
  expect_equal(o$investment_usd_m, 200); expect_equal(o$investment_private_usd_m, 50); expect_equal(o$investment_public_finance_usd_m, 150)
  expect_equal(o$jobs_operating, 120); expect_equal(o$construction_job_years, 600); expect_equal(o$production_emissions_avoided_mt, 0.3)
  cv <- r$results$coverage; cl <- cv[cv$capability_id == "CELL", ]
  expect_equal(cl$baseline_supply, 60, tolerance = 1e-6)      # no new policy: 60 (see the chain-links test)
  expect_equal(cl$trusted_supply, 100, tolerance = 1e-6)
  expect_equal(o$transition_potential_mt, 40 * 2 * 0.5 * 0.01, tolerance = 1e-9)
  expect_equal(o$transition_efficiency_mt_per_bn_investment, 0.4 / 0.2, tolerance = 1e-9)

  # climate term: a net transition-potential floor buys the plant without any security floor; above what the plant can
  # deliver it is infeasible; a weighted objective buys it only when the climate weight outweighs the fiscal cost
  sc0 <- pm_sc(budget = 100, security = list(disruptions = "CUT", resilience_years = 2027, floors = list(default = 0)), objective = list(type = "min_fiscal"))
  r0 <- pm_run(d, sc0, duals = FALSE)
  expect_equal(nrow(r0$results$portfolio), 0)
  sce <- sc0; sce$objective$epsilon <- list(transition_min = 0.4)
  re <- pm_run(d, sce, duals = FALSE)
  expect_equal(re$status, "optimal")
  expect_true("CAMPLANT" %in% re$results$portfolio$intervention_id)
  expect_equal(re$results$outcomes$transition_potential_mt, 0.4, tolerance = 1e-6)
  sce$objective$epsilon$transition_min <- 0.5
  expect_equal(pm_run(d, sce, duals = FALSE)$status, "infeasible")
  scw <- sc0; scw$objective <- list(type = "weighted", weights = list(fiscal = 1, transition = 1000))
  expect_true("CAMPLANT" %in% pm_run(d, scw, duals = FALSE)$results$portfolio$intervention_id)
  scw$objective$weights$transition <- 1
  expect_equal(nrow(pm_run(d, scw, duals = FALSE)$results$portfolio), 0)
})

test_that("deployment emissions per unit: a year-specific value takes precedence", {
  d <- list(outcome_params = data.frame(key = c("deploy_avoided_mt_per_unit", "deploy_avoided_mt_per_unit_2030", "forgone_share", "disruption_years"),
                                        capability_id = c("CELL", "CELL", "*", "*"), value = c(0.3, 0.2, 0.5, 2), note = ""))
  expect_equal(pm_deploy_avoided(d, "CELL", 2030), 0.2); expect_equal(pm_deploy_avoided(d, "CELL", 2035), 0.3)
  expect_equal(pm_deploy_avoided(d, "CELL"), 0.3); expect_equal(pm_tp_coef(d, "CELL", 2030), 2 * 0.5 * 0.2)
  expect_true(is.na(pm_tp_coef(d, "CAM", 2030)))
})

test_that("EV assembly value term: reporting, epsilon caps and weighted objective", {
  skip_if_not(pm_solver_available(), "no MILP solver (highs or Rglpk)")
  cap <- function(id, dom, par, adv) data.frame(capability_id = id, label = id, family = "f", tech_id = "", stage_id = "", aib_posture = "", strategic_choice = "",
                                                 unit = "u", evidence_quality = "none", param_status = "synthetic", source_ids = "", demand_target = 100,
                                                 baseline_domestic = dom, baseline_partner = par, baseline_adversary = adv, demand_sensitive = FALSE)
  iv <- pm_tiny_iv("CAMPLANT", cap = "CAM", grant = 10, gross_capacity = 40)
  # per unit of CELL shortfall: vehicles = 2 yrs x 0.5 lost x 10 k/unit = 10 k; value = 10 x $2m x 0.5 social = $10m
  op <- data.frame(key = c("vehicles_k_per_unit_2030", "vehicle_value_usd_m_per_k", "vehicle_lost_share", "vehicle_social_share", "disruption_years"),
                   capability_id = c("CELL", "*", "*", "*", "*"), value = c(10, 2, 0.5, 0.5, 2), note = "")
  d <- pm_tiny(list(iv), caps = rbind(cap("CELL", 80, 20, 0), cap("CAM", 0, 50, 50)),
               disruptions = data.frame(disruption_id = "CUT", capability_id = "*", source_class = "adversary", note = "", survival = 0),
               chain_links = data.frame(link_id = "L1", downstream = "CELL", input = "CAM", note = "", intensity = 1, partner_china_share = 0.5),
               outcome_params = op)
  k <- pm_vehicle_coef(d, "CELL", 2027)      # nearest configured year
  expect_equal(unname(k), c(10, 10))
  expect_true(all(is.na(pm_vehicle_coef(d, "CAM", 2027))))
  # with a 90% cell floor the plant is bought: no shortfall; with no new policy the shortfall is 40 (supply 60)
  sc <- pm_sc(budget = 100, security = list(disruptions = "CUT", resilience_years = 2027, floors = list(default = 0, CELL = 0.9)), objective = list(type = "min_fiscal"))
  o <- pm_run(d, sc, duals = FALSE)$results$outcomes
  expect_equal(o$ev_value_lost_usd_m, 0, tolerance = 1e-6); expect_equal(o$ev_vehicles_lost_baseline_k, 400, tolerance = 1e-6)
  expect_equal(o$ev_value_lost_baseline_usd_m, 400, tolerance = 1e-6); expect_equal(o$ev_value_protected_usd_m, 400, tolerance = 1e-6)
  # no floor and no value term in the objective: kept variables exist (for reporting) but cost nothing, so nothing is bought
  sc0 <- pm_sc(budget = 100, security = list(disruptions = "CUT", resilience_years = 2027, floors = list(default = 0)), objective = list(type = "min_fiscal"))
  expect_length(pm_build_model(d, sc0)$expr$vehicle_value$vars, 1)
  r0 <- pm_run(d, sc0, duals = FALSE)
  expect_equal(nrow(r0$results$portfolio), 0); expect_equal(r0$results$outcomes$ev_value_lost_usd_m, 400, tolerance = 1e-6)
  expect_equal(r0$results$outcomes$ev_value_at_risk_usd_m, 1000)
  # epsilon: at risk = $10m x 100 = $1,000m; a 30% cap needs supply >= 70 (buys the plant); a 50% cap is met by the baseline (60)
  s3 <- sc0; s3$objective$epsilon <- list(vehicle_loss_max_share = 0.3)
  r3 <- pm_run(d, s3, duals = FALSE)
  expect_equal(r3$status, "optimal"); expect_true("CAMPLANT" %in% r3$results$portfolio$intervention_id)
  expect_lte(r3$results$outcomes$ev_value_lost_usd_m, 300 + 1e-6)
  s5 <- sc0; s5$objective$epsilon <- list(vehicle_loss_max_share = 0.5)
  expect_equal(nrow(pm_run(d, s5, duals = FALSE)$results$portfolio), 0)
  sa <- sc0; sa$objective$epsilon <- list(vehicle_loss_max = 0)
  expect_true("CAMPLANT" %in% pm_run(d, sa, duals = FALSE)$results$portfolio$intervention_id)
  # supply above demand adds no value: kept value is capped at demand
  m <- pm_build_model(d, sa); expect_equal(m$expr$vehicle_value$at_risk, 1000)
  expect_equal(m$var$ub[m$expr$vehicle_value$vars], 100)
  # weighted: $400m kept outweighs the grant at weight 1, not at 1e-4
  sw <- sc0; sw$objective <- list(type = "weighted", weights = list(fiscal = 1, vehicle_value = 1))
  expect_true("CAMPLANT" %in% pm_run(d, sw, duals = FALSE)$results$portfolio$intervention_id)
  sw$objective$weights$vehicle_value <- 1e-4
  expect_equal(nrow(pm_run(d, sw, duals = FALSE)$results$portfolio), 0)
})

test_that("climate term: reported transition potential meets the net floor (signed weights, shared inputs)", {
  skip_if_not(pm_solver_available(), "no MILP solver (highs or Rglpk)")
  cap <- function(id, dom, par, adv) data.frame(capability_id = id, label = id, family = "f", tech_id = "", stage_id = "", aib_posture = "", strategic_choice = "",
    unit = "u", evidence_quality = "none", param_status = "synthetic", source_ids = "", demand_target = 100,
    baseline_domestic = dom, baseline_partner = par, baseline_adversary = adv, demand_sensitive = FALSE)
  iv <- pm_tiny_iv("CAMPLANT", cap = "CAM", grant = 10, gross_capacity = 40)
  dis <- data.frame(disruption_id = "CUT", capability_id = "*", source_class = "adversary", note = "", survival = 0)
  sc <- pm_sc(budget = 100, security = list(disruptions = "CUT", resilience_years = 2027, floors = list(default = 0)), objective = list(type = "min_fiscal"))
  # A: a second stage with a negative avoided value shares the input
  opA <- data.frame(key = c("deploy_avoided_mt_per_unit", "deploy_avoided_mt_per_unit", "forgone_share", "disruption_years"),
                    capability_id = c("CELL", "CELL2", "*", "*"), value = c(0.01, -0.01, 0.5, 2), note = "")
  dA <- pm_tiny(list(iv), caps = rbind(cap("CELL", 60, 0, 40), cap("CELL2", 100, 0, 0), cap("CAM", 0, 50, 50)), disruptions = dis,
    chain_links = data.frame(link_id = c("L1", "L2"), downstream = c("CELL", "CELL2"), input = "CAM", note = "", intensity = 1, partner_china_share = 0),
    outcome_params = opA)
  s1 <- sc; s1$objective$epsilon <- list(transition_min = 0.1)
  rA <- pm_run(dA, s1, duals = FALSE)
  expect_equal(rA$status, "optimal"); expect_gte(rA$results$outcomes$transition_potential_mt, 0.1 - 1e-6)
  # B: two positive stages with different input intensities; the report must not move input to the lower-potential stage
  opB <- data.frame(key = c("deploy_avoided_mt_per_unit", "deploy_avoided_mt_per_unit"), capability_id = c("CELL", "CELL2"), value = c(0.01, 0.0048), note = "")
  dB <- pm_tiny(list(iv), caps = rbind(cap("CELL", 200, 0, 0), cap("CELL2", 400, 0, 0), cap("CAM", 0, 50, 50)), disruptions = dis,
    chain_links = data.frame(link_id = c("L1", "L2"), downstream = c("CELL", "CELL2"), input = "CAM", note = "", intensity = c(1, 0.5), partner_china_share = 0),
    outcome_params = opB)
  s2 <- sc; s2$objective$epsilon <- list(transition_min = 0.39)
  rB <- pm_run(dB, s2, duals = FALSE)
  expect_equal(rB$status, "optimal"); expect_gte(rB$results$outcomes$transition_potential_mt, 0.39 - 1e-6)
})

test_that("solver backends: LP duals and statuses agree on a hand-made LP", {
  mk <- function(maxi) list(var = data.frame(name = c("x", "y"), type = "C", lb = 0, ub = Inf),
    row = data.frame(name = c("r1", "r2", "r3"), group = "g", dir = c("<=", "<=", ">="), rhs = c(4, 6, 1), requirement = FALSE, scale = 1),
    A = list(i = c(1, 1, 2, 2, 3), j = c(1, 2, 1, 2, 2), v = c(1, 1, 1, 3, 1), nrow = 3, ncol = 2), obj = if (maxi) c(3, 2) else c(1, 2), maximize = maxi)
  for (b in c("glpk", "highs")) {
    skip_if_not_installed(if (b == "highs") "highs" else "Rglpk")
    old <- options(pm.solver = b); on.exit(options(old), add = TRUE)
    s <- pm_solve_model(mk(TRUE))
    expect_equal(s$status, "optimal"); expect_equal(s$objective, 11); expect_equal(s$duals, c(0, 3, -7))
    expect_equal(pm_solve_model(mk(FALSE))$duals, c(0, 0, 2))
    inf <- mk(TRUE); inf$row$rhs[3] <- 10                      # y >= 10 but x + 3y <= 6
    expect_equal(as.character(pm_solve_model(inf)$status), "infeasible")
  }
})

test_that("second wave starts only after the first wave's plants are finished, within the shared plant limit", {
  skip_if_not(pm_solver_available(), "no MILP solver (highs or Rglpk)")
  # first plants cost 100 each and take 2 years; after 2 are finished, further plants cost 10. Limit 4 plants, 10 units each.
  a <- pm_tiny_iv("P", grant = 100, gross_capacity = 10, n_tranches = 4, tranche_decay = 1, lead_time_years = 2)
  b <- pm_tiny_iv("P_F2", grant = 10, gross_capacity = 10, n_tranches = 2, tranche_decay = 1, lead_time_years = 2)
  d <- pm_tiny(list(a, b), disruptions = data.frame(disruption_id = "CUT", capability_id = "*", source_class = "adversary", note = "", survival = 0))
  d$interventions$tranche_cost_mult <- "1"; d$interventions$follows <- c("", "P"); d$interventions$follows_min_plants <- c(NA, 2); d$interventions$follows_max_total <- c(NA, 4)
  expect_equal(nrow(pm_validate(d)), 0)
  sc <- function(floor, yr, end = 2033) pm_sc(budget = 1e4, end = end, security = list(disruptions = "CUT", resilience_years = yr, floors = list(default = 0, C1 = floor)), objective = list(type = "min_fiscal"))
  r <- pm_run(d, sc(0.5, 2031), duals = FALSE)                     # 40 more units by 2031: 2 first plants (2027-29), 2 learned (2029-31)
  expect_equal(r$status, "optimal"); expect_equal(r$results$totals$fiscal_pv, 220, tolerance = 1e-6)
  s <- r$results$portfolio; expect_gte(s$start_year[s$intervention_id == "P_F2"] - s$start_year[s$intervention_id == "P"], 2)
  expect_equal(pm_run(d, sc(0.5, 2030), duals = FALSE)$results$totals$fiscal_pv, 400, tolerance = 1e-6)   # too early to learn
  expect_equal(pm_run(d, sc(0.6, 2031), duals = FALSE)$status, "infeasible")                              # five plants: over the limit
  bad <- d; bad$interventions$follows[2] <- "NOPE"; expect_true(any(grepl("follows needs", pm_validate(bad)$problem)))
  only <- d; only$interventions <- only$interventions[2, ]                                                # first wave removed: no second wave
  expect_equal(pm_run(only, sc(0.2, 2031), duals = FALSE)$status, "infeasible")
})

test_that("vehicle_periods: a source that lapses earns nothing in later periods", {
  skip_if_not(pm_solver_available(), "no MILP solver (highs or Rglpk)")
  cap <- data.frame(capability_id = "CELL", label = "", family = "f", tech_id = "", stage_id = "", aib_posture = "", strategic_choice = "", unit = "u", evidence_quality = "none",
                    param_status = "synthetic", source_ids = "", demand_target = 100, baseline_domestic = 50, baseline_partner = 0, baseline_adversary = 50, demand_sensitive = FALSE)
  op <- data.frame(key = c("vehicles_k_per_unit_2030", "vehicle_value_usd_m_per_k", "vehicle_lost_share", "vehicle_social_share", "disruption_years"),
                   capability_id = c("CELL", "*", "*", "*", "*"), value = c(1, 1, 1, 1, 1), note = "")   # $1m per unit kept
  mk <- function(life) pm_tiny(list(pm_tiny_iv("BUY", cap = "CELL", grant = 30, gross_capacity = 50, life_years = life)), caps = cap, outcome_params = op,
                               disruptions = data.frame(disruption_id = "CUT", capability_id = "*", source_class = "adversary", note = "", survival = 0))
  sc <- pm_sc(budget = 100, end = 2036, security = list(disruptions = "CUT", resilience_years = 2027, floors = list(default = 0)),
              objective = list(type = "weighted", weights = list(fiscal = 1, vehicle_value = 1), vehicle_periods = list(list(year = 2027, share = 0.5), list(year = 2035, share = 0.5))))
  sc$horizon$last_start <- 2027
  long <- pm_run(mk(20), sc, duals = FALSE); short <- pm_run(mk(5), sc, duals = FALSE)
  expect_equal(long$results$portfolio$intervention_id, "BUY")      # keeps $50m in both periods > $30m
  expect_equal(nrow(short$results$portfolio), 0)                   # keeps it in one: $25m < $30m
  expect_equal(unique(long$results$coverage$year), 2027)           # the later test year is not reported as coverage
  sc$objective$vehicle_periods <- NULL
  expect_equal(pm_run(mk(5), sc, duals = FALSE)$results$portfolio$intervention_id, "BUY")   # whole weight on one year, as before
})
