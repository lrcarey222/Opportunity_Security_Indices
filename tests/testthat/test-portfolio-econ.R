# Project economics for policy packages (R/portfolio/pm_econ.R). Pure; no solver needed.

pme_root <- function() normalizePath(test_path("..", ".."), winslash = "/", mustWork = TRUE)
for (f in c("pm_scenario.R", "pm_econ.R")) source(file.path(pme_root(), "R", "portfolio", f), local = FALSE)

pme_plant <- function(...) utils::modifyList(list(capex = 900e6, build_years = 3, life = 20, capacity = 30000, utilization = 0.8, var_cost = 4000,
                                                   fixed_opex = 20e6, price = 6000, price_cv = 0.3, tax_rate = 0.25, dep_years = 10, debt_share = 0.5,
                                                   cost_of_debt = 0.08, cost_of_equity = 0.13, loan_tenor = 15, external_benefit_per_unit = 0, label = "test"), list(...))

test_that("break-even price sets project NPV to zero and falls with a grant", {
  p <- pme_plant()
  be <- pm_breakeven_price(p)
  expect_equal(pm_project_cashflows(utils::modifyList(p, list(price = be)))$npv_project, 0, tolerance = 1e-2)
  expect_lt(pm_breakeven_price(p, list(grant_share = 0.3)), be)
})

test_that("a public loan raises the probability of investment through equity returns", {
  p <- pme_plant(price = 9000)
  d0 <- pm_derive_intervention(p, list())
  d1 <- pm_derive_intervention(p, list(public_loan_rate = 0.045, debt_share = 0.73), credit = list(observed_rate = 0.078))
  expect_gt(d1$p_invest_policy, d0$p_invest_policy)
  expect_equal(d1$credit_subsidy_rate, 0.078)
  expect_true(d1$additionality > 0 && d1$additionality <= 1)
})

test_that("national value uses the social (import-parity) price, not a protected market price", {
  p <- pme_plant(price = 8000)
  hi <- pm_derive_intervention(p, list(grant_share = 0.3))
  lo <- pm_derive_intervention(p, list(grant_share = 0.3), social_price = 4000)
  expect_lt(lo$social_npv_per_plant, hi$social_npv_per_plant)
  expect_equal(lo$p_invest_policy, hi$p_invest_policy)            # private decision still sees the market price
})

test_that("package translation and deterrence flag", {
  pk <- list(counterfactual = list(label = "cf", production_incentive_share_of_var_cost = 0.1, incentive_years = 6),
             OFF = list(label = "offtake below market", production_incentive_share_of_var_cost = 0.1, incentive_years = 6,
                        offtake_share = 0.5, offtake_price = 5000, floor_years = 10))
  pol <- pm_package_policy(pk$OFF, pme_plant())
  expect_equal(pol$production_incentive, 400); expect_null(pol$label)
  e <- pm_package_economics(pme_plant(), pk, list(high = 8000), social_price = 4000)
  expect_true(e$deters_investment[e$package == "OFF"])
  expect_false(e$deters_investment[e$package == "counterfactual"])
  expect_gt(e$security_value_needed_per_t[1], 0)
})

test_that("within-plant opex learning lowers the break-even price", {
  p <- pme_plant()
  expect_lt(pm_breakeven_price(utils::modifyList(p, list(opex_learning_annual = 0.03, opex_learning_years = 5))), pm_breakeven_price(p))
})

test_that("shared build helpers: strike, plant numbers and learning multipliers", {
  source(file.path(pme_root(), "R", "portfolio", "pm_build.R"), local = FALSE)
  pl <- pme_plant(price = 6000)
  ctx <- list(market = 6000, social = 6000, resp = list(), learning = list(b = -0.113, opex_learning_annual = 0, opex_learning_years = 0),
              credit_rate = 0.078, capability_id = "C1", unit_div = 1000, scale = 1e6)
  lpo <- function(p) list(public_loan_rate = 0.045, debt_share = 0.7, production_incentive = 0.1 * p$var_cost, incentive_years = 6)
  cfp <- function(p) list(production_incentive = 0.1 * p$var_cost, incentive_years = 6)
  p <- pm_ctx_learning(pl, ctx); s <- pm_cfd_strike(p, lpo(p), cfp(p), ctx)
  expect_gt(s, 6000)
  d <- pm_derive_intervention(p, utils::modifyList(lpo(p), list(offtake_share = 1, offtake_price = s, floor_years = 15)), cfp(p), resp = list(),
                              credit = list(observed_rate = 0.078), social_price = 6000)
  expect_equal(d$p_invest_policy, 0.9, tolerance = 1e-3)
  cheap <- utils::modifyList(pl, list(var_cost = 1000, capex = 1e8))                       # viable at market: strike = market
  expect_equal(pm_cfd_strike(pm_ctx_learning(cheap, ctx), lpo(cheap), cfp(cheap), ctx), 6000)
  r <- pm_cfd_programme("X", "x %s", pl, 3, lpo, cfp, ctx)
  expect_equal(r$tranche_cost_mult, "1")                                                    # started together: same cost, whole plants
  expect_equal(r$authority_status, "incremental")
  f <- pm_fixed_numbers(5, annual = 2); expect_equal(f$cap, 5); expect_equal(f$cfd, 2)
})

test_that("contract price is paid only for the contract term; merchant price and price risk return afterwards", {
  p <- pme_plant(); q <- p$capacity * p$utilization
  w <- function(yrs) pm_project_cashflows(utils::modifyList(p, list(tax_rate = 0)), list(offtake_share = 1, offtake_price = 9000, floor_years = yrs))
  a <- w(15); b <- w(20)
  d <- b$fcf - a$fcf                                                                        # index 1 = decision year, 3 build years, then operation
  expect_equal(which(abs(d) > 1e-6), 1 + 3 + 16:20)
  expect_equal(unique(round(d[1 + 3 + 16:20], 4)), q * 3000)
  expect_equal(b$revenue_cv, 0); expect_gt(a$revenue_cv, 0); expect_lt(a$revenue_cv, 0.1 * p$price_cv)
  expect_equal(pm_project_cashflows(p, list(offtake_share = 1, offtake_price = 9000))$revenue_cv, 0)   # no term given: whole life
})

test_that("second wave: learned costs, plant limit, and the market alternative measured against no programme", {
  source(file.path(pme_root(), "R", "portfolio", "pm_build.R"), local = FALSE)
  pl <- pme_plant(price = 8000)
  ctx <- list(market = 8000, social = 8000, resp = list(), learning = list(b = -0.2, opex_learning_annual = 0, opex_learning_years = 0, follow_on_sizes = c(1, 2, 4, 8)),
              credit_rate = 0.078, capability_id = "C1", unit_div = 1000, scale = 1e6)
  lpo <- function(p) list(public_loan_rate = 0.045, debt_share = 0.7, production_incentive = 0.1 * p$var_cost, incentive_years = 6)
  cfp <- function(p) list(production_incentive = 0.1 * p$var_cost, incentive_years = 6)
  b <- pm_cfd_programme("X", "x %s", pl, 5, lpo, cfp, ctx)
  r <- pm_follow_on_rows(b, pl, 5, lpo, cfp, ctx); id <- vapply(r, `[[`, "", "intervention_id")
  expect_true(all(c("X_F1", "X_F2", "X_F4") %in% id)); expect_false("X_F8" %in% id)         # sizes below the plant limit only
  f2 <- r[[which(id == "X_F2")]]; f4 <- r[[which(id == "X_F4")]]
  expect_lt(f4$strike_usd_t, f2$strike_usd_t); expect_lt(f2$strike_usd_t, b$strike_usd_t)
  expect_equal(c(f2$follows, f2$follows_min_plants, f2$n_tranches, f2$earliest_start), c("X", 2, 3, b$earliest_start + pl$build_years))
  # additional capacity is measured against no programme: supported P1 - P0(first plant); unsupported P0(learned) - P0(first plant)
  prob <- function(k) { p <- pm_ctx_learning(pl, ctx, k); pm_derive_intervention(p, cfp(p), list())$p_invest_policy }
  cap <- pl$capacity * pl$utilization / 1000
  expect_equal(f4$gross_capacity * f4$additionality, cap * (f4$p_invest - prob(1)), tolerance = 1e-6)
  u4 <- r[[which(id == "X_U4")]]
  expect_equal(u4$gross_capacity * u4$additionality, cap * (prob(5) - prob(1)), tolerance = 1e-6)
  expect_equal(u4$procurement_incremental_annual, 0); expect_equal(u4$loan_face, 0); expect_gt(u4$tax_expenditure_annual, 0)
  expect_length(pm_follow_on_rows(b, pl, 5, lpo, cfp, utils::modifyList(ctx, list(learning = list(b = 0)))), 0)
})

test_that("45X follows the calendar phase-down from the year a plant first produces", {
  pk <- list(production_incentive = 35, credit_phase = list("2030" = 0.75, "2031" = 0.5, "2032" = 0.25, "2033" = 0)); p <- pme_plant()
  tot <- function(y) { x <- pm_package_policy(pk, p, y); x$production_incentive * x$incentive_years }
  expect_equal(tot(2029), 35 * 2.5); expect_equal(tot(2030), 35 * 1.5); expect_equal(tot(2031), 35 * 0.75)
  expect_equal(tot(2033), 0); expect_equal(pm_package_policy(pk, p, 2033)$incentive_years, 0)
  # an explicit term still caps it, and a schedule that never falls pays in full
  expect_equal(pm_package_policy(list(production_incentive = 35, incentive_years = 10, credit_phase = list("2030" = 1)), p, 2034)[c("production_incentive", "incentive_years")],
               list(production_incentive = 35, incentive_years = 10))
})

test_that("a programme's numbers change with the start year, and a lower P0 is not credited to support", {
  p <- pme_plant(); ph <- list("2030" = 0.75, "2031" = 0.5, "2032" = 0.25, "2033" = 0)
  pol <- function(q, y) pm_package_policy(list(production_incentive_share_of_var_cost = 0.3, credit_phase = ph, public_loan_rate = 0.045, debt_share = 0.7), q, y)
  cf <- function(q, y) pm_package_policy(list(production_incentive_share_of_var_cost = 0.3, credit_phase = ph), q, y)
  ctx <- list(market = p$price, social = p$price, capability_id = "X", unit_div = 1000, scale = 1e6, learning = list(b = -0.1, opex_learning_annual = 0, opex_learning_years = 0))
  r <- as.data.frame(pm_cfd_programme("A", "%s", p, 4, pol, cf, ctx)); r$jobs <- 100
  expect_true(nzchar(r$by_start)); expect_identical(pm_row_at(r, 2027), r)
  late <- pm_row_at(r, 2033)
  expect_equal(late$tax_expenditure_annual, 0); expect_equal(late$tax_years, 0)
  expect_gt(late$procurement_incremental_annual, r$procurement_incremental_annual)   # the contract makes up for the lost credit
  expect_equal(late$jobs, 100 * late$gross_capacity * late$additionality / (r$gross_capacity * r$additionality))
  # the late row equals a programme priced for that year directly
  d <- pm_cfd_programme("A", "%s", p, 4, pol, cf, ctx, extra = list(earliest_start = 2033))
  expect_equal(late$procurement_incremental_annual, d$procurement_incremental_annual, tolerance = 1e-4)
  # additionality keeps the first year's baseline: waiting for the credit to lapse earns nothing
  expect_equal(late$gross_capacity * late$additionality, r$gross_capacity * r$additionality, tolerance = 1e-3)
  # ramped output earns less of a credit that is falling: (1/3 x 1 + 2/3 x 0.75 + 0.5 + 0.25) over the ramped average rate
  x <- pm_package_policy(list(production_incentive = 1, credit_phase = ph), p, 2029)
  expect_equal(x$production_incentive * pm_ramped_credit(x) * 3, 1/3 + 2/3 * 0.75 + 0.5 + 0.25)
  # a case that lowers the unsupported probability below the configured world's keeps the configured one as the baseline
  c2 <- ctx; c2$p0_ref <- 0.6
  expect_equal(pm_cfd_programme("A", "%s", p, 4, pol, cf, c2)$additionality, (0.9 - 0.6) / 0.9, tolerance = 1e-2)
})
