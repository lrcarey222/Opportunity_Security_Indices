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
