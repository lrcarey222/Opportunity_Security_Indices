# Portfolio allocation model: project economics, federal credit cost, price floors and investment response (pure; no IO).
#
# Conventions (docs/portfolio/PORTFOLIO_MODEL_SPEC.md s6):
# * Project-level (unlevered, after-tax) free cash flows are discounted at the project WACC; financing flows never
#   enter them. Equity cash flows (after debt service) are discounted at the cost of equity. The two are reported
#   side by side and never combined, so financing costs are not counted twice.
# * Private NPV with support is NOT a social benefit. Net national value counts only the ADDITIONAL project's
#   unsubsidised economics at the social discount rate plus external benefits; subsidies are transfers.
# * Price uncertainty uses a fixed lognormal quantile grid (no random numbers), so results are reproducible.

pm_irr <- function(cf) {
  f <- function(r) sum(cf / (1 + r)^(seq_along(cf) - 1))
  if (f(-0.99) * f(10) > 0) return(NA_real_)
  stats::uniroot(f, c(-0.99, 10), tol = 1e-10)$root
}
pm_npv <- function(cf, r) sum(cf / (1 + r)^(seq_along(cf) - 1))

# Deterministic price grid: n quantiles of a lognormal with the given mean and coefficient of variation.
pm_price_grid <- function(mean, cv, n = 199) {
  if (cv <= 0) return(rep(mean, 1))
  s <- sqrt(log(1 + cv^2)); mu <- log(mean) - s^2 / 2
  stats::qlnorm((seq_len(n) - 0.5) / n, mu, s)
}

# Expected and tail (p95) annual price-floor payment per unit of output.
pm_price_floor <- function(floor, mean_price, cv, tail_q = 0.95) {
  g <- pm_price_grid(mean_price, cv)
  pay <- pmax(floor - g, 0)
  list(expected = mean(pay), tail = as.numeric(stats::quantile(pay, tail_q, type = 1)), prob_pay = mean(pay > 0))
}

# Federal credit subsidy cost rate (FCRA logic): 1 - PV of expected repayments / face, at the Treasury rate.
# Level-payment loan; constant annual default probability; loss given default on outstanding balance; fees upfront.
pm_credit_subsidy_rate <- function(rate, tenor, pd, lgd, treasury_rate, fee = 0) {
  pmt <- rate / (1 - (1 + rate)^-tenor)
  bal <- 1; surv <- 1; pv <- fee
  for (y in seq_len(tenor)) {
    interest <- bal * rate; princ <- pmt - interest
    defaulted <- surv * pd
    recover <- defaulted * bal * (1 - lgd)
    surv <- surv * (1 - pd)
    pv <- pv + (surv * pmt + recover) / (1 + treasury_rate)^y
    bal <- bal - princ
  }
  1 - pv
}

# Cash flows for one representative facility under a policy package.
# p: list(capex, build_years, life, capacity, utilization, price, price_cv, var_cost, fixed_opex, tax_rate,
#         dep_years, debt_share, cost_of_debt, cost_of_equity, loan_tenor, external_benefit_per_unit)
# pol: list(grant_share, production_incentive, incentive_years, public_loan_rate, guarantee_rate, price_floor,
#           floor_years, offtake_share, offtake_price, offtake_cv, tariff_price_uplift, input_cost_change,
#           opex_reduction, equity_share_public)
pm_project_cashflows <- function(p, pol = list()) {
  g <- function(x, d = 0) if (is.null(x) || is.na(x)) d else x
  B <- max(1, p$build_years); n <- B + p$life
  capex <- p$capex; grant <- capex * g(pol$grant_share)
  q <- p$capacity * p$utilization
  # revenue: merchant share at uncertain price, offtake share at contract price; price floor tops up merchant output
  off <- g(pol$offtake_share); price <- p$price * (1 + g(pol$tariff_price_uplift))
  cv <- p$price_cv
  floor_pay <- if (g(pol$price_floor) > 0) pm_price_floor(pol$price_floor, price, cv) else list(expected = 0, tail = 0, prob_pay = 0)
  merchant_rev <- q * (1 - off) * price
  off_rev <- q * off * g(pol$offtake_price, price)
  rev_cv <- if (q > 0) cv * (1 - off) * (if (g(pol$price_floor) > 0) 0.5 else 1) else 0   # floor truncates the downside
  opex <- q * p$var_cost * (1 + g(pol$input_cost_change)) + p$fixed_opex * (1 - g(pol$opex_reduction))
  yrs <- seq_len(n); op <- yrs > B
  inc_yrs <- op & (yrs - B) <= g(pol$incentive_years, p$life)
  floor_yrs <- op & (yrs - B) <= g(pol$floor_years, 0)
  rev <- ifelse(op, merchant_rev + off_rev, 0) + ifelse(floor_yrs, q * (1 - off) * floor_pay$expected, 0)
  incentive <- ifelse(inc_yrs, q * g(pol$production_incentive), 0)
  dep <- ifelse(op & (yrs - B) <= p$dep_years, (capex - grant) / p$dep_years, 0)
  ebitda <- rev - ifelse(op, opex, 0)
  tax <- pmax(ebitda - dep, 0) * p$tax_rate
  capex_flow <- ifelse(yrs <= B, -(capex - grant) / B, 0)
  fcf <- c(0, capex_flow + ebitda - tax + incentive)              # year 0 = decision year
  # financing: debt sized on net capex; public loan or guarantee lowers the debt rate
  rd <- if (!is.na(g(pol$public_loan_rate, NA))) pol$public_loan_rate else if (!is.na(g(pol$guarantee_rate, NA))) pol$guarantee_rate else p$cost_of_debt
  D <- (capex - grant) * p$debt_share
  pmt <- if (D > 0) D * rd / (1 - (1 + rd)^-p$loan_tenor) else 0
  debt_in <- c(0, ifelse(yrs <= B, D / B, 0))
  debt_service <- c(0, ifelse(op & (yrs - B) <= p$loan_tenor, pmt, 0))
  fcfe <- fcf + debt_in - debt_service
  wacc <- p$debt_share * rd * (1 - p$tax_rate) + (1 - p$debt_share) * p$cost_of_equity
  cfads <- c(0, ifelse(op, ebitda - tax + incentive, 0))
  dscr <- ifelse(debt_service > 0, cfads / debt_service, NA)
  list(
    years = c(0, yrs), fcf = fcf, fcfe = fcfe, wacc = wacc,
    npv_project = pm_npv(fcf, wacc), irr_project = pm_irr(fcf),
    npv_equity = pm_npv(fcfe, p$cost_of_equity), irr_equity = pm_irr(fcfe),
    min_dscr = if (any(!is.na(dscr))) min(dscr, na.rm = TRUE) else NA,
    revenue_cv = rev_cv, output = q,
    fiscal = list(grant = grant, incentive_annual = q * g(pol$production_incentive), incentive_years = sum(inc_yrs),
                  floor_expected_annual = q * (1 - off) * floor_pay$expected, floor_tail_annual = q * (1 - off) * floor_pay$tail,
                  floor_years = sum(floor_yrs), floor_prob_pay = floor_pay$prob_pay, debt = D, debt_rate = rd)
  )
}

# Investment response: probability a private sponsor commits, as a logistic function of the risk-adjusted
# profitability index (NPV / capex minus a hurdle that rises with revenue uncertainty). theta, sigma and
# risk_premium are behavioural parameters to be estimated (evidence register EV-RESP-*); defaults are illustrative.
pm_invest_prob <- function(npv, capex, revenue_cv, theta = 0.05, sigma = 0.1, risk_premium = 0.5) {
  stats::plogis((npv / capex - theta - risk_premium * revenue_cv) / sigma)
}

# Translate a representative facility + policy package (against a counterfactual package, normally existing policy)
# into the intervention fields the optimiser uses. Expected values: fiscal cost is paid whenever the supported
# project proceeds (P_policy), capacity is additional only for (P_policy - P_counterfactual).
pm_derive_intervention <- function(p, pol, cf_pol = list(), social_rate = 0.03, resp = list(), credit = list()) {
  w <- pm_project_cashflows(p, pol); c0 <- pm_project_cashflows(p, cf_pol)
  rp <- function(x) pm_invest_prob(x$npv_project, p$capex, x$revenue_cv, resp$theta %||% 0.05, resp$sigma %||% 0.1, resp$risk_premium %||% 0.5)
  P1 <- rp(w); P0 <- rp(c0)
  addl <- if (P1 > 0) max(0, (P1 - P0) / P1) else 0
  # social value of the additional plant: unsubsidised, untaxed (taxes are transfers) resource flows at the social rate
  base <- pm_project_cashflows(utils::modifyList(p, list(tax_rate = 0)), list())
  ext <- c(0, ifelse(seq_len(p$build_years + p$life) > p$build_years, base$output * (p$external_benefit_per_unit %||% 0), 0))
  social_npv <- pm_npv(base$fcf + ext, social_rate)
  loan_rate <- pol$public_loan_rate %||% NA
  sub <- if (!is.na(loan_rate)) pm_credit_subsidy_rate(loan_rate, p$loan_tenor, credit$pd %||% 0.03, credit$lgd %||% 0.5, credit$treasury %||% 0.04) else 0
  list(
    p_invest_policy = P1, p_invest_counterfactual = P0, additionality = addl,
    gross_capacity = p$capacity * P1, additional_capacity = p$capacity * (P1 - P0),
    npv_project_policy = w$npv_project, npv_project_cf = c0$npv_project, irr_project_policy = w$irr_project,
    npv_equity_policy = w$npv_equity, irr_equity_policy = w$irr_equity, min_dscr = w$min_dscr,
    grant = w$fiscal$grant * P1,
    production_incentive_annual = w$fiscal$incentive_annual * P1, support_years = max(w$fiscal$incentive_years, w$fiscal$floor_years),
    price_floor_expected_annual = w$fiscal$floor_expected_annual * P1, price_floor_tail_annual = w$fiscal$floor_tail_annual,
    loan_face = if (!is.na(loan_rate)) w$fiscal$debt * P1 else 0, credit_subsidy_rate = sub,
    net_national_value_pv = (P1 - P0) * social_npv,
    social_npv_per_plant = social_npv
  )
}
