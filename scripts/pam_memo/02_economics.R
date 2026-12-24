# PAM battery memo, step 2: first-plant economics of the model's representative plants, one policy layer at a time.
# Uses the model's own functions and config (pm_econ.R, pm_build.R, pm_trade.R; battery_chain.yml, graphite_plants.yml);
# nothing is re-estimated. Two price bases: "untariffed" (the main runs) and "duties" (trade regime `current`, Dec 2026).
# Writes docs/portfolio/pam_battery_memo/data/: economics_layers.csv, economics_minimum_support.csv, response_check.csv.
repo_root <- local({ fa <- grep("^--file=", commandArgs(FALSE), value = TRUE); starts <- c(if (length(fa)) dirname(sub("^--file=", "", fa[1])), getwd())
  for (s in starts) { d <- normalizePath(s, winslash = "/", mustWork = FALSE); repeat { if (dir.exists(file.path(d, "R", "portfolio"))) return(d); if (dirname(d) == d) break; d <- dirname(d) } }; stop("no repo root") })
for (f in sort(list.files(file.path(repo_root, "R", "portfolio"), "\\.R$", full.names = TRUE))) source(f)
cfg <- file.path(repo_root, "config", "portfolio", "pilot_us"); out <- file.path(repo_root, "docs", "portfolio", "pam_battery_memo", "data")
bc <- yaml::read_yaml(file.path(cfg, "battery_chain.yml")); gp <- yaml::read_yaml(file.path(cfg, "graphite_plants.yml"))
dp <- pm_trade_prices(bc$trade, "current", bc$intensity); up <- attr(dp, "upstream")
loan_g <- gp$packages$US_GRA_LPO; cf_g <- gp$packages$counterfactual
A <- list(
  list(id = "Lithium chemicals", p = bc$plants$lithium_us, cf = bc$packages$counterfactual_li, loan = bc$packages$loan_li, st = "lithium", unit = "$/t", u = 1),
  list(id = "Anode graphite, natural", p = gp$plants$natural_us, cf = cf_g, loan = loan_g, st = "aam", unit = "$/t", u = 1),
  list(id = "Anode graphite, synthetic", p = gp$plants$synthetic_us, cf = cf_g, loan = loan_g, st = "aam", unit = "$/t", u = 1),
  list(id = "NMC precursor (pCAM)", p = bc$plants$pcam_us, cf = bc$packages$counterfactual_eam, loan = bc$packages$loan_eam, st = "pcam", unit = "$/t", u = 1),
  list(id = "NMC cathode", p = bc$plants$cathode_us, cf = bc$packages$counterfactual_eam, loan = bc$packages$loan_eam, st = "cam_nmc", unit = "$/t", u = 1),
  list(id = "LFP cathode", p = bc$plants$cathode_lfp_us, cf = bc$packages$counterfactual_eam, loan = bc$packages$loan_eam, st = "cam_lfp", unit = "$/t", u = 1),
  list(id = "NMC cells", p = bc$plants$cells_nmc_us, cf = bc$packages$counterfactual_cells, loan = bc$packages$loan_cells, st = "cells_nmc", unit = "$/kWh", u = 1e6),
  list(id = "LFP cells", p = bc$plants$cells_lfp_us, cf = bc$packages$counterfactual_cells, loan = bc$packages$loan_cells, st = "cells_lfp", unit = "$/kWh", u = 1e6))
R <- bc$response; cr <- bc$credit_rate
der <- function(p, pol, cf, resp = R) pm_derive_intervention(p, pol, cf, resp = resp, credit = list(observed_rate = cr))
# expected federal PV (3%) of one plant decision: grant, credit subsidy, production credit, CfD top-up over the market price.
# "New" federal cost = that total less what 45X as enacted would pay the same plant at the same chance of being built.
fed_pv <- function(p, pol, d) { q <- p$capacity * p$utilization; P <- d$p_invest_policy; B <- p$build_years; df <- function(y) 1.03^-(B + seq_len(y))
  cfd <- if (!is.null(pol$offtake_share)) max(0, pol$offtake_price - p$price) * q * pol$offtake_share * sum(df(15)) else 0
  x <- (if (is.null(pol$production_incentive)) 0 else pol$production_incentive) * q * sum(df(pol$incentive_years %||% 0))
  (P * (cfd + x) + d$grant + d$loan_face * d$credit_subsidy_rate) / 1e6 }
layers <- list(); minsup <- list(); chk <- list()
for (a in A) for (basis in c("untariffed", "duties")) {
  p <- a$p; if (basis == "duties") { p$price <- p$price + dp[[a$st]] * a$u; p$var_cost <- p$var_cost + up[[a$st]] * a$u }
  p <- pm_ctx_learning(p, list(learning = bc$learning, market = p$price), 1)
  cf <- pm_package_policy(a$cf, p); ln <- pm_package_policy(a$loan, p)
  ctx <- list(market = p$price, social = a$p$price, resp = R, learning = bc$learning, credit_rate = cr)
  pols <- list("No federal support" = list(), "45X" = cf, "45X + federal loan" = ln)
  for (n in names(pols)) { d <- der(p, pols[[n]], if (n == "No federal support") list() else cf); w <- pm_project_cashflows(p, pols[[n]])
    layers[[length(layers) + 1]] <- data.frame(plant = a$id, basis = basis, layer = n, unit = a$unit, market_price = p$price / a$u, breakeven = pm_breakeven_price(p, pols[[n]]) / a$u,
      p_invest = d$p_invest_policy, irr_equity = d$irr_equity_policy, npv_equity_m = d$npv_equity_policy / 1e6, capex_m = p$capex / 1e6, capacity = p$capacity, utilization = p$utilization,
      unit_cost = (p$var_cost + p$fixed_opex / (p$capacity * p$utilization)) / a$u, wacc = w$wacc, cost_of_equity = p$cost_of_equity, fed_pv_m = fed_pv(p, pols[[n]], d), min_dscr = d$min_dscr) }
  P0 <- der(p, cf, list())$p_invest_policy
  add <- function(tool, pol, target, setting, ok) { d <- if (ok) der(p, pol, cf) else NULL; f <- if (ok) fed_pv(p, pol, d) else NA
    law <- if (ok) { q <- p$capacity * p$utilization; d$p_invest_policy * cf$production_incentive * q * sum(1.03^-(p$build_years + seq_len(cf$incentive_years))) / 1e6 } else NA   # 45X already in law
    minsup[[length(minsup) + 1]] <<- data.frame(plant = a$id, basis = basis, tool = tool, target_p = target, setting = setting, unit = a$unit, achieved_p = if (ok) d$p_invest_policy else NA,
      p_baseline = P0, fed_pv_m = f, fed_45x_law_m = law, fed_pv_new_m = if (ok) f - law else NA, additional_units = if (ok) p$capacity * p$utilization * (d$p_invest_policy - P0) else NA,
      market_price = p$price / a$u, resource_cost_m = if (ok) max(0, -d$net_national_value_pv) / 1e6 else NA) }
  for (t in c(0.5, 0.9)) {
    # contract for difference on the whole output for 15 years, with and without the federal loan (loan case = the model's own instrument)
    for (wl in c(TRUE, FALSE)) { b <- if (wl) ln else cf; s <- pm_cfd_strike(p, b, cf, ctx, p_target = t); add(if (wl) "Loan + price contract" else "Price contract only", utils::modifyList(b, list(offtake_share = 1, offtake_price = s, floor_years = 15)), t, s / a$u, TRUE) }
    # capital grant with the loan: smallest share of capex that reaches the target (none if even 100% does not)
    g <- function(x) der(p, utils::modifyList(cf, list(grant_share = x)), cf)$p_invest_policy - t
    if (g(0) >= 0) add("Capital grant only", cf, t, 0, TRUE) else if (g(0.99) < 0) add("Capital grant only", NULL, t, NA, FALSE) else { x <- stats::uniroot(g, c(0, 0.99), tol = 1e-5)$root; add("Capital grant only", utils::modifyList(cf, list(grant_share = x)), t, x, TRUE) }
    # production credit held flat for 10 years: smallest rate that reaches the target
    h <- function(x) der(p, list(production_incentive = x, incentive_years = 10), cf)$p_invest_policy - t
    x <- if (h(0) >= 0) 0 else stats::uniroot(h, c(0, 20 * p$price), tol = 1e-6 * p$price)$root; add("Ten-year production credit", list(production_incentive = x, incentive_years = 10), t, x / a$u, TRUE)
    # the same two tools paired with the federal loan, so that every tool is compared on equal terms
    lo <- ln[c("public_loan_rate", "debt_share", "loan_tenor")]
    h2 <- function(x) der(p, c(list(production_incentive = x, incentive_years = 10), lo), cf)$p_invest_policy - t
    x <- if (h2(0) >= 0) 0 else stats::uniroot(h2, c(0, 20 * p$price), tol = 1e-6 * p$price)$root; add("Loan + ten-year production credit", c(list(production_incentive = x, incentive_years = 10), lo), t, x / a$u, TRUE)
    g2 <- function(x) der(p, utils::modifyList(ln, list(grant_share = x)), cf)$p_invest_policy - t
    if (g2(0) >= 0) add("Loan + capital grant", ln, t, 0, TRUE) else if (g2(0.99) < 0) add("Loan + capital grant", NULL, t, NA, FALSE) else { x <- stats::uniroot(g2, c(0, 0.99), tol = 1e-5)$root; add("Loan + capital grant", utils::modifyList(ln, list(grant_share = x)), t, x, TRUE) }
  }
  # how much the strike depends on the uncalibrated response parameters
  for (rs in list(c("central", 0.05, 0.1, 0.5), c("steep response", 0.05, 0.05, 0.5), c("flat response", 0.05, 0.2, 0.5), c("low risk premium", 0.05, 0.1, 0.25), c("high risk premium", 0.05, 0.1, 0.75))) {
    r <- list(theta = as.numeric(rs[2]), sigma = as.numeric(rs[3]), risk_premium = as.numeric(rs[4])); c2 <- ctx; c2$resp <- r
    chk[[length(chk) + 1]] <- data.frame(plant = a$id, basis = basis, response = rs[1], p_45x = der(p, cf, list(), r)$p_invest_policy, p_45x_loan = der(p, ln, cf, r)$p_invest_policy, strike90 = pm_cfd_strike(p, ln, cf, c2) / a$u, market_price = p$price / a$u) }
}
b <- function(x) do.call(rbind, x)
# the grant ICL lost: 40% of plant cost, with 45X
icl <- lapply(c("untariffed", "duties"), function(ba) { p <- bc$plants$cathode_lfp_us; if (ba == "duties") { p$price <- p$price + dp[["cam_lfp"]]; p$var_cost <- p$var_cost + up[["cam_lfp"]] }
  p <- pm_ctx_learning(p, list(learning = bc$learning, market = p$price), 1); cf <- pm_package_policy(bc$packages$counterfactual_eam, p)
  data.frame(plant = "LFP cathode", basis = ba, grant_share = 0.4, p_invest = der(p, utils::modifyList(cf, list(grant_share = 0.4)), cf)$p_invest_policy) })
utils::write.csv(b(icl), file.path(out, "icl_check.csv"), row.names = FALSE)
utils::write.csv(b(layers), file.path(out, "economics_layers.csv"), row.names = FALSE); utils::write.csv(b(minsup), file.path(out, "economics_minimum_support.csv"), row.names = FALSE); utils::write.csv(b(chk), file.path(out, "response_check.csv"), row.names = FALSE)
options(width = 200); M <- b(minsup); M <- M[M$target_p == 0.9, ]
print(stats::xtabs(round(fed_pv_new_m) ~ plant + tool, M[M$basis == "untariffed", ])); print(stats::xtabs(round(fed_45x_law_m) ~ plant + basis, M[M$tool == "Loan + price contract", ])); print(stats::xtabs(round(fed_pv_new_m) ~ plant + basis, M[M$tool == "Loan + price contract", ]))
