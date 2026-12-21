# Portfolio allocation model: generic dataset-building helpers shared by capability pilots (pure; no IO).
# A "context" list carries what the helpers need:
#   ctx$market         market price for the plant's product (plant price units)
#   ctx$social         import-parity price used for national value
#   ctx$resp           investment-response parameters (theta, sigma, risk_premium)
#   ctx$learning       list(b, opex_learning_annual, opex_learning_years)
#   ctx$credit_rate    observed credit subsidy rate applied to public loans
#   ctx$capability_id  model capability
#   ctx$unit_div       plant output units per model capacity unit (e.g. 1000 t per kt; 1 for GWh)
#   ctx$scale          plant money units per model money unit (1e6 for US$ -> US$m)
# Rows are plain lists in the interventions schema plus a few report-only fields (p_invest, strike_usd_t) that callers drop.

pm_ctx_learning <- function(plant, ctx, k = 1, cross = TRUE) {
  lc <- ctx$learning %||% list(b = 0, opex_learning_annual = 0, opex_learning_years = 0)
  m <- if (cross) k^lc$b else 1
  utils::modifyList(plant, list(capex = plant$capex * m, var_cost = plant$var_cost * m, var_cost_social = if (!is.null(plant$var_cost_social)) plant$var_cost_social * m,
                                opex_learning_annual = lc$opex_learning_annual, opex_learning_years = lc$opex_learning_years, price = ctx$market))
}

# CfD strike (on the whole output, 15 years) at which the sponsor invests with probability p_target.
pm_cfd_strike <- function(p, lpo, cfp, ctx, p_target = 0.9, years = 15) {
  f <- function(s) pm_derive_intervention(p, utils::modifyList(lpo, list(offtake_share = 1, offtake_price = s, floor_years = years)), cfp,
                                          resp = ctx$resp, credit = list(observed_rate = ctx$credit_rate), social_price = ctx$social)$p_invest_policy - p_target
  hi <- max(10 * p$var_cost, 20 * ctx$market) + 1e6
  if (f(ctx$market) >= 0) return(ctx$market)
  stats::uniroot(f, c(ctx$market, hi), tol = 1e-3 * ctx$market)$root
}

# Expected numbers for one plant under a policy, in model units.
pm_plant_numbers <- function(p, pol, cfp, ctx, us_share = 1, offtake_share = 1, us_45x = TRUE, x45_share = 0.10) {
  d <- pm_derive_intervention(p, pol, cfp, social_rate = 0.03, resp = ctx$resp, credit = list(observed_rate = ctx$credit_rate), social_price = ctx$social)
  out <- pm_project_cashflows(p, pol)$output
  off <- pol$offtake_share %||% 0; s <- pol$offtake_price %||% 0
  sc <- ctx$scale %||% 1e6
  cfd <- if (off > 0) max(0, s - ctx$market) * out * off * d$p_invest_policy / sc else 0
  tax <- if (us_45x) (pol$production_incentive %||% (x45_share * p$var_cost)) * out * d$p_invest_policy / sc else 0
  ty <- if (us_45x) (pol$incentive_years %||% 6) else 0
  # expected plant investment (US$m): only plants in the US (us_45x) count as US investment; private = net of public loan and grant
  pinv <- d$p_invest_policy
  inv <- if (us_45x) pinv * p$capex / sc else 0
  invp <- if (us_45x) max(0, pinv * p$capex - d$loan_face - d$grant) / sc else 0   # loan_face and grant are already x p_invest
  list(d = d, cap = out * d$p_invest_policy * offtake_share / (ctx$unit_div %||% 1), cfd = us_share * cfd, tax = us_share * tax, tax_years = ty, inv = inv, inv_private = invp,
       loan = us_share * d$loan_face / sc, grant = us_share * d$grant / sc, res = us_share * max(0, -d$net_national_value_pv) / sc,
       strike = if (off > 0) s else NA,
       pv = us_share * (d$grant / sc + d$loan_face / sc * d$credit_subsidy_rate + cfd * sum(1.03^-(1:15)) + tax * sum(1.03^-seq_len(ty))))
}

pm_row <- function(id, label, n, ctx, extra = list()) utils::modifyList(list(
  intervention_id = id, label = label, capability_id = ctx$capability_id, project_id = "", action = "add", instruments = "", delivery = "domestic",
  partner_country = "", strategic_objective = "resilience", market_failure = "security externality; learning", barrier = "unit-cost gap vs China",
  geography = "US", institution = "DOE_LPO", authority = "Title 17 / ATVM loan (verify)", authority_status = "existing", exclusive_group = "",
  evidence_quality = "low", param_status = "estimated", source_ids = "", review_exit = "exit when unsupported cost reaches import parity",
  earliest_start = 2027, lead_time_years = 3, ramp_years = 3, life_years = 20, support_years = 15,
  gross_capacity = n$cap, additionality = n$d$additionality, additionality_low = NA, additionality_high = NA, grant = n$grant, equity_gross = 0,
  equity_recovery_rate = 0, loan_face = n$loan, credit_subsidy_rate = n$d$credit_subsidy_rate, guarantee_exposure = 0, expected_loss_rate = 0,
  production_incentive_annual = 0, price_floor_expected_annual = 0, price_floor_tail_annual = 0, tax_expenditure_annual = n$tax,
  procurement_incremental_annual = n$cfd, admin_annual = 1, tariff_revenue_annual = 0, econ_benefit_pv = 0, resource_cost_pv = n$res, emissions_mt = 0,
  jobs = 0, afford_pv = 0, competitive_share = 0, competitive_by_tranche = "", breakeven_price = "", partner_benefit_pv = NA, partner_fiscal_pv = NA, partner_outside_pv = NA, partner_credibility = NA,
  n_tranches = 1, tranche_decay = 1, institution_load = 1, learning = TRUE, tranche_cost_mult = "", tax_years = n$tax_years %||% NA,
  investment = n$inv %||% 0, investment_private = n$inv_private %||% 0, investment_mult = "",
  p_invest = n$d$p_invest_policy, strike_usd_t = n$strike), extra)

# Fixed-number row (committed pipelines, offtake reservations, stockpiles): n built from plain values.
pm_fixed_numbers <- function(cap, annual = 0, res = 0, loan = 0, grant = 0, tax = 0) list(d = list(additionality = 1, credit_subsidy_rate = 0, p_invest_policy = 1),
  cap = cap, cfd = annual, tax = tax, tax_years = NA, inv = 0, inv_private = 0, loan = loan, grant = grant, res = res, strike = NA)

# CfD programme of up to n_max plants: strike and support recomputed per plant with cross-plant learning (when cross = TRUE).
# lpo_fun/cfp_fun(p) return the policy lists for the plant; us_45x = FALSE for plants abroad.
pm_cfd_programme <- function(id, label_fmt, plant0, n_max, lpo_fun, cfp_fun, ctx, us_share = 1, offtake_share = 1, us_45x = TRUE, cross = TRUE, extra = list()) {
  ns <- lapply(seq_len(n_max), function(k) {
    p <- pm_ctx_learning(plant0, ctx, k, cross)
    l <- lpo_fun(p); cfp <- cfp_fun(p)
    if (!us_45x) { l$production_incentive <- 0; cfp <- list(production_incentive = 0) }
    s <- pm_cfd_strike(p, l, cfp, ctx)
    n <- pm_plant_numbers(p, utils::modifyList(l, list(offtake_share = 1, offtake_price = s, floor_years = 15)), cfp, ctx, us_share, offtake_share, us_45x)
    # competitiveness (US plants only): can this (learned) plant stand alone -- no CfD, loan or 45X -- at the market price it faces, within a margin?
    # break-even price = merchant price at which project NPV (WACC) is zero; competitive if <= (1 + margin) x market [ctx$competitive_margin]
    n$breakeven <- if (!is.null(ctx$competitive_margin)) pm_breakeven_price(utils::modifyList(p, list(price = ctx$market)), list()) else NA_real_
    n$competitive <- if (is.null(ctx$competitive_margin) || !us_45x) 0 else as.numeric(is.finite(n$breakeven) && n$breakeven <= (1 + ctx$competitive_margin) * ctx$market)
    n
  })
  mult <- vapply(ns, function(x) if (ns[[1]]$pv > 0) x$pv / ns[[1]]$pv else 1, numeric(1))
  imult <- vapply(ns, function(x) if (ns[[1]]$inv > 0) x$inv / ns[[1]]$inv else 1, numeric(1))
  lc <- ctx$learning %||% list(b = 0)
  pm_row(id, sprintf(label_fmt, format(signif(ns[[1]]$strike, 4), big.mark = ",")), ns[[1]], ctx, utils::modifyList(list(
    instruments = "loan;contract_for_difference;production_incentive", authority_status = "incremental", lead_time_years = plant0$build_years,
    n_tranches = n_max, tranche_cost_mult = if (lc$b != 0 && cross && n_max > 1) paste(sprintf("%.4f", mult), collapse = ";") else "",
    investment_mult = if (n_max > 1 && any(abs(imult - 1) > 1e-9)) paste(sprintf("%.4f", imult), collapse = ";") else "",
    competitive_share = ns[[1]]$competitive,
    competitive_by_tranche = if (n_max > 1) paste(vapply(ns, function(x) sprintf("%g", x$competitive), character(1)), collapse = ";") else "",
    breakeven_price = paste(vapply(ns, function(x) sprintf("%.6g", x$breakeven), character(1)), collapse = ";")), extra))
}

pm_rows_to_df <- function(rows) {
  iv <- do.call(rbind, lapply(rows, function(r) as.data.frame(r, stringsAsFactors = FALSE)))
  list(interventions = iv[, setdiff(names(iv), c("p_invest", "strike_usd_t", "breakeven_price"))],
       detail = iv[, intersect(c("intervention_id", "capability_id", "label", "p_invest", "strike_usd_t", "gross_capacity", "loan_face", "procurement_incremental_annual",
                                 "tax_expenditure_annual", "equity_gross", "resource_cost_pv", "n_tranches", "investment", "investment_private", "jobs", "emissions_mt",
                                 "breakeven_price", "competitive_share", "competitive_by_tranche"), names(iv))])
}
