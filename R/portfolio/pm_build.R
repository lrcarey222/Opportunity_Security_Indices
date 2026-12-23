# Portfolio allocation model: generic dataset-building helpers shared by capability pilots (pure; no IO).
# A "context" list carries what the helpers need:
#   ctx$market         market price for the plant's product (plant price units)
#   ctx$social         import-parity price used for national value
#   ctx$resp           investment-response parameters (theta, sigma, risk_premium)
#   ctx$learning       list(b, opex_learning_annual, opex_learning_years, follow_on_sizes)
#   ctx$credit_rate    observed credit subsidy rate applied to public loans
#   ctx$capability_id  model capability
#   ctx$unit_div       plant output units per model capacity unit (e.g. 1000 t per kt; 1 for GWh)
#   ctx$p0_ref         optional: first plant's unsupported probability in the configured world, already in the baseline supply;
#                      a case that lowers it must not let support claim those plants
#   ctx$scale          plant money units per model money unit (1e6 for US$ -> US$m)
#   ctx$contract_years optional: length of the price contract (default 15). Existing US purchase powers stop at 10 years
# Rows are plain lists in the interventions schema plus a few report-only fields (p_invest, strike_usd_t) that callers drop.

# Learning parameters for one capability: the shared values, overlaid with learning$by_capability$<id> when a case sets it. The only
# battery estimate is for cells (Evidence Base P-learning_rate), so a case can switch learning off where no evidence exists.
pm_learning_for <- function(lc, capability_id) {
  s <- lc$by_capability[[capability_id]]; lc$by_capability <- NULL
  if (is.null(s)) lc else utils::modifyList(lc, s)
}
pm_ctx_learning <- function(plant, ctx, k = 1, cross = TRUE) {
  lc <- ctx$learning %||% list(b = 0, opex_learning_annual = 0, opex_learning_years = 0)
  m <- if (cross) k^lc$b else 1
  utils::modifyList(plant, list(capex = plant$capex * m, var_cost = plant$var_cost * m, var_cost_social = if (!is.null(plant$var_cost_social)) plant$var_cost_social * m,
                                opex_learning_annual = lc$opex_learning_annual, opex_learning_years = lc$opex_learning_years, price = ctx$market))
}

# CfD strike (on the whole output, ctx$contract_years) at which the sponsor invests with probability p_target.
pm_contract_years <- function(ctx) as.numeric(ctx$contract_years %||% 15)
pm_cfd_strike <- function(p, lpo, cfp, ctx, p_target = 0.9, years = pm_contract_years(ctx)) {
  f <- function(s) pm_derive_intervention(p, utils::modifyList(lpo, list(offtake_share = 1, offtake_price = s, floor_years = years)), cfp,
                                          resp = ctx$resp, credit = list(observed_rate = ctx$credit_rate), social_price = ctx$social)$p_invest_policy - p_target
  hi <- max(10 * p$var_cost, 20 * ctx$market) + 1e6
  if (f(ctx$market) >= 0) return(ctx$market)
  stats::uniroot(f, c(ctx$market, hi), tol = 1e-3 * ctx$market)$root
}

# Expected numbers for one plant under a policy, in model units. p0 (optional): the unsupported probability to measure
# additionality against, when it is not this plant's own. The production credit is scored as the increase over what plants the
# market builds anyway would claim; the price contract, loan and grant are paid to every supported plant.
pm_plant_numbers <- function(p, pol, cfp, ctx, us_share = 1, offtake_share = 1, us_45x = TRUE, x45_share = 0.10, p0 = NULL) {
  d <- pm_derive_intervention(p, pol, cfp, social_rate = 0.03, resp = ctx$resp, credit = list(observed_rate = ctx$credit_rate), social_price = ctx$social)
  if (!is.null(p0)) {
    d$p_invest_counterfactual <- p0; d$additionality <- if (d$p_invest_policy > 0) max(0, (d$p_invest_policy - p0) / d$p_invest_policy) else 0
    d$additional_capacity <- p$capacity * (d$p_invest_policy - p0); d$net_national_value_pv <- (d$p_invest_policy - p0) * d$social_npv_per_plant
  }
  out <- pm_project_cashflows(p, pol)$output
  off <- pol$offtake_share %||% 0; s <- pol$offtake_price %||% 0
  sc <- ctx$scale %||% 1e6
  cfd <- if (off > 0) max(0, s - ctx$market) * out * off * d$p_invest_policy / sc else 0
  rate <- function(x) x$production_incentive %||% (x45_share * p$var_cost)
  tax <- if (us_45x) max(0, rate(pol) * d$p_invest_policy - rate(cfp) * min(d$p_invest_counterfactual, d$p_invest_policy)) * out / sc * pm_ramped_credit(pol) else 0
  ty <- if (us_45x) (pol$incentive_years %||% 6) else 0
  # expected plant investment (US$m): only plants in the US (us_45x) count as US investment; private = net of public loan and grant
  pinv <- d$p_invest_policy
  inv <- if (us_45x) pinv * p$capex / sc else 0
  invp <- if (us_45x) max(0, pinv * p$capex - d$loan_face - d$grant) / sc else 0   # loan_face and grant are already x p_invest
  list(d = d, cap = out * d$p_invest_policy * offtake_share / (ctx$unit_div %||% 1), cfd = us_share * cfd, tax = us_share * tax, tax_years = ty, inv = inv, inv_private = invp,
       loan = us_share * d$loan_face / sc, grant = us_share * d$grant / sc, res = us_share * max(0, -d$net_national_value_pv) / sc,
       strike = if (off > 0) s else NA,
       pv = us_share * (d$grant / sc + d$loan_face / sc * d$credit_subsidy_rate + cfd * sum(1.03^-seq_len(pm_contract_years(ctx))) + tax * sum(1.03^-seq_len(ty))))
}

pm_row <- function(id, label, n, ctx, extra = list()) utils::modifyList(list(
  intervention_id = id, label = label, capability_id = ctx$capability_id, project_id = "", action = "add", instruments = "", delivery = "domestic",
  partner_country = "", strategic_objective = "resilience", market_failure = "security externality; learning", barrier = "unit-cost gap vs China",
  geography = "US", institution = "DOE_LPO", authority = "Title 17 / ATVM loan (verify)", authority_status = "existing", exclusive_group = "",
  evidence_quality = "low", param_status = "estimated", source_ids = "", review_exit = "exit when unsupported cost reaches import parity",
  earliest_start = 2027, lead_time_years = 3, ramp_years = 3, life_years = 20, support_years = pm_contract_years(ctx),
  gross_capacity = n$cap, additionality = n$d$additionality, additionality_low = NA, additionality_high = NA, grant = n$grant, equity_gross = 0,
  equity_recovery_rate = 0, loan_face = n$loan, credit_subsidy_rate = n$d$credit_subsidy_rate, guarantee_exposure = 0, expected_loss_rate = 0,
  production_incentive_annual = 0, price_floor_expected_annual = 0, price_floor_tail_annual = 0, tax_expenditure_annual = n$tax,
  procurement_incremental_annual = n$cfd, admin_annual = 1, tariff_revenue_annual = 0, econ_benefit_pv = 0, resource_cost_pv = n$res, emissions_mt = 0,
  jobs = 0, afford_pv = 0, competitive_share = 0, competitive_by_tranche = "", breakeven_price = "", partner_benefit_pv = NA, partner_fiscal_pv = NA, partner_outside_pv = NA, partner_credibility = NA,
  n_tranches = 1, tranche_decay = 1, institution_load = 1, learning = TRUE, tranche_cost_mult = "", tax_years = n$tax_years %||% NA,
  follows = "", follows_min_plants = NA, follows_max_total = NA, by_start = "", authority_ends = NA,
  investment = n$inv %||% 0, investment_private = n$inv_private %||% 0, investment_mult = "",
  p_invest = n$d$p_invest_policy, strike_usd_t = n$strike), extra)

# Fixed-number row (committed pipelines, offtake reservations, stockpiles): n built from plain values.
pm_fixed_numbers <- function(cap, annual = 0, res = 0, loan = 0, grant = 0, tax = 0) list(d = list(additionality = 1, credit_subsidy_rate = 0, p_invest_policy = 1),
  cap = cap, cfd = annual, tax = tax, tax_years = NA, inv = 0, inv_private = 0, loan = loan, grant = grant, res = res, strike = NA)

# Values that depend on the year a plant is decided (45X shrinks each year). fields_at(s) returns the row's numbers for start
# year s; the result lists, for each later start year where they change, the ratio to the first year's value ("f*ratio"; "f=value"
# when the first is zero). pm_row_at() applies the latest entry at or before the start year.
pm_by_start <- function(fields_at, first, key_at, horizon = 10) {
  b <- fields_at(first); last <- key_at(first); out <- character(0)
  for (s in first + seq_len(horizon)) {
    k <- key_at(s); if (identical(k, last)) next
    last <- k; v <- fields_at(s)
    e <- vapply(names(b), function(f) if (abs(b[[f]]) > 1e-12) sprintf("%s*%.8g", f, v[[f]] / b[[f]]) else sprintf("%s=%.8g", f, v[[f]]), character(1))
    out <- c(out, paste0(s, ":", paste(e, collapse = ",")))
  }
  paste(out, collapse = ";")
}
pm_start_fields <- function(n) list(gross_capacity = n$cap, additionality = n$d$additionality, loan_face = n$loan, grant = n$grant, tax_expenditure_annual = n$tax,
  tax_years = pm_num0(n$tax_years), procurement_incremental_annual = n$cfd, resource_cost_pv = n$res, investment = n$inv, investment_private = n$inv_private)
# policy functions take the plant and, when the policy changes over time, the first production year
pm_pol_at <- function(fun, p, y) if (length(formals(fun)) > 1) fun(p, y) else fun(p)

# CfD programme of up to n_max plants started together. Plants started together cannot learn from each other, so every plant
# costs what the first does. cross = TRUE marks a US programme: whole plants (integer tranches), and its later plants can
# learn through pm_follow_on_rows().
# lpo_fun/cfp_fun(p[, first production year]) return the policy lists; us_45x = FALSE for plants abroad. The
# baseline p0 is the unsupported probability of a first plant decided in the programme's first year, whatever the start year:
# waiting for 45X to lapse must not make support look more additional. p0 (optional) sets it for second-wave plants.
pm_cfd_programme <- function(id, label_fmt, plant0, n_max, lpo_fun, cfp_fun, ctx, us_share = 1, offtake_share = 1, us_45x = TRUE, cross = TRUE, extra = list(), p0 = NULL) {
  first <- extra$earliest_start %||% 2027; p <- pm_ctx_learning(plant0, ctx, 1, cross); B <- max(1, plant0$build_years)
  pols <- function(s) { l <- pm_pol_at(lpo_fun, p, s + B); cfp <- pm_pol_at(cfp_fun, p, s + B)
    if (!us_45x) { l$production_incentive <- 0; cfp <- list(production_incentive = 0) }
    list(l = l, cfp = cfp) }
  p0 <- p0 %||% max(pm_unsupported_prob(p, pols(first)$cfp, ctx), if (us_45x) ctx$p0_ref)
  at <- function(s) {
    q <- pols(s); k <- pm_cfd_strike(p, q$l, q$cfp, ctx)
    pm_plant_numbers(p, utils::modifyList(q$l, list(offtake_share = 1, offtake_price = k, floor_years = pm_contract_years(ctx))), q$cfp, ctx, us_share, offtake_share, us_45x, p0 = p0)
  }
  n <- at(first)
  # competitiveness (US plants only): can this plant stand alone -- no CfD, loan or 45X -- at the market price it faces, within a margin?
  # break-even price = merchant price at which project NPV (WACC) is zero; competitive if <= (1 + margin) x market [ctx$competitive_margin]
  be <- if (!is.null(ctx$competitive_margin)) pm_breakeven_price(utils::modifyList(p, list(price = ctx$market)), list()) else NA_real_
  lc <- ctx$learning %||% list(b = 0)
  pm_row(id, sprintf(label_fmt, format(signif(n$strike, 4), big.mark = ",")), n, ctx, utils::modifyList(list(
    instruments = "loan;contract_for_difference;production_incentive", authority_status = "incremental", lead_time_years = plant0$build_years,
    n_tranches = n_max, tranche_cost_mult = if (lc$b != 0 && cross && n_max > 1) "1" else "",   # "1": same cost, whole plants
    by_start = pm_by_start(function(s) pm_start_fields(at(s)), first, pols),
    competitive_share = if (is.null(ctx$competitive_margin) || !us_45x) 0 else as.numeric(is.finite(be) && be <= (1 + ctx$competitive_margin) * ctx$market),
    breakeven_price = sprintf("%.6g", be)), extra))
}
# probability that a sponsor builds plant p with existing policy only
pm_unsupported_prob <- function(p, cfp, ctx) pm_derive_intervention(p, cfp, list(), resp = ctx$resp, credit = list(observed_rate = ctx$credit_rate), social_price = ctx$social)$p_invest_policy

# Second wave of a US programme. Once the first wave's plants are FINISHED (its build time later), further plants cost
# (n1 + 1)^b of a first plant, n1 = plants finished. One option per first-wave size in ctx$learning$follow_on_sizes
# (1, 2, 4, 8: the largest size reached applies, so learning is never overstated). For each size, two rows:
#   <id>_F<n1>  a supported plant: CfD, loan and whatever 45X is left when it opens, at the learned cost;
#   <id>_U<n1>  the same plant left to the market with that 45X only: built with the learned plant's unsupported probability.
# Both are measured against no programme at all (a first plant's unsupported probability, already in the baseline), so the
# model pays for a learned plant only where support adds enough over what the first wave would bring anyway.
# pm_build_model() ties both to the first wave and keeps the total within n_max plants (follows_* columns).
pm_follow_on_rows <- function(base, plant0, n_max, lpo_fun, cfp_fun, ctx, extra = list()) {
  lc <- ctx$learning %||% list(b = 0)
  sizes <- as.numeric(unlist(lc$follow_on_sizes %||% c(1, 2, 4, 8))); sizes <- sizes[sizes < n_max]
  if (!isTRUE(lc$b != 0) || !length(sizes)) return(list())
  p1 <- pm_ctx_learning(plant0, ctx, 1); sc <- ctx$scale %||% 1e6; B <- max(1, plant0$build_years)
  first <- base$earliest_start + base$lead_time_years
  P0 <- max(pm_unsupported_prob(p1, pm_pol_at(cfp_fun, p1, base$earliest_start + B), ctx), ctx$p0_ref)
  tie <- function(n1, kind) list(follows = base$intervention_id, follows_min_plants = n1, follows_max_total = n_max, n_tranches = n_max - n1,
                                 exclusive_group = paste0(base$intervention_id, "_", kind), earliest_start = first,
                                 tranche_cost_mult = if (n_max - n1 > 1) "1" else "")
  out <- list()
  for (n1 in sizes) {
    p <- pm_ctx_learning(plant0, ctx, n1 + 1)
    f <- pm_cfd_programme(paste0(base$intervention_id, "_F", n1), paste0("Second wave after ", n1, " finished: ", plant0$label, " - loan + ", pm_contract_years(ctx), "-yr CfD at %s + 45X"),
                          pm_learned_plant(plant0, n1 + 1, lc$b), n_max - n1, lpo_fun, cfp_fun, ctx, extra = utils::modifyList(extra, list(earliest_start = first)), p0 = P0)
    out[[length(out) + 1]] <- utils::modifyList(f, tie(n1, "F"))
    at <- function(s) {
      cfp <- pm_pol_at(cfp_fun, p, s + B); Pu <- pm_unsupported_prob(p, cfp, ctx); dP <- max(0, Pu - P0); q <- pm_project_cashflows(p, cfp)$output
      snpv <- pm_derive_intervention(p, cfp, list(), resp = ctx$resp, credit = list(observed_rate = ctx$credit_rate), social_price = ctx$social)$social_npv_per_plant
      u <- pm_fixed_numbers(q * dP / (ctx$unit_div %||% 1), tax = (cfp$production_incentive %||% 0) * q * dP / sc * pm_ramped_credit(cfp), res = max(0, -snpv) * dP / sc)
      u$tax_years <- cfp$incentive_years %||% NA; u$inv <- dP * p$capex / sc; u$inv_private <- u$inv; u$dP <- dP; u$Pu <- Pu
      u
    }
    u <- at(first)
    if (u$dP > 0.005) out[[length(out) + 1]] <- pm_row(paste0(base$intervention_id, "_U", n1), sprintf("Second wave after %g finished: %s, left to the market with 45X only", n1, plant0$label), u, ctx,
      utils::modifyList(list(instruments = "follow_on_market", institution = "existing", authority = "existing", admin_annual = 0, institution_load = 0,
                             lead_time_years = base$lead_time_years, ramp_years = base$ramp_years, life_years = base$life_years, support_years = 0,
                             by_start = pm_by_start(function(s) pm_start_fields(at(s)), first, function(s) pm_pol_at(cfp_fun, p, s + B)),
                             source_ids = base$source_ids, p_invest = u$Pu, competitive_share = f$competitive_share), tie(n1, "U")))
  }
  out
}
# plant with cross-plant learning already applied to its costs (pm_cfd_programme then treats it as a first plant)
pm_learned_plant <- function(plant, k, b) utils::modifyList(plant, list(capex = plant$capex * k^b, var_cost = plant$var_cost * k^b,
  var_cost_social = if (!is.null(plant$var_cost_social)) plant$var_cost_social * k^b))

pm_rows_to_df <- function(rows) {
  iv <- do.call(rbind, lapply(rows, function(r) as.data.frame(r, stringsAsFactors = FALSE)))
  list(interventions = iv[, setdiff(names(iv), c("p_invest", "strike_usd_t", "breakeven_price"))],
       detail = iv[, intersect(c("intervention_id", "capability_id", "label", "p_invest", "strike_usd_t", "gross_capacity", "loan_face", "procurement_incremental_annual",
                                 "tax_expenditure_annual", "equity_gross", "resource_cost_pv", "n_tranches", "investment", "investment_private", "jobs", "emissions_mt",
                                 "breakeven_price", "competitive_share", "competitive_by_tranche"), names(iv))])
}

# Share of a stockpile's purchase price that is a net federal cost: the price less what a later sale is worth today. `resale_share` is the
# real sale price over the purchase price; the sale comes `hold_years` after the purchase. Holding costs are charged separately.
pm_stockpile_net_share <- function(resale_share, hold_years, discount) {
  x <- c(resale_share, hold_years, discount)
  if (length(x) != 3 || anyNA(x) || resale_share < 0 || hold_years < 0 || discount < 0) stop("a stockpile needs resale_share, hold_years and a discount rate, none negative")
  1 - resale_share * (1 + discount)^-hold_years
}
