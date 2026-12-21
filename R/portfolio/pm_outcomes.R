# Portfolio allocation model: outcome accounting beyond cost and coverage (pure; no IO).
#
# Investment, jobs and emissions for a solved portfolio. Emissions follow the method (not the numbers) of a transition-
# acceleration framework: transition potential = avoided emissions with the portfolio minus the no-new-policy baseline;
# transition efficiency = potential per $bn of investment (and per $bn of federal cost).
#
# Two emissions channels are kept apart and never summed:
#   production_emissions_avoided_mt   lifetime emissions avoided by producing in the US instead of importing from China
#                                     (intervention column emissions_mt; per tranche, expected)
#   transition_potential_expected_mt_per_yr  cutoff_probability_annual x transition_potential_mt (if set)
#   trade_*                           trade-regime effects from scripts/61 --trade (same on every row; see pm_trade.R)
#   transition_potential_mt           avoided emissions from deployment that the portfolio keeps going during a disruption:
#                                     sum over capabilities with deploy_avoided_mt_per_unit of
#                                     (trusted supply - baseline supply) x disruption_years x forgone_share x avoided per unit, where
#                                     forgone_share = share lost + share deferred x delay / asset life.
#                                     Conditional on the disruption happening; not probability-weighted.
# One row per (disruption, resilience year); the scenario-level totals (investment, jobs, fiscal PV ...) repeat on each row,
# so never sum outcomes.csv across rows of one scenario.
# Parameters come from the optional dataset table outcome_params (key, capability_id or "*", value). Jobs keys: local_multiplier
# (+ _low/_high), national_net_job_share (+ _low/_high), wage_usd, earnings_share_booming/average/distressed, benefit_years,
# benefit_discount.

pm_outcome_param <- function(data, key, cid = "*") {
  op <- data$outcome_params
  if (is.null(op) || !nrow(op)) return(NA_real_)
  hit <- op[op$key == key & op$capability_id == cid, , drop = FALSE]
  if (!nrow(hit)) hit <- op[op$key == key & op$capability_id == "*", , drop = FALSE]
  if (nrow(hit)) hit$value[1] else NA_real_
}

# Transition-potential weight of one unit of trusted supply of a capability during a disruption (Mt CO2e per unit):
# disruption_years x forgone_share x avoided Mt per unit. NA if the capability has no deployment-emissions value.
# The same weight drives the climate objective term, the climate/baseline reporting LPs and transition_potential_mt.
# A year-specific deploy_avoided_mt_per_unit_<yr> (segment mix of that year) takes precedence when yr is given.
pm_deploy_avoided <- function(data, cid, yr = NA) {
  a <- if (!is.na(yr)) pm_outcome_param(data, paste0("deploy_avoided_mt_per_unit_", yr), cid) else NA_real_
  op <- data$outcome_params   # a "*" year-specific row must not override a capability's own base value
  if (!is.na(a) && !is.null(op) && !any(op$key == paste0("deploy_avoided_mt_per_unit_", yr) & op$capability_id == cid)) a <- NA_real_
  if (is.na(a)) a <- pm_outcome_param(data, "deploy_avoided_mt_per_unit", cid)
  a
}
pm_tp_coef <- function(data, cid, yr = NA) {
  a <- pm_deploy_avoided(data, cid, yr)
  if (is.na(a)) return(NA_real_)
  dy <- pm_outcome_param(data, "disruption_years"); ls <- pm_outcome_param(data, "forgone_share", cid)
  (if (is.na(dy)) 1 else dy) * (if (is.na(ls)) 1 else ls) * a
}

# EV assembly value at risk (docs/portfolio/EV_ASSEMBLY_DESIGN.md). Cells reach US vehicle lines in proportion to demand
# (EV share of the stage's demand), so a cell shortfall stops the EV share of it. Per GWh of cell shortfall in resilience
# year yr, over the whole cutoff:
#   vehicles lost (thousand) = disruption_years x vehicle_lost_share x vehicles_k_per_unit_<yr>
#   value lost ($m)          = vehicles lost x vehicle_value_usd_m_per_k x vehicle_social_share
# vehicles_k_per_unit_<yr> (per capability) = EV share of demand x 1000 / kWh per vehicle; vehicle_lost_share nets catch-up
# production; vehicle_social_share is the part of value added that is a real loss (idle labour and plant), not a transfer.
# Returns c(vehicles = , value = ), or NA values if the capability has no vehicle parameter.
pm_vehicle_coef <- function(data, cid, yr) {
  vk <- pm_outcome_param(data, paste0("vehicles_k_per_unit_", yr), cid)
  if (is.na(vk)) {   # nearest configured year
    op <- data$outcome_params
    ys <- if (is.null(op)) integer(0) else as.integer(sub("^vehicles_k_per_unit_", "", unique(op$key[grepl("^vehicles_k_per_unit_", op$key) & op$capability_id == cid])))
    if (length(ys) && !is.na(yr)) vk <- pm_outcome_param(data, paste0("vehicles_k_per_unit_", ys[which.min(abs(ys - as.integer(yr)))]), cid)
  }
  if (is.na(vk)) return(c(vehicles = NA_real_, value = NA_real_))
  P <- function(k, d = 1) { v <- pm_outcome_param(data, k); if (is.na(v)) d else v }
  veh <- P("disruption_years") * P("vehicle_lost_share") * vk
  c(vehicles = veh, value = veh * P("vehicle_value_usd_m_per_k", NA_real_) * P("vehicle_social_share"))
}

pm_outcomes <- function(results, data) {
  tt <- results$totals; cov <- results$coverage
  inv <- pm_num0(tt$investment); invp <- pm_num0(tt$investment_private)
  cj <- pm_outcome_param(data, "construction_job_years_per_usd_m")
  base <- data.frame(investment_usd_m = inv, investment_private_usd_m = invp, investment_public_finance_usd_m = inv - invp,
                     jobs_operating = tt$jobs, construction_job_years = if (is.na(cj)) NA else inv * cj,
                     production_emissions_avoided_mt = tt$emissions_mt, fiscal_pv = tt$fiscal_pv)
  # Jobs measures after Bartik (Upjohn): never summed with each other. jobs_operating = additional direct jobs (expected plants
  # x additionality x realisation). Total local jobs use a commuting-zone multiplier; national net jobs are a range (most local
  # jobs are filled by people who would otherwise work elsewhere); earnings gains to original residents depend on the site.
  P <- function(k) pm_outcome_param(data, k)
  dj <- pm_num0(tt$jobs)
  if (!is.na(P("local_multiplier"))) {
    base$jobs_total_local <- dj * P("local_multiplier")
    base$jobs_total_local_low <- dj * P("local_multiplier_low"); base$jobs_total_local_high <- dj * P("local_multiplier_high")
  }
  if (!is.na(P("national_net_job_share"))) {
    base$jobs_national_net_low <- dj * P("national_net_job_share_low"); base$jobs_national_net <- dj * P("national_net_job_share")
    base$jobs_national_net_high <- dj * P("national_net_job_share_high")
  }
  if (!is.na(P("wage_usd")) && !is.null(base$jobs_total_local)) {
    yrs <- P("benefit_years"); r <- P("benefit_discount"); ann <- if (is.na(yrs)) NA else sum((1 + (if (is.na(r)) 0.03 else r))^-(seq_len(yrs) - 1))
    for (site in c("booming", "average", "distressed")) {
      e <- base$jobs_total_local * P("wage_usd") * P(paste0("earnings_share_", site)) / 1e6
      base[[paste0("earnings_gain_annual_usd_m_", site)]] <- e
      base[[paste0("earnings_gain_pv_usd_m_", site)]] <- e * ann
    }
  }
  base$fiscal_pv_per_direct_job_usd <- if (dj > 0) tt$fiscal_pv * 1e6 / dj else NA_real_   # descriptive, Bartik: not an objective
  dy <- pm_outcome_param(data, "disruption_years")
  keys <- if (!is.null(cov) && nrow(cov)) unique(cov[, c("disruption", "year")]) else data.frame(disruption = NA, year = NA)
  rows <- lapply(seq_len(nrow(keys)), function(q) {
    tp <- 0; any_cap <- FALSE
    if (!is.na(keys$disruption[q])) {
      cv <- cov[cov$disruption == keys$disruption[q] & cov$year == keys$year[q], , drop = FALSE]
      for (j in seq_len(nrow(cv))) {
        a <- pm_deploy_avoided(data, cv$capability_id[j], cv$year[j])
        if (is.na(a)) next
        any_cap <- TRUE
        ls <- pm_outcome_param(data, "forgone_share", cv$capability_id[j]); if (is.na(ls)) ls <- 1
        # climate_supply and baseline_supply come from the same allocation rule (pm_flow_max "climate" / "baseline");
        # signed, so a shift between stages nets out. NA if either reporting LP failed.
        d <- cv$climate_supply[j] - cv$baseline_supply[j]
        tp <- tp + d * (if (is.na(dy)) 1 else dy) * ls * a
      }
    }
    tp <- if (any_cap) tp else NA_real_
    # EV assembly at risk (results$vehicle, pm_vehicle_report): only on the row of its disruption and year
    vr <- results$vehicle
    hit <- if (!is.null(vr) && !is.na(keys$disruption[q])) vr[vr$disruption == keys$disruption[q] & vr$year == keys$year[q], , drop = FALSE] else NULL
    vl <- if (!is.null(hit) && nrow(hit)) c(vehicles = hit$vehicles_lost, value = hit$value_lost, vehicles_base = hit$vehicles_lost_baseline,
                                            value_base = hit$value_lost_baseline, at_risk = hit$value_at_risk) else
      c(vehicles = NA_real_, value = NA_real_, vehicles_base = NA_real_, value_base = NA_real_, at_risk = NA_real_)
    cbind(base, disruption = keys$disruption[q], year = keys$year[q], transition_potential_mt = tp,
          transition_efficiency_mt_per_bn_investment = if (!is.na(tp) && inv > 0) tp / (inv / 1000) else NA_real_,
          transition_efficiency_mt_per_bn_federal = if (!is.na(tp) && pm_num0(tt$fiscal_pv) > 0) tp / (tt$fiscal_pv / 1000) else NA_real_,
          ev_value_at_risk_usd_m = vl[["at_risk"]], ev_vehicles_lost_k = vl[["vehicles"]], ev_value_lost_usd_m = vl[["value"]],
          ev_vehicles_lost_baseline_k = vl[["vehicles_base"]], ev_value_lost_baseline_usd_m = vl[["value_base"]],
          ev_value_protected_usd_m = vl[["value_base"]] - vl[["value"]])
  })
  out <- do.call(rbind, rows)
  # expected transition potential per year (insurance value) next to the trade regime's certain deployment emissions
  pc <- pm_outcome_param(data, "cutoff_probability_annual")
  if (!is.na(pc)) {
    out$transition_potential_expected_mt_per_yr <- pc * out$transition_potential_mt
    out$ev_value_lost_expected_usd_m_per_yr <- pc * out$ev_value_lost_usd_m   # a cutoff starting in a given year
  }
  # trade regime effects (scripts/61 --trade): scenario-invariant; they depend on the regime and demand, not the portfolio
  op <- data$outcome_params
  if (!is.null(op) && nrow(op)) for (k in unique(op$key[grepl("^trade_", op$key) & op$capability_id == "*"])) out[[k]] <- pm_outcome_param(data, k)
  out
}
