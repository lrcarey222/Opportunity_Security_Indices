# Portfolio allocation model: frontiers, interoperability dividend, robustness and marginal values (pure; no IO).

pm_summary_row <- function(r, extra = list()) {
  base <- list(scenario = r$scenario, status = r$status, time_limited = isTRUE(r$time_limited))
  if (r$status == "optimal") {
    tt <- r$results$totals
    base <- c(base, as.list(tt[, c("net_value_pv", "fiscal_pv", "fiscal_total_nominal", "exposure", "emissions_mt", "afford_pv", "jobs",
                                    "competitive_capacity", "partner_benefit_pv", "n_interventions", "coverage_min")]),
              list(selected = paste(r$results$portfolio$intervention_id, collapse = ";"), total_shortfall_share = 0))
  } else {
    d <- r$diagnosis
    base <- c(base, list(net_value_pv = NA, fiscal_pv = NA, fiscal_total_nominal = NA, exposure = NA, emissions_mt = NA, afford_pv = NA,
                         jobs = NA, competitive_capacity = NA, partner_benefit_pv = NA, n_interventions = NA, coverage_min = NA,
                         selected = "", total_shortfall_share = if (nrow(d)) sum(d$share_unmet, na.rm = TRUE) else NA))
  }
  as.data.frame(c(base, extra), stringsAsFactors = FALSE)
}

pm_set_floors <- function(sc, caps, value) { for (c in caps) sc$security$floors[[c]] <- value; sc }

# Minimum fiscal cost of rising common resilience floors (the cost of resilience curve).
pm_frontier_resilience <- function(data, cfg, spec) {
  do.call(rbind, lapply(spec$floors, function(f) {
    sc <- pm_set_floors(pm_compose_scenario(cfg, spec$base), spec$capabilities, f)
    sc$label <- sprintf("%s|floor=%.2f", spec$base, f)
    pm_summary_row(pm_run(data, sc, duals = FALSE), list(floor = f))
  }))
}

# Maximum net value by annual budget; marginal return per extra budget-scored dollar.
pm_frontier_budget <- function(data, cfg, spec) {
  out <- do.call(rbind, lapply(spec$budgets, function(b) {
    sc <- pm_compose_scenario(cfg, spec$base); sc$fiscal$budget <- b; sc$label <- sprintf("%s|budget=%g", spec$base, b)
    pm_summary_row(pm_run(data, sc, duals = FALSE), list(budget = b))
  }))
  ok <- out$status == "optimal"
  out$marginal_value_per_budget_dollar <- NA
  idx <- which(ok)
  for (q in seq_along(idx)[-1]) {
    a <- idx[q - 1]; b <- idx[q]
    span <- (out$budget[b] - out$budget[a]) * length(pm_years(pm_compose_scenario(cfg, spec$base)))
    out$marginal_value_per_budget_dollar[b] <- (out$net_value_pv[b] - out$net_value_pv[a]) / span
  }
  out
}

# Epsilon-constraint: maximise net value subject to an emissions floor.
pm_frontier_epsilon <- function(data, cfg, spec) {
  do.call(rbind, lapply(spec$emissions_min, function(e) {
    sc <- pm_compose_scenario(cfg, spec$base); sc$objective$epsilon$emissions_min <- e
    sc$label <- sprintf("%s|emissions_min=%g", spec$base, e)
    pm_summary_row(pm_run(data, sc, duals = FALSE), list(emissions_min = e))
  }))
}

# Security-climate-cost surface: minimum fiscal cost for each pair of (common floor on spec$capabilities, net transition
# potential floor in Mt over the no-new-policy baseline). Reports the delivered transition potential and lowest cell coverage.
pm_frontier_transition <- function(data, cfg, spec) {
  floors <- unlist(spec$floors %||% 0)
  do.call(rbind, lapply(floors, function(f) do.call(rbind, lapply(unlist(spec$transition_min), function(tm) {
    sc <- pm_set_floors(pm_compose_scenario(cfg, spec$base), spec$capabilities, f)
    keep <- sc$objective[intersect(names(sc$objective), c("climate_disruption", "climate_year"))]
    sc$objective <- c(list(type = "min_fiscal", epsilon = list(transition_min = tm)), keep)
    if (!is.null(spec$climate_disruption)) sc$objective$climate_disruption <- spec$climate_disruption
    if (!is.null(spec$climate_year)) sc$objective$climate_year <- spec$climate_year
    sc$label <- sprintf("%s|floor=%.2f|transition_min=%g", spec$base, f, tm)
    r <- pm_run(data, sc, duals = FALSE)
    tp <- NA_real_; cov <- NA_real_
    if (r$status == "optimal") {
      o <- r$results$outcomes; m <- r$model$expr$transition
      hit <- o[o$disruption %in% m$disruption & o$year %in% m$year, , drop = FALSE]
      if (nrow(hit)) tp <- hit$transition_potential_mt[1]
      cv <- r$results$coverage; cv <- cv[cv$capability_id %in% spec$capabilities & cv$disruption %in% m$disruption & cv$year %in% m$year, ]
      if (nrow(cv)) cov <- min(cv$coverage)
    }
    pm_summary_row(r, list(floor = f, transition_min = tm, transition_potential_mt = tp, cell_coverage_min = cov))
  }))))
}

# Interoperability dividend: identical requirements and objective under each international regime, per capability
# family (floors only on that family) and for all families together. Dividend = independent - coordinated (fiscal
# saving, positive = coordination cheaper) and coordinated - independent (net value). It can be zero or negative:
# a forced compact brings reciprocal commitments and coordination costs the optimiser cannot decline.
pm_dividend <- function(data, cfg) {
  dv <- cfg$dividend; rows <- list()
  fams <- c(dv$families, list(all = unique(unlist(dv$families))))
  for (sec in unlist(dv$security)) for (fam in names(fams)) for (reg in names(dv$regimes)) {
    nm <- names(cfg$scenarios)[1]
    tmp <- cfg; tmp$scenarios <- list(x = list(fiscal = dv$fiscal, institutional = dv$institutional, international = dv$regimes[[reg]],
                                               economic = dv$economic, security = sec, objective = dv$objective))
    sc <- pm_compose_scenario(tmp, "x")
    keep <- fams[[fam]]
    fl <- sc$security$floors; for (c in setdiff(names(fl), c("default", keep))) fl[[c]] <- 0; sc$security$floors <- fl
    # only compacts serving this family take part in its comparison
    for (m in seq_len(nrow(data$compacts))) {
      mem <- pm_split(data$compacts$members[m])
      caps <- data$interventions$capability_id[data$interventions$intervention_id %in% mem]
      if (!any(caps %in% keep)) sc$international$compacts[[data$compacts$compact_id[m]]] <- "off"
    }
    sc$label <- sprintf("dividend|%s|%s|%s", sec, fam, reg)
    r <- pm_run(data, sc, duals = FALSE)
    rows[[length(rows) + 1]] <- pm_summary_row(r, list(security = sec, family = fam, regime = reg))
  }
  out <- do.call(rbind, rows)
  key <- paste(out$security, out$family)
  ref <- out[out$regime == "independent", c("security", "family", "fiscal_pv", "net_value_pv", "partner_benefit_pv", "status")]
  names(ref)[3:6] <- c("ind_fiscal_pv", "ind_net_value_pv", "ind_partner_benefit_pv", "ind_status")
  out <- merge(out, ref, by = c("security", "family"))
  out$fiscal_saving_vs_independent <- out$ind_fiscal_pv - out$fiscal_pv
  out$net_value_gain_vs_independent <- out$net_value_pv - out$ind_net_value_pv
  out$partner_benefit_gain_vs_independent <- out$partner_benefit_pv - out$ind_partner_benefit_pv
  out$dividend_sign <- ifelse(out$status == "optimal" & out$ind_status != "optimal", "positive (restores feasibility)",
                       ifelse(out$status != "optimal" & out$ind_status == "optimal", "negative (loses feasibility)",
                       ifelse(out$status != "optimal", "not comparable (both infeasible)",
                       ifelse(abs(out$fiscal_saving_vs_independent) < 1e-6, "zero",
                       ifelse(out$fiscal_saving_vs_independent > 0, "positive", "negative")))))
  out[order(out$security, out$family, out$regime), ]
}

# One-at-a-time perturbations of a single intervention (or all with id = "*").
pm_perturb <- function(data, id, what) {
  iv <- data$interventions; rows <- if (identical(id, "*")) seq_len(nrow(iv)) else which(iv$intervention_id == id)
  sc_mod <- list()
  scale_benefits <- function(rows, ratio) { for (cc in c("econ_benefit_pv", "resource_cost_pv", "emissions_mt", "jobs", "afford_pv")) iv[[cc]][rows] <<- iv[[cc]][rows] * ratio }
  if (what %in% c("additionality_low", "additionality_high")) {
    for (r in rows) { nv <- iv[[what]][r]; if (!is.na(nv) && iv$additionality[r] > 0) { scale_benefits(r, nv / iv$additionality[r]); iv$additionality[r] <- nv } }
  } else if (what == "resource_cost_plus30") iv$resource_cost_pv[rows] <- iv$resource_cost_pv[rows] * 1.3
  else if (what == "resource_cost_minus30") iv$resource_cost_pv[rows] <- iv$resource_cost_pv[rows] * 0.7
  else if (what == "benefit_minus30") iv$econ_benefit_pv[rows] <- iv$econ_benefit_pv[rows] * 0.7
  else if (what == "benefit_plus30") iv$econ_benefit_pv[rows] <- iv$econ_benefit_pv[rows] * 1.3
  else if (grepl("^mcpf_", what)) sc_mod$mcpf <- as.numeric(sub("^mcpf_", "", what))
  else stop("unknown perturbation ", what)
  data$interventions <- iv
  list(data = data, sc_mod = sc_mod)
}

# Robustness: selection frequency across scenarios, plus flags for selections that hinge on one poorly evidenced
# parameter or exist only because a requirement forces them.
pm_robustness <- function(data, cfg) {
  rb <- cfg$robustness
  runs <- lapply(rb$scenarios, function(s) pm_run(data, pm_compose_scenario(cfg, s), duals = FALSE))
  ids <- data$interventions$intervention_id
  sel <- sapply(runs, function(r) if (r$status == "optimal") ids %in% r$results$portfolio$intervention_id else rep(NA, length(ids)))
  sel <- matrix(sel, nrow = length(ids)); colnames(sel) <- rb$scenarios
  feasible <- colSums(!is.na(sel)) > 0
  freq <- rowMeans(sel[, feasible, drop = FALSE], na.rm = TRUE)
  base_sc <- pm_compose_scenario(cfg, rb$oat_base)
  base <- pm_run(data, base_sc, duals = FALSE)
  base_sel <- if (base$status == "optimal") base$results$portfolio$intervention_id else character(0)
  nofloor <- base_sc; nofloor$security$floors <- list(default = 0)
  nf <- pm_run(data, nofloor, duals = FALSE)
  nf_sel <- if (nf$status == "optimal") nf$results$portfolio$intervention_id else character(0)
  fragile <- stats::setNames(rep("", length(ids)), ids)
  for (id in base_sel) for (what in c("additionality_low", "resource_cost_plus30", "benefit_minus30")) {
    pz <- pm_perturb(data, id, what); sc <- pm_merge(base_sc, pz$sc_mod)
    r <- pm_run(pz$data, sc, duals = FALSE)
    if (r$status == "optimal" && !id %in% r$results$portfolio$intervention_id) {
      q <- data$interventions$evidence_quality[data$interventions$intervention_id == id]
      fragile[id] <- paste(c(if (nzchar(fragile[id])) fragile[id], sprintf("%s (evidence: %s)", what, q)), collapse = "; ")
    }
  }
  glob <- lapply(unlist(rb$perturb), function(what) {
    pz <- pm_perturb(data, "*", what); r <- pm_run(pz$data, pm_merge(base_sc, pz$sc_mod), duals = FALSE)
    if (r$status == "optimal") ids %in% r$results$portfolio$intervention_id else rep(NA, length(ids))
  })
  glob <- matrix(unlist(glob), nrow = length(ids)); colnames(glob) <- unlist(rb$perturb)
  out <- data.frame(intervention_id = ids, label = data$interventions$label, capability_id = data$interventions$capability_id,
                    evidence_quality = data$interventions$evidence_quality, param_status = data$interventions$param_status,
                    selection_frequency = round(freq, 3), n_scenarios = sum(feasible), in_base = ids %in% base_sel,
                    in_base_without_floors = ids %in% nf_sel, single_parameter_flip = unname(fragile),
                    global_perturbation_frequency = round(rowMeans(glob, na.rm = TRUE), 3))
  out <- cbind(out, as.data.frame(sel)); names(out)[(ncol(out) - ncol(sel) + 1):ncol(out)] <- paste0("sel_", colnames(sel))
  out$constraint_driven <- out$in_base & !out$in_base_without_floors
  out$classification <- ifelse(out$selection_frequency == 0, "never selected",
    ifelse(nzchar(out$single_parameter_flip), "fragile: hinges on one parameter",
    ifelse(out$constraint_driven & out$selection_frequency >= 0.7, "requirement-driven (selected because a floor forces it)",
    ifelse(out$selection_frequency >= 0.7, "robust across scenarios", "scenario-dependent"))))
  out[order(-out$selection_frequency, out$intervention_id), ]
}

# Scenario-based marginal values (re-solve with one constraint relaxed) next to LP duals with integers fixed.
pm_marginal_values <- function(data, cfg) {
  mv <- cfg$robustness$marginal_values
  sc <- pm_compose_scenario(cfg, mv$base)
  base <- pm_run(data, sc, duals = TRUE)
  if (base$status != "optimal") return(data.frame())
  obj0 <- base$solution$objective; rows <- list()
  step <- mv$budget_step; sc2 <- sc; sc2$fiscal$budget <- pm_budget(sc) + step
  r <- pm_run(data, sc2, duals = FALSE)
  rows[[1]] <- data.frame(constraint = "budget (all years)", relaxation = sprintf("+%g per year", step),
                          delta_objective = if (r$status == "optimal") r$solution$objective - obj0 else NA,
                          per_unit = if (r$status == "optimal") (r$solution$objective - obj0) / (step * length(pm_years(sc))) else NA,
                          method = "scenario re-solve (MILP)")
  for (res in unique(data$resources$resource_id)) {
    d2 <- data; d2$resources$available[d2$resources$resource_id == res] <- d2$resources$available[d2$resources$resource_id == res] + 1
    r <- pm_run(d2, sc, duals = FALSE)
    rows[[length(rows) + 1]] <- data.frame(constraint = paste("resource", res), relaxation = "+1 unit every year",
                                           delta_objective = if (r$status == "optimal") r$solution$objective - obj0 else NA,
                                           per_unit = if (r$status == "optimal") r$solution$objective - obj0 else NA, method = "scenario re-solve (MILP)")
  }
  for (c in names(sc$security$floors)) {
    if (c == "default" || sc$security$floors[[c]] <= 0) next
    s3 <- sc; s3$security$floors[[c]] <- max(0, sc$security$floors[[c]] - 0.1)
    r <- pm_run(data, s3, duals = FALSE)
    rows[[length(rows) + 1]] <- data.frame(constraint = paste("resilience floor", c), relaxation = "-0.10 of demand",
                                           delta_objective = if (r$status == "optimal") r$solution$objective - obj0 else NA,
                                           per_unit = NA, method = "scenario re-solve (MILP)")
  }
  cr <- base$constraints
  duals <- cr[cr$binding & !is.na(cr$lp_dual_fixed_integers) & abs(cr$lp_dual_fixed_integers) > 1e-9, ]
  if (nrow(duals)) rows[[length(rows) + 1]] <- data.frame(constraint = duals$constraint, relaxation = "marginal (LP, integers fixed)",
                                                           delta_objective = NA, per_unit = duals$lp_dual_fixed_integers,
                                                           method = "LP dual with the selected portfolio held fixed")
  do.call(rbind, rows)
}
