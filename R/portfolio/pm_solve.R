# Portfolio allocation model: solving, result extraction, infeasibility diagnosis and constraint values (pure; no IO).

pm_solver_available <- function() requireNamespace("Rglpk", quietly = TRUE)

pm_matrix <- function(model) {
  A <- model$A
  key <- paste(A$i, A$j)
  if (anyDuplicated(key)) {
    v <- tapply(A$v, key, sum); ij <- do.call(rbind, strsplit(names(v), " ", fixed = TRUE))
    A$i <- as.integer(ij[, 1]); A$j <- as.integer(ij[, 2]); A$v <- as.numeric(v)
  }
  slam::simple_triplet_matrix(A$i, A$j, A$v, nrow = max(A$nrow, 1), ncol = A$ncol)
}

# Solve a built model with GLPK. Returns list(status = "optimal" | "infeasible" | "error", x, objective).
pm_solve_model <- function(model, lb = model$var$lb, ub = model$var$ub, types = model$var$type, time_limit_s = 300) {
  if (!pm_solver_available()) stop("Rglpk is not installed: install.packages('Rglpk') to solve the portfolio model.")
  n <- nrow(model$var)
  if (model$A$nrow == 0) { model$A$i <- 1L; model$A$j <- 1L; model$A$v <- 0; model$A$nrow <- 1; model$row <- rbind(model$row, data.frame(name = "dummy", group = "dummy", dir = "<=", rhs = 0, requirement = FALSE, scale = 1)) }
  ty <- ifelse(types == "I", "I", "C")
  out <- Rglpk::Rglpk_solve_LP(
    obj = model$obj, mat = pm_matrix(model), dir = model$row$dir, rhs = model$row$rhs,
    bounds = list(lower = list(ind = seq_len(n), val = lb), upper = list(ind = seq_len(n), val = ub)),
    types = ty, max = model$maximize, control = list(tm_limit = time_limit_s * 1000, canonicalize_status = FALSE, presolve = TRUE)
  )
  # GLPK codes: 5 optimal, 2 feasible (stopped at the time limit with an incumbent), 3/4 no feasible solution,
  # 1 undefined (stopped before finding one), 6 unbounded. A time-limited stop is never reported as infeasibility.
  code <- out$status
  st <- if (code == 5) "optimal" else if (code == 2) "optimal" else if (code %in% c(3, 4)) "infeasible" else if (code == 1) "time_limit" else "error"
  if (code == 2) attr(st, "time_limited") <- TRUE
  x <- out$solution; x[types == "I"] <- round(x[types == "I"])
  list(status = st, x = x, objective = out$optimum, raw = out)
}

# Row activities at a solution.
pm_row_activity <- function(model, x) {
  A <- model$A; act <- numeric(nrow(model$row))
  if (length(A$i)) { s <- tapply(A$v * x[A$j], A$i, sum); act[as.integer(names(s))] <- s }
  act
}

# Main entry: build, solve, and on infeasibility diagnose which requirements cannot be met.
pm_run <- function(data, sc, duals = TRUE) {
  # a transition-potential floor is net of the no-new-policy baseline: solve the baseline once and carry it in the scenario
  eps <- sc$objective$epsilon
  if (!is.null(eps$transition_min) && is.null(eps$transition_baseline_mt)) {
    sc0 <- sc; sc0$objective$epsilon$transition_min <- NULL
    tb <- pm_transition_baseline(pm_build_model(data, sc0))
    if (is.na(tb)) return(list(model = NULL, solution = NULL, status = "error", scenario = sc$label,
      diagnosis = data.frame(constraint = "(baseline)", group = "epsilon", required = NA, shortfall = NA, share_unmet = NA,
                             note = "no-new-policy baseline LP failed; a net transition-potential floor cannot be set")))
    sc$objective$epsilon$transition_baseline_mt <- tb
  }
  model <- pm_build_model(data, sc)
  sol <- pm_solve_model(model)
  res <- list(model = model, solution = sol, status = sol$status, scenario = sc$label)
  if (sol$status == "time_limit") {
    res$diagnosis <- data.frame(constraint = "(solver)", group = "solver", required = NA, shortfall = NA, share_unmet = NA,
                                note = "solver time limit reached before any feasible solution; not evidence of infeasibility")
    return(res)
  }
  if (sol$status != "optimal") {
    res$diagnosis <- pm_diagnose(data, sc)
    return(res)
  }
  # max_resilience is lexicographic: best coverage first, then the cheapest portfolio that keeps it (a tie-break weight
  # in one objective falls below GLPK's tolerance and leaves unneeded spending in the reported portfolio)
  if (!is.na(model$mvar) && sol$status == "optimal") {
    m2 <- model; m2$obj <- numeric(length(model$obj)); fe <- model$expr$fiscal_pv
    for (q in seq_along(fe$vars)) m2$obj[fe$vars[q]] <- m2$obj[fe$vars[q]] + fe$coefs[q]
    m2$maximize <- FALSE
    lb <- model$var$lb; lb[model$mvar] <- max(0, sol$x[model$mvar] - 1e-9)
    s2 <- pm_solve_model(m2, lb = lb)
    if (s2$status == "optimal") { attr(s2$status, "time_limited") <- isTRUE(attr(sol$status, "time_limited")) || isTRUE(attr(s2$status, "time_limited")); sol <- s2; res$solution <- s2 }
  }
  res$time_limited <- isTRUE(attr(sol$status, "time_limited"))
  res$results <- pm_extract(model, sol$x, x_cov = pm_flow_max(model, sol$x, "report"), x_clim = pm_flow_max(model, sol$x, "climate"),
                            x_base = pm_flow_max(model, sol$x, "baseline"))
  res$results$outcomes <- pm_outcomes(res$results, model$data)
  res$constraints <- pm_constraint_report(model, sol$x, duals = duals)
  res
}

# Infeasibility diagnosis: minimise normalised shortfall on requirement rows (resilience floors, epsilon floors,
# forced compact membership and partner participation). Budget stays hard; if that is still infeasible the
# budget rows get (heavily penalised) shortfall too. Requirements are never relaxed in a reported portfolio.
pm_diagnose <- function(data, sc) {
  d <- TRUE; m <- pm_build_model(data, sc, diagnose = d); s <- pm_solve_model(m); budget_relaxed <- FALSE
  if (s$status != "optimal") { attr(d, "budget") <- TRUE; m <- pm_build_model(data, sc, diagnose = d); s <- pm_solve_model(m); budget_relaxed <- TRUE }
  if (s$status != "optimal") return(data.frame(constraint = "(structural)", group = "structural", required = NA, shortfall = NA, share_unmet = NA, note = "infeasible even with all requirement shortfalls allowed: check prerequisites and gateways"))
  sv <- grep("^shortfall\\[", m$var$name)
  val <- s$x[sv]; nm <- sub("^shortfall\\[(.*)\\]$", "\\1", m$var$name[sv])
  rows <- match(nm, m$row$name)
  out <- data.frame(constraint = nm, group = m$row$group[rows], required = m$row$rhs[rows], shortfall = val,
                    share_unmet = ifelse(m$row$scale[rows] > 0, val / m$row$scale[rows], NA),
                    note = ifelse(budget_relaxed & m$row$group[rows] == "budget", "budget shortfall needed even with requirements relaxed", ""))
  out <- out[out$shortfall > 1e-6, , drop = FALSE]
  rownames(out) <- NULL
  out
}

# Binding constraints, slacks, and LP duals conditional on the integer decisions (integers fixed at the solution).
# These duals are NOT MILP shadow prices: they value a marginal change holding the selected portfolio fixed.
pm_constraint_report <- function(model, x, duals = TRUE, tol = 1e-6) {
  act <- pm_row_activity(model, x)
  slack <- ifelse(model$row$dir == "<=", model$row$rhs - act, act - model$row$rhs)
  rep <- data.frame(constraint = model$row$name, group = model$row$group, dir = model$row$dir, rhs = model$row$rhs,
                    activity = act, slack = slack, binding = abs(slack) <= tol * pmax(1, abs(model$row$rhs)))
  rep$lp_dual_fixed_integers <- NA_real_
  if (duals && nrow(rep)) {
    lb <- model$var$lb; ub <- model$var$ub; int <- model$var$type == "I"
    lb[int] <- x[int]; ub[int] <- x[int]
    lp <- try(pm_solve_model(model, lb = lb, ub = ub, types = rep("C", length(lb))), silent = TRUE)
    if (!inherits(lp, "try-error") && lp$status == "optimal" && length(lp$raw$auxiliary$dual) == nrow(rep)) rep$lp_dual_fixed_integers <- lp$raw$auxiliary$dual
  }
  rep
}

# Reporting LPs over the chain flows (e, y, x), with the chosen portfolio held fixed (integers, every tranche, interactions,
# compacts). Chain flows are otherwise only as large as the optimum needs. Three modes:
#   "report"   stage coverage as solved: floors and the coverage level m kept; every flow weighted equally.
#   "climate"  transition potential, scenario side: floors and m relaxed; flows weighted by avoided emissions per unit
#              (outcome_params deploy_avoided_mt_per_unit), so shared inputs go to the deployment that avoids most.
#   "baseline" the same rule with no new policy: every choice off, committed (forced) capacity on.
# Returns the solution vector, or NULL when the LP fails (callers report NA, never a silent zero-flow fallback).
# Gross transition potential (Mt) of the no-new-policy baseline for the model's climate disruption and year.
pm_transition_baseline <- function(model) {
  tp <- model$expr$transition
  if (is.null(tp) || !length(tp$vars)) return(0)
  xb <- pm_flow_max(model, numeric(length(model$obj)), "baseline")
  if (is.null(xb)) return(NA_real_)
  sum(tp$coefs * xb[tp$vars]) + tp$const
}

pm_flow_max <- function(model, x, mode = c("report", "climate", "baseline")) {
  mode <- match.arg(mode)
  fv <- model$flow_vars %||% integer(0)
  if (mode == "baseline") {
    x <- numeric(length(model$obj))
    x[model$Z$var] <- model$var$lb[model$Z$var]
    if (length(model$Cv)) x[model$Cv] <- model$var$lb[model$Cv]
  }
  if (!length(fv)) return(x)
  lb <- model$var$lb; ub <- model$var$ub
  pin <- unique(c(which(model$var$type == "I"), model$Z$var, model$W$var, model$Cv))
  lb[pin] <- x[pin]; ub[pin] <- x[pin]
  m2 <- model; m2$obj <- numeric(length(model$obj)); m2$maximize <- TRUE
  if (mode == "report") {
    m2$obj[fv] <- 1
    if (!is.na(model$mvar)) lb[model$mvar] <- max(0, x[model$mvar] - 1e-9)
  } else {
    # maximise transition potential itself (signed pm_tp_coef weights on deployment stages, as in the epsilon row),
    # with a 1e-6 tie-break that reports otherwise idle flows without moving shared inputs between stages
    m2$obj[fv] <- 1e-6
    for (scv in model$stage_cov) {
      a <- pm_tp_coef(model$data, scv$capability_id)
      if (!is.na(a)) { v <- intersect(scv$expr$vars, fv); m2$obj[v] <- a + 1e-6 }
    }
    if (!is.na(model$mvar)) lb[model$mvar] <- 0
    rq <- m2$row$requirement; m2$row$rhs[rq] <- ifelse(m2$row$dir[rq] == ">=", -1e12, 1e12)   # floors do not bind
  }
  lp <- try(pm_solve_model(m2, lb = lb, ub = ub, types = rep("C", length(lb))), silent = TRUE)
  if (inherits(lp, "try-error") || lp$status != "optimal") return(NULL)
  lp$x
}

# Extract portfolio, fiscal and outcome tables from a solution vector (x_cov: solution used for stage coverage).
pm_extract <- function(model, x, x_cov = x, x_clim = NULL, x_base = NULL) {
  Z <- model$Z; yrs <- model$years; iv <- model$data$interventions
  zval <- x[Z$var]
  on <- zval > 1e-6
  sel <- Z[on, , drop = FALSE]; sel$level <- zval[on]
  mt <- model$metrics
  per <- data.frame(id = Z$id, t = Z$t, level = zval)
  for (n in names(mt)) per[[n]] <- mt[[n]] * zval
  per <- per[on, , drop = FALSE]
  port <- if (nrow(per)) {
    a <- stats::aggregate(per[, c("level", names(mt))], list(intervention_id = per$id), sum)
    st <- stats::aggregate(per$t[sel$k == 1], list(intervention_id = per$id[sel$k == 1]), min)
    names(st)[2] <- "start_year"; a <- merge(st, a, by = "intervention_id")
    a$tranches_used <- a$level; a$level <- NULL
    a <- merge(a, iv[, c("intervention_id", "label", "capability_id", "instruments", "delivery", "partner_country", "institution",
                         "authority_status", "evidence_quality", "param_status")], by = "intervention_id")
    a$net_value_pv <- a$econ_pv - a$resource_pv - (model$scenario$mcpf %||% 0) * a$fiscal_pv
    a[order(a$start_year, a$intervention_id), ]
  } else data.frame(intervention_id = character(0))
  fy <- if (nrow(Z)) colSums(model$FY * zval) else rep(0, length(yrs))
  ccomp <- if (length(model$Cv)) x[model$Cv] else numeric(0)
  cfy <- if (length(ccomp)) colSums(matrix(pm_num0(model$compacts$coordination_fiscal_annual) * ccomp, ncol = 1) %*% matrix(1, 1, length(yrs))) else rep(0, length(yrs))
  fiscal_year <- data.frame(year = yrs, fiscal = fy + cfy, compact_coordination = cfy, budget = pm_budget(model$scenario))
  # fiscal by category, technology and instrument
  rows <- list()
  for (j in which(on)) {
    p <- model$prof[[Z$var[j]]]; bc <- p$fiscal_by_cat * zval[j]
    for (cc in colnames(bc)) if (any(bc[, cc] != 0)) rows[[length(rows) + 1]] <- data.frame(intervention_id = Z$id[j], capability_id = Z$capability_id[j], category = cc, year = yrs, amount = bc[, cc])
  }
  fiscal_cat <- if (length(rows)) do.call(rbind, rows) else data.frame(intervention_id = character(0), capability_id = character(0), category = character(0), year = numeric(0), amount = numeric(0))
  fiscal_cat <- fiscal_cat[fiscal_cat$amount != 0, , drop = FALSE]
  # capacity by capability and year (additional, before disruption survival)
  capy <- if (nrow(Z)) model$CY * zval else matrix(0, 0, length(yrs))
  capr <- list()
  for (cid in unique(model$data$capabilities$capability_id)) {
    ix <- Z$capability_id == cid
    add <- if (any(ix)) colSums(capy[ix, , drop = FALSE]) else rep(0, length(yrs))
    ia <- model$interactions; W <- model$W
    for (p in which(ia$capability_id == cid)) for (yy in seq_along(yrs)) { src <- yy - W$lag[W$p == p][1]; if (src >= 1) add[yy] <- add[yy] + ia$d_capacity[p] * x[W$var[W$p == p & W$y == src]] }
    cr <- model$data$capabilities[model$data$capabilities$capability_id == cid, ]
    capr[[cid]] <- data.frame(capability_id = cid, year = yrs, additional_capacity = add, baseline_domestic = cr$baseline_domestic,
                              baseline_partner = cr$baseline_partner, baseline_adversary = cr$baseline_adversary, demand_target = cr$demand_target)
  }
  ev <- function(e) sum(e$coefs * x[e$vars])
  totals <- data.frame(
    net_value_pv = ev(model$expr$net_value), fiscal_pv = ev(model$expr$fiscal_pv), emissions_mt = ev(model$expr$emissions),
    afford_pv = ev(model$expr$afford_pv), jobs = ev(model$expr$jobs), competitive_capacity = ev(model$expr$competitive),
    exposure = sum(model$metrics$exposure * zval), fiscal_total_nominal = sum(fiscal_year$fiscal),
    partner_benefit_pv = sum(model$metrics$partner_benefit * zval), partner_fiscal_pv = sum(model$metrics$partner_fiscal * zval),
    n_interventions = length(unique(sel$id)), coverage_min = if (!is.na(model$mvar)) x[model$mvar] else NA,
    investment = sum(model$metrics$investment * zval), investment_private = sum(model$metrics$investment_private * zval)
  )
  interactions_on <- if (nrow(model$W)) {
    we <- model$W[model$W$y == length(yrs), , drop = FALSE]
    data.frame(interaction_id = model$interactions$interaction_id[we$p], type = model$interactions$type[we$p], active = x[we$var] > 0.5)
  } else data.frame(interaction_id = character(0), type = character(0), active = logical(0))
  compacts_on <- if (length(model$Cv)) data.frame(compact_id = model$compacts$compact_id, adopted = x[model$Cv] > 0.5) else data.frame(compact_id = character(0), adopted = logical(0))
  # trusted supply by stage under each disruption and resilience year (after chain material balance, if any)
  cov <- if (length(model$stage_cov)) do.call(rbind, lapply(model$stage_cov, function(sc) {
    at <- function(xx) if (is.null(xx)) NA_real_ else sum(sc$expr$coefs * xx[sc$expr$vars]) + sc$expr$const
    v <- at(if (is.null(x_cov)) x else x_cov)
    data.frame(capability_id = sc$capability_id, disruption = sc$disruption, year = sc$year, trusted_supply = v, demand = sc$demand,
               coverage = if (sc$demand > 0) v / sc$demand else NA, climate_supply = at(x_clim), baseline_supply = at(x_base))
  })) else data.frame(capability_id = character(0), disruption = character(0), year = numeric(0), trusted_supply = numeric(0), demand = numeric(0), coverage = numeric(0), climate_supply = numeric(0), baseline_supply = numeric(0))
  rownames(cov) <- NULL
  list(portfolio = port, fiscal_by_year = fiscal_year, fiscal_by_category = fiscal_cat, capacity = do.call(rbind, capr),
       totals = totals, interactions = interactions_on, compacts = compacts_on, eligibility = model$eligibility, coverage = cov)
}

# Exhaustive enumeration for tiny instances (validation only): every start-year choice (or none) per eligible
# intervention, base tranches only, evaluated by feasibility of the model's own rows. Returns best objective.
pm_enumerate <- function(model) {
  X <- model$X; ids <- unique(X$id)
  stopifnot(all(model$Z$k == 1), nrow(model$W) == 0, length(model$Cv) == 0, is.na(model$mvar))
  opts <- lapply(ids, function(id) c(0L, X$var[X$id == id]))
  n_comb <- prod(lengths(opts)); stopifnot(n_comb <= 2e5)
  best <- if (model$maximize) -Inf else Inf; best_x <- NULL
  grid <- expand.grid(opts, KEEP.OUT.ATTRS = FALSE)
  for (g in seq_len(nrow(grid))) {
    x <- numeric(nrow(model$var)); on <- unlist(grid[g, ]); on <- on[on > 0]; x[on] <- 1
    act <- pm_row_activity(model, x)
    ok <- all(ifelse(model$row$dir == "<=", act <= model$row$rhs + 1e-7, ifelse(model$row$dir == ">=", act >= model$row$rhs - 1e-7, abs(act - model$row$rhs) < 1e-7)))
    if (!ok) next
    val <- sum(model$obj * x)
    if ((model$maximize && val > best + 1e-9) || (!model$maximize && val < best - 1e-9)) { best <- val; best_x <- x }
  }
  list(objective = best, x = best_x, feasible = is.finite(best))
}
