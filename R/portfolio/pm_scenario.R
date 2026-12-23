# Portfolio allocation model: scenario composition, eligibility and intervention profiles (pure; no IO).

pm_default_scenario <- function() {
  list(
    label = "default",
    horizon = list(start = 2027, end = 2036, last_start = 2032),
    discount_rate = 0.03,
    mcpf = 0.2,
    fiscal = list(budget = 1000, allow_discontinue = FALSE, exposure_cap = NA, count_tariff_revenue = FALSE),
    institutional = list(env = "existing"),
    international = list(allowed_delivery = c("domestic", "stockpile", "sourcing", "partner", "joint"),
                         min_credibility = 0, compacts = list()),
    economic = list(capex_mult = 1, price_floor_mult = 1, learning_mult = 1, demand_mult = 1, delay_years = 0),
    security = list(disruptions = character(0), resilience_years = numeric(0), floors = list(default = 0)),
    objective = list(type = "max_net_value", weights = list(), epsilon = list()),
    overrides = list()
  )
}

pm_merge <- function(a, b) {
  if (is.list(b) && !length(b)) return(a)
  if (!is.list(a) || !is.list(b) || is.null(names(b))) return(b)
  for (n in names(b)) a[[n]] <- if (n %in% names(a) && is.list(a[[n]]) && is.list(b[[n]]) && !is.null(names(b[[n]]))) pm_merge(a[[n]], b[[n]]) else b[[n]]
  a
}

# Compose a named combined scenario from config: defaults <- base <- one preset per dimension <- scenario's own fields.
pm_compose_scenario <- function(cfg, name) {
  sc <- cfg$scenarios[[name]]
  if (is.null(sc)) stop("Unknown scenario: ", name)
  out <- pm_merge(pm_default_scenario(), cfg$base %||% list())
  for (dim in c("fiscal", "institutional", "international", "economic", "security")) {
    preset <- sc[[dim]]
    if (is.character(preset)) {
      p <- cfg$dimensions[[dim]][[preset]]
      if (is.null(p)) stop("Scenario ", name, ": unknown ", dim, " preset ", preset)
      out[[dim]] <- pm_merge(out[[dim]], p)
      out[[paste0(dim, "_preset")]] <- preset
    } else if (is.list(preset)) out[[dim]] <- pm_merge(out[[dim]], preset)
  }
  rest <- sc[setdiff(names(sc), c("fiscal", "institutional", "international", "economic", "security"))]
  out <- pm_merge(out, rest)
  out$label <- name
  out
}

`%||%` <- function(a, b) if (is.null(a)) b else a

pm_years <- function(sc) seq(sc$horizon$start, sc$horizon$end)

# Annual budget vector over the horizon (scalar or per-year list).
pm_budget <- function(sc) {
  y <- pm_years(sc); b <- unlist(sc$fiscal$budget)
  if (length(b) == 1) rep(b, length(y)) else { stopifnot(length(b) == length(y)); as.numeric(b) }
}

pm_floor <- function(sc, cap_id) {
  f <- sc$security$floors
  as.numeric(f[[cap_id]] %||% f$default %||% 0)
}

# Apply scenario parameter overrides (sensitivity runs): list of list(table, id, column, value|mult).
pm_apply_overrides <- function(data, sc) {
  for (o in sc$overrides) {
    d <- data[[o$table]]; key <- names(d)[1]
    rows <- if (identical(o$id, "*")) seq_len(nrow(d)) else which(d[[key]] %in% unlist(o$id))
    old <- d[[o$column]][rows]
    if (!is.null(o$value)) d[[o$column]][rows] <- o$value
    if (!is.null(o$mult)) d[[o$column]][rows] <- d[[o$column]][rows] * o$mult
    # Benefits are stated for the additional outcome at the central additionality, so they move with it.
    if (o$table == "interventions" && o$column == "additionality") {
      ratio <- ifelse(old > 0, d$additionality[rows] / old, 0)
      for (cc in c("econ_benefit_pv", "resource_cost_pv", "emissions_mt", "jobs", "afford_pv")) d[[cc]][rows] <- d[[cc]][rows] * ratio
    }
    data[[o$table]] <- d
  }
  data
}

# Eligibility of every intervention in a scenario, with the reason when excluded.
pm_eligibility <- function(data, sc) {
  iv <- data$interventions
  env_rank <- match(sc$institutional$env, pm_env_levels)
  allowed <- unlist(sc$international$allowed_delivery)
  comp <- sc$international$compacts %||% list()
  compact_members <- list()
  for (k in seq_len(nrow(data$compacts))) compact_members[[data$compacts$compact_id[k]]] <- pm_split(data$compacts$members[k])
  reason <- rep("", nrow(iv))
  set <- function(i, msg) if (!nzchar(reason[i])) reason[i] <<- msg
  core <- c("earliest_start", "lead_time_years", "life_years", "gross_capacity", "additionality")
  for (i in seq_len(nrow(iv))) {
    r <- iv[i, ]
    if (any(is.na(unlist(r[core])))) set(i, "missing core parameters (data gap)")
    if (r$action == "discontinue" && !isTRUE(sc$fiscal$allow_discontinue)) set(i, "baseline reallocation not allowed in this fiscal scenario")
    if (match(r$authority_status, pm_env_levels) > env_rank) set(i, paste0("needs ", r$authority_status, " institutional reform"))
    if (isTRUE(sc$institutional$enforce_end_dates) && r$authority_status == "existing" && isTRUE(r$authority_ends < max(r$earliest_start, sc$horizon$start)))
      set(i, sprintf("the legal power ends in %d, before the first possible start", as.integer(r$authority_ends)))
    if (!r$delivery %in% c(allowed, "baseline")) set(i, paste0("delivery mode '", r$delivery, "' not allowed in this international scenario"))
    if (r$delivery %in% c("partner", "joint")) {
      if (!is.na(r$partner_credibility) && r$partner_credibility < (sc$international$min_credibility %||% 0)) set(i, "partner commitment below credibility threshold")
      pnet <- (r$partner_benefit_pv %||% 0) - (r$partner_fiscal_pv %||% 0)
      if (!is.na(r$partner_outside_pv) && !is.na(pnet) && pnet < r$partner_outside_pv) set(i, "partner worse off than its outside option")
    }
    if (r$delivery == "joint") {
      in_c <- names(compact_members)[vapply(compact_members, function(m) r$intervention_id %in% m, logical(1))]
      if (!length(in_c) || all(vapply(in_c, function(cn) identical(comp[[cn]] %||% "off", "off"), logical(1)))) set(i, "joint delivery needs an active compact")
    }
  }
  data.frame(intervention_id = iv$intervention_id, eligible = !nzchar(reason), reason = reason)
}

pm_num0 <- function(x) ifelse(is.na(x), 0, x)

# Institutional feasibility of each intervention in each environment (authority only; ignores numbers).
pm_institutional_table <- function(data) {
  iv <- data$interventions
  do.call(rbind, lapply(pm_env_levels, function(env) data.frame(
    intervention_id = iv$intervention_id, institution = iv$institution, authority = iv$authority, authority_status = iv$authority_status,
    env = env, feasible = match(iv$authority_status, pm_env_levels) <= match(env, pm_env_levels))))
}

# Optional per-tranche cost multipliers ("1;0.93;0.89;..."): with learning-by-doing the k-th plant of a programme costs
# less than the first. Missing or blank -> 1. Values past the end of the list repeat the last one.
pm_tranche_cost_mult <- function(r, k) {
  v <- if ("tranche_cost_mult" %in% names(r)) r$tranche_cost_mult else ""
  if (is.null(v) || is.na(v) || !nzchar(v)) return(1)
  m <- as.numeric(strsplit(v, ";", fixed = TRUE)[[1]])
  m[min(k, length(m))]
}

# Generic per-tranche multiplier list ("1;0.92;0.88"); 1 when empty.
pm_tranche_mult <- function(v, k) {
  if (is.null(v) || length(v) == 0 || is.na(v) || !nzchar(v)) return(1)
  m <- as.numeric(strsplit(v, ";", fixed = TRUE)[[1]])
  m[min(k, length(m))]
}

pm_has_learning <- function(r) {
  v <- if ("tranche_cost_mult" %in% names(r)) r$tranche_cost_mult else ""
  !is.null(v) && !is.na(v) && nzchar(v)
}

# Row values for a decision in year t: by_start (optional, written by pm_by_start) holds "year:field*ratio,field=value;..." and the
# latest entry at or before t applies. Jobs and production emissions follow expected additional capacity.
pm_row_at <- function(r, t) {
  v <- r$by_start; if (is.null(v) || is.na(v) || !nzchar(v)) return(r)
  e <- strsplit(strsplit(v, ";", fixed = TRUE)[[1]], ":", fixed = TRUE); y <- as.numeric(vapply(e, `[`, "", 1))
  if (!any(y <= t)) return(r)
  g0 <- r$gross_capacity * r$additionality
  for (x in strsplit(e[[max(which(y <= t))]][2], ",", fixed = TRUE)[[1]]) {
    mult <- grepl("*", x, fixed = TRUE); kv <- strsplit(x, if (mult) "*" else "=", fixed = TRUE)[[1]]
    r[[kv[1]]] <- if (mult) r[[kv[1]]] * as.numeric(kv[2]) else as.numeric(kv[2])
  }
  m <- if (isTRUE(g0 > 0)) r$gross_capacity * r$additionality / g0 else 1
  r$jobs <- r$jobs * m; r$emissions_mt <- r$emissions_mt * m
  r
}

# Commissioning/qualification delay for new capacity: economic (cost-side) plus security (delayed qualification).
pm_delay <- function(sc) pm_num0(sc$economic$delay_years %||% 0) + pm_num0(sc$security$delay_years %||% 0)

# Profiles for intervention row r started in year t: capacity and budget-scored fiscal cost by year, fiscal cost by
# category, exposure, and lifetime metrics discounted to the horizon start. Tranche k scales benefits by decay^(k-1)
# while costs are unchanged (diminishing marginal returns to additional support).
pm_profile <- function(r, t, sc, k = 1) {
  r <- pm_row_at(r, t)
  years <- pm_years(sc); ec <- sc$economic
  n <- length(years)
  new_cap <- r$delivery %in% c("domestic", "partner", "joint")
  L <- max(0, pm_num0(r$lead_time_years) + if (new_cap) pm_delay(sc) else 0)
  R <- max(1, pm_num0(r$ramp_years)); life <- max(1, pm_num0(r$life_years))
  sup <- pm_num0(r$support_years)
  decay <- if (k > 1) (ifelse(is.na(r$tranche_decay), 1, r$tranche_decay))^(k - 1) else 1
  cm <- pm_tranche_cost_mult(r, k)                # learning: cost of the k-th plant relative to the first
  op_age <- years - t - L                       # years since operation start
  ramp <- ifelse(op_age < 0, 0, pmin(1, (op_age + 1) / R))
  ramp[op_age >= life] <- 0
  addl <- r$additionality
  cap <- r$gross_capacity * addl * ramp * decay * (if (r$action == "discontinue") -1 else 1)
  build <- years >= t & years < t + max(1, L)
  nb <- sum(years >= t & years < t + max(1, L))
  nb_full <- max(1, L)
  up <- c(
    grant = pm_num0(r$grant),
    equity_net = pm_num0(r$equity_gross) * (1 - pm_num0(r$equity_recovery_rate)),
    credit_subsidy = pm_num0(r$loan_face) * pm_num0(r$credit_subsidy_rate),
    guarantee_loss = pm_num0(r$guarantee_exposure) * pm_num0(r$expected_loss_rate)
  )
  supp_yr <- op_age >= 0 & op_age < sup
  pr <- ifelse(supp_yr, pmin(1, (op_age + 1) / R), 0)
  # tax expenditure (e.g. 45X) runs for tax_years when set (optional column), not for the whole support period
  ty <- suppressWarnings(as.numeric(r$tax_years %||% NA)); if (is.na(ty)) ty <- sup
  pr_tax <- ifelse(op_age >= 0 & op_age < ty, pmin(1, (op_age + 1) / R), 0)
  ann <- c(
    production_incentive = pm_num0(r$production_incentive_annual),
    price_floor = pm_num0(r$price_floor_expected_annual) * pm_num0(ec$price_floor_mult %||% 1),
    tax_expenditure = pm_num0(r$tax_expenditure_annual),
    procurement_incremental = pm_num0(r$procurement_incremental_annual)
  )
  adm <- ifelse(years >= t & (years < t + max(1, L) + max(sup, 0) | (sup == 0 & years < t + max(1, L))), pm_num0(r$admin_annual), 0)
  by_cat <- cbind(matrix(vapply(up, function(u) ifelse(build, u / nb_full, 0), numeric(n)), nrow = n, dimnames = list(NULL, names(up))),
                  matrix(vapply(names(ann), function(nm) ann[[nm]] * (if (nm == "tax_expenditure") pr_tax else pr), numeric(n)), nrow = n, dimnames = list(NULL, names(ann))))
  by_cat <- cbind(by_cat * cm, admin = adm)
  sgn <- if (r$action == "discontinue") -1 else 1
  by_cat <- by_cat * sgn
  fiscal <- rowSums(by_cat)
  tariff <- pm_num0(r$tariff_revenue_annual) * ifelse(years >= t, 1, 0)
  if (isTRUE(sc$fiscal$count_tariff_revenue)) fiscal <- fiscal - tariff
  dr <- sc$discount_rate
  disc <- (1 + dr)^-(years - years[1])
  delay_disc <- (1 + dr)^-(t - years[1])
  lm <- if (isTRUE(r$learning)) pm_num0(ec$learning_mult %||% 1) else 1
  mult <- decay * sgn * delay_disc
  exposure <- pm_num0(r$loan_face) + pm_num0(r$guarantee_exposure) + pm_num0(r$equity_gross) + pm_num0(r$price_floor_tail_annual) * sup
  list(
    capacity = cap, fiscal = fiscal, fiscal_by_cat = by_cat, tariff = tariff * sgn,
    # budget-scored spending: fiscal minus categories the scenario keeps off the budget (e.g. uncapped 45X entitlement)
    budget_fiscal = fiscal - rowSums(by_cat[, intersect(colnames(by_cat), unlist(sc$fiscal$budget_excludes)), drop = FALSE]),
    fiscal_pv = sum(fiscal * disc),
    exposure = exposure * decay * cm * sgn,            # each tranche is a further plant/programme step with its own financing
    econ_pv = pm_num0(r$econ_benefit_pv) * lm * mult,
    resource_pv = pm_num0(r$resource_cost_pv) * pm_num0(ec$capex_mult %||% 1) * mult * cm,
    emissions = pm_num0(r$emissions_mt) * decay * sgn,
    jobs = pm_num0(r$jobs) * decay * sgn,
    investment = pm_num0(r$investment) * pm_tranche_mult(r$investment_mult, k) * decay * sgn,
    investment_private = pm_num0(r$investment_private) * pm_tranche_mult(r$investment_mult, k) * decay * sgn,
    afford_pv = pm_num0(r$afford_pv) * mult,
    competitive = r$gross_capacity * addl * (if (isTRUE(!is.na(r$competitive_by_tranche) & nzchar(r$competitive_by_tranche))) pm_tranche_mult(r$competitive_by_tranche, k) else pm_num0(r$competitive_share)) * lm * decay * sgn,
    partner_benefit = pm_num0(r$partner_benefit_pv) * decay,
    partner_fiscal = pm_num0(r$partner_fiscal_pv) * decay,
    active = years >= t & years < t + max(1, L) + life,
    operating = op_age >= 0 & op_age < life,
    start_year = t
  )
}
