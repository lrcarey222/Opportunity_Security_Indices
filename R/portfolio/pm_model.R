# Portfolio allocation model: MILP construction (pure; no IO). Formulation: docs/portfolio/PORTFOLIO_MODEL_SPEC.md s5.
#
# Decision variables
#   z[i,t,1] in {0,1}   start intervention i in year t (its base tranche)
#   z[i,t,k] in [0,1]   k >= 2: extra tranches of a scalable intervention, z[i,t,k] <= z[i,t,k-1], each with benefits
#                       (integer when tranche_cost_mult is set: plants are whole and built in order; when every plant costs the same,
#                       z[i,t,2] is an integer count of plants 2..K)
#                       scaled by decay^(k-1) at the same cost (piecewise-linear diminishing returns)
#   w[p,y]   in {0,1}   both interventions of interaction p have started by year y (linearised product)
#   c[m]     in {0,1}   compact m adopted (fixed by the international scenario: forced = 1, off = 0, optional free)
#   m        >= 0       minimum requirement coverage (max_resilience objective only)
#   s[r]     >= 0       shortfall on requirement row r (infeasibility diagnosis only; never in a normal solve)

pm_survival <- function(data, d, cap_id, class, partner = "") {
  ds <- data$disruptions
  ds <- ds[ds$disruption_id == d & ds$capability_id %in% c(cap_id, "*"), , drop = FALSE]
  if (!nrow(ds)) return(1)
  keys <- c(if (nzchar(partner)) paste0(class, ":", partner), class)
  for (key in keys) {
    hit <- ds[ds$source_class == key, , drop = FALSE]
    if (nrow(hit)) {
      spec <- hit[hit$capability_id == cap_id, , drop = FALSE]
      return(if (nrow(spec)) spec$survival[1] else hit$survival[1])
    }
  }
  1
}

# Survival of the adversary's share of partners' inputs: the "embedded" row if the disruption has one, else the adversary's.
pm_embedded_survival <- function(data, d, cap_id) {
  ds <- data$disruptions
  if (any(ds$disruption_id == d & ds$source_class == "embedded" & ds$capability_id %in% c(cap_id, "*"))) pm_survival(data, d, cap_id, "embedded")
  else pm_survival(data, d, cap_id, "adversary")
}

pm_build_model <- function(data, sc, diagnose = FALSE) {
  data <- pm_apply_overrides(data, sc)
  years <- pm_years(sc); ny <- length(years)
  elig <- pm_eligibility(data, sc)
  iv <- data$interventions; capt <- data$capabilities
  # demand_mult: one number, or a list by capability with an optional default (stages growing at different rates)
  dmf <- function(cid) { x <- sc$economic$demand_mult %||% 1; if (is.list(x)) as.numeric(x[[cid]] %||% x$default %||% 1) else as.numeric(x) }
  demand <- stats::setNames(capt$demand_target * ifelse(capt$demand_sensitive, vapply(capt$capability_id, dmf, numeric(1)), 1), capt$capability_id)

  # ---- variables ----
  vn <- character(); vt <- character(); vlb <- numeric(); vub <- numeric()
  addvar <- function(name, type, lb = 0, ub = 1) { vn <<- c(vn, name); vt <<- c(vt, type); vlb <<- c(vlb, lb); vub <<- c(vub, ub); length(vn) }
  zrows <- list(); prof <- list()
  last_start <- sc$horizon$last_start %||% sc$horizon$end
  for (i in which(elig$eligible)) {
    r <- iv[i, ]
    K <- max(1, ifelse(is.na(r$n_tranches), 1, r$n_tranches))
    # committed existing-policy capacity (instruments "existing_policy") is not a choice: one start at its earliest year, fixed on
    committed <- identical(r$instruments, "existing_policy")
    t0 <- max(years[1], r$earliest_start)
    # existing powers can lapse: no start after authority_ends when the scenario enforces end dates (committed plants are exempt)
    last_i <- if (!committed && isTRUE(sc$institutional$enforce_end_dates) && identical(r$authority_status, "existing") && isTRUE(!is.na(r$authority_ends))) min(last_start, r$authority_ends) else last_start
    for (t in if (committed) t0 else seq(t0, last_start)) {
      if (t > last_i && !committed) next
      base <- NA
      # identical whole plants (tranche_cost_mult "1", no decay): z[i,t,2] counts plants 2..K in one integer variable
      count <- K > 2 && identical(r$tranche_cost_mult, "1") && isTRUE(is.na(r$tranche_decay) || r$tranche_decay == 1)
      for (k in if (count) 1:2 else seq_len(K)) {
        # With learning (falling cost per plant) the programme is non-convex: plants are whole units built in order.
        v <- addvar(sprintf("z[%s,%d,%d]", r$intervention_id, t, k), if (k == 1 || pm_has_learning(r)) "I" else "C", lb = if (committed) 1 else 0, ub = if (count && k == 2) K - 1 else 1)
        if (k == 1) base <- v
        zrows[[length(zrows) + 1]] <- data.frame(var = v, i = i, id = r$intervention_id, t = t, k = k, base = base,
                                                 capability_id = r$capability_id, delivery = r$delivery,
                                                 partner = r$partner_country, institution = r$institution)
        prof[[v]] <- pm_profile(r, t, sc, k)
      }
    }
  }
  Z <- if (length(zrows)) do.call(rbind, zrows) else data.frame(var = integer(0), i = integer(0), id = character(0), t = numeric(0), k = integer(0), base = integer(0), capability_id = character(0), delivery = character(0), partner = character(0), institution = character(0))
  X <- Z[Z$k == 1, , drop = FALSE]
  getp <- function(field) vapply(Z$var, function(v) prof[[v]][[field]], numeric(1))
  FY <- if (nrow(Z)) t(vapply(Z$var, function(v) prof[[v]]$fiscal, numeric(ny))) else matrix(0, 0, ny)
  BY <- if (nrow(Z)) t(vapply(Z$var, function(v) prof[[v]]$budget_fiscal, numeric(ny))) else matrix(0, 0, ny)
  CY <- if (nrow(Z)) t(vapply(Z$var, function(v) prof[[v]]$capacity, numeric(ny))) else matrix(0, 0, ny)
  if (ny == 1 && nrow(Z)) { FY <- matrix(FY, ncol = 1); CY <- matrix(CY, ncol = 1); BY <- matrix(BY, ncol = 1) }
  sc_fiscal_pv <- getp("fiscal_pv"); sc_exposure <- getp("exposure"); sc_econ <- getp("econ_pv"); sc_res <- getp("resource_pv")
  sc_em <- getp("emissions"); sc_jobs <- getp("jobs"); sc_aff <- getp("afford_pv"); sc_comp <- getp("competitive")
  sc_pben <- getp("partner_benefit"); sc_pfis <- getp("partner_fiscal")
  sc_inv <- getp("investment"); sc_invp <- getp("investment_private")

  # interactions: both ends must have variables
  ia <- data$interactions
  ia <- ia[ia$a %in% X$id & ia$b %in% X$id, , drop = FALSE]
  W <- list()
  for (p in seq_len(nrow(ia))) {
    la <- max(iv$lead_time_years[iv$intervention_id %in% c(ia$a[p], ia$b[p])]) + pm_delay(sc)
    for (yy in seq_len(ny)) W[[length(W) + 1]] <- data.frame(var = addvar(sprintf("w[%s,%d]", ia$interaction_id[p], years[yy]), "I"), p = p, y = yy, lag = la)
  }
  W <- if (length(W)) do.call(rbind, W) else data.frame(var = integer(0), p = integer(0), y = integer(0), lag = numeric(0))

  # compacts
  comp <- data$compacts; cstat <- sc$international$compacts %||% list()
  Cv <- integer(0)
  for (m in seq_len(nrow(comp))) {
    st <- cstat[[comp$compact_id[m]]] %||% "off"
    Cv[m] <- addvar(sprintf("c[%s]", comp$compact_id[m]), "I", lb = if (st == "forced") 1 else 0, ub = if (st == "off") 0 else 1)
  }
  obj_type <- sc$objective$type %||% "max_net_value"
  mvar <- if (obj_type == "max_resilience") addvar("m", "C", 0, 10) else NA

  # ---- constraints ----
  ri <- integer(); ci <- integer(); vv <- numeric()
  rn <- character(); rg <- character(); rdir <- character(); rrhs <- numeric(); rreq <- logical(); rscale <- numeric()
  addrow <- function(name, group, vars, coefs, dir, rhs, req = FALSE, scale = 1) {
    k <- length(rn) + 1
    keep <- coefs != 0
    ri <<- c(ri, rep(k, sum(keep))); ci <<- c(ci, vars[keep]); vv <<- c(vv, coefs[keep])
    rn <<- c(rn, name); rg <<- c(rg, group); rdir <<- c(rdir, dir); rrhs <<- c(rrhs, rhs); rreq <<- c(rreq, req); rscale <<- c(rscale, max(scale, 1e-9))
  }
  # one start per intervention
  for (id in unique(X$id)) { v <- X$var[X$id == id]; addrow(paste0("one_start[", id, "]"), "one_start", v, rep(1, length(v)), "<=", 1) }
  # tranches
  # tranche k only after tranche k-1 (same intervention and start year): z[k] <= z[k-1]
  for (j in which(Z$k > 1)) {
    prev <- Z$var[Z$id == Z$id[j] & Z$t == Z$t[j] & Z$k == Z$k[j] - 1]
    addrow(sprintf("tranche[%s]", vn[Z$var[j]]), "tranche", c(Z$var[j], prev), c(1, -max(1, vub[Z$var[j]])), "<=", 0)   # a plant count needs the first plant
  }
  # second wave of a programme: starts only once the first wave's n-th plant is finished (its lead time, plus any delay), and
  # both waves together stay within the programme's plant limit
  fol <- if (is.null(iv$follows)) character(nrow(iv)) else iv$follows
  for (j in which(nzchar(fol[X$i]))) {
    r <- iv[X$i[j], ]; b <- iv[iv$intervention_id == r$follows, , drop = FALSE]
    lag <- if (nrow(b)) max(1, pm_num0(b$lead_time_years[1]) + pm_delay(sc)) else 0
    pre <- Z$var[Z$id == r$follows & Z$t <= X$t[j] - lag]   # plants of the first wave started early enough to be finished
    addrow(sprintf("follow_on[%s,%d]", r$intervention_id, X$t[j]), "prerequisite", c(pre, X$var[j]), c(rep(1, length(pre)), -r$follows_min_plants), ">=", 0)
  }
  for (b in unique(fol[nzchar(fol)])) {
    v <- Z$var[Z$id == b | fol[Z$i] == b]
    if (length(v)) addrow(paste0("programme_plants[", b, "]"), "tranche", v, rep(1, length(v)), "<=", max(iv$follows_max_total[fol == b]))
  }
  # exclusive groups and shared projects
  grp <- list()
  for (j in seq_len(nrow(X))) {
    r <- iv[X$i[j], ]
    for (g in c(pm_split(r$exclusive_group), if (nzchar(r$project_id)) paste0("project:", r$project_id))) grp[[g]] <- c(grp[[g]], X$var[j])
  }
  for (g in names(grp)) if (length(unique(X$id[X$var %in% grp[[g]]])) > 1) addrow(paste0("exclusive[", g, "]"), "exclusive", grp[[g]], rep(1, length(grp[[g]])), "<=", 1)
  # prerequisites: start of i in t needs a start of any required j by t - lag
  pq <- data$prerequisites
  for (q in seq_len(nrow(pq))) {
    if (isTRUE(pq$baseline_satisfied[q])) next
    req <- pm_split(pq$requires_any[q]); lag <- pm_num0(pq$min_lag_years[q])
    for (j in which(X$id == pq$intervention_id[q])) {
      t <- X$t[j]; pre <- X$var[X$id %in% req & X$t <= t - lag]
      addrow(sprintf("prereq[%s,%d]", pq$intervention_id[q], t), "prerequisite", c(pre, X$var[j]), c(rep(1, length(pre)), -1), ">=", 0)
    }
  }
  # capacity expression helper: capability c, year index yy, survival per z
  cap_terms <- function(cid, yy, surv_fun) {
    zj <- which(Z$capability_id == cid & CY[, yy] != 0)
    vars <- Z$var[zj]; coefs <- CY[zj, yy] * vapply(zj, function(j) surv_fun(Z$delivery[j], Z$partner[j]), numeric(1))
    for (p in which(ia$capability_id == cid)) {
      wj <- W[W$p == p, , drop = FALSE]; src <- yy - wj$lag[1]
      if (src >= 1 && ia$d_capacity[p] != 0) {
        cls <- iv$delivery[iv$intervention_id == ia$a[p]][1]; pc <- iv$partner_country[iv$intervention_id == ia$a[p]][1]
        vars <- c(vars, wj$var[wj$y == src]); coefs <- c(coefs, ia$d_capacity[p] * surv_fun(cls, pc))
      }
    }
    list(vars = vars, coefs = coefs)
  }
  base_avail <- function(cid, surv_fun, classes = c("domestic", "partner", "adversary")) {
    cr <- capt[capt$capability_id == cid, ]
    # share-based baselines (supply defined as a share of demand) grow with demand; absolute ones stay fixed
    bm <- if (isTRUE(cr$baseline_scales_with_demand) && isTRUE(cr$demand_sensitive)) dmf(cid) else 1
    bm * (("domestic" %in% classes) * pm_num0(cr$baseline_domestic) * surv_fun("domestic", "") +
      ("partner" %in% classes) * pm_num0(cr$baseline_partner) * surv_fun("partner", "") +
      ("adversary" %in% classes) * pm_num0(cr$baseline_adversary) * surv_fun("adversary", ""))
  }
  # gateways: trusted capacity of a capability in the start year must reach a share of demand
  gw <- data$gateways
  trusted <- function(cls, pc) if (cls %in% c("adversary")) 0 else 1
  for (g in seq_len(nrow(gw))) for (j in which(X$id == gw$intervention_id[g])) {
    yy <- match(X$t[j], years); ct <- cap_terms(gw$capability_id[g], yy, trusted)
    base <- base_avail(gw$capability_id[g], trusted)
    addrow(sprintf("gateway[%s,%d]", gw$intervention_id[g], X$t[j]), "gateway", c(ct$vars, X$var[j]),
           c(ct$coefs, -gw$min_trusted_share[g] * demand[[gw$capability_id[g]]]), ">=", -base)
  }
  # budget
  bud <- pm_budget(sc)
  for (yy in seq_len(ny)) {
    vars <- Z$var; coefs <- BY[, yy]
    for (m in seq_len(nrow(comp))) { vars <- c(vars, Cv[m]); coefs <- c(coefs, pm_num0(comp$coordination_fiscal_annual[m])) }
    addrow(sprintf("budget[%d]", years[yy]), "budget", vars, coefs, "<=", bud[yy], scale = max(bud[yy], 1))
  }
  if (!is.null(sc$fiscal$exposure_cap) && !is.na(sc$fiscal$exposure_cap)) addrow("exposure_cap", "exposure", Z$var, sc_exposure, "<=", sc$fiscal$exposure_cap)
  # institutional delivery capacity
  inst <- data$institutions; inst <- inst[inst$env %in% c(sc$institutional$env, "*"), , drop = FALSE]
  for (q in seq_len(nrow(inst))) {
    xi <- X[X$institution == inst$institution_id[q], , drop = FALSE]
    if (!nrow(xi)) next
    for (yy in seq_len(ny)) {
      if (!is.na(inst$max_new_starts[q])) { v <- xi$var[xi$t == years[yy]]; if (length(v)) addrow(sprintf("inst_starts[%s,%d]", inst$institution_id[q], years[yy]), "institution", v, rep(1, length(v)), "<=", inst$max_new_starts[q]) }
      if (!is.na(inst$max_load[q])) {
        act <- vapply(xi$var, function(v) prof[[v]]$active[yy], logical(1))
        load <- pm_num0(iv$institution_load[xi$i])
        if (any(act & load > 0)) addrow(sprintf("inst_load[%s,%d]", inst$institution_id[q], years[yy]), "institution", xi$var[act], load[act], "<=", inst$max_load[q])
      }
    }
  }
  # shared resources (workforce, interconnection, ...): use while active, supply while operating
  ru <- data$resource_use; rs <- data$resources
  for (res in unique(rs$resource_id)) for (yy in seq_len(ny)) {
    av <- rs$available[rs$resource_id == res & rs$year <= years[yy]]
    if (!length(av)) next
    av <- av[length(av)]
    u <- ru[ru$resource_id == res, , drop = FALSE]
    vars <- integer(); coefs <- numeric()
    for (j in seq_len(nrow(X))) {
      hit <- u[u$intervention_id == X$id[j], , drop = FALSE]
      if (!nrow(hit)) next
      pr <- prof[[X$var[j]]]
      cf <- pm_num0(hit$use[1]) * pr$active[yy] - pm_num0(hit$supply[1]) * pr$operating[yy]
      if (cf != 0) { vars <- c(vars, X$var[j]); coefs <- c(coefs, cf) }
    }
    if (length(vars)) addrow(sprintf("resource[%s,%d]", res, years[yy]), "resource", vars, coefs, "<=", av, scale = max(av, 1))
  }
  # resilience requirements under each disruption scenario
  # Trusted supply of a stage under disruption d. Without chain links it is every surviving source. With chain links
  # (data$chain_links), domestic output e counts only what the trusted inputs can feed (material balance on each input's
  # trusted supply), and partner output y only what partners can make without the adversary's share of their inputs,
  # unless the US ships them trusted input (backfill x, drawn from the same pool). All of e, y, x are continuous.
  links <- data$chain_links %||% pm_empty_table("chain_links")
  dis <- unlist(sc$security$disruptions); if (!length(dis)) dis <- "normal"
  ryears <- unlist(sc$security$resilience_years); ryears <- ryears[ryears %in% years]
  res_caps <- capt$capability_id[vapply(capt$capability_id, function(c) pm_floor(sc, c) > 0, logical(1))]
  if (obj_type == "max_resilience") res_caps <- unique(c(res_caps, unlist(sc$objective$capabilities) %||% capt$capability_id[capt$demand_target > 0]))
  if (obj_type == "max_resilience" && !length(ryears)) ryears <- years[ny]
  par_cls <- c("partner", "sourcing", "joint")
  stage_cov <- list(); pool <- list(); flow_vars <- integer(0)
  only <- function(sf, keep) function(cls, pc) if (keep(cls)) sf(cls, pc) else 0
  stage_expr <- function(cid, d, yr) {
    key <- paste(cid, d, yr, sep = "|")
    if (!is.null(stage_cov[[key]])) return(stage_cov[[key]]$expr)
    yy <- match(yr, years)
    sf <- function(cls, pc) pm_survival(data, d, cid, cls, pc)
    lk <- links[links$downstream == cid, , drop = FALSE]
    if (!nrow(lk)) {
      ct <- cap_terms(cid, yy, sf)
      e <- list(vars = ct$vars, coefs = ct$coefs, const = base_avail(cid, sf))
    } else {
      dom <- cap_terms(cid, yy, only(sf, function(cls) cls == "domestic"))
      par <- cap_terms(cid, yy, only(sf, function(cls) cls %in% par_cls))
      dirc <- cap_terms(cid, yy, only(sf, function(cls) !cls %in% c("domestic", par_cls)))
      bdom <- base_avail(cid, sf, "domestic"); bpar <- base_avail(cid, sf, "partner"); bdir <- base_avail(cid, sf, "adversary")
      ev <- addvar(sprintf("e[%s,%s,%d]", cid, d, yr), "C", 0, Inf); yv <- addvar(sprintf("y[%s,%s,%d]", cid, d, yr), "C", 0, Inf)
      flow_vars <<- c(flow_vars, ev, yv)
      addrow(sprintf("chain_dom[%s,%s,%d]", cid, d, yr), "chain", c(ev, dom$vars), c(1, -dom$coefs), "<=", bdom)
      addrow(sprintf("chain_par[%s,%s,%d]", cid, d, yr), "chain", c(yv, par$vars), c(1, -par$coefs), "<=", bpar)
      for (q in seq_len(nrow(lk))) {
        u <- lk$input[q]; a <- lk$intensity[q]
        stage_expr(u, d, yr)   # make sure the input's pool exists
        pool[[paste(u, d, yr, sep = "|")]] <<- rbind(pool[[paste(u, d, yr, sep = "|")]], data.frame(var = ev, coef = a))
        # the adversary's share of partners' input is lost to the extent the adversary is cut off for that input
        # source_class "embedded" sets this separately (e.g. 1 when China cuts off the US only and partners keep their inputs)
        sh <- pm_num0(lk$partner_china_share[q]) * (1 - pm_embedded_survival(data, d, u))
        if (sh > 0) {
          xv <- addvar(sprintf("x[%s,%s,%s,%d]", cid, u, d, yr), "C", 0, Inf)
          pool[[paste(u, d, yr, sep = "|")]] <<- rbind(pool[[paste(u, d, yr, sep = "|")]], data.frame(var = xv, coef = 1))
          addrow(sprintf("chain_embedded[%s,%s,%s,%d]", cid, u, d, yr), "chain", c(yv, xv, par$vars), c(a, -1, -a * (1 - sh) * par$coefs), "<=", a * (1 - sh) * bpar)
        }
      }
      e <- list(vars = c(ev, yv, dirc$vars), coefs = c(1, 1, dirc$coefs), const = bdir)
    }
    stage_cov[[key]] <<- list(capability_id = cid, disruption = d, year = yr, expr = e, demand = demand[[cid]])
    e
  }
  for (cid in res_caps) for (d in dis) for (yr in ryears) {
    e <- stage_expr(cid, d, yr); D <- demand[[cid]]; f <- pm_floor(sc, cid)
    if (f > 0) addrow(sprintf("resilience[%s,%s,%d]", cid, d, yr), "resilience", e$vars, e$coefs, ">=", f * D - e$const, req = TRUE, scale = D)
    if (!is.na(mvar) && D > 0) addrow(sprintf("coverage[%s,%s,%d]", cid, d, yr), "coverage", c(e$vars, mvar), c(e$coefs, -D), ">=", -e$const)
  }
  # stages with a deployment-emissions value (outcome_params) are always tracked, whatever the scenario floors, so transition
  # potential is comparable across scenarios; tracking adds chain flows and balances but no requirement
  op <- data$outcome_params
  dcaps <- if (!is.null(op) && nrow(op)) intersect(op$capability_id[op$key == "deploy_avoided_mt_per_unit"], capt$capability_id) else character(0)
  for (cid in dcaps) for (d in dis) for (yr in ryears) stage_expr(cid, d, yr)
  # climate term: gross transition potential (Mt) of trusted supply in one disruption and year, default the first listed
  # disruption and the last resilience year. Net potential = this minus the no-new-policy baseline (pm_run adds it to the
  # epsilon row). Weights are pm_tp_coef(), signed, exactly as in the reporting LPs and transition_potential_mt.
  tp_d <- sc$objective$climate_disruption %||% dis[1]
  tp_y <- as.integer(sc$objective$climate_year %||% (if (length(ryears)) max(ryears) else NA))
  tpv <- list(vars = integer(0), coefs = numeric(0), const = 0, disruption = tp_d, year = tp_y)
  if (length(dcaps) && tp_d %in% dis && isTRUE(tp_y %in% ryears)) for (cid in dcaps) {
    k <- pm_tp_coef(data, cid, tp_y); if (is.na(k) || k == 0) next
    e <- stage_expr(cid, tp_d, tp_y)
    tpv$vars <- c(tpv$vars, e$vars); tpv$coefs <- c(tpv$coefs, k * e$coefs); tpv$const <- tpv$const + k * e$const
  }
  # EV assembly value kept (docs/portfolio/EV_ASSEMBLY_DESIGN.md): value-weighted trusted cells up to demand, in the climate
  # disruption and year. Built whenever the dataset has vehicles_k_per_unit outcome_params (continuous kept variables with no
  # cost, so the optimum is unchanged unless the objective or an epsilon row uses them); pm_flow_max "vehicle" reports from it.
  # value lost = vvv$at_risk - value kept; vehicles lost = vvv$vehicles_at_risk - sum(vvv$veh x kept).
  vvv <- list(vars = integer(0), coefs = numeric(0), veh = numeric(0), const = 0, at_risk = 0, vehicles_at_risk = 0, disruption = tp_d, year = tp_y)
  eps0 <- sc$objective$epsilon %||% list()
  v_used <- !is.null(eps0$vehicle_loss_max) || !is.null(eps0$vehicle_loss_max_share) || (obj_type == "weighted" && !is.null(sc$objective$weights$vehicle_value))
  if (tp_d %in% dis && isTRUE(tp_y %in% ryears)) for (cid in capt$capability_id) {
    k <- pm_vehicle_coef(data, cid, tp_y); if (is.na(k[["value"]]) || k[["value"]] == 0) next
    e <- stage_expr(cid, tp_d, tp_y); D <- demand[[cid]]
    kv <- addvar(sprintf("vkept[%s,%s,%d]", cid, tp_d, tp_y), "C", 0, D)   # cells reaching vehicle lines count up to demand only
    addrow(sprintf("vehicle_cap[%s,%s,%d]", cid, tp_d, tp_y), "chain", c(kv, e$vars), c(1, -e$coefs), "<=", e$const)
    vvv$vars <- c(vvv$vars, kv); vvv$coefs <- c(vvv$coefs, k[["value"]]); vvv$veh <- c(vvv$veh, k[["vehicles"]])
    vvv$at_risk <- vvv$at_risk + k[["value"]] * D; vvv$vehicles_at_risk <- vvv$vehicles_at_risk + k[["vehicles"]] * D
  }
  # expected-value weight by period (objective$vehicle_periods: list of year, share): value kept is measured in each period's own
  # test year, so a purchase that has lapsed by then earns nothing for that period. Later years use the climate year's demand
  # and vehicle coefficients. Without periods the whole weight sits on the climate year.
  vper <- if (obj_type == "weighted" && !is.null(sc$objective$weights$vehicle_value)) sc$objective$vehicle_periods else NULL
  vpl <- list(); reported <- names(stage_cov)
  for (pq in vper) {
    y <- as.integer(pq$year); if (!y %in% years) stop("vehicle_periods year outside the horizon: ", y)
    if (y == tp_y) { vpl[[length(vpl) + 1]] <- list(vars = vvv$vars, coefs = vvv$coefs * as.numeric(pq$share)); next }
    for (cid in capt$capability_id) {
      k <- pm_vehicle_coef(data, cid, tp_y); if (is.na(k[["value"]]) || k[["value"]] == 0) next
      e <- stage_expr(cid, tp_d, y)
      kv <- addvar(sprintf("vkept[%s,%s,%d]", cid, tp_d, y), "C", 0, demand[[cid]])
      addrow(sprintf("vehicle_cap[%s,%s,%d]", cid, tp_d, y), "chain", c(kv, e$vars), c(1, -e$coefs), "<=", e$const)
      vpl[[length(vpl) + 1]] <- list(vars = kv, coefs = k[["value"]] * as.numeric(pq$share))
    }
  }
  if (v_used && !length(vvv$vars)) stop("the vehicle value term needs vehicles_k_per_unit_<year> outcome_params and the climate disruption/year among the scenario's disruptions and resilience years")
  # material balance: what domestic makers and backfill draw from an input cannot exceed the input's trusted supply
  for (key in names(pool)) {
    pl <- pool[[key]]; e <- stage_cov[[key]]$expr
    addrow(sprintf("chain_pool[%s]", key), "chain", c(pl$var, e$vars), c(pl$coef, -e$coefs), "<=", e$const)
  }
  # compacts: forced membership, joint-delivery gating, partner participation
  for (m in seq_len(nrow(comp))) {
    mem <- pm_split(comp$members[m])
    for (id in mem) {
      v <- X$var[X$id == id]
      addrow(sprintf("compact_member[%s,%s]", comp$compact_id[m], id), "compact", c(v, Cv[m]), c(rep(1, length(v)), -1), ">=", 0, req = TRUE)
    }
    zp <- which(Z$id %in% mem & Z$delivery %in% c("partner", "joint"))
    addrow(sprintf("participation[%s]", comp$compact_id[m]), "participation", c(Z$var[zp], Cv[m]),
           c(sc_pben[zp] - sc_pfis[zp], -pm_num0(comp$partner_outside_pv[m])), ">=", 0, req = TRUE, scale = max(pm_num0(comp$partner_outside_pv[m]), 1))
  }
  for (id in unique(X$id[X$delivery == "joint"])) {
    cs <- which(vapply(seq_len(nrow(comp)), function(m) id %in% pm_split(comp$members[m]), logical(1)))
    v <- X$var[X$id == id]
    addrow(sprintf("joint_needs_compact[%s]", id), "compact", c(v, Cv[cs]), c(rep(1, length(v)), rep(-1, length(cs))), "<=", 0)
  }
  # interactions: w = AND(active_a, active_b) by year
  for (j in seq_len(nrow(W))) {
    p <- W$p[j]; yy <- W$y[j]
    va <- X$var[X$id == ia$a[p] & X$t <= years[yy]]; vb <- X$var[X$id == ia$b[p] & X$t <= years[yy]]
    addrow(sprintf("and_a[%s,%d]", ia$interaction_id[p], years[yy]), "interaction", c(W$var[j], va), c(1, rep(-1, length(va))), "<=", 0)
    addrow(sprintf("and_b[%s,%d]", ia$interaction_id[p], years[yy]), "interaction", c(W$var[j], vb), c(1, rep(-1, length(vb))), "<=", 0)
    addrow(sprintf("and_ab[%s,%d]", ia$interaction_id[p], years[yy]), "interaction", c(W$var[j], va, vb), c(1, rep(-1, length(va) + length(vb))), ">=", -1)
  }
  # lifetime metric expressions (z, w at horizon end, compacts)
  wend <- W[W$y == ny, , drop = FALSE]
  metric <- function(zcoef, wfield) {
    list(vars = c(Z$var, wend$var), coefs = c(zcoef, if (nrow(wend)) pm_num0(ia[[wfield]][wend$p]) else numeric(0)))
  }
  netv <- metric(sc_econ - sc_res - (sc$mcpf %||% 0) * sc_fiscal_pv, "d_econ_pv")
  netv$vars <- c(netv$vars, Cv); netv$coefs <- c(netv$coefs, -pm_num0(comp$coordination_cost_pv))
  disc <- (1 + sc$discount_rate)^-(years - years[1])
  cfis <- vapply(seq_len(nrow(comp)), function(m) sum(pm_num0(comp$coordination_fiscal_annual[m]) * disc), numeric(1))
  fisv <- list(vars = c(Z$var, Cv), coefs = c(sc_fiscal_pv, cfis))
  emv <- metric(sc_em, "d_emissions"); affv <- metric(sc_aff, "d_afford_pv")
  jobv <- list(vars = Z$var, coefs = sc_jobs); compv <- list(vars = Z$var, coefs = sc_comp)
  eps <- sc$objective$epsilon %||% list()
  if (!is.null(eps$net_value_min)) addrow("eps_net_value_min", "epsilon", netv$vars, netv$coefs, ">=", eps$net_value_min, req = TRUE, scale = abs(eps$net_value_min) + 1)
  if (!is.null(eps$fiscal_pv_max)) addrow("eps_fiscal_pv_max", "epsilon", fisv$vars, fisv$coefs, "<=", eps$fiscal_pv_max, scale = abs(eps$fiscal_pv_max) + 1)
  if (!is.null(eps$emissions_min)) addrow("eps_emissions_min", "epsilon", emv$vars, emv$coefs, ">=", eps$emissions_min, req = TRUE, scale = abs(eps$emissions_min) + 1)
  if (!is.null(eps$afford_max)) addrow("eps_afford_max", "epsilon", affv$vars, affv$coefs, "<=", eps$afford_max, req = TRUE, scale = abs(eps$afford_max) + 1)
  if (!is.null(eps$jobs_min)) addrow("eps_jobs_min", "epsilon", jobv$vars, jobv$coefs, ">=", eps$jobs_min, req = TRUE, scale = abs(eps$jobs_min) + 1)
  if (!is.null(eps$competitive_min)) addrow("eps_competitive_min", "epsilon", compv$vars, compv$coefs, ">=", eps$competitive_min, req = TRUE, scale = abs(eps$competitive_min) + 1)
  if (!is.null(eps$transition_min)) {   # net Mt over the no-new-policy baseline (transition_baseline_mt, set by pm_run)
    if (!length(tpv$vars)) stop("epsilon transition_min needs deploy_avoided_mt_per_unit outcome_params and the climate disruption/year among the scenario's disruptions and resilience years")
    tb <- as.numeric(eps$transition_baseline_mt %||% 0)
    addrow("eps_transition_min", "epsilon", tpv$vars, tpv$coefs, ">=", eps$transition_min + tb - tpv$const, req = TRUE, scale = abs(eps$transition_min) + 1)
  }
  # EV assembly value lost ($m, whole cutoff) <= max  <=>  value kept >= at_risk - max; _share is max as a share of at_risk
  vmax <- if (!is.null(eps$vehicle_loss_max_share)) eps$vehicle_loss_max_share * vvv$at_risk else eps$vehicle_loss_max
  if (!is.null(vmax))
    addrow("eps_vehicle_loss_max", "epsilon", vvv$vars, vvv$coefs, ">=", vvv$at_risk - vmax, req = TRUE, scale = abs(vmax) + 1)

  # ---- objective ----
  nv <- length(vn); obj <- numeric(nv); maximize <- TRUE
  acc <- function(e, w) { for (q in seq_along(e$vars)) obj[e$vars[q]] <<- obj[e$vars[q]] + w * e$coefs[q] }
  fscale <- max(1, sum(abs(sc_fiscal_pv)))
  if (obj_type == "max_net_value") { acc(netv, 1); acc(fisv, -1e-6) }
  else if (obj_type == "min_fiscal") { maximize <- FALSE; acc(fisv, 1); acc(netv, -1e-6) }
  else if (obj_type == "max_resilience") { obj[mvar] <- 1; acc(fisv, -1e-8) }   # tie-break: never buy capacity that adds no coverage (1e-8 per $m PV)
  else if (obj_type == "weighted") {
    wt <- sc$objective$weights; scl <- sc$objective$scales %||% list()
    s <- function(n) as.numeric(scl[[n]] %||% 1)
    if (!is.null(wt$net_value)) acc(netv, wt$net_value / s("net_value"))
    if (!is.null(wt$emissions)) acc(emv, wt$emissions / s("emissions"))
    if (!is.null(wt$jobs)) acc(jobv, wt$jobs / s("jobs"))
    if (!is.null(wt$affordability)) acc(affv, -wt$affordability / s("affordability"))
    if (!is.null(wt$competitive)) acc(compv, wt$competitive / s("competitive"))
    if (!is.null(wt$fiscal)) acc(fisv, -wt$fiscal / s("fiscal"))
    if (!is.null(wt$transition)) acc(tpv, wt$transition / s("transition"))
    if (!is.null(wt$vehicle_value)) for (e in if (length(vpl)) vpl else list(vvv)) acc(e, wt$vehicle_value / s("vehicle_value"))   # $ of EV value kept per $ of the other terms
    acc(fisv, -1e-6)
  } else stop("Unknown objective type: ", obj_type)

  # ---- diagnosis: shortfall variables on requirement rows, minimise normalised shortfall ----
  if (diagnose) {
    obj[] <- 0; maximize <- FALSE
    for (q in which(rreq)) {
      s <- addvar(paste0("shortfall[", rn[q], "]"), "C", 0, Inf)
      ri <- c(ri, q); ci <- c(ci, s); vv <- c(vv, if (rdir[q] == ">=") 1 else -1)
      obj <- c(obj, 1 / rscale[q])
    }
    if (isTRUE(attr(diagnose, "budget"))) for (q in which(rg == "budget")) {
      s <- addvar(paste0("shortfall[", rn[q], "]"), "C", 0, Inf)
      ri <- c(ri, q); ci <- c(ci, s); vv <- c(vv, -1); obj <- c(obj, 1000 / rscale[q])
    }
  }
  nv <- length(vn)
  list(
    scenario = sc, data = data, years = years, eligibility = elig, Z = Z, X = X, W = W, interactions = ia, compacts = comp, Cv = Cv,
    prof = prof, FY = FY, CY = CY,
    metrics = list(fiscal_pv = sc_fiscal_pv, exposure = sc_exposure, econ_pv = sc_econ, resource_pv = sc_res, emissions = sc_em,
                   jobs = sc_jobs, afford_pv = sc_aff, competitive = sc_comp, partner_benefit = sc_pben, partner_fiscal = sc_pfis,
                   investment = sc_inv, investment_private = sc_invp),
    expr = list(net_value = netv, fiscal_pv = fisv, emissions = emv, afford_pv = affv, jobs = jobv, competitive = compv, transition = tpv, vehicle_value = vvv),
    var = data.frame(name = vn, type = vt, lb = vlb, ub = vub),
    row = data.frame(name = rn, group = rg, dir = rdir, rhs = rrhs, requirement = rreq, scale = rscale),
    A = list(i = ri, j = ci, v = vv, nrow = length(rn), ncol = nv), obj = obj, maximize = maximize, mvar = mvar, stage_cov = stage_cov, stage_reported = reported, flow_vars = flow_vars,
    diagnose = diagnose
  )
}
