# PAM battery memo, step 1: supported parameter variations of the battery chain, run on the corrected model
# (R/portfolio, scripts/61). Nothing here adds a relationship or an input: strategies are built by switching existing options
# on or off, stress tests by scripts/61 --override (dotted config paths), and every case is listed in cases() below.
# Writes docs/portfolio/pam_battery_memo/data/: strategies.csv, path.csv, stress.csv, leave_one_out.csv.
# Usage: Rscript scripts/pam_memo/01_runs.R --part=strategies|path|stress|loo [--workers=5]

repo_root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE); starts <- c(if (length(fa)) dirname(sub("^--file=", "", fa[1])), getwd())
  for (s in starts) { d <- normalizePath(s, winslash = "/", mustWork = FALSE); repeat { if (dir.exists(file.path(d, "R", "portfolio"))) return(d); if (dirname(d) == d) break; d <- dirname(d) } }
  stop("Cannot find the repo root.")
})
opt <- function(n, default) { a <- grep(paste0("^--", n, "="), commandArgs(TRUE), value = TRUE); if (length(a)) sub(paste0("^--", n, "="), "", a[1]) else default }
part <- opt("part", "strategies"); workers <- as.integer(opt("workers", "5"))
cfg_dir <- file.path(repo_root, "config", "portfolio"); rscript <- file.path(R.home("bin"), "Rscript")
out_dir <- file.path(repo_root, "docs", "portfolio", "pam_battery_memo", "data"); dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
for (f in sort(list.files(file.path(repo_root, "R", "portfolio"), "\\.R$", full.names = TRUE))) source(f)
bc <- yaml::read_yaml(file.path(cfg_dir, "pilot_us", "battery_chain.yml"))

load_ds <- function(name) {
  fs <- list.files(file.path(cfg_dir, name), "\\.csv$", full.names = TRUE)
  d <- stats::setNames(lapply(fs, function(f) utils::read.csv(f, colClasses = "character", na.strings = "", check.names = FALSE)), sub("\\.csv$", "", basename(fs)))
  list(data = pm_coerce(d[intersect(names(d), names(pm_schema()))]), cfg = yaml::read_yaml(file.path(cfg_dir, paste0("scenarios_", name, ".yml"))))
}
# one solve -> one row; a failed or infeasible solve keeps its status and the unmet share of the binding floor
one <- function(data, sc, extra) {
  r <- tryCatch(pm_run(data, sc, duals = FALSE), error = function(e) list(status = "error"))
  b <- c(extra, list(status = r$status, time_limited = isTRUE(r$time_limited)))
  num <- c("fiscal_pv", "coverage_min", "investment", "investment_private", "jobs", "resource_pv", "cov_nmc", "cov_lfp", "cov_graphite", "cov_cam_lfp",
           "us_cells_added_gwh", "ev_value_lost", "ev_value_lost_base", "tp_mt", "loan_face", "fiscal_loans", "fiscal_cfd", "fiscal_tax", "fiscal_other", "credit_change_pv")
  v <- as.list(stats::setNames(rep(NA_real_, length(num)), num)); v$selected <- ""; v$shortfall <- NA_real_
  if (identical(r$status, "optimal")) {
    tt <- r$results$totals; p <- r$results$portfolio; cv <- r$results$coverage; cv <- cv[cv$disruption == "ADV_CUTOFF" & cv$year == max(cv$year), ]
    g <- function(c) { x <- cv$coverage[cv$capability_id == c]; if (length(x)) x[1] else NA_real_ }
    o <- r$results$outcomes[1, ]; iv <- data$interventions; cr <- data$outcome_params
    cr <- cr$value[cr$key == "credit_change_pv_usd_m"]; v$credit_change_pv <- if (length(cr)) as.numeric(cr[1]) else 0
    v$fiscal_pv <- tt$fiscal_pv; v$coverage_min <- min(g("US_CELLS_NMC"), g("US_CELLS_LFP")); v$investment <- tt$investment; v$investment_private <- tt$investment_private
    v$jobs <- tt$jobs; v$resource_pv <- if (nrow(p)) sum(p$resource_pv) else 0
    v$cov_nmc <- g("US_CELLS_NMC"); v$cov_lfp <- g("US_CELLS_LFP"); v$cov_graphite <- g("US_GRAPHITE"); v$cov_cam_lfp <- g("US_CAM_LFP")
    pc <- p[p$fiscal_pv > 0, , drop = FALSE]
    i <- match(pc$intervention_id, iv$intervention_id)
    at <- lapply(seq_along(i), function(q) pm_row_at(iv[i[q], ], pc$start_year[q])); cap_at <- vapply(at, function(r) r$gross_capacity * r$additionality, numeric(1))
    v$us_cells_added_gwh <- sum(cap_at[grepl("^CELL.*_DOM_CFD(_[FU][0-9]+)?$", pc$intervention_id)] * pc$tranches_used[grepl("^CELL.*_DOM_CFD(_[FU][0-9]+)?$", pc$intervention_id)])
    v$loan_face <- sum(vapply(at, function(r) pm_num0(r$loan_face), numeric(1)) * pc$tranches_used)      # first-plant face value x plants (learning ignored)
    v$ev_value_lost <- o$ev_value_lost_usd_m; v$ev_value_lost_base <- o$ev_value_lost_baseline_usd_m; v$tp_mt <- o$transition_potential_mt
    fc <- r$results$fiscal_by_category; w <- (1 + sc$discount_rate)^-(fc$year - sc$horizon$start); s <- tapply(fc$amount * w, fc$category, sum)
    k <- function(n) sum(s[names(s) %in% n], na.rm = TRUE)
    v$fiscal_loans <- k("credit_subsidy"); v$fiscal_cfd <- k("procurement_incremental"); v$fiscal_tax <- k("tax_expenditure"); v$fiscal_other <- sum(s) - v$fiscal_loans - v$fiscal_cfd - v$fiscal_tax
    v$selected <- paste(sprintf("%s:%.2f", pc$intervention_id, pc$tranches_used), collapse = ";")
  } else if (!is.null(r$diagnosis) && nrow(r$diagnosis)) v$shortfall <- max(r$diagnosis$share_unmet, na.rm = TRUE)
  as.data.frame(c(b, v), stringsAsFactors = FALSE)
}
# a programme goes together with its second-wave rows (<id>_F<n>, <id>_U<n>)
with_waves <- function(ids, all) if (length(ids)) all[sub("_[FU][0-9]+$", "", all) %in% ids] else ids
drop_iv <- function(data, ids) { data$interventions <- data$interventions[!data$interventions$intervention_id %in% ids, ]; data }
is_committed <- function(id) grepl("_COMMITTED_", id)

# ---- strategies: which existing options are switched on (committed pipeline always stays) ----
strategy_ids <- function(iv) {
  id <- iv$intervention_id; cm <- is_committed(id)
  list(all = id,
       us_build = id[cm | iv$delivery == "domestic"],
       us_plus_stock = id[cm | iv$delivery %in% c("domestic", "stockpile")],
       allied_plus_stock = id[cm | iv$delivery %in% c("sourcing", "partner", "stockpile")])
}
jobs <- list()
if (part == "strategies") {
  for (s in c("all", "us_build", "us_plus_stock", "allied_plus_stock")) for (k in c("cap:250", "cap:500", "cap:1000", "cap:2000", "cap:50000", "floor:0.5", "floor:0.8"))
    jobs[[length(jobs) + 1]] <- list(kind = "strategy", strategy = s, target = k)
} else if (part == "path") {   # least-cost path: no annual cap, rising common floor on both cell types
  for (s in c("all", "us_plus_stock")) for (f in c(0.3, 0.4, 0.6, 0.7, 0.9, 0.95)) jobs[[length(jobs) + 1]] <- list(kind = "strategy", strategy = s, target = paste0("floor:", f))
} else if (part == "loo") {
  iv <- utils::read.csv(file.path(cfg_dir, "pilot_battery_chain", "interventions.csv"))
  for (sc in c("B500_2035", "CELLS80_2035")) for (g in c("NONE", "CAML_DOM_CFD", "CAML_ALLY_OFFTAKE", "CELLL_DOM_CFD", "CELLL_ALLY_OFFTAKE", "GRA_STOCKPILE", "GRA_ALLY", "GRA_DOM", "PCAM_DOM_CFD"))
    jobs[[length(jobs) + 1]] <- list(kind = "loo", scenario = sc, removed = g)
  jobs[[length(jobs) + 1]] <- list(kind = "loo", scenario = "EVVALUE_EXPECTED_2035", removed = "ALL_BUT_STOCKPILES")   # is a stockpile worth having on its own?
} else {
  P <- bc$plants; pl <- names(P); path <- function(p, f) sprintf("plants.%s.%s", p, f)
  setp <- function(f, fun, which = pl) stats::setNames(lapply(which, function(p) fun(P[[p]][[f]])), path(which, f))
  pk <- names(bc$packages); al <- bc$allied; cen <- bc$baseline$central
  credit <- function(share, cells, yrs) { o <- list(); for (k in pk) { o[[paste0("packages.", k, ".incentive_years")]] <- yrs; o[[paste0("packages.", k, ".credit_phase")]] <- list("2030" = 1)   # no phase-down
    if (grepl("cells", k)) o[[paste0("packages.", k, ".production_incentive")]] <- cells else o[[paste0("packages.", k, ".production_incentive_share_of_var_cost")]] <- share }; o }
  halfpar <- function() { o <- list(); for (s in names(cen)) for (y in names(cen[[s]]$par)) o[[sprintf("baseline.central.%s.par.%s", s, y)]] <- cen[[s]]$par[[y]] / 2
    o[["baseline.central.cells_nmc.par_share"]] <- cen$cells_nmc$par_share / 2
    for (a in names(al)) if (!is.null(al[[a]]$cap)) o[[sprintf("allied.%s.cap", a)]] <- al[[a]]$cap / 2; o }
  cc <- bc$partner_china_share[["1"]]
  cases <- list(
    central = list(), no_unsupported_followers = list(drop = "_U[0-9]+$"), demand_low = list(args = "--demand=low"), demand_high = list(args = "--demand=high"),
    pipeline_slips = list(args = "--pipeline=slip"), cutoff_3yr = list(args = "--disruption-years=3"),
    us_cost_up = list(ov = c(setp("capex", function(x) x * 1.25), setp("var_cost", function(x) x * 1.10))),
    us_cost_down = list(ov = c(setp("capex", function(x) x * 0.75), setp("var_cost", function(x) x * 0.90))),
    china_price_low = list(ov = c(setp("price", function(x) x * 0.8, c("cells_lfp_us", "cathode_lfp_us")))),
    china_price_high = list(ov = c(setp("price", function(x) x * 1.2, c("cells_lfp_us", "cathode_lfp_us")))),
    capital_cost_up = list(ov = c(setp("cost_of_equity", function(x) x + 0.03), setp("cost_of_debt", function(x) x + 0.02))),
    capital_cost_down = list(ov = c(setp("cost_of_equity", function(x) x - 0.03), setp("cost_of_debt", function(x) x - 0.02))),
    credit_45x_repealed = list(ov = credit(0, 0, 1)), credit_45x_ten_years = list(ov = credit(0.10, 35000000, 10)),
    allied_supply_half = list(ov = halfpar()),
    china_content_up = list(ov = stats::setNames(lapply(cc, function(x) min(1, x + 0.15)), paste0("partner_china_share.1.", names(cc)))),
    response_steep = list(ov = list(response.sigma = 0.05)), response_flat = list(ov = list(response.sigma = 0.2)),
    risk_premium_low = list(ov = list(response.risk_premium = 0.25)), risk_premium_high = list(ov = list(response.risk_premium = 0.75)),
    # US LFP cathode plants have no limit since 2026-12-28; until then one case (lfp_plant_caps_double) doubled both limits
    lfp_cell_plants_double = list(ov = list(programmes.CELLL_DOM_CFD.max_plants = 2 * bc$programmes$CELLL_DOM_CFD$max_plants)),
    lfp_cathode_plants_12 = list(ov = list(programmes.CAML_DOM_CFD.max_plants = 12)))
  jobs <- lapply(names(cases), function(n) c(list(kind = "stress", case = n), cases[[n]]))
}

job <- function(j) {
  if (j$kind == "strategy") {
    ds <- load_ds("pilot_battery_chain"); iv <- ds$data$interventions; keep <- strategy_ids(iv)[[j$strategy]]
    d <- drop_iv(ds$data, setdiff(iv$intervention_id, keep)); v <- as.numeric(sub(".*:", "", j$target))
    if (grepl("^cap", j$target)) { sc <- pm_compose_scenario(ds$cfg, "B500_2035"); sc$fiscal$budget <- v } else {
      sc <- pm_compose_scenario(ds$cfg, "CELLS80_2035"); sc <- pm_set_floors(sc, c("US_CELLS_NMC", "US_CELLS_LFP"), v) }
    return(one(d, sc, list(strategy = j$strategy, target = j$target)))
  }
  if (j$kind == "loo") {
    ds <- load_ds("pilot_battery_chain"); id <- ds$data$interventions$intervention_id
    rm <- switch(j$removed, NONE = character(0), ALL_BUT_STOCKPILES = id[!is_committed(id) & ds$data$interventions$delivery != "stockpile"], GRA_ALLY = grep("^GRA_ALLY", id, value = TRUE), GRA_DOM = grep("^GRA_(SYN|NAT)_", id, value = TRUE), with_waves(j$removed, id))
    return(one(drop_iv(ds$data, rm), pm_compose_scenario(ds$cfg, j$scenario), list(scenario = j$scenario, removed = j$removed)))
  }
  tag <- paste0("memo-", gsub("_", "-", j$case)); a <- c(shQuote(file.path(repo_root, "scripts", "61_build_portfolio_battery_chain.R")), j$args, paste0("--tag=", tag))
  if (length(j$ov)) { tf <- tempfile(fileext = ".yml"); yaml::write_yaml(lapply(j$ov, function(x) if (is.numeric(x)) as.numeric(x) else x), tf, precision = 15)
    tx <- readLines(tf); writeLines(sub("(: *)(-?[0-9]+)\\.0$", "\\1\\2.0", tx), tf); a <- c(a, paste0("--override=", normalizePath(tf, winslash = "/"))) }
  st <- system2(rscript, a, stdout = FALSE, stderr = FALSE)
  nm <- list.files(cfg_dir, paste0("^pilot_battery_chain.*_", tag, "$"))
  if (st != 0 || !length(nm)) return(data.frame(case = j$case, scenario = NA, status = "build_failed"))
  ds <- load_ds(nm[1]); if (length(j$drop)) ds$data <- drop_iv(ds$data, grep(j$drop, ds$data$interventions$intervention_id, value = TRUE))
  on.exit(unlink(c(file.path(cfg_dir, nm[1]), file.path(cfg_dir, paste0("scenarios_", nm[1], ".yml")),   # temporary dataset, rebuilt on demand
                   file.path(repo_root, "outputs", "portfolio", "pilot_us", "battery_chain", paste0("chain_packages_", nm[1], ".csv"))), recursive = TRUE))
  do.call(rbind, lapply(c("B0_2035", "B500_2035", "CELLS50_2035", "CELLS80_2035", "EVVALUE_EXPECTED_2035"), function(s) one(ds$data, pm_compose_scenario(ds$cfg, s), list(case = j$case, scenario = s))))
}
t0 <- Sys.time(); cl <- parallel::makePSOCKcluster(min(workers, length(jobs)))
parallel::clusterExport(cl, c("repo_root", "cfg_dir", "rscript", "load_ds", "one", "drop_iv", "with_waves", "is_committed", "strategy_ids", "job"))
invisible(parallel::clusterEvalQ(cl, for (f in sort(list.files(file.path(repo_root, "R", "portfolio"), "\\.R$", full.names = TRUE))) source(f)))
res <- parallel::parLapplyLB(cl, jobs, function(j) tryCatch(job(j), error = function(e) data.frame(status = paste("job error:", conditionMessage(e)))), chunk.size = 1)
parallel::stopCluster(cl)
cols <- unique(unlist(lapply(res, names))); out <- do.call(rbind, lapply(res, function(d) { for (c in setdiff(cols, names(d))) d[[c]] <- NA; d[, cols] }))
utils::write.csv(out, file.path(out_dir, c(strategies = "strategies.csv", path = "path.csv", stress = "stress.csv", loo = "leave_one_out.csv")[[part]]), row.names = FALSE, na = "")
cat(part, ":", nrow(out), "rows in", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), "min; statuses:", paste(names(table(out$status)), table(out$status), collapse = ", "), "\n")
