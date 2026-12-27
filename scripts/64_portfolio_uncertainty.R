# Portfolio allocation model: joint uncertainty for the battery chain. Draws the judgement-heavy inputs together
# (battery_chain.yml `uncertainty`: demand, LFP share, plant costs, Chinese prices, partner survival and China content,
# pipeline baselines, trade-regime parameters), rebuilds the dataset per draw and regime (scripts/61 --override --trade),
# solves the listed scenarios, and summarises the spread of federal cost, coverage and the regime's buyer cost,
# lost deployment and emissions.
#
# Usage: Rscript scripts/64_portfolio_uncertainty.R [--n=100] [--workers=4] [--keep] [--fresh]   (resumes from checkpoints)
# Writes outputs/portfolio/pilot_us/battery_chain/uncertainty_draws.csv (inputs per draw),
#        uncertainty_results.csv (one row per draw x regime x scenario) and uncertainty_summary.csv (quantiles).
# Draws are independent apart from the `group` links; the summary is a spread over stated ranges, not a forecast.

repo_root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  starts <- c(if (length(fa)) dirname(sub("^--file=", "", fa[1])), getwd())
  for (start in starts) {
    d <- normalizePath(start, winslash = "/", mustWork = FALSE)
    repeat { if (dir.exists(file.path(d, "R", "portfolio"))) return(d); if (dirname(d) == d) break; d <- dirname(d) }
  }
  stop("Cannot find the repo root (a folder holding R/portfolio).")
})
for (f in sort(list.files(file.path(repo_root, "R", "portfolio"), "\\.R$", full.names = TRUE))) source(f)
opt <- function(name, default) { a <- grep(paste0("^--", name, "="), commandArgs(trailingOnly = TRUE), value = TRUE); if (length(a)) sub(paste0("^--", name, "="), "", a[1]) else default }
cfg_dir <- file.path(repo_root, "config", "portfolio")
bc <- yaml::read_yaml(file.path(cfg_dir, "pilot_us", "battery_chain.yml"))
un <- bc$uncertainty
n <- as.integer(opt("n", as.character(un$n_draws))); workers <- as.integer(opt("workers", "4")); keep <- "--keep" %in% commandArgs(trailingOnly = TRUE)
od <- file.path(repo_root, "outputs", "portfolio", "pilot_us", "battery_chain")
work <- file.path(tempdir(), "pm_uncertainty"); dir.create(work, showWarnings = FALSE, recursive = TRUE)

draws <- pm_uncertainty_draws(un$params, n, un$seed)
utils::write.csv(draws, file.path(od, "uncertainty_draws.csv"), row.names = FALSE)
# absolute values for each draw (multipliers applied), written as override files for scripts/61
for (k in seq_len(n)) {
  cfg_k <- pm_apply_draw(bc, draws[k, ], un$params)
  vals <- lapply(un$params, function(p) { x <- cfg_k; for (kk in strsplit(p$path, ".", fixed = TRUE)[[1]]) x <- x[[kk]]; x })
  names(vals) <- vapply(un$params, function(p) p$path, character(1))
  yaml::write_yaml(vals, file.path(work, sprintf("draw_%03d.yml", k)))
}

rscript <- file.path(R.home("bin"), "Rscript"); scens <- unlist(un$scenarios)
job <- function(k, regime) {
  for (f in sort(list.files(file.path(repo_root, "R", "portfolio"), "\\.R$", full.names = TRUE))) source(f)
  options(pm.solver = Sys.getenv("OPSI_PM_SOLVER", "auto"))
  tag <- sprintf("mc%03d", k)
  st <- system2(rscript, c(shQuote(file.path(repo_root, "scripts", "61_build_portfolio_battery_chain.R")), paste0("--trade=", regime),
                           paste0("--override=", file.path(work, sprintf("draw_%03d.yml", k))), paste0("--tag=", tag)), stdout = FALSE, stderr = FALSE)
  name <- paste0("pilot_battery_chain_trade-", regime, "_", tag)
  on.exit(if (!keep) {
    unlink(file.path(cfg_dir, name), recursive = TRUE); unlink(file.path(cfg_dir, paste0("scenarios_", name, ".yml")))
    od2 <- file.path(repo_root, "outputs", "portfolio", "pilot_us", "battery_chain")
    unlink(file.path(od2, c(paste0("trade_effects_", name, ".csv"), paste0("trade_market_response_", name, ".csv"), paste0("chain_packages_", name, ".csv"))))
  }, add = TRUE)
  if (st != 0) return(data.frame(draw = k, regime = regime, scenario = NA, status = "build_failed"))
  in_dir <- file.path(cfg_dir, name)
  fs <- list.files(in_dir, "\\.csv$", full.names = TRUE)
  d <- stats::setNames(lapply(fs, function(f) utils::read.csv(f, colClasses = "character", na.strings = "", check.names = FALSE)), sub("\\.csv$", "", basename(fs)))
  data <- pm_coerce(d[intersect(names(d), names(pm_schema()))])
  cfg <- yaml::read_yaml(file.path(cfg_dir, paste0("scenarios_", name, ".yml")))
  op <- data$outcome_params; tp <- op[grepl("^trade_", op$key), ]
  tv <- stats::setNames(as.list(tp$value), tp$key)
  do.call(rbind, lapply(scens, function(s) {
    r <- tryCatch(pm_run(data, pm_compose_scenario(cfg, s), duals = FALSE), error = function(e) list(status = "error", diagnosis = NULL))
    ok <- r$status == "optimal"
    tpm <- if (ok) { o <- r$results$outcomes; o$transition_potential_mt[o$disruption == "ADV_CUTOFF"][1] } else NA_real_
    data.frame(draw = k, regime = regime, scenario = s, status = r$status, time_limited = isTRUE(r$time_limited),
               fiscal_pv = if (ok) r$results$totals$fiscal_pv else NA_real_, coverage_min = if (ok) r$results$totals$coverage_min else NA_real_,
               transition_potential_mt = tpm,
               shortfall = if (!ok && !is.null(r$diagnosis) && nrow(r$diagnosis)) sum(r$diagnosis$share_unmet, na.rm = TRUE) else NA_real_,
               as.data.frame(tv), check.names = FALSE)
  }))
}

RUNNER <- "uncertainty"
# Checkpoints: each job's result is saved under outputs/portfolio/pilot_us/battery_chain/_runs/<runner>-<inputs hash>/, so a run
# killed part-way (sleep, shutdown) resumes where it stopped. The hash covers the battery and graphite configs and R/portfolio,
# so changed inputs start afresh. --fresh discards checkpoints.
ckpt_dir <- local({
  fs <- c(file.path(cfg_dir, "pilot_us", c("battery_chain.yml", "graphite_plants.yml", "battery_chain_scenarios.yml")),
          file.path(repo_root, "scripts", c("59_build_portfolio_graphite_dataset.R", "61_build_portfolio_battery_chain.R")),
          sort(list.files(file.path(repo_root, "R", "portfolio"), "\\.R$", full.names = TRUE)),
          sort(Sys.glob(file.path(cfg_dir, "pilot_graphite_*", "interventions.csv"))))   # inputs that change results
  tf <- tempfile(); writeLines(unname(tools::md5sum(fs)), tf); h <- substr(unname(tools::md5sum(tf)), 1, 10); unlink(tf)
  file.path(repo_root, "outputs", "portfolio", "pilot_us", "battery_chain", "_runs", paste0(RUNNER, "-", h))
})
if ("--fresh" %in% commandArgs(trailingOnly = TRUE)) unlink(ckpt_dir, recursive = TRUE)
dir.create(ckpt_dir, recursive = TRUE, showWarnings = FALSE)
jobc <- function(a, b) {
  f <- file.path(ckpt_dir, paste0(gsub("[^A-Za-z0-9_.-]", "_", paste(a, b, sep = "__")), ".rds"))
  if (file.exists(f)) return(readRDS(f))
  r <- job(a, b)
  if (!any(r$status %in% c("build_failed", "error", "time_limit"))) saveRDS(r, f)   # never checkpoint a failure
  r
}
grid <- expand.grid(draw = seq_len(n), regime = unlist(un$regimes), stringsAsFactors = FALSE)
message(sprintf("%d draws x %d regimes x %d scenarios on %d workers (solver: %s)", n, length(un$regimes), length(scens), workers,
                { options(pm.solver = Sys.getenv("OPSI_PM_SOLVER", "auto")); pm_solver_backend() }))
t0 <- Sys.time()
cl <- parallel::makePSOCKcluster(workers); on.exit(parallel::stopCluster(cl), add = TRUE)
parallel::clusterExport(cl, c("repo_root", "cfg_dir", "rscript", "scens", "work", "keep", "job", "ckpt_dir"))
message(sprintf("%d of %d jobs already checkpointed in %s", length(list.files(ckpt_dir, "\\.rds$")), nrow(grid), ckpt_dir))
res <- parallel::clusterMap(cl, jobc, grid$draw, grid$regime, SIMPLIFY = FALSE, .scheduling = "dynamic")
bind <- function(x) { cols <- unique(unlist(lapply(x, names))); do.call(rbind, lapply(x, function(d) { for (c in setdiff(cols, names(d))) d[[c]] <- NA; d[, cols] })) }
out <- bind(res)
utils::write.csv(out, file.path(od, "uncertainty_results.csv"), row.names = FALSE, na = "")

# summary: quantiles per regime x scenario, plus the paired current-vs-untariffed federal saving per draw
q <- function(x) { x <- x[is.finite(x)]; if (!length(x)) return(c(p05 = NA, p50 = NA, p95 = NA)); stats::quantile(x, c(0.05, 0.5, 0.95), names = FALSE) }
rows <- list()
for (rg in unique(out$regime)) for (s in scens) {
  z <- out[which(out$regime == rg & out$scenario %in% s), ]
  for (m in c("fiscal_pv", "coverage_min", "transition_potential_mt", "trade_buyer_cost_pv_usd_m", "trade_revenue_pv_usd_m",
              "trade_gwh_lost_2035", "trade_deployment_emissions_mt_2035")) if (m %in% names(z)) {
    v <- q(as.numeric(z[[m]]))
    rows[[length(rows) + 1]] <- data.frame(regime = rg, scenario = s, metric = m, p05 = v[1], p50 = v[2], p95 = v[3],
                                           n_ok = sum(z$status %in% "optimal"), n_infeasible = sum(z$status %in% "infeasible"),
                                           n_time_limited = sum(z$time_limited %in% TRUE),
                                           n_failed = sum(out$regime == rg & out$status %in% c("build_failed", "error", "time_limit")))
  }
}
if (all(c("none", "current") %in% out$regime)) for (s in scens) {
  a <- out[out$regime == "none" & out$scenario == s, c("draw", "fiscal_pv")]; b <- out[out$regime == "current" & out$scenario == s, c("draw", "fiscal_pv")]
  m <- merge(a, b, by = "draw", suffixes = c("_none", "_current")); v <- q(m$fiscal_pv_none - m$fiscal_pv_current)
  rows[[length(rows) + 1]] <- data.frame(regime = "none - current", scenario = s, metric = "federal_saving_from_duties", p05 = v[1], p50 = v[2], p95 = v[3],
                                         n_ok = sum(is.finite(m$fiscal_pv_none - m$fiscal_pv_current)), n_infeasible = NA, n_time_limited = NA, n_failed = NA)
}
summ <- do.call(rbind, rows)
utils::write.csv(summ, file.path(od, "uncertainty_summary.csv"), row.names = FALSE, na = "")
print(summ, digits = 4, row.names = FALSE)
message(sprintf("done in %.0f min", as.numeric(Sys.time() - t0, units = "mins")))
