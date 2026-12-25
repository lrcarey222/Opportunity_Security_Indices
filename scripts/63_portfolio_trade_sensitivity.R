# Portfolio allocation model: one-at-a-time sensitivity of the battery trade regimes to their judgement parameters.
# For each case in battery_chain.yml trade$sensitivity$cases (plus "central"), builds the battery chain dataset under each
# regime in trade$sensitivity$regimes (scripts/61 --trade=<regime> --trade-case=<case>), solves the listed scenarios, and
# records federal cost, coverage and the regime's buyer cost, revenue, lost deployment and emissions.
#
# Usage: Rscript scripts/63_portfolio_trade_sensitivity.R [--workers=4] [--keep] [--fresh]   (resumes from checkpoints)
# Writes outputs/portfolio/pilot_us/battery_chain/trade_sensitivity.csv (one row per case x regime x scenario) and
#        trade_sensitivity_summary.csv (one row per case: current vs none). Without --keep, the per-case datasets are removed.

repo_root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  starts <- c(if (length(fa)) dirname(sub("^--file=", "", fa[1])), getwd())
  for (start in starts) {
    d <- normalizePath(start, winslash = "/", mustWork = FALSE)
    repeat { if (dir.exists(file.path(d, "R", "portfolio"))) return(d); if (dirname(d) == d) break; d <- dirname(d) }
  }
  stop("Cannot find the repo root (a folder holding R/portfolio).")
})
opt <- function(name, default) { a <- grep(paste0("^--", name, "="), commandArgs(trailingOnly = TRUE), value = TRUE); if (length(a)) sub(paste0("^--", name, "="), "", a[1]) else default }
workers <- as.integer(opt("workers", "4")); keep <- "--keep" %in% commandArgs(trailingOnly = TRUE)
cfg_dir <- file.path(repo_root, "config", "portfolio")
bc <- yaml::read_yaml(file.path(cfg_dir, "pilot_us", "battery_chain.yml"))
sens <- bc$trade$sensitivity
cases <- c("central", names(sens$cases)); regimes <- unlist(sens$regimes); scens <- unlist(sens$scenarios)
rscript <- file.path(R.home("bin"), "Rscript")
od <- file.path(repo_root, "outputs", "portfolio", "pilot_us", "battery_chain")

job <- function(case, regime) {
  for (f in sort(list.files(file.path(repo_root, "R", "portfolio"), "\\.R$", full.names = TRUE))) source(f)
  options(pm.solver = Sys.getenv("OPSI_PM_SOLVER", "auto"))
  args <- c(shQuote(file.path(repo_root, "scripts", "61_build_portfolio_battery_chain.R")), paste0("--trade=", regime),
            if (case != "central") paste0("--trade-case=", case))
  st <- system2(rscript, args, stdout = FALSE, stderr = FALSE)
  name <- paste0("pilot_battery_chain_trade-", regime, if (case != "central") paste0("_case-", case) else "")
  if (st != 0) return(data.frame(case = case, regime = regime, dataset = name, scenario = NA, status = "build_failed"))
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
    data.frame(case = case, regime = regime, dataset = name, scenario = s, status = r$status, time_limited = isTRUE(r$time_limited),
               fiscal_pv = if (ok) r$results$totals$fiscal_pv else NA_real_, coverage_min = if (ok) r$results$totals$coverage_min else NA_real_,
               shortfall = if (!ok && !is.null(r$diagnosis) && nrow(r$diagnosis)) sum(r$diagnosis$share_unmet, na.rm = TRUE) else NA_real_,
               as.data.frame(tv), check.names = FALSE)
  }))
}

RUNNER <- "sensitivity"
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
grid <- expand.grid(case = cases, regime = regimes, stringsAsFactors = FALSE)
message(sprintf("%d builds x %d scenarios on %d workers", nrow(grid), length(scens), workers))
cl <- parallel::makePSOCKcluster(workers)
on.exit(parallel::stopCluster(cl), add = TRUE)
parallel::clusterExport(cl, c("repo_root", "cfg_dir", "rscript", "scens", "job", "ckpt_dir"))
res <- parallel::clusterMap(cl, jobc, grid$case, grid$regime, SIMPLIFY = FALSE, .scheduling = "dynamic")
bind <- function(x) { cols <- unique(unlist(lapply(x, names))); do.call(rbind, lapply(x, function(d) { for (c in setdiff(cols, names(d))) d[[c]] <- NA; d[, cols] })) }
out <- bind(res)
utils::write.csv(out, file.path(od, "trade_sensitivity.csv"), row.names = FALSE, na = "")

# summary: current vs untariffed for each case
g <- function(cs, rg, sc, col) { v <- out[[col]][out$case == cs & out$regime == rg & out$scenario == sc]; if (length(v)) v[1] else NA }
summ <- do.call(rbind, lapply(cases, function(cs) data.frame(
  case = cs,
  fed_cells80_none = g(cs, "none", "CELLS80_2035", "fiscal_pv"), fed_cells80_current = g(cs, "current", "CELLS80_2035", "fiscal_pv"),
  fed_cells50_none = g(cs, "none", "CELLS50_2035", "fiscal_pv"), fed_cells50_current = g(cs, "current", "CELLS50_2035", "fiscal_pv"),
  coverage_nomoney_none = g(cs, "none", "B0_2035", "coverage_min"), coverage_nomoney_current = g(cs, "current", "B0_2035", "coverage_min"),
  buyer_cost_pv = g(cs, "current", "CELLS80_2035", "trade_buyer_cost_pv_usd_m"), revenue_pv = g(cs, "current", "CELLS80_2035", "trade_revenue_pv_usd_m"),
  deadweight_pv = g(cs, "current", "CELLS80_2035", "trade_deadweight_pv_usd_m"), gwh_lost_2035 = g(cs, "current", "CELLS80_2035", "trade_gwh_lost_2035"),
  emissions_mt_2035 = g(cs, "current", "CELLS80_2035", "trade_deployment_emissions_mt_2035"),
  any_time_limited = any(out$time_limited[out$case == cs] %in% TRUE))))
summ$fed_saving_cells80 <- summ$fed_cells80_none - summ$fed_cells80_current
utils::write.csv(summ, file.path(od, "trade_sensitivity_summary.csv"), row.names = FALSE, na = "")
print(summ, digits = 4)

if (!keep) {   # remove the per-case generated datasets (the central regime datasets are kept)
  nm <- unique(out$dataset[out$case != "central"])
  unlink(file.path(cfg_dir, nm), recursive = TRUE); unlink(file.path(cfg_dir, paste0("scenarios_", nm, ".yml")))
  unlink(file.path(od, c(paste0("trade_effects_", nm, ".csv"), paste0("trade_market_response_", nm, ".csv"), paste0("chain_packages_", nm, ".csv"))))
}
