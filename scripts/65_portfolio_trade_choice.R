# Portfolio allocation model: tariffs as a choice (phase 2). For each regime in battery_chain.yml trade$choice$regimes, builds
# the battery chain dataset (scripts/61 --trade=<regime>), solves the listed scenarios, and compares regimes for each
# scenario: federal cost, net federal cost (less tariff revenue), buyer cost, deadweight, foreign rent, national cost,
# deployment emissions, transition potential and competitive capacity. Choosing one regime and the best portfolio under it
# is solved exactly by enumerating the menu (docs/portfolio/PRICE_DEPLOYMENT_DESIGN.md, phase 2).
#
# Usage: Rscript scripts/65_portfolio_trade_choice.R [--workers=4] [--fresh]   (resumes from checkpoints)
# Writes outputs/portfolio/pilot_us/battery_chain/trade_choice.csv (one row per regime x scenario),
#        trade_choice_frontier.csv (Pareto set per scenario) and trade_choice_picks.csv (epsilon / weighted picks).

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
workers <- as.integer(opt("workers", "4"))
cfg_dir <- file.path(repo_root, "config", "portfolio")
bc <- yaml::read_yaml(file.path(cfg_dir, "pilot_us", "battery_chain.yml"))
ch <- bc$trade$choice
regimes <- unlist(ch$regimes); scens <- unlist(ch$scenarios)
rscript <- file.path(R.home("bin"), "Rscript")
od <- file.path(repo_root, "outputs", "portfolio", "pilot_us", "battery_chain")

job <- function(regime, dummy) {
  for (f in sort(list.files(file.path(repo_root, "R", "portfolio"), "\\.R$", full.names = TRUE))) source(f)
  options(pm.solver = Sys.getenv("OPSI_PM_SOLVER", "auto"))
  st <- system2(rscript, c(shQuote(file.path(repo_root, "scripts", "61_build_portfolio_battery_chain.R")), paste0("--trade=", regime)), stdout = FALSE, stderr = FALSE)
  name <- paste0("pilot_battery_chain_trade-", regime)
  if (st != 0) return(data.frame(regime = regime, scenario = NA, status = "build_failed"))
  in_dir <- file.path(cfg_dir, name)
  fs <- list.files(in_dir, "\\.csv$", full.names = TRUE)
  d <- stats::setNames(lapply(fs, function(f) utils::read.csv(f, colClasses = "character", na.strings = "", check.names = FALSE)), sub("\\.csv$", "", basename(fs)))
  data <- pm_coerce(d[intersect(names(d), names(pm_schema()))])
  cfg <- yaml::read_yaml(file.path(cfg_dir, paste0("scenarios_", name, ".yml")))
  op <- data$outcome_params; tp <- op[grepl("^trade_", op$key), ]
  tv <- stats::setNames(as.list(tp$value), tp$key)
  do.call(rbind, lapply(scens, function(s) {
    r <- tryCatch(pm_run(data, pm_compose_scenario(cfg, s), duals = FALSE), error = function(e) list(status = "error", diagnosis = NULL))
    ok <- r$status == "optimal"; tt <- if (ok) r$results$totals else NULL
    tpm <- if (ok) { o <- r$results$outcomes; o$transition_potential_mt[o$disruption == "ADV_CUTOFF"][1] } else NA_real_
    data.frame(regime = regime, scenario = s, status = r$status, time_limited = isTRUE(r$time_limited),
               fiscal_pv = if (ok) tt$fiscal_pv else NA_real_, net_value_pv = if (ok) tt$net_value_pv else NA_real_,
               coverage_min = if (ok) tt$coverage_min else NA_real_, competitive_capacity = if (ok) tt$competitive_capacity else NA_real_,
               transition_potential_mt = tpm,
               as.data.frame(as.list(if (ok) { cv <- r$results$coverage; cv <- cv[cv$disruption == "ADV_CUTOFF" & cv$year == 2035, ]
                 stats::setNames(cv$trusted_supply, paste0("trusted_", cv$capability_id)) } else c(trusted_US_CELLS_LFP = NA_real_))),
               shortfall = if (!ok && !is.null(r$diagnosis) && nrow(r$diagnosis)) sum(r$diagnosis$share_unmet, na.rm = TRUE) else NA_real_,
               as.data.frame(tv), check.names = FALSE)
  }))
}

RUNNER <- "choice"
ckpt_dir <- local({
  fs <- c(file.path(cfg_dir, "pilot_us", c("battery_chain.yml", "graphite_plants.yml", "battery_chain_scenarios.yml")),
          file.path(repo_root, "scripts", c("59_build_portfolio_graphite_dataset.R", "61_build_portfolio_battery_chain.R")),
          sort(list.files(file.path(repo_root, "R", "portfolio"), "\\.R$", full.names = TRUE)),
          sort(Sys.glob(file.path(cfg_dir, "pilot_graphite_*", "interventions.csv"))))   # inputs that change results
  tf <- tempfile(); writeLines(unname(tools::md5sum(fs)), tf); h <- substr(unname(tools::md5sum(tf)), 1, 10); unlink(tf)
  file.path(od, "_runs", paste0(RUNNER, "-", h))
})
if ("--fresh" %in% commandArgs(trailingOnly = TRUE)) unlink(ckpt_dir, recursive = TRUE)
dir.create(ckpt_dir, recursive = TRUE, showWarnings = FALSE)
jobc <- function(a, b) {
  f <- file.path(ckpt_dir, paste0(gsub("[^A-Za-z0-9_.-]", "_", a), ".rds"))
  if (file.exists(f)) return(readRDS(f))
  r <- job(a, b)
  if (!any(r$status %in% c("build_failed", "error", "time_limit"))) saveRDS(r, f)   # never checkpoint a failure
  r
}

options(pm.solver = Sys.getenv("OPSI_PM_SOLVER", "auto"))
message(sprintf("%d regimes x %d scenarios on %d workers (solver: %s); %d checkpointed", length(regimes), length(scens), workers,
                pm_solver_backend(), length(list.files(ckpt_dir, "\\.rds$"))))
t0 <- Sys.time()
cl <- parallel::makePSOCKcluster(workers)
parallel::clusterExport(cl, c("repo_root", "cfg_dir", "rscript", "scens", "job", "ckpt_dir"))
res <- parallel::clusterMap(cl, jobc, regimes, rep(0, length(regimes)), SIMPLIFY = FALSE, .scheduling = "dynamic")
parallel::stopCluster(cl)
bind <- function(x) { cols <- unique(unlist(lapply(x, names))); do.call(rbind, lapply(x, function(d) { for (c in setdiff(cols, names(d))) d[[c]] <- NA; d[, cols] })) }
out <- bind(res)

num <- function(x) suppressWarnings(as.numeric(x))
# Tariff revenue net of the imports the portfolio displaces: duty x untariffed China price x (trusted supply under the scenario
# minus under B0, same regime), on the directly imported stages, phased in from 2030 to its 2035 level [D/J approximation].
stage_of <- c(US_CELLS_LFP = "cells_lfp", US_CELLS_NMC = "cells_nmc", US_CAM_LFP = "cam_lfp", US_GRAPHITE = "aam")
out$trade_revenue_gross_pv_usd_m <- num(out$trade_revenue_pv_usd_m)
for (i in seq_len(nrow(out))) {
  if (!identical(out$status[i], "optimal")) next
  b0 <- out[which(out$regime == out$regime[i] & out$scenario == "B0_2035"), ]
  if (!nrow(b0)) next
  du <- bc$trade$regimes[[out$regime[i]]]; cp <- bc$trade$china_price; it <- bc$intensity
  disp <- vapply(names(stage_of), function(cid) { col <- paste0("trusted_", cid)
    if (!col %in% names(out)) 0 else max(0, num(out[[col]][i]) - num(b0[[col]][1])) }, numeric(1))
  # materials inside displaced cells were never tariffed separately (revenue counts direct imports only): net them out
  disp[["US_CAM_LFP"]] <- max(0, disp[["US_CAM_LFP"]] - disp[["US_CELLS_LFP"]] * it$cam_lfp_t_per_gwh / 1000)
  disp[["US_GRAPHITE"]] <- max(0, disp[["US_GRAPHITE"]] - (disp[["US_CELLS_NMC"]] * it$aam_t_per_gwh_nmc + disp[["US_CELLS_LFP"]] * it$aam_t_per_gwh_lfp) / 1000)
  lost <- sum(vapply(names(stage_of), function(cid) {
    s <- stage_of[[cid]]
    l <- as.numeric(du[[s]] %||% 0) * as.numeric(cp[[s]]) * disp[[cid]] * (if (grepl("^cells", s)) 1e6 else 1e3) / 1e6
    min(l, num(out[[paste0("trade_revenue_2035_", s)]][i]) %||% l)   # a stage cannot lose more revenue than it raises
  }, numeric(1)))
  out$trade_revenue_pv_usd_m[i] <- max(0, out$trade_revenue_gross_pv_usd_m[i] - pm_trade_pv(0, lost, bc$trade$pv))
}
out$net_federal_pv <- num(out$fiscal_pv) - num(out$trade_revenue_pv_usd_m)
out$buyer_cost_pv <- num(out$trade_buyer_cost_pv_usd_m)
out$emissions_mt_2035 <- num(out$trade_deployment_emissions_mt_2035)
out$emissions_mt_cum <- num(out$trade_deployment_emissions_mt_cum)
out$national_cost_pv <- pm_trade_national_cost(num(out$net_value_pv), num(out$trade_revenue_pv_usd_m), num(out$trade_deadweight_pv_usd_m),
                                               num(out$trade_foreign_rent_pv_usd_m), ch$mcpf %||% 0.2)
# the same without the excess-burden credit on tariff revenue (and on fiscal cost): real resources, deadweight and foreign rent only
out$national_cost_no_mcpf_pv <- pm_trade_national_cost(num(out$net_value_pv) + (ch$mcpf %||% 0.2) * num(out$fiscal_pv), num(out$trade_revenue_pv_usd_m),
                                                       num(out$trade_deadweight_pv_usd_m), num(out$trade_foreign_rent_pv_usd_m), 0)
utils::write.csv(out, file.path(od, "trade_choice.csv"), row.names = FALSE, na = "")

front <- list(); picks <- list()
for (s in intersect(scens, unlist(ch$pick_scenarios %||% scens))) {
  z <- out[which(out$scenario == s & out$status == "optimal"), ]
  if (!nrow(z)) next
  c1 <- pm_trade_choice(z, buyer_max = num(unlist(ch$buyer_cost_max_pv)), emis_max = num(unlist(ch$emissions_max_mt_2035)), carbon_price = ch$carbon_price_usd_t)
  z0 <- z; z0$national_cost_pv <- z0$national_cost_no_mcpf_pv
  c0 <- pm_trade_choice(z0, buyer_max = num(unlist(ch$buyer_cost_max_pv)), emis_max = num(unlist(ch$emissions_max_mt_2035)), carbon_price = ch$carbon_price_usd_t)
  c1$picks$regime_no_mcpf <- c0$picks$regime
  front[[s]] <- cbind(scenario = s, c1$table[c1$table$pareto, c("regime", "national_cost_pv", "net_federal_pv", "fiscal_pv", "buyer_cost_pv",
                                                                  "emissions_mt_2035", "coverage_min", "competitive_capacity", "transition_potential_mt", "national_cost_no_mcpf_pv")])
  picks[[s]] <- cbind(scenario = s, c1$picks)
}
utils::write.csv(do.call(rbind, front), file.path(od, "trade_choice_frontier.csv"), row.names = FALSE, na = "")
utils::write.csv(do.call(rbind, picks), file.path(od, "trade_choice_picks.csv"), row.names = FALSE, na = "")
print(out[, c("regime", "scenario", "status", "fiscal_pv", "net_federal_pv", "buyer_cost_pv", "national_cost_pv", "emissions_mt_2035", "coverage_min")], digits = 4)
print(do.call(rbind, picks), row.names = FALSE)
message(sprintf("done in %.0f min", as.numeric(Sys.time() - t0, units = "mins")))
