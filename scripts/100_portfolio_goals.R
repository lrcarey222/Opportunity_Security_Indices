# Portfolio allocation model: optimise for each outcome, in normal years as well as in a cutoff. For every tariff package on the menu
# (battery_chain.yml trade$choice$regimes) and annual budget, finds the most of each goal the money can buy; then the portfolio that
# moves every goal the same share of the way from today to its best; then the cheapest way to meet a set of targets.
# Packages that squeeze US makers (duties on their inputs above those on their product) are solved and stored but never picked:
# the model does not show plants already running cutting output. See goals.yml `max_squeeze_share`.
# Method and limits: docs/portfolio/GOALS.md. Settings: config/portfolio/pilot_us/goals.yml. Functions: R/goals/pm_goals.R.
#
# Usage: Rscript scripts/100_portfolio_goals.R [--workers=6] [--budgets=1000] [--regimes=none,current] [--time-limit=300] [--merge]
#   --merge keeps the stored rows of budgets not solved in this run. Keep the computer awake: time limits run on the wall clock.
# Needs the tariff datasets config/portfolio/pilot_battery_chain_trade-<regime>/ (scripts/61 --trade=<regime>).
# Writes outputs/portfolio/pilot_us/battery_chain/goals/: goal_runs.csv (budget x solve x tariff package), goal_best.csv (the best
#   package per solve, all goals reported), goal_ranges.csv (today and best per goal), goal_portfolios.csv, credit_options.csv
repo_root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  starts <- c(if (length(fa)) dirname(sub("^--file=", "", fa[1])), getwd())
  for (start in starts) {
    d <- normalizePath(start, winslash = "/", mustWork = FALSE)
    repeat { if (dir.exists(file.path(d, "R", "portfolio"))) return(d); if (dirname(d) == d) break; d <- dirname(d) }
  }
  stop("Cannot find the repo root.")
})
load_code <- function() for (p in c("portfolio", "economy", "goals", "political")) for (f in sort(list.files(file.path(repo_root, "R", p), "\\.R$", full.names = TRUE))) source(f, local = globalenv())
load_code()
opt <- function(name, default) { a <- grep(paste0("^--", name, "="), commandArgs(trailingOnly = TRUE), value = TRUE); if (length(a)) sub(paste0("^--", name, "="), "", a[1]) else default }
cfg <- file.path(repo_root, "config", "portfolio"); eco <- file.path(cfg, "pilot_us", "economy")
od <- file.path(repo_root, "outputs", "portfolio", "pilot_us", "battery_chain", "goals"); dir.create(od, recursive = TRUE, showWarnings = FALSE)
gy <- yaml::read_yaml(file.path(cfg, "pilot_us", "goals.yml")); bc <- yaml::read_yaml(file.path(cfg, "pilot_us", "battery_chain.yml")); gp <- yaml::read_yaml(file.path(cfg, "pilot_us", "graphite_plants.yml"))
regimes <- strsplit(opt("regimes", paste(unlist(bc$trade$choice$regimes), collapse = ",")), ",")[[1]]
room <- vapply(unique(c(regimes, gy$today$regime)), function(r) min(pg_duty_room(bc$trade, r, bc$intensity)), numeric(1)); fair <- names(room)[room >= -gy$max_squeeze_share]
budgets <- as.numeric(strsplit(opt("budgets", paste(unlist(gy$budgets_usd_m), collapse = ",")), ",")[[1]]); tl <- as.numeric(opt("time-limit", "300")); workers <- as.integer(opt("workers", "6"))

mult <- utils::read.csv(file.path(eco, "io_multipliers.csv"), colClasses = c(bea_code = "character"))
rec <- utils::read.csv(file.path(eco, "stage_recipes.csv"), colClasses = c(bea_code = "character")); rec$tracked <- rec$tracked == "TRUE" | rec$tracked == TRUE
sites <- utils::read.csv(file.path(cfg, "pilot_us", "political", "plant_sites.csv"), stringsAsFactors = FALSE, colClasses = c(district = "character")); sites$district[!nzchar(sites$district)] <- NA

rd <- function(ds) { fs <- list.files(file.path(cfg, ds), "\\.csv$", full.names = TRUE)
  d <- stats::setNames(lapply(fs, utils::read.csv, colClasses = "character", na.strings = "", check.names = FALSE), sub("\\.csv$", "", basename(fs))); pm_coerce(d[intersect(names(d), names(pm_schema()))]) }
inp <- pg_inputs(bc, gp, gy, mult, rec, sites, rd("pilot_battery_chain_trade-none")$interventions)
package <- function(regime) { ds <- paste0("pilot_battery_chain_trade-", regime); pg_package(rd(ds), yaml::read_yaml(file.path(cfg, paste0("scenarios_", ds, ".yml"))), regime, inp) }
model_at <- function(p, budget) { sc <- p$sc; sc$fiscal$budget <- budget; pg_add_goals(pm_build_model(p$data, sc), p$g) }

solve_one <- function(job) {
  p <- packs[[job$regime]]; k <- paste(job$regime, job$budget); t0 <- Sys.time()
  if (is.null(models[[k]])) models[[k]] <<- model_at(p, job$budget)   # built once per worker
  m <- models[[k]]
  s <- switch(job$kind, max = pg_solve(m, maximize = job$goal, time_limit_s = tl), balance = pg_solve(m, balance = job$balance, time_limit_s = tl),
              target = pg_solve(m, targets = job$targets, minimize = "net_value", time_limit_s = tl), today = pg_solve(m, time_limit_s = tl))
  head <- data.frame(budget_usd_m = job$budget, solve = job$name, regime = job$regime, status = s$status, time_limited = s$time_limited, gap = s$gap %||% NA_real_, cheapest = if (job$kind %in% c("max", "balance")) isTRUE(s$cheapest) else !s$time_limited, bound = s$bound %||% NA_real_,
                     seconds = round(as.numeric(difftime(Sys.time(), t0, units = "secs"))), progress = s$progress %||% NA_real_)
  if (s$status != "optimal") return(list(run = head, portfolio = NULL))
  r <- pg_report(m, s$x); rev <- max(0, p$g$regime$revenue_pv - pm_trade_pv(0, r$duty_lost_2035, bc$trade$pv)) + r$duty_credit_pv
  r$duty_revenue_pv <- rev; r$market_credit_pv <- p$g$regime$market_credit_pv; r$net_federal_pv <- r$fiscal_pv + r$market_credit_pv - rev; r$least_room <- room[[job$regime]]; r$national_cost_pv <- pg_national_cost(r$net_value_pv, p$g$regime, p$sc$mcpf, rev - r$market_credit_pv, p$g$regime$foreign_rent_pv - pm_trade_pv(0, r$rent_saved_2035, bc$trade$pv))
  pf <- pg_portfolio(m, s$x); list(run = cbind(head, r), portfolio = if (!is.null(pf)) cbind(budget_usd_m = job$budget, solve = job$name, regime = job$regime, pf))
}
bind <- function(x) { x <- Filter(Negate(is.null), x); cols <- unique(unlist(lapply(x, names))); do.call(rbind, lapply(x, function(d) { for (cc in setdiff(cols, names(d))) d[[cc]] <- NA; d[, cols, drop = FALSE] })) }

t0 <- Sys.time(); need <- union(regimes, gy$today$regime); packs <- stats::setNames(lapply(need, package), need); models <- list()
utils::write.csv(do.call(rbind, lapply(packs, function(p) cbind(regime = p$regime, p$g$credits$table))), file.path(od, "credit_options.csv"), row.names = FALSE)
cl <- parallel::makePSOCKcluster(workers); on.exit(parallel::stopCluster(cl))
parallel::clusterExport(cl, c("repo_root", "packs", "models", "model_at", "tl", "solve_one", "load_code", "bc", "room")); invisible(parallel::clusterEvalQ(cl, load_code()))
go <- function(jobs) parallel::parLapplyLB(cl, jobs, solve_one, chunk.size = 1)
goals <- unlist(gy$goals); grid <- expand.grid(goal = goals, regime = regimes, budget = budgets, stringsAsFactors = FALSE)
jobs <- c(lapply(need, function(r) list(kind = "today", name = if (r == gy$today$regime) "today" else "no_new_money", regime = r, budget = gy$today$budget_usd_m)),
          lapply(seq_len(nrow(grid)), function(i) list(kind = "max", name = paste0("most_", grid$goal[i]), goal = grid$goal[i], regime = grid$regime[i], budget = grid$budget[i])),
          unlist(lapply(budgets, function(b) unlist(lapply(names(gy$targets), function(n) lapply(regimes, function(r) list(kind = "target", name = paste0("target_", n), targets = gy$targets[[n]], regime = r, budget = b))), recursive = FALSE)), recursive = FALSE))
sg <- function(d) { n <- vapply(d, is.numeric, logical(1)); d[n] <- lapply(d[n], function(v) ifelse(abs(v) < 1e-5, 0, signif(v, 6))); d }   # solver noise is written as zero
keep <- "--merge" %in% commandArgs(trailingOnly = TRUE); fs <- file.path(od, c("goal_runs.csv", "goal_best.csv", "goal_ranges.csv", "goal_portfolios.csv"))
old <- if (keep) lapply(stats::setNames(fs, basename(fs)), function(f) { d <- utils::read.csv(f); d[!d$budget_usd_m %in% c(budgets, gy$today$budget_usd_m), ] }) else list()
w <- function(d, f) { d <- bind(list(sg(d), old[[f]])); d <- d[order(d$budget_usd_m), ]; utils::write.csv(d, file.path(od, f), row.names = FALSE, na = "") }
z1 <- go(jobs); r1 <- bind(lapply(z1, `[[`, "run")); w(r1[, names(r1) != "seconds"], "goal_runs.csv")   # kept if a later step fails
message(sprintf("%d solves, %.0f s", length(jobs), as.numeric(difftime(Sys.time(), t0, units = "secs"))))
idle <- r1[r1$budget_usd_m == gy$today$budget_usd_m & r1$solve %in% c("today", "no_new_money"), ]; today <- idle[idle$solve == "today", ]; if (!identical(today$status, "optimal")) stop("today's position did not solve")
rng <- do.call(rbind, lapply(budgets, function(b) do.call(rbind, lapply(goals, function(g) { d <- r1[r1$budget_usd_m == b & r1$solve == paste0("most_", g) & r1$status == "optimal" & r1$regime %in% fair, ]
  data.frame(budget_usd_m = b, goal = g, start = today[[g]], best = max(d[[g]], na.rm = TRUE), best_regime = d$regime[which.max(d[[g]])]) }))))
bg <- unlist(gy$balance_goals)
bj <- unlist(lapply(budgets, function(b) { q <- rng[rng$budget_usd_m == b & rng$goal %in% bg, ]
  unlist(lapply(regimes, function(r) { i <- idle[idle$regime == r, ]                       # `inside`: from no new money to the best under the same duties
    own <- do.call(rbind, lapply(bg, function(g) data.frame(goal = g, start = i[[g]], best = max(i[[g]], r1[[g]][r1$budget_usd_m == b & r1$regime == r & r1$solve == paste0("most_", g)], na.rm = TRUE))))
    list(list(kind = "balance", name = "balanced", balance = q, regime = r, budget = b), list(kind = "balance", name = "balanced_inside", balance = own, regime = r, budget = b)) }), recursive = FALSE) }), recursive = FALSE)
z2 <- go(bj); res <- c(z1, z2); out <- bind(lapply(res, `[[`, "run")); pf <- bind(lapply(res, `[[`, "portfolio"))
# best tariff package for each solve, among those that do not squeeze US makers: the most of the goal (ties: lowest national cost); the most progress; or the lowest national cost.
# proven: no other package could do better even if its search had run to the end (its bound is no higher than the winner's value).
# Left blank for cost solves: they minimise cost before duty revenue and allied price effects, which are added afterwards.
pick <- function(d) { d <- d[d$regime %in% fair, ]; a <- d[d$status != "infeasible", ]; d <- d[d$status == "optimal", ]; if (!nrow(d)) return(NULL); s <- d$solve[1]; cost <- s != "balanced" && !grepl("^most_", s)
  v <- if (s == "balanced") d$progress else if (cost) -d$national_cost_pv else d[[sub("^most_", "", s)]]
  tol <- 1e-3 * max(1, abs(max(v))); k <- which(v >= max(v) - tol); i <- k[which.min(d$national_cost_pv[k])]; r <- d[i, ]; o <- a$regime != r$regime
  r$proven <- if (cost) NA else !any(o & (is.na(a$bound) | a$bound > v[i] + 2 * tol)); r }
best <- bind(lapply(split(out, paste(out$budget_usd_m, out$solve)), function(d) if (d$solve[1] %in% c("balanced_inside", "no_new_money")) NULL else pick(d)))
w(out[, names(out) != "seconds"], "goal_runs.csv"); w(best[, names(best) != "seconds"], "goal_best.csv"); w(rng, "goal_ranges.csv"); w(pf, "goal_portfolios.csv")
cols <- c("budget_usd_m", "solve", "regime", "progress", goals, "unsold_cells_gwh", "fiscal_pv", "national_cost_pv", "credit_ev_usd_kwh", "credit_storage_usd_kwh", "time_limited", "cheapest", "gap")
options(width = 260); print(rng, digits = 4, row.names = FALSE); print(best[, c(cols, "proven")], digits = 3, row.names = FALSE)
print(out[out$solve %in% c("today", "no_new_money", "balanced", "balanced_inside"), cols], digits = 3, row.names = FALSE)
cat(sprintf("status: %s; time-limited %d; longest solve %d s; total %.0f s\n", paste(names(table(out$status)), table(out$status), collapse = ", "), sum(out$time_limited), max(out$seconds), as.numeric(difftime(Sys.time(), t0, units = "secs"))))
