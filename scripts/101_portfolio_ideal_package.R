# Portfolio allocation model: the ideal policy package for each outcome. Tariffs are a tool like any other: the model sets the duty on
# each battery product (goals.yml `ideal`), picks buyer credits, plants, allied supply and stockpiles, and pays for them from one budget
# that can count duty revenue (basis net), ignore it (gross) or measure the change in the federal balance from today (change).
#
# A duty changes prices, demand, plant economics and which plants get built, so each combination of duties is its own dataset
# (scripts/61 --override). Combinations are searched: the menu's packages and random ones first, then outwards from the best ones until
# nothing improves. Each is solved quickly (R/goals/pm_goal_search.R), starting from the best portfolio so far; close contenders are then
# solved again for longer. One quick solve can undersell a combination by 1-3%, so every contender within `contender_gap` of the best is
# then given each of the leading portfolios to work from, until that changes nothing. The winner is solved at length. The answer is the best found, not proven the best: `most_with_these_duties` is a
# ceiling for the winning duties only.
# Combinations that squeeze US makers (duties on their inputs above those on their product) are left out: goals.yml `max_squeeze_share`.
# Method and limits: docs/portfolio/GOALS.md. Functions: R/goals/.
#
# Usage: Rscript scripts/101_portfolio_ideal_package.R [--workers=10] [--budget=1000] [--time-limit=8] [--final-limit=300] [--basis=net] [--questions=climate,...]
#   Resumes from outputs/portfolio/pilot_us/battery_chain/_runs/ideal-<inputs hash>/. time-limit is per step of a quick solve. Keep the computer awake.
# Writes outputs/portfolio/pilot_us/battery_chain/goals/: ideal_packages.csv (best package per question and basis, every goal reported),
#   ideal_portfolios.csv (what each buys), ideal_search.csv (every combination tried)
repo_root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  starts <- c(if (length(fa)) dirname(sub("^--file=", "", fa[1])), getwd())
  for (start in starts) {
    d <- normalizePath(start, winslash = "/", mustWork = FALSE)
    repeat { if (dir.exists(file.path(d, "R", "portfolio"))) return(d); if (dirname(d) == d) break; d <- dirname(d) }
  }
  stop("Cannot find the repo root.")
})
code <- unlist(lapply(c("portfolio", "economy", "goals", "political"), function(p) sort(list.files(file.path(repo_root, "R", p), "\\.R$", full.names = TRUE))))
load_code <- function() for (f in code) source(f, local = globalenv())
load_code()
opt <- function(name, default) { a <- grep(paste0("^--", name, "="), commandArgs(trailingOnly = TRUE), value = TRUE); if (length(a)) sub(paste0("^--", name, "="), "", a[1]) else default }
cfg <- file.path(repo_root, "config", "portfolio"); eco <- file.path(cfg, "pilot_us", "economy"); bcd <- file.path(repo_root, "outputs", "portfolio", "pilot_us", "battery_chain"); od <- file.path(bcd, "goals")
yml <- function(f) yaml::read_yaml(file.path(cfg, "pilot_us", f)); gy <- yml("goals.yml"); bc <- yml("battery_chain.yml"); gp <- yml("graphite_plants.yml"); id <- gy$ideal
workers <- as.integer(opt("workers", "10")); budget <- as.numeric(opt("budget", id$budget_usd_m)); tl <- as.numeric(opt("time-limit", "8")); tf <- as.numeric(opt("final-limit", "300"))
rd <- function(ds) { fs <- list.files(file.path(cfg, ds), "\\.csv$", full.names = TRUE)
  d <- stats::setNames(lapply(fs, utils::read.csv, colClasses = "character", na.strings = "", check.names = FALSE), sub("\\.csv$", "", basename(fs))); pm_coerce(d[intersect(names(d), names(pm_schema()))]) }
rec <- utils::read.csv(file.path(eco, "stage_recipes.csv"), colClasses = c(bea_code = "character")); rec$tracked <- rec$tracked == "TRUE" | rec$tracked == TRUE
sites_f <- file.path(cfg, "pilot_us", "political", "plant_sites.csv"); sites <- utils::read.csv(sites_f, stringsAsFactors = FALSE, colClasses = c(district = "character")); sites$district[!nzchar(sites$district)] <- NA
inp <- pg_inputs(bc, gp, gy, utils::read.csv(file.path(eco, "io_multipliers.csv"), colClasses = c(bea_code = "character")), rec, sites, rd("pilot_battery_chain_trade-none")$interventions)

# --- cache: datasets and solves, keyed by everything that changes them. A stored dataset stands in for the supply-chain links scripts/61 reads:
# rebuild the stored datasets first when those links change
csvs <- function(...) list.files(file.path(...), "\\.csv$", full.names = TRUE)
builds <- c(file.path(cfg, "pilot_us", c("battery_chain.yml", "graphite_plants.yml", "battery_chain_scenarios.yml")), file.path(repo_root, "scripts", c("59_build_portfolio_graphite_dataset.R", "61_build_portfolio_battery_chain.R")),
  csvs(cfg, "pilot_battery_chain_trade-none"), file.path(repo_root, "outputs", "portfolio", "pilot_us", "graphite", c("graphite_demand_paths.csv", "us_graphite_import_split_2024.csv")))
solves <- c(file.path(cfg, "pilot_us", "goals.yml"), csvs(eco), sites_f, csvs(cfg, "pilot_battery_chain_trade-none"), csvs(cfg, "pilot_battery_chain_trade-current"), file.path(repo_root, "scripts", "101_portfolio_ideal_package.R"))
hash <- function(x) { f <- tempfile(); on.exit(unlink(f)); writeLines(as.character(x), f); substr(unname(tools::md5sum(f)), 1, 10) }
engine <- c(code[grepl("/R/portfolio/", code)], builds); eh <- hash(tools::md5sum(engine))         # what the datasets depend on
dsd <- file.path(bcd, "_runs", paste0("ideal-data-", eh)); rund <- file.path(bcd, "_runs", paste0("ideal-", hash(tools::md5sum(c(code, builds, solves)))))
for (d in c(dsd, rund, od)) dir.create(d, recursive = TRUE, showWarnings = FALSE)

# --- one combination of duties: a vector of levels, one per product. "today" is the actual package in force
lev <- as.numeric(unlist(id$duty_levels)); prod <- id$products; np <- length(prod); key <- function(v) paste0("srch", paste(v, collapse = ""))
duties <- function(k) { v <- lev[as.integer(strsplit(sub("^srch", "", k), "")[[1]])]; o <- list(); for (i in seq_len(np)) for (s in prod[[i]]) o[[s]] <- v[i]; o }
rscript <- file.path(R.home("bin"), "Rscript"); run_script <- function(s, a) system2(rscript, c(shQuote(file.path(repo_root, "scripts", s)), a), stdout = FALSE, stderr = FALSE)
gprice <- function(d) sprintf("srch%03.0f%s", 1000 * d, substr(eh, 1, 4))
gname <- function(d) if (d <= 0) "pilot_graphite_china_parity_learn-central_allied-central" else sprintf("pilot_graphite_%s_learn-central_allied-central", gprice(d))
build_graphite <- function(d) { if (d <= 0) return(invisible()); f <- tempfile(fileext = ".yml"); on.exit(unlink(f)); tr <- bc$trade; tr$regimes$x <- list(aam = d); p <- gprice(d)
  yaml::write_yaml(stats::setNames(list(gp$price_scenarios$china_parity + pm_trade_prices(tr, "x", bc$intensity)[["aam"]]), paste0("price_scenarios.", p)), f)
  if (run_script("59_build_portfolio_graphite_dataset.R", c(paste0("--price=", p), "--learning=central", "--allied=central", paste0("--override=", f))) != 0) stop("graphite dataset failed at duty ", d) }
dataset <- function(k) { f <- file.path(dsd, paste0(k, ".rds")); if (file.exists(f)) return(readRDS(f)); d <- duties(k); nm <- paste0("pilot_battery_chain_trade-", k)
  o <- tempfile(fileext = ".yml"); on.exit(unlink(o)); yaml::write_yaml(stats::setNames(list(d), paste0("trade.regimes.", k)), o)
  st <- run_script("61_build_portfolio_battery_chain.R", c(paste0("--trade=", k), paste0("--override=", o), paste0("--graphite-dataset=", gname(d$aam)))); if (st != 0) stop("dataset failed: ", k)
  sf <- file.path(cfg, paste0("scenarios_", nm, ".yml")); r <- list(data = rd(nm), y = yaml::read_yaml(sf)); saveRDS(r, f)
  unlink(file.path(cfg, nm), recursive = TRUE); unlink(c(sf, file.path(bcd, paste0(c("chain_packages_", "trade_effects_", "trade_market_response_"), nm, ".csv")))); r }
package <- function(k) { i2 <- inp; if (k == "today") { r <- list(data = rd("pilot_battery_chain_trade-current"), y = yaml::read_yaml(file.path(cfg, "scenarios_pilot_battery_chain_trade-current.yml"))); reg <- "current" } else {
  r <- dataset(k); i2$bc$trade$regimes[[k]] <- duties(k); reg <- k }; pg_package(r$data, r$y, reg, i2, id$credit_levels) }

room <- function(k) { tr <- bc$trade; tr$regimes$x <- duties(k); min(pg_duty_room(tr, "x", bc$intensity)) }
allowed <- function(ks) ks[vapply(ks, room, 0) >= -gy$max_squeeze_share]                        # no squeeze on US makers

# --- solving: one job is one combination and a set of questions. A question: list(name, basis, maximize, minimums, balance)
at <- new.env(); models <- function(k, b) { if (!identical(at$k, k)) { at$k <- k; at$p <- package(k); at$m <- list() }
  if (is.null(at$m$gross)) { sc <- at$p$sc; sc$fiscal$budget <- budget; at$m$gross <- pg_add_goals(pm_build_model(at$p$data, sc), at$p$g) }
  if (is.null(at$m[[b]])) at$m[[b]] <- if (b == "idle") { m <- at$m$gross; j <- grepl("^budget\\[", m$row$name); m$row$rhs[j] <- 0; m } else pg_net_budget(at$m$gross, if (b == "change") today_revenue else 0)
  at$m[[b]] }
stamp <- function(j, q) file.path(rund, paste0(j$k, "-", hash(deparse(list(q, budget, j$stage))), ".rds"))   # q includes the start and the value to reach
job <- function(j) lapply(j$qs, function(q) { f <- stamp(j, q); if (file.exists(f)) return(readRDS(f)$row); m <- models(j$k, q$basis); final <- j$stage == "final"; idle <- is.null(q$maximize) && is.null(q$balance)
  unit <- function(f) readRDS(file.path(rund, f))$units; from <- if (!is.null(q$start)) unit(q$start); starts <- if (length(q$starts)) lapply(q$starts, unit) else if (final && !is.null(from)) list(from) else list(); long <- NULL
  if (final && !idle) { long <- pg_solve(m, maximize = q$maximize, targets = q$minimums %||% list(), balance = q$balance, time_limit_s = tf, quick = TRUE)   # the full solver: a ceiling, and perhaps a better start
    if (long$status == "optimal") { u <- pg_units(m, long$x); from <- if (is.null(from)) u else pmax(u, from[names(u)], na.rm = TRUE) } }
  s <- if (idle) pg_solve(m, time_limit_s = tf) else pg_solve_fast(m, maximize = q$maximize, targets = q$minimums %||% list(), balance = q$balance, start = from, starts = starts, need = q$need, quick = !final, limit = if (j$stage == "quick") tl else 2 * tl, cycles = c(quick = 1, longer = 2, polish = 2, final = 3)[[j$stage]])
  ok <- s$status == "optimal"; r <- data.frame(question = q$name, basis = q$basis, combination = j$k, stage = j$stage, status = s$status, ceiling = s$bound %||% NA_real_, value = if (!ok || idle) NA_real_ else if (!is.null(q$balance)) s$progress else pg_value(m, s$x, q$maximize), file = basename(f))
  z <- list(row = r, units = if (ok) pg_units(m, s$x)); if (final && ok) { p <- at$p; rp <- pg_report(m, s$x); rv <- pg_duty_by_year(m, attr(rp, "x")); ds <- (1 + p$sc$discount_rate)^-(m$years - m$years[1]); rp$duty_revenue_pv <- sum(rv * ds)
    rp$market_credit_pv <- p$g$regime$market_credit_pv; rp$net_federal_pv <- rp$fiscal_pv + rp$market_credit_pv - rp$duty_revenue_pv; rp$national_cost_pv <- pg_national_cost(rp$net_value_pv, p$g$regime, p$sc$mcpf, rp$duty_revenue_pv - rp$market_credit_pv, p$g$regime$foreign_rent_pv - pm_trade_pv(0, rp$rent_saved_2035, bc$trade$pv))
    most <- if (is.null(long)) NA_real_ else min(long$bound, s$bound, na.rm = TRUE)
    z$run <- cbind(r[, c("question", "basis", "combination", "value")], most_with_these_duties = most, cheapest = isTRUE(s$cheapest), rp); z$portfolio <- pg_portfolio(m, s$x); z$revenue <- rv }
  saveRDS(z, f); r })
group <- function(todo, stage, n) { by <- split(todo, vapply(todo, function(z) z$k, "")); unlist(lapply(by, function(z) { qs <- lapply(z, `[[`, "q"); qs <- qs[order(vapply(qs, `[[`, "", "basis"))]
  lapply(split(qs, ceiling(seq_along(qs) / n)), function(w) list(k = z[[1]]$k, qs = unname(w), stage = stage)) }), recursive = FALSE, use.names = FALSE) }

t0 <- Sys.time(); say <- function(...) message(sprintf("[%4.0f min] ", as.numeric(difftime(Sys.time(), t0, units = "mins"))), sprintf(...))
today_revenue <- package("today")$g$duty; today_revenue <- colSums(today_revenue$by_year) - today_revenue$market_credit
cl <- parallel::makePSOCKcluster(workers); on.exit(parallel::stopCluster(cl))
gd <- setdiff(lev, 0); tmp_graphite <- file.path(cfg, vapply(gd, gname, "")); need_g <- gd[!dir.exists(tmp_graphite)]
parallel::clusterExport(cl, setdiff(ls(), c("cl", "t0"))); invisible(parallel::clusterEvalQ(cl, load_code()))
invisible(parallel::parLapplyLB(cl, need_g, build_graphite, chunk.size = 1))
prepare <- function(ks) { ks <- unique(ks); if (!length(ks)) return(0); ks <- ks[!file.exists(file.path(dsd, paste0(ks, ".rds")))]; if (length(ks)) invisible(parallel::parLapplyLB(cl, ks, function(k) { dataset(k); TRUE }, chunk.size = 1)); length(ks) }
solve_all <- function(todo, stage = "quick", n = if (stage == "quick") 4 else 1) unlist(parallel::parLapplyLB(cl, group(todo, stage, n), job, chunk.size = 1), recursive = FALSE)
note <- function(r) do.call(rbind, r)

# --- the search
snap <- function(reg) vapply(prod, function(s) which.min(abs(lev - bc$trade$regimes[[reg]][[s[[1]]]])), integer(1))
set.seed(id$seed); menu <- unique(allowed(vapply(unlist(bc$trade$choice$regimes), function(r) key(snap(r)), "")))
draws <- setdiff(allowed(unique(replicate(20 * id$random_starts, key(sample.int(length(lev), np, replace = TRUE))))), menu)[seq_len(id$random_starts)]
total <- function(k) sum(unlist(duties(k)))
gain <- function(v) id$min_gain * max(1, abs(v))
# the best so far: the lowest duties among answers within `min_gain` of the best
leader <- function(d, n = 1) { d <- d[d$status == "optimal", ]; if (!nrow(d)) return(character(0)); d <- d[order(-d$value), ]; d <- d[!duplicated(d$combination), ]
  near <- d$value >= max(d$value) - gain(max(d$value)); o <- order(!near, ifelse(near, vapply(d$combination, total, 0), 0), -d$value); d$combination[o][seq_len(min(n, nrow(d)))] }
# next to a combination: one product one step up or down, at zero or at the top; or every product capped at one level
near <- function(k) { v <- as.integer(strsplit(sub("^srch", "", k), "")[[1]]); n <- length(lev); one <- unlist(lapply(seq_len(np), function(i) vapply(setdiff(unique(pmin(n, pmax(1, c(v[i] - 1, v[i] + 1, 1, n)))), v[i]), function(l) { v[i] <- l; key(v) }, "")))
  allowed(setdiff(unique(c(one, vapply(seq_along(lev), function(l) key(pmin(v, l)), ""))), k)) }
# start from the best portfolio so far. What a combination has to reach to replace the leader: within `min_gain` of the best if its duties are lower, `min_gain` above it if not
aim <- function(k, q, z) { ld <- leader(z)[1]; if (!is.na(ld)) { z <- z[z$status == "optimal", ]; best <- max(z$value); q$need <- if (total(k) < total(ld)) best - gain(best) else if (k == ld) NULL else best + gain(best); q$start <- z$file[which.max(z$value)] }; list(k = k, q = q) }
search <- function(qs, rounds = 12) {
  tag <- vapply(qs, function(q) paste(q$name, q$basis), ""); of <- function(d, i) d[paste(d$question, d$basis) == tag[i], ]; from <- lapply(qs, function(q) character(0)); again <- from
  nb <- prepare(c(menu, draws)); d <- note(solve_all(unlist(lapply(menu, function(k) lapply(qs, function(q) list(k = k, q = q))), recursive = FALSE))); say("menu: %d combinations, %d questions", length(menu), length(qs))
  d <- rbind(d, note(solve_all(unlist(lapply(draws, function(k) lapply(seq_along(qs), function(i) aim(k, qs[[i]], of(d, i)))), recursive = FALSE)))); say("random starts: %d combinations (%d datasets built)", length(draws), nb)
  for (r in seq_len(rounds)) { todo <- list(); long <- list()
    for (i in seq_along(qs)) { z <- of(d, i); top <- setdiff(leader(z, if (r == 1) 2 else 1), from[[i]])
      if (length(top)) { from[[i]] <- c(from[[i]], top); todo <- c(todo, lapply(setdiff(unique(unlist(lapply(top, near))), z$combination), aim, q = qs[[i]], z = z)); next }
      # nothing nearby is better: solve the leader and the five closest contenders again, for longer
      ok <- z[z$status == "optimal", ]; ok <- ok[order(-ok$value), ]; ok <- ok[!duplicated(ok$combination), ]; h <- setdiff(union(leader(z)[1], ok$combination[ok$value >= max(ok$value, -Inf) - 5 * gain(max(ok$value, 0))][1:6]), c(NA, again[[i]]))
      if (length(again[[i]]) < 12) { again[[i]] <- c(again[[i]], h); long <- c(long, lapply(h, function(k) { a <- aim(k, qs[[i]], z); a$q$need <- NULL; a })) } }
    if (!length(todo) && !length(long)) break
    nb <- prepare(vapply(todo, `[[`, "", "k")); n1 <- length(todo); if (n1) d <- rbind(d, note(solve_all(todo))); if (length(long)) d <- rbind(d, note(solve_all(long, "longer")))
    if (r == rounds) say("stopped at the round limit: some questions were still moving")
    say("round %d: %d solves, %d longer ones, %d datasets built", r, n1, length(long), nb) }
  d }
# every contender gets every leading portfolio to work from; when that finds a new leader, the combinations next to it are tried too
polish <- function(qs, d, rounds = 6) { done <- list()
  pick <- function(z) { z <- z[z$status == "optimal", ]; z <- z[order(-z$value), ]; z[!duplicated(z$combination), ] }
  for (r in seq_len(rounds)) { todo <- list(); fresh <- list(); was <- list()
    for (i in seq_along(qs)) { q <- qs[[i]]; z <- pick(d[d$question == q$name & d$basis == q$basis, ]); if (!nrow(z)) next; best <- max(z$value); was[[i]] <- best
      z <- z[z$value >= best - id$contender_gap * max(1, abs(best)) & z$ceiling >= best - gain(best), ]
      if (r > 1) fresh <- c(fresh, lapply(setdiff(near(leader(z)[1]), d$combination[d$question == q$name & d$basis == q$basis]), aim, q = q, z = z))
      z <- z[seq_len(min(nrow(z), id$contenders)), ]; pool <- z$file[!duplicated(lapply(z$file, function(f) { u <- readRDS(file.path(rund, f))$units; u[grepl("_DOM_|_NAT_", names(u))] }))]; pool <- pool[seq_len(min(length(pool), id$leading_portfolios))]
      for (k in z$combination) { seen <- done[[paste(q$name, q$basis, k)]]; if (all(pool %in% seen)) next; done[[paste(q$name, q$basis, k)]] <- c(seen, pool); a <- q; a$start <- z$file[z$combination == k]; a$starts <- unique(c(a$start, pool)); todo <- c(todo, list(list(k = k, q = a))) } }
    if (!length(todo) && !length(fresh)) break
    nb <- prepare(vapply(fresh, `[[`, "", "k")); if (length(fresh)) d <- rbind(d, note(solve_all(fresh))); if (length(todo)) d <- rbind(d, note(solve_all(todo, "polish")))
    up <- vapply(seq_along(qs), function(i) if (i > length(was) || is.null(was[[i]])) 0 else max(d$value[d$question == qs[[i]]$name & d$basis == qs[[i]]$basis], na.rm = TRUE) / was[[i]] - 1, 0); up <- up * sign(vapply(seq_along(qs), function(i) if (i > length(was) || is.null(was[[i]])) 1 else was[[i]], 0))
    say("polish %d: %d solves, %d new combinations (%d datasets built); best answers rose by up to %.2f%% (%s)", r, length(todo), length(fresh), nb, 100 * max(up), paste(qs[[which.max(up)]]$name, qs[[which.max(up)]]$basis))
    if (r == rounds) say("polish stopped at the round limit") }
  d }
goals <- unlist(gy$goals); only <- strsplit(opt("questions", ""), ",")[[1]]; ob <- strsplit(opt("basis", ""), ",")[[1]]
want <- function(b) { w <- unlist(id$basis[[b]]); if (identical(w, "all")) w <- c(goals, names(id$with_minimums), "balanced"); if (length(only)) w <- intersect(w, only); w }
bases <- names(id$basis); if (length(ob)) bases <- intersect(bases, ob); bg <- unlist(gy$balance_goals)
qs <- unlist(lapply(bases, function(b) { w <- want(b); w <- if ("balanced" %in% w) union(w, bg) else w; lapply(setdiff(w, "balanced"), function(n) if (n %in% goals) list(name = n, basis = b, maximize = n) else
  c(list(name = n, basis = b), list(maximize = id$with_minimums[[n]]$maximize, minimums = id$with_minimums[[n]]$minimums))) }), recursive = FALSE)
got <- function(rows) lapply(rows, function(r) readRDS(file.path(rund, r$file)))
d1 <- polish(qs, search(qs)); idle <- got(solve_all(list(list(k = "today", q = list(name = "today", basis = "idle"))), "final"))[[1]]; today <- idle$run
bq <- unlist(lapply(bases, function(b) if ("balanced" %in% want(b)) list(list(name = "balanced", basis = b, balance = do.call(rbind, lapply(bg, function(g) { z <- d1[d1$question == g & d1$basis == b & d1$status == "optimal", ]
  data.frame(goal = g, start = today[[g]], best = max(z$value)) }))))), recursive = FALSE)
if (length(bq)) d1 <- rbind(d1, polish(bq, search(bq)))
fin <- lapply(c(qs, bq), function(q) { z <- d1[d1$question == q$name & d1$basis == q$basis & d1$status == "optimal", ]; k <- leader(z)[1]; if (is.na(k)) { say("NO ANSWER: %s, %s", q$name, q$basis); return(NULL) }
  z <- z[z$combination == k, ]; q$start <- z$file[which.max(z$value)]; list(k = k, q = q) }); fin <- Filter(Negate(is.null), fin)
res <- c(list(idle), got(solve_all(fin, "final"))); for (r in res) if (is.null(r$run)) say("NO FINAL ANSWER: %s, %s", r$row$question, r$row$basis); res <- Filter(function(r) !is.null(r$run), res); say("final solves done")
# a final solve well above the search means the losing combinations were judged on weak solves too
for (r in res[-1]) { al <- d1$value[d1$question == r$run$question & d1$basis == r$run$basis & d1$combination == r$run$combination & d1$status == "optimal"]; if (r$run$value > max(al) + gain(max(al))) say("LOOSE SEARCH: %s, %s: %.4g in the search, %.4g in the final solve", r$run$question, r$run$basis, max(al), r$run$value) }

# --- write
bind <- function(x) { x <- Filter(Negate(is.null), x); cols <- unique(unlist(lapply(x, names))); do.call(rbind, lapply(x, function(d) { for (cc in setdiff(cols, names(d))) d[[cc]] <- NA; d[, cols, drop = FALSE] })) }
out <- bind(lapply(res, function(r) { k <- r$run$combination; dv <- if (k == "today") bc$trade$regimes$current else duties(k); z <- r$run
  for (n in names(prod)) z[[paste0("duty_", n)]] <- as.numeric(dv[[prod[[n]][[1]]]]); al <- d1[d1$question == z$question & d1$basis == z$basis, ]
  z$federal_change_pv <- z$net_federal_pv - today$net_federal_pv                      # against today's duties and no new money
  z$best_in_search <- if (nrow(al)) max(al$value, z[["value"]], na.rm = TRUE) else NA_real_   # any duties; above `value` when lower duties came within `min_gain`
  # least_room (not budget room): the smallest gap at any US stage between what duties add to its price and to its input costs, as a share of the Chinese price
  z$combinations_tried <- length(unique(al$combination)); z$least_room <- if (k == "today") min(pg_duty_room(bc$trade, "current", bc$intensity)) else room(k); cbind(budget_usd_m = budget, z) }))
sg <- function(d) { n <- vapply(d, is.numeric, logical(1)); d[n] <- lapply(d[n], function(v) ifelse(abs(v) < 1e-5, 0, signif(v, 6))); d }
w <- function(d, f) utils::write.csv(sg(d), file.path(od, f), row.names = FALSE, na = "")
w(out, "ideal_packages.csv"); w(bind(lapply(res, function(r) if (!is.null(r$portfolio)) cbind(question = r$run$question, basis = r$run$basis, combination = r$run$combination, r$portfolio))), "ideal_portfolios.csv")
sr <- d1; for (i in seq_len(np)) sr[[paste0("duty_", names(prod)[i])]] <- vapply(sr$combination, function(k) lev[as.integer(substr(k, 4 + i, 4 + i))], 0); w(sr[, names(sr) != "file"], "ideal_search.csv")
unlink(file.path(repo_root, "outputs", "portfolio", "pilot_us", "graphite", paste0("graphite_dataset_packages_", basename(tmp_graphite), ".csv")))
unlink(tmp_graphite, recursive = TRUE)                                                 # graphite datasets this script made for the search
options(width = 300); print(out[, c("question", "basis", paste0("duty_", names(prod)), "credit_ev_usd_kwh", "credit_storage_usd_kwh", "value", "best_in_search", "most_with_these_duties", goals, "fiscal_pv", "duty_revenue_pv", "net_federal_pv", "federal_change_pv", "national_cost_pv", "cheapest")], digits = 3, row.names = FALSE)
say("%d combinations, %d solves", length(unique(d1$combination)), nrow(d1))
