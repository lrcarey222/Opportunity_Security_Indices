# NEIS integration, step 5: what each PAM correction of 2026-12-22, 2026-12-23 and 2026-12-28 changed, one fault at a time.
# The first four fixes landed in one commit (11ae8eaf), so no intermediate version exists. This script copies today's engine, config and
# builders to a scratch tree, puts ONE OR MORE old behaviours back, rebuilds the battery dataset and solves it. The legacy
# pieces are read from git (11afa2d9), never kept in R/portfolio.
#
# Factors (TRUE = the old, faulty behaviour is put back):
#   learning   plants started together learned from each other (now: only from finished plants, pm_follow_on_rows)
#   contract   sponsors were paid the contract price for the plant's life, taxpayers were charged 15 years
#   credit45x  every plant got about 3.5 years of 45X (cells, electrode materials; 4.5 lithium) whatever year it opened
#   scoring    45X was charged in full for supported plants, including the part unsupported plants would have claimed anyway
#   precursor  partner precursor counted twice: inside partner cathode, and as supply for US cathode plants (PAM's named case precursor_twice)
#   stockpile  90% of a stockpile's price came back on the day of purchase (PAM's named case stockpile_undiscounted)
#   allied     the changes of 28 December together: allied iron phosphate counted as lithium, purchase contracts always delivered in full, and at most
#              12 US LFP cathode plants (PAM's named case before_2026_12_28). The first two make 80% cost more, lifting the limit makes it reachable
# Tested on their own, because they cannot move the central cost of a coverage floor:
#   timing     cutoff protection counted from 2031 (EVVALUE_EXPECTED scenario only)
#   market     plants the market builds under a better 45X were not added (only when the credit is changed, --override)
#
# Writes outputs/neis_integration/usa_batteries/pam_faults/: states.csv (every solve), attribution.csv (Shapley shares), timing.csv, market.csv, manifest.json.
# Usage: Rscript scripts/neis_integration/05_pam_fault_decomposition.R [--workers=5] [--part=factorial|timing|market|all]

repo_root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE); starts <- c(if (length(fa)) dirname(sub("^--file=", "", fa[1])), getwd())
  for (s in starts) { d <- normalizePath(s, winslash = "/", mustWork = FALSE); repeat { if (dir.exists(file.path(d, "R", "portfolio"))) return(d); if (dirname(d) == d) break; d <- dirname(d) } }
  stop("Cannot find the repo root.")
})
opt <- function(n, default) { a <- grep(paste0("^--", n, "="), commandArgs(TRUE), value = TRUE); if (length(a)) sub(paste0("^--", n, "="), "", a[1]) else default }
workers <- as.integer(opt("workers", "5")); part <- opt("part", "all")
legacy <- "11afa2d9"
out_dir <- file.path(repo_root, "outputs", "neis_integration", "usa_batteries", "pam_faults"); dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
work <- Sys.getenv("OPSI_NI_WORK_DIR", tempfile("ni_faults_")); dir.create(work, recursive = TRUE, showWarnings = FALSE)
rscript <- file.path(R.home("bin"), "Rscript")

git_file <- function(path) {
  x <- system2("git", c("-C", shQuote(repo_root), "show", paste0(legacy, ":", path)), stdout = TRUE, stderr = FALSE)
  if (!length(x)) stop("cannot read ", path, " at ", legacy, " (is the commit in this clone?)")
  enc2utf8(x)
}
# source text of one top-level function in a file
fun_text <- function(lines, name) {
  tf <- tempfile(fileext = ".R"); writeLines(lines, tf, useBytes = TRUE); on.exit(unlink(tf))
  ex <- parse(tf, keep.source = TRUE)
  k <- which(vapply(ex, function(e) is.call(e) && identical(e[[1]], as.name("<-")) && identical(e[[2]], as.name(name)), logical(1)))
  if (length(k) != 1) stop("function not found once: ", name)
  as.character(attr(ex, "srcref")[[k]])
}
replace_once <- function(file, from, to) {
  x <- readLines(file, warn = FALSE); n <- which(vapply(x, function(l) grepl(from, l, fixed = TRUE), logical(1)))
  if (length(n) != 1) stop("expected exactly one match in ", basename(file), ": ", substr(from, 1, 60))
  x[n] <- sub(from, to, x[n], fixed = TRUE); writeLines(x, file, useBytes = TRUE)
}
append_text <- function(file, lines) writeLines(c(readLines(file, warn = FALSE), "", lines), file, useBytes = TRUE)

# old learning on top of today's row builder: every plant k of one start costs k^b, strikes and support recomputed per plant
legacy_learning <- '
pm_cfd_programme <- (function(now) { force(now); function(id, label_fmt, plant0, n_max, lpo_fun, cfp_fun, ctx, us_share = 1, offtake_share = 1, us_45x = TRUE, cross = TRUE, extra = list(), p0 = NULL) {
  b <- now(id, label_fmt, plant0, n_max, lpo_fun, cfp_fun, ctx, us_share, offtake_share, us_45x, cross, extra, p0)
  lc <- ctx$learning %||% list(b = 0); if (lc$b == 0 || !cross || n_max < 2) return(b)
  y <- (extra$earliest_start %||% 2027) + max(1, plant0$build_years)
  ns <- lapply(seq_len(n_max), function(k) {
    p <- pm_ctx_learning(plant0, ctx, k, cross); l <- pm_pol_at(lpo_fun, p, y); cfp <- pm_pol_at(cfp_fun, p, y)
    if (!us_45x) { l$production_incentive <- 0; cfp <- list(production_incentive = 0) }
    s <- pm_cfd_strike(p, l, cfp, ctx)
    n <- pm_plant_numbers(p, utils::modifyList(l, list(offtake_share = 1, offtake_price = s, floor_years = 15)), cfp, ctx, us_share, offtake_share, us_45x)
    be <- if (!is.null(ctx$competitive_margin)) pm_breakeven_price(utils::modifyList(p, list(price = ctx$market)), list()) else NA_real_
    n$competitive <- if (is.null(ctx$competitive_margin) || !us_45x) 0 else as.numeric(is.finite(be) && be <= (1 + ctx$competitive_margin) * ctx$market)
    n
  })
  rel <- function(f) vapply(ns, function(x) if (ns[[1]][[f]] > 0) x[[f]] / ns[[1]][[f]] else 1, numeric(1))
  b$tranche_cost_mult <- paste(sprintf("%.4f", rel("pv")), collapse = ";"); b$investment_mult <- paste(sprintf("%.4f", rel("inv")), collapse = ";")
  b$competitive_by_tranche <- paste(vapply(ns, function(x) sprintf("%g", x$competitive), character(1)), collapse = ";")
  b
} })(pm_cfd_programme)
pm_follow_on_rows <- function(...) list()'

copy_tree <- function(root) {
  for (d in c("R/portfolio", "config/portfolio/pilot_us", "outputs/portfolio/pilot_us/graphite", "outputs/neis_integration/usa_batteries/links")) {
    dir.create(file.path(root, d), recursive = TRUE, showWarnings = FALSE)
    fs <- list.files(file.path(repo_root, d), full.names = TRUE); file.copy(fs[!dir.exists(fs)], file.path(root, d), overwrite = TRUE)
  }
  dir.create(file.path(root, "outputs/portfolio/pilot_us/battery_chain"), recursive = TRUE, showWarnings = FALSE); dir.create(file.path(root, "scripts"), showWarnings = FALSE)
  file.copy(file.path(repo_root, "scripts", c("59_build_portfolio_graphite_dataset.R", "61_build_portfolio_battery_chain.R")), file.path(root, "scripts"), overwrite = TRUE)
}
# put the packages block of the old config back (text, so YAML numbers stay as written)
old_packages <- function(path, file) {
  block <- function(x) { a <- grep("^packages:", x); z <- grep("^[A-Za-z_]+:", x); c(a, min(c(z[z > a], length(x) + 1)) - 1) }
  new <- readLines(file, warn = FALSE); old <- git_file(path); i <- block(new); j <- block(old)
  writeLines(c(new[seq_len(i[1] - 1)], old[j[1]:j[2]], new[-seq_len(i[2])]), file, useBytes = TRUE)
}
old_case <- function(st) paste(c("precursor_twice", "stockpile_undiscounted", "before_2026_12_28")[c(st$precursor, st$stockpile, st$allied)], collapse = ",")
ds_name <- function(st) paste0("pilot_battery_chain", if (nzchar(old_case(st))) paste0("_", gsub(",", "_", old_case(st))) else "")   # scripts/61 adds the cases to the name
build_state <- function(root, st, args = character(0)) {
  copy_tree(root); if (nzchar(old_case(st))) args <- c(args, paste0("--case=", old_case(st)))
  if (st$contract) append_text(file.path(root, "R/portfolio/pm_econ.R"), pieces$cashflows)
  if (st$credit45x) for (f in c("battery_chain.yml", "graphite_plants.yml")) { writeLines(pieces[[f]], file.path(root, "config/portfolio/pilot_us", f), useBytes = TRUE) }
  if (st$scoring) {
    replace_once(file.path(root, "R/portfolio/pm_build.R"), "max(0, rate(pol) * d$p_invest_policy - rate(cfp) * min(d$p_invest_counterfactual, d$p_invest_policy))", "rate(pol) * d$p_invest_policy")
    replace_once(file.path(root, "scripts/59_build_portfolio_graphite_dataset.R"), "- (cf_pol$production_incentive %||% 0) * min(d$p_invest_counterfactual, d$p_invest_policy)", "")
  }
  if (st$learning) append_text(file.path(root, "R/portfolio/pm_build.R"), strsplit(legacy_learning, "\n")[[1]])
  run <- function(s, a) { x <- suppressWarnings(system2(rscript, c(shQuote(file.path(root, "scripts", s)), a), stdout = TRUE, stderr = TRUE)); if (!is.null(attr(x, "status"))) stop(s, " failed: ", paste(utils::tail(x, 6), collapse = " | ")) }
  run("59_build_portfolio_graphite_dataset.R", c("--learning=central", "--allied=central")); run("61_build_portfolio_battery_chain.R", args)
}
solve_state <- function(root, scenarios, name = "pilot_battery_chain", edit = NULL) {
  e <- new.env(parent = globalenv()); for (f in sort(list.files(file.path(root, "R", "portfolio"), "\\.R$", full.names = TRUE))) sys.source(f, e)
  dir <- file.path(root, "config", "portfolio", name); fs <- list.files(dir, "\\.csv$", full.names = TRUE)
  d <- stats::setNames(lapply(fs, function(f) utils::read.csv(f, colClasses = "character", na.strings = "", check.names = FALSE)), sub("\\.csv$", "", basename(fs)))
  data <- e$pm_coerce(d[intersect(names(d), names(e$pm_schema()))]); cfg <- yaml::read_yaml(file.path(root, "config", "portfolio", paste0("scenarios_", name, ".yml")))
  do.call(rbind, lapply(scenarios, function(s) {
    sc <- e$pm_compose_scenario(cfg, s); dd <- data; if (!is.null(edit)) { z <- edit(dd, sc); dd <- z$data; sc <- z$sc }
    r <- e$pm_run(dd, sc, duals = FALSE); ok <- identical(r$status, "optimal"); cv <- if (ok) r$results$coverage; cv <- if (ok) cv[cv$disruption == "ADV_CUTOFF" & cv$year == 2035 & grepl("CELLS", cv$capability_id), ]
    cr <- dd$outcome_params$value[dd$outcome_params$key == "credit_change_pv_usd_m"]
    data.frame(scenario = s, status = r$status, time_limited = isTRUE(r$time_limited), fiscal_pv = if (ok) r$results$totals$fiscal_pv else NA, coverage_min = if (ok && nrow(cv)) min(cv$coverage) else NA,
               investment = if (ok) r$results$totals$investment else NA, credit_change_pv = if (length(cr)) as.numeric(cr[1]) else 0,
               selected = if (ok) paste(sprintf("%s:%.2f", r$results$portfolio$intervention_id, r$results$portfolio$tranches_used)[!grepl("COMMITTED", r$results$portfolio$intervention_id)], collapse = ";") else "")
  }))
}
pieces <- local({
  p <- list(cashflows = fun_text(git_file("R/portfolio/pm_econ.R"), "pm_project_cashflows"))
  for (f in c("battery_chain.yml", "graphite_plants.yml")) {
    tf <- tempfile(); file.copy(file.path(repo_root, "config/portfolio/pilot_us", f), tf); old_packages(paste0("config/portfolio/pilot_us/", f), tf); p[[f]] <- readLines(tf, warn = FALSE); yaml::read_yaml(tf)
  }
  p
})

FAC <- c("learning", "contract", "credit45x", "scoring", "precursor", "stockpile", "allied"); NF <- length(FAC)
grid <- expand.grid(rep(list(c(FALSE, TRUE)), NF)); names(grid) <- FAC
key <- function(st) if (any(unlist(st))) paste(FAC[unlist(st)], collapse = "+") else "corrected"
scen <- c("CELLS50_2035", "CELLS80_2035", "B500_2035")
jobs <- list()
if (part %in% c("factorial", "all")) for (i in seq_len(nrow(grid))) jobs[[length(jobs) + 1]] <- list(kind = "factorial", st = as.list(grid[i, ]))
if (part %in% c("timing", "all")) for (old in c(FALSE, TRUE)) for (n in c(FALSE, TRUE)) jobs[[length(jobs) + 1]] <- list(kind = "timing", st = as.list(stats::setNames(rep(n, NF), FAC)), old = old)
if (part %in% c("market", "all")) for (old in c(FALSE, TRUE)) jobs[[length(jobs) + 1]] <- list(kind = "market", st = as.list(stats::setNames(rep(FALSE, NF), FAC)), old = old)

job <- function(j, id) {
  root <- file.path(work, sprintf("s%02d", id)); t0 <- Sys.time(); on.exit(unlink(root, recursive = TRUE))
  if (j$kind == "factorial") { build_state(root, j$st); r <- solve_state(root, scen, name = ds_name(j$st)) }
  if (j$kind == "timing") {
    build_state(root, j$st); bc <- yaml::read_yaml(file.path(root, "config/portfolio/pilot_us/battery_chain.yml")); pv <- bc$trade$pv
    w <- as.numeric(bc$trade$cutoff_probability_annual) * sum((1 + pv$discount)^-(seq(max(pv$first_year, 2031), pv$last_year) - pv$base_year))
    ed <- if (j$old) function(data, sc) { sc$objective$weights$vehicle_value <- round(w, 4); sc$objective$vehicle_periods <- NULL; list(data = data, sc = sc) }
    r <- solve_state(root, "EVVALUE_EXPECTED_2035", name = ds_name(j$st), edit = ed)
  }
  if (j$kind == "market") {
    bc <- yaml::read_yaml(file.path(repo_root, "config/portfolio/pilot_us/battery_chain.yml")); o <- list()   # today's rates for ten years, no phase-down
    for (k in names(bc$packages)) { o[[paste0("packages.", k, ".incentive_years")]] <- 10; o[[paste0("packages.", k, ".credit_phase")]] <- list("2030" = 1) }
    dir.create(root, recursive = TRUE, showWarnings = FALSE); ov <- file.path(root, "override.yml"); yaml::write_yaml(o, ov)
    build_state(root, j$st, c(paste0("--override=", shQuote(ov)), "--tag=better45x"))
    nm <- list.files(file.path(root, "config/portfolio"), "^pilot_battery_chain.*better45x$")
    ed <- if (j$old) function(data, sc) { data$interventions <- data$interventions[!grepl("^MARKET_", data$interventions$intervention_id), ]; data$outcome_params$value[data$outcome_params$key == "credit_change_pv_usd_m"] <- NA; list(data = data, sc = sc) }
    r <- solve_state(root, scen, name = nm, edit = ed)
  }
  cbind(kind = j$kind, state = if (j$kind == "market") "corrected" else key(j$st), old_rule = isTRUE(j$old), as.data.frame(j$st), r, minutes = round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 2))
}
cl <- parallel::makePSOCKcluster(min(workers, length(jobs)))
parallel::clusterExport(cl, setdiff(ls(globalenv()), c("cl", "part", "grid")))
res <- parallel::clusterApplyLB(cl, seq_along(jobs), function(i) tryCatch(job(jobs[[i]], i), error = function(e) data.frame(kind = jobs[[i]]$kind, state = paste("ERROR", key(jobs[[i]]$st), conditionMessage(e)))))
parallel::stopCluster(cl)
cols <- unique(unlist(lapply(res, names))); d <- do.call(rbind, lapply(res, function(x) { for (n in setdiff(cols, names(x))) x[[n]] <- NA; x[, cols] }))
bad <- grepl("^ERROR", d$state); if (any(bad)) print(d$state[bad])
w <- function(x, f) if (nrow(x)) utils::write.csv(x, file.path(out_dir, f), row.names = FALSE, na = "")
fa <- d[d$kind == "factorial" & !bad, setdiff(names(d), c("kind", "old_rule"))]; w(fa, "states.csv")
w(d[d$kind == "timing" & !bad, c("state", "old_rule", "scenario", "status", "fiscal_pv", "coverage_min", "selected")], "timing.csv")
w(d[d$kind == "market" & !bad, c("state", "old_rule", "scenario", "status", "fiscal_pv", "coverage_min", "credit_change_pv", "selected")], "market.csv")

# Shapley share of each correction: average effect of fixing it over every order in which they could have been fixed
if (nrow(fa) == 2^NF * length(scen)) {
  att <- do.call(rbind, lapply(scen, function(s) {
    x <- fa[fa$scenario == s, ]; metric <- if (s == "B500_2035") "coverage_min" else "fiscal_pv"
    v <- function(fixed) x[[metric]][apply(x[, FAC], 1, function(r) identical(unname(!as.logical(r)), FAC %in% fixed))]
    phi <- vapply(FAC, function(f) { oth <- setdiff(FAC, f); sum(vapply(0:(2^NF - 1), function(m) { S <- FAC[bitwAnd(m, 2^(seq_len(NF) - 1)) > 0]; if (f %in% S) return(0)
      factorial(length(S)) * factorial(NF - 1 - length(S)) / factorial(NF) * (v(c(S, f)) - v(S)) }, numeric(1))) }, numeric(1))
    alone <- vapply(FAC, function(f) v(f) - v(character(0)), numeric(1)); last <- vapply(FAC, function(f) v(FAC) - v(setdiff(FAC, f)), numeric(1))
    data.frame(scenario = s, metric = metric, correction = FAC, effect_average = phi, effect_if_fixed_first = alone, effect_if_fixed_last = last, all_faults = v(character(0)), corrected = v(FAC))
  }))
  w(att, "attribution.csv"); print(att, digits = 4, row.names = FALSE)
}
print(d[!bad & d$kind != "factorial", c("kind", "state", "old_rule", "scenario", "status", "fiscal_pv", "coverage_min", "credit_change_pv")], digits = 5, row.names = FALSE)
cat("max minutes per job:", max(d$minutes, na.rm = TRUE), "\n")
if (part == "all" && !any(bad)) { source(file.path(repo_root, "scripts/neis_integration/_common.R"))   # what the tables were made with; step 3 stops if it has changed
  writeLines(jsonlite::toJSON(list(legacy_commit = legacy, solves = nrow(d), tables = ni_table_hashes(out_dir, c("states.csv", "attribution.csv", "timing.csv", "market.csv")), engine = ni_engine_hashes()), auto_unbox = TRUE, pretty = TRUE), file.path(out_dir, "manifest.json"), useBytes = TRUE) }
