# NEIS integration, step 2: solve the comparison portfolios with PAM's own engine, under each evidence case.
# Every case is a scratch copy of PAM with some inputs changed (config/neis_integration/usa_batteries/portfolios.yml); the
# repository's datasets are never touched. Writes outputs/neis_integration/usa_batteries/portfolios/: runs, stages, projects,
# packages (.csv) and run_manifest.json.
# Usage: Rscript scripts/neis_integration/02_run_portfolios.R [--workers=6] [--cases=central,strict]
fa <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]); source(file.path(dirname(fa), "_common.R")); ni_source_all()
workers <- as.integer(ni_opt("workers", "6")); only <- ni_opt("cases", "")
pc <- ni_yaml(ni_cfg(ni_case_dir, "portfolios.yml")); prm <- ni_yaml(ni_cfg(ni_case_dir, "parameters.yml")); chain <- ni_yaml(ni_cfg(ni_case_dir, "chain.yml"))
links <- ni_require_inputs(); ladder <- ni_csv(ni_out("links", "supply_ladder.csv")); law <- pc$existing_law; il <- ni_csv(ni_out("links", "instrument_links.csv"))
work <- Sys.getenv("OPSI_NI_WORK_DIR", tempfile("ni_runs_")); dir.create(work, recursive = TRUE, showWarnings = FALSE)
grid <- do.call(rbind, lapply(pc$runs, function(r) expand.grid(case = unlist(r$cases), portfolio = unlist(r$portfolios), stringsAsFactors = FALSE)))
if (nzchar(only)) grid <- grid[grid$case %in% strsplit(only, ",")[[1]], ]

build_case <- function(cs) {
  k <- pc$cases[[cs]]; root <- file.path(work, cs); ni_pam_copy(root); lc <- prm$learning_cases[[k$learning]]
  o <- list(); go <- list()
  if (k$learning != "model_central") o <- ni_learning_override(lc, names(chain$capabilities))
  g <- ni_partner_graphite(ladder, k$partner_graphite); if (!is.null(g)) { o[["baseline.central.graphite.par.2030"]] <- g; o[["baseline.central.graphite.par.2035"]] <- g }
  if (identical(k$partner_precursor, "none")) { o[["baseline.central.pcam.par.2030"]] <- 0; o[["baseline.central.pcam.par.2035"]] <- 0 }
  if (!is.null(k$law)) { x <- ni_existing_law_inputs(ni_law_terms(law, pc$law_readings[[k$law]])); o <- c(o, x$chain); go <- x$graphite }
  ga <- c(paste0("--learning=", lc$graphite_case), "--allied=central"); if (length(go)) ga <- c(ga, paste0("--override=", shQuote(ni_write_override(go, file.path(root, "graphite_override.yml")))))
  ni_pam_script(root, "59_build_portfolio_graphite_dataset.R", ga)
  gds <- list.files(file.path(root, "config/portfolio"), "^pilot_graphite_china_parity.*allied-central$"); stopifnot(length(gds) == 1)
  a <- c(paste0("--graphite-dataset=", gds), if (length(o)) c(paste0("--override=", shQuote(ni_write_override(o, file.path(root, "override.yml")))), paste0("--tag=", gsub("_", "-", cs))))
  ni_pam_script(root, "61_build_portfolio_battery_chain.R", a)
  nm <- list.files(file.path(root, "config/portfolio"), "^pilot_battery_chain"); stopifnot(length(nm) == 1); c(root = root, name = nm)
}
solve_one <- function(i) {
  g <- grid[i, ]; b <- built[[g$case]]; ds <- ni_pam_load(b[["root"]], b[["name"]]); pf <- pc$portfolios[[g$portfolio]]; t0 <- Sys.time()
  sc <- ni_scenario(ds$cfg, pf, pc$cases[[g$case]], ds$data$interventions, pc$law_readings, il)
  d <- ds$data; d$interventions <- d$interventions[d$interventions$intervention_id %in% ni_portfolio_options(d$interventions, pf$options, pf$plants, pc$cases[[g$case]]$options_off), ]
  r <- pm_run(d, sc, duals = FALSE); z <- ni_read_run(r, pm_apply_overrides(d, sc), sc, list(case = g$case, portfolio = g$portfolio))
  z$run$seconds <- round(as.numeric(difftime(Sys.time(), t0, units = "secs"))); z
}
cl <- parallel::makePSOCKcluster(min(workers, nrow(grid))); on.exit(parallel::stopCluster(cl))
common <- ni_path("scripts/neis_integration/_common.R")
parallel::clusterExport(cl, c("common", "pc", "prm", "chain", "ladder", "law", "il", "work", "grid", "build_case", "solve_one"))
invisible(parallel::clusterEvalQ(cl, { root0 <- dirname(dirname(dirname(common))); old <- setwd(root0); source(common); setwd(old); ni_source_all() }))
cases <- unique(grid$case); built <- stats::setNames(parallel::clusterApplyLB(cl, cases, function(cs) tryCatch(build_case(cs), error = function(e) conditionMessage(e))), cases)
bad <- vapply(built, length, integer(1)) != 2; if (any(bad)) stop("case failed to build: ", paste(names(built)[bad], unlist(built[bad]), collapse = " | "))
parallel::clusterExport(cl, "built")
res <- parallel::clusterApplyLB(cl, seq_len(nrow(grid)), function(i) tryCatch(solve_one(i), error = function(e) list(run = data.frame(case = grid$case[i], portfolio = grid$portfolio[i], status = paste("error:", conditionMessage(e))))))
stack <- function(k) { x <- Filter(Negate(is.null), lapply(res, `[[`, k)); cols <- unique(unlist(lapply(x, names))); do.call(rbind, lapply(x, function(d) { for (c in setdiff(cols, names(d))) d[[c]] <- NA; d[, cols] })) }
runs <- stack("run"); runs$inputs_id <- links$inputs_id
pk <- do.call(rbind, lapply(cases, function(cs) { l <- ni_pam_load(built[[cs]][["root"]], built[[cs]][["name"]]); cols <- c("intervention_id", "capability_id", "p_invest", "strike_usd_t", "breakeven_price", "gross_capacity", "additionality", "competitive_share")
  do.call(rbind, lapply(l[c("packages", "graphite_packages")], function(x) { for (k in setdiff(cols, names(x))) x[[k]] <- NA; cbind(case = cs, x[, cols]) })) })); rownames(pk) <- NULL
if (!nzchar(only)) { ni_require_inputs(links)   # again: nothing may have changed while the runs were being solved
  ni_write(runs, ni_out("portfolios", "runs.csv")); ni_write(stack("stages"), ni_out("portfolios", "stages.csv")); ni_write(stack("projects"), ni_out("portfolios", "projects.csv")); ni_write(pk, ni_out("portfolios", "packages.csv"))
  writeLines(jsonlite::toJSON(list(inputs_id = links$inputs_id, solver = if (requireNamespace("highs", quietly = TRUE)) "HiGHS" else "GLPK", r_version = R.version.string, runs = nrow(runs), not_solved = sum(runs$status != "optimal"),
    time_limited = sum(runs$time_limited, na.rm = TRUE), tables = ni_table_hashes(ni_out("portfolios"), c("runs.csv", "stages.csv", "projects.csv", "packages.csv")), engine = ni_engine_hashes(), functions = ni_function_hashes(), made_from = ni_hash_made_from("scripts/neis_integration/02_run_portfolios.R")), auto_unbox = TRUE, pretty = TRUE), ni_out("portfolios", "run_manifest.json"), useBytes = TRUE)
}
print(runs[, intersect(c("case", "portfolio", "status", "time_limited", "coverage_cells_min", "coverage_nmc_cells", "coverage_lfp_cells", "fiscal_pv", "ev_value_lost", "ev_value_kept_shared", "us_offers", "investment_induced", "shortfall", "seconds"), names(runs))], digits = 4, row.names = FALSE)
unlink(work, recursive = TRUE)
