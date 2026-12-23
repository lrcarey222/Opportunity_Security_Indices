# Portfolio allocation model: run all scenarios and analyses for one dataset and write machine-readable outputs + charts.
# Method: docs/portfolio/PORTFOLIO_MODEL_SPEC.md. Engine: R/portfolio/ (pure). Solver: HiGHS (highs) if installed, else GLPK (Rglpk);
# force one with OPSI_PM_SOLVER=highs|glpk.
#
# Usage:
#   Rscript scripts/55_build_portfolio_model.R                 # synthetic demonstration dataset (default)
#   Rscript scripts/55_build_portfolio_model.R synthetic --quick   # scenarios only, skip frontiers/robustness
# Environment: OPSI_PM_OUT_DIR (default outputs/portfolio); OPSI_PM_SCENARIOS (scenario file; default
#   config/portfolio/scenarios_<dataset>.yml)
#
# Writes outputs/portfolio/<dataset>/:
#   scenario_summary.csv       one row per combined scenario: status, totals, selected interventions
#   portfolio_<scenario>.csv   selected interventions with start year, fiscal, outcomes, institution
#   fiscal_by_year.csv         budget-scored cost vs budget by scenario and year
#   fiscal_by_category.csv     by scenario x intervention x capability x fiscal category x year
#   capacity_by_year.csv       additional capacity by scenario x capability x year (beside baseline + demand)
#   constraints_<scenario>.csv every constraint: activity, slack, binding, LP dual with integers fixed
#   infeasibility.csv          unmet requirements (shortfall) for every infeasible scenario
#   eligibility.csv            per scenario x intervention: eligible, reason excluded
#   interactions.csv           complementarities / conflicts active in each scenario's portfolio
#   stage_coverage.csv         trusted supply and share of demand by stage, disruption and resilience year (after chain links),
#                              with the no-new-policy baseline supply
#   outcomes.csv               per feasible scenario: investment (total, private), jobs, construction job-years, production-location
#                              avoided emissions, transition potential and efficiency (R/portfolio/pm_outcomes.R)
#   frontier_*.csv, interoperability_dividend.csv, robustness.csv, marginal_values.csv, institutional_feasibility.csv
#   run_manifest.json          inputs hash, git commit, solver, timestamps
#   charts/*.png

t_start <- Sys.time()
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
args <- commandArgs(trailingOnly = TRUE)
dataset <- if (length(args) && !startsWith(args[1], "--")) args[1] else "synthetic"
quick <- "--quick" %in% args
cfg_path <- Sys.getenv("OPSI_PM_SCENARIOS", file.path(repo_root, "config", "portfolio", paste0("scenarios_", dataset, ".yml")))
in_dir <- file.path(repo_root, "config", "portfolio", dataset)
out_dir <- file.path(Sys.getenv("OPSI_PM_OUT_DIR", file.path(repo_root, "outputs", "portfolio")), dataset)
dir.create(file.path(out_dir, "charts"), recursive = TRUE, showWarnings = FALSE)
# clear per-scenario files from earlier runs so a scenario that is now infeasible leaves no stale portfolio behind
unlink(list.files(out_dir, "^(portfolio|constraints)_.*\\.csv$", full.names = TRUE))
options(pm.solver = Sys.getenv("OPSI_PM_SOLVER", "auto"))
if (!pm_solver_available()) stop("A MILP solver is required: install.packages('highs') (preferred) or install.packages('Rglpk')")

read_dataset <- function(dir) {
  fs <- list.files(dir, "\\.csv$", full.names = TRUE)
  d <- stats::setNames(lapply(fs, function(f) utils::read.csv(f, colClasses = "character", na.strings = "", check.names = FALSE)), sub("\\.csv$", "", basename(fs)))
  pm_coerce(d[intersect(names(d), names(pm_schema()))])
}
data <- read_dataset(in_dir)
probs <- pm_validate(data)
if (nrow(probs)) { print(probs); stop("dataset ", dataset, " fails validation") }
cfg <- yaml::read_yaml(cfg_path)
status <- if (identical(cfg$dataset, "synthetic")) "synthetic" else "pilot"
wcsv <- function(x, name) utils::write.csv(x, file.path(out_dir, name), row.names = FALSE, na = "")

# ---- combined scenarios ----
summ <- list(); fy <- list(); fc <- list(); capy <- list(); inf <- list(); elig <- list(); ixs <- list(); covs <- list(); outs <- list(); runs <- list()
for (s in names(cfg$scenarios)) {
  sc <- pm_compose_scenario(cfg, s)
  r <- pm_run(data, sc, duals = TRUE); runs[[s]] <- r
  summ[[s]] <- pm_summary_row(r, list(objective = sc$objective$type, fiscal = sc$fiscal_preset %||% "", institutional = sc$institutional_preset %||% "",
                                     international = sc$international_preset %||% "", economic = sc$economic_preset %||% "", security = sc$security_preset %||% ""))
  elig[[s]] <- cbind(scenario = s, pm_eligibility(pm_apply_overrides(data, sc), sc))
  if (r$status == "optimal") {
    res <- r$results
    if (nrow(res$portfolio)) wcsv(res$portfolio, sprintf("portfolio_%s.csv", s))
    wcsv(r$constraints, sprintf("constraints_%s.csv", s))
    fy[[s]] <- cbind(scenario = s, res$fiscal_by_year)
    if (nrow(res$fiscal_by_category)) fc[[s]] <- cbind(scenario = s, res$fiscal_by_category)
    capy[[s]] <- cbind(scenario = s, res$capacity)
    if (nrow(res$interactions)) ixs[[s]] <- cbind(scenario = s, res$interactions)
    if (nrow(res$coverage)) covs[[s]] <- cbind(scenario = s, res$coverage)
    outs[[s]] <- cbind(scenario = s, res$outcomes)
  } else if (nrow(r$diagnosis)) inf[[s]] <- cbind(scenario = s, r$diagnosis)
  cat(sprintf("%-28s %s\n", s, r$status))
}
bind <- function(l) if (length(l)) do.call(rbind, l) else data.frame()
wcsv(bind(summ), "scenario_summary.csv"); wcsv(bind(fy), "fiscal_by_year.csv"); wcsv(bind(fc), "fiscal_by_category.csv")
wcsv(bind(capy), "capacity_by_year.csv"); wcsv(bind(inf), "infeasibility.csv"); wcsv(bind(elig), "eligibility.csv")
wcsv(bind(ixs), "interactions.csv"); wcsv(bind(covs), "stage_coverage.csv"); wcsv(bind(outs), "outcomes.csv")
inst <- pm_institutional_table(data); wcsv(inst, "institutional_feasibility.csv")

save_chart <- function(p, name, w = 9, h = 5.5) ggplot2::ggsave(file.path(out_dir, "charts", name), p, width = w, height = h, dpi = 150, bg = "white")
show <- cfg$charts$portfolio_scenario %||% names(cfg$scenarios)[2]
if (!is.null(fc[[show]])) {
  save_chart(pm_chart_fiscal_by_year(fc[[show]], fy[[show]], sprintf("Fiscal allocation by year: %s", show), status), "fiscal_by_year.png")
  save_chart(pm_chart_timeline(runs[[show]]$results$portfolio, data$interventions, pm_years(pm_compose_scenario(cfg, show)),
                               sprintf("Implementation roadmap: %s", show), status), "implementation_roadmap.png", h = 6.5)
}
save_chart(pm_chart_institutions(inst, status), "institutional_feasibility.png", w = 7, h = 4.5)

# ---- frontiers, dividend, robustness, marginal values ----
if (!quick && !is.null(cfg$frontiers)) {
  fr <- cfg$frontiers
  if (!is.null(fr$resilience_cost)) { x <- pm_frontier_resilience(data, cfg, fr$resilience_cost); wcsv(x, "frontier_resilience_cost.csv"); save_chart(pm_chart_resilience_frontier(x, status), "frontier_resilience_cost.png") }
  if (!is.null(fr$budget_value)) { x <- pm_frontier_budget(data, cfg, fr$budget_value); wcsv(x, "frontier_budget_value.csv"); save_chart(pm_chart_budget_frontier(x, status), "frontier_budget_value.png") }
  if (!is.null(fr$cost_transition)) { x <- pm_frontier_transition(data, cfg, fr$cost_transition); wcsv(x, "frontier_cost_transition.csv") }
  if (!is.null(fr$value_emissions)) { x <- pm_frontier_epsilon(data, cfg, fr$value_emissions); wcsv(x, "frontier_value_emissions.csv"); save_chart(pm_chart_epsilon(x, status), "frontier_value_emissions.png") }
}
if (!quick && !is.null(cfg$dividend)) { x <- pm_dividend(data, cfg); wcsv(x, "interoperability_dividend.csv"); save_chart(pm_chart_dividend(x, status), "interoperability_dividend.png", w = 10) }
if (!quick && !is.null(cfg$robustness)) {
  x <- pm_robustness(data, cfg); wcsv(x, "robustness.csv"); save_chart(pm_chart_robustness(x, status), "robustness.png", h = 6.5)
  wcsv(pm_marginal_values(data, cfg), "marginal_values.csv")
}

hash_inputs <- function(dir) {
  fs <- sort(c(list.files(dir, full.names = TRUE), cfg_path))
  paste(vapply(fs, function(f) digest_file(f), character(1)), collapse = "")
}
digest_file <- function(f) { b <- readBin(f, "raw", file.info(f)$size); sprintf("%08x", sum(as.integer(b) * seq_along(b)) %% 2^31) }
commit <- tryCatch(system2("git", c("-C", shQuote(repo_root), "rev-parse", "--short", "HEAD"), stdout = TRUE), error = function(e) NA)
manifest <- list(dataset = dataset, data_status = status, inputs_checksum = hash_inputs(in_dir), git_commit = commit,
                 solver = if (pm_solver_backend() == "highs") paste("HiGHS via highs", as.character(utils::packageVersion("highs"))) else paste("GLPK via Rglpk", as.character(utils::packageVersion("Rglpk"))), r_version = R.version.string,
                 quick = quick, runtime_seconds = round(as.numeric(difftime(Sys.time(), t_start, units = "secs")), 1),
                 note = if (status == "synthetic") "ILLUSTRATIVE ONLY: synthetic inputs; outputs demonstrate model logic, not empirical findings." else "Pilot: see data_gaps.csv")
jsonlite::write_json(manifest, file.path(out_dir, "run_manifest.json"), auto_unbox = TRUE, pretty = TRUE)
cat("Wrote outputs to", out_dir, "in", manifest$runtime_seconds, "s\n")
