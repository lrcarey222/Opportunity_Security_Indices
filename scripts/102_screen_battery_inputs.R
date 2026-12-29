# Screen: which battery inputs that the US portfolio model leaves out would limit US cell output in a cutoff of Chinese supply?
# Adds electrolyte, LiPF6 salt, foils, separator, metal sulphates and iron phosphate to the stored battery dataset IN MEMORY, as
# requirements with no funding option. Reads only stored files; writes only outputs/portfolio/pilot_us/battery_chain/input_screen/.
# A screen, not a costed result: no published figure changes. Method and findings: docs/portfolio/INPUT_SCREEN.md.
#
# Usage: Rscript scripts/102_screen_battery_inputs.R [--part=all|check|fixed|reach|charts] [--workers=4]
#   check   run 0: solve three stored scenarios again with no inputs added; stops if they differ from the stored results
#   fixed   runs 1 ($0), 2, 3, 4 and 5 with purchases held at the stored portfolios (linear programmes, 10 to 20 minutes)
#   reach   runs 1 and 5 with unlimited money (full plan search, up to 300 s each, in parallel)
# Writes: reproduction.csv, coverage_no_money.csv, fixed_portfolio.csv, gaps.csv, binding_order.csv, sensitivities.csv,
#   us_only.csv, reach_unlimited.csv, parameters.csv, input_coverage.png, input_gap.png

repo_root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  for (start in c(if (length(fa)) dirname(sub("^--file=", "", fa[1])), getwd())) {
    d <- normalizePath(start, winslash = "/", mustWork = FALSE)
    repeat { if (dir.exists(file.path(d, "R", "portfolio_screen"))) return(d); if (dirname(d) == d) break; d <- dirname(d) }
  }
  stop("Cannot find the repo root (a folder holding R/portfolio_screen).")
})
args <- commandArgs(trailingOnly = TRUE)
opt <- function(n, default) { h <- grep(paste0("^--", n, "="), args, value = TRUE); if (length(h)) sub(".*=", "", h[1]) else default }
part <- match.arg(opt("part", "all"), c("all", "check", "fixed", "reach", "charts")); workers <- min(5, as.integer(opt("workers", "4")))
out_dir <- file.path(repo_root, "outputs", "portfolio", "pilot_us", "battery_chain", "input_screen")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
wcsv <- function(x, name) utils::write.csv(x, file.path(out_dir, name), row.names = FALSE, na = "")
rcsv <- function(name) utils::read.csv(file.path(out_dir, name), check.names = FALSE)

load_all <- function(root) {
  for (d in c("portfolio", "portfolio_screen")) for (f in sort(list.files(file.path(root, "R", d), "\\.R$", full.names = TRUE))) source(f, local = globalenv())
  dir <- file.path(root, "config", "portfolio", "pilot_battery_chain"); fs <- list.files(dir, "\\.csv$", full.names = TRUE)
  d <- stats::setNames(lapply(fs, function(f) utils::read.csv(f, colClasses = "character", na.strings = "", check.names = FALSE)), sub("\\.csv$", "", basename(fs)))
  assign("data0", pm_coerce(d[intersect(names(d), names(pm_schema()))]), envir = globalenv())
  assign("cfg", yaml::read_yaml(file.path(root, "config", "portfolio", "scenarios_pilot_battery_chain.yml")), envir = globalenv())
  assign("spec", yaml::read_yaml(file.path(root, "config", "portfolio", "pilot_us", "input_screen.yml")), envir = globalenv())
  invisible(TRUE)
}
load_all(repo_root)
bad <- pis_check_spec(spec); if (length(bad)) stop(paste(bad, collapse = "\n"))
ids <- names(spec$inputs); cells <- unlist(spec$cells); yr <- as.integer(spec$year)
stored_dir <- file.path(repo_root, "outputs", "portfolio", "pilot_battery_chain")
stored <- function(s) utils::read.csv(file.path(stored_dir, sprintf("portfolio_%s.csv", s)))
bind <- function(l) { r <- do.call(rbind, l); rownames(r) <- NULL; r }
monotone <- function(x, by, value = "lowest_coverage") {
  b <- pis_monotone_problems(x, by, value)
  if (nrow(b)) { print(b); stop("More requirements raised coverage: the screen has a fault.") }
}
on_workers <- function(jobs, f) {
  cl <- parallel::makePSOCKcluster(min(workers, length(jobs))); on.exit(parallel::stopCluster(cl))
  parallel::clusterCall(cl, load_all, repo_root)
  parallel::parLapplyLB(cl, jobs, f, chunk.size = 1)
}
environment(load_all) <- globalenv()

# ---- run 0: the stored central results come back with nothing added ----
if (part %in% c("all", "check")) {
  one <- function(s) {
    r <- pm_run(data0, pm_compose_scenario(cfg, s), duals = FALSE)
    data.frame(scenario = s, status = as.character(r$status), time_limited = isTRUE(r$time_limited),
               fiscal_pv = r$results$totals$fiscal_pv, coverage_min = r$results$totals$coverage_min)
  }
  environment(one) <- globalenv()
  rep0 <- bind(on_workers(list("B0_2035", "CELLS50_2035", "CELLS80_2035"), one))
  st <- utils::read.csv(file.path(stored_dir, "scenario_summary.csv")); st <- st[match(rep0$scenario, st$scenario), ]
  rep0$stored_fiscal_pv <- st$fiscal_pv; rep0$stored_coverage_min <- st$coverage_min
  rep0$match <- abs(rep0$fiscal_pv - st$fiscal_pv) <= 1e-4 * pmax(1, st$fiscal_pv) & (is.na(st$coverage_min) | abs(rep0$coverage_min - st$coverage_min) < 1e-6)
  wcsv(rep0, "reproduction.csv"); print(rep0)
  if (!all(rep0$match)) stop("The stored results do not come back: find out why before reading the screen.")
}

# ---- runs with purchases held fixed ----
if (part %in% c("all", "fixed")) {
  build <- function(inputs, d = spec$disruption, port = NULL) pis_pin(pis_build(pis_only(data0, port), pis_scenario(cfg, "CELLS80_2035", cells, d, yr), inputs), port)
  ports <- c(list("$0" = NULL), lapply(spec$portfolios, stored))
  sets <- c(stats::setNames(as.list(ids), ids), list(ALL = ids))
  cov_rows <- list(); gap_rows <- list()
  for (p in names(ports)) {
    m0 <- build(list(), port = ports[[p]])
    cov_rows[[length(cov_rows) + 1]] <- cbind(data.frame(portfolio = p, inputs = "(none)", case = "", fiscal_pv = pis_fiscal(m0)), pis_coverage(m0))
    for (s in names(sets)) for (cs in pis_cases) {
      inp <- pis_resolve(spec, sets[[s]], cs); m <- build(inp, port = ports[[p]])
      cov_rows[[length(cov_rows) + 1]] <- cbind(data.frame(portfolio = p, inputs = s, case = cs, fiscal_pv = pis_fiscal(m)), pis_coverage(m))
      if (p == "$0") next
      g <- pis_gap(m, spec$floors[[p]])
      if (s == "ALL") { gap_rows[[length(gap_rows) + 1]] <- data.frame(target = p, case = cs, input_id = ids, basis = "together", need = NA, supply = NA, gap = if (is.null(g)) NA else g); next }
      z <- inp; z[[1]]$us <- 0; z[[1]]$ally <- 0
      need <- pis_gap(build(z, port = ports[[p]]), spec$floors[[p]])
      gap_rows[[length(gap_rows) + 1]] <- data.frame(target = p, case = cs, input_id = s, basis = "alone", need = if (is.null(need)) NA else need,
                                                     supply = pis_delivered(data0, spec$disruption, s, inp[[1]]$us, inp[[1]]$ally), gap = if (is.null(g)) NA else g)
    }
    cat("fixed purchases", p, "done\n")
  }
  cv <- bind(cov_rows)
  # the checked single iron phosphate intensity, for comparison with the split treatment
  for (p in names(ports)) for (cs in "central") {
    m <- build(pis_resolve(spec, "US_FEPO4", cs, averaged = TRUE), port = ports[[p]])
    cv <- rbind(cv, cbind(data.frame(portfolio = p, inputs = "US_FEPO4 (one averaged intensity)", case = cs, fiscal_pv = pis_fiscal(m)), pis_coverage(m)))
  }
  monotone(cv[cv$inputs %in% c("(none)", names(sets)), ], "portfolio")
  wcsv(cv[cv$portfolio == "$0", ], "coverage_no_money.csv"); wcsv(cv[cv$portfolio != "$0", ], "fixed_portfolio.csv")

  gp <- bind(gap_rows)
  gp$gap_share_of_need <- ifelse(gp$basis == "alone" & gp$need > 0, gp$gap / gp$need, NA)
  gp$supply_is_zero_by_assumption <- ifelse(gp$basis == "alone", gp$supply == 0, NA)
  gp$unit <- vapply(gp$input_id, function(i) spec$inputs[[i]]$unit, ""); gp$label <- vapply(gp$input_id, function(i) spec$inputs[[i]]$label, "")
  wcsv(gp, "gaps.csv")

  ord <- list()
  for (p in names(spec$portfolios)) for (cs in c("central", "adverse")) {
    inp <- pis_resolve(spec, ids, cs)
    a <- cv[cv$portfolio == p & cv$case == cs & cv$inputs %in% ids, ]; alone <- stats::setNames(a$lowest_coverage, a$inputs)
    o <- pis_order(build(inp, port = ports[[p]]), ids, spec$floors[[p]], alone)
    ord[[length(ord) + 1]] <- cbind(data.frame(portfolio = p, case = cs), o)
  }
  wcsv(bind(ord), "binding_order.csv"); cat("order done\n")

  sens <- list(cbind(data.frame(id = "central", label = "Central, all inputs"), cv[cv$portfolio == "80%" & cv$inputs == "ALL" & cv$case == "central", -(1:4)]))
  for (n in names(spec$sensitivities)) {
    ch <- spec$sensitivities[[n]]
    both <- lapply(list(ids, ch$input), function(k) pis_coverage(build(pis_resolve(spec, k, "central", change = ch), port = ports[["80%"]])))
    sens[[length(sens) + 1]] <- cbind(data.frame(id = n, label = ch$label), both[[1]])
    sens[[length(sens) + 1]] <- cbind(data.frame(id = paste0(n, "_alone"), label = paste0(ch$label, " (that input alone)")), both[[2]])
  }
  wcsv(bind(sens), "sensitivities.csv")

  uo <- list()
  for (pf in c(spec$us_only$portfolio, spec$portfolios[["80%"]])) for (s in c("(none)", names(sets))) for (cs in if (s == "(none)") "central" else pis_cases) {
    inp <- if (s == "(none)") list() else pis_resolve(spec, sets[[s]], cs)
    uo[[length(uo) + 1]] <- cbind(data.frame(portfolio = pf, inputs = s, case = cs), pis_coverage(build(inp, d = spec$us_only$disruption, port = stored(pf))))
  }
  uo <- bind(uo); monotone(uo, "portfolio"); wcsv(uo, "us_only.csv")

  par <- list()
  for (cs in pis_cases) for (r in pis_resolve(spec, ids, cs)) {
    l <- if (!is.null(r$split)) data.frame(downstream = c("US_CAM_LFP pipeline plants", "US_CAM_LFP funded plants", "US_CAM_LFP allied makers"),
        intensity = c(r$split$a_pipe, r$split$a_new, r$split$a_ally), partner_china_share = c(NA, NA, r$split$sh))
      else bind(lapply(names(r$links), function(d) data.frame(downstream = d, intensity = r$links[[d]]$a, partner_china_share = r$links[[d]]$sh)))
    par[[length(par) + 1]] <- cbind(data.frame(input_id = r$id, case = cs, unit = r$unit, trusted_us = r$us, partner_to_us = r$ally, trusted_delivered = pis_delivered(data0, spec$disruption, r$id, r$us, r$ally)), l)
  }
  wcsv(bind(par), "parameters.csv"); cat("fixed part done\n")
}

# ---- unlimited money: can the model's own options get round the limit? ----
if (part %in% c("all", "reach")) {
  jobs <- c(list(list(s = "(none)", ids = character(0), cs = "central", d = spec$disruption), list(s = "(none)", ids = character(0), cs = "central", d = spec$us_only$disruption)),
            unlist(lapply(pis_cases, function(cs) c(list(list(s = "ALL", ids = ids, cs = cs, d = spec$disruption), list(s = "ALL", ids = ids, cs = cs, d = spec$us_only$disruption)),
                                                   lapply(ids, function(i) list(s = i, ids = i, cs = cs, d = spec$disruption)))), recursive = FALSE))
  one <- function(j) {
    t0 <- Sys.time(); inp <- if (length(j$ids)) pis_resolve(spec, j$ids, j$cs) else list()
    m <- pis_build(data0, pis_scenario(cfg, "CELLS80_2035", unlist(spec$cells), j$d, as.integer(spec$year)), inp)
    cbind(data.frame(disruption = j$d, inputs = j$s, case = j$cs), pis_reach(m), seconds = round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1))
  }
  environment(one) <- globalenv()
  rc <- bind(on_workers(jobs, one))
  monotone(rc, "disruption", "coverage")
  # a stopped search still proves a floor is reachable if it found a plan above it, and unreachable if its bound is below it
  can <- function(f) ifelse(!is.na(rc$coverage) & rc$coverage >= f - 1e-6, "yes", ifelse(!is.na(rc$bound) & rc$bound < f - 1e-6, "no", "not settled"))
  rc$reaches_50 <- can(spec$floors[["50%"]]); rc$reaches_80 <- can(spec$floors[["80%"]])
  wcsv(rc, "reach_unlimited.csv"); print(rc[, -4])
}

# ---- charts ----
if (part %in% c("all", "fixed", "charts")) {
  short <- vapply(spec$inputs, function(s) s$short, "")
  sv <- function(p, n, h) ggplot2::ggsave(file.path(out_dir, n), p, width = 9, height = h, dpi = 150, bg = "white")
  sv(pis_chart_coverage(rcsv("fixed_portfolio.csv"), short, spec$floors[["80%"]]), "input_coverage.png", 6)
  sv(pis_chart_gap(rcsv("gaps.csv"), short), "input_gap.png", 5.6)
}
cat("Wrote", out_dir, "\n")
