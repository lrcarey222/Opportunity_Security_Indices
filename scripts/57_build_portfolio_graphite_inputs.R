# Portfolio allocation model: candidate empirical inputs for the battery-grade graphite pilot (US_GRAPHITE), from
# datasets that already exist in or beside the repo. Writes review tables only: nothing is promoted into model inputs.
# See docs/portfolio/GRAPHITE_INPUTS.md for what each table can and cannot support.
#
# Usage: Rscript scripts/57_build_portfolio_graphite_inputs.R
# Environment:
#   OPSI_RAW_DIR           folder holding GCIM_Investment_Capacity_aggregated.xlsx (default data/raw)
#   OPSI_PM_AIB_DIR        AIB outputs folder holding allied_trade_stress_test.csv (default data/processed/outputs/aib)
#   OPSI_PM_EVIDENCE_DIR   Evidence Base tables folder holding parameter_registry.csv (default outputs/evidence_base/tables)
#   OPSI_PM_OUT_DIR        output root (default outputs/portfolio)
# Writes outputs/portfolio/pilot_us/graphite/: credit_subsidy_loans.csv, credit_subsidy_programs.csv,
#   gcim_capacity_graphite.csv, gcim_us_cell_capacity.csv, us_graphite_imports_by_origin_2024.csv, us_graphite_import_split_2024.csv, graphite_demand_paths.csv, aib_graphite_coverage.csv, evidence_priors.csv, graphite_parameter_candidates.csv,
#   inputs_manifest.json
# A missing optional input is reported and skipped, never filled.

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
raw_dir <- Sys.getenv("OPSI_RAW_DIR", file.path(repo_root, "data", "raw"))
aib_dir <- Sys.getenv("OPSI_PM_AIB_DIR", file.path(repo_root, "data", "processed", "outputs", "aib"))
ev_dir <- Sys.getenv("OPSI_PM_EVIDENCE_DIR", file.path(repo_root, "outputs", "evidence_base", "tables"))
out_dir <- file.path(Sys.getenv("OPSI_PM_OUT_DIR", file.path(repo_root, "outputs", "portfolio")), "pilot_us", "graphite")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
wcsv <- function(x, name) utils::write.csv(x, file.path(out_dir, name), row.names = FALSE, na = "")
man <- list(capability = "US_GRAPHITE", built_from = list(), skipped = list())

# 1. Observed credit subsidy rates (tracked: outputs/federal_spending)
aw <- utils::read.csv(gzfile(file.path(repo_root, "outputs", "federal_spending", "awards_classified.csv.gz")), colClasses = "character", na.strings = character(0))
loans <- pm_credit_subsidy_table(aw)
progs <- pm_credit_subsidy_summary(loans); gc <- NULL; cv <- NULL; dem <- NULL
wcsv(loans, "credit_subsidy_loans.csv"); wcsv(progs, "credit_subsidy_programs.csv")
man$built_from$credit_subsidy <- "outputs/federal_spending/awards_classified.csv.gz"

# 2b. US imports by origin (Comtrade pull in data/raw; HS 3801.10 synthetic incl. coated anode powder, 2504.10 natural
#     flake/spherical, 3801.90 preparations). These codes also cover non-battery graphite (electrode stock, refractories).
imp_file <- file.path(raw_dir, "allied_comtrade_energy_data.csv")
origin <- NULL
if (file.exists(imp_file)) {
  tr <- utils::read.csv(imp_file, colClasses = "character", na.strings = character(0))
  origin <- pm_us_import_origin(tr, c("380110", "250410", "380190"), 2024)
  wcsv(origin, "us_graphite_imports_by_origin_2024.csv"); wcsv(pm_import_split(origin), "us_graphite_import_split_2024.csv")
  man$built_from$imports <- "allied_comtrade_energy_data.csv (Comtrade, US imports 2024, all partners; partner sums equal the World totals)"
} else man$skipped$imports <- "allied_comtrade_energy_data.csv not found in OPSI_RAW_DIR"

# 2. GCIM capacity by status (raw, gitignored)
gcim <- file.path(raw_dir, "GCIM_Investment_Capacity_aggregated.xlsx")
if (file.exists(gcim)) {
  cap <- as.data.frame(readxl::read_excel(gcim, sheet = "mfg_ind_capacity", skip = 9))
  stopifnot(all(c("Country", "Technology", "Product", "Category", "Value") %in% names(cap)))
  gc <- pm_gcim_capacity(cap, c("Graphite", "EAM")); wcsv(gc, "gcim_capacity_graphite.csv")
  cells <- pm_gcim_capacity(cap, "Cells", countries = "US"); cells <- cells[cells$Technology == "Batteries", ]; wcsv(cells, "gcim_us_cell_capacity.csv")
  dcfg <- yaml::read_yaml(file.path(repo_root, "config", "portfolio", "pilot_us", "graphite_demand.yml"))
  dem <- pm_graphite_demand(cells, dcfg); wcsv(dem, "graphite_demand_paths.csv")
  # Trusted-partner balance (allied availability): IEA battery-grade supply vs partners' own cell-plant demand.
  iea_file <- file.path(raw_dir, "IEA Critical Minerals Dataset 2026.xlsx")
  if (file.exists(iea_file)) {
    iea <- pm_iea_supply_block(as.data.frame(readxl::read_excel(iea_file, sheet = "2 Total supply for key minerals", col_names = FALSE, .name_repair = "minimal")),
                               "Graphite - Battery grade")
    wcsv(iea, "iea_battery_grade_graphite_supply.csv")
    allc <- pm_gcim_capacity(cap, "Cells"); allc <- allc[allc$Technology == "Batteries", ]
    eu <- c("Germany", "Hungary", "Poland", "France", "Spain", "Sweden", "Italy", "Slovakia", "Portugal", "Romania", "Austria", "Czechia", "Finland", "Netherlands", "Belgium")
    groups <- c(stats::setNames(rep("EU", length(eu)), eu), Japan = "Japan", `South Korea` = "Korea", UK = "UK+Norway", Norway = "UK+Norway", Canada = "Canada")
    sgroups <- c(Japan = "Japan", Korea = "Korea", Germany = "EU", `Rest of world` = "Rest of world (assumed trusted)")   # Indonesia excluded: BTR (China)-owned (CM-FDI)
    pb <- list()
    for (y in c(2030, 2035)) {
      usd <- dem$graphite_demand_t[dem$year == y & dem$case == "central"] / 1000
      b <- pm_partner_balance(allc, iea, groups, sgroups, util = dcfg$utilization[[as.character(y)]]$central,
                              completion = dcfg$pipeline_completion[[as.character(y)]]$central, intensity_t_gwh = pm_graphite_intensity(dcfg, "central"),
                              us_demand_kt = usd, us_existing_partner_kt = sum(origin$tonnes[origin$partner_class == "partner"]) / 1000, year = y)
      pb[[length(pb) + 1]] <- cbind(year = y, b$by_group)
      pb[[length(pb) + 1]] <- data.frame(year = y, grp = c("ALLIED TOTAL", "US pro-rata claim on pooled trusted supply", "US pro-rata increment over 2024 non-China imports", "Largest single surplus"),
                                         gwh = NA, own_demand_kt = c(b$allied_demand_kt, NA, NA, NA), supply_kt = c(b$allied_supply_kt, NA, NA, NA),
                                         surplus_kt = c(b$allied_balance_kt, b$us_prorata_claim_kt, b$us_prorata_increment_kt, b$largest_surplus_kt))
    }
    wcsv(do.call(rbind, pb), "allied_graphite_balance.csv")
    man$built_from$allied_balance <- "IEA Critical Minerals Dataset 2026 (battery-grade supply) + GCIM cell capacity (partners' own demand)"
  }
  man$built_from$gcim <- "GCIM_Investment_Capacity_aggregated.xlsx (mfg_ind_capacity; 2026 Global CIM, Q4-2025 data)"
} else man$skipped$gcim <- "GCIM workbook not found in OPSI_RAW_DIR"

# 3. AIB stress-test coverage (sibling-worktree output)
st <- file.path(aib_dir, "allied_trade_stress_test.csv")
if (file.exists(st)) {
  stress <- utils::read.csv(st, colClasses = "character")
  cv <- pm_aib_coverage(stress, c("synthetic-graphite-anode-grade", "natural-graphite")); wcsv(cv, "aib_graphite_coverage.csv")
  man$built_from$aib <- "allied_trade_stress_test.csv (OPSI_PM_AIB_DIR; AIB run 2026-11-26)"
} else man$skipped$aib <- "allied_trade_stress_test.csv not found (set OPSI_PM_AIB_DIR)"

# 4. Evidence Base priors (other branch; AI-provisional)
reg <- file.path(ev_dir, "parameter_registry.csv")
if (file.exists(reg)) {
  ids <- c("P-investment_additionality", "P-public_finance_additionality", "P-project_completion_probability", "P-capital_investment_elasticity",
           "P-tariff_pass_through_import_price", "P-input_tariff_downstream_employment", "P-input_substitution", "P-learning_rate",
           "P-administrative_costs", "P-interaction_effects")
  wcsv(pm_evidence_priors(utils::read.csv(reg, colClasses = "character"), ids), "evidence_priors.csv")
  man$built_from$evidence <- "parameter_registry.csv (OPSI_PM_EVIDENCE_DIR; Evidence Base v0.1.0, AI-provisional)"
} else man$skipped$evidence <- "parameter_registry.csv not found (set OPSI_PM_EVIDENCE_DIR)"

wcsv(pm_graphite_candidates(loans, progs, gc, cv, dem, origin), "graphite_parameter_candidates.csv")
jsonlite::write_json(man, file.path(out_dir, "inputs_manifest.json"), auto_unbox = TRUE, pretty = TRUE)
cat("Built:", paste(names(man$built_from), collapse = ", "), "| skipped:", paste(names(man$skipped), collapse = ", "), "\n")
