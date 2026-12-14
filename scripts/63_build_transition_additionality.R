# Transition additionality lens (prototype): additionality share, transition potential and transition efficiency
# per technology from IEA WEO 2025 (World) and IRENA installed costs, mapped to the AIB sectors. Context only: it
# never changes a posture or a choice. Method: docs/transition_additionality/README.md.
#
#   Rscript scripts/63_build_transition_additionality.R
#
# Inputs (data/raw, or OPSI_RAW_DIR):
#   WEO<yyyy>_AnnexA_Free_Dataset_World.csv       manifest weo_annex_a (newest)
#   IRENA_RenPwrGenCosts_<yyyy>.xlsx              manifest irena_renewable_power_costs (Table H.1)
#   WorldEnergyInvestment<yyyy>_DataFile*.xlsx    manifest iea_world_energy_investment (World sheet; cross-check)
# Outputs (data/processed/transition_additionality, or OPSI_TA_OUT_DIR):
#   lens.csv           one row per lens technology
#   aib_sectors.csv    one row per AIB sector
#   paths.csv          the annual baseline and potential paths read
#   cost_check.csv     IRENA cost beside the WEI-implied $/kW

repo_root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  starts <- c(if (length(fa)) dirname(sub("^--file=", "", fa[1])), getwd())
  for (start in starts) {
    d <- normalizePath(start, winslash = "/", mustWork = FALSE)
    repeat {
      if (file.exists(file.path(d, "config", "transition_additionality.yml"))) return(d)
      if (dirname(d) == d) break
      d <- dirname(d)
    }
  }
  stop("Cannot find the repo root (a folder holding config/transition_additionality.yml).")
})
source(file.path(repo_root, "scripts", "utils", "raw_inputs.R"))
source(file.path(repo_root, "R", "climate_additionality", "ta_lens.R"))

cfg_main <- yaml::read_yaml(file.path(repo_root, if (file.exists(file.path(repo_root, "config", "config.yml"))) "config/config.yml" else "config/config.example.yml"))
raw_dir <- Sys.getenv("OPSI_RAW_DIR", file.path(repo_root, cfg_main$raw_data_dir))
out_dir <- Sys.getenv("OPSI_TA_OUT_DIR", file.path(repo_root, cfg_main$processed_dir, "transition_additionality"))
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

cfg <- yaml::read_yaml(file.path(repo_root, "config", "transition_additionality.yml"))
aib_techs <- vapply(yaml::read_yaml(file.path(repo_root, "config", "sector_dictionary.yml"))$techs, function(t) t$slug, character(1))
ta_config_validate(cfg, aib_techs)

weo_path <- resolve_versioned_raw_input(raw_dir, pattern = "^WEO\\d{4}_AnnexA_Free_Dataset_World\\.csv$",
                                        fallback = "WEO2025_AnnexA_Free_Dataset_World.csv", label = "IEA WEO Annex A")
irena_path <- resolve_versioned_raw_input(raw_dir, pattern = "^IRENA_RenPwrGenCosts_\\d{4}\\.xlsx$",
                                          fallback = "IRENA_RenPwrGenCosts_2023.xlsx", label = "IRENA Renewable Power Generation Costs")
wei_path <- resolve_versioned_raw_input(raw_dir, pattern = "^WorldEnergyInvestment\\d{4}_DataFile.*\\.xlsx$",
                                        fallback = "WorldEnergyInvestment2026_DataFile(1).xlsx", label = "IEA World Energy Investment")
for (p in c(weo_path, irena_path, wei_path)) if (!file.exists(p)) stop("Missing ", p)

# xlsx inputs are copied before reading: OneDrive and Excel lock files in data/raw.
read_xlsx_copy <- function(p, sheet) {
  tmp <- tempfile(fileext = ".xlsx"); on.exit(unlink(tmp))
  file.copy(p, tmp)
  readxl::read_excel(tmp, sheet = sheet, col_names = FALSE, col_types = "text", .name_repair = "minimal")
}
weo <- utils::read.csv(weo_path, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM", check.names = FALSE)
costs <- ta_parse_irena_h1(read_xlsx_copy(irena_path, "Table H.1"))
wei <- ta_parse_wei_sheet(read_xlsx_copy(wei_path, "World"))

lens <- ta_lens(weo, costs, cfg)
aib <- ta_aib_view(lens, aib_techs, cfg)
paths <- ta_paths(weo, cfg)
check <- ta_wei_implied_costs(wei, weo, cfg)
check$irena_usd_kw <- lens$cost_usd_kw[match(check$id, lens$id)]

meta <- sprintf("WEO: %s | IRENA: %s | WEI: %s", basename(weo_path), basename(irena_path), basename(wei_path))
utils::write.csv(lens, file.path(out_dir, "lens.csv"), row.names = FALSE)
utils::write.csv(aib, file.path(out_dir, "aib_sectors.csv"), row.names = FALSE)
utils::write.csv(paths, file.path(out_dir, "paths.csv"), row.names = FALSE)
utils::write.csv(check, file.path(out_dir, "cost_check.csv"), row.names = FALSE)
writeLines(meta, file.path(out_dir, "inputs.txt"))

show <- lens[, c("label", "class_label", "share", paste0("tp_", cfg$report_years, "_mt"), "tp_cum_mt", "efficiency")]
show$share <- round(show$share, 2); show$efficiency <- round(show$efficiency, 2)
for (k in c(paste0("tp_", cfg$report_years, "_mt"), "tp_cum_mt")) show[[k]] <- round(show[[k]])
print(show, row.names = FALSE)
cat("\nCost check ($/kW):\n"); print(check, row.names = FALSE)
cat("\nWrote", out_dir, "\n", meta, "\n")

# ---- BloombergNEF layer (subscription; private outputs only) -------------------------------------------------------
# OPSI_BNEF_DIR: folder holding the NEO files (default: the raw folder). OPSI_TA_PRIVATE_DIR: where its outputs go
# (default <out_dir>/private); the script stops if git would track that folder. OPSI_TA_NEO_DB_CSV: an existing CSV
# export of the Data Viewer's DB sheet (the Excel export takes ~45 minutes); otherwise it is exported once and cached.
source(file.path(repo_root, "R", "climate_additionality", "ta_bnef.R"))
bcfg <- cfg$bnef
bnef_dir <- Sys.getenv("OPSI_BNEF_DIR", raw_dir)
newest <- function(dir, pattern) { f <- sort(list.files(dir, pattern = pattern, full.names = TRUE)); if (length(f)) f[length(f)] else NA_character_ }
charts_path <- newest(bnef_dir, bcfg$charts$pattern)
viewer_path <- newest(bnef_dir, bcfg$viewer$pattern)
if (is.na(charts_path) && is.na(viewer_path)) {
  message("BNEF NEO not found in ", bnef_dir, " (set OPSI_BNEF_DIR); the BNEF layer is skipped.")
} else {
  private_dir <- Sys.getenv("OPSI_TA_PRIVATE_DIR", file.path(out_dir, "private"))
  dir.create(private_dir, recursive = TRUE, showWarnings = FALSE)
  probe <- file.path(private_dir, "probe.csv")
  inside <- startsWith(normalizePath(private_dir, winslash = "/"), normalizePath(repo_root, winslash = "/"))
  if (inside) {
    ignored <- suppressWarnings(system2("git", c("-C", shQuote(repo_root), "check-ignore", "-q", shQuote(probe)), stdout = FALSE, stderr = FALSE))
    if (!identical(ignored, 0L)) stop("Refusing to write BNEF outputs to ", private_dir, ": git would track it (subscription data).")
  }
  writeLines(c("BloombergNEF subscription data (New Energy Outlook). Internal use only.",
               "Do not commit, publish, export or share outside the licence. Built by scripts/63_build_transition_additionality.R."),
             file.path(private_dir, "README_PRIVATE.txt"))
  if (!is.na(charts_path)) {
    ch <- bcfg$charts
    rd <- function(spec) ta_bnef_block(read_xlsx_copy(charts_path, spec$sheet), spec$title)
    ab_e <- rd(ch$abatement_baseline); ab_z <- rd(ch$abatement_potential)
    in_e <- rd(ch$investment_baseline); in_z <- rd(ch$investment_potential)
    levers <- ta_bnef_levers(ab_e, ab_z, in_e, in_z, bcfg, cfg)
    cover <- ta_bnef_lever_coverage(ab_e, ab_z, bcfg, cfg)
    utils::write.csv(levers, file.path(private_dir, "bnef_levers.csv"), row.names = FALSE)
    utils::write.csv(cover, file.path(private_dir, "bnef_lever_coverage.csv"), row.names = FALSE)
    message("BNEF levers: ", nrow(levers), " from ", basename(charts_path), "; levers cover ", round(100 * cover$covered), "% of the extra abatement in ", cover$year)
  }
  if (!is.na(viewer_path)) {
    db_csv <- Sys.getenv("OPSI_TA_NEO_DB_CSV", file.path(private_dir, paste0(tools::file_path_sans_ext(basename(viewer_path)), "__DB.csv")))
    if (!file.exists(db_csv)) {
      message("Exporting the DB sheet of ", basename(viewer_path), " (Excel; slow) to ", db_csv)
      tmp <- tempfile(fileext = ".xlsb"); file.copy(viewer_path, tmp)
      st <- system2("powershell", c("-NoProfile", "-ExecutionPolicy", "Bypass", "-File", shQuote(file.path(repo_root, "scripts", "utils", "convert_xlsb_sheet.ps1")),
                                    "-Path", shQuote(tmp), "-Sheet", bcfg$viewer$sheet, "-Out", shQuote(db_csv)))
      unlink(tmp)
      if (!identical(st, 0L) || !file.exists(db_csv)) stop("Could not export the NEO Data Viewer DB sheet")
    }
    db <- ta_bnef_db_prepare(utils::read.csv(db_csv, header = FALSE, colClasses = "character", check.names = FALSE))
    countries <- ta_bnef_countries(db, bcfg, cfg)
    utils::write.csv(countries, file.path(private_dir, "bnef_countries.csv"), row.names = FALSE)
    message("BNEF countries: ", length(unique(countries$iso3)), " economies x ", length(unique(countries$aib_tech)), " sectors from ", basename(viewer_path))
  }
  cat("Private BNEF outputs in", private_dir, "\n")
}
