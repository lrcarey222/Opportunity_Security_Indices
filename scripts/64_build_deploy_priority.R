# Deploy priority (High / Medium / Low) for Deployment & Use cells from security, demand and climate lenses
# (config/deploy_priority.yml; R/strategic_position/deploy_priority.R). Phase 1: computed beside Accelerate / Watch
# from an existing engine run, for review before the engine switch.
#
#   Rscript scripts/64_build_deploy_priority.R
#
# Inputs:
#   OPSI_SP_TBL          the engine's strategic_position_tbl.rds (default data/processed/outputs/strategic_position_tbl.rds)
#   OPSI_TA_OUT_DIR      transition additionality outputs of scripts/63 (aib_sectors.csv; default
#                        data/processed/transition_additionality)
#   OPSI_TA_PRIVATE_DIR  its private BNEF outputs (bnef_countries.csv; default <OPSI_TA_OUT_DIR>/private). Optional:
#                        without it the climate lens uses the IEA World share everywhere.
# Outputs (BNEF-derived values: private folder only):
#   <private>/deploy_priority_cells.csv   one row per Deployment cell: lens readings, priority, reason
#   <private>/deploy_priority_vs_mode.csv priority against Accelerate / Watch, counts only

repo_root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  starts <- c(if (length(fa)) dirname(sub("^--file=", "", fa[1])), getwd())
  for (start in starts) {
    d <- normalizePath(start, winslash = "/", mustWork = FALSE)
    repeat {
      if (file.exists(file.path(d, "config", "deploy_priority.yml"))) return(d)
      if (dirname(d) == d) break
      d <- dirname(d)
    }
  }
  stop("Cannot find the repo root (a folder holding config/deploy_priority.yml).")
})
source(file.path(repo_root, "R", "strategic_position", "deploy_priority.R"))

sp_path <- Sys.getenv("OPSI_SP_TBL", file.path(repo_root, "data", "processed", "outputs", "strategic_position_tbl.rds"))
ta_dir <- Sys.getenv("OPSI_TA_OUT_DIR", file.path(repo_root, "data", "processed", "transition_additionality"))
private_dir <- Sys.getenv("OPSI_TA_PRIVATE_DIR", file.path(ta_dir, "private"))
if (!file.exists(sp_path)) stop("Missing engine table ", sp_path, " (set OPSI_SP_TBL)")
if (!file.exists(file.path(ta_dir, "aib_sectors.csv"))) stop("Missing ", file.path(ta_dir, "aib_sectors.csv"), " (run scripts/63)")

cfg <- yaml::read_yaml(file.path(repo_root, "config", "deploy_priority.yml"))
sp <- readRDS(sp_path)
world <- utils::read.csv(file.path(ta_dir, "aib_sectors.csv"), stringsAsFactors = FALSE)
bnef_path <- file.path(private_dir, "bnef_countries.csv")
bnef <- if (file.exists(bnef_path)) utils::read.csv(bnef_path, stringsAsFactors = FALSE) else NULL
if (is.null(bnef)) message("No BNEF country lens in ", private_dir, "; the climate lens uses the IEA World share everywhere.")

# the fossil share of generation sits in the deployment-need measures; join it when the engine table lacks it
if (!"dnm_fossil_power_share" %in% names(sp)) {
  dn_path <- Sys.getenv("OPSI_DN_TBL", file.path(dirname(dirname(sp_path)), "processed", "deployment_need_tbl.rds"))
  if (file.exists(dn_path)) {
    dn <- readRDS(dn_path)
    fs <- unique(dn[!is.na(dn$dnm_fossil_power_share), c("iso3", "dnm_fossil_power_share")])
    fs <- fs[!duplicated(fs$iso3), ]
    sp$dnm_fossil_power_share <- fs$dnm_fossil_power_share[match(sp$iso3, fs$iso3)]
  } else message("No deployment-need table at ", dn_path, " (set OPSI_DN_TBL): no fossil share, so IEA-world power cells are not assessed on climate.")
}

cells <- dp_build(sp, bnef, world, cfg)
dir.create(private_dir, recursive = TRUE, showWarnings = FALSE)
utils::write.csv(cells, file.path(private_dir, "deploy_priority_cells.csv"), row.names = FALSE, na = "")
mode <- ifelse(is.na(cells$deploy_mode), "not_assessed", cells$deploy_mode)
xt <- as.data.frame.matrix(table(priority = factor(cells$deploy_priority, DP_LEVELS), mode = mode))
utils::write.csv(cbind(priority = rownames(xt), xt), file.path(private_dir, "deploy_priority_vs_mode.csv"), row.names = FALSE)

cat("Engine table:", sp_path, "\n")
cat("Deployment cells:", nrow(cells), "\n\nPriority against Accelerate / Watch:\n"); print(xt)
cat("\nPriority by technology:\n"); print(table(cells$tech, factor(cells$deploy_priority, DP_LEVELS)))
cat("\nClimate basis:\n"); print(table(cells$climate_basis, cells$lens_climate, useNA = "ifany"))
cat("\nWrote", private_dir, "\n")
