# Industrial Capability Space: USDA ERS 2020 commuting zones (county -> labour market) for the anchor-role diagnostics.
# Downloads the ERS 2020 commuting-zone CSV and writes data/capability_space/concordances/county_cz2020.csv: every ERS
# county plus the legacy CBP county codes (renames, merges, splits, Connecticut's former counties) mapped through
# CS_CZ_LEGACY (R/capability_space/cs_anchor_cz.R) with a mapping_quality. US territories outside the CZ system are
# not mapped. URL changes with each ERS release: override with OPSI_ERS_CZ2020_URL.
# Run: Rscript scripts/capability_space/fetch_commuting_zones.R

local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]))) else getwd()
  source(file.path(here, "..", "utils", "capability_space_io.R"))
})
root <- cs_find_root(); cfg <- cs_config(root); cs_source_engine(root)

source_id <- "usda_ers_commuting_zones"
url <- Sys.getenv("OPSI_ERS_CZ2020_URL", "https://www.ers.usda.gov/media/6968/2020-commuting-zones.csv")
f <- cs_download(cfg, source_id, url, "2020-commuting-zones.csv")
if (is.na(f)) stop("Download failed; see the acquisition log.")
ers <- utils::read.csv(f, colClasses = "character", fileEncoding = "UTF-8-BOM", check.names = FALSE)
need <- c("FIPStxt", "CountyName", "StateName", "CZ2020", "CZName")
if (!all(need %in% names(ers))) stop("Unexpected ERS columns: ", paste(names(ers), collapse = ", "))
cw <- cs_cz_crosswalk(ers)
out <- file.path(cs_path(cfg, "concordances"), "county_cz2020.csv")
utils::write.csv(cw, out, row.names = FALSE, na = "")
cs_log(cfg, source_id, sprintf("county_cz2020.csv: %d counties (%d legacy codes) in %d commuting zones", nrow(cw),
                               sum(cw$note != "ERS 2020 commuting zones"), length(unique(cw$cz2020))))
cat("Wrote", out, "\n")
