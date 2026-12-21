# Portfolio allocation model: cross-check the battery chain plant pipeline against the NAATBatt / NLR North American
# Li-ion supply-chain facility database (R/portfolio/pm_naatbatt.R).
#
# Reads:  the NAATBatt workbook (env OPSI_NAATBATT_XLSX, default data/raw/naatbatt/naatbatt-database-september2026.xlsx;
#         data/raw is not tracked), outputs/portfolio/pilot_us/battery_chain/research/pipeline_plants.csv and
#         config/portfolio/pilot_us/naatbatt_crosswalk.csv (hand-checked NAATBatt ID -> plant_id).
# Writes: outputs/portfolio/pilot_us/battery_chain/research/naatbatt_{conflicts,locations,candidates,components,workforce}.csv
#
# Source: NAATBatt International and National Laboratory of the Rockies (NLR, formerly NREL) for the U.S. DOE,
# "Lithium-Ion Battery Supply Chain Database", current as of Sept. 22, 2026. Free use and copying with the notice
# kept; credit DOE/NLR/Alliance/NAATBatt in any publication.
#
# Usage: Rscript scripts/62_naatbatt_crosscheck.R [--qc-cutoff=2026]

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
opt <- function(name, default) { a <- grep(paste0("^--", name, "="), commandArgs(trailingOnly = TRUE), value = TRUE); if (length(a)) sub(paste0("^--", name, "="), "", a[1]) else default }
qc_cutoff <- as.integer(opt("qc-cutoff", "2026"))

xlsx <- Sys.getenv("OPSI_NAATBATT_XLSX", file.path(repo_root, "data", "raw", "naatbatt", "naatbatt-database-september2026.xlsx"))
if (!file.exists(xlsx)) stop("NAATBatt workbook not found: set OPSI_NAATBATT_XLSX or place it under data/raw/naatbatt/")
sheets <- c(cells = "Electrode & Cell Manufacturing", bgm = "Battery Grade Materials", raw = "Raw Materials",
            other = "Other Battery Components & Mat.", rec = "Recycling-Repurposing")
read_sheet <- function(s) {
  df <- suppressMessages(readxl::read_excel(xlsx, sheet = s, col_types = "text", .name_repair = "minimal"))
  df <- df[, nzchar(names(df)) & !duplicated(names(df)), drop = FALSE]
  as.data.frame(df, stringsAsFactors = FALSE)
}
naat <- do.call(rbind, lapply(names(sheets), function(k) naat_prepare(read_sheet(sheets[[k]]), k)))
message(sprintf("NAATBatt rows: %d (%s)", nrow(naat), paste(names(table(naat$sheet)), table(naat$sheet), collapse = ", ")))

rd <- file.path(repo_root, "outputs", "portfolio", "pilot_us", "battery_chain", "research")
pipeline <- utils::read.csv(file.path(rd, "pipeline_plants.csv"), stringsAsFactors = FALSE)
cw <- utils::read.csv(file.path(repo_root, "config", "portfolio", "pilot_us", "naatbatt_crosswalk.csv"),
                      stringsAsFactors = FALSE, colClasses = "character")
cw$naat_id[is.na(cw$naat_id)] <- ""
missing_ids <- setdiff(cw$naat_id[nzchar(cw$naat_id)], naat$naat_id)
if (length(missing_ids)) stop("Crosswalk NAATBatt IDs not in the workbook: ", paste(missing_ids, collapse = ", "))
missing_plants <- setdiff(pipeline$plant_id, cw$plant_id)
if (length(missing_plants)) warning("Pipeline plants without a crosswalk row: ", paste(missing_plants, collapse = ", "))

wr <- function(x, f) { utils::write.csv(x, file.path(rd, f), row.names = FALSE, na = ""); message(sprintf("%s: %d rows", f, nrow(x))) }
conf <- naat_compare(naat, pipeline, cw, qc_cutoff = qc_cutoff)
wr(conf, "naatbatt_conflicts.csv")
wr(naat_locations(naat, cw, pipeline), "naatbatt_locations.csv")
wr(naat_candidates(naat, cw), "naatbatt_candidates.csv")
wr(naat_components(naat), "naatbatt_components.csv")
wr(naat_workforce_intensity(naat), "naatbatt_workforce.csv")
message(sprintf("Conflicts to review (QC %d or later): %d of %d crosswalked plants", qc_cutoff, sum(conf$review), nrow(conf)))
