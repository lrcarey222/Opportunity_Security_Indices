# Industrial Capability Space: country-level mining and refining supply of battery minerals (lithium, nickel,
# cobalt, graphite; manganese from USGS only). IO script.
#   iea_critical_minerals  IEA Critical Minerals Dataset 2026 (xlsx; CC BY 4.0 per its Notice sheet). Not downloaded:
#                          the workbook path is passed with --iea-file=PATH (or env OPSI_IEA_CRITICAL_MINERALS_FILE),
#                          copied byte for byte into data/raw/capability_space/iea_critical_minerals/<vintage>/ with a
#                          MANIFEST row (sha256), then parsed from that copy. Sheet '2 Total supply for key minerals':
#                          base year (evidence_type observed as published, quality caution: the column belongs to the
#                          base-case table and its basis is not stated) and base case projections (modeled) by
#                          country, mining and refining.
#   usgs_mcs               USGS Mineral Commodity Summaries 2026 data release (CC0), MCS2026_Commodities_Data.csv:
#                          world mine production by country, 2024-2025. One request (ScienceBase file URL listed on
#                          the data release item, doi:10.5066/P1WKQ63T), cached by vintage through cs_download.
# Writes outputs/capability_space/observations/{iea_critical_minerals,usgs_mcs}.csv.gz and normalized tables
# (outputs/capability_space/normalized/<source_id>/): parsed cells, published-arithmetic checks, country shares.
# Shares are derived descriptive ratios kept in the normalized layer; they are not written as observations.
#
# Usage (from the repo root):
#   Rscript scripts/capability_space/fetch_minerals.R --iea-file=PATH [--only=iea|usgs]
#   Rebuild from the raw copy without a new vintage folder: set OPSI_CS_VINTAGE to the copy's vintage and pass
#   --iea-file=data/raw/capability_space/iea_critical_minerals/<vintage>/<file>.xlsx (same sha256: nothing is copied).

local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]))) else getwd()
  source(file.path(here, "..", "utils", "capability_space_io.R"))
})
root <- cs_find_root()
cfg <- cs_config(root)
# Only the helpers this script needs (other workstreams add R/capability_space files concurrently).
for (f in c("cs_schema.R", "cs_minerals.R")) source(file.path(root, "R", "capability_space", f))
if (!requireNamespace("readxl", quietly = TRUE)) stop("Package 'readxl' is required.")

args <- commandArgs(trailingOnly = TRUE)
arg <- function(name, default) {
  a <- grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(a)) sub(paste0("^--", name, "="), "", a[1]) else default
}
only <- strsplit(arg("only", "iea,usgs"), ",")[[1]]
run <- function(part) part %in% only
vintage <- cs_vintage()
extraction_date <- format(Sys.Date(), "%Y-%m-%d")

read_indicators <- function(source_id) {
  y <- yaml::read_yaml(file.path(cs_path(cfg, "sources"), paste0(source_id, ".yml")))
  dplyr::bind_rows(lapply(y$indicators, function(i) {
    i$capability_dimensions <- cs_collapse(unlist(i$capability_dimensions)); as.data.frame(i, stringsAsFactors = FALSE)
  }))
}
finish <- function(obs, source_id) {
  iss <- rbind(cs_validate_table(obs, "observations", cfg$schema, cfg$vocab),
               cs_check_observations(obs, read_indicators(source_id)))
  if (nrow(iss)) {
    cs_log(cfg, source_id, paste("validation:", paste(iss$severity, iss$check, iss$detail, collapse = " || ")))
    if (any(iss$severity == "error")) stop(source_id, ": observation validation errors (see the acquisition log)")
  }
  if (any(duplicated(obs$observation_id))) stop(source_id, ": duplicate observation ids")
  cs_write_observations(cfg, obs, source_id)
  cat(sprintf("%s: %d observations; status: %s\n", source_id, nrow(obs),
              paste(names(table(obs$status)), table(obs$status), sep = "=", collapse = ", ")))
  invisible(obs)
}
pct <- function(x) ifelse(is.na(x), "NA", sprintf("%.1f%%", 100 * x))
log_shares <- function(source_id, summ) {
  for (i in seq_len(nrow(summ))) {
    s <- summ[i, ]
    cs_log(cfg, source_id, sprintf("%s %d: top3 %s = %s; top1 %s = %s; USA: %s", s$series, s$year, s$top3,
      pct(s$top3_share), s$top1, pct(s$top1_share),
      if (is.na(s$us_note)) sprintf("%s (rank %s among listed)", pct(s$us_share), s$us_rank_among_listed) else s$us_note))
  }
}

# --- IEA Critical Minerals Dataset ------------------------------------------------------------------------------

if (run("iea")) {
  SRC <- "iea_critical_minerals"
  iea_file <- arg("iea-file", Sys.getenv("OPSI_IEA_CRITICAL_MINERALS_FILE", ""))
  if (!nzchar(iea_file) || !file.exists(iea_file))
    stop("IEA: pass the workbook path with --iea-file=PATH (or set OPSI_IEA_CRITICAL_MINERALS_FILE)")
  dir <- cs_raw_dir(cfg, SRC, vintage)
  dest <- file.path(dir, basename(iea_file))
  sha_in <- digest::digest(file = iea_file, algo = "sha256")
  if (file.exists(dest)) {
    if (digest::digest(file = dest, algo = "sha256") != sha_in)
      stop("IEA: raw vintage ", vintage, " already holds a different '", basename(dest), "'; vintage folders are immutable")
  } else {
    if (!file.copy(iea_file, dest, copy.date = TRUE)) stop("IEA: copy into the raw vintage folder failed")
    if (digest::digest(file = dest, algo = "sha256") != sha_in) { unlink(dest); stop("IEA: copy is not byte-identical") }
    cs_manifest_append(dir, dest, paste0("local file supplied via --iea-file (", basename(iea_file), "); publisher page ",
                                         "named in the workbook Notice sheet: https://www.iea.org/data-and-statistics/data-tools/critical-minerals-data-explorer"),
                       "copied_local_file")
  }
  cs_log(cfg, SRC, sprintf("raw copy %s (sha256 %s)", basename(dest), sha_in))

  sheets <- readxl::excel_sheets(dest)
  notice_sheet <- sheets[sheets == "Notice"]
  if (length(notice_sheet) != 1) stop("IEA: no Notice sheet; licence cannot be confirmed")
  notice <- paste(stats::na.omit(unlist(suppressMessages(readxl::read_excel(dest, sheet = notice_sheet, col_names = FALSE,
                                                                             col_types = "text")))), collapse = " ")
  if (!grepl("CC BY 4.0", notice, fixed = TRUE)) stop("IEA: Notice sheet does not state CC BY 4.0; stop and review the licence")
  cs_log(cfg, SRC, paste("Notice sheet:", gsub("\\s+", " ", notice)))

  sup <- sheets[grepl("^2 Total supply", sheets)]
  if (length(sup) != 1) stop("IEA: expected one sheet named '2 Total supply ...', found ", length(sup))
  raw <- as.data.frame(suppressMessages(readxl::read_excel(dest, sheet = sup, col_names = FALSE, col_types = "text",
                                                           .name_repair = "minimal")), stringsAsFactors = FALSE)
  meta <- cs_min_iea_sheet_meta(raw)
  if (!identical(meta$unit, "kt") || !identical(meta$case_label, "base case"))
    stop("IEA: unexpected supply sheet title '", meta$title, "'")
  tidy <- cs_min_parse_iea_supply(raw)
  cs_log(cfg, SRC, sprintf("sheet '%s': %d blocks, years %s; base year %d", sup, length(unique(tidy$block_label)),
                           paste(sort(unique(tidy$year)), collapse = ","), min(tidy$year)))

  chk <- cs_min_iea_consistency(tidy)
  # tolerances: published values carry 3 significant figures and the published top-3 share 3 decimals
  bad <- chk[(!is.na(chk$rel_diff) & abs(chk$rel_diff) > 0.01) | (!is.na(chk$top3_abs_diff) & abs(chk$top3_abs_diff) > 0.005), ]
  cs_log(cfg, SRC, sprintf("arithmetic checks: %d block-years; max |sum-total|/total %.4f; max |top3 computed-published| %.4f; %d outside tolerance",
                           nrow(chk), max(abs(chk$rel_diff), na.rm = TRUE), max(abs(chk$top3_abs_diff), na.rm = TRUE), nrow(bad)))
  for (i in seq_len(nrow(bad))) cs_log(cfg, SRC, paste("check outside tolerance:", bad$block_label[i], bad$year[i]))

  sh_in <- tidy[tidy$measure_kind == "level", ]
  sh_in$series <- sh_in$block_label
  sh <- cs_min_shares(sh_in)
  bm <- cs_min_iea_block_map()
  sh$summary <- merge(sh$summary, setNames(bm[, c("block_label", "bsc_stage_id", "in_scope")], c("series", "bsc_stage_id", "in_scope")),
                      by = "series")
  sh$summary$period_role <- ifelse(sh$summary$year == min(tidy$year), "base_year", "projection")
  log_shares(SRC, sh$summary[sh$summary$in_scope & sh$summary$period_role == "base_year", ])

  cs_write_normalized(cfg, tidy, SRC, "supply_tidy")
  cs_write_normalized(cfg, chk, SRC, "supply_checks")
  cs_write_normalized(cfg, sh$country[, c("block_label", "mineral", "stage_slug", "bsc_stage_id", "in_scope", "year",
                                          "period_role", "row_label", "geo_id", "row_type", "value", "status", "total",
                                          "share", "rank_among_listed")], SRC, "supply_shares")
  cs_write_normalized(cfg, sh$summary, SRC, "supply_share_summary")
  cs_write_normalized(cfg, bm, SRC, "block_stage_map_DRAFT")
  cs_write_normalized(cfg, meta, SRC, "supply_sheet_meta")
  finish(cs_min_iea_observations(tidy, meta, SRC, vintage, extraction_date), SRC)
}

# --- USGS Mineral Commodity Summaries 2026 data release ------------------------------------------------------------

if (run("usgs")) {
  SRC <- "usgs_mcs"
  file <- "MCS2026_Commodities_Data.csv"
  # File URL as listed on ScienceBase item 696a75d5d4be0228872d3bf8 (doi:10.5066/P1WKQ63T), read 2026-12-21.
  url <- "https://www.sciencebase.gov/catalog/file/get/696a75d5d4be0228872d3bf8?f=__disk__eb%2F4d%2Fd1%2Feb4dd129d4f08cfba010a8b11cbbd2d88bbefdcb"
  # public checksum the item listed for this file on 2026-12-21, kept with the source metadata
  md5_listed <- yaml::read_yaml(file.path(cs_path(cfg, "sources"), paste0(SRC, ".yml")))$source$file_md5
  if (!is.character(md5_listed) || nchar(md5_listed) != 32) stop("usgs_mcs.yml: source$file_md5 is missing or malformed")
  p <- cs_download(cfg, SRC, url, file, vintage = vintage, timeout = 300)
  if (is.na(p)) stop("USGS: download failed for ", file, "; see the acquisition log")
  md5 <- digest::digest(file = p, algo = "md5")
  cs_log(cfg, SRC, sprintf("%s md5 %s (%s the MD5 listed on the ScienceBase item on 2026-12-21)", file, md5,
                           if (md5 == md5_listed) "matches" else "DIFFERS FROM"))
  df <- readr::read_csv(p, col_types = readr::cols(.default = readr::col_character()),
                        locale = readr::locale(encoding = "windows-1252"), na = character(), progress = FALSE)
  tidy <- cs_min_parse_usgs(df)
  cs_log(cfg, SRC, sprintf("%d world mine production rows: %s", nrow(tidy),
                           paste(names(table(tidy$chapter)), table(tidy$chapter), sep = "=", collapse = ", ")))
  sh_in <- tidy; sh_in$series <- tidy$chapter
  sh <- cs_min_shares(sh_in)
  log_shares(SRC, sh$summary)
  cs_write_normalized(cfg, tidy, SRC, "world_mine_production_tidy")
  cs_write_normalized(cfg, sh$country[, c("chapter", "mineral", "bsc_stage_id", "year", "country_label", "geo_id", "row_type",
                                          "value", "status", "total", "share", "rank_among_listed")], SRC, "world_mine_production_shares")
  cs_write_normalized(cfg, sh$summary, SRC, "world_mine_production_share_summary")
  finish(cs_min_usgs_observations(tidy, SRC, vintage, extraction_date, file), SRC)
}
message("done")
