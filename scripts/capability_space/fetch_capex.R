# Industrial Capability Space: capital-equipment purchases by industry (Output J6, autos as a buyer of capital
# equipment). Three sources, each one published file per table, fetched with single requests and cached by vintage
# (OPSI_CS_VINTAGE):
#   bea_fixed_assets_detail  BEA Detailed Fixed Assets: investment in private nonresidential fixed assets by industry
#                            and asset type, detailnonres_inv1.xlsx (current dollars) and detailnonres_inv2.xlsx
#                            (fixed-cost 2017 dollars), ~12 MB each.
#   bea_capital_flow_1997    BEA 1997 Capital Flow Table, flow1997.xls (the last capital flow table BEA produced).
#   census_aces_robotics     Census ACES robotic equipment capital expenditures by industry, Tables 2a and 2b,
#                            2019-2022 (no robotics tables are published for 2018 or 2023 onward as of 2026-12-21).
# apps.bea.gov's robots.txt disallows crawlers outside a few paths. As for the module's other BEA published files,
# this script makes one request per named file (no crawling, no link following, no retry loops beyond cs_download's
# policy for transient errors) and reuses the cached copy on re-runs. No API key is needed.
#
# Writes:
#   outputs/capability_space/observations/{bea_fixed_assets_detail,bea_capital_flow_1997,census_aces_robotics}.csv.gz
#   outputs/capability_space/normalized/bea_fixed_assets_detail/{assets,industries}.csv.gz
#   outputs/capability_space/normalized/bea_capital_flow_1997/{commodities,industries}.csv.gz
# Run: Rscript scripts/capability_space/fetch_capex.R [--sources=bea_fixed_assets_detail,bea_capital_flow_1997,
#        census_aces_robotics] [--start=1947] [--aces-years=2019,2020,2021,2022]

local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]))) else getwd()
  source(file.path(here, "..", "utils", "capability_space_io.R"))
})
root <- cs_find_root()
cfg <- cs_config(root)
# Only the helpers this script needs (other workstreams add R/capability_space files concurrently).
for (f in c("cs_schema.R", "cs_capex.R")) source(file.path(root, "R", "capability_space", f))
if (!requireNamespace("readxl", quietly = TRUE)) stop("Package 'readxl' is required.")

args <- commandArgs(trailingOnly = TRUE)
arg <- function(name, default) {
  a <- grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(a)) sub(paste0("^--", name, "="), "", a[1]) else default
}
sources <- strsplit(arg("sources", "bea_fixed_assets_detail,bea_capital_flow_1997,census_aces_robotics"), ",")[[1]]
start_year <- as.integer(arg("start", "1947"))
aces_years <- as.integer(strsplit(arg("aces-years", "2019,2020,2021,2022"), ",")[[1]])
vintage <- cs_vintage()
today <- format(Sys.Date(), "%Y-%m-%d")
read_text <- function(path, sheet, ...) suppressMessages(readxl::read_excel(path, sheet = sheet, col_names = FALSE,
                                                                             col_types = "text", ...))
status_line <- function(id, obs) cat(sprintf("%s: %d observations; status: %s\n", id, nrow(obs),
  paste(names(table(obs$status)), table(obs$status), sep = "=", collapse = ", ")))
read_indicators <- function(source_id) {
  y <- yaml::read_yaml(file.path(cs_path(cfg, "sources"), paste0(source_id, ".yml")))
  dplyr::bind_rows(lapply(y$indicators, function(i) {
    i$capability_dimensions <- cs_collapse(unlist(i$capability_dimensions)); as.data.frame(i, stringsAsFactors = FALSE)
  }))
}
# Validate before writing: schema and vocabulary (cs_validate_table), indicator checks (cs_check_observations),
# unique ids and one unit per indicator. Warnings go to the acquisition log; errors stop the fetch.
check_ids <- function(obs, id) {
  dup <- sum(duplicated(obs$observation_id))
  if (dup) stop(dup, " duplicate observation ids in ", id)
  units <- tapply(obs$unit, obs$indicator_id, function(u) length(unique(u)))
  if (any(units > 1)) stop(id, ": more than one unit within an indicator")
  iss <- rbind(cs_validate_table(obs, "observations", cfg$schema, cfg$vocab),
               cs_check_observations(obs, read_indicators(id)))
  if (nrow(iss)) {
    cs_log(cfg, id, paste("validation:", paste(iss$severity, iss$check, iss$detail, collapse = " || ")))
    if (any(iss$severity == "error")) stop(id, ": observation validation errors (see the acquisition log)")
  }
}

# ---- BEA Detailed Fixed Assets ---------------------------------------------------------------------------------
if ("bea_fixed_assets_detail" %in% sources) {
  sid <- CS_FA_DETAIL_SOURCE
  base <- "https://apps.bea.gov/national/FA2004/Details/xls/"
  files <- c(current = "detailnonres_inv1.xlsx", real = "detailnonres_inv2.xlsx")
  obs <- list(); assets <- NULL; inds <- NULL
  for (m in names(files)) {
    p <- cs_download(cfg, sid, paste0(base, files[[m]]), files[[m]], vintage = vintage, timeout = 900)
    if (is.na(p)) { cs_log(cfg, sid, paste("no file", files[[m]])); next }
    sheets <- readxl::excel_sheets(p)
    if (!"Datasets" %in% sheets) stop(files[[m]], " has no Datasets sheet")
    if (is.null(inds)) inds <- cs_fa_detail_industries(read_text(p, "readme"))
    ind_sheet <- read_text(p, if ("336M" %in% sheets) "336M" else inds$industry_code[1])
    if (is.null(assets)) assets <- cs_fa_detail_assets(ind_sheet)
    updated <- grep("^Updated ", trimws(ind_sheet[[1]]), value = TRUE)[1]
    long <- cs_fa_detail_parse(read_text(p, "Datasets"))
    miss_ind <- setdiff(unique(long$industry_code), inds$industry_code)
    if (length(miss_ind)) cs_log(cfg, sid, paste("industry codes not in readme:", paste(miss_ind, collapse = ", ")))
    miss_as <- setdiff(unique(long$asset_code), assets$asset_code)
    if (length(miss_as)) cs_log(cfg, sid, paste("asset codes without a label on the 336M sheet:",
                                                paste(miss_as, collapse = ", ")))
    # Cross-check: the 336M sheet total-equipment cell for the last year equals the Datasets cell.
    last_col <- ncol(ind_sheet)
    yr_row <- which(trimws(ind_sheet[[2]]) == "NIPA Asset Types")[1]
    eq_row <- which(trimws(ind_sheet[[1]]) == "EQUIPMENT")[1]
    if (!is.na(yr_row) && !is.na(eq_row)) {
      y_last <- as.integer(ind_sheet[[last_col]][yr_row])
      sheet_v <- as.numeric(ind_sheet[[last_col]][eq_row])
      ds_v <- long$value[long$industry_code == "336M" & long$asset_code == "EQ00" & long$year == y_last]
      if (!isTRUE(all.equal(sheet_v, ds_v))) stop("336M total equipment ", y_last, ": sheet ", sheet_v, " vs Datasets ", ds_v)
    }
    o <- cs_fa_detail_observations(long, m, assets, source_id = sid, vintage = vintage, extraction_date = today,
                                   start_year = start_year,
                                   release_note = if (!is.na(updated)) paste("file", tolower(updated)) else NULL)
    cs_log(cfg, sid, sprintf("%s: %d series, %d industries, %d asset codes, years %d-%d (kept from %d); %s",
                             files[[m]], length(unique(long$series_id)), length(unique(long$industry_code)),
                             length(unique(long$asset_code)), min(long$year), max(long$year), start_year,
                             if (is.na(updated)) "no update date" else updated))
    obs[[m]] <- o
  }
  if (length(obs)) {
    obs <- do.call(rbind, obs)
    check_ids(obs, sid)
    cs_write_normalized(cfg, assets, sid, "assets")
    cs_write_normalized(cfg, inds, sid, "industries")
    cs_write_observations(cfg, obs, sid)
    status_line(sid, obs)
  }
}

# ---- BEA 1997 Capital Flow Table -------------------------------------------------------------------------------
if ("bea_capital_flow_1997" %in% sources) {
  sid <- CS_CFT97_SOURCE
  p <- cs_download(cfg, sid, "https://apps.bea.gov/industry/xls/flow1997.xls", "flow1997.xls", vintage = vintage)
  if (is.na(p)) stop("flow1997.xls not downloaded; see the acquisition log.")
  parsed <- cs_cft97_parse(read_text(p, "180x123Combined"))
  bad <- parsed$totals[abs(parsed$totals$published_total - parsed$totals$row_sum) > 1 |
                         is.na(parsed$totals$published_total), ]
  cs_log(cfg, sid, sprintf("%d commodities x %d using industries; %d commodity rows where the published Total differs from the row sum by more than $1m",
                           nrow(parsed$totals), nrow(parsed$industries), nrow(bad)))
  if (!all(CS_CFT97_AUTO_INDUSTRIES %in% parsed$industries$industry_code)) stop("auto using industries not found")
  obs <- cs_cft97_observations(parsed, source_id = sid, vintage = vintage, extraction_date = today)
  check_ids(obs, sid)
  cs_write_normalized(cfg, parsed$totals[, c("commodity_code", "commodity_label", "published_total", "row_sum")],
                      sid, "commodities")
  cs_write_normalized(cfg, parsed$industries, sid, "industries")
  cs_write_observations(cfg, obs, sid)
  status_line(sid, obs)
}

# ---- Census ACES robotics --------------------------------------------------------------------------------------
if ("census_aces_robotics" %in% sources) {
  sid <- CS_ACES_ROBOTICS_SOURCE
  vals <- list(); rses <- list()
  for (y in aces_years) {
    u <- sprintf("https://www2.census.gov/programs-surveys/aces/visualizations/%d/robotics/", y)
    pa <- cs_download(cfg, sid, paste0(u, "table2a.xlsx"), sprintf("%d_table2a.xlsx", y), vintage = vintage)
    pb <- cs_download(cfg, sid, paste0(u, "table2b.xlsx"), sprintf("%d_table2b.xlsx", y), vintage = vintage)
    if (is.na(pa)) { cs_log(cfg, sid, paste("no Table 2a for", y)); next }
    vals[[as.character(y)]] <- cs_aces_robotics_parse(read_text(pa, 1), y)
    if (!is.na(pb)) rses[[as.character(y)]] <- cs_aces_robotics_parse(read_text(pb, 1), y, value_header = "robotic")
    syms <- vals[[as.character(y)]]$symbol
    cs_log(cfg, sid, sprintf("%d: %d industry lines; symbols %s", y, nrow(vals[[as.character(y)]]),
                             if (all(is.na(syms))) "none" else paste(names(table(syms)), table(syms), sep = "=", collapse = ", ")))
  }
  if (!length(vals)) stop("No ACES robotics tables downloaded; see the acquisition log.")
  v <- do.call(rbind, vals); r <- if (length(rses)) do.call(rbind, rses) else NULL
  unknown <- setdiff(unique(v$symbol[!is.na(v$symbol)]), CS_ACES_SYMBOLS$symbol)
  if (length(unknown)) cs_log(cfg, sid, paste("unrecognised symbols (status not_available):", paste(unknown, collapse = ", ")))
  obs <- cs_aces_robotics_observations(v, r, source_id = sid, vintage = vintage, extraction_date = today)
  check_ids(obs, sid)
  cs_write_observations(cfg, obs, sid)
  status_line(sid, obs)
}
