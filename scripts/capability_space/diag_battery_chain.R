# Industrial Capability Space diagnostics, Output K: the battery supply chain in eight stages (BSC-S1..S8).
# Descriptive only: counts, published levels, shares of published totals and Balassa RCA, one measure per table,
# statuses kept distinct. No score, no index, no ranking of stages, no causal reading.
# Pure helpers: R/capability_space/cs_battery.R (plus cs_ontology.R and cs_battery_facilities.R, read only).
#
# Usage (from the repo root, after the battery fetchers and the curated facilities build):
#   Rscript scripts/capability_space/diag_battery_chain.R [--cache=PATH]   (PATH: optional RDS of the filtered inputs)
#
# Inputs (no raw files are read):
#   observations/census_trade_hs.csv.gz, iea_critical_minerals.csv.gz, usgs_mcs.csv.gz, census_cbp.csv.gz,
#     census_asm.csv.gz
#   normalized/atlas_hs92/atlas_hs92_basket_country_product_year.csv.gz, atlas_hs92_country_total_year.csv.gz
#     (world product totals are not in the observation store)
#   normalized/uspto_patentsview/counts_battery_stage_grant_year.csv.gz, counts_battery_stage_scope_grant_year.csv.gz
#     (the battery-stage CPC overlay writes no observations)
#   data/capability_space/concordances/battery_chain_hs6.csv, patents_cpc_scope.csv
#   data/capability_space/mappings/extension_battery_supply_chain.yml, pilot_activities.yml, extension_stationary_storage.yml
#   data/capability_space/curated/us_battery_chain_facilities.csv, us_battery_cell_plants_ownership.csv
#   data/capability_space/events/EVT-*.yml; config/capability_space/module.yml
#   data/reference/economic_security_agreements.csv (the repo's existing US FTA partner list)
# Outputs: outputs/capability_space/diagnostics/K_battery_supply_chain/K*.csv, K*.png (4), README_K.md

suppressPackageStartupMessages(library(ggplot2))

root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  start <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]), mustWork = FALSE)) else getwd()
  d <- normalizePath(start, winslash = "/", mustWork = FALSE)
  while (dirname(d) != d && !file.exists(file.path(d, "scripts", "utils", "capability_space_io.R"))) d <- dirname(d)
  d
})
source(file.path(root, "scripts", "utils", "capability_space_io.R"))
cfg <- cs_config(cs_find_root(root))
for (f in c("cs_schema.R", "cs_ontology.R", "cs_battery_facilities.R", "cs_battery.R"))
  source(file.path(cfg$root, "R", "capability_space", f))

say <- function(...) message(format(Sys.time(), "%H:%M:%S"), " [diag_battery_chain] ", ...)
K_DIR <- cs_path(cfg, "diagnostics", "K_battery_supply_chain")
dir.create(K_DIR, recursive = TRUE, showWarnings = FALSE)
write_k <- function(df, name, unit_note) {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  df$unit_note <- unit_note
  readr::write_csv(df, file.path(K_DIR, name), na = "")
  say("wrote ", name, " (", nrow(df), " rows)")
  invisible(df)
}
rd_chr <- function(p) utils::read.csv(p, colClasses = "character", na.strings = "", check.names = FALSE,
                                      encoding = "UTF-8", fileEncoding = "UTF-8")
read_obs <- function(id, codes = NULL, indicators = NULL) {
  f <- cs_path(cfg, "observations", paste0(id, ".csv.gz"))
  if (!file.exists(f)) stop("Missing ", f, ": run the fetcher for ", id, " first")
  o <- readr::read_csv(f, col_types = readr::cols(.default = readr::col_character(), value = readr::col_double()),
                       col_select = c("indicator_id", "geo_id", "geo_level", "classification_version",
                                      "classification_code", "counterpart_geo_id", "period", "value", "unit", "status",
                                      "evidence_type", "quality_flag", "quality_note", "source_id", "vintage"),
                       progress = FALSE)
  if (!is.null(codes)) o <- o[o$classification_code %in% codes, ]
  if (!is.null(indicators)) o <- o[o$indicator_id %in% indicators, ]
  as.data.frame(o, stringsAsFactors = FALSE)
}
read_norm <- function(...) {
  f <- cs_path(cfg, "normalized", ...)
  if (!file.exists(f)) stop("Missing ", f)
  as.data.frame(readr::read_csv(f, col_types = readr::cols(.default = "c"), progress = FALSE), stringsAsFactors = FALSE)
}
pct <- function(x, d = 1) ifelse(is.na(x), "n/a", paste0(formatC(100 * x, format = "f", digits = d), "%"))
num <- function(x, d = 0) ifelse(is.na(x), "n/a", formatC(x, format = "f", digits = d, big.mark = ","))
usd_bn <- function(x) ifelse(is.na(x), "n/a", paste0("$", formatC(x / 1e9, format = "f", digits = 2), " bn"))
md_table <- function(df) {
  df[] <- lapply(df, function(x) trimws(as.character(x)))
  c(paste0("| ", paste(names(df), collapse = " | "), " |"), paste0("|", paste(rep("---", ncol(df)), collapse = "|"), "|"),
    apply(df, 1, function(r) paste0("| ", paste(ifelse(is.na(r), "", r), collapse = " | "), " |")))
}
ST <- CS_BAT_STAGES

# Credits, taken from the source fragments (config/capability_space/sources/*.yml) so they follow the recorded terms.
src_frag <- function(id) yaml::read_yaml(cs_path(cfg, "sources", paste0(id, ".yml")))$source
IEA_CITE <- local({ l <- src_frag("iea_critical_minerals")$licence
  if (!grepl("Please cite this as:", l, fixed = TRUE)) stop("iea_critical_minerals.yml: no Notice-sheet citation in licence")
  trimws(sub("^.*Please cite this as:\\s*", "", l)) })
IEA_CREDIT <- paste0("Source: ", IEA_CITE, " (Critical Minerals Dataset 2026 workbook), CC BY 4.0; shares computed by OSI")
USGS_CREDIT <- "Source: USGS Mineral Commodity Summaries 2026 (public domain); shares computed by OSI"
NAATBATT_CREDIT <- local({ cit <- gsub("\\s+", " ", src_frag("curated_battery_chain_facilities")$citation)
  db <- regmatches(cit, regexpr("NAATBatt International and the National Laboratory.*?current as of [0-9]{1,2} [A-Za-z]+ [0-9]{4}", cit, perl = TRUE))
  cr <- regmatches(cit, regexpr("Credit: .*$", cit))
  if (!length(db) || !length(cr)) stop("curated_battery_chain_facilities.yml: NAATBatt citation or credit not found")
  paste0(db, ". ", cr) })
IEA_BASE_LABEL <- "IEA base-year value (from the base-case table)"

# ---- inputs: mappings and registries --------------------------------------------------------------------------
say("reading mappings, concordances, curated tables and events")
ext <- yaml::read_yaml(cs_path(cfg, "mappings", "extension_battery_supply_chain.yml"))
maps <- c("pilot_activities.yml", "extension_stationary_storage.yml", "extension_battery_supply_chain.yml")
apps <- do.call(rbind, lapply(maps, function(m)
  cs_compile_activities(yaml::read_yaml(cs_path(cfg, "mappings", m)))$applications[, c("activity_id", "capability_id")]))
act_stage <- cs_bat_activity_stages(ext)
missing_acts <- setdiff(act_stage$activity_id, apps$activity_id)
if (length(missing_acts)) stop("Activities in stage_coverage not found in the mapping files: ", paste(missing_acts, collapse = ", "))
unmapped <- cs_bat_unmapped(ext, act_stage)
hs <- rd_chr(cs_path(cfg, "concordances", "battery_chain_hs6.csv"))
cs_bat_check_hs(hs)
naics_map <- cs_bat_naics_stages(cfg$industries, ext)
scope <- rd_chr(cs_path(cfg, "concordances", "patents_cpc_scope.csv"))
bscope <- scope[scope$scope_set %in% "battery_stage", ]
fac <- rd_chr(cs_path(cfg, "curated", "us_battery_chain_facilities.csv"))
cells_before <- rd_chr(cs_path(cfg, "curated", "us_battery_cell_plants_ownership.csv"))
ev_files <- sort(list.files(cs_path(cfg, "events"), pattern = "^EVT-.*\\.yml$", full.names = TRUE))
events <- lapply(ev_files, yaml::read_yaml)
ev <- cs_bat_events_by_stage(events)
agr <- rd_chr(file.path(cfg$root, "data", "reference", "economic_security_agreements.csv"))
fta <- cs_bat_fta_members(agr)

# ---- inputs: observations and normalized tables ------------------------------------------------------------------
# Reading the CBP and trade observation files takes most of the run time. --cache=PATH (optional) saves the filtered
# inputs below to an RDS at PATH, and reuses it on later runs while it exists (delete it after a fetcher rerun).
cache_f <- sub("^--cache=", "", grep("^--cache=", commandArgs(trailingOnly = TRUE), value = TRUE))
INPUT_VARS <- c("tr", "trade_vintage", "imp", "census_codes", "TR_YEARS", "stage_codes", "atl", "atlas_codes", "atot",
                "mins", "cbp", "asm", "pc", "psc", "scopes_with_counts")
if (length(cache_f) && file.exists(cache_f)) {
  say("loading cached inputs from --cache file")
  list2env(readRDS(cache_f), envir = environment())
} else {
say("reading Census HS trade observations")
tr <- read_obs("census_trade_hs", codes = hs$hs6, indicators = c("trade_hs.imports_general", "trade_hs.exports_total"))
trade_vintage <- paste(unique(tr$vintage), collapse = ";")
imp <- data.frame(code = tr$classification_code, partner = tr$counterpart_geo_id, year = as.integer(tr$period),
                  value = tr$value, status = tr$status, version = tr$classification_version,
                  stringsAsFactors = FALSE)[tr$indicator_id == "trade_hs.imports_general", ]
census_codes <- unique(tr$classification_code[tr$counterpart_geo_id == "WLD" & tr$status == "reported" & tr$value > 0])
TR_YEARS <- range(imp$year)

say("reading Atlas HS92 (normalized)")
stage_codes <- cs_bat_stage_codes_hs92(hs, meaningful = "yes")
atl <- read_norm("atlas_hs92", "atlas_hs92_basket_country_product_year.csv.gz")
atlas_codes <- unique(atl$product_hs92_code)
atl <- atl[atl$product_hs92_code %in% stage_codes$hs92_equivalent, ]
for (v in c("year")) atl[[v]] <- as.integer(atl[[v]])
for (v in c("export_value", "world_product", "world_total")) atl[[v]] <- as.numeric(atl[[v]])
atot <- read_norm("atlas_hs92", "atlas_hs92_country_total_year.csv.gz")
atot$year <- as.integer(atot$year); atot$export_value <- as.numeric(atot$export_value)

say("reading mineral observations (IEA, USGS)")
mins <- rbind(read_obs("iea_critical_minerals"), read_obs("usgs_mcs"))

say("reading CBP and ASM observations (battery-chain NAICS)")
cbp <- read_obs("census_cbp", codes = unique(naics_map$naics),
                indicators = c("census_cbp.establishments", "census_cbp.employment"))
cbp <- cbp[cbp$geo_id == "USA", ]
asm <- read_obs("census_asm", codes = unique(naics_map$naics), indicators = "census_asm.shipments")
asm <- asm[asm$geo_id == "USA", ]

say("reading patent battery-stage counts (normalized)")
pc <- read_norm("uspto_patentsview", "counts_battery_stage_grant_year.csv.gz")
pc$year <- as.integer(pc$year); pc$whole <- as.numeric(pc$whole); pc$frac <- as.numeric(pc$frac)
psc <- read_norm("uspto_patentsview", "counts_battery_stage_scope_grant_year.csv.gz")
scopes_with_counts <- unique(psc$code[as.numeric(psc$whole) > 0])
if (length(cache_f)) { saveRDS(mget(INPUT_VARS), cache_f); say("saved inputs to the --cache file") }
}

# ==== K1 minerals =================================================================================================
say("K1 minerals")
msh <- cs_bat_mineral_shares(mins)
hist <- msh[msh$evidence_type != "modeled", ]
proj <- msh[msh$evidence_type == "modeled", ]
k1_cols <- c("source_id", "indicator_id", "mineral", "measure", "stage_id", "period", "geo_id", "geo_level", "value",
             "unit", "status", "share", "rank_among_listed", "world_total", "world_status", "evidence_type", "value_basis",
             "quality_flag", "quality_note", "world_quality_note", "vintage")
write_k(hist[, k1_cols], "K1a_mineral_supply_country_shares.csv",
        paste0("value in the indicator's unit (IEA: kt as published; USGS: metric tons of contained metal, natural graphite in metric tons, manganese in thousand metric tons of content); share = value / published world total of the same indicator and year; no projections: IEA 2025 = ", IEA_BASE_LABEL,
               ", whose basis (actual or estimate) the sheet does not state (quality_flag caution), and USGS 2024-2025 as published. ", IEA_CREDIT, ". ", USGS_CREDIT))
msum <- cs_bat_mineral_summary(msh)
msum_h <- msum[msum$evidence_type != "modeled", ]
write_k(msum_h, "K1b_mineral_concentration_summary.csv",
        paste0("shares are fractions of the published world total; top3_share = sum of the three largest listed country shares; US share NA when the US row is withheld or not listed; no projections (", IEA_BASE_LABEL, " for 2025; USGS 2024-2025). ",
               IEA_CREDIT, ". ", USGS_CREDIT))
write_k(proj[, k1_cols], "K1c_mineral_supply_IEA_base_case_PROJECTION_country_shares.csv",
        paste0("PROJECTION (modeled): IEA 'base case' (operating and announced projects weighted by probability of coming online), kt as published; share = value / projected world total. ", IEA_CREDIT))
write_k(msum[msum$evidence_type == "modeled", ], "K1d_mineral_concentration_IEA_base_case_PROJECTION_summary.csv",
        paste0("PROJECTION (modeled): IEA base case; shares are fractions of the projected world total. ", IEA_CREDIT))

# ==== K2 US imports ===============================================================================================
say("K2 US imports")
k2v <- cs_bat_imports_by_stage(imp, hs)
write_k(k2v, "K2a_us_imports_value_by_stage.csv",
        "USD, current, Census general imports (GEN_VAL_YR), world total; code_class 'all codes' = every HS6 code of the stage in battery_chain_hs6.csv, the other classes split it by the code's specificity; codes enter and leave with HS revisions (HS2012 2013-16, HS2017 2017-21, HS2022 2022+)")
chn <- cs_bat_partner_share(imp, hs, data.frame(iso3 = "CHN", since_year = -Inf), "China (CHN; Hong Kong and Macau separate)")
write_k(chn, "K2b_us_imports_china_share.csv",
        "share = imports from China / imports from the world, Census general imports, USD current; level stage (sum of the stage's codes in the class) or hs6 (one code)")
k2_years <- c(TR_YEARS[1], TR_YEARS[2])
top <- cs_bat_top_partners(imp, hs, k2_years, n = 5)
write_k(top, "K2c_us_imports_top_partners.csv",
        "USD current, Census general imports; share = partner / world total for the stage (all codes); countries_sum_minus_world_usd checks that partner rows add up to the published world row")
ftas <- cs_bat_partner_share(imp, hs, fta[, c("iso3", "since_year")], "US FTA partners in force (data/reference/economic_security_agreements.csv)")
write_k(ftas, "K2d_us_imports_fta_partner_share.csv",
        paste0("share = imports from US FTA partners in force in the year / imports from the world, Census general imports, USD current; partners (", nrow(fta), "): ",
               paste(fta$iso3, collapse = ";"), "; no other partner grouping (allied, friend-shored) is applied"))
code_vals <- imp[imp$partner == "WLD", c("code", "year", "value", "status", "version")]
code_vals <- merge(code_vals, hs[, c("hs6", "stage_id", "product", "specificity", "census_hs_versions")], by.x = "code", by.y = "hs6")
code_vals <- code_vals[order(code_vals$stage_id, code_vals$code, code_vals$year), ]
names(code_vals)[names(code_vals) == "value"] <- "imports_usd"
names(code_vals)[names(code_vals) == "version"] <- "hs_version"
write_k(code_vals, "K2e_us_imports_value_by_code.csv",
        "USD, current, Census general imports from the world, one HS6 code per row; specificity from battery_chain_hs6.csv (battery-specific / mixed heading / broad)")

# ==== K3 export RCA ===============================================================================================
say("K3 export RCA (Atlas HS92, core countries)")
core <- unlist(cfg$countries_core)
rca <- cs_bat_stage_rca(atl, atot, stage_codes, core)
write_k(rca, "K3_export_rca_by_stage.csv",
        "Balassa RCA (unitless): (country's exports of the stage's HS92 codes / its total exports) / (world exports of those codes / world total exports); Atlas HS92 export values in USD current; only HS92 equivalents with hs92_meaningful = yes; status not_available where the country has no row for any of the codes")
write_k(stage_codes, "K3_stage_hs92_codes_used.csv", "HS92 6-digit codes used for each stage's RCA (hs92_meaningful = yes), with the HS6 codes of battery_chain_hs6.csv they stand for")

# ==== K4 US industry structure ====================================================================================
say("K4 industry structure")
k4 <- function(o, ind) {
  d <- o[o$indicator_id == ind, c("classification_code", "classification_version", "period", "value", "status", "unit", "quality_note")]
  names(d)[1:3] <- c("naics", "naics_version", "year")
  d <- merge(naics_map[, c("stage_id", "naics", "label", "rule")], d, by = "naics")
  d$year <- as.integer(d$year)
  d[order(d$stage_id, d$naics, d$year), ]
}
k4a <- k4(cbp, "census_cbp.establishments"); k4b <- k4(cbp, "census_cbp.employment"); k4c <- k4(asm, "census_asm.shipments")
naics_note <- "Each NAICS code is BROADER than its battery stage (e.g. 212393 holds lithium with barite, fluorspar and sulphur; 325180 all other basic inorganic chemicals); a code listed under several stages appears once per stage: never sum across stages or across NAICS versions"
write_k(k4a, "K4a_cbp_establishments.csv", paste0("establishments (count), County Business Patterns, US total, mid-March; ", naics_note))
write_k(k4b, "K4b_cbp_employment.csv", paste0("paid employees (count), County Business Patterns, US total, pay period including 12 March; withheld_disclosure rows have no value; ", naics_note))
asm_unit <- paste(unique(k4c$unit), collapse = ";")
write_k(k4c, "K4c_asm_shipments.csv", paste0("value of shipments and receipts for services (", asm_unit, "), Annual Survey of Manufactures / Economic Census years as stored, US total, manufacturing NAICS only; ", naics_note))
nm <- naics_map
nm$cbp_years <- vapply(nm$naics, function(n) { y <- sort(unique(as.integer(k4a$year[k4a$naics == n]))); if (length(y)) paste0(min(y), "-", max(y), " (", length(y), ")") else "none" }, character(1))
nm$asm_years <- vapply(nm$naics, function(n) { y <- sort(unique(k4c$year[k4c$naics == n])); if (length(y)) paste0(min(y), "-", max(y), " (", length(y), ")") else "none" }, character(1))
nm$cbp_withheld_employment_years <- vapply(nm$naics, function(n) paste(sort(unique(k4b$year[k4b$naics == n & k4b$status != "reported"])), collapse = ";"), character(1))
write_k(nm, "K4_naics_stage_map.csv", "NAICS codes per stage and the rule that assigns them (config/capability_space/module.yml and the extension mapping); years with observations in the store")

# ==== K5 facilities ===============================================================================================
say("K5 facilities")
fac$status_group <- cs_bat_facility_status_group(fac$status)
k5a <- cs_bf_by_owner_hq(fac, by = c("stage", "status"))
names(k5a)[names(k5a) == "stage"] <- "stage_id"
k5a$stage_label <- cs_bat_stage_label(k5a$stage_id)
write_k(k5a, "K5a_facilities_by_stage_status_owner_hq.csv",
        paste0("facility records (count); a joint venture is counted once under each owner HQ, so n_records is not additive across owner HQs (n_sole = records with that HQ only); NAATBatt rows give HQ country only, not ownership. NAATBatt rows: ", NAATBATT_CREDIT))
k5b <- cs_bf_summarise(fac, by = c("stage", "segment", "status"))
names(k5b)[names(k5b) == "stage"] <- "stage_id"
write_k(k5b, "K5b_facilities_by_stage_segment_status.csv",
        paste0("facility records and distinct site groups (count); n_with_capacity = records with a published nameplate; n_gcim_linked = records whose capacity or id is GCIM-linked (redistribution terms unsettled). NAATBatt rows: ", NAATBATT_CREDIT))
k5c <- cs_bat_facility_capacity(fac)
write_k(k5c, "K5c_facility_capacity_by_unit.csv",
        paste0("nameplate capacity summed only within one published unit (never converted or summed across units); GCIM-linked rows are kept apart (licence_class) because GCIM redistribution terms are unsettled; NAATBatt rows require the NAATBatt/NLR/DOE notice when published. NAATBatt rows: ", NAATBATT_CREDIT))

# ==== K6 patents ==================================================================================================
say("K6 patents")
k6 <- cs_bat_patent_stage(pc)
write_k(k6[, c("code", "stage_label", "year", "patents")], "K6a_patent_grants_by_stage.csv",
        "US utility patents granted (count) per grant year with at least one CPC group in the stage's battery-stage scopes (AI-drafted DRAFT overlay); a patent counts once per stage it touches (stages overlap); BSC-ANY = any battery-stage scope; BSC-S1 has no scope")
write_k(k6[, c("code", "stage_label", "year", "patents", "focal_frac", "focal_whole", "focal_share_frac", "focal_share_whole")],
        "K6b_patent_us_inventor_share_by_stage.csv",
        "share (fraction): focal_share_frac = US fractional inventor count / patents; focal_share_whole = patents with at least one US-located inventor / patents; USPTO grants only (home bias)")

# ==== K7 events ===================================================================================================
say("K7 events")
write_k(ev$by_stage, "K7_events_by_stage.csv",
        "one row per event x stage tagged in the event's affected_stages; no stage is inferred for untagged events; suitability as curated")

# ==== K0 coverage matrix ==========================================================================================
say("K0 coverage")
hsc <- cs_bat_hs_coverage(hs, census_codes, atlas_codes)
write_k(hsc, "K0b_hs6_coverage_by_code.csv", "one row per HS6 code of battery_chain_hs6.csv; census_data = any non-zero US import or export (world) in 2013-2025; atlas_data_usable = HS92 equivalent present in Atlas and hs92_meaningful = yes")
rows <- list(cs_bat_coverage_activities(act_stage, apps, unmapped))
add <- function(stage, dim, now, before, detail = "", basis = "") rows[[length(rows) + 1]] <<- data.frame(
  stage_id = stage, dimension = dim, n_now = now, n_before = before, detail = detail, before_basis = basis, stringsAsFactors = FALSE)
for (s in ST$stage_id) {
  h <- hsc[hsc$stage_id == s, ]
  add(s, "HS6 codes in battery_chain_hs6.csv", nrow(h), NA, paste(h$hs6, collapse = ";"), "not reconstructable from current files")
  add(s, "HS6 codes with Census trade data", sum(h$census_data), sum(h$census_data & h$in_trade_basket_before_2026_12_21 == "TRUE"),
      paste(h$hs6[h$census_data], collapse = ";"), "codes flagged in_trade_basket_before_2026_12_21 (Census pulled only the auto basket before)")
  add(s, "HS6 codes with usable Atlas HS92 data (hs92_meaningful = yes)", sum(h$atlas_data_usable), NA,
      paste(h$hs6[h$atlas_data_usable], collapse = ";"), "not reconstructable (Atlas also kept mapping-file codes before)")
  add(s, "HS6 codes with neither Census nor usable Atlas data", sum(h$coverage == "none"), NA, paste(h$hs6[h$coverage == "none"], collapse = ";"), "")
  n <- nm[nm$stage_id == s, ]
  add(s, "NAICS codes assigned to the stage", nrow(n), sum(n$pre_existing), paste(n$naics, collapse = ";"), "codes in module.yml with a role other than battery_chain")
  add(s, "NAICS codes with CBP observations", sum(n$cbp_years != "none"), sum(n$cbp_years != "none" & n$pre_existing), paste(n$naics[n$cbp_years != "none"], collapse = ";"), "as above")
  add(s, "NAICS codes with ASM observations", sum(n$asm_years != "none"), sum(n$asm_years != "none" & n$pre_existing), paste(n$naics[n$asm_years != "none"], collapse = ";"), "as above")
  b <- bscope[bscope$stage_id %in% s, ]
  add(s, "CPC battery-stage scopes", nrow(b), 0L, paste(b$scope_id, collapse = ";"), "the core scope set had no stage-tagged scopes (its battery and material scopes are unstaged)")
  add(s, "CPC battery-stage scopes with patent counts", sum(b$scope_id %in% scopes_with_counts), 0L, "", "as above")
  f <- fac[fac$stage == s, ]
  add(s, "facility records (curated, primary stage)", nrow(f), if (s == "BSC-S4") nrow(cells_before) else 0L,
      paste(names(table(f$segment)), table(f$segment), sep = "=", collapse = ";"),
      "us_battery_cell_plants_ownership.csv (cell plants) was the only curated battery facility table")
  mh <- unique(msh$indicator_id[msh$stage_id == s & msh$evidence_type != "modeled"])
  mp <- unique(msh$indicator_id[msh$stage_id == s & msh$evidence_type == "modeled"])
  add(s, "mineral supply indicators, not projected (IEA base-year value from the base-case table; USGS)", length(mh), 0L, paste(mh, collapse = ";"), "both sources were added on 2026-12-21")
  add(s, "mineral supply indicators, IEA base-case projection (modeled)", length(mp), 0L, paste(mp, collapse = ";"), "as above")
  e <- if (is.null(ev$by_stage)) character() else ev$by_stage$event_id[ev$by_stage$stage_id == s]
  add(s, "events tagged to the stage", length(e), 0L, paste(e, collapse = ";"), "audit 2026-12-21: none of the 17 earlier events was battery-specific or stage-tagged")
}
k0 <- do.call(rbind, lapply(rows, function(d) { if (is.null(d$before_basis)) d$before_basis <- ifelse(
  grepl("^activities|^requirement|^capabilities|^manifestations", d$dimension), "activities in pilot_activities.yml and extension_stationary_storage.yml (stage_coverage)",
  ifelse(grepl("^unmapped", d$dimension), "unmapped requirements are new with the extension", "")); d }))
k0$stage_label <- cs_bat_stage_label(k0$stage_id)
dim_order <- unique(k0$dimension)
k0 <- k0[order(match(k0$dimension, dim_order), k0$stage_id), c("dimension", "stage_id", "stage_label", "n_now", "n_before", "before_basis", "detail")]
write_k(k0, "K0_coverage_matrix.csv", "counts of registry entries, codes, records or indicators per stage (not data values); n_before = the same count restricted to what existed before the 2026-12-21 battery build, NA where it cannot be reconstructed")
k0w <- stats::reshape(k0[, c("dimension", "stage_id", "n_now")], idvar = "dimension", timevar = "stage_id", direction = "wide")
names(k0w) <- sub("^n_now\\.", "", names(k0w))
k0w <- k0w[match(dim_order, k0w$dimension), c("dimension", ST$stage_id)]
write_k(k0w, "K0_coverage_matrix_wide.csv", "counts (n_now of K0_coverage_matrix.csv), stages as columns")

# ==== charts (4) ==================================================================================================
say("charts")
INK <- "#191919"; INK2 <- "#666666"; GRID <- "#e6e6e6"; NA_FILL <- "#efefef"
PAL <- c("#257de0", "#f47230", "#00b894", "#f2a600", "#ee7fac")    # validated default categorical slots 1-5 (light)
SEQ <- c("#cce3fd", "#84b9f3", "#338ced", "#1b64be", "#0e3d7e")    # blue sequential ramp steps 100/250/400/550/700
theme_k <- theme_minimal(base_size = 10) +
  theme(panel.grid.minor = element_blank(), axis.text = element_text(colour = INK2), axis.title = element_text(colour = INK2),
        strip.text = element_text(colour = INK, face = "bold", hjust = 0), legend.position = "top",
        legend.text = element_text(colour = INK), plot.title = element_text(colour = INK, face = "bold"),
        plot.caption = element_text(colour = INK2, hjust = 0, size = 7.5))
# Wrap each caption line so long credits stay inside the image.
wrap_cap <- function(x, width = 140) paste(unlist(lapply(strsplit(x, "\n", fixed = TRUE)[[1]], function(l) strwrap(l, width))), collapse = "\n")

# K1: concentration of mining and refining, latest historical year per source (dot plot, shares on one axis)
lat <- do.call(rbind, lapply(split(msum_h, msum_h$source_id), function(d) d[d$year == max(d$year), ]))
lat$row <- paste0(tools::toTitleCase(lat$mineral), ": ", ifelse(lat$stage_id == "BSC-S1", "S1 ", "S2 "), tolower(lat$measure))
lat$panel <- ifelse(lat$source_id == "iea_critical_minerals", paste0(IEA_BASE_LABEL, ", ", unique(lat$year[lat$source_id == "iea_critical_minerals"]), " (Critical Minerals Dataset 2026)"),
                    paste0("USGS Mineral Commodity Summaries 2026, ", unique(lat$year[lat$source_id == "usgs_mcs"]), " mine production"))
lat <- lat[order(lat$panel, lat$stage_id, lat$mineral, decreasing = c(FALSE, TRUE, TRUE), method = "radix"), ]
lat$row <- factor(lat$row, levels = unique(lat$row))
dl <- rbind(data.frame(row = lat$row, panel = lat$panel, series = "Largest country", share = lat$top1_share),
            data.frame(row = lat$row, panel = lat$panel, series = "Three largest countries", share = lat$top3_share),
            data.frame(row = lat$row, panel = lat$panel, series = "United States", share = lat$us_share))
dl$series <- factor(dl$series, levels = c("Largest country", "Three largest countries", "United States"))
uslab <- data.frame(row = lat$row, panel = lat$panel,
                    lab = ifelse(is.na(lat$us_share), ifelse(lat$us_status == "withheld_disclosure", "US withheld", "US not listed"),
                                 paste0("US ", pct(lat$us_share))),
                    top = paste0(lat$top1, " ", pct(lat$top1_share, 0)))
g1 <- ggplot(dl, aes(share, row)) +
  geom_segment(data = lat, aes(x = 0, xend = 1, y = row, yend = row), colour = GRID, linewidth = 0.3, inherit.aes = FALSE) +
  geom_point(aes(colour = series), size = 2.8, na.rm = TRUE) +
  geom_text(data = uslab, aes(x = 1.02, y = row, label = lab), hjust = 0, size = 2.7, colour = INK2, inherit.aes = FALSE) +
  geom_text(data = merge(uslab, lat[, c("row", "panel", "top1_share")]), aes(x = top1_share, y = row, label = top), vjust = -0.9,
            size = 2.5, colour = INK, inherit.aes = FALSE) +
  facet_wrap(~panel, ncol = 1, scales = "free_y") +
  scale_colour_manual(values = PAL[1:3], name = NULL) +
  scale_x_continuous(labels = function(x) paste0(100 * x, "%"), limits = c(0, 1.2), breaks = seq(0, 1, 0.25)) +
  labs(x = "Share of published world total", y = NULL,
       title = "Battery minerals: how concentrated mining (S1) and refining (S2) are",
       caption = wrap_cap(paste0("Shares of each table's published world total. IEA: kt as published; the ", IEA_BASE_LABEL, " is the 2025 column of the base-case table, ",
                        "whose basis (actual or estimate) the sheet does not state; largest producers plus 'rest of world'. IEA projections are in K1c/K1d and are not shown.\n",
                        "USGS: contained metal (natural graphite: gross weight); its lithium world total excludes US production (US withheld). Dot labels: largest country.\n",
                        IEA_CREDIT, ". ", USGS_CREDIT, "."))) +
  theme_k + theme(panel.grid.major.y = element_blank())
ggsave(file.path(K_DIR, "K1_mineral_concentration.png"), g1, width = 9, height = 7.2, dpi = 150, bg = "white")

# K2: China's share of US imports by stage and year (heat map, all codes / battery-specific codes)
hm <- chn[chn$level == "stage" & chn$code_class %in% c("all codes", "battery-specific"), ]
hm$code_class <- factor(ifelse(hm$code_class == "all codes", "All HS6 codes of the stage (incl. broad and mixed headings)",
                               "Battery-specific HS6 codes only"),
                        levels = c("All HS6 codes of the stage (incl. broad and mixed headings)", "Battery-specific HS6 codes only"))
hm$stage_label <- factor(hm$stage_label, levels = rev(ST$stage_label))
g2 <- ggplot(hm, aes(year, stage_label, fill = share)) +
  geom_tile(colour = "white", linewidth = 0.6) +
  geom_text(aes(label = ifelse(is.na(share), "", formatC(100 * share, format = "f", digits = 0)),
                colour = !is.na(share) & share > 0.45), size = 2.6, show.legend = FALSE) +
  scale_colour_manual(values = c(`FALSE` = INK, `TRUE` = "white")) +
  scale_fill_gradientn(colours = SEQ, limits = c(0, 1), labels = function(x) paste0(100 * x, "%"), na.value = NA_FILL,
                       name = "China's share of US imports") +
  facet_wrap(~code_class, ncol = 1) +
  scale_x_continuous(breaks = seq(TR_YEARS[1], TR_YEARS[2], 2), expand = c(0, 0)) +
  labs(x = NULL, y = NULL, title = "China's share of US imports by battery supply-chain stage (percent)",
       caption = wrap_cap(width = 165, paste0("Census general imports, USD current, ", TR_YEARS[1], "-", TR_YEARS[2], ". Codes from data/capability_space/concordances/battery_chain_hs6.csv (DRAFT); many are broad or mixed headings,\n",
                        "so the top panel describes the codes, not battery trade. S5 has no HS6 code (packs are inside 850760). HS2022-only codes (8549.13-19, 870124, 870460) start in 2022;\n",
                        "S6 vehicle codes start in 2017. Hong Kong and Macau are separate partners. Blank: no battery-specific code in the stage.\n",
                        "Battery-specific codes: ", { b <- split(hs$hs6[hs$specificity == "battery-specific"], hs$stage_id[hs$specificity == "battery-specific"])
                          paste(sub("BSC-", "", names(b)), vapply(b, paste, "", collapse = ", "), collapse = "; ") },
                        " (S4 includes nickel-metal hydride 850750; S6 is plug-in hybrids only, as 'only an electric motor' codes also cover fuel-cell and trolley vehicles)."))) +
  theme_k + theme(legend.key.width = unit(1.6, "cm"), panel.grid = element_blank())
ggsave(file.path(K_DIR, "K2_us_imports_china_share.png"), g2, width = 9.5, height = 6.8, dpi = 150, bg = "white")

# K3: export RCA by stage for the core countries, latest Atlas year (heat map, binned)
ry <- max(rca$year)
r3 <- rca[rca$year == ry, ]
brks <- c(0, 0.5, 1, 2, 4, Inf); bl <- c("< 0.5", "0.5 to 1", "1 to 2", "2 to 4", "4 or more")
r3$bin <- factor(as.character(cut(r3$rca, brks, labels = bl, right = FALSE, include.lowest = TRUE)), levels = bl)
r3$stage_label <- factor(r3$stage_label, levels = rev(ST$stage_label[ST$stage_id %in% r3$stage_id]))
r3$country <- factor(r3$country, levels = core)
g3 <- ggplot(r3, aes(country, stage_label, fill = bin)) +
  geom_tile(colour = "white", linewidth = 0.6) +
  geom_text(aes(label = ifelse(is.na(rca), "", formatC(rca, format = "f", digits = 1)), colour = bin %in% bl[4:5]),
            size = 2.3, show.legend = FALSE) +
  scale_colour_manual(values = c(`FALSE` = INK, `TRUE` = "white")) +
  scale_fill_manual(values = stats::setNames(SEQ, bl), na.value = NA_FILL, name = "Export RCA", drop = FALSE) +
  labs(x = NULL, y = NULL, title = paste0("Revealed comparative advantage in battery-chain exports by stage, ", ry),
       caption = paste0("Atlas of Economic Complexity HS92 exports; Balassa RCA of the stage's codes (1 = the world average share).\n",
                        "Only HS92 equivalents marked meaningful in battery_chain_hs6.csv: S4 (850760 -> 850780) and S6 (EV codes -> all-vehicle codes) have none\n",
                        "and are not shown; S5 has no code. Codes are mostly broad or mixed headings (K3_stage_hs92_codes_used.csv).")) +
  theme_k + theme(panel.grid = element_blank(), axis.text.x = element_text(angle = 0, size = 7.5))
ggsave(file.path(K_DIR, "K3_export_rca_by_stage.png"), g3, width = 10, height = 3.8, dpi = 150, bg = "white")

# K5: US facility records by stage and status group (stacked bars, counts)
fs <- as.data.frame(table(stage_id = factor(fac$stage, levels = ST$stage_id),
                          status_group = factor(fac$status_group, levels = CS_BAT_FACILITY_STATUS_GROUP_ORDER)), stringsAsFactors = FALSE)
fs$stage_label <- factor(cs_bat_stage_label(fs$stage_id), levels = rev(ST$stage_label))
fs <- fs[fs$Freq > 0, ]
fs$status_group <- factor(fs$status_group, levels = rev(CS_BAT_FACILITY_STATUS_GROUP_ORDER))
tot5 <- data.frame(stage_label = factor(ST$stage_label, levels = rev(ST$stage_label)),
                   Freq = as.integer(table(factor(fac$stage, levels = ST$stage_id))))
tot5$lab <- ifelse(tot5$Freq == 0, "no records (outside the table's scope)", paste0(tot5$Freq, ifelse(tot5$Freq == 1, " record", " records")))
g5 <- ggplot(fs, aes(Freq, stage_label, fill = status_group)) +
  geom_col(width = 0.65, colour = "white", linewidth = 0.5) +
  geom_text(aes(label = ifelse(Freq >= 3, Freq, "")), position = position_stack(vjust = 0.5), size = 2.7, colour = INK) +
  geom_text(data = tot5, aes(Freq, stage_label, label = lab), hjust = -0.05, size = 2.8, colour = INK2,
            inherit.aes = FALSE) +
  scale_fill_manual(values = stats::setNames(rev(PAL), rev(CS_BAT_FACILITY_STATUS_GROUP_ORDER)), name = NULL,
                    breaks = CS_BAT_FACILITY_STATUS_GROUP_ORDER) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.18))) + scale_y_discrete(limits = rev(ST$stage_label)) +
  labs(x = "Facility records", y = NULL, title = "US battery supply-chain facility records by stage and status (December 2026)",
       caption = wrap_cap(paste0("data/capability_space/curated/us_battery_chain_facilities.csv (OSI pipeline curation and NAATBatt rows, used with the NAATBatt notice).\n",
                        "NAATBatt rows: ", sub("\\. Credit: ", ".\nCredit: ", NAATBATT_CREDIT), "\n",
                        "Records, not plants: phases of one site are separate records. S1, S5, S6 and S8 are outside the table's scope.\n",
                        "Status as curated (announced, planned and pre-FID grouped). Capacity is not shown: units differ and some figures are GCIM-linked (licence unsettled)."))) +
  theme_k + theme(panel.grid.major.y = element_blank()) + guides(fill = guide_legend(nrow = 1))
ggsave(file.path(K_DIR, "K5_facilities_by_stage_status.png"), g5, width = 9.5, height = 5, dpi = 150, bg = "white")
say("wrote 4 PNGs")

# ==== README =======================================================================================================
say("README")
cov_dims <- c("activities (ACT, BES, BSC)", "capabilities used (CAP-XXX-NNN)", "manifestations used (sub-capabilities)",
              "HS6 codes in battery_chain_hs6.csv", "HS6 codes with Census trade data", "HS6 codes with usable Atlas HS92 data (hs92_meaningful = yes)",
              "HS6 codes with neither Census nor usable Atlas data", "NAICS codes assigned to the stage", "NAICS codes with CBP observations",
              "CPC battery-stage scopes", "facility records (curated, primary stage)", "mineral supply indicators, not projected (IEA base-year value from the base-case table; USGS)", "events tagged to the stage")
cw <- do.call(rbind, lapply(cov_dims, function(dm) {
  d <- k0[k0$dimension == dm, ]
  data.frame(dimension = dm, t(stats::setNames(ifelse(is.na(d$n_before) | d$n_before == d$n_now, as.character(d$n_now),
                                                      paste0(d$n_now, " (", d$n_before, ")")), sub("BSC-", "", d$stage_id))),
             check.names = FALSE, stringsAsFactors = FALSE)
}))
tot_dim <- function(dm, col = "n_now") sum(k0[[col]][k0$dimension == dm], na.rm = TRUE)
uniq_caps <- function(origins) { a <- merge(act_stage[act_stage$origin %in% origins, ], apps, by = "activity_id"); length(unique(a$capability_id)) }
n_unmapped <- nrow(unmapped)

# K1 text
mtxt <- function(src) {
  d <- msum_h[msum_h$source_id == src & msum_h$year == max(msum_h$year[msum_h$source_id == src]), ]
  sprintf("| %s | %s | %s | %d | %s %s | %s (%s) | %s | %s |", tools::toTitleCase(d$mineral), d$measure, sub("BSC-", "", d$stage_id), d$year,
          d$top1, pct(d$top1_share), pct(d$top3_share), d$top3,
          ifelse(is.na(d$us_share), ifelse(grepl("^not listed", d$us_status), "not listed", d$us_status), pct(d$us_share, 2)),
          num(d$world_total))
}
usgs_prev <- msum_h[msum_h$source_id == "usgs_mcs", c("mineral", "year", "top1", "top1_share", "top3_share")]
usgs_chg <- do.call(rbind, lapply(split(usgs_prev, usgs_prev$mineral), function(d) {
  d <- d[order(d$year), ]; data.frame(mineral = d$mineral[1], y0 = d$year[1], y1 = d$year[nrow(d)],
                                      t3_0 = d$top3_share[1], t3_1 = d$top3_share[nrow(d)]) }))
pj <- msum[msum$evidence_type == "modeled" & msum$year == max(msum$year[msum$evidence_type == "modeled"]), ]
pj_txt <- sprintf("%s %s: largest %s %s, three largest %s", tools::toTitleCase(pj$mineral), tolower(pj$measure), pj$top1, pct(pj$top1_share), pct(pj$top3_share))

# K2 text
ly <- TR_YEARS[2]; fy <- TR_YEARS[1]
v_all <- k2v[k2v$code_class == "all codes", ]
chs <- chn[chn$level == "stage" & chn$code_class == "all codes", ]
fts <- ftas[ftas$level == "stage" & ftas$code_class == "all codes", ]
k2_rows <- do.call(rbind, lapply(intersect(ST$stage_id, v_all$stage_id), function(s) {
  g <- function(d, y, col) { x <- d[[col]][d$stage_id == s & d$year == y]; if (length(x)) x else NA }
  tp <- top[top$stage_id == s & top$year == ly, ]
  data.frame(stage = cs_bat_stage_label(s),
             first = usd_bn(g(v_all, fy, "imports_usd")), last = usd_bn(g(v_all, ly, "imports_usd")),
             chn_first = pct(g(chs, fy, "share")), chn_last = pct(g(chs, ly, "share")),
             fta_last = pct(g(fts, ly, "share")),
             top3 = paste(sprintf("%s %s", tp$partner[1:min(3, nrow(tp))], pct(tp$share[1:min(3, nrow(tp))])), collapse = ", "),
             stringsAsFactors = FALSE)
}))
names(k2_rows) <- c("Stage", paste0("Imports ", fy), paste0("Imports ", ly), paste0("China share ", fy), paste0("China share ", ly),
                    paste0("FTA-partner share ", ly), paste0("Top 3 partners ", ly))
bs <- chn[chn$level == "stage" & chn$code_class == "battery-specific", ]
bs_txt <- do.call(c, lapply(unique(bs$stage_id), function(s) {
  d <- bs[bs$stage_id == s & bs$year %in% c(min(bs$year[bs$stage_id == s]), ly), ]
  sprintf("%s %s (%d) to %s (%d)", cs_bat_stage_label(s), pct(d$share[1]), d$year[1], pct(d$share[nrow(d)]), d$year[nrow(d)])
}))
li <- chn[chn$level == "hs6" & chn$id == "850760", ]
li_v <- code_vals[code_vals$code == "850760", ]
# S4 battery-specific codes: Li-ion (850760) and nickel-metal hydride (850750)
s4_bs <- hs$hs6[hs$stage_id == "BSC-S4" & hs$specificity == "battery-specific"]
nimh_v <- code_vals[code_vals$code == "850750" & code_vals$year == ly, "imports_usd"]
s4_bs_v <- sum(code_vals$imports_usd[code_vals$code %in% s4_bs & code_vals$year == ly], na.rm = TRUE)
# S6: codes for vehicles with 'only an electric motor' (also fuel-cell and trolley) are mixed headings
s6 <- hs[hs$stage_id == "BSC-S6", ]
s6_bs <- s6$hs6[s6$specificity == "battery-specific"]
s6_em <- s6$hs6[grepl("only an electric motor", s6$product, ignore.case = TRUE)]
# purified/spherical graphite: no HS6 line of its own (concordance notes)
sph <- hs$hs6[grepl("Purified/spherical graphite", hs$note, fixed = TRUE)]
mixed_share_last <- {
  a <- v_all$imports_usd[v_all$year == ly]; s <- sum(a)
  b <- k2v$imports_usd[k2v$code_class == "battery-specific" & k2v$year == ly]
  if (s > 0) sum(b) / s else NA }
chk <- top[top$year == ly, ]

# K3 text
r_last <- rca[rca$year == ry & rca$country %in% c("USA", "CHN", "KOR", "JPN", "DEU"), ]
k3_rows <- do.call(rbind, lapply(unique(r_last$stage_id), function(s) {
  d <- r_last[r_last$stage_id == s, ]
  data.frame(Stage = cs_bat_stage_label(s), t(stats::setNames(ifelse(is.na(d$rca), d$status, formatC(d$rca, format = "f", digits = 2)), d$country)),
             `HS92 codes` = d$n_codes[1], check.names = FALSE, stringsAsFactors = FALSE)
}))
us_r <- rca[rca$country == "USA" & rca$year %in% c(min(rca$year), ry), ]
us_r_txt <- paste(vapply(unique(us_r$stage_id), function(s) { d <- us_r[us_r$stage_id == s, ]
  sprintf("%s %s (%d) and %s (%d)", sub(" .*", "", cs_bat_stage_label(s)), formatC(d$rca[1], format = "f", digits = 2), d$year[1],
          formatC(d$rca[2], format = "f", digits = 2), d$year[2]) }, character(1)), collapse = "; ")
top_rca <- do.call(rbind, lapply(unique(r3$stage_id), function(s) { d <- r3[r3$stage_id == s & !is.na(r3$rca), ]; d <- d[order(-d$rca), ][1, ]
  data.frame(s = s, c = d$country, r = d$rca) }))

# K4 text
cbp_last <- max(k4b$year)
k4_rows <- do.call(rbind, lapply(seq_len(nrow(naics_map)), function(i) {
  n <- naics_map$naics[i]; s <- naics_map$stage_id[i]
  e <- k4a[k4a$naics == n & k4a$stage_id == s & k4a$year == cbp_last, ]
  m <- k4b[k4b$naics == n & k4b$stage_id == s & k4b$year == cbp_last, ]
  sh <- k4c[k4c$naics == n & k4c$stage_id == s, ]; sh <- sh[sh$year == suppressWarnings(max(sh$year)), ]
  data.frame(Stage = sub(" .*", "", cs_bat_stage_label(s)), NAICS = n, Label = naics_map$label[i],
             Est = if (nrow(e)) num(e$value) else paste("none in", cbp_last),
             Emp = if (nrow(m)) ifelse(m$status == "reported", num(m$value), m$status) else paste("none in", cbp_last),
             ASM = if (nrow(sh)) paste0(num(sh$value), " (", sh$year, ")") else "none", stringsAsFactors = FALSE)
}))
names(k4_rows)[4:6] <- c(paste0("Establishments ", cbp_last), paste0("Employment ", cbp_last), paste0("ASM shipments (", asm_unit, "), latest"))
b911 <- k4b[k4b$naics == "335911" & k4b$stage_id == "BSC-S4", ]
b911_txt <- paste(sprintf("%d %s", b911$year[b911$year %in% c(min(b911$year), 2007, 2017, cbp_last)],
                          num(b911$value[b911$year %in% c(min(b911$year), 2007, 2017, cbp_last)])), collapse = "; ")
withheld_txt <- {
  w <- unique(k4b[k4b$status != "reported", c("naics", "year", "status")])
  if (nrow(w)) paste(sprintf("%s %s (%s)", w$naics, w$year, w$status), collapse = "; ") else "none" }

# K5 text
k5_mat <- as.data.frame.matrix(table(factor(fac$stage, levels = ST$stage_id), factor(fac$status_group, levels = CS_BAT_FACILITY_STATUS_GROUP_ORDER)))
k5_tab <- data.frame(Stage = ST$stage_label, k5_mat, Total = rowSums(k5_mat), check.names = FALSE)
k5_tab <- k5_tab[k5_tab$Total > 0, ]
hq <- cs_bf_by_owner_hq(fac, by = "stage")
hq_txt <- do.call(c, lapply(unique(hq$stage), function(s) { d <- hq[hq$stage == s, ]; d <- d[order(-d$n_records), ][1:min(4, nrow(d)), ]
  sprintf("%s: %s", cs_bat_stage_label(s), paste(sprintf("%s %d", d$owner_hq_iso3, d$n_records), collapse = ", ")) }))
cells_cap <- k5c[k5c$stage_id == "BSC-S4" & k5c$capacity_unit == "GWh/yr", ]
# Sums by status group AND licence class, as in K5c: GCIM-linked and unlinked figures are never added together.
num_cap <- function(x) ifelse(is.na(x), "n/a", sub("\\.?0+$", "", num(x, 2)))
cells_cap_txt <- paste(unlist(lapply(CS_BAT_FACILITY_STATUS_GROUP_ORDER, function(g) {
  d <- cells_cap[cells_cap$status_group == g, ]
  if (!nrow(d)) return(NULL)
  d <- d[order(d$licence_class), ]
  paste0(g, ": ", paste(sprintf("%s %s GWh/yr (%d of %d records with a figure)", d$licence_class, num_cap(d$capacity_sum),
                                d$n_with_capacity, d$n_records), collapse = ", ")) })), collapse = "; ")
n_gcim <- sum(fac$capacity_gcim_flag != "none"); n_naat <- sum(grepl("naatbatt_free_with_notice", fac$data_licence))

# K6 text
k6s <- k6[k6$code != "BSC-ANY", ]
p_last <- max(k6$year)
k6_rows <- do.call(rbind, lapply(unique(k6s$code), function(s) {
  d <- k6s[k6s$code == s, ]
  win <- function(y0, y1) { x <- d[d$year >= y0 & d$year <= y1, ]; c(sum(x$patents), if (sum(x$patents) > 0) sum(x$focal_frac) / sum(x$patents) else NA) }
  a <- win(2001, 2005); b <- win(2011, 2015); c2 <- win(p_last - 4, p_last)
  data.frame(Stage = cs_bat_stage_label(s), p1 = num(a[1]), s1 = pct(a[2]), p2 = num(b[1]), s2 = pct(b[2]), p3 = num(c2[1]), s3 = pct(c2[2]),
             stringsAsFactors = FALSE)
}))
names(k6_rows) <- c("Stage", "Grants 2001-05", "US frac. share 2001-05", "Grants 2011-15", "US frac. share 2011-15",
                    paste0("Grants ", p_last - 4, "-", sprintf("%02d", p_last %% 100)), paste0("US frac. share ", p_last - 4, "-", sprintf("%02d", p_last %% 100)))
anyb <- k6[k6$code == "BSC-ANY", ]
any_txt <- sprintf("Any battery-stage scope: %s grants in %d (US fractional share %s; at least one US inventor on %s), against %s in 2001 (US share %s).",
                   num(anyb$patents[anyb$year == p_last]), p_last, pct(anyb$focal_share_frac[anyb$year == p_last]),
                   pct(anyb$focal_share_whole[anyb$year == p_last]), num(anyb$patents[anyb$year == 2001]), pct(anyb$focal_share_frac[anyb$year == 2001]))

# K7 text
k7_tab <- if (is.null(ev$by_stage)) data.frame() else {
  e <- unique(ev$by_stage[, c("event_id", "name", "start_date", "suitability")])
  e$stages <- vapply(e$event_id, function(i) paste(sub("BSC-", "", ev$by_stage$stage_id[ev$by_stage$event_id == i]), collapse = ", "), character(1))
  e$name <- substr(e$name, 1, 110)
  e[order(e$start_date), c("event_id", "start_date", "stages", "suitability", "name")]
}

readme <- c(
  "# K. The battery supply chain in eight stages",
  "",
  "How much of the lithium-ion battery supply chain does the module now cover, and what do its sources say about each stage: where mining and refining are concentrated, where US imports come from, which countries export each stage's products intensively, how large the US industries are, what US facilities exist or are planned, how much patenting there is, and which policy events touch each stage? Everything is descriptive. Each table holds one measure. Nothing is a score, an index or a ranking of stages, and nothing here estimates an effect. Industry, trade and patent data describe codes tagged with a stage. They are never assigned to capability nodes.",
  "",
  "Stages (ids used across the module): BSC-S1 mining and extraction; S2 refining and conversion; S3 components and materials (pCAM/CAM, anode material, electrolyte, separators, foils, binders, cans); S4 cell manufacturing; S5 modules, packs and BMS; S6 end uses (EV, stationary storage); S7 recycling and recovery; S8 production equipment.",
  "",
  "## Files",
  "",
  "| File | Measure |",
  "|---|---|",
  "| `K0_coverage_matrix.csv`, `K0_coverage_matrix_wide.csv` | Counts per stage of activities, capabilities, manifestations, HS6 codes (with Census / Atlas / no data), NAICS codes (with CBP / ASM observations), CPC scopes, facility records, mineral indicators and events; `n_before` where the pre-build state can be reconstructed |",
  "| `K0b_hs6_coverage_by_code.csv` | One row per HS6 code: Census data, Atlas series, HS92 meaningfulness |",
  "| `K1a_mineral_supply_country_shares.csv` | Country share of the published world total (IEA base-year value from the base-case table, 2025; USGS 2024-2025) |",
  "| `K1b_mineral_concentration_summary.csv` | Largest country, three largest, US value/status/share, residual, per mineral x stage x year |",
  "| `K1c_..._PROJECTION_country_shares.csv`, `K1d_..._PROJECTION_summary.csv` | The same for the IEA base-case projection (2030, 2035, 2040), kept apart from K1a/K1b |",
  "| `K2a_us_imports_value_by_stage.csv` | US general imports (USD) by stage x code class x year |",
  "| `K2b_us_imports_china_share.csv` | China's share of US imports, by stage x code class and by HS6 code |",
  "| `K2c_us_imports_top_partners.csv` | Five largest partner countries per stage, first and last year |",
  "| `K2d_us_imports_fta_partner_share.csv` | Share of US FTA partners in force (existing repo list) |",
  "| `K2e_us_imports_value_by_code.csv` | US general imports (USD) by HS6 code |",
  "| `K3_export_rca_by_stage.csv`, `K3_stage_hs92_codes_used.csv` | Balassa export RCA per stage for the 25 core countries, Atlas HS92 1995-2024 |",
  "| `K4_naics_stage_map.csv`, `K4a_cbp_establishments.csv`, `K4b_cbp_employment.csv`, `K4c_asm_shipments.csv` | US establishments, employment (CBP) and shipments (ASM) for the battery-chain NAICS codes |",
  "| `K5a_...owner_hq.csv`, `K5b_..._segment_status.csv`, `K5c_facility_capacity_by_unit.csv` | US facility records by stage x status x owner HQ; by segment; nameplate capacity within one unit with licence class |",
  "| `K6a_patent_grants_by_stage.csv`, `K6b_patent_us_inventor_share_by_stage.csv` | USPTO grants per stage per year; US inventor share |",
  "| `K7_events_by_stage.csv` | Policy and market events tagged to each stage |",
  "| `K1_mineral_concentration.png`, `K2_us_imports_china_share.png`, `K3_export_rca_by_stage.png`, `K5_facilities_by_stage_status.png` | Charts |",
  "",
  "Every CSV has a `unit_note` column.",
  "",
  "## K0. How much of the battery chain the module covers",
  "",
  sprintf("Counts now, with the pre-build count in brackets where it differs and can be reconstructed (see `before_basis` in the CSV). The mapping layer has %d activities tagged to a stage (%d before: the pilot's ACT-08/09/10/11/15/16/20 and the storage extension's BES-01..04), using %d distinct capability ids (%d before). %d requirements are listed as unmapped instead of being forced onto a capability.",
          tot_dim("activities (ACT, BES, BSC)"), tot_dim("activities (ACT, BES, BSC)", "n_before"), uniq_caps(c("existing_mapping", "battery_extension")),
          uniq_caps("existing_mapping"), n_unmapped),
  "",
  md_table(cw),
  "",
  sprintf("- HS6: %d codes in `battery_chain_hs6.csv`; %d have Census trade data (%d of them were in the Census basket before), %d have a usable (meaningful) Atlas HS92 series, and %d have neither (%s).",
          nrow(hsc), sum(hsc$census_data), sum(hsc$census_data & hsc$in_trade_basket_before_2026_12_21 == "TRUE"), sum(hsc$atlas_data_usable),
          sum(hsc$coverage == "none"), if (any(hsc$coverage == "none")) paste(hsc$hs6[hsc$coverage == "none"], collapse = ", ") else "none"),
  sprintf("- The extension's activities also cite HS codes not in `battery_chain_hs6.csv`: %s. They are not in K2 or K3.",
          { x <- setdiff(unlist(lapply(ext$activities, function(a) unlist(a$hs6))), hs$hs6); if (length(x)) paste(sort(unique(x)), collapse = ", ") else "none" }),
  sprintf("- NAICS: %d codes assigned to stages (some to several stages); %d have CBP observations, %d have ASM observations. Codes without observations: %s.",
          length(unique(nm$naics)), length(unique(nm$naics[nm$cbp_years != "none"])), length(unique(nm$naics[nm$asm_years != "none"])),
          paste(unique(nm$naics[nm$cbp_years == "none"]), collapse = ", ")),
  sprintf("- Patents: %d battery-stage CPC scopes (none for S1: ore winning sits in C22B and is filed under S2), %d with counts. Before the build the core scope set had battery and battery-material scopes (%s) but none was tagged to a stage.",
          nrow(bscope), sum(bscope$scope_id %in% scopes_with_counts),
          paste(scope$scope_id[scope$scope_set == "core" & (scope$domain %in% "battery" | grepl("^MAT-C01|Y02E60", scope$scope_id))], collapse = ", ")),
  sprintf("- Events: %d events carry `affected_stages`; %d other events are untagged and are not assigned a stage here (%s).",
          length(unique(ev$by_stage$event_id)), length(ev$untagged), paste(ev$untagged, collapse = ", ")),
  "",
  "## K1. Global concentration of mining and refining (IEA, USGS)",
  "",
  sprintf("Latest year of each source that is not a projection. IEA %d is labelled the %s: it is the earliest year column of IEA's 'base case' supply table, and the sheet does not state whether it is actual production or an estimate (these rows carry quality_flag caution). USGS %d is mine production as published. Shares are of the table's own published world total. IEA lists the largest countries plus 'rest of world'; USGS lists more countries plus 'other countries'.",
          max(msum_h$year[msum_h$source_id == "iea_critical_minerals"]), IEA_BASE_LABEL, max(msum_h$year[msum_h$source_id == "usgs_mcs"])),
  "",
  "| Mineral | Measure | Stage | Year | Largest | Three largest (ids) | US | World total |",
  "|---|---|---|---|---|---|---|---|",
  mtxt("iea_critical_minerals"),
  mtxt("usgs_mcs"),
  "",
  sprintf("World totals are in the indicator's unit (IEA: kt as published; USGS: metric tons of content, manganese thousand metric tons, natural graphite gross weight). USGS three-largest share, first to last year: %s.",
          paste(sprintf("%s %s (%d) to %s (%d)", usgs_chg$mineral, pct(usgs_chg$t3_0), usgs_chg$y0, pct(usgs_chg$t3_1), usgs_chg$y1), collapse = "; ")),
  "",
  sprintf("**Projection (modeled), IEA base case %d** (`K1c`, `K1d`): %s. The base case weights operating and announced projects by their probability of coming online; it is not a forecast of shares.",
          max(pj$year), paste(pj_txt, collapse = "; ")),
  "",
  "IEA's workbook has no year before its 2025 base-year column, so IEA gives no time path before the projection years; the time path available is USGS 2024-2025 and the IEA projection years.",
  "",
  paste0(IEA_CREDIT, ". ", USGS_CREDIT, "."),
  "",
  sprintf("## K2. US imports by stage, %d-%d (Census)", fy, ly),
  "",
  sprintf("General imports, USD current, all HS6 codes of the stage. FTA partners: the %d US FTA partners in force listed in `data/reference/economic_security_agreements.csv` (%s). No allied or other grouping is applied.",
          nrow(fta), paste(fta$iso3, collapse = ", ")),
  "",
  md_table(k2_rows),
  "",
  sprintf("Battery-specific codes only (China's share, first year with data to %d): %s.", ly, paste(bs_txt, collapse = "; ")),
  sprintf("S4's battery-specific codes are not Li-ion only: they are %s, and 850750 (nickel-metal hydride accumulators) was %s of US imports in %d (%s of the S4 battery-specific total of %s).",
          paste(s4_bs, collapse = " and "), usd_bn(nimh_v), ly, pct(nimh_v / s4_bs_v), usd_bn(s4_bs_v)),
  sprintf("S6's battery-specific codes are the plug-in hybrids (%s). The codes for vehicles with 'only an electric motor' (%s) are mixed headings, because that wording also takes in fuel-cell and trolley vehicles, so they enter the all-codes rows only.",
          paste(s6_bs, collapse = ", "), paste(s6_em, collapse = ", ")),
  sprintf("S2 trade excludes purified/spherical graphite: it has no HS6 line of its own and is declared under %s (S1 and S3 codes).",
          paste(sph, collapse = " or ")),
  sprintf("Lithium-ion accumulators (850760, S4; cells, modules and packs in one code): US imports %s in %d and %s in %d; China's share %s and %s.",
          usd_bn(li_v$imports_usd[li_v$year == fy]), fy, usd_bn(li_v$imports_usd[li_v$year == ly]), ly,
          pct(li$share[li$year == fy]), pct(li$share[li$year == ly])),
  sprintf("In %d, battery-specific codes were %s of the summed value of all stage codes; the rest is broad or mixed headings. Partner rows add up to the published world row (largest absolute gap in %d: %s USD).",
          ly, pct(mixed_share_last), ly, num(max(abs(chk$countries_sum_minus_world_usd)))),
  "",
  "## K3. Export RCA by stage (Atlas HS92)",
  "",
  sprintf("Balassa RCA of each stage's meaningful HS92 codes, %d, for five of the 25 core countries (all 25 and 1995-%d are in the CSV and the chart):", ry, ry),
  "",
  md_table(k3_rows),
  "",
  sprintf("Highest RCA among the core countries in %d: %s. US RCA, first and last year: %s.", ry,
          paste(sprintf("%s %s %s", sub(" .*", "", cs_bat_stage_label(top_rca$s)), top_rca$c, formatC(top_rca$r, format = "f", digits = 1)), collapse = "; "), us_r_txt),
  sprintf("Stages resting on one or two HS92 codes (read as those products, not as the stage): %s.",
          paste(vapply(names(which(table(stage_codes$stage_id) <= 2)), function(s) {
            d <- stage_codes[stage_codes$stage_id == s, ]
            sprintf("%s = %s", sub(" .*", "", cs_bat_stage_label(s)),
                    paste(sprintf("%s (%s)", d$hs92_equivalent, substr(hs$product[match(d$hs92_equivalent, hs$hs92_equivalent)], 1, 40)), collapse = ", ")) },
            character(1)), collapse = "; ")),
  sprintf("Stages without a meaningful HS92 code are not computed: %s.", paste(setdiff(ST$stage_label, cs_bat_stage_label(unique(stage_codes$stage_id))), collapse = "; ")),
  "",
  "## K4. US industry structure for battery-chain NAICS (CBP, ASM)",
  "",
  sprintf("Latest CBP year %d. Every NAICS code is broader than its stage, so these rows describe whole industries, never the battery part of them.", cbp_last),
  "",
  md_table(k4_rows),
  "",
  sprintf("Storage battery manufacturing (335911) employment over time: %s. Employment cells withheld for disclosure (no value): %s.", b911_txt, withheld_txt),
  "",
  "## K5. US facility pipeline by stage (curated)",
  "",
  sprintf("%d facility records (%d distinct site groups) as of December 2026. Records by stage and status group:", nrow(fac), length(unique(fac$site_group))),
  "",
  md_table(k5_tab),
  "",
  "Records by owner HQ (a joint venture counts once under each HQ; NAATBatt rows give HQ country only):",
  "",
  paste0("- ", hq_txt),
  "",
  sprintf("Published cell nameplate (S4, GWh/yr), summed within one unit and one licence class only, as in `K5c` (GCIM-linked figures, whose redistribution terms are unsettled, are never added to unlinked ones, so no single total is given): %s. %d records carry a GCIM-linked capacity or id, and %d need the NAATBatt notice when published.",
          cells_cap_txt, n_gcim, n_naat),
  "",
  paste0("NAATBatt rows: ", NAATBATT_CREDIT),
  "",
  "## K6. Patents by stage (USPTO)",
  "",
  "The battery-stage CPC overlay was built on 2026-12-22 from the module's patent extract (`counts_battery_stage_*` normalized tables; the overlay writes no observations). Grants by grant year; a patent counts once in each stage whose scopes it touches.",
  "",
  md_table(k6_rows),
  "",
  any_txt,
  "",
  "## K7. Events by stage",
  "",
  if (nrow(k7_tab)) md_table(k7_tab) else "No stage-tagged events.",
  "",
  sprintf("Untagged events (no stage inferred): %s. Several of these bear on batteries (for example the IRA and the 2024 Section 301 increases) but carry no `affected_stages` field.", paste(ev$untagged, collapse = ", ")),
  "",
  "## Method",
  "",
  "- **Stages.** Activities: own `stage` field (BSC-01..18) or `stage_coverage` (ACT, BES) in `extension_battery_supply_chain.yml`. HS6: `stage_id` in `battery_chain_hs6.csv` (each code in one stage). NAICS: `module.yml` battery_chain `stages`, plus module industries cited by a BSC activity, plus 335911/335910 at S4 (`K4_naics_stage_map.csv` gives the rule per row). CPC: `stage_id` of the battery_stage scope set. Facilities: the curated primary `stage`. Minerals: IEA mining blocks and USGS mine production at S1, IEA refining and battery-grade blocks at S2. Events: `affected_stages`.",
  "- **Shares** use only values whose status carries a number (reported, zero, estimated_by_source). Withheld, not-available and not-listed cells stay NA with their status. No value is imputed.",
  "- **Trade** is Census general imports (GEN_VAL_YR) by HS6 and partner; China = CHN only. Stage values sum the stage's codes and are split by code specificity so mixed headings stay visible.",
  "- **RCA** = (country's exports of the stage's HS92 codes / its total exports) / (world exports of those codes / world total exports), Atlas HS92. Only HS92 equivalents marked `hs92_meaningful = yes`; an HS92 code standing for two HS6 codes of one stage is counted once.",
  "- **Patents**: sum of fractional inventor counts = patents in the stage; US share = US fractional count / patents (also given as the share with at least one US inventor).",
  "",
  "## Caveats",
  "",
  sprintf("- **Mixed HS headings.** %d of %d codes are marked broad and %d mixed heading; only %d are battery-specific. Stage trade values and RCA describe these codes, not battery trade. Lithium concentrate sits in 253090 (minerals n.e.s.); pCAM in 285390 (inorganic compounds n.e.s.); LiPF6 in 282690; cathode material in 284190/284290 residuals; foils in general copper and aluminium foil codes; equipment codes are generic (dryers, calenders, welding, test instruments). Cells, modules and packs share 850760, so S4 and S5 cannot be separated in trade, and S5 has no code.",
          sum(hs$specificity == "broad"), nrow(hs), sum(hs$specificity == "mixed heading"), sum(hs$specificity == "battery-specific")),
  "- **HS revisions.** Census years use HS2012 (2013-16), HS2017 (2017-21) and HS2022 (2022+). Battery waste (8549.13-19) exists only from 2022 (854810 before, which also held primary-cell and lead waste); 285300 became 285390 in 2017; EV codes start in 2017 (870360-80, 870240) or 2022 (870124, 870460). Stage series change composition at these breaks; `n_codes_with_value` and `codes_with_value` show it.",
  "- **HS92 mapping.** Atlas data are HS92. S4 (850760 -> 850780, all other accumulators), S6 (EV codes -> all-vehicle codes) and the battery-waste codes have no meaningful HS92 equivalent, so K3 omits them. 'Weak' equivalents (residual headings) are excluded too.",
  sprintf("- **NAICS breadth.** Each NAICS code is broader than its stage (212393 lithium with barite, fluorspar and sulphur; 325180 all other basic inorganic chemicals; 562920 all materials recovery; 333249 all other industrial machinery). Codes appear under several stages; never sum across stages or NAICS versions (5-digit parents and their 6-digit children are both listed in S1). Codes without CBP observations (%s) are NAICS 2022 codes or ended with an earlier revision; the latest CBP year in the store (%d) is on NAICS 2017. ASM covers manufacturing only (no mining, wholesale or waste codes); its latest year in the store is %d.",
          paste(unique(nm$naics[nm$cbp_years == "none"]), collapse = ", "), cbp_last, max(k4c$year)),
  "- **AI-drafted mappings.** The BSC activities, their requirements, the new capability CAP-PRO-010 and seven manifestations, the HS6 stage list, the CPC battery-stage scopes, the IEA block-to-stage map, the NAICS stage tags and the events' stage tags are DRAFT (AI-drafted, not reviewed by a domain expert). The counts in K0 describe the registry, not US capability.",
  paste0("- **Licences.** IEA Critical Minerals Dataset 2026: CC BY 4.0, cited as the workbook's Notice sheet asks (", IEA_CITE, "); shares computed by OSI. USGS Mineral Commodity Summaries 2026 data release: public domain. Census trade: public domain. Atlas HS92: CC0 1.0 (citation requested). PatentsView: CC BY 4.0. (Licences as recorded in each source fragment.) Facilities: NAATBatt rows must keep the NAATBatt/NLR/DOE notice (", sub("\\.$", "", NAATBATT_CREDIT), "); GCIM-linked capacities and ids have unsettled redistribution terms and are flagged (`K5c` licence_class). No BNEF, Benchmark or IEA value-added data are used."),
  "- **Coverage gaps that remain.** No stand-alone US mine or concentrator records, no Ni/Co/Mn refining or sulphate plants, no binder or cell-can plants, a single recycling record, and nothing for S1, S5, S6 or S8 in the facility table. No manganese refining table in the IEA workbook and no IEA year before 2025. No mineral data beyond Li, Ni, Co, Mn and natural graphite. Patents are US grants only (home bias) and S1 has no CPC scope. Events before the battery build are untagged. Sub-capabilities carry no classification codes, and the `stage` field is not compiled into `tables/pilot_activities.csv`.",
  "- **Facilities are records, not plants.** Phases and expansions of one site are separate records (`site_group` groups them); statuses are as curated in December 2026 (NAATBatt rows September 2026); capacity units differ and are never converted.",
  "",
  "## Sources and reproduction",
  "",
  sprintf("- Inputs as listed at the top of `scripts/capability_space/diag_battery_chain.R`. Census trade vintage %s.", trade_vintage),
  "- This output: `Rscript scripts/capability_space/diag_battery_chain.R`. Helpers: `R/capability_space/cs_battery.R`. Tests: `tests/testthat/test-capability-space-battery.R`."
)
writeLines(readme, file.path(K_DIR, "README_K.md"), useBytes = TRUE)
say("wrote README_K.md")
