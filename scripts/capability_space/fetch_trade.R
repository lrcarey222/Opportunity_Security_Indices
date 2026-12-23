#!/usr/bin/env Rscript
# Industrial Capability Space, trade workstream: US trade for each technology basket (auto, grid) from the
# Census international trade API (HS6 and NAICS, by partner, 2013-latest) and international export
# competitiveness (Growth Lab Atlas HS92, all countries, 1995-2024). Sources: census_trade_hs,
# census_trade_naics, atlas_hs92.
#
# Usage (from the repo root):
#   Rscript scripts/capability_space/fetch_trade.R [--only=basket,hs,naics,atlas] [--rebuild-basket[=auto,grid]]
# Environment: CENSUS_API_KEY (see config/capability_space/module.yml); OPSI_ATLAS_HS92_DIR = folder holding
#   hs92_country_product_year_6.csv and hs92_product_year_6.csv (default: <root>/data/raw, then the sibling
#   'stages' worktree's data/raw). The Atlas file is read in place (never copied).
#   OPSI_CS_TRADE_CACHE_FROM = comma-separated earlier vintages whose cached Census responses are read in
#   place when the current vintage folder lacks the file (only missing files are downloaded, into the current
#   vintage; raw observations keep the vintage of the file they came from).
# Outputs: data/capability_space/concordances/<technology>_trade_hs6.csv (one basket per technology in
#   cs_trade_basket_technologies(), each built once from cs_trade_basket_rules(<technology>)), raw JSON under
#   data/raw/capability_space/<source_id>/<vintage>/, normalized tables and observations/<source_id>.csv.gz.
#   Basket group codes: 'basket:<group>' (auto) and 'basket:<technology>:<group>' (others).

local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]), winslash = "/")) else getwd()
  f <- file.path(here, "..", "utils", "capability_space_io.R")
  if (!file.exists(f)) f <- file.path(getwd(), "scripts", "utils", "capability_space_io.R")
  source(f)
})
root <- cs_find_root()
cs_source_engine(root)
cfg <- cs_config(root)
suppressPackageStartupMessages({ library(data.table) })

args <- commandArgs(TRUE)
only <- sub("^--only=", "", grep("^--only=", args, value = TRUE))
steps <- if (length(only)) strsplit(only, ",")[[1]] else c("basket", "hs", "naics", "atlas")
basket_techs <- intersect(names(cfg$technologies), cs_trade_basket_technologies())
if (!length(basket_techs)) basket_techs <- cs_trade_basket_technologies()
rb <- grep("^--rebuild-basket", args, value = TRUE)
rebuild_basket <- if (!length(rb)) character() else if (any(rb == "--rebuild-basket")) basket_techs else
  intersect(basket_techs, unlist(strsplit(sub("^--rebuild-basket=", "", rb), ",")))
vintage <- cs_vintage()
cache_from <- trimws(strsplit(Sys.getenv("OPSI_CS_TRADE_CACHE_FROM", ""), ",")[[1]])
cache_from <- setdiff(cache_from[nzchar(cache_from)], vintage)
today <- format(Sys.Date(), "%Y-%m-%d")
years <- 2013:as.integer(Sys.getenv("OPSI_CS_TRADE_LAST_YEAR", "2025"))
api <- "https://api.census.gov/data/timeseries/intltrade"

conc_dir <- cs_path(cfg, "concordances")
basket_file_for <- function(tech) file.path(conc_dir, paste0(tech, "_trade_hs6.csv"))
basket_ver_for <- function(tech) paste0(tech, "_trade_hs6 basket v1")
cty_map <- read.csv(file.path(conc_dir, "trade_census_cty_iso3.csv"), colClasses = "character", na.strings = "")

atlas_dir <- local({
  c1 <- Sys.getenv("OPSI_ATLAS_HS92_DIR", "")
  cands <- c(c1, file.path(root, "data", "raw"), file.path(dirname(root), "stages", "data", "raw"))
  hit <- cands[nzchar(cands) & file.exists(file.path(cands, "hs92_country_product_year_6.csv"))]
  if (length(hit)) hit[1] else NA_character_
})

needs_census <- any(c("basket", "hs", "naics") %in% steps)
key <- if (needs_census) cs_key(cfg, "census") else ""

# Local variant of cs_download (same cache, manifest and redaction) with a longer connect timeout:
# from this machine the TLS handshake with api.census.gov often exceeds curl's 10 s connect default.
cache_used <- new.env()
trade_download <- function(source_id, url, file, attempts = 4) {
  for (v in cache_from) {
    old <- cs_path(cfg, "raw", source_id, v, file)
    if (!file.exists(cs_path(cfg, "raw", source_id, vintage, file)) && file.exists(old) && file.size(old) > 0) {
      cache_used[[old]] <- v; attr(old, "vintage") <- v; return(old)
    }
  }
  dir <- cs_raw_dir(cfg, source_id, vintage)
  dest <- file.path(dir, file)
  if (file.exists(dest) && file.size(dest) > 0) return(dest)
  msg <- ""
  for (i in seq_len(attempts)) {
    Sys.sleep(cfg$http$pause_seconds)
    h <- curl::new_handle(useragent = cfg$http$user_agent, timeout = 300, connecttimeout = 90, followlocation = TRUE)
    tmp <- paste0(dest, ".part")
    res <- tryCatch(curl::curl_fetch_disk(url, tmp, handle = h), error = function(e) e)
    if (!inherits(res, "error") && res$status_code < 400) {
      file.rename(tmp, dest); cs_manifest_append(dir, dest, url, res$status_code); return(dest)
    }
    if (file.exists(tmp)) unlink(tmp)
    msg <- if (inherits(res, "error")) conditionMessage(res) else paste("HTTP", res$status_code)
    if (!inherits(res, "error") && res$status_code %in% c(400, 401, 403, 404)) break
    Sys.sleep(5 * 2^i)
  }
  cs_manifest_append(dir, dest, url, paste("failed:", cs_redact(msg)))
  cs_log(cfg, source_id, paste("download failed:", file, "-", msg))
  NA_character_
}
get_json <- function(source_id, url, file) {
  p <- trade_download(source_id, url, file)
  if (is.na(p) || file.size(p) == 0) return(data.frame())
  txt <- readLines(p, warn = FALSE)
  m <- tryCatch(jsonlite::fromJSON(paste(txt, collapse = "\n")), error = function(e) NULL)
  if (is.null(m)) { cs_log(cfg, source_id, paste("unparseable response:", file)); return(data.frame()) }
  d <- cs_trade_parse_census(m)
  attr(d, "vintage") <- if (is.null(attr(p, "vintage"))) vintage else attr(p, "vintage")
  d
}
census_url <- function(endpoint, get, preds) {
  q <- paste(c(paste0("get=", paste(get, collapse = ",")), preds, paste0("key=", key)), collapse = "&")
  paste0(api, "/", endpoint, "?", q)
}
defaults <- function(source_id) list(vintage = vintage, extraction_date = today, source_id = source_id)
mk <- function(d, source_id) cs_make_observations(d, defaults(source_id))
validate <- function(obs, source_id) {
  frag <- yaml::read_yaml(file.path(cs_path(cfg, "sources"), paste0(source_id, ".yml")))
  ind <- do.call(rbind, lapply(frag$indicators, function(i) data.frame(indicator_id = i$indicator_id)))
  v <- rbind(cs_validate_table(obs, "observations", cfg$schema, cfg$vocab), cs_check_observations(obs, ind))
  if (nrow(v)) { print(v)
    dd <- obs[obs$observation_id %in% obs$observation_id[duplicated(obs$observation_id)], ]
    if (nrow(dd)) { print(table(dd$indicator_id)); print(utils::head(dd[order(dd$observation_id), c("indicator_id", "classification_code", "counterpart_geo_id", "period", "value", "source_series_id")], 6)) }
    if (any(v$severity == "error")) stop("validation errors in ", source_id) }
  cs_log(cfg, source_id, sprintf("validated %d observations, %d issues", nrow(obs), nrow(v)))
}

# --- 1+2. Census HS6 x partner (and the basket, enumerated from the same responses) ---------------------
# One call per HS heading and flow returns every HS6 code under the heading x every partner x every year
# (time=from 2013-12 to <last>-12, MONTH=12 = December year-to-date = calendar-year total).
time_pred <- c(paste0("time=from+", min(years), "-12+to+", max(years), "-12"), "MONTH=12")
read_basket <- function(tech) { f <- basket_file_for(tech); if (file.exists(f)) read.csv(f, colClasses = "character", na.strings = "") else NULL }
baskets <- setNames(lapply(basket_techs, read_basket), basket_techs)
# Activity x HS6 pairs per technology from the mapping files (top-level `technology:`; none = auto).
map_files <- list.files(file.path(root, cfg$paths$mappings), pattern = "\\.ya?ml$", full.names = TRUE)
map_yaml <- lapply(map_files, yaml::read_yaml)
map_tech <- vapply(map_yaml, function(y) if (is.null(y$technology)) "auto" else as.character(y$technology), "")
map_acts <- function(tech) { y <- map_yaml[map_tech == tech]
  do.call(rbind, c(list(cs_trade_mapping_hs6(list())), lapply(y, function(z) cs_trade_mapping_hs6(z$activities)))) }
if (any(c("basket", "hs") %in% steps)) {
  sid <- "census_trade_hs"
  rules_by_tech <- setNames(lapply(basket_techs, cs_trade_basket_rules), basket_techs)
  heads <- sort(unique(unlist(lapply(rules_by_tech, cs_trade_basket_headings))))
  raw_i <- list(); raw_e <- list()
  for (hd in heads) {
    raw_i[[hd]] <- get_json(sid, census_url("imports/hs", c("I_COMMODITY", "I_COMMODITY_SDESC", "GEN_VAL_YR", "CON_VAL_YR", "CTY_CODE", "CTY_NAME"),
                            c("COMM_LVL=HS6", paste0("I_COMMODITY=", hd, "*"), time_pred)), sprintf("hs6_imports_%s_%d_%d.json", hd, min(years), max(years)))
    raw_e[[hd]] <- get_json(sid, census_url("exports/hs", c("E_COMMODITY", "E_COMMODITY_SDESC", "ALL_VAL_YR", "CTY_CODE", "CTY_NAME"),
                            c("COMM_LVL=HS6", paste0("E_COMMODITY=", hd, "*"), time_pred)), sprintf("hs6_exports_%s_%d_%d.json", hd, min(years), max(years)))
    message("hs heading ", hd, ": ", nrow(raw_i[[hd]]), " import rows, ", nrow(raw_e[[hd]]), " export rows")
  }
  raw_i <- raw_i[vapply(raw_i, nrow, 1L) > 0]; raw_e <- raw_e[vapply(raw_e, nrow, 1L) > 0]
  # Raw vintage of each heading response (current vintage, or an OPSI_CS_TRADE_CACHE_FROM vintage read in place).
  vint_i <- vapply(raw_i, function(d) attr(d, "vintage"), ""); vint_e <- vapply(raw_e, function(d) attr(d, "vintage"), "")
  vt <- table(c(vint_i, vint_e))
  cs_log(cfg, sid, paste("heading responses by raw vintage:", paste(names(vt), vt, sep = "=", collapse = ", ")))
  ri <- do.call(rbind, lapply(raw_i, function(d) d[, c("I_COMMODITY", "I_COMMODITY_SDESC", "GEN_VAL_YR", "CON_VAL_YR", "CTY_CODE", "CTY_NAME", "time")]))
  re <- do.call(rbind, lapply(raw_e, function(d) d[, c("E_COMMODITY", "E_COMMODITY_SDESC", "ALL_VAL_YR", "CTY_CODE", "CTY_NAME", "time")]))
  missing_heads <- setdiff(heads, union(names(raw_i), names(raw_e)))
  if (length(missing_heads)) cs_log(cfg, sid, paste("headings with no data / failed:", paste(missing_heads, collapse = ",")))

  to_build <- basket_techs[vapply(baskets, is.null, TRUE) | basket_techs %in% rebuild_basket]
  if (length(to_build)) {
    if (is.na(atlas_dir)) stop("Atlas HS92 folder not found (set OPSI_ATLAS_HS92_DIR).")
    ce <- cs_trade_codes_from_census(re, "E_COMMODITY", "E_COMMODITY_SDESC")
    codes <- cs_trade_codes_from_census(ri, "I_COMMODITY", "I_COMMODITY_SDESC")
    ce <- ce[!ce$hs6 %in% codes$hs6, ]
    codes <- rbind(codes, ce)
    osi <- read.csv(file.path(root, "data", "reference", "energy_hs6_master.csv"), colClasses = "character")
    eid <- read.csv(file.path(root, "data", "reference", "electro_industrial_hs6_dictionary.csv"), colClasses = "character")
    hs92 <- unique(fread(file.path(atlas_dir, "hs92_product_year_6.csv"), select = "product_hs92_code", colClasses = list(character = "product_hs92_code"))$product_hs92_code)
    dir.create(conc_dir, recursive = TRUE, showWarnings = FALSE)
    for (tech in to_build) {
      # The auto basket keeps its v1 columns (no activity_ids); other technologies list their mapping activities.
      b <- cs_trade_build_basket(codes, rules_by_tech[[tech]], osi, eid, hs92, activities = if (tech == "auto") NULL else map_acts(tech))
      write.csv(b, basket_file_for(tech), row.names = FALSE, na = "")
      baskets[[tech]] <- read_basket(tech)
      cs_log(cfg, sid, sprintf("basket %s: %d HS6 codes in %d groups", tech, nrow(b), length(unique(b$product_group))))
      nohs92 <- b$hs6[is.na(b$hs92_code)]
      if (length(nohs92)) cs_log(cfg, sid, sprintf("basket %s: no HS92 equivalent for %s", tech, paste(nohs92, collapse = ", ")))
    }
  }
}
# HS6 codes named in any mapping file (`hs6:` of pilot and extension activities, e.g. grid power electronics).
# The HS step keeps their product-level rows as well as the baskets', and the Atlas step does the same, so a new
# technology needs no fetcher change. They are not added to the basket groups.
map_codes <- unique(unlist(lapply(map_yaml, function(y) unlist(lapply(y$activities, function(a) a$hs6)))))
map_codes <- map_codes[!is.na(map_codes)]
# OSI technology of each basket code (identical across baskets: both come from energy_hs6_master).
basket_osi <- do.call(rbind, lapply(Filter(Negate(is.null), baskets), function(b) b[, c("hs6", "osi_tech")]))
basket_osi <- basket_osi[!duplicated(basket_osi$hs6), ]
all_basket_hs6 <- basket_osi$hs6
single_tech <- function(code) { t <- basket_osi$osi_tech[match(code, basket_osi$hs6)]; ifelse(!is.na(t) & !grepl(";", t), t, NA_character_) }

if ("hs" %in% steps) {
  sid <- "census_trade_hs"
  imp <- cs_trade_census_long(ri, "I_COMMODITY", c("GEN_VAL_YR", "CON_VAL_YR"), "imports", cty_map)
  exp <- cs_trade_census_long(re, "E_COMMODITY", "ALL_VAL_YR", "exports", cty_map)
  rm(ri, re, raw_i, raw_e); invisible(gc())
  uv <- list()
  # Passenger-vehicle unit values: HS10 lines of 8703 carry quantities in number of vehicles (NO).
  hi <- get_json(sid, census_url("imports/hs", c("GEN_VAL_YR", "GEN_QY1_YR", "UNIT_QY1", "CTY_CODE", "I_COMMODITY"),
                 c("COMM_LVL=HS10", "I_COMMODITY=8703*", time_pred)), sprintf("hs10_8703_imports_%d_%d.json", min(years), max(years)))
  if (nrow(hi)) { u <- cs_trade_unit_values(hi, "I_COMMODITY", "GEN_VAL_YR", "GEN_QY1_YR"); if (nrow(u)) uv[[length(uv) + 1]] <- cbind(flow = "imports", u) }
  he <- get_json(sid, census_url("exports/hs", c("ALL_VAL_YR", "QTY_1_YR", "UNIT_QY1", "CTY_CODE", "E_COMMODITY"),
                 c("COMM_LVL=HS10", "E_COMMODITY=8703*", time_pred)), sprintf("hs10_8703_exports_%d_%d.json", min(years), max(years)))
  if (nrow(he)) { u <- cs_trade_unit_values(he, "E_COMMODITY", "ALL_VAL_YR", "QTY_1_YR"); if (nrow(u)) uv[[length(uv) + 1]] <- cbind(flow = "exports", u) }
  uv <- do.call(rbind, uv)
  keep_hs6 <- union(all_basket_hs6, map_codes)
  extra <- setdiff(map_codes, all_basket_hs6)
  if (length(extra)) cs_log(cfg, sid, paste("HS6 kept from mapping files (outside every basket):", paste(sort(extra), collapse = ", ")))
  miss_heads <- setdiff(unique(substr(extra, 1, 4)), heads)
  if (length(miss_heads)) cs_log(cfg, sid, paste("mapping HS6 under headings not pulled (add to the basket rules to fetch them):", paste(miss_heads, collapse = ", ")))
  imp <- imp[imp$code %in% keep_hs6, ]; exp <- exp[exp$code %in% keep_hs6, ]
  long <- rbind(imp, exp)
  cs_write_normalized(cfg, long, sid, "us_trade_hs6_partner")
  ver <- cs_trade_hs_version(long$year)
  o1 <- cs_trade_census_obs(long, "trade_hs", sid, ver, paste0("intltrade/", long$flow, "/hs COMM_LVL=HS6"), defaults(sid))
  o1$technology_id <- single_tech(o1$classification_code)
  # Product-level rows carry the vintage of the raw heading response they came from.
  hd <- substr(long$code, 1, 4)
  o1$vintage <- ifelse(long$flow == "imports", unname(vint_i[hd]), unname(vint_e[hd]))
  o1$vintage[is.na(o1$vintage)] <- vintage

  # Basket product-group sums (derived), one set per technology basket
  g <- do.call(rbind, lapply(names(baskets), function(tech) if (!is.null(baskets[[tech]])) cs_trade_group_sum(long, baskets[[tech]], tech)))
  g$month <- "12"; g$partner_mapped <- TRUE; g$cty_code <- NA; g$cty_name <- NA
  g_tech <- cs_trade_basket_tech(g$code)
  og <- cs_trade_census_obs(g, "trade_hs", sid, paste0(basket_ver_for(g_tech), " (HS version of each year)"), "sum of HS6 basket codes", defaults(sid))
  og$indicator_id <- sub("^trade_hs\\.", "trade_hs.basket_", og$indicator_id)
  og$evidence_type <- "derived"; og$source_series_id <- paste0("data/capability_space/concordances/", g_tech, "_trade_hs6.csv:", og$classification_code)
  og$observation_id <- cs_observation_id(sid, og$indicator_id, og$geo_id, og$classification_code, og$counterpart_geo_id, og$period)

  # Derived indicators on HS6 and basket groups (general imports / total exports)
  both <- rbind(long[, c("flow", "variable", "code", "counterpart_geo_id", "partner_level", "year", "value")],
                g[, c("flow", "variable", "code", "counterpart_geo_id", "partner_level", "year", "value")])
  gi <- both[both$variable == "GEN_VAL_YR", ]; ge <- both[both$variable == "ALL_VAL_YR", ]
  der <- function(ind, code, partner, year, value, unit, pb, series, note = NA_character_)
    data.frame(indicator_id = ind, geo_id = "USA", geo_level = "country", classification_system = "HS",
               classification_version = ifelse(grepl("^basket:", code), basket_ver_for(cs_trade_basket_tech(code)), cs_trade_hs_version(year)),
               classification_code = code, counterpart_geo_id = partner, period = year, period_type = "annual",
               value = value, unit = unit, price_basis = pb, evidence_type = "derived", quality_flag = "good",
               source_series_id = series, quality_note = note, stringsAsFactors = FALSE)
  sh <- cs_trade_partner_shares(gi)
  hh <- cs_trade_hhi(gi)
  gr <- cs_trade_growth(gi)
  ba <- cs_trade_balance(both[both$flow == "imports", ], both[both$flow == "exports", ])
  od <- rbind(
    der("trade_hs.import_share_partner", sh$code, sh$counterpart_geo_id, sh$year, sh$share, "share (0-1)", "ratio", "GEN_VAL_YR partner / GEN_VAL_YR CTY_CODE=-"),
    der("trade_hs.import_source_hhi", hh$code, "WLD", hh$year, hh$hhi, "index (0-1)", "ratio", "GEN_VAL_YR over country partners", paste0("partners with imports: ", hh$n_partners)),
    der("trade_hs.import_growth_yoy", gr$code, "WLD", gr$year, gr$growth, "fraction", "ratio", "GEN_VAL_YR CTY_CODE=- year / previous year - 1"),
    der("trade_hs.trade_balance", ba$code, ba$counterpart_geo_id, ba$year, ba$balance, "USD", "nominal", "ALL_VAL_YR - GEN_VAL_YR"))
  if (!is.null(uv) && nrow(uv)) {
    p <- cs_trade_map_partner(uv$CTY_CODE, cty_map)
    ua <- cs_trade_unit_values_partner(uv, p$counterpart_geo_id)
    od <- rbind(od, der(ifelse(ua$flow == "imports", "trade_hs.import_unit_value", "trade_hs.export_unit_value"), ua$hs6, ua$counterpart_geo_id,
                        ua$year, ua$unit_value, "USD per vehicle", "nominal",
                        ifelse(ua$flow == "imports", "imports/hs HS10 8703*: sum GEN_VAL_YR / sum GEN_QY1_YR (UNIT_QY1=NO)", "exports/hs HS10 8703*: sum ALL_VAL_YR / sum QTY_1_YR (UNIT_QY1=NO)")))
    cs_write_normalized(cfg, ua, sid, "us_trade_8703_unit_values_hs6")
  }
  od <- mk(od, sid)
  od$technology_id <- single_tech(od$classification_code)
  obs <- rbind(o1, og, od)
  validate(obs, sid)
  cs_write_observations(cfg, obs, sid)
}

# --- 3. Census NAICS x partner -------------------------------------------------------------------------
if ("naics" %in% steps) {
  sid <- "census_trade_naics"
  inds <- vapply(cfg$industries, function(i) i$naics, "")
  imp <- list(); exp <- list()
  for (y in years) {
    di <- get_json(sid, census_url("imports/naics", c("GEN_VAL_YR", "CON_VAL_YR", "CTY_CODE", "CTY_NAME", "NAICS", "COMM_LVL"),
                   paste0("time=", y, "-12")), sprintf("naics_imports_%d.json", y))
    imp[[length(imp) + 1]] <- cs_trade_census_long(di, "NAICS", c("GEN_VAL_YR", "CON_VAL_YR"), "imports", cty_map)
    # All-NAICS x all-partner exports time out (HTTP 524): partner detail is pulled for NAICS 33* (all
    # module industries); the other export codes get the world total only (one call below).
    de <- get_json(sid, census_url("exports/naics", c("ALL_VAL_YR", "CTY_CODE", "CTY_NAME", "NAICS", "COMM_LVL"),
                   c("NAICS=33*", paste0("time=", y, "-12"))), sprintf("naics33_exports_%d.json", y))
    exp[[length(exp) + 1]] <- cs_trade_census_long(de, "NAICS", "ALL_VAL_YR", "exports", cty_map)
    message("naics ", y, " done")
  }
  dw <- get_json(sid, census_url("exports/naics", c("ALL_VAL_YR", "CTY_CODE", "CTY_NAME", "NAICS", "COMM_LVL"),
                 c("CTY_CODE=-", time_pred)), sprintf("naics_exports_world_%d_%d.json", min(years), max(years)))
  if (nrow(dw)) exp[[length(exp) + 1]] <- cs_trade_census_long(dw[!startsWith(dw$NAICS, "33"), ], "NAICS", "ALL_VAL_YR", "exports", cty_map)
  long <- rbind(do.call(rbind, imp), do.call(rbind, exp))
  cs_write_normalized(cfg, long, sid, "us_trade_naics_partner_all")
  miss <- setdiff(inds, unique(long$code))
  if (length(miss)) cs_log(cfg, sid, paste("module industries absent from the Census NAICS trade data:", paste(miss, collapse = ", ")))
  succ <- cs_trade_naics_successors()
  sel <- long[long$code %in% unique(c(inds, succ$successor, succ$continuous_parent)), ]
  o1 <- cs_trade_census_obs(sel, "trade_naics", sid, cs_trade_naics_version(sel$year),
                            paste0("intltrade/", sel$flow, "/naics COMM_LVL=", sel$comm_lvl), defaults(sid))
  der <- function(ind, code, partner, year, value, unit, pb, series, note = NA_character_)
    data.frame(indicator_id = ind, geo_id = "USA", geo_level = "country", classification_system = "NAICS",
               classification_version = cs_trade_naics_version(year), classification_code = code,
               counterpart_geo_id = partner, period = year, period_type = "annual", value = value, unit = unit,
               price_basis = pb, evidence_type = "derived", quality_flag = "good", source_series_id = series,
               quality_note = note, stringsAsFactors = FALSE)
  ci <- sel[sel$variable == "CON_VAL_YR", ]
  sh <- cs_trade_partner_shares(ci); hh <- cs_trade_hhi(ci); gr <- cs_trade_growth(ci)
  ba <- cs_trade_balance(sel[sel$flow == "imports", ], sel[sel$flow == "exports", ])
  od <- mk(rbind(
    der("trade_naics.import_share_partner", sh$code, sh$counterpart_geo_id, sh$year, sh$share, "share (0-1)", "ratio", "CON_VAL_YR partner / CON_VAL_YR CTY_CODE=-"),
    der("trade_naics.import_source_hhi", hh$code, "WLD", hh$year, hh$hhi, "index (0-1)", "ratio", "CON_VAL_YR over country partners", paste0("partners with imports: ", hh$n_partners)),
    der("trade_naics.import_growth_yoy", gr$code, "WLD", gr$year, gr$growth, "fraction", "ratio", "CON_VAL_YR CTY_CODE=- year / previous year - 1"),
    der("trade_naics.trade_balance", ba$code, ba$counterpart_geo_id, ba$year, ba$balance, "USD", "nominal", "ALL_VAL_YR - GEN_VAL_YR")), sid)
  obs <- rbind(o1, od)
  validate(obs, sid)
  cs_write_observations(cfg, obs, sid)
}

# --- 4. Atlas HS92 (all countries, 1995-2024), streamed ------------------------------------------------
if ("atlas" %in% steps) {
  sid <- "atlas_hs92"
  if (is.na(atlas_dir)) stop("Atlas HS92 folder not found (set OPSI_ATLAS_HS92_DIR).")
  f <- file.path(atlas_dir, "hs92_country_product_year_6.csv")
  # One HS92 -> product-group map per technology basket (an HS92 code may sit in several baskets).
  hs92_groups <- lapply(Filter(Negate(is.null), baskets), cs_trade_hs92_groups)
  # Product-level rows are also kept for every HS6 code named in a mapping file (map_codes above).
  atlas_codes <- union(unlist(lapply(hs92_groups, function(h) h$hs92_code)), map_codes)
  acc <- new.env(); acc$tot <- list(); acc$bas <- list()
  cb <- function(x, pos) {
    r <- cs_trade_atlas_chunk(x, atlas_codes)
    acc$tot[[length(acc$tot) + 1]] <- r$totals; acc$bas[[length(acc$bas) + 1]] <- r$basket
    if (length(acc$tot) %% 5 == 0) message("atlas rows read: ", pos)
  }
  ct <- readr::cols_only(country_iso3_code = "c", product_hs92_code = "c", year = "i", export_value = "d", import_value = "d", global_market_share = "d")
  readr::read_csv_chunked(f, readr::SideEffectChunkCallback$new(cb), chunk_size = 2e6, col_types = ct, progress = FALSE)
  tot <- rbindlist(acc$tot)[, .(export_value = sum(export_value, na.rm = TRUE), import_value = sum(import_value, na.rm = TRUE)), by = .(country_iso3_code, year)]
  bas <- as.data.frame(rbindlist(acc$bas))
  rm(acc); invisible(gc())
  tot <- as.data.frame(tot)
  cs_log(cfg, sid, sprintf("atlas: %d basket rows, %d country-years; file read in place: %s", nrow(bas), nrow(tot), basename(f)))
  prod <- cs_trade_atlas_rca(bas, tot)
  grp <- do.call(rbind, lapply(names(hs92_groups), function(tech) {
    h <- hs92_groups[[tech]]
    x <- cs_trade_atlas_groups(bas[bas$product_hs92_code %in% h$hs92_code, ], h)
    cs_trade_atlas_rca(transform(x, product_hs92_code = cs_trade_basket_code(product_group, tech)), tot)
  }))
  grp_ver <- paste0("HS1992 (", cs_trade_basket_tech(grp$product_hs92_code), "_trade_hs6 basket groups)")
  cs_write_normalized(cfg, prod, sid, "atlas_hs92_basket_country_product_year")
  cs_write_normalized(cfg, grp, sid, "atlas_hs92_basket_country_group_year")
  cs_write_normalized(cfg, tot, sid, "atlas_hs92_country_total_year")
  core <- unique(c(cfg$countries_core, "USA"))
  st <- function(v) ifelse(is.na(v), "missing", ifelse(v == 0, "zero", "reported"))
  base <- function(ind, d, code, value, unit, pb, ev, series, cls = "HS", ver = "HS1992")
    data.frame(indicator_id = ind, geo_id = d$country_iso3_code, geo_level = "country", classification_system = cls,
               classification_version = ver, classification_code = code, period = as.character(d$year), period_type = "annual",
               value = value, unit = unit, price_basis = pb, evidence_type = ev,
               quality_flag = ifelse(d$country_iso3_code %in% c("ANS", "UNK", "XXX"), "caution", "good"),
               quality_note = ifelse(d$country_iso3_code == "ANS", "Growth Lab 'areas not specified'", NA_character_),
               source_series_id = series, stringsAsFactors = FALSE)
  pc <- prod[prod$country_iso3_code %in% core, ]
  # Only report shares/RCA where the product has world trade (else not_applicable).
  o <- rbind(
    base("atlas_hs92.exports", pc, pc$product_hs92_code, pc$export_value, "USD", "nominal", "observed", "hs92_country_product_year_6.csv:export_value"),
    base("atlas_hs92.imports", pc, pc$product_hs92_code, pc$import_value, "USD", "nominal", "observed", "hs92_country_product_year_6.csv:import_value"),
    base("atlas_hs92.world_export_share", pc, pc$product_hs92_code, pc$world_share, "share (0-1)", "ratio", "derived", "export_value / sum over countries"),
    base("atlas_hs92.rca", pc, pc$product_hs92_code, pc$rca, "index (Balassa)", "ratio", "derived", "(x_cpy/X_cy)/(W_py/W_y)"),
    base("atlas_hs92.basket_exports", grp, grp$product_hs92_code, grp$export_value, "USD", "nominal", "derived", "sum of basket HS92 codes (each HS92 code once)", ver = grp_ver),
    base("atlas_hs92.basket_imports", grp, grp$product_hs92_code, grp$import_value, "USD", "nominal", "derived", "sum of basket HS92 codes (each HS92 code once)", ver = grp_ver),
    base("atlas_hs92.basket_world_export_share", grp, grp$product_hs92_code, grp$world_share, "share (0-1)", "ratio", "derived", "group exports / world group exports", ver = grp_ver),
    base("atlas_hs92.basket_rca", grp, grp$product_hs92_code, grp$rca, "index (Balassa)", "ratio", "derived", "(x_cgy/X_cy)/(W_gy/W_y)", ver = grp_ver),
    base("atlas_hs92.total_exports", tot, "TOTAL", tot$export_value, "USD", "nominal", "derived", "sum of export_value over all HS92 products", cls = "NONE", ver = "all products"))
  o$status <- st(o$value)
  o$status[is.na(o$value) & grepl("share|rca", o$indicator_id)] <- "not_applicable"
  obs <- mk(o, sid)
  validate(obs, sid)
  cs_write_observations(cfg, obs, sid)
}
cs_log(cfg, "census_trade_hs", paste("fetch_trade.R finished steps:", paste(steps, collapse = ",")))
