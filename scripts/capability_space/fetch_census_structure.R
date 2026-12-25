# Industrial Capability Space: Census industry-structure acquisition (census_cbp, census_bds, census_asm,
# census_ecn) from the Census Data API (https://api.census.gov/data.html).
#
#   census_cbp  County Business Patterns 1998-latest (NAICS years): national + state for every industry
#               (observations keep total, 31-33, all 3-6 digit manufacturing and the other codes listed under
#               industries: in module.yml), county for the pilot codes
#   census_bds  Business Dynamics Statistics 1978-latest: national by NAICS 2-4 digit (all industries), firm
#               age 0 (startups), state by sector
#   census_asm  Annual Survey of Manufactures: as published (2002-2016 timeseries/asm/industry + state,
#               2018-2021 timeseries/asm/area2017), benchmark revisions (benchmark2017, benchmark2022) and
#               product-class shipments (timeseries/asm/product)
#   census_ecn  Economic Census manufacturing basic statistics 2012, 2017, 2022 (ecnbasic), national + state;
#               also the module.yml-listed codes outside manufacturing, with the variables their sector publishes
#
# Raw JSON: data/raw/capability_space/<source_id>/<vintage>/ (via cs_download; key redacted in manifests).
# Usage (from the repo root): Rscript scripts/capability_space/fetch_census_structure.R [--only=cbp,bds,asm,ecn]
#   [--cache-only]   (or OPSI_CS_CACHE_ONLY=1) read only responses already in the vintage folder: a query that is
#                    not cached is logged and skipped, never requested. Use with OPSI_CS_VINTAGE=<cached date> to
#                    rebuild observations after a filter or module.yml change without calling the API.
# OPSI_CS_BASE_VINTAGE: read cached responses from this raw vintage first; anything not cached there is
# requested and written to the run vintage (OPSI_CS_VINTAGE).

local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]), winslash = "/")) else "scripts/capability_space"
  source(file.path(here, "..", "utils", "capability_space_io.R"), local = FALSE)
})
root <- cs_find_root()
source(file.path(root, "R", "capability_space", "cs_schema.R"))
source(file.path(root, "R", "capability_space", "cs_census_structure.R"))
cfg <- cs_config(root)
vintage <- cs_vintage()
base_vintage <- Sys.getenv("OPSI_CS_BASE_VINTAGE", vintage)
# Raw vintage holding a cached file: the base vintage if the file is there, else the run vintage.
cached_vintage <- function(source_id, file) {
  if (file.exists(file.path(cs_path(cfg, "raw", source_id, base_vintage), file))) base_vintage else vintage
}
today <- format(Sys.Date(), "%Y-%m-%d")
args <- commandArgs(trailingOnly = TRUE)
only <- sub("^--only=", "", grep("^--only=", args, value = TRUE))
only <- if (length(only)) strsplit(only, ",")[[1]] else c("cbp", "cbp_county_totals", "bds", "asm", "ecn")
cache_only <- "--cache-only" %in% args || identical(Sys.getenv("OPSI_CS_CACHE_ONLY"), "1")
key <- cs_key(cfg, "census", required = !cache_only)
# Industries outside manufacturing that module.yml lists (battery-chain mining, recycling, scrap wholesale) are kept
# as observations alongside 31-33; see cs_census_structure_keep().
listed <- cs_census_structure_listed_codes(cfg$industries)
API <- "https://api.census.gov/data/"
rbind_all <- function(x) as.data.frame(data.table::rbindlist(Filter(function(d) NROW(d) > 0, x), fill = TRUE))

# Cached file (base vintage first, then the run vintage), or a download into the run vintage (cache-only runs never
# download). Never prints the URL.
census_file <- function(source_id, url, file) {
  v <- cached_vintage(source_id, file)
  if (!cache_only) return(cs_download(cfg, source_id, url, file, vintage = v))
  f <- file.path(cs_path(cfg, "raw", source_id, v), file)
  if (file.exists(f) && file.size(f) > 0) return(f)
  cs_log(cfg, source_id, paste("cache-only run: not cached in", paste(unique(c(base_vintage, vintage)), collapse = " or "), "and not requested:", file))
  NA_character_
}
# Fetch one API query (cached in the vintage folder) and parse it. Never prints the URL.
census_get <- function(source_id, path, query, file, keyed = TRUE) {
  url <- paste0(API, path, if (nzchar(query)) paste0("?", query) else "",
                if (keyed) paste0(if (nzchar(query)) "&" else "?", "key=", key) else "")
  f <- census_file(source_id, url, file)
  if (is.na(f)) { cs_log(cfg, source_id, paste("no data:", file)); return(data.frame()) }
  if (file.size(f) == 0) return(data.frame())
  txt <- readLines(f, warn = FALSE, encoding = "UTF-8")
  if (!grepl("^\\s*\\[", txt[1])) { cs_log(cfg, source_id, paste("non-JSON response:", file)); return(data.frame()) }
  cs_census_structure_parse_json(txt)
}
census_vars <- function(source_id, path, file) {
  f <- census_file(source_id, paste0(API, path, "/variables.json"), file)
  if (is.na(f)) return(character())
  names(jsonlite::fromJSON(f)$variables)
}
# value + flag (_F) + RSE (_S) columns present in a dataset, in chunks the API accepts (<= 50 variables)
var_chunks <- function(vars, avail, ids, size = 44) {
  v <- unlist(lapply(vars, function(x) intersect(c(x, paste0(x, "_F"), paste0(x, "_S")), avail)))
  split(v, ceiling(seq_along(v) / (size - length(ids))))
}
get_chunked <- function(source_id, path, avail, vars, ids, geo, extra, stem) {
  ch <- var_chunks(vars, avail, ids)
  parts <- lapply(seq_along(ch), function(i) census_get(source_id, path,
    paste0("get=", paste(c(ids, ch[[i]]), collapse = ","), "&for=", geo, extra), sprintf("%s_part%d.json", stem, i)))
  parts <- Filter(nrow, parts)
  if (!length(parts)) return(data.frame())
  keycols <- intersect(c(ids, "us", "state", "county", "time"), names(parts[[1]]))
  out <- parts[[1]]
  for (p in parts[-1]) out <- merge(out, p[, c(keycols, setdiff(names(p), names(out)))], by = keycols, all = TRUE)
  out
}
finish <- function(long, source_id) {
  if ("evidence_type" %in% names(long)) long$evidence_type[is.na(long$evidence_type)] <- "observed"
  obs <- cs_make_observations(long, defaults = list(source_id = source_id, vintage = vintage,
    extraction_date = today, period_type = "annual", evidence_type = "observed"))
  issues <- rbind(cs_validate_table(obs, "observations", cfg$schema, cfg$vocab), cs_check_observations(obs))
  if (nrow(issues)) print(issues)
  cs_write_observations(cfg, obs, source_id)
  invisible(obs)
}

# ======================================================================================================
# 1. County Business Patterns
# ======================================================================================================
if ("cbp" %in% only) {
  sid <- "census_cbp"
  county_codes <- c("3361", "336111", "336112", "336120", "3362", "3363", "33631", "33632", "33633", "33634",
                    "33635", "33636", "33637", "33639", "335911", "335312", "334413", "3364", "3353",
                    "333514", "333511")
  years <- 1998:2023
  wide <- list(); wide_co <- list(); wide_grid <- list(); long <- list()
  for (y in years) {
    av <- census_vars(sid, sprintf("%d/cbp", y), sprintf("cbp_%d_variables.json", y))
    if (!length(av)) next
    nv <- cs_census_structure_cbp_naics_var(y)
    # Noise-range flags EMP_N / PAYANN_N are not requested: the API returns 0 for every cell, and asking
    # for them makes the 2006 queries fail with HTTP 500.
    getv <- c(nv, "ESTAB", "EMP", "PAYANN", intersect(c("ESTAB_F", "EMP_F", "PAYANN_F"), av))
    pred <- paste0("&EMPSZES=001", if ("LFO" %in% av) "&LFO=001" else "")
    q <- function(geo, extra = "") paste0("get=", paste(getv, collapse = ","), "&for=", geo, pred, extra)
    d_us <- census_get(sid, sprintf("%d/cbp", y), q("us:*"), sprintf("cbp_%d_us.json", y))
    d_st <- census_get(sid, sprintf("%d/cbp", y), q("state:*"), sprintf("cbp_%d_state.json", y))
    d_co <- census_get(sid, sprintf("%d/cbp", y),
                       q("county:*", paste0("&", nv, "=", county_codes, collapse = "")), sprintf("cbp_%d_county_pilot.json", y))
    if (!nrow(d_co)) {
      # Pre-2017 years carry flag columns and more cells: one query for all pilot codes exceeds the API
      # cell limit (HTTP 400). Fall back to groups of three codes.
      grp <- split(county_codes, ceiling(seq_along(county_codes) / 3))
      d_co <- rbind_all(lapply(seq_along(grp), function(i) census_get(sid, sprintf("%d/cbp", y),
        q("county:*", paste0("&", nv, "=", grp[[i]], collapse = "")), sprintf("cbp_%d_county_pilot_g%d.json", y, i))))
    }
    # Grid-pilot county cells: separate cache files so the auto pilot query above keeps its composition.
    gg <- cs_census_structure_cbp_county_groups(cs_census_structure_cbp_grid_codes(y), y)
    d_gr <- rbind_all(lapply(seq_along(gg), function(i) census_get(sid, sprintf("%d/cbp", y),
      q("county:*", paste0("&", nv, "=", gg[[i]], collapse = "")),
      if (length(gg) == 1) sprintf("cbp_%d_county_grid.json", y) else sprintf("cbp_%d_county_grid_g%d.json", y, i))))
    if (nrow(d_gr)) d_co <- rbind_all(list(d_co, d_gr))
    if (nrow(d_us)) d_us$state <- "00"
    d <- rbind_all(list(d_us, d_st))
    for (dd in c("d", "d_co")) {
      x <- get(dd)
      if (!nrow(x)) next
      x$naics <- cs_census_structure_clean_naics(x[[nv]])
      x$year <- y; x$naics_var <- nv
      assign(dd, x)
    }
    keepc <- intersect(c("year", "naics_var", "naics", "state", "county", "ESTAB", "EMP", "PAYANN", "ESTAB_F",
                         "EMP_F", "PAYANN_F", "EMP_N", "PAYANN_N"), names(d))
    wide[[as.character(y)]] <- d[, keepc]
    # county ids are kept for the county file (keepc comes from the national/state table, which has none)
    keepco <- intersect(c("year", "naics_var", "naics", "state", "county", "ESTAB", "EMP", "PAYANN", "ESTAB_F",
                          "EMP_F", "PAYANN_F"), names(d_co))
    if (nrow(d_co)) wide_co[[as.character(y)]] <- d_co[, keepco]
    if (nrow(d_gr)) wide_grid[[as.character(y)]] <- d_co[d_co$naics %in% cs_census_structure_cbp_grid_codes(y), keepco]
    dm <- d[cs_census_structure_keep(d$naics, listed), ]
    for (x in list(dm, d_co)) {
      if (!nrow(x)) next
      long[[length(long) + 1]] <- cs_census_structure_long(x, CS_CENSUS_CBP_VARS, "census_cbp", "naics", y, nv,
        sprintf("cbp/%d", y), zero_rule = "zero", withheld_fun = cs_census_structure_cbp_withheld)
    }
    cs_log(cfg, sid, sprintf("%d: %d national+state rows (%d kept: %d manufacturing, %d module-listed outside 31-33), %d county rows (%d grid)",
                             y, nrow(d), nrow(dm), sum(cs_census_structure_is_mfg(dm$naics)),
                             sum(!cs_census_structure_is_mfg(dm$naics)), nrow(d_co), nrow(d_gr)))
  }
  cs_write_normalized(cfg, rbind_all(wide), sid, "cbp_us_state_all_industries")
  cs_write_normalized(cfg, rbind_all(wide_co), sid, "cbp_county_pilot_industries")
  cs_write_normalized(cfg, rbind_all(wide_grid), sid, "cbp_county_grid_industries")
  long <- rbind_all(long)
  der <- cs_census_structure_ratio(long, "census_cbp.annual_payroll", "census_cbp.employment",
                                   "census_cbp.annual_payroll_per_employee", "USD per employee", scale = 1000)
  obs_cbp <- finish(rbind_all(list(long, der)), sid)
  rm(wide, wide_co, wide_grid, long, der); invisible(gc())
}

# ======================================================================================================
# 1b. County Business Patterns, county totals (all industries "00" and manufacturing "31-33")
# ======================================================================================================
# Denominators for the anchor-role diagnostics (auto share of a county's manufacturing; county outcomes around
# assembly-plant openings and closures). A separate source so the census_cbp store is not rewritten. Run with
# --only=cbp_county_totals; part of the default run.
if ("cbp_county_totals" %in% only) {
  sid <- "census_cbp_county_totals"
  long <- list()
  for (y in 1998:2023) {
    av <- census_vars("census_cbp", sprintf("%d/cbp", y), sprintf("cbp_%d_variables.json", y))
    if (!length(av)) next
    nv <- cs_census_structure_cbp_naics_var(y)
    getv <- c(nv, "ESTAB", "EMP", "PAYANN", intersect(c("ESTAB_F", "EMP_F", "PAYANN_F"), av))
    pred <- paste0("&EMPSZES=001", if ("LFO" %in% av) "&LFO=001" else "")
    d <- rbind_all(lapply(c("00", "31-33"), function(code) census_get(sid, sprintf("%d/cbp", y),
      paste0("get=", paste(getv, collapse = ","), "&for=county:*", pred, "&", nv, "=", code),
      sprintf("cbp_%d_county_%s.json", y, sub("-", "_", code)))))
    if (!nrow(d)) { cs_log(cfg, sid, sprintf("%d: no county totals returned", y)); next }
    nd <- sum(duplicated(d))   # the API repeats some rows (Puerto Rico 31-33 in 2004): drop exact copies only
    if (nd) { d <- d[!duplicated(d), ]; cs_log(cfg, sid, sprintf("%d: dropped %d exact duplicate API rows", y, nd)) }
    d$naics <- cs_census_structure_clean_naics(d[[nv]])
    long[[length(long) + 1]] <- cs_census_structure_long(d, CS_CENSUS_CBP_VARS, "cbp_cty", "naics", y, nv,
      sprintf("cbp/%d", y), zero_rule = "zero", withheld_fun = cs_census_structure_cbp_withheld)
    cs_log(cfg, sid, sprintf("%d: %d county total rows", y, nrow(d)))
  }
  finish(rbind_all(long), sid)
}

# ======================================================================================================
# 1c. County Business Patterns, establishments by employment-size class for the auto codes
# ======================================================================================================
# County auto employment is withheld for most counties with an assembly plant (one employer dominates), so the
# anchor-role diagnostics bound it from establishment counts by size class instead (diag_anchor_regions.R).
# Writes normalized/census_cbp_county_totals/cbp_county_sizeclass.csv.gz (year, naics, state, county, empszes,
# size_label, estab); the observation store is unchanged. Run with --only=cbp_county_sizeclass.
if ("cbp_county_sizeclass" %in% only) {
  sid <- "census_cbp_county_totals"
  out <- list()
  # Nationwide county queries with a label column exceed the API cell limit (HTTP 400), so labels come from
  # CS_CBP_EMPSZES. Before 2017 even the slim query exceeds it; those years are pulled one size class at a time.
  for (y in 1998:2023) {
    av <- census_vars("census_cbp", sprintf("%d/cbp", y), sprintf("cbp_%d_variables.json", y))
    if (!length(av)) next
    nv <- cs_census_structure_cbp_naics_var(y)
    lfo <- if ("LFO" %in% av) "&LFO=001" else ""
    for (code in c("3361", "3362", "3363")) {
      q <- function(cls) paste0("get=EMPSZES,ESTAB&for=county:*&", nv, "=", code, "&EMPSZES=", cls, lfo)
      d <- census_get(sid, sprintf("%d/cbp", y), q("*"), sprintf("cbp_%d_county_sz_%s.json", y, code))
      if (!nrow(d)) {
        cls <- setdiff(CS_CBP_EMPSZES$empszes, c("001", if (y >= 2017) "212" else "210"))
        d <- rbind_all(lapply(cls, function(cl) census_get(sid, sprintf("%d/cbp", y), q(cl),
                                                           sprintf("cbp_%d_county_sz_%s_%s.json", y, code, cl))))
      }
      if (!nrow(d)) { cs_log(cfg, sid, sprintf("%d %s: no size-class rows", y, code)); next }
      d <- d[!duplicated(d[, c("EMPSZES", "state", "county")]), ]
      out[[length(out) + 1]] <- data.frame(year = y, naics = code, state = d$state, county = d$county,
        empszes = d$EMPSZES, estab = suppressWarnings(as.numeric(d$ESTAB)), stringsAsFactors = FALSE)
    }
    cs_log(cfg, sid, sprintf("%d: size classes fetched", y))
  }
  sz <- rbind_all(out)
  sz$size_label <- CS_CBP_EMPSZES$size_label[match(sz$empszes, CS_CBP_EMPSZES$empszes)]
  unk <- unique(sz$empszes[is.na(sz$size_label)])
  if (length(unk)) cs_log(cfg, sid, paste("size-class codes not in CS_CBP_EMPSZES (dropped):", paste(unk, collapse = ", ")))
  sz <- sz[!is.na(sz$size_label), ]
  n_cls <- tapply(sz$empszes, sz$year, function(z) length(unique(z)))
  cs_log(cfg, sid, paste("size classes per year:", paste(names(n_cls), n_cls, sep = "=", collapse = " ")))
  cs_write_normalized(cfg, sz, sid, "cbp_county_sizeclass")
}

# ======================================================================================================
# 2. Business Dynamics Statistics
# ======================================================================================================
if ("bds" %in% only) {
  sid <- "census_bds"
  path <- "timeseries/bds"
  base <- paste0("get=NAICS,INDLEVEL,YEAR,", paste(CS_CENSUS_BDS_VARS$var, collapse = ","))
  nat <- census_get(sid, path, paste0(base, "&for=us:*&time=from+1978"), "bds_us_naics.json")
  st <- census_get(sid, path, paste0(base, "&for=state:*&time=from+1978"), "bds_state_sector.json")
  su <- census_get(sid, path, "get=NAICS,INDLEVEL,YEAR,FIRM,ESTAB,EMP&FAGE=010&for=us:*&time=from+1978", "bds_us_naics_fage0.json")
  st$us <- NULL
  cs_write_normalized(cfg, rbind_all(list(transform(nat, state = "00"), st)), sid, "bds_us_naics_state_sector")
  cs_write_normalized(cfg, su, sid, "bds_us_naics_firm_age0")
  ver <- "NAICS2017 (BDS time-consistent)"
  st_m <- st[st$NAICS %in% c("00", "31-33"), ]
  long <- rbind_all(list(
    cs_census_structure_long(nat, CS_CENSUS_BDS_VARS, "census_bds", "NAICS", NA, ver, "timeseries/bds", period_col = "YEAR"),
    cs_census_structure_long(st_m, CS_CENSUS_BDS_VARS, "census_bds", "NAICS", NA, ver, "timeseries/bds", period_col = "YEAR"),
    cs_census_structure_long(su, CS_CENSUS_BDS_STARTUP_VARS, "census_bds", "NAICS", NA, ver, "timeseries/bds?FAGE=010", period_col = "YEAR")))
  cs_log(cfg, sid, sprintf("national rows %d, state rows %d (kept %d), startup rows %d", nrow(nat), nrow(st), nrow(st_m), nrow(su)))
  obs_bds <- finish(long, sid)
}

# ======================================================================================================
# 3. Annual Survey of Manufactures
# ======================================================================================================
if ("asm" %in% only) {
  sid <- "census_asm"
  mv <- CS_CENSUS_MFG_VARS$var
  av_ind <- census_vars(sid, "timeseries/asm/industry", "asm_industry_variables.json")
  av_st <- census_vars(sid, "timeseries/asm/state", "asm_state_variables.json")
  av_a17 <- census_vars(sid, "timeseries/asm/area2017", "asm_area2017_variables.json")
  av_b17 <- census_vars(sid, "timeseries/asm/benchmark2017", "asm_benchmark2017_variables.json")
  av_b22 <- census_vars(sid, "timeseries/asm/benchmark2022", "asm_benchmark2022_variables.json")
  ind <- get_chunked(sid, "timeseries/asm/industry", av_ind, mv, c("NAICS", "YEAR"), "us:*", "&time=from+2002", "asm_industry_us")
  sta <- get_chunked(sid, "timeseries/asm/state", av_st, mv, c("NAICS", "YEAR"), "state:*", "&time=from+2002", "asm_state")
  a17u <- get_chunked(sid, "timeseries/asm/area2017", av_a17, mv, c("NAICS2017", "YEAR"), "us:*", "", "asm_area2017_us")
  a17s <- get_chunked(sid, "timeseries/asm/area2017", av_a17, mv, c("NAICS2017", "YEAR"), "state:*", "", "asm_area2017_state")
  b17 <- get_chunked(sid, "timeseries/asm/benchmark2017", av_b17, mv, c("NAICS2012", "YEAR"), "us:*", "", "asm_benchmark2017_us")
  b22 <- get_chunked(sid, "timeseries/asm/benchmark2022", av_b22, mv, c("NAICS2017", "YEAR"), "us:*", "", "asm_benchmark2022_us")
  prd <- census_get(sid, "timeseries/asm/product", "get=PSCODE,PSCODE_TTL,YEAR,PRODVAL,PRODVAL_F,PRODVAL_S&for=us:*&time=from+2002", "asm_product_us.json")
  for (nm in c("ind", "sta", "a17u", "a17s", "b17", "b22")) {
    cs_write_normalized(cfg, get(nm), sid, paste0("asm_", nm))
  }
  cs_write_normalized(cfg, prd, sid, "asm_product_us")
  bm <- CS_CENSUS_MFG_VARS; bm$measure <- paste0(bm$measure, "_benchmarked")
  pv <- data.frame(measure = "product_shipments", var = "PRODVAL", unit = "USD thousands", basis = "nominal")
  vfun <- function(p) cs_census_structure_mfg_naics_version(p)
  long <- rbind_all(list(
    cs_census_structure_long(ind, CS_CENSUS_MFG_VARS, "census_asm", "NAICS", NA, vfun, "timeseries/asm/industry", period_col = "YEAR"),
    cs_census_structure_long(sta, CS_CENSUS_MFG_VARS, "census_asm", "NAICS", NA, vfun, "timeseries/asm/state", period_col = "YEAR"),
    cs_census_structure_long(a17u, CS_CENSUS_MFG_VARS, "census_asm", "NAICS2017", NA, "NAICS2017", "timeseries/asm/area2017", zero_rule = "ambiguous", period_col = "YEAR"),
    cs_census_structure_long(a17s, CS_CENSUS_MFG_VARS, "census_asm", "NAICS2017", NA, "NAICS2017", "timeseries/asm/area2017", zero_rule = "ambiguous", period_col = "YEAR"),
    cs_census_structure_long(b17, bm, "census_asm", "NAICS2012", NA, "NAICS2012", "timeseries/asm/benchmark2017", zero_rule = "ambiguous", period_col = "YEAR"),
    cs_census_structure_long(b22, bm, "census_asm", "NAICS2017", NA, "NAICS2017", "timeseries/asm/benchmark2022", zero_rule = "ambiguous", period_col = "YEAR"),
    cs_census_structure_long(prd, pv, "census_asm", "PSCODE", NA, function(p) paste0("ASM product class, ", vfun(p), " basis"),
                             "timeseries/asm/product", period_col = "YEAR", classification_system = "CEN_PROD")))
  # The state and product series are not published for Economic Census years (2007, 2012); the API
  # returns 0 without a flag there.
  gap <- grepl("asm/(state|product)", long$source_series_id) & long$period %in% c("2007", "2012") & long$status == "zero"
  long$status[gap] <- "not_available"; long$value[gap] <- NA
  long$quality_flag[gap] <- "unknown"; long$quality_note[gap] <- "Economic Census year: ASM state/product series not published (API returns 0)"
  der <- rbind_all(list(
    cs_census_structure_ratio(long, "census_asm.value_added", "census_asm.production_worker_hours",
                              "census_asm.value_added_per_production_hour", "USD per hour"),
    cs_census_structure_ratio(long, "census_asm.value_added", "census_asm.employment",
                              "census_asm.value_added_per_employee", "USD per employee", scale = 1000)))
  cs_log(cfg, sid, sprintf("rows: industry %d, state %d, area2017 us %d / state %d, bm2017 %d, bm2022 %d, product %d",
                           nrow(ind), nrow(sta), nrow(a17u), nrow(a17s), nrow(b17), nrow(b22), nrow(prd)))
  obs_asm <- finish(rbind_all(list(long, der)), sid)
}

# ======================================================================================================
# 4. Economic Census, manufacturing basic statistics
# ======================================================================================================
if ("ecn" %in% only) {
  sid <- "census_ecn"
  long <- list(); norm <- list()
  for (y in c(2012, 2017, 2022)) {
    path <- sprintf("%d/ecnbasic", y)
    av <- census_vars(sid, path, sprintf("ecnbasic_%d_variables.json", y))
    nv <- paste0("NAICS", y)
    ids <- c(nv, intersect(c("INDLEVEL", "TAXSTAT", "TYPOP"), av))
    for (geo in c("us:*", "state:*")) {
      stem <- sprintf("ecnbasic_%d_%s", y, sub(":\\*", "", geo))
      x <- get_chunked(sid, path, av, CS_CENSUS_MFG_VARS$var, ids, geo, "", stem)
      if (!nrow(x)) next
      x <- x[cs_census_structure_keep(x[[nv]], listed, include_totals = FALSE) | x[[nv]] == "31-33", ]
      for (cc in intersect(c("TAXSTAT", "TYPOP"), names(x))) x <- x[x[[cc]] == "00", ]
      x$year <- y
      norm[[stem]] <- x
      # Listed codes outside manufacturing keep only the variables their sector's census publishes.
      sec <- cs_census_structure_ecn_sector(x[[nv]])
      long[[stem]] <- rbind_all(lapply(unique(sec), function(s) cs_census_structure_long(x[sec == s, , drop = FALSE],
        cs_census_structure_ecn_vars(s), "census_ecn", nv, y, paste0("NAICS", y), path, zero_rule = "ambiguous")))
      cs_log(cfg, sid, sprintf("%s: %d rows (%d manufacturing, %d module-listed outside 31-33)", stem, nrow(x),
                               sum(sec == "31-33"), sum(sec != "31-33")))
    }
  }
  cs_write_normalized(cfg, rbind_all(lapply(norm, function(x) { names(x)[names(x) == grep("^NAICS[0-9]{4}$", names(x), value = TRUE)] <- "naics"; x })),
                      sid, "ecnbasic_manufacturing")
  long <- rbind_all(long)
  der <- rbind_all(list(
    cs_census_structure_ratio(long, "census_ecn.value_added", "census_ecn.production_worker_hours",
                              "census_ecn.value_added_per_production_hour", "USD per hour"),
    cs_census_structure_ratio(long, "census_ecn.value_added", "census_ecn.employment",
                              "census_ecn.value_added_per_employee", "USD per employee", scale = 1000)))
  obs_ecn <- finish(rbind_all(list(long, der)), sid)
}
cs_log(cfg, "census_structure", "done")
