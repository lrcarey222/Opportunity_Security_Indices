# Industrial Capability Space: Census industry-structure sources (pure; no IO).
# County Business Patterns (census_cbp), Business Dynamics Statistics (census_bds), Annual Survey of
# Manufactures (census_asm) and the Economic Census manufacturing basic statistics (census_ecn), all from
# the Census Data API. scripts/capability_space/fetch_census_structure.R does the downloads; everything
# here turns an API response (text) into long rows ready for cs_make_observations().

# --- variable maps ------------------------------------------------------------------------------------
# measure = indicator suffix; var = API variable; unit; basis = price_basis.
CS_CENSUS_CBP_VARS <- data.frame(
  measure = c("establishments", "employment", "annual_payroll"),
  var = c("ESTAB", "EMP", "PAYANN"),
  unit = c("establishments", "persons", "USD thousands"),
  basis = c("not_applicable", "not_applicable", "nominal"),
  stringsAsFactors = FALSE)

CS_CENSUS_BDS_VARS <- data.frame(
  measure = c("firms", "establishments", "employment", "employment_denominator",
              "estab_entry", "estab_entry_rate", "estab_exit", "estab_exit_rate",
              "job_creation", "job_creation_births", "job_creation_continuers", "job_creation_rate",
              "job_creation_rate_births", "job_destruction", "job_destruction_deaths",
              "job_destruction_continuers", "job_destruction_rate", "job_destruction_rate_deaths",
              "net_job_creation", "net_job_creation_rate", "reallocation_rate",
              "firmdeath_firms", "firmdeath_estabs", "firmdeath_emp"),
  var = c("FIRM", "ESTAB", "EMP", "DENOM", "ESTABS_ENTRY", "ESTABS_ENTRY_RATE", "ESTABS_EXIT",
          "ESTABS_EXIT_RATE", "JOB_CREATION", "JOB_CREATION_BIRTHS", "JOB_CREATION_CONTINUERS",
          "JOB_CREATION_RATE", "JOB_CREATION_RATE_BIRTHS", "JOB_DESTRUCTION", "JOB_DESTRUCTION_DEATHS",
          "JOB_DESTRUCTION_CONTINUERS", "JOB_DESTRUCTION_RATE", "JOB_DESTRUCTION_RATE_DEATHS",
          "NET_JOB_CREATION", "NET_JOB_CREATION_RATE", "REALLOCATION_RATE",
          "FIRMDEATH_FIRMS", "FIRMDEATH_ESTABS", "FIRMDEATH_EMP"),
  unit = c("firms", "establishments", "persons", "persons", "establishments", "percent", "establishments",
           "percent", "jobs", "jobs", "jobs", "percent", "percent", "jobs", "jobs", "jobs", "percent",
           "percent", "jobs", "percent", "percent", "firms", "establishments", "jobs"),
  stringsAsFactors = FALSE)
CS_CENSUS_BDS_VARS$basis <- ifelse(CS_CENSUS_BDS_VARS$unit == "percent", "ratio", "not_applicable")

# Firm-age 0 (FAGE = '010') slice of BDS: startups.
CS_CENSUS_BDS_STARTUP_VARS <- data.frame(
  measure = c("firm_startups", "startup_establishments", "startup_employment"),
  var = c("FIRM", "ESTAB", "EMP"),
  unit = c("firms", "establishments", "persons"),
  basis = "not_applicable", stringsAsFactors = FALSE)

# ASM and Economic Census manufacturing variables (same API names in both programs).
CS_CENSUS_MFG_VARS <- data.frame(
  measure = c("establishments", "employment", "annual_payroll", "production_workers",
              "production_worker_payroll", "production_worker_hours", "shipments", "value_added",
              "cost_of_materials", "cost_purchased_electricity", "electricity_purchased",
              "capex_total", "capex_buildings", "capex_machinery", "inventories_begin", "inventories_end",
              "fringe_benefits", "depreciation"),
  var = c("ESTAB", "EMP", "PAYANN", "EMPAVPW", "PAYANPW", "HOURS", "RCPTOT", "VALADD", "CSTMTOT",
          "CSTELEC", "ELECPCH", "CEXTOT", "CEXBLD", "CEXMCH", "INVTOTB", "INVTOTE", "BENEFIT", "DPRTOT"),
  unit = c("establishments", "persons", "USD thousands", "persons", "USD thousands", "thousand hours",
           "USD thousands", "USD thousands", "USD thousands", "USD thousands", "thousand kWh",
           "USD thousands", "USD thousands", "USD thousands", "USD thousands", "USD thousands",
           "USD thousands", "USD thousands"),
  stringsAsFactors = FALSE)
CS_CENSUS_MFG_VARS$basis <- ifelse(grepl("^USD", CS_CENSUS_MFG_VARS$unit), "nominal", "not_applicable")

# CBP employment-size-class flags (1998-2011): employment withheld, the letter gives the range.
CS_CENSUS_CBP_RANGE_FLAGS <- c(a = "0-19", b = "20-99", c = "100-249", e = "250-499", f = "500-999",
                               g = "1,000-2,499", h = "2,500-4,999", i = "5,000-9,999",
                               j = "10,000-24,999", k = "25,000-49,999", l = "50,000-99,999",
                               m = "100,000 or more")

# --- parsing --------------------------------------------------------------------------------------------
# Census API JSON (array of arrays, first row = header) -> data.frame of character columns. Duplicate
# column names (a predicate echoed back) are dropped. Empty text (HTTP 204) -> zero-row data.frame.
cs_census_structure_parse_json <- function(txt) {
  if (is.null(txt) || !length(txt) || !nzchar(paste(txt, collapse = ""))) return(data.frame())
  m <- jsonlite::fromJSON(paste(txt, collapse = "\n"), simplifyVector = TRUE)
  if (!is.matrix(m) || nrow(m) < 1) return(data.frame())
  hdr <- m[1, ]
  keep <- !duplicated(hdr)
  d <- as.data.frame(m[-1, keep, drop = FALSE], stringsAsFactors = FALSE)
  names(d) <- hdr[keep]
  d
}

# CBP NAICS variable name for a reference year.
cs_census_structure_cbp_naics_var <- function(year) {
  year <- as.integer(year)
  ifelse(year <= 2002, "NAICS1997", ifelse(year <= 2007, "NAICS2002", ifelse(year <= 2011, "NAICS2007",
         ifelse(year <= 2016, "NAICS2012", "NAICS2017"))))
}

# NAICS version underlying ASM / Economic Census manufacturing data for a reference year.
cs_census_structure_mfg_naics_version <- function(year) {
  year <- as.integer(year)
  ifelse(year <= 2001, "NAICS1997", ifelse(year <= 2006, "NAICS2002", ifelse(year <= 2011, "NAICS2007",
         ifelse(year <= 2016, "NAICS2012", ifelse(year <= 2021, "NAICS2017", "NAICS2022")))))
}

# Trim the space / slash / dash padding of older CBP codes ('3361  ', '3361//', '31----') but keep
# sector ranges ('31-33') intact.
cs_census_structure_clean_naics <- function(x) {
  x <- trimws(as.character(x))
  rng <- grepl("^[0-9]{2}-[0-9]{2}$", x)
  x[!rng] <- sub("[-/ ]+$", "", x[!rng])
  x
}

# Grid-pilot county cells (added 2026-12-21). NAICS 331110 (iron and steel mills and ferroalloy) exists from
# NAICS 2012; CBP years coded to NAICS 1997-2007 (1998-2011) carry 331111 (iron and steel mills) and 331112
# (electrometallurgical ferroalloy) instead, which are requested as they are (not summed). The other codes
# are unchanged across NAICS 1997-2017.
cs_census_structure_cbp_grid_codes <- function(year) {
  base <- c("335311", "335313", "335314", "335999", "33592", "33593")
  if (as.integer(year) <= 2011) c(base, "331111", "331112") else c(base, "331110")
}

# County query groups for one CBP year. Years with flag columns (1998-2011) exceed the API cell limit
# (HTTP 400) when many codes are asked at once, so they go straight to groups of `size`; later years use
# one query.
cs_census_structure_cbp_county_groups <- function(codes, year, size = 3) {
  if (as.integer(year) <= 2011) split(codes, ceiling(seq_along(codes) / size)) else list(codes)
}

# Manufacturing codes kept as observations: all-industry total ('00'), sector '31-33' and every 3- to
# 6-digit code starting 31-33.
cs_census_structure_is_mfg <- function(code, include_totals = TRUE) {
  code <- as.character(code)
  m <- grepl("^3[1-3][0-9]{1,4}$", code)
  if (include_totals) m <- m | code %in% c("00", "31-33")
  m
}

# NAICS codes listed under `industries:` in config/capability_space/module.yml (a list of {naics, label, role,
# group}), as written there ('31-33' stays a range).
cs_census_structure_listed_codes <- function(industries) {
  if (!length(industries)) return(character())
  codes <- vapply(industries, function(z) if (is.null(z$naics)) NA_character_ else as.character(z$naics), "")
  unique(codes[!is.na(codes) & nzchar(codes)])
}

# Codes kept as observations: manufacturing (cs_census_structure_is_mfg) plus every code listed in module.yml,
# so battery-chain mining, waste-management and wholesale industries outside 31-33 are kept when listed. Listed
# codes match exactly: listing 21223 does not bring in 212231 or 212234.
cs_census_structure_keep <- function(code, listed = character(), include_totals = TRUE) {
  cs_census_structure_is_mfg(code, include_totals) | as.character(code) %in% as.character(listed)
}

# Economic Census (ecnbasic) variables kept for listed codes outside manufacturing. ecnbasic offers one variable
# list for every sector, and the API returns 0 for variables a sector's census does not collect. Checked against
# the cached 2012, 2017 and 2022 national and state responses (2026-12-22): in mining (21) EMPAVPW, CEXBLD,
# CEXMCH and DPRTOT are 0 in every row; in wholesale (42) and administrative, support and waste management (56)
# only ESTAB, EMP, PAYANN, RCPTOT and (42 only) inventories are ever non-zero. RCPTOT is "sales, value of
# shipments, or revenue": for mining it is the value of shipments and receipts and is kept under the shipments
# indicator; for wholesale and services it is sales or revenue, a different concept, and is not kept. Sectors
# not named here keep the three counts only.
CS_CENSUS_ECN_SECTOR_VARS <- list(
  "21" = c("ESTAB", "EMP", "PAYANN", "PAYANPW", "HOURS", "RCPTOT", "VALADD", "CSTMTOT", "CSTELEC", "ELECPCH",
           "CEXTOT", "INVTOTB", "INVTOTE", "BENEFIT"),
  other = c("ESTAB", "EMP", "PAYANN"))

# Variable group of an ecnbasic code: "31-33" (manufacturing, all variables), a sector named in
# CS_CENSUS_ECN_SECTOR_VARS, or "other".
cs_census_structure_ecn_sector <- function(code) {
  code <- as.character(code)
  sec <- substr(code, 1, 2)
  ifelse(cs_census_structure_is_mfg(code), "31-33",
         ifelse(sec %in% setdiff(names(CS_CENSUS_ECN_SECTOR_VARS), "other"), sec, "other"))
}

# Rows of a variable map (CS_CENSUS_MFG_VARS) kept for one variable group.
cs_census_structure_ecn_vars <- function(sector, vars = CS_CENSUS_MFG_VARS) {
  if (identical(sector, "31-33")) return(vars)
  keep <- CS_CENSUS_ECN_SECTOR_VARS[[if (sector %in% names(CS_CENSUS_ECN_SECTOR_VARS)) sector else "other"]]
  vars[vars$var %in% keep, , drop = FALSE]
}

cs_census_structure_geo <- function(state = NA, county = NA) {
  state <- as.character(state); county <- as.character(county)
  has_st <- !is.na(state) & nzchar(state) & state != "00"
  has_co <- has_st & !is.na(county) & nzchar(county)
  geo_id <- ifelse(has_co, paste0("USA-CO-", state, county), ifelse(has_st, paste0("USA-ST-", state), "USA"))
  geo_level <- ifelse(has_co, "county", ifelse(has_st, "state", "country"))
  data.frame(geo_id = geo_id, geo_level = geo_level, stringsAsFactors = FALSE)
}

# --- status ---------------------------------------------------------------------------------------------
# Map one value column (character, as returned by the API) and its optional source flag to value / status /
# quality. zero_rule says what an unflagged 0 means in this dataset:
#   'zero'      : a published 0 (datasets that flag every withheld cell)
#   'ambiguous' : the API writes withheld / not-published cells as 0 without a flag -> not_available
# `withheld` (logical) forces withheld_disclosure for rows a caller identified by another rule.
cs_census_structure_status <- function(value, flag = NULL, zero_rule = c("zero", "ambiguous"), withheld = NULL) {
  zero_rule <- match.arg(zero_rule)
  n <- length(value)
  raw <- trimws(gsub("[()]", "", as.character(value)))
  v <- suppressWarnings(as.numeric(raw))
  fl <- if (is.null(flag)) rep(NA_character_, n) else trimws(as.character(flag))
  fl[!is.na(fl) & !nzchar(fl)] <- NA
  # a symbol in the value itself counts as a flag
  sym <- is.na(v) & !is.na(raw) & nzchar(raw) & raw %in% c("D", "S", "X", "N", "Z", "F", "s")
  fl[sym & is.na(fl)] <- raw[sym & is.na(fl)]
  status <- ifelse(is.na(v), "missing", ifelse(v == 0, "zero", "reported"))
  quality <- rep("good", n)
  note <- rep(NA_character_, n)
  zero_or_na <- is.na(v) | v == 0
  setna <- function(idx, st, nt) {
    status[idx] <<- st; v[idx] <<- NA_real_; note[idx] <<- nt
  }
  hasf <- !is.na(fl)
  rng <- hasf & fl %in% names(CS_CENSUS_CBP_RANGE_FLAGS)
  setna(rng & zero_or_na, "withheld_disclosure",
        paste0("source flag '", fl[rng & zero_or_na], "': withheld to avoid disclosure; employment range ",
               CS_CENSUS_CBP_RANGE_FLAGS[fl[rng & zero_or_na]]))
  d <- hasf & fl == "D" & zero_or_na
  setna(d, "withheld_disclosure", "source flag 'D': withheld to avoid disclosing individual companies")
  s <- hasf & fl %in% c("S", "s") & zero_or_na
  setna(s, "suppressed", paste0("source flag '", fl[s], "': does not meet publication standards"))
  x <- hasf & fl == "X" & zero_or_na
  setna(x, "not_applicable", "source flag 'X': not applicable")
  nn <- hasf & fl == "N" & zero_or_na
  setna(nn, "not_available", "source flag 'N': not available or not comparable")
  z <- hasf & fl == "Z" & !is.na(v)
  quality[z] <- "caution"; note[z] <- "source flag 'Z': less than half the unit shown"
  other <- hasf & !(rng | d | s | x | nn | z) & !is.na(v)
  quality[other] <- "caution"
  note[other] <- paste0("source flag '", fl[other], "' on a published value")
  if (!is.null(withheld)) {
    w <- !is.na(withheld) & withheld & status %in% c("zero", "reported", "missing")
    setna(w, "withheld_disclosure", "inferred withheld: 0 employment and 0 payroll with establishments > 0 (API carries no flag)")
  }
  if (zero_rule == "ambiguous") {
    a <- status == "zero" & is.na(fl)
    setna(a, "not_available", "API returns 0 without a flag; withheld / not published and a true zero are indistinguishable")
  }
  quality[status %in% c("withheld_disclosure", "suppressed", "not_available", "not_applicable", "missing")] <- "unknown"
  data.frame(value = v, status = status, quality_flag = quality, quality_note = note, stringsAsFactors = FALSE)
}

# --- reshaping ------------------------------------------------------------------------------------------
# Generic wide (one row per geo x code x year) -> long rows for the variables in `vars` (a map like
# CS_CENSUS_MFG_VARS restricted to columns present). Flag columns <VAR>_F and RSE columns <VAR>_S are used
# when present. `withheld_fun(d, var)` may return a logical vector of rows to force to withheld.
cs_census_structure_long <- function(d, vars, prefix, code_col, year, version, series_prefix,
                                     zero_rule = "zero", withheld_fun = NULL, period_col = NULL,
                                     classification_system = "NAICS") {
  if (!nrow(d)) return(data.frame())
  vars <- vars[vars$var %in% names(d), , drop = FALSE]
  geo <- cs_census_structure_geo(if ("state" %in% names(d)) d$state else NA,
                                 if ("county" %in% names(d)) d$county else NA)
  per <- if (!is.null(period_col)) as.character(d[[period_col]]) else rep(as.character(year), nrow(d))
  ver <- if (is.function(version)) version(per) else rep(version, nrow(d))
  out <- lapply(seq_len(nrow(vars)), function(i) {
    vv <- vars$var[i]
    fl <- if (paste0(vv, "_F") %in% names(d)) d[[paste0(vv, "_F")]] else NULL
    wh <- if (!is.null(withheld_fun)) withheld_fun(d, vv) else NULL
    st <- cs_census_structure_status(d[[vv]], fl, zero_rule = zero_rule, withheld = wh)
    se <- if (paste0(vv, "_S") %in% names(d)) suppressWarnings(as.numeric(d[[paste0(vv, "_S")]])) else NA_real_
    data.frame(indicator_id = paste0(prefix, ".", vars$measure[i]), geo_id = geo$geo_id, geo_level = geo$geo_level,
               classification_system = classification_system, classification_version = ver,
               classification_code = d[[code_col]], period = per, value = st$value, unit = vars$unit[i],
               price_basis = vars$basis[i], status = st$status,
               uncertainty = ifelse(is.na(st$value), NA_real_, se),
               uncertainty_type = ifelse(is.na(st$value) | is.na(se), NA_character_, "relative_standard_error_pct"),
               source_series_id = paste0(series_prefix, ":", vv),
               quality_flag = st$quality_flag, quality_note = st$quality_note, stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}

# CBP rows from 2012 on carry no disclosure flag: a cell with establishments but 0 employment AND 0 payroll
# is withheld (an establishment in CBP has payroll during the year by definition). 0 employment with
# positive payroll is a genuine mid-March zero.
cs_census_structure_cbp_withheld <- function(d, var) {
  if (!var %in% c("EMP", "PAYANN")) return(NULL)
  if (any(c("EMP_F", "PAYANN_F") %in% names(d))) return(NULL)
  e <- suppressWarnings(as.numeric(d$EMP)); p <- suppressWarnings(as.numeric(d$PAYANN))
  es <- suppressWarnings(as.numeric(d$ESTAB))
  !is.na(e) & !is.na(p) & e == 0 & p == 0 & !is.na(es) & es > 0
}

# Ratio of two indicators in long form (same geo x code x period), as a derived indicator. Both inputs must
# be status 'reported'; scale multiplies the ratio (e.g. 1000 for USD thousands per person -> USD).
cs_census_structure_ratio <- function(long, num_id, den_id, new_id, unit, scale = 1, price_basis = "nominal") {
  key <- c("geo_id", "geo_level", "classification_system", "classification_version", "classification_code", "period")
  a <- long[long$indicator_id == num_id & long$status == "reported", c(key, "value", "source_series_id")]
  b <- long[long$indicator_id == den_id & long$status == "reported", c(key, "value", "source_series_id")]
  if (!nrow(a) || !nrow(b)) return(data.frame())
  m <- merge(a, b, by = key, suffixes = c("_n", "_d"))
  m <- m[m$value_d > 0, ]
  if (!nrow(m)) return(data.frame())
  data.frame(m[, key], indicator_id = new_id, value = m$value_n / m$value_d * scale, unit = unit,
             price_basis = price_basis, status = "reported",
             source_series_id = paste0(m$source_series_id_n, " / ", m$source_series_id_d),
             evidence_type = "derived", quality_flag = "good",
             quality_note = NA_character_, stringsAsFactors = FALSE)
}

# CBP employment-size class codes (EMPSZES), verified against the Census Data API on 2026-12-20 (state and county
# queries for 1998, 2002, 2005, 2010, 2016, 2017 and 2022). 212 is used before 2017 and 210 from 2017; county
# queries in some years add the 262-273 breakdown of 1,000+.
CS_CBP_EMPSZES <- data.frame(
  empszes = c("001", "210", "212", "220", "230", "241", "242", "251", "252", "254", "260", "262", "263", "271", "273"),
  size_label = c("All establishments", "Establishments with less than 5 employees", "Establishments with 1 to 4 employees",
                 "Establishments with 5 to 9 employees", "Establishments with 10 to 19 employees",
                 "Establishments with 20 to 49 employees", "Establishments with 50 to 99 employees",
                 "Establishments with 100 to 249 employees", "Establishments with 250 to 499 employees",
                 "Establishments with 500 to 999 employees", "Establishments with 1,000 employees or more",
                 "Establishments with 1,000 to 1,499 employees", "Establishments with 1,500 to 2,499 employees",
                 "Establishments with 2,500 to 4,999 employees", "Establishments with 5,000 employees or more"),
  stringsAsFactors = FALSE)
