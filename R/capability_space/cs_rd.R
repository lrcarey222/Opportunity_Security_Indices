# Industrial Capability Space: R&D anchor role (Output J5). Pure helpers (no IO).
#   NCSES Business Enterprise Research and Development Survey (BERD) data tables (xlsx), source nsf_berd:
#     - the multi-year table of domestic R&D performed by industry (2024 release nsf27300, Table 58, 2008-2024);
#     - one total and R&D employment table and one R&D-per-R&D-employee table per survey year (2015-2024), each
#       taken from its own original release and never revised here.
#   BEA NIPA Table 5.6.5 (private fixed investment in intellectual property products by type; R&D by business
#   industry), source bea_nipa_rd_investment.
# Inputs are data frames already read by scripts/capability_space/fetch_rd.R: NCSES sheets via
# readxl::read_excel(col_names = FALSE, col_types = "text"), BEA API Results$Data via jsonlite.
#
# The two concepts are kept apart and never combined: BERD measures R&D PERFORMED in the United States by
# companies classified to an industry by their dominant business code for domestic R&D; BEA measures R&D
# capitalized as investment and allocated to the industry that funds and owns it.

# --- release and table specifications -----------------------------------------------------------------

# One row per BERD survey year: the release that first published it, the employment table and the table with
# company-performed R&D per R&D employee. Releases for 2015-2019 publish their tables only inside a data-tables
# zip; 2020 onward publish each xlsx at a stable URL. (Table numbers verified against each release's index.)
cs_rd_berd_releases <- function() {
  data.frame(
    survey_year = 2015:2024,
    release_id = c("nsf18313", "nsf19318", "nsf20311", "nsf21312", "nsf22329", "nsf23314", "nsf23351", "nsf24335",
                   "nsf25354", "nsf27300"),
    emp_table = c(50L, 53L, 53L, 53L, 55L, 47L, 47L, 47L, 46L, 46L),
    cost_table = c(51L, 54L, 54L, 54L, 56L, 48L, 48L, 48L, 47L, 47L),
    zip_name = c("data-tables-tables.zip", "nsf19318-data-tables-tables.zip", "nsf20311-data-tables-tables.zip",
                 "nsf21312-data-tables-tables.zip", "nsf22329-data-tables-tables.zip", NA, NA, NA, NA, NA),
    member_prefix = c("brdis15-dst-tab", "brdis16-dst-tab", "nsf20311-tab", "nsf21312-tab", "nsf22329-tab",
                      NA, NA, NA, NA, NA),
    stringsAsFactors = FALSE)
}

CS_RD_NCSES_BASE <- "https://ncses.nsf.gov/pubs"

# xlsx file name of table `tab` in a release (inside the zip for 2015-2019, at its own URL from 2020).
cs_rd_berd_table_file <- function(release, tab) {
  r <- cs_rd_berd_releases()
  r <- r[r$release_id == release, ]
  if (nrow(r) != 1) stop("Unknown BERD release ", release)
  prefix <- if (is.na(r$member_prefix)) paste0(release, "-tab") else r$member_prefix
  sprintf("%s%03d.xlsx", prefix, as.integer(tab))
}

# Download URL: the zip for 2015-2019 releases, the xlsx itself from 2020. Multi-year Table 58 lives in nsf27300.
cs_rd_berd_url <- function(release, tab = NULL) {
  r <- cs_rd_berd_releases()
  r <- r[r$release_id == release, ]
  if (nrow(r) == 1 && !is.na(r$zip_name)) return(sprintf("%s/%s/assets/data-tables/%s", CS_RD_NCSES_BASE, release, r$zip_name))
  sprintf("%s/%s/assets/data-tables/tables/%s", CS_RD_NCSES_BASE, release, cs_rd_berd_table_file(release, tab))
}

# NAICS basis of BERD industry rows by survey year (Table 58 notes).
cs_rd_berd_naics_basis <- function(year) {
  year <- as.integer(year)
  ifelse(year <= 2008, "NAICS 2002", ifelse(year <= 2013, "NAICS 2007", ifelse(year <= 2019, "NAICS 2012", "NAICS 2017")))
}

# Survey coverage and comparability by survey year (Table 58 notes): companies with 5+ domestic employees in
# 2008-2016, 10+ from 2017; from 2018 statistics represent companies that performed or funded $50,000+ of R&D
# and are not comparable with estimates for earlier years.
cs_rd_berd_coverage_note <- function(year) {
  year <- as.integer(year)
  ifelse(year <= 2016, "coverage break: survey year before 2018 (companies with 5+ domestic employees; not comparable with 2018+ estimates, which represent companies with 10+ domestic employees performing or funding $50,000+ of R&D)",
  ifelse(year == 2017, "coverage break: survey year before 2018 (companies with 10+ domestic employees; not comparable with 2018+ estimates, which represent companies performing or funding $50,000+ of R&D)",
         NA_character_))
}

# --- cell parsing ---------------------------------------------------------------------------------------

.cs_rd_clean <- function(x) {
  x <- as.character(x)
  x <- gsub("[\u00a0\u200b\r\n\t]+", " ", x)
  x <- gsub(" +", " ", x)
  x <- trimws(x)
  x[!is.na(x) & !nzchar(x)] <- NA_character_
  x
}

# NCSES value cell + flag cell -> value, status, quality_flag, range bounds and a note. Never imputes:
#   number                 reported (zero when 0), or estimated_by_source when flagged 'i' (more than 50% of the
#                          estimate is imputation and reweighting for nonresponse)
#   'D'                    withheld_disclosure (data withheld to avoid disclosing individual companies)
#   'NA'                   not_available
#   '*'                    suppressed: published only as a bound (greater than 0, less than half the table unit)
#   'lo - hi'              suppressed: NCSES shows a range instead of the estimate to avoid disclosure; the
#                          range goes to range_lo / range_hi and the note, value stays NA
#   blank                  missing
#   other text             not_available, text kept in the note
# `half_unit` describes '*' in words for the note (e.g. "< $500,000").
# NCSES flag 'r' (2023+ BERD tables): the survey Technical Notes (ncses.nsf.gov/surveys/business-enterprise-
# research-development/2024) describe it as marking estimates with relative standard errors above 50%, taking
# precedence over 'i'. The definition was read from a summary of that page, not checked verbatim; the xlsx
# tables carry no symbol key. Cells keep their status; a published value gets quality caution (a suppressed cell
# stays quality unknown); the flag note is always kept.
CS_RD_FLAG_R_NOTE <- "NCSES flag r: relative standard error above 50% (BERD Technical Notes; low precision)"

cs_rd_parse_cell <- function(cell, flag = NA_character_, half_unit = "less than half the table unit") {
  cell <- .cs_rd_clean(cell); flag <- .cs_rd_clean(flag)
  n <- length(cell)
  if (length(flag) == 1 && n > 1) flag <- rep(flag, n)
  num <- suppressWarnings(as.numeric(gsub(",", "", cell)))
  rx <- "^([0-9][0-9,]*(\\.[0-9]+)?) ?[-\u2013] ?([0-9][0-9,]*(\\.[0-9]+)?)$"
  is_rng <- is.na(num) & !is.na(cell) & grepl(rx, cell)
  lo <- hi <- rep(NA_real_, n)
  lo[is_rng] <- as.numeric(gsub(",", "", sub(rx, "\\1", cell[is_rng])))
  hi[is_rng] <- as.numeric(gsub(",", "", sub(rx, "\\3", cell[is_rng])))
  status <- rep(NA_character_, n); note <- rep(NA_character_, n)
  ok <- !is.na(num)
  est <- ok & flag %in% "i"
  status[ok] <- ifelse(num[ok] == 0, "zero", "reported")
  status[est] <- "estimated_by_source"
  status[is.na(cell)] <- "missing"
  status[!ok & cell %in% "D"] <- "withheld_disclosure"
  status[!ok & cell %in% "NA"] <- "not_available"
  status[!ok & cell %in% "*"] <- "suppressed"
  status[is_rng] <- "suppressed"
  other <- is.na(status)
  status[other] <- "not_available"
  note[cell %in% "D" & !ok] <- "NCSES D: withheld to avoid disclosing operations of individual companies"
  note[cell %in% "*" & !ok] <- paste0("NCSES *: published only as greater than 0 and ", half_unit)
  note[is_rng] <- sprintf("NCSES published a range instead of an estimate (disclosure): %s to %s",
                          format(lo[is_rng], big.mark = ",", scientific = FALSE, trim = TRUE),
                          format(hi[is_rng], big.mark = ",", scientific = FALSE, trim = TRUE))
  note[other] <- paste0("unrecognised cell text '", cell[other], "'")
  fl <- !is.na(flag)
  note[fl] <- ifelse(is.na(note[fl]), "", paste0(note[fl], "; "))
  note[fl] <- paste0(note[fl], ifelse(flag[fl] == "i",
    "NCSES flag i: more than 50% of the estimate is imputation and reweighting for nonresponse",
    ifelse(flag[fl] == "r", CS_RD_FLAG_R_NOTE, paste0("NCSES flag '", flag[fl], "'"))))
  qf <- ifelse(is.na(num), "unknown", ifelse(est | flag %in% "r", "caution", "good"))   # no value -> unknown, flag or not
  value <- ifelse(ok, num, NA_real_)
  data.frame(value = value, status = status, quality_flag = qf, range_lo = lo, range_hi = hi, cell = cell,
             flag = flag, cell_note = note, stringsAsFactors = FALSE)
}

# NAICS cell of a BERD table -> code text: trailing '.0' of numeric cells dropped, en dashes -> '-', spaces
# squeezed. Company-size rows carry a dash only and return NA.
cs_rd_naics_code <- function(x) {
  x <- .cs_rd_clean(x)
  x <- sub("^([0-9]+)\\.0+$", "\\1", x)
  x <- gsub("\u2013|\u2014", "-", x)
  x[x %in% c("-", "--")] <- NA_character_
  x
}

# --- sheet layout ---------------------------------------------------------------------------------------

.cs_rd_header_row <- function(raw) {
  h <- which(.cs_rd_clean(raw[[2]]) %in% "NAICS code")
  if (!length(h)) stop("BERD sheet: no 'NAICS code' header in column B")
  h[1]
}

# Industry rows (exclude company-size rows): every row after the header with a NAICS cell, up to the first
# 'All companies' row (the size block starts there).
.cs_rd_industry_rows <- function(raw, hdr) {
  lab <- .cs_rd_clean(raw[[1]]); code <- cs_rd_naics_code(raw[[2]])
  idx <- seq.int(hdr + 1L, nrow(raw))
  stop_at <- idx[grepl("^All companies", lab[idx])]
  if (length(stop_at)) idx <- idx[idx < stop_at[1]]
  idx[!is.na(code[idx]) & !is.na(lab[idx])]
}

# Table title / unit lines (rows 1-3) for checks.
cs_rd_sheet_meta <- function(raw) {
  first <- .cs_rd_clean(raw[[1]][1:3])
  data.frame(table = first[1], title = first[2], unit_line = first[3], stringsAsFactors = FALSE)
}

# Column of the sub-column matching `sub_pattern` inside the header group matching `group_pattern`.
.cs_rd_group_col <- function(raw, hdr, group_pattern, sub_pattern) {
  top <- .cs_rd_clean(unlist(raw[hdr, ], use.names = FALSE))
  sub <- .cs_rd_clean(unlist(raw[hdr + 1L, ], use.names = FALSE))
  g <- which(grepl(group_pattern, top, ignore.case = TRUE))
  if (!length(g)) stop("BERD sheet: no header group matching '", group_pattern, "'")
  g <- g[1]
  starts <- which(!is.na(top))
  end <- c(starts[starts > g], length(top) + 1L)[1] - 1L
  j <- g - 1L + which(grepl(sub_pattern, sub[g:end], ignore.case = TRUE, perl = TRUE))
  if (length(j) != 1) stop("BERD sheet: group '", group_pattern, "' has ", length(j), " sub-columns matching '",
                           sub_pattern, "'")
  j
}

.cs_rd_tidy <- function(raw, rows, col, measure, year, half_unit) {
  p <- cs_rd_parse_cell(raw[[col]][rows], if (col < ncol(raw)) raw[[col + 1L]][rows] else NA_character_, half_unit)
  data.frame(industry_label = .cs_rd_clean(raw[[1]][rows]), naics_code = cs_rd_naics_code(raw[[2]][rows]),
             naics_cell = .cs_rd_clean(raw[[2]][rows]), row_order = rows, year = as.integer(year),
             measure = measure, p, stringsAsFactors = FALSE)
}

.cs_rd_check_unique <- function(t, what) {
  k <- paste(t$naics_code, t$year, t$measure)
  if (any(duplicated(k))) stop(what, ": duplicate NAICS rows ", paste(utils::head(unique(t$naics_code[duplicated(k)]), 5), collapse = ", "))
  t
}

# Multi-year table of domestic R&D performed (2024 release Table 58): years in every other column after the
# NAICS column, each followed by an unlabelled flag column. Returns one row per industry row x year.
cs_rd_parse_berd_multiyear <- function(raw, release_id = "nsf27300", table_id = 58L) {
  raw <- as.data.frame(raw, stringsAsFactors = FALSE)
  hdr <- .cs_rd_header_row(raw)
  hy <- suppressWarnings(as.numeric(.cs_rd_clean(unlist(raw[hdr, ], use.names = FALSE))))
  ycols <- which(!is.na(hy) & hy >= 1950 & hy <= 2100)
  if (!length(ycols)) stop("BERD multi-year table: no year columns")
  rows <- .cs_rd_industry_rows(raw, hdr)
  out <- do.call(rbind, lapply(ycols, function(j) .cs_rd_tidy(raw, rows, j, "rd_performed", hy[j], "less than $500,000")))
  out$release_id <- release_id; out$table_id <- as.integer(table_id)
  .cs_rd_check_unique(out, "BERD multi-year table")
}

# One-year total and R&D employment table: the domestic employees group (Total, R&D, percentage of R&D
# employees). Values in thousands (percentage in percent).
cs_rd_parse_berd_employment <- function(raw, survey_year, release_id, table_id) {
  raw <- as.data.frame(raw, stringsAsFactors = FALSE)
  hdr <- .cs_rd_header_row(raw)
  rows <- .cs_rd_industry_rows(raw, hdr)
  g <- "^Domestic employees"
  cols <- c(employees = .cs_rd_group_col(raw, hdr, g, "^Total$"),
            rd_employees = .cs_rd_group_col(raw, hdr, g, "^R&D$"),
            rd_employee_share = .cs_rd_group_col(raw, hdr, g, "%|percent"))
  half <- c(employees = "fewer than 500 employees", rd_employees = "fewer than 500 employees",
            rd_employee_share = "less than 0.05 percent")
  out <- do.call(rbind, lapply(names(cols), function(m) .cs_rd_tidy(raw, rows, cols[[m]], m, survey_year, half[[m]])))
  out$release_id <- release_id; out$table_id <- as.integer(table_id)
  .cs_rd_check_unique(out, paste("BERD employment table", release_id))
}

# One-year R&D cost table: domestic company-performed R&D per R&D employee (thousands of US dollars).
cs_rd_parse_berd_cost <- function(raw, survey_year, release_id, table_id) {
  raw <- as.data.frame(raw, stringsAsFactors = FALSE)
  hdr <- .cs_rd_header_row(raw)
  rows <- .cs_rd_industry_rows(raw, hdr)
  col <- .cs_rd_group_col(raw, hdr, "per R&D employee", "^Domestic$")
  out <- .cs_rd_tidy(raw, rows, col, "rd_per_rd_employee", survey_year, "less than $500")
  out$release_id <- release_id; out$table_id <- as.integer(table_id)
  .cs_rd_check_unique(out, paste("BERD cost table", release_id))
}

# Indicator, unit and price basis of each BERD measure (one unit string per indicator).
CS_RD_BERD_INDICATORS <- data.frame(
  measure = c("rd_performed", "employees", "rd_employees", "rd_employee_share", "rd_per_rd_employee"),
  indicator_id = paste0("berd.", c("domestic_rd_performed", "domestic_employees", "domestic_rd_employees",
                                   "rd_employee_share", "domestic_rd_per_rd_employee")),
  unit = c("USD millions", "thousand persons", "thousand persons", "percent", "USD thousands per R&D employee"),
  price_basis = c("nominal", "quantity", "quantity", "ratio", "nominal"),
  stringsAsFactors = FALSE)

# Tidy BERD rows -> schema observations (cs_make_observations from cs_schema.R).
cs_rd_berd_observations <- function(tidy, source_id = "nsf_berd", vintage, extraction_date = vintage) {
  m <- match(tidy$measure, CS_RD_BERD_INDICATORS$measure)
  if (anyNA(m)) stop("Unknown BERD measure: ", paste(unique(tidy$measure[is.na(m)]), collapse = ", "))
  ind <- CS_RD_BERD_INDICATORS[m, ]
  note <- paste0(tidy$release_id, " Table ", tidy$table_id, " row '", tidy$industry_label, "'")
  add <- function(a, b) ifelse(is.na(b), a, paste0(a, "; ", b))
  note <- add(note, tidy$cell_note)
  note <- add(note, cs_rd_berd_coverage_note(tidy$year))
  cs_make_observations(data.frame(
    indicator_id = ind$indicator_id, geo_id = "USA", geo_level = "country", classification_system = "NAICS",
    classification_version = paste0(cs_rd_berd_naics_basis(tidy$year),
                                     " (BERD industry rows; dominant business code for domestic R&D)"),
    classification_code = tidy$naics_code, period = as.character(tidy$year), period_type = "annual",
    value = tidy$value, unit = ind$unit, price_basis = ind$price_basis, status = tidy$status,
    source_id = source_id,
    source_series_id = sprintf("%s-tab%03d:%s:%s", tidy$release_id, tidy$table_id, tidy$naics_code, tidy$measure),
    vintage = vintage, extraction_date = extraction_date, evidence_type = "observed",
    quality_flag = tidy$quality_flag, quality_note = note, stringsAsFactors = FALSE))
}

# --- BEA NIPA Table 5.6.5 ---------------------------------------------------------------------------------

# BEA value cells: numbers with thousands separators; (D) withheld; (NA) and dashes not available.
cs_rd_bea_value <- function(x) {
  x <- trimws(as.character(x))
  num <- suppressWarnings(as.numeric(gsub(",", "", x)))
  st <- ifelse(!is.na(num), ifelse(num == 0, "zero", "reported"),
        ifelse(is.na(x) | !nzchar(x), "missing", ifelse(x == "(D)", "withheld_disclosure", "not_available")))
  data.frame(value = num, status = st, source_flag = ifelse(is.na(num), x, NA_character_), stringsAsFactors = FALSE)
}

# BEA API NIPA Results$Data for T50605 -> tidy lines of the R&D block: from the line 'Research and development'
# to the line before 'Entertainment, literary, and artistic originals' (software and entertainment originals
# are dropped; they stay in the raw file). Lines are identified by description, not line number. `role` marks
# the aggregate lines used for shares.
cs_rd_parse_bea_t50605 <- function(data) {
  d <- as.data.frame(data, stringsAsFactors = FALSE)
  need <- c("LineNumber", "LineDescription", "SeriesCode", "TimePeriod", "DataValue", "METRIC_NAME", "UNIT_MULT")
  miss <- setdiff(need, names(d))
  if (length(miss)) stop("T50605 data lacks ", paste(miss, collapse = ", "))
  d$LineNumber <- as.integer(d$LineNumber)
  lines <- unique(d[, c("LineNumber", "LineDescription")])
  lines <- lines[order(lines$LineNumber), ]
  a <- lines$LineNumber[lines$LineDescription == "Research and development"]
  b <- lines$LineNumber[grepl("^Entertainment, literary, and artistic originals", lines$LineDescription)]
  if (length(a) != 1 || length(b) != 1 || b <= a) stop("T50605: cannot locate the R&D block")
  d <- d[d$LineNumber >= a & d$LineNumber < b, ]
  if (!all(grepl("current dollars", d$METRIC_NAME, ignore.case = TRUE)) || !all(as.character(d$UNIT_MULT) == "6"))
    stop("T50605: expected current dollars in millions (UNIT_MULT 6)")
  v <- cs_rd_bea_value(d$DataValue)
  out <- data.frame(line_number = d$LineNumber, line_description = d$LineDescription, series_code = d$SeriesCode,
                    year = as.integer(d$TimePeriod), v, stringsAsFactors = FALSE)
  # roles: the first line called Manufacturing / Nonmanufacturing inside the block
  out$role <- ifelse(out$line_description == "Research and development", "rd_total",
              ifelse(out$line_description == "Business", "business",
              ifelse(out$line_description == "Manufacturing", "manufacturing",
              ifelse(out$line_description == "Nonmanufacturing", "nonmanufacturing",
              ifelse(out$line_description == "Nonprofit institutions serving households", "nonprofit",
              ifelse(grepl("^Motor vehicles", out$line_description), "motor_vehicles", "industry"))))))
  dup <- duplicated(out[, c("line_number", "year")])
  if (any(dup)) stop("T50605: duplicate line x year rows")
  out[order(out$line_number, out$year), ]
}

cs_rd_bea_observations <- function(tidy, source_id = "bea_nipa_rd_investment", vintage, extraction_date = vintage) {
  code <- paste0("T50605_line", tidy$line_number)
  cs_make_observations(data.frame(
    indicator_id = "bea_rd.rd_investment_current", geo_id = "USA", geo_level = "country",
    classification_system = "NONE", classification_version = "BEA NIPA Table 5.6.5 R&D-by-funder industry lines (NAICS basis); code = table line",
    classification_code = code, period = as.character(tidy$year), period_type = "annual", value = tidy$value,
    unit = "USD millions", price_basis = "nominal", status = tidy$status, source_id = source_id,
    source_series_id = paste0("T50605:line", tidy$line_number, ":", tidy$series_code),
    vintage = vintage, extraction_date = extraction_date, evidence_type = "observed",
    quality_flag = ifelse(is.na(tidy$value), "unknown", "good"),
    quality_note = paste0("line '", tidy$line_description, "'",
                          ifelse(is.na(tidy$source_flag), "", paste0("; BEA cell ", tidy$source_flag))),
    stringsAsFactors = FALSE))
}

# --- J5 measures --------------------------------------------------------------------------------------------

CS_RD_TOTAL_CODES <- c(all_industries = "21-23, 31-33, 42-81", manufacturing = "31-33", nonmanufacturing = "21-23, 42-81")
CS_RD_AUTOS <- "3361-63"
.cs_rd_has_value <- function(status) status %in% c("reported", "zero", "estimated_by_source")

# Share (percent) of `focal`'s value in each denominator row, by year. A share exists only when both values
# are published (reported, zero or estimated_by_source); share_status is estimated_by_source if either
# ingredient is. When the focal cell is a published range and the denominator a value, share_lo / share_hi
# give the range of the share (the share itself stays NA).
cs_rd_shares <- function(tidy, measure, focal = CS_RD_AUTOS, denominators = CS_RD_TOTAL_CODES[1:2]) {
  t <- tidy[tidy$measure == measure, ]
  f <- t[t$naics_code == focal, c("year", "value", "status", "range_lo", "range_hi", "release_id")]
  names(f) <- c("year", "focal_value", "focal_status", "focal_range_lo", "focal_range_hi", "release_id")
  out <- f
  for (nm in names(denominators)) {
    d <- t[t$naics_code == denominators[[nm]], c("year", "value", "status")]
    names(d) <- c("year", paste0(nm, "_value"), paste0(nm, "_status"))
    out <- merge(out, d, by = "year", all.x = TRUE)
    dv <- out[[paste0(nm, "_value")]]; ds <- out[[paste0(nm, "_status")]]
    ok <- .cs_rd_has_value(out$focal_status) & .cs_rd_has_value(ds) & !is.na(dv) & dv > 0
    sh <- ifelse(ok, 100 * out$focal_value / dv, NA_real_)
    out[[paste0("share_of_", nm)]] <- sh
    out[[paste0("share_of_", nm, "_status")]] <- ifelse(!ok, NA_character_,
      ifelse(out$focal_status == "estimated_by_source" | ds == "estimated_by_source", "estimated_by_source", "reported"))
    rng <- !is.na(out$focal_range_lo) & .cs_rd_has_value(ds) & !is.na(dv) & dv > 0
    out[[paste0("share_of_", nm, "_lo")]] <- ifelse(rng, 100 * out$focal_range_lo / dv, NA_real_)
    out[[paste0("share_of_", nm, "_hi")]] <- ifelse(rng, 100 * pmin(out$focal_range_hi, dv) / dv, NA_real_)
  }
  out$coverage_note <- cs_rd_berd_coverage_note(out$year)
  out[order(out$year), ]
}

# NAICS structure of BERD industry rows, from the code text and table order:
#   digits  the first run of digits in the code ('3361-63' -> 3361; 'other 336' -> 336)
#   parent  TRUE when the next row's first code is a longer code starting with this row's digits (the row has
#           published sub-rows in the table); 'other ...' rows and multi-sector totals are never parents
#   leaf    not a total row and not a parent: leaf rows do not overlap each other
#   manufacturing  first code in 31-33
cs_rd_berd_structure <- function(rows, totals = CS_RD_TOTAL_CODES) {
  rows <- rows[order(rows$row_order), c("naics_code", "industry_label", "row_order")]
  digits <- sub("^[^0-9]*([0-9]+).*$", "\\1", rows$naics_code)
  other <- grepl("^other ", rows$naics_code)
  total <- rows$naics_code %in% totals
  nxt <- c(digits[-1], NA)
  parent <- !other & !total & !is.na(nxt) & startsWith(nxt, digits) & nchar(nxt) > nchar(digits)
  mfg <- !total & substr(digits, 1, 2) %in% c("31", "32", "33")
  # parent_code: the nearest earlier non-total, non-'other' row whose digits are a shorter prefix of this row's
  # digits ('other X' rows also match a parent with equal digits). Rows with none hang under the manufacturing
  # or nonmanufacturing total; those two totals hang under the all-industries total.
  pc <- rep(NA_character_, nrow(rows))
  for (i in seq_len(nrow(rows))) {
    if (total[i]) {
      if (!rows$naics_code[i] %in% totals[["all_industries"]] && totals[["all_industries"]] %in% rows$naics_code)
        pc[i] <- totals[["all_industries"]]
      next
    }
    for (j in rev(seq_len(i - 1L))) {
      if (total[j] || other[j]) next
      if (startsWith(digits[i], digits[j]) && (nchar(digits[i]) > nchar(digits[j]) || other[i])) { pc[i] <- rows$naics_code[j]; break }
    }
    if (is.na(pc[i])) {
      tt <- if (mfg[i]) totals[["manufacturing"]] else totals[["nonmanufacturing"]]
      pc[i] <- if (tt %in% rows$naics_code) tt else if (totals[["all_industries"]] %in% rows$naics_code) totals[["all_industries"]] else NA_character_
    }
  }
  rows$naics_digits <- digits
  rows$parent_code <- pc
  rows$is_total <- total
  rows$is_parent <- parent
  rows$is_leaf <- !total & !parent
  rows$manufacturing <- mfg
  rows
}

# How many of the unpublished leaf rows could exceed `focal_value`, using the published arithmetic of the table.
# Each candidate (a withheld / not-available leaf, or a range leaf straddling the focal value) is grouped under
# its nearest ancestor with a published value. That ancestor's residual = its value - the published values (and
# range lower ends) of the rows directly published beneath it (rows whose nearest published ancestor it is).
# A candidate above the focal value needs more than focal_value (a range row: more than focal_value - range_lo)
# out of the residual, so at most the k candidates with the smallest needs fit. Rounding tolerance: half the
# table unit per published row in the sum. Returns the candidates with group, residual and the group capacity k.
.cs_rd_possible_above <- function(t, focal_value, focal) {
  hv <- .cs_rd_has_value(t$status) & !is.na(t$value)
  rng <- !hv & !is.na(t$range_lo)
  pub <- hv | rng
  par <- stats::setNames(t$parent_code, t$naics_code)
  anc <- function(code, ok) { p <- par[[code]]
    while (!is.na(p) && !(p %in% t$naics_code[ok])) p <- if (p %in% names(par)) par[[p]] else NA_character_
    p }
  # anchors (group heads) need a published value. The residual subtracts the rows directly beneath the anchor
  # that have a value, or a range when the range row is a leaf. A range row with sub-rows is not a frontier: its
  # published sub-rows are subtracted instead, and candidates under it share the anchor's whole residual.
  t$pub_anchor <- vapply(t$naics_code, anc, character(1), ok = hv)
  t$pub_frontier <- vapply(t$naics_code, anc, character(1), ok = hv | (rng & t$is_leaf))
  cand <- t$is_leaf & t$naics_code != focal & !hv & !(t$cell %in% "*") &
          (is.na(t$range_lo) | (t$range_lo <= focal_value & (is.na(t$range_hi) | t$range_hi > focal_value)))
  cd <- t[cand, ]
  if (!nrow(cd)) return(cbind(cd, need = numeric(0), residual = numeric(0), capacity = integer(0), capacity_mfg = integer(0)))
  cd$need <- ifelse(is.na(cd$range_lo), focal_value, focal_value - cd$range_lo)
  cd$residual <- NA_real_; cd$capacity <- NA_integer_; cd$capacity_mfg <- NA_integer_
  # k candidates fit if their needs sum below the residual, allowing half a unit of rounding for the anchor, each
  # published row beneath it, and the focal value itself once per candidate
  fit <- function(need, res, tol) { need <- sort(need); sum(cumsum(need) < res + tol + 0.5 * seq_along(need)) }
  for (a in unique(cd$pub_anchor)) {
    i <- which(cd$pub_anchor %in% a)
    if (is.na(a)) { cd$capacity[i] <- length(i); cd$capacity_mfg[i] <- sum(cd$manufacturing[i]); next }
    under <- t$pub_frontier %in% a & (hv | (rng & t$is_leaf))
    av <- t$value[t$naics_code == a]
    res <- av - sum(ifelse(hv[under], t$value[under], t$range_lo[under]))
    tol <- 0.5 * (sum(under) + 1)
    cd$residual[i] <- res
    cd$capacity[i] <- fit(cd$need[i], res, tol)
    cd$capacity_mfg[i] <- fit(cd$need[i][cd$manufacturing[i]], res, tol)
  }
  cd
}

# Plain sorted table of one published measure for one year (default: domestic R&D performed), with the rank of
# each leaf row among leaf rows with a value, and among manufacturing leaf rows. Parent and total rows are listed
# with their values but not ranked. For the focal row, rank bounds count rows that are certainly above it (a
# value or a range whose lower end exceeds it) and rows that may be above it (withheld, not available, or a range
# straddling it), the latter capped by what the published parent and total rows leave unexplained
# (.cs_rd_possible_above).
cs_rd_rank_table <- function(tidy, year, measure = "rd_performed", focal = CS_RD_AUTOS) {
  t <- tidy[tidy$measure == measure & tidy$year == year, ]
  s <- cs_rd_berd_structure(unique(t[, c("naics_code", "industry_label", "row_order")]))
  t <- merge(t, s[, c("naics_code", "naics_digits", "parent_code", "is_total", "is_parent", "is_leaf", "manufacturing")],
             by = "naics_code")
  hv <- .cs_rd_has_value(t$status) & !is.na(t$value)
  rk <- function(sel) { r <- rep(NA_integer_, nrow(t)); i <- which(sel & hv)
                        r[i] <- as.integer(rank(-t$value[i], ties.method = "min")); r }
  t$rank_among_leaf_rows <- rk(t$is_leaf)
  t$rank_among_manufacturing_leaf_rows <- rk(t$is_leaf & t$manufacturing)
  t$row_type <- ifelse(t$is_total, "total", ifelse(t$is_parent, "parent (has published sub-rows)", "leaf"))
  t <- t[order(-ifelse(hv, t$value, -Inf), t$row_order), ]
  f <- t[t$naics_code == focal, ]
  bounds <- NULL
  if (nrow(f) == 1 && .cs_rd_has_value(f$status)) {
    lf <- t[t$is_leaf & t$naics_code != focal, ]
    lhv <- .cs_rd_has_value(lf$status) & !is.na(lf$value)
    above <- (lhv & lf$value > f$value) | (!lhv & !is.na(lf$range_lo) & lf$range_lo > f$value)
    mf <- lf$manufacturing
    # rows that may be above: unpublished leaves, capped per group by the published parent residual
    cd <- .cs_rd_possible_above(t, f$value, focal)
    cd <- cd[cd$capacity > 0, ]
    grp <- unique(cd[, c("pub_anchor", "capacity", "capacity_mfg")])   # one row per anchor
    k <- grp$capacity
    desc <- vapply(seq_len(nrow(grp)), function(g) {
      codes <- cd$naics_code[cd$pub_anchor %in% grp$pub_anchor[g]]
      sprintf("at most %d of {%s} (under %s)", k[g], paste(codes, collapse = "; "), grp$pub_anchor[g]) },
      character(1))
    bounds <- data.frame(year = year, measure = measure, focal = focal, focal_value = f$value,
      leaf_rows = nrow(lf) + 1L, leaf_rows_with_value = sum(lhv) + 1L,
      rank_best = 1L + sum(above), rank_worst = 1L + sum(above) + sum(k),
      rows_possibly_above = paste(desc, collapse = "; "),
      mfg_leaf_rows = sum(mf) + 1L, mfg_rank_best = 1L + sum(above & mf),
      mfg_rank_worst = 1L + sum(above & mf) + sum(grp$capacity_mfg),
      stringsAsFactors = FALSE)
  }
  keep <- c("year", "naics_code", "industry_label", "row_type", "manufacturing", "measure", "value", "status",
            "range_lo", "range_hi", "rank_among_leaf_rows", "rank_among_manufacturing_leaf_rows", "release_id",
            "table_id", "cell_note")
  rownames(t) <- NULL
  list(table = t[, keep], focal_rank = bounds)
}

# Wide R&D intensity table for selected rows and all survey years: domestic employees, R&D employees, the
# published percentage of domestic employees in R&D (= R&D employees per 100 employees) and company-performed
# R&D per R&D employee, each with its status. Rows absent from a year's table come out NA with status 'missing'.
cs_rd_intensity <- function(tidy, codes) {
  ms <- c("employees", "rd_employees", "rd_employee_share", "rd_per_rd_employee")
  t <- tidy[tidy$measure %in% ms & tidy$naics_code %in% codes, ]
  grid <- expand.grid(naics_code = codes, year = sort(unique(tidy$year[tidy$measure %in% ms])), stringsAsFactors = FALSE)
  for (m in ms) {
    x <- t[t$measure == m, c("naics_code", "year", "value", "status")]
    names(x)[3:4] <- c(m, paste0(m, "_status"))
    grid <- merge(grid, x, by = c("naics_code", "year"), all.x = TRUE)
    grid[[paste0(m, "_status")]][is.na(grid[[paste0(m, "_status")]])] <- "missing"
  }
  lab <- t[order(-t$year), c("naics_code", "industry_label", "year", "release_id")]
  grid$industry_label <- lab$industry_label[match(grid$naics_code, lab$naics_code)]
  rel <- unique(tidy[tidy$measure %in% ms, c("year", "release_id")])
  grid$release_id <- rel$release_id[match(grid$year, rel$year)]
  grid$coverage_note <- cs_rd_berd_coverage_note(grid$year)
  grid[order(match(grid$naics_code, codes), grid$year),
       c("naics_code", "industry_label", "year", "release_id", ms, paste0(ms, "_status"), "coverage_note")]
}

# BEA motor-vehicle R&D investment and its share of business, manufacturing and all R&D investment, by year.
cs_rd_bea_shares <- function(tidy) {
  w <- function(role) { x <- tidy[tidy$role == role, c("year", "value", "status")]
                        if (anyDuplicated(x$year)) stop("T50605: several lines with role ", role); x }
  mv <- w("motor_vehicles"); names(mv) <- c("year", "mv_value", "mv_status")
  for (r in c("business", "manufacturing", "rd_total")) {
    d <- w(r); names(d) <- c("year", paste0(r, "_value"), paste0(r, "_status"))
    mv <- merge(mv, d, by = "year", all.x = TRUE)
    ok <- .cs_rd_has_value(mv$mv_status) & .cs_rd_has_value(mv[[paste0(r, "_status")]]) & mv[[paste0(r, "_value")]] > 0
    ok[is.na(ok)] <- FALSE
    mv[[paste0("mv_share_of_", r)]] <- ifelse(ok, 100 * mv$mv_value / mv[[paste0(r, "_value")]], NA_real_)
  }
  mv[order(mv$year), ]
}
