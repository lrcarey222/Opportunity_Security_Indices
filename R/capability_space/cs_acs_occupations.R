# Industrial Capability Space: ACS PUMS industry x occupation matrix (source acs_pums_ind_occ).
# Pure helpers (no IO). The fetcher is scripts/capability_space/fetch_acs_occupations.R.
#
# Conventions (documented in config/capability_space/sources/acs_pums_ind_occ.yml):
#   - One observation per ACS industry (INDP) x ACS occupation (OCCP) x year. classification_system is
#     ACS_IND, classification_code is '<INDP>x<OCCP>' (both 4-digit, zero padded, native codes of that
#     year), and classification_version is 'IND<ver>xOCC<ver>' (e.g. 'IND2017xOCC2018'). Industry totals
#     across all occupations use '<INDP>xALL'.
#   - Codes are never recoded across the 2010/2012/2018 (OCC) or 2007/2012/2017/2022 (IND) revisions.

# Code-set versions in the ACS 1-year PUMS by survey year, the education code for a bachelor's degree,
# and the income adjustment variable. Verified against api.census.gov/data/<y>/acs/acs1/pums/variables.
cs_acs_occupations_versions <- function(year) {
  year <- as.integer(year)
  ind <- if (year <= 2007) "2002" else if (year <= 2012) "2007" else if (year <= 2017) "2012" else if (year <= 2022) "2017" else "2022"
  occ <- if (year <= 2009) "2002" else if (year <= 2011) "2010" else if (year <= 2017) "2012" else "2018"
  list(year = year, ind_version = ind, occ_version = occ,
       schl_bachelor_min = if (year <= 2007) 13L else 21L,   # 2005-07: 13 = bachelor's; 2008+: 21 = bachelor's
       adj_var = if (year <= 2007) "ADJUST" else "ADJINC",
       naics_version = c("2002" = "2002", "2007" = "2007", "2012" = "2012", "2017" = "2017", "2022" = "2022")[[ind]],
       soc_version = c("2002" = "2000", "2010" = "2010", "2012" = "2010", "2018" = "2018")[[occ]])
}

cs_acs_occupations_pad <- function(x) {
  x <- trimws(as.character(x))
  ifelse(grepl("^[0-9]+$", x), formatC(suppressWarnings(as.integer(x)), width = 4, flag = "0"), x)
}

# Census API JSON (already parsed to a character matrix whose first row is the header) -> data.frame.
# Predicate variables are echoed as extra columns with duplicate names; only the first copy is kept.
cs_acs_occupations_api_frame <- function(m) {
  if (is.null(m) || length(m) == 0) return(data.frame())
  m <- as.matrix(m)
  if (nrow(m) < 2) return(data.frame())
  hdr <- m[1, ]
  keep <- !duplicated(hdr)
  d <- as.data.frame(m[-1, keep, drop = FALSE], stringsAsFactors = FALSE)
  names(d) <- hdr[keep]
  d
}

# Clean person records for one year: numeric types, employed only (ESR 1,2,4,5), padded codes,
# wage in survey-year dollars (WAGP x ADJINC), bachelor's+ flag.
cs_acs_occupations_clean <- function(d, year) {
  v <- cs_acs_occupations_versions(year)
  if (!nrow(d)) return(d)
  num <- function(x) suppressWarnings(as.numeric(x))
  out <- data.frame(year = v$year, indp = cs_acs_occupations_pad(d$INDP), occp = cs_acs_occupations_pad(d$OCCP),
                    pwgtp = num(d$PWGTP), esr = num(d$ESR), stringsAsFactors = FALSE)
  out$schl <- if ("SCHL" %in% names(d)) num(d$SCHL) else NA_real_
  out$wkhp <- if ("WKHP" %in% names(d)) num(d$WKHP) else NA_real_
  # The API returns the adjustment factor with implied decimals in some years (1019518) and as a decimal
  # in others (1.019518).
  adj <- if (v$adj_var %in% names(d)) num(d[[v$adj_var]]) else NA_real_
  adj <- ifelse(!is.na(adj) & adj > 100, adj / 1e6, adj)
  out$wage <- if ("WAGP" %in% names(d)) num(d$WAGP) * adj else NA_real_
  out$cow <- if ("COW" %in% names(d)) num(d$COW) else NA_real_
  for (k in c("SERIALNO", "SPORDER")) if (k %in% names(d)) out[[tolower(k)]] <- d[[k]]
  out$bachelor_plus <- ifelse(is.na(out$schl) | out$schl <= 0, NA, out$schl >= v$schl_bachelor_min)
  out[out$esr %in% c(1, 2, 4, 5) & !is.na(out$pwgtp), , drop = FALSE]
}

# Weighted median (lower weighted median: first value where the cumulative weight reaches half).
cs_acs_occupations_wmedian <- function(x, w) {
  ok <- !is.na(x) & !is.na(w) & w > 0
  x <- x[ok]; w <- w[ok]
  if (!length(x)) return(NA_real_)
  o <- order(x); x <- x[o]; w <- cumsum(w[o])
  x[which(w >= w[length(w)] / 2)[1]]
}

# Aggregate employed person records to INDP x OCCP cells plus an INDP total ('ALL').
# `rep` (optional) is a data.frame with serialno, sporder and PWGTP1..PWGTP80 for the same persons; when
# given, the standard error of weighted employment uses the ACS successive-difference replication formula
# SE = sqrt(4/80 * sum_r (X_r - X)^2).
cs_acs_occupations_aggregate <- function(micro, rep = NULL, min_n = 30) {
  dt <- data.table::as.data.table(micro)
  if (!nrow(dt)) return(data.frame())
  tot <- data.table::copy(dt); tot$occp <- "ALL"
  dt <- rbind(dt, tot, fill = TRUE)
  agg <- dt[, list(
    employment = sum(pwgtp),
    sample_n = .N,
    hours_n = sum(!is.na(wkhp) & wkhp > 0),
    mean_usual_hours = if (any(!is.na(wkhp) & wkhp > 0)) stats::weighted.mean(wkhp[!is.na(wkhp) & wkhp > 0], pwgtp[!is.na(wkhp) & wkhp > 0]) else NA_real_,
    educ_n = sum(!is.na(bachelor_plus)),
    share_bachelor_plus = if (any(!is.na(bachelor_plus))) sum(pwgtp[bachelor_plus %in% TRUE]) / sum(pwgtp[!is.na(bachelor_plus)]) else NA_real_,
    wage_n = sum(!is.na(wage) & wage > 0),
    median_wage = cs_acs_occupations_wmedian(wage[!is.na(wage) & wage > 0], pwgtp[!is.na(wage) & wage > 0])
  ), by = c("year", "indp", "occp")]
  agg$median_wage[agg$wage_n < min_n] <- NA_real_
  agg$employment_se <- NA_real_
  if (!is.null(rep) && nrow(rep)) {
    rcols <- paste0("PWGTP", 1:80)
    r <- data.table::as.data.table(rep)
    for (k in rcols) data.table::set(r, j = k, value = suppressWarnings(as.numeric(r[[k]])))
    j <- merge(data.table::as.data.table(micro)[, c("year", "indp", "occp", "pwgtp", "serialno", "sporder"), with = FALSE],
               r[, c("serialno", "sporder", rcols), with = FALSE], by = c("serialno", "sporder"))
    jt <- data.table::copy(j); jt$occp <- "ALL"
    j <- rbind(j, jt)
    s <- j[, lapply(.SD, sum), by = c("year", "indp", "occp"), .SDcols = c("pwgtp", rcols)]
    dev <- as.matrix(s[, rcols, with = FALSE]) - s$pwgtp
    s$employment_se <- sqrt(4 / 80 * rowSums(dev^2))
    m <- match(paste(agg$year, agg$indp, agg$occp), paste(s$year, s$indp, s$occp))
    agg$employment_se <- s$employment_se[m]
  }
  as.data.frame(agg)
}

# --- Census code lists -> concordances -----------------------------------------------------------------

# Locate the 4-digit Census code column in a code-list sheet (character matrix of all cells).
cs_acs_occupations_code_col <- function(m) {
  hits <- colSums(matrix(grepl("^[0-9]{4}$", trimws(m)), nrow(m)), na.rm = TRUE)
  which.max(hits)
}

# Parse one NAICS cell of a Census industry code list ("3325, 3326, 3329 exc. 332992, 332993",
# "Part of 31, 32, 33", "Pts. 2211, 2212", "922, pt. 92115") into tokens with a mapping quality:
# exact = sole whole NAICS code; partial = whole NAICS code in a multi-code ACS aggregate, or a NAICS code
# minus listed exceptions; ambiguous = an unspecified part of a NAICS code ("Part of", "pt.", "Pts.").
cs_acs_occupations_parse_naics <- function(txt) {
  empty <- data.frame(naics = character(), mapping_quality = character(), note = character(), stringsAsFactors = FALSE)
  if (is.na(txt) || !nzchar(trimws(txt)) || grepl("^\\s*none\\s*$", txt, ignore.case = TRUE)) return(empty)
  t <- gsub("\\s+", " ", trimws(txt))
  parts <- strsplit(t, "\\s*exc\\.?\\s*", perl = TRUE)[[1]]
  inc <- parts[1]
  exc <- if (length(parts) > 1) regmatches(parts[2], gregexpr("[0-9]{2,6}", parts[2]))[[1]] else character()
  all_part <- grepl("^(part of|pts?\\.)", inc, ignore.case = TRUE)
  inc <- sub("^(part of|pts?\\.)\\s*", "", inc, ignore.case = TRUE)
  toks <- trimws(unlist(strsplit(inc, ",|\\band\\b")))
  toks <- toks[nzchar(toks)]
  pt <- grepl("^pts?\\.", toks, ignore.case = TRUE)
  toks <- trimws(sub("^pts?\\.\\s*", "", toks, ignore.case = TRUE))
  ok <- grepl("^[0-9]{2,6}[A-Z]?$", toks)
  toks <- toks[ok]; pt <- pt[ok]
  if (!length(toks)) return(empty)
  q <- ifelse(all_part | pt, "ambiguous", if (length(toks) == 1) "exact" else "partial")
  note <- ifelse(all_part | pt, "ACS code covers an unspecified part of this NAICS code",
                 if (length(toks) == 1) NA_character_ else "ACS code aggregates several NAICS codes")
  q[grepl("[A-Z]$", toks)] <- "ambiguous"
  owners <- vapply(exc, function(e) {
    o <- which(startsWith(e, toks))
    if (length(o)) o[which.max(nchar(toks[o]))] else length(toks)
  }, integer(1))
  for (o in unique(owners)) {
    if (q[o] == "exact") q[o] <- "partial"
    ex <- paste0("excludes NAICS ", paste(exc[owners == o], collapse = ", "))
    note[o] <- if (is.na(note[o])) ex else paste0(note[o], "; ", ex)
  }
  data.frame(naics = toks, mapping_quality = q, note = note, stringsAsFactors = FALSE)
}

# Longest non-code text in each row = label.
cs_acs_occupations_row_label <- function(m, exclude_cols) {
  mm <- m; mm[, exclude_cols] <- NA
  apply(mm, 1, function(r) { r <- r[!is.na(r) & !grepl("^[0-9 ,.-]*$", r)]; if (length(r)) r[which.max(nchar(r))] else NA_character_ })
}

# Census industry code list sheet (character matrix) -> long ACS_IND -> NAICS concordance in the
# schema 'concordances' layout (plus from_label and naics_text). The NAICS column is the one right after
# the code column in every list from 2002 to 2023.
cs_acs_occupations_ind_concordance <- function(m, ind_version, naics_version, source_id, source_file) {
  m <- as.matrix(m)
  cc <- cs_acs_occupations_code_col(m)
  rows <- which(grepl("^[0-9]{4}$", trimws(m[, cc])))
  lab <- cs_acs_occupations_row_label(m[rows, , drop = FALSE], c(cc, cc + 1))
  out <- lapply(seq_along(rows), function(i) {
    r <- rows[i]
    p <- cs_acs_occupations_parse_naics(m[r, cc + 1])
    if (!nrow(p)) p <- data.frame(naics = "none", mapping_quality = "ambiguous", note = "no NAICS equivalent listed", stringsAsFactors = FALSE)
    data.frame(from_code = unname(trimws(m[r, cc])), from_label = unname(trimws(lab[i])), naics_text = unname(m[r, cc + 1]), p, stringsAsFactors = FALSE, row.names = NULL)
  })
  d <- unique(do.call(rbind, out))
  d <- d[!duplicated(d[, c("from_code", "naics")]), ]
  data.frame(
    concordance_id = sprintf("ACS_IND%s:%s>NAICS%s:%s", ind_version, d$from_code, naics_version, d$naics),
    from_system = "ACS_IND", from_version = ind_version, from_code = d$from_code,
    to_system = "NAICS", to_version = naics_version, to_code = d$naics,
    mapping_quality = d$mapping_quality, weight = NA_real_,
    method = sprintf("Census Bureau industry code list (%s), NAICS column parsed token by token", source_file),
    source_id = source_id, note = d$note, from_label = d$from_label, naics_text = d$naics_text,
    stringsAsFactors = FALSE)
}

# Census occupation code list sheet -> ACS_OCC -> SOC concordance. SOC codes containing 'X' are SOC
# groups that the Census code aggregates (partial); a full 6-digit SOC code is exact.
cs_acs_occupations_occ_concordance <- function(m, occ_version, soc_version, source_id, source_file) {
  m <- as.matrix(m)
  cc <- cs_acs_occupations_code_col(m)
  soc_re <- "^[0-9]{2}-[0-9XY]{4}$"
  soc_hits <- colSums(matrix(grepl(soc_re, trimws(m)), nrow(m)), na.rm = TRUE)
  sc <- which.max(soc_hits)
  rows <- which(grepl("^[0-9]{4}$", trimws(m[, cc])) & grepl(soc_re, trimws(m[, sc])))
  lab <- cs_acs_occupations_row_label(m[rows, , drop = FALSE], c(cc, sc))
  d <- data.frame(from_code = unname(trimws(m[rows, cc])), soc = unname(trimws(m[rows, sc])),
                  from_label = unname(trimws(lab)), stringsAsFactors = FALSE)
  # 2018 list: a PUMS code that combines several Census codes ('17-21YY' / '17-21XX') is followed by a
  # 'Combines:' block of rows with an empty code cell, the component SOC, and '<census code> - <label>'.
  # The component rows belong to the preceding PUMS code; they replace its pseudo-SOC.
  empty_code <- is.na(m[, cc]) | !nzchar(trimws(m[, cc]))
  is_parent <- grepl("^[0-9]{4}$", trimws(m[, cc]))
  last_parent <- cummax(ifelse(is_parent, seq_len(nrow(m)), 0L))
  crow <- which(empty_code & grepl(soc_re, trimws(m[, sc])) & last_parent > 0)
  crow <- crow[!grepl("Y", trimws(m[crow, sc]))]
  if (length(crow)) {
    comp <- data.frame(from_code = unname(trimws(m[last_parent[crow], cc])), soc = unname(trimws(m[crow, sc])),
                       from_label = NA_character_, stringsAsFactors = FALSE)
    comp$from_label <- d$from_label[match(comp$from_code, d$from_code)]
    d <- rbind(d[!d$from_code %in% comp$from_code, ], comp)
  }
  d <- d[!duplicated(d[, c("from_code", "soc")]), ]
  multi <- d$from_code %in% d$from_code[duplicated(d$from_code)]
  q <- ifelse(grepl("[XY]", d$soc) | multi, "partial", "exact")
  data.frame(
    concordance_id = sprintf("ACS_OCC%s:%s>SOC%s:%s", occ_version, d$from_code, soc_version, d$soc),
    from_system = "ACS_OCC", from_version = occ_version, from_code = d$from_code,
    to_system = "SOC", to_version = soc_version, to_code = d$soc,
    mapping_quality = q, weight = NA_real_,
    method = sprintf("Census Bureau occupation code list (%s), SOC column as published", source_file),
    source_id = source_id,
    note = ifelse(multi, "PUMS code combines several SOC occupations (Census 'Combines:' block or repeated code)",
                  ifelse(grepl("X", d$soc), "SOC code with X: Census code aggregates several detailed SOC occupations", NA_character_)),
    from_label = d$from_label, stringsAsFactors = FALSE)
}

# Census API variable metadata (variables/<VAR>.json, parsed) -> code/label table.
cs_acs_occupations_code_labels <- function(j, year, variable) {
  it <- j$values$item
  if (is.null(it) || !length(it)) return(data.frame())
  data.frame(year = as.integer(year), variable = variable, api_code = names(it),
             code = cs_acs_occupations_pad(names(it)), label = unname(unlist(it)), stringsAsFactors = FALSE)
}

# INDP codes to request in one year: all manufacturing codes (1070-3990) plus listed comparators that
# exist in that year's code set. Returns the API spelling (padding as the API lists it).
cs_acs_occupations_select_indp <- function(labels, comparators = character()) {
  num <- suppressWarnings(as.integer(labels$code))
  keep <- (!is.na(num) & num >= 1070 & num <= 3990) | labels$code %in% comparators
  labels[keep & !is.na(num), , drop = FALSE]
}

# --- observations -------------------------------------------------------------------------------------

CS_ACS_OCC_INDICATORS <- c(
  employment = "acs_indocc.employment", sample_n = "acs_indocc.sample_n",
  mean_usual_hours = "acs_indocc.mean_usual_hours", share_bachelor_plus = "acs_indocc.share_bachelor_plus",
  median_wage = "acs_indocc.median_wage")

# Cells (from cs_acs_occupations_aggregate, plus ind_version/occ_version columns) -> long observations.
cs_acs_occupations_observations <- function(cells, source_id, vintage, extraction_date, min_n = 30) {
  if (!nrow(cells)) return(cs_make_observations(data.frame(indicator_id = character(), geo_id = character(), period = character(), value = numeric(), unit = character())))
  base <- data.frame(
    geo_id = "USA", geo_level = "country", classification_system = "ACS_IND",
    classification_version = sprintf("IND%sxOCC%s", cells$ind_version, cells$occ_version),
    classification_code = paste0(cells$indp, "x", cells$occp),
    period = as.character(cells$year), period_type = "annual",
    source_series_id = sprintf("ACS 1-year PUMS %s via api.census.gov; INDP=%s; OCCP=%s; ESR in 1,2,4,5",
                               cells$year, cells$indp, cells$occp),
    stringsAsFactors = FALSE)
  small <- cells$sample_n < min_n
  nnote <- sprintf("unweighted n = %d", cells$sample_n)
  se_note <- ifelse(is.na(cells$employment_se), "replicate-weight SE not computed for this year", "SE from 80 replicate weights (SDR)")
  mk <- function(ind, value, unit, price, status = NA_character_, flag, note, unc = NA_real_, unc_type = NA_character_) {
    d <- base
    d$indicator_id <- ind; d$value <- value; d$unit <- unit; d$price_basis <- price
    d$status <- status; d$quality_flag <- flag; d$quality_note <- note
    d$uncertainty <- unc; d$uncertainty_type <- unc_type
    d
  }
  flag_n <- function(n) ifelse(n < min_n, "caution", "good")
  out <- list(
    mk(CS_ACS_OCC_INDICATORS[["employment"]], cells$employment, "persons", "quantity",
       flag = flag_n(cells$sample_n), note = paste0(nnote, "; ", se_note),
       unc = cells$employment_se, unc_type = ifelse(is.na(cells$employment_se), NA_character_, "standard_error")),
    mk(CS_ACS_OCC_INDICATORS[["sample_n"]], cells$sample_n, "count of sample person records", "quantity",
       flag = "good", note = NA_character_),
    mk(CS_ACS_OCC_INDICATORS[["mean_usual_hours"]], cells$mean_usual_hours, "hours per week", "quantity",
       status = ifelse(is.na(cells$mean_usual_hours), "not_available", NA_character_),
       flag = flag_n(cells$hours_n), note = sprintf("unweighted n with hours = %d; uncertainty not computed", cells$hours_n)),
    mk(CS_ACS_OCC_INDICATORS[["share_bachelor_plus"]], cells$share_bachelor_plus, "share (0-1)", "ratio",
       status = ifelse(is.na(cells$share_bachelor_plus), "not_available", NA_character_),
       flag = flag_n(cells$educ_n), note = sprintf("unweighted n with education = %d; uncertainty not computed", cells$educ_n)),
    mk(CS_ACS_OCC_INDICATORS[["median_wage"]], cells$median_wage, "USD per year", "nominal",
       status = ifelse(is.na(cells$median_wage), ifelse(cells$wage_n > 0 & cells$wage_n < min_n, "suppressed", "not_available"), NA_character_),
       flag = ifelse(cells$wage_n < min_n, "caution", "good"),
       note = ifelse(cells$wage_n > 0 & cells$wage_n < min_n,
                     sprintf("suppressed by OSI: %d wage earners (< %d); survey-year dollars (ADJINC applied)", cells$wage_n, min_n),
                     sprintf("unweighted n wage earners = %d; survey-year dollars (ADJINC applied); uncertainty not computed", cells$wage_n)))
  )
  obs <- do.call(rbind, out)
  obs$source_id <- source_id; obs$vintage <- vintage; obs$extraction_date <- extraction_date
  obs$evidence_type <- "derived"
  cs_make_observations(obs)
}
