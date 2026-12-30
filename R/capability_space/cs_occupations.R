# Industrial Capability Space: occupations workstream (O*NET database + BLS OEWS industry-specific
# estimates). Pure functions only: parsing, normalising and observation building. All IO lives in
# scripts/capability_space/fetch_occupations.R.
#
# Conventions
#   - O*NET occupations keep their O*NET-SOC 2019 codes ('17-2141.00', '17-2141.02'); content-model
#     elements keep their element ids ('2.C.1.a'). In observations the occupation is the classification
#     (system ONET_SOC) and the element id is source_series_id, so one indicator (e.g.
#     onet.knowledge_importance) covers every element. Because the shared observation id hashes
#     classification_code but not source_series_id, observation ids here are built from
#     '<onetsoc_code>|<element_id>' (cs_occupations_obs_id()).
#   - OEWS cells keep NAICS (OEWS industry code, 6 characters) and SOC 2018 codes. The occupation is the
#     classification (system SOC); the industry is carried in source_series_id (the BLS series id) and in
#     quality_note; observation ids hash '<soc>|<oews industry>'.

# ---- generic helpers ---------------------------------------------------------------------------------

# O*NET writes 'n/a' for not-applicable numeric cells.
cs_occupations_num <- function(x) {
  x <- trimws(as.character(x))
  x[x %in% c("n/a", "NA", "", "-")] <- NA
  suppressWarnings(as.numeric(x))
}

# Map O*NET 'Y'/'N'/'n/a' flags to logical (NA when not applicable).
cs_occupations_flag <- function(x) {
  x <- trimws(as.character(x))
  out <- rep(NA, length(x))
  out[x == "Y"] <- TRUE
  out[x == "N"] <- FALSE
  out
}

# 'MM/YYYY' -> 'YYYY' (character).
cs_occupations_date_year <- function(x) {
  y <- sub("^[0-9]{1,2}/([0-9]{4})$", "\\1", trimws(as.character(x)))
  y[!grepl("^[0-9]{4}$", y)] <- NA
  y
}

cs_occupations_obs_id <- function(source_id, indicator_id, geo_id, key, period) {
  cs_observation_id(source_id, indicator_id, geo_id, key, NA, period)
}

# ---- O*NET -------------------------------------------------------------------------------------------

# Standard column names for O*NET rating files (Knowledge, Essential/Transferable Skills, Abilities,
# Work Activities, Education, Training and Experience, Task Ratings, Work Styles, Work Context).
CS_ONET_RENAME <- c(
  "O*NET-SOC Code" = "onetsoc_code", "Element ID" = "element_id", "Element Name" = "element_name",
  "Scale ID" = "scale_id", "Category" = "category", "Data Value" = "data_value", "N" = "n",
  "Standard Error" = "se", "Lower CI Bound" = "lower_ci", "Upper CI Bound" = "upper_ci",
  "Recommend Suppress" = "recommend_suppress", "Not Relevant" = "not_relevant", "Date" = "date",
  "Domain Source" = "domain_source", "Task ID" = "task_id", "Task" = "task", "Task Type" = "task_type",
  "Incumbents Responding" = "incumbents_responding", "Title" = "title", "Description" = "description",
  "Job Zone" = "job_zone", "Workplace Example" = "workplace_example", "Hot Technology" = "hot_technology",
  "In Demand" = "in_demand", "Commodity Code" = "commodity_code", "Commodity Title" = "commodity_title",
  "Scale Name" = "scale_name", "Minimum" = "minimum", "Maximum" = "maximum",
  "Category Description" = "category_description"
)

# Rename O*NET columns to snake_case (unknown columns: lower-cased, non-alphanumerics to '_').
cs_occupations_rename <- function(df) {
  nm <- names(df)
  hit <- nm %in% names(CS_ONET_RENAME)
  nm[hit] <- CS_ONET_RENAME[nm[hit]]
  nm[!hit] <- gsub("[^a-z0-9]+", "_", tolower(nm[!hit]))
  names(df) <- nm
  df
}

# Normalise one O*NET rating file to the long rating layout. `domain` names the file (e.g. 'knowledge').
# Output columns: onetsoc_code, element_id, element_name, scale_id, category, data_value, n, se, lower_ci,
# upper_ci, recommend_suppress, not_relevant, date, domain_source, domain. Missing columns are NA.
cs_occupations_normalize_ratings <- function(df, domain) {
  df <- cs_occupations_rename(as.data.frame(df, stringsAsFactors = FALSE, check.names = FALSE))
  if ("task_id" %in% names(df) && !"element_id" %in% names(df)) df$element_id <- as.character(df$task_id)
  keep <- c("onetsoc_code", "element_id", "element_name", "scale_id", "category", "data_value", "n", "se",
            "lower_ci", "upper_ci", "recommend_suppress", "not_relevant", "date", "domain_source")
  for (k in setdiff(keep, names(df))) df[[k]] <- NA
  out <- df[, keep]
  for (k in c("onetsoc_code", "element_id", "element_name", "scale_id", "category", "date", "domain_source"))
    out[[k]] <- as.character(out[[k]])
  for (k in c("data_value", "n", "se", "lower_ci", "upper_ci")) out[[k]] <- cs_occupations_num(out[[k]])
  out$recommend_suppress <- cs_occupations_flag(out$recommend_suppress)
  out$not_relevant <- cs_occupations_flag(out$not_relevant)
  out$domain <- domain
  out
}

# O*NET-SOC 2019 -> SOC 2018 concordance. Drops the '.xx' suffix. The '.00' code is the SOC detailed
# occupation itself; '.01'-'.99' are O*NET-specific occupations nested in that SOC code (many-to-one).
# Returns: onetsoc_code, onetsoc_title, soc2018_code, is_soc_base (.00), n_onet_in_soc, many_to_one,
# mapping_quality (exact when the SOC code has a single O*NET occupation, partial otherwise).
cs_occupations_onet_soc_concordance <- function(occ) {
  occ <- cs_occupations_rename(as.data.frame(occ, stringsAsFactors = FALSE, check.names = FALSE))
  code <- as.character(occ$onetsoc_code)
  soc <- sub("\\.[0-9]{2}$", "", code)
  n <- as.integer(table(soc)[soc])
  data.frame(
    onetsoc_code = code, onetsoc_title = as.character(occ$title), soc2018_code = soc,
    is_soc_base = grepl("\\.00$", code), n_onet_in_soc = n, many_to_one = n > 1,
    mapping_quality = ifelse(n > 1, "partial", "exact"),
    stringsAsFactors = FALSE
  )
}

# Indicator id for an O*NET rating domain and scale.
cs_occupations_onet_indicator <- function(domain, scale_id) {
  sc <- c(IM = "importance", LV = "level")[scale_id]
  ifelse(is.na(sc), NA_character_, paste0("onet.", domain, "_", sc))
}

# Build observations from normalised IM/LV ratings (any of the rating domains). One row per occupation x
# element x scale. period = year of O*NET's data-collection date (point_in_time); release goes in
# quality_note. recommend_suppress = Y -> quality 'poor'; not_relevant = Y -> 'caution'.
cs_occupations_onet_observations <- function(ratings, release, vintage, extraction_date,
                                             source_id = "onet_db") {
  r <- ratings[ratings$scale_id %in% c("IM", "LV"), , drop = FALSE]
  if (!nrow(r)) return(cs_make_observations(data.frame(indicator_id = character(), geo_id = character(),
                                                       period = character(), value = numeric(), unit = character())))
  ind <- cs_occupations_onet_indicator(r$domain, r$scale_id)
  per <- cs_occupations_date_year(r$date)
  unit <- ifelse(r$scale_id == "IM", "scale score (importance, 1-5)", "scale score (level, 0-7)")
  qf <- ifelse(isTRUE_vec(r$recommend_suppress), "poor", ifelse(isTRUE_vec(r$not_relevant), "caution", "good"))
  note <- paste0(release, "; ", r$element_name, "; data date ", r$date, "; domain source ", r$domain_source,
                 "; n=", ifelse(is.na(r$n), "NA", r$n),
                 ifelse(isTRUE_vec(r$recommend_suppress), "; O*NET recommends suppression", ""),
                 ifelse(isTRUE_vec(r$not_relevant), "; element rated not relevant", ""))
  df <- data.frame(
    observation_id = cs_occupations_obs_id(source_id, ind, "USA", paste0(r$onetsoc_code, "|", r$element_id), per),
    indicator_id = ind, geo_id = "USA", geo_level = "country",
    classification_system = "ONET_SOC", classification_version = "O*NET-SOC 2019",
    classification_code = r$onetsoc_code, period = per, period_type = "point_in_time",
    value = r$data_value, unit = unit, price_basis = "not_applicable",
    uncertainty = r$se, uncertainty_type = ifelse(is.na(r$se), NA, "standard_error"),
    source_id = source_id, source_series_id = r$element_id, vintage = vintage,
    extraction_date = extraction_date, evidence_type = "observed", quality_flag = qf, quality_note = note,
    stringsAsFactors = FALSE
  )
  cs_make_observations(df)
}

isTRUE_vec <- function(x) !is.na(x) & x

# Job zone (1-5) per occupation as observations.
cs_occupations_job_zone_observations <- function(jz, release, vintage, extraction_date, source_id = "onet_db") {
  jz <- cs_occupations_rename(as.data.frame(jz, stringsAsFactors = FALSE, check.names = FALSE))
  per <- cs_occupations_date_year(jz$date)
  df <- data.frame(
    observation_id = cs_occupations_obs_id(source_id, "onet.job_zone", "USA", paste0(jz$onetsoc_code, "|JZ"), per),
    indicator_id = "onet.job_zone", geo_id = "USA", geo_level = "country",
    classification_system = "ONET_SOC", classification_version = "O*NET-SOC 2019",
    classification_code = jz$onetsoc_code, period = per, period_type = "point_in_time",
    value = suppressWarnings(as.numeric(jz$job_zone)), unit = "job zone (1-5)", price_basis = "not_applicable",
    source_id = source_id, source_series_id = "JZ", vintage = vintage, extraction_date = extraction_date,
    evidence_type = "observed", quality_flag = "good",
    quality_note = paste0(release, "; data date ", jz$date, "; domain source ", jz$domain_source),
    stringsAsFactors = FALSE
  )
  cs_make_observations(df)
}

# ---- BLS OEWS (Public Data API v2) ---------------------------------------------------------------------

# OEWS datatype codes used here (BLS oe.datatype).
CS_OEWS_DATATYPES <- c("01" = "employment", "02" = "employment_rse", "03" = "hourly_mean_wage",
                       "04" = "annual_mean_wage", "05" = "wage_rse", "13" = "annual_median_wage")

# Module NAICS code -> OEWS 6-character industry code: 3-digit -> 'xxx000', 4-digit -> 'xxxx00',
# 5-digit -> 'xxxxx0', 6-digit unchanged, '31-33' -> '31-330' (BLS sector code form).
cs_occupations_oews_industry <- function(naics) {
  n <- gsub("[^0-9-]", "", as.character(naics))
  out <- ifelse(grepl("-", n), paste0(substr(n, 1, 3), substr(n, 4, 5), "0"),
                substr(paste0(n, "000000"), 1, 6))
  out[nchar(n) == 0] <- NA
  out
}

# SOC '17-2141' or '172141' -> '172141'; '000000' (all occupations) passes through.
cs_occupations_soc6 <- function(soc) gsub("[^0-9]", "", as.character(soc))

# National industry-specific OEWS series id: OEU + N + 0000000 + industry(6) + occupation(6) + datatype(2).
cs_occupations_oews_series_id <- function(industry6, soc, datatype) {
  paste0("OEUN0000000", industry6, cs_occupations_soc6(soc), datatype)
}

cs_occupations_parse_series_id <- function(series_id) {
  data.frame(series_id = series_id,
             oews_industry = substr(series_id, 12, 17),
             soc6 = substr(series_id, 18, 23),
             datatype = substr(series_id, 24, 25),
             stringsAsFactors = FALSE)
}

cs_occupations_soc_dash <- function(soc6) paste0(substr(soc6, 1, 2), "-", substr(soc6, 3, 6))

# SOC 2018 codes that OEWS publishes but the O*NET-SOC 2019 taxonomy does not carry as a '.00' base code,
# so a request list built from O*NET bases never asks for them. O*NET keeps the SOC 2010 detail 51-2022
# (electrical and electronic equipment assemblers) and 51-2023 (electromechanical equipment assemblers);
# SOC 2018 merged both into 51-2028, which is the only code OEWS publishes. The broad groups 51-2020 and
# 51-2090 are OEWS aggregates published where detailed assembler cells are not. level: detailed | broad.
cs_occupations_soc2018_supplement <- function() {
  data.frame(
    soc = c("51-2028", "51-2020", "51-2090"),
    title = c("Electrical, Electronic, and Electromechanical Assemblers, Except Coil Winders, Tapers, and Finishers",
              "Electrical, Electronic, and Electromechanical Assemblers (SOC broad group)",
              "Miscellaneous Assemblers and Fabricators (SOC broad group)"),
    level = c("detailed", "broad", "broad"),
    onet_codes = c("51-2022.00; 51-2023.00", "51-2021.00; 51-2022.00; 51-2023.00", "51-2092.00; 51-2099.00"),
    stringsAsFactors = FALSE)
}

# Split a vector into batches of at most `size` (BLS API v2: 50 series per request).
cs_occupations_batches <- function(x, size = 50) {
  x <- unique(x)
  if (!length(x)) return(list())
  split(x, ceiling(seq_along(x) / size))
}

# JSON body for one BLS API v2 request. The key is inserted here and must never be logged.
cs_occupations_bls_body <- function(series, key, startyear = NULL, endyear = NULL) {
  b <- list(seriesid = I(as.character(series)), registrationkey = key)
  if (!is.null(startyear)) b$startyear <- as.character(startyear)
  if (!is.null(endyear)) b$endyear <- as.character(endyear)
  as.character(jsonlite::toJSON(b, auto_unbox = TRUE))
}

# Parse a BLS API v2 response (list from jsonlite::fromJSON(simplifyVector = FALSE)). Returns one row per
# series x period with the raw value string and footnote text; series without data yield one row with
# value_raw NA (so 'requested but not published' is kept distinct from 'not requested').
cs_occupations_parse_bls <- function(resp) {
  ser <- resp$Results$series
  if (is.null(ser) || !length(ser)) {
    return(data.frame(series_id = character(), year = character(), period = character(),
                      value_raw = character(), footnotes = character(), stringsAsFactors = FALSE))
  }
  rows <- lapply(ser, function(s) {
    d <- s$data
    if (is.null(d) || !length(d)) {
      return(data.frame(series_id = s$seriesID, year = NA_character_, period = NA_character_,
                        value_raw = NA_character_, footnotes = NA_character_, stringsAsFactors = FALSE))
    }
    data.frame(
      series_id = s$seriesID,
      year = vapply(d, function(x) as.character(x$year %||% NA), character(1)),
      period = vapply(d, function(x) as.character(x$period %||% NA), character(1)),
      value_raw = vapply(d, function(x) as.character(x$value %||% NA), character(1)),
      footnotes = vapply(d, function(x) {
        f <- unlist(lapply(x$footnotes, function(z) z$text))
        if (length(f)) paste(f[nzchar(f)], collapse = " | ") else NA_character_
      }, character(1)),
      stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

`%||%` <- function(a, b) if (is.null(a)) b else a

# OEWS value strings -> value + status. Numeric -> reported (or zero); '-' or '*' / '**' -> not_available
# (BLS: estimate not available / not released); '#' -> not_available with a top-coding note (wage at or
# above the publication cap); NA (series returned no data) -> not_available.
cs_occupations_oews_value <- function(value_raw) {
  v <- trimws(as.character(value_raw))
  num <- suppressWarnings(as.numeric(gsub(",", "", v)))
  status <- ifelse(!is.na(num), ifelse(num == 0, "zero", "reported"), "not_available")
  note <- ifelse(is.na(v), "series returned no data (cell not published for this industry)",
          ifelse(v == "#", "top-coded: wage at or above the OEWS publication cap",
          ifelse(v %in% c("*", "**", "-"), paste0("BLS flag '", v, "': estimate not available"),
          ifelse(is.na(num), paste0("unparsed value '", v, "'"), NA_character_))))
  data.frame(value = num, status = status, value_note = note, stringsAsFactors = FALSE)
}

# Build OEWS observations from parsed API rows. `industries`: data.frame(oews_industry, naics, label);
# `soc_titles`: named character (names = SOC 'xx-xxxx'). Employment RSE (datatype 02) and wage RSE (05)
# are attached as uncertainty to employment and wage rows rather than emitted as indicators.
cs_occupations_oews_observations <- function(parsed, industries, soc_titles, vintage, extraction_date,
                                             source_id = "bls_oews") {
  p <- cbind(parsed, cs_occupations_parse_series_id(parsed$series_id)[, -1])
  p$period_out <- ifelse(is.na(p$year), NA, p$year)
  rse <- p[p$datatype %in% c("02", "05"), c("oews_industry", "soc6", "datatype", "value_raw")]
  rse$rse <- suppressWarnings(as.numeric(rse$value_raw))
  main <- p[p$datatype %in% c("01", "04", "13"), , drop = FALSE]
  if (!nrow(main)) return(cs_make_observations(data.frame(indicator_id = character(), geo_id = character(),
                                                         period = character(), value = numeric(), unit = character())))
  ind <- c("01" = "oews.employment", "04" = "oews.annual_mean_wage", "13" = "oews.annual_median_wage")[main$datatype]
  unit <- c("01" = "persons", "04" = "USD per year", "13" = "USD per year")[main$datatype]
  pb <- c("01" = "quantity", "04" = "nominal", "13" = "nominal")[main$datatype]
  rse_dt <- c("01" = "02", "04" = "05", "13" = "05")[main$datatype]
  key_main <- paste(main$oews_industry, main$soc6, rse_dt)
  key_rse <- paste(rse$oews_industry, rse$soc6, rse$datatype)
  unc <- rse$rse[match(key_main, key_rse)]
  # Wage RSE (05) refers to the mean wage only.
  unc[main$datatype == "13"] <- NA
  vv <- cs_occupations_oews_value(main$value_raw)
  # Missing year (no data returned): keep the cell as not_available in the latest survey year present.
  latest <- suppressWarnings(max(main$year, na.rm = TRUE))
  per <- ifelse(is.na(main$year), latest, main$year)
  soc <- ifelse(main$soc6 == "000000", "00-0000", cs_occupations_soc_dash(main$soc6))
  ilab <- industries$label[match(main$oews_industry, industries$oews_industry)]
  inaics <- industries$naics[match(main$oews_industry, industries$oews_industry)]
  stitle <- ifelse(soc == "00-0000", "All occupations", unname(soc_titles[soc]))
  note <- paste0("OEWS May ", per, " national industry-specific; industry ", main$oews_industry,
                 " (NAICS ", inaics, ", ", ilab, "); occupation ", soc, " ", ifelse(is.na(stitle), "", stitle),
                 ifelse(is.na(vv$value_note), "", paste0("; ", vv$value_note)),
                 ifelse(is.na(main$footnotes), "", paste0("; BLS footnote: ", main$footnotes)))
  qf <- ifelse(vv$status != "reported" & vv$status != "zero", "unknown",
        ifelse(!is.na(unc) & unc > 30, "poor", ifelse(!is.na(unc) & unc > 10, "caution", "good")))
  df <- data.frame(
    observation_id = cs_occupations_obs_id(source_id, ind, "USA", paste0(soc, "|", main$oews_industry), per),
    indicator_id = ind, geo_id = "USA", geo_level = "country",
    classification_system = "SOC", classification_version = "SOC 2018 (OEWS)", classification_code = soc,
    period = per, period_type = "annual", value = vv$value, unit = unit, price_basis = pb, status = vv$status,
    uncertainty = unc, uncertainty_type = ifelse(is.na(unc), NA, "relative_standard_error_percent"),
    source_id = source_id, source_series_id = main$series_id, vintage = vintage,
    extraction_date = extraction_date, evidence_type = "observed", quality_flag = qf, quality_note = note,
    stringsAsFactors = FALSE
  )
  cs_make_observations(df)
}

# Derived: occupation share of industry employment = employment(soc, industry) / employment(000000, industry).
# Only from reported employment; shares are not computed when either side is not published.
cs_occupations_oews_shares <- function(obs, vintage, extraction_date, source_id = "bls_oews") {
  e <- obs[obs$indicator_id == "oews.employment" & obs$status %in% c("reported", "zero"), , drop = FALSE]
  e$oews_industry <- substr(e$source_series_id, 12, 17)
  tot <- e[e$classification_code == "00-0000", c("oews_industry", "period", "value")]
  names(tot)[3] <- "total"
  occ <- e[e$classification_code != "00-0000", , drop = FALSE]
  m <- merge(occ, tot, by = c("oews_industry", "period"))
  m <- m[!is.na(m$total) & m$total > 0, , drop = FALSE]
  if (!nrow(m)) return(obs[0, ])
  df <- data.frame(
    observation_id = cs_occupations_obs_id(source_id, "oews.occupation_share_of_industry", "USA",
                                           paste0(m$classification_code, "|", m$oews_industry), m$period),
    indicator_id = "oews.occupation_share_of_industry", geo_id = "USA", geo_level = "country",
    classification_system = "SOC", classification_version = "SOC 2018 (OEWS)",
    classification_code = m$classification_code, period = m$period, period_type = "annual",
    value = m$value / m$total, unit = "share of industry employment (0-1)", price_basis = "ratio",
    source_id = source_id, source_series_id = paste0(m$source_series_id, "/", substr(m$source_series_id, 1, 17), "00000001"),
    vintage = vintage, extraction_date = extraction_date, evidence_type = "derived",
    quality_flag = m$quality_flag, quality_note = paste0("derived: occupation employment / all-occupation employment, industry ", m$oews_industry),
    stringsAsFactors = FALSE
  )
  cs_make_observations(df)
}
