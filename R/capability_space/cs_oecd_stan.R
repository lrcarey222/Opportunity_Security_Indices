# OECD STAN Database for Structural Analysis (2025 edition, ISIC Rev. 4): pure helpers.
# Inputs are data frames already read from the SDMX CSV files written by scripts/capability_space/fetch_oecd_stan.R
# (OECD.STI.PIE, DSD_STAN@DF_STAN_2025; key FREQ.REF_AREA.ACTIVITY.MEASURE.PRICE_BASE.UNIT_MEASURE).
#
# STAN values are in national currency (or persons / hours / index). Cross-country LEVEL comparisons need PPPs or
# exchange rates, which STAN does not carry; the module therefore compares within-country ratios and volume
# indexes across countries (cs_stan_ratios), never currency levels.

CS_STAN_DATAFLOW <- "OECD.STI.PIE,DSD_STAN@DF_STAN_2025,1.0"

# The (measure, price base, unit) combinations kept as module indicators. Everything else in the file is left in
# the raw download.
CS_STAN_INDICATORS <- data.frame(
  measure    = c("B1G", "B1G", "B1G", "P1", "P1", "P2", "EMP", "SAL", "SELF", "EMP", "D1", "P51G", "P51G",
                 "N11NA", "P51C", "B2A3G"),
  price_base = c("V", "L", "D", "V", "L", "V", "_Z", "_Z", "_Z", "_Z", "V", "V", "L", "L", "V", "V"),
  unit       = c("XDC", "XDC", "IX", "XDC", "XDC", "XDC", "PS", "PS", "PS", "H", "XDC", "XDC", "XDC", "XDC", "XDC", "XDC"),
  indicator_id = paste0("oecd_stan.", c("value_added", "value_added_volume", "value_added_deflator", "output",
                 "output_volume", "intermediate_consumption", "employment", "employees", "self_employed",
                 "hours_worked", "compensation", "gfcf", "gfcf_volume", "net_capital_stock_volume",
                 "consumption_fixed_capital", "gross_operating_surplus")),
  price_basis = c("nominal", "real_chained", "index", "nominal", "real_chained", "nominal", "quantity", "quantity",
                  "quantity", "quantity", "nominal", "nominal", "real_chained", "real_chained", "nominal", "nominal"),
  stringsAsFactors = FALSE)

# Currency of STAN's national-currency (XDC) values. Euro-area members report the whole series in euro.
CS_STAN_CURRENCY <- c(USA = "USD", KOR = "KRW", JPN = "JPY", DEU = "EUR", MEX = "MXN", CAN = "CAD", FRA = "EUR",
                      ITA = "EUR", ESP = "EUR", GBR = "GBP", CZE = "CZK", SVK = "EUR", HUN = "HUF", POL = "PLN",
                      SWE = "SEK", AUT = "EUR", BEL = "EUR", NLD = "EUR", FIN = "EUR", PRT = "EUR", SVN = "EUR",
                      TUR = "TRY", AUS = "AUD", NOR = "NOK", DNK = "DKK", CHE = "CHF")

# Data URL for one or more countries (all activities and measures; the file is filtered when parsed).
cs_stan_url <- function(countries, start_period = NULL, end_period = NULL,
                        base = "https://sdmx.oecd.org/public/rest/data") {
  key <- sprintf("A.%s....", paste(countries, collapse = "+"))
  q <- c(if (!is.null(start_period)) paste0("startPeriod=", start_period),
         if (!is.null(end_period)) paste0("endPeriod=", end_period), "dimensionAtObservation=AllDimensions")
  sprintf("%s/%s/%s?%s", base, CS_STAN_DATAFLOW, key, paste(q, collapse = "&"))
}

# SDMX-CSV "labels=both" cells look like "C29: Manufacture of motor vehicles ..."; split code and label.
cs_stan_code <- function(x) { x <- as.character(x); ifelse(is.na(x), NA_character_, sub(":.*$", "", x)) }
cs_stan_label <- function(x) {
  x <- as.character(x)
  ifelse(is.na(x) | !grepl(": ", x, fixed = TRUE), NA_character_, sub("^[^:]*: ", "", x))
}

# Columns of an SDMX-CSV file, located by their leading dimension id (headers read "MEASURE: Measure").
.cs_stan_col <- function(df, id) {
  hit <- names(df)[sub(":.*$", "", names(df)) == id]
  if (!length(hit)) stop("STAN file has no ", id, " column")
  df[[hit[1]]]
}

# Raw SDMX-CSV (labels=both) -> schema observations for the indicators in CS_STAN_INDICATORS.
#   status: OBS_STATUS E (estimated) -> estimated_by_source (quality caution); M or a blank value -> missing (value
#   NA, quality unknown); a reported 0 -> zero; A or any other flag -> reported (quality good for A, caution
#   otherwise). The STAN flag, estimation method, currency and reference year are kept in quality_note. Values are
#   scaled by UNIT_MULT so currency is in national-currency units and persons in persons.
cs_stan_observations <- function(raw, source_id = "oecd_stan", vintage, extraction_date = vintage) {
  d <- data.frame(
    geo_id = cs_stan_code(.cs_stan_col(raw, "REF_AREA")),
    activity = cs_stan_code(.cs_stan_col(raw, "ACTIVITY")),
    measure = cs_stan_code(.cs_stan_col(raw, "MEASURE")),
    price_base = cs_stan_code(.cs_stan_col(raw, "PRICE_BASE")),
    unit_code = cs_stan_code(.cs_stan_col(raw, "UNIT_MEASURE")),
    period = as.character(.cs_stan_col(raw, "TIME_PERIOD")),
    value = suppressWarnings(as.numeric(.cs_stan_col(raw, "OBS_VALUE"))),
    unit_mult = suppressWarnings(as.integer(cs_stan_code(.cs_stan_col(raw, "UNIT_MULT")))),
    base_per = as.character(.cs_stan_col(raw, "BASE_PER")),
    obs_status = cs_stan_code(.cs_stan_col(raw, "OBS_STATUS")),
    est_method = cs_stan_code(.cs_stan_col(raw, "EST_METHOD")),
    stringsAsFactors = FALSE)
  key <- paste(d$measure, d$price_base, d$unit_code)
  m <- match(key, paste(CS_STAN_INDICATORS$measure, CS_STAN_INDICATORS$price_base, CS_STAN_INDICATORS$unit))
  d <- d[!is.na(m), , drop = FALSE]; m <- m[!is.na(m)]
  if (!nrow(d)) return(cs_make_observations(data.frame(indicator_id = character(), geo_id = character(),
                                                       period = character(), value = numeric(), unit = character())))
  ind <- CS_STAN_INDICATORS[m, ]
  mult <- ifelse(is.na(d$unit_mult), 0L, d$unit_mult)
  d$value <- d$value * 10^mult
  # A flagged-missing cell never keeps a value.
  d$value[d$obs_status %in% "M"] <- NA_real_
  # One unit string per indicator (the build rejects mixed units within an indicator); the country's currency and
  # the chain-linking / index reference year vary by country and go into quality_note instead.
  unit <- ifelse(d$unit_code == "XDC",
                 ifelse(ind$price_basis == "real_chained", "national currency, chain-linked volume",
                        "national currency, current prices"),
          ifelse(d$unit_code == "PS", "persons", ifelse(d$unit_code == "H", "hours",
          ifelse(d$unit_code == "IX", "index (reference year = 100)", d$unit_code))))
  cur <- unname(CS_STAN_CURRENCY[d$geo_id])
  base <- ifelse(is.na(d$base_per) | !nzchar(d$base_per), NA_character_, d$base_per)
  st <- ifelse(is.na(d$value), "missing",
               ifelse(d$obs_status %in% "E", "estimated_by_source", ifelse(d$value == 0, "zero", "reported")))
  qf <- ifelse(is.na(d$value), "unknown", ifelse(d$obs_status %in% "A", "good", "caution"))
  note <- paste0("STAN OBS_STATUS=", ifelse(is.na(d$obs_status), "", d$obs_status),
                 ifelse(is.na(d$est_method) | !nzchar(d$est_method), "", paste0("; EST_METHOD=", d$est_method)),
                 ifelse(d$unit_code == "XDC", paste0("; currency=", ifelse(is.na(cur), "national (not mapped)", cur)), ""),
                 ifelse(is.na(base), "", paste0("; reference year=", base)))
  cs_make_observations(data.frame(
    indicator_id = ind$indicator_id, geo_id = d$geo_id, geo_level = "country",
    classification_system = "ISIC", classification_version = "Rev.4 (STAN A64/A38 aggregates)",
    classification_code = d$activity, period = d$period, period_type = "annual", value = d$value, unit = unit,
    price_basis = ind$price_basis, status = st, source_id = source_id,
    source_series_id = paste("A", d$geo_id, d$activity, d$measure, d$price_base, d$unit_code, sep = "."),
    vintage = vintage, extraction_date = extraction_date, evidence_type = "observed", quality_flag = qf,
    quality_note = note, stringsAsFactors = FALSE))
}

# Activity labels present in a raw file (code, label), for the normalized lookup.
cs_stan_activities <- function(raw) {
  a <- .cs_stan_col(raw, "ACTIVITY")
  out <- unique(data.frame(activity = cs_stan_code(a), label = cs_stan_label(a), stringsAsFactors = FALSE))
  out[order(out$activity), ]
}

# Within-country ratios that can be compared across countries (no currency conversion):
#   lp_index      value-added volume per person employed, indexed to base_year = 100
#   va_share_mfg  activity's share of manufacturing (C) value added, current prices, percent
#   emp_share_mfg activity's share of manufacturing employment, percent
#   labour_share  compensation of employees / value added, current prices, percent
#   invest_rate   GFCF / value added, current prices, percent
# obs: STAN observations (cs_stan_observations output). Returns one row per country x activity x year x ratio. A
# ratio is NA when an ingredient is missing (never imputed). ingredient_status says what the ratio is built from:
# "estimated_by_source" when any ingredient is an OECD estimate (for lp_index this includes the base-year
# ingredients), otherwise "reported"; NA when the ratio is NA. Activities with no observations are skipped.
cs_stan_ratios <- function(obs, activities, base_year = 2010, manufacturing = "C") {
  o <- obs[obs$classification_code %in% unique(c(activities, manufacturing)), ]
  w <- function(ind, act) {
    x <- o[o$indicator_id == ind & o$classification_code == act, c("geo_id", "period", "value", "status")]
    names(x)[3:4] <- c(paste0("v_", ind), paste0("s_", ind)); x
  }
  est <- function(...) { s <- cbind(...); rowSums(s == "estimated_by_source", na.rm = TRUE) > 0 }
  out <- list()
  for (act in activities) {
    if (!any(o$classification_code == act)) next
    get <- function(ind, a = act) w(paste0("oecd_stan.", ind), a)
    base <- Reduce(function(a, b) merge(a, b, by = c("geo_id", "period"), all = TRUE),
                   list(get("value_added_volume"), get("employment"), get("value_added"), get("compensation"),
                        get("gfcf")))
    if (!nrow(base)) next
    mfg <- Reduce(function(a, b) merge(a, b, by = c("geo_id", "period"), all = TRUE),
                  list(get("value_added", manufacturing), get("employment", manufacturing)))
    names(mfg)[-(1:2)] <- paste0(names(mfg)[-(1:2)], "_mfg")
    d <- merge(base, mfg, by = c("geo_id", "period"), all.x = TRUE)
    first_in_base <- function(v) stats::ave(ifelse(d$period == as.character(base_year), v, NA), d$geo_id,
      FUN = function(z) if (all(is.na(z))) z[1] else z[!is.na(z)][1])
    lp <- d$v_oecd_stan.value_added_volume / d$v_oecd_stan.employment
    lp_base <- first_in_base(lp)
    base_est <- first_in_base(est(d$s_oecd_stan.value_added_volume, d$s_oecd_stan.employment))
    r <- list(
      lp_index = list(100 * lp / lp_base,
                      est(d$s_oecd_stan.value_added_volume, d$s_oecd_stan.employment) | base_est %in% TRUE),
      va_share_mfg = list(100 * d$v_oecd_stan.value_added / d$v_oecd_stan.value_added_mfg,
                          est(d$s_oecd_stan.value_added, d$s_oecd_stan.value_added_mfg)),
      emp_share_mfg = list(100 * d$v_oecd_stan.employment / d$v_oecd_stan.employment_mfg,
                           est(d$s_oecd_stan.employment, d$s_oecd_stan.employment_mfg)),
      labour_share = list(100 * d$v_oecd_stan.compensation / d$v_oecd_stan.value_added,
                          est(d$s_oecd_stan.compensation, d$s_oecd_stan.value_added)),
      invest_rate = list(100 * d$v_oecd_stan.gfcf / d$v_oecd_stan.value_added,
                         est(d$s_oecd_stan.gfcf, d$s_oecd_stan.value_added)))
    for (nm in names(r)) {
      v <- r[[nm]][[1]]; v[!is.finite(v)] <- NA_real_
      out[[length(out) + 1]] <- data.frame(geo_id = d$geo_id, activity = act, year = as.integer(d$period),
        ratio = nm, value = v,
        ingredient_status = ifelse(is.na(v), NA_character_, ifelse(r[[nm]][[2]], "estimated_by_source", "reported")),
        stringsAsFactors = FALSE)
    }
  }
  if (!length(out)) return(data.frame(geo_id = character(), activity = character(), year = integer(),
                                      ratio = character(), value = numeric(), ingredient_status = character()))
  res <- do.call(rbind, out)
  res[order(res$ratio, res$activity, res$geo_id, res$year), ]
}

# Which country x activity x ratio combinations the STAN data can and cannot produce (years with a value).
cs_stan_ratio_coverage <- function(ratios, countries, activities) {
  grid <- expand.grid(geo_id = countries, activity = activities, ratio = unique(ratios$ratio),
                      stringsAsFactors = FALSE)
  ok <- ratios[!is.na(ratios$value), ]
  k <- paste(ok$geo_id, ok$activity, ok$ratio)
  gk <- paste(grid$geo_id, grid$activity, grid$ratio)
  grid$n_years <- vapply(gk, function(x) sum(k == x), integer(1))
  grid$first_year <- vapply(gk, function(x) if (any(k == x)) min(ok$year[k == x]) else NA_integer_, integer(1))
  grid$last_year <- vapply(gk, function(x) if (any(k == x)) max(ok$year[k == x]) else NA_integer_, integer(1))
  grid$share_estimated <- vapply(gk, function(x) if (any(k == x)) mean(ok$ingredient_status[k == x] ==
    "estimated_by_source") else NA_real_, numeric(1))
  rownames(grid) <- NULL
  grid[order(grid$ratio, grid$activity, grid$geo_id), ]
}
