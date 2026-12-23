# Industrial Capability Space: schema helpers and validators (pure; no IO).
# Schemas and vocabularies are parsed YAML lists (config/capability_space/{schema,vocab}.yml), passed in.

CS_OBS_COLUMNS <- c(
  "observation_id", "indicator_id", "capability_id", "geo_id", "geo_level", "technology_id", "node_id",
  "classification_system", "classification_version", "classification_code", "counterpart_geo_id",
  "period", "period_type", "value", "unit", "price_basis", "status", "uncertainty", "uncertainty_type",
  "source_id", "source_series_id", "vintage", "extraction_date", "evidence_type", "quality_flag", "quality_note"
)

# Collapse a character vector into the ';'-separated list encoding used by list columns.
cs_collapse <- function(x) {
  x <- unique(as.character(x[!is.na(x) & nzchar(as.character(x))]))
  if (!length(x)) NA_character_ else paste(x, collapse = ";")
}

cs_split <- function(x) {
  if (length(x) == 0 || is.na(x) || !nzchar(x)) return(character())
  trimws(strsplit(x, ";", fixed = TRUE)[[1]])
}

# Stable observation id: a short hash of the identifying fields, so re-running a normalizer on the same
# vintage gives the same ids and a duplicate observation is detectable.
cs_observation_id <- function(source_id, indicator_id, geo_id, classification_code, counterpart_geo_id, period) {
  key <- paste(source_id, indicator_id, geo_id, classification_code, counterpart_geo_id, period, sep = "|")
  paste0(source_id, ":", substr(vapply(key, digest::digest, character(1), algo = "xxhash64", serialize = FALSE), 1, 16))
}

# Build a schema-conformant observation table. `df` must carry at least indicator_id, geo_id, period, value,
# unit; everything else can come from `defaults` (a named list of scalars) or is filled NA. `status` defaults
# to reported/missing by whether value is NA, but a supplied status is never overwritten.
cs_make_observations <- function(df, defaults = list()) {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  for (nm in names(defaults)) if (!nm %in% names(df)) df[[nm]] <- defaults[[nm]]
  for (nm in setdiff(CS_OBS_COLUMNS, names(df))) df[[nm]] <- NA
  df$value <- suppressWarnings(as.numeric(df$value))
  df$uncertainty <- suppressWarnings(as.numeric(df$uncertainty))
  chr <- setdiff(CS_OBS_COLUMNS, c("value", "uncertainty"))
  for (nm in chr) df[[nm]] <- as.character(df[[nm]])
  df$status <- ifelse(is.na(df$status) | !nzchar(df$status),
                      ifelse(is.na(df$value), "missing", ifelse(df$value == 0, "zero", "reported")), df$status)
  df$quality_flag[is.na(df$quality_flag)] <- "unknown"
  df$observation_id <- ifelse(is.na(df$observation_id),
    cs_observation_id(df$source_id, df$indicator_id, df$geo_id, df$classification_code, df$counterpart_geo_id, df$period),
    df$observation_id)
  df[, CS_OBS_COLUMNS]
}

# Validate one table against its schema entry. Returns a data.frame of issues (table, check, severity,
# detail); zero rows = clean. `tables` (named list of data.frames) is used for foreign keys.
cs_validate_table <- function(df, name, schema, vocab, tables = list()) {
  spec <- schema$tables[[name]]
  if (is.null(spec)) stop("No schema entry for table '", name, "'")
  issues <- list()
  add <- function(check, severity, detail) issues[[length(issues) + 1]] <<-
    data.frame(table = name, check = check, severity = severity, detail = detail, stringsAsFactors = FALSE)
  cols <- names(spec$columns)
  miss <- setdiff(cols, names(df))
  if (length(miss)) add("missing_columns", "error", paste(miss, collapse = ", "))
  for (col in intersect(cols, names(df))) {
    cs <- spec$columns[[col]]
    v <- df[[col]]
    if (isTRUE(cs$required)) {
      bad <- is.na(v) | (is.character(v) & !nzchar(trimws(ifelse(is.na(v), "", v))))
      if (any(bad)) add("required", "error", sprintf("%s: %d empty", col, sum(bad)))
    }
    if (identical(cs$type, "numeric") && !is.numeric(v) && any(!is.na(v))) {
      nn <- suppressWarnings(as.numeric(v))
      if (any(is.na(nn) & !is.na(v))) add("type", "error", sprintf("%s: non-numeric values", col))
    }
    if (!is.null(cs$vocab)) {
      allowed <- vocab[[cs$vocab]]
      if (is.list(allowed) && !is.null(names(allowed))) allowed <- names(allowed)
      vals <- if (identical(cs$type, "list")) unlist(lapply(v, cs_split)) else v[!is.na(v)]
      bad <- setdiff(unique(vals), allowed)
      if (length(bad)) add("vocab", "error", sprintf("%s: %s", col, paste(utils::head(bad, 8), collapse = ", ")))
    }
    if (!is.null(cs$pattern)) {
      bad <- v[!is.na(v) & !grepl(cs$pattern, v)]
      if (length(bad)) add("pattern", "error", sprintf("%s: %s", col, paste(utils::head(bad, 5), collapse = ", ")))
    }
    if (!is.null(cs$fk)) {
      ref <- strsplit(cs$fk, ".", fixed = TRUE)[[1]]
      target <- if (ref[1] == name) df else tables[[ref[1]]]
      if (!is.null(target)) {
        vals <- if (identical(cs$type, "list")) unlist(lapply(v, cs_split)) else v[!is.na(v)]
        bad <- setdiff(unique(vals), target[[ref[2]]])
        if (length(bad)) add("foreign_key", "error", sprintf("%s -> %s: %s", col, cs$fk, paste(utils::head(bad, 8), collapse = ", ")))
      }
    }
  }
  pk <- unlist(spec$primary_key)
  if (length(pk) && all(pk %in% names(df))) {
    d <- duplicated(df[, pk, drop = FALSE])
    if (any(d)) add("duplicate_key", "error", sprintf("%d duplicate %s", sum(d), paste(pk, collapse = "+")))
  }
  if (length(issues)) do.call(rbind, issues) else
    data.frame(table = character(), check = character(), severity = character(), detail = character())
}

# Observation-specific plausibility checks beyond the schema: unit consistency within an indicator,
# status/value agreement, implausible negative values for non-negative units, period format.
cs_check_observations <- function(obs, indicators = NULL) {
  out <- list()
  add <- function(check, severity, detail) out[[length(out) + 1]] <<-
    data.frame(table = "observations", check = check, severity = severity, detail = detail, stringsAsFactors = FALSE)
  u <- stats::aggregate(unit ~ indicator_id, data = unique(obs[, c("indicator_id", "unit")]), FUN = length)
  for (i in which(u$unit > 1)) add("mixed_units", "error", sprintf("%s has %d units", u$indicator_id[i], u$unit[i]))
  s <- obs$status %in% c("missing", "suppressed", "not_available", "not_applicable", "withheld_disclosure") & !is.na(obs$value)
  if (any(s)) add("status_value", "error", sprintf("%d rows carry a value with a non-reported status", sum(s)))
  z <- obs$status == "zero" & (is.na(obs$value) | obs$value != 0)
  if (any(z)) add("status_value", "error", sprintf("%d 'zero' rows are not 0", sum(z)))
  r <- obs$status == "reported" & is.na(obs$value)
  if (any(r)) add("status_value", "error", sprintf("%d 'reported' rows have NA value", sum(r)))
  per <- !grepl("^[0-9]{4}(-(Q[1-4]|[0-9]{2}))?$", obs$period)
  if (any(per)) add("period_format", "error", sprintf("%d bad periods, e.g. %s", sum(per), obs$period[which(per)[1]]))
  nonneg <- grepl("^(count|persons|jobs|establishments|firms|hours|thousand|million|USD|kWh|vehicles|patents|units)", obs$unit) &
    !is.na(obs$value) & obs$value < 0 &
    !grepl("change|net|balance|growth|value_added|operating_surplus|taxes|fdi_position|rasmussen|inventor", obs$indicator_id)
  if (any(nonneg)) add("implausible_negative", "warning", sprintf("%d negative values in count/value units", sum(nonneg)))
  if (!is.null(indicators)) {
    miss <- setdiff(unique(obs$indicator_id), indicators$indicator_id)
    if (length(miss)) add("indicator_registry", "error", paste("unregistered:", paste(utils::head(miss, 10), collapse = ", ")))
  }
  if (length(out)) do.call(rbind, out) else
    data.frame(table = character(), check = character(), severity = character(), detail = character())
}

# Flag year-on-year jumps larger than `threshold` (log ratio) in annual series, for manual review of
# classification breaks. Returns rows to inspect; not an error by itself.
cs_discontinuities <- function(obs, threshold = log(3)) {
  a <- obs[obs$period_type == "annual" & obs$status == "reported" & !is.na(obs$value) & obs$value > 0, ]
  if (!nrow(a)) return(a[0, ])
  a$year <- as.integer(substr(a$period, 1, 4))
  ssid <- if ("source_series_id" %in% names(a)) a$source_series_id else ""
  a <- a[order(a$indicator_id, a$geo_id, a$classification_code, a$counterpart_geo_id, ssid, a$year), ]
  ssid <- if ("source_series_id" %in% names(a)) a$source_series_id else ""
  # source_series_id is part of the series: curated facts can hold several series (e.g. mean, best, worst plant)
  # under one indicator x geo x code x year.
  key <- paste(a$indicator_id, a$geo_id, a$classification_code, a$counterpart_geo_id, ssid)
  prev_v <- c(NA, utils::head(a$value, -1)); prev_k <- c(NA, utils::head(key, -1)); prev_y <- c(NA, utils::head(a$year, -1))
  jump <- key == prev_k & a$year == prev_y + 1 & abs(log(a$value / prev_v)) > threshold
  jump[is.na(jump)] <- FALSE
  out <- a[jump, c("indicator_id", "geo_id", "classification_code", "counterpart_geo_id", "period", "value", "source_id")]
  out$previous_value <- prev_v[jump]
  out
}

# Summarise cs_discontinuities() output for review: one row per source x indicator with the number of jumps,
# the number of affected series, and the share of jumps from small bases (previous value < small_base).
# Most jumps in detailed trade, patent and ACS cells are small-number noise; the summary says where to look.
cs_discontinuity_summary <- function(disc, small_base = 100) {
  if (!nrow(disc)) return(data.frame(source_id = character(), indicator_id = character(), n_jumps = integer(),
                                     n_series = integer(), share_small_base = numeric(), years = character()))
  disc$series <- paste(disc$geo_id, disc$classification_code, disc$counterpart_geo_id)
  out <- do.call(rbind, lapply(split(disc, paste(disc$source_id, disc$indicator_id)), function(d) data.frame(
    source_id = d$source_id[1], indicator_id = d$indicator_id[1], n_jumps = nrow(d),
    n_series = length(unique(d$series)), share_small_base = round(mean(d$previous_value < small_base), 3),
    years = paste(range(as.integer(substr(d$period, 1, 4))), collapse = "-"))))
  rownames(out) <- NULL
  out[order(out$source_id, -out$n_jumps), ]
}

# Coverage by source from the per-indicator coverage table written by scripts/66 (qa/coverage.csv), joined to
# the source registry so that registered-but-unacquired sources appear with NA counts.
cs_coverage_by_source <- function(cov, sources) {
  agg <- do.call(rbind, lapply(split(cov, cov$source_id), function(d) data.frame(
    source_id = d$source_id[1], indicators = length(unique(d$indicator_id)), n = sum(d$n),
    pct_reported = round(100 * sum(d$n_reported) / sum(d$n), 1),
    pct_suppressed = round(100 * sum(d$n_suppressed) / sum(d$n), 1),
    pct_missing = round(100 * sum(d$n_missing) / sum(d$n), 1),
    geo_levels = paste(sort(unique(d$geo_level)), collapse = "/"), first = min(d$first), last = max(d$last))))
  merge(agg, sources[, c("source_id", "access", "licence", "redistribution", "status")], by = "source_id", all = TRUE)
}
