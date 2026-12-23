# Industrial Capability Space: helpers for diagnostics A (US automotive industrial transformation) and
# G (historical competitive exposure). Pure functions (no IO); scripts/capability_space/diag_industry.R
# reads the observations and writes the outputs. Descriptive only.

# Numeric coercion that keeps blanks/text as NA (never 0).
cs_diag_industry_num <- function(x) suppressWarnings(as.numeric(as.character(x)))

# Monthly -> calendar-year mean, keeping the number of months so partial years stay visible.
# df: data.frame with `period` 'YYYY-MM', `value` and the grouping columns in `by`.
cs_diag_industry_annual_mean <- function(df, by, value = "value", period = "period") {
  d <- df[!is.na(df[[value]]), , drop = FALSE]
  d$year <- as.integer(substr(d[[period]], 1, 4))
  keys <- interaction(d[, c(by, "year"), drop = FALSE], drop = TRUE, sep = "\r")
  sp <- split(seq_len(nrow(d)), keys)
  out <- do.call(rbind, lapply(sp, function(i) {
    r <- d[i[1], c(by, "year"), drop = FALSE]
    r$value <- mean(d[[value]][i]); r$n_months <- length(i)
    r
  }))
  rownames(out) <- NULL
  out$complete_year <- out$n_months == 12
  out[order(out[[by[1]]], out$year), ]
}

# Rebase an index/level to base year = 100 within `group`; series lacking the base year get NA (not dropped).
cs_diag_industry_rebase <- function(df, base, group = "series", value = "value", year = "year") {
  out <- cs_index_to_base(df, value = value, year = year, group = group, base = base)
  out$base_year <- base
  out[order(out[[group]], out[[year]]), ]
}

# Analysis periods; the last one runs to the latest year available in the series it is applied to.
cs_diag_industry_periods <- function() {
  data.frame(period = c("1987-2000", "2000-2007", "2007-2019", "2019-latest"),
             start = c(1987L, 2000L, 2007L, 2019L), end = c(2000L, 2007L, 2019L, NA_integer_),
             stringsAsFactors = FALSE)
}

# Log-change decomposition: dlog(output) = dlog(labor productivity) + dlog(hours) (+ residual, which is
# ~0 when LP is published as output/hours). df: series, year, output, hours, lp (levels or indexes).
# Periods whose start year is not in the data are clipped to the first available year (flagged).
cs_diag_industry_log_decomp <- function(df, periods = cs_diag_industry_periods()) {
  rows <- list()
  for (s in unique(df$series)) {
    d <- df[df$series == s & !is.na(df$output) & !is.na(df$hours) & df$output > 0 & df$hours > 0, ]
    if (!nrow(d)) next
    y0 <- min(d$year); y1 <- max(d$year)
    for (k in seq_len(nrow(periods))) {
      a <- max(periods$start[k], y0); b <- if (is.na(periods$end[k])) y1 else min(periods$end[k], y1)
      if (b <= a) next
      ra <- d[d$year == a, ]; rb <- d[d$year == b, ]
      if (!nrow(ra) || !nrow(rb)) next
      dlo <- log(rb$output) - log(ra$output); dlh <- log(rb$hours) - log(ra$hours)
      dlp <- if (all(!is.na(c(ra$lp, rb$lp)))) log(rb$lp) - log(ra$lp) else dlo - dlh
      rows[[length(rows) + 1]] <- data.frame(
        series = s, period = periods$period[k], start_year = a, end_year = b, years = b - a,
        dlog_output = dlo, dlog_labor_productivity = dlp, dlog_hours = dlh,
        residual = dlo - dlp - dlh,
        output_pct_per_year = 100 * dlo / (b - a), lp_pct_per_year = 100 * dlp / (b - a),
        hours_pct_per_year = 100 * dlh / (b - a),
        period_clipped = a != periods$start[k] || (!is.na(periods$end[k]) && b != periods$end[k]),
        stringsAsFactors = FALSE)
    }
  }
  if (!length(rows)) return(data.frame())
  do.call(rbind, rows)
}

# Ratio of two series as an index (base year = 100), e.g. real net stock index / hours index.
# num, den: data.frames with year, value. Returns year, ratio_index (NA when either side is missing).
cs_diag_industry_ratio_index <- function(num, den, base) {
  m <- merge(num[, c("year", "value")], den[, c("year", "value")], by = "year", suffixes = c("_num", "_den"))
  m$ratio <- ifelse(is.na(m$value_den) | m$value_den <= 0, NA_real_, m$value_num / m$value_den)
  b <- m$ratio[m$year == base]
  m$ratio_index <- if (length(b) == 1 && !is.na(b)) 100 * m$ratio / b else NA_real_
  m[order(m$year), ]
}

# Partner shares of a total. df: group, year, partner, value; total_partner = id of the world total.
# `overlapping` partners (e.g. EU27 containing DEU) get a share but are excluded from the 'other' residual.
cs_diag_industry_partner_shares <- function(df, partners, total_partner = "WLD", overlapping = character()) {
  tot <- df[df$partner == total_partner, c("group", "year", "value")]
  names(tot)[3] <- "total"
  p <- df[df$partner %in% partners, ]
  # absent partner rows = no recorded trade (API omits zero cells): fill explicit zeros only where a total exists
  grid <- merge(unique(tot[, c("group", "year")]), data.frame(partner = partners, stringsAsFactors = FALSE))
  p <- merge(grid, p, by = c("group", "year", "partner"), all.x = TRUE)
  p$recorded <- !is.na(p$value)
  p$value[is.na(p$value)] <- 0
  p <- merge(p, tot, by = c("group", "year"))
  p$share <- ifelse(p$total > 0, p$value / p$total, NA_real_)
  add <- p[!p$partner %in% overlapping, ]
  oth <- stats::aggregate(cbind(value, share) ~ group + year + total, data = add, FUN = sum)
  oth$value <- oth$total - oth$value; oth$share <- 1 - oth$share
  oth$partner <- "Other (rest of world)"; oth$recorded <- TRUE
  out <- rbind(p[, c("group", "year", "partner", "value", "total", "share", "recorded")],
               oth[, c("group", "year", "partner", "value", "total", "share", "recorded")])
  out[order(out$group, out$year, out$partner), ]
}

# Import penetration with components and source-mismatch flags. df columns: year, naics_code, shipments,
# imports, exports (all in the same currency unit), denominator_source, trade_version, shipments_version.
cs_diag_industry_import_pen <- function(df) {
  ip <- cs_import_penetration(df$shipments, df$imports, df$exports)
  out <- cbind(df, ip)
  mism <- character(nrow(out))
  mism <- paste0(mism, "trade is product-based (HS->NAICS concordance), ", out$denominator_source,
                 " is establishment-based")
  vmis <- !is.na(out$trade_version) & !is.na(out$shipments_version) &
    gsub("[^0-9]", "", out$trade_version) != gsub("[^0-9]", "", out$shipments_version)
  mism[vmis] <- paste0(mism[vmis], "; NAICS versions differ (trade ", out$trade_version[vmis], ", denominator ",
                       out$shipments_version[vmis], ")")
  out$mismatch_note <- mism
  out$version_mismatch <- vmis
  # a ratio above 1 cannot be a share of consumption: it signals that the product-based trade code and the
  # establishment-based output measure do not cover the same goods
  over <- !is.na(out$import_penetration) & out$import_penetration > 1
  out$flag[over] <- paste0(out$flag[over], ";penetration_above_1_scope_mismatch")
  out
}

# Events (parsed yml lists) -> year table for vertical annotations.
cs_diag_industry_event_table <- function(events, keep = NULL) {
  out <- do.call(rbind, lapply(events, function(e) {
    data.frame(event_id = e$event_id, name = e$name, start_date = as.character(e$start_date),
               year = as.integer(substr(as.character(e$start_date), 1, 4)), stringsAsFactors = FALSE)
  }))
  if (!is.null(keep)) out <- out[out$event_id %in% keep, ]
  out$short <- sub("^EVT-", "", out$event_id)
  out[order(out$year, out$event_id), ]
}

# Ratios in overlap years between two editions of a series (e.g. NIPA SIC 1987 vs NAICS FTE): shows the
# scope break instead of splicing it away. a, b: data.frames with year, value.
cs_diag_industry_overlap <- function(a, b, label_a, label_b) {
  m <- merge(a[, c("year", "value")], b[, c("year", "value")], by = "year", suffixes = c("_a", "_b"))
  if (!nrow(m)) return(data.frame())
  data.frame(year = m$year, series_a = unname(label_a), value_a = m$value_a, series_b = unname(label_b),
             value_b = m$value_b, ratio_b_over_a = m$value_b / m$value_a, stringsAsFactors = FALSE, row.names = NULL)
}
