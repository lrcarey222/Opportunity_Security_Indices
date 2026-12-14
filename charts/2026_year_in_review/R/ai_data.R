# Chart family 2 (The financial and physical economies of AI): pure data transformations. No IO.
#
# Conventions
#   quarter keys are character "YYYYQn"; ai_qdate() turns them into the quarter's mid-point Date for plotting.
#   flows (capex, billings, electricity sales) are summed over trailing four quarters / twelve months (T4Q / T12M).
#   "2022 = 100" means: price indices and stocks -> mean of the four 2022 quarterly values = 100;
#   T4Q / T12M flows -> the calendar-2022 total (the T4Q value at 2022Q4) = 100.
#   Missing stays NA (never zero); a T4Q sum is NA unless all four quarters are present.

ai_quarter <- function(date) {
  date <- as.Date(date)
  if (!length(date)) return(character())
  paste0(format(date, "%Y"), "Q", (as.integer(format(date, "%m")) - 1L) %/% 3L + 1L)
}
ai_qdate <- function(q) {
  y <- as.integer(substr(q, 1, 4)); n <- as.integer(substr(q, 6, 6))
  as.Date(sprintf("%d-%02d-15", y, 3L * n - 1L))
}
ai_qend <- function(q) {
  y <- as.integer(substr(q, 1, 4)); n <- as.integer(substr(q, 6, 6))
  as.Date(ifelse(n == 4L, sprintf("%d-12-31", y), as.character(as.Date(sprintf("%d-%02d-01", y, 3L * n + 1L)) - 1)))
}
ai_qseq <- function(from, to) {
  y0 <- as.integer(substr(from, 1, 4)); n0 <- as.integer(substr(from, 6, 6))
  y1 <- as.integer(substr(to, 1, 4)); n1 <- as.integer(substr(to, 6, 6))
  k <- seq(y0 * 4L + n0 - 1L, y1 * 4L + n1 - 1L)
  paste0(k %/% 4L, "Q", k %% 4L + 1L)
}
ai_qlag <- function(q, k = 1L) {
  i <- as.integer(substr(q, 1, 4)) * 4L + as.integer(substr(q, 6, 6)) - 1L - k
  paste0(i %/% 4L, "Q", i %% 4L + 1L)
}

# Daily (or monthly) values -> quarterly mean. Returns data.frame(quarter, value, n_obs).
ai_quarterly_mean <- function(date, value) {
  ok <- !is.na(value)
  q <- ai_quarter(date[ok]); v <- value[ok]
  out <- stats::aggregate(v, list(quarter = q), function(z) c(mean = mean(z), n = length(z)))
  data.frame(quarter = out$quarter, value = out$x[, "mean"], n_obs = out$x[, "n"], stringsAsFactors = FALSE)
}

# Trailing sum over k consecutive periods of a regular series (NA unless all k present).
ai_trailing_sum <- function(x, k = 4L) {
  n <- length(x); out <- rep(NA_real_, n)
  if (n >= k) for (i in k:n) { w <- x[(i - k + 1L):i]; if (!anyNA(w)) out[i] <- sum(w) }
  out
}

# Monthly flow -> trailing-12-month sum at each quarter-end month. months: Date (first of month), value.
# Requires a complete, gap-free monthly run; returns data.frame(quarter, value, last_month).
ai_t12m_quarterly <- function(month, value) {
  o <- order(month); month <- as.Date(month[o]); value <- value[o]
  full <- seq(min(month), max(month), by = "month")
  v <- value[match(full, month)]
  t12 <- ai_trailing_sum(v, 12L)
  qe <- as.integer(format(full, "%m")) %% 3L == 0L
  data.frame(quarter = ai_quarter(full[qe]), value = t12[qe], last_month = full[qe], stringsAsFactors = FALSE)
}

# SEC XBRL duration facts -> discrete fiscal quarters.
# facts: data.frame(start, end, val, filed) for ONE concept and ONE company (all forms 10-Q / 10-K).
# Direct ~3-month facts are used where reported; otherwise quarters are derived by differencing the year-to-date
# facts that share the same fiscal-year start (Q2 = H1 - Q1, Q3 = 9M - H1, Q4 = FY - 9M).
# Each (start, end) pair keeps its most recently filed value (restatements win).
# Quarter label = calendar quarter containing the fiscal-quarter end date (Oracle's Aug/Nov/Feb/May quarters map to
# Q3/Q4/Q1/Q2: a one-month offset, documented in the notes).
ai_sec_quarters <- function(facts) {
  f <- facts[!is.na(facts$val) & !is.na(facts$start) & !is.na(facts$end), ]
  f$start <- as.Date(f$start); f$end <- as.Date(f$end)
  f <- f[order(f$start, f$end, f$filed, decreasing = c(FALSE, FALSE, TRUE), method = "radix"), ]
  f <- f[!duplicated(f[, c("start", "end")]), ]
  f$days <- as.numeric(f$end - f$start)
  direct <- f[f$days >= 80 & f$days <= 100, c("end", "val")]
  ytd <- f[f$days >= 80 & f$days <= 380, ]
  derived <- list()
  for (s in unique(as.character(ytd$start))) {
    g <- ytd[as.character(ytd$start) == s, ]; g <- g[order(g$end), ]
    prev <- c(0, utils::head(g$val, -1))
    first_ok <- g$days[1] <= 100   # the chain must start with a first-quarter fact
    if (!first_ok) next
    # differences are valid only between consecutive cumulative points roughly 3 months apart
    gap <- c(g$days[1], diff(as.numeric(g$end)))
    keep <- gap >= 80 & gap <= 100
    derived[[s]] <- data.frame(end = g$end[keep], val = (g$val - prev)[keep])
  }
  derived <- if (length(derived)) do.call(rbind, derived) else data.frame(end = as.Date(character()), val = numeric())
  all <- rbind(data.frame(end = direct$end, val = direct$val, how = rep("reported quarter", nrow(direct))),
               data.frame(end = derived$end, val = derived$val, how = rep("derived from YTD", nrow(derived))))
  all <- all[order(all$end, all$how != "reported quarter"), ]
  all <- all[!duplicated(all$end), ]
  data.frame(quarter = ai_quarter(all$end), period_end = all$end, value = all$val, method = all$how, stringsAsFactors = FALSE)
}

# Index a quarterly series to 2022 = 100 (see header for the flow/stock rule). base: "2022avg" or a quarter key.
ai_index_q <- function(quarter, value, base = "2022avg", flow = FALSE) {
  if (identical(base, "2022avg")) {
    mask <- if (flow) quarter == "2022Q4" else substr(quarter, 1, 4) == "2022"
    if (!flow && sum(mask & !is.na(value)) < 4) return(rep(NA_real_, length(value)))
  } else mask <- quarter == base
  yir_index(value, mask)
}

# Growth helpers.
ai_pct_change <- function(x, base) 100 * (x / base - 1)
ai_cagr <- function(x0, x1, years) (x1 / x0)^(1 / years) - 1

# Installed-capacity stock at each date from an EIA-860M generator inventory.
# gens: data.frame(mw, op_date, ret_date) with ret_date NA for units still operating (Operating + Retired sheets).
# A unit counts at date d when op_date <= d and (ret_date is NA or ret_date > d). Uprates/derates are not tracked.
ai_capacity_stock <- function(gens, dates) {
  vapply(as.Date(dates), function(d) sum(gens$mw[gens$op_date <= d & (is.na(gens$ret_date) | gens$ret_date > d)], na.rm = TRUE), numeric(1))
}

# EIA technology -> broad group used in the capacity charts.
ai_tech_group <- function(tech) {
  t <- tolower(tech)
  out <- ifelse(grepl("solar", t), "Solar",
         ifelse(grepl("wind", t), "Wind",
         ifelse(grepl("batter|storage|flywheel", t), "Battery storage",
         ifelse(grepl("natural gas|landfill|other gases", t), "Gas",
         ifelse(grepl("nuclear", t), "Nuclear",
         ifelse(grepl("coal", t), "Coal",
         ifelse(grepl("hydro|pumped", t), "Hydro",
         ifelse(grepl("geothermal", t), "Geothermal", "Other"))))))))
  out
}
# "Firm" in this family = dispatchable thermal + hydro + geothermal (NOT an ELCC/accredited-capacity measure).
ai_is_firm <- function(group) group %in% c("Gas", "Nuclear", "Coal", "Hydro", "Geothermal", "Other")

# Long table helper: stack named series with category labels.
ai_stack <- function(...) { l <- list(...); do.call(rbind, l) }
