# Chart family 1 (Hormuz and the electrification response): pure data functions. No IO - scripts/10_hormuz_data.R
# reads the raw files and passes data frames in; scripts write the results.

`%||%` <- function(a, b) if (is.null(a)) b else a

# First day of the month for a Date vector.
hz_month <- function(d) as.Date(format(as.Date(d), "%Y-%m-01"))
# Add k months to first-of-month dates.
hz_add_months <- function(d, k) {
  d <- as.POSIXlt(hz_month(d)); d$mon <- d$mon + k; as.Date(d)
}
# Whole-month difference b - a.
hz_month_diff <- function(a, b) {
  a <- as.POSIXlt(hz_month(a)); b <- as.POSIXlt(hz_month(b))
  (b$year - a$year) * 12 + (b$mon - a$mon)
}

# ---- Prices ---------------------------------------------------------------------------------------------------------
# FRED csv (date, value) -> monthly mean. Daily/weekly series are averaged over the observations in each month;
# months with fewer than `min_obs` observations are dropped (missing, never zero).
hz_fred_monthly <- function(df, series, unit, label, min_obs = 1) {
  names(df)[1:2] <- c("date", "value")
  df$date <- as.Date(df$date); df$value <- suppressWarnings(as.numeric(df$value))
  df <- df[!is.na(df$value) & !is.na(df$date), ]
  df$month <- hz_month(df$date)
  agg <- stats::aggregate(value ~ month, df, function(v) c(mean = mean(v), n = length(v)))
  out <- data.frame(date = agg$month, value = agg$value[, "mean"], n_obs = agg$value[, "n"])
  out <- out[out$n_obs >= min_obs, ]
  out$series <- series; out$unit <- unit; out$label <- label
  out[order(out$date), c("date", "series", "label", "unit", "value", "n_obs")]
}

# Index each series to the mean of its values in [base_start, base_end] (=100).
hz_index_prices <- function(p, base_start, base_end) {
  base_start <- as.Date(base_start); base_end <- as.Date(base_end)
  do.call(rbind, lapply(split(p, p$series), function(s) {
    s$index <- yir_index(s$value, s$date >= base_start & s$date <= base_end); s
  }))
}

# ---- EV sales (Ember monthly EV sales) -------------------------------------------------------------------------------
# Long Ember file -> one row per area x month with bev, phev, ev, all registrations and shares (%).
# Quarterly-only areas (Canada, South Africa) are dropped. Area codes: ISO3, "EU", "World".
hz_ev_tidy <- function(raw) {
  raw <- raw[raw[["Data frequency"]] == "Monthly", ]
  iso <- raw[["ISO 3 code"]]; iso[is.na(iso) | iso == ""] <- raw[["Area"]][is.na(iso) | iso == ""]
  raw$iso <- iso
  keep <- c("Battery electric" = "bev", "Plug-in hybrid" = "phev", "Electric vehicle (BEV+PHEV)" = "ev", "All drivetrains" = "all")
  raw <- raw[raw$Drivetrain %in% names(keep), ]
  raw$var <- unname(keep[raw$Drivetrain])
  raw$reg <- suppressWarnings(as.numeric(raw$Registrations))
  w <- stats::reshape(raw[, c("iso", "Area", "Date", "var", "reg")], idvar = c("iso", "Area", "Date"), timevar = "var",
                      direction = "wide")
  names(w) <- sub("^reg\\.", "", names(w))
  for (v in unname(keep)) if (!v %in% names(w)) w[[v]] <- NA_real_
  out <- data.frame(iso = w$iso, area = w$Area, date = as.Date(w$Date), bev = w$bev, phev = w$phev, ev = w$ev, all = w$all)
  reg <- unique(raw[, c("iso", "Ember region", "ASEAN member", "EU member")])
  out$region <- reg[["Ember region"]][match(out$iso, reg$iso)]
  out$asean <- reg[["ASEAN member"]][match(out$iso, reg$iso)] %in% c("True", TRUE)
  out$eu_member <- reg[["EU member"]][match(out$iso, reg$iso)] %in% c("True", TRUE)
  out$share_ev <- ifelse(out$all > 0, 100 * out$ev / out$all, NA_real_)
  out$share_bev <- ifelse(out$all > 0, 100 * out$bev / out$all, NA_real_)
  out <- out[order(out$iso, out$date), ]
  rownames(out) <- NULL
  out
}

# Sum several areas into one aggregate, only for months where every member reports (no partial sums).
hz_ev_aggregate <- function(ev, members, iso, area, region = NA_character_) {
  x <- ev[ev$iso %in% members, ]
  if (!nrow(x)) return(ev[0, ])
  cnt <- table(x$date)
  full <- as.Date(names(cnt)[cnt == length(members)])
  x <- x[x$date %in% full, ]
  s <- function(v) stats::aggregate(x[[v]], list(date = x$date), function(z) if (any(is.na(z))) NA_real_ else sum(z))$x
  dates <- sort(unique(x$date))
  out <- data.frame(iso = iso, area = area, date = dates, bev = s("bev"), phev = s("phev"), ev = s("ev"), all = s("all"),
                    region = region, asean = FALSE, eu_member = FALSE)
  out$share_ev <- ifelse(out$all > 0, 100 * out$ev / out$all, NA_real_)
  out$share_bev <- ifelse(out$all > 0, 100 * out$bev / out$all, NA_real_)
  out
}

# Add derived monthly metrics per area: YoY growth of EV sales (%), YoY change of EV share (pp), rolling 3-month
# share (registration-weighted; NA unless all 3 months present).
hz_ev_metrics <- function(ev) {
  do.call(rbind, lapply(split(ev, ev$iso), function(x) {
    x <- x[order(x$date), ]
    prev <- match(hz_add_months(x$date, -12), x$date)
    x$ev_yoy_pct <- ifelse(!is.na(prev) & x$ev[prev] > 0, 100 * (x$ev / x$ev[prev] - 1), NA_real_)
    x$bev_yoy_pct <- ifelse(!is.na(prev) & x$bev[prev] > 0, 100 * (x$bev / x$bev[prev] - 1), NA_real_)
    x$all_yoy_pct <- ifelse(!is.na(prev) & x$all[prev] > 0, 100 * (x$all / x$all[prev] - 1), NA_real_)
    x$share_ev_yoy_pp <- x$share_ev - x$share_ev[prev]
    r3 <- function(v) sapply(seq_along(x$date), function(i) {
      k <- match(hz_add_months(x$date[i], -(0:2)), x$date)
      if (any(is.na(k)) || any(is.na(v[k]))) NA_real_ else sum(v[k])
    })
    ev3 <- r3(x$ev); all3 <- r3(x$all)
    x$share_ev_r3 <- ifelse(!is.na(all3) & all3 > 0, 100 * ev3 / all3, NA_real_)
    prev3 <- match(hz_add_months(x$date, -12), x$date)
    x$share_ev_r3_yoy_pp <- x$share_ev_r3 - x$share_ev_r3[prev3]
    x
  }))
}

# Registration-weighted EV share (%) over a window of months; NA if any month in the window is missing.
hz_window_share <- function(x, start, end, num = "ev", den = "all") {
  months <- seq(hz_month(start), hz_month(end), by = "month")
  k <- match(months, x$date)
  if (any(is.na(k)) || any(is.na(x[[num]][k])) || any(is.na(x[[den]][k]))) return(NA_real_)
  d <- sum(x[[den]][k]); if (d <= 0) return(NA_real_)
  100 * sum(x[[num]][k]) / d
}
hz_window_sum <- function(x, start, end, v = "ev") {
  months <- seq(hz_month(start), hz_month(end), by = "month")
  k <- match(months, x$date)
  if (any(is.na(k)) || any(is.na(x[[v]][k]))) return(NA_real_)
  sum(x[[v]][k])
}

# Before/after comparison for one area. For each window, the year-on-year change in the window's EV share (pp) and
# in EV sales (%), comparing the same calendar months a year earlier (handles seasonality and Lunar New Year when
# Jan+Feb fall in the same window). acceleration_pp = post YoY pp change - pre YoY pp change (a difference in
# differences over time: positive means EV share was rising faster after the shock than before it).
hz_before_after <- function(x, pre_start, pre_end, post_start, post_end) {
  sh <- function(a, b) hz_window_share(x, a, b)
  su <- function(a, b) hz_window_sum(x, a, b)
  pre_now <- sh(pre_start, pre_end); pre_ly <- sh(hz_add_months(pre_start, -12), hz_add_months(pre_end, -12))
  post_now <- sh(post_start, post_end); post_ly <- sh(hz_add_months(post_start, -12), hz_add_months(post_end, -12))
  g <- function(a, b) { n <- su(a, b); l <- su(hz_add_months(a, -12), hz_add_months(b, -12))
    if (is.na(n) || is.na(l) || l <= 0) NA_real_ else 100 * (n / l - 1) }
  data.frame(pre_share = pre_now, post_share = post_now,
             pre_yoy_pp = pre_now - pre_ly, post_yoy_pp = post_now - post_ly,
             acceleration_pp = (post_now - post_ly) - (pre_now - pre_ly),
             level_change_pp = post_now - pre_now,
             pre_sales_yoy_pct = g(pre_start, pre_end), post_sales_yoy_pct = g(post_start, post_end))
}

# Deviation from a pre-crisis trend: fit share_ev ~ linear time + calendar-month dummies on [fit_start, fit_end],
# predict [eval_start, eval_end]; return mean observed - predicted (pp) and the fitted series. Requires >= 24 months.
hz_trend_fit <- function(x, fit_start, fit_end, eval_start, eval_end, seasonal = TRUE, y = "share_ev") {
  x <- x[!is.na(x[[y]]), ]
  fit <- x[x$date >= as.Date(fit_start) & x$date <= as.Date(fit_end), ]
  if (nrow(fit) < 24) return(NULL)
  fit$t <- hz_month_diff(as.Date(fit_start), fit$date); fit$m <- factor(format(fit$date, "%m"), levels = sprintf("%02d", 1:12))
  f <- if (seasonal) stats::as.formula(paste(y, "~ t + m")) else stats::as.formula(paste(y, "~ t"))
  mod <- stats::lm(f, data = fit)
  ev <- x[x$date >= as.Date(fit_start) & x$date <= as.Date(eval_end), ]
  ev$t <- hz_month_diff(as.Date(fit_start), ev$date); ev$m <- factor(format(ev$date, "%m"), levels = sprintf("%02d", 1:12))
  ev$pred <- stats::predict(mod, newdata = ev)
  ev$resid <- ev[[y]] - ev$pred
  w <- ev$date >= as.Date(eval_start) & ev$date <= as.Date(eval_end)
  list(series = ev[, c("iso", "date", y, "pred", "resid")], deviation_pp = mean(ev$resid[w]), n_eval = sum(w),
       fit_rmse = sqrt(mean(stats::residuals(mod)^2)), slope_pp_per_year = 12 * unname(stats::coef(mod)[["t"]]))
}

# Align a monthly series on a shock onset month: rel_month = months since onset (onset month = 0).
hz_align <- function(df, onset, crisis, from = -6, to = 9) {
  df$rel_month <- hz_month_diff(as.Date(onset), df$date)
  df <- df[df$rel_month >= from & df$rel_month <= to, ]
  df$crisis <- crisis
  df
}

# ---- Exposure (1C) -------------------------------------------------------------------------------------------------
# Net import dependence for oil and gas from OWID energy data (EI Statistical Review), in energy terms (TWh):
# (consumption - production) / consumption, floored at 0 for exporters (reported raw as well).
hz_import_dependence <- function(owid, isos, year) {
  x <- owid[owid$iso_code %in% isos & owid$year == year, ]
  num <- function(v) suppressWarnings(as.numeric(x[[v]]))
  oc <- num("oil_consumption"); op <- num("oil_production"); gc <- num("gas_consumption"); gp <- num("gas_production")
  op[is.na(op) & !is.na(oc)] <- 0; gp[is.na(gp) & !is.na(gc)] <- 0   # no recorded production -> none (EI lists producers)
  data.frame(iso = x$iso_code, year = year, oil_cons_twh = oc, gas_cons_twh = gc,
             oil_net_import_raw = (oc - op) / oc, gas_net_import_raw = ifelse(gc > 0, (gc - gp) / gc, NA_real_),
             og_net_import_raw = (oc + ifelse(is.na(gc), 0, gc) - op - ifelse(is.na(gp), 0, gp)) / (oc + ifelse(is.na(gc), 0, gc)),
             oil_gas_share_primary = (oc + ifelse(is.na(gc), 0, gc)) / num("primary_energy_consumption"))
}

# Hormuz-route exposure: share of oil + gas consumption met by imports from the Gulf producers whose exports transit
# the strait. = sum over fuels of consumption_f * max(net import dependence_f, 0) * Gulf share of imports_f (by value),
# divided by oil + gas consumption. Value shares proxy volume shares.
hz_hormuz_exposure <- function(dep, gulf) {
  m <- merge(dep, gulf, by = "iso", all.x = TRUE)
  clamp <- function(v) pmin(pmax(v, 0), 1)
  oil_exp <- m$oil_cons_twh * clamp(m$oil_net_import_raw) * m$oil_gulf_share
  gas_exp <- ifelse(is.na(m$gas_cons_twh), 0, m$gas_cons_twh) * clamp(ifelse(is.na(m$gas_net_import_raw), 0, m$gas_net_import_raw)) *
    ifelse(is.na(m$lng_gulf_share), 0, m$lng_gulf_share)
  m$hormuz_exposure <- (oil_exp + gas_exp) / (m$oil_cons_twh + ifelse(is.na(m$gas_cons_twh), 0, m$gas_cons_twh))
  m$og_net_import <- clamp(m$og_net_import_raw)
  m
}

# ---- China clean-tech exports (Ember) -------------------------------------------------------------------------------
# Monthly exports (USD) by technology group for destinations other than China, by destination region.
hz_cn_exports_monthly <- function(ce, groups) {
  ce <- ce[ce[["Area type"]] == "Country or economy", ]
  ce$group <- NA_character_
  for (g in names(groups)) {
    r <- groups[[g]]
    hit <- ce[["Commodity category"]] %in% r$category
    if (!is.null(r$sub)) hit <- hit & ce[["Commodity sub-category"]] %in% r$sub
    ce$group[hit & is.na(ce$group)] <- g
  }
  ce <- ce[!is.na(ce$group), ]
  ce$usd <- suppressWarnings(as.numeric(ce[["Amount (USD)"]]))
  ce$Region[is.na(ce$Region) | ce$Region == ""] <- "Other"
  agg <- stats::aggregate(usd ~ Date + group + Region, ce, sum, na.action = stats::na.pass)
  names(agg) <- c("date", "group", "region", "usd")
  agg$date <- as.Date(agg$date)
  agg[order(agg$group, agg$region, agg$date), ]
}

# YoY growth (%) of a monthly value within groups (group columns given by `by`).
hz_yoy <- function(df, v = "usd", by = c("group", "region")) {
  key <- do.call(paste, c(df[by], sep = "|"))
  prevkey <- paste(key, hz_add_months(df$date, -12))
  thiskey <- paste(key, df$date)
  prev <- df[[v]][match(prevkey, thiskey)]
  ifelse(!is.na(prev) & prev > 0, 100 * (df[[v]] / prev - 1), NA_real_)
}

# ---- Before/after table across areas and windows (1B, 1C) -----------------------------------------------------------
# windows: named list of c(pre_start, pre_end, post_start, post_end).
hz_compare_table <- function(ev, isos, windows) {
  do.call(rbind, lapply(names(windows), function(wn) {
    w <- windows[[wn]]
    do.call(rbind, lapply(isos, function(i) {
      x <- ev[ev$iso == i, ]
      if (!nrow(x)) return(NULL)
      cbind(data.frame(iso = i, area = x$area[1], window = wn, pre = paste(format(as.Date(w[1]), "%b %Y"), format(as.Date(w[2]), "%b %Y"), sep = "-"),
                       post = paste(format(as.Date(w[3]), "%b %Y"), format(as.Date(w[4]), "%b %Y"), sep = "-")),
            hz_before_after(x, w[1], w[2], w[3], w[4]))
    }))
  }))
}

# Trend-deviation table: mean observed - predicted EV share (pp) over the eval window, per area.
hz_trend_table <- function(ev, isos, fit_start, fit_end, eval_start, eval_end, seasonal = TRUE) {
  do.call(rbind, lapply(isos, function(i) {
    r <- hz_trend_fit(ev[ev$iso == i, ], fit_start, fit_end, eval_start, eval_end, seasonal = seasonal)
    if (is.null(r)) return(NULL)
    data.frame(iso = i, deviation_pp = r$deviation_pp, n_eval = r$n_eval, fit_rmse_pp = r$fit_rmse, slope_pp_per_year = r$slope_pp_per_year)
  }))
}

# Spearman and (optionally weighted) Pearson correlation, NA-safe.
hz_cor <- function(x, y, w = NULL) {
  k <- !is.na(x) & !is.na(y) & (is.null(w) | !is.na(w %||% 0))
  if (sum(k) < 4) return(c(n = sum(k), spearman = NA, pearson = NA, pearson_w = NA))
  pw <- if (is.null(w)) NA_real_ else stats::cov.wt(cbind(x[k], y[k]), wt = w[k] / sum(w[k]), cor = TRUE)$cor[1, 2]
  c(n = sum(k), spearman = stats::cor(x[k], y[k], method = "spearman"), pearson = stats::cor(x[k], y[k]), pearson_w = pw)
}
