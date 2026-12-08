# Subsidy value over time and changes of government (pure, no IO). Inputs: scripts/53's subsidy_gdp_by_year.csv
# (country, measure, type, usd, year, pct_gdp) and data/reference/political/executive_orientation.csv (iso3, country,
# year, head_of_government, party, bloc: L left / centre-left, C centrist or technocratic, R right / centre-right,
# N no competitive party system; coded for whoever held office for most of the calendar year).

AP_YEARS <- 2018:2025                     # ledgers are researched from 2018; before that only IEA RD&D exists
AP_SERIES_START <- c("United States" = 2021, "India" = 2019)   # US tracker tax expenditures begin FY2021; India's ledger and RD&D begin 2019
AP_BLOC_LABEL <- c(L = "Left / centre-left", C = "Centrist or technocratic", R = "Right / centre-right", N = "No party competition")

# Net support (set-aside segments excluded) by country and year, share of GDP. RD&D: a country's RD&D is used only if
# it has at least `min_rdd_years` years of it (China's single 2018 ledger row would fake a drop), and years after the
# last reported IEA year are filled with the last value (IEA publishes with a lag), flagged in rdd_filled.
ap_net_series <- function(by_year, years = AP_YEARS, start = AP_SERIES_START, min_rdd_years = 4) {
  x <- by_year[!(by_year$type %in% AS_SET_ASIDE_TYPES) & by_year$year %in% years & !is.na(by_year$pct_gdp), , drop = FALSE]
  x$country <- sub("^Turkiye$", "Türkiye", x$country)
  rdd <- x[x$type == "RD&D", , drop = FALSE]; oth <- x[x$type != "RD&D", , drop = FALSE]
  grid <- expand.grid(country = unique(x$country), year = years, stringsAsFactors = FALSE)
  a <- stats::aggregate(pct_gdp ~ country + year, data = oth, FUN = sum)
  grid$other <- a$pct_gdp[match(paste(grid$country, grid$year), paste(a$country, a$year))]
  r <- stats::aggregate(pct_gdp ~ country + year, data = rdd, FUN = sum)
  grid$rdd <- r$pct_gdp[match(paste(grid$country, grid$year), paste(r$country, r$year))]
  grid$rdd_filled <- FALSE
  for (cn in unique(grid$country)) {
    k <- which(grid$country == cn); k <- k[order(grid$year[k])]
    obs <- k[!is.na(grid$rdd[k])]
    if (length(obs) < min_rdd_years) { grid$rdd[k] <- 0; next }
    last <- max(obs); tail_k <- k[grid$year[k] > grid$year[last] & is.na(grid$rdd[k])]
    grid$rdd[tail_k] <- grid$rdd[last]; grid$rdd_filled[tail_k] <- TRUE
  }
  grid$other[is.na(grid$other)] <- 0; grid$rdd[is.na(grid$rdd)] <- 0
  grid$net_pct <- grid$other + grid$rdd
  st <- start[grid$country]; grid$complete <- is.na(st) | grid$year >= st
  grid[order(grid$country, grid$year), c("country", "year", "net_pct", "rdd_filled", "complete")]
}

# Changes of governing bloc between consecutive years (the year given is the first year coded to the new bloc).
ap_turnovers <- function(exec) {
  exec <- exec[order(exec$country, exec$year), ]
  out <- do.call(rbind, lapply(split(exec, exec$country), function(e) {
    k <- which(e$bloc[-1] != e$bloc[-nrow(e)]) + 1
    if (!length(k)) return(NULL)
    data.frame(country = e$country[k], year = e$year[k], from = e$bloc[k - 1], to = e$bloc[k],
               from_head = e$head_of_government[k - 1], to_head = e$head_of_government[k], stringsAsFactors = FALSE)
  }))
  out$direction <- ifelse(out$to == "R" & out$from != "R", "Shift to the right",
                   ifelse(out$to == "L" & out$from != "L", "Shift to the left", "To or from the centre"))
  out
}

# Before/after comparison for each change: mean net share of GDP in the `window` complete years before the change and
# in the `window` years from the change (shifted by `lag` years to allow for payments that follow enactment), less the
# median change of every other country with complete data over the same years (the G20-wide trend). Changes are
# log ratios, so the result reads as "% above or below the trend".
ap_turnover_effects <- function(series, turns, window = 2, lag = 0) {
  s <- series[series$complete, , drop = FALSE]
  mean_in <- function(cn, yrs) { v <- s$net_pct[s$country == cn & s$year %in% yrs]; if (length(v)) mean(v) else NA_real_ }
  out <- do.call(rbind, lapply(seq_len(nrow(turns)), function(i) {
    t <- turns$year[i]; pre <- (t - window):(t - 1); post <- (t + lag):(t + lag + window - 1)
    b <- mean_in(turns$country[i], pre); a <- mean_in(turns$country[i], post)
    others <- setdiff(unique(s$country), turns$country[i])
    d_oth <- vapply(others, function(cn) log(mean_in(cn, post) / mean_in(cn, pre)), numeric(1))
    d_oth <- d_oth[is.finite(d_oth)]
    data.frame(turns[i, ], before = b, after = a, change = log(a / b), trend = stats::median(d_oth),
               n_post = sum(s$country == turns$country[i] & s$year %in% post), stringsAsFactors = FALSE)
  }))
  out$excess <- 100 * (exp(out$change - out$trend) - 1)   # % above (+) or below (-) the G20 trend
  out[is.finite(out$change), ]
}

# Panel test: log net share of GDP on a right-of-centre head of government (left / centre-left the baseline), country
# and year fixed effects (the year effects absorb shared shocks such as the IRA, REPowerEU and recovery funds),
# standard errors clustered by country. Centrist and no-party years and incomplete years are dropped. lag = 1 uses
# last year's government (payments trail enactment). `drop`: countries left out (a sensitivity test).
ap_panel <- function(series, exec, lag = 0, drop = character()) {
  e <- exec[exec$bloc %in% c("L", "R"), c("country", "year", "bloc")]; e$year <- e$year + lag
  d <- merge(series[series$complete & series$net_pct > 0 & !(series$country %in% drop), ], e, by = c("country", "year"))
  d$right <- as.integer(d$bloc == "R")
  m <- stats::lm(log(net_pct) ~ right + factor(country) + factor(year), data = d)
  v <- sandwich::vcovCL(m, cluster = d$country)
  co <- stats::coef(m)[["right"]]; se <- sqrt(v["right", "right"])
  sw <- sum(tapply(d$right, d$country, function(x) length(unique(x)) > 1))
  data.frame(lag = lag, dropped = paste(drop, collapse = ", "), coef = co, se = se, pct = 100 * (exp(co) - 1),
             lo = 100 * (exp(co - 1.96 * se) - 1), hi = 100 * (exp(co + 1.96 * se) - 1), p = 2 * stats::pnorm(-abs(co / se)),
             n = nrow(d), countries = length(unique(d$country)), switchers = sw, stringsAsFactors = FALSE)
}

# Cards ---------------------------------------------------------------------------------------------------------------
AP_BLOC_FILL <- c(L = "#dcefef", C = "#eef0f3", R = "#f7ead0", N = "#ffffff")

# Incomplete years plus each such country's first complete year (so the dashed line meets the solid one).
ap_incomplete_segment <- function(series) {
  cn <- as.character(series$country); inc <- unique(cn[!series$complete])
  first <- vapply(inc, function(k) min(series$year[cn == k & series$complete]), numeric(1))
  series[cn %in% inc & (!series$complete | series$year == first[cn]), ]
}

ap_plot_series <- function(series, exec, ink, family = "", line_col = "#f58229", order = NULL) {
  series$country <- factor(series$country, levels = if (is.null(order)) unique(series$country) else order)
  bg <- exec[exec$country %in% levels(series$country) & exec$year %in% unique(series$year), c("country", "year", "bloc")]
  bg$country <- factor(bg$country, levels = levels(series$country))
  ggplot2::ggplot(series, ggplot2::aes(year, net_pct)) +
    ggplot2::geom_rect(data = bg, ggplot2::aes(xmin = year - 0.5, xmax = year + 0.5, ymin = -Inf, ymax = Inf, fill = bloc),
                       inherit.aes = FALSE) +
    ggplot2::geom_line(data = ap_incomplete_segment(series), ggplot2::aes(group = country), colour = ink[["placeholder"]],
                       linetype = "22", linewidth = 0.5) +
    ggplot2::geom_line(data = series[series$complete, ], colour = line_col, linewidth = 0.8) +
    ggplot2::geom_point(data = series[series$complete, ], colour = line_col, size = 0.9) +
    ggplot2::facet_wrap(~country, ncol = 4, scales = "free_y") +
    ggplot2::scale_fill_manual(values = AP_BLOC_FILL, breaks = c("L", "C", "R"), labels = AP_BLOC_LABEL[c("L", "C", "R")]) +
    ggplot2::scale_x_continuous(breaks = c(2018, 2021, 2025), labels = c("'18", "'21", "'25"), expand = c(0, 0)) +
    ggplot2::scale_y_continuous(labels = function(x) paste0(format(x, drop0trailing = TRUE, trim = TRUE), "%"), limits = c(0, NA),
                                expand = ggplot2::expansion(mult = c(0, 0.08)), n.breaks = 3) +
    ggplot2::labs(x = NULL, y = NULL) + acp_theme(ink, base = 8.2, family = family, grid = "y") +
    ggplot2::theme(strip.text = ggplot2::element_text(colour = ink[["primary"]], face = "bold", hjust = 0, size = 7.8),
                   panel.spacing.x = ggplot2::unit(0.7, "lines"), panel.spacing.y = ggplot2::unit(0.45, "lines"),
                   axis.text = ggplot2::element_text(size = 6.8))
}

ap_plot_turnovers <- function(eff, ink, family = "", cap = 300) {
  eff$label <- sprintf("%s %d: %s → %s", eff$country, eff$year, eff$from, eff$to)
  eff$txt <- ifelse(eff$excess > cap, sprintf("%+.0f%% (cut)", eff$excess), sprintf("%+.0f%%", eff$excess))
  eff$excess <- pmin(eff$excess, cap)   # Italy 2021 (Draghi paying out the Superbonus) would flatten every other bar
  eff <- eff[order(eff$excess), ]; eff$label <- factor(eff$label, levels = eff$label)
  cols <- c("Shift to the right" = "#c08a00", "Shift to the left" = "#2a9d9e", "To or from the centre" = "#9ca3af")
  ggplot2::ggplot(eff, ggplot2::aes(excess, label, colour = direction)) +
    ggplot2::geom_vline(xintercept = 0, colour = ink[["secondary"]], linewidth = 0.4) +
    ggplot2::geom_segment(ggplot2::aes(x = 0, xend = excess, yend = label), linewidth = 1.1) +
    ggplot2::geom_point(ggplot2::aes(shape = n_post < 2), size = 2.8, stroke = 1.1, fill = "white") +
    ggplot2::geom_text(ggplot2::aes(label = txt, hjust = ifelse(excess >= 0, -0.35, 1.35)),
                       size = acp_pt(7.6), colour = ink[["primary"]], family = family, show.legend = FALSE) +
    ggplot2::scale_colour_manual(values = cols, breaks = names(cols)) +
    ggplot2::scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 21), guide = "none") +
    ggplot2::scale_x_continuous(labels = function(x) sprintf("%+.0f%%", x), expand = ggplot2::expansion(mult = c(0.12, 0.3))) +
    ggplot2::labs(x = "Net support in the two years after the change vs the two years before, relative to the G20 trend", y = NULL) +
    acp_theme(ink, family = family) + ggplot2::theme(axis.title.x = ggplot2::element_text(size = 7.6))
}
