# Chart family 2 (The financial and physical economies of AI): series catalogue, index assembly and chart builders.
# Pure: no IO. Colours come from YIR_INK / YIR_COL / yir_country_col at call time (set per ground by yir_render).

AI_SERIES <- data.frame(
  series_id = c("eq_SOX", "eq_NDX", "eq_SPX", "eq_NQINTEL",
                "capex_big4", "capex_big4_orcl", "capex_CRWV", "vip_data_center", "semi_world", "vip_mfg_computer", "vip_mfg_total",
                "elec_us_sales", "elec_va_commercial", "elec_dcstates_commercial", "ember_usa_gen", "cap_us_total", "cap_us_firm",
                "peak_us48", "vip_electric"),
  label = c("Semiconductor stocks (SOX)", "Nasdaq-100", "S&P 500", "AI stocks (Nasdaq CTA AI index)",
            "Hyperscaler capex (MSFT, GOOGL, AMZN, META)", "Hyperscaler capex + Oracle", "CoreWeave capex",
            "US data-centre construction", "Chip-equipment sales (world)", "US chip & electronics factory construction",
            "US manufacturing construction (all)",
            "US electricity sales", "Virginia commercial electricity sales", "Commercial electricity sales, 10 data-centre states",
            "US electricity generation", "US generating capacity", "US dispatchable capacity", "US peak demand (Lower 48)",
            "US private electric-power construction"),
  short = c("Chip stocks (SOX)", "Nasdaq-100", "S&P 500", "AI stocks (CTA AI)",
            "Hyperscaler capex", "Hyperscaler + Oracle capex", "CoreWeave capex", "Data-centre construction", "Chip-equipment sales",
            "Chip/electronics factory construction", "All factory construction",
            "US electricity sales", "Virginia commercial sales", "Data-centre-state commercial sales", "US generation",
            "US generating capacity", "US dispatchable capacity", "US peak demand", "Electric-power construction"),
  category = c(rep("Financial", 4), rep("Investment", 7), rep("Electricity", 8)),
  publication = c(TRUE, FALSE, TRUE, FALSE, TRUE, FALSE, FALSE, TRUE, TRUE, FALSE, FALSE, TRUE, TRUE, FALSE, FALSE, TRUE, FALSE, FALSE, FALSE),
  stringsAsFactors = FALSE)
AI_CATS <- c("Financial", "Investment", "Electricity")
AI_CAT_TITLE <- c(Financial = "Financial economy", Investment = "Industrial investment", Electricity = "Electricity infrastructure")

ai_cat_col <- function(cat) unname(c(Financial = YIR_COL[["financial"]], Investment = YIR_COL[["investment"]],
                                     Electricity = YIR_COL[["electricity"]])[cat])
# k-th shade (1 = full colour) of a category colour, mixed toward the ground for lighter variants.
ai_shade <- function(col, k, n = 4) {
  if (k <= 1) return(col)
  # lightest shade stays at most ~55% of the way to the ground colour, so every line remains legible
  grDevices::colorRampPalette(c(col, YIR_INK[["surface"]]))(round(1.8 * n) + 1)[k]
}

# Build the indexed long table. raw: quarterly_series_raw (series_id, quarter, value, kind).
# base: "2022avg" (default; T4Q flows -> calendar 2022 = 100) or a quarter key such as "2022Q1".
# deflator: optional data.frame(quarter, price_level) to convert nominal USD series to real (prices and flows in USD).
ai_build_index <- function(raw, series = AI_SERIES, base = "2022avg", deflator = NULL, from = "2022Q1", to = "2026Q3") {
  out <- lapply(series$series_id, function(id) {
    z <- raw[raw$series_id == id, ]
    if (!nrow(z)) return(NULL)
    z <- z[order(z$quarter), ]
    v <- z$value
    usd <- grepl("^(eq_|capex_|vip_|semi_)", id)
    if (!is.null(deflator) && usd) v <- v / deflator$price_level[match(z$quarter, deflator$quarter)]
    idx <- ai_index_q(z$quarter, v, base = base, flow = z$kind[1] == "flow_t4q")
    data.frame(series_id = id, quarter = z$quarter, value = z$value, index = idx, stringsAsFactors = FALSE)
  })
  d <- do.call(rbind, out)
  d <- d[d$quarter >= from & d$quarter <= to, ]
  d <- merge(d, series, by = "series_id")
  d$date <- ai_qdate(d$quarter)
  d$category <- factor(d$category, AI_CATS)
  d[order(d$category, d$series_id, d$quarter), ]
}

# Latest non-missing point of each series.
ai_last <- function(d, col = "index") {
  d <- d[!is.na(d[[col]]), ]
  d <- d[order(d$series_id, d$quarter), ]
  d[!duplicated(d$series_id, fromLast = TRUE), ]
}

# Assign a colour per series: category colour, shaded within category by rank of the latest index.
ai_series_cols <- function(d) {
  l <- ai_last(d)
  l <- l[order(l$category, -l$index), ]
  l$k <- stats::ave(seq_len(nrow(l)), l$category, FUN = seq_along)
  l$n <- stats::ave(seq_len(nrow(l)), l$category, FUN = length)
  stats::setNames(mapply(function(c, k, n) ai_shade(ai_cat_col(c), k, max(3, n + 1)), as.character(l$category), l$k, l$n), l$series_id)
}

# Event markers with per-event label side (events$hjust: 0 = label right of the line, 1 = left).
ai_event_layer <- function(events, family = "", size = 7) {
  if (is.null(events) || !nrow(events)) return(list())
  if (is.null(events$hjust)) events$hjust <- 0
  events$nx <- ifelse(events$hjust > 0.5, -8, 8)
  list(ggplot2::geom_vline(data = events, ggplot2::aes(xintercept = date), colour = YIR_COL[["event"]], linewidth = 0.35,
                           linetype = "22"),
       ggplot2::geom_text(data = events, ggplot2::aes(x = date + nx, y = Inf, label = label, hjust = hjust), colour = YIR_COL[["event"]],
                          vjust = 1.2, size = yir_pt(size), family = family, inherit.aes = FALSE, lineheight = 0.9))
}

ai_x_scale <- function(limits, right_pad_days = 0) {
  ggplot2::scale_x_date(limits = c(limits[1], limits[2] + right_pad_days), breaks = as.Date(paste0(2022:2026, "-01-01")),
                        date_labels = "%Y", expand = ggplot2::expansion(mult = c(0.01, 0)))
}

# Direct end labels (ggrepel when available).
ai_end_labels <- function(lab, family, size = 7.5, xnudge = 25, xlim_right = NULL, log = FALSE) {
  if (requireNamespace("ggrepel", quietly = TRUE)) {
    ggrepel::geom_text_repel(data = lab, ggplot2::aes(x = date, y = index, label = txt, colour = series_id), hjust = 0,
                             direction = "y", nudge_x = xnudge, segment.size = 0.25, segment.colour = YIR_INK[["muted"]],
                             size = yir_pt(size), family = family, min.segment.length = 0, box.padding = 0.12,
                             point.padding = 0, xlim = c(max(lab$date) + xnudge, NA), seed = 1, lineheight = 0.9)
  } else ggplot2::geom_text(data = lab, ggplot2::aes(x = date + xnudge, y = index, label = txt, colour = series_id), hjust = 0,
                            size = yir_pt(size), family = family)
}

# ---- 2A publication: one panel, ~8 series -------------------------------------------------------------------------------
ai_chart_2a <- function(d, family = "", events = NULL, log = FALSE, label_size = 7.3) {
  cols <- ai_series_cols(d)
  lab <- ai_last(d)
  lab$txt <- sprintf("%s %s", lab$short, formatC(lab$index, format = "f", digits = 0))
  xl <- range(d$date)
  p <- ggplot2::ggplot(d, ggplot2::aes(date, index, group = series_id, colour = series_id)) +
    ggplot2::geom_hline(yintercept = 100, colour = YIR_INK[["muted"]], linewidth = 0.3) +
    ai_event_layer(events, family = family, size = 6.5) +
    ggplot2::geom_line(linewidth = 0.75, na.rm = TRUE) +
    ggplot2::geom_point(data = lab, size = 1.2) +
    ai_end_labels(lab, family, size = label_size, xnudge = 30) +
    ggplot2::scale_colour_manual(values = cols, guide = "none") +
    ai_x_scale(xl, right_pad_days = 640) +
    yir_theme(family = family) + ggplot2::labs(x = NULL, y = "Index, 2022 = 100")
  if (log) p <- p + ggplot2::scale_y_log10(breaks = c(50, 100, 200, 400, 800)) else
    p <- p + ggplot2::scale_y_continuous(breaks = seq(0, 1000, 100), expand = ggplot2::expansion(mult = c(0.02, 0.04)))
  p
}

# Category legend strip drawn as text (three coloured words), used above 2A.
ai_category_key <- function(family = "") {
  k <- data.frame(x = c(0, 1.25, 2.6), y = 0, lab = c("■ Financial economy", "■ Industrial investment", "■ Electricity infrastructure"),
                  cat = AI_CATS)
  ggplot2::ggplot(k, ggplot2::aes(x, y, label = lab, colour = cat)) +
    ggplot2::geom_text(hjust = 0, size = yir_pt(8.5), family = family, fontface = "bold") +
    ggplot2::scale_colour_manual(values = stats::setNames(ai_cat_col(AI_CATS), AI_CATS), guide = "none") +
    ggplot2::scale_x_continuous(limits = c(0, 4.1), expand = c(0, 0)) + ggplot2::theme_void() +
    ggplot2::theme(plot.margin = ggplot2::margin(0, 8, 0, 14))
}

# ---- Small multiples by category (2A analytical and 2B) --------------------------------------------------------------------
# scales: "shared" (one linear axis), "free" (independent linear axes), "log" (shared log axis).
ai_chart_category_panel <- function(d, cat, family = "", ylim = NULL, log = FALSE, label_size = 7, pad = 600, show_y = TRUE) {
  z <- d[d$category == cat, ]
  cols <- ai_series_cols(d)
  lab <- ai_last(z); lab$txt <- sprintf("%s %s", lab$short, formatC(lab$index, format = "f", digits = 0))
  p <- ggplot2::ggplot(z, ggplot2::aes(date, index, group = series_id, colour = series_id)) +
    ggplot2::geom_hline(yintercept = 100, colour = YIR_INK[["muted"]], linewidth = 0.3) +
    ggplot2::geom_line(linewidth = 0.7, na.rm = TRUE) + ggplot2::geom_point(data = lab, size = 1) +
    ai_end_labels(lab, family, size = label_size, xnudge = 25) +
    ggplot2::scale_colour_manual(values = cols, guide = "none") +
    ai_x_scale(range(d$date), right_pad_days = pad) +
    yir_theme(family = family) + ggplot2::labs(x = NULL, y = if (show_y) "Index, 2022 = 100" else NULL)
  if (log) {
    p <- p + ggplot2::scale_y_log10(limits = ylim, breaks = c(50, 70, 100, 150, 200, 300, 500, 800))
  } else p <- p + ggplot2::scale_y_continuous(limits = ylim, expand = ggplot2::expansion(mult = c(0.03, 0.06)))
  p
}

# ---- 2C: countries ------------------------------------------------------------------------------------------------------------
AI_2C_IND <- data.frame(
  indicator = c("equity", "semi", "demand"),
  label = c("Technology stocks (USD price index)", "Chip-equipment installed in country (T4Q)", "Electricity demand (T12M)"),
  short = c("Tech stocks", "Chip equipment", "Power demand"),
  stringsAsFactors = FALSE)

# raw: quarterly_series_raw; returns long table country x indicator x quarter with index 2022 = 100.
ai_build_2c <- function(raw, base = "2022avg", from = "2022Q1", to = "2026Q3") {
  map <- data.frame(
    iso = rep(c("USA", "CHN", "JPN", "KOR", "EU"), each = 3),
    indicator = rep(c("equity", "semi", "demand"), 5),
    series_id = c("eq_NQUSB10", "semi_northamerica", "ember_usa_demand",
                  "eq_NQCN10", "semi_china", "ember_chn_demand",
                  "eq_NQJP10", "semi_japan", "ember_jpn_demand",
                  "eq_NQKR10", "semi_korea", "ember_kor_demand",
                  "eq_NQEU10", "semi_europe", "ember_eu_demand"), stringsAsFactors = FALSE)
  d <- do.call(rbind, lapply(seq_len(nrow(map)), function(i) {
    z <- raw[raw$series_id == map$series_id[i], ]; if (!nrow(z)) return(NULL)
    z <- z[order(z$quarter), ]
    z$index <- ai_index_q(z$quarter, z$value, base = base, flow = z$kind[1] == "flow_t4q")
    z$iso <- map$iso[i]; z$indicator <- map$indicator[i]; z
  }))
  d <- d[d$quarter >= from & d$quarter <= to, ]
  d$date <- ai_qdate(d$quarter)
  d
}
ai_2c_ind_col <- function() c(equity = YIR_COL[["financial"]], semi = YIR_COL[["investment"]], demand = YIR_COL[["electricity"]])

ai_chart_2c_country <- function(d, iso, family = "", ylim = NULL, show_y = TRUE, label_size = 6.8, pad = 520) {
  z <- d[d$iso == iso & !is.na(d$index), ]
  lab <- z[order(z$indicator, z$quarter), ]; lab <- lab[!duplicated(lab$indicator, fromLast = TRUE), ]
  lab$txt <- sprintf("%s %s", AI_2C_IND$short[match(lab$indicator, AI_2C_IND$indicator)], formatC(lab$index, format = "f", digits = 0))
  lab$series_id <- lab$indicator
  p <- ggplot2::ggplot(z, ggplot2::aes(date, index, colour = indicator, group = indicator)) +
    ggplot2::geom_hline(yintercept = 100, colour = YIR_INK[["muted"]], linewidth = 0.3) +
    ggplot2::geom_line(linewidth = 0.7) + ggplot2::geom_point(data = lab, size = 1) +
    ai_end_labels(lab, family, size = label_size, xnudge = 25) +
    ggplot2::scale_colour_manual(values = c(ai_2c_ind_col(), stats::setNames(ai_2c_ind_col(), names(ai_2c_ind_col()))), guide = "none") +
    ai_x_scale(range(d$date), right_pad_days = pad) +
    ggplot2::scale_y_log10(limits = ylim, breaks = c(50, 70, 100, 150, 200, 300, 500)) +
    yir_theme(family = family) + ggplot2::labs(x = NULL, y = if (show_y) "Index, 2022 = 100 (log)" else NULL)
  p
}

# 2C by indicator: one panel per indicator, one line per country.
ai_chart_2c_indicator <- function(d, ind, family = "", ylim = NULL, label_size = 7, pad = 330, log = TRUE) {
  z <- d[d$indicator == ind & !is.na(d$index), ]
  lab <- z[order(z$iso, z$quarter), ]; lab <- lab[!duplicated(lab$iso, fromLast = TRUE), ]
  lab$txt <- sprintf("%s %s", YIR_COUNTRY_SHORT[lab$iso], formatC(lab$index, format = "f", digits = 0))
  lab$series_id <- lab$iso
  p <- ggplot2::ggplot(z, ggplot2::aes(date, index, colour = iso, group = iso)) +
    ggplot2::geom_hline(yintercept = 100, colour = YIR_INK[["muted"]], linewidth = 0.3) +
    ggplot2::geom_line(linewidth = 0.7) + ggplot2::geom_point(data = lab, size = 1) +
    ai_end_labels(lab, family, size = label_size, xnudge = 25) +
    ggplot2::scale_colour_manual(values = stats::setNames(yir_country_col(c("USA", "CHN", "JPN", "KOR", "EU")), c("USA", "CHN", "JPN", "KOR", "EU")), guide = "none") +
    ai_x_scale(range(d$date), right_pad_days = pad) + yir_theme(family = family) + ggplot2::labs(x = NULL, y = "Index, 2022 = 100")
  if (log) p <- p + ggplot2::scale_y_log10(limits = ylim, breaks = c(50, 70, 100, 150, 200, 300, 500)) else
    p <- p + ggplot2::scale_y_continuous(limits = ylim)
  p
}

# IEA data-centre electricity by region (TWh): history filled, 2030 Base Case hollow.
ai_chart_dc_regions <- function(iea, family = "") {
  z <- iea[iea$metric == "data-centre electricity consumption" & iea$region %in% c("United States", "China", "Europe"), ]
  z$iso <- c("United States" = "USA", China = "CHN", Europe = "EU")[z$region]
  z$region <- factor(z$region, c("United States", "China", "Europe"))
  z$yr <- factor(z$year)
  ggplot2::ggplot(z, ggplot2::aes(yr, value)) +
    ggplot2::geom_col(ggplot2::aes(fill = ifelse(status == "forecast", "fc", iso), colour = iso), width = 0.7, linewidth = 0.5) +
    ggplot2::geom_text(ggplot2::aes(label = value), vjust = -0.4, size = yir_pt(7), family = family, colour = YIR_INK[["secondary"]]) +
    ggplot2::facet_wrap(~region, nrow = 1) +
    ggplot2::scale_fill_manual(values = c(fc = YIR_INK[["surface"]], USA = yir_country_col("USA"), CHN = yir_country_col("CHN"), EU = yir_country_col("EU")), guide = "none") +
    ggplot2::scale_colour_manual(values = c(USA = yir_country_col("USA"), CHN = yir_country_col("CHN"), EU = yir_country_col("EU")), guide = "none") +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.15))) +
    yir_theme(family = family) + ggplot2::labs(x = NULL, y = "TWh per year")
}

# ---- 2D: physical balance --------------------------------------------------------------------------------------------------
# Energy panel: change in TWh between two years (bars), by item. inc: data.frame(item, group, twh, kind)
ai_chart_2d_energy <- function(inc, family = "") {
  inc$item <- factor(inc$item, rev(unique(inc$item)))
  fills <- c("Data centres" = YIR_COL[["accent"]], "Total demand" = YIR_COL[["blue"]], Solar = YIR_COL[["solar"]],
             Wind = YIR_COL[["wind"]], Gas = YIR_COL[["gas_gen"]], Coal = YIR_COL[["coal"]], Nuclear = YIR_COL[["nuclear"]],
             Hydro = YIR_COL[["hydro"]], "Other" = YIR_COL[["other"]], "Net imports" = YIR_COL[["other"]])
  ggplot2::ggplot(inc, ggplot2::aes(x = twh, y = item, fill = group)) +
    ggplot2::geom_vline(xintercept = 0, colour = YIR_INK[["muted"]], linewidth = 0.3) +
    ggplot2::geom_col(width = 0.66, position = ggplot2::position_stack(reverse = TRUE)) +
    ggplot2::scale_fill_manual(values = fills, breaks = setdiff(intersect(names(fills), unique(inc$group)), c("Data centres", "Total demand"))) +
    ggplot2::geom_text(data = merge(stats::aggregate(cbind(pos = twh) ~ item, inc, function(z) sum(z[z > 0])), stats::aggregate(cbind(net = twh) ~ item, inc, sum)),
                       ggplot2::aes(x = pos, y = item, label = sprintf("%+.0f", net)),
                       inherit.aes = FALSE, hjust = -0.15, size = yir_pt(7.5), family = family, colour = YIR_INK[["primary"]]) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0.02, 0.12))) +
    ggplot2::guides(fill = ggplot2::guide_legend(nrow = 1, keywidth = ggplot2::unit(0.6, "lines"))) +
    yir_theme(family = family, grid = "x") + ggplot2::labs(x = "Change in TWh per year", y = NULL)
}

# Capacity panel: annual additions (GW) by technology group; partial/planned years hollow.
AI_TECH_ORDER <- c("Solar", "Battery storage", "Wind", "Gas", "Nuclear", "Hydro", "Coal", "Geothermal", "Other")
ai_tech_fill <- function() c(Solar = YIR_COL[["solar"]], "Battery storage" = YIR_COL[["storage"]], Wind = YIR_COL[["wind"]],
                             Gas = YIR_COL[["gas_gen"]], Nuclear = YIR_COL[["nuclear"]], Hydro = YIR_COL[["hydro"]],
                             Coal = YIR_COL[["coal"]], Geothermal = YIR_COL[["geothermal"]], Other = YIR_COL[["other"]])
ai_chart_capacity_additions <- function(add, family = "", ylab = "GW of net summer capacity added") {
  add$group <- factor(add$group, rev(AI_TECH_ORDER))
  add$alpha <- ifelse(add$type == "observed", 1, 0.45)
  ggplot2::ggplot(add, ggplot2::aes(x = year_lab, y = gw, fill = group)) +
    ggplot2::geom_col(ggplot2::aes(alpha = type), width = 0.72, colour = NA) +
    ggplot2::scale_alpha_manual(values = c(observed = 1, partial = 0.55, planned = 0.4), guide = "none") +
    ggplot2::scale_fill_manual(values = ai_tech_fill(), breaks = AI_TECH_ORDER) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.08))) +
    yir_theme(family = family) + ggplot2::labs(x = NULL, y = ylab) +
    ggplot2::guides(fill = ggplot2::guide_legend(nrow = 1, byrow = TRUE, keywidth = ggplot2::unit(0.6, "lines")))
}

# 2C by country as facets (US, China, Japan, Korea, EU/Europe), three indicators per facet, shared log axis.
ai_chart_2c_facets <- function(d, family = "", label_size = 6.6, pad = 800) {
  d <- d[!is.na(d$index), ]
  ctry <- c(USA = "United States", CHN = "China", JPN = "Japan", KOR = "South Korea", EU = "EU / Europe")
  d$country <- factor(ctry[d$iso], ctry)
  lab <- d[order(d$iso, d$indicator, d$quarter), ]; lab <- lab[!duplicated(lab[, c("iso", "indicator")], fromLast = TRUE), ]
  lab$txt <- sprintf("%s %s", AI_2C_IND$short[match(lab$indicator, AI_2C_IND$indicator)], formatC(lab$index, format = "f", digits = 0))
  ggplot2::ggplot(d, ggplot2::aes(date, index, colour = indicator, group = indicator)) +
    ggplot2::geom_hline(yintercept = 100, colour = YIR_INK[["muted"]], linewidth = 0.3) +
    ggplot2::geom_line(linewidth = 0.7) + ggplot2::geom_point(data = lab, size = 1) +
    ggrepel::geom_text_repel(data = lab, ggplot2::aes(label = txt), hjust = 0, direction = "y", nudge_x = 25, size = yir_pt(label_size),
                             family = family, segment.size = 0.25, segment.colour = YIR_INK[["muted"]], min.segment.length = 0,
                             box.padding = 0.1, point.padding = 0, xlim = c(max(d$date) + 25, NA), seed = 1) +
    ggplot2::facet_wrap(~country, ncol = 2) +
    ggplot2::scale_colour_manual(values = ai_2c_ind_col(), guide = "none") +
    ai_x_scale(range(d$date), right_pad_days = pad) +
    ggplot2::scale_y_log10(breaks = c(50, 70, 100, 150, 200, 300, 500)) +
    yir_theme(family = family) + ggplot2::theme(panel.spacing.y = ggplot2::unit(0.6, "lines")) +
    ggplot2::labs(x = NULL, y = "Index, 2022 = 100 (log scale)")
}

# 2D scenario: US data-centre electricity, history (solid) and projections (dashed, band).
ai_chart_dc_scenario <- function(lbnl, iea, family = "") {
  h <- lbnl[lbnl$series == "historical", ]; r <- lbnl[lbnl$series == "reference", ]
  r <- rbind(h[h$year == max(h$year), ], r)
  band <- merge(lbnl[lbnl$series == "cu_low", c("year", "twh")], lbnl[lbnl$series == "cu_high", c("year", "twh")], by = "year")
  names(band) <- c("year", "lo", "hi")
  band <- rbind(data.frame(year = max(h$year), lo = h$twh[h$year == max(h$year)], hi = h$twh[h$year == max(h$year)]),
                data.frame(year = 2025, lo = r$twh[r$year == 2025], hi = r$twh[r$year == 2025]), band)
  ie <- iea[iea$region == "United States" & iea$metric == "data-centre electricity consumption", ]
  lab <- data.frame(year = c(2030.15, 2030.15, 2030.15, 2030.15), twh = c(843, 649, 521, 426),
                    txt = c("LBNL high 843", "LBNL reference 649", "LBNL low 521", "IEA Base Case 426"))
  ggplot2::ggplot() +
    ggplot2::geom_ribbon(data = band, ggplot2::aes(year, ymin = lo, ymax = hi), fill = YIR_COL[["accent"]], alpha = 0.15) +
    ggplot2::geom_line(data = h, ggplot2::aes(year, twh), colour = YIR_COL[["accent"]], linewidth = 0.9) +
    ggplot2::geom_line(data = r, ggplot2::aes(year, twh), colour = YIR_COL[["accent"]], linewidth = 0.8, linetype = "22") +
    ggplot2::geom_point(data = ie[ie$status != "forecast", ], ggplot2::aes(year, value), colour = YIR_COL[["blue"]], size = 1.8) +
    ggplot2::geom_point(data = ie[ie$status == "forecast", ], ggplot2::aes(year, value), colour = YIR_COL[["blue"]], size = 1.8, shape = 21,
                        fill = YIR_INK[["surface"]], stroke = 0.8) +
    ggplot2::geom_text(data = lab, ggplot2::aes(year, twh, label = txt), hjust = 0, size = yir_pt(7), family = family,
                       colour = c(YIR_COL[["accent"]], YIR_COL[["accent"]], YIR_COL[["accent"]], YIR_COL[["blue"]])) +
    ggplot2::annotate("text", x = 2017.2, y = 300, hjust = 0, size = yir_pt(7), family = family, colour = YIR_INK[["secondary"]], lineheight = 0.95,
                      label = "Solid: LBNL estimates\nDots: IEA estimates\nDashed / band / hollow: projections") +
    ggplot2::scale_x_continuous(limits = c(2017, 2032.6), breaks = seq(2017, 2030, 1), labels = function(x) ifelse(x %% 2 == 0, x, "")) +
    ggplot2::scale_y_continuous(limits = c(0, 880), expand = ggplot2::expansion(mult = c(0, 0.02))) +
    yir_theme(family = family) + ggplot2::labs(x = NULL, y = "TWh per year")
}

# 2D regional: change in annual demand vs net generation (TWh) by EIA-930 region.
ai_chart_regional <- function(rg, family = "", highlight = c("MIDA", "TEX")) {
  rg <- rg[order(rg$d_demand), ]
  rg$region_name <- factor(rg$region_name, rg$region_name)
  long <- rbind(data.frame(region_name = rg$region_name, what = "Demand", twh = rg$d_demand, hl = rg$region %in% highlight),
                data.frame(region_name = rg$region_name, what = "Net generation in region", twh = rg$d_ng, hl = rg$region %in% highlight))
  ggplot2::ggplot(long, ggplot2::aes(twh, region_name, fill = what)) +
    ggplot2::geom_vline(xintercept = 0, colour = YIR_INK[["muted"]], linewidth = 0.3) +
    ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.75), width = 0.7) +
    ggplot2::scale_fill_manual(values = c(Demand = YIR_COL[["accent"]], "Net generation in region" = YIR_COL[["electricity"]])) +
    yir_theme(family = family, grid = "x") + ggplot2::labs(x = "Change in TWh per year", y = NULL) +
    ggplot2::theme(axis.text.y = ggplot2::element_text(colour = YIR_INK[["primary"]]))
}
