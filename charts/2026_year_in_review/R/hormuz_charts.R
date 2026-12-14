# Chart family 1 (Hormuz and the electrification response): pure ggplot builders. No IO.
# Every colour comes from YIR_INK / YIR_COL / YIR_COUNTRY (set per ground by yir_render), text uses `family`.

HZ_NAME <- c(World = "World", WXC = "World excl. China", SEA5 = "Southeast Asia (5)", EU4 = "EU big four",
             CHN = "China", EU = "EU", USA = "US", JPN = "Japan", KOR = "Korea", IND = "India", GBR = "UK", AUS = "Australia",
             BRA = "Brazil", VNM = "Vietnam", THA = "Thailand", IDN = "Indonesia", TUR = "Türkiye", MYS = "Malaysia",
             NZL = "New Zealand", SGP = "Singapore", COL = "Colombia", CHL = "Chile", ECU = "Ecuador", PER = "Peru",
             NOR = "Norway", CHE = "Switzerland", ISR = "Israel", UKR = "Ukraine", HKG = "Hong Kong", ISL = "Iceland",
             TWN = "Taiwan", NPL = "Nepal", ALB = "Albania", URY = "Uruguay", MEX = "Mexico")
hz_name <- function(iso) { n <- unname(HZ_NAME[iso]); n[is.na(n)] <- iso[is.na(n)]; n }
hz_col <- function(iso) {
  iso2 <- iso; iso2[iso2 %in% c("WXC")] <- "World"; iso2[iso2 == "SEA5"] <- "IDN"; iso2[iso2 == "EU4"] <- "EU"
  yir_country_col(iso2)
}
hz_region_col <- function(r) {
  pal <- c("Asia" = YIR_COL[["accent"]], "Europe" = YIR_COL[["green"]], "North America" = YIR_COL[["blue"]],
           "Oceania" = YIR_COL[["rose"]], "Latin America and Caribbean" = YIR_COL[["teal"]], "Middle East" = YIR_INK[["muted"]])
  out <- unname(pal[r]); out[is.na(out)] <- YIR_INK[["muted"]]; out
}
hz_date_axis <- function(limits, breaks = "6 months", fmt = "%b\n%Y") {
  ggplot2::scale_x_date(limits = limits, date_breaks = breaks, date_labels = fmt, expand = ggplot2::expansion(mult = c(0.01, 0.01)))
}

# Event lines (no labels) on any time panel.
hz_vlines <- function(events) {
  if (is.null(events) || !nrow(events)) return(list())
  ggplot2::geom_vline(data = events, ggplot2::aes(xintercept = date), colour = YIR_COL[["event"]], linewidth = 0.3,
                      linetype = "22")
}

# ---- 1A panel A: price shock (indexed) -------------------------------------------------------------------------------
hz_panel_prices <- function(p, events, family = "", xlim, label_events = TRUE, ylab = "Index") {
  cols <- c(DCOILBRENTEU = YIR_COL[["oil"]], PNGASEUUSDM = YIR_COL[["gas"]], PNGASJPUSDM = YIR_COL[["lng"]], GASREGW = YIR_COL[["gasoline"]])
  p <- p[!is.na(p$index) & p$date >= xlim[1] & p$date <= xlim[2], ]
  lab <- do.call(rbind, lapply(split(p, p$series), function(s) s[which.max(s$date), ]))
  lab$txt <- c(DCOILBRENTEU = "Brent crude", PNGASEUUSDM = "European gas", PNGASJPUSDM = "Japan LNG", GASREGW = "US gasoline")[lab$series]
  lab$y <- hz_spread(lab$index, min_gap = 0.075 * diff(range(p$index, na.rm = TRUE)))
  g <- ggplot2::ggplot(p, ggplot2::aes(date, index, colour = series)) +
    ggplot2::geom_hline(yintercept = 100, colour = YIR_INK[["hairline"]], linewidth = 0.35) +
    hz_vlines(events) +
    ggplot2::geom_line(linewidth = 0.7) +
    ggplot2::geom_text(data = lab, ggplot2::aes(x = date, y = y, label = txt), hjust = 0, nudge_x = 12, size = yir_pt(7.5),
                       family = family, show.legend = FALSE) +
    ggplot2::scale_colour_manual(values = cols, guide = "none") +
    hz_date_axis(c(xlim[1], xlim[2] + 120)) +
    ggplot2::scale_y_continuous(ylab, breaks = seq(0, 500, 50), expand = ggplot2::expansion(mult = c(0.04, if (label_events) 0.34 else 0.1))) +
    yir_theme(family = family) + ggplot2::labs(x = NULL)
  if (label_events && nrow(events)) {
    events <- events[order(events$date), ]
    events$vj <- ifelse(seq_len(nrow(events)) %% 2 == 0, 2.6, 1.2)   # alternate rows so close dates do not collide
    # the first label sits left of its line (open space before the shock) so it is not crossed by the next event line
    events$hj <- ifelse(seq_len(nrow(events)) == 1, 1.06, -0.06)
    g <- g + ggplot2::geom_text(data = events, ggplot2::aes(x = date, y = Inf, label = label, vjust = vj, hjust = hj), colour = YIR_COL[["event"]],
                                size = yir_pt(6.8), family = family, inherit.aes = FALSE, lineheight = 0.85)
  }
  g
}

# Spread label positions so they are at least min_gap apart (keeps order).
hz_spread <- function(y, min_gap) {
  o <- order(y); ys <- y[o]
  for (i in seq_along(ys)[-1]) if (ys[i] - ys[i - 1] < min_gap) ys[i] <- ys[i - 1] + min_gap
  out <- y; out[o] <- ys; out
}

# ---- 1A panel B: EV share small multiples (BEV + PHEV stacked) -------------------------------------------------------
hz_panel_ev_share <- function(ev, isos, events, family = "", xlim, ncol = 4, free = TRUE, xbreaks = "1 year") {
  x <- ev[ev$iso %in% isos & ev$date >= xlim[1] & ev$date <= xlim[2], ]
  x$phev_share <- 100 * x$phev / x$all
  x$bev_share <- x$share_bev
  x$name <- factor(hz_name(x$iso), levels = hz_name(isos))
  long <- rbind(data.frame(name = x$name, date = x$date, part = "BEV", v = x$bev_share),
                data.frame(name = x$name, date = x$date, part = "PHEV", v = x$phev_share))
  long$part <- factor(long$part, levels = c("PHEV", "BEV"))
  long <- long[!is.na(long$v), ]
  g <- ggplot2::ggplot(long, ggplot2::aes(date, v, fill = part)) +
    ggplot2::geom_col(width = 27, position = "stack") +
    hz_vlines(events) +
    ggplot2::facet_wrap(~name, ncol = ncol, scales = if (free) "free_y" else "fixed") +
    ggplot2::scale_fill_manual(values = c(BEV = YIR_COL[["bev"]], PHEV = YIR_COL[["phev"]]),
                               labels = c(BEV = "Battery electric", PHEV = "Plug-in hybrid"), breaks = c("BEV", "PHEV")) +
    ggplot2::scale_x_date(limits = c(xlim[1] - 20, xlim[2] + 20), date_breaks = xbreaks, date_labels = "%Y",
                          expand = ggplot2::expansion(mult = c(0, 0))) +
    ggplot2::scale_y_continuous("Share of new car sales (%)", expand = ggplot2::expansion(mult = c(0, 0.08)),
                                breaks = scales_pretty3) +
    yir_theme(family = family) + ggplot2::labs(x = NULL) +
    ggplot2::theme(panel.spacing.x = ggplot2::unit(0.5, "lines"), strip.text = ggplot2::element_text(size = ggplot2::rel(0.95)),
                   axis.text.x = ggplot2::element_text(hjust = 0))
  g
}
scales_pretty3 <- function(lim) { b <- pretty(lim, n = 3); b[b >= 0 & b <= lim[2]] }

# ---- 1A panel C: China clean-tech exports (USD bn per month) ----------------------------------------------------------
hz_panel_cn_exports <- function(cx, events, family = "", xlim) {
  cols <- c(ev_cars = YIR_COL[["ev"]], li_batteries = YIR_COL[["storage"]], solar = YIR_COL[["solar"]])
  lbl <- c(ev_cars = "Electric cars", li_batteries = "Li-ion batteries", solar = "Solar PV")
  x <- stats::aggregate(usd ~ date + group, cx[cx$group %in% names(cols), ], sum)
  x <- x[x$date >= xlim[1] & x$date <= xlim[2], ]; x$bn <- x$usd / 1e9
  lab <- do.call(rbind, lapply(split(x, x$group), function(s) s[which.max(s$date), ]))
  lab$txt <- unname(lbl[lab$group]); lab$y <- hz_spread(lab$bn, 0.11 * max(x$bn))
  ggplot2::ggplot(x, ggplot2::aes(date, bn, colour = group)) +
    hz_vlines(events) +
    ggplot2::geom_line(linewidth = 0.7) +
    ggplot2::geom_text(data = lab, ggplot2::aes(x = date, y = y, label = txt), hjust = 0, nudge_x = 12, size = yir_pt(7.5),
                       family = family, show.legend = FALSE, lineheight = 0.85) +
    ggplot2::scale_colour_manual(values = cols, guide = "none") +
    hz_date_axis(c(xlim[1], xlim[2] + 150)) +
    ggplot2::scale_y_continuous("Exports, USD bn per month", limits = c(0, NA), expand = ggplot2::expansion(mult = c(0, 0.08))) +
    yir_theme(family = family) + ggplot2::labs(x = NULL)
}

# ---- 1A EV-focused panel C: EV vs non-EV sales growth ----------------------------------------------------------------
hz_panel_ev_vs_ice <- function(ev, isos, events, family = "", xlim) {
  x <- ev[ev$iso %in% isos, ]
  r3 <- function(v, d) sapply(seq_along(d), function(i) { k <- match(seq(d[i], length.out = 3, by = "-1 month"), d); if (any(is.na(k))) NA else sum(v[k]) })
  x <- do.call(rbind, lapply(split(x, x$iso), function(s) {
    s <- s[order(s$date), ]; s$non_ev <- s$all - s$ev
    e3 <- r3(s$ev, s$date); n3 <- r3(s$non_ev, s$date)
    k <- match(hz_add_months(s$date, -12), s$date)
    rbind(data.frame(iso = s$iso, date = s$date, kind = "Electric (BEV+PHEV)", g = 100 * (e3 / e3[k] - 1)),
          data.frame(iso = s$iso, date = s$date, kind = "Combustion and hybrid", g = 100 * (n3 / n3[k] - 1)))
  }))
  x <- x[!is.na(x$g) & x$date >= xlim[1] & x$date <= xlim[2], ]
  x$name <- factor(hz_name(x$iso), levels = hz_name(isos))
  ggplot2::ggplot(x, ggplot2::aes(date, g, colour = kind)) +
    ggplot2::geom_hline(yintercept = 0, colour = YIR_INK[["hairline"]], linewidth = 0.35) +
    hz_vlines(events) +
    ggplot2::geom_line(linewidth = 0.7) +
    ggplot2::facet_wrap(~name, nrow = 1) +
    ggplot2::scale_colour_manual(values = c("Electric (BEV+PHEV)" = YIR_COL[["ev"]], "Combustion and hybrid" = YIR_COL[["oil"]])) +
    hz_date_axis(xlim, breaks = "1 year", fmt = "%Y") +
    ggplot2::scale_y_continuous("Sales growth vs a year earlier (%)") +
    yir_theme(family = family) + ggplot2::labs(x = NULL)
}

# ---- 1B: dumbbell of YoY change in EV share before vs after ----------------------------------------------------------
hz_chart_1b <- function(d, family = "", flags = character(), xlab = "Change in EV share of new car sales vs same months a year earlier (pp)",
                        pre_lab = "Sep 2025-Feb 2026", post_lab = "Mar-Aug 2026") {
  d <- d[!is.na(d$acceleration_pp), ]
  d$name <- hz_name(d$iso); d$name[d$iso %in% flags] <- paste0(d$name[d$iso %in% flags], "*")
  d$name <- factor(d$name, levels = d$name[order(d$acceleration_pp)])
  d$dir <- ifelse(d$acceleration_pp >= 0, "up", "down")
  d$agg <- d$iso %in% c("World", "WXC")
  xr <- range(c(d$pre_yoy_pp, d$post_yoy_pp)); pad <- diff(xr) * 0.22
  ggplot2::ggplot(d, ggplot2::aes(y = name)) +
    ggplot2::geom_vline(xintercept = 0, colour = YIR_INK[["hairline"]], linewidth = 0.4) +
    ggplot2::geom_segment(ggplot2::aes(x = pre_yoy_pp, xend = post_yoy_pp, yend = name, colour = dir), linewidth = 1.1,
                          arrow = ggplot2::arrow(length = ggplot2::unit(0.07, "in"), type = "closed"), show.legend = FALSE) +
    ggplot2::geom_point(ggplot2::aes(x = pre_yoy_pp, shape = "before"), size = 2, colour = YIR_INK[["muted"]], fill = YIR_INK[["surface"]], stroke = 0.8) +
    ggplot2::geom_text(ggplot2::aes(x = xr[2] + pad * 0.95, label = sprintf("%+.1f", acceleration_pp), colour = dir), hjust = 1,
                       size = yir_pt(8), family = family, show.legend = FALSE, fontface = "bold") +
    ggplot2::scale_colour_manual(values = c(up = YIR_COL[["blue"]], down = YIR_COL[["accent"]])) +
    ggplot2::scale_shape_manual(values = c(before = 21), guide = "none") +
    ggplot2::scale_x_continuous(xlab, limits = c(xr[1] - pad * 0.05, xr[2] + pad), expand = ggplot2::expansion(mult = 0)) +
    ggplot2::annotate("text", x = xr[2] + pad * 0.95, y = Inf, label = "Change", hjust = 1, vjust = -0.4, size = yir_pt(7.5),
                      family = family, colour = YIR_INK[["muted"]]) +
    ggplot2::coord_cartesian(clip = "off") +
    yir_theme(family = family, grid = "x") + ggplot2::labs(y = NULL) +
    ggplot2::theme(axis.text.y = ggplot2::element_text(colour = YIR_INK[["primary"]], size = ggplot2::rel(1)),
                   plot.margin = ggplot2::margin(10, 14, 2, 8))
}

# 1B analytical: acceleration across windows and the trend method (dot plot, one column per specification).
hz_chart_1b_analytical <- function(d, family = "") {
  d$name <- factor(hz_name(d$iso), levels = unique(hz_name(d$iso[order(d$order_key)])))
  ggplot2::ggplot(d, ggplot2::aes(value, name)) +
    ggplot2::geom_vline(xintercept = 0, colour = YIR_INK[["hairline"]], linewidth = 0.4) +
    ggplot2::geom_segment(ggplot2::aes(x = 0, xend = value, yend = name), colour = YIR_INK[["grid"]], linewidth = 0.6) +
    ggplot2::geom_point(ggplot2::aes(colour = value >= 0), size = 1.7, show.legend = FALSE) +
    ggplot2::facet_wrap(~spec, nrow = 1) +
    ggplot2::scale_colour_manual(values = c(`TRUE` = YIR_COL[["blue"]], `FALSE` = YIR_COL[["accent"]])) +
    ggplot2::scale_x_continuous("Percentage points") +
    yir_theme(family = family, grid = "x", base = 8.5) + ggplot2::labs(y = NULL) +
    ggplot2::theme(axis.text.y = ggplot2::element_text(colour = YIR_INK[["primary"]]), panel.spacing.x = ggplot2::unit(0.8, "lines"),
                   strip.text = ggplot2::element_text(size = ggplot2::rel(0.9), lineheight = 0.9))
}

# ---- 1C: exposure vs response scatter ---------------------------------------------------------------------------------
hz_chart_1c <- function(d, x = "oil_net_import", y = "acceleration_pp", family = "", xlab, ylab, label_isos = NULL) {
  d$xv <- 100 * d[[x]]; d$yv <- d[[y]]
  d$col <- d$region
  d$lab <- hz_name(d$iso)
  if (!is.null(label_isos)) d$lab[!d$iso %in% label_isos] <- ""
  regs <- intersect(c("Asia", "Europe", "North America", "Oceania", "Latin America and Caribbean", "Middle East"), unique(d$region))
  pal <- stats::setNames(hz_region_col(regs), regs)
  ggplot2::ggplot(d, ggplot2::aes(xv, yv)) +
    ggplot2::geom_hline(yintercept = 0, colour = YIR_INK[["hairline"]], linewidth = 0.4) +
    ggplot2::geom_point(ggplot2::aes(size = car_sales_2025, fill = region), shape = 21, colour = YIR_INK[["surface"]], stroke = 0.4, alpha = 0.85) +
    ggrepel::geom_text_repel(ggplot2::aes(label = lab), size = yir_pt(7.5), family = family, colour = YIR_INK[["primary"]],
                             min.segment.length = 0.2, segment.colour = YIR_INK[["muted"]], segment.size = 0.25, box.padding = 0.3,
                             point.padding = 0.15, max.overlaps = 30, seed = 3) +
    ggplot2::scale_fill_manual(values = pal, labels = c("Latin America and Caribbean" = "Latin America")) +
    ggplot2::scale_size_area(max_size = 13, guide = "none") +
    ggplot2::scale_x_continuous(xlab, labels = function(v) paste0(v, "%")) +
    ggplot2::scale_y_continuous(ylab) +
    ggplot2::guides(fill = ggplot2::guide_legend(override.aes = list(size = 3.2))) +
    yir_theme(family = family, grid = "both")
}

# ---- 1D: crisis comparison -------------------------------------------------------------------------------------------
hz_chart_1d_prices <- function(al, family = "") {
  lbl <- c(DCOILBRENTEU = "Brent crude", PNGASEUUSDM = "European gas (TTF)")
  al <- al[al$series %in% names(lbl), ]; al$s <- factor(lbl[al$series], levels = lbl); al$crisis <- as.character(al$crisis)
  ggplot2::ggplot(al, ggplot2::aes(rel_month, index, colour = crisis)) +
    ggplot2::geom_hline(yintercept = 100, colour = YIR_INK[["hairline"]], linewidth = 0.35) +
    ggplot2::geom_vline(xintercept = 0, colour = YIR_COL[["event"]], linewidth = 0.3, linetype = "22") +
    ggplot2::geom_line(linewidth = 0.8) + ggplot2::geom_point(size = 0.9) +
    ggplot2::facet_wrap(~s, nrow = 1) +
    ggplot2::scale_colour_manual(values = c(`2022` = YIR_INK[["placeholder"]], `2026` = YIR_COL[["accent"]]),
                                 labels = c(`2022` = "2022: Russia invades Ukraine (Feb)", `2026` = "2026: Iran war, Hormuz (Feb)")) +
    ggplot2::scale_x_continuous("Months since onset month (0 = February)", breaks = seq(-6, 9, 3)) +
    ggplot2::scale_y_continuous("Index, 3 months before onset = 100") +
    yir_theme(family = family)
}
hz_chart_1d_ev <- function(al, isos, family = "") {
  al <- al[al$iso %in% isos, ]; al$name <- factor(hz_name(al$iso), levels = hz_name(isos)); al$crisis <- as.character(al$crisis)
  ggplot2::ggplot(al, ggplot2::aes(rel_month, share_ev_yoy_pp, colour = crisis)) +
    ggplot2::geom_hline(yintercept = 0, colour = YIR_INK[["hairline"]], linewidth = 0.35) +
    ggplot2::geom_vline(xintercept = 0, colour = YIR_COL[["event"]], linewidth = 0.3, linetype = "22") +
    ggplot2::geom_line(linewidth = 0.8) + ggplot2::geom_point(size = 0.9) +
    ggplot2::facet_wrap(~name, nrow = 1) +
    ggplot2::scale_colour_manual(values = c(`2022` = YIR_INK[["placeholder"]], `2026` = YIR_COL[["accent"]]), guide = "none") +
    ggplot2::scale_x_continuous("Months since onset month (0 = February)", breaks = seq(-6, 9, 3)) +
    ggplot2::scale_y_continuous("EV share vs a year earlier (pp)") +
    yir_theme(family = family)
}
