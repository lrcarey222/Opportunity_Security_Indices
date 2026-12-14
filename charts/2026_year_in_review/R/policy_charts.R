# 2026 Year in Review, chart family 5 (industrial policy): pure ggplot builders. No IO. Every colour comes from
# YIR_INK / YIR_COL / YIR_SEQ / YIR_DIV / yir_country_col() so the same builder draws both grounds.

pol_country_label <- function(iso) {
  lab <- unname(YIR_COUNTRY_SHORT[iso]); lab[is.na(lab)] <- iso[is.na(lab)]
  lab[iso == "EU"] <- "EU (EU-level)"
  lab[iso %in% c("DEU", "FRA", "ITA")] <- paste0("  ", lab[iso %in% c("DEU", "FRA", "ITA")])
  lab
}
pol_tech_label <- function(t) { x <- unname(POL_TECH_SHORT[t]); x[is.na(x)] <- t[is.na(x)]; x }
POL_KEY <- c("USA", "CHN", "EU", "DEU", "FRA", "ITA", "JPN", "KOR", "IND", "AUS")
pol_key_col <- function(iso) { iso2 <- ifelse(iso %in% c("DEU", "FRA", "ITA"), "EU", iso); ifelse(iso2 %in% POL_KEY, yir_country_col(iso2), YIR_COUNTRY[["Other"]]) }

pol_strength_fill <- function(limits = c(0, 60), name = "Policy strength (0-100)") {
  ggplot2::scale_fill_gradientn(colours = YIR_SEQ[2:6], limits = limits, oob = scales::squish, name = name,
                                breaks = pretty(limits, 4), labels = function(b) ifelse(b >= limits[2], paste0(b, "+"), b),
                                guide = ggplot2::guide_colourbar(barwidth = grid::unit(1.4, "in"), barheight = grid::unit(0.12, "in"),
                                                                 title.position = "top"))
}

# 5B: country x technology matrix. Cell colour = policy strength (the tile; always visible however small the budget),
# bubble AREA = fiscal value (scale_size_area: area proportional to value, zero at zero). Four states the spec keeps
# apart: "0" = no measurable spending in the ledger; bold "0" on an outlined tile = strength POL_STRONG+ with no
# measurable spending; "?" = spending unknown (no ledger); grey hatched-free tile "n/a" = no strength score (EU level).
pol_matrix <- function(d, size_col, size_lab, size_breaks, size_fmt, techs, rows, family = "", max_size = 9, strong = POL_STRONG,
                       cell_note = NULL) {
  d <- d[d$tech %in% techs & d$country %in% rows, ]
  d$x <- factor(pol_tech_label(d$tech), levels = pol_tech_label(techs))
  d$y <- factor(pol_country_label(d$country), levels = rev(pol_country_label(rows)))
  d$v <- d[[size_col]]
  pos <- !is.na(d$v) & d$v > 0
  bub <- d[pos & d$fiscal_status != "unknown", ]
  zer <- d[!pos & d$fiscal_status != "unknown", ]
  unk <- d[d$fiscal_status == "unknown", ]
  sz <- zer[!is.na(zer$strength) & zer$strength >= strong, ]
  p <- ggplot2::ggplot(d, ggplot2::aes(x, y)) +
    ggplot2::geom_tile(data = d[!is.na(d$strength), ], ggplot2::aes(fill = strength), colour = YIR_INK[["surface"]], linewidth = 0.6) +
    ggplot2::geom_tile(data = d[is.na(d$strength), ], fill = YIR_COL[["missing"]], colour = YIR_INK[["surface"]], linewidth = 0.6)
  if (nrow(sz)) p <- p + ggplot2::geom_tile(data = sz, fill = NA, colour = YIR_COL[["accent"]], linewidth = 0.7, width = 0.9, height = 0.86)
  tc <- function(s) ifelse(!is.na(s) & s >= 27, if (YIR_GROUND == "blue") "#001f3e" else "#ffffff", YIR_INK[["secondary"]])
  if (nrow(zer)) p <- p + ggplot2::geom_text(data = zer, ggplot2::aes(label = "0", colour = I(tc(strength)),
                                             fontface = ifelse(!is.na(strength) & strength >= strong, "bold", "plain")), size = yir_pt(7), family = family)
  if (nrow(unk)) p <- p + ggplot2::geom_text(data = unk, ggplot2::aes(colour = I(tc(strength))), label = "?", size = yir_pt(7.5), family = family)
  if (nrow(bub)) p <- p + ggplot2::geom_point(data = bub, ggplot2::aes(size = v), shape = 21, fill = YIR_COL[["accent"]], colour = YIR_INK[["surface"]],
                                              stroke = 0.3, alpha = 0.9)
  p + pol_strength_fill() +
    ggplot2::scale_size_area(max_size = max_size, breaks = size_breaks, labels = size_fmt, name = size_lab, limits = c(0, NA),
                             guide = ggplot2::guide_legend(title.position = "top", override.aes = list(fill = YIR_COL[["accent"]]))) +
    ggplot2::scale_x_discrete(position = "top", expand = c(0, 0), limits = levels(d$x)) + ggplot2::scale_y_discrete(expand = c(0, 0), limits = levels(d$y)) +
    yir_theme(family = family, grid = "none") +
    ggplot2::theme(axis.title = ggplot2::element_blank(), axis.text.y = ggplot2::element_text(hjust = 0, colour = YIR_INK[["primary"]]),
                   axis.text.x = ggplot2::element_text(colour = YIR_INK[["primary"]], size = ggplot2::rel(0.95), lineheight = 0.85),
                   legend.position = "bottom", legend.box = "horizontal", legend.title = ggplot2::element_text(colour = YIR_INK[["secondary"]], size = ggplot2::rel(0.85)),
                   legend.spacing.x = grid::unit(0.15, "in"))
}

# Key for the four non-bubble states, drawn as a strip under the matrix.
pol_glyph_key <- function(family = "", strong = POL_STRONG) {
  k <- data.frame(x = c(0.4, 2.55, 4.8, 6.6), y = 1,
                  lab = c("No measurable spending
in the ledger", sprintf("Strength %d+ with no
measurable spending", strong),
                          "Spending unknown
(no ledger: Russia)", "No strength score
(EU level: no IPS set)"))
  ggplot2::ggplot(k, ggplot2::aes(x, y)) +
    ggplot2::geom_tile(ggplot2::aes(fill = I(c(YIR_SEQ[3], YIR_SEQ[5], YIR_SEQ[3], YIR_COL[["missing"]]))), width = 0.32, height = 0.75) +
    ggplot2::geom_tile(data = k[2, ], fill = NA, colour = YIR_COL[["accent"]], linewidth = 0.7, width = 0.29, height = 0.65) +
    ggplot2::geom_text(ggplot2::aes(label = c("0", "0", "?", ""), fontface = c("plain", "bold", "plain", "plain"),
                                    colour = I(c(YIR_INK[["secondary"]], if (YIR_GROUND == "blue") "#001f3e" else "#ffffff", YIR_INK[["secondary"]], YIR_INK[["secondary"]]))),
                       size = yir_pt(7), family = family) +
    ggplot2::geom_text(ggplot2::aes(x = x + 0.25, label = lab), hjust = 0, size = yir_pt(7), family = family, colour = YIR_INK[["secondary"]], lineheight = 0.9) +
    ggplot2::scale_x_continuous(limits = c(0, 8.4), expand = c(0, 0)) + ggplot2::scale_y_continuous(limits = c(0.4, 1.6)) +
    ggplot2::theme_void()
}

# 5C: spending (log x) vs strength (y). Zero / unknown spending sit in a separate strip left of the axis break.
pol_scatter <- function(d, xcol, xlab, xfmt, family = "", colour_by = c("country", "tech"), label_n = 8, facet = NULL,
                        label_rows = NULL, ylim = c(0, 60), zero_strip = TRUE) {
  colour_by <- match.arg(colour_by)
  d$xv <- d[[xcol]]
  pos <- d[!is.na(d$xv) & d$xv > 0, ]
  zer <- d[d$fiscal_status == "zero" | (!is.na(d$xv) & d$xv <= 0 & d$fiscal_status != "unknown"), ]
  lo <- 10^floor(log10(min(pos$xv))); hi <- 10^ceiling(log10(max(pos$xv)))
  zx <- lo / 4
  zer$xv <- zx
  d2 <- rbind(pos, zer)
  d2$col <- if (colour_by == "country") pol_key_col(d2$country) else unname(POL_TECH_COL()[d2$tech])
  d2$zero <- d2$xv == zx
  brks <- 10^seq(log10(lo), log10(hi))
  p <- ggplot2::ggplot(d2, ggplot2::aes(xv, strength)) +
    ggplot2::annotate("rect", xmin = zx / 1.9, xmax = zx * 1.9, ymin = -Inf, ymax = Inf, fill = YIR_INK[["faint"]]) +
    ggplot2::geom_point(data = d2[!d2$zero, ], ggplot2::aes(colour = I(col)), size = 1.7, alpha = 0.85) +
    ggplot2::geom_point(data = d2[d2$zero, ], ggplot2::aes(colour = I(col)), size = 1.5, shape = 5, stroke = 0.6,
                        position = ggplot2::position_jitter(width = 0.12, height = 0, seed = 1)) +
    ggplot2::scale_x_log10(breaks = c(zx, brks), labels = c("0", xfmt(brks)), limits = c(zx / 1.9, hi)) +
    ggplot2::scale_y_continuous(limits = ylim, expand = c(0, 0)) +
    yir_theme(family = family, grid = "both") + ggplot2::labs(x = xlab, y = "Policy strength (0-100)")
  if (!is.null(label_rows) && nrow(label_rows)) {
    lr <- merge(label_rows, d2[, c("country", "tech", "xv", "strength", "col")], by = c("country", "tech"))
    p <- p + ggrepel::geom_text_repel(data = lr, ggplot2::aes(label = lab, colour = I(col)), size = yir_pt(7), family = family,
                                      min.segment.length = 0.1, segment.colour = YIR_INK[["muted"]], segment.size = 0.25, box.padding = 0.3,
                                      max.overlaps = 30, seed = 2)
  }
  if (!is.null(facet)) p <- p + ggplot2::facet_wrap(stats::as.formula(paste("~", facet)), ncol = 4)
  p
}

POL_TECH_COL <- function() c(Batteries = YIR_COL[["storage"]], Solar = YIR_COL[["solar"]], "Electric Grid" = YIR_COL[["dark_blue"]],
                             Nuclear = YIR_COL[["nuclear"]], Wind = YIR_COL[["wind"]], "Electric Vehicles" = YIR_COL[["ev"]],
                             "Green Hydrogen" = YIR_COL[["green"]], Geothermal = YIR_COL[["geothermal"]], "Critical minerals" = YIR_COL[["accent"]],
                             Gas = YIR_COL[["gas_gen"]], Oil = YIR_COL[["oil_gen"]], Coal = YIR_COL[["coal"]])

# 5D: heatmap with values. `d`: rows/cols/value; `fill_scale` given by caller.
pol_heatmap <- function(d, xcol, ycol, vcol, xlevels, ylevels, fill_scale, family = "", label_fmt = function(v) sprintf("%.0f", v),
                        text_size = 6.5, label_dark_above = NULL, facet = NULL, xlab_angle = 0, show_values = TRUE) {
  d$x <- factor(d[[xcol]], levels = xlevels); d$y <- factor(d[[ycol]], levels = rev(ylevels)); d$v <- d[[vcol]]
  p <- ggplot2::ggplot(d, ggplot2::aes(x, y, fill = v)) +
    ggplot2::geom_tile(colour = YIR_INK[["surface"]], linewidth = 0.5) + fill_scale +
    ggplot2::scale_x_discrete(position = "top") + yir_theme(family = family, grid = "none") +
    ggplot2::theme(axis.title = ggplot2::element_blank(), axis.text.y = ggplot2::element_text(hjust = 0, colour = YIR_INK[["primary"]]),
                   axis.text.x = ggplot2::element_text(colour = YIR_INK[["primary"]], angle = xlab_angle, hjust = if (xlab_angle) 0 else 0.5, lineheight = 0.85),
                   legend.position = "bottom", legend.title = ggplot2::element_text(colour = YIR_INK[["secondary"]], size = ggplot2::rel(0.85)))
  if (show_values) {
    thr <- if (is.null(label_dark_above)) stats::median(d$v, na.rm = TRUE) else label_dark_above
    d$tc <- ifelse(!is.na(d$v) & d$v > thr, "#ffffff", "#111827")
    if (YIR_GROUND == "blue") d$tc <- ifelse(!is.na(d$v) & d$v > thr, "#001f3e", "#ffffff")
    p <- p + ggplot2::geom_text(data = d[!is.na(d$v), ], ggplot2::aes(label = label_fmt(v), colour = I(tc)), size = yir_pt(text_size), family = family)
  }
  if (!is.null(facet)) p <- p + ggplot2::facet_wrap(stats::as.formula(paste("~", facet)), nrow = 1) +
    ggplot2::theme(strip.text = ggplot2::element_text(hjust = 0.5), panel.spacing.x = grid::unit(0.08, "in"))
  p
}

# Normalised stacked bars (share of a country's total across categories).
pol_stack <- function(d, cat_col, cat_levels, cat_cols, family = "", ylevels, xlab = "Share of the country's total") {
  d$cat <- factor(d[[cat_col]], levels = rev(cat_levels)); d$y <- factor(d$country_lab, levels = rev(ylevels))
  ggplot2::ggplot(d, ggplot2::aes(share, y, fill = cat)) +
    ggplot2::geom_col(width = 0.72, colour = YIR_INK[["surface"]], linewidth = 0.2) +
    ggplot2::scale_fill_manual(values = cat_cols, breaks = cat_levels, name = NULL) +
    ggplot2::scale_x_continuous(labels = function(x) paste0(round(100 * x), "%"), expand = c(0, 0), breaks = c(0, .25, .5, .75, 1)) +
    yir_theme(family = family, grid = "x") + ggplot2::labs(x = xlab, y = NULL) +
    ggplot2::theme(legend.position = "top", axis.text.y = ggplot2::element_text(hjust = 0, colour = YIR_INK[["primary"]])) +
    ggplot2::guides(fill = ggplot2::guide_legend(nrow = 1, reverse = FALSE))
}

# 5D faceted stage heatmap: rows countries, columns stages, one facet per technology (free widths so the two-stage
# critical-minerals facet is narrow).
pol_stage_facets <- function(d, ylevels, fill_scale, family = "", show_values = FALSE, text_size = 5.5) {
  d$y <- factor(d$country_lab, levels = rev(ylevels))
  d$x <- factor(d$stage_lab, levels = unique(d$stage_lab[order(match(d$stage, POL_STAGES))]))
  p <- ggplot2::ggplot(d, ggplot2::aes(x, y, fill = strength)) +
    ggplot2::geom_tile(colour = YIR_INK[["surface"]], linewidth = 0.4) + fill_scale +
    ggplot2::facet_grid(~facet, scales = "free_x", space = "free_x") +
    ggplot2::scale_x_discrete(position = "bottom", expand = c(0, 0)) + ggplot2::scale_y_discrete(expand = c(0, 0)) +
    yir_theme(family = family, grid = "none") +
    ggplot2::theme(axis.title = ggplot2::element_blank(), axis.text.y = ggplot2::element_text(hjust = 0, colour = YIR_INK[["primary"]]),
                   axis.text.x = ggplot2::element_text(size = ggplot2::rel(0.72), colour = YIR_INK[["secondary"]]),
                   strip.text = ggplot2::element_text(hjust = 0.5, size = ggplot2::rel(0.92)), panel.spacing.x = grid::unit(0.07, "in"),
                   legend.position = "bottom", legend.title = ggplot2::element_text(colour = YIR_INK[["secondary"]], size = ggplot2::rel(0.85)))
  if (show_values) {
    d$tc <- ifelse(d$strength > 32, if (YIR_GROUND == "blue") "#001f3e" else "#ffffff", YIR_INK[["secondary"]])
    p <- p + ggplot2::geom_text(data = d, ggplot2::aes(label = sprintf("%.0f", strength), colour = I(tc)), size = yir_pt(text_size), family = family)
  }
  p
}

# Bubble scatter on linear axes (5F, 5G): area = `size_col` (may be all NA -> fixed size), colour supplied per row in `col`.
pol_bubbles <- function(d, xcol, ycol, xlab, ylab, family = "", size_col = NULL, size_lab = NULL, size_breaks = NULL, size_fmt = NULL,
                        max_size = 8, vline = NULL, hline = NULL, label_col = NULL, xlim = NULL, ylim = NULL, quad_labels = NULL,
                        x_pct = FALSE, facet = NULL) {
  d$xv <- d[[xcol]]; d$yv <- d[[ycol]]
  d <- d[is.finite(d$xv) & is.finite(d$yv), ]
  p <- ggplot2::ggplot(d, ggplot2::aes(xv, yv))
  if (!is.null(vline)) p <- p + ggplot2::geom_vline(xintercept = vline, colour = YIR_INK[["muted"]], linewidth = 0.3, linetype = "22")
  if (!is.null(hline)) p <- p + ggplot2::geom_hline(yintercept = hline, colour = YIR_INK[["muted"]], linewidth = 0.3, linetype = "22")
  if (!is.null(quad_labels)) p <- p + ggplot2::geom_text(data = quad_labels, ggplot2::aes(x, y, label = lab, hjust = hj), vjust = 1,
                                                         size = yir_pt(7), family = family, colour = YIR_INK[["muted"]], fontface = "italic", inherit.aes = FALSE, lineheight = 0.9)
  if (!is.null(size_col)) {
    d$sv <- pmax(d[[size_col]], 0); d <- d[order(-d$sv), ]
    zero <- d[is.na(d$sv) | d$sv == 0, ]; pos <- d[!is.na(d$sv) & d$sv > 0, ]
    p <- p + ggplot2::geom_point(data = zero, ggplot2::aes(colour = I(col)), shape = 5, size = 1.1, stroke = 0.45) +
      ggplot2::geom_point(data = pos, ggplot2::aes(size = sv, fill = I(col)), shape = 21, colour = YIR_INK[["surface"]], stroke = 0.25, alpha = 0.8) +
      ggplot2::scale_size_area(max_size = max_size, breaks = size_breaks, labels = size_fmt, name = size_lab,
                               guide = ggplot2::guide_legend(title.position = "top", override.aes = list(fill = YIR_INK[["muted"]])))
  } else p <- p + ggplot2::geom_point(ggplot2::aes(colour = I(col)), size = 1.6, alpha = 0.85)
  if (!is.null(label_col)) {
    lr <- d[!is.na(d[[label_col]]) & nzchar(d[[label_col]]), ]
    p <- p + ggrepel::geom_text_repel(data = lr, ggplot2::aes(label = .data[[label_col]], colour = I(col)), size = yir_pt(7), family = family,
                                      min.segment.length = 0.1, segment.colour = YIR_INK[["muted"]], segment.size = 0.25, box.padding = 0.35,
                                      max.overlaps = 40, seed = 3)
  }
  if (!is.null(facet)) p <- p + ggplot2::facet_wrap(stats::as.formula(paste("~", facet)), nrow = 1)
  p + ggplot2::scale_x_continuous(limits = xlim, labels = if (x_pct) function(x) paste0(round(100 * x), "%") else ggplot2::waiver()) +
    ggplot2::scale_y_continuous(limits = ylim) + yir_theme(family = family, grid = "both") + ggplot2::labs(x = xlab, y = ylab) +
    ggplot2::theme(legend.position = "bottom")
}
