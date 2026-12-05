# Chart family 3 (Electricity abundance and national competitiveness): pure ggplot builders. No IO.
# Every colour comes from YIR_INK / YIR_COL / YIR_COUNTRY (set per ground by yir_render); text uses `family`.
# Builders take processed data frames (see scripts/30_abundance_data.R) and return ggplot objects.

AB_CORE <- c("USA", "CHN", "EU", "JPN", "KOR", "IND")
AB_PEER <- c("AUS", "CAN")
ab_col <- function(iso) yir_country_col(iso)
ab_scale_country <- function(isos, ...) ggplot2::scale_colour_manual(values = stats::setNames(ab_col(isos), isos), guide = "none", ...)

# Direct end-of-line labels (repelled vertically into the right margin).
ab_end_labels <- function(d, x, y, label = "label", family = "", size = 8, nudge = 0.6) {
  last <- d[!is.na(d[[y]]), ]
  last <- last[order(last$iso, -last[[x]]), ]; last <- last[!duplicated(last$iso), ]
  ggrepel::geom_text_repel(data = last, ggplot2::aes(x = .data[[x]], y = .data[[y]], label = .data[[label]], colour = iso),
                           family = family, size = yir_pt(size), direction = "y", hjust = 0, nudge_x = nudge, segment.size = 0.2,
                           segment.colour = YIR_INK[["hairline"]], min.segment.length = 0.3, box.padding = 0.08, point.padding = 0,
                           seed = 1, inherit.aes = FALSE, max.overlaps = Inf)
}

# Time-series line panel used in 3A (and variants). d: iso, year, value, label; partial/provisional rows flagged `prov`.
ab_line_panel <- function(d, ylab, family = "", xlim = c(2000, 2025), ylim = NULL, yfmt = ggplot2::waiver(), hline = NULL,
                          label_size = 8, nudge = 0.6) {
  isos <- unique(d$iso)
  d$core <- d$iso %in% c(AB_CORE)
  if (!"prov" %in% names(d)) d$prov <- FALSE
  obs <- d; obs$value[obs$prov] <- NA
  # Bridge: draw provisional points as a dashed segment from the last observed point.
  pv <- d[d$prov, ]
  if (nrow(pv)) {
    lo <- obs[!is.na(obs$value), ]; lo <- lo[order(lo$iso, -lo$year), ]; lo <- lo[!duplicated(lo$iso) & lo$iso %in% pv$iso, ]
    pv <- rbind(lo, pv)
  }
  p <- ggplot2::ggplot(obs, ggplot2::aes(year, value, colour = iso, group = iso)) +
    (if (!is.null(hline)) ggplot2::geom_hline(yintercept = hline, colour = YIR_INK[["hairline"]], linewidth = 0.3)) +
    ggplot2::geom_line(data = obs[!obs$core, ], linewidth = 0.55, na.rm = TRUE) +
    ggplot2::geom_line(data = obs[obs$core, ], linewidth = 0.95, na.rm = TRUE) +
    (if (nrow(pv)) ggplot2::geom_line(data = pv, linewidth = 0.7, linetype = "22", na.rm = TRUE)) +
    ab_end_labels(d, "year", "value", "label", family = family, size = label_size, nudge = nudge) +
    ab_scale_country(isos) +
    ggplot2::scale_x_continuous(limits = c(xlim[1], xlim[2] + 4.2), breaks = seq(2000, 2025, 5), expand = ggplot2::expansion(mult = c(0.01, 0))) +
    ggplot2::scale_y_continuous(labels = yfmt, expand = ggplot2::expansion(mult = c(0.02, 0.06))) +
    ggplot2::coord_cartesian(ylim = ylim, clip = "off") +
    yir_theme(family = family) + ggplot2::labs(x = NULL, y = ylab)
  p
}

# ---- 3B bubble scatter -----------------------------------------------------------------------------------------------
# d: iso, x, y (USD/MWh, lower = better, axis reversed), size (MVA USD), share (electricity share of TFC), label, year_lab.
# missing: iso, x, label for economies without a comparable industrial price (drawn as a grey strip, never as a value).
ab_bubble <- function(d, missing = NULL, xlab, ylab, family = "", share_lims = c(0.15, 0.35), size_range = c(2, 16),
                      ylim = NULL, xlim = NULL, show_year = FALSE, size_breaks = c(0.5e12, 2e12, 4e12)) {
  cols <- YIR_SEQ[2:6]
  p <- ggplot2::ggplot(d, ggplot2::aes(x, y)) +
    ggplot2::geom_point(ggplot2::aes(size = size, fill = share), shape = 21, colour = YIR_INK[["primary"]], stroke = 0.3, alpha = 0.92) +
    ggrepel::geom_text_repel(ggplot2::aes(label = if (show_year) paste0(label, " (", year_lab, ")") else label),
                             family = family, size = yir_pt(8.5), colour = YIR_INK[["primary"]], seed = 2, box.padding = 0.55,
                             point.padding = 0.4, min.segment.length = 0.2, segment.size = 0.2, segment.colour = YIR_INK[["muted"]]) +
    ggplot2::scale_size_area(max_size = size_range[2], breaks = size_breaks,
                             labels = function(v) paste0("$", v / 1e12, "tn"), name = "Manufacturing value added") +
    ggplot2::scale_fill_gradientn(colours = cols, limits = share_lims, oob = scales::squish,
                                  labels = function(v) paste0(round(100 * v), "%"), name = "Electricity share of final energy") +
    ggplot2::scale_y_reverse(expand = ggplot2::expansion(mult = 0.08)) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = 0.06)) +
    ggplot2::coord_cartesian(ylim = ylim, xlim = xlim, clip = "off") +
    yir_theme(family = family, grid = "both") +
    ggplot2::theme(legend.position = "bottom", legend.box = "vertical", legend.title = ggplot2::element_text(colour = YIR_INK[["secondary"]], size = 7.5),
                   legend.text = ggplot2::element_text(size = 7.5), legend.box.just = "left", legend.spacing.y = ggplot2::unit(0, "pt"),
                   legend.key.width = ggplot2::unit(1.6, "lines"), legend.key.height = ggplot2::unit(0.5, "lines")) +
    ggplot2::guides(size = ggplot2::guide_legend(order = 2, override.aes = list(fill = YIR_INK[["faint"]])),
                    fill = ggplot2::guide_colourbar(order = 1, barheight = ggplot2::unit(0.45, "lines"))) +
    ggplot2::labs(x = xlab, y = ylab)
  p
}

# ---- 3C stacked bars ---------------------------------------------------------------------------------------------------
ab_tech_cols <- function() c("Fossil (unabated)" = YIR_COL[["fossil"]], Nuclear = YIR_COL[["nuclear"]], Hydro = YIR_COL[["hydro"]],
                             "Bioenergy, geothermal & other" = YIR_COL[["bioenergy"]], Wind = YIR_COL[["wind"]], Solar = YIR_COL[["solar"]])
# d: label (country, ordered factor), tech, value. Negative values (retirements, lower fossil output) stack below zero.
ab_stack_bars <- function(d, xlab, family = "", net = NULL, fmt = function(v) format(round(v), big.mark = ","), legend = TRUE,
                          net_size = 7.5, missing = NULL) {
  d$tech <- factor(d$tech, levels = names(ab_tech_cols()))
  p <- ggplot2::ggplot(d, ggplot2::aes(y = label, x = value, fill = tech)) +
    ggplot2::geom_vline(xintercept = 0, colour = YIR_INK[["muted"]], linewidth = 0.3) +
    ggplot2::geom_col(width = 0.72, colour = NA, position = ggplot2::position_stack(reverse = TRUE)) +
    ggplot2::scale_fill_manual(values = ab_tech_cols(), drop = FALSE) +
    ggplot2::scale_x_continuous(labels = fmt, expand = ggplot2::expansion(mult = c(0.02, 0.14))) +
    yir_theme(family = family, grid = "x") +
    ggplot2::theme(legend.position = if (legend) "top" else "none", axis.text.y = ggplot2::element_text(colour = YIR_INK[["primary"]], size = 8.5)) +
    ggplot2::guides(fill = ggplot2::guide_legend(nrow = 2, byrow = TRUE)) +
    ggplot2::labs(x = xlab, y = NULL)
  if (!is.null(net)) p <- p + ggplot2::geom_point(data = net, ggplot2::aes(y = label, x = value), inherit.aes = FALSE, shape = 124, size = 3.2,
                                                  colour = YIR_INK[["primary"]]) +
    ggplot2::geom_text(data = net, ggplot2::aes(y = label, x = pmax(pos, value), label = txt), inherit.aes = FALSE, hjust = -0.15,
                       family = family, size = yir_pt(net_size), colour = YIR_INK[["primary"]])
  if (!is.null(missing) && nrow(missing)) p <- p + ggplot2::geom_text(data = missing, ggplot2::aes(y = label, x = 0, label = "n/a: no verified data"),
                                                    inherit.aes = FALSE, hjust = -0.05, family = family, size = yir_pt(7.5), colour = YIR_INK[["muted"]], fontface = "italic")
  p
}

# ---- 3D/3E scatter -------------------------------------------------------------------------------------------------------
# d: iso, x, y, label, group ("highlight"/"context"). Optional diagonal (y = x) and reference lines.
ab_scatter <- function(d, xlab, ylab, family = "", diag = FALSE, xfmt = ggplot2::waiver(), yfmt = ggplot2::waiver(),
                       vline = NULL, vlab = NULL, hline = NULL, size = NULL, label_all = TRUE, yrev = FALSE) {
  d$hl <- d$group == "highlight"
  p <- ggplot2::ggplot(d, ggplot2::aes(x, y))
  if (diag) p <- p + ggplot2::geom_abline(slope = 1, intercept = 0, colour = YIR_INK[["hairline"]], linewidth = 0.4, linetype = "22")
  if (!is.null(hline)) p <- p + ggplot2::geom_hline(yintercept = hline, colour = YIR_INK[["hairline"]], linewidth = 0.3)
  if (!is.null(vline)) {
    p <- p + ggplot2::geom_vline(xintercept = vline, colour = YIR_COL[["accent"]], linewidth = 0.4, linetype = "22")
    if (!is.null(vlab)) p <- p + ggplot2::annotate("text", x = vline, y = Inf, label = vlab, hjust = -0.04, vjust = 1.3, family = family,
                                                   size = yir_pt(7), colour = YIR_COL[["accent"]], lineheight = 0.9)
  }
  p <- p + ggplot2::geom_point(data = d[!d$hl, ], colour = YIR_COL[["other"]], size = 1.8, alpha = 0.9) +
    ggplot2::geom_point(data = d[d$hl, ], ggplot2::aes(colour = iso), size = 3) +
    ggrepel::geom_text_repel(data = if (label_all) d else d[d$hl, ], ggplot2::aes(label = label, colour = ifelse(hl, iso, "Other")),
                             family = family, size = yir_pt(7.5), seed = 3, box.padding = 0.3, min.segment.length = 0.25,
                             segment.size = 0.2, max.overlaps = Inf) +
    ggplot2::scale_colour_manual(values = c(stats::setNames(ab_col(unique(d$iso)), unique(d$iso)), Other = YIR_INK[["muted"]]), guide = "none") +
    ggplot2::scale_x_continuous(labels = xfmt, expand = ggplot2::expansion(mult = 0.06)) +
    (if (yrev) ggplot2::scale_y_reverse(labels = yfmt, expand = ggplot2::expansion(mult = 0.06))
     else ggplot2::scale_y_continuous(labels = yfmt, expand = ggplot2::expansion(mult = 0.06))) +
    yir_theme(family = family, grid = "both") + ggplot2::labs(x = xlab, y = ylab)
  p
}
