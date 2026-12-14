# Charts of the opening section of the trade-fence explainer (00a trade overview, 00b rewiring, 00c policy
# timeline, analysis/fence_change_vs_diversification). Pure: data frames in, ggplots out. Uses the visual system of
# explainer_charts.R (TFE_INK, tfe_theme, tfe_labs, tfe_bn, TFE_TECH_LABEL).

# Colour constants of this file for a ground (see "Grounds" in explainer_charts.R). Self-contained: both grounds are
# written out here, because a script switches ground by assigning these lists over the constants (list2env). On blue,
# the NEIS navy series become light grey, context greys recede and the light window shading becomes a navy just off
# the ground.
tfe_palette_overview <- function(ground = c("white", "blue")) {
  switch(match.arg(ground),
         white = list(
           TFE_FLOW_COL = c(Imports = "#016787", Exports = "#a3b63b"),
           TFE_REWIRING_KIND_COL = c(Technology = "#1889b0", `Product group` = "#55c4c5"),
           TFE_WINDOW_FILL = "#eef7fc",
           TFE_CELL_POINT_COL = "#1889b0",
           TFE_EXPORT_CONTEXT_COL = "#d3dce2",
           TFE_EXPORT_HIGHLIGHT_COL = "#1189b1",
           TFE_NIPO_FAMILY_COL = c(`Domestic subsidies` = "#001f3e", `Export incentives` = "#1189b1",
                                   `Import tariffs and barriers` = "#f58229", `Trade defence` = "#fbc08f",
                                   `Export restrictions` = "#a3b53a", `Localisation, procurement and FDI rules` = "#55c3c4",
                                   `Sanctions and other` = "#c4c9cf"),
           TFE_NIPO_JUR_COL = c(China = "#f58229", `United States` = "#001f3e", `European Union` = "#1189b1",
                                India = "#a3b53a", `Other economies` = "#9ca3af")),
         blue = list(
           TFE_FLOW_COL = c(Imports = "#3fa5cd", Exports = "#a3b63b"),
           TFE_REWIRING_KIND_COL = c(Technology = "#1889b0", `Product group` = "#55c4c5"),
           # window shading only just off the ground, as #eef7fc is on white, so the ground-filled event labels
           # inside a window do not show as dark patches
           TFE_WINDOW_FILL = "#08294a",
           TFE_CELL_POINT_COL = "#1889b0",
           # context lines about 1.6:1 on the navy (as #d3dce2 is on white), so the highlight series stands out
           TFE_EXPORT_CONTEXT_COL = "#2c4560",
           TFE_EXPORT_HIGHLIGHT_COL = "#1189b1",
           TFE_NIPO_FAMILY_COL = c(`Domestic subsidies` = "#e5e7eb", `Export incentives` = "#1189b1",
                                   `Import tariffs and barriers` = "#f58229", `Trade defence` = "#fbc08f",
                                   `Export restrictions` = "#a3b53a", `Localisation, procurement and FDI rules` = "#55c3c4",
                                   `Sanctions and other` = "#6b7280"),
           # Other economies recede to a darker grey so they do not read as a second pale neutral beside the US
           TFE_NIPO_JUR_COL = c(China = "#f58229", `United States` = "#e5e7eb", `European Union` = "#1189b1",
                                India = "#a3b53a", `Other economies` = "#6b7a8f")))
}
list2env(tfe_palette_overview("white"), environment())

TFE_CAUSAL_NOTE <- "Policy events are shown for context; changes in trade flows cannot be attributed to individual measures from these descriptive charts alone."

tfe_bn_short <- function(x) ifelse(abs(x) >= 1e10, sprintf("$%.0fbn", x / 1e9),
                             ifelse(abs(x) >= 1e9, sprintf("$%.1fbn", x / 1e9), sprintf("$%.0fm", x / 1e6)))

# Panel A: imports and exports by technology (latest period), clean energy and grid apart from fuels, with the
# net balance written at the right of each row.
tfe_chart_00a_tech <- function(bt, family = "") {
  d <- bt[!is.na(bt$imports_2026), ]
  ord <- d$tech[order(d$group, d$imports_2026)]
  long <- rbind(data.frame(tech = d$tech, group = d$group, flow = "Imports", value = d$imports_2026),
                data.frame(tech = d$tech, group = d$group, flow = "Exports", value = d$exports_2026))
  long$tech_f <- factor(long$tech, ord)
  long$flow_f <- factor(long$flow, c("Exports", "Imports"))
  mx <- stats::ave(pmax(d$imports_2026, d$exports_2026), d$group, FUN = max)
  net <- data.frame(tech_f = factor(d$tech, ord), group = d$group, x = mx * 1.36,
                    lab = paste0(ifelse(d$balance_2026 < 0, "−", "+"), tfe_bn_short(abs(d$balance_2026))))
  long$lab <- tfe_bn_short(long$value)
  ggplot2::ggplot(long, ggplot2::aes(y = tech_f, x = value / 1e9, fill = flow_f)) +
    ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.78), width = 0.72) +
    ggplot2::geom_text(ggplot2::aes(label = lab), position = ggplot2::position_dodge(width = 0.78), hjust = -0.12, size = 2.45,
                       colour = TFE_INK[["secondary"]], family = family) +
    ggplot2::geom_text(data = net, ggplot2::aes(y = tech_f, x = x / 1e9, label = lab), inherit.aes = FALSE, hjust = 0, size = 2.7,
                       fontface = "bold", colour = TFE_INK[["primary"]], family = family) +
    ggplot2::facet_wrap(~group, ncol = 1, scales = "free") +
    ggplot2::scale_fill_manual(values = TFE_FLOW_COL, breaks = c("Imports", "Exports"), name = NULL) +
    ggplot2::scale_y_discrete(labels = TFE_TECH_LABEL) +
    ggplot2::scale_x_continuous(labels = function(x) paste0("$", x, "bn"), expand = ggplot2::expansion(mult = c(0, 0.55))) +
    ggplot2::labs(x = NULL, y = NULL) +
    tfe_theme(family = family) +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(), legend.position = "top", legend.justification = "left",
                   strip.text = ggplot2::element_text(hjust = 0, face = "bold", size = 8.8, margin = ggplot2::margin(t = 4, b = 2)),
                   axis.text.y = ggplot2::element_text(size = 9.2, colour = TFE_INK[["primary"]]), panel.spacing.y = grid::unit(0.8, "lines"))
}

# Panel B: imports and exports by stage, all technologies and clean energy and grid only.
tfe_chart_00a_stage <- function(bs, family = "") {
  st <- rev(c("Extraction", "Refining", "Components", "Assembly", "Recovery"))
  long <- rbind(data.frame(basket = bs$basket, stage = bs$stage, flow = "Imports", value = bs$imports_2026),
                data.frame(basket = bs$basket, stage = bs$stage, flow = "Exports", value = bs$exports_2026))
  long$stage_f <- factor(long$stage, st)
  long$flow_f <- factor(long$flow, c("Exports", "Imports"))
  long$basket_f <- factor(sub(" \\(excl. oil, gas, coal\\)", "\n(excl. oil, gas, coal)", long$basket),
                          unique(sub(" \\(excl. oil, gas, coal\\)", "\n(excl. oil, gas, coal)", bs$basket)))
  long$lab <- tfe_bn_short(long$value)
  ggplot2::ggplot(long, ggplot2::aes(y = stage_f, x = value / 1e9, fill = flow_f)) +
    ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.78), width = 0.72) +
    ggplot2::geom_text(ggplot2::aes(label = lab), position = ggplot2::position_dodge(width = 0.78), hjust = -0.12, size = 2.35,
                       colour = TFE_INK[["secondary"]], family = family) +
    ggplot2::facet_wrap(~basket_f, nrow = 1, scales = "free_x") +
    ggplot2::scale_fill_manual(values = TFE_FLOW_COL, breaks = c("Imports", "Exports"), name = NULL, guide = "none") +
    ggplot2::scale_x_continuous(labels = function(x) paste0("$", x, "bn"), expand = ggplot2::expansion(mult = c(0, 0.3)), n.breaks = 3) +
    ggplot2::labs(x = NULL, y = NULL) +
    tfe_theme(family = family) +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(), strip.text = ggplot2::element_text(size = 8.4, face = "bold", lineheight = 0.95),
                   axis.text.y = ggplot2::element_text(size = 9, colour = TFE_INK[["primary"]]), panel.spacing.x = grid::unit(1.2, "lines"))
}

# Chart 00b: import growth x change in China's share, bubbles sized by latest-period imports. Mark sizes are computed
# here as scale_size_area() would (area proportional to imports, `max_size` for the largest) so that product-group
# squares can have a floor (`min_group_size`; the groups are tiny next to the technology baskets and would be specks)
# and the labels can repel from the marks as drawn (ggrepel point.size). `nudge` (data units, by label) starts the
# labels of the crowded cluster near 0% / 0 pts in clear space: Nuclear sits inside the Electric vehicles bubble, so
# its label goes out to the left while the Electric vehicles label goes down to the right. Quadrant labels sit on a
# ground-coloured box (which also keeps descenders inside the panel) so the zero lines pass behind them; bubble labels
# have a ground-coloured halo.
tfe_chart_00b <- function(b, family = "", max_size = 13, min_group_size = 2.4,
                          nudge = list(Solar = c(-10.5, 3.6), Wind = c(8.5, 6), `Electric grid` = c(15.5, 0),
                                       `Electric vehicles` = c(19.8, -8.4), Nuclear = c(-12.7, 2.1), `Permanent magnets` = c(-0.8, -7.6),
                                       `Graphite (natural and artificial)` = c(6, 4))) {
  b$label <- ifelse(is.na(b$label), b$tech, b$label)
  b$size <- sqrt(b$imports_2026 / max(b$imports_2026, na.rm = TRUE)) * max_size
  b$size <- ifelse(b$kind == "Product group", pmax(b$size, min_group_size), b$size)
  nx <- vapply(b$label, function(l) if (l %in% names(nudge)) nudge[[l]][1] else 0, numeric(1), USE.NAMES = FALSE)
  ny <- vapply(b$label, function(l) if (l %in% names(nudge)) nudge[[l]][2] else 0, numeric(1), USE.NAMES = FALSE)
  xl <- range(c(b$imports_change_pct, 0), na.rm = TRUE) + c(-15, 15)
  yl <- c(min(b$china_share_change_pts, 0, na.rm = TRUE) - 9, max(b$china_share_change_pts, 0, na.rm = TRUE) + 10)
  q <- data.frame(x = c(xl[2], xl[1], xl[2], xl[1]), y = c(yl[1], yl[1], yl[2], yl[2]), hj = c(1, 0, 1, 0), vj = c(0, 0, 1, 1),
                  lab = c("Diversification during expansion", "Diversification through\ncontraction / substitution",
                          "Deepening dependence", "Concentration despite contraction"))
  ggplot2::ggplot(b, ggplot2::aes(x = imports_change_pct, y = china_share_change_pts)) +
    ggplot2::geom_hline(yintercept = 0, colour = TFE_INK[["muted"]], linewidth = 0.4) +
    ggplot2::geom_vline(xintercept = 0, colour = TFE_INK[["muted"]], linewidth = 0.4) +
    ggplot2::geom_label(data = q, ggplot2::aes(x = x, y = y, label = lab, hjust = hj, vjust = vj), inherit.aes = FALSE, size = 2.6,
                        colour = TFE_INK[["placeholder"]], fill = TFE_INK[["surface"]], label.size = 0, label.r = grid::unit(0, "lines"),
                        label.padding = grid::unit(0.1, "lines"), fontface = "italic", lineheight = 0.9, family = family) +
    ggplot2::geom_point(ggplot2::aes(size = size, fill = kind, shape = kind), colour = TFE_INK[["surface"]], stroke = 0.5, alpha = 0.88) +
    ggrepel::geom_text_repel(ggplot2::aes(label = label, point.size = size), size = 2.9, family = family, colour = TFE_INK[["primary"]], seed = 3,
                             bg.colour = TFE_INK[["surface"]], bg.r = 0.12, box.padding = 0.25, point.padding = 0.1, nudge_x = nx, nudge_y = ny,
                             max.iter = 1e5, max.time = 5, min.segment.length = 0.2, segment.colour = TFE_INK[["muted"]], segment.size = 0.25) +
    ggplot2::scale_size_identity() +
    ggplot2::scale_fill_manual(values = TFE_REWIRING_KIND_COL, name = NULL) +
    ggplot2::scale_shape_manual(values = c(Technology = 21, `Product group` = 22), name = NULL) +
    ggplot2::scale_x_continuous(labels = function(x) paste0(ifelse(x > 0, "+", ""), x, "%"), limits = xl, expand = c(0, 0)) +
    ggplot2::scale_y_continuous(labels = function(x) paste0(ifelse(x > 0, "+", ""), x, " pts"), limits = yl, expand = c(0, 0)) +
    ggplot2::labs(x = "Change in US import value, January-August 2024 to 2026", y = "Change in China's share of US imports") +
    ggplot2::guides(fill = ggplot2::guide_legend(override.aes = list(size = 4)), shape = ggplot2::guide_legend(override.aes = list(size = 4))) +
    tfe_theme(family = family) +
    ggplot2::theme(legend.position = "top", legend.justification = "left")
}

# Chart 00c: a slim timeline of the key measures, with the two observed windows shaded.
tfe_chart_00c <- function(tl, windows, family = "") {
  k <- tl[toupper(tl$key_event) == "TRUE", ]
  k$date <- as.Date(k$date)
  k <- k[order(k$date), ]
  k$side <- rep(c(1, -1), length.out = nrow(k))
  k$level <- k$side * (0.55 + 0.42 * ((seq_len(nrow(k)) - 1) %/% 2 %% 2))
  k$future <- k$date > as.Date(windows$latest)
  w <- data.frame(xmin = as.Date(windows$start), xmax = as.Date(windows$end), lab = windows$label)
  ggplot2::ggplot(k) +
    ggplot2::annotate("rect", xmin = w$xmin, xmax = w$xmax, ymin = -1.35, ymax = 1.35, fill = TFE_WINDOW_FILL) +
    ggplot2::annotate("text", x = w$xmin + (w$xmax - w$xmin) / 2, y = -1.5, label = w$lab, size = 2.5, colour = TFE_INK[["muted"]], family = family) +
    ggplot2::geom_hline(yintercept = 0, colour = TFE_INK[["secondary"]], linewidth = 0.5) +
    ggplot2::geom_segment(ggplot2::aes(x = date, xend = date, y = 0, yend = level), colour = TFE_INK[["muted"]], linewidth = 0.3,
                          linetype = ifelse(k$future, "22", "solid")) +
    # a proposed (not in force) measure, labelled "Proposed: ...", gets a hollow marker
    ggplot2::geom_point(ggplot2::aes(x = date, y = 0), size = 1.8, shape = 21, stroke = 0.8, colour = TFE_INK[["primary"]],
                        fill = ifelse(grepl("^Proposed", k$short_label), TFE_INK[["surface"]], TFE_INK[["primary"]])) +
    ggplot2::geom_label(ggplot2::aes(x = date, y = level, label = gsub(": ", ":\n", short_label)), size = 2.3, family = family,
                        label.size = 0, fill = paste0(TFE_INK[["surface"]], "ee"), colour = TFE_INK[["primary"]], lineheight = 0.88, label.padding = grid::unit(0.12, "lines")) +
    # a little room either side (days) keeps the end tick labels and the last event label inside the side margins
    ggplot2::scale_x_date(limits = as.Date(c("2024-01-01", "2027-01-31")), breaks = seq(as.Date("2024-01-01"), as.Date("2027-01-01"), by = "6 months"),
                          date_labels = "%b %Y", expand = ggplot2::expansion(add = c(45, 20))) +
    ggplot2::scale_y_continuous(limits = c(-1.65, 1.35)) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(x = NULL, y = NULL) +
    tfe_theme(family = family) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(), axis.text.y = ggplot2::element_blank(), axis.text.x = ggplot2::element_text(size = 8),
                   plot.margin = ggplot2::margin(14, 30, 10, 18))
}

# Analysis: change in all-supplier TRI against change in coercive-supplier share, by technology x stage.
# Bubble diameters are computed as scale_size_area() would, so the labels repel from every bubble as drawn (unlabelled
# cells carry an empty label, which ggrepel avoids without printing); labels have a ground-coloured halo so the
# dashed cut-offs pass behind them. `nudge` (data units, by label) starts a label in clear space: Wind components sits
# between the Electric vehicles assembly, Electric grid assembly and Solar assembly bubbles.
tfe_chart_fence_vs_div <- function(d, fence_line = 10, dep_line = -5, family = "", max_size = 14,
                                   nudge = list(`Wind components` = c(3.5, 5))) {
  d$cell <- paste(TFE_TECH_LABEL[d$tech], tolower(d$stage))
  d$size <- sqrt(d$imports_2024 / max(d$imports_2024, na.rm = TRUE)) * max_size
  d$lab <- ifelse(d$imports_2024 >= 5e9 | abs(d$coercive_share_change_pts) >= 15, d$cell, "")
  nx <- vapply(d$lab, function(l) if (l %in% names(nudge)) nudge[[l]][1] else 0, numeric(1), USE.NAMES = FALSE)
  ny <- vapply(d$lab, function(l) if (l %in% names(nudge)) nudge[[l]][2] else 0, numeric(1), USE.NAMES = FALSE)
  ggplot2::ggplot(d, ggplot2::aes(x = tri_change_pts, y = coercive_share_change_pts)) +
    ggplot2::geom_vline(xintercept = fence_line, linetype = "22", colour = TFE_INK[["muted"]], linewidth = 0.35) +
    ggplot2::geom_hline(yintercept = dep_line, linetype = "22", colour = TFE_INK[["muted"]], linewidth = 0.35) +
    ggplot2::geom_hline(yintercept = 0, colour = TFE_INK[["grid"]], linewidth = 0.4) +
    ggplot2::geom_point(ggplot2::aes(size = size), shape = 21, fill = TFE_CELL_POINT_COL, colour = TFE_INK[["surface"]], alpha = 0.8) +
    ggrepel::geom_text_repel(ggplot2::aes(label = lab, point.size = size), size = 2.6, family = family, colour = TFE_INK[["primary"]], seed = 5,
                             bg.colour = TFE_INK[["surface"]], bg.r = 0.12, box.padding = 0.3, point.padding = 0.25, force = 2,
                             nudge_x = nx, nudge_y = ny, max.iter = 1e5, max.time = 5, max.overlaps = Inf, min.segment.length = 0.2, segment.colour = TFE_INK[["muted"]],
                             segment.size = 0.25) +
    ggplot2::scale_size_identity() +
    ggplot2::scale_x_continuous(labels = function(x) paste0("+", x, " pts")) +
    ggplot2::scale_y_continuous(labels = function(x) paste0(ifelse(x > 0, "+", ""), x, " pts")) +
    ggplot2::labs(x = "Change in Trade Restrictiveness Index, all suppliers (2024 rates to August 2026, Census duty)",
                  y = "Change in coercive-supplier share of imports\n(January-August 2024 to 2026)") +
    tfe_theme(family = family)
}

# Chart 00d: global exports by technology, 12-month rolling total indexed to the 12 months to January 2020, as small
# multiples (each technology in blue over the others in grey).
tfe_chart_00d <- function(s, techs, family = "") {
  s$date <- as.Date(paste0(s$time, "-01"))
  s$tech_f <- factor(TFE_TECH_LABEL[s$tech], TFE_TECH_LABEL[techs])
  bg <- s[c("date", "index", "tech")]
  names(bg)[3] <- "series"
  bg <- merge(bg, data.frame(tech_f = factor(TFE_TECH_LABEL[techs], TFE_TECH_LABEL[techs])), by = NULL)
  # end label above-left of the last point, or below-left when the series has fallen steeply into it (more than 5%
  # below its value six months earlier), where the line would otherwise run through the label
  last <- do.call(rbind, lapply(split(s, s$tech), function(x) {
    x <- x[order(x$date), ]
    n <- nrow(x)
    r <- x[n, ]
    r$vj <- if (n > 6 && x$index[n - 6] > 1.05 * x$index[n]) 1.6 else -0.6
    r
  }))
  ggplot2::ggplot(s, ggplot2::aes(x = date, y = index)) +
    ggplot2::geom_hline(yintercept = 100, colour = TFE_INK[["muted"]], linewidth = 0.3) +
    ggplot2::geom_line(data = bg, ggplot2::aes(group = series), colour = TFE_EXPORT_CONTEXT_COL, linewidth = 0.4) +
    ggplot2::geom_line(colour = TFE_EXPORT_HIGHLIGHT_COL, linewidth = 0.9) +
    ggplot2::geom_point(data = last, colour = TFE_EXPORT_HIGHLIGHT_COL, size = 1.6) +
    ggplot2::geom_text(data = last, ggplot2::aes(label = round(index), vjust = vj), hjust = 1.15, size = 2.7, fontface = "bold",
                       colour = TFE_INK[["primary"]], family = family) +
    ggplot2::facet_wrap(~tech_f, ncol = 3) +
    ggplot2::scale_x_date(date_breaks = "2 years", date_labels = "%Y", expand = ggplot2::expansion(mult = c(0.02, 0.04))) +
    ggplot2::labs(x = NULL, y = "Index, 12 months to January 2020 = 100") +
    tfe_theme(family = family) +
    ggplot2::theme(strip.text = ggplot2::element_text(size = 9.4), panel.spacing = grid::unit(0.8, "lines"),
                   axis.text = ggplot2::element_text(size = 7.8))
}

# ---- chart 00e: distortive policy interventions in electro-industrial sectors (GTA NIPO) --------------------------
# TFE_NIPO_FAMILY_COL and TFE_NIPO_JUR_COL come from tfe_palette_overview() at the top of the file.

# Shaded background behind the years still being documented (from `incomplete_from`).
tfe_incomplete_band <- function(incomplete_from, last_year) {
  ggplot2::annotate("rect", xmin = incomplete_from - 0.5, xmax = last_year + 0.5, ymin = 0, ymax = Inf, fill = TFE_INK[["faint"]], colour = NA)
}

# Panel A: stacked columns by instrument family; years from `incomplete_from` are still being documented by GTA and sit
# on a shaded band, with the partial latest year labelled.
tfe_chart_00e_family <- function(d, family = "", incomplete_from = NULL, partial_label = NULL, line = NULL, line_label = NULL) {
  fams <- names(TFE_NIPO_FAMILY_COL)
  d$family_f <- factor(d$family, rev(fams))
  tot <- stats::aggregate(n ~ year, data = d, FUN = sum)
  yrs <- sort(unique(d$year))
  lab <- as.character(yrs)
  if (!is.null(partial_label)) lab[yrs == max(yrs)] <- partial_label
  p <- ggplot2::ggplot(d, ggplot2::aes(x = year, y = n, fill = family_f))
  if (!is.null(incomplete_from)) p <- p + tfe_incomplete_band(incomplete_from, max(yrs))
  p <- p +
    ggplot2::geom_col(width = 0.78, colour = TFE_INK[["surface"]], linewidth = 0.15) +
    ggplot2::geom_text(data = tot, ggplot2::aes(x = year, y = n, label = format(n, big.mark = ",")), inherit.aes = FALSE,
                       vjust = -0.45, size = 2.35, colour = TFE_INK[["secondary"]], family = family) +
    ggplot2::scale_fill_manual(values = TFE_NIPO_FAMILY_COL, breaks = fams, limits = fams, name = NULL) +
    ggplot2::scale_x_continuous(breaks = yrs, labels = lab, expand = ggplot2::expansion(add = 0.5)) +
    ggplot2::scale_y_continuous(labels = function(x) format(x, big.mark = ","), expand = ggplot2::expansion(mult = c(0, 0.22))) +
    ggplot2::labs(x = NULL, y = "Interventions announced") +
    tfe_theme(family = family) +
    ggplot2::theme(panel.grid.major.x = ggplot2::element_blank(), legend.position = "top", legend.justification = "left",
                   legend.text = ggplot2::element_text(size = 7.6), legend.key.size = grid::unit(0.32, "cm"),
                   axis.text.x = ggplot2::element_text(size = 7.2, angle = 90, vjust = 0.5, hjust = 1)) +
    ggplot2::guides(fill = ggplot2::guide_legend(nrow = 3, byrow = TRUE))
  if (!is.null(line)) {
    p <- p + ggplot2::geom_line(data = line, ggplot2::aes(x = year, y = n), inherit.aes = FALSE, colour = TFE_INK[["primary"]],
                                linewidth = 0.55, linetype = "22") +
      ggplot2::geom_point(data = line, ggplot2::aes(x = year, y = n), inherit.aes = FALSE, colour = TFE_INK[["primary"]], size = 0.9)
    if (!is.null(line_label)) {
      lx <- line[line$year == min(line$year), ]
      # the leader runs from the line up to the annotation, passing behind that year's total label: one piece up to
      # the bar top, the next from just above the label
      t0 <- tot$n[tot$year == lx$year]
      y_lo <- lx$n * 1.08
      y_up <- if (length(t0)) max(y_lo, t0 + 0.075 * max(tot$n)) else y_lo
      p <- p + ggplot2::annotate("text", x = lx$year - 0.4, y = max(tot$n) * 1.06, label = line_label, hjust = 0, size = 2.3,
                                 colour = TFE_INK[["primary"]], family = family) +
        ggplot2::annotate("segment", x = lx$year, xend = lx$year, y = y_up, yend = max(tot$n) * 1.03, colour = TFE_INK[["primary"]],
                          linewidth = 0.25)
      if (length(t0) && y_lo < t0) {
        p <- p + ggplot2::annotate("segment", x = lx$year, xend = lx$year, y = y_lo, yend = t0, colour = TFE_INK[["primary"]], linewidth = 0.25)
      }
    }
  }
  if (!is.null(incomplete_from)) {
    p <- p + ggplot2::annotate("text", x = (incomplete_from + max(yrs)) / 2, y = max(tot$n) * 1.16, label = "provisional",
                               size = 2.3, colour = TFE_INK[["muted"]], family = family, lineheight = 0.9)
  }
  p
}

# Panel B: one line per implementing jurisdiction group, dashed over the years still being documented.
tfe_chart_00e_jurisdiction <- function(d, family = "", incomplete_from = NULL, partial_label = NULL) {
  grp <- names(TFE_NIPO_JUR_COL)
  d <- d[d$jurisdiction_group %in% grp, ]
  d$g <- factor(d$jurisdiction_group, grp)
  cut <- if (is.null(incomplete_from)) max(d$year) + 1 else incomplete_from
  solid <- d[d$year <= cut - 1, ]
  dash <- d[d$year >= cut - 1, ]
  yrs <- sort(unique(d$year))
  lab <- as.character(yrs)
  if (!is.null(partial_label)) lab[yrs == max(yrs)] <- partial_label
  end <- d[d$year == cut - 1, ]
  p <- ggplot2::ggplot(d, ggplot2::aes(x = year, y = n, colour = g, group = g))
  if (!is.null(incomplete_from)) p <- p + tfe_incomplete_band(incomplete_from, max(yrs))
  p +
    ggplot2::geom_line(data = solid, linewidth = 0.85) +
    ggplot2::geom_line(data = dash, linewidth = 0.6, linetype = "22") +
    ggplot2::geom_point(data = end, size = 1.4) +
    ggplot2::scale_colour_manual(values = TFE_NIPO_JUR_COL, breaks = grp, name = NULL) +
    ggplot2::scale_x_continuous(breaks = yrs, labels = lab, expand = ggplot2::expansion(add = 0.5)) +
    ggplot2::scale_y_continuous(labels = function(x) format(x, big.mark = ","), limits = c(0, NA), expand = ggplot2::expansion(mult = c(0, 0.08))) +
    ggplot2::labs(x = NULL, y = "Interventions announced") +
    tfe_theme(family = family) +
    ggplot2::theme(legend.position = "top", legend.justification = "left", legend.text = ggplot2::element_text(size = 7.8),
                   axis.text.x = ggplot2::element_text(size = 7.2, angle = 90, vjust = 0.5, hjust = 1))
}
