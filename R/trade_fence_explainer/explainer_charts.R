# Charts of the NEIS trade-fence explainer (outputs/trade_fence_explainer/README.md). Pure: every function takes
# chart-ready data frames (outputs/trade_fence_explainer/data/) and returns a ggplot; nothing is read or written
# here. scripts/trade_fence_explainer/02_draw_charts.R saves them. Needs ggplot2, scales, ggrepel.
#
# Visual system (one for all eight charts):
# - NEIS ink and surface: white background, ink #111827 / #374151 / #6b7280, hairline grid #e5e7eb, Roboto.
# - Supplier blocs: Trusted NEIS blue #1889b0, Nonaligned neutral grey #9ca3af (deliberately grey: the
#   "neither" group; always direct-labelled), Coercive NEIS orange #f58229 (China drawn in the same orange,
#   named). The dataviz validator passes CVD and normal-vision separation; grey fails its chroma floor by
#   design and grey/orange sit under 3:1 on white, so every bloc mark carries a direct label.
# - Fence height: one NEIS sequential blue ramp, light to dark (Low / Medium / High; TRI bins on chart 2).
# - Yards & Fences verdicts: green / purple / amber / red with glyphs (validator: all checks pass, amber
#   below 3:1 so cells carry glyph and text). Kept apart from the bloc colours on purpose.
# - The six choices are written as words in the cells, never coloured, so the page has one colour system per
#   job.
#
# Grounds. Every chart is drawn on white by default (02_draw_charts.R). The NEIS Chart of the Day cards (neis_card.R;
# 02_draw_charts.R --cards=blue|white) also draw each chart on the NEIS navy ground #001f3e. Each chart file has a
# palette function (tfe_palette_explainer() here, tfe_palette_overview(), tfe_palette_regression()) that returns its
# colour constants for a ground; a script switches ground by assigning those lists over the constants (list2env).
# So chart functions take every colour from a constant, never a literal: marks and text on the ground use the
# TFE_INK roles (they follow the ground); text on a filled mark uses tfe_text_on(fill), which depends on the fill only.

# Ink and surface roles for a ground. White: the NEIS ink scale. Blue: the Chart of the Day dark ground (navy surface,
# white type), the same tokens as the affordability package's blue theme.
tfe_ink <- function(ground = c("white", "blue")) {
  switch(match.arg(ground),
         white = c(primary = "#111827", secondary = "#374151", muted = "#6b7280", grid = "#e5e7eb", faint = "#f3f4f6",
                   surface = "#ffffff", hairline = "#d1d5db", placeholder = "#9ca3af"),
         blue = c(primary = "#ffffff", secondary = "#d1d5db", muted = "#9ca3af", grid = "#14314d", faint = "#0e2a47",
                  surface = "#001f3e", hairline = "#33506d", placeholder = "#7d8b99"))
}

# Dark or light text for a filled mark, from the fill's WCAG relative luminance. The 0.4 threshold reproduces the
# white-ground choices (white on #43a8d0 and darker, dark on #5cbfe8 and lighter). `dark`/`light` may be other inks
# (e.g. a muted grey for secondary labels on light fills).
tfe_text_on <- function(fill, dark = "#111827", light = "#ffffff", threshold = 0.4) {
  rgb <- grDevices::col2rgb(fill) / 255
  lin <- ifelse(rgb <= 0.04045, rgb / 12.92, ((rgb + 0.055) / 1.055)^2.4)
  lum <- 0.2126 * lin[1, ] + 0.7152 * lin[2, ] + 0.0722 * lin[3, ]
  ifelse(lum > threshold, dark, light)
}

# Every colour constant of this file for a ground. Self-contained (literal values for both grounds; it never reads the
# constants, which a script overwrites with list2env). "white" is the published palette. "blue" (navy Chart of the Day
# ground): sequential ramps reverse lightness so more = lighter; series too dark for navy move to a light colour of the
# same hue; context greys recede (#4d6278 / #6b7280); mid-tone NEIS colours (orange, blues, greens, teal, purple, amber,
# red, the bloc grey) stay. A pale tint made on white by alpha (connectors, quadrant shade, table cells) turns muddy over
# navy, so on blue it is an opaque colour drawn at alpha 1. Inks for text on a filled mark do not depend on the ground.
tfe_palette_explainer <- function(ground = c("white", "blue")) {
  ground <- match.arg(ground)
  pick <- function(white, blue) if (ground == "white") white else blue
  list(
    TFE_INK = tfe_ink(ground),
    # ggplot2's base text colour (legends that set none): black on white, white on navy
    TFE_TEXT_BASE = pick("black", "#ffffff"),
    # inks for text and small marks drawn on a filled mark (arguments to tfe_text_on)
    TFE_ON_FILL = c(dark = "#111827", muted = "#6b7280", light = "#ffffff"),
    TFE_BLOC = c(Trusted = "#1889b0", Nonaligned = "#9ca3af", Coercive = "#f58229", China = "#f58229",
                 `All suppliers` = pick("#374151", "#d1d5db"), `Coercive excl. China` = "#f58229"),
    # chart 1: the 2024 -> latest connectors, drawn at TFE_LINK_ALPHA. White: the bloc colour at 0.55 (a pale tint on
    # white). Blue: alpha over navy turns the bloc hues muddy, so opaque light tints of the same hue (about the colour
    # the white card renders) at full opacity.
    TFE_BLOC_LINK = c(Trusted = pick("#1889b0", "#7cc3dc"), Nonaligned = pick("#9ca3af", "#c8ccd3"),
                      Coercive = pick("#f58229", "#f9b98a"), China = pick("#f58229", "#f9b98a"),
                      `All suppliers` = pick("#374151", "#8d99a6"), `Coercive excl. China` = pick("#f58229", "#f9b98a")),
    TFE_LINK_ALPHA = pick(0.55, 1),
    # chart 3: bubble opacity (on navy, alpha darkens the bloc colours; overlaps are already split by a ground stroke)
    TFE_BUBBLE_ALPHA = pick(0.85, 1),
    TFE_VERDICT_COL = c(Aligned = "#0e8a3a", `Taxes trusted partners` = "#7b4fbf", `Fence above recommendation` = "#c98500",
                        `Fence below recommendation / missing` = "#d03b3b"),
    # text and glyphs on the verdict fills (chart 5 cells, chart 6 bars): dark on amber (white there is about 3:1)
    TFE_VERDICT_INK = c(Aligned = "#ffffff", `Taxes trusted partners` = "#ffffff", `Fence above recommendation` = "#111827",
                        `Fence below recommendation / missing` = "#ffffff"),
    # Blue: the low step sits just above the navy ground (dark slate blue, white text) so Low recedes as it does on
    # white; it is not the white card's High teal. The light end is spread so adjacent steps stay about 2:1 apart.
    TFE_BAND_COL = c(Low = pick("#e3f3fb", "#1b4468"), Medium = pick("#5cbfe8", "#3fa5cd"), High = pick("#016787", "#b4e7fe")),
    TFE_TRI_BINS = c(`Under 5%` = pick("#e3f3fb", "#1b4468"), `5-15%` = pick("#b4e7fe", "#1286ad"),
                     `15-30%` = pick("#43a8d0", "#5cbfe8"), `30% and over` = pick("#016787", "#eef9ff")),
    # chart 4: the 4 December price-floor flag on a cell, and its outline (NA: a plain solid triangle; on navy a white
    # edge lifts the red off the dark and mid-blue fills)
    TFE_FLAG_COL = "#d03b3b",
    TFE_FLAG_EDGE = pick(NA_character_, "#ffffff"),
    # chart 7: one row per scenario (hollow points are filled with the page colour)
    TFE_SCENARIO_STYLE = data.frame(
      scenario = c("Dec 4 statutory (all measures)", "Without Section 232", "Without Section 301", "Without Section 338", "Without AD/CVD",
                   "2024 rates (pre-2025 baseline)", "Nov 25 USTR proposal"),
      short = c("All measures, 4 Dec 2026", "Without §232 (metals, autos, polysilicon)", "Without §301", "Without §338 (Canada)",
                "Without AD/CVD", "2024 duty rates", "Nov 25 USTR proposal (not in force)"),
      shape = c(21, 21, 22, 23, 24, 21, 25),
      fill = pick(c("#111827", "#ffffff", "#ffffff", "#ffffff", "#ffffff", "#d1d5db", "#ffffff"),
                  c("#ffffff", "#001f3e", "#001f3e", "#001f3e", "#001f3e", "#4d6278", "#001f3e")),
      colour = pick(c("#111827", "#f58229", "#1889b0", "#6b7280", "#7b4fbf", "#9ca3af", "#d6457c"),
                    c("#ffffff", "#f58229", "#1889b0", "#9ca3af", "#7b4fbf", "#6b7280", "#e8679a")),
      offset = c(0, -0.2, 0.12, 0.2, -0.12, 0, 0.3), stringsAsFactors = FALSE),
    # chart 8A: module origins (the four countries hit by the 2025 orders in blues, light to dark kept on navy)
    TFE_MODULE_ORIGINS = c(Vietnam = pick("#016787", "#1286ad"), Thailand = pick("#2792ba", "#3fa5cd"), Malaysia = pick("#5cbfe8", "#75d5fe"),
                           Cambodia = "#b4e7fe", India = "#c2410c", Indonesia = "#f58229", Laos = "#fbbf8a", Philippines = "#55c4c5",
                           Africa = "#a3b63b", China = pick("#7f1d1d", "#f87171"), `All other` = pick("#d1d5db", "#4d6278")),
    # chart 8B: the base and latest periods (the latest emphasised: darker on white, lighter on navy)
    TFE_PERIOD_COL = c(base = pick("#b4e7fe", "#1286ad"), latest = pick("#016787", "#b4e7fe")),
    # chart 8 companion: US module capacity
    TFE_CAPACITY_COL = "#1889b0",
    # Lens scatters (05c-05e): supply-chain stage. Checked with the dataviz palette validator over all pairs, on white
    # and on navy: colour-vision-deficiency and normal-vision separation and 3:1 contrast pass (the violet is lifted on
    # navy for contrast). Deployment appears alone (05e) and takes the Assembly blue: it is scored on the Assembly basket.
    TFE_STAGE_COL = c(Extraction = pick("#6250d6", "#7262dc"), Refining = "#f58229", Components = "#55c4c5", Assembly = "#1889b0",
                      Deployment = "#1889b0", Recovery = "#d6457c"),
    # lens charts: the tint on the quadrant in question, and the outline of the points. Blue: a lighter navy panel (an
    # orange tint over navy composites to a flat slate grey)
    TFE_FOCUS_SHADE = pick("#fdf1e7", "#0b3157"),
    TFE_POINT_EDGE = pick("#1f2937", "#001f3e"),
    # Lens colours of the dashboard (POSTURE_COLOR: Secure, Compete, Deploy) for the three objectives; Other in grey.
    TFE_OBJECTIVE_COL = c(Security = "#f58229", `Industrial competitiveness` = "#1889b0", `Affordability & deployment` = "#a3b63b",
                          Other = "#9ca3af"),
    # chart 9: the fill of cells with instruments, drawn at TFE_TINT_ALPHA. White: the objective colour at 0.16. Blue:
    # opaque deep tints (alpha over navy turns orange brown-grey and lifts the grey Other above the coloured columns),
    # with Other kept just above the ground.
    TFE_OBJECTIVE_TINT = c(Security = pick("#f58229", "#74401c"), `Industrial competitiveness` = pick("#1889b0", "#073c5e"),
                           `Affordability & deployment` = pick("#a3b63b", "#34501f"), Other = pick("#9ca3af", "#142f4c")),
    TFE_TINT_ALPHA = pick(0.16, 1)
  )
}

list2env(tfe_palette_explainer("white"), environment())
TFE_VERDICT_GLYPH <- c(Aligned = "✓", `Taxes trusted partners` = "◆", `Fence above recommendation` = "▲",
                       `Fence below recommendation / missing` = "▽")
TFE_STAGES <- c("Extraction", "Refining", "Components", "Assembly", "Deployment", "Recovery")
TFE_STAGE_AXIS <- c(Extraction = "Extraction", Refining = "Refining", Components = "Compo-\nnents", Assembly = "Assembly",
                    Deployment = "Deploy-\nment", Recovery = "Recovery")
TFE_TECH_LABEL <- c(Batteries = "Batteries", `Electric Vehicles` = "Electric vehicles", Solar = "Solar", Wind = "Wind",
                    `Electric Grid` = "Electric grid", Nuclear = "Nuclear", Gas = "Gas", Oil = "Oil", Coal = "Coal")

tfe_wrap <- function(x, width) paste(strwrap(x, width), collapse = "\n")
tfe_pct <- function(x, d = 1) ifelse(is.na(x), "", paste0(formatC(x, format = "f", digits = d), "%"))
tfe_bn <- function(x, d = 0) paste0("$", formatC(x / 1e9, format = "f", digits = d, big.mark = ","), "bn")

# Spread label positions `y` (one axis's units) so neighbours are at least `gap` apart, keeping their order.
tfe_spread <- function(y, gap) {
  o <- order(y)
  z <- y[o]
  for (i in seq_along(z)[-1]) z[i] <- max(z[i], z[i - 1] + gap)
  out <- y
  out[o] <- z
  out
}

# The house theme. `base` is the body size in points at the 6.5-inch output width.
tfe_theme <- function(base = 9.5, family = "") {
  ggplot2::theme_minimal(base_size = base, base_family = family) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = ggplot2::rel(1.5), colour = TFE_INK[["primary"]], lineheight = 1.05,
                                         margin = ggplot2::margin(b = 5)),
      plot.subtitle = ggplot2::element_text(size = ggplot2::rel(1.02), colour = TFE_INK[["secondary"]], lineheight = 1.2,
                                            margin = ggplot2::margin(b = 10)),
      plot.caption = ggplot2::element_text(size = ggplot2::rel(0.76), colour = TFE_INK[["muted"]], hjust = 0, lineheight = 1.22,
                                           margin = ggplot2::margin(t = 12)),
      plot.title.position = "plot", plot.caption.position = "plot",
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = TFE_INK[["grid"]], linewidth = 0.3),
      axis.text = ggplot2::element_text(colour = TFE_INK[["secondary"]]),
      axis.title = ggplot2::element_text(colour = TFE_INK[["secondary"]], size = ggplot2::rel(0.92)),
      strip.text = ggplot2::element_text(face = "bold", colour = TFE_INK[["primary"]], hjust = 0, size = ggplot2::rel(1.05)),
      legend.position = "none",
      text = ggplot2::element_text(colour = TFE_TEXT_BASE),
      plot.background = ggplot2::element_rect(fill = TFE_INK[["surface"]], colour = NA),
      panel.background = ggplot2::element_rect(fill = TFE_INK[["surface"]], colour = NA),
      plot.margin = ggplot2::margin(14, 16, 10, 14)
    )
}

# No grid and no ticks (tile, bar and table charts). tfe_theme() sets panel.grid.major itself, so a later
# theme(panel.grid = element_blank()) does not reach it (an explicit child element outlives a blank parent): blank the
# major grid by name.
tfe_no_grid <- function() {
  ggplot2::theme(panel.grid = ggplot2::element_blank(), panel.grid.major = ggplot2::element_blank(),
                 panel.grid.minor = ggplot2::element_blank(), axis.ticks = ggplot2::element_blank())
}

tfe_labs <- function(title, subtitle, caption, wt = 58, ws = 92, wc = 128) {
  ggplot2::labs(title = tfe_wrap(title, wt), subtitle = if (is.null(subtitle)) NULL else tfe_wrap(subtitle, ws),
                caption = paste(vapply(caption, tfe_wrap, character(1), width = wc), collapse = "\n"))
}

# ---- chart 1: the fence rising ---------------------------------------------------------------------------------
tfe_chart_01 <- function(d, family = "") {
  rows <- c("China", "Coercive", "Nonaligned", "Trusted", "All suppliers")
  lab <- c(China = "China", Coercive = "Coercive suppliers", Nonaligned = "Nonaligned suppliers", Trusted = "Trusted suppliers",
           `All suppliers` = "All suppliers")
  d <- d[d$supplier_group %in% rows, ]
  d$row <- factor(d$supplier_group, rev(rows))
  d$col <- unname(TFE_BLOC[d$supplier_group])
  d$link <- unname(TFE_BLOC_LINK[d$supplier_group])
  d$right <- sprintf("%s  ×%.1f", tfe_pct(d$tri_latest), d$tri_latest / d$tri_2024)
  # optional prospective marker (25 Nov 2026 USTR proposal, not in force): a hollow diamond reached by a dashed link from
  # the observed value, with a tick at the 4 December statutory regime the proposal is added to
  prop <- all(c("tri_proposal_base", "tri_dec4_modeled") %in% names(d)) && !anyNA(d$tri_proposal_base)
  d$xr <- if (prop) pmax(d$tri_latest, d$tri_proposal_base, d$tri_dec4_modeled) + 0.9 else d$tri_latest + 0.8
  if (prop) d$right <- sprintf("%s  ×%.1f  → %s", tfe_pct(d$tri_latest), d$tri_latest / d$tri_2024, tfe_pct(d$tri_proposal_base))
  p <- ggplot2::ggplot(d, ggplot2::aes(y = row)) +
    ggplot2::geom_segment(ggplot2::aes(x = tri_2024, xend = tri_latest, yend = row), colour = d$link, linewidth = 1.1, alpha = TFE_LINK_ALPHA)
  if (prop) p <- p +
    ggplot2::geom_segment(ggplot2::aes(x = tri_latest, xend = tri_proposal_base, yend = row), colour = d$col, linewidth = 0.55, linetype = "22") +
    ggplot2::geom_point(ggplot2::aes(x = tri_dec4_modeled), shape = 124, size = 3.4, colour = TFE_INK[["muted"]]) +
    ggplot2::geom_point(ggplot2::aes(x = tri_proposal_base), shape = 23, size = 3.3, stroke = 1, fill = TFE_INK[["surface"]], colour = d$col)
  p +
    ggplot2::geom_point(ggplot2::aes(x = tri_2024), shape = 21, size = 3.4, stroke = 1, fill = TFE_INK[["surface"]], colour = d$col) +
    ggplot2::geom_point(ggplot2::aes(x = tri_latest), shape = 21, size = 3.8, stroke = 0.6, fill = d$col, colour = TFE_INK[["surface"]]) +
    # start values on a ground-coloured box, so the 0% gridline breaks behind a value near zero instead of crossing it
    ggplot2::geom_label(ggplot2::aes(x = tri_2024 - 0.7, label = tfe_pct(tri_2024)), hjust = 1, size = 3.0, colour = TFE_INK[["muted"]],
                        fill = TFE_INK[["surface"]], label.size = 0, label.r = grid::unit(0, "lines"), label.padding = grid::unit(0.06, "lines"),
                        family = family) +
    ggplot2::geom_text(ggplot2::aes(x = xr, label = right), hjust = 0, size = if (prop) 2.9 else 3.2, fontface = "bold",
                       colour = TFE_INK[["primary"]], family = family) +
    ggplot2::scale_y_discrete(labels = lab) +
    ggplot2::scale_x_continuous(limits = c(-4, if (prop) max(36, max(d$xr) + 23) else 36), breaks = seq(0, 40, 10), labels = function(x) paste0(x, "%"), expand = c(0, 0)) +
    ggplot2::labs(x = "Trade Restrictiveness Index, all US goods imports", y = NULL) +
    tfe_theme(family = family) +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(), axis.text.y = ggplot2::element_text(size = 10, colour = TFE_INK[["primary"]]))
}

# ---- chart 2: tariff map ------------------------------------------------------------------------------------------
tfe_tri_bin <- function(x) {
  out <- ifelse(x < 5, names(TFE_TRI_BINS)[1], ifelse(x < 15, names(TFE_TRI_BINS)[2], ifelse(x < 30, names(TFE_TRI_BINS)[3], names(TFE_TRI_BINS)[4])))
  factor(out, names(TFE_TRI_BINS))
}
tfe_chart_02 <- function(d, techs, family = "") {
  d$in_basket <- d$in_basket %in% TRUE & !is.na(d$tri_all)
  d$thin <- d$thin %in% TRUE & d$in_basket
  d$tech_f <- factor(d$tech, rev(techs))
  d$stage_f <- factor(d$stage, TFE_STAGES)
  d$bin <- tfe_tri_bin(d$tri_all)
  d$txt <- ifelse(d$in_basket, formatC(d$tri_all, format = "f", digits = 0), "")
  d$fill <- unname(TFE_TRI_BINS[as.character(d$bin)])
  d$ink <- ifelse(d$in_basket, tfe_text_on(d$fill), TFE_INK[["primary"]])
  dd <- d[d$in_basket, ]
  na <- d[!d$in_basket, ]
  th <- dd[dd$thin, ]
  ggplot2::ggplot(dd, ggplot2::aes(x = stage_f, y = tech_f)) +
    ggplot2::geom_tile(data = na, fill = TFE_INK[["faint"]], colour = TFE_INK[["surface"]], linewidth = 1.2) +
    ggplot2::geom_text(data = na, label = "–", colour = TFE_INK[["placeholder"]], size = 3.2, family = family) +
    ggplot2::geom_tile(ggplot2::aes(fill = bin), colour = TFE_INK[["surface"]], linewidth = 1.2) +
    ggplot2::geom_text(ggplot2::aes(label = txt, colour = ink, fontface = ifelse(thin, "italic", "bold")), size = 3.5, family = family) +
    ggplot2::geom_point(data = th, shape = 16, size = 1.1, position = ggplot2::position_nudge(x = 0.36, y = 0.28),
                        colour = tfe_text_on(th$fill, dark = TFE_ON_FILL[["muted"]], light = TFE_ON_FILL[["light"]])) +
    ggplot2::annotate("rect", xmin = 4.5, xmax = 5.5, ymin = 0.5, ymax = length(techs) + 0.5, fill = NA, colour = TFE_INK[["muted"]],
                      linewidth = 0.35, linetype = "22") +
    ggplot2::scale_fill_manual(values = TFE_TRI_BINS, drop = FALSE, name = "Trade Restrictiveness Index (TRI)") +
    ggplot2::scale_colour_identity() +
    ggplot2::scale_x_discrete(limits = TFE_STAGES, position = "top", labels = c(TFE_STAGE_AXIS[1:4], Deployment = "Deploy-\nment*", Recovery = "Recovery")) +
    ggplot2::scale_y_discrete(limits = rev(techs), labels = TFE_TECH_LABEL) +
    ggplot2::labs(x = NULL, y = NULL) +
    ggplot2::guides(fill = ggplot2::guide_legend(nrow = 1, title.position = "top", keywidth = grid::unit(1.5, "lines"),
                                                 keyheight = grid::unit(0.75, "lines"))) +
    tfe_theme(family = family) +
    tfe_no_grid() +
    ggplot2::theme(axis.text.x.top = ggplot2::element_text(size = 9.2, colour = TFE_INK[["primary"]], lineheight = 0.9),
                   axis.text.y = ggplot2::element_text(size = 10, colour = TFE_INK[["primary"]]), legend.position = "top",
                   legend.justification = "left", legend.title = ggplot2::element_text(size = 8.5, colour = TFE_INK[["secondary"]]),
                   legend.text = ggplot2::element_text(size = 8.5, colour = TFE_INK[["secondary"]]), legend.margin = ggplot2::margin(0, 0, 4, 0))
}

# ---- chart 3: who gets through the gate --------------------------------------------------------------------------
tfe_chart_03 <- function(d, groups, family = "") {
  d <- d[d$plotted %in% TRUE, ]
  d$col <- unname(TFE_BLOC[d$group])
  d$size_bn <- d$two_way_trade_2024_usd / 1e9
  lab <- d[d$label %in% TRUE, ]
  g <- groups[groups$group %in% c("Trusted", "Nonaligned", "Coercive", "Coercive excl. China"), ]
  g$col <- unname(TFE_BLOC[g$group])
  g$txt <- paste0(c(Trusted = "Trusted", Nonaligned = "Nonaligned", Coercive = "Coercive", `Coercive excl. China` = "Excl. China")[g$group],
                  " ", tfe_pct(g$effective_rate))
  g$lty <- ifelse(g$group == "Coercive excl. China", "dotted", "dashed")
  ymax <- max(d$effective_rate, na.rm = TRUE) * 1.08
  g$ylab <- tfe_spread(g$effective_rate, ymax * 0.045)
  # Names repel from every bubble (ggrepel point.size: the drawn size from scale_size_area below, max_size *
  # sqrt(v / max v), x 1.3 as ggrepel under-reads a big bubble's height) and from points strung along the group lines
  # (empty labels), and sit on a ground-coloured halo. A big bubble's name starts just right of its edge (radius 0.375
  # x the point's font size, over a panel about 5 inches wide). max.time is raised so the repel always runs its full
  # iterations (ggrepel's 0.5 s default cut it short on a busy machine, so the layout varied from run to run).
  drawn <- 15 * sqrt(d$size_bn / max(d$size_bn, na.rm = TRUE))
  d$psize <- 1.3 * drawn
  d$nx <- ifelse(drawn > 8, 0.375 * drawn * ggplot2::.pt / 72 / 5 * 1.07, 0)
  d$rlab <- ifelse(d$label %in% TRUE, d$name, "")
  xs <- seq(-0.02, 1, by = 0.01)
  rep_d <- rbind(d[c("s_partner", "effective_rate", "rlab", "psize", "nx")],
                 data.frame(s_partner = rep(xs, nrow(g)), effective_rate = rep(g$effective_rate, each = length(xs)), rlab = "", psize = 1.5, nx = 0))
  ggplot2::ggplot(d, ggplot2::aes(x = s_partner, y = effective_rate)) +
    ggplot2::geom_hline(data = g, ggplot2::aes(yintercept = effective_rate), colour = g$col, linewidth = 0.45, linetype = g$lty) +
    ggplot2::geom_point(ggplot2::aes(size = size_bn), shape = 21, fill = d$col, colour = TFE_INK[["surface"]], stroke = 0.5, alpha = TFE_BUBBLE_ALPHA) +
    ggrepel::geom_text_repel(data = rep_d, ggplot2::aes(label = rlab, point.size = psize), nudge_x = rep_d$nx, size = 3.1, family = family, colour = TFE_INK[["primary"]],
                             bg.colour = TFE_INK[["surface"]], bg.r = 0.12,
                             min.segment.length = 0.2, segment.colour = TFE_INK[["muted"]], segment.size = 0.25, box.padding = 0.3,
                             point.padding = 0.2, force_pull = 1.5, seed = 7, max.overlaps = Inf, max.iter = 20000, max.time = 10) +
    ggplot2::scale_size_area(max_size = 15, guide = "none") +
    ggplot2::scale_x_continuous(breaks = c(0, 0.25, 0.5, 0.75, 1),
                                labels = c("0\nvotes with\nChina", "0.25", "0.5", "0.75", "1\nvotes with\nthe US")) +
    # the group-line labels are a right-hand axis (spread apart at ylab), so the layout keeps room for them whatever the
    # plot margins (the NEIS card replaces them)
    ggplot2::scale_y_continuous(labels = function(x) paste0(x, "%"), expand = c(0, 0),
                                sec.axis = ggplot2::dup_axis(name = NULL, breaks = g$ylab, labels = g$txt)) +
    ggplot2::coord_cartesian(xlim = c(-0.02, 1.0), ylim = c(0, ymax), clip = "off") +
    ggplot2::labs(x = "Position on the US-China axis of UN General Assembly votes", y = "Effective tariff paid, June-August 2026") +
    tfe_theme(family = family) +
    ggplot2::theme(axis.text.y.right = ggplot2::element_text(size = 2.6 * ggplot2::.pt, colour = TFE_INK[["secondary"]], hjust = 0,
                                                             lineheight = 0.85, margin = ggplot2::margin(l = 4)))
}

# ---- chart 4: multi-tool fence -------------------------------------------------------------------------------------
TFE_TOOL_AXIS <- c(Tariffs = "Tariffs", `AD/CVD` = "AD/\nCVD", `Import bans` = "Import\nbans", `Quotas / licensing` = "Quotas,\nlicences",
                   `Local-content rules` = "Local-\ncontent\nrules", `Local-content incentives` = "Local-\ncontent\nincentives",
                   `Public purchasing` = "Public\npurch-\nasing", `Investment restrictions` = "Invest-\nment\nlimits",
                   `Export controls` = "Export\ncontrols")
tfe_chart_04 <- function(d, family = "", dec4_flags = NULL) {
  tools <- names(TFE_TOOL_AXIS)
  levels_y <- rev(c(" ", "Extraction", "Refining", "Components", "Assembly / Deployment", "Recovery"))
  d$tool_f <- factor(d$tool, tools)
  d$stage_f <- factor(d$stage, levels_y)
  techs <- c("Electric grid", "Solar", "Batteries")
  d$tech_f <- factor(c(`Electric Grid` = "Electric grid", Solar = "Solar", Batteries = "Batteries")[d$tech], techs)
  d$band_f <- factor(d$band, c("Low", "Medium", "High"))
  d$txt <- paste0(substr(d$band, 1, 1), ifelse(d$single_measure %in% TRUE, "†", ""))
  band_fill <- unname(TFE_BAND_COL[d$band])
  # threshold 0.3: dark text on the Medium step on both grounds (white on navy's #3fa5cd would be 2.8:1, dark 6.3:1);
  # the white-ground choices (dark on Low and Medium, white on High) are unchanged
  d$ink <- ifelse(is.na(band_fill), TFE_INK[["primary"]], tfe_text_on(band_fill, threshold = 0.3))
  hdr <- data.frame(tech_f = factor("Electric grid", techs), stage_f = factor(" ", levels_y), x = c(2.5, 6, 8.5),
                    label = c("At the border", "In the domestic market", "Capital & tech"))
  hdr_tick <- data.frame(tech_f = factor("Electric grid", techs), stage_f = factor(" ", levels_y), tool_f = factor(tools, tools))
  p <- ggplot2::ggplot(d, ggplot2::aes(x = tool_f, y = stage_f)) +
    ggplot2::geom_blank(data = hdr_tick) +
    ggplot2::geom_tile(ggplot2::aes(fill = band_f), colour = TFE_INK[["surface"]], linewidth = 1.1) +
    ggplot2::geom_text(ggplot2::aes(label = txt, colour = ink), size = 3.0, fontface = "bold", family = family) +
    ggplot2::geom_text(data = hdr, ggplot2::aes(x = x, y = stage_f, label = label), inherit.aes = FALSE, size = 2.9, fontface = "bold",
                       colour = TFE_INK[["secondary"]], family = family, vjust = 0.3, lineheight = 0.85)
  if (!is.null(dec4_flags) && nrow(dec4_flags)) {
    f <- merge(d[c("tech", "stage", "tool", "tool_f", "stage_f", "tech_f")], dec4_flags, by = c("tech", "stage", "tool"))
    nudge <- ggplot2::position_nudge(x = 0.33, y = 0.26)
    p <- p + if (is.na(TFE_FLAG_EDGE)) {
      ggplot2::geom_point(data = f, shape = 17, size = 1.7, colour = TFE_FLAG_COL, position = nudge)
    } else ggplot2::geom_point(data = f, shape = 24, size = 1.45, stroke = 0.45, fill = TFE_FLAG_COL, colour = TFE_FLAG_EDGE, position = nudge)
  }
  # one tile height in every panel: panel heights follow their row counts (ggforce), else equal panels
  facet <- if (requireNamespace("ggforce", quietly = TRUE)) {
    ggforce::facet_col(ggplot2::vars(tech_f), scales = "free_y", space = "free")
  } else ggplot2::facet_wrap(~tech_f, ncol = 1, scales = "free_y")
  p +
    facet +
    ggplot2::geom_vline(xintercept = c(4.5, 7.5), colour = TFE_INK[["secondary"]], linewidth = 0.4) +
    ggplot2::scale_fill_manual(values = TFE_BAND_COL, drop = FALSE, name = "Relative intensity of each policy tool (against the same tool across all US imports)",
                               na.translate = FALSE) +
    ggplot2::scale_colour_identity() +
    ggplot2::scale_x_discrete(position = "top", labels = TFE_TOOL_AXIS, drop = FALSE) +
    ggplot2::scale_y_discrete(limits = function(x) levels_y[levels_y %in% x]) +
    ggplot2::labs(x = NULL, y = NULL) +
    ggplot2::guides(fill = ggplot2::guide_legend(nrow = 1, title.position = "top", keywidth = grid::unit(1.4, "lines"),
                                                 keyheight = grid::unit(0.75, "lines"))) +
    tfe_theme(family = family) +
    tfe_no_grid() +
    ggplot2::theme(axis.text.x.top = ggplot2::element_text(size = 8, lineheight = 0.88, colour = TFE_INK[["primary"]], vjust = 0),
                   axis.text.y = ggplot2::element_text(size = 8.8, colour = TFE_INK[["primary"]]), legend.position = "top", legend.justification = "left",
                   legend.title = ggplot2::element_text(size = 8.3), legend.text = ggplot2::element_text(size = 8.3),
                   strip.text = ggplot2::element_text(margin = ggplot2::margin(t = 6, b = 3)), panel.spacing.y = grid::unit(0.5, "lines"))
}

# ---- chart 5: Yards & Fences audit -----------------------------------------------------------------------------------
tfe_chart_05 <- function(d, techs, family = "", symbol_family = family) {
  d$tech_f <- factor(d$tech, rev(techs))
  d$stage_f <- factor(d$stage, TFE_STAGES)
  ok <- !is.na(d$verdict4) & nzchar(d$verdict4)
  dd <- d[ok, ]
  na <- d[!ok, ]
  na$txt <- ifelse(na$in_basket %in% TRUE | na$strategic_choice %in% "not_assessed", "not\nassessed", "–")
  dd$glyph <- unname(TFE_VERDICT_GLYPH[dd$verdict4])
  dd$ink <- unname(TFE_VERDICT_INK[dd$verdict4])
  ch <- if ("verdict_changed_dec4" %in% names(dd)) dd[dd$verdict_changed_dec4 %in% TRUE, ] else dd[0, ]
  p <- ggplot2::ggplot(dd, ggplot2::aes(x = stage_f, y = tech_f)) +
    ggplot2::geom_tile(data = na, fill = TFE_INK[["faint"]], colour = TFE_INK[["surface"]], linewidth = 1.2) +
    ggplot2::geom_text(data = na, ggplot2::aes(label = txt), colour = TFE_INK[["muted"]], size = 2.3, lineheight = 0.85, family = family) +
    ggplot2::geom_tile(ggplot2::aes(fill = verdict4), colour = TFE_INK[["surface"]], linewidth = 1.2) +
    ggplot2::geom_text(ggplot2::aes(label = glyph), colour = dd$ink, size = 3.0, nudge_y = 0.17, family = symbol_family) +
    ggplot2::geom_text(ggplot2::aes(label = choice_label), colour = dd$ink, size = 2.45, nudge_y = -0.17, family = family, fontface = "bold")
  if (nrow(ch)) p <- p + ggplot2::geom_tile(data = ch, fill = NA, colour = TFE_INK[["primary"]], linewidth = 0.9, width = 0.9, height = 0.88)
  p +
    ggplot2::scale_fill_manual(values = TFE_VERDICT_COL, breaks = names(TFE_VERDICT_COL), drop = FALSE,
                               labels = paste(TFE_VERDICT_GLYPH[names(TFE_VERDICT_COL)], names(TFE_VERDICT_COL))) +
    ggplot2::scale_x_discrete(limits = TFE_STAGES, position = "top", labels = TFE_STAGE_AXIS) +
    ggplot2::scale_y_discrete(limits = rev(techs), labels = TFE_TECH_LABEL) +
    ggplot2::labs(x = NULL, y = NULL, fill = NULL) +
    ggplot2::guides(fill = ggplot2::guide_legend(ncol = 2, byrow = TRUE, keywidth = grid::unit(0.9, "lines"), keyheight = grid::unit(0.8, "lines"))) +
    tfe_theme(family = family) +
    tfe_no_grid() +
    ggplot2::theme(axis.text.x.top = ggplot2::element_text(size = 9.2, colour = TFE_INK[["primary"]], lineheight = 0.9),
                   axis.text.y = ggplot2::element_text(size = 10, colour = TFE_INK[["primary"]]), legend.position = "top", legend.justification = "left",
                   legend.text = ggplot2::element_text(size = 8.6, colour = TFE_INK[["secondary"]], family = symbol_family), legend.margin = ggplot2::margin(0, 0, 4, 0))
}

tfe_chart_05b <- function(d, family = "", symbol_family = family, col = "cells_observed") {
  d$n <- d[[col]]
  d$v <- factor(d$verdict, rev(names(TFE_VERDICT_COL)))
  d$txt <- paste0(TFE_VERDICT_GLYPH[d$verdict], "  ", d$verdict)
  # each label's baseline sits a clear gap above its bar's top edge (bar half-height 0.25), so descenders and the
  # glyphs stay off the bar
  bar_w <- 0.5
  ggplot2::ggplot(d, ggplot2::aes(y = v, x = n)) +
    ggplot2::geom_col(ggplot2::aes(fill = verdict), width = bar_w) +
    ggplot2::geom_text(ggplot2::aes(label = n), hjust = -0.35, size = 5.2, fontface = "bold", colour = TFE_INK[["primary"]], family = family) +
    ggplot2::geom_text(ggplot2::aes(x = 0, y = as.numeric(v) + bar_w / 2 + 0.11, label = txt), hjust = 0, vjust = 0, size = 3.6,
                       colour = TFE_INK[["primary"]], family = symbol_family) +
    ggplot2::scale_fill_manual(values = TFE_VERDICT_COL) +
    ggplot2::scale_x_continuous(limits = c(0, max(d$n) * 1.18), expand = c(0, 0)) +
    ggplot2::scale_y_discrete(expand = ggplot2::expansion(add = c(0.4, 0.9))) +
    ggplot2::labs(x = NULL, y = NULL) +
    tfe_theme(base = 10.5, family = family) +
    tfe_no_grid() +
    ggplot2::theme(axis.text = ggplot2::element_blank())
}

# ---- chart 6: dollar-weighted --------------------------------------------------------------------------------------
tfe_chart_06 <- function(d, family = "") {
  bars <- c(`All suppliers` = "All US imports in the assessed basket", `Trusted partners` = "Imports from trusted partners",
            `All suppliers (excl. oil, gas, coal)` = "All imports, clean-energy and grid technologies only (excl. oil, gas, coal)",
            `Trusted partners (excl. oil, gas, coal)` = "Imports from trusted partners, clean-energy and grid technologies only")
  d <- d[d$suppliers %in% names(bars), ]
  d$panel <- factor(paste0(bars[d$suppliers], ", 2024: ", tfe_bn(d$basis_total_usd)), unique(paste0(bars[d$suppliers], ", 2024: ", tfe_bn(d$basis_total_usd))))
  d$v <- factor(d$verdict, names(TFE_VERDICT_COL))
  d <- d[order(d$panel, d$v), ]
  d$lab <- ifelse(d$share >= 0.08, paste0(round(100 * d$share), "%\n", tfe_bn(d$imports_usd)), ifelse(d$share >= 0.02, paste0(round(100 * d$share), "%"), ""))
  # a narrow sliver (under 4%) takes a smaller label so it keeps an inset from the segment's edges
  d$lab_size <- ifelse(d$share < 0.04, 2.3, 2.9)
  d$ink <- unname(TFE_VERDICT_INK[d$verdict])
  d$bar <- factor("bar")
  # the legend keeps all four verdicts (as chart 5) but says when one is too small to see in any bar
  mx <- vapply(names(TFE_VERDICT_COL), function(v) max(c(0, d$share[d$verdict == v]), na.rm = TRUE), numeric(1))
  key_note <- ifelse(mx <= 0, " (none)", ifelse(mx < 0.001, " (under 0.1%)", ifelse(mx < 0.005, " (under 0.5%)", "")))
  ggplot2::ggplot(d, ggplot2::aes(y = bar, x = share, fill = v, group = v)) +
    ggplot2::geom_col(width = 0.8, colour = TFE_INK[["surface"]], linewidth = 0.6, orientation = "y", position = ggplot2::position_stack(reverse = TRUE)) +
    ggplot2::geom_text(ggplot2::aes(label = lab, colour = ink, size = lab_size), position = ggplot2::position_stack(vjust = 0.5, reverse = TRUE),
                       lineheight = 0.95, family = family, fontface = "bold") +
    ggplot2::facet_wrap(~panel, ncol = 1) +
    ggplot2::scale_fill_manual(values = TFE_VERDICT_COL, breaks = names(TFE_VERDICT_COL), drop = FALSE,
                               labels = paste0(TFE_VERDICT_GLYPH[names(TFE_VERDICT_COL)], " ", names(TFE_VERDICT_COL), key_note)) +
    ggplot2::scale_colour_identity() +
    ggplot2::scale_size_identity() +
    ggplot2::scale_x_continuous(expand = c(0, 0), limits = c(0, 1.001)) +
    ggplot2::labs(x = NULL, y = NULL, fill = NULL) +
    ggplot2::guides(fill = ggplot2::guide_legend(ncol = 2, byrow = TRUE, keywidth = grid::unit(0.9, "lines"), keyheight = grid::unit(0.8, "lines"))) +
    tfe_theme(family = family) +
    tfe_no_grid() +
    ggplot2::theme(axis.text = ggplot2::element_blank(), legend.position = "top", legend.justification = "left",
                   legend.text = ggplot2::element_text(size = 8.6), strip.text = ggplot2::element_text(face = "plain", size = 9.4, margin = ggplot2::margin(t = 8, b = 3)))
}

# ---- chart 7: why allies pay -----------------------------------------------------------------------------------------
# Scenario styles: TFE_SCENARIO_STYLE (tfe_palette_explainer()).
tfe_chart_07 <- function(d, family = "") {
  d$cell <- paste(TFE_TECH_LABEL[d$tech], tolower(d$stage))
  ord <- unique(d$cell)
  d$cell_f <- factor(d$cell, rev(ord))
  s <- TFE_SCENARIO_STYLE[TFE_SCENARIO_STYLE$scenario %in% d$scenario, ]
  d$sc_f <- factor(d$scenario, s$scenario)
  d$y <- as.numeric(d$cell_f) + s$offset[match(d$scenario, s$scenario)]
  rng <- stats::aggregate(tri ~ cell_f, data = d, FUN = range)
  rng <- data.frame(y = as.numeric(rng$cell_f), lo = rng$tri[, 1], hi = rng$tri[, 2])
  full <- d[d$scenario == s$scenario[1], ]
  obs <- unique(d[c("cell_f", "observed_aug2026_trusted_tri")])
  # the headline scenario (all measures) is drawn last, on top of the markers it shares a value with
  d <- d[order(d$scenario == s$scenario[1]), ]
  ggplot2::ggplot(d) +
    ggplot2::geom_segment(data = rng, ggplot2::aes(x = lo, xend = hi, y = y, yend = y), colour = TFE_INK[["grid"]], linewidth = 2.4) +
    ggplot2::geom_point(data = obs, ggplot2::aes(x = observed_aug2026_trusted_tri, y = as.numeric(cell_f)), shape = 124, size = 6, colour = TFE_INK[["muted"]]) +
    ggplot2::geom_point(ggplot2::aes(x = tri, y = y, shape = sc_f, fill = sc_f, colour = sc_f), size = 2.9, stroke = 1.05) +
    ggplot2::geom_text(data = full, ggplot2::aes(x = rng$hi[match(as.numeric(cell_f), rng$y)] + 0.8, y = as.numeric(cell_f), label = tfe_pct(tri)),
                       hjust = 0, size = 2.9, fontface = "bold", colour = TFE_INK[["primary"]], family = family) +
    ggplot2::scale_shape_manual(values = stats::setNames(s$shape, s$scenario), labels = s$short, name = NULL) +
    ggplot2::scale_fill_manual(values = stats::setNames(s$fill, s$scenario), labels = s$short, name = NULL) +
    ggplot2::scale_colour_manual(values = stats::setNames(s$colour, s$scenario), labels = s$short, name = NULL) +
    ggplot2::scale_y_continuous(breaks = seq_along(levels(d$cell_f)), labels = levels(d$cell_f), expand = ggplot2::expansion(add = 0.5)) +
    ggplot2::scale_x_continuous(limits = c(0, max(d$tri) * 1.13), labels = function(x) paste0(x, "%"), expand = c(0, 0)) +
    ggplot2::labs(x = "Trade Restrictiveness Index on trusted-partner imports", y = NULL) +
    ggplot2::guides(shape = ggplot2::guide_legend(ncol = 2, byrow = TRUE)) +
    tfe_theme(family = family) +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(), axis.text.y = ggplot2::element_text(size = 9.6, colour = TFE_INK[["primary"]]),
                   legend.position = "top", legend.justification = "left", legend.text = ggplot2::element_text(size = 8.4),
                   legend.key.height = grid::unit(0.9, "lines"))
}

# ---- chart 8: trade response ---------------------------------------------------------------------------------------
# Origin colours: TFE_MODULE_ORIGINS; period colours of panel B: TFE_PERIOD_COL (tfe_palette_explainer()).
tfe_chart_08a <- function(m, events, family = "", end_date = as.Date("2026-12-31")) {
  m$date <- as.Date(paste0(m$time, "-01"))
  pal <- TFE_MODULE_ORIGINS[names(TFE_MODULE_ORIGINS) %in% m$origin]
  m$origin_f <- factor(m$origin, names(pal))
  ev <- events
  ev$date <- as.Date(ev$date)
  ymax <- max(stats::aggregate(value ~ date, data = m, FUN = sum)$value) / 1e9 * 1.12
  ev$n <- seq_len(nrow(ev))
  # event markers: a numbered circle at the top of each event's line (the line stops under it). An event within about
  # a marker's width (45 days) of the one before is stepped down a row so the two circles do not collide.
  ev$ylab <- ymax * 0.955
  for (i in seq_len(nrow(ev))[-1]) {
    if (as.numeric(ev$date[i] - ev$date[i - 1]) < 45 && ev$ylab[i - 1] == ymax * 0.955) ev$ylab[i] <- ymax * 0.955 - ymax * 0.075
  }
  ggplot2::ggplot(m, ggplot2::aes(x = date, y = value / 1e9)) +
    ggplot2::geom_col(ggplot2::aes(fill = origin_f), width = 26, colour = TFE_INK[["surface"]], linewidth = 0.12) +
    ggplot2::geom_segment(data = ev, ggplot2::aes(x = date, xend = date, y = 0, yend = ylab), inherit.aes = FALSE, colour = TFE_INK[["secondary"]],
                          linewidth = 0.35, linetype = ifelse(ev$future %in% TRUE, "22", "solid")) +
    ggplot2::geom_point(data = ev, ggplot2::aes(x = date, y = ylab), inherit.aes = FALSE, shape = 21, size = 4.3, stroke = 0.45,
                        fill = TFE_INK[["surface"]], colour = TFE_INK[["primary"]]) +
    ggplot2::geom_text(data = ev, ggplot2::aes(x = date, y = ylab, label = n), inherit.aes = FALSE, size = 2.45, family = family,
                       fontface = "bold", colour = TFE_INK[["primary"]]) +
    ggplot2::scale_fill_manual(values = pal, name = NULL,
                               labels = function(x) ifelse(x %in% c("Cambodia", "Laos", "Philippines", "Africa"), paste0(x, " (est.)"), x)) +
    ggplot2::scale_x_date(limits = c(as.Date("2023-12-10"), end_date), date_breaks = "6 months", date_labels = "%b\n%Y", expand = c(0, 0)) +
    ggplot2::scale_y_continuous(labels = function(x) paste0("$", x, "bn"), expand = c(0, 0), limits = c(0, ymax)) +
    ggplot2::labs(x = NULL, y = "US imports per month") +
    ggplot2::guides(fill = ggplot2::guide_legend(nrow = 3, byrow = TRUE, keywidth = grid::unit(0.7, "lines"), keyheight = grid::unit(0.6, "lines"))) +
    tfe_theme(family = family) +
    ggplot2::theme(legend.position = "top", legend.justification = "left", legend.text = ggplot2::element_text(size = 7.8),
                   panel.grid.major.x = ggplot2::element_blank(), legend.margin = ggplot2::margin(0, 0, 0, 0))
}

tfe_chart_08b <- function(d, family = "") {
  ord <- c("China", "Korea", "Japan", "Malaysia", "Thailand", "Vietnam", "All other")
  d <- d[d$origin %in% ord, ]
  p1 <- sub("January-August", "Jan-Aug", d$base_period[1]); p2 <- sub("January-August", "Jan-Aug", d$latest_period[1])
  long <- rbind(data.frame(origin = d$origin, period = p1, value = d$value_base, share = d$share_base),
                data.frame(origin = d$origin, period = p2, value = d$value_latest, share = d$share_latest))
  long$origin_f <- factor(long$origin, rev(ord))
  long$period_f <- factor(long$period, c(p2, p1))
  pal <- stats::setNames(unname(TFE_PERIOD_COL[c("base", "latest")]), c(p1, p2))
  long$lab <- ifelse(long$value < 0.05e9, "<$0.1bn", tfe_bn(long$value, 1))
  # value labels lean away from the pair's centre (base bar drawn above, latest below), so the two stay apart
  long$vj <- ifelse(long$period == p1, 0.3, 0.7)
  sh <- data.frame(origin_f = factor(d$origin, rev(ord)), txt = sprintf("%s%% → %s%%", round(100 * d$share_base), round(100 * d$share_latest)))
  xmax <- max(long$value) / 1e9
  ggplot2::ggplot(long, ggplot2::aes(y = origin_f, x = value / 1e9, fill = period_f)) +
    ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.8), width = 0.74) +
    ggplot2::geom_text(ggplot2::aes(label = lab, vjust = vj), position = ggplot2::position_dodge(width = 0.8), hjust = -0.1, size = 2.4,
                       colour = TFE_INK[["secondary"]], family = family) +
    ggplot2::geom_text(data = sh, ggplot2::aes(y = origin_f, x = xmax * 1.32, label = txt), inherit.aes = FALSE, hjust = 0, size = 2.8,
                       fontface = "bold", colour = TFE_INK[["primary"]], family = family) +
    ggplot2::annotate("text", x = xmax * 1.32, y = length(ord) + 0.62, label = "Share of total", hjust = 0, size = 2.6, colour = TFE_INK[["muted"]], family = family) +
    ggplot2::scale_fill_manual(values = pal, name = NULL, breaks = c(p1, p2)) +
    ggplot2::scale_x_continuous(labels = function(x) paste0("$", x, "bn"), limits = c(0, xmax * 1.62), breaks = pretty(c(0, xmax), 4),
                                expand = c(0, 0)) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(x = "US lithium-ion imports, January-August", y = NULL) +
    ggplot2::guides(fill = ggplot2::guide_legend(nrow = 1)) +
    tfe_theme(family = family) +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(), legend.position = "top", legend.justification = "left",
                   axis.text.y = ggplot2::element_text(size = 9.4, colour = TFE_INK[["primary"]]))
}

# Small companion panel: US module factories' operating capacity, from the reference file.
tfe_chart_08_domestic <- function(d, family = "") {
  d$period_f <- factor(d$label, d$label)
  ggplot2::ggplot(d, ggplot2::aes(x = period_f, y = value)) +
    ggplot2::geom_col(fill = TFE_CAPACITY_COL, width = 0.62) +
    ggplot2::geom_text(ggplot2::aes(label = formatC(value, format = "f", digits = 0)), vjust = -0.4, size = 2.8, family = family, colour = TFE_INK[["primary"]]) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.15))) +
    ggplot2::labs(x = NULL, y = NULL) +
    tfe_theme(family = family) +
    ggplot2::theme(panel.grid.major.x = ggplot2::element_blank(), axis.text.x = ggplot2::element_text(size = 7, lineheight = 0.9),
                   plot.title = ggplot2::element_text(size = 9.6, face = "bold"), plot.subtitle = ggplot2::element_text(size = 7.8))
}

# ---- charts 05c-05e: the posture question in three lenses -----------------------------------------------------------
# Stage colours: TFE_STAGE_COL, quadrant tint TFE_FOCUS_SHADE (tfe_palette_explainer()).

# One lens: a posture measure (x, 0-1) against a Trade Restrictiveness Index (y, percent), one point per cell, filled by
# its supply-chain stage (no legend when there is only one) and sized by 2024 imports, with the engine's threshold (xline), the audit's high-fence line
# (yline) and the four quadrant readings (quad: top-right, bottom-right, top-left, bottom-left). `focus` names the
# quadrant the question is about; its label is drawn in ink, the others in grey. `lab`: logical, which points to name.
tfe_chart_lens <- function(d, x, y, xline, yline, xlab, ylab, quad, focus = 2, lab = rep(TRUE, nrow(d)), family = "",
                           xlim = c(0, 1), shade = TRUE, x_from = NULL, min_move = 0.1) {
  keep <- !is.na(d[[x]]) & !is.na(d[[y]])
  d <- d[keep, , drop = FALSE]
  lab <- as.logical(lab)[keep]
  d$px <- d[[x]]
  d$py <- d[[y]]
  d$name <- ifelse(d$stage == "Deployment", unname(TFE_TECH_LABEL[d$tech]),
                   paste(sub("Electric vehicles", "EV", unname(TFE_TECH_LABEL[d$tech])), tolower(d$stage)))
  d$size_bn <- d$imports_usd / 1e9
  # each bubble's drawn size (scale_size below: range 1.6-11 by area), so labels and arrows can keep clear of it
  sr <- range(d$size_bn, na.rm = TRUE)
  d$psize <- if (diff(sr) > 0) 1.6 + 9.4 * sqrt((d$size_bn - sr[1]) / diff(sr)) else 6
  d$psize[is.na(d$psize)] <- 1
  d$rlab <- ifelse(lab %in% TRUE, d$name, "")
  ymax <- max(c(d$py, yline * 2), na.rm = TRUE) * 1.2
  # quadrant readings: the top two at the top of the panel, the bottom two in a strip below the zero line, clear of points
  # (lifted a little off the panel's bottom edge so commas and descenders are not clipped)
  ylo <- -ymax * 0.085
  qx <- c(xlim[2], xlim[2], xlim[1], xlim[1]); qy <- c(ymax, ylo + ymax * 0.014, ymax, ylo + ymax * 0.014)
  q <- data.frame(x = qx, y = qy, hj = c(1, 1, 0, 0), vj = c(1, 0, 1, 0), lab = quad,
                  col = ifelse(seq_along(quad) %in% focus, TFE_INK[["primary"]], TFE_INK[["placeholder"]]),
                  face = ifelse(seq_along(quad) %in% focus, "bold.italic", "italic"))
  used <- intersect(TFE_STAGES, unique(d$stage))
  f1 <- focus[1]
  p <- ggplot2::ggplot(d, ggplot2::aes(x = px, y = py))
  if (shade) p <- p + ggplot2::annotate("rect", xmin = if (f1 %in% c(1, 2)) xline else xlim[1], xmax = if (f1 %in% c(1, 2)) xlim[2] else xline,
                                        ymin = if (f1 %in% c(1, 3)) yline else ylo, ymax = if (f1 %in% c(1, 3)) Inf else yline,
                                        fill = TFE_FOCUS_SHADE, colour = NA)
  # where the measure moved (x_from -> x): a faint ring at the earlier value joined to the point by an arrow that stops
  # at the bubble's edge, so its head shows. Edge: radius of a shape-21 point = 0.375 x its font size (size * .pt plus
  # the stroke), in inches, over a panel about 5.5 inches wide at the 6.5-inch chart width.
  if (!is.null(x_from) && x_from %in% names(d)) {
    mv <- d[!is.na(d[[x_from]]) & abs(d$px - d[[x_from]]) >= min_move, , drop = FALSE]
    mv$x0 <- mv[[x_from]]
    r_in <- 0.375 * (mv$psize * ggplot2::.pt + 0.35 * ggplot2::.stroke / 2) / 72 + 0.02
    mv$x1 <- mv$px - sign(mv$px - mv$x0) * r_in * (diff(xlim) + 0.04) / 5.5
    if (nrow(mv)) p <- p +
      ggplot2::geom_segment(data = mv, ggplot2::aes(x = x0, xend = x1, y = py, yend = py), inherit.aes = FALSE, colour = TFE_INK[["placeholder"]],
                            linewidth = 0.35, arrow = grid::arrow(length = grid::unit(0.06, "in"), type = "closed")) +
      ggplot2::geom_point(data = mv, ggplot2::aes(x = x0, y = py), inherit.aes = FALSE, shape = 21, fill = NA, colour = TFE_INK[["placeholder"]],
                          size = 1.6, stroke = 0.4)
  }
  p +
    ggplot2::geom_hline(yintercept = 0, colour = TFE_INK[["muted"]], linewidth = 0.3) +
    ggplot2::geom_vline(xintercept = xline, linetype = "22", colour = TFE_INK[["muted"]], linewidth = 0.35) +
    ggplot2::geom_hline(yintercept = yline, linetype = "22", colour = TFE_INK[["muted"]], linewidth = 0.35) +
    ggplot2::geom_text(data = q, ggplot2::aes(x = x, y = y, label = lab, hjust = hj, vjust = vj), inherit.aes = FALSE, size = 2.6,
                       colour = q$col, fontface = q$face, family = family, lineheight = 0.9) +
    ggplot2::geom_point(ggplot2::aes(size = size_bn, fill = stage), shape = 21, colour = TFE_POINT_EDGE, stroke = 0.35, alpha = 0.92) +
    # names repel from every bubble at its drawn size (unnamed bubbles carry an empty label) and sit on a ground halo
    ggrepel::geom_text_repel(data = d, ggplot2::aes(label = rlab, point.size = psize), size = 2.65,
                             family = family, colour = TFE_INK[["primary"]], bg.colour = TFE_INK[["surface"]], bg.r = 0.12,
                             min.segment.length = 0.15, segment.colour = TFE_INK[["muted"]],
                             segment.size = 0.25, box.padding = 0.4, point.padding = 0.15, force = 2, seed = 11, max.overlaps = Inf, max.time = 10,
                             ylim = c(ymax * 0.035, NA), xlim = c(xlim[1], xlim[2])) +
    ggplot2::scale_size(range = c(1.6, 11), guide = "none") +
    ggplot2::scale_fill_manual(values = TFE_STAGE_COL[used], breaks = used, name = "Supply-chain stage") +
    ggplot2::scale_x_continuous(limits = xlim, breaks = seq(0, 1, 0.25), expand = ggplot2::expansion(add = 0.02)) +
    ggplot2::scale_y_continuous(labels = function(v) paste0(v, "%"), limits = c(ylo, ymax), breaks = function(l) { b <- pretty(c(0, l[2])); b[b >= 0] },
                                expand = ggplot2::expansion(mult = c(0, 0))) +
    ggplot2::labs(x = xlab, y = ylab) +
    ggplot2::guides(fill = if (length(used) > 1) ggplot2::guide_legend(override.aes = list(size = 3.6), nrow = 1) else "none") +
    tfe_theme(family = family) +
    ggplot2::theme(legend.position = "top", legend.justification = "left", legend.title = ggplot2::element_text(size = 8),
                   legend.text = ggplot2::element_text(size = 8))
}

# ---- chart 09: stated objectives of US trade interventions by technology ----------------------------------------------
# Objective colours: TFE_OBJECTIVE_COL (the dashboard's POSTURE_COLOR; tfe_palette_explainer()).

# A text grid: one row per technology (plus an economy-wide row), one column per stated objective and a last column
# with the posture engine's choices for the US. `m`: row (label), objective, instruments (text), n_instruments;
# `posture`: row, text. Cells with instruments are tinted in the objective's colour.
tfe_chart_09 <- function(m, posture, rows, family = "", wrap = 24) {
  cols <- c(names(TFE_OBJECTIVE_COL), "Posture engine (US)")
  m$col_f <- factor(m$objective, cols)
  m$row_f <- factor(m$row, rev(rows))
  # a parenthetical that fits on one line is never split (its spaces become no-break spaces, which strwrap keeps)
  keep_paren <- function(z) {
    hit <- gregexpr("\\([^()]+\\)", z)
    regmatches(z, hit) <- lapply(regmatches(z, hit), function(p) ifelse(nchar(p) < wrap, gsub(" ", " ", p, fixed = TRUE), p))
    z
  }
  m$lab <- ifelse(nzchar(m$instruments), vapply(strsplit(m$instruments, "; ", fixed = TRUE), function(v)
    paste(vapply(v, function(z) paste(strwrap(keep_paren(z), wrap), collapse = "\n  "), character(1)), collapse = "\n"), character(1)), "")
  m$fill <- ifelse(m$n_instruments > 0, unname(TFE_OBJECTIVE_TINT[m$objective]), TFE_INK[["surface"]])
  # carve-outs (a supply or deployment aim stated only as an exception inside another measure): grey italic
  co <- if ("carveouts" %in% names(m)) m[nzchar(m$carveouts) & m$n_instruments == 0, , drop = FALSE] else m[0, ]
  if (nrow(co)) co$lab <- vapply(co$carveouts, function(z) paste(strwrap(keep_paren(z), wrap), collapse = "\n"), character(1))
  pz <- data.frame(row_f = factor(posture$row, rev(rows)), col_f = factor("Posture engine (US)", cols),
                   lab = vapply(posture$text, function(z) paste(strwrap(z, wrap), collapse = "\n"), character(1)))
  ggplot2::ggplot() +
    ggplot2::geom_tile(data = m, ggplot2::aes(x = col_f, y = row_f), fill = m$fill, alpha = TFE_TINT_ALPHA, colour = TFE_INK[["grid"]], linewidth = 0.4) +
    ggplot2::geom_tile(data = pz, ggplot2::aes(x = col_f, y = row_f), fill = TFE_INK[["faint"]], colour = TFE_INK[["grid"]], linewidth = 0.4) +
    ggplot2::geom_text(data = m, ggplot2::aes(x = col_f, y = row_f, label = lab), size = 2.05, hjust = 0.5, vjust = 0.5, lineheight = 0.88,
                       colour = TFE_INK[["primary"]], family = family) +
    ggplot2::geom_text(data = pz, ggplot2::aes(x = col_f, y = row_f, label = lab), size = 2.05, lineheight = 0.88, fontface = "italic",
                       colour = TFE_INK[["secondary"]], family = family) +
    ggplot2::geom_text(data = co, ggplot2::aes(x = col_f, y = row_f, label = lab), size = 1.85, lineheight = 0.86, fontface = "italic",
                       colour = TFE_INK[["muted"]], family = family) +
    ggplot2::scale_x_discrete(position = "top", labels = function(x) gsub(" ", "\n", sub("Industrial competitiveness", "Industrial competitiveness", x)), drop = FALSE) +
    ggplot2::scale_y_discrete(drop = FALSE) +
    ggplot2::labs(x = NULL, y = NULL) +
    tfe_theme(family = family) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(), panel.grid.major = ggplot2::element_blank(), panel.grid.minor = ggplot2::element_blank(),
                   axis.ticks = ggplot2::element_blank(),
                   axis.text.x.top = ggplot2::element_text(face = "bold", size = 8.2, colour = c(unname(TFE_OBJECTIVE_COL), TFE_INK[["secondary"]])),
                   axis.text.y = ggplot2::element_text(face = "bold", size = 8.6, colour = TFE_INK[["primary"]]))
}
