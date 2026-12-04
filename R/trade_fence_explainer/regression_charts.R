# Charts of the TRI regression (data and titles from scripts/trade_fence_explainer/12_tri_regression_summary.R; drawn by
# 02_draw_charts.R). Pure: tables in, ggplot out. Uses the explainer's theme and inks (explainer_charts.R).

# Colour constants of the regression charts for a ground (see "Grounds" in explainer_charts.R). Self-contained: a
# script switches ground by assigning this list over the constants (list2env). On blue the dark identity teal and the
# navy "All measures" series turn light, the light control grey recedes and the p < 0.05 band becomes a warm tint
# of the navy instead of a pale peach.
# - TFE_REG_ACCENT: bar and point colours by role (10a kinds; 10b/10c significance).
# - TFE_REG_SUB_FILL, TFE_REG_SUB_ALPHA: fill and opacity of the 10a "of which" bars (the Shapley shares of the
#   motive explanations). On white the orange at 0.55 gives a light peach tint of the full bar; on navy any alpha mixes
#   the orange into brown, so blue draws them solid in a lighter tint of the orange.
# - TFE_REG_CI_ALPHA: opacity of the 10c interval lines, by significance. On white 0.75 lightens both; on navy it
#   would turn the orange into brown, so the significant (orange) lines are opaque and match their points.
# - TFE_REG_SIG_BAND: the p < 0.05 zone behind 10b (drawn at alpha 0.6). On white about a 12% orange tint of the page;
#   on blue chosen so that at alpha 0.6 over the navy it shows as #1d2b3c, the explainer's TFE_FOCUS_SHADE (the same
#   12% orange tint of the navy).
# - TFE_REG_LEGEND_KEY: the 10c shape-legend keys (ggplot's default black on white).
# - TFE_REG_INSTR: 10d series (all measures; without the 2025-26 Section 232 or Section 301 actions).
tfe_palette_regression <- function(ground = c("white", "blue")) {
  switch(match.arg(ground),
         white = list(
           TFE_REG_ACCENT = c(identity = "#016787", motive = "#f58229", control = "#bfc5ca", sig = "#f58229", ns = "#6b7280"),
           TFE_REG_SUB_FILL = "#f58229",
           TFE_REG_SUB_ALPHA = 0.55,
           TFE_REG_CI_ALPHA = c(sig = 0.75, ns = 0.75),
           TFE_REG_SIG_BAND = "#fdecdf",
           TFE_REG_LEGEND_KEY = "#000000",
           TFE_REG_INSTR = c(`All measures` = "#001f3e", `No Section 232` = "#f58229", `No Section 301` = "#1189b1")),
         blue = list(
           TFE_REG_ACCENT = c(identity = "#3fa5cd", motive = "#f58229", control = "#4d6278", sig = "#f58229", ns = "#6b7280"),
           TFE_REG_SUB_FILL = "#f6b384",
           TFE_REG_SUB_ALPHA = 1,
           TFE_REG_CI_ALPHA = c(sig = 1, ns = 0.75),
           TFE_REG_SIG_BAND = "#30333b",
           TFE_REG_LEGEND_KEY = "#ffffff",
           TFE_REG_INSTR = c(`All measures` = "#e5e7eb", `No Section 232` = "#f58229", `No Section 301` = "#1189b1")))
}
list2env(tfe_palette_regression("white"), environment())

TFE_REG_ESTIMAND <- c(primary = "2025-26 increases (primary test)", change_total = "2025-26 increases, total", change = "2025-26 increases",
                      level = "Level, 4 Dec 2026")

# 10a: R-squared of models of the dyad TRI, on one base per panel: product and supplier fixed effects; the six
# explanations with controls and stage; controls and stage alone; and each explanation's Shapley share of the
# difference ("of which" rows). `d`: estimand, label, r2, kind, sub (TRUE for the Shapley rows).
tfe_chart_10a <- function(d, family = "") {
  d$panel <- factor(unname(TFE_REG_ESTIMAND[d$estimand]), unique(unname(TFE_REG_ESTIMAND[d$estimand])))
  lv <- unique(d$label)
  d$row <- factor(d$label, rev(lv))
  d$col <- ifelse(d$sub, TFE_REG_SUB_FILL, unname(TFE_REG_ACCENT[d$kind]))
  d$alpha <- ifelse(d$sub, TFE_REG_SUB_ALPHA, 1)
  d$txt <- ifelse(d$r2 < 0.005, "<1%", sprintf("%.0f%%", 100 * d$r2))
  ggplot2::ggplot(d, ggplot2::aes(y = row, x = 100 * r2)) +
    ggplot2::geom_col(fill = d$col, alpha = d$alpha, width = 0.7) +
    ggplot2::geom_text(ggplot2::aes(label = txt), hjust = -0.2, size = 2.9, colour = TFE_INK[["primary"]], family = family) +
    ggplot2::facet_wrap(~ panel, nrow = 1) +
    ggplot2::scale_x_continuous(limits = c(0, 85), breaks = c(0, 25, 50, 75), labels = function(x) paste0(x, "%"), expand = c(0, 0)) +
    ggplot2::labs(x = "Share of the variation in the tariff index explained (R-squared)", y = NULL) +
    tfe_theme(family = family) +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(), panel.spacing.x = ggplot2::unit(14, "pt"),
                   axis.text.y = ggplot2::element_text(size = 8.8, colour = TFE_INK[["primary"]]))
}

# 10b: the p-value of each explanation's test in the primary family (filled), on the total 2025-26 change (grey
# triangle) and on the 4 December 2026 level (open), with the primary family's robustness checks as ticks; the primary
# verdict at the right. `b`: label, p.primary, p.change_total, p.level, verdict.primary, verdict.level; `s`: label, p.
tfe_chart_10b <- function(b, s, family = "") {
  lv <- rev(b$label); b$row <- factor(b$label, lv); s$row <- factor(s$label, lv)
  lo <- 1e-4; clip <- function(p) pmax(p, lo)
  b$vtxt <- ifelse(b$verdict.level == b$verdict.primary, b$verdict.primary, sprintf("%s (level: %s)", b$verdict.primary, tolower(b$verdict.level)))
  ggplot2::ggplot(b, ggplot2::aes(y = row)) +
    ggplot2::annotate("rect", xmin = lo, xmax = 0.05, ymin = -Inf, ymax = Inf, fill = TFE_REG_SIG_BAND, alpha = 0.6) +
    ggplot2::geom_vline(xintercept = 0.05, colour = TFE_REG_ACCENT[["sig"]], linewidth = 0.4, linetype = "22") +
    ggplot2::geom_point(data = s, ggplot2::aes(x = clip(p)), shape = 124, size = 3, colour = TFE_INK[["muted"]], alpha = 0.7) +
    ggplot2::geom_point(ggplot2::aes(x = clip(p.change_total)), shape = 17, size = 2.4, colour = TFE_INK[["muted"]]) +
    ggplot2::geom_point(ggplot2::aes(x = clip(p.level)), shape = 21, size = 3.2, stroke = 0.9, fill = TFE_INK[["surface"]], colour = TFE_INK[["primary"]]) +
    ggplot2::geom_point(ggplot2::aes(x = clip(p.primary)), shape = 21, size = 3.5, stroke = 0.5, fill = TFE_REG_ACCENT[["identity"]], colour = TFE_INK[["surface"]]) +
    ggplot2::geom_text(ggplot2::aes(x = 1.6, label = vtxt), hjust = 0, size = 2.8, colour = TFE_INK[["secondary"]], family = family) +
    ggplot2::annotate("text", x = 0.045, y = length(lv) + 0.65, label = "p < 0.05", hjust = 1, size = 2.8, colour = TFE_REG_ACCENT[["sig"]], family = family) +
    ggplot2::scale_x_log10(limits = c(lo, 60), breaks = c(1e-4, 1e-3, 0.01, 0.05, 0.2, 1), labels = c("0.0001", "0.001", "0.01", "0.05", "0.2", "1"),
                           expand = c(0, 0)) +
    ggplot2::scale_y_discrete(expand = ggplot2::expansion(add = c(0.6, 1.0))) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(x = "p-value (log scale; further left = stronger evidence)", y = NULL) +
    tfe_theme(family = family) +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(), panel.grid.major.x = ggplot2::element_line(colour = TFE_INK[["faint"]]),
                   axis.text.y = ggplot2::element_text(size = 9.3, colour = TFE_INK[["primary"]]), plot.margin = ggplot2::margin(14, 160, 10, 14))
}

# 10c: each explanation's main effect (tariff-index points per standard deviation of its main measure) with its 95%
# interval, for both estimands; orange where the interval excludes zero. Expected sign in brackets.
# `d`: label, var_label, expected, estimand, estimate, lo, hi.
tfe_chart_10c <- function(d, family = "") {
  d$row_lab <- sprintf("%s\n%s (%s)", d$label, d$var_label, d$expected)
  lv <- unique(d$row_lab); d$row <- factor(d$row_lab, rev(lv))
  d$est_lab <- factor(unname(TFE_REG_ESTIMAND[d$estimand]), unique(unname(TFE_REG_ESTIMAND[d$estimand])))
  d$sig <- d$lo > 0 | d$hi < 0
  d$col <- ifelse(d$sig, TFE_REG_ACCENT[["sig"]], TFE_INK[["secondary"]])
  dodge <- ggplot2::position_dodge(width = 0.55)
  ggplot2::ggplot(d, ggplot2::aes(y = row, group = est_lab)) +
    ggplot2::geom_vline(xintercept = 0, colour = TFE_INK[["muted"]], linewidth = 0.4) +
    ggplot2::geom_linerange(ggplot2::aes(xmin = lo, xmax = hi), colour = d$col, linewidth = 0.9,
                            alpha = unname(TFE_REG_CI_ALPHA[ifelse(d$sig, "sig", "ns")]), position = dodge) +
    ggplot2::geom_point(ggplot2::aes(x = estimate, shape = est_lab), size = 2.8, stroke = 0.8, fill = d$col, colour = d$col, position = dodge) +
    ggplot2::scale_shape_manual(values = c(16, 1), name = NULL,
                                guide = ggplot2::guide_legend(override.aes = list(colour = TFE_REG_LEGEND_KEY))) +
    ggplot2::scale_x_continuous(labels = function(x) sprintf("%+g", x)) +
    ggplot2::labs(x = "Tariff-index points per 1 standard deviation (95% interval)", y = NULL) +
    tfe_theme(family = family) +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(), legend.position = "top", legend.justification = "left",
                   legend.text = ggplot2::element_text(size = 8.8, colour = TFE_INK[["secondary"]]),
                   axis.text.y = ggplot2::element_text(size = 8.6, colour = TFE_INK[["primary"]], lineheight = 0.95))
}

# 10d: the 2025-26 added duty (import-weighted mean, percentage points) with all measures (filled) and without the 2025-26
# Section 232 actions (orange) or Section 301 actions (teal), by stage, technology and supplier. `d`: panel, label, total,
# without_232, without_301, order (within panel). Series colours: TFE_REG_INSTR (tfe_palette_regression()).
tfe_chart_10d <- function(d, family = "") {
  d$panel <- factor(d$panel, unique(d$panel))
  d$key <- paste(d$panel, d$label, sep = "|")
  d <- d[order(d$panel, -d$order), ]
  d$row <- factor(d$key, unique(d$key))
  long <- rbind(data.frame(row = d$row, panel = d$panel, what = "All measures", x = d$total),
                data.frame(row = d$row, panel = d$panel, what = "No Section 232", x = d$without_232),
                data.frame(row = d$row, panel = d$panel, what = "No Section 301", x = d$without_301))
  long$what <- factor(long$what, names(TFE_REG_INSTR))
  rng <- data.frame(row = d$row, panel = d$panel, lo = pmin(d$total, d$without_232, d$without_301), hi = pmax(d$total, d$without_232, d$without_301))
  ggplot2::ggplot(long, ggplot2::aes(y = row)) +
    ggplot2::geom_segment(data = rng, ggplot2::aes(x = lo, xend = hi, yend = row), colour = TFE_INK[["grid"]], linewidth = 2.4, lineend = "round") +
    ggplot2::geom_point(ggplot2::aes(x = x, colour = what, shape = what), size = 2.6, stroke = 1.1) +
    ggplot2::scale_colour_manual(values = TFE_REG_INSTR, name = NULL) +
    ggplot2::scale_shape_manual(values = c(16, 1, 1), name = NULL) +
    ggplot2::scale_y_discrete(labels = function(k) sub("^.*[|]", "", k)) +
    ggplot2::scale_x_continuous(labels = function(x) paste0("+", x), expand = ggplot2::expansion(mult = c(0.02, 0.04))) +
    ggplot2::facet_grid(panel ~ ., scales = "free_y", space = "free_y", switch = "y") +
    ggplot2::labs(x = "Average tariff added since 2024 (percentage points, import-weighted)", y = NULL) +
    tfe_theme(family = family) +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(), legend.position = "top", legend.justification = "left",
                   legend.text = ggplot2::element_text(size = 8.8, colour = TFE_INK[["secondary"]]), strip.placement = "outside",
                   strip.text.y.left = ggplot2::element_text(angle = 0, hjust = 1, vjust = 1, face = "bold", size = 8.5, colour = TFE_INK[["primary"]]),
                   axis.text.y = ggplot2::element_text(size = 8.4, colour = TFE_INK[["primary"]]), panel.spacing.y = ggplot2::unit(8, "pt"))
}
