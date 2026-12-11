# Portfolio allocation model: chart builders (pure: return ggplot objects; scripts save them).
# Palette follows the NEIS chart scripts (R/charts, R/chart_of_day). Every chart carries a data-status caption so a
# synthetic or partly calibrated result cannot be mistaken for an empirical finding.

pm_pal <- c(blue = "#1889b0", orange = "#f58229", green = "#8b9d17", teal = "#55c4c5", yellow = "#f5b829",
            purple = "#c084fc", grey = "#9ca3af", dark = "#374151", red = "#e31a1c")

pm_theme <- function() {
  ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 13), plot.title.position = "plot",
                   plot.caption = ggplot2::element_text(colour = pm_pal[["orange"]], hjust = 0, face = "bold"),
                   plot.caption.position = "plot", panel.grid.minor = ggplot2::element_blank(), legend.position = "bottom")
}

pm_caption <- function(status) switch(status,
  synthetic = "ILLUSTRATIVE: synthetic demonstration data. Not an empirical estimate of any real technology or policy.",
  pilot = "PILOT: repo-derived classifications; quantitative parameters are data gaps unless marked observed.",
  status)

pm_chart_fiscal_by_year <- function(fiscal_cat, budget, title, status = "synthetic") {
  d <- stats::aggregate(amount ~ year + capability_id, fiscal_cat, sum)
  ggplot2::ggplot(d, ggplot2::aes(factor(year), amount, fill = capability_id)) +
    ggplot2::geom_col(width = 0.7) +
    ggplot2::geom_segment(data = budget, ggplot2::aes(x = as.numeric(factor(year)) - 0.45, xend = as.numeric(factor(year)) + 0.45, y = budget, yend = budget),
                          inherit.aes = FALSE, colour = pm_pal[["dark"]], linetype = "dashed") +
    ggplot2::scale_fill_manual(values = unname(rep(pm_pal, 3))) +
    ggplot2::labs(title = title, subtitle = "Budget-scored federal cost by year and capability (dashed: annual budget)",
                  x = NULL, y = "$m (budget-scored)", fill = NULL, caption = pm_caption(status)) + pm_theme()
}

pm_chart_resilience_frontier <- function(fr, status = "synthetic") {
  fr$label <- ifelse(fr$status == "optimal", "feasible", "infeasible (requirement cannot be met)")
  ggplot2::ggplot(fr, ggplot2::aes(floor, ifelse(is.na(fiscal_pv), 0, fiscal_pv))) +
    ggplot2::geom_line(data = fr[fr$status == "optimal", ], colour = pm_pal[["blue"]], linewidth = 1) +
    ggplot2::geom_point(ggplot2::aes(shape = label, colour = label), size = 3) +
    ggplot2::scale_colour_manual(values = c(feasible = pm_pal[["blue"]], `infeasible (requirement cannot be met)` = pm_pal[["red"]])) +
    ggplot2::scale_shape_manual(values = c(feasible = 16, `infeasible (requirement cannot be met)` = 4)) +
    ggplot2::scale_x_continuous(labels = function(x) paste0(round(100 * x), "%")) +
    ggplot2::labs(title = "Cost of resilience", subtitle = "Minimum PV federal cost to keep each Secure capability at the floor share of demand under the disruption set",
                  x = "Resilience floor (share of critical demand met during disruption)", y = "PV federal cost, $m", colour = NULL, shape = NULL,
                  caption = pm_caption(status)) + pm_theme()
}

pm_chart_budget_frontier <- function(fb, status = "synthetic") {
  ggplot2::ggplot(fb[fb$status == "optimal", ], ggplot2::aes(budget, net_value_pv)) +
    ggplot2::geom_line(colour = pm_pal[["blue"]], linewidth = 1) + ggplot2::geom_point(colour = pm_pal[["blue"]], size = 2.5) +
    ggplot2::geom_text(ggplot2::aes(label = n_interventions), vjust = -1, size = 3, colour = pm_pal[["dark"]]) +
    ggplot2::labs(title = "Diminishing returns to additional fiscal resources",
                  subtitle = "Maximum net national value (PV) by annual budget; labels = interventions selected",
                  x = "Annual budget, $m (budget-scored)", y = "Net national value, PV $m", caption = pm_caption(status)) + pm_theme()
}

pm_chart_epsilon <- function(fe, status = "synthetic") {
  fe$ok <- fe$status == "optimal"
  ggplot2::ggplot(fe, ggplot2::aes(emissions_min, ifelse(ok, net_value_pv, NA))) +
    ggplot2::geom_line(colour = pm_pal[["green"]], linewidth = 1, na.rm = TRUE) + ggplot2::geom_point(colour = pm_pal[["green"]], size = 2.5, na.rm = TRUE) +
    ggplot2::geom_point(data = fe[!fe$ok, ], ggplot2::aes(emissions_min, 0), shape = 4, colour = pm_pal[["red"]], size = 3) +
    ggplot2::labs(title = "Value-emissions trade-off (epsilon constraint)",
                  subtitle = "Maximum net value subject to a minimum lifetime emissions reduction; x = infeasible",
                  x = "Minimum lifetime emissions reduction, MtCO2e", y = "Net national value, PV $m", caption = pm_caption(status)) + pm_theme()
}

pm_chart_dividend <- function(dv, status = "synthetic") {
  d <- dv[dv$regime != "independent", ]
  both <- d$status == "optimal" & d$ind_status == "optimal"
  d$value <- ifelse(both, d$fiscal_saving_vs_independent, NA)
  d$note <- ifelse(both, "", ifelse(d$status == "optimal", "restores
feasibility", "infeasible"))
  ggplot2::ggplot(d, ggplot2::aes(family, value, fill = regime)) +
    ggplot2::geom_col(position = ggplot2::position_dodge(0.8), width = 0.75, na.rm = TRUE) +
    ggplot2::geom_hline(yintercept = 0, colour = pm_pal[["dark"]]) +
    ggplot2::geom_text(data = d[is.na(d$value), ], ggplot2::aes(family, 0, label = note, group = regime), position = ggplot2::position_dodge(0.8),
                       vjust = -0.5, size = 3, colour = pm_pal[["red"]]) +
    ggplot2::facet_wrap(~security) +
    ggplot2::scale_fill_manual(values = c(domestic_only = pm_pal[["grey"]], coordinated = pm_pal[["orange"]], coordinated_optional = pm_pal[["teal"]])) +
    ggplot2::labs(title = "Interoperability dividend can be positive, zero or negative",
                  subtitle = "PV federal saving vs independently pursued national policies, same resilience requirements (min-cost objective)",
                  x = NULL, y = "Fiscal saving vs independent, PV $m", fill = NULL, caption = pm_caption(status)) + pm_theme()
}

pm_chart_robustness <- function(rb, status = "synthetic") {
  d <- rb[rb$selection_frequency > 0 | rb$in_base, ]
  d$intervention_id <- factor(d$intervention_id, levels = rev(d$intervention_id[order(-d$selection_frequency)]))
  ggplot2::ggplot(d, ggplot2::aes(selection_frequency, intervention_id, fill = classification)) +
    ggplot2::geom_col(width = 0.7) +
    ggplot2::scale_fill_manual(values = c(`robust across scenarios` = pm_pal[["blue"]], `scenario-dependent` = pm_pal[["teal"]],
                                          `fragile: hinges on one parameter` = pm_pal[["orange"]],
                                          `requirement-driven (selected because a floor forces it)` = pm_pal[["purple"]], `never selected` = pm_pal[["grey"]])) +
    ggplot2::scale_x_continuous(labels = function(x) paste0(round(100 * x), "%"), limits = c(0, 1)) +
    ggplot2::labs(title = "How often is each intervention selected?", subtitle = "Share of feasible scenarios selecting it; colour = robustness diagnosis",
                  x = "Selection frequency", y = NULL, fill = NULL, caption = pm_caption(status)) + pm_theme() +
    ggplot2::guides(fill = ggplot2::guide_legend(ncol = 2))
}

pm_chart_timeline <- function(port, iv, years, title, status = "synthetic") {
  d <- merge(port[, c("intervention_id", "start_year", "institution")], iv[, c("intervention_id", "lead_time_years", "support_years")], by = "intervention_id")
  d$build_end <- d$start_year + pmax(1, d$lead_time_years)
  d$support_end <- pmin(max(years) + 1, d$build_end + pmax(d$support_years, 1))
  d$intervention_id <- factor(d$intervention_id, levels = rev(d$intervention_id[order(d$start_year, d$intervention_id)]))
  ggplot2::ggplot(d) +
    ggplot2::geom_segment(ggplot2::aes(x = start_year, xend = build_end, y = intervention_id, yend = intervention_id, colour = "build / qualify"), linewidth = 4) +
    ggplot2::geom_segment(ggplot2::aes(x = build_end, xend = support_end, y = intervention_id, yend = intervention_id, colour = "operate (supported)"), linewidth = 4) +
    ggplot2::geom_text(ggplot2::aes(x = start_year - 0.1, y = intervention_id, label = institution), hjust = 1, size = 2.8, colour = pm_pal[["dark"]]) +
    ggplot2::scale_colour_manual(values = c(`build / qualify` = pm_pal[["orange"]], `operate (supported)` = pm_pal[["blue"]])) +
    ggplot2::scale_x_continuous(limits = c(min(years) - 2, max(years) + 1), breaks = years) +
    ggplot2::labs(title = title, subtitle = "Start year, build/qualification period and supported operation; label = responsible institution",
                  x = NULL, y = NULL, colour = NULL, caption = pm_caption(status)) + pm_theme()
}

pm_chart_institutions <- function(inst, status) {
  d <- stats::aggregate(intervention_id ~ env + feasible, inst, length)
  d$env <- factor(d$env, levels = pm_env_levels)
  ggplot2::ggplot(d, ggplot2::aes(env, intervention_id, fill = feasible)) + ggplot2::geom_col(width = 0.6) +
    ggplot2::scale_fill_manual(values = c(`TRUE` = pm_pal[["blue"]], `FALSE` = pm_pal[["grey"]]), labels = c(`TRUE` = "available", `FALSE` = "needs reform")) +
    ggplot2::labs(title = "Institutional feasibility", subtitle = "Candidate interventions available in each institutional environment (legal assessments provisional)",
                  x = NULL, y = "Candidate interventions", fill = NULL, caption = pm_caption(status)) + pm_theme()
}
