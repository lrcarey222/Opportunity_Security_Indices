# Charts of the 25 November 2026 USTR Section 301 structural-excess-capacity proposals (PROPOSED, NOT IN FORCE) for the
# trade-fence explainer. Pure: chart-ready data frames (outputs/trade_fence_explainer/data/16_*.csv, 05_ustr_*, 06_ustr_*)
# in, ggplots out. Colours come from the explainer's palette constants (TFE_INK, TFE_BLOC, TFE_VERDICT_COL,
# TFE_VERDICT_INK, TFE_TRI_BINS), so the charts follow the white and navy grounds of the NEIS cards. Proposed values are
# always drawn hollow or dashed so they never read as tariffs in force.

TFE_USTR_SCEN_LABEL <- c(observed = "Observed, Aug 2026", dec4 = "In force, 4 Dec 2026", proposal_base = "Nov 25 proposal",
                         proposal_high = "Nov 25 proposal, higher rates")

# Companion to chart 2: how much the Nov 25 proposal would add to each cell's all-supplier TRI (points).
tfe_chart_02_delta <- function(d, techs, family = "", col = "delta_all_base") {
  d <- d[d$tech %in% techs & d$stage %in% TFE_STAGES, ]
  grid <- expand.grid(tech = techs, stage = TFE_STAGES, stringsAsFactors = FALSE)
  d <- merge(grid, d, by = c("tech", "stage"), all.x = TRUE)
  d$v <- d[[col]]
  bins <- c("Under 0.5 pts", "0.5-2 pts", "2-5 pts", "5 pts or more")
  d$bin <- factor(ifelse(is.na(d$v), NA, ifelse(d$v < 0.5, bins[1], ifelse(d$v < 2, bins[2], ifelse(d$v < 5, bins[3], bins[4])))), bins)
  pal <- stats::setNames(unname(TFE_TRI_BINS), bins)
  d$fillc <- pal[as.character(d$bin)]
  d$lab <- ifelse(is.na(d$v), "–", ifelse(d$v < 0.05, "0", sprintf("+%.1f", d$v)))
  d$ink <- ifelse(is.na(d$v), TFE_INK[["placeholder"]], tfe_text_on(ifelse(is.na(d$fillc), "#ffffff", d$fillc)))
  d$tech_f <- factor(TFE_TECH_LABEL[d$tech], rev(TFE_TECH_LABEL[techs]))
  d$stage_f <- factor(TFE_STAGE_AXIS[d$stage], TFE_STAGE_AXIS[TFE_STAGES])
  na <- d[is.na(d$v), ]
  ggplot2::ggplot(d[!is.na(d$v), ], ggplot2::aes(x = stage_f, y = tech_f)) +
    ggplot2::geom_tile(data = na, fill = TFE_INK[["faint"]], colour = TFE_INK[["surface"]], linewidth = 1.2) +
    ggplot2::geom_tile(ggplot2::aes(fill = bin), colour = TFE_INK[["surface"]], linewidth = 1.2) +
    ggplot2::geom_text(data = d, ggplot2::aes(label = lab), colour = d$ink, size = 3.1, fontface = "bold", family = family) +
    ggplot2::scale_fill_manual(values = pal, breaks = bins, drop = FALSE, name = "Added TRI if the proposals took effect") +
    ggplot2::scale_x_discrete(position = "top", drop = FALSE) +
    ggplot2::scale_y_discrete(drop = FALSE) +
    ggplot2::labs(x = NULL, y = NULL) +
    ggplot2::guides(fill = ggplot2::guide_legend(nrow = 1, title.position = "top")) +
    tfe_theme(family = family) + tfe_no_grid() +
    ggplot2::theme(axis.text.y = ggplot2::element_text(size = 9.5, colour = TFE_INK[["primary"]]), axis.text.x = ggplot2::element_text(size = 8.6),
                   legend.position = "top", legend.justification = "left", legend.title = ggplot2::element_text(size = 8.4), legend.text = ggplot2::element_text(size = 8.2))
}

# The partner gate under the proposal: each partner's average tariff (2024 import weights) in force on 4 December
# (dot) and if the Nov 25 proposals took effect (hollow ring, dashed link), coloured by supplier bloc; partners
# without a determination have no ring. `p`: 16_ustr_proposal_partners.csv rows with a display `name`.
tfe_chart_03b <- function(p, family = "", n = 22) {
  p <- p[order(-p$imports_2024_usd), ][seq_len(min(n, nrow(p))), ]
  p$name_f <- factor(p$name, p$name[order(p$mean_proposal_base, p$mean_dec4)])
  p$col <- unname(TFE_BLOC[ifelse(p$iso3 == "CHN", "China", p$group)])
  p$col[is.na(p$col)] <- TFE_INK[["muted"]]
  tg <- p[p$ustr_status != "Not targeted", ]
  p$right <- ifelse(p$ustr_status == "Not targeted", "no determination",
                    sprintf("+%.1f pts (%s%%%s)", p$increment_mean, p$proposed_rate_base, ifelse(p$rule_base %in% "mfn_301", " all-in", "")))
  xmax <- max(p$mean_proposal_base, na.rm = TRUE)
  ggplot2::ggplot(p, ggplot2::aes(y = name_f)) +
    ggplot2::geom_segment(data = tg, ggplot2::aes(x = mean_dec4, xend = mean_proposal_base, yend = name_f), colour = tg$col, linewidth = 0.6, linetype = "22") +
    ggplot2::geom_point(ggplot2::aes(x = mean_dec4), shape = 21, size = 2.6, fill = p$col, colour = TFE_INK[["surface"]], stroke = 0.4) +
    ggplot2::geom_point(data = tg, ggplot2::aes(x = mean_proposal_base), shape = 21, size = 3.1, fill = TFE_INK[["surface"]], colour = tg$col, stroke = 1.1) +
    ggplot2::geom_text(ggplot2::aes(x = xmax * 1.04, label = right), hjust = 0, size = 2.7, colour = ifelse(p$ustr_status == "Not targeted", TFE_INK[["muted"]], TFE_INK[["primary"]]),
                       family = family) +
    ggplot2::scale_x_continuous(limits = c(0, xmax * 1.62), breaks = scales::pretty_breaks(4)(c(0, xmax)), labels = function(x) paste0(x, "%"), expand = c(0, 0)) +
    ggplot2::labs(x = "Average tariff on 2024 US imports from the partner (statutory, incl. AD/CVD)", y = NULL) +
    tfe_theme(family = family) +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(), axis.text.y = ggplot2::element_text(size = 8.8, colour = TFE_INK[["primary"]]))
}

# The audit before and after: verdict counts of the 46 assessed cells under each scenario (open gate 5%).
tfe_chart_05_shift <- function(v, family = "") {
  v <- v[v$open_threshold == 5 & v$scenario %in% names(TFE_USTR_SCEN_LABEL), ]
  v$sc <- factor(TFE_USTR_SCEN_LABEL[v$scenario], rev(TFE_USTR_SCEN_LABEL))
  v$vf <- factor(v$verdict, names(TFE_VERDICT_COL))
  v$ink <- unname(TFE_VERDICT_INK[v$verdict])
  v$lab <- ifelse(v$cells > 0, v$cells, "")
  ggplot2::ggplot(v, ggplot2::aes(y = sc, x = cells, fill = vf)) +
    ggplot2::geom_col(width = 0.72, colour = TFE_INK[["surface"]], linewidth = 0.6, position = ggplot2::position_stack(reverse = TRUE)) +
    ggplot2::geom_text(ggplot2::aes(label = lab), colour = v$ink, position = ggplot2::position_stack(vjust = 0.5, reverse = TRUE), size = 3.2,
                       fontface = "bold", family = family) +
    ggplot2::scale_fill_manual(values = TFE_VERDICT_COL, breaks = names(TFE_VERDICT_COL), drop = FALSE,
                               labels = paste0(TFE_VERDICT_GLYPH[names(TFE_VERDICT_COL)], " ", names(TFE_VERDICT_COL))) +
    ggplot2::scale_x_continuous(expand = c(0, 0), breaks = c(0, 10, 20, 30, 40, 46)) +
    ggplot2::labs(x = "Assessed technology x stage cells", y = NULL, fill = NULL) +
    ggplot2::guides(fill = ggplot2::guide_legend(ncol = 2, byrow = TRUE)) +
    tfe_theme(family = family) +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(), axis.text.y = ggplot2::element_text(size = 9.4, colour = TFE_INK[["primary"]]),
                   legend.position = "top", legend.justification = "left", legend.text = ggplot2::element_text(size = 8.4))
}

# Dollar-weighted misalignment, 4 December regime against the proposal: one pair of bars per import set.
tfe_chart_06_compare <- function(d, family = "") {
  sets <- c(`All suppliers (excl. oil, gas, coal)` = "All imports, clean-energy and grid technologies",
            `Trusted partners (excl. oil, gas, coal)` = "Trusted-partner imports, clean-energy and grid technologies",
            `All suppliers` = "All imports, all technologies", `Trusted partners` = "Trusted-partner imports, all technologies")
  d <- d[d$basis == "dedup_equal_split" & d$suppliers %in% names(sets) & !grepl("high", d$verdict_basis), ]
  d$panel <- factor(paste0(sets[d$suppliers], ", 2024: ", tfe_bn(d$basis_total_usd)), unique(paste0(sets[d$suppliers], ", 2024: ", tfe_bn(d$basis_total_usd))[order(match(d$suppliers, names(sets)))]))
  d$sc <- factor(ifelse(grepl("USTR", d$verdict_basis), "Nov 25 proposal", "In force, 4 Dec 2026"), c("Nov 25 proposal", "In force, 4 Dec 2026"))
  d$v <- factor(d$verdict, names(TFE_VERDICT_COL))
  d$lab <- ifelse(d$share >= 0.06, paste0(round(100 * d$share), "%"), "")
  d$ink <- unname(TFE_VERDICT_INK[d$verdict])
  ggplot2::ggplot(d, ggplot2::aes(y = sc, x = share, fill = v)) +
    ggplot2::geom_col(width = 0.78, colour = TFE_INK[["surface"]], linewidth = 0.5, position = ggplot2::position_stack(reverse = TRUE)) +
    ggplot2::geom_text(ggplot2::aes(label = lab), colour = d$ink, position = ggplot2::position_stack(vjust = 0.5, reverse = TRUE), size = 2.8,
                       fontface = "bold", family = family) +
    ggplot2::facet_wrap(~panel, ncol = 1) +
    ggplot2::scale_fill_manual(values = TFE_VERDICT_COL, breaks = names(TFE_VERDICT_COL), drop = FALSE,
                               labels = paste0(TFE_VERDICT_GLYPH[names(TFE_VERDICT_COL)], " ", names(TFE_VERDICT_COL))) +
    ggplot2::scale_x_continuous(expand = c(0, 0), limits = c(0, 1.001), labels = function(x) paste0(round(100 * x), "%")) +
    ggplot2::labs(x = NULL, y = NULL, fill = NULL) +
    ggplot2::guides(fill = ggplot2::guide_legend(ncol = 2, byrow = TRUE)) +
    tfe_theme(family = family) +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(), axis.text.y = ggplot2::element_text(size = 8.8, colour = TFE_INK[["primary"]]),
                   legend.position = "top", legend.justification = "left", legend.text = ggplot2::element_text(size = 8.4),
                   strip.text = ggplot2::element_text(face = "plain", size = 9.2, margin = ggplot2::margin(t = 8, b = 3)))
}
