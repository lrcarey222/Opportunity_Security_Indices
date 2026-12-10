# Policy-strength chart pack (pure, no IO): summaries of the Industrial Policy Strength outputs (scripts/44:
# <set>/cell_scores.csv, policy_scores.csv, cell_coverage.csv) and the ggplots drawn as NEIS cards by
# scripts/58_policy_strength_chart_pack.R. Strength (0-100) is how well recorded policies cover the binding
# constraints of each technology x stage cell; intensity (0-100) is how much active support reaches the cell whatever
# its fit; need (0-1) is the AIB need for the cell.

IPP_CLEAN <- c("Batteries", "Electric Vehicles", "Solar", "Wind", "Electric Grid", "Nuclear", "Green Hydrogen", "Geothermal")
IPP_FOSSIL <- c("Oil", "Gas", "Coal")
IPP_STAGES <- c("Extraction", "Refining", "Components", "Assembly", "Deployment", "Recovery")
IPP_NAMES <- c(USA = "United States", FRA = "France", IND = "India", DEU = "Germany", JPN = "Japan", KOR = "Korea", CAN = "Canada",
               ITA = "Italy", BRA = "Brazil", GBR = "United Kingdom", AUS = "Australia", CHN = "China", TUR = "Türkiye",
               RUS = "Russia", ZAF = "South Africa", MEX = "Mexico", IDN = "Indonesia", SAU = "Saudi Arabia", ARG = "Argentina")

# Instrument archetypes grouped into the ways a government can target an industry.
IPP_TYPES <- list(
  "R&D and demonstration" = c("rd_grant_mission", "demonstration_funding", "foak_commercial_support"),
  "Capital and production subsidies" = c("capital_grant", "investment_tax_credit", "production_incentive"),
  "Public finance and equity" = c("concessional_loan", "loan_guarantee", "public_equity", "export_finance_promotion"),
  "Demand creation" = c("government_procurement", "advance_market_commitment", "long_term_offtake", "price_floor_cfd", "demand_mandate",
                        "performance_standard", "carbon_pricing", "circularity_mandate"),
  "Trade and security measures" = c("import_tariff_or_restriction", "trade_remedy", "domestic_content_rule", "export_investment_controls",
                                    "strategic_stockpile"),
  "Enabling rules and infrastructure" = c("enabling_infrastructure", "permitting_reform", "market_design_reform", "interconnection_access_rules",
                                          "standards_certification_testing", "public_data_information", "workforce_skills",
                                          "supplier_development_cluster"),
  "Strategy or announcement only" = "strategy_or_announcement")
IPP_TYPE_COL <- c("R&D and demonstration" = "#1889b0", "Capital and production subsidies" = "#f58229", "Public finance and equity" = "#b8505e",
                  "Demand creation" = "#2a9d9e", "Trade and security measures" = "#7f9a1f", "Enabling rules and infrastructure" = "#c08a00",
                  "Strategy or announcement only" = "#c3c8cf")
IPP_BREADTH <- c("One technology, one or two stages", "One technology, three or more stages", "Two to four technologies", "Five or more technologies")
IPP_BREADTH_COL <- stats::setNames(c("#016787", "#7cc0db", "#fbc79a", "#f58229"), IPP_BREADTH)
IPP_PATTERN <- c(heavy_matched = "Heavy support, matched to the binding constraints", heavy_unmatched = "Heavy support, weak fit",
                 light = "Light support")
IPP_PATTERN_COL <- stats::setNames(c("#2a9d9e", "#f58229", "#d1d5db"), IPP_PATTERN)
IPP_BAND <- c("No recorded policy", "Weak (under 25)", "Moderate (25-60)", "Strong (60 and over)")
IPP_BAND_COL <- stats::setNames(c("#e5e7eb", "#fbc79a", "#f58229", "#016787"), IPP_BAND)

ipp_type_of <- function(archetype) {
  lk <- stats::setNames(rep(names(IPP_TYPES), lengths(IPP_TYPES)), unlist(IPP_TYPES))
  out <- unname(lk[archetype]); out[is.na(out)] <- "Strategy or announcement only"; out
}
ipp_name <- function(iso) { out <- unname(IPP_NAMES[iso]); out[is.na(out)] <- iso[is.na(out)]; out }

# One row per country over `techs`: mean strength, intensity and need across cells, plus recorded programmes.
ipp_country_summary <- function(cells, recs, techs = IPP_CLEAN) {
  x <- cells[cells$tech %in% techs, ]
  a <- stats::aggregate(cbind(strength, intensity) ~ country, data = x, FUN = mean)
  a$records <- as.integer(table(recs$country)[a$country]); a$records[is.na(a$records)] <- 0L
  a$name <- ipp_name(a$country)
  a[order(-a$strength), ]
}

# Unique programme records per country with their targeting type and breadth (how many technologies and stages one
# record maps to in that country).
ipp_records <- function(pol) {
  r <- unique(pol[, c("policy_id", "country", "tech", "stage", "instrument_archetype")])
  # keyed by country and record: EU-level records (EU-*) sit in each member state's set under the same id
  out <- do.call(rbind, lapply(split(r, paste(r$country, r$policy_id)), function(x) data.frame(
    policy_id = x$policy_id[1], country = x$country[1], archetype = x$instrument_archetype[1],
    n_tech = length(unique(x$tech)), n_stage = length(unique(x$stage)), clean_share = mean(x$tech %in% IPP_CLEAN), stringsAsFactors = FALSE)))
  out$type <- ipp_type_of(out$archetype)
  out$breadth <- ifelse(out$n_tech == 1 & out$n_stage <= 2, IPP_BREADTH[1], ifelse(out$n_tech == 1, IPP_BREADTH[2],
                 ifelse(out$n_tech <= 4, IPP_BREADTH[3], IPP_BREADTH[4])))
  out
}

# Share of a country's records in each level of `col` (type or breadth).
ipp_share <- function(recs, col, levels) {
  t <- as.data.frame(table(country = recs$country, level = factor(recs[[col]], levels = levels)), stringsAsFactors = FALSE)
  t$share <- t$Freq / stats::ave(t$Freq, t$country, FUN = sum)
  t$name <- ipp_name(t$country); t
}

# Short constraint-family labels for chart columns (full labels in config/industrial_policy/constraint_families.csv).
IPP_FAMILY_SHORT <- c(economics_finance = "Finance", infrastructure_coordination = "Infrastructure", regulatory_certainty = "Regulation",
                      supply_chain_trade = "Supply chain", technology_learning = "Technology", demand_revenue = "Demand",
                      information_standards = "Information", institutions_capacity = "State capacity", political_economy = "Political economy")
ipp_family_short <- function(id, families) { out <- unname(IPP_FAMILY_SHORT[id]); k <- is.na(out); out[k] <- families$label[match(id[k], families$family_id)]; out }

# Need-weighted coverage of each constraint family across a country's clean-technology cells (0-1).
ipp_family_coverage <- function(cov, constraints, families, techs = IPP_CLEAN) {
  x <- cov[cov$tech %in% techs & cov$weight > 0, ]
  x$family <- constraints$family_id[match(x$constraint_id, constraints$constraint_id)]
  a <- stats::aggregate(cbind(wc = coverage * weight, w = weight) ~ country + family, data = x, FUN = sum)
  a$coverage <- a$wc / a$w
  a$label <- ipp_family_short(a$family, families); a$name <- ipp_name(a$country)
  x$wc <- x$coverage * x$weight; x$gu <- as.numeric(x$gateway & x$coverage == 0); x$gt <- as.numeric(x$gateway)
  g <- stats::aggregate(cbind(wc, w = weight, gu, gt) ~ family, data = x, FUN = sum)
  g$gate_uncovered <- g$gu; g$gate <- g$gt
  g$coverage <- g$wc / g$w; g$gate_uncovered_share <- g$gate_uncovered / g$gate
  g$label <- ipp_family_short(g$family, families)
  list(by_country = a, overall = g[order(-g$coverage), ])
}

ipp_theme <- function(ink, family = "", grid = "x", base = 9.5) acp_theme(ink, base = base, family = family, grid = grid)

# B1. Mean strength and intensity by economy, with the number of recorded programmes.
ipp_plot_ranking <- function(sm, ink, family = "") {
  sm <- sm[order(sm$strength), ]; sm$name <- factor(sm$name, levels = sm$name)
  ggplot2::ggplot(sm, ggplot2::aes(y = name)) +
    ggplot2::geom_col(ggplot2::aes(x = strength, fill = "Strength: binding constraints covered"), width = 0.66) +
    ggplot2::geom_point(ggplot2::aes(x = intensity, colour = "Intensity: support reaching the cells"), size = 2.3) +
    ggplot2::geom_text(ggplot2::aes(x = pmax(strength, intensity), label = sprintf("   %.0f  (%d programmes)", strength, records)),
                       hjust = 0, size = acp_pt(7.8), colour = ink[["primary"]], family = family) +
    ggplot2::scale_fill_manual(values = c("Strength: binding constraints covered" = "#f58229"), name = NULL) +
    ggplot2::scale_colour_manual(values = c("Intensity: support reaching the cells" = "#016787"), name = NULL) +
    ggplot2::scale_x_continuous(limits = c(0, NA), expand = ggplot2::expansion(mult = c(0, 0.45))) +
    ggplot2::labs(x = "Mean score across clean-technology cells (0-100)", y = NULL) + ipp_theme(ink, family)
}

# B2. Strength by technology (mean across the six stages), clean technologies then fossil fuels.
ipp_plot_heatmap <- function(cells, ink, family = "", order = NULL) {
  a <- stats::aggregate(strength ~ country + tech, data = cells, FUN = mean)
  a$name <- factor(ipp_name(a$country), levels = rev(if (is.null(order)) unique(ipp_name(a$country)) else order))
  short <- c("Electric Vehicles" = "EVs", "Electric Grid" = "Grid", "Green Hydrogen" = "H2", "Geothermal" = "Geo-\nthermal")
  a$tech_s <- ifelse(a$tech %in% names(short), short[a$tech], a$tech)
  a$tech_s <- factor(a$tech_s, levels = ifelse(c(IPP_CLEAN, IPP_FOSSIL) %in% names(short), short[c(IPP_CLEAN, IPP_FOSSIL)], c(IPP_CLEAN, IPP_FOSSIL)))
  a$group <- factor(ifelse(a$tech %in% IPP_FOSSIL, "Fossil fuels", "Clean technologies"), levels = c("Clean technologies", "Fossil fuels"))
  ggplot2::ggplot(a, ggplot2::aes(tech_s, name, fill = strength)) +
    ggplot2::geom_tile(colour = ink[["surface"]], linewidth = 0.6) +
    ggplot2::geom_text(ggplot2::aes(label = round(strength), colour = strength > 30), size = acp_pt(6.6), family = family) +
    ggplot2::facet_grid(~group, scales = "free_x", space = "free_x") +
    ggplot2::scale_fill_gradientn(colours = c("#f3f4f6", "#c6e3ef", "#7cc0db", "#1889b0", "#016787"), limits = c(0, 60), oob = scales::squish,
                                  name = "Strength", breaks = c(0, 20, 40, 60), labels = c("0", "20", "40", "60+")) +
    ggplot2::scale_colour_manual(values = c(`TRUE` = "#ffffff", `FALSE` = ink[["primary"]]), guide = "none") +
    ggplot2::scale_x_discrete(position = "top") +
    ggplot2::labs(x = NULL, y = NULL) + ipp_theme(ink, family, grid = "none", base = 8.6) +
    ggplot2::theme(legend.position = "bottom", legend.key.width = ggplot2::unit(1.6, "lines"), legend.key.height = ggplot2::unit(0.5, "lines"),
                   legend.title = ggplot2::element_text(colour = ink[["secondary"]], size = 7.6),
                   axis.text.x.top = ggplot2::element_text(size = 7.4, colour = ink[["primary"]]), strip.text = ggplot2::element_text(size = 7.8))
}

# B3. Strength and need by stage (clean technologies, all economies).
ipp_stage_frame <- function(cells, techs = IPP_CLEAN) {
  x <- cells[cells$tech %in% techs, ]
  data.frame(stage = IPP_STAGES, strength = as.numeric(tapply(x$strength, x$stage, mean)[IPP_STAGES]),
             need = 100 * as.numeric(tapply(x$need, x$stage, mean, na.rm = TRUE)[IPP_STAGES]), stringsAsFactors = FALSE)
}
ipp_plot_stage <- function(sf, ink, family = "") {
  long <- rbind(data.frame(stage = sf$stage, what = "Need (AIB, scaled 0-100)", v = sf$need),
                data.frame(stage = sf$stage, what = "Policy strength", v = sf$strength))
  long$stage <- factor(long$stage, levels = IPP_STAGES); long$what <- factor(long$what, levels = c("Need (AIB, scaled 0-100)", "Policy strength"))
  ggplot2::ggplot(long, ggplot2::aes(stage, v, fill = what)) +
    ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.74), width = 0.7) +
    ggplot2::geom_text(ggplot2::aes(label = round(v)), position = ggplot2::position_dodge(width = 0.74), vjust = -0.4,
                       size = acp_pt(7.8), colour = ink[["primary"]], family = family) +
    ggplot2::scale_fill_manual(values = c("Need (AIB, scaled 0-100)" = "#c6e3ef", "Policy strength" = "#f58229")) +
    ggplot2::scale_y_continuous(limits = c(0, 100), expand = ggplot2::expansion(mult = c(0, 0.04))) +
    ggplot2::labs(x = NULL, y = "Mean across clean-technology cells") + ipp_theme(ink, family, grid = "y")
}

# 100% bars of record shares (B4 targeting type, B5 breadth), economies sorted by the share of `sort_level`.
ipp_plot_share <- function(sh, levels, cols, ink, family = "", sort_level = levels[1], min_lab = 0.12,
                           x_lab = "Share of the economy's recorded programmes (grey figure: number of programmes)") {
  k <- sh[sh$level == sort_level, ]; ord <- k$name[order(k$share)]
  sh$name <- factor(sh$name, levels = ord); sh$level <- factor(sh$level, levels = rev(levels))
  sh$lab <- ifelse(sh$share >= min_lab, sprintf("%.0f%%", 100 * sh$share), "")
  n <- stats::aggregate(Freq ~ name, data = sh, FUN = sum)
  ggplot2::ggplot(sh, ggplot2::aes(share, name, fill = level)) +
    ggplot2::geom_col(width = 0.7, colour = ink[["surface"]], linewidth = 0.25) +
    ggplot2::geom_text(ggplot2::aes(label = lab), position = ggplot2::position_stack(vjust = 0.5), size = acp_pt(7), colour = "#ffffff", family = family) +
    ggplot2::geom_text(data = n, ggplot2::aes(x = 1, y = name, label = paste0("  ", Freq)), inherit.aes = FALSE, hjust = 0,
                       size = acp_pt(7.4), colour = ink[["muted"]], family = family) +
    ggplot2::scale_fill_manual(values = cols, breaks = levels) +
    ggplot2::scale_x_continuous(labels = function(x) paste0(100 * x, "%"), breaks = seq(0, 1, 0.25), expand = ggplot2::expansion(mult = c(0, 0.07))) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::guides(fill = ggplot2::guide_legend(nrow = ceiling(length(levels) / 2), byrow = TRUE)) +
    ggplot2::labs(x = x_lab, y = NULL) + ipp_theme(ink, family)
}

# B6. Coverage of each constraint family (need-weighted, clean technologies), by economy.
ipp_plot_family <- function(fc, ink, family = "", order = NULL) {
  a <- fc$by_country; ov <- fc$overall
  a$label <- factor(a$label, levels = ov$label)
  a$name <- factor(a$name, levels = rev(if (is.null(order)) unique(a$name) else order))
  ggplot2::ggplot(a, ggplot2::aes(label, name, fill = coverage)) +
    ggplot2::geom_tile(colour = ink[["surface"]], linewidth = 0.6) +
    ggplot2::geom_text(ggplot2::aes(label = ifelse(coverage < 0.005, "0", sprintf("%.0f", 100 * coverage)), colour = coverage > 0.4),
                       size = acp_pt(6.6), family = family) +
    ggplot2::scale_fill_gradientn(colours = c("#f3f4f6", "#fde3cf", "#fbc79a", "#f58229", "#c2620f"), limits = c(0, 0.6), oob = scales::squish,
                                  name = "Coverage (%)", breaks = c(0, 0.2, 0.4, 0.6), labels = c("0", "20", "40", "60+")) +
    ggplot2::scale_colour_manual(values = c(`TRUE` = "#ffffff", `FALSE` = ink[["primary"]]), guide = "none") +
    ggplot2::scale_x_discrete(position = "top", labels = function(x) sub(" ", "\n", x)) +
    ggplot2::labs(x = NULL, y = NULL) + ipp_theme(ink, family, grid = "none", base = 8.6) +
    ggplot2::theme(legend.position = "bottom", legend.key.width = ggplot2::unit(1.6, "lines"), legend.key.height = ggplot2::unit(0.5, "lines"),
                   legend.title = ggplot2::element_text(colour = ink[["secondary"]], size = 7.6),
                   axis.text.x.top = ggplot2::element_text(size = 6.8, colour = ink[["primary"]], lineheight = 0.9))
}

# B7. Support pattern among clean-technology cells that have any recorded policy.
ipp_pattern_frame <- function(cells, techs = IPP_CLEAN) {
  x <- cells[cells$tech %in% techs & cells$support_pattern %in% names(IPP_PATTERN), ]
  t <- as.data.frame(table(country = x$country, level = factor(IPP_PATTERN[x$support_pattern], levels = IPP_PATTERN)), stringsAsFactors = FALSE)
  t$share <- t$Freq / stats::ave(t$Freq, t$country, FUN = sum); t$name <- ipp_name(t$country); t
}

# B8. High-need clean-technology cells by strength band, counts per economy.
ipp_needgap_frame <- function(cells, techs = IPP_CLEAN, need_min = 0.67) {
  x <- cells[cells$tech %in% techs & !is.na(cells$need) & cells$need >= need_min, ]
  x$band <- factor(ifelse(x$strength <= 0, IPP_BAND[1], ifelse(x$strength < 25, IPP_BAND[2], ifelse(x$strength < 60, IPP_BAND[3], IPP_BAND[4]))), levels = IPP_BAND)
  t <- as.data.frame(table(country = x$country, band = x$band), stringsAsFactors = FALSE); t$name <- ipp_name(t$country); t
}
ipp_plot_needgap <- function(t, ink, family = "") {
  tot <- stats::aggregate(Freq ~ name, data = t, FUN = sum)
  none <- t[t$band == IPP_BAND[1], ]; ord <- tot$name[order(tot$Freq, -none$Freq[match(tot$name, none$name)])]
  t$name <- factor(t$name, levels = ord); t$band <- factor(t$band, levels = rev(IPP_BAND))
  ggplot2::ggplot(t, ggplot2::aes(Freq, name, fill = band)) +
    ggplot2::geom_col(width = 0.7, colour = ink[["surface"]], linewidth = 0.25) +
    ggplot2::geom_text(data = tot, ggplot2::aes(x = Freq, y = factor(name, levels = ord), label = paste0(" ", Freq)), inherit.aes = FALSE,
                       hjust = 0, size = acp_pt(7.6), colour = ink[["primary"]], family = family) +
    ggplot2::scale_fill_manual(values = IPP_BAND_COL, breaks = IPP_BAND) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0, 0.08))) +
    ggplot2::guides(fill = ggplot2::guide_legend(nrow = 2, byrow = TRUE)) +
    ggplot2::labs(x = "High-need clean-technology cells (AIB need 0.67 or more)", y = NULL) + ipp_theme(ink, family)
}

# B9. Policy strength against net subsidy value (share of GDP, log scale).
ipp_plot_scatter <- function(m, ink, family = "", hi = c("United States", "China", "Italy", "Germany", "France", "India")) {
  m$hi <- m$name %in% hi
  lab_layer <- if (requireNamespace("ggrepel", quietly = TRUE))   # repelled labels where ggrepel is installed (not on CI)
    ggrepel::geom_text_repel(ggplot2::aes(label = name, colour = hi), size = acp_pt(7.4), family = family, show.legend = FALSE,
                             min.segment.length = 0.3, segment.colour = ink[["hairline"]], box.padding = 0.35, seed = 1)
  else ggplot2::geom_text(ggplot2::aes(label = name, colour = hi), size = acp_pt(7.4), family = family, vjust = -0.9, show.legend = FALSE)
  ggplot2::ggplot(m, ggplot2::aes(net_pct, strength)) +
    ggplot2::geom_smooth(method = "lm", formula = y ~ x, se = FALSE, colour = ink[["placeholder"]], linewidth = 0.5, linetype = "22") +
    ggplot2::geom_point(ggplot2::aes(colour = hi), size = 2.6) +
    lab_layer +
    ggplot2::scale_colour_manual(values = c(`TRUE` = "#f58229", `FALSE` = "#1889b0"), guide = "none") +
    ggplot2::scale_x_log10(labels = function(x) paste0(format(x, drop0trailing = TRUE, trim = TRUE), "%"), breaks = c(0.02, 0.05, 0.1, 0.2, 0.5, 1, 2)) +
    ggplot2::scale_y_continuous(limits = c(0, NA), expand = ggplot2::expansion(mult = c(0, 0.12))) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(x = "Net subsidy value, share of GDP, 2021-2025 (log scale)", y = "Policy strength, clean technologies") + ipp_theme(ink, family, grid = "y")
}
