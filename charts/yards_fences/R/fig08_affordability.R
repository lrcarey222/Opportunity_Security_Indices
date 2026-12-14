# Figure 8: the affordability cost of protection (EXPLORATORY). Pure functions: no file IO.
#
# What the repository holds (checked 2026-12-09, see notes/fig08.md):
#   - BNEF LCOE Data Viewer (2026-08-11 release, 2025 real $): US utility PV capex in $/kW, LCOE, O&M, by scenario.
#     No capex breakdown (no module or equipment share, no BOS split), no capacity factor or WACC.
#   - BNEF Energy Transition Supply Chains 2025 (Figure 17): global crystalline-silicon module spot price, $/W, annual
#     2019-2024 (BNEF / PV Infolink). A world spot price, not a US delivered price.
#   - IEA relative production-cost extract (Relative_Costs_IEA.csv, 2023, China = 100): manufacturing cost, not price.
# Nothing in the repository measures the US module price, the price premium attached to any sourcing policy, tariff
# pass-through, or a deployment elasticity. So the exhibit is an arithmetic sensitivity:
#   % change in total installed capex = module share of capex x module price premium
# (the premium applies to modules only; balance of system, soft costs and financing unchanged). Shares and premia are
# ASSUMPTIONS; the only measured anchor is a reference share = global module spot price / BNEF US capex.

FIG08_SHARES <- c(0.20, 0.30, 0.40)              # assumed module shares of total installed capex (lines)
FIG08_PREMIA <- seq(0, 1, by = 0.01)             # assumed module price premium (0-100%)

# BNEF LCOE "Raw LCOE data" sheet, read with header row = Metric/Region/Technology/Scenario/Unit/<years>.
# Returns long rows for one metric/region/technology set.
fig08_bnef_long <- function(raw, metric = "Capex", region = "US", techs = c("PV fixed-axis", "PV tracking")) {
  names(raw) <- trimws(names(raw))
  yrs <- grep("^(X)?[0-9]{4}$", names(raw), value = TRUE)
  r <- raw[raw$Metric %in% metric & raw$Region %in% region & raw$Technology %in% techs, c("Metric", "Region", "Technology", "Scenario", "Unit", yrs)]
  out <- do.call(rbind, lapply(yrs, function(y) data.frame(r[, c("Metric", "Region", "Technology", "Scenario", "Unit")],
                                                          year = as.integer(sub("^X", "", y)),
                                                          value = suppressWarnings(as.numeric(gsub(",", "", r[[y]]))),
                                                          stringsAsFactors = FALSE)))
  out[!is.na(out$value), , drop = FALSE]
}

# BNEF ETSC 2025 Figure 17 sheet (col_names = FALSE): rows under "Date" hold year / module $/W.
fig08_module_price <- function(sheet) {
  sheet <- as.data.frame(sheet)
  hdr <- which(sheet[[2]] %in% "Date")[1]
  stopifnot(!is.na(hdr), grepl("Solar module", sheet[[3]][hdr - 1]), grepl("watt", sheet[[3]][hdr]))
  yrs <- suppressWarnings(as.integer(sheet[[2]][(hdr + 1):nrow(sheet)]))
  px <- suppressWarnings(as.numeric(sheet[[3]][(hdr + 1):nrow(sheet)]))
  k <- !is.na(yrs) & !is.na(px)
  data.frame(year = yrs[k], module_usd_w = px[k])
}

# Reference share: module price (US$/W) x 1000 / capex (US$/kW).
fig08_reference_share <- function(module_usd_w, capex_usd_kw) module_usd_w * 1000 / capex_usd_kw

# The sensitivity grid (pure arithmetic).
fig08_grid <- function(shares = FIG08_SHARES, premia = FIG08_PREMIA) {
  g <- expand.grid(premium = premia, share = shares)
  g$capex_change <- g$share * g$premium
  g
}

fig08_pct_lab <- function(x) paste0(formatC(100 * x, format = "f", digits = 0), "%")

# ---- 8a: line sensitivity --------------------------------------------------------------------------------------------
# grid: fig08_grid(); ref: list(lo=, hi=, label=) reference share band; iea: data.frame(label, gap) production-cost gaps.
fig08a_plot <- function(grid, ref, iea, family = "") {
  ink <- YF_INK
  line_col <- YF_SEQ[4:6]
  names(line_col) <- as.character(sort(unique(grid$share)))
  grid$share_f <- factor(as.character(grid$share), levels = names(line_col))
  ymax <- 0.47
  ends <- grid[grid$premium == max(grid$premium), ]
  ends$lab <- paste0(fig08_pct_lab(ends$share), " module share")
  band <- data.frame(premium = c(0, 1, 1, 0), y = c(0, ref$lo, ref$hi, 0))
  refmid <- (ref$lo + ref$hi) / 2
  p <- ggplot2::ggplot() +
    # reference wedge: the measured open-market share range
    ggplot2::geom_polygon(data = band, ggplot2::aes(premium, y), fill = YF_COL[["accent"]], alpha = 0.22, colour = NA) +
    ggplot2::geom_line(data = grid, ggplot2::aes(premium, capex_change, group = share_f, colour = share_f),
                       linewidth = 0.75, linetype = "22") +
    ggplot2::geom_segment(ggplot2::aes(x = 0, xend = 1, y = 0, yend = refmid), colour = YF_COL[["accent"]], linewidth = 1.0) +
    ggplot2::geom_text(data = ends, ggplot2::aes(x = 1.03, y = capex_change, label = lab, colour = share_f),
                       hjust = 0, size = yf_pt(7.5), family = family) +
    ggplot2::annotate("text", x = 1.03, y = refmid - 0.004, hjust = 0, vjust = 1, lineheight = 0.95,
                      label = ref$label, colour = YF_COL[["accent"]], size = yf_pt(7.5), family = family, fontface = "bold") +
    ggplot2::scale_colour_manual(values = line_col, guide = "none") +
    ggplot2::scale_x_continuous(labels = function(x) ifelse(x == 0, "0%", paste0("+", 100 * x, "%")), breaks = seq(0, 1, 0.25),
                                expand = ggplot2::expansion(mult = c(0.01, 0))) +
    ggplot2::scale_y_continuous(labels = function(x) ifelse(x == 0, "0%", paste0("+", 100 * x, "%")), breaks = seq(0, 0.4, 0.1),
                                limits = c(0, ymax), expand = ggplot2::expansion(mult = c(0, 0.02))) +
    ggplot2::coord_cartesian(clip = "off") +
    yf_theme(family = family, grid = "y") +
    ggplot2::theme(plot.margin = ggplot2::margin(6, 118, 2, 8)) +
    ggplot2::labs(x = "Assumed module price premium over open-market price", y = "Change in total installed capex")
  if (!is.null(iea) && nrow(iea)) {
    iea$y <- ymax
    p <- p + ggplot2::geom_vline(data = iea, ggplot2::aes(xintercept = gap), colour = ink[["muted"]], linewidth = 0.3, linetype = "dotted") +
      ggplot2::geom_text(data = iea, ggplot2::aes(x = gap, y = y, label = label), hjust = -0.04, vjust = 1, lineheight = 0.9,
                         colour = ink[["muted"]], size = yf_pt(7), family = family)
  }
  p
}

# ---- 8b: heatmap -------------------------------------------------------------------------------------------------------
# heat: data.frame(premium, share, capex_change, ref (logical: share row is the measured reference)).
fig08b_plot <- function(heat, family = "") {
  heat$pf <- factor(paste0("+", 100 * heat$premium, "%"), levels = paste0("+", 100 * sort(unique(heat$premium)), "%"))
  sl <- sort(unique(heat$share))
  lab_share <- function(s, r) ifelse(r, paste0(formatC(100 * s, format = "f", digits = 1), "% (reference)"), fig08_pct_lab(s))
  lv <- unique(heat[order(heat$share), c("share", "ref")])
  heat$sf <- factor(lab_share(heat$share, heat$ref), levels = lab_share(lv$share, lv$ref))
  lim <- max(heat$capex_change)
  heat$txt_col <- ifelse(heat$capex_change > 0.5 * lim, "#ffffff", YF_INK[["primary"]])
  if (YF_GROUND == "blue") heat$txt_col <- ifelse(heat$capex_change > 0.5 * lim, "#001f3e", "#ffffff")
  heat$lab <- paste0("+", ifelse(heat$capex_change < 0.1, sprintf("%.1f", 100 * heat$capex_change), sprintf("%.0f", 100 * heat$capex_change)), "%")
  ref_rows <- heat[heat$ref, ]
  ggplot2::ggplot(heat, ggplot2::aes(pf, sf)) +
    ggplot2::geom_tile(ggplot2::aes(fill = capex_change), colour = YF_INK[["surface"]], linewidth = 1.2) +
    ggplot2::geom_tile(data = ref_rows, fill = NA, colour = YF_COL[["accent"]], linewidth = 0.7, width = 0.94, height = 0.86) +
    ggplot2::geom_text(ggplot2::aes(label = lab, colour = txt_col), size = yf_pt(8), family = family) +
    ggplot2::scale_colour_identity() +
    ggplot2::scale_fill_gradientn(colours = YF_SEQ[1:6], limits = c(0, lim), guide = "none") +
    ggplot2::scale_x_discrete(position = "top") +
    yf_theme(family = family, grid = "none") +
    ggplot2::theme(axis.text.y = ggplot2::element_text(hjust = 1), axis.title.x.top = ggplot2::element_text(margin = ggplot2::margin(b = 4)),
                   plot.margin = ggplot2::margin(2, 14, 2, 8)) +
    ggplot2::labs(x = "Assumed module price premium over open-market price", y = "Module share of\ninstalled capex")
}
