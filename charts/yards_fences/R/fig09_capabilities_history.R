# Figure 9: industrial capabilities evolve over time (exploratory). Pure functions, no IO.
#
# Data: Harvard Growth Lab Atlas of Economic Complexity, HS92 country x product x year exports (reconciled exporter and
# importer reports, current USD, 1995-2024). HS92 is the only classification in the repo with a consistent product
# definition over three decades: later HS revisions (HS2012 Li-ion 8507.60, HS2022 PV 8541.42/43) are mapped back to
# their HS92 parent by the Atlas, which keeps the series continuous but makes each code broader than the technology.

# The four products shown. Wind is NOT shown: HS92 has no wind-turbine code (HS1996+ 8502.31 maps back into 8502.30
# "other generating sets"), so a consistent 1995-2024 wind series cannot be built from these data.
fig09_products <- function() {
  data.frame(
    hs6 = c("854140", "850780", "850423", "850440"),
    product = c("Solar cells & modules", "Li-ion & other rechargeable batteries", "Large power transformers",
                "Static converters"),
    panel = c("Solar cells & modules (HS 8541.40)*", "Li-ion & other rechargeable batteries (8507.80)*",
              "Large liquid-filled transformers, >10 MVA (8504.23)", "Static converters: inverters, chargers (8504.40)*"),
    scope_note = c(
      "HS92 8541.40 = photosensitive semiconductor devices: PV cells and modules plus LEDs and photodiodes (split only in HS2022)",
      "HS92 8507.80 = accumulators other than lead-acid, NiCd and NiFe: Li-ion (HS2012 8507.60) plus NiMH and others",
      "HS92 8504.23 = liquid-dielectric transformers above 10,000 kVA (unchanged across HS revisions)",
      "HS92 8504.40 = static converters of every kind (inverters, rectifiers, chargers, power supplies, UPS); general purpose"),
    stringsAsFactors = FALSE)
}

# Economies drawn as lines in chart A (same five in every panel; nobody selected per panel).
FIG09_FOCUS <- c("USA", "CHN", "JPN", "KOR", "DEU")

#' Shares of world exports by product x year. `x`: iso3, hs6, year, usd (Atlas rows for the chosen codes; all
#' exporters). World = sum over every exporter in the Atlas panel (Hong Kong included, as in the Atlas).
fig09_shares <- function(x) {
  x <- x[!is.na(x$usd) & x$usd > 0, ]
  w <- stats::aggregate(usd ~ hs6 + year, x, sum)
  names(w)[names(w) == "usd"] <- "world_usd"
  out <- merge(x, w, by = c("hs6", "year"))
  out$share <- out$usd / out$world_usd
  out[order(out$hs6, out$year, -out$share), ]
}

#' OSI supplier group of an economy from the canonical coalition table (tier core/partner = trusted network;
#' China on its own; other China-leaning economies outside the network = potentially coercive; rest = non-aligned).
#' The classification is the current one (2025 UN voting window, 2025 GDP), applied to every year.
fig09_group <- function(iso3, coalition) {
  k <- match(iso3, coalition$iso3)
  tier <- coalition$tier[k]; bloc <- coalition$bloc[k]
  out <- ifelse(iso3 == "USA", "USA", ifelse(iso3 == "CHN", "CHN",
         ifelse(tier %in% c("core", "partner"), "trusted",
         ifelse(bloc %in% "China-leaning", "coercive", "nonaligned"))))
  out[is.na(k) & !iso3 %in% c("USA", "CHN")] <- "nonaligned"
  out
}

#' Chart A data: the focus economies' shares, with a zero-export year kept as an explicit 0 (a country with no
#' Atlas row for a product-year exported nothing recorded; Atlas rows exist for every country x product x year with
#' a positive or zero value, so an absent row is treated as 0 only when the country has other Atlas exports that year).
fig09_lines <- function(sh, products, focus = FIG09_FOCUS, years = 1995:2024) {
  grid <- expand.grid(hs6 = products$hs6, year = years, iso3 = focus, stringsAsFactors = FALSE)
  d <- merge(grid, sh[c("hs6", "year", "iso3", "usd", "share", "world_usd")], by = c("hs6", "year", "iso3"), all.x = TRUE)
  d$share[is.na(d$share)] <- 0; d$usd[is.na(d$usd)] <- 0
  d$world_usd <- ave(d$world_usd, d$hs6, d$year, FUN = function(v) if (all(is.na(v))) NA else max(v, na.rm = TRUE))
  d$panel <- factor(products$panel[match(d$hs6, products$hs6)], levels = products$panel)
  d$country <- YF_COUNTRY_SHORT[d$iso3]
  d[order(d$hs6, d$iso3, d$year), ]
}

#' Top-n exporters of each product in each snapshot year.
fig09_leaders <- function(sh, products, coalition, years = c(1995, 2005, 2015, 2024), n = 3) {
  s <- sh[sh$year %in% years & sh$hs6 %in% products$hs6, ]
  s <- do.call(rbind, lapply(split(s, paste(s$hs6, s$year)), function(z) { z <- z[order(-z$share), ][seq_len(min(n, nrow(z))), ]; z$rank <- seq_len(nrow(z)); z }))
  s$group <- fig09_group(s$iso3, coalition)
  nm <- c(YF_COUNTRY_SHORT, TWN = "Taiwan", MYS = "Malaysia", POL = "Poland", HUN = "Hungary", CZE = "Czechia",
          AUT = "Austria", FIN = "Finland", HRV = "Croatia", NLD = "Netherlands", SGP = "Singapore", HKG = "Hong Kong",
          SWE = "Sweden", ESP = "Spain", PHL = "Philippines", BEL = "Belgium", CHE = "Switzerland")
  s$country <- ifelse(is.na(nm[s$iso3]), s$iso3, nm[s$iso3])
  s$product <- factor(products$product[match(s$hs6, products$hs6)], levels = products$product)
  s[order(s$product, s$year, s$rank), c("hs6", "product", "year", "rank", "iso3", "country", "group", "usd", "share", "world_usd")]
}

# ---- Builders (colours from YF_* set per ground by yf_render) ------------------------------------------------------

fig09_plot_lines <- function(d, family = "") {
  end <- d[d$year == max(d$year), ]
  end$lab <- sprintf("%s %s", end$country, ifelse(end$share < 0.0095, sprintf("%.1f%%", 100 * end$share), sprintf("%.0f%%", 100 * end$share)))
  cols <- YF_COUNTRY[FIG09_FOCUS]
  ggplot2::ggplot(d, ggplot2::aes(year, share, colour = iso3, group = iso3)) +
    ggplot2::geom_line(ggplot2::aes(linewidth = iso3 %in% c("USA", "CHN"))) +
    ggplot2::geom_point(data = end, size = 1.1) +
    ggrepel::geom_text_repel(data = end, ggplot2::aes(label = lab), family = family, size = yf_pt(7), hjust = 0,
                             direction = "y", nudge_x = 1.2, xlim = c(2025.5, 2040), min.segment.length = 0, segment.size = 0.25,
                             segment.colour = YF_INK[["hairline"]], box.padding = 0.08, point.padding = 0.1, seed = 9,
                             show.legend = FALSE) +
    ggplot2::scale_linewidth_manual(values = c(`TRUE` = 0.85, `FALSE` = 0.55), guide = "none") +
    ggplot2::scale_colour_manual(values = cols, guide = "none") +
    ggplot2::scale_x_continuous(breaks = c(1995, 2005, 2015, 2024), limits = c(1995, 2036), expand = c(0, 0)) +
    ggplot2::scale_y_continuous(labels = function(v) paste0(round(100 * v), "%"), limits = c(0, NA),
                                expand = ggplot2::expansion(mult = c(0, 0.06))) +
    ggplot2::facet_wrap(~panel, ncol = 2, scales = "free_y") +
    ggplot2::coord_cartesian(clip = "off") +
    yf_theme(base = 8.5, family = family) +
    ggplot2::theme(panel.spacing.x = ggplot2::unit(0.25, "in"), panel.spacing.y = ggplot2::unit(0.18, "in"),
                   strip.text = ggplot2::element_text(size = 7.6, face = "bold", hjust = 0, colour = YF_INK[["primary"]]),
                   axis.text = ggplot2::element_text(size = 7.2)) +
    ggplot2::labs(x = NULL, y = NULL)
}

fig09_plot_leaders <- function(l, family = "") {
  l$col <- as.numeric(l$product)
  yrs <- sort(unique(l$year)); l$row <- match(l$year, yrs)
  l$y <- -(l$row - 1) * 1 - (l$rank - 1) * 0.27
  # One decimal where whole-percent rounding would tie an exporter with a neighbour in the same cell (QC: 1995 static
  # converters Japan 12.2 vs Germany 12.1 would otherwise both read 12%, hiding how narrow the lead is).
  cell <- paste(l$product, l$year)
  r0 <- round(100 * l$share)
  tie <- ave(r0, cell, FUN = function(v) as.numeric(duplicated(v) | duplicated(v, fromLast = TRUE))) == 1
  l$lab <- sprintf("%s  %s", l$country, ifelse(tie, sprintf("%.1f%%", 100 * l$share), sprintf("%.0f%%", 100 * l$share)))
  prods <- levels(l$product)
  hdr <- data.frame(col = seq_along(prods), y = 0.42, lab = gsub(" & other", " &\nother", gsub("Li-ion & other rechargeable batteries", "Li-ion & other\nrechargeable batteries", prods)))
  hdr$lab <- c("Solar cells\n& modules*", "Li-ion & other\nrechargeable batteries*", "Large liquid-filled\ntransformers", "Static\nconverters*")[seq_along(prods)]
  yl <- data.frame(y = -(seq_along(yrs) - 1) - 0.27, lab = yrs)
  band <- data.frame(ymin = -(seq_along(yrs) - 1) - 0.68, ymax = -(seq_along(yrs) - 1) + 0.14)[seq(1, length(yrs), 2), ]
  gcol <- YF_GROUP[c("USA", "trusted", "CHN", "coercive", "nonaligned")]
  ggplot2::ggplot(l) +
    ggplot2::geom_rect(data = band, ggplot2::aes(xmin = 0.25, xmax = length(prods) + 0.62, ymin = ymin, ymax = ymax),
                       fill = YF_INK[["faint"]], colour = NA, inherit.aes = FALSE) +
    ggplot2::geom_point(ggplot2::aes(x = col - 0.36, y = y, fill = group), shape = 22, size = 2.1, stroke = 0, show.legend = FALSE) +
    ggplot2::geom_text(ggplot2::aes(x = col - 0.29, y = y, label = lab, fontface = ifelse(rank == 1, "bold", "plain")),
                       hjust = 0, size = yf_pt(7.3), family = family, colour = YF_INK[["primary"]]) +
    ggplot2::geom_text(data = hdr, ggplot2::aes(x = col - 0.4, y = y, label = lab), hjust = 0, vjust = 0, size = yf_pt(7.3),
                       family = family, fontface = "bold", colour = YF_INK[["primary"]], lineheight = 0.9) +
    ggplot2::geom_text(data = yl, ggplot2::aes(x = 0.3, y = y, label = lab), hjust = 0, size = yf_pt(8), family = family,
                       fontface = "bold", colour = YF_INK[["secondary"]]) +
    ggplot2::scale_fill_manual(values = gcol) +
    ggplot2::scale_x_continuous(limits = c(0.25, length(prods) + 0.62), expand = c(0, 0)) +
    ggplot2::scale_y_continuous(limits = c(-(length(yrs) - 1) - 0.72, 0.95), expand = c(0, 0)) +
    ggplot2::theme_void(base_family = family) +
    ggplot2::theme(plot.margin = ggplot2::margin(2, 6, 2, 6))
}

#' Small legend strip for the supplier groups (direct key, drawn as text with squares).
fig09_group_key <- function(groups, family = "") {
  all_g <- c("USA", "trusted", "CHN", "coercive", "nonaligned")
  all_lab <- c("United States", "Trusted partner (OSI network)", "China", "Other potentially coercive", "Non-aligned (not in network)")
  keep <- all_g %in% groups
  g <- all_g[keep]; lab <- all_lab[keep]
  # widths in inches at 7 pt Roboto (~0.045 in per character) plus a fixed gap; the x scale is in inches
  w <- 0.42 + nchar(lab) * 0.045
  x0 <- cumsum(c(0, head(w, -1)))
  k <- data.frame(x = x0, lab = lab, group = g)
  ggplot2::ggplot(k) +
    ggplot2::geom_point(ggplot2::aes(x = x, y = 0, fill = group), shape = 22, size = 2.1, stroke = 0, show.legend = FALSE) +
    ggplot2::geom_text(ggplot2::aes(x = x + 0.08, y = 0, label = lab), hjust = 0, size = yf_pt(7), family = family,
                       colour = YF_INK[["secondary"]]) +
    ggplot2::scale_fill_manual(values = YF_GROUP[g]) +
    ggplot2::scale_x_continuous(limits = c(-0.05, 6.2), expand = c(0, 0)) +
    ggplot2::theme_void(base_family = family) + ggplot2::theme(plot.margin = ggplot2::margin(0, 6, 0, 10))
}
