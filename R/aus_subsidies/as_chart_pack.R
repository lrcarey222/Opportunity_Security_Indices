# Subsidy-value chart pack (pure, no IO): summaries of scripts/53's subsidy_gdp_comparison.csv and the ggplots drawn as
# NEIS cards by scripts/56_subsidy_chart_pack.R. Every builder takes `ink` (the card's ink scale: primary, secondary,
# muted, grid, surface) so the same chart draws on either NEIS ground.
#
# Input rows: country, measure (one of AS_STAGE_PANELS), type (one of AS_SUPPORT_TYPES), usd (2021-2025 sum, 2024 USD),
# pct_gdp (that sum over 2021-2025 GDP, in percent). "<Country> incl. subnational[ (partial)]" rows are the national
# ledger plus that country's subnational ledger.

ACP_TYPE_COL <- c("RD&D" = "#1889b0", "Grants" = "#f58229", "Tax credits" = "#7f9a1f",
                  "Purchase and deployment incentives" = "#2a9d9e", "Loans and equity (subsidy value)" = "#b8505e",
                  "Non-EV vehicles and transport" = "#c3c8cf", "Fossil fuel producer support" = "#4b5563")
ACP_STAGE_COL <- c("Upstream" = "#016787", "Midstream" = "#f58229", "Deployment" = "#7cc0db", "Not stage-specific" = "#d1d5db")
ACP_STAGE_SHORT <- stats::setNames(names(ACP_STAGE_COL), AS_STAGE_PANELS)
ACP_YEARS <- 5   # 2021-2025: usd is a five-year sum

acp_pt <- function(x) x / ggplot2::.pt

# Display names (the comparison file is ASCII) and the national / subnational split.
acp_prepare <- function(res) {
  res$country <- sub("^Turkiye$", "Türkiye", res$country)
  res$sub <- grepl(" incl\\. subnational", res$country)
  res$parent <- sub(" incl\\. subnational.*$", "", res$country)
  res$partial <- grepl("\\(partial\\)", res$country)
  res$set_aside <- res$type %in% AS_SET_ASIDE_TYPES
  res$stage <- unname(ACP_STAGE_SHORT[res$measure])
  res
}

# One row per country: net and gross share of GDP, net USD bn a year, set-aside parts, stage and midstream dollars.
acp_country_summary <- function(res) {
  cs <- split(res, res$country)
  out <- do.call(rbind, lapply(names(cs), function(cn) {
    x <- cs[[cn]]; n <- x[!x$set_aside, , drop = FALSE]
    data.frame(country = cn, parent = x$parent[1], sub = x$sub[1], partial = x$partial[1],
               net_pct = sum(n$pct_gdp), gross_pct = sum(x$pct_gdp),
               fossil_pct = sum(x$pct_gdp[x$type == "Fossil fuel producer support"]),
               transport_pct = sum(x$pct_gdp[x$type == "Non-EV vehicles and transport"]),
               net_usd_bn = sum(n$usd) / ACP_YEARS / 1e9,
               gdp_usd_bn = if (sum(x$pct_gdp) > 0) sum(x$usd) / sum(x$pct_gdp) * 100 / ACP_YEARS / 1e9 else NA_real_,
               mid_usd_bn = sum(n$usd[n$stage == "Midstream"]) / ACP_YEARS / 1e9,
               deploy_usd_bn = sum(n$usd[n$stage == "Deployment"]) / ACP_YEARS / 1e9,
               stringsAsFactors = FALSE)
  }))
  out$set_aside_share <- ifelse(out$gross_pct > 0, 1 - out$net_pct / out$gross_pct, 0)
  out[order(-out$net_pct), ]
}

# Net support by a grouping column (type or stage) as shares of each country's net total; `all` adds a USD-weighted row.
acp_mix <- function(res, by, countries, all_label = NULL) {
  n <- res[!res$set_aside & res$country %in% countries, , drop = FALSE]
  a <- stats::aggregate(stats::as.formula(paste("usd ~ country +", by)), data = n, FUN = sum)
  if (!is.null(all_label)) {
    w <- stats::aggregate(stats::as.formula(paste("usd ~", by)), data = n, FUN = sum); w$country <- all_label
    a <- rbind(a, w[, names(a)])
  }
  tot <- tapply(a$usd, a$country, sum)
  a$share <- a$usd / tot[a$country]
  a
}

acp_theme <- function(ink, base = 9.5, family = "", grid = "x") {
  gl <- ggplot2::element_line(colour = ink[["grid"]], linewidth = 0.3); bl <- ggplot2::element_blank()
  ggplot2::theme_minimal(base_size = base, base_family = family) +
    ggplot2::theme(panel.grid.minor = bl, panel.grid.major.y = if (grid == "y") gl else bl,
                   panel.grid.major.x = if (grid == "x") gl else bl,
                   axis.text = ggplot2::element_text(colour = ink[["secondary"]]), axis.ticks = bl,
                   axis.title = ggplot2::element_text(colour = ink[["secondary"]], size = ggplot2::rel(0.92)),
                   legend.position = "top", legend.justification = "left", legend.title = bl,
                   legend.text = ggplot2::element_text(colour = ink[["primary"]], size = ggplot2::rel(0.92)),
                   legend.margin = ggplot2::margin(0, 0, 0, 0), legend.box.margin = ggplot2::margin(0, 0, 2, -4),
                   legend.key.size = ggplot2::unit(0.75, "lines"), text = ggplot2::element_text(colour = ink[["primary"]]),
                   plot.background = ggplot2::element_rect(fill = NA, colour = NA),
                   panel.background = ggplot2::element_rect(fill = NA, colour = NA), plot.margin = ggplot2::margin(4, 14, 2, 8))
}
acp_pct_lab <- function(x) paste0(format(x, drop0trailing = TRUE, trim = TRUE), "%")

# A. Net support as a share of GDP by instrument; bars above `cap` are cut and labelled with their full value.
acp_plot_ranking <- function(res, cs, ink, family = "", cap = 0.85) {
  cs <- cs[order(cs$net_pct), ]
  n <- stats::aggregate(pct_gdp ~ country + type, data = res[!res$set_aside & res$country %in% cs$country, ], FUN = sum)
  n$country <- factor(n$country, levels = cs$country); n$type <- factor(n$type, levels = rev(AS_SUPPORT_TYPES))
  tot <- tapply(n$pct_gdp, n$country, sum); n$draw <- n$pct_gdp * pmin(1, cap / tot[as.character(n$country)])
  lab <- data.frame(country = factor(cs$country, levels = cs$country), x = pmin(cs$net_pct, cap),
                    text = ifelse(cs$net_pct > cap, sprintf("%.2f%%  (bar cut)", cs$net_pct), sprintf("%.2f%%", cs$net_pct)))
  ggplot2::ggplot(n, ggplot2::aes(draw, country, fill = type)) +
    ggplot2::geom_col(width = 0.68, colour = ink[["surface"]], linewidth = 0.25) +
    ggplot2::geom_text(data = lab, ggplot2::aes(x, country, label = paste0(" ", text)), inherit.aes = FALSE, hjust = 0,
                       size = acp_pt(8.2), colour = ink[["primary"]], family = family) +
    ggplot2::scale_fill_manual(values = ACP_TYPE_COL, breaks = AS_SUPPORT_TYPES[!AS_SUPPORT_TYPES %in% AS_SET_ASIDE_TYPES]) +
    ggplot2::scale_x_continuous(labels = acp_pct_lab, expand = ggplot2::expansion(mult = c(0, 0.22))) +
    ggplot2::guides(fill = ggplot2::guide_legend(nrow = 2, byrow = TRUE)) +
    ggplot2::labs(x = "Annual net support, share of GDP", y = NULL) + acp_theme(ink, family = family)
}

# B. Net support in dollars (USD bn a year); the leading `n_hi` bars take the accent colour.
acp_plot_dollars <- function(cs, ink, family = "", n_hi = 4, hi = "#f58229", lo = "#1889b0") {
  cs <- cs[order(cs$net_usd_bn), ]; cs$country <- factor(cs$country, levels = cs$country)
  cs$hi <- rank(-cs$net_usd_bn) <= n_hi
  ggplot2::ggplot(cs, ggplot2::aes(net_usd_bn, country, fill = hi)) +
    ggplot2::geom_col(width = 0.68) +
    ggplot2::geom_text(ggplot2::aes(label = ifelse(net_usd_bn < 10, sprintf(" $%.1fbn", net_usd_bn), sprintf(" $%.0fbn", net_usd_bn))),
                       hjust = 0, size = acp_pt(8.2), colour = ink[["primary"]], family = family) +
    ggplot2::scale_fill_manual(values = c(`TRUE` = hi, `FALSE` = lo), guide = "none") +
    ggplot2::scale_x_continuous(labels = function(x) paste0("$", x, "bn"), expand = ggplot2::expansion(mult = c(0, 0.14))) +
    ggplot2::labs(x = "Annual net support, USD bn (2024 dollars)", y = NULL) + acp_theme(ink, family = family)
}

# C. Stage mix of net support (100% bars), sorted by the midstream share; the midstream share is labelled.
acp_plot_stage_mix <- function(mix, ink, family = "", all_label = "All 19") {
  mid <- mix[mix$stage == "Midstream", ]; ms <- stats::setNames(mid$share, mid$country)
  cn <- unique(mix$country); ms <- ms[cn]; ms[is.na(ms)] <- 0; names(ms) <- cn
  lev <- c(names(sort(ms[names(ms) != all_label])), all_label)
  mix$country <- factor(mix$country, levels = lev); mix$stage <- factor(mix$stage, levels = rev(names(ACP_STAGE_COL)))
  lab <- data.frame(country = factor(lev, levels = lev), share = ms[lev])
  ggplot2::ggplot(mix, ggplot2::aes(share, country, fill = stage)) +
    ggplot2::geom_col(width = 0.7, colour = ink[["surface"]], linewidth = 0.25) +
    ggplot2::geom_text(data = lab, ggplot2::aes(x = 1, y = country, label = sprintf("  %.0f%%", 100 * share)), inherit.aes = FALSE,
                       hjust = 0, size = acp_pt(8.2), colour = "#c2620f", family = family) +
    ggplot2::scale_fill_manual(values = ACP_STAGE_COL, breaks = names(ACP_STAGE_COL)) +
    ggplot2::scale_x_continuous(labels = function(x) paste0(100 * x, "%"), breaks = seq(0, 1, 0.25),
                                expand = ggplot2::expansion(mult = c(0, 0.1))) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(x = "Share of each country's net support (orange figure: midstream)", y = NULL) +
    acp_theme(ink, family = family) +
    ggplot2::theme(axis.text.y = ggplot2::element_text(face = ifelse(lev == all_label, "bold", "plain")))
}

# D. Midstream (components, assembly, recovery) support in dollars: national plus the subnational addition.
acp_midstream_frame <- function(cs) {
  nat <- cs[!cs$sub, c("country", "mid_usd_bn")]
  sb <- cs[cs$sub, c("parent", "mid_usd_bn", "partial")]
  nat$sub_add <- pmax(0, sb$mid_usd_bn[match(nat$country, sb$parent)] - nat$mid_usd_bn); nat$sub_add[is.na(nat$sub_add)] <- 0
  nat$partial <- sb$partial[match(nat$country, sb$parent)] %in% TRUE
  nat$total <- nat$mid_usd_bn + nat$sub_add
  nat[order(nat$total), ]
}
acp_plot_midstream <- function(mf, ink, family = "") {
  lev <- mf$country
  long <- rbind(data.frame(country = mf$country, part = "National government", v = mf$mid_usd_bn),
                data.frame(country = mf$country, part = "Added by subnational governments", v = mf$sub_add))
  long$country <- factor(long$country, levels = lev)
  long$part <- factor(long$part, levels = c("Added by subnational governments", "National government"))
  b <- function(x) ifelse(x >= 1, sprintf("$%.1fbn", x), sprintf("$%.2fbn", x))
  lab <- data.frame(country = factor(lev, levels = lev), x = mf$total,
                    text = ifelse(mf$total < 0.005, " none recorded",
                           ifelse(mf$sub_add > 0.005, sprintf(" %s (national %s%s)", b(mf$total), b(mf$mid_usd_bn), ifelse(mf$partial, "; states partial", "")),
                                  paste0(" ", b(mf$total)))))
  ggplot2::ggplot(long, ggplot2::aes(v, country, fill = part)) +
    ggplot2::geom_col(width = 0.68) +
    ggplot2::geom_text(data = lab, ggplot2::aes(x, country, label = text), inherit.aes = FALSE, hjust = 0,
                       size = acp_pt(8), colour = ink[["primary"]], family = family) +
    ggplot2::scale_fill_manual(values = c("National government" = "#f58229", "Added by subnational governments" = "#fbc79a"),
                               breaks = c("National government", "Added by subnational governments")) +
    ggplot2::scale_x_continuous(labels = function(x) paste0("$", x, "bn"), expand = ggplot2::expansion(mult = c(0, 0.62))) +
    ggplot2::labs(x = "Annual midstream support, USD bn (2024 dollars)", y = NULL) + acp_theme(ink, family = family)
}

# E. Instrument mix of net support (100% bars), grouped by each country's largest instrument.
acp_plot_instrument_mix <- function(mix, ink, family = "") {
  types <- AS_SUPPORT_TYPES[!AS_SUPPORT_TYPES %in% AS_SET_ASIDE_TYPES]
  dom <- do.call(rbind, lapply(split(mix, mix$country), function(x) x[which.max(x$share), c("country", "type", "share")]))
  dom$rank <- match(dom$type, types)
  lev <- dom$country[order(-dom$rank, dom$share)]
  mix$country <- factor(mix$country, levels = lev); mix$type <- factor(mix$type, levels = rev(types))
  mix$lab <- ifelse(mix$share >= 0.14, sprintf("%.0f%%", 100 * mix$share), "")
  ggplot2::ggplot(mix, ggplot2::aes(share, country, fill = type)) +
    ggplot2::geom_col(width = 0.7, colour = ink[["surface"]], linewidth = 0.25) +
    ggplot2::geom_text(ggplot2::aes(label = lab), position = ggplot2::position_stack(vjust = 0.5), size = acp_pt(7.2),
                       colour = "#ffffff", family = family) +
    ggplot2::scale_fill_manual(values = ACP_TYPE_COL, breaks = types) +
    ggplot2::scale_x_continuous(labels = function(x) paste0(100 * x, "%"), breaks = seq(0, 1, 0.25), expand = c(0, 0)) +
    ggplot2::guides(fill = ggplot2::guide_legend(nrow = 2, byrow = TRUE)) +
    ggplot2::labs(x = "Share of each country's net support", y = NULL) + acp_theme(ink, family = family)
}

# F. Gross support split into net, non-EV transport and fossil producer support, for countries with a material set-aside.
acp_plot_set_aside <- function(cs, ink, family = "", min_share = 0.05, net_col = "#1889b0") {
  x <- cs[!cs$sub & cs$set_aside_share >= min_share, ]; x <- x[order(x$gross_pct), ]
  long <- rbind(data.frame(country = x$country, part = "Net (counted)", v = x$net_pct),
                data.frame(country = x$country, part = "Non-EV vehicles and transport", v = x$transport_pct),
                data.frame(country = x$country, part = "Fossil fuel producer support", v = x$fossil_pct))
  long$country <- factor(long$country, levels = x$country)
  long$part <- factor(long$part, levels = rev(c("Net (counted)", "Non-EV vehicles and transport", "Fossil fuel producer support")))
  lab <- data.frame(country = factor(x$country, levels = x$country), x = x$gross_pct,
                    text = sprintf(" %.2f%% gross, %.0f%% set aside", x$gross_pct, 100 * x$set_aside_share))
  ggplot2::ggplot(long, ggplot2::aes(v, country, fill = part)) +
    ggplot2::geom_col(width = 0.66) +
    ggplot2::geom_text(data = lab, ggplot2::aes(x, country, label = text), inherit.aes = FALSE, hjust = 0, size = acp_pt(8),
                       colour = ink[["primary"]], family = family) +
    ggplot2::scale_fill_manual(values = c("Net (counted)" = net_col, ACP_TYPE_COL[AS_SET_ASIDE_TYPES]),
                               breaks = c("Net (counted)", "Fossil fuel producer support", "Non-EV vehicles and transport")) +
    ggplot2::scale_x_continuous(labels = acp_pct_lab, expand = ggplot2::expansion(mult = c(0, 0.55))) +
    ggplot2::labs(x = "Annual support, share of GDP", y = NULL) + acp_theme(ink, family = family)
}

# G. National versus national-plus-subnational net support (dumbbell); partial subnational ledgers drawn hollow.
acp_subnational_frame <- function(cs) {
  sb <- cs[cs$sub, ]
  data.frame(country = sb$parent, partial = sb$partial, national = cs$net_pct[match(sb$parent, cs$country)],
             with_sub = sb$net_pct, stringsAsFactors = FALSE)
}
acp_plot_subnational <- function(sf, ink, family = "", nat_col = "#9ca3af", sub_col = "#f58229") {
  sf$uplift <- sf$with_sub / sf$national - 1
  sf <- sf[order(sf$uplift), ]
  sf$label <- paste0(sf$country, ifelse(sf$partial, " (partial)", ""))
  sf$label <- factor(sf$label, levels = sf$label)
  ggplot2::ggplot(sf, ggplot2::aes(y = label)) +
    ggplot2::geom_segment(ggplot2::aes(x = national, xend = with_sub, yend = label), colour = ink[["hairline"]], linewidth = 1.6) +
    ggplot2::geom_point(ggplot2::aes(x = national, colour = "National government"), size = 3.2) +
    ggplot2::geom_point(ggplot2::aes(x = with_sub, colour = "Including subnational governments", shape = partial), size = 3.4, stroke = 1.2,
                        fill = sub_col) +
    ggplot2::geom_text(ggplot2::aes(x = with_sub, label = sprintf("   +%.0f%%  (%.3f%% → %.3f%%)", 100 * uplift, national, with_sub)),
                       hjust = 0, size = acp_pt(8), colour = ink[["primary"]], family = family) +
    ggplot2::scale_colour_manual(values = c("National government" = nat_col, "Including subnational governments" = sub_col),
                                 breaks = c("National government", "Including subnational governments")) +
    ggplot2::scale_shape_manual(values = c(`FALSE` = 21, `TRUE` = 1), guide = "none") +
    ggplot2::scale_x_continuous(labels = acp_pct_lab, limits = c(0, NA), expand = ggplot2::expansion(mult = c(0, 0.6))) +
    ggplot2::labs(x = "Annual net support, share of GDP", y = NULL) + acp_theme(ink, family = family)
}
