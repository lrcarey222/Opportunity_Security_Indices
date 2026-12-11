# Chart family 4: chart builders (pure: data in, ggplot out). All colours come from YIR_INK / YIR_COL / YIR_COUNTRY,
# which scripts set per ground before calling (see scripts/lib_render.R).

coop_group_cols <- function() stats::setNames(unname(YIR_COL[COOP_INSTR_GROUP_ROLE]), names(COOP_INSTR_GROUP_ROLE))
coop_status_cols <- function() stats::setNames(unname(YIR_COL[names(COOP_STATUS)]), names(COOP_STATUS))
COOP_STATUS_LTY <- c(announced = "11", negotiation = "11", signed = "42", implementation = "solid", operational = "solid")
COOP_KEY_ACTORS <- c("USA", "CHN", "EU", "JPN", "KOR", "IND", "AUS", "CAN", "GBR")

# Node fill: shared country colours for the key actors, grey for everyone else, "missing" for agreement nodes.
coop_node_fill <- function(id) ifelse(id %in% COOP_KEY_ACTORS, yir_country_col(id), YIR_COUNTRY[["Other"]])

# Network plot. nodes: id, type, label, mva_usd, x, y; segs: list(pairs, spokes) from coop_edge_segments().
# label_ids: actor ids to label; ag_labels: show agreement-node labels; map: optional polygon data (long, lat, group).
coop_net_plot <- function(nodes, segs, family = "", label_ids = NULL, ag_labels = TRUE, map = NULL, size_max = 16,
                          edge_max = 2.6, label_size = 7.2, ag_label_size = 6.4, legend = TRUE, repel = TRUE,
                          mva_breaks = c(1e11, 1e12, 4e12), xlim = NULL, ylim = NULL, spoke_alpha = 0.55) {
  gc <- coop_group_cols(); act <- nodes[nodes$type != "agreement", ]; ag <- nodes[nodes$type == "agreement", ]
  act$has_mva <- !is.na(act$mva_usd)
  act$fill <- coop_node_fill(act$id)
  p <- ggplot2::ggplot()
  if (!is.null(map)) p <- p + ggplot2::geom_polygon(data = map, ggplot2::aes(long, lat, group = group),
                                                    fill = YIR_INK[["faint"]], colour = YIR_INK[["grid"]], linewidth = 0.15)
  sp <- segs$spokes
  if (!is.null(sp) && nrow(sp)) p <- p + ggplot2::geom_segment(data = sp, ggplot2::aes(x, y, xend = xend, yend = yend,
      colour = group, linetype = status), linewidth = 0.3, alpha = spoke_alpha, show.legend = FALSE)
  # Zero-alpha key layer so every instrument group gets a legend key even when no drawn edge uses it.
  key <- data.frame(group = names(gc), x = act$x[1], y = act$y[1])
  p <- p + ggplot2::geom_segment(data = key, ggplot2::aes(x, y, xend = x, yend = y, colour = group), alpha = 0, linewidth = 0.1)
  pe <- segs$pairs
  if (!is.null(pe) && nrow(pe)) {
    p <- p + ggplot2::geom_segment(data = pe, ggplot2::aes(x, y, xend = xend, yend = yend, colour = group, linetype = status,
                                                           linewidth = n), lineend = "round", alpha = 0.9)
    op <- pe[pe$status == "operational", ]
    if (nrow(op)) p <- p + ggplot2::geom_point(data = op, ggplot2::aes((x + xend) / 2, (y + yend) / 2), shape = 23, size = 1.9,
                                               fill = YIR_COL[["operational"]], colour = YIR_INK[["surface"]], stroke = 0.3)
  }
  if (nrow(ag)) {
    ag$group <- sp$group[match(ag$id, sp$from)]; ag$status <- sp$status[match(ag$id, sp$from)]
    p <- p + ggplot2::geom_point(data = ag, ggplot2::aes(x, y, fill = group), shape = 22, size = 2.6, colour = YIR_INK[["surface"]],
                                 stroke = 0.4, show.legend = FALSE)
  }
  p <- p +
    ggplot2::geom_point(data = act[!act$has_mva, ], ggplot2::aes(x, y), shape = 21, size = 1.6, fill = YIR_COL[["missing"]],
                        colour = YIR_COL[["missing_line"]], stroke = 0.4) +
    ggplot2::geom_point(data = act[act$has_mva, ], ggplot2::aes(x, y, size = mva_usd), shape = 21, fill = act$fill[act$has_mva],
                        colour = YIR_INK[["surface"]], stroke = 0.5, alpha = 0.95) +
    ggplot2::scale_size_area(max_size = size_max, breaks = mva_breaks, labels = function(b) paste0(yir_usd(b), " MVA"),
                             name = NULL, limits = c(0, max(act$mva_usd, na.rm = TRUE))) +
    ggplot2::scale_colour_manual(values = gc, labels = COOP_INSTR_GROUP_LABEL, breaks = names(gc), limits = names(gc), name = NULL) +
    ggplot2::scale_fill_manual(values = gc, guide = "none") +
    ggplot2::scale_linetype_manual(values = COOP_STATUS_LTY, breaks = c("announced", "signed", "implementation"),
                                   labels = c("Announced / negotiating", "Signed or concluded", "Implementing (diamond = financed or built)"),
                                   name = NULL, drop = FALSE) +
    ggplot2::scale_linewidth(range = c(0.35, edge_max), breaks = function(l) unique(pmax(1, round(seq(l[1], l[2], length.out = 3)))),
                             name = NULL, labels = function(b) paste(b, ifelse(b == 1, "agreement", "agreements"))) +
    ggplot2::coord_equal(xlim = xlim, ylim = ylim, clip = "off") +
    yir_theme(family = family, grid = "none") +
    ggplot2::theme(axis.text = ggplot2::element_blank(), axis.title = ggplot2::element_blank(),
                   legend.box = "vertical", legend.spacing.y = ggplot2::unit(0, "pt"),
                   legend.text = ggplot2::element_text(size = 7.3)) +
    ggplot2::guides(colour = ggplot2::guide_legend(order = 1, nrow = 2, override.aes = list(linewidth = 1.4, linetype = "solid", colour = unname(gc), alpha = 1)),
                    linetype = ggplot2::guide_legend(order = 2, nrow = 1, override.aes = list(linewidth = 0.6, colour = YIR_INK[["secondary"]])),
                    size = ggplot2::guide_legend(order = 3, nrow = 1, override.aes = list(fill = YIR_INK[["muted"]])),
                    linewidth = "none")
  if (!legend) p <- p + ggplot2::theme(legend.position = "none")
  lab <- act[if (is.null(label_ids)) rep(TRUE, nrow(act)) else act$id %in% label_ids, ]
  if (nrow(lab)) {
    if (repel) p <- p + ggrepel::geom_text_repel(data = lab, ggplot2::aes(x, y, label = label), family = family, size = yir_pt(label_size),
      colour = YIR_INK[["primary"]], fontface = "bold", bg.colour = YIR_INK[["surface"]], bg.r = 0.12, point.padding = 0.4,
      box.padding = 0.25, min.segment.length = 0.3, segment.colour = YIR_INK[["muted"]], segment.size = 0.2, seed = 4, max.overlaps = 50)
    else p <- p + ggplot2::geom_text(data = lab, ggplot2::aes(x, y, label = label), family = family, size = yir_pt(label_size),
      colour = YIR_INK[["primary"]], fontface = "bold", vjust = -1.1)
  }
  if (ag_labels && nrow(ag)) p <- p + ggrepel::geom_text_repel(data = ag, ggplot2::aes(x, y, label = label), family = family,
      size = yir_pt(ag_label_size), colour = YIR_INK[["secondary"]], fontface = "italic", bg.colour = YIR_INK[["surface"]], bg.r = 0.12,
      box.padding = 0.3, point.padding = 0.3, min.segment.length = 0.2, segment.colour = YIR_INK[["muted"]], segment.size = 0.2,
      seed = 7, max.overlaps = 50)
  p
}

# Country x country matrix (4C). cells: a, z, n, group, status; plc: a, n_plurilateral; actors: display order.
coop_matrix_plot <- function(cells, plc, actors, names_map, family = "", max_n = NULL, show_plurilateral = TRUE) {
  lab <- function(x) ifelse(is.na(names_map[x]), x, names_map[x])
  cells <- cells[cells$a %in% actors & cells$z %in% actors, ]
  cells$a <- factor(cells$a, rev(actors)); cells$z <- factor(cells$z, actors)
  glyph <- c(trade = "T", investment = "I", finance = "F", offtake = "O", security = "S", dialogue = "D")
  cells$txt <- paste0(cells$n, glyph[cells$group])
  mx <- if (is.null(max_n)) max(cells$n) else max_n
  full <- expand.grid(a = factor(rev(actors), rev(actors)), z = factor(actors, actors))
  full <- full[as.integer(full$a) != (length(actors) + 1 - as.integer(full$z)), ]
  p <- ggplot2::ggplot() +
    ggplot2::geom_tile(data = full, ggplot2::aes(z, a), fill = NA, colour = YIR_INK[["grid"]], linewidth = 0.2) +
    ggplot2::geom_tile(data = cells, ggplot2::aes(z, a, fill = n), colour = YIR_INK[["surface"]], linewidth = 0.6) +
    ggplot2::geom_text(data = cells, ggplot2::aes(z, a, label = txt, colour = n > mx * 0.55), family = family, size = yir_pt(6.6),
                       show.legend = FALSE) +
    ggplot2::scale_colour_manual(values = c(`FALSE` = YIR_INK[["primary"]], `TRUE` = if (YIR_GROUND == "white") "#ffffff" else "#001f3e")) +
    ggplot2::scale_fill_gradientn(colours = YIR_SEQ[2:6], limits = c(1, mx), breaks = unique(c(1, ceiling(mx / 2), mx)),
                                  name = "Bilateral agreements", oob = scales::squish) +
    ggplot2::scale_x_discrete(labels = lab, position = "top", drop = FALSE) +
    ggplot2::scale_y_discrete(labels = lab, drop = FALSE) +
    yir_theme(family = family, grid = "none") +
    ggplot2::theme(axis.title = ggplot2::element_blank(), axis.text.x.top = ggplot2::element_text(angle = 50, hjust = 0, vjust = 0, size = 7.4),
                   axis.text.y = ggplot2::element_text(size = 7.4), legend.position = "bottom",
                   legend.title = ggplot2::element_text(size = 7.4, colour = YIR_INK[["secondary"]]),
                   legend.key.width = ggplot2::unit(1.6, "lines"), legend.key.height = ggplot2::unit(0.5, "lines"))
  if (show_plurilateral && nrow(plc)) {
    pl <- plc[plc$a %in% actors, ]; pl$a <- factor(pl$a, rev(actors))
    xpos <- length(actors) + 1.2
    p <- p + ggplot2::geom_point(data = pl, ggplot2::aes(x = xpos, y = a, size = n_plurilateral), shape = 22,
                                 fill = YIR_COL[["missing"]], colour = YIR_INK[["muted"]], stroke = 0.3) +
      ggplot2::geom_text(data = pl, ggplot2::aes(x = xpos + 0.55, y = a, label = n_plurilateral), family = family, size = yir_pt(6.6),
                         hjust = 0, colour = YIR_INK[["secondary"]]) +
      ggplot2::annotate("text", x = xpos, y = length(actors) + 0.9, label = "Clubs", family = family, size = yir_pt(7.2),
                        colour = YIR_INK[["secondary"]], fontface = "bold", vjust = 0) +
      ggplot2::scale_size_area(max_size = 4, guide = "none") +
      ggplot2::coord_cartesian(xlim = c(0.5, xpos + 0.9), clip = "off")
  }
  p
}

# Announcement-to-delivery ladder (4D primary). lad: label, stage, amount_usd, kind; log10 x axis.
coop_ladder_plot <- function(lad, family = "", label_size = 6.8) {
  st <- names(COOP_FINANCE_STAGES)[1:3]
  scol <- c(headline = YIR_COL[["announced"]], allocated = YIR_COL[["signed"]], committed = YIR_COL[["operational"]])
  lad$stage <- factor(lad$stage, st)
  lad$label <- factor(lad$label, rev(unique(lad$label)))
  rng <- stats::aggregate(amount_usd ~ label, lad, function(v) c(min(v), max(v)))
  rng <- data.frame(label = rng$label, lo = rng$amount_usd[, 1], hi = rng$amount_usd[, 2])
  # Labels of two stages less than 2.5x apart on the same row would overprint: push them apart horizontally.
  lad$hj <- 0.5
  for (l in unique(lad$label)) {
    i <- which(lad$label == l); i <- i[order(lad$amount_usd[i])]
    for (k in seq_along(i)[-1]) if (lad$amount_usd[i[k]] / lad$amount_usd[i[k - 1]] < 2.5) {
      lad$hj[i[k - 1]] <- 1.05; lad$hj[i[k]] <- -0.05
    }
  }
  ggplot2::ggplot(lad, ggplot2::aes(amount_usd, label)) +
    ggplot2::geom_segment(data = rng, ggplot2::aes(x = lo, xend = hi, y = label, yend = label), colour = YIR_INK[["hairline"]],
                          linewidth = 1.1, inherit.aes = FALSE) +
    ggplot2::geom_point(ggplot2::aes(fill = stage, shape = stage), size = 3.1, colour = YIR_INK[["primary"]], stroke = 0.35) +
    ggplot2::geom_text(ggplot2::aes(label = yir_usd(amount_usd, 1), colour = stage, hjust = hj), family = family,
                       size = yir_pt(label_size), vjust = -1.05, show.legend = FALSE) +
    ggplot2::scale_fill_manual(values = scol, labels = COOP_FINANCE_STAGES[st], name = NULL, drop = FALSE) +
    ggplot2::scale_colour_manual(values = c(headline = YIR_INK[["muted"]], allocated = YIR_INK[["secondary"]], committed = YIR_INK[["primary"]])) +
    ggplot2::scale_shape_manual(values = c(headline = 21, allocated = 21, committed = 23), labels = COOP_FINANCE_STAGES[st], name = NULL, drop = FALSE) +
    ggplot2::scale_x_log10(labels = function(x) yir_usd(x), breaks = 10^(7:12), expand = ggplot2::expansion(mult = c(0.06, 0.08))) +
    ggplot2::labs(x = "US dollars (log scale)", y = NULL) +
    yir_theme(family = family, grid = "x") +
    ggplot2::theme(axis.text.y = ggplot2::element_text(size = 7.8, colour = YIR_INK[["primary"]], hjust = 0))
}

# Status stacked bars (4D). d: key, status, n; keys ordered by total; horizontal bars.
coop_status_plot <- function(d, family = "", key_labels = NULL, top = NULL, legend = TRUE, pct = FALSE, wrap = 26) {
  tot <- stats::aggregate(n ~ key, d, sum); tot <- tot[order(-tot$n), ]
  if (!is.null(top)) tot <- utils::head(tot, top)
  d <- d[d$key %in% tot$key, ]
  lab <- if (is.null(key_labels)) tot$key else ifelse(is.na(key_labels[tot$key]), tot$key, key_labels[tot$key])
  d$key <- factor(d$key, rev(tot$key))
  d$status <- factor(d$status, rev(names(COOP_STATUS)))
  sc <- coop_status_cols()
  p <- ggplot2::ggplot(d, ggplot2::aes(n, key, fill = status)) +
    ggplot2::geom_col(width = 0.72, colour = YIR_INK[["surface"]], linewidth = 0.25, position = if (pct) "fill" else "stack") +
    ggplot2::scale_fill_manual(values = sc, breaks = names(COOP_STATUS), labels = COOP_STATUS_SHORT, name = NULL) +
    ggplot2::scale_y_discrete(labels = stats::setNames(vapply(strwrap(lab, wrap, simplify = FALSE), paste, "", collapse = "\n"), rev(rev(tot$key)))) +
    ggplot2::labs(x = if (pct) "Share of agreements" else "Agreements (an agreement counts once per row it touches)", y = NULL) +
    yir_theme(family = family, grid = "x") +
    ggplot2::theme(axis.text.y = ggplot2::element_text(size = 7.6, colour = YIR_INK[["primary"]]), legend.text = ggplot2::element_text(size = 7.2)) +
    ggplot2::guides(fill = ggplot2::guide_legend(nrow = 1))
  if (pct) p <- p + ggplot2::scale_x_continuous(labels = function(x) yir_pct(x), expand = ggplot2::expansion(mult = c(0, 0.02)))
  else p <- p + ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0, 0.04)))
  if (!legend) p <- p + ggplot2::theme(legend.position = "none")
  p
}

# Delivery milestones (4D examples). dl: label, date, milestone_group, amount_usd.
coop_delivery_plot <- function(dl, family = "") {
  mcol <- c(Selected = YIR_COL[["signed"]], `Finance signed` = YIR_COL[["implementation"]], `Construction / FID` = YIR_COL[["operational"]],
            `Trade or other` = YIR_COL[["other"]])
  dl$label <- factor(dl$label, rev(unique(dl$label)))
  ggplot2::ggplot(dl, ggplot2::aes(date, label)) +
    ggplot2::geom_point(ggplot2::aes(fill = milestone_group, size = ifelse(is.na(amount_usd), 2e8, amount_usd)), shape = 21,
                        colour = YIR_INK[["primary"]], stroke = 0.3) +
    ggplot2::geom_text(ggplot2::aes(label = ifelse(is.na(amount_usd), "", yir_usd(amount_usd, 1))), family = family,
                       size = yir_pt(6.4), hjust = -0.35, colour = YIR_INK[["secondary"]]) +
    ggplot2::scale_fill_manual(values = mcol, name = NULL) +
    ggplot2::scale_size_area(max_size = 7, guide = "none") +
    ggplot2::scale_x_date(limits = as.Date(c("2026-01-01", "2026-12-31")), date_breaks = "2 months", date_labels = "%b",
                          expand = ggplot2::expansion(mult = c(0.01, 0.06))) +
    ggplot2::labs(x = "2026", y = NULL) +
    yir_theme(family = family, grid = "x") +
    ggplot2::theme(axis.text.y = ggplot2::element_text(size = 7.2, colour = YIR_INK[["primary"]], hjust = 0)) +
    ggplot2::guides(fill = ggplot2::guide_legend(override.aes = list(size = 3)))
}

# 4E panels. fta: year, n, series. cls: year, arrangement_class, n.
coop_fta_plot <- function(fta, family = "") {
  fta$partial <- fta$year == 2026 & grepl("WTO", fta$series)
  cols <- c(`WTO RTAs entering into force` = YIR_COL[["blue"]], `DESTA trade agreements signed` = YIR_COL[["dark_blue"]])
  f <- fta[fta$series %in% names(cols) & !is.na(fta$n), ]
  ggplot2::ggplot(f, ggplot2::aes(year, n, colour = series)) +
    ggplot2::geom_line(data = f[!(f$year == 2026), ], linewidth = 0.7) +
    ggplot2::geom_line(data = f[f$year >= 2025 & grepl("WTO", f$series), ], linewidth = 0.7, linetype = "22") +
    ggplot2::geom_point(ggplot2::aes(shape = partial), size = 1.8, fill = YIR_INK[["surface"]]) +
    ggplot2::scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 21), guide = "none") +
    ggplot2::scale_colour_manual(values = cols, name = NULL) +
    ggplot2::scale_x_continuous(breaks = seq(2015, 2026, 1), labels = function(x) ifelse(x == 2026, "2026 YTD", substr(x, 3, 4))) +
    ggplot2::scale_y_continuous(limits = c(0, NA), expand = ggplot2::expansion(mult = c(0, 0.08))) +
    ggplot2::labs(x = NULL, y = "Agreements per year") +
    yir_theme(family = family) + ggplot2::theme(legend.text = ggplot2::element_text(size = 7.2))
}
coop_class_plot <- function(cls, family = "", systematic_from = 2025) {
  keep <- setdiff(names(COOP_CLASS), "conventional_fta")
  cls <- cls[cls$arrangement_class %in% keep, ]
  role <- c(managed_trade = "blue", critical_minerals = "rose", strategic_investment = "accent", sector_compact = "nuclear",
            public_finance_offtake = "green", economic_security = "teal")
  cols <- stats::setNames(unname(YIR_COL[role]), names(role))
  cls$arrangement_class <- factor(cls$arrangement_class, names(role))
  ggplot2::ggplot(cls, ggplot2::aes(factor(year), n, fill = arrangement_class)) +
    ggplot2::annotate("rect", xmin = 0.5, xmax = systematic_from - 2015 + 0.5, ymin = -Inf, ymax = Inf, fill = YIR_INK[["faint"]]) +
    ggplot2::annotate("text", x = 1, y = Inf, label = "Before 2025: NEIS records are a lower bound\n(only EU raw-materials partnerships were collected systematically)",
                      hjust = 0, vjust = 1.3, family = family, size = yir_pt(6.6), colour = YIR_INK[["secondary"]], lineheight = 0.95) +
    ggplot2::geom_col(width = 0.72, colour = YIR_INK[["surface"]], linewidth = 0.2) +
    ggplot2::scale_fill_manual(values = cols, labels = COOP_CLASS[names(role)], name = NULL) +
    ggplot2::scale_x_discrete(labels = function(x) ifelse(x == "2026", "2026 YTD", substr(x, 3, 4))) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.05))) +
    ggplot2::labs(x = NULL, y = "Agreements first announced") +
    yir_theme(family = family) +
    ggplot2::theme(legend.text = ggplot2::element_text(size = 7.2)) + ggplot2::guides(fill = ggplot2::guide_legend(nrow = 3))
}
