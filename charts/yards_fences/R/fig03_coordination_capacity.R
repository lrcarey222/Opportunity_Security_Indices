# Figure 3: allied cooperation versus new productive capacity (pure functions, no IO).
#
# Reads the AIB stress test (allied_trade_stress_test.csv, docs/aib_methodology.md section 5) as passed in by
# scripts/03_coordination_capacity_gap.R. No new metric is defined here: every number is an AIB column or a difference
# of two AIB coverage states (A static, B existing-network adaptation, C optimized partnerships):
#   retained            = static_coverage                         (A: non-Chinese supply that continues, nothing adapts)
#   existing_expand     = existing_coverage - static_coverage     (B - A: observed 2024 relationships grow, at most 2x)
#   new_relationships   = coordination_dividend                   (C - B: new or expanded relationships; AIB definition)
#   residual_gap        = residual_gap                            (1 - C)
# Outcome groups use the AIB's own classification thresholds (config/aib.yml `classification`): low exposure below
# `low_exposure`; a capacity limit where the residual gap is at least `build_gap`; otherwise trade reallocation closes it.

# Short display names for the nodes used in the figure (presentation only; default = the AIB sub_sector label).
FIG03_NODE_LABEL <- c(
  "uranium-conversion-and-enrichment" = "Uranium conversion & enrichment",
  "transformers" = "Transformers",
  "overhead-conductors" = "Overhead conductors",
  "wind-towers" = "Wind towers",
  "grain-oriented-electrical-steel-goes" = "Grain-oriented electrical steel",
  "rare-earth-oxides-and-compounds" = "Rare-earth oxides & compounds",
  "rare-earth-permanent-magnets" = "Rare-earth permanent magnets",
  "synthetic-graphite-anode-grade" = "Anode-grade synthetic graphite",
  "li-ion-cells-and-packs" = "Li-ion cells & packs",
  "pv-modules-and-generators" = "Solar PV modules",
  "wafers" = "Wafers (solar and semiconductor)",
  "cathode-materials-and-precursors" = "Cathode materials & precursors",
  "cobalt-intermediates-and-chemicals" = "Cobalt intermediates & chemicals",
  "lithium-minerals" = "Lithium minerals",
  "lithium-chemicals" = "Lithium chemicals",
  "natural-graphite" = "Natural graphite",
  "solar-cells" = "Solar cells",
  "polysilicon" = "Polysilicon",
  "rare-earth-metals" = "Rare-earth metals",
  "wind-turbine-generating-sets" = "Wind turbine generating sets",
  "wind-blades-and-hubs" = "Wind blades & hubs",
  "electric-and-plug-in-cars" = "Electric & plug-in cars",
  "nickel-intermediates-and-chemicals" = "Nickel intermediates & chemicals",
  "pgms-iridium-ruthenium" = "PGMs (iridium, ruthenium)")

fig03_label <- function(node_id, sub_sector) {
  out <- unname(FIG03_NODE_LABEL[node_id]); out[is.na(out)] <- sub_sector[is.na(out)]; out
}

# Filter the stress test to one scenario cell (headline by default) at node (sub-sector) level.
fig03_scenario <- function(stress, shock_id = "china_100", semantics = "hold", scenario = "reallocation",
                           constraint = "production_constrained", level = "subsector") {
  s <- stress[stress$level == level & stress$shock_id == shock_id & stress$shock_semantics == semantics &
                stress$scenario == scenario & stress$supply_constraint == constraint, , drop = FALSE]
  if (anyDuplicated(s$node_id)) stop("fig03_scenario: more than one row per node; add target_iso to the filter")
  s
}

# Outcome group by the AIB classification thresholds.
FIG03_GROUPS <- c(low = "Little exposure to China", trade = "Coordination: reallocation closes all or most of the gap",
                  capacity = "Capacity: a gap of 10% or more remains")
fig03_group <- function(exposure, gap, low_exposure, build_gap) {
  ifelse(is.na(exposure) | is.na(gap), NA_character_,
         ifelse(exposure < low_exposure, "low", ifelse(gap >= build_gap, "capacity", "trade")))
}

# Chart A data: one row per node x segment, plus the node-level columns.
fig03a_data <- function(s, nodes, low_exposure, build_gap, explorer = NULL) {
  x <- s[match(nodes, s$node_id), , drop = FALSE]
  if (any(is.na(x$node_id))) stop("fig03a_data: nodes missing from the stress test: ", paste(nodes[is.na(x$node_id)], collapse = ", "))
  x$label <- fig03_label(x$node_id, x$sub_sector)
  x$existing_expand <- x$existing_coverage - x$static_coverage
  x$group <- fig03_group(x$shock_exposure, x$residual_gap, low_exposure, build_gap)
  # Check the four segments add to 1 (AIB identity: static + (B - A) + (C - B) + gap = 1).
  tot <- x$static_coverage + x$existing_expand + x$coordination_dividend + x$residual_gap
  if (any(abs(tot - 1) > 1e-6)) stop("fig03a_data: segments do not sum to 1 for ", paste(x$node_id[abs(tot - 1) > 1e-6], collapse = ", "))
  node <- data.frame(node_id = x$node_id, label = x$label, technology = x$tech, stage = x$supply_chain,
                     group = x$group, group_label = unname(FIG03_GROUPS[x$group]),
                     shock_exposure = x$shock_exposure, static_coverage = x$static_coverage,
                     existing_coverage = x$existing_coverage, optimized_coverage = x$optimized_coverage,
                     existing_expand = x$existing_expand, coordination_dividend = x$coordination_dividend,
                     residual_gap = x$residual_gap, residual_gap_usd = x$residual_gap_usd, demand_usd = x$demand_usd,
                     optimized_diversion = x$optimized_diversion,
                     physically_constrained = x$physically_constrained, data_quality = x$data_quality,
                     baseline_largest_supplier = x$baseline_largest_supplier, stringsAsFactors = FALSE)
  if (!is.null(explorer)) {
    e <- explorer[match(nodes, explorer$node_id), , drop = FALSE]
    node$explorer_shock_exposure <- e$shock_exposure
    node$explorer_static_coverage <- e$static_coverage
    node$explorer_optimized_coverage <- e$optimized_coverage
    node$explorer_residual_gap <- e$residual_gap
    node$explorer_group <- fig03_group(e$shock_exposure, e$residual_gap, low_exposure, build_gap)
  }
  # order: groups low -> trade -> capacity, within group by residual gap
  node <- node[order(match(node$group, names(FIG03_GROUPS)), node$residual_gap, -node$static_coverage), ]
  node$order <- seq_len(nrow(node))
  node
}

FIG03_SEG <- c(retained = "Still supplied by others", existing = "Existing partners ship more",
               new = "New relationships", gap = "Remaining gap")

fig03a_long <- function(node) {
  segs <- list(retained = node$static_coverage, existing = node$existing_expand, new = node$coordination_dividend,
               gap = node$residual_gap)
  out <- do.call(rbind, lapply(names(segs), function(k) data.frame(node_id = node$node_id, label = node$label,
    group = node$group, order = node$order, segment = k, value = segs[[k]], stringsAsFactors = FALSE)))
  out$segment <- factor(out$segment, levels = rev(names(FIG03_SEG)))
  out <- out[order(out$order, -as.integer(out$segment)), ]
  # cumulative positions (left to right: retained, existing, new, gap)
  out$xmax <- stats::ave(out$value, out$node_id, FUN = cumsum)
  out$xmin <- out$xmax - out$value
  out
}

fig03_seg_cols <- function() {
  c(retained = if (YF_GROUND == "white") "#c9ced6" else "#4a6179",
    existing = YF_COL[["blue"]],
    new = YF_COL[["dark_blue"]],
    gap = YF_COL[["accent"]])
}

# Chart A: stacked horizontal bars with an in-panel header row per outcome group and two value columns on the right
# (points recovered by reallocation, remaining gap).
fig03a_layout <- function(node) {
  rows <- list(); y <- 0
  for (g in names(FIG03_GROUPS)) {
    nd <- node[node$group == g, , drop = FALSE]
    if (!nrow(nd)) next
    y <- y + 1; rows[[length(rows) + 1]] <- data.frame(kind = "header", group = g, node_id = NA, label = FIG03_GROUPS[[g]], pos = y)
    for (i in seq_len(nrow(nd))) { y <- y + 1
      rows[[length(rows) + 1]] <- data.frame(kind = "node", group = g, node_id = nd$node_id[i], label = nd$label[i], pos = y) }
    y <- y + 0.35
  }
  lay <- do.call(rbind, rows); lay$y <- max(lay$pos) + 1 - lay$pos; lay
}

fig03a_plot <- function(node, family = "", col_x = c(1.085, 1.225)) {
  lay <- fig03a_layout(node)
  nl <- lay[lay$kind == "node", ]
  node$y <- nl$y[match(node$node_id, nl$node_id)]
  long <- fig03a_long(node); long$y <- node$y[match(long$node_id, node$node_id)]
  cols <- fig03_seg_cols()
  node$rec <- node$existing_expand + node$coordination_dividend
  pct <- function(v) ifelse(v < 0.005, "0%", yf_pct(v))
  hd <- lay[lay$kind == "header", ]
  top <- max(lay$y) + 0.75
  sz <- yf_pt(7.6)
  ggplot2::ggplot(long) +
    ggplot2::geom_rect(ggplot2::aes(xmin = xmin, xmax = xmax, ymin = y - 0.34, ymax = y + 0.34, fill = segment),
                       colour = NA) +
    ggplot2::geom_text(data = node, ggplot2::aes(x = 0.012, y = y, label = yf_pct(static_coverage)), hjust = 0,
                       family = family, size = sz, colour = if (YF_GROUND == "white") YF_INK[["primary"]] else "#ffffff") +
    ggplot2::geom_text(data = hd, ggplot2::aes(x = 0, y = y - 0.05, label = label), hjust = 0, vjust = 0.5, family = family,
                       fontface = "bold", size = yf_pt(8.4), colour = YF_INK[["primary"]]) +
    ggplot2::geom_text(data = node, ggplot2::aes(x = col_x[1], y = y, label = ifelse(rec < 0.005, "0", paste0("+", round(100 * rec)))),
                       family = family, size = sz, colour = YF_COL[["blue"]], fontface = "bold") +
    ggplot2::geom_text(data = node, ggplot2::aes(x = col_x[2], y = y, label = pct(residual_gap)),
                       family = family, size = sz, fontface = "bold",
                       colour = ifelse(node$residual_gap >= 0.005, YF_COL[["accent"]], YF_INK[["muted"]])) +
    ggplot2::annotate("text", x = col_x, y = top, label = c("Recovered\n(points)", "Gap\nleft"), family = family,
                      size = yf_pt(7.2), colour = YF_INK[["secondary"]], lineheight = 0.9, vjust = 0) +
    ggplot2::scale_y_continuous(breaks = nl$y, labels = nl$label, limits = c(0.5, top + 0.9), expand = c(0, 0)) +
    ggplot2::scale_x_continuous(labels = function(v) paste0(round(100 * v), "%"), breaks = seq(0, 1, 0.25),
                                limits = c(0, 1.31), expand = c(0, 0)) +
    ggplot2::scale_fill_manual(values = cols, breaks = names(FIG03_SEG), labels = FIG03_SEG) +
    ggplot2::guides(fill = ggplot2::guide_legend(nrow = 2, byrow = TRUE)) +
    ggplot2::coord_cartesian(clip = "off") +
    yf_theme(family = family, grid = "none") +
    ggplot2::theme(axis.text.y = ggplot2::element_text(hjust = 1, size = 8.4, colour = YF_INK[["primary"]]),
                   axis.text.x = ggplot2::element_text(size = 7.6),
                   legend.key.size = grid::unit(0.75, "lines"), legend.text = ggplot2::element_text(size = 8),
                   plot.margin = ggplot2::margin(4, 6, 2, 4)) +
    ggplot2::labs(x = NULL, y = NULL)
}

# Chart B data: physically constrained nodes, trade-only vs production-constrained optimized coverage.
fig03b_data <- function(pc, to, low_exposure) {
  ids <- pc$node_id[isTRUE_vec(pc$physically_constrained)]
  a <- pc[match(ids, pc$node_id), ]; b <- to[match(ids, to$node_id), ]
  d <- data.frame(node_id = ids, label = fig03_label(ids, a$sub_sector), stage = a$supply_chain,
                  shock_exposure = a$shock_exposure, static_coverage = a$static_coverage,
                  optimized_trade_only = b$optimized_coverage, optimized_production_constrained = a$optimized_coverage,
                  residual_gap_trade_only = b$residual_gap, residual_gap_production_constrained = a$residual_gap,
                  data_quality = a$data_quality, stringsAsFactors = FALSE)
  d$difference <- d$optimized_trade_only - d$optimized_production_constrained
  d$low_exposure <- d$shock_exposure < low_exposure
  d <- d[order(-d$difference, d$optimized_production_constrained), ]
  d$order <- seq_len(nrow(d))
  d
}
isTRUE_vec <- function(x) !is.na(x) & (x %in% c(TRUE, "TRUE", "true"))

fig03b_plot <- function(d, family = "", n_label = 10) {
  lab_y <- rev(d$label)
  d$y <- match(d$label, lab_y)
  cols <- fig03_seg_cols()
  pts <- rbind(
    data.frame(y = d$y, x = d$static_coverage, k = "static"),
    data.frame(y = d$y, x = d$optimized_trade_only, k = "trade"),
    data.frame(y = d$y, x = d$optimized_production_constrained, k = "prod"))
  pts$k <- factor(pts$k, levels = c("static", "trade", "prod"))
  keys <- c(static = "No adaptation", trade = "Reallocated: trade data only",
            prod = "Reallocated: production data applied")
  top <- d[seq_len(min(n_label, sum(d$difference >= 0.03))), ]
  ggplot2::ggplot() +
    ggplot2::geom_segment(data = d, ggplot2::aes(x = static_coverage, xend = pmax(optimized_trade_only, optimized_production_constrained),
                                                 y = y, yend = y), colour = YF_INK[["hairline"]], linewidth = 0.6) +
    ggplot2::geom_segment(data = d[d$difference > 0.005, ], ggplot2::aes(x = optimized_production_constrained,
                          xend = optimized_trade_only, y = y, yend = y), colour = YF_COL[["accent"]], linewidth = 1.6, alpha = 0.55) +
    ggplot2::geom_point(data = pts, ggplot2::aes(x = x, y = y, shape = k, fill = k, colour = k), size = 2.1, stroke = 0.7) +
    ggplot2::geom_text(data = top, ggplot2::aes(x = optimized_trade_only + 0.015, y = y,
                       label = sprintf("%s pts", round(100 * difference))), hjust = 0, family = family,
                       size = yf_pt(7.2), colour = YF_INK[["secondary"]]) +
    ggplot2::scale_shape_manual(values = c(static = 21, trade = 21, prod = 21), labels = keys, name = NULL) +
    ggplot2::scale_fill_manual(values = c(static = cols[["retained"]], trade = YF_INK[["surface"]], prod = YF_COL[["dark_blue"]]),
                               labels = keys, name = NULL) +
    ggplot2::scale_colour_manual(values = c(static = if (YF_GROUND == "white") "#9ca3af" else "#7d8b99",
                                            trade = YF_COL[["dark_blue"]], prod = YF_COL[["dark_blue"]]), labels = keys, name = NULL) +
    ggplot2::scale_y_continuous(breaks = seq_along(lab_y), labels = lab_y, expand = ggplot2::expansion(add = 0.6)) +
    ggplot2::scale_x_continuous(labels = function(v) paste0(round(100 * v), "%"), breaks = seq(0.25, 1, 0.25),
                                limits = c(0.25, 1.09), expand = c(0, 0)) +
    yf_theme(family = family, grid = "x") +
    ggplot2::guides(shape = ggplot2::guide_legend(nrow = 1), fill = ggplot2::guide_legend(nrow = 1),
                    colour = ggplot2::guide_legend(nrow = 1)) +
    ggplot2::theme(axis.text.y = ggplot2::element_text(size = 8.2, colour = YF_INK[["primary"]], hjust = 1),
                   axis.text.x = ggplot2::element_text(size = 7.6), legend.text = ggplot2::element_text(size = 7.8)) +
    ggplot2::labs(x = NULL, y = NULL)
}
