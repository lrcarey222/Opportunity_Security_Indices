# Figure 2: concentration is not vulnerability (pure functions, no IO).
#
# Component-level exposure to potentially coercive suppliers against the curated, ordinal consequence of disruption.
# Nothing here computes a new OSI metric:
#   * "Largest potentially coercive supplier's share of world supply" is the OSI posture engine's coercion leg
#     (coercive_top_share, R/strategic_position/supply_structure.R), taken from the USA rows of
#     strategic_posture_layers_tbl.rds where the layer has its own production measure (IEA mineral refining, IEA
#     manufacturing capacity) or a curated override (HALEU).
#   * The trade reading applies the same definition (largest single coercive supplier, coercive set from
#     sp_coercive_pairs() for the United States) to the published Sector bundle's HS6 sub-component exports, 2024
#     (trade.sub_exports, the measure the Yards & Fences tool uses for sub-component scopes).
#   * Consequence, qualification and reconstitution times are the curated ordinal values of
#     data/reference/yards_fences_assessments.csv. They are plotted as ordered categories, never as numbers.
#   * Digitally active control layers get no trade value: they are listed separately.

F02_CONSEQUENCE <- c("severe", "high", "moderate", "low")
F02_CONSEQUENCE_LABEL <- c(severe = "Severe", high = "High", moderate = "Moderate", low = "Low")
F02_TIME_LABEL <- c(lt3m = "<3 mo", m3to12 = "3–12 mo", y1to3 = "1–3 yr", gt3y = ">3 yr",
                    lt6m = "<6 mo", m6to12 = "6–12 mo")
F02_SUBST_LABEL <- c(easy = "easy", moderate = "moderate", hard = "hard", impossible = "none")

# Component -> OSI posture layer (tech, six-stage, layer_id) and the HS6 sub-component of the published Sector bundle
# that isolates it (sector slug + sub_sector). NA trade scope = no HS6 code isolates the component.
f02_component_map <- function() {
  data.frame(
    component_id = c("ree-separation", "ree-magnets", "nuc-haleu", "nuc-leu", "grid-transformers", "bess-cells",
                     "bess-anode", "bess-cathode", "bess-pcs", "grid-cables", "ev-motors", "pv-modules",
                     "pv-cells-wafers", "pv-racking"),
    short = c("Rare-earth separation", "NdFeB permanent magnets", "HALEU enrichment", "LEU enrichment",
              "Large power transformers", "Battery cells", "Graphite anode materials", "Cathode materials",
              "Power conversion (inverters)", "Cables and conductors", "Electric drive units", "Conventional PV modules",
              "PV cells and wafers", "Passive racking and mounting"),
    layer_tech = c("Wind", "Wind", "Nuclear", "Nuclear", "Electric Grid", "Batteries", "Batteries", "Batteries",
                   "Electric Grid", "Electric Grid", "Electric Vehicles", "Solar", "Solar", "Solar"),
    layer_stage = c("Refining", "Components", "Refining", "Refining", "Assembly", "Assembly", "Refining", "Refining",
                    "Assembly", "Assembly", "Components", "Assembly", "Components", "Assembly"),
    trade_slug = c("wind-refining", "wind-components", NA, "nuclear-refining", "electric-grid-assembly",
                   "batteries-assembly", "batteries-refining", "batteries-refining", "electric-grid-assembly",
                   "electric-grid-assembly", "electric-vehicles-components", "solar-assembly", "solar-components",
                   "solar-assembly"),
    trade_sub = c("Rare-Earth Compounds", "Permanent Magnets & Magnet Parts", NA, "Nuclear Fuel Cycle", "Transformers",
                  "Battery Cells", "Anode Materials", "Cathode Materials & Battery Precursors", "Power Converters & Parts",
                  "Grid Cables & Accessories", "Electric Drive Units & Motors", "Solar Modules", "Solar Cells",
                  "Racking, Mounting & Trackers"),
    stringsAsFactors = FALSE)
}

# Curated components left off the exposure axis, and why (reported in the notes and on the matrix).
f02_excluded <- function() {
  data.frame(
    component_id = c("bess-enclosure", "pv-nextgen"),
    reason = c("No HS6 code isolates battery enclosures (the only proxy is generic steel and aluminium structures, HS 7308.90/7610.90, borrowed from solar racking)",
               "No HS6 code or production listing isolates perovskite and tandem cells"),
    stringsAsFactors = FALSE)
}

# Coercive suppliers of `home` from sp_coercive_pairs() output.
f02_coercive_set <- function(pairs, home = "USA") {
  sort(unique(pairs$partner_iso[pairs$reporter_iso == home & pairs$coercive %in% TRUE]))
}

# Largest coercive supplier on one scope from a ranked share table (iso, share; yf_shares() output).
f02_coercive_top <- function(shares, coercive) {
  s <- shares[shares$iso %in% coercive, , drop = FALSE]
  if (!nrow(s)) return(list(iso3 = NA_character_, share = 0, china = sum(shares$share[shares$iso == "CHN"])))
  s <- s[order(-s$share), , drop = FALSE]
  list(iso3 = s$iso[1], share = s$share[1], china = sum(shares$share[shares$iso == "CHN"]))
}

f02_measure_label <- function(m) {
  c(iea_mineral_refining = "IEA refining output", iea_manufacturing_capacity = "IEA manufacturing capacity",
    assessment = "Curated assessment", sub_exports = "World exports (HS6)")[m]
}

# One row per mark: component x measure kind (production | trade | assessment).
#   ass   yards_fences_assessments.csv; lay  USA rows of strategic_posture_layers_tbl; nattr posture_node_attributes
#   ('*' rows); trade data.frame(component_id, trade_iso3, trade_share, trade_china, trade_W, hs6).
f02_marks <- function(ass, lay, nattr, trade, map = f02_component_map()) {
  out <- list()
  for (i in seq_len(nrow(map))) {
    m <- map[i, ]
    L <- lay[lay$tech == m$layer_tech & lay$supply_chain == m$layer_stage & lay$layer_id == m$component_id, , drop = FALSE]
    if (nrow(L) != 1) stop("fig02: expected one USA layer row for ", m$component_id, " (", m$layer_tech, " ", m$layer_stage, ")")
    na <- nattr[nattr$tech == m$layer_tech & nattr$stage == m$layer_stage & nattr$layer_id == m$component_id &
                  nattr$country_iso3 == "*", , drop = FALSE]
    pm <- if (nrow(na)) na$primary_measure[1] else NA_character_
    if (identical(L$supply_basis, "assessment_override")) {
      out[[length(out) + 1]] <- data.frame(component_id = m$component_id, kind = "assessment", measure = "assessment",
                                           share = L$coercive_top_share, supplier = L$coercive_top_iso3,
                                           scope = "HALEU enrichment capacity (curated)", stringsAsFactors = FALSE)
    } else if (L$supply_basis %in% c("mineral", "layer_measure") && pm %in% c("iea_mineral_refining", "iea_manufacturing_capacity")) {
      scope <- if (pm == "iea_mineral_refining") paste0(na$mineral[1], " refining") else "module manufacturing capacity"
      out[[length(out) + 1]] <- data.frame(component_id = m$component_id, kind = "production", measure = pm,
                                           share = L$coercive_top_share, supplier = L$coercive_top_iso3,
                                           scope = scope, stringsAsFactors = FALSE)
    }
    t <- trade[trade$component_id == m$component_id, , drop = FALSE]
    if (nrow(t) == 1 && !is.na(t$trade_share)) {
      out[[length(out) + 1]] <- data.frame(component_id = m$component_id, kind = "trade", measure = "sub_exports",
                                           share = t$trade_share, supplier = t$trade_iso3,
                                           scope = paste0(m$trade_sub, " (HS ", t$hs6, ")"), stringsAsFactors = FALSE)
    }
  }
  marks <- do.call(rbind, out)
  marks$measure_label <- unname(f02_measure_label(marks$measure))
  marks
}

# One row per plotted component: curated attributes, paper yard, OSI (USA) yard and the band used by the matrix.
f02_components <- function(ass, lay, marks, map = f02_component_map()) {
  a <- ass[match(map$component_id, ass$component_id), , drop = FALSE]
  if (anyNA(a$component_id)) stop("fig02: component missing from yards_fences_assessments.csv")
  osi <- vapply(seq_len(nrow(map)), function(i) {
    L <- lay[lay$tech == map$layer_tech[i] & lay$supply_chain == map$layer_stage[i] & lay$layer_id == map$component_id[i], ]
    as.character(L$yard[1])
  }, character(1))
  # The engine's own coercive_top_share for the layer (QC addition: reported alongside, not plotted). For trade-read
  # layers it is the Atlas export share of the layer scope or stage basket, which can differ from the HS6 reading.
  eng <- vapply(seq_len(nrow(map)), function(i) {
    L <- lay[lay$tech == map$layer_tech[i] & lay$supply_chain == map$layer_stage[i] & lay$layer_id == map$component_id[i], ]
    as.numeric(L$coercive_top_share[1])
  }, numeric(1))
  # Band on the measure OSI's own coercion test reads for the layer: production (or the curated override) where the
  # layer has one, else the HS6 trade reading (component-specific; the layer's own fallback is the stage basket).
  prim <- vapply(map$component_id, function(id) {
    mk <- marks[marks$component_id == id, ]
    k <- if (any(mk$kind == "assessment")) "assessment" else if (any(mk$kind == "production")) "production" else "trade"
    k
  }, character(1))
  prim_share <- vapply(seq_along(prim), function(i) marks$share[marks$component_id == map$component_id[i] & marks$kind == prim[i]][1], numeric(1))
  unk <- function(v) { v[is.na(v) | v %in% c("", "Unknown")] <- NA_character_; v }
  pp <- unk(a$paper_placement)
  data.frame(
    component_id = map$component_id, short = map$short, technology = a$technology,
    osi_layer = paste(map$layer_tech, map$layer_stage, sep = " / "),
    consequence = a$consequence, time_horizon = unk(a$time_horizon), substitutability = unk(a$substitutability),
    qualification_time = unk(a$qualification_time), reconstitution_time = unk(a$reconstitution_time),
    paper_yard = ifelse(is.na(pp), "none", pp), osi_yard_usa = ifelse(is.na(osi), "none", osi),
    confidence = a$confidence, primary_kind = unname(prim), primary_share = prim_share,
    band = f02_band(prim_share), engine_coercive_top_share = eng, engine_band = f02_band(eng),
    stringsAsFactors = FALSE)
}

F02_BANDS <- c("lt25", "b25_50", "ge50")
F02_BAND_LABEL <- c(lt25 = "Under 25%", b25_50 = "25% to 50%", ge50 = "50% or more")
# Percent label; one decimal within 1 point of a band edge (25%, 50%) so rounding never puts a value on the wrong side
# of the line it is binned by (e.g. cathode 24.9% sits under 25%, magnet exports 49.7% sit under 50%). QC fix.
f02_pct <- function(s) {
  near <- !is.na(s) & (abs(100 * s - 25) < 1 | abs(100 * s - 50) < 1)
  ifelse(is.na(s), "n/a", ifelse(near, sprintf("%.1f%%", 100 * s), sprintf("%.0f%%", 100 * s)))
}
f02_band <- function(s) ifelse(is.na(s), NA_character_, ifelse(s >= 0.5, "ge50", ifelse(s >= 0.25, "b25_50", "lt25")))

f02_time_text <- function(q, r) {
  lab <- function(v) ifelse(is.na(v), "unknown", unname(F02_TIME_LABEL[v]))
  paste0(lab(q), " / ", lab(r))
}

# Control layers (digitally active) of the curated table, with their OSI (USA) yard.
f02_controls <- function(ass, lay) {
  a <- ass[ass$digitally_active == "yes", , drop = FALSE]
  osi <- vapply(a$component_id, function(id) { y <- lay$yard[lay$layer_id == id]; if (length(y)) as.character(y[1]) else NA_character_ }, character(1))
  short <- c(`bess-control` = "BMS firmware and remote updates",
             `bess-comms` = "Storage gateways and fleet cloud",
             `grid-inverter-firmware` = "Utility-scale inverter firmware",
             `grid-scada` = "Grid control (SCADA, EMS, DERMS)",
             `nuc-reactor-controls` = "Reactor control and safety I&C")
  data.frame(component_id = a$component_id, short = unname(short[a$component_id]), consequence = a$consequence,
             time_horizon = a$time_horizon, remote_control = a$remote_control, separability = a$separability,
             paper_yard = ifelse(a$paper_placement %in% c("", NA), "none", a$paper_placement),
             osi_yard_usa = ifelse(is.na(osi), "none", unname(osi)), confidence = a$confidence, stringsAsFactors = FALSE)
}

# ---- Plot helpers -------------------------------------------------------------------------------------------------
f02_yard_letter <- c(small = "S", medium = "M", large = "L", none = "–", mixed = "X")
f02_yard_col <- function(y) { v <- unname(YF_YARD[y]); v[y == "none"] <- YF_INK[["placeholder"]]; v }
f02_glyph_text <- function(y) ifelse(y %in% c("medium", "none"), "#ffffff", ifelse(y == "large", "#0b2a3c", "#ffffff"))

# Draws S/M/L squares (paper, OSI) at x positions; d has y, paper_yard, osi_yard_usa. Returns ggplot layers.
f02_glyph_layers <- function(d, x_paper, x_osi, w, h, family) {
  g <- rbind(data.frame(x = x_paper, y = d$y, yard = d$paper_yard), data.frame(x = x_osi, y = d$y, yard = d$osi_yard_usa))
  g$fill <- f02_yard_col(g$yard); g$tc <- f02_glyph_text(g$yard)
  g$fill[g$yard == "none"] <- YF_YARD[["none"]]; g$tc[g$yard == "none"] <- YF_INK[["muted"]]
  list(ggplot2::geom_tile(data = g, ggplot2::aes(x, y), width = w, height = h, fill = g$fill, colour = NA, inherit.aes = FALSE),
       ggplot2::geom_text(data = g, ggplot2::aes(x, y, label = f02_yard_letter[yard]), colour = g$tc, size = yf_pt(6.8),
                          family = family, fontface = "bold", inherit.aes = FALSE))
}

# Fig 2A: ordinal consequence groups x coercive share, production vs trade marks, time-to-qualify column, yard glyphs.
f02_plot_dots <- function(comp, marks, family = "") {
  comp$consequence <- factor(comp$consequence, F02_CONSEQUENCE)
  comp <- comp[order(comp$consequence, -comp$primary_share), ]
  # y layout: a header line per consequence group, then its rows
  y <- 0; rows <- list(); heads <- list()
  for (cq in F02_CONSEQUENCE) {
    d <- comp[comp$consequence == cq, , drop = FALSE]
    if (!nrow(d)) next
    y <- y - 1.05; heads[[cq]] <- data.frame(y = y, consequence = cq, top = y + 0.55, bottom = y - nrow(d) - 0.45)
    for (k in seq_len(nrow(d))) { y <- y - 1; d$y[k] <- y }
    y <- y - 0.35
    rows[[cq]] <- d
  }
  rows <- do.call(rbind, rows); heads <- do.call(rbind, heads)
  mk <- merge(marks, rows[, c("component_id", "y", "paper_yard")], by = "component_id")
  mk$col <- f02_yard_col(mk$paper_yard)
  mk$fill <- ifelse(mk$kind == "production", mk$col, YF_INK[["surface"]])
  mk$kind <- factor(mk$kind, c("production", "trade", "assessment"))
  seg <- do.call(rbind, lapply(split(mk, mk$component_id), function(s) if (nrow(s) > 1) data.frame(y = s$y[1], x0 = min(s$share), x1 = max(s$share)) else NULL))
  mk$lab <- f02_pct(mk$share)
  mk$lab_x <- mk$share
  # avoid label overlap on a row: nudge the left label left and the right label right when close
  for (id in unique(mk$component_id)) {
    j <- which(mk$component_id == id)
    if (length(j) == 2 && abs(diff(mk$share[j])) < 0.12) { lo <- j[which.min(mk$share[j])]; hi <- setdiff(j, lo)
      mk$lab_x[lo] <- mk$share[lo] - 0.03; mk$lab_x[hi] <- mk$share[hi] + 0.03 }
  }
  x_lab <- -0.06; x_time <- 1.17; x_p <- 1.42; x_o <- 1.50
  band <- heads; band$fill <- rep(c(YF_INK[["faint"]], NA), length.out = nrow(band))
  ink <- YF_INK
  shape_vals <- c(production = 21, trade = 21, assessment = 23)
  ggplot2::ggplot() +
    ggplot2::geom_rect(data = band[!is.na(band$fill), ], ggplot2::aes(xmin = -1.0, xmax = 1.56, ymin = bottom, ymax = top),
                       fill = band$fill[!is.na(band$fill)], colour = NA) +
    ggplot2::annotate("segment", x = c(0, 0.25, 0.5, 0.75, 1), xend = c(0, 0.25, 0.5, 0.75, 1), y = min(rows$y) - 0.6, yend = -0.5,
                      colour = ink[["grid"]], linewidth = 0.3) +
    ggplot2::annotate("segment", x = 0.5, xend = 0.5, y = min(rows$y) - 0.6, yend = -0.5, colour = YF_COL[["accent"]],
                      linewidth = 0.45, linetype = "22") +
    ggplot2::annotate("text", x = 0.5, y = -0.2, label = "OSI coercion line: 50%", colour = YF_COL[["accent"]], size = yf_pt(7),
                      family = family, hjust = 0.5, vjust = 0) +
    ggplot2::annotate("text", x = c(0, 0.25, 0.5, 0.75, 1), y = min(rows$y) - 0.8, label = c("0%", "25%", "50%", "75%", "100%"),
                      colour = ink[["muted"]], size = yf_pt(7), family = family, vjust = 1) +
    ggplot2::annotate("text", x = 0.5, y = min(rows$y) - 1.75, label = "Largest potentially coercive supplier's share of world supply",
                      colour = ink[["secondary"]], size = yf_pt(7.2), family = family, vjust = 0.5) +
    ggplot2::geom_text(data = heads, ggplot2::aes(x = -0.98, y = y, label = paste0(F02_CONSEQUENCE_LABEL[consequence], " consequence")),
                       hjust = 0, colour = ink[["primary"]], size = yf_pt(7.6), family = family, fontface = "bold") +
    ggplot2::geom_text(data = rows, ggplot2::aes(x = -0.98, y = y, label = short), hjust = 0, colour = ink[["primary"]],
                       size = yf_pt(7.4), family = family) +
    (if (!is.null(seg)) ggplot2::geom_segment(data = seg, ggplot2::aes(x = x0, xend = x1, y = y, yend = y), colour = ink[["placeholder"]], linewidth = 0.5)) +
    ggplot2::geom_point(data = mk, ggplot2::aes(x = share, y = y, shape = kind), size = 2.5, stroke = 0.9, colour = mk$col, fill = mk$fill) +
    ggplot2::geom_text(data = mk, ggplot2::aes(x = lab_x, y = y + 0.48, label = lab), colour = ink[["secondary"]], size = yf_pt(6.8),
                       family = family, hjust = 0.5) +
    ggplot2::geom_text(data = rows, ggplot2::aes(x = x_time, y = y, label = f02_time_text(qualification_time, reconstitution_time)),
                       hjust = 0.5, colour = ifelse(is.na(rows$qualification_time), ink[["muted"]], ink[["secondary"]]),
                       size = yf_pt(7), family = family) +
    f02_glyph_layers(rows, x_p, x_o, 0.065, 0.72, family) +
    ggplot2::annotate("text", x = x_time, y = -0.2, label = "Qualify / rebuild", colour = ink[["secondary"]], size = yf_pt(7),
                      family = family, fontface = "bold", vjust = 0) +
    ggplot2::annotate("text", x = (x_p + x_o) / 2, y = -0.2, label = "Paper | OSI", colour = ink[["secondary"]], size = yf_pt(7),
                      family = family, fontface = "bold", vjust = 0) +
    ggplot2::scale_shape_manual(values = shape_vals, drop = FALSE,
      labels = c(production = "World production or refining (IEA)", trade = "World exports of the HS6 component, 2024",
                 assessment = "Curated assessment, not data")) +
    ggplot2::guides(shape = ggplot2::guide_legend(override.aes = list(fill = c(ink[["secondary"]], ink[["surface"]], ink[["surface"]]),
                                                                      colour = ink[["secondary"]], size = 2.4, stroke = 0.9))) +
    ggplot2::scale_x_continuous(limits = c(-1.0, 1.56), expand = c(0, 0)) +
    ggplot2::scale_y_continuous(limits = c(min(rows$y) - 2.3, 0.35), expand = c(0, 0)) +
    yf_theme(family = family, grid = "none") +
    ggplot2::theme(axis.text = ggplot2::element_blank(), legend.position = "top", legend.justification = "left",
                   legend.text = ggplot2::element_text(size = 7.4), legend.key.width = ggplot2::unit(0.9, "lines"),
                   legend.margin = ggplot2::margin(0, 0, 0, 0), legend.box.margin = ggplot2::margin(0, 0, 0, 0)) +
    ggplot2::labs(x = NULL, y = NULL)
}

# Fig 2A inset: control layers, judged on command access (no trade axis).
f02_plot_controls <- function(ctl, family = "") {
  ctl$consequence <- factor(ctl$consequence, F02_CONSEQUENCE)
  ctl <- ctl[order(ctl$consequence, ctl$short), ]
  ctl$y <- -seq_len(nrow(ctl))
  rc <- c(yes = "yes", limited = "limited", no = "no")
  sep <- c(separable = "separable", partial = "partly", inseparable = "no", Unknown = "unknown")
  ctl$detail <- paste0(F02_CONSEQUENCE_LABEL[as.character(ctl$consequence)], " · harm in ", ctl$time_horizon,
                       " · remote command: ", rc[ctl$remote_control])
  ctl$sep_txt <- ifelse(ctl$separability %in% names(sep), sep[ctl$separability], "unknown")
  ink <- YF_INK
  ggplot2::ggplot(ctl) +
    ggplot2::annotate("rect", xmin = -1.0, xmax = 1.56, ymin = min(ctl$y) - 0.6, ymax = 0.95, fill = YF_COL[["callout_fill"]], colour = NA) +
    ggplot2::annotate("text", x = -0.98, y = 0.35, label = "Layer", hjust = 0, colour = ink[["secondary"]], size = yf_pt(7), family = family, fontface = "bold") +
    ggplot2::annotate("text", x = 0.02, y = 0.35, label = "Consequence and command path", hjust = 0, colour = ink[["secondary"]], size = yf_pt(7), family = family, fontface = "bold") +
    ggplot2::annotate("text", x = 1.17, y = 0.35, label = "Separable?", hjust = 0.5, colour = ink[["secondary"]], size = yf_pt(7), family = family, fontface = "bold") +
    ggplot2::annotate("text", x = 1.46, y = 0.35, label = "Paper | OSI", hjust = 0.5, colour = ink[["secondary"]], size = yf_pt(7), family = family, fontface = "bold") +
    ggplot2::geom_text(ggplot2::aes(x = -0.98, y = y, label = short), hjust = 0, colour = ink[["primary"]], size = yf_pt(7.2), family = family) +
    ggplot2::geom_text(ggplot2::aes(x = 0.02, y = y, label = detail), hjust = 0, colour = ink[["secondary"]], size = yf_pt(7), family = family) +
    ggplot2::geom_text(ggplot2::aes(x = 1.17, y = y, label = sep_txt), hjust = 0.5,
                       colour = ifelse(ctl$sep_txt == "unknown", ink[["muted"]], ink[["secondary"]]), size = yf_pt(7), family = family) +
    f02_glyph_layers(ctl, 1.42, 1.50, 0.065, 0.7, family) +
    ggplot2::scale_x_continuous(limits = c(-1.0, 1.56), expand = c(0, 0)) +
    ggplot2::scale_y_continuous(limits = c(min(ctl$y) - 0.6, 0.95), expand = c(0, 0)) +
    yf_theme(family = family, grid = "none") + ggplot2::theme(axis.text = ggplot2::element_blank()) + ggplot2::labs(x = NULL, y = NULL)
}

# Fig 2B: consequence (rows, ordinal) x exposure band (columns) + a control-layer column. Each entry: paper | OSI glyphs,
# the component and the measure that placed it (P production, T trade, A assessment) with the share.
F02_MATRIX_NAME <- c(`ree-separation` = "Rare-earth\nseparation", `ree-magnets` = "NdFeB magnets",
                     `nuc-haleu` = "HALEU enrichment", `nuc-leu` = "LEU enrichment",
                     `grid-transformers` = "Large power\ntransformers", `bess-cells` = "Battery cells",
                     `bess-anode` = "Graphite anode", `bess-cathode` = "Cathode materials",
                     `bess-pcs` = "Power conversion\n(inverters)", `grid-cables` = "Cables and\nconductors",
                     `ev-motors` = "Electric drive units", `pv-modules` = "Conventional\nPV modules",
                     `pv-cells-wafers` = "PV cells and wafers", `pv-racking` = "Passive racking",
                     `bess-control` = "BMS firmware", `bess-comms` = "Storage gateways,\nfleet cloud",
                     `grid-inverter-firmware` = "Utility inverter\nfirmware", `grid-scada` = "Grid control\n(SCADA, EMS)",
                     `nuc-reactor-controls` = "Reactor control\nand safety I&C")

f02_matrix_cells <- function(comp, ctl) {
  kind_tag <- c(production = "production", trade = "exports", assessment = "assessment")
  a <- data.frame(component_id = comp$component_id, consequence = comp$consequence, col = comp$band,
                  tag = paste0(f02_pct(comp$primary_share), " ", kind_tag[comp$primary_kind]),
                  paper_yard = comp$paper_yard, osi_yard_usa = comp$osi_yard_usa, primary_share = comp$primary_share,
                  stringsAsFactors = FALSE)
  rc <- c(yes = "remote command", limited = "limited remote access", no = "no remote path")
  b <- data.frame(component_id = ctl$component_id, consequence = ctl$consequence, col = "control",
                  tag = unname(rc[ctl$remote_control]), paper_yard = ctl$paper_yard, osi_yard_usa = ctl$osi_yard_usa,
                  primary_share = NA_real_, stringsAsFactors = FALSE)
  out <- rbind(a, b)
  out$name <- unname(F02_MATRIX_NAME[out$component_id])
  out
}

# Layout in text lines (1 y unit = one line).
f02_plot_matrix <- function(cells, family = "", entry_gap = 0.55) {
  cols <- c(F02_BANDS, "control")
  col_lab <- c(lt25 = "Under 25%", b25_50 = "25% to 50%", ge50 = "50% or more", control = "Control layers\n(no trade axis)")
  cx <- c(lt25 = 0, b25_50 = 1, ge50 = 2, control = 3.06)
  cells$consequence <- factor(cells$consequence, F02_CONSEQUENCE)
  cells <- cells[order(cells$consequence, cells$col, -dplyr::coalesce(cells$primary_share, 0), cells$name), ]
  cells$nl <- lengths(regmatches(cells$name, gregexpr("\n", cells$name))) + 1
  cells$h <- cells$nl * 0.8 + 1 + entry_gap
  cells$y <- NA_real_
  rows <- data.frame(consequence = F02_CONSEQUENCE, top = NA_real_, bottom = NA_real_)
  y <- -0.5
  for (r in seq_along(F02_CONSEQUENCE)) {
    cq <- F02_CONSEQUENCE[r]; rows$top[r] <- y
    hmax <- 0
    for (cl in cols) {
      j <- which(cells$consequence == cq & cells$col == cl)
      if (!length(j)) next
      cells$y[j] <- y - 0.45 - c(0, cumsum(cells$h[j]))[seq_along(j)]
      hmax <- max(hmax, sum(cells$h[j]))
    }
    y <- y - max(hmax, 1.5) - 0.45
    rows$bottom[r] <- y
  }
  cells$x <- cx[cells$col]
  ink <- YF_INK
  hi <- data.frame(xmin = cx[["ge50"]] - 0.05, xmax = cx[["ge50"]] + 0.97,
                   ymin = rows$bottom[rows$consequence == "high"] + 0.08, ymax = rows$top[1] - 0.08)
  g <- cells; g$y <- g$y - 0.5
  ggplot2::ggplot() +
    ggplot2::geom_rect(data = hi, ggplot2::aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax), fill = YF_YARD_TINT[["small"]], colour = NA) +
    ggplot2::annotate("rect", xmin = cx[["control"]] - 0.06, xmax = cx[["control"]] + 1.0, ymin = min(rows$bottom), ymax = 3.2,
                      fill = YF_COL[["callout_fill"]], colour = NA) +
    ggplot2::geom_segment(data = rows, ggplot2::aes(x = -0.62, xend = 4.06, y = bottom, yend = bottom), colour = ink[["hairline"]], linewidth = 0.3) +
    ggplot2::annotate("segment", x = -0.62, xend = 4.06, y = -0.1, yend = -0.1, colour = ink[["secondary"]], linewidth = 0.5) +
    ggplot2::annotate("segment", x = 0, xend = 2.95, y = 2.35, yend = 2.35, colour = ink[["hairline"]], linewidth = 0.3) +
    ggplot2::annotate("text", x = 0, y = 2.6, label = "Largest potentially coercive supplier's share of world supply",
                      hjust = 0, vjust = 0, colour = ink[["secondary"]], size = yf_pt(7.4), family = family) +
    ggplot2::annotate("text", x = cx, y = 0.25, label = col_lab[cols], hjust = 0, vjust = 0, colour = ink[["primary"]],
                      size = yf_pt(7.8), family = family, fontface = "bold", lineheight = 0.95) +
    ggplot2::annotate("text", x = -0.6, y = 0.25, label = "Consequence", hjust = 0, vjust = 0, colour = ink[["primary"]],
                      size = yf_pt(7.8), family = family, fontface = "bold") +
    ggplot2::geom_text(data = rows, ggplot2::aes(x = -0.6, y = top - 0.95, label = F02_CONSEQUENCE_LABEL[consequence]),
                       hjust = 0, colour = ink[["primary"]], size = yf_pt(8), family = family, fontface = "bold") +
    f02_glyph_layers(g, g$x + 0.06, g$x + 0.17, 0.095, 0.95, family) +
    ggplot2::geom_text(data = cells, ggplot2::aes(x = x + 0.26, y = y, label = name), hjust = 0, vjust = 1, colour = ink[["primary"]],
                       size = yf_pt(7.3), family = family, lineheight = 0.95) +
    ggplot2::geom_text(data = cells, ggplot2::aes(x = x + 0.26, y = y - nl * 0.8 - 0.12, label = tag), hjust = 0, vjust = 1, colour = ink[["muted"]],
                       size = yf_pt(6.9), family = family) +
    ggplot2::scale_x_continuous(limits = c(-0.62, 4.08), expand = c(0, 0)) +
    ggplot2::scale_y_continuous(limits = c(min(rows$bottom) - 0.05, 3.3), expand = c(0, 0)) +
    yf_theme(family = family, grid = "none") + ggplot2::theme(axis.text = ggplot2::element_blank()) + ggplot2::labs(x = NULL, y = NULL)
}
