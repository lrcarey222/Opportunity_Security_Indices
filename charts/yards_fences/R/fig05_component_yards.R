# Figure 5: One technology, multiple yards (pure functions, no IO).
#
# Two exhibits from the component-level Yards & Fences layer:
#   A  fig05a_component_yards_concept  the paper's own component placements for four technologies, laid out by yard,
#                                      with the OSI engine's US yard written beside any component where it differs
#   B  fig05b_component_yards_matrix   every assessed capability layer of six technologies on the five-stage chain,
#                                      control layers in a separate cross-cutting band; each unit shows two yard
#                                      squares (paper placement | OSI engine, United States)
#
# Sources (read by scripts/05_component_yards.R and passed in):
#   yf      data/reference/yards_fences_assessments.csv  (component_id, technology, paper_placement, confidence, ...)
#   layers  strategic_posture_layers_tbl.rds              (engine layer units: yard, strategic_choice, choice_possible ...)
#   cells   strategic_position_tbl.rds                    (stage rows: yard = the stage remainder's own yard)
# Nothing here re-derives a yard: the paper's placement is the curated `paper_placement` column and the engine's yard
# is the `yard` column written by R/strategic_position/yard_rollup.R (choice -> yard: secure = small; preserve,
# catch_up, partner (and accelerate at Deployment) = medium; watch = large).
#
# Colours come from the globals yf_render() sets per ground (YF_YARD, YF_YARD_TINT, YF_INK, FAM, FAM_MEDIUM).

F5_TECHS <- c("Batteries", "Electric Vehicles", "Solar", "Wind", "Electric Grid", "Nuclear")
F5_TECH_LABEL <- c(Batteries = "Battery storage", `Electric Vehicles` = "Electric vehicles", Solar = "Solar PV",
                   Wind = "Wind", `Electric Grid` = "Grid equipment", Nuclear = "Nuclear")
F5_STAGES <- c("Extraction", "Refining", "Components", "Assembly", "Deployment")
F5_STAGE_HEAD <- c(Extraction = "Extraction", Refining = "Refining &\nprocessing", Components = "Components",
                   Assembly = "Assembly &\nequipment", Deployment = "Deployment")
F5_YARD_LETTER <- c(small = "S", medium = "M", large = "L")

# Short display labels (presentation only; the full curated names travel in the plotted-data CSV).
F5_LABEL <- c(
  `bess-anode` = "Anode graphite", `bess-cathode` = "Cathode materials", `li-chemicals` = "Lithium chemicals",
  `bess-cells` = "Battery cells", `bess-enclosure` = "Enclosures &\nbalance of system",
  `bess-control` = "BMS firmware &\nremote updates", `bess-comms` = "Gateway &\nfleet cloud",
  goes = "Electrical steel\n(GOES)", `bess-pcs` = "Power conversion\n(inverters)", `grid-ami` = "Smart-meter\nhead-ends",
  `grid-cables` = "Cables &\nconductors", `grid-inverter-firmware` = "Utility inverter\nfirmware",
  `grid-scada` = "Grid control\n(SCADA, EMS)", `grid-transformers` = "Large power\ntransformers", `hvdc-control` = "HVDC control",
  `ev-motors` = "Electric drive\nunits", `ree-magnets` = "NdFeB magnets", `ev-connected-vehicle` = "Connected-vehicle\nsoftware",
  `ev-charging-mgmt` = "Charge-point\nback ends", `nuc-haleu` = "HALEU\nenrichment", `nuc-leu` = "LEU enrichment",
  `nuc-fuel-fab` = "Fuel assemblies", `nuc-reactor-controls` = "Reactor control &\nsafety I&C", polysilicon = "Polysilicon",
  `pv-cells-wafers` = "Cells & wafers", `pv-nextgen` = "Next-gen PV\n(perovskite)", `pv-inverter-firmware-dist` = "Rooftop inverter\nfirmware",
  `pv-modules` = "Conventional\nmodules", `pv-racking` = "Racking &\nmounting", `ree-separation` = "Rare-earth\nseparation",
  `wind-turbine-control` = "Turbine control &\nremote access", stage = "Rest of stage")
F5_LABEL_A <- c(
  `bess-control` = "BMS firmware & remote updates", `bess-comms` = "Gateway & fleet cloud", `bess-cells` = "Battery cells",
  `bess-cathode` = "Cathode materials", `bess-anode` = "Anode graphite", `bess-pcs` = "Power conversion",
  `bess-enclosure` = "Enclosures & balance of system", `grid-inverter-firmware` = "Utility inverter firmware",
  `grid-scada` = "Grid control software", `grid-transformers` = "Large power transformers", `grid-cables` = "Cables & conductors",
  `pv-modules` = "Conventional modules", `pv-cells-wafers` = "Cells & wafers", `pv-nextgen` = "Next-gen PV (perovskite)",
  `pv-racking` = "Racking & mounting", `nuc-reactor-controls` = "Reactor control & safety I&C", `nuc-haleu` = "HALEU|enrichment",
  `nuc-leu` = "LEU enrichment")
# Version A technology groups: the paper table's component ids (bess-pcs is filed under Electric Grid in the curated
# table but is the paper's battery-storage power-electronics example, Appendix A4).
F5_A_GROUPS <- list(
  `Battery storage` = c("bess-control", "bess-comms", "bess-cells", "bess-cathode", "bess-anode", "bess-pcs", "bess-enclosure"),
  `Grid equipment` = c("grid-inverter-firmware", "grid-scada", "grid-transformers", "grid-cables"),
  `Solar PV` = c("pv-nextgen", "pv-cells-wafers", "pv-modules", "pv-racking"),
  Nuclear = c("nuc-reactor-controls", "nuc-haleu", "nuc-leu"))

f5_blank <- function(x) is.na(x) | !nzchar(trimws(as.character(x)))

# Compare a paper placement with an engine yard.
f5_compare <- function(paper, osi, in_table) {
  dplyr::case_when(
    !in_table ~ "not_in_paper_table",
    f5_blank(paper) ~ "paper_not_placed",
    f5_blank(osi) ~ "osi_not_assessed",
    paper == osi ~ "agree",
    TRUE ~ "differ")
}

# Every unit of Version B for one economy: the engine's layer units of the six technologies (control layers moved to the
# control band) and the stage rows (the remainder of each stage after its layers) at the five stages.
f5_units <- function(yf, layers, cells, iso = "USA") {
  L <- as.data.frame(layers[layers$iso3 == iso & layers$tech %in% F5_TECHS, , drop = FALSE], stringsAsFactors = FALSE)
  C <- as.data.frame(cells[cells$iso3 == iso & cells$tech %in% F5_TECHS & cells$supply_chain %in% F5_STAGES, , drop = FALSE],
                     stringsAsFactors = FALSE)
  pick <- function(d, nm) if (nm %in% names(d)) d[[nm]] else rep(NA, nrow(d))
  in_tab <- L$layer_id %in% yf$component_id
  m <- match(L$layer_id, yf$component_id)
  lay <- data.frame(
    iso3 = iso, tech = L$tech, stage = L$supply_chain, unit_kind = "layer", unit_id = L$layer_id,
    layer_type = L$layer_type, band = ifelse(L$layer_type %in% "control", "Control", L$supply_chain),
    component = L$layer_label, paper_yard = ifelse(in_tab, trimws(yf$paper_placement[m]), NA_character_),
    paper_confidence = ifelse(in_tab, yf$confidence[m], NA_character_), in_paper_table = in_tab,
    osi_yard = L$yard, osi_choice = L$strategic_choice, osi_choice_possible = pick(L, "choice_possible"),
    osi_borderline = grepl("|", pick(L, "choice_possible"), fixed = TRUE),
    osi_large_yard_case = pick(L, "large_yard_case"), osi_security_route = pick(L, "security_rationale"),
    coercive_import_share = round(pick(L, "coercive_import_share"), 3), osi_reason = pick(L, "choice_reason"),
    stringsAsFactors = FALSE)
  lay$paper_yard[f5_blank(lay$paper_yard)] <- NA_character_
  stg <- data.frame(
    iso3 = iso, tech = C$tech, stage = C$supply_chain, unit_kind = "stage_row", unit_id = "stage", layer_type = "stage",
    band = C$supply_chain, component = "Remainder of the technology-stage cell after its listed layers",
    paper_yard = NA_character_, paper_confidence = NA_character_, in_paper_table = FALSE,
    osi_yard = C$yard, osi_choice = C$strategic_choice, osi_choice_possible = pick(C, "choice_possible"),
    osi_borderline = grepl("|", pick(C, "choice_possible"), fixed = TRUE),
    osi_large_yard_case = pick(C, "large_yard_case"), osi_security_route = NA_character_, coercive_import_share = NA_real_,
    osi_reason = pick(C, "choice_reason"), stringsAsFactors = FALSE)
  stg$osi_rollup <- C$yard_rollup
  lay$osi_rollup <- C$yard_rollup[match(paste(lay$tech, lay$stage), paste(C$tech, C$supply_chain))]
  u <- rbind(lay, stg[, names(lay)])
  u$compare <- ifelse(u$unit_kind == "stage_row", "stage_row", f5_compare(u$paper_yard, u$osi_yard, u$in_paper_table))
  u$label <- unname(F5_LABEL[u$unit_id])
  u$label[is.na(u$label)] <- u$component[is.na(u$label)]
  tord <- c(material = 1, fuel = 2, hardware = 3, structure = 4, control = 5, stage = 9)
  u <- u[order(match(u$tech, F5_TECHS), match(u$band, c(F5_STAGES, "Control")), tord[u$layer_type], u$unit_id), , drop = FALSE]
  rownames(u) <- NULL
  u
}

# Version A rows: the paper table's components of four technologies with the engine's yard for the same unit.
# Each component id maps to one engine layer per technology; ids linked to two technologies are not used here.
f5_concept_data <- function(yf, units) {
  rows <- lapply(names(F5_A_GROUPS), function(g) {
    ids <- F5_A_GROUPS[[g]]
    m <- match(ids, yf$component_id)
    k <- match(ids, units$unit_id[units$unit_kind == "layer"])
    ul <- units[units$unit_kind == "layer", , drop = FALSE]
    data.frame(group = g, component_id = ids, label = unname(F5_LABEL_A[ids]), component = yf$component[m],
               paper_yard = ifelse(f5_blank(yf$paper_placement[m]), NA_character_, trimws(yf$paper_placement[m])),
               paper_confidence = yf$confidence[m], osi_tech = ul$tech[k], osi_stage = ul$stage[k], osi_yard = ul$osi_yard[k],
               osi_choice = ul$osi_choice[k], osi_borderline = ul$osi_borderline[k], stringsAsFactors = FALSE)
  })
  d <- do.call(rbind, rows)
  d$compare <- f5_compare(d$paper_yard, d$osi_yard, TRUE)
  d$column <- ifelse(is.na(d$paper_yard), "none", d$paper_yard)
  d
}

# ---- drawing helpers -------------------------------------------------------------------------------------------------
# 45-degree hatch segments clipped to a rectangle (inches; y grows upward).
f5_hatch <- function(xmin, xmax, ymin, ymax, d = 0.045) {
  out <- list()
  for (i in seq_along(xmin)) {
    w <- xmax[i] - xmin[i]; h <- ymax[i] - ymin[i]
    cs <- seq(-h + d / 2, w - d / 4, by = d)
    t0 <- pmax(0, -cs); t1 <- pmin(h, w - cs)
    ok <- t1 > t0
    out[[i]] <- data.frame(x = xmin[i] + cs[ok] + t0[ok], y = ymin[i] + t0[ok], xend = xmin[i] + cs[ok] + t1[ok], yend = ymin[i] + t1[ok])
  }
  do.call(rbind, out)
}
f5_letter_col <- function(yard) {
  dark <- if (identical(YF_GROUND, "blue")) "#001f3e" else "#ffffff"
  ifelse(yard %in% "small", "#ffffff", ifelse(yard %in% "medium", dark, ifelse(yard %in% "large", "#001f3e", YF_INK[["muted"]])))
}
f5_fill <- function(yard) ifelse(is.na(yard) | !yard %in% names(F5_YARD_LETTER), YF_YARD_TINT[["none"]], YF_YARD[yard])

# Yard squares: data frame x, y (centre), s (side), yard (NA = hatched), borderline (TRUE = striped).
f5_square_layers <- function(sq, letter_pt = 6.8) {
  if (!nrow(sq)) return(list())
  sq$xmin <- sq$x - sq$s / 2; sq$xmax <- sq$x + sq$s / 2; sq$ymin <- sq$y - sq$s / 2; sq$ymax <- sq$y + sq$s / 2
  bord <- !is.na(sq$yard) & sq$borderline %in% TRUE
  sq$fill <- f5_fill(sq$yard)
  sq$fill[bord] <- YF_YARD_TINT[sq$yard[bord]]
  sq$line <- ifelse(is.na(sq$yard), YF_INK[["placeholder"]], ifelse(bord, YF_YARD[sq$yard], NA))
  na <- sq[is.na(sq$yard), , drop = FALSE]
  lt <- sq[!is.na(sq$yard), , drop = FALSE]
  lt_col <- ifelse(lt$borderline %in% TRUE, YF_INK[["primary"]], f5_letter_col(lt$yard))
  out <- list(ggplot2::geom_rect(data = sq, ggplot2::aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax), fill = sq$fill,
                                 colour = sq$line, linewidth = ifelse(bord, 0.6, 0.25), inherit.aes = FALSE))
  if (nrow(na)) {
    h <- f5_hatch(na$xmin, na$xmax, na$ymin, na$ymax, d = 0.04)
    out <- c(out, list(ggplot2::geom_segment(data = h, ggplot2::aes(x = x, y = y, xend = xend, yend = yend),
                                             colour = YF_INK[["placeholder"]], linewidth = 0.25, inherit.aes = FALSE)))
  }
  if (nrow(lt)) out <- c(out, list(ggplot2::annotate("text", x = lt$x, y = lt$y, label = F5_YARD_LETTER[lt$yard], family = FAM_MEDIUM,
                                                     fontface = "bold", size = yf_pt(letter_pt), colour = lt_col)))
  out
}

f5_canvas <- function(p, W, H) {
  p + ggplot2::coord_cartesian(xlim = c(0, W), ylim = c(-H, 0), expand = FALSE, clip = "off") +
    ggplot2::theme_void(base_family = FAM) +
    ggplot2::theme(plot.margin = ggplot2::margin(0, 14.4, 0, 14.4, "pt"),
                   plot.background = ggplot2::element_rect(fill = NA, colour = NA))
}
f5_grob <- function(p, H) list(grob = ggplot2::ggplotGrob(p), height = H)

# ---- legend strip (shared) -------------------------------------------------------------------------------------------
# Draws the key at the top of a canvas starting at y = 0; returns list(layers, height).
f5_key <- function(W, pair = TRUE, s = 0.15) {
  y1 <- -0.16; y2 <- -0.42
  tx <- yf_pt(7.2); ink <- YF_INK
  L <- list(); x <- 0
  if (pair) {
    sq <- data.frame(x = c(0.075, 0.075 + s + 0.03), y = y1, s = s, yard = c("small", "large"), borderline = FALSE)
    L <- c(L, f5_square_layers(sq))
    L <- c(L, list(ggplot2::annotate("text", x = 2 * s + 0.12, y = y1, hjust = 0, size = tx, family = FAM, colour = ink[["primary"]],
                                     label = "Left square: the paper's placement.   Right square: the OSI engine's yard for the United States.   Bold label: the two differ.")))
  }
  items <- data.frame(yard = c("small", "medium", "large", NA, "medium"), borderline = c(FALSE, FALSE, FALSE, FALSE, TRUE),
                      lab = c("Small yard: security", "Medium yard: competitiveness", "Large yard: deployment",
                              "Not placed / not assessed", "Outlined: engine borderline"), stringsAsFactors = FALSE)
  if (!pair) items <- items[1:4, ]
  wtxt <- c(1.28, 1.72, 1.45, 1.55, 1.6)[seq_len(nrow(items))]
  xs <- c(0, cumsum(wtxt + s + 0.08))[seq_len(nrow(items))]
  yy <- if (pair) y2 else y1
  sq <- data.frame(x = xs + s / 2, y = yy, s = s, yard = items$yard, borderline = items$borderline)
  L <- c(L, f5_square_layers(sq))
  L <- c(L, list(ggplot2::annotate("text", x = xs + s + 0.06, y = yy, hjust = 0, size = tx, family = FAM, colour = ink[["primary"]],
                                   label = items$lab)))
  list(layers = L, height = if (pair) 0.6 else 0.34)
}

# ---- Version B: component matrix -------------------------------------------------------------------------------------
f5_matrix_plot <- function(u, W = 8.6) {
  ink <- YF_INK
  s <- 0.15; gap_sq <- 0.03; line_h <- 0.118; chip_pad <- 0.06; chip_gap <- 0.035
  w_tech <- 1.0; w_stage <- 1.2; w_gap <- 0.16; w_ctrl <- W - w_tech - 5 * w_stage - w_gap
  col_x0 <- c(setNames(w_tech + (0:4) * w_stage, F5_STAGES), Control = w_tech + 5 * w_stage + w_gap)
  col_w <- c(setNames(rep(w_stage, 5), F5_STAGES), Control = w_ctrl)
  key <- f5_key(W, pair = TRUE)
  y_head <- -key$height - 0.04
  head_h <- 0.36
  u$nlines <- lengths(regmatches(u$label, gregexpr("\n", u$label))) + 1
  u$chip_h <- u$nlines * line_h + chip_pad
  # row heights
  techs <- F5_TECHS[F5_TECHS %in% u$tech]
  cell_h <- tapply(u$chip_h + chip_gap, list(u$tech, u$band), sum)
  row_h <- apply(cell_h[techs, , drop = FALSE], 1, max, na.rm = TRUE) + 0.1
  y_top <- y_head - head_h - cumsum(c(0, row_h))[seq_along(techs)]
  names(y_top) <- techs
  H <- -(min(y_top - row_h)) + 0.02
  # chip positions
  u$y_top <- NA_real_
  for (tc in techs) for (b in unique(u$band[u$tech == tc])) {
    k <- which(u$tech == tc & u$band == b)
    y <- y_top[[tc]] - 0.06
    for (j in k) { u$y_top[j] <- y; y <- y - u$chip_h[j] - chip_gap }
  }
  u$yc <- u$y_top - u$chip_h / 2
  u$x0 <- col_x0[u$band] + 0.05
  sq <- rbind(
    data.frame(x = u$x0[u$unit_kind == "layer"] + s / 2, y = u$yc[u$unit_kind == "layer"], s = s,
               yard = u$paper_yard[u$unit_kind == "layer"], borderline = FALSE),
    data.frame(x = u$x0 + s + gap_sq + s / 2, y = u$yc, s = s, yard = u$osi_yard, borderline = u$osi_borderline))
  differ <- u$compare == "differ"
  ctrl_x0 <- col_x0[["Control"]]
  p <- ggplot2::ggplot() +
    # control band
    ggplot2::annotate("rect", xmin = ctrl_x0 - 0.04, xmax = W, ymin = -H, ymax = y_head + 0.02, fill = ink[["faint"]], colour = NA) +
    # row rules
    ggplot2::annotate("segment", x = 0, xend = W, y = y_top - row_h, yend = y_top - row_h, colour = ink[["hairline"]], linewidth = 0.25) +
    ggplot2::annotate("segment", x = 0, xend = W, y = y_head - head_h, yend = y_head - head_h, colour = ink[["secondary"]], linewidth = 0.35) +
    # headers
    ggplot2::annotate("text", x = col_x0[F5_STAGES] + 0.05, y = y_head - head_h / 2, label = F5_STAGE_HEAD[F5_STAGES], hjust = 0,
                      lineheight = 0.9, size = yf_pt(7.6), family = FAM_MEDIUM, colour = ink[["primary"]]) +
    ggplot2::annotate("text", x = ctrl_x0 + 0.05, y = y_head - head_h / 2, label = "Control layers\n(digitally active, span stages)",
                      hjust = 0, lineheight = 0.9, size = yf_pt(7.6), family = FAM_MEDIUM, colour = ink[["primary"]]) +
    ggplot2::annotate("text", x = 0, y = y_top - 0.06 - (s + chip_pad) / 2, label = F5_TECH_LABEL[techs], hjust = 0, vjust = 0.5,
                      size = yf_pt(8.2), family = FAM_MEDIUM, colour = ink[["primary"]]) +
    key$layers +
    f5_square_layers(sq) +
    ggplot2::annotate("text", x = u$x0 + 2 * s + gap_sq + 0.06, y = u$yc, label = u$label, hjust = 0, vjust = 0.5, lineheight = 0.88,
                      size = yf_pt(7), family = ifelse(differ, FAM_MEDIUM, FAM),
                      fontface = ifelse(u$unit_kind == "stage_row", "italic", ifelse(differ, "bold", "plain")),
                      colour = ifelse(u$unit_kind == "stage_row", ink[["muted"]], ifelse(differ, ink[["primary"]], ink[["secondary"]])))
  f5_grob(f5_canvas(p, W, H), H)
}

# ---- Version A: concept by yard --------------------------------------------------------------------------------------
f5_concept_plot <- function(d, W = 6.1) {
  ink <- YF_INK
  w_tech <- 0.98; cols <- c("small", "medium", "large", "none")
  w_col <- c(small = 1.3, medium = 1.3, large = 1.3, none = W - w_tech - 3.9)
  col_x0 <- setNames(w_tech + c(0, cumsum(w_col))[1:4], cols)
  line_h <- 0.13; pad <- 0.09; gap <- 0.05; s <- 0.15
  # key: one line
  ky <- -0.14
  ksq <- data.frame(x = c(s / 2, 3.9 + s / 2), y = ky, s = s, yard = c("large", "medium"), borderline = c(FALSE, TRUE))
  key <- c(f5_square_layers(ksq),
           list(ggplot2::annotate("text", x = c(s + 0.07, 3.9 + s + 0.07), y = ky, hjust = 0, size = yf_pt(7.2), family = FAM,
                                  colour = ink[["primary"]], label = c("Square: the OSI engine's US yard, where it differs or the paper is silent",
                                                                       "Outlined: engine choice borderline"))))
  y_head <- -0.32; head_h <- 0.36
  d$osi_show <- d$compare %in% c("differ", "paper_not_placed")
  # wrap labels to the chip width left of the engine square (7.5 pt Roboto ~ 0.056 in per character)
  wrapw <- floor((w_col[d$column] - 0.2 - ifelse(d$osi_show, s + 0.08, 0)) / 0.054)
  d$label_w <- mapply(function(t, w) if (grepl("|", t, fixed = TRUE)) gsub("|", "
", t, fixed = TRUE) else paste(strwrap(t, w + 1), collapse = "
"), d$label, wrapw)
  d$nl <- lengths(regmatches(d$label_w, gregexpr("
", d$label_w))) + 1
  d$h <- d$nl * line_h + pad
  groups <- names(F5_A_GROUPS)
  cell_h <- tapply(d$h + gap, list(d$group, d$column), sum)
  row_h <- apply(cell_h[groups, , drop = FALSE], 1, max, na.rm = TRUE) + 0.08
  y_top <- y_head - head_h - cumsum(c(0, row_h))[seq_along(groups)]; names(y_top) <- groups
  H <- -(min(y_top - row_h)) + 0.02
  d$y1 <- NA_real_
  for (g in groups) for (cc in cols) {
    k <- which(d$group == g & d$column == cc); y <- y_top[[g]] - 0.06
    for (j in k) { d$y1[j] <- y; y <- y - d$h[j] - gap }
  }
  d$y0 <- d$y1 - d$h
  d$x0 <- col_x0[d$column] + 0.04; d$x1 <- col_x0[d$column] + w_col[d$column] - 0.06
  d$fill <- ifelse(d$column == "none", YF_YARD_TINT[["none"]], YF_YARD_TINT[d$column])
  d$bar <- ifelse(d$column == "none", YF_INK[["placeholder"]], YF_YARD[d$column])
  hdr_col <- c(small = YF_YARD[["small"]], medium = YF_YARD[["medium"]], large = YF_YARD[["large"]], none = ink[["muted"]])
  hdr <- c(small = "Small yard
Security", medium = "Medium yard
Competitiveness", large = "Large yard
Deployment",
           none = "Not placed
in the paper")
  sq <- d[d$osi_show, , drop = FALSE]
  sqd <- data.frame(x = sq$x1 - 0.07 - s / 2, y = (sq$y0 + sq$y1) / 2, s = s, yard = sq$osi_yard, borderline = sq$osi_borderline)
  nn <- d[d$column == "none", , drop = FALSE]
  hatch <- if (nrow(nn)) f5_hatch(nn$x0, nn$x0 + 0.05, nn$y0, nn$y1, d = 0.035) else NULL
  p <- ggplot2::ggplot() +
    ggplot2::annotate("segment", x = 0, xend = W, y = y_top - row_h, yend = y_top - row_h, colour = ink[["hairline"]], linewidth = 0.25) +
    ggplot2::annotate("segment", x = 0, xend = W, y = y_head - head_h, yend = y_head - head_h, colour = ink[["secondary"]], linewidth = 0.35) +
    ggplot2::annotate("rect", xmin = col_x0[cols] + 0.04, xmax = col_x0[cols] + 0.12, ymin = y_head - head_h / 2 - 0.13,
                      ymax = y_head - head_h / 2 + 0.13, fill = hdr_col[cols], colour = NA) +
    ggplot2::annotate("text", x = col_x0[cols] + 0.18, y = y_head - head_h / 2, label = hdr[cols], hjust = 0, lineheight = 0.92,
                      size = yf_pt(7.8), family = FAM_MEDIUM, colour = ink[["primary"]]) +
    ggplot2::annotate("text", x = 0, y = y_top - 0.06 - (line_h + pad) / 2, label = groups, hjust = 0, size = yf_pt(8.4),
                      family = FAM_MEDIUM, colour = ink[["primary"]]) +
    key +
    ggplot2::annotate("rect", xmin = d$x0, xmax = d$x1, ymin = d$y0, ymax = d$y1, fill = d$fill, colour = NA) +
    ggplot2::annotate("rect", xmin = d$x0, xmax = d$x0 + 0.05, ymin = d$y0, ymax = d$y1, fill = ifelse(d$column == "none", NA, d$bar),
                      colour = NA)
  if (!is.null(hatch)) p <- p + ggplot2::geom_segment(data = hatch, ggplot2::aes(x = x, y = y, xend = xend, yend = yend),
                                                      colour = YF_INK[["placeholder"]], linewidth = 0.3, inherit.aes = FALSE)
  p <- p +
    ggplot2::annotate("text", x = d$x0 + 0.11, y = (d$y0 + d$y1) / 2, label = d$label_w, hjust = 0, vjust = 0.5, lineheight = 0.9,
                      size = yf_pt(7.5), family = FAM, colour = ink[["primary"]]) +
    f5_square_layers(sqd, letter_pt = 6.8)
  f5_grob(f5_canvas(p, W, H), H)
}

# ---- headline numbers (checked by the script) --------------------------------------------------------------------------
f5_counts <- function(u) {
  cmp <- u[u$unit_kind == "layer" & u$compare %in% c("agree", "differ"), , drop = FALSE]
  span <- tapply(u$osi_yard, u$tech, function(y) length(unique(y[!is.na(y)])))
  span_paper <- tapply(u$paper_yard, u$tech, function(y) length(unique(y[!is.na(y)])))
  list(n_compared = nrow(cmp), n_agree = sum(cmp$compare == "agree"), n_differ = sum(cmp$compare == "differ"),
       ctrl_compared = sum(cmp$layer_type == "control"), ctrl_differ = sum(cmp$layer_type == "control" & cmp$compare == "differ"),
       osi_span = span, paper_span = span_paper)
}
