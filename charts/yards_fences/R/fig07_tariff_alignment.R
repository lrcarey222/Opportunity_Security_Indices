# Figure 7: tariff alignment audit (US strategic posture vs observed tariff restrictiveness). Pure: no IO.
# Data from f67_current_audit() (R/fig06_tariff_exposure.R). Every panel uses the same technology rows x stage columns.

F07_STAGE_TICK <- c(Extraction = "Extrac-\ntion", Refining = "Refining", Components = "Compo-\nnents", Assembly = "Assembly",
                    Deployment = "Deploy-\nment", Recovery = "Recovery")
F07_STAGE_TICK1 <- c(Extraction = "Extraction", Refining = "Refining", Components = "Components", Assembly = "Assembly",
                     Deployment = "Deployment", Recovery = "Recovery")

# Grid of tech x stage with plotting coordinates and every field the panels draw.
f07_grid <- function(cur) {
  g <- expand.grid(stage = F67_STAGES, tech = F67_TECHS, stringsAsFactors = FALSE)
  g <- merge(g, cur, by = c("tech", "stage"), all.x = TRUE, sort = FALSE)
  g$yard[is.na(g$yard)] <- "none"
  g$choice_label[is.na(g$choice_label)] <- "Not assessed"
  g$in_basket[is.na(g$in_basket)] <- FALSE
  g$alignment[is.na(g$alignment)] <- "No traded goods"
  g$col <- match(g$stage, F67_STAGES)
  g$row <- length(F67_TECHS) + 1 - match(g$tech, F67_TECHS)
  g[order(-g$row, g$col), ]
}

# Shared heatmap frame: tiles at (col,row), tech labels on the left only when `ylab`.
f07_frame <- function(family, ylab = TRUE, xlab = TRUE, tick = F07_STAGE_TICK, base = 8) {
  list(
    ggplot2::scale_x_continuous(breaks = seq_along(F67_STAGES), labels = unname(tick[F67_STAGES]), expand = c(0, 0),
                                position = "top"),
    ggplot2::scale_y_continuous(breaks = seq_along(F67_TECHS), labels = if (ylab) rev(unname(F67_TECH_LABEL[F67_TECHS])) else NULL,
                                expand = c(0, 0)),
    ggplot2::coord_cartesian(xlim = c(0.5, length(F67_STAGES) + 0.5), ylim = c(0.5, length(F67_TECHS) + 0.5), clip = "off"),
    ggplot2::theme_minimal(base_size = base, base_family = family),
    ggplot2::theme(panel.grid = ggplot2::element_blank(), axis.title = ggplot2::element_blank(), axis.ticks = ggplot2::element_blank(),
                   axis.text.x.top = if (xlab) ggplot2::element_text(colour = YF_INK[["secondary"]], size = base - 0.5, lineheight = 0.85,
                                                                     margin = ggplot2::margin(b = 2)) else ggplot2::element_blank(),
                   axis.text.y = ggplot2::element_text(colour = YF_INK[["primary"]], size = base, hjust = 1, margin = ggplot2::margin(r = 3)),
                   legend.position = "none", plot.background = ggplot2::element_rect(fill = NA, colour = NA),
                   panel.background = ggplot2::element_rect(fill = NA, colour = NA), plot.margin = ggplot2::margin(2, 8, 2, 4))
  )
}

# Hatched placeholder for not-assessed / no-goods cells (diagonal lines clipped to the tile).
f07_hatch <- function(cells, colour, step = 0.25, lw = 0.25) {
  if (!nrow(cells)) return(NULL)
  segs <- do.call(rbind, lapply(seq_len(nrow(cells)), function(i) {
    cx <- cells$col[i]; cy <- cells$row[i]; x0 <- cx - 0.46; x1 <- cx + 0.46; y0 <- cy - 0.44; y1 <- cy + 0.44
    w <- x1 - x0; h <- y1 - y0
    off <- seq(-h, w, by = step * w)
    do.call(rbind, lapply(off, function(o) {
      xa <- x0 + max(o, 0); ya <- y0 + max(-o, 0)
      len <- min(w - max(o, 0), h - max(-o, 0)); if (len <= 0) return(NULL)
      data.frame(x = xa, y = ya, xend = xa + len, yend = ya + len)
    }))
  }))
  ggplot2::geom_segment(data = segs, ggplot2::aes(x = x, y = y, xend = xend, yend = yend), colour = colour, linewidth = lw,
                        inherit.aes = FALSE)
}

# Panel A: posture (yard fill + choice label). Mixed roll-ups (a sensitive layer in another yard) get a corner mark.
f07_panel_posture <- function(g, family, ylab = TRUE, label_size = 7, tick = F07_STAGE_TICK, base = 8, mark_mixed = TRUE) {
  g$fill <- unname(YF_YARD[g$yard])
  g$txt_col <- ifelse(g$yard == "none", YF_INK[["muted"]], f67_text_on(g$fill))
  g$lab <- ifelse(g$yard == "none", "n/a", g$choice_label)
  na <- g[g$yard == "none", ]
  mx <- g[g$mixed %in% TRUE, ]
  p <- ggplot2::ggplot(g, ggplot2::aes(col, row)) +
    ggplot2::geom_tile(data = g[g$yard != "none", ], ggplot2::aes(fill = fill), width = 0.92, height = 0.88) +
    ggplot2::geom_tile(data = na, fill = NA, colour = YF_INK[["hairline"]], linewidth = 0.3, width = 0.92, height = 0.88) +
    f07_hatch(na, YF_INK[["grid"]]) +
    ggplot2::geom_text(ggplot2::aes(label = lab, colour = txt_col), family = family, size = yf_pt(label_size)) +
    ggplot2::scale_fill_identity() + ggplot2::scale_colour_identity() + f07_frame(family, ylab, tick = tick, base = base)
  if (mark_mixed && nrow(mx)) {
    tri <- do.call(rbind, lapply(seq_len(nrow(mx)), function(i) data.frame(id = i, x = mx$col[i] + c(0.46, 0.46, 0.30),
                                                                         y = mx$row[i] + c(0.44, 0.24, 0.44))))
    p <- p + ggplot2::geom_polygon(data = tri, ggplot2::aes(x, y, group = id), fill = YF_INK[["primary"]], inherit.aes = FALSE)
  }
  p
}

# Panel: a TRI value per cell (sequential fill, value printed). `col`: tri_trusted / tri_coercive / tri_all.
f07_panel_tri <- function(g, family, col = "tri_trusted", ylab = TRUE, label_size = 7, tick = F07_STAGE_TICK, base = 8, max_v = 50) {
  g$v <- g[[col]]
  has <- g$in_basket & !is.na(g$v)
  pal <- grDevices::colorRampPalette(YF_SEQ)(101)
  g$fill <- ifelse(has, pal[pmin(100, round(100 * pmin(g$v, max_v) / max_v)) + 1], NA)
  g$txt_col <- ifelse(has, f67_text_on(ifelse(is.na(g$fill), "#ffffff", g$fill), dark = "#111827", light = "#ffffff"), YF_INK[["muted"]])
  g$lab <- ifelse(has, sprintf("%.0f", g$v), ifelse(g$in_basket, "none", "–"))  # QC: '–' = no traded goods, as the footnote defines
  na <- g[!has, ]
  ggplot2::ggplot(g, ggplot2::aes(col, row)) +
    ggplot2::geom_tile(data = g[has, ], ggplot2::aes(fill = fill), width = 0.92, height = 0.88) +
    ggplot2::geom_tile(data = na, fill = NA, colour = YF_INK[["hairline"]], linewidth = 0.3, width = 0.92, height = 0.88) +
    f07_hatch(na[!na$in_basket, ], YF_INK[["grid"]]) +
    ggplot2::geom_text(ggplot2::aes(label = lab, colour = txt_col), family = family, size = yf_pt(label_size)) +
    ggplot2::scale_fill_identity() + ggplot2::scale_colour_identity() + f07_frame(family, ylab, tick = tick, base = base)
}

# Panel: alignment verdict (provisional). `value`: print the TRI the verdict test read under the glyph.
f07_panel_align <- function(g, family, ylab = TRUE, label_size = 7, tick = F07_STAGE_TICK, base = 8, value = TRUE, dagger = NULL) {
  vc <- f67_verdict_col(YF_GROUND)
  ok <- g$alignment %in% F67_VERDICTS
  g$fill <- ifelse(ok, unname(vc[g$alignment]), NA)
  g$txt_col <- ifelse(ok, f67_text_on(ifelse(ok, g$fill, "#ffffff")), YF_INK[["muted"]])
  g$lab <- ifelse(ok, if (value) sprintf("%s %.0f%%", F67_VERDICT_GLYPH[g$alignment], g$tested_tri) else unname(F67_VERDICT_GLYPH[g$alignment]),
                  ifelse(g$alignment == "Not assessed", "n/a", "–"))
  if (!is.null(dagger)) { k <- paste(g$tech, g$stage, sep = "|") %in% dagger; g$lab[k] <- paste0(g$lab[k], "†") }
  na <- g[!ok, ]
  ggplot2::ggplot(g, ggplot2::aes(col, row)) +
    ggplot2::geom_tile(data = g[ok, ], ggplot2::aes(fill = fill), width = 0.92, height = 0.88) +
    ggplot2::geom_tile(data = na, fill = NA, colour = YF_INK[["hairline"]], linewidth = 0.3, width = 0.92, height = 0.88) +
    f07_hatch(na, YF_INK[["grid"]]) +
    ggplot2::geom_text(ggplot2::aes(label = lab, colour = txt_col), family = family, size = yf_pt(label_size)) +
    ggplot2::scale_fill_identity() + ggplot2::scale_colour_identity() + f07_frame(family, ylab, tick = tick, base = base)
}

# A one-line key drawn as a ggplot (swatch + label), wraps into `ncol` columns.
f07_key <- function(items, family, ncol = length(items$label), size = 7, hatch_last = 0) {
  k <- data.frame(label = items$label, fill = items$fill, glyph = items$glyph %||% "", stringsAsFactors = FALSE)
  k$i <- seq_len(nrow(k)) - 1; k$cx <- k$i %% ncol; k$cy <- -(k$i %/% ncol)
  k$txt_col <- ifelse(is.na(k$fill), YF_INK[["muted"]], f67_text_on(ifelse(is.na(k$fill), "#ffffff", k$fill)))
  ggplot2::ggplot(k) +
    ggplot2::geom_tile(data = k[!is.na(k$fill), ], ggplot2::aes(x = cx, y = cy, fill = fill), width = 0.07, height = 0.62) +
    ggplot2::geom_tile(data = k[is.na(k$fill), ], ggplot2::aes(x = cx, y = cy), fill = NA, colour = YF_INK[["hairline"]], width = 0.07, height = 0.62, linewidth = 0.3) +
    ggplot2::geom_text(ggplot2::aes(x = cx, y = cy, label = glyph, colour = txt_col), family = family, size = yf_pt(size)) +
    ggplot2::geom_text(ggplot2::aes(x = cx + 0.06, y = cy, label = label), hjust = 0, family = family, size = yf_pt(size),
                       colour = YF_INK[["primary"]]) +
    ggplot2::scale_fill_identity() + ggplot2::scale_colour_identity() +
    ggplot2::scale_x_continuous(limits = c(-0.05, ncol - 0.05), expand = c(0, 0)) +
    ggplot2::scale_y_continuous(limits = c(min(k$cy) - 0.5, 0.5), expand = c(0, 0)) +
    ggplot2::coord_cartesian(clip = "off") + ggplot2::theme_void(base_family = family) +
    ggplot2::theme(plot.margin = ggplot2::margin(0, 6, 0, 8))
}
`%||%` <- function(a, b) if (is.null(a)) b else a

f07_yard_key <- function(family, size = 7) {
  f07_key(list(label = c("Small yard: security", "Medium yard: competitiveness", "Large yard: deployment", "Not assessed"),
               fill = c(YF_YARD[["small"]], YF_YARD[["medium"]], YF_YARD[["large"]], NA), glyph = c("", "", "", "")), family, size = size)
}
f07_verdict_key <- function(family, size = 7, ncol = 2) {
  vc <- f67_verdict_col(YF_GROUND)
  f07_key(list(label = c("Aligned", "Taxes trusted partners", "Tariff fence above recommendation", "Tariff fence below recommendation or missing"),
               fill = unname(vc[F67_VERDICTS]), glyph = unname(F67_VERDICT_GLYPH[F67_VERDICTS])), family, ncol = ncol, size = size)
}

# 7d: descriptive alternative, no verdict. TRI by supplier group for each cell, grouped by yard.
f07d_data <- function(cur) {
  d <- cur[cur$in_basket & cur$yard %in% c("small", "medium", "large"), ]
  long <- rbind(data.frame(d[c("tech", "stage", "yard", "choice_label")], group = "trusted", tri = d$tri_trusted),
                data.frame(d[c("tech", "stage", "yard", "choice_label")], group = "coercive", tri = d$tri_coercive))
  long$repeat_of_assembly <- long$stage == "Deployment"
  long[!is.na(long$tri), ]
}
f07d_plot <- function(long, family) {
  yards <- c("small", "medium", "large")
  long$yrow <- 4 - match(long$yard, yards)
  long$gpanel <- factor(ifelse(long$group == "trusted", "Trusted partners pay", "Potentially coercive suppliers pay"),
                        c("Trusted partners pay", "Potentially coercive suppliers pay"))
  # deterministic vertical spread within a yard row (by value rank) so points do not hide each other
  long <- long[order(long$gpanel, long$yrow, long$tri), ]
  long$jit <- stats::ave(long$tri, long$gpanel, long$yrow, FUN = function(v) if (length(v) == 1) 0 else ((seq_along(v) - 1) %% 3 - 1) * 0.16)
  med <- stats::aggregate(tri ~ gpanel + yrow + yard, data = long[!long$repeat_of_assembly, ], FUN = stats::median)
  cnt <- stats::aggregate(tri ~ gpanel + yrow + yard, data = long[!long$repeat_of_assembly, ], FUN = length)
  med$n <- cnt$tri[match(paste(med$gpanel, med$yrow), paste(cnt$gpanel, cnt$yrow))]
  med <- med[med$n >= 3, ]   # no median for the two small-yard steps: they are labelled by name instead
  med$lab <- sprintf("median %.0f%%", med$tri)
  sm <- long[!long$repeat_of_assembly & long$yard == "small", ]
  sm$lab <- sprintf("%s refining %.0f%%", ifelse(sm$tech == "Electric Vehicles", "EV", sm$tech), sm$tri)
  col <- c(trusted = YF_GROUP[["trusted"]], coercive = YF_GROUP[["coercive"]])
  ylabs <- stats::setNames(c("Small yard\nsecurity", "Medium yard\ncompetitiveness", "Large yard\ndeployment"), 3:1)
  ggplot2::ggplot(long, ggplot2::aes(tri, yrow + jit)) +
    ggplot2::annotate("rect", xmin = 0, xmax = 5, ymin = 0.5, ymax = 3.5, fill = YF_INK[["faint"]]) +
    ggplot2::geom_vline(xintercept = 5, colour = YF_INK[["muted"]], linetype = "22", linewidth = 0.3) +
    ggplot2::geom_segment(data = med, ggplot2::aes(x = tri, xend = tri, y = yrow - 0.38, yend = yrow + 0.38), colour = YF_INK[["primary"]],
                          linewidth = 0.8, inherit.aes = FALSE) +
    ggplot2::geom_point(ggplot2::aes(colour = group, fill = ifelse(repeat_of_assembly, NA, group), shape = yard), size = 2, stroke = 0.6) +
    ggplot2::geom_label(data = med, ggplot2::aes(x = tri + 0.8, y = yrow + 0.42, label = lab), family = family, size = yf_pt(7), fill = YF_INK[["surface"]], label.size = 0, label.padding = ggplot2::unit(0.6, "pt"),
                       colour = YF_INK[["primary"]], hjust = 0, vjust = 0, inherit.aes = FALSE) +
    ggplot2::geom_label(fill = YF_INK[["surface"]], label.size = 0, label.padding = ggplot2::unit(0.6, "pt"), data = sm, ggplot2::aes(x = tri + ifelse(tri > 30, -2.2, 2.2), y = yrow + jit, label = lab,
                                               hjust = ifelse(tri > 30, 1, 0)), family = family, size = yf_pt(7),
                       colour = YF_INK[["secondary"]], inherit.aes = FALSE) +
    ggplot2::facet_wrap(~gpanel, nrow = 1) +
    ggplot2::scale_colour_manual(values = col, guide = "none") +
    ggplot2::scale_fill_manual(values = col, na.value = NA, guide = "none") +
    ggplot2::scale_shape_manual(values = YF_YARD_SHAPE, guide = "none") +
    ggplot2::scale_y_continuous(breaks = 3:1, labels = ylabs[as.character(3:1)], limits = c(0.5, 3.75), expand = c(0, 0)) +
    ggplot2::scale_x_continuous(limits = c(-2, 68), breaks = seq(0, 60, 20), labels = function(v) paste0(v, "%"), expand = c(0, 0)) +
    yf_theme(base = 8.5, family = family, grid = "x") +
    ggplot2::theme(panel.spacing = ggplot2::unit(0.25, "in"), axis.text.y = ggplot2::element_text(colour = YF_INK[["primary"]], lineheight = 0.9),
                   strip.text = ggplot2::element_text(colour = YF_INK[["primary"]], face = "bold", hjust = 0, size = 8.5)) +
    ggplot2::labs(x = NULL, y = NULL)
}
