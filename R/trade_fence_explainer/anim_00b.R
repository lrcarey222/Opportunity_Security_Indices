# Chart 00b animated for the LinkedIn carousel (scripts/trade_fence_explainer/15_animate_carousel.R). Pure.
#
# The static scatter (tfe_chart_00b) on the 4:5 body: change in US import value (x) against the change in China's share
# of US imports (y), bubble area = 2026 imports, technologies as circles and product groups as squares, the four
# quadrant names in the corners. Changes for the 4:5 frame: the legend moves into the empty right-hand side of the panel
# (the top legend row would take height from the panel); the x axis starts a little further left so the labels of the
# points just left of zero fit in their own quadrant; labels are placed by hand from the final positions (no ggrepel,
# whose layout changes frame to frame); the two largest falls in China's share (batteries, graphite) carry their 2024
# and 2026 shares under the name, since the social subtitle drops the static subtitle's batteries sentence.
#
# Clock (t from 0 to 1): axes and grid from the start; 0.00-0.11 the zero lines draw out from the origin; 0.04-0.20 the
# quadrant names fade in; 0.13-0.57 the six technologies leave the origin (no change) one after another and travel to
# their 2024-26 position, the bubble growing to its 2026 size, a faint trail behind it and the name fading in on
# arrival (grid and wind first: imports grew; batteries last: the exception, imports fell); 0.56-0.78 the three product
# groups the same way (graphite last, the longest fall). Trails fade just after arrival. Final from 0.84.
tfe_anim_00b <- function(d, t, family = "") {
  t <- tfe_clamp01(t)
  b <- d$rewiring
  b <- b[!is.na(b$imports_change_pct) & !is.na(b$china_share_change_pts) & !is.na(b$imports_2026), ]
  b$label <- ifelse(is.na(b$label), b$tech, b$label)
  pt <- function(x) x / ggplot2::.pt  # text size in points to ggplot2 mm
  sz_name <- pt(8.3); sz_small <- pt(7.6)

  # colour of `col` moved a share `w` of the way to `toward` (opaque fades that read the same on both grounds)
  mix <- function(col, toward, w) {
    n <- if (length(col) && length(w)) max(length(col), length(w)) else 0
    if (!n) return(character())
    a <-grDevices::col2rgb(rep_len(col, n)) / 255
    z <- grDevices::col2rgb(rep_len(toward, n)) / 255
    w <- rep(tfe_clamp01(rep_len(w, n)), each = 3)
    m <- a * (1 - w) + z * w
    grDevices::rgb(m[1, ], m[2, ], m[3, ])
  }
  ground <- TFE_INK[["surface"]]

  # --- fixed frame ---------------------------------------------------------------------------------------------------
  xl <- c(min(b$imports_change_pct, 0) - 23, max(b$imports_change_pct, 0) + 10)
  yl <- c(min(b$china_share_change_pts, 0) - 12.5, max(b$china_share_change_pts, 0) + 12)
  # approximate panel size in inches on the 4:5 body, to turn bubble radii into data units for label placement
  in_x <- 4.49 / diff(xl); in_y <- 3.3 / diff(yl)
  max_size <- 12; min_group_size <- 2.4
  b$size <- sqrt(b$imports_2026 / max(b$imports_2026)) * max_size
  b$size <- ifelse(b$kind == "Product group", pmax(b$size, min_group_size), b$size)
  r_in <- 0.375 * b$size * ggplot2::.pt / 72          # radius of a shape 21 point, inches
  b$rx <- r_in / in_x; b$ry <- r_in / in_y
  b$fill <- unname(TFE_REWIRING_KIND_COL[b$kind])
  b$shape <- ifelse(b$kind == "Product group", 22, 21)

  # --- order of arrival -------------------------------------------------------------------------------------------------
  tech_order <- c("Electric grid", "Wind", "Solar", "Electric vehicles", "Nuclear", "Batteries")
  group_order <- c("Permanent magnets", "Rare-earth compounds", "Graphite (natural and artificial)")
  rank_in <- function(lab, ord, imp) order(order(ifelse(is.na(match(lab, ord)), length(ord) + rank(-imp), match(lab, ord))))
  is_t <- b$kind != "Product group"
  b$seq <- NA_integer_
  b$seq[is_t] <- rank_in(b$label[is_t], tech_order, b$imports_2026[is_t])
  b$seq[!is_t] <- rank_in(b$label[!is_t], group_order, b$imports_2026[!is_t])
  win <- function(i, n, a, bb, dd) {
    s <- a + (i - 1) / max(n - 1, 1) * (bb - a) * (1 - dd)
    cbind(s, s + (bb - a) * dd)
  }
  nt <- sum(is_t); ng <- sum(!is_t)
  w <- matrix(NA_real_, nrow(b), 2)
  if (nt) w[is_t, ] <- win(b$seq[is_t], nt, 0.13, 0.57, 0.36)
  if (ng) w[!is_t, ] <- win(b$seq[!is_t], ng, 0.56, 0.78, 0.6)
  b$p <- tfe_phase(t, w[, 1], w[, 2])
  b$trail_fade <- tfe_phase(t, w[, 2], w[, 2] + 0.06)

  # --- labels: positions from the final data --------------------------------------------------------------------------
  # anchor (lx, ly), justification, an optional leader to the point; names right of the point unless placed here
  x <- b$imports_change_pct; y <- b$china_share_change_pts
  b$lx <- x + b$rx + 1.8; b$ly <- y; b$hj <- 0; b$vj <- 0.5; b$leader <- FALSE
  b$name <- b$label
  set <- function(lab, lx, ly, hj, vj, leader = FALSE, name = lab) {
    i <- which(b$label == lab)
    if (length(i)) {
      b$lx[i] <<- lx[i]; b$ly[i] <<- ly[i]; b$hj[i] <<- hj; b$vj[i] <<- vj; b$leader[i] <<- leader; b$name[i] <<- name
    }
  }
  set("Wind", x, y + b$ry + 0.7, 0.5, 0)
  set("Solar", x + 0.8, y + b$ry + 0.7, 0, 0)   # right of the zero line, not across it
  set("Electric vehicles", x + 7.5, y - b$ry - 2, 0, 1, leader = TRUE)
  set("Nuclear", x - 9.5, y + 3.2, 1, 0.5, leader = TRUE)
  set("Permanent magnets", x - 2.4, y - 0.9, 1, 0.5, name = "Permanent\nmagnets")
  set("Rare-earth compounds", x - 2.4, y, 1, 0.5)
  # a name to the right of a point just left of zero starts clear of the zero line
  b$lx <- ifelse(x < 0 & b$hj == 0, pmax(b$lx, 2.4), b$lx)
  # the largest falls in China's share carry the 2024 and 2026 shares on a second line
  b$extra <- ifelse(abs(y) >= 20 & !is.na(b$china_share_2024) & !is.na(b$china_share_2026),
                    sprintf("China's share %.0f%% → %.0f%%", 100 * b$china_share_2024, 100 * b$china_share_2026), NA)
  has_x <- !is.na(b$extra)
  b$ex_y <- b$ly - 1.9
  b$ly[has_x] <- b$ly[has_x] + 1.7
  # leaders: from just beside the label to just outside the point, along the line between them
  gx <- ifelse(b$hj == 1, 0.6, ifelse(b$hj == 0, -0.6, 0))
  gy <- ifelse(b$vj == 1, 0.5, ifelse(b$vj == 0, -0.5, 0))
  b$sx <- b$lx + gx; b$sy <- b$ly + gy
  ux <- (b$sx - x) * in_x; uy <- (b$sy - y) * in_y; un <- sqrt(ux^2 + uy^2)
  b$ex <- x + ux / un * (r_in + 0.015) / in_x; b$ey <- y + uy / un * (r_in + 0.015) / in_y

  # --- this frame ---------------------------------------------------------------------------------------------------------
  pe <- tfe_ease(b$p)
  on <- b$p > 0
  pts <- b[on, ]
  pts$cx <- pts$imports_change_pct * pe[on]
  pts$cy <- pts$china_share_change_pts * pe[on]
  pts$cs <- pts$size * (0.25 + 0.75 * tfe_ease_out(pts$p))
  pts$ca <- TFE_BUBBLE_ALPHA * tfe_phase(pts$p, 0, 0.18)
  pts <- pts[order(-pts$size), ]                      # smaller bubbles on top
  # trail from the origin to the bubble's edge (not its centre, which shows through a translucent bubble)
  tr <- pts[pts$trail_fade < 1, ]
  tr_len <- sqrt((tr$cx * in_x)^2 + (tr$cy * in_y)^2)
  tr_cut <- 1 - (0.375 * tr$cs * ggplot2::.pt / 72) / pmax(tr_len, 1e-9)
  tr <- tr[tr_cut > 0, ]; tr_cut <- tr_cut[tr_cut > 0]
  tr$tx <- tr$cx * tr_cut; tr$ty <- tr$cy * tr_cut
  tr$col <- mix(tr$fill, ground, 0.45 + 0.55 * tr$trail_fade)
  lab_a <- tfe_phase(b$p, 0.72, 1)
  lb <- b[lab_a > 0, ]; la <- lab_a[lab_a > 0]
  lb$col <- mix(TFE_INK[["primary"]], ground, 1 - la)
  lb$col2 <- mix(TFE_INK[["secondary"]], ground, 1 - la)
  lb$lcol <- mix(TFE_INK[["muted"]], ground, 1 - la)
  ld <- lb[lb$leader, ]
  ex <- lb[!is.na(lb$extra), ]

  z0 <- tfe_ease(tfe_phase(t, 0, 0.11))
  zl <- data.frame(x = c(xl[1] * z0, 0), xend = c(xl[2] * z0, 0), y = c(0, yl[1] * z0), yend = c(0, yl[2] * z0))
  zl <- zl[z0 > 0, ]
  q <- data.frame(x = c(xl[2], xl[1], xl[1], xl[2]), y = c(yl[2], yl[2], yl[1], yl[1]), hj = c(1, 0, 0, 1), vj = c(1, 1, 0, 0),
                  lab = c("Deepening dependence", "Concentration despite contraction",
                          "Diversification through\ncontraction / substitution", "Diversification during expansion"))
  qa <- tfe_stagger(t, seq_len(4), 4, 0.04, 0.20, 0.5)
  q$col <- mix(TFE_INK[["muted"]], ground, 1 - qa)
  q <- q[qa > 0, ]
  # legend in the empty right-hand side: the circle key with the technologies, the square key with the product groups
  lgx <- xl[1] + 0.61 * diff(xl); lgy <- yl[1] + 0.47 * diff(yl)
  lg <- data.frame(x = c(lgx, lgx + 0.2 * diff(xl)), y = lgy, lab = c("Technology", "Product group"),
                   shape = c(21, 22), fill = unname(TFE_REWIRING_KIND_COL[c("Technology", "Product group")]),
                   a = c(tfe_phase(t, 0.12, 0.19), tfe_phase(t, 0.545, 0.6)))
  lg$col <- mix(TFE_INK[["secondary"]], ground, 1 - lg$a)
  lg <- lg[lg$a > 0, ]

  lab_pct <- function(v) paste0(ifelse(v > 0, "+", ""), v, "%")
  lab_pts <- function(v) paste0(ifelse(v > 0, "+", ""), v, " pts")
  g <- ggplot2::ggplot() +
    ggplot2::geom_blank(data = data.frame(x = xl, y = yl), ggplot2::aes(x = x, y = y))
  if (nrow(zl)) g <- g + ggplot2::geom_segment(data = zl, ggplot2::aes(x = x, y = y, xend = xend, yend = yend),
                                               colour = TFE_INK[["muted"]], linewidth = 0.4)
  if (nrow(q)) g <- g + ggplot2::geom_label(data = q, ggplot2::aes(x = x, y = y, label = lab, hjust = hj, vjust = vj, colour = col),
                                           size = sz_small, fill = ground, label.size = 0, label.r = grid::unit(0, "lines"),
                                           label.padding = grid::unit(0.12, "lines"), fontface = "italic", lineheight = 0.92,
                                           family = family)
  if (nrow(tr)) g <- g + ggplot2::geom_segment(data = tr, ggplot2::aes(x = 0, y = 0, xend = tx, yend = ty, colour = col),
                                               linewidth = 0.6, lineend = "round")
  if (nrow(pts)) g <- g + ggplot2::geom_point(data = pts, ggplot2::aes(x = cx, y = cy, size = cs, fill = fill, shape = shape, alpha = ca),
                                              colour = ground, stroke = 0.5)
  if (nrow(lg)) g <- g +
    ggplot2::geom_point(data = lg, ggplot2::aes(x = x, y = y, fill = fill, shape = shape, alpha = a), size = 3.4, colour = ground, stroke = 0.4) +
    ggplot2::geom_text(data = lg, ggplot2::aes(x = x + 0.022 * diff(xl), y = y, label = lab, colour = col), hjust = 0, size = sz_small,
                       family = family)
  if (nrow(ld)) g <- g + ggplot2::geom_segment(data = ld, ggplot2::aes(x = sx, y = sy, xend = ex, yend = ey, colour = lcol),
                                               linewidth = 0.3)
  if (nrow(lb)) g <- g + ggplot2::geom_label(data = lb, ggplot2::aes(x = lx, y = ly, label = name, hjust = hj, vjust = vj, colour = col),
                                            size = sz_name, fill = ground, label.size = 0, label.r = grid::unit(0, "lines"),
                                            label.padding = grid::unit(0.08, "lines"), lineheight = 0.9, family = family)
  if (nrow(ex)) g <- g + ggplot2::geom_label(data = ex, ggplot2::aes(x = lx, y = ex_y, label = extra, hjust = hj, colour = col2),
                                            size = sz_small, fill = ground, label.size = 0, label.r = grid::unit(0, "lines"),
                                            label.padding = grid::unit(0.05, "lines"), family = family)
  g +
    ggplot2::scale_colour_identity() + ggplot2::scale_fill_identity() + ggplot2::scale_shape_identity() +
    ggplot2::scale_size_identity() + ggplot2::scale_alpha_identity() +
    ggplot2::scale_x_continuous(labels = lab_pct, breaks = seq(0, 25 * floor(xl[2] / 25), 25), limits = xl, expand = c(0, 0)) +
    ggplot2::scale_y_continuous(labels = lab_pts, breaks = seq(20 * ceiling(yl[1] / 20), 0, 20), limits = yl, expand = c(0, 0)) +
    ggplot2::labs(x = "Change in US import value, January-August 2024 to 2026", y = "Change in China's share of US imports") +
    tfe_theme(family = family) +
    ggplot2::theme(legend.position = "none", axis.title.x = ggplot2::element_text(margin = ggplot2::margin(t = 4)),
                   axis.title.y = ggplot2::element_text(margin = ggplot2::margin(r = 4)))
}
