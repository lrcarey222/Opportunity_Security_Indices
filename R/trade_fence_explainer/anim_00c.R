# Chart 00c animated for the LinkedIn carousel (scripts/trade_fence_explainer/15_animate_carousel.R). Pure.
# A date cursor sweeps the timeline from January 2024 to the end of 2026: the axis is drawn behind it, each trade
# window shades as the cursor crosses it (its label appearing over it), and each key measure drops its dot, grows its
# stem and fades in its label as the cursor reaches its date. The cursor fades out at the snapshot; the finished chart
# holds from t = 0.85.
#
# Layout for the 4:5 body (5.4 in wide, about 3.7 in tall): flag labels (two lines of text beside the top of the stem)
# on lanes above and below the axis, placed once from the final data by a small exhaustive search (tfe_00c_place), so
# nothing moves between frames; the lanes are then spaced to fill the height. Events after the latest Census month keep
# the static chart's dashed stems, and a short note placed by the same search says so (the social subtitle drops that
# sentence of the static subtitle). Window labels sit over the shading, the dates directly under it.

# Geometry of the body in inches. The card gives the chart the full 5.4 in width less the plot margins of
# tfe_social_body (12 + 14 pt), and about 3.7 in of height less the date axis, so the y scale is set in inches;
# char_w is a generous Roboto advance per character at label_pt (measured: up to 0.0585 in at 8.5 pt, on lines with
# capitals and slashes).
TFE_00C_GEOM <- list(panel_w = 5.04, panel_h = 3.46, label_pt = 8.5, note_pt = 7.6, char_w = 0.06, label_h = 0.218,
                     lane_base = 0.12, max_pitch = 0.5, header_h = 0.21, flag_gap = 0.035, lanes = 4, left_cost = 1.1,
                     x_from = "2023-12-01", x_to = "2027-01-20")

# Two-line label: break at the space that best balances the lines, favouring a break after ":" or ";" (so "China 301:"
# stays a heading rather than "China 301: EVs" / "100%; ...").
tfe_00c_wrap <- function(s) {
  if (nchar(s) <= 12) return(s)
  sp <- gregexpr(" ", s, fixed = TRUE)[[1]]
  if (sp[1] < 0) return(s)
  cost <- vapply(sp, function(p) max(p - 1, nchar(s) - p) - 5 * grepl("[:;]$", substr(s, 1, p - 1)), numeric(1))
  p <- sp[which.min(cost)]
  paste0(substr(s, 1, p - 1), "\n", substr(s, p + 1, nchar(s)))
}

# Side (1 above, -1 below), lane and flag direction (1 text to the right of the stem, -1 to the left) for each item,
# in inches: `anchor` is where the label hangs from, `stem` the stem's x (NA for an item with no stem, such as a note),
# `w` the text width, `flags` the allowed directions (0 either, 1 or -1 only that one), `home` the trade window the
# event falls in (0 none, NA for an item to which windows do not apply), windows given by `win_lo`/`win_hi`. The
# cheapest placement in which no two labels on a lane overlap and no stem runs through a label nearer the axis. Cost:
# one per lane away from the axis, `left_cost` per left-pointing flag, and `win_cost` when a label sits over a window
# its event is not in, or mostly outside the window its event is in (either would suggest the wrong window at a
# glance). Exhaustive depth-first search with a bound, rightmost item first (the crowded end of the timeline settles
# first, which keeps the search to a few thousand nodes); deterministic.
tfe_00c_place <- function(anchor, stem, w, flags, x_min, x_max, lanes = 4, gap = 0.035, pad = 0.12, pad_stem = 0.07,
                          left_cost = 1.1, home = rep(NA, length(anchor)), win_lo = numeric(), win_hi = numeric(),
                          win_cost = 1.5, max_nodes = 1e5) {
  ord <- order(-anchor)
  anchor <- anchor[ord]; stem <- stem[ord]; w <- w[ord]; flags <- flags[ord]; home <- home[ord]
  sx <- ifelse(is.na(stem), Inf, stem)                                 # a missing stem never crosses anything
  n <- length(anchor)
  opts <- expand.grid(lane = seq_len(lanes), side = c(1, -1), flag = c(1, -1))
  base <- (opts$lane - 1) + 0.02 * (opts$side == -1)
  # per item: each option's extent and cost (Inf when not allowed), and the options in cost order
  A <- B <- C <- matrix(0, n, nrow(opts))
  O <- vector("list", n)
  for (i in seq_len(n)) {
    A[i, ] <- ifelse(opts$flag == 1, anchor[i], anchor[i] - gap - w[i])
    B[i, ] <- ifelse(opts$flag == 1, anchor[i] + gap + w[i], anchor[i])
    ci <- base + if (flags[i] == 0) left_cost * (opts$flag == -1) else 0
    if (!is.na(home[i]))
      for (v in seq_along(win_lo)) {
        ov <- pmax(0, pmin(B[i, ], win_hi[v]) - pmax(A[i, ], win_lo[v]))
        ci <- ci + win_cost * (if (home[i] == v) ov < 0.5 * (B[i, ] - A[i, ]) else ov > 0.08)
      }
    ci[(flags[i] != 0 & opts$flag != flags[i]) | A[i, ] < x_min | B[i, ] > x_max] <- Inf
    C[i, ] <- ci
    O[[i]] <- order(ci, opts$lane, -opts$side)[seq_len(sum(is.finite(ci)))]
  }
  o_side <- opts$side; o_lane <- opts$lane; o_flag <- opts$flag
  best <- NULL; best_cost <- Inf; nodes <- 0
  side <- integer(n); lane <- integer(n); fl <- integer(n); a <- numeric(n); b <- numeric(n)
  rec <- function(i, cost) {
    nodes <<- nodes + 1
    if (i > n) { best <<- data.frame(side = side, lane = lane, flag = fl, a = a, b = b); best_cost <<- cost; return(invisible()) }
    if (nodes > max_nodes) return(invisible())
    prev <- seq_len(i - 1)
    for (o in O[[i]]) {
      oc <- cost + C[i, o]
      if (oc >= best_cost) break                                         # the options are in cost order
      ai <- A[i, o]; bi <- B[i, o]; s <- o_side[o]; k <- o_lane[o]
      j <- prev[side[prev] == s]
      if (length(j)) {
        lj <- lane[j]
        if (any(lj == k & ai < b[j] + pad & a[j] < bi + pad) ||               # labels on one lane overlap
            any(lj < k & sx[i] > a[j] - pad_stem & sx[i] < b[j] + pad_stem) ||  # my stem crosses a nearer label
            any(lj >= k & sx[j] > ai - pad_stem & sx[j] < bi + pad_stem)) next  # a stem as long or longer crosses my label
      }
      side[i] <<- s; lane[i] <<- k; fl[i] <<- o_flag[o]; a[i] <<- ai; b[i] <<- bi
      rec(i + 1, oc)
    }
    invisible()
  }
  rec(1, 0)
  if (is.null(best)) stop("tfe_00c_place: no placement without overlaps; raise `lanes`.")
  best$nodes <- nodes
  best$cost <- best_cost
  best[order(ord), ]
}

# Everything that does not depend on t: events with label positions, the windows, the note, the y limits.
tfe_00c_layout <- function(tl, windows, G = TFE_00C_GEOM) {
  k <- tl[toupper(tl$key_event) == "TRUE", ]
  k$date <- as.Date(k$date)
  k <- k[order(k$date), ]
  latest <- as.Date(windows$latest)
  x_from <- as.Date(G$x_from); x_to <- as.Date(G$x_to)
  dpi <- as.numeric(x_to - x_from) / G$panel_w                       # days per inch
  k$lab <- vapply(k$short_label, tfe_00c_wrap, character(1), USE.NAMES = FALSE)
  nch <- function(s) vapply(strsplit(s, "\n", fixed = TRUE), function(l) max(nchar(l)), numeric(1))
  k$w <- nch(k$lab) * G$char_w
  k$x_in <- as.numeric(k$date - x_from) / dpi
  k$future <- k$date > latest
  note <- paste0("Dashed: after the latest\ntrade data (", format(latest, "%b %Y"), ")")
  has_note <- any(k$future)
  x_max <- G$panel_w + 0.03                                             # labels may run a little into the right margin
  w_lo <- as.numeric(as.Date(windows$start) - x_from) / dpi
  w_hi <- as.numeric(as.Date(windows$end) - x_from) / dpi
  home <- vapply(k$x_in, function(x) { v <- which(x >= w_lo & x <= w_hi); if (length(v)) v[1] else 0L }, integer(1))
  anchor <- c(k$x_in, if (has_note) x_max)
  pl <- tfe_00c_place(anchor, stem = c(k$x_in, if (has_note) NA), w = c(k$w, if (has_note) nch(note) * G$char_w * G$note_pt / G$label_pt),
                      flags = c(rep(0, nrow(k)), if (has_note) -1), x_min = 0.03, x_max = x_max, lanes = G$lanes, gap = G$flag_gap,
                      left_cost = G$left_cost, home = c(home, if (has_note) NA), win_lo = w_lo, win_hi = w_hi)
  ka <- max(c(1, pl$lane[pl$side == 1])); kb <- max(c(1, pl$lane[pl$side == -1]))
  edge <- G$lane_base + G$label_h + 0.1                                 # nearest label plus clearance to the band edge
  pitch <- if (ka + kb > 2) min(G$max_pitch, (G$panel_h - G$header_h - 2 * edge) / (ka + kb - 2)) else G$max_pitch
  bottom <- G$lane_base + (pl$lane - 1) * pitch                         # label edge nearer the axis
  pl$stem_end <- pl$side * (bottom + G$label_h)                         # the stem runs the full height of its label
  pl$lab_y <- ifelse(pl$side == 1, bottom + G$label_h, -bottom)         # text top
  ev <- seq_len(nrow(k))
  k$side <- pl$side[ev]; k$lane <- pl$lane[ev]; k$flag <- pl$flag[ev]; k$stem_end <- pl$stem_end[ev]; k$lab_y <- pl$lab_y[ev]
  k$lab_x <- k$date + k$flag * G$flag_gap * dpi
  k$hjust <- ifelse(k$flag == 1, 0, 1)
  top <- G$lane_base + (ka - 1) * pitch + edge
  bot <- -(G$lane_base + (kb - 1) * pitch + edge)
  spare <- G$panel_h - (top + G$header_h - bot)                          # left over when the pitch is capped
  list(events = k, windows = data.frame(xmin = as.Date(windows$start), xmax = as.Date(windows$end), lab = windows$label),
       note = if (has_note) list(label = note, x = x_from + x_max * dpi, y = pl$lab_y[nrow(pl)]) else NULL,
       top = top, bot = bot, ylim = c(bot - spare / 2, top + G$header_h + spare / 2), x_from = x_from, x_to = x_to,
       dpi = dpi, latest = latest)
}

# The layout is the same for every frame and its search takes 1-2 s, so it is kept for the last input seen (it
# depends only on its arguments, so every frame is still a function of t alone).
TFE_00C_MEMO <- new.env(parent = emptyenv())
tfe_00c_layout_memo <- function(tl, windows, G = TFE_00C_GEOM) {
  key <- paste(c(tl$date, tl$key_event, tl$short_label, unlist(windows), unlist(G)), collapse = "\r")
  if (!identical(TFE_00C_MEMO$key, key)) {
    TFE_00C_MEMO$layout <- tfe_00c_layout(tl, windows, G)
    TFE_00C_MEMO$key <- key
  }
  TFE_00C_MEMO$layout
}

tfe_anim_00c <- function(d, t, family = "") {
  G <- TFE_00C_GEOM
  L <- tfe_00c_layout_memo(d$timeline, d$win, G)
  k <- L$events; w <- L$windows
  ink <- TFE_INK
  pt <- ggplot2::.pt
  num <- function(x) as.numeric(x)
  # clock: the cursor runs from the first window's start to the end of 2026 over t = 0.03 ... 0.78 (linear in time,
  # so the crowding of 2025-26 reads as speed)
  t0 <- 0.03; t1 <- 0.78
  s_from <- num(as.Date("2024-01-01")); s_to <- num(as.Date("2026-12-31"))
  D <- s_from + tfe_phase(t, t0, t1) * (s_to - s_from)
  k$t_hit <- t0 + (num(k$date) - s_from) / (s_to - s_from) * (t1 - t0)
  u <- (t - k$t_hit) / 0.075                                            # each event's own clock, about 0.45 s
  k$dot <- tfe_ease_out(u / 0.3)
  k$stem <- tfe_ease((u - 0.1) / 0.5)
  k$alpha <- tfe_ease((u - 0.45) / 0.55)
  shown <- k[k$dot > 0, ]
  ax_end <- D + tfe_phase(t, t1, t1 + 0.05) * (num(L$x_to) - s_to)      # the axis is drawn behind the cursor
  cur_a <- tfe_phase(t, 0, t0) * (1 - tfe_phase(t, t1, t1 + 0.06))
  # windows shade up to the cursor; their labels fade in over the second half of each window
  w$shade_to <- pmin(pmax(D, num(w$xmin)), num(w$xmax))
  mid <- (num(w$xmin) + num(w$xmax)) / 2
  w$alpha <- tfe_ease((D - mid) / (num(w$xmax) - mid))
  years <- seq(as.Date("2024-01-01"), as.Date("2027-01-01"), by = "year")
  brk <- seq(as.Date("2024-01-01"), as.Date("2027-01-01"), by = "6 months")
  brk_lab <- ifelse(format(brk, "%m") == "01", format(brk, "%Y"), format(brk, "%b"))
  y0 <- L$ylim[1]

  p <- ggplot2::ggplot() +
    ggplot2::annotate("rect", xmin = w$xmin, xmax = as.Date(w$shade_to), ymin = y0, ymax = L$top, fill = TFE_WINDOW_FILL, colour = NA) +
    ggplot2::annotate("segment", x = years, xend = years, y = y0, yend = L$top, colour = ink[["grid"]], linewidth = 0.3) +
    ggplot2::annotate("segment", x = L$x_from, xend = L$x_to, y = 0, yend = 0, colour = ink[["hairline"]], linewidth = 0.45) +
    ggplot2::annotate("segment", x = L$x_from, xend = as.Date(ax_end), y = 0, yend = 0, colour = ink[["secondary"]], linewidth = 0.6)
  # the cursor sits under the marks and text, so a label it passes over stays readable
  if (cur_a > 0)
    p <- p + ggplot2::annotate("segment", x = as.Date(D), xend = as.Date(D), y = y0, yend = L$top,
                               colour = TFE_CARD_SIGNAL, linewidth = 0.6, alpha = cur_a)
  for (i in seq_len(nrow(w)))
    if (w$alpha[i] > 0)
      p <- p + ggplot2::annotate("text", x = w$xmin[i] + (w$xmax[i] - w$xmin[i]) / 2, y = L$top + 0.05, label = w$lab[i], vjust = 0,
                                 size = 8 / pt, colour = ink[["secondary"]], alpha = w$alpha[i], family = family)
  if (!is.null(L$note)) {
    note_a <- tfe_ease((D - num(L$latest)) / 45)
    if (note_a > 0)
      p <- p + ggplot2::annotate("text", x = L$note$x, y = L$note$y, label = L$note$label, hjust = 1, vjust = 1, lineheight = 0.95,
                                 size = G$note_pt / pt, colour = ink[["muted"]], alpha = note_a, family = family)
  }
  if (nrow(shown)) {
    shown$yend <- shown$stem * shown$stem_end
    for (fut in c(FALSE, TRUE)) {
      s <- shown[shown$future == fut & shown$stem > 0, ]
      if (nrow(s)) p <- p + ggplot2::geom_segment(data = s, ggplot2::aes(x = date, xend = date, y = 0, yend = yend),
                                                  colour = ink[["muted"]], linewidth = 0.35, linetype = if (fut) "22" else "solid")
    }
    p <- p + ggplot2::geom_point(data = shown, ggplot2::aes(x = date, y = 0, size = 2 * dot), colour = ink[["primary"]])
    lab <- shown[shown$alpha > 0, ]
    if (nrow(lab)) p <- p + ggplot2::geom_text(data = lab, ggplot2::aes(x = lab_x, y = lab_y, label = lab, hjust = hjust, alpha = alpha),
                                               vjust = 1, size = G$label_pt / pt, lineheight = 0.95, colour = ink[["primary"]], family = family)
  }
  p +
    ggplot2::scale_size_identity() + ggplot2::scale_alpha_identity() +
    ggplot2::scale_x_date(breaks = brk, labels = brk_lab) +
    ggplot2::coord_cartesian(xlim = c(L$x_from, L$x_to), ylim = L$ylim, expand = FALSE, clip = "off") +
    ggplot2::labs(x = NULL, y = NULL) +
    tfe_theme(family = family) + tfe_no_grid() +
    ggplot2::theme(axis.text.y = ggplot2::element_blank(),
                   axis.text.x = ggplot2::element_text(size = 8, colour = ink[["secondary"]], margin = ggplot2::margin(t = 3)))
}
