# Chart 00a animated for the LinkedIn carousel (scripts/trade_fence_explainer/15_animate_carousel.R). Pure.
#
# Clean energy and grid only, the headline's subject: the static chart's fuels facet and its all-technologies stage
# facet are left out so the 4:5 body reads on a phone. One panel on one $bn scale (the largest technology and the
# largest stage are about the same size), in two sections: the technologies (imports and exports, net balance at the
# right) and the supply-chain stages (each stage's share of clean-energy and grid imports at the right, Assembly
# highlighted). Values are written at the bar ends, so there is no x axis. Every position comes from the final data, so
# nothing moves except the bars growing and their values riding on them.
#
# Clock (t from 0 to 1): the technology rows and legend are there from the start; 0.03-0.41 the technology bars grow
# row by row, imports just ahead of exports, values counting up; 0.36-0.52 the net balances; 0.47-0.53 the stage
# section appears; 0.52-0.745 the stage bars grow; 0.70-0.82 the Assembly band and the import shares. Final from 0.82.
tfe_anim_00a <- function(d, t, family = "") {
  t <- tfe_clamp01(t)
  tech <- d$tech[!is.na(d$tech$imports_2026) & grepl("^Clean", d$tech$group), ]
  tech <- tech[order(-tech$imports_2026), ]
  stg <- d$stage[grepl("^Clean", d$stage$basket), ]
  stg <- stg[order(match(stg$stage, TFE_STAGES)), ]
  nt <- nrow(tech); ns <- nrow(stg)
  pt <- function(x) x / ggplot2::.pt  # text size in points to ggplot2 mm

  # --- layout: y runs up, one unit per row; x in $bn ---------------------------------------------------------------
  bar_h <- 0.36; off <- 0.19
  y_h1 <- 0
  y_t <- y_h1 - 0.95 - seq(0, nt - 1)
  y_h2 <- min(y_t) - 1.4
  y_s <- y_h2 - 0.95 - seq(0, ns - 1)
  ylim <- c(min(y_s) - 0.55, y_h1 + 0.5)
  big <- max(c(tech$imports_2026, tech$exports_2026, stg$imports_2026, stg$exports_2026)) / 1e9
  x_max <- 1.44 * big          # room after the longest bar for its value and the right-hand column
  u <- x_max / 286             # $bn per point of panel width (about 286 pt of panel in the 5.4 in body)
  gap <- 4 * u                 # row label to bar
  lab_pt <- 8.8; val_pt <- 7.8; head_pt <- 9.2; col_pt <- 7.8; net_pt <- 8.8

  # --- timing ------------------------------------------------------------------------------------------------------
  grow <- function(i, n, a, b) tfe_ease(tfe_stagger(t, i, n, a, b, 0.5))
  p_ti <- grow(seq_len(nt), nt, 0.03, 0.38); p_te <- grow(seq_len(nt), nt, 0.06, 0.41)
  a_net <- tfe_ease(tfe_stagger(t, seq_len(nt), nt, 0.38, 0.52, 0.45)); a_net_h <- tfe_ease(tfe_phase(t, 0.36, 0.42))
  a_s2 <- tfe_ease(tfe_phase(t, 0.47, 0.53))
  p_si <- grow(seq_len(ns), ns, 0.52, 0.72); p_se <- grow(seq_len(ns), ns, 0.545, 0.745)
  a_band <- tfe_ease(tfe_phase(t, 0.70, 0.78))
  a_sh <- tfe_ease(tfe_stagger(t, seq_len(ns), ns, 0.72, 0.82, 0.5)); a_sh_h <- tfe_ease(tfe_phase(t, 0.70, 0.76))
  lab_alpha <- function(p) tfe_clamp01(p / 0.25)   # a value fades in over the first quarter of its bar

  # --- marks ---------------------------------------------------------------------------------------------------------
  bars <- function(v, y, p, dy) data.frame(xmin = 0, xmax = v / 1e9 * p, ymin = y + dy - bar_h / 2, ymax = y + dy + bar_h / 2)
  vals <- function(v, y, p, dy) data.frame(x = v / 1e9 * p + 3 * u, y = y + dy, lab = tfe_bn_short(v * p), a = lab_alpha(p))
  imp <- rbind(bars(tech$imports_2026, y_t, p_ti, off), bars(stg$imports_2026, y_s, p_si, off))
  exp <- rbind(bars(tech$exports_2026, y_t, p_te, -off), bars(stg$exports_2026, y_s, p_se, -off))
  vl <- rbind(vals(tech$imports_2026, y_t, p_ti, off), vals(tech$exports_2026, y_t, p_te, -off),
              vals(stg$imports_2026, y_s, p_si, off), vals(stg$exports_2026, y_s, p_se, -off))

  is_asm <- stg$stage == "Assembly"
  rows <- data.frame(y = c(y_t, y_s), lab = c(unname(TFE_TECH_LABEL[tech$tech]), stg$stage),
                     a = c(rep(1, nt), rep(a_s2, ns)), face = c(rep("plain", nt), ifelse(is_asm, "bold", "plain")))
  net <- data.frame(y = y_t, a = a_net,
                    lab = paste0(ifelse(tech$balance_2026 < 0, "−", "+"), tfe_bn_short(abs(tech$balance_2026))))
  sh <- 100 * stg$import_share_of_basket
  share <- data.frame(y = y_s, a = a_sh, lab = ifelse(sh < 1, "<1%", paste0(round(sh), "%")),
                      face = ifelse(is_asm, "bold", "plain"), col = ifelse(is_asm, TFE_INK[["primary"]], TFE_INK[["secondary"]]))
  heads <- data.frame(x = c(0, 0, x_max, x_max), y = c(y_h1, y_h2, y_h1, y_h2), a = c(1, a_s2, a_net_h, a_sh_h),
                      lab = c("By technology", "By supply-chain stage", "Net balance", "Share of imports"),
                      hjust = c(0, 0, 1, 1), face = c("bold", "bold", "plain", "plain"),
                      size = pt(c(head_pt, head_pt, col_pt, col_pt)),
                      col = c(TFE_INK[["primary"]], TFE_INK[["primary"]], TFE_INK[["muted"]], TFE_INK[["muted"]]))
  # legend keys on the first header line, after "By technology"
  k0 <- 0.25 * x_max; kw <- 6.4 * u; ks <- 0.185 * x_max
  keys <- data.frame(xmin = k0 + c(0, ks), xmax = k0 + c(0, ks) + kw, ymin = y_h1 - bar_h / 2, ymax = y_h1 + bar_h / 2,
                     fill = unname(TFE_FLOW_COL[c("Imports", "Exports")]))
  keys_lab <- data.frame(x = keys$xmax + 3 * u, y = y_h1, lab = c("Imports", "Exports"))
  base <- data.frame(y = c(max(y_t), max(y_s)) + 0.45, yend = c(min(y_t), min(y_s)) - 0.45, a = c(1, a_s2))
  y_a <- y_s[is_asm]
  band <- data.frame(xmin = -(gap + 42 * u), xmax = x_max + 4 * u, ymin = y_a - 0.5, ymax = y_a + 0.5, a = a_band)

  ggplot2::ggplot() +
    ggplot2::geom_rect(data = band, ggplot2::aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, alpha = a),
                       fill = TFE_INK[["faint"]], colour = NA) +
    ggplot2::geom_segment(data = base, ggplot2::aes(x = 0, xend = 0, y = y, yend = yend, alpha = a),
                          colour = TFE_INK[["hairline"]], linewidth = 0.35) +
    ggplot2::geom_rect(data = imp, ggplot2::aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
                       fill = TFE_FLOW_COL[["Imports"]], colour = NA) +
    ggplot2::geom_rect(data = exp, ggplot2::aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
                       fill = TFE_FLOW_COL[["Exports"]], colour = NA) +
    ggplot2::geom_text(data = vl, ggplot2::aes(x = x, y = y, label = lab, alpha = a), hjust = 0, size = pt(val_pt),
                       colour = TFE_INK[["secondary"]], family = family) +
    ggplot2::geom_text(data = rows, ggplot2::aes(x = -gap, y = y, label = lab, alpha = a, fontface = face), hjust = 1,
                       size = pt(lab_pt), colour = TFE_INK[["primary"]], family = family) +
    ggplot2::geom_text(data = net, ggplot2::aes(x = x_max, y = y, label = lab, alpha = a), hjust = 1, size = pt(net_pt),
                       fontface = "bold", colour = TFE_INK[["primary"]], family = family) +
    ggplot2::geom_text(data = share, ggplot2::aes(x = x_max, y = y, label = lab, alpha = a, fontface = face, colour = col),
                       hjust = 1, size = pt(net_pt), family = family) +
    ggplot2::geom_text(data = heads, ggplot2::aes(x = x, y = y, label = lab, alpha = a, hjust = hjust, fontface = face,
                                                  size = size, colour = col), family = family) +
    ggplot2::geom_rect(data = keys, ggplot2::aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = fill), colour = NA) +
    ggplot2::geom_text(data = keys_lab, ggplot2::aes(x = x, y = y, label = lab), hjust = 0, size = pt(col_pt),
                       colour = TFE_INK[["secondary"]], family = family) +
    ggplot2::scale_alpha_identity() + ggplot2::scale_colour_identity() + ggplot2::scale_fill_identity() +
    ggplot2::scale_size_identity() +
    ggplot2::scale_x_continuous(breaks = NULL) +
    # the row labels as transparent axis text, only to reserve their width (the visible ones are the text layer)
    ggplot2::scale_y_continuous(breaks = rows$y, labels = rows$lab) +
    ggplot2::coord_cartesian(xlim = c(0, x_max), ylim = ylim, expand = FALSE, clip = "off") +
    ggplot2::labs(x = NULL, y = NULL) +
    tfe_theme(family = family) + tfe_no_grid() +
    ggplot2::theme(axis.text.x = ggplot2::element_blank(),
                   axis.text.y = ggplot2::element_text(colour = "transparent", size = lab_pt, margin = ggplot2::margin(r = 4)))
}
