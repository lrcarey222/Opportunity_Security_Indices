# Figure 1, three yards with variable fences: the conceptual framework diagram (pure, no IO).
#
# Two versions drawn in ggplot on an inch grid (x 0..6.5 = the card body width, y 0..H):
#   A  fig01a: the small-yard / high-fence metaphor extended to three progressively larger yards, each fence drawn at
#      its usual height with dashed alternative heights, so the drawing itself says fence height is adjustable.
#   B  fig01b: the three objectives as a table, and beside it (below) a separate continuum of intervention intensity.
#
# Every word on the diagram comes from fig01_content(): the SPEC table (objective, policy question, test of success),
# the Explorer vocabulary (dashboard/src/content/vocabulary.ts, dashboard/src/fence/components/kit.tsx) and short forms of
# OSI's policy-design instruments (config/posture_policy_design.csv), which fig01_check_sources() verifies against the
# CSV so no instrument is invented. The content table is the plotted-data CSV.
#
# Yard widths are illustrative (narrow / more expansive / default), never counts of technologies.

FIG01_YARDS <- c("small", "medium", "large")

# Short instrument labels used on the diagram and the OSI policy-design text each one abbreviates.
# variant + column + the exact instrument string (one item of the ";"-separated list, or the fence_posture text).
FIG01_INSTRUMENTS <- data.frame(
  key = c("low_remedies", "low_forced_labour", "low_standards",
          "mod_sunset_tariffs", "mod_procurement", "mod_screening",
          "high_trusted_source", "high_export_controls", "high_adversary_source",
          "gate_trusted_vendor", "gate_licensing", "gate_coinvest",
          "build_small", "build_medium", "build_large"),
  variant = c("deploy", "deploy", "deploy",
              "compete_catch_up", "compete_preserve", "compete_catch_up",
              "secure_control", "secure_input", "secure_input",
              "secure_control", "compete_catch_up", "secure_input",
              "secure_input", "compete_catch_up", "deploy"),
  column = c("fence_instruments", "fence_instruments", "fence_instruments",
             "fence_instruments", "fence_instruments", "fence_instruments",
             "fence_instruments", "fence_instruments", "fence_instruments",
             "gate_instruments", "gate_instruments", "gate_instruments",
             "build_instruments", "build_instruments", "build_instruments"),
  osi_text = c("Anti-dumping or countervailing duties where dumping or subsidy is genuine",
               "Forced-labour import restrictions",
               "Basic security and safety standards",
               "Targeted, time-limited tariffs or domestic-content rules with published sunset dates",
               "Conditional, performance-based procurement",
               "Selective inbound investment screening (conditions, not exclusion)",
               "Trusted-source requirement for firmware, communications and remote-access functions",
               "Export controls on critical process technology and equipment",
               "Adversary-source restrictions in critical uses, phased in as trusted supply qualifies",
               "Trusted-vendor certification open to allied and foreign firms that meet it",
               "Licensing and joint ventures with capability transfer",
               "Allied co-investment and offtake",
               "Diversified, qualified supply from trusted producers (offtake, public finance, allied agreements)",
               "Time-limited production incentives tied to capability milestones",
               "Enabling infrastructure (grid, ports, transport, charging)"),
  short = c("Trade remedies where dumping or subsidy is genuine",
            "Forced-labour import restrictions",
            "Basic security and safety standards",
            "Time-limited tariffs or content rules with sunset dates",
            "Conditional, performance-based procurement",
            "Investment screening with conditions",
            "Trusted-source requirements for control functions",
            "Export controls on critical process technology",
            "Adversary-source limits, phased in",
            "Trusted-vendor certification open to allies",
            "Licensing and joint ventures that transfer technology",
            "Allied co-investment and offtake",
            "Qualified trusted supply",
            "Milestone-tied production incentives",
            "Enabling infrastructure"),
  stringsAsFactors = FALSE)

# Check that every abbreviated instrument is an instrument OSI's policy design actually lists. Returns the table with
# the OSI fence and gate level of the variant it came from (an empty `problem` column means verified).
fig01_check_sources <- function(ppd) {
  out <- FIG01_INSTRUMENTS
  out$fence_level <- NA_character_; out$gate_level <- NA_character_; out$problem <- ""
  for (i in seq_len(nrow(out))) {
    r <- ppd[ppd$posture_variant == out$variant[i], , drop = FALSE]
    if (nrow(r) != 1) { out$problem[i] <- "variant missing"; next }
    items <- trimws(strsplit(r[[out$column[i]]], ";", fixed = TRUE)[[1]])
    if (!out$osi_text[i] %in% items) out$problem[i] <- "instrument text not found"
    out$fence_level[i] <- r$fence_level; out$gate_level[i] <- r$gate_level
  }
  out
}

# The diagram's text table (one row per text element). `inst`: fig01_check_sources() output.
fig01_content <- function(inst) {
  s <- function(k) inst$short[inst$key == k]
  row <- function(section, yard, field, text, source) data.frame(section = section, yard = yard, field = field, text = text,
                                                                 source = source, stringsAsFactors = FALSE)
  spec <- "SPEC section 5, Figure 1 table"
  voc <- "dashboard/src/content/vocabulary.ts + fence/components/kit.tsx"
  ppd <- function(keys) paste0("config/posture_policy_design.csv (", paste(unique(inst$variant[inst$key %in% keys]), collapse = ", "), ")")
  rbind(
    # the three yards
    row("yard", FIG01_YARDS, "name", c("Small yard", "Medium yard", "Large yard"), voc),
    row("yard", FIG01_YARDS, "objective", c("Security", "Competitiveness", "Deployment"), spec),
    row("yard", FIG01_YARDS, "scope", c("Narrowly defined", "More expansive", "The default for most mature technologies"), "SPEC section 5, Figure 1 (text below the table)"),
    row("yard", FIG01_YARDS, "policy_question", c("Can a foreign actor disrupt a critical function?",
                                                   "Is there a capability worth building or preserving?",
                                                   "Is domestic production worth its additional cost?"), spec),
    row("yard", FIG01_YARDS, "test_of_success", c("Ability to withstand disruption",
                                                   "Sustained learning, innovation and competitiveness",
                                                   "Affordable, diversified access"), spec),
    # fence (protect) and build (promote), usual fence and gate as OSI's policy design sets them
    row("yard", FIG01_YARDS, "usual_fence", c("High and narrow, around the vulnerable layer or input",
                                               "Calibrated and temporary",
                                               "Low, baseline safeguards only"),
        c("paraphrase of config/posture_policy_design.csv fence_posture (secure_control, secure_input)",
          "paraphrase of config/posture_policy_design.csv fence_posture (compete_catch_up, compete_preserve)",
          "paraphrase of config/posture_policy_design.csv fence_posture (deploy)")),
    row("yard", FIG01_YARDS, "build", c(s("build_small"), s("build_medium"), s("build_large")), ppd(c("build_small", "build_medium", "build_large"))),
    row("yard", FIG01_YARDS, "gate", c("Selective gate", "Open gate", "Wide-open gate"),
        "config/posture_policy_design.csv gate_level (secure_* selective, compete_* open, deploy wide_open)"),
    row("principle", "all", "gates_a", "Selective gates let in what each objective needs: trusted sourcing, technology transfer and investment",
        ppd(c("gate_trusted_vendor", "gate_licensing", "gate_coinvest"))),
    # intensity continuum (version B)
    row("intensity", "all", "level_low", "Low", "OSI fence_level"),
    row("intensity", "all", "level_moderate", "Moderate", "OSI fence_level"),
    row("intensity", "all", "level_high", "High", "OSI fence_level"),
    row("intensity", "all", "examples_low", paste(s("low_remedies"), s("low_forced_labour"), s("low_standards"), sep = " | "), ppd(c("low_remedies"))),
    row("intensity", "all", "examples_moderate", paste(s("mod_sunset_tariffs"), s("mod_procurement"), s("mod_screening"), sep = " | "),
        ppd(c("mod_sunset_tariffs", "mod_procurement"))),
    row("intensity", "all", "examples_high", paste(s("high_trusted_source"), s("high_export_controls"), s("high_adversary_source"), sep = " | "),
        ppd(c("high_trusted_source", "high_export_controls"))),
    row("intensity", "all", "rule", "Set the fence at the minimum effective intervention for the yard's objective", "SPEC section 1"),
    # cross-cutting principles
    row("principle", "all", "protect_promote_title", "Protect and promote", "SPEC section 5, Figure 1"),
    row("principle", "all", "protect_promote", "A fence protects what a build creates: R&D, finance, workforce, suppliers and infrastructure", ppd(c("build_medium"))),
    row("principle", "all", "gates_title", "Selective gates", "SPEC section 5, Figure 1"),
    row("principle", "all", "gates", "Let in what the objective needs: trusted sourcing, technology transfer and investment", ppd(c("gate_trusted_vendor", "gate_licensing", "gate_coinvest"))),
    row("principle", "all", "over_time_title", "Reassess over time", "SPEC section 5, Figure 1"),
    row("principle", "all", "over_time_b", "Yard placement and fence height both change as risks, capabilities and costs change", "OSI policy design: exit_condition, review_interval_years"),
    row("principle", "all", "affordability", "Affordability constrains every yard: each fence and build has a cost, paid by buyers, taxpayers or slower deployment", "SPEC section 5, Figure 1"),
    row("principle", "all", "affordability_b", "Costs to buyers, taxpayers and deployment generally rise with intensity: affordability constrains every yard", "SPEC section 5, Figure 1"),
    row("principle", "all", "over_time", "Placement and fence height change over time, as risks, capabilities and costs change: reassess both", "OSI policy design: exit_condition, review_interval_years"),
    row("note", "all", "adjustable", "Dashed lines: the same fence set higher or lower. Height is chosen separately from the yard, at the minimum effective level.", "SPEC section 1"),
    row("note", "all", "not_counts", "Box widths are illustrative: the small yard is narrowly defined, the large yard the default for most mature technologies. They are not counts.", "SPEC section 5, Figure 1")
  )
}

fig01_get <- function(ct, field, yard = "all") ct$text[ct$field == field & ct$yard == yard]
fig01_wrap <- function(x, width) vapply(x, function(z) paste(strwrap(z, width), collapse = "\n"), character(1), USE.NAMES = FALSE)
fig01_nlines <- function(x) lengths(regmatches(x, gregexpr("\n", x))) + 1

# A blank inch-grid canvas whose top edge is y = 0 (content is laid out downwards, so the height follows the content).
fig01_canvas <- function(bottom, W = 6.5) {
  ggplot2::ggplot() + ggplot2::coord_cartesian(xlim = c(0, W), ylim = c(bottom, 0), expand = FALSE, clip = "off") +
    ggplot2::theme_void() + ggplot2::theme(plot.margin = ggplot2::margin(0, 0, 0, 0),
                                           plot.background = ggplot2::element_rect(fill = NA, colour = NA))
}
FIG01_LINE <- 0.135   # line pitch (in) of 7.6 pt Roboto at lineheight 1.05, measured on the rendered card

# A fence in side elevation: posts across [x0, x1], two rails, a gate gap of width `gate` centred at `gx`, standing on
# ground y0 with height h. Returns a data frame of segments.
fig01_fence_segments <- function(x0, x1, y0, h, gate, gx = (x0 + x1) / 2, step = 0.2) {
  n <- max(2, round((x1 - x0) / step)); px <- seq(x0, x1, length.out = n + 1)
  g0 <- gx - gate / 2; g1 <- gx + gate / 2
  px <- px[(px <= g0 - 0.08 | px >= g1 + 0.08) | px %in% c(x0, x1)]; px <- sort(unique(c(px, g0, g1)))
  posts <- data.frame(x = px, xend = px, y = y0, yend = y0 + h, kind = ifelse(px %in% c(g0, g1), "gatepost", "post"))
  rail <- function(yy) data.frame(x = c(x0, g1), xend = c(g0, x1), y = yy, yend = yy, kind = "rail")
  rbind(posts, rail(y0 + h * 0.92))   # one rail: a mid rail collided with the dashed alternative heights (QC)
}

fig01_txt <- function(family, ink) function(x, y, label, size = 7.6, col = ink[["primary"]], hjust = 0, vjust = 1, fam = family,
                                            face = "plain", lh = 1.05)
  ggplot2::annotate("text", x = x, y = y, label = label, size = yf_pt(size), colour = col, hjust = hjust, vjust = vjust,
                    family = fam, fontface = face, lineheight = lh)

# Full-width band with a coloured edge, a small caps label and text. Returns list(layers, bottom).
fig01_band <- function(txt, y, label, text, edge, fill, L, R, ink, wrap = 96) {
  body <- fig01_wrap(text, wrap); nl <- fig01_nlines(body); h <- 0.13 + nl * FIG01_LINE
  list(layers = list(
    ggplot2::annotate("rect", xmin = L, xmax = R, ymin = y - h, ymax = y, fill = fill, colour = NA),
    ggplot2::annotate("rect", xmin = L, xmax = L + 0.035, ymin = y - h, ymax = y, fill = edge, colour = NA),
    txt(L + 0.12, y - h / 2, label, size = 7, col = ink[["muted"]], vjust = 0.5, face = "bold"),
    txt(1.32, y - h / 2, body, vjust = 0.5)), bottom = y - h)
}

# ---- Version A: three yards, the fence metaphor ------------------------------------------------------------------
fig01a_plot <- function(ct, family = "", family_medium = family) {
  W <- 6.5; L <- 0.2; R <- 6.3; colw <- (R - L) / 3; cx <- L + colw * (0:2) + colw / 2
  yard_w <- c(small = 0.78, medium = 1.3, large = 1.86)       # illustrative widths only (narrow / wider / widest)
  fence_h <- c(small = 1.02, medium = 0.64, large = 0.30)      # usual heights (OSI fence_level high / moderate / low)
  gate_w <- c(small = 0.2, medium = 0.34, large = 0.66)        # OSI gate_level selective / open / wide open
  ink <- YF_INK; txt <- fig01_txt(family, ink)
  ground <- -2.06
  layers <- list()
  add <- function(...) layers <<- c(layers, list(...))
  for (k in seq_along(FIG01_YARDS)) {
    y <- FIG01_YARDS[k]; col <- YF_YARD[[y]]; tint <- YF_YARD_TINT[[y]]
    x0 <- cx[k] - yard_w[[y]] / 2; x1 <- cx[k] + yard_w[[y]] / 2; gx <- x0 + yard_w[[y]] * 0.66
    add(txt(cx[k], -0.02, toupper(fig01_get(ct, "name", y)), size = 7.2, col = col, hjust = 0.5, face = "bold"),
        txt(cx[k], -0.18, fig01_get(ct, "objective", y), size = 10.5, hjust = 0.5, fam = family_medium),
        txt(cx[k], -0.40, fig01_get(ct, "scope", y), size = 7.2, col = ink[["muted"]], hjust = 0.5))
    alt <- setdiff(fence_h, fence_h[[y]])
    add(ggplot2::annotate("segment", x = x0, xend = x1, y = ground + alt * 0.92, yend = ground + alt * 0.92,
                          colour = col, linewidth = 0.45, linetype = "22", alpha = 0.8),
        ggplot2::annotate("segment", x = x1 + 0.1, xend = x1 + 0.1, y = ground + 0.1, yend = ground + 1.02, colour = ink[["muted"]],
                          linewidth = 0.35, arrow = grid::arrow(ends = "both", length = grid::unit(0.045, "in"), type = "closed")),
        ggplot2::annotate("rect", xmin = x0, xmax = x1, ymin = ground - 0.1, ymax = ground, fill = tint, colour = col, linewidth = 0.4))
    bx <- x0 + 0.14
    add(ggplot2::annotate("rect", xmin = bx, xmax = bx + 0.17, ymin = ground, ymax = ground + 0.13, fill = col, colour = NA),
        ggplot2::annotate("polygon", x = c(bx - 0.02, bx + 0.085, bx + 0.19), y = c(ground + 0.13, ground + 0.22, ground + 0.13), fill = col, colour = NA))
    fs <- fig01_fence_segments(x0, x1, ground, fence_h[[y]], gate_w[[y]], gx = gx)
    add(ggplot2::geom_segment(data = fs, ggplot2::aes(x = x, xend = xend, y = y, yend = yend, linewidth = kind),
                              colour = col, lineend = "butt", inherit.aes = FALSE),
        ggplot2::annotate("segment", x = gx, xend = gx, y = ground - 0.11, yend = ground - 0.17, colour = ink[["muted"]], linewidth = 0.3),
        txt(gx, ground - 0.19, fig01_get(ct, "gate", y), size = 7, col = ink[["secondary"]], hjust = 0.5))
  }
  add(ggplot2::scale_linewidth_manual(values = c(post = 0.55, gatepost = 1.2, rail = 0.7), guide = "none"))
  # callout above the large yard's low fence
  add(txt(cx[3] - yard_w[["large"]] / 2, -0.6, fig01_wrap(fig01_get(ct, "adjustable"), 46), size = 7, col = ink[["secondary"]], lh = 1.0))
  # fence / build pointers on the small yard
  x0s <- cx[1] - yard_w[["small"]] / 2
  add(txt(x0s - 0.33, ground + 0.95, "Fence\n(protect)", size = 7, col = ink[["secondary"]], hjust = 0.5, vjust = 0.5, lh = 0.95),
      ggplot2::annotate("segment", x = x0s - 0.13, xend = x0s - 0.01, y = ground + 0.92, yend = ground + 0.9, colour = ink[["muted"]], linewidth = 0.3),
      txt(x0s - 0.33, ground + 0.4, "Build\n(promote)", size = 7, col = ink[["secondary"]], hjust = 0.5, vjust = 0.5, lh = 0.95),
      ggplot2::annotate("segment", x = x0s - 0.12, xend = x0s + 0.12, y = ground + 0.32, yend = ground + 0.19, colour = ink[["muted"]], linewidth = 0.3))
  # text rows
  fb <- vapply(FIG01_YARDS, function(y) paste0(fig01_wrap(paste0("Fence: ", fig01_get(ct, "usual_fence", y)), 40), "\n",
                                               fig01_wrap(paste0("Build, e.g.: ", fig01_get(ct, "build", y)), 40)), character(1))
  rows <- list(list("POLICY QUESTION", fig01_wrap(vapply(FIG01_YARDS, function(y) fig01_get(ct, "policy_question", y), character(1)), 40)),
               list("TEST OF SUCCESS", fig01_wrap(vapply(FIG01_YARDS, function(y) fig01_get(ct, "test_of_success", y), character(1)), 40)),
               list("USUAL FENCE AND BUILD", fb))
  ytop <- ground - 0.47; rtop <- ytop
  for (r in rows) {
    nl <- max(fig01_nlines(r[[2]]))
    for (k in 1:3) {
      xl0 <- L + colw * (k - 1) + if (k == 1) 0 else 0.1
      add(txt(xl0, ytop, r[[1]], size = 7, col = ink[["muted"]], face = "bold"), txt(xl0, ytop - 0.13, r[[2]][k]))
    }
    ytop <- ytop - 0.13 - nl * FIG01_LINE - 0.1
  }
  add(ggplot2::annotate("segment", x = L + colw * 1:2, xend = L + colw * 1:2, y = rtop + 0.02, yend = ytop + 0.08,
                        colour = ink[["hairline"]], linewidth = 0.3))
  b1 <- fig01_band(txt, ytop - 0.02, "AFFORDABILITY", fig01_get(ct, "affordability"), ink[["primary"]], ink[["faint"]], L, R, ink)
  b2 <- fig01_band(txt, b1$bottom - 0.05, "GATES", fig01_get(ct, "gates_a"), ink[["muted"]], ink[["faint"]], L, R, ink)
  b3 <- fig01_band(txt, b2$bottom - 0.05, "OVER TIME", fig01_get(ct, "over_time"), ink[["muted"]], ink[["faint"]], L, R, ink)
  bottom <- b3$bottom - 0.02
  p <- Reduce(`+`, c(b1$layers, b2$layers, b3$layers), Reduce(`+`, layers, fig01_canvas(bottom, W)))
  attr(p, "height") <- -bottom
  p
}

# ---- Version B: objectives + a separate intensity continuum -------------------------------------------------------
fig01b_plot <- function(ct, family = "", family_medium = family) {
  W <- 6.5; L <- 0.2; R <- 6.3; ink <- YF_INK; txt <- fig01_txt(family, ink)
  layers <- list(); add <- function(...) layers <<- c(layers, list(...))
  sec <- function(y, n, label) add(txt(L, y, n, size = 9.5, col = YF_COL[["accent"]], fam = family_medium),
                                   txt(L + 0.19, y, label, size = 9.5, fam = family_medium))
  # ---- 1: the yards
  sec(-0.02, "1", "Yard placement sets the objective")
  hy <- -0.32; cq <- 2.25; ctst <- 4.6
  add(txt(L, hy, "YARD AND OBJECTIVE", size = 7, col = ink[["muted"]], face = "bold"),
      txt(cq, hy, "POLICY QUESTION", size = 7, col = ink[["muted"]], face = "bold"),
      txt(ctst, hy, "TEST OF SUCCESS", size = 7, col = ink[["muted"]], face = "bold"))
  rh <- 0.43; ry <- hy - 0.14
  plot_w <- c(small = 0.22, medium = 0.4, large = 0.62)   # illustrative, not counts
  for (k in seq_along(FIG01_YARDS)) {
    yd <- FIG01_YARDS[k]; col <- YF_YARD[[yd]]; top <- ry - (k - 1) * rh; mid <- top - rh / 2
    add(ggplot2::annotate("segment", x = L, xend = R, y = top, yend = top, colour = ink[["hairline"]], linewidth = 0.3),
        ggplot2::annotate("rect", xmin = L, xmax = L + plot_w[[yd]], ymin = mid - 0.08, ymax = mid + 0.08,
                          fill = YF_YARD_TINT[[yd]], colour = col, linewidth = 0.5),
        txt(0.95, mid + 0.075, toupper(fig01_get(ct, "name", yd)), size = 7, col = col, vjust = 0.5, face = "bold"),
        txt(0.95, mid - 0.07, fig01_get(ct, "objective", yd), size = 9.5, vjust = 0.5, fam = family_medium),
        txt(cq, mid, fig01_wrap(fig01_get(ct, "policy_question", yd), 40), size = 7.8, vjust = 0.5),
        txt(ctst, mid, fig01_wrap(fig01_get(ct, "test_of_success", yd), 32), size = 7.8, vjust = 0.5))
  }
  yb <- ry - 3 * rh
  add(ggplot2::annotate("segment", x = L, xend = R, y = yb, yend = yb, colour = ink[["hairline"]], linewidth = 0.3),
      txt(L, yb - 0.08, fig01_wrap(fig01_get(ct, "not_counts"), 120), size = 7, col = ink[["muted"]]))
  # ---- 2: the intensity continuum (neutral ink, deliberately not the yard colours)
  y2 <- yb - 0.42
  sec(y2, "2", "Fence height sets the intensity of intervention, chosen separately")
  add(txt(L + 0.19, y2 - 0.22, fig01_get(ct, "rule"), col = ink[["secondary"]]))
  barx0 <- L; barx1 <- R - 0.16; bary <- y2 - 0.66; bh <- 0.1
  n <- 80; xs <- seq(barx0, barx1, length.out = n + 1)
  ramp <- grDevices::colorRampPalette(c(ink[["grid"]], ink[["primary"]]))(n)
  add(ggplot2::annotate("rect", xmin = xs[-(n + 1)], xmax = xs[-1] + 0.002, ymin = bary - bh / 2, ymax = bary + bh / 2, fill = ramp, colour = NA),
      ggplot2::annotate("polygon", x = c(barx1, barx1 + 0.16, barx1), y = c(bary - 0.1, bary, bary + 0.1), fill = ink[["primary"]], colour = NA))
  stops <- c(low = 1.0, moderate = 3.15, high = 5.3); colx <- c(low = L, moderate = 2.3, high = 4.45)
  maxl <- 0
  for (lv in names(stops)) {
    ex <- strsplit(fig01_get(ct, paste0("examples_", lv)), " | ", fixed = TRUE)[[1]]
    exl <- paste0("• ", gsub("\n", "\n   ", fig01_wrap(ex, 35), fixed = TRUE)); body <- paste(exl, collapse = "\n")
    maxl <- max(maxl, fig01_nlines(body))
    add(ggplot2::annotate("point", x = stops[[lv]], y = bary, shape = 21, size = 2.6, fill = ink[["surface"]], colour = ink[["primary"]], stroke = 0.6),
        txt(stops[[lv]], bary + 0.14, fig01_get(ct, paste0("level_", lv)), size = 8.6, hjust = 0.5, vjust = 0, fam = family_medium),
        txt(colx[[lv]], bary - 0.16, body, size = 7.2, col = ink[["secondary"]], lh = 1.08))
  }
  wy <- bary - 0.16 - maxl * 0.128 - 0.16
  add(ggplot2::annotate("polygon", x = c(barx0, barx1, barx1), y = c(wy, wy - 0.07, wy + 0.07), fill = ink[["muted"]], colour = NA),
      txt(barx0, wy - 0.12, fig01_get(ct, "affordability_b"), size = 7.4, col = ink[["secondary"]]))
  # ---- 3: principles
  y3 <- wy - 0.44
  sec(y3, "3", "Across all three yards")
  gap <- 0.1; bw <- (R - L - 2 * gap) / 3; bt <- y3 - 0.25
  pr <- c("protect_promote", "gates", "over_time_b")
  bodies <- fig01_wrap(vapply(pr, function(f) fig01_get(ct, f), character(1)), 36)
  bhh <- 0.32 + max(fig01_nlines(bodies)) * 0.13
  for (k in 1:3) {
    xb <- L + (k - 1) * (bw + gap)
    add(ggplot2::annotate("rect", xmin = xb, xmax = xb + bw, ymin = bt - bhh, ymax = bt, fill = ink[["faint"]], colour = NA),
        ggplot2::annotate("rect", xmin = xb, xmax = xb + 0.035, ymin = bt - bhh, ymax = bt, fill = ink[["muted"]], colour = NA),
        txt(xb + 0.11, bt - 0.08, fig01_get(ct, paste0(sub("_b$", "", pr[k]), "_title")), size = 8, fam = family_medium),
        txt(xb + 0.11, bt - 0.25, bodies[k], size = 7.2, col = ink[["secondary"]]))
  }
  bottom <- bt - bhh - 0.02
  p <- Reduce(`+`, layers, fig01_canvas(bottom, W))
  attr(p, "height") <- -bottom
  p
}

# The plotted text, as published on each version (for the chart CSVs).
fig01_plotted <- function(ct, version = c("A", "B")) {
  version <- match.arg(version)
  keep <- if (version == "A") c("name", "objective", "scope", "policy_question", "test_of_success", "usual_fence", "build", "gate",
                                "adjustable", "gates_a", "affordability", "over_time")
          else c("name", "objective", "policy_question", "test_of_success", "not_counts", "level_low", "level_moderate", "level_high",
                 "examples_low", "examples_moderate", "examples_high", "rule", "affordability_b", "protect_promote_title",
                 "protect_promote", "gates_title", "gates", "over_time_title", "over_time_b")
  out <- ct[ct$field %in% keep, , drop = FALSE]
  out$version <- version
  out[, c("version", "section", "yard", "field", "text", "source")]
}
