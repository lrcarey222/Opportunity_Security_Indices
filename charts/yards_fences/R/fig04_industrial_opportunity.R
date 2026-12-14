# Figure 4: Strategic Industrial Value versus US Competitive Position (pure: no IO).
#
# Reads the canonical strategic position table (one row per country x technology x six-stage node; the posture run
# pinned in PLAN.md) and draws, for the United States, the two dimensions the canonical choice reads most directly:
#   x  cp_contender_pct            Competitive Position placed among the node's contenders (economies with >= 0.5% of
#                                  world supply); the column the rule reads (decision_engine.R sp_choice_high_cp())
#   y  strategic_industrial_value  the prize the rule reads (strategic_value.R; fixed score scale since 2026-11-17)
#   size  world exports of the node's HS6 basket, 2022-24 benchmark (the benchmark's world denominator, recovered as
#         trade_benchmark_exports / trade_benchmark_share of the US row); a trade-based proxy for market size
#   colour + shape  strategic_choice as stored (never recomputed here)
# The choice also reads supply-chain need, the credible-pathway test, the large-yard case, the market-only cap,
# contender status and the capability floor, so the chart draws the two thresholds as reference lines only, never
# as quadrants. Nothing here defines a new metric.

FIG04_FOSSIL <- c("Coal", "Oil", "Gas")
FIG04_PRODUCING <- c("Extraction", "Refining", "Components", "Assembly", "Recovery")
FIG04_CHOICE_ORDER <- c("secure", "preserve", "catch_up", "partner", "watch", "not_assessed")
# Explorer vocabulary (dashboard/src/content/vocabulary.ts CHOICE_NAME; Watch = "low domestic priority").
FIG04_CHOICE_LABEL <- c(secure = "Secure (security override)", preserve = "Preserve", catch_up = "Catch Up",
                        partner = "Partner", watch = "Watch (keep open, buy competitively)", not_assessed = "Not assessed")
FIG04_CHOICE_SHORT <- c(secure = "Secure", preserve = "Preserve", catch_up = "Catch Up", partner = "Partner",
                        watch = "Watch", not_assessed = "Not assessed")
# Redundant shape per choice (filled shapes take fill; not assessed is hollow).
FIG04_CHOICE_SHAPE <- c(secure = 24, preserve = 21, catch_up = 23, partner = 22, watch = 21, not_assessed = 1)
FIG04_STAGE_WORD <- c(Extraction = "extraction", Refining = "refining & processing", Components = "components",
                      Assembly = "assembly & equipment", Recovery = "recovery & recycling")
FIG04_TECH_SHORT <- c(Batteries = "Battery", `Electric Grid` = "Grid", `Electric Vehicles` = "EV", Solar = "Solar",
                      Wind = "Wind", Nuclear = "Nuclear", Geothermal = "Geothermal", `Green Hydrogen` = "Hydrogen",
                      Coal = "Coal", Oil = "Oil", Gas = "Gas")
FIG04_STAGE_SHORT <- c(Extraction = "extraction", Refining = "refining", Components = "components",
                       Assembly = "assembly", Recovery = "recycling")

# Choice colours: the Explorer's VERB_COLOR (dashboard/src/posture/grammar.ts), adapted for the white ground where the
# light fills (Catch Up, Partner) need a darker outline. Watch uses neutral grey (the Explorer memo's white-ground
# Watch, MemoDocument.tsx). Takes the ground's ink from the caller.
fig04_choice_style <- function(ground = "white", ink) {
  w <- ground == "white"
  fill <- c(secure = "#f58229", preserve = if (w) "#1889b0" else "#3fa5cd", catch_up = "#b4e7fe",
            partner = "#55c4c5", watch = if (w) "#9ca3af" else "#7d8b99", not_assessed = NA)
  line <- if (w) c(secure = "#b45309", preserve = "#016787", catch_up = "#1889b0", partner = "#2a9d9e",
                   watch = "#6b7280", not_assessed = ink[["placeholder"]])
          else c(secure = ink[["surface"]], preserve = ink[["surface"]], catch_up = ink[["surface"]],
                 partner = ink[["surface"]], watch = "#d1d5db", not_assessed = ink[["placeholder"]])
  text <- if (w) c(secure = "#b45309", preserve = "#016787", catch_up = "#1889b0", partner = "#1f7f80",
                   watch = "#4b5563", not_assessed = ink[["muted"]])
          else c(secure = "#f9a463", preserve = "#8fd0ea", catch_up = "#b4e7fe", partner = "#7fd6d6",
                 watch = "#d1d5db", not_assessed = ink[["muted"]])
  list(fill = fill, line = line, text = text)
}

# Thresholds from the decision_framework block of config/strategic_position.yml (passed in as a list).
fig04_thresholds <- function(df) {
  sv <- df$strategic_value %||% list()
  list(prize = df$prize_threshold %||% 0.6, need = df$need_threshold %||% 0.67, cp = df$cp_preserve_pct %||% 0.75,
       score = sv$score_threshold %||% 0.3658, gate = sv$gate %||% 0.5, cap = (df$prize_threshold %||% 0.6) - (sv$cap_margin %||% 0.01),
       weights = unlist(sv$weights %||% list(market = 1, commons = 1, option = 1)))
}
`%||%` <- function(a, b) if (is.null(a)) b else a

# One row per US producing-stage node with the fields the figure uses, and the role of each row in the figure.
# role: plotted (assessed, position measured), no_position (assessed, Competitive Position not measured: drawn in a
# side strip, never at 0), not_assessed_cp (not assessed but both axes measured), not_assessed_nocp (omitted, listed
# in notes), fossil (excluded from the main charts, reported in notes), deployment rows are dropped before this.
fig04_prep <- function(tbl, iso = "USA", fossil = FIG04_FOSSIL) {
  u <- tbl[tbl$iso3 %in% iso & tbl$supply_chain %in% FIG04_PRODUCING, , drop = FALSE]
  keep <- c("iso3", "tech", "supply_chain", "strategic_choice", "yard", "yard_rollup", "yard_fence_scope", "yard_children",
            "competitive_position_score", "competitive_position_percentile", "cp_contender_pct", "cp_contender_basis",
            "cp_n_contenders", "cp_is_contender", "cp_high", "t3_capability_lo", "strategic_industrial_value", "siv_score",
            "siv_market", "siv_commons", "siv_option", "siv_cap", "siv_commons_n", "siv_option_n", "industrial_opportunity",
            "supply_chain_need", "need_high", "prize_high", "pathway_credible", "catch_up_anchor_type", "large_yard_case",
            "large_yard_n", "large_yard_floor", "security_rationale", "decision_step", "decision_borderline",
            "posture_confidence", "greenfield_option", "trade_benchmark_exports", "trade_benchmark_share",
            "trade_benchmark_period", "trade_benchmark_source", "choice_reason")
  keep <- intersect(keep, names(u))
  d <- as.data.frame(u[, keep, drop = FALSE], stringsAsFactors = FALSE)
  d$strategic_choice[is.na(d$strategic_choice)] <- "not_assessed"
  ok <- !is.na(d$trade_benchmark_exports) & !is.na(d$trade_benchmark_share) & d$trade_benchmark_share > 0
  d$world_exports_usd <- ifelse(ok, d$trade_benchmark_exports / d$trade_benchmark_share, NA_real_)
  d$fossil <- d$tech %in% fossil
  has_x <- !is.na(d$cp_contender_pct)
  has_y <- !is.na(d$strategic_industrial_value)
  assessed <- d$strategic_choice != "not_assessed"
  d$role <- ifelse(d$fossil, "fossil",
            ifelse(assessed & has_x & has_y, "plotted",
            ifelse(assessed & !has_x & has_y, "no_position",
            ifelse(!assessed & has_x & has_y, "not_assessed_cp", "not_assessed_nocp"))))
  d$capped <- d$siv_cap %in% "market_only"
  # a Secure (small-yard) layer inside a cell whose own stage row is not Secure
  d$secure_child <- vapply(d$yard_children, function(j) !is.na(j) && grepl('"choice":"secure"', j, fixed = TRUE), logical(1))
  d$secure_layers <- vapply(d$yard_children, function(j) {
    if (is.na(j)) return(NA_character_)
    x <- tryCatch(jsonlite::fromJSON(j), error = function(e) NULL)
    if (is.null(x) || !nrow(as.data.frame(x))) return(NA_character_)
    x <- as.data.frame(x)
    s <- x$label[x$choice %in% "secure"]
    if (!length(s)) NA_character_ else paste(s, collapse = "; ")
  }, character(1))
  d$label <- paste0(FIG04_TECH_SHORT[d$tech], " ", FIG04_STAGE_SHORT[d$supply_chain])
  d$node <- paste(d$tech, d$supply_chain, sep = " | ")
  d$choice_label <- FIG04_CHOICE_LABEL[d$strategic_choice]
  rownames(d) <- NULL
  d
}

# QC: the stored choice agrees with the canonical rule (decision_engine.R sp_choice_rule()) applied to the stored
# rule inputs (need_high, prize_high, cp_high, pathway_credible, large_yard_case, Secure). Returns the rows that
# disagree (expected: none). Secure and not assessed are taken as stored.
fig04_rule_check <- function(d, position_first = TRUE) {
  a <- d[!d$strategic_choice %in% c("secure", "not_assessed"), , drop = FALSE]
  hn <- a$need_high %in% TRUE; hp <- a$prize_high %in% TRUE; ch <- a$cp_high %in% TRUE; pw <- a$pathway_credible %in% "yes"
  ly <- a$large_yard_case %in% TRUE & !(position_first & ch)
  exp <- ifelse(ly, "watch", ifelse(hp & ch, "preserve", ifelse(hp & pw, "catch_up", ifelse(hp & hn, "partner",
         ifelse(hp, "watch", ifelse(hn & ch, "preserve", ifelse(hn, "partner", "watch")))))))
  a$expected <- exp
  a[a$expected != a$strategic_choice, c("node", "strategic_choice", "expected"), drop = FALSE]
}

# The SIV decomposition: each family's equal-weight contribution to siv_score (weights from config; the score is
# their weighted mean, so the contributions sum to siv_score exactly where all three are observed).
fig04_decomp <- function(d, weights = c(market = 1, commons = 1, option = 1)) {
  w <- weights[c("market", "commons", "option")] / sum(weights[c("market", "commons", "option")])
  long <- do.call(rbind, lapply(c("market", "commons", "option"), function(f) {
    data.frame(node = d$node, label = d$label, family = f, value = d[[paste0("siv_", f)]],
               contribution = w[[f]] * d[[paste0("siv_", f)]], stringsAsFactors = FALSE)
  }))
  long$family <- factor(long$family, levels = c("market", "commons", "option"))
  long
}

FIG04_FAMILY_LABEL <- c(market = "Market (demand growth, investment momentum, home market)",
                        commons = "Industrial commons (curated learning attributes)",
                        option = "Future option (curated leap-ahead tests)")
fig04_family_cols <- function(ground = "white") {
  if (ground == "white") c(market = "#016787", commons = "#7f9a1f", option = "#c08a00")
  else c(market = "#8fd0ea", commons = "#a3b63b", option = "#e6b422")
}

# Bubble scatter. d: rows to draw (roles plotted / no_position / not_assessed_cp); lab: node ids to label (with
# optional second-line notes in d$note); th: fig04_thresholds(). Strip at x = strip_x holds rows with no position.
fig04_scatter <- function(d, lab, th, ink, ground, family = "", label_pt = 7, max_size = 11,
                          size_breaks = c(1e10, 1e11, 5e11), strip_x = -0.13, ylim = c(0.30, 0.92),
                          show_na = TRUE, pos = NULL, callout = NULL, repel_seed = 4, secure_ring = TRUE) {
  st <- fig04_choice_style(ground, ink)
  d$x <- ifelse(d$role == "no_position", strip_x, d$cp_contender_pct)
  d$y <- d$strategic_industrial_value
  d$choice <- factor(d$strategic_choice, levels = FIG04_CHOICE_ORDER)
  na <- d[d$role == "not_assessed_cp", , drop = FALSE]
  pts <- d[d$role %in% c("plotted", "no_position"), , drop = FALSE]
  pts <- pts[order(-pts$world_exports_usd), , drop = FALSE]
  present <- FIG04_CHOICE_ORDER[FIG04_CHOICE_ORDER %in% c(as.character(pts$choice), if (show_na && nrow(na)) "not_assessed")]
  ref_col <- ink[["muted"]]
  p <- ggplot2::ggplot() +
    # strip for "position not measured"
    ggplot2::annotate("rect", xmin = strip_x - 0.075, xmax = strip_x + 0.075, ymin = -Inf, ymax = Inf,
                      fill = ink[["faint"]], colour = NA) +
    ggplot2::annotate("text", x = strip_x, y = ylim[1] + 0.005, label = "Position\nnot\nmeasured", family = family,
                      size = yf_pt(6.6), colour = ink[["muted"]], vjust = 0, lineheight = 0.9) +
    ggplot2::geom_hline(yintercept = th$prize, colour = ref_col, linewidth = 0.35, linetype = "22") +
    ggplot2::geom_vline(xintercept = th$cp, colour = ref_col, linewidth = 0.35, linetype = "22") +
    ggplot2::annotate("text", x = strip_x, y = th$prize + 0.006, label = sprintf("Prize bar\n%.2f", th$prize), hjust = 0.5, lineheight = 0.9,
                      vjust = 0, family = family, size = yf_pt(6.8), colour = ref_col) +
    ggplot2::annotate("text", x = th$cp + 0.01, y = ylim[1] + 0.008, label = "Top quarter\nof contenders", hjust = 0, vjust = 0,
                      family = family, size = yf_pt(6.8), colour = ref_col, lineheight = 0.9)
  if (show_na && nrow(na)) {
    p <- p + ggplot2::geom_point(data = na, ggplot2::aes(x = .data$cp_contender_pct, y = .data$y, shape = "not_assessed",
                                                        colour = "not_assessed", fill = "not_assessed"),
                                 size = 1.9, stroke = 0.5)
  }
  p <- p +
    ggplot2::geom_point(data = pts, ggplot2::aes(x = .data$x, y = .data$y, size = .data$world_exports_usd,
                                                 fill = .data$choice, colour = .data$choice, shape = .data$choice),
                        stroke = 0.45, alpha = 0.92) +
    { if (secure_ring && any(pts$secure_child & pts$strategic_choice != "secure"))
        ggplot2::geom_point(data = pts[pts$secure_child & pts$strategic_choice != "secure", , drop = FALSE],
                            ggplot2::aes(x = .data$x, y = .data$y, size = .data$world_exports_usd),
                            shape = 21, fill = NA, colour = st$fill[["secure"]], stroke = 1.1, show.legend = FALSE) } +
    ggplot2::scale_size_area(max_size = max_size, breaks = size_breaks, limits = c(0, NA),
                             labels = function(v) yf_usd(v), name = "World exports of the node's basket") +
    ggplot2::scale_fill_manual(values = st$fill, breaks = present, labels = FIG04_CHOICE_LABEL[present], drop = FALSE,
                               na.value = NA, name = NULL) +
    ggplot2::scale_colour_manual(values = st$line, breaks = present, labels = FIG04_CHOICE_LABEL[present], drop = FALSE,
                                 name = NULL) +
    ggplot2::scale_shape_manual(values = FIG04_CHOICE_SHAPE, breaks = present, labels = FIG04_CHOICE_LABEL[present],
                                drop = FALSE, name = NULL)
  lb <- d[d$node %in% lab, , drop = FALSE]
  if (nrow(lb)) {
    lb$txt <- if ("note" %in% names(lb)) ifelse(is.na(lb$note) | !nzchar(lb$note), lb$label, paste0(lb$label, "\n", lb$note)) else lb$label
    lb$tcol <- st$text[as.character(lb$strategic_choice)]
    lb$tcol[lb$role == "not_assessed_cp"] <- ink[["muted"]]
    if (!is.null(pos)) {
      # hand-placed labels (pos: node, lx, ly, hj); a leader line from the point to the label anchor, drawn under
      # the label's ground-coloured box so it stops at the text
      m <- match(lb$node, pos$node)
      if (anyNA(m)) stop("fig04_scatter(): no label position for ", paste(lb$node[is.na(m)], collapse = ", "))
      lb$lx <- pos$lx[m]; lb$ly <- pos$ly[m]; lb$hj <- pos$hj[m]
      p <- p + ggplot2::geom_segment(data = lb, ggplot2::aes(x = .data$x, y = .data$y, xend = .data$lx, yend = .data$ly),
                                     colour = ink[["muted"]], linewidth = 0.25)
      # leader lines go under the bubbles (just above the strip's background) so they stop at each mark's edge
      k <- length(p$layers)
      p$layers <- c(p$layers[1], p$layers[k], p$layers[-c(1, k)])
      p <- p + ggplot2::geom_label(data = lb, ggplot2::aes(x = .data$lx, y = .data$ly, label = .data$txt, hjust = .data$hj),
                            colour = lb$tcol, fill = ink[["surface"]], family = family, size = yf_pt(label_pt),
                            lineheight = 0.92, label.size = 0, label.padding = ggplot2::unit(0.6, "pt"),
                            label.r = ggplot2::unit(0, "pt"), vjust = 0.5)
    } else {
      p <- p + ggrepel::geom_text_repel(
        data = lb, ggplot2::aes(x = .data$x, y = .data$y, label = .data$txt), colour = lb$tcol, family = family,
        size = yf_pt(label_pt), lineheight = 0.92, seed = repel_seed, box.padding = 0.32, point.padding = 0.25,
        min.segment.length = 0.15, segment.size = 0.25, segment.colour = ink[["muted"]], max.overlaps = Inf,
        xlim = c(strip_x - 0.07, 1.06), ylim = c(ylim[1] + 0.035, ylim[2] - 0.005))
    }
  }
  if (!is.null(callout)) {
    p <- p + ggplot2::annotate("segment", x = callout$seg[1], y = callout$seg[2], xend = callout$seg[3], yend = callout$seg[4],
                               colour = ink[["muted"]], linewidth = 0.25) +
      ggplot2::annotate("label", x = callout$x, y = callout$y, label = callout$label, hjust = callout$hjust %||% 0,
                        vjust = 0.5, family = family, size = yf_pt(label_pt), colour = ink[["secondary"]],
                        fill = ink[["surface"]], label.size = 0, lineheight = 0.92, fontface = "italic",
                        label.padding = ggplot2::unit(0.6, "pt"))
  }
  p + ggplot2::scale_x_continuous(limits = c(strip_x - 0.075, 1.06), breaks = c(0, 0.25, 0.5, 0.75, 1),
                                  labels = c("0", "25th", "50th", "75th", "100th"), expand = c(0, 0)) +
    ggplot2::scale_y_continuous(limits = ylim, breaks = seq(0.3, 0.9, 0.1), expand = c(0, 0)) +
    ggplot2::labs(x = "US Competitive Position among the node's contenders (percentile)",
                  y = "Strategic Industrial Value (0-1)") +
    yf_theme(family = family, grid = "both") +
    ggplot2::guides(fill = ggplot2::guide_legend(order = 1, nrow = 2, byrow = TRUE,
                                                 override.aes = list(size = 2.8)),
                    colour = ggplot2::guide_legend(order = 1), shape = ggplot2::guide_legend(order = 1),
                    size = ggplot2::guide_legend(order = 2, title.position = "left",
                                                 override.aes = list(shape = 21, fill = NA, colour = ink[["muted"]]))) +
    ggplot2::theme(legend.position = "top", legend.box = "vertical", legend.box.just = "left",
                   legend.spacing.y = ggplot2::unit(1, "pt"),
                   legend.title = ggplot2::element_text(colour = ink[["secondary"]], size = 7.6),
                   legend.text = ggplot2::element_text(size = 7.8, colour = ink[["primary"]]),
                   panel.grid.major = ggplot2::element_line(colour = ink[["grid"]], linewidth = 0.25))
}

# Companion: stacked equal-weight contributions of the three families to siv_score, by node, with the high-prize bar
# on the score scale (score_threshold) and the market-only cap marked. d: one row per node to show (ordered).
fig04_decomp_plot <- function(d, th, ink, ground, family = "", label_pt = 7.4) {
  long <- fig04_decomp(d, th$weights)
  ord <- d$node[order(d$siv_score)]
  long$node <- factor(long$node, levels = ord)
  fc <- fig04_family_cols(ground)
  st <- fig04_choice_style(ground, ink)
  d$node <- factor(d$node, levels = ord)
  # the cap label only where it binds (score at or above the bar); below the bar the cap changes nothing
  d$right <- paste0(FIG04_CHOICE_SHORT[d$strategic_choice],
                    ifelse(d$capped & d$siv_score >= th$score, "  (value capped: market only)", ""))
  d$rcol <- st$text[d$strategic_choice]
  xmax <- 1.02
  ggplot2::ggplot(long, ggplot2::aes(y = .data$node, x = .data$contribution, fill = .data$family)) +
    ggplot2::geom_col(width = 0.68, colour = ink[["surface"]], linewidth = 0.25,
                      position = ggplot2::position_stack(reverse = TRUE)) +
    ggplot2::geom_vline(xintercept = th$score, colour = ink[["primary"]], linewidth = 0.4, linetype = "22") +
    ggplot2::annotate("text", x = th$score + 0.008, y = length(ord) + 0.62, hjust = 0, vjust = 0, family = family,
                      size = yf_pt(6.8), colour = ink[["secondary"]],
                      label = sprintf("High-prize bar (score %.3f = value %.2f)", th$score, th$prize)) +
    ggplot2::geom_label(data = d, ggplot2::aes(y = .data$node, x = pmax(.data$siv_score, th$score) + 0.012, label = .data$right),
                        inherit.aes = FALSE, hjust = 0, family = family, size = yf_pt(label_pt), colour = d$rcol,
                        fill = ink[["surface"]], label.size = 0, label.padding = ggplot2::unit(0.8, "pt")) +
    ggplot2::scale_fill_manual(values = fc, labels = FIG04_FAMILY_LABEL, name = NULL) +
    ggplot2::scale_x_continuous(limits = c(0, xmax), breaks = seq(0, 1, 0.2), expand = c(0, 0),
                                name = "Strategic Industrial Value score (equal-weight mean of the three families, 0-1)") +
    ggplot2::scale_y_discrete(labels = function(n) d$label[match(n, as.character(d$node))], expand = ggplot2::expansion(add = c(0.6, 1.1))) +
    ggplot2::labs(y = NULL) +
    yf_theme(family = family, grid = "x") +
    ggplot2::guides(fill = ggplot2::guide_legend(ncol = 1)) +
    ggplot2::theme(legend.text = ggplot2::element_text(size = 7.8), axis.text.y = ggplot2::element_text(size = 8, colour = ink[["primary"]]),
                   axis.title.x = ggplot2::element_text(size = 7.8))
}
