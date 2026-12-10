# Figure 6 (trusted-partner tariff exposure) and the shared data prep for Figures 6 and 7 (tariff alignment audit).
# Pure: no IO. scripts/06_partner_tariff_exposure.R and scripts/07_tariff_alignment.R read the inputs and render.
#
# Inputs (read by the scripts):
#   audit   outputs/trade_fence_explainer/data/05_yards_fences_audit.csv: one row per technology x stage with the
#           US Trade Restrictiveness Index (TRI, scripts/28 headline measure "collected_2026-08_adcvd": Census
#           calculated duty for August 2026 plus AD/CVD deposits in force 3 Nov 2026, 2024 import weights, lines
#           capped at 100%) by supplier group, the posture of the explainer build and the audit verdict.
#   posture the canonical strategic_position_tbl.rds (2026-12-05 rebuild), USA rows.
# The verdict is re-derived for the current posture with the audit's own classification function
# (tri_posture_verdict() in R/strategic_position/trade_restrictiveness.R and tfe_verdict4() in
# R/trade_fence_explainer/explainer_data.R), passed in as arguments so nothing here redefines it.

F67_TECHS <- c("Batteries", "Electric Vehicles", "Solar", "Wind", "Electric Grid", "Nuclear", "Gas", "Oil", "Coal")
F67_TECH_LABEL <- c(Batteries = "Batteries", `Electric Vehicles` = "Electric vehicles", Solar = "Solar", Wind = "Wind",
                    `Electric Grid` = "Electric grid", Nuclear = "Nuclear", Gas = "Gas", Oil = "Oil", Coal = "Coal",
                    Geothermal = "Geothermal", `Green Hydrogen` = "Green hydrogen")
F67_STAGES <- c("Extraction", "Refining", "Components", "Assembly", "Deployment", "Recovery")
F67_CHOICE_LABEL <- c(secure = "Secure", preserve = "Preserve", catch_up = "Catch Up", partner = "Partner",
                      accelerate = "Accelerate", watch = "Watch", not_assessed = "Not assessed")
# Display names of the audit's four verdict categories (tfe_verdict4()) plus the two non-verdict states.
F67_VERDICTS <- c("Aligned", "Taxes trusted partners", "Fence above recommendation", "Fence below recommendation / missing")
F67_VERDICT_LABEL <- c(Aligned = "Aligned", `Taxes trusted partners` = "Taxes trusted partners",
                       `Fence above recommendation` = "Tariff fence above recommendation",
                       `Fence below recommendation / missing` = "Tariff fence below recommendation or missing",
                       `Not assessed` = "Not assessed (no posture)", `No traded goods` = "No traded goods in the basket")
F67_VERDICT_SHORT <- c(Aligned = "Aligned", `Taxes trusted partners` = "Taxes trusted", `Fence above recommendation` = "Above",
                       `Fence below recommendation / missing` = "Below / none", `Not assessed` = "Not assessed",
                       `No traded goods` = "No goods")

# Verdict colours (not the yard colours: a verdict is a comparison, not an objective) + glyphs for redundancy.
f67_verdict_col <- function(ground = "white") {
  w <- ground == "white"
  c(Aligned = if (w) "#7f9a1f" else "#a3b63b", `Taxes trusted partners` = if (w) "#b8505e" else "#e08a95",
    `Fence above recommendation` = if (w) "#c08a00" else "#e6b422",
    `Fence below recommendation / missing` = if (w) "#7b5aa6" else "#b39ddb")
}
F67_VERDICT_GLYPH <- c(Aligned = "✓", `Taxes trusted partners` = "◆", `Fence above recommendation` = "▲",
                       `Fence below recommendation / missing` = "▼")

# Black or white text on a fill (relative luminance).
f67_text_on <- function(fill, dark = "#111827", light = "#ffffff") {
  rgb <- grDevices::col2rgb(fill) / 255
  lin <- ifelse(rgb <= 0.03928, rgb / 12.92, ((rgb + 0.055) / 1.055)^2.4)
  lum <- 0.2126 * lin[1, ] + 0.7152 * lin[2, ] + 0.0722 * lin[3, ]
  ifelse(lum > 0.33, dark, light)
}

f67_blank <- function(x) is.na(x) | x %in% ""

# Posture differences between the audit (explainer build) and the current canonical table, USA.
# audit: 05_yards_fences_audit.csv; posture: USA rows with tech, stage, strategic_posture, strategic_choice, fence_level, yard.
f67_posture_diff <- function(audit, posture) {
  a <- audit[c("tech", "stage", "strategic_posture", "strategic_choice", "fence_level", "yard", "in_basket")]
  m <- merge(a, posture[c("tech", "stage", "strategic_posture", "strategic_choice", "fence_level", "yard")],
             by = c("tech", "stage"), all = TRUE, suffixes = c("_audit", "_current"))
  out <- list()
  for (k in c("strategic_posture", "strategic_choice", "fence_level", "yard")) {
    x <- m[[paste0(k, "_audit")]]; y <- m[[paste0(k, "_current")]]
    x[f67_blank(x)] <- NA; y[f67_blank(y)] <- NA
    d <- which(xor(is.na(x), is.na(y)) | (!is.na(x) & !is.na(y) & x != y))
    if (length(d)) out[[k]] <- data.frame(tech = m$tech[d], stage = m$stage[d], field = k, audit = x[d], current = y[d],
                                          in_audit = !is.na(m$in_basket[d]), stringsAsFactors = FALSE)
  }
  out <- do.call(rbind, out)
  if (is.null(out)) return(data.frame(tech = character(), stage = character(), field = character(), audit = character(),
                                      current = character(), in_audit = logical()))
  rownames(out) <- NULL
  out[order(match(out$tech, names(F67_TECH_LABEL)), match(out$stage, F67_STAGES), out$field), ]
}

# The audit re-joined to the current posture. Keeps the audit's TRI values (one tariff vintage: Aug 2026 observed +
# AD/CVD) and its own verdict as verdict4_audit; re-derives the verdict for the current choice with `verdict_fun`
# (tri_posture_verdict) and `verdict4_fun` (tfe_verdict4) at the config thresholds. Also adds the Dec 4 2026
# statutory-snapshot verdict for the current posture (sensitivity only; not plotted with the Aug values).
f67_current_audit <- function(audit, posture, verdict_fun, verdict4_fun, open = 5, high = 15) {
  a <- audit
  a$in_basket <- toupper(as.character(a$in_basket)) %in% "TRUE"
  a$thin <- toupper(as.character(a$thin)) %in% "TRUE"
  for (k in c("strategic_posture", "strategic_choice", "fence_level", "yard", "verdict", "verdict4"))
    a[[paste0(k, "_audit")]] <- ifelse(f67_blank(a[[k]]), NA_character_, a[[k]])
  a <- a[setdiff(names(a), c("strategic_posture", "strategic_choice", "choice_label", "fence_level", "yard", "verdict",
                             "verdict4", "verdict_reason", "verdict_duty_only"))]
  p <- posture[c("tech", "stage", "strategic_posture", "strategic_choice", "fence_level", "yard", "yard_rollup", "posture_variant")]
  d <- merge(a, p, by = c("tech", "stage"), all.x = TRUE)
  d$strategic_choice[f67_blank(d$strategic_choice)] <- "not_assessed"
  d$choice_label <- unname(F67_CHOICE_LABEL[d$strategic_choice])
  d$yard[f67_blank(d$yard)] <- "none"
  d$mixed <- !f67_blank(d$yard_rollup) & grepl("^mixed", d$yard_rollup)
  v <- verdict_fun(d$strategic_choice, d$tri_all, d$tri_trusted, d$tri_coercive, open, high)
  d$verdict <- v$verdict
  d$verdict_reason <- v$verdict_reason
  d$verdict4 <- verdict4_fun(v$verdict)
  # Only cells with traded goods carry a verdict (the audit's convention: 46 assessed cells).
  d$verdict[!d$in_basket] <- NA; d$verdict4[!d$in_basket] <- NA; d$verdict_reason[!d$in_basket] <- NA
  d$alignment <- ifelse(!d$in_basket, "No traded goods", ifelse(is.na(d$verdict4), "Not assessed", d$verdict4))
  if (all(c("tri_all_dec4", "tri_trusted_dec4", "tri_coercive_dec4") %in% names(d))) {
    v4 <- verdict_fun(d$strategic_choice, d$tri_all_dec4, d$tri_trusted_dec4, d$tri_coercive_dec4, open, high)
    d$verdict4_dec4_current <- ifelse(d$in_basket, verdict4_fun(v4$verdict), NA)
  }
  # The TRI the verdict test reads: trusted for gate choices and Secure's trusted side, coercive for Secure, all for Watch.
  d$tested_tri <- ifelse(d$strategic_choice %in% "watch", d$tri_all,
                  ifelse(d$strategic_choice %in% "secure", d$tri_coercive,
                  ifelse(d$strategic_choice %in% c("preserve", "catch_up", "partner", "accelerate"),
                         ifelse(is.na(d$tri_trusted), 0, d$tri_trusted), NA_real_)))
  d$tested_group <- ifelse(d$strategic_choice %in% "watch", "all suppliers",
                    ifelse(d$strategic_choice %in% "secure", "coercive suppliers",
                    ifelse(d$strategic_choice %in% c("preserve", "catch_up", "partner", "accelerate"), "trusted partners", NA)))
  d$verdict_changed <- d$in_basket & !is.na(d$verdict4_audit) & !is.na(d$verdict4) & d$verdict4_audit != d$verdict4
  d$posture_changed <- !is.na(d$strategic_choice_audit) & d$strategic_choice_audit != d$strategic_choice
  d <- d[d$tech %in% F67_TECHS, , drop = FALSE]
  d$tech <- factor(d$tech, F67_TECHS); d$stage <- factor(d$stage, F67_STAGES)
  d <- d[order(d$tech, d$stage), ]
  d$tech <- as.character(d$tech); d$stage <- as.character(d$stage)
  rownames(d) <- NULL
  d
}

# Count of assessed cells by verdict (cells with traded goods and a posture).
f67_verdict_counts <- function(d, col = "verdict4") {
  x <- d[[col]][d$in_basket & !is.na(d[[col]])]
  n <- as.integer(table(factor(x, F67_VERDICTS)))
  data.frame(verdict = F67_VERDICTS, cells = n, share = n / sum(n), assessed = sum(n), stringsAsFactors = FALSE)
}

# ---- Figure 6 -------------------------------------------------------------------------------------------------------
# Rows of the main exhibit (rule, documented in notes/fig06.md): the SPEC's ten candidate steps plus every other
# Partner-choice cell with more than the thin-import threshold of imports (Wind Refining). Deployment cells are left
# out: they are scored on the Assembly basket, so they would repeat a row.
F06_ROWS <- c("Batteries|Refining", "Batteries|Components", "Batteries|Assembly", "Solar|Components", "Solar|Assembly",
              "Wind|Refining", "Wind|Components", "Wind|Assembly", "Electric Grid|Refining", "Electric Grid|Assembly",
              "Nuclear|Components")

f06_rows <- function(d, keys = F06_ROWS, trusted_share = NULL) {
  k <- paste(d$tech, d$stage, sep = "|")
  x <- d[match(keys, k), , drop = FALSE]
  x$key <- keys
  x$row_label <- paste0(F67_TECH_LABEL[x$tech], ": ", tolower(x$stage))
  x$choice_yard <- paste0(x$choice_label, " · ", ifelse(x$yard == "none", "not assessed", paste(x$yard, "yard")))
  if (!is.null(trusted_share)) x$trusted_import_share <- unname(trusted_share[x$key])
  x <- x[order(-x$tri_trusted), ]
  x$y <- rev(seq_len(nrow(x)))
  rownames(x) <- NULL
  x
}

# Long table of the plotted points (exact plotted data).
f06_long <- function(x, groups) {
  col <- c(trusted = "tri_trusted", coercive = "tri_coercive", CHN = "tri_china", nonaligned = "tri_nonaligned")
  do.call(rbind, lapply(groups, function(g) data.frame(tech = x$tech, stage = x$stage, row_label = x$row_label,
    strategic_choice = x$strategic_choice, yard = x$yard, y = x$y, group = g, tri = x[[col[[g]]]], stringsAsFactors = FALSE)))
}

# Shared row scaffolding: left label columns drawn inside the plot (x < 0 region), custom gridlines for x >= 0.
f06_scaffold <- function(x, xmax, lab_x, choice_x, family, breaks = seq(0, xmax, 10), open = 5, top_pad = 1.35) {
  ylim <- c(0.4, nrow(x) + top_pad)
  list(
    ggplot2::annotate("rect", xmin = 0, xmax = open, ymin = 0.45, ymax = nrow(x) + 0.55, fill = YF_INK[["faint"]], colour = NA),
    ggplot2::annotate("segment", x = breaks, xend = breaks, y = 0.45, yend = nrow(x) + 0.55, colour = YF_INK[["grid"]], linewidth = 0.3),
    ggplot2::annotate("segment", x = open, xend = open, y = 0.45, yend = nrow(x) + 0.55, colour = YF_INK[["muted"]], linewidth = 0.35, linetype = "22"),
    ggplot2::annotate("text", x = breaks, y = 0.15, label = paste0(breaks, "%"), family = family, size = yf_pt(7), colour = YF_INK[["muted"]]),
    ggplot2::geom_text(data = x, ggplot2::aes(x = lab_x, y = y, label = row_label), hjust = 0, family = family, size = yf_pt(8),
                       colour = YF_INK[["primary"]], inherit.aes = FALSE),
    ggplot2::geom_point(data = x, ggplot2::aes(x = choice_x, y = y, shape = yard, fill = yard), size = 1.9, stroke = 0.3,
                        colour = YF_INK[["surface"]], inherit.aes = FALSE),
    ggplot2::geom_text(data = x, ggplot2::aes(x = choice_x + 1.6, y = y, label = choice_yard), hjust = 0, family = family,
                       size = yf_pt(7), colour = YF_INK[["secondary"]], inherit.aes = FALSE),
    ggplot2::scale_shape_manual(values = YF_YARD_SHAPE, guide = "none"),
    ggplot2::scale_fill_manual(values = YF_YARD, guide = "none"),
    ggplot2::scale_x_continuous(expand = c(0, 0)), ggplot2::scale_y_continuous(expand = c(0, 0)),
    ggplot2::coord_cartesian(ylim = c(-0.2, ylim[2]), clip = "off"),
    ggplot2::theme_void(base_family = family),
    ggplot2::theme(plot.margin = ggplot2::margin(4, 10, 4, 6), plot.background = ggplot2::element_rect(fill = NA, colour = NA))
  )
}

# 6a: trusted vs coercive dumbbell with direct % labels (lower value labelled on the left, higher on the right).
f06a_plot <- function(x, family, xmax = 70, open = 5) {
  lab_x <- -64; choice_x <- -36
  pts <- f06_long(x, c("trusted", "coercive"))
  lo <- pmin(x$tri_trusted, x$tri_coercive); hi <- pmax(x$tri_trusted, x$tri_coercive)
  lab <- rbind(
    data.frame(y = x$y, xv = x$tri_trusted, group = "trusted", left = x$tri_trusted <= x$tri_coercive),
    data.frame(y = x$y, xv = x$tri_coercive, group = "coercive", left = x$tri_coercive < x$tri_trusted))
  lab$hj <- ifelse(lab$left, 1, 0); lab$xl <- lab$xv + ifelse(lab$left, -1.6, 1.6)
  lab$yl <- lab$y
  # a left label that would cross the 5% line goes above its dot instead
  up <- lab$left & lab$xv < open + 7
  lab$hj[up] <- 0.5; lab$xl[up] <- lab$xv[up]; lab$yl[up] <- lab$y[up] + 0.36
  lab$txt <- sprintf("%.0f%%", lab$xv)
  col <- c(trusted = YF_GROUP[["trusted"]], coercive = YF_GROUP[["coercive"]])
  top <- nrow(x) + 0.95
  ggplot2::ggplot() +
    f06_scaffold(x, xmax, lab_x, choice_x, family, open = open, top_pad = 1.95) +
    ggplot2::annotate("text", x = open + 0.6, y = top - 0.05, label = "5%: audit's\n\"open gate\" line", hjust = 0, vjust = 0.5,
                      family = family, size = yf_pt(6.8), colour = YF_INK[["muted"]], lineheight = 0.9) +
    ggplot2::annotate("segment", x = lo, xend = hi, y = x$y, yend = x$y, colour = YF_INK[["hairline"]], linewidth = 1.1) +
    ggplot2::geom_point(data = pts, ggplot2::aes(x = tri, y = y, colour = group), size = 2.6) +
    ggplot2::geom_text(data = lab, ggplot2::aes(x = xl, y = yl, label = txt, hjust = hj, colour = group), family = family,
                       size = yf_pt(7.4), fontface = "bold") +
    # key (direct labels of the two series, on a line above the column headers)
    ggplot2::annotate("point", x = c(14, 36), y = top + 0.62, colour = col, size = 2.6) +
    ggplot2::annotate("text", x = c(15.6, 37.6), y = top + 0.62, label = c("Trusted partners", "Potentially coercive suppliers"),
                      hjust = 0, family = family, size = yf_pt(7.6), colour = col, fontface = "bold") +
    ggplot2::annotate("text", x = lab_x, y = top, label = "Supply-chain step", hjust = 0, family = family, size = yf_pt(7),
                      colour = YF_INK[["muted"]]) +
    ggplot2::annotate("text", x = choice_x, y = top, label = "US choice · yard", hjust = 0, family = family, size = yf_pt(7),
                      colour = YF_INK[["muted"]]) +
    ggplot2::annotate("text", x = xmax + 13, y = top, label = "Trusted share\nof 2024 imports", hjust = 1, family = family,
                      size = yf_pt(7), colour = YF_INK[["muted"]], lineheight = 0.85) +
    ggplot2::geom_text(data = x, ggplot2::aes(x = xmax + 13, y = y, label = sprintf("%.0f%%", 100 * trusted_import_share)),
                       hjust = 1, family = family, size = yf_pt(7.4), colour = YF_INK[["secondary"]]) +
    ggplot2::scale_colour_manual(values = col, guide = "none") +
    ggplot2::scale_x_continuous(limits = c(lab_x, xmax + 14), expand = c(0, 0))
}

# 6b: trusted vs China vs non-aligned dot plot; values in labelled columns on the right (direct labels).
f06b_plot <- function(x, family, xmax = 70, open = 5) {
  lab_x <- -64; choice_x <- -36
  pts <- f06_long(x, c("trusted", "CHN", "nonaligned"))
  pts <- pts[!is.na(pts$tri), ]
  rng <- stats::aggregate(tri ~ y, data = pts, FUN = range)
  rng <- data.frame(y = rng$y, lo = rng$tri[, 1], hi = rng$tri[, 2])
  col <- c(trusted = YF_GROUP[["trusted"]], CHN = YF_GROUP[["CHN"]], nonaligned = YF_GROUP[["nonaligned"]])
  shp <- c(trusted = 16, CHN = 15, nonaligned = 18)
  vx <- c(trusted = xmax + 6, CHN = xmax + 15, nonaligned = xmax + 24)
  vals <- pts; vals$xv <- unname(vx[vals$group]); vals$txt <- sprintf("%.0f%%", vals$tri)
  top <- nrow(x) + 0.95
  hdr <- data.frame(x = vx, y = top, label = c("Trusted", "China", "Non-\naligned"), group = names(vx))
  ggplot2::ggplot() +
    f06_scaffold(x, xmax, lab_x, choice_x, family, open = open) +
    ggplot2::annotate("text", x = open + 0.6, y = top - 0.05, label = "5%: audit's\n\"open gate\" line", hjust = 0, vjust = 0.5,
                      family = family, size = yf_pt(6.8), colour = YF_INK[["muted"]], lineheight = 0.9) +
    ggplot2::geom_segment(data = rng, ggplot2::aes(x = lo, xend = hi, y = y, yend = y), colour = YF_INK[["hairline"]], linewidth = 0.9) +
    ggplot2::geom_point(data = pts, ggplot2::aes(x = tri, y = y, colour = group, shape = group), size = 2.4) +
    ggplot2::geom_text(data = vals, ggplot2::aes(x = xv, y = y, label = txt, colour = group), family = family,
                       size = yf_pt(7.4), fontface = "bold", hjust = 1) +
    ggplot2::geom_text(data = hdr, ggplot2::aes(x = x, y = y, label = label, colour = group), family = family, size = yf_pt(7),
                       fontface = "bold", hjust = 1, lineheight = 0.85) +
    ggplot2::annotate("text", x = lab_x, y = top, label = "Supply-chain step", hjust = 0, family = family, size = yf_pt(7),
                      colour = YF_INK[["muted"]]) +
    ggplot2::annotate("text", x = choice_x, y = top, label = "US choice · yard", hjust = 0, family = family, size = yf_pt(7),
                      colour = YF_INK[["muted"]]) +
    ggplot2::scale_colour_manual(values = col, guide = "none") +
    ggplot2::scale_shape_manual(values = c(YF_YARD_SHAPE, shp), guide = "none") +
    ggplot2::scale_x_continuous(limits = c(lab_x, xmax + 25), expand = c(0, 0))
}
