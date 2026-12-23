# 2026 Year in Review, chart 5H: the year's electro-industrial policy moments on the cumulative count of distortive
# measures (pure, no IO). Scope is the trade-fence explainer's chart 00e rule set (R/trade_fence_explainer/
# nipo_timeseries.R): GTA NIPO interventions assessed as distortive that name at least one electro-industrial HS6 code,
# without economy-wide lists, multilateral banks or the documented misfit signatures. scripts/59_policy_timeline.R
# does the IO; the moments are a hand-picked table (data/raw/05_industrial_policy/manual/policy_moments_2026.csv).

# GTA instrument families that restrict trade or condition support on local content; a moment whose state act has any
# of them is drawn as "Tariffs, controls and local-content rules", otherwise as "Subsidies, tax credits and strategies".
PT_RESTRICTIVE <- c("Import tariffs and barriers", "Trade defence", "Export restrictions",
                    "Localisation, procurement and FDI rules", "Sanctions and other")
PT_CLASSES <- c(restrict = "Tariffs, controls and local-content rules", support = "Subsidies, tax credits and strategies")

# Running count of in-scope entries by day of the year, for each of `years`, drawn on the calendar of `plot_year`.
# `entries`: data frame with `announced` (Date) and `year`. A year is cut at the month and day of `as_of` when it is
# the year of `as_of` (the extract ends there). 29 February counts with 28 February. Returns year, date, n_day, cum.
pt_daily_cumulative <- function(entries, years, as_of, plot_year = max(years)) {
  as_of <- as.Date(as_of)
  md <- function(d) sub("^02-29$", "02-28", format(d, "%m-%d"))
  do.call(rbind, lapply(years, function(y) {
    end <- if (y == as.integer(format(as_of, "%Y"))) as_of else as.Date(sprintf("%d-12-31", y))
    days <- seq(as.Date(sprintf("%d-01-01", y)), end, by = "day")
    days <- days[format(days, "%m-%d") != "02-29"]
    a <- entries$announced[!is.na(entries$announced) & entries$year == y & entries$announced <= end]
    n <- tabulate(match(md(a), md(days)), nbins = length(days))
    data.frame(year = y, date = as.Date(paste0(plot_year, "-", md(days))), n_day = n, cum = cumsum(n))
  }))
}

# Attach each moment to the in-scope entries of its state act: class (restrictive if any family is), the number of
# in-scope interventions, the earliest announcement date, and the running count on that day. Stops when a moment's
# state act has no in-scope entry in the year or its date disagrees with GTA's.
pt_moments <- function(moments, entries, cum, year) {
  s <- entries[which(entries$year == year & !is.na(entries$announced)), , drop = FALSE]
  out <- moments
  out$state_act_id <- as.character(out$state_act_id)
  hit <- lapply(out$state_act_id, function(id) s[which(as.character(s$state_act_id) == id), , drop = FALSE])
  miss <- out$state_act_id[vapply(hit, nrow, integer(1)) == 0]
  if (length(miss)) stop("pt_moments(): state acts with no in-scope ", year, " entry: ", paste(miss, collapse = ", "))
  out$gta_announced <- as.Date(vapply(hit, function(h) format(min(h$announced)), character(1)))
  bad <- out$n[as.Date(out$announced) != out$gta_announced]
  if (length(bad)) stop("pt_moments(): announcement date differs from GTA for moment(s) ", paste(bad, collapse = ", "))
  out$families <- vapply(hit, function(h) paste(sort(unique(h$family)), collapse = "; "), character(1))
  out$class <- ifelse(vapply(hit, function(h) any(h$family %in% PT_RESTRICTIVE), logical(1)), "restrict", "support")
  out$n_interventions <- vapply(hit, nrow, integer(1))
  cy <- cum[cum$year == year, ]
  out$date <- as.Date(out$announced)
  out$cum <- cy$cum[match(out$date, cy$date)]
  out
}

# Marker lanes: each marker sits `lift` above the line; a marker within `min_gap` days of the previous one goes up
# a further lane so the two do not overlap.
pt_marker_lanes <- function(m, lift, step, min_gap = 14) {
  m <- m[order(m$date), ]
  lane <- integer(nrow(m))
  for (i in seq_len(nrow(m))[-1]) {
    if (as.numeric(m$date[i] - m$date[i - 1]) < min_gap) lane[i] <- lane[i - 1] + 1L
  }
  m$y_marker <- m$cum + lift + lane * step
  m
}

# The timeline panel. `cum`: pt_daily_cumulative() for the reference and current year; `moments`: pt_moments() then
# pt_marker_lanes(); `events`: date + label for context lines (verified dates only). Colours come from YIR_INK/YIR_COL.
pt_chart_timeline <- function(cum, moments, events, year, ref_year, as_of, family = "") {
  cur <- cum[cum$year == year, ]; ref <- cum[cum$year == ref_year, ]
  col_class <- c(restrict = YIR_COL[["blue"]], support = YIR_COL[["accent"]])
  ymax <- max(c(cum$cum, moments$y_marker)) * 1.08
  end_cur <- cur[nrow(cur), ]; end_ref <- ref[nrow(ref), ]
  lab_cur <- sprintf("%d: %s\n(to %s)", year, format(end_cur$cum, big.mark = ","), trimws(format(as.Date(as_of), "%e %b")))
  lab_ref <- sprintf("%d: %s\n(full year)", ref_year, format(end_ref$cum, big.mark = ","))
  ggplot2::ggplot() +
    yir_event_layer(events, y = ymax, family = family, size = 6.5) +
    ggplot2::geom_area(data = cur, ggplot2::aes(date, cum), fill = YIR_INK[["primary"]], alpha = 0.06) +
    ggplot2::geom_step(data = ref, ggplot2::aes(date, cum), colour = YIR_COL[["other_line"]], linewidth = 0.55, linetype = "42") +
    ggplot2::geom_step(data = cur, ggplot2::aes(date, cum), colour = YIR_INK[["primary"]], linewidth = 0.8) +
    ggplot2::geom_segment(data = moments, ggplot2::aes(x = date, xend = date, y = cum, yend = y_marker),
                          colour = YIR_INK[["muted"]], linewidth = 0.3) +
    ggplot2::geom_point(data = moments, ggplot2::aes(date, cum), colour = YIR_INK[["primary"]], size = 0.9) +
    ggplot2::geom_point(data = moments, ggplot2::aes(date, y_marker, colour = class), shape = 21, size = 4.6, stroke = 1.1,
                        fill = YIR_INK[["surface"]]) +
    ggplot2::geom_text(data = moments, ggplot2::aes(date, y_marker, label = n), size = yir_pt(6.5), family = family,
                       fontface = "bold", colour = YIR_INK[["primary"]]) +
    ggplot2::annotate("text", x = end_cur$date + 4, y = end_cur$cum + 15, label = lab_cur, hjust = 0, vjust = 0, size = yir_pt(7),
                      family = family, fontface = "bold", colour = YIR_INK[["primary"]], lineheight = 0.9) +
    ggplot2::annotate("text", x = end_ref$date + 4, y = end_ref$cum - 15, label = lab_ref, hjust = 0, vjust = 1, size = yir_pt(7),
                      family = family, colour = YIR_INK[["muted"]], lineheight = 0.9) +
    ggplot2::scale_colour_manual(values = col_class, labels = PT_CLASSES, name = NULL, guide = "none") +
    ggplot2::scale_x_date(breaks = seq(as.Date(sprintf("%d-01-01", year)), by = "1 month", length.out = 12), date_labels = "%b",
                          expand = c(0, 0)) +
    ggplot2::scale_y_continuous(labels = function(x) format(x, big.mark = ","), expand = c(0, 0)) +
    ggplot2::coord_cartesian(xlim = as.Date(sprintf(c("%d-01-01", "%d-02-25"), c(year, year + 1))) - c(4, 0), ylim = c(0, ymax), clip = "off") +
    yir_theme(family = family, grid = "y") +
    ggplot2::labs(x = NULL, y = "Measures announced since 1 January (running total)")
}

# The key under the timeline: one row per moment (number marker, date, actor in bold, label), in two columns, with a
# legend row for the two marker colours. `wrap`: characters per line.
pt_chart_key <- function(moments, family = "", wrap = 47) {
  m <- moments[order(moments$n), ]
  k <- nrow(m); half <- ceiling(k / 2)
  m$col <- ifelse(seq_len(k) <= half, 0, 1)
  m$row <- ifelse(seq_len(k) <= half, seq_len(k), seq_len(k) - half)
  m$text <- vapply(paste(m$actor, m$label), function(s) paste(strwrap(s, wrap), collapse = "\n"), character(1))
  m$date_lab <- trimws(format(m$date, "%e %b"))
  col_class <- c(restrict = YIR_COL[["blue"]], support = YIR_COL[["accent"]])
  x0 <- c(0, 1.02)
  leg <- data.frame(x = c(0, 1.02), y = 0, class = c("restrict", "support"), lab = unname(PT_CLASSES[c("restrict", "support")]))
  ggplot2::ggplot(m) +
    ggplot2::geom_point(ggplot2::aes(x0[col + 1], -row, colour = class), shape = 21, size = 4.6, stroke = 1.1, fill = YIR_INK[["surface"]]) +
    ggplot2::geom_text(ggplot2::aes(x0[col + 1], -row, label = n), size = yir_pt(6.5), family = family, fontface = "bold",
                       colour = YIR_INK[["primary"]]) +
    ggplot2::geom_text(ggplot2::aes(x0[col + 1] + 0.055, -row + 0.18, label = date_lab), hjust = 0, vjust = 1, size = yir_pt(6.5),
                       family = family, colour = YIR_INK[["muted"]]) +
    ggplot2::geom_text(ggplot2::aes(x0[col + 1] + 0.175, -row + 0.18, label = text), hjust = 0, vjust = 1, size = yir_pt(7),
                       family = family, colour = YIR_INK[["primary"]], lineheight = 0.95) +
    ggplot2::geom_point(data = leg, ggplot2::aes(x, y + 0.05, colour = class), shape = 21, size = 3, stroke = 1.1, fill = YIR_INK[["surface"]]) +
    ggplot2::geom_text(data = leg, ggplot2::aes(x + 0.04, y + 0.05, label = lab), hjust = 0, size = yir_pt(7), family = family,
                       colour = YIR_INK[["secondary"]]) +
    ggplot2::scale_colour_manual(values = col_class, guide = "none") +
    ggplot2::scale_x_continuous(limits = c(-0.07, 2.02), expand = c(0, 0)) +
    ggplot2::scale_y_continuous(limits = c(-half - 0.55, 0.35), expand = c(0, 0)) +
    ggplot2::theme_void(base_family = family) +
    ggplot2::theme(plot.background = ggplot2::element_rect(fill = NA, colour = NA))
}
