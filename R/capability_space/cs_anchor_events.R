# Anchor role, J4: what happened in counties around assembly-plant openings and closures (descriptive event study).
#
# For each "clean" event (no other assembly-plant opening or closure in the county within `buffer` years), the
# county's outcome is indexed to the year before the event (rel_year -1 = 100) and compared with the median index of
# the same state's comparison counties (counties that never hosted an assembly plant) over the same calendar years.
# The gap (event county minus comparison median) is reported per event and summarized across events (median and
# mean, with the number of events contributing at each rel_year). This is a descriptive comparison: plant locations
# and closure decisions are not random, comparison counties are not matched beyond state, and nothing here
# identifies a causal effect. Outcomes are CBP counts (establishments are never suppressed; employment can be).

# events: plant_id, county_fips, event_type ("opening"/"closure"), event_year. Returns events with clean = TRUE when
# no other event in the same county lies within `buffer` years, and a note.
cs_anchor_clean_events <- function(events, buffer = 5) {
  events$clean <- vapply(seq_len(nrow(events)), function(i) {
    o <- events[events$county_fips == events$county_fips[i] & seq_len(nrow(events)) != i, ]
    !any(abs(o$event_year - events$event_year[i]) <= buffer)
  }, logical(1))
  events$note <- ifelse(events$clean, "", sprintf("another plant event in the county within %d years", buffer))
  events
}

# panel: county_fips, state, year, value (one outcome). comparison: county_fips vector of comparison counties.
# Returns one row per event x rel_year: index (event county, base = rel_year -1), comp_index (median over the
# state's comparison counties with data in both years), gap = index - comp_index, n_comp.
cs_anchor_event_paths <- function(events, panel, comparison, window = c(-5, 8)) {
  panel <- panel[!is.na(panel$value), ]
  key <- paste(panel$county_fips, panel$year)
  val <- setNames(panel$value, key)
  st_of <- setNames(panel$state, panel$county_fips)
  rows <- list()
  for (i in seq_len(nrow(events))) {
    e <- events[i, ]; base_y <- e$event_year - 1
    b <- val[paste(e$county_fips, base_y)]
    if (is.na(b) || b <= 0) next
    st <- st_of[[e$county_fips]]
    comp <- intersect(comparison, panel$county_fips[panel$state == st])
    cb <- val[paste(comp, base_y)]
    for (r in seq(window[1], window[2])) {
      y <- e$event_year + r
      v <- val[paste(e$county_fips, y)]
      cv <- val[paste(comp, y)]
      ok <- !is.na(cb) & cb > 0 & !is.na(cv)
      ci <- if (any(ok)) stats::median(100 * cv[ok] / cb[ok]) else NA_real_
      idx <- if (is.na(v)) NA_real_ else 100 * v / b
      rows[[length(rows) + 1]] <- data.frame(plant_id = e$plant_id, county_fips = e$county_fips,
        event_type = e$event_type, event_year = e$event_year, rel_year = r, year = y, index = idx,
        comp_index = ci, gap = idx - ci, n_comp = sum(ok), stringsAsFactors = FALSE)
    }
  }
  if (!length(rows)) return(data.frame())
  do.call(rbind, rows)
}

# Summary across events by event_type x rel_year: median and mean gap, interquartile range, events contributing.
cs_anchor_event_summary <- function(paths) {
  p <- paths[!is.na(paths$gap), ]
  if (!nrow(p)) return(data.frame())
  out <- do.call(rbind, lapply(split(p, list(p$event_type, p$rel_year), drop = TRUE), function(d) data.frame(
    event_type = d$event_type[1], rel_year = d$rel_year[1], n_events = nrow(d),
    median_gap = stats::median(d$gap), mean_gap = mean(d$gap),
    q25_gap = stats::quantile(d$gap, 0.25, names = FALSE), q75_gap = stats::quantile(d$gap, 0.75, names = FALSE),
    share_negative = mean(d$gap < 0))))
  out[order(out$event_type, out$rel_year), ]
}

# Census regions by state FIPS (1 Northeast, 2 Midwest, 3 South, 4 West), for regionally restricted matching.
CS_CENSUS_REGION <- c(
  "09" = 1, "23" = 1, "25" = 1, "33" = 1, "44" = 1, "50" = 1, "34" = 1, "36" = 1, "42" = 1,
  "17" = 2, "18" = 2, "26" = 2, "39" = 2, "55" = 2, "19" = 2, "20" = 2, "27" = 2, "29" = 2, "31" = 2, "38" = 2, "46" = 2,
  "10" = 3, "11" = 3, "12" = 3, "13" = 3, "24" = 3, "37" = 3, "45" = 3, "51" = 3, "54" = 3, "01" = 3, "21" = 3, "28" = 3,
  "47" = 3, "05" = 3, "22" = 3, "40" = 3, "48" = 3,
  "04" = 4, "08" = 4, "16" = 4, "30" = 4, "32" = 4, "35" = 4, "49" = 4, "56" = 4, "02" = 4, "06" = 4, "15" = 4, "41" = 4, "53" = 4)

# Pre-trend-matched comparison (a stronger descriptive design than same-state medians): for each event, the k units
# from the comparison pool whose index path over the pre-period (rel_years pre[1]..pre[2], base = rel_year -1) is
# closest to the event unit's (root mean squared difference) form its comparison group; the gap is the event index
# minus the median of the matched units, every year of the window. Matching on pre-trends removes the "already
# declining" difference only as far as the pre-period predicts the post-period; it is still not causal.
#   events: unit, plant_id, event_type, event_year. panel: unit, year, value. comparison: unit ids.
#   size_band: candidates must have a base-year level within [size_band[1], size_band[2]] x the event unit's, so a
#     large county is not matched to tiny ones whose index jumps in big steps. Ties in RMSE are broken by closeness of
#     the base-year level (|log ratio|).
#   group: optional named vector unit -> group (e.g. Census region); when given, candidates must share the event
#     unit's group. exclude: optional function(event row) returning units to leave out (e.g. the event's own CZ).
# Returns one row per event x rel_year (index, comp_index, gap, n_matched, match_rmse). Attributes: "dropped" (events
# not matched, with the reason) and "matches" (the matched units per event, for audit).
cs_anchor_event_paths_matched <- function(events, panel, comparison, window = c(-5, 8), pre = c(-5, -2), k = 10,
                                          size_band = c(0.25, 4), group = NULL, exclude = NULL) {
  panel <- panel[!is.na(panel$value), ]
  wide <- tapply(panel$value, list(panel$unit, panel$year), function(v) v[1])
  rows <- list(); dropped <- list(); matches <- list()
  drop <- function(e, why) dropped[[length(dropped) + 1]] <<- data.frame(plant_id = e$plant_id, unit = e$unit,
    event_type = e$event_type, event_year = e$event_year, reason = why, stringsAsFactors = FALSE)
  for (i in seq_len(nrow(events))) {
    e <- events[i, ]
    by <- as.character(e$event_year - 1)
    if (!e$unit %in% rownames(wide) || !by %in% colnames(wide)) { drop(e, "no data in the base year"); next }
    b <- wide[e$unit, by]
    if (is.na(b) || b <= 0) { drop(e, "base-year value missing or zero"); next }
    pre_y <- as.character(e$event_year + seq(pre[1], pre[2]))
    if (!all(pre_y %in% colnames(wide))) { drop(e, "pre-period years outside the panel"); next }
    ev_pre <- 100 * wide[e$unit, pre_y] / b
    if (anyNA(ev_pre)) { drop(e, "pre-period values missing"); next }
    pool <- intersect(comparison, rownames(wide))
    if (!is.null(group)) pool <- pool[!is.na(group[pool]) & group[pool] == group[e$unit]]
    if (!is.null(exclude)) pool <- setdiff(pool, exclude(e))
    cb <- wide[pool, by]
    ok <- !is.na(cb) & cb >= size_band[1] * b & cb <= size_band[2] * b
    pool <- pool[ok]; cb <- cb[ok]
    cp <- 100 * wide[pool, pre_y, drop = FALSE] / cb
    keep <- stats::complete.cases(cp)
    pool <- pool[keep]; cb <- cb[keep]; cp <- cp[keep, , drop = FALSE]
    if (length(pool) < k) { drop(e, sprintf("fewer than %d eligible comparison units (%d)", k, length(pool))); next }
    rmse <- sqrt(rowMeans(sweep(cp, 2, ev_pre)^2))
    o <- order(rmse, abs(log(cb / b)))[seq_len(k)]
    sel <- pool[o]
    matches[[length(matches) + 1]] <- data.frame(plant_id = e$plant_id, unit = e$unit, event_type = e$event_type,
      matched_unit = sel, matched_base = cb[o], event_base = b, rmse = rmse[o], stringsAsFactors = FALSE)
    for (r in seq(window[1], window[2])) {
      y <- as.character(e$event_year + r)
      if (!y %in% colnames(wide)) next
      v <- wide[e$unit, y]
      cv <- 100 * wide[sel, y] / cb[o]
      ci <- if (any(!is.na(cv))) stats::median(cv, na.rm = TRUE) else NA_real_
      idx <- if (is.na(v)) NA_real_ else 100 * v / b
      rows[[length(rows) + 1]] <- data.frame(plant_id = e$plant_id, unit = e$unit, event_type = e$event_type,
        event_year = e$event_year, rel_year = r, year = as.integer(y), index = idx, comp_index = ci, gap = idx - ci,
        n_matched = sum(!is.na(cv)), match_rmse = mean(rmse[o]), stringsAsFactors = FALSE)
    }
  }
  out <- if (length(rows)) do.call(rbind, rows) else data.frame()
  attr(out, "dropped") <- if (length(dropped)) do.call(rbind, dropped) else data.frame()
  attr(out, "matches") <- if (length(matches)) do.call(rbind, matches) else data.frame()
  out
}
