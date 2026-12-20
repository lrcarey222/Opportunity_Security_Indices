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
