root <- normalizePath(file.path(testthat::test_path(), "..", ".."), winslash = "/", mustWork = FALSE)
source(file.path(root, "R", "capability_space", "cs_anchor_events.R"), local = TRUE)

test_that("events within the buffer of another event in the same county are not clean", {
  ev <- data.frame(plant_id = c("a", "b", "c"), county_fips = c("26163", "26163", "39155"),
                   event_type = c("closure", "closure", "closure"), event_year = c(2008, 2011, 2019))
  ce <- cs_anchor_clean_events(ev, buffer = 5)
  expect_equal(ce$clean, c(FALSE, FALSE, TRUE))
  expect_match(ce$note[1], "within 5 years")
})

panel <- data.frame(
  county_fips = rep(c("39155", "39001", "39003", "26001"), each = 4),
  state = rep(c("39", "39", "39", "26"), each = 4),
  year = rep(2017:2020, 4),
  value = c(100, 100, 80, 70,     # event county: closure in 2019
            50, 50, 50, 55,       # comparison county 1 (flat, then +10%)
            200, 200, 220, 220,   # comparison county 2 (+10%)
            999, 999, 1, 1))      # other state: never used
ev <- data.frame(plant_id = "p", county_fips = "39155", event_type = "closure", event_year = 2019)

test_that("paths index to the year before the event against same-state comparison counties", {
  p <- cs_anchor_event_paths(ev, panel, comparison = c("39001", "39003", "26001"), window = c(-2, 1))
  r0 <- p[p$rel_year == 0, ]
  expect_equal(r0$index, 80)
  expect_equal(r0$comp_index, median(c(100, 110)))   # 26001 is in another state
  expect_equal(r0$gap, 80 - 105); expect_equal(r0$n_comp, 2)
  r1 <- p[p$rel_year == 1, ]
  expect_equal(r1$index, 70); expect_equal(r1$comp_index, 110)
  expect_equal(p$index[p$rel_year == -2], 100)          # 2017, two years before the event
})

test_that("summary counts events and signs without pooling into a score", {
  p <- cs_anchor_event_paths(ev, panel, comparison = c("39001", "39003"), window = c(0, 1))
  s <- cs_anchor_event_summary(p)
  expect_equal(nrow(s), 2); expect_equal(s$n_events, c(1, 1)); expect_equal(s$share_negative, c(1, 1))
  expect_equal(nrow(cs_anchor_event_paths(transform(ev, event_year = 2030), panel, "39001")), 0)
})

test_that("pre-trend matching picks the comparison units whose pre-period path is closest", {
  yrs <- 2010:2016
  mk <- function(u, v) data.frame(unit = u, year = yrs, value = v)
  panel <- rbind(
    mk("E", c(120, 115, 110, 105, 100, 90, 85)),   # event unit: declining before, closure in 2015
    mk("A", c(121, 116, 111, 106, 100, 99, 98)),   # same decline before: should be matched
    mk("B", c(119, 114, 109, 104, 100, 98, 97)),   # same decline before: should be matched
    mk("C", c(100, 100, 100, 100, 100, 110, 120))) # flat before: should not be matched
  ev <- data.frame(unit = "E", plant_id = "p", event_type = "closure", event_year = 2015)
  p <- cs_anchor_event_paths_matched(ev, panel, comparison = c("A", "B", "C"), window = c(-4, 1), pre = c(-4, -2), k = 2)
  r1 <- p[p$rel_year == 1, ]
  expect_equal(r1$index, 85)
  expect_equal(r1$comp_index, median(c(98, 97)))       # C (flat pre-trend, rising after) is not used
  expect_equal(r1$n_matched, 2)
  expect_lt(r1$match_rmse, 1.5)
  expect_equal(sort(attr(p, "matches")$matched_unit), c("A", "B"))
  # not enough comparison units -> no rows, and the event is recorded as dropped with a reason
  q <- cs_anchor_event_paths_matched(ev, panel, comparison = "A", window = c(-4, 1), pre = c(-4, -2), k = 2)
  expect_equal(nrow(q), 0); expect_match(attr(q, "dropped")$reason, "fewer than 2")
  # pre-period outside the panel is dropped with its reason
  q2 <- cs_anchor_event_paths_matched(transform(ev, event_year = 2012), panel, c("A", "B", "C"), window = c(-4, 1), pre = c(-4, -2), k = 2)
  expect_match(attr(q2, "dropped")$reason, "outside the panel")
  # size band: a candidate 10x larger is not eligible
  big <- rbind(panel, data.frame(unit = "D", year = yrs, value = 10 * c(121, 116, 111, 106, 100, 99, 98)))
  p3 <- cs_anchor_event_paths_matched(ev, big, c("A", "B", "D"), window = c(-4, 1), pre = c(-4, -2), k = 2)
  expect_false("D" %in% attr(p3, "matches")$matched_unit)
  # group restriction and per-event exclusion
  grp <- c(E = 1, A = 1, B = 2, C = 1)
  p4 <- cs_anchor_event_paths_matched(ev, panel, c("A", "B", "C"), window = c(-4, 1), pre = c(-4, -2), k = 2, group = grp)
  expect_equal(sort(attr(p4, "matches")$matched_unit), c("A", "C"))
  p5 <- cs_anchor_event_paths_matched(ev, panel, c("A", "B", "C"), window = c(-4, 1), pre = c(-4, -2), k = 2, exclude = function(e) "A")
  expect_equal(sort(attr(p5, "matches")$matched_unit), c("B", "C"))
})
