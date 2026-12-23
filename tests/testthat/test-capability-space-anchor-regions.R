root <- normalizePath(file.path(testthat::test_path(), "..", ".."), winslash = "/", mustWork = FALSE)
source(file.path(root, "R", "capability_space", "cs_anchor_regions.R"), local = TRUE)

test_that("size-class labels parse into employment ranges", {
  r <- cs_anchor_size_range(c("All establishments", "Establishments with less than 5 employees",
                              "Establishments with 1 to 4 employees", "Establishments with 1,000 to 1,499 employees",
                              "Establishments with 1,000 employees or more", "Establishments with 5,000 employees or more"))
  expect_true(all(is.na(r[1, ])))
  expect_equal(unname(unlist(r[2, ])), c(0, 4))
  expect_equal(unname(unlist(r[3, ])), c(0, 4))      # "1 to 4" includes zero-employee establishments
  expect_equal(unname(unlist(r[4, ])), c(1000, 1499))
  expect_equal(unname(unlist(r[5, ])), c(1000, Inf))
  expect_equal(unname(unlist(r[6, ])), c(5000, Inf))
})

# One county, one year: 3361 has one 20-49 plant and two plants of 2,500-4,999 (with the aggregate 1,000+ class
# also published); 3363 is reported exactly.
sz <- data.frame(year = 2002, naics = c(rep("3361", 4), "3363"), state = "26", county = "163",
                 size_label = c("All establishments", "Establishments with 20 to 49 employees",
                                "Establishments with 1,000 employees or more", "Establishments with 2,500 to 4,999 employees",
                                "Establishments with 1 to 4 employees"),
                 estab = c(3, 1, 2, 2, 7), stringsAsFactors = FALSE)
reported <- data.frame(year = 2002, naics = "3363", state = "26", county = "163", emp = 1200)

test_that("aggregate classes are dropped, reported cells used exactly, bounds capped", {
  totals <- data.frame(year = 2002, state = "26", county = "163", mfg_emp = 20000, total_emp = 500000)
  b <- cs_anchor_auto_bounds(sz, reported, totals)
  expect_equal(nrow(b), 1)
  expect_equal(b$lower, 20 + 2 * 2500 + 1200)      # the 1,000+ aggregate is not double-counted
  expect_equal(b$upper, 49 + 2 * 4999 + 1200)
  expect_false(b$exact)
  expect_equal(b$cap_source, "manufacturing")
  expect_equal(b$share_mfg_lower, b$lower / 20000)
  # a small manufacturing base caps the upper bound (and never pushes lower above upper)
  b2 <- cs_anchor_auto_bounds(sz, reported, transform(totals, mfg_emp = 7000))
  expect_equal(b2$upper, 7000); expect_lte(b2$lower, b2$upper); expect_equal(b2$share_mfg_upper, 1)
  # withheld manufacturing total: cap by all-industry employment, manufacturing shares unknown
  b3 <- cs_anchor_auto_bounds(sz, reported, transform(totals, mfg_emp = NA_real_))
  expect_equal(b3$cap_source, "all industries"); expect_true(is.na(b3$share_mfg_lower))
})

test_that("an open top class with no other information stays unbounded until capped", {
  s <- data.frame(year = 2016, naics = "3361", state = "21", county = "209",
                  size_label = "Establishments with 1,000 employees or more", estab = 1)
  b <- cs_anchor_auto_bounds(s, reported[0, ], data.frame(year = 2016, state = "21", county = "209",
                                                          mfg_emp = NA_real_, total_emp = NA_real_))
  expect_equal(b$lower, 1000); expect_true(is.infinite(b$upper)); expect_equal(b$cap_source, "none")
})

test_that("dependence summary separates certain from possible", {
  b <- data.frame(year = 2002, lower = c(500, 100, 10), upper = c(800, 900, 20),
                  share_mfg_lower = c(0.5, 0.1, NA), share_mfg_upper = c(0.8, 0.9, NA))
  s <- cs_anchor_dependence_summary(b, thresholds = 0.25)
  expect_equal(s$counties_certain, 1); expect_equal(s$counties_possible, 1)
  expect_equal(s$counties_unknown_denominator, 1); expect_equal(s$auto_emp_floor_in_certain, 500)
  # 0.25 * 1.05 = 0.2625: 0.5 clears the noise margin
  expect_equal(s$counties_certain_margin, 1)
  b2 <- transform(b, share_mfg_lower = c(0.26, 0.1, NA))
  expect_equal(cs_anchor_dependence_summary(b2, thresholds = 0.25)$counties_certain_margin, 0)
})

test_that("a missing establishment count leaves the county unbounded above, never zero", {
  s <- data.frame(year = 2005, naics = "3361", state = "26", county = "001",
                  size_label = c("Establishments with 20 to 49 employees", "Establishments with 1,000 employees or more"),
                  estab = c(1, NA))
  b <- cs_anchor_auto_bounds(s, data.frame(year = integer(), naics = character(), state = character(), county = character(), emp = numeric()),
                             data.frame(year = 2005, state = "26", county = "001", mfg_emp = NA_real_, total_emp = NA_real_))
  expect_equal(b$lower, 20); expect_true(is.infinite(b$upper))
})
