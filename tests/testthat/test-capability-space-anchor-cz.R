root <- normalizePath(file.path(testthat::test_path(), "..", ".."), winslash = "/", mustWork = FALSE)
source(file.path(root, "R", "capability_space", "cs_anchor_cz.R"), local = TRUE)

ers <- data.frame(FIPStxt = c("12086", "46102", "51019", "51005", "02158", "02063", "02198", "02105", "02195", "09110", "26163", "26099"),
                  CountyName = "x", StateName = "s", CZ2020 = c(78, 330, 526, 524, 576, 567, 581, 573, 580, 70, 200, 200),
                  CZName = "cz", stringsAsFactors = FALSE)

test_that("crosswalk appends legacy codes with their quality", {
  cw <- cs_cz_crosswalk(ers)
  expect_equal(cw$cz2020[cw$county_fips == "12025"], "78")
  expect_equal(cw$mapping_quality[cw$county_fips == "02201"], "partial")
  expect_equal(cw$cz2020[cw$county_fips == "09003"], "70")
  expect_false(anyDuplicated(cw$county_fips) > 0)
  expect_error(cs_cz_crosswalk(ers[ers$FIPStxt != "12086", ]), "successor")
})

test_that("CZ aggregation sums counties and turns a withheld member into an unknown CZ total", {
  cw <- cs_cz_crosswalk(ers)
  p <- data.frame(county_fips = c("26163", "26099", "26163", "26099", "99999"), year = c(2010, 2010, 2011, 2011, 2010),
                  value = c(100, 50, 120, NA, 7))
  a <- cs_cz_aggregate_panel(p, cw)
  expect_equal(a$value[a$year == 2010], 150)
  expect_true(is.na(a$value[a$year == 2011]))
  expect_equal(attr(a, "n_unmapped_rows"), 1)
  b <- data.frame(county_fips = "26163", year = 2010, lower = 1000, upper = 3000, exact = FALSE)
  # the CZ has two members; only 26163 has auto establishments, but 26099's manufacturing counts in the denominator
  tot <- data.frame(county_fips = c("26163", "26099"), year = 2010, mfg_emp = c(10000, 2000), total_emp = c(1e5, 5e4))
  cb <- cs_cz_aggregate_bounds(b, cw, tot)
  expect_equal(cb$lower, 1000); expect_equal(cb$mfg_emp, 12000); expect_equal(cb$share_mfg_lower, 1000 / 12000)
  expect_equal(cb$n_auto_counties, 1)
  cb2 <- cs_cz_aggregate_bounds(b, cw, transform(tot, mfg_emp = c(10000, NA)))
  expect_true(is.na(cb2$share_mfg_lower))
  # from 2017 a member county missing from the panel makes the CZ total unknown; before 2017 it counts as zero
  p2 <- data.frame(county_fips = c("26163", "26099", "26163"), year = c(2016, 2016, 2017), value = c(10, 5, 12))
  a2 <- cs_cz_aggregate_panel(p2, cw)
  expect_equal(a2$value[a2$year == 2016], 15); expect_true(is.na(a2$value[a2$year == 2017]))
  expect_equal(a2$n_members_missing[a2$year == 2017], 1L)
  p3 <- data.frame(county_fips = c("26163", "26099", "26163"), year = c(2015, 2015, 2016), value = c(10, 5, 12))
  expect_equal(cs_cz_aggregate_panel(p3, cw)$value[2], 12)
})
