root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
source(file.path(root, "R", "capability_space", "cs_analysis.R"))
source(file.path(root, "R", "capability_space", "cs_diag_industry.R"))

test_that("numeric coercion keeps blanks and text as NA, not zero", {
  expect_equal(cs_diag_industry_num(c("1.5", "", "(D)", "0")), c(1.5, NA, NA, 0))
})

test_that("monthly series average to calendar years and flag partial years", {
  df <- data.frame(id = "a", period = c(sprintf("2020-%02d", 1:12), "2021-01", "2021-02"),
                   value = c(rep(10, 12), 4, 6))
  out <- cs_diag_industry_annual_mean(df, by = "id")
  expect_equal(out$value, c(10, 5))
  expect_equal(out$n_months, c(12L, 2L))
  expect_equal(out$complete_year, c(TRUE, FALSE))
})

test_that("rebasing gives 100 in the base year and NA when the base is missing", {
  df <- data.frame(series = c("x", "x", "y"), year = c(1997, 2000, 2000), value = c(50, 75, 10))
  out <- cs_diag_industry_rebase(df, base = 1997)
  expect_equal(out$index[out$series == "x"], c(100, 150))
  expect_true(is.na(out$index[out$series == "y"]))
})

test_that("log decomposition is exact when LP = output / hours and clips periods to the data", {
  yrs <- 1987:2025
  out_idx <- exp(0.03 * (yrs - 1987)); hrs <- exp(-0.01 * (yrs - 1987))
  df <- data.frame(series = "s", year = yrs, output = out_idx, hours = hrs, lp = out_idx / hrs)
  d <- cs_diag_industry_log_decomp(df)
  expect_equal(nrow(d), 4)
  expect_equal(d$residual, rep(0, 4), tolerance = 1e-12)
  expect_equal(d$output_pct_per_year, rep(3, 4), tolerance = 1e-9)
  expect_equal(d$hours_pct_per_year, rep(-1, 4), tolerance = 1e-9)
  d2 <- cs_diag_industry_log_decomp(df[df$year >= 1990, ])
  expect_equal(d2$start_year[1], 1990)
  expect_true(d2$period_clipped[1])
  # without published LP the identity is used
  df$lp <- NA
  d3 <- cs_diag_industry_log_decomp(df)
  expect_equal(d3$lp_pct_per_year, rep(4, 4), tolerance = 1e-9)
})

test_that("ratio index is 100 in the base year and NA for missing denominators", {
  num <- data.frame(year = 2016:2018, value = c(90, 100, 120))
  den <- data.frame(year = 2016:2018, value = c(90, 100, NA))
  r <- cs_diag_industry_ratio_index(num, den, base = 2017)
  expect_equal(r$ratio_index[1:2], c(100, 100))
  expect_true(is.na(r$ratio_index[3]))
})

test_that("partner shares keep overlapping aggregates out of the residual and mark unrecorded cells", {
  df <- data.frame(group = "g", year = 2020, partner = c("WLD", "DEU", "EU27", "CHN"), value = c(100, 10, 30, 40))
  out <- cs_diag_industry_partner_shares(df, partners = c("CHN", "DEU", "EU27", "JPN"), overlapping = "EU27")
  expect_equal(out$share[out$partner == "CHN"], 0.4)
  expect_equal(out$share[out$partner == "Other (rest of world)"], 0.5)   # 1 - CHN - DEU - JPN(0)
  expect_false(out$recorded[out$partner == "JPN"])
  expect_equal(out$value[out$partner == "JPN"], 0)
})

test_that("import penetration keeps components and flags scope and version mismatches", {
  df <- data.frame(year = c(2017, 2022), naics_code = "x", shipments = c(100, 10), imports = c(50, 50),
                   exports = c(20, 15), denominator_source = "BEA gross output (detail)",
                   trade_version = c("NAICS2017", "NAICS2017"), shipments_version = c("NAICS2017", "NAICS2012"))
  out <- cs_diag_industry_import_pen(df)
  expect_equal(out$apparent_consumption, c(130, 45))
  expect_equal(out$import_penetration[1], 50 / 130)
  expect_equal(out$version_mismatch, c(FALSE, TRUE))
  expect_match(out$flag[2], "penetration_above_1")
})

test_that("event table and edition overlaps are built from plain inputs", {
  ev <- cs_diag_industry_event_table(list(list(event_id = "EVT-B-2001", name = "b", start_date = "2001-04"),
                                          list(event_id = "EVT-A-1994", name = "a", start_date = "1994")))
  expect_equal(ev$year, c(1994L, 2001L))
  expect_equal(ev$short[1], "A-1994")
  ov <- cs_diag_industry_overlap(data.frame(year = 1998:2000, value = c(100, 100, 100)),
                                 data.frame(year = 1999:2001, value = c(127, 128, 130)), "SIC", "NAICS")
  expect_equal(ov$year, 1999:2000)
  expect_equal(ov$ratio_b_over_a, c(1.27, 1.28))
})
