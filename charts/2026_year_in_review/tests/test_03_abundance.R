# Tests for chart family 3 (electricity abundance): pure functions and processed-data validations.
#   Rscript -e "testthat::test_file('charts/2026_year_in_review/tests/test_03_abundance.R')"
library(testthat)
cand <- c(Sys.getenv("YIR_DIR"), "..", ".", "charts/2026_year_in_review")
yir <- normalizePath(cand[nzchar(cand) & file.exists(file.path(cand, "R", "abundance_data.R"))][1], winslash = "/")
source(file.path(yir, "R", "yir_style.R")); source(file.path(yir, "R", "abundance_data.R"))
proc <- function(f) file.path(yir, "data", "processed", "03_abundance", f)
rd <- function(f) utils::read.csv(proc(f), stringsAsFactors = FALSE)

test_that("country frame has unique codes and the EU aggregate is not double-counted", {
  c <- ab_countries()
  expect_false(anyDuplicated(c$iso) > 0)
  expect_true("EU" %in% c$iso)
  expect_true(all(c$role[c$iso %in% c("DEU", "FRA")] == "eu_member"))
})

test_that("unit conversions", {
  expect_equal(ab_usd_mcf_to_mwh(1.036 * 293.07107 / 1000), 1, tolerance = 1e-9)
  expect_equal(ab_to_usd_mwh(0.1, 1), 100)
  expect_equal(ab_cagr(100, 121, 2), 0.1)
  expect_true(is.na(ab_cagr(NA, 1, 2)))
  expect_true(is.na(ab_cagr(0, 1, 2)))
})

test_that("real index equals 100 on the base period and is NA without a base", {
  v <- ab_real_index(c(10, 11, 12), c(100, 100, 110), 2017:2019, 2017:2018)
  expect_equal(mean(v[1:2]), 100)
  expect_true(all(is.na(ab_real_index(c(1, 2), c(1, 1), 2000:2001, 1999))))
})

test_that("Eurostat semesters: a lone semester never stands in for a year", {
  d <- data.frame(geo = "X", TIME_PERIOD = c("2024-S1", "2024-S2", "2025-S1"), OBS_VALUE = c(1, 3, 5))
  a <- ab_eurostat_annual(d)
  expect_equal(a$value[a$year == 2024], 2)
  expect_true(is.na(a$value[a$year == 2025]))
})

test_that("Japanese era months parse", {
  expect_equal(ab_parse_jp_month("平成28年5月度"), as.Date("2016-05-01"))
  expect_equal(ab_parse_jp_month("令和元年9月度"), as.Date("2019-09-01"))
  expect_equal(ab_parse_jp_month("2026-07-01 00:00:00"), as.Date("2026-07-01"))
})

test_that("change by technology keeps missing as NA, not zero", {
  e <- data.frame(iso = "X", year = c(2021, 2021, 2025), source = c("Solar", "Wind", "Solar"), twh = NA, gw = c(1, 2, 4))
  ch <- ab_change_by_tech(e, 2021, 2025, "gw")
  expect_equal(ch$change[ch$tech == "Solar"], 3)
  expect_true(is.na(ch$change[ch$tech == "Wind"]))
})

test_that("processed panel: no duplicates, plausible units", {
  skip_if_not(file.exists(proc("panel.csv")))
  p <- rd("panel.csv")
  expect_false(anyDuplicated(p[, c("iso", "year")]) > 0)
  expect_true(all(p$gen_mwh_pc[!is.na(p$gen_mwh_pc)] > 0 & p$gen_mwh_pc[!is.na(p$gen_mwh_pc)] < 40))
  s <- p$elec_share_tfc[!is.na(p$elec_share_tfc)]
  expect_true(all(s > 0 & s < 1))
  us <- p[p$iso == "USA" & p$year == 2024, ]
  expect_equal(us$gen_twh, 4400, tolerance = 0.05)        # ~4.4 PWh US generation 2024
  expect_equal(us$gen_mwh_pc, 12.9, tolerance = 0.05)
})

test_that("processed prices: no duplicates, US industrial price in plausible band", {
  skip_if_not(file.exists(proc("prices_annual.csv")))
  pr <- rd("prices_annual.csv")
  expect_false(anyDuplicated(pr[, c("iso", "year", "what")]) > 0)
  us <- pr[pr$iso == "USA" & pr$what == "electricity" & pr$year == 2024, ]
  expect_equal(us$usd_mwh, 81.3, tolerance = 0.01)
  expect_true(all(pr$usd_mwh[!is.na(pr$usd_mwh)] > 10 & pr$usd_mwh[!is.na(pr$usd_mwh)] < 600))
  eu <- pr[pr$iso == "EU" & pr$what == "electricity" & pr$year %in% 2017:2019, ]
  expect_true(all(!is.na(eu$defl)))                       # EU deflated with Eurostat price index
})

test_that("3C change file: China solar addition is the single largest entry", {
  skip_if_not(file.exists(proc("change_2021_latest.csv")))
  ch <- rd("change_2021_latest.csv")
  g <- ch[ch$var == "gw" & !is.na(ch$change), ]
  expect_equal(g$iso[which.max(g$change)], "CHN")
  expect_equal(g$tech[which.max(g$change)], "Solar")
})
