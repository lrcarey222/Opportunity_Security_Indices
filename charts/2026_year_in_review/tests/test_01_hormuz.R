# Chart family 1 (Hormuz): tests for the pure functions and validations of the processed data.
#   Rscript -e "testthat::test_file('charts/2026_year_in_review/tests/test_01_hormuz.R')"
library(testthat)
yd <- Sys.getenv("YIR_DIR", "")
if (!nzchar(yd)) yd <- if (file.exists("R/hormuz_data.R")) "." else if (file.exists("../R/hormuz_data.R")) ".." else "charts/2026_year_in_review"
source(file.path(yd, "R", "yir_style.R")); source(file.path(yd, "R", "hormuz_data.R"))

mk_ev <- function(iso = "AAA", start = "2023-01-01", n = 40, share = function(t) 10 + 0.5 * t, all = 1000) {
  d <- seq(as.Date(start), by = "month", length.out = n); t <- seq_len(n) - 1
  ev <- round(all * share(t) / 100)
  data.frame(iso = iso, area = iso, date = d, bev = ev, phev = 0, ev = ev, all = all, region = "Asia", asean = FALSE, eu_member = FALSE,
             share_ev = 100 * ev / all, share_bev = 100 * ev / all)
}

test_that("month arithmetic", {
  expect_equal(hz_add_months(as.Date("2026-02-15"), -12), as.Date("2025-02-01"))
  expect_equal(hz_month_diff(as.Date("2022-02-01"), as.Date("2022-11-01")), 9)
  expect_equal(hz_month_diff(as.Date("2026-02-01"), as.Date("2025-08-01")), -6)
})

test_that("monthly averaging drops missing values and never fills zeros", {
  df <- data.frame(date = c("2026-01-02", "2026-01-03", "2026-02-02", "2026-03-02"), value = c("10", "20", ".", "30"))
  m <- hz_fred_monthly(df, "X", "u", "x")
  expect_equal(m$value, c(15, 30))
  expect_false(as.Date("2026-02-01") %in% m$date)   # February had only a missing value: absent, not 0
})

test_that("index base period = 100", {
  p <- data.frame(date = seq(as.Date("2025-10-01"), by = "month", length.out = 6), series = "A", value = c(50, 60, 80, 100, 120, 160))
  i <- hz_index_prices(p, "2025-12-01", "2026-02-01")
  expect_equal(mean(i$index[i$date >= as.Date("2025-12-01") & i$date <= as.Date("2026-02-01")]), 100)
})

test_that("window share requires complete windows (missing != zero)", {
  x <- mk_ev(); x$ev[5] <- NA
  expect_true(is.na(hz_window_share(x, x$date[4], x$date[6])))
  expect_equal(hz_window_share(x, x$date[1], x$date[3]), 100 * sum(x$ev[1:3]) / 3000)
})

test_that("a steady linear trend gives zero acceleration; a jump after onset is detected", {
  x <- mk_ev(n = 44)
  r <- hz_before_after(x, "2025-09-01", "2026-02-01", "2026-03-01", "2026-08-01")
  expect_equal(r$acceleration_pp, 0, tolerance = 0.2)
  expect_equal(r$pre_yoy_pp, 6, tolerance = 0.2)        # 0.5 pp/month x 12
  y <- mk_ev(n = 44, share = function(t) 10 + 0.5 * t + ifelse(t >= 38, 5, 0))   # +5 pp from Mar 2026
  r2 <- hz_before_after(y, "2025-09-01", "2026-02-01", "2026-03-01", "2026-08-01")
  expect_equal(r2$acceleration_pp, 5, tolerance = 0.2)
  tf <- hz_trend_fit(y, "2023-01-01", "2026-02-01", "2026-03-01", "2026-08-01")
  expect_equal(tf$deviation_pp, 5, tolerance = 0.2)
})

test_that("aggregates only sum complete months", {
  a <- mk_ev("A", n = 12); b <- mk_ev("B", n = 10)
  agg <- hz_ev_aggregate(rbind(a, b), c("A", "B"), "AB", "A+B")
  expect_equal(nrow(agg), 10)
  expect_equal(agg$all[1], 2000)
})

test_that("crisis alignment puts the onset month at 0", {
  x <- mk_ev(start = "2021-06-01", n = 24)
  a <- hz_align(x, "2022-02-01", "2022", -6, 9)
  expect_equal(range(a$rel_month), c(-6, 9))
  expect_equal(a$date[a$rel_month == 0], as.Date("2022-02-01"))
})

test_that("exposure combines dependence and Gulf shares within [0, 1]", {
  dep <- data.frame(iso = c("A", "B"), oil_cons_twh = c(100, 100), gas_cons_twh = c(0, 100), oil_net_import_raw = c(1, -0.5),
                    gas_net_import_raw = c(NA, 1), og_net_import_raw = c(1, 0.25))
  gl <- data.frame(iso = c("A", "B"), oil_gulf_share = c(0.5, 0.9), lng_gulf_share = c(NA, 0.2))
  e <- hz_hormuz_exposure(dep, gl)
  expect_equal(e$hormuz_exposure[e$iso == "A"], 0.5)
  expect_equal(e$hormuz_exposure[e$iso == "B"], (0 + 100 * 1 * 0.2) / 200)   # exporter's oil exposure floored at 0
  expect_true(all(e$og_net_import >= 0 & e$og_net_import <= 1))
})

# ---- processed-data validations (skipped when the pipeline has not run) ----
pdir <- file.path(yd, "data", "processed", "01_hormuz")
test_that("processed EV data: no duplicates, shares in range, BEV + PHEV = EV", {
  f <- file.path(pdir, "ev_monthly.csv"); skip_if_not(file.exists(f))
  ev <- utils::read.csv(f)
  expect_equal(anyDuplicated(ev[, c("iso", "date")]), 0)
  expect_true(all(ev$share_ev >= 0 & ev$share_ev <= 100, na.rm = TRUE))
  k <- !is.na(ev$bev) & !is.na(ev$phev) & !is.na(ev$ev)
  expect_lt(max(abs(ev$bev[k] + ev$phev[k] - ev$ev[k])), 2)
  expect_true(all(c("CHN", "USA", "EU", "JPN", "KOR", "IND", "World") %in% ev$iso))
})
test_that("processed prices: units, no incomplete current month, positive", {
  f <- file.path(pdir, "prices_monthly.csv"); skip_if_not(file.exists(f))
  p <- utils::read.csv(f)
  expect_true(all(p$value > 0))
  expect_equal(sort(unique(p$unit)), c("USD per barrel", "USD per gallon", "USD per MMBtu"))
  expect_true(max(as.Date(p$date)) < as.Date(format(Sys.Date(), "%Y-%m-01")))
  expect_equal(anyDuplicated(p[, c("series", "date")]), 0)
})
test_that("exposure shares bounded; EU members not double counted in the scatter", {
  f <- file.path(pdir, "scatter_1c.csv"); skip_if_not(file.exists(f))
  s <- utils::read.csv(f)
  expect_true(all(s$oil_net_import >= 0 & s$oil_net_import <= 1))
  expect_true(all(s$hormuz_exposure >= 0 & s$hormuz_exposure <= 1, na.rm = TRUE))
  expect_false(any(c("DEU", "FRA", "ITA", "ESP", "NLD") %in% s$iso))
  expect_true("EU" %in% s$iso)
})
