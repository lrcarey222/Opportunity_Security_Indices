# Chart family 2 (AI): tests for the pure functions and validations of the processed data.
#   Rscript -e "testthat::test_file('charts/2026_year_in_review/tests/test_02_ai.R')"
library(testthat)
yd <- Sys.getenv("YIR_DIR", "")
if (!nzchar(yd)) yd <- if (file.exists("R/ai_data.R")) "." else if (file.exists("../R/ai_data.R")) ".." else "charts/2026_year_in_review"
source(file.path(yd, "R", "yir_style.R")); source(file.path(yd, "R", "ai_data.R")); source(file.path(yd, "R", "ai_charts.R"))

test_that("quarter helpers", {
  expect_equal(ai_quarter(as.Date(c("2022-01-01", "2022-03-31", "2022-04-01", "2026-12-31"))), c("2022Q1", "2022Q1", "2022Q2", "2026Q4"))
  expect_equal(ai_quarter(as.Date(character())), character())
  expect_equal(ai_qseq("2021Q3", "2022Q2"), c("2021Q3", "2021Q4", "2022Q1", "2022Q2"))
  expect_equal(ai_qend(c("2022Q1", "2022Q4")), as.Date(c("2022-03-31", "2022-12-31")))
  expect_equal(ai_qlag("2022Q1"), "2021Q4")
})

test_that("trailing sums require complete windows (missing is not zero)", {
  expect_equal(ai_trailing_sum(c(1, 2, 3, 4, 5), 4), c(NA, NA, NA, 10, 14))
  expect_true(is.na(ai_trailing_sum(c(1, NA, 3, 4, 5), 4)[5]))
  m <- seq(as.Date("2021-01-01"), by = "month", length.out = 24)
  q <- ai_t12m_quarterly(m, rep(1, 24))
  expect_equal(q$value[q$quarter == "2021Q4"], 12)
  expect_true(is.na(q$value[q$quarter == "2021Q3"]))
  q2 <- ai_t12m_quarterly(m[-14], rep(1, 23))          # a gap month -> windows spanning it are NA
  expect_true(is.na(q2$value[q2$quarter == "2022Q2"]))
})

test_that("SEC YTD facts are differenced into quarters, direct quarters win", {
  f <- data.frame(start = c("2025-01-01", "2025-01-01", "2025-01-01", "2025-01-01", "2025-04-01"),
                  end = c("2025-03-31", "2025-06-30", "2025-09-30", "2025-12-31", "2025-06-30"),
                  val = c(10, 25, 45, 70, 15), filed = "2026-02-01", stringsAsFactors = FALSE)
  q <- ai_sec_quarters(f)
  expect_equal(q$quarter, c("2025Q1", "2025Q2", "2025Q3", "2025Q4"))
  expect_equal(q$value, c(10, 15, 20, 25))               # Q4 = FY - 9M
  expect_equal(q$method[q$quarter == "2025Q2"], "reported quarter")
  # a restated (later-filed) fact replaces the original
  f2 <- rbind(f, data.frame(start = "2025-01-01", end = "2025-09-30", val = 46, filed = "2026-03-01"))
  expect_equal(ai_sec_quarters(f2)$value[4], 24)
})

test_that("index base = 100 under both rules", {
  q <- ai_qseq("2022Q1", "2023Q4")
  v <- c(1, 2, 3, 4, 5, 6, 7, 8)
  expect_equal(mean(ai_index_q(q, v)[1:4]), 100)                    # price/stock: 2022 average = 100
  expect_equal(ai_index_q(q, v, flow = TRUE)[4], 100)               # T4Q flow: value at 2022Q4 (calendar 2022) = 100
  expect_equal(ai_index_q(q, v, base = "2022Q1")[1], 100)
  expect_true(all(is.na(ai_index_q(q, c(NA, 2, 3, 4, 5, 6, 7, 8)))))  # incomplete base year -> NA, not a partial base
})

test_that("capacity stock and technology groups", {
  g <- data.frame(mw = c(100, 50, 30), op_date = as.Date(c("2020-01-01", "2023-06-01", "2010-01-01")),
                  ret_date = as.Date(c(NA, NA, "2022-12-01")))
  expect_equal(ai_capacity_stock(g, as.Date(c("2021-12-31", "2023-12-31"))), c(130, 150))
  expect_equal(ai_tech_group(c("Solar Photovoltaic", "Batteries", "Natural Gas Fired Combined Cycle", "Onshore Wind Turbine", "Nuclear")),
               c("Solar", "Battery storage", "Gas", "Wind", "Nuclear"))
  expect_false(any(ai_is_firm(c("Solar", "Wind", "Battery storage"))))
})

# ---- processed-data validations (skipped when the data have not been built) -----------------------------------------------
pd <- file.path(yd, "data", "processed", "02_ai")
test_that("processed quarterly series: no duplicates, sane units, 2022 = 100", {
  f <- file.path(pd, "quarterly_series_raw.csv"); skip_if_not(file.exists(f))
  r <- read.csv(f, stringsAsFactors = FALSE)
  expect_equal(anyDuplicated(r[, c("series_id", "quarter")]), 0)
  expect_true(all(r$value[!is.na(r$value)] > 0))
  idx <- read.csv(file.path(pd, "index_2022_100.csv"), stringsAsFactors = FALSE)
  for (id in unique(idx$series_id)) {
    z <- idx[idx$series_id == id & substr(idx$quarter, 1, 4) == "2022", ]
    if (all(is.na(z$index))) next   # no 2022 data (e.g. CoreWeave, listed 2025): not indexable, left NA
    k <- r$kind[r$series_id == id][1]
    if (k == "flow_t4q") expect_equal(z$index[z$quarter == "2022Q4"], 100, tolerance = 1e-8) else expect_equal(mean(z$index), 100, tolerance = 1e-8)
  }
  # magnitudes: US retail sales ~3.8-4.3 PWh; US capacity ~1.1-1.4 TW; big-four capex T4Q $100-900bn
  s <- r[r$series_id == "elec_us_sales" & !is.na(r$value), "value"]; expect_true(all(s > 3.6e12 & s < 4.6e12))
  cpt <- r[r$series_id == "cap_us_total" & !is.na(r$value), "value"]; expect_true(all(cpt > 1.0e9 & cpt < 1.5e9))
  cx <- r[r$series_id == "capex_big4" & !is.na(r$value), "value"]; expect_true(all(cx > 1e11 & cx < 9e11))
})

test_that("SEMI hand-entered billings: regions add to world, one row per period-region", {
  f <- file.path(yd, "data", "raw", "02_ai", "manual", "semi_billings.csv"); skip_if_not(file.exists(f))
  s <- read.csv(f, stringsAsFactors = FALSE)
  expect_equal(anyDuplicated(s[, c("period_type", "period", "region")]), 0)
  expect_true(all(nzchar(s$source_url)))
  w <- s[s$region == "World", ]; parts <- stats::aggregate(value_usd_bn ~ period_type + period, s[s$region != "World", ], sum)
  m <- merge(w, parts, by = c("period_type", "period"))
  expect_true(all(abs(m$value_usd_bn.x - m$value_usd_bn.y) < 0.1))
})
