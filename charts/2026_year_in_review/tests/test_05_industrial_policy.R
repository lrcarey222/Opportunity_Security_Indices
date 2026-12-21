# Chart family 5 (industrial policy): fast tests of the pure helpers and the processed tables.
# Run: Rscript -e "testthat::test_file('tests/test_05_industrial_policy.R')"  (from charts/2026_year_in_review)
library(testthat)
yd <- Sys.getenv("YIR_DIR", if (basename(getwd()) == "tests") dirname(getwd()) else getwd())
source(file.path(yd, "R", "yir_style.R"))
source(file.path(yd, "R", "policy_data.R"))
pp <- function(...) file.path(yd, "data", "processed", "05_industrial_policy", ...)

test_that("tech strength is the mean over the six stages and adds the derived critical-minerals column", {
  x <- expand.grid(country = "AAA", tech = c("Batteries", "Electric Vehicles", "Wind"), stage = POL_STAGES, stringsAsFactors = FALSE)
  x$strength <- seq_len(nrow(x)); x$n_records <- 1; x$need <- 0.5
  t <- pol_tech_strength(x)
  expect_equal(t$strength[t$tech == "Batteries"], mean(x$strength[x$tech == "Batteries"]))
  cm <- merge(x, POL_CRITMIN_CELLS, by = c("tech", "stage"))
  expect_equal(t$strength[t$tech == "Critical minerals"], mean(cm$strength))
  expect_equal(t$n_cells[t$tech == "Critical minerals"], 6)
})

test_that("record dating and cutoff keep undated records and drop later ones", {
  recs <- list(list(policy_id = "a"), list(policy_id = "b", announcement_date = "2026-03-01"),
               list(policy_id = "c", announcement_date = "2024-01-01", implementation_date = "2026-12-04"),
               list(policy_id = "d", implementation_date = "2025-06-01"))
  k <- vapply(pol_filter_records_cutoff(recs, "2025-12-01"), `[[`, "", "policy_id")
  expect_equal(k, c("a", "d"))
  k2 <- vapply(pol_filter_records_cutoff(recs, "2026-12-01"), `[[`, "", "policy_id")
  expect_equal(k2, c("a", "b", "d"))   # c is effective 2026-12-04
  expect_equal(pol_record_date("2024-01-01", "2026-12-04"), as.Date("2026-12-04"))
  expect_true(is.na(pol_record_date(NA, NA)))
})

test_that("enacted filter and money stripping touch only what they should", {
  recs <- list(list(policy_id = "a", status = "in_force", evidence = list(materiality_gap_coverage = list(value = 0.3), legal_form = list(value = "statute"))),
               list(policy_id = "b", status = "announced"), list(policy_id = "c", status = "proposed"))
  expect_equal(length(pol_filter_records_enacted(recs)), 1)
  s <- pol_strip_money_evidence(recs)
  expect_null(s[[1]]$evidence$materiality_gap_coverage)
  expect_equal(s[[1]]$evidence$legal_form$value, "statute")
})

test_that("glyph classes keep missing, unknown and zero apart", {
  g <- pol_glyph(c(NA, NA, 30, 50, 10, 20), c("positive", "zero", "unknown", "zero", "zero", "positive"))
  expect_equal(g, c("spend_only", "no_strength", "unknown_spend", "strong_zero", "zero_spend", "bubble"))
  expect_equal(pol_fiscal_status(c(NA, 0, -5, 3), c(FALSE, TRUE, TRUE, TRUE)), c("unknown", "zero", "zero", "positive"))
})

test_that("portfolio helpers", {
  w <- rbind(A = c(1, 2, 3), B = c(2, 4, 6), C = c(3, 2, 1))
  s <- pol_similarity(w - rowMeans(w), yir_cosine)
  expect_equal(unname(s["A", "B"]), 1); expect_equal(unname(s["A", "C"]), -1)
  df <- data.frame(country = c("A", "A", "B", "B"), strength = c(1, 3, 2, 2))
  expect_equal(pol_shares(df)$share, c(0.25, 0.75, 0.5, 0.5))
  expect_equal(pol_relative(df)$relative, c(0.5, 1.5, 1, 1))
  expect_true(is.na(pol_cor(1:4, 1:4)[["r"]]))
  expect_equal(pol_demand_tech(c("EV", "heat pumps")), c("Electric Vehicles", NA))
})

test_that("processed tables: no duplicates, valid ranges, missing is not zero", {
  skip_if_not(file.exists(pp("country_tech.csv")))
  ct <- read.csv(pp("country_tech.csv"), stringsAsFactors = FALSE)
  expect_false(anyDuplicated(ct[, c("country", "tech")]) > 0)
  expect_true(all(ct$strength >= 0 & ct$strength <= 100, na.rm = TRUE))
  expect_true(all(is.na(ct$strength[ct$country == "EU"])))                  # no EU strength set: missing, never 0
  expect_true(all(is.na(ct$fiscal_usd2024[ct$country == "RUS"])))            # no Russian ledger: unknown, never 0
  expect_true(all(ct$fiscal_status[ct$country == "RUS"] == "unknown"))
  expect_true(all(!is.na(ct$fiscal_usd2024[ct$country %in% c("USA", "CHN", "JPN")])))
  ips <- read.csv(pp("ips_cells.csv"), stringsAsFactors = FALSE)
  expect_equal(nrow(ips), 19 * 66); expect_true(all(ips$methodology_version == "0.9.0"))
  expect_setequal(unique(ips$stage), POL_STAGES)
})

test_that("fiscal rebuild matches the published cross-country comparison within deflator differences", {
  skip_if_not(file.exists(pp("qc_fiscal_vs_ausub_comparison.csv")))
  qc <- read.csv(pp("qc_fiscal_vs_ausub_comparison.csv"))
  expect_true(all(qc$ratio > 0.95 & qc$ratio < 1.10))   # 2024 USD here vs nominal USD there
})

test_that("baseline engine rerun reproduces production exactly", {
  skip_if_not(file.exists(pp("ips_variants", "reproduction_check.csv")))
  r <- read.csv(pp("ips_variants", "reproduction_check.csv"))
  expect_lt(r$max_abs_diff_strength, 1e-6); expect_equal(r$matched, r$cells)
})

# ---- chart 5H: policy moments timeline (R/policy_timeline.R) ----
source(file.path(yd, "R", "policy_timeline.R"))

test_that("daily cumulative counts fold 29 February, cut the as-of year and draw on the plot-year calendar", {
  e <- data.frame(announced = as.Date(c("2024-02-29", "2024-02-28", "2024-12-31", "2025-01-01", "2025-03-02", "2025-03-05", NA)),
                  year = c(2024, 2024, 2024, 2025, 2025, 2025, 2025))
  cum <- pt_daily_cumulative(e, years = c(2024, 2025), as_of = "2025-03-03")
  y24 <- cum[cum$year == 2024, ]; y25 <- cum[cum$year == 2025, ]
  expect_equal(nrow(y24), 365)
  expect_equal(y24$n_day[y24$date == as.Date("2025-02-28")], 2)
  expect_equal(max(y24$cum), 3)
  expect_equal(max(y25$date), as.Date("2025-03-03"))
  expect_equal(max(y25$cum), 2)   # 5 March is after as_of; NA dates are dropped
})

test_that("moments take class and running count from GTA and stop on a missing act or a date mismatch", {
  e <- data.frame(state_act_id = c(1, 1, 2), year = 2026, announced = as.Date(c("2026-02-05", "2026-02-05", "2026-03-04")),
                  family = c("Domestic subsidies", "Trade defence", "Domestic subsidies"))
  cum <- pt_daily_cumulative(e, years = 2026, as_of = "2026-12-14")
  m <- data.frame(n = 1:2, state_act_id = c(1, 2), announced = c("2026-02-05", "2026-03-04"), actor = "X", label = "y")
  out <- pt_moments(m, e, cum, 2026)
  expect_equal(out$class, c("restrict", "support"))
  expect_equal(out$n_interventions, c(2L, 1L))
  expect_equal(out$cum, c(2, 3))
  expect_error(pt_moments(transform(m, state_act_id = c(1, 9)), e, cum, 2026), "no in-scope")
  expect_error(pt_moments(transform(m, announced = c("2026-02-06", "2026-03-04")), e, cum, 2026), "differs from GTA")
})

test_that("markers within the minimum gap stack into higher lanes", {
  m <- data.frame(date = as.Date(c("2026-03-01", "2026-03-10", "2026-03-20", "2026-06-01")), cum = 100)
  out <- pt_marker_lanes(m, lift = 10, step = 5, min_gap = 14)
  expect_equal(out$y_marker, c(110, 115, 120, 110))
})
