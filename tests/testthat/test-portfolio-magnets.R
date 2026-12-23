# The generated magnets datasets follow the shared programme rules (scripts/60, R/portfolio/pm_build.R).
root <- testthat::test_path("..", "..")
dirs <- list.files(file.path(root, "config", "portfolio"), "^pilot_magnets", full.names = TRUE)

test_that("magnet plants started together share no learning, and second-wave plants wait for finished ones", {
  expect_gt(length(dirs), 0)
  for (d in dirs) {
    iv <- utils::read.csv(file.path(d, "interventions.csv"), stringsAsFactors = FALSE, na.strings = "")
    b <- iv[iv$intervention_id == "MAG_DOM_CFD", ]; f <- iv[!is.na(iv$follows), ]
    expect_equal(as.numeric(b$tranche_cost_mult), 1, info = d)
    expect_gt(nrow(f), 0)
    expect_true(all(f$follows == "MAG_DOM_CFD" & f$follows_min_plants >= 1), info = d)
    expect_true(all(f$follows_max_total == b$n_tranches), info = d)
    expect_true(all(f$earliest_start >= b$earliest_start + b$lead_time_years), info = d)
    expect_true(all(f$procurement_incremental_annual < b$procurement_incremental_annual), info = d)
  }
})

test_that("finished magnets earn no 45X unless the what-if credit case is chosen", {
  tax <- function(d) sum(utils::read.csv(file.path(d, "interventions.csv"))$tax_expenditure_annual)
  whatif <- grepl("_credit-", basename(dirs))
  expect_true(all(vapply(dirs[!whatif], tax, numeric(1)) == 0))
  expect_true(all(vapply(dirs[whatif], tax, numeric(1)) > 0))
})
