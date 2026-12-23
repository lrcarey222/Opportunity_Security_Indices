# UK subsidy ledger: which rows carry a below-market ratio (config/gbr_subsidies/awards.csv, written by
# scripts/utils/subsidy_config/classify_generic.py). Overrides match program + recipient + project, so a "local authorit"
# pattern meant for National Wealth Fund lending once put 21 council grants at 5% of face value.
library(testthat)
root <- normalizePath(test_path("..", ".."), winslash = "/", mustWork = TRUE)
gbr <- utils::read.csv(file.path(root, "config", "gbr_subsidies", "awards.csv"), colClasses = "character", na.strings = character(0),
                       encoding = "UTF-8")
gbr$ratio <- as.numeric(gbr$subsidy_ratio)

test_that("only National Wealth Fund loans carry the 5% local-authority ratio", {
  x <- gbr[gbr$ratio %in% 0.05, ]
  expect_gt(nrow(x), 0)
  expect_true(all(x$instrument == "loan"))
  expect_true(all(grepl("National Wealth Fund|UK Infrastructure Bank", x$agency)))
})

test_that("counted UK grants stand at full value", {
  x <- gbr[gbr$counts == "TRUE" & gbr$instrument == "grant", ]
  expect_gt(nrow(x), 50)
  expect_identical(x$record_id[!x$ratio %in% 1], character(0))
})

test_that("Heat Networks Investment Project loans keep their own 15% ratio", {
  x <- gbr[grepl("^Heat Networks Investment Project", gbr$program) & gbr$instrument == "loan", ]
  expect_gt(nrow(x), 0)
  expect_true(all(x$ratio == 0.15))
})
