# Subsidy ledgers: technology tags must come from whole words (config/<iso>_subsidies/awards.csv, written by
# scripts/utils/subsidy_config/classify_generic.py). A bare "wind" pattern once filed "windows" and "wind-down" as Wind.
library(testthat)
root <- normalizePath(test_path("..", ".."), winslash = "/", mustWork = TRUE)
files <- list.files(file.path(root, "config"), pattern = "^awards\\.csv$", recursive = TRUE, full.names = TRUE)
files <- files[grepl("_subsidies/awards\\.csv$", files)]
read_awards <- function(f) utils::read.csv(f, colClasses = "character", na.strings = character(0), encoding = "UTF-8")
text_of <- function(d) paste(d$technology_note, d$project, d$program)

test_that("no Wind tag rests on windows, funding windows, windfalls or wind-downs", {
  expect_gt(length(files), 20)
  for (f in files) {
    d <- read_awards(f); x <- text_of(d)
    lookalike <- grepl("window|windfall|wind.?down", x, ignore.case = TRUE, perl = TRUE)
    real <- grepl("\\bwind\\b(?!.?down)|\\bwind ?(farm|power)|rare.?earth|magnet|renewable|clean (power|electricity|energy)|clean.?tech",
                  x, ignore.case = TRUE, perl = TRUE)
    expect_identical(d$record_id[grepl("Wind|", d$cells, fixed = TRUE) & lookalike & !real], character(0), info = f)
  }
})

test_that("named programmes sit in the technology their own description gives", {
  cells <- function(iso, pattern) {
    d <- read_awards(file.path(root, "config", paste0(iso, "_subsidies"), "awards.csv")); unique(d$cells[grepl(pattern, d$program)])
  }
  expect_identical(cells("ita", "^Ecobonus \\("), "Buildings efficiency|Deployment")
  expect_identical(cells("ita", "Linea Adriatica"), "Gas|Deployment")
  expect_identical(cells("deu", "^Hard-coal sales subsidies"), "Coal|Extraction")
  expect_identical(cells("gbr", "^Renewable Heat Incentive"), "Buildings efficiency|Deployment")
  expect_identical(cells("can", "^Clean Technology Investment Tax Credit"), "Cross-cutting energy|Deployment")
})

test_that("the generic classifier holds no stray backspace characters (a mangled \\b)", {
  f <- file.path(root, "scripts", "utils", "subsidy_config", "classify_generic.py")
  expect_false(as.raw(8) %in% readBin(f, "raw", file.info(f)$size))
})
