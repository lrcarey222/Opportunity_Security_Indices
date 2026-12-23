root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
source(file.path(root, "R", "capability_space", "cs_schema.R"))
source(file.path(root, "R", "capability_space", "cs_epa_trends.R"))

page_t21 <- paste(
  "Table 2.1. Production and Fuel Economy for Model Year 1975-2025",
  "                Production   Real-World                          Production   Real-World",
  " Model Year          (000)     FE (MPG)          Model Year           (000)     FE (MPG)",
  " 1975               10,224          13.1         2001                15,605          19.6",
  " 1999               15,215          19.7         2025 (prelim)                       28.1",
  " 2000               16,571          19.8", sep = "\n")

test_that("year tables split side-by-side blocks and right-align blank cells", {
  x <- cs_epa_parse_year_table(page_t21, c("production_thousand", "real_world_fe_mpg"), blocks = 2)
  expect_equal(x$value[x$key == "2001" & x$column == "production_thousand"], 15605)
  expect_true(is.na(x$value[x$key == "2025" & x$column == "production_thousand"]))
  expect_equal(x$value[x$key == "2025" & x$column == "real_world_fe_mpg"], 28.1)
  expect_true(all(x$preliminary[x$key == "2025"]))
  expect_equal(nrow(x), 5 * 2)
})

test_that("'-' and percentages parse; manufacturer tables keep multi-word names", {
  pg <- " 1975                 0.2%       99.8%             -\n 2024   0.7%   17.2%   57.6%"
  x <- cs_epa_parse_year_table(pg, c("a", "b", "c"))
  expect_true(is.na(x$value[x$key == "1975" & x$column == "c"]))
  expect_equal(x$value[x$key == "2024" & x$column == "c"], 57.6)
  m <- cs_epa_parse_name_table(" Tesla   117.1  4410\n All Manufacturers  27.2  4354\n Model Year 2024", c("fe", "w"))
  expect_equal(m$key[m$column == "w"], c("Tesla", "All Manufacturers"))
})

test_that("the TOC entry is not taken for the table page", {
  pages <- c("Table 2.1. Production and Fuel Economy .............. 12", page_t21)
  expect_equal(cs_epa_find_page(pages, "Table 2.1. Production and Fuel"), 2)
})

test_that("powertrain classification counts each model type once", {
  d <- data.frame(
    MODEL_YEAR = "2024", `CAFE Mfr Name` = c("A", "A", "A", "B", "B", "B"),
    `Compliance Category` = "PV", MODEL_TYPE_INDEX = c("1", "1", "2", "1", "2", "2"),
    DRIVE_SOURCE = c("C", "E", "E", "C", "C", "E"), FUEL_USAGE = c("G", "G", "EL", "G", "GP", "GP"),
    CHARGE_DEPLETING_FE_CALC_APPR = c("", "", "", "", "X", "X"), `CAFE Domestic/Import Cd` = c("D", "D", "I", "", "I", "I"),
    Model_Type_Actual_Prod_Vol = c("100", "100", "50", "10", "5", "5"), check.names = FALSE, stringsAsFactors = FALSE)
  mt <- cs_epa_model_types(d)
  expect_equal(sum(mt$volume), 165)
  expect_equal(sort(mt$powertrain), c("BEV", "HEV", "ICE", "PHEV"))
  expect_equal(mt$cafe_fleet[mt$manufacturer == "B" & mt$powertrain == "ICE"], "none")
  a <- cs_epa_mfr_powertrain(mt)
  obs <- cs_epa_trends_observations(
    data.frame(table_id = "t4_2", key = "2024", preliminary = FALSE, column = c("bev", "fcev"), value = c(7.2, 0), page = 92L),
    a, vintage = "2026-12-15", extraction_date = "2026-12-15", report_label = "test")
  expect_equal(names(obs), CS_OBS_COLUMNS)
  expect_false(any(duplicated(obs$observation_id)))
  expect_equal(obs$status[obs$classification_code == "powertrain:fcev"], "reported")
  expect_equal(obs$evidence_type[obs$indicator_id == "epa_trends.production_by_mfr_powertrain"][1], "derived")
})
