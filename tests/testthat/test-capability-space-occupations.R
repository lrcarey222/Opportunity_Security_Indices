root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
source(file.path(root, "R", "capability_space", "cs_schema.R"))
source(file.path(root, "R", "capability_space", "cs_occupations.R"))

onet_fixture <- function() {
  data.frame(
    `O*NET-SOC Code` = c("17-2141.00", "17-2141.00", "17-2141.02"),
    `Element ID` = c("2.C.3.b", "2.C.3.b", "2.C.3.b"),
    `Element Name` = "Engineering and Technology",
    `Scale ID` = c("IM", "LV", "IM"),
    `Data Value` = c("4.50", "5.10", "3.20"),
    N = c("25", "25", "n/a"),
    `Standard Error` = c("0.1100", "0.2000", "n/a"),
    `Lower CI Bound` = c("4.28", "4.70", "n/a"),
    `Upper CI Bound` = c("4.72", "5.50", "n/a"),
    `Recommend Suppress` = c("N", "N", "Y"),
    `Not Relevant` = c("n/a", "N", "n/a"),
    Date = c("08/2023", "08/2023", "07/2019"),
    `Domain Source` = c("Incumbent", "Incumbent", "Analyst"),
    check.names = FALSE, stringsAsFactors = FALSE)
}

test_that("O*NET ratings normalise with n/a as NA and flags as logical", {
  r <- cs_occupations_normalize_ratings(onet_fixture(), "knowledge")
  expect_equal(r$data_value, c(4.5, 5.1, 3.2))
  expect_true(is.na(r$n[3]) && is.na(r$se[3]))
  expect_equal(r$recommend_suppress, c(FALSE, FALSE, TRUE))
  expect_equal(r$not_relevant, c(NA, FALSE, NA))
  expect_true(all(is.na(r$category)))
  expect_equal(unique(r$domain), "knowledge")
})

test_that("O*NET observations: occupation in classification, element in series id, unique ids", {
  r <- cs_occupations_normalize_ratings(onet_fixture(), "knowledge")
  o <- cs_occupations_onet_observations(r, "O*NET test", "2026-12-15", "2026-12-15")
  expect_equal(o$indicator_id, c("onet.knowledge_importance", "onet.knowledge_level", "onet.knowledge_importance"))
  expect_equal(o$classification_code, c("17-2141.00", "17-2141.00", "17-2141.02"))
  expect_equal(unique(o$source_series_id), "2.C.3.b")
  expect_equal(o$period, c("2023", "2023", "2019"))
  expect_equal(o$quality_flag, c("good", "good", "poor"))
  expect_equal(o$uncertainty[1], 0.11)
  expect_false(anyDuplicated(o$observation_id) > 0)
  # Two elements of the same occupation/indicator/period must not collide.
  r2 <- r[1, ]; r2$element_id <- "2.C.3.a"
  o2 <- cs_occupations_onet_observations(rbind(r[1, ], r2), "x", "v", "d")
  expect_false(o2$observation_id[1] == o2$observation_id[2])
})

test_that("O*NET-SOC -> SOC 2018 concordance flags many-to-one", {
  occ <- data.frame(`O*NET-SOC Code` = c("17-2141.00", "17-2141.02", "51-4041.00"),
                    Title = c("Mechanical Engineers", "Automotive Engineers", "Machinists"),
                    Description = "x", check.names = FALSE)
  c <- cs_occupations_onet_soc_concordance(occ)
  expect_equal(c$soc2018_code, c("17-2141", "17-2141", "51-4041"))
  expect_equal(c$many_to_one, c(TRUE, TRUE, FALSE))
  expect_equal(c$mapping_quality, c("partial", "partial", "exact"))
  expect_equal(c$is_soc_base, c(TRUE, FALSE, TRUE))
})

test_that("OEWS series ids and industry codes", {
  expect_equal(cs_occupations_oews_industry(c("3361", "325", "33631", "336111")),
               c("336100", "325000", "336310", "336111"))
  id <- cs_occupations_oews_series_id("336100", "17-2141", "01")
  expect_equal(id, "OEUN000000033610017214101")
  p <- cs_occupations_parse_series_id(c(id, "OEUN00000003330A100000004"))
  expect_equal(p$oews_industry, c("336100", "3330A1"))
  expect_equal(p$soc6, c("172141", "000000"))
  expect_equal(p$datatype, c("01", "04"))
  expect_equal(lengths(cs_occupations_batches(1:120, 50)), c(`1` = 50L, `2` = 50L, `3` = 20L))
})

test_that("OEWS value flags keep suppressed and top-coded cells distinct from zero", {
  v <- cs_occupations_oews_value(c("4330", "0", "#", "*", NA, "-"))
  expect_equal(v$status, c("reported", "zero", "not_available", "not_available", "not_available", "not_available"))
  expect_true(all(is.na(v$value[3:6])))
  expect_match(v$value_note[3], "top-coded")
})

test_that("BLS response parses and builds observations with RSE and derived shares", {
  resp <- list(status = "REQUEST_SUCCEEDED", Results = list(series = list(
    list(seriesID = "OEUN000000033610000000001", data = list(list(year = "2025", period = "A01", value = "284300", footnotes = list(list())))),
    list(seriesID = "OEUN000000033610017214101", data = list(list(year = "2025", period = "A01", value = "4330", footnotes = list(list())))),
    list(seriesID = "OEUN000000033610017214102", data = list(list(year = "2025", period = "A01", value = "12.5", footnotes = list(list())))),
    list(seriesID = "OEUN000000033610017214104", data = list(list(year = "2025", period = "A01", value = "#", footnotes = list(list(text = "top coded"))))),
    list(seriesID = "OEUN000000033610019101201", data = list())
  )))
  p <- cs_occupations_parse_bls(resp)
  expect_equal(nrow(p), 5)
  expect_true(is.na(p$value_raw[5]))
  ind <- data.frame(oews_industry = "336100", naics = "3361", label = "Motor vehicles")
  o <- cs_occupations_oews_observations(p, ind, c("17-2141" = "Mechanical Engineers"), "2026-12-15", "2026-12-15")
  expect_equal(nrow(o), 4)
  e <- o[o$indicator_id == "oews.employment" & o$classification_code == "17-2141", ]
  expect_equal(e$value, 4330)
  expect_equal(e$uncertainty, 12.5)
  expect_equal(e$quality_flag, "caution")
  w <- o[o$indicator_id == "oews.annual_mean_wage", ]
  expect_true(is.na(w$value)); expect_equal(w$status, "not_available")
  miss <- o[o$classification_code == "19-1012", ]
  expect_equal(miss$status, "not_available"); expect_equal(miss$period, "2025")
  s <- cs_occupations_oews_shares(o, "2026-12-15", "2026-12-15")
  expect_equal(nrow(s), 1)
  expect_equal(s$value, 4330 / 284300)
  expect_equal(s$evidence_type, "derived")
  expect_equal(nrow(cs_check_observations(rbind(o, s))), 0)
})

test_that("SOC 2018 supplement adds the OEWS assembler codes O*NET does not carry", {
  s <- cs_occupations_soc2018_supplement()
  expect_true("51-2028" %in% s$soc[s$level == "detailed"])
  expect_setequal(s$soc[s$level == "broad"], c("51-2020", "51-2090"))
  expect_equal(cs_occupations_oews_series_id("335300", "51-2028", "01"), "OEUN000000033530051202801")
})
