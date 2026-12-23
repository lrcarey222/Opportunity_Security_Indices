root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
source(file.path(root, "R", "capability_space", "cs_schema.R"))
source(file.path(root, "R", "capability_space", "cs_census_structure.R"))

test_that("Census API JSON parses to character columns and drops echoed predicates", {
  txt <- '[["NAICS2017","EMP","EMPSZES","NAICS2017","state"],["3361","41251","001","3361","26"]]'
  d <- cs_census_structure_parse_json(txt)
  expect_equal(names(d), c("NAICS2017", "EMP", "EMPSZES", "state"))
  expect_equal(d$EMP, "41251")
  expect_equal(nrow(cs_census_structure_parse_json("")), 0)
})

test_that("NAICS vintages, code cleaning and manufacturing filter", {
  expect_equal(cs_census_structure_cbp_naics_var(c(1998, 2002, 2003, 2008, 2012, 2017, 2023)),
               c("NAICS1997", "NAICS1997", "NAICS2002", "NAICS2007", "NAICS2012", "NAICS2017", "NAICS2017"))
  expect_equal(cs_census_structure_mfg_naics_version(c(2016, 2021, 2022)), c("NAICS2012", "NAICS2017", "NAICS2022"))
  expect_equal(cs_census_structure_clean_naics(c("3361  ", "3361//", "31----", "31-33")), c("3361", "3361", "31", "31-33"))
  expect_equal(cs_census_structure_is_mfg(c("00", "31-33", "336", "336111", "42", "3361001")),
               c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE))
  expect_equal(cs_census_structure_is_mfg(c("00", "31-33", "336"), include_totals = FALSE), c(FALSE, FALSE, TRUE))
})

test_that("geo ids follow the module convention", {
  g <- cs_census_structure_geo(c("00", "26", "26"), c(NA, NA, "163"))
  expect_equal(g$geo_id, c("USA", "USA-ST-26", "USA-CO-26163"))
  expect_equal(g$geo_level, c("country", "state", "county"))
})

test_that("flags map to statuses and zero stays distinct from withheld", {
  s <- cs_census_structure_status(c("0", "0", "12", "0", "(D)", "5", "0"), c("D", "e", NA, NA, NA, "Z", "S"))
  expect_equal(s$status, c("withheld_disclosure", "withheld_disclosure", "reported", "zero",
                           "withheld_disclosure", "reported", "suppressed"))
  expect_true(all(is.na(s$value[c(1, 2, 5, 7)])))
  expect_equal(s$value[4], 0)
  expect_match(s$quality_note[2], "250-499")
  expect_equal(s$quality_flag[6], "caution")
  a <- cs_census_structure_status(c("0", "7"), zero_rule = "ambiguous")
  expect_equal(a$status, c("not_available", "reported"))
  w <- cs_census_structure_status(c("0", "0"), withheld = c(TRUE, FALSE))
  expect_equal(w$status, c("withheld_disclosure", "zero"))
})

test_that("CBP withheld rule needs establishments with zero employment and payroll", {
  d <- data.frame(ESTAB = c("3", "0", "2"), EMP = c("0", "0", "0"), PAYANN = c("0", "0", "150"))
  expect_equal(cs_census_structure_cbp_withheld(d, "EMP"), c(TRUE, FALSE, FALSE))
  expect_null(cs_census_structure_cbp_withheld(d, "ESTAB"))
  expect_null(cs_census_structure_cbp_withheld(transform(d, EMP_F = NA), "EMP"))
})

test_that("wide to long keeps classification, uncertainty and builds valid observations", {
  d <- data.frame(NAICS = c("3361", "3361"), YEAR = c("2016", "2021"), state = c("00", "26"),
                  VALADD = c("100", "0"), VALADD_S = c("2", "3"), HOURS = c("10", "4"), stringsAsFactors = FALSE)
  long <- cs_census_structure_long(d, CS_CENSUS_MFG_VARS, "census_asm", "NAICS", NA,
                                   cs_census_structure_mfg_naics_version, "timeseries/asm/industry",
                                   zero_rule = "ambiguous", period_col = "YEAR")
  expect_setequal(unique(long$indicator_id), c("census_asm.value_added", "census_asm.production_worker_hours"))
  va <- long[long$indicator_id == "census_asm.value_added", ]
  expect_equal(va$classification_version, c("NAICS2012", "NAICS2017"))
  expect_equal(va$status, c("reported", "not_available"))
  expect_equal(va$uncertainty, c(2, NA))
  expect_equal(va$source_series_id[1], "timeseries/asm/industry:VALADD")
  expect_equal(va$geo_id, c("USA", "USA-ST-26"))
  r <- cs_census_structure_ratio(long, "census_asm.value_added", "census_asm.production_worker_hours",
                                 "census_asm.value_added_per_production_hour", "USD per hour")
  expect_equal(nrow(r), 1)
  expect_equal(r$value, 10)
  expect_equal(r$evidence_type, "derived")
  obs <- cs_make_observations(dplyr::bind_rows(long, r),
    defaults = list(source_id = "census_asm", vintage = "t", extraction_date = "2026-12-15", period_type = "annual",
                    evidence_type = "observed"))
  expect_equal(nrow(obs), 5)
  expect_true(all(is.na(obs$value[obs$status == "not_available"])))
})

test_that("grid county codes follow the NAICS 2012 steel-mill merge and pre-2012 grouping", {
  expect_true("331110" %in% cs_census_structure_cbp_grid_codes(2012))
  expect_false("331110" %in% cs_census_structure_cbp_grid_codes(2011))
  expect_true(all(c("331111", "331112") %in% cs_census_structure_cbp_grid_codes(2005)))
  g <- cs_census_structure_cbp_county_groups(cs_census_structure_cbp_grid_codes(2005), 2005)
  expect_equal(length(g), 3)
  expect_true(all(lengths(g) <= 3))
  expect_equal(length(cs_census_structure_cbp_county_groups(cs_census_structure_cbp_grid_codes(2020), 2020)), 1)
})
