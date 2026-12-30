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

test_that("module-listed codes outside manufacturing are kept, matched exactly", {
  ind <- list(list(naics = "3361", role = "focal"), list(naics = "212230", role = "battery_chain"),
              list(naics = "21223", role = "battery_chain"), list(naics = "562920", role = "battery_chain"),
              list(naics = "31-33", role = "benchmark"), list(label = "no code"))
  listed <- cs_census_structure_listed_codes(ind)
  expect_equal(listed, c("3361", "212230", "21223", "562920", "31-33"))
  expect_equal(cs_census_structure_listed_codes(list()), character())
  codes <- c("00", "31-33", "336111", "212230", "21223", "212231", "562920", "56292", "42", "2122")
  expect_equal(cs_census_structure_keep(codes, listed),
               c(TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, TRUE, FALSE, FALSE, FALSE))
  # without a list the filter is the manufacturing filter
  expect_equal(cs_census_structure_keep(codes), cs_census_structure_is_mfg(codes))
  expect_equal(cs_census_structure_keep(c("00", "212230", "336"), listed, include_totals = FALSE), c(FALSE, TRUE, TRUE))
})

test_that("module.yml battery_chain industries load and include the mining and recycling codes", {
  y <- yaml::read_yaml(file.path(root, "config", "capability_space", "module.yml"))
  roles <- vapply(y$industries, function(z) z$role, "")
  expect_true(all(roles %in% c("focal", "ev_adjacent", "comparator", "benchmark", "battery_chain", "extension")))
  codes <- cs_census_structure_listed_codes(y$industries)
  expect_false(any(duplicated(vapply(y$industries, function(z) z$naics, ""))))
  bc <- codes[roles == "battery_chain"]
  expect_true(all(c("212230", "212299", "212393", "212399", "325180", "331410", "331420", "331315", "326113",
                    "325998", "335991", "335912", "331492", "562920") %in% bc))
  # existing roles are not reclassified
  expect_equal(roles[codes == "335911"], "ev_adjacent")
  expect_equal(roles[codes == "333249"], "comparator")
  st <- unlist(lapply(y$industries[roles == "battery_chain"], function(z) z$stages))
  expect_true(all(grepl("^BSC-S[1-8]$", st)))
})

test_that("Economic Census rows outside manufacturing keep only the variables their sector publishes", {
  expect_equal(cs_census_structure_ecn_sector(c("31-33", "336111", "212230", "21223", "562920", "423930")),
               c("31-33", "31-33", "21", "21", "other", "other"))
  expect_equal(nrow(cs_census_structure_ecn_vars("31-33")), nrow(CS_CENSUS_MFG_VARS))
  mi <- cs_census_structure_ecn_vars("21")
  expect_true(all(c("RCPTOT", "VALADD", "HOURS", "CSTMTOT") %in% mi$var))
  expect_false(any(c("EMPAVPW", "CEXBLD", "CEXMCH", "DPRTOT") %in% mi$var))
  expect_equal(cs_census_structure_ecn_vars("other")$var, c("ESTAB", "EMP", "PAYANN"))
  expect_equal(cs_census_structure_ecn_vars("56")$var, c("ESTAB", "EMP", "PAYANN"))
  # a waste-management row: VALADD (not collected, API 0) produces no observation; counts keep their status rules
  d <- data.frame(NAICS2017 = "562920", ESTAB = "1442", EMP = "21630", PAYANN = "769513", VALADD = "0", RCPTOT = "5639304",
                  stringsAsFactors = FALSE)
  long <- cs_census_structure_long(d, cs_census_structure_ecn_vars(cs_census_structure_ecn_sector(d$NAICS2017)),
                                   "census_ecn", "NAICS2017", 2017, "NAICS2017", "2017/ecnbasic", zero_rule = "ambiguous")
  expect_setequal(long$indicator_id, c("census_ecn.establishments", "census_ecn.employment", "census_ecn.annual_payroll"))
  expect_true(all(long$status == "reported"))
  # a mining row: an unflagged 0 stays not_available, as for manufacturing
  m <- data.frame(NAICS2017 = "212299", ESTAB = "0", EMP = "2205", VALADD = "0", RCPTOT = "0", stringsAsFactors = FALSE)
  lm <- cs_census_structure_long(m, cs_census_structure_ecn_vars("21"), "census_ecn", "NAICS2017", 2017, "NAICS2017",
                                 "2017/ecnbasic", zero_rule = "ambiguous")
  expect_equal(lm$status[lm$indicator_id == "census_ecn.shipments"], "not_available")
  expect_equal(lm$status[lm$indicator_id == "census_ecn.employment"], "reported")
})

test_that("CBP rows of listed non-manufacturing codes follow the same withheld rule", {
  d <- data.frame(naics = c("212230", "562920"), state = c("32", "00"), ESTAB = c("3", "1442"), EMP = c("0", "21630"),
                  PAYANN = c("0", "769513"), stringsAsFactors = FALSE)
  long <- cs_census_structure_long(d, CS_CENSUS_CBP_VARS, "census_cbp", "naics", 2022, "NAICS2017", "cbp/2022",
                                   zero_rule = "zero", withheld_fun = cs_census_structure_cbp_withheld)
  e <- long[long$indicator_id == "census_cbp.employment", ]
  expect_equal(e$status, c("withheld_disclosure", "reported"))
  expect_equal(long$status[long$indicator_id == "census_cbp.establishments"], c("reported", "reported"))
})
