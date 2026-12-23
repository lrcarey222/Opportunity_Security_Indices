root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
source(file.path(root, "R", "capability_space", "cs_schema.R"))
source(file.path(root, "R", "capability_space", "cs_bea_industry.R"))

test_that("published cells map to value + status, keeping zero, missing and suppressed distinct", {
  v <- cs_bea_industry_parse_value(c("1,234.5", "0", "(D)", "(S)", "(NA)", "", "...", "-3.2"))
  expect_equal(v$value[1], 1234.5)
  expect_equal(v$status, c("reported", "zero", "withheld_disclosure", "suppressed", "not_available", "missing",
                           "not_available", "reported"))
  expect_true(all(is.na(v$value[3:7])))
  expect_equal(v$source_flag[3], "(D)")
})

test_that("unit labels are normalised from notes, API metadata and DBnomics metrics", {
  expect_equal(cs_bea_industry_unit_from_note("Real Value Added by Industry [Billions of 2017 chain dollars]"),
               "USD billions, chained 2017")
  expect_equal(cs_bea_industry_unit_from_note("Value Added by Industry [Billions of dollars]"), "USD billions")
  expect_equal(cs_bea_industry_unit_from_note("Chain-Type Quantity Indexes [Index numbers, 2017=100]"), "index 2017=100")
  expect_equal(cs_bea_industry_unit_from_meta("Historical Cost", "Level", "6"), "USD millions")
  expect_equal(cs_bea_industry_unit_from_meta("Current Dollars", "Level", "6"), "USD millions")
  expect_equal(cs_bea_industry_unit_from_meta("Fisher Quantity Index", "Level", "0"), "index 2017=100")
  expect_equal(cs_bea_industry_unit_from_dbnomics(c("millions-of-current-dollars", "thousands-of-persons")),
               c("USD millions", "thousand persons"))
})

test_that("NIPA specs keep editions separate and only request tables that exist", {
  s <- cs_bea_industry_nipa_specs()
  expect_false(any(duplicated(s$measure_id)))
  expect_setequal(unique(s$classification_system[s$edition %in% c("A", "B", "C")]), "SIC")
  expect_equal(unique(s$classification_system[s$edition == "D"]), "NAICS")
  expect_false(any(s$table %in% c("T607", "T608")))   # discontinued / unavailable
  expect_equal(s$unit_override[s$table_name == "T60600D"], "USD per FTE employee")
  expect_true("fte_employees_sic1987" %in% s$measure_id)
})

test_that("line codes are slugs, and repeated descriptions are disambiguated by parent", {
  desc <- c("Manufacturing", "Durable goods", "Motor vehicles, bodies and trailers, and parts", "Wholesale trade", "Durable goods")
  code <- cs_bea_industry_line_codes(desc, 1:5)
  expect_equal(code[3], "motor_vehicles_bodies_and_trailers_and_parts")
  expect_equal(code[2], "manufacturing.durable_goods")
  expect_equal(code[5], "wholesale_trade.durable_goods")
  expect_false(any(duplicated(code)))
})

test_that("GDP-by-industry level and component tables parse to tidy rows", {
  specs <- cs_bea_industry_gdp_specs()
  lvl <- data.frame(Industry = c("3361MV", "3361MV"), IndustrYDescription = c("Motor vehicles, bodies and trailers, and parts", "Motor vehicles, bodies and trailers, and parts"),
                    Frequency = "A", Year = c("2021", "2022"), DataValue = c("180.1", "(D)"), stringsAsFactors = FALSE)
  t <- cs_bea_industry_parse_gdp(lvl, specs[specs$dataset == "GDPbyIndustry" & specs$table_id == "1", ])
  expect_equal(t$measure, c("value_added", "value_added"))
  expect_equal(t$status, c("reported", "withheld_disclosure"))
  comp <- data.frame(Industry = "3361MV", IndustrYDescription = c("Motor vehicles, bodies and trailers, and parts", "Compensation of employees", "Gross operating surplus"),
                     Frequency = "A", Year = "2022", DataValue = c("190", "120", "60"), stringsAsFactors = FALSE)
  labels <- c("3361MV" = "Motor vehicles, bodies and trailers, and parts")
  t2 <- cs_bea_industry_parse_gdp(comp, specs[specs$dataset == "GDPbyIndustry" & specs$table_id == "6", ], labels)
  expect_equal(sort(t2$measure), c("compensation", "gross_operating_surplus"))
  bad <- comp; bad$IndustrYDescription[2] <- "Something new"
  expect_error(cs_bea_industry_parse_gdp(bad, specs[specs$dataset == "GDPbyIndustry" & specs$table_id == "6", ], labels), "Unmapped")
})

test_that("NIPA lines parse with unit override and become schema-valid observations", {
  d <- data.frame(LineNumber = c("1", "2", "1", "2"), LineDescription = rep(c("Domestic industries", "Motor vehicles, bodies and trailers, and parts"), 2),
                  SeriesCode = c("A4401C", "X1", "A4401C", "X1"), TimePeriod = c("2022", "2022", "2023", "2023"),
                  METRIC_NAME = "Ratio", CL_UNIT = "Level", UNIT_MULT = "0", DataValue = c("70,000", "75,123", "72,000", "(NA)"),
                  stringsAsFactors = FALSE)
  t <- cs_bea_industry_parse_lines(d, "T60600D", "wages_per_fte", "nominal", unit_override = "USD per FTE employee")
  expect_equal(unique(t$unit), "USD per FTE employee")
  expect_equal(t$value[2], 75123)
  o <- cs_bea_industry_line_obs(t, "bea_nipa", "bea_nipa_industry_employment", "NAICS", "NAICS 2017 basis", "2026-12-15", "2026-12-15")
  o <- cs_make_observations(o, defaults = list())
  expect_equal(nrow(cs_check_observations(o)), 0)
  expect_equal(o$status[is.na(o$value)], "not_available")
  expect_match(o$source_series_id[1], "^T60600D:line")
  mixed <- d; mixed$UNIT_MULT[1] <- "3"; mixed$METRIC_NAME <- "Current Dollars"
  expect_error(cs_bea_industry_parse_lines(mixed, "T60200D", "compensation", "nominal"), "mixes units")
})

test_that("wide table and label concordance", {
  tidy <- data.frame(line_code = c("a", "a", "b"), year = c("2022", "2022", "2022"), measure = c("x", "y", "x"),
                     value = c(1, 2, 3), stringsAsFactors = FALSE)
  w <- cs_bea_industry_wide(tidy, c("line_code", "year"))
  expect_equal(nrow(w), 2); expect_true(all(c("x", "y") %in% names(w))); expect_true(is.na(w$y[w$line_code == "b"]))
  lines <- data.frame(source_id = "s", line_code = c("m", "z"),
                      line_description = c("Motor vehicles, bodies and trailers, and parts", "Nothing"), stringsAsFactors = FALSE)
  c <- cs_bea_industry_line_to_gdp(lines, c("3361MV" = "Motor vehicles, bodies and trailers, and parts"))
  expect_equal(c$gdp_code[c$line_code == "m"], "3361MV")
  expect_true(is.na(c$gdp_code[c$line_code == "z"]))
})
