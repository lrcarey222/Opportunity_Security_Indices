root <- normalizePath(file.path(testthat::test_path(), "..", ".."), winslash = "/", mustWork = FALSE)
for (f in c("cs_schema.R", "cs_oecd_stan.R")) source(file.path(root, "R", "capability_space", f), local = TRUE)

# A minimal SDMX-CSV (labels=both) file: two years of C29 and C for one country.
fx_row <- function(act, meas, pb, unit, year, value, status = "A: Normal value", mult = "6: Millions", base = "") {
  data.frame(`DATAFLOW` = "OECD.STI.PIE:DSD_STAN@DF_STAN_2025(1.0)", `FREQ: Frequency of observation` = "A: Annual",
             `REF_AREA: Reference area` = "KOR: Korea", `ACTIVITY: Economic activity` = act,
             `MEASURE: Measure` = meas, `PRICE_BASE: Price base` = pb, `UNIT_MEASURE: Unit of measure` = unit,
             `TIME_PERIOD: Time period` = as.character(year), OBS_VALUE = as.character(value),
             `BASE_PER: Base period` = base, `UNIT_MULT: Unit multiplier` = mult, `DECIMALS: Decimals` = "1: One",
             `EST_METHOD: Estimation methodology` = NA, `OBS_STATUS: Observation status` = status,
             check.names = FALSE, stringsAsFactors = FALSE)
}
C29 <- "C29: Manufacture of motor vehicles, trailers and semi-trailers"; C <- "C: Manufacturing"
raw <- rbind(
  fx_row(C29, "B1G: Value added", "V: Current prices", "XDC: National currency", 2010, 40000),
  fx_row(C29, "B1G: Value added", "V: Current prices", "XDC: National currency", 2011, 44000, status = "E: Estimated value"),
  fx_row(C29, "B1G: Value added", "L: Chain linked volume", "XDC: National currency", 2010, 50000, base = "2020"),
  fx_row(C29, "B1G: Value added", "L: Chain linked volume", "XDC: National currency", 2011, 55000, base = "2020"),
  fx_row(C29, "EMP: Total employment", "_Z: Not applicable", "PS: Persons", 2010, 300, mult = "3: Thousands"),
  fx_row(C29, "EMP: Total employment", "_Z: Not applicable", "PS: Persons", 2011, 300, mult = "3: Thousands",
         status = "E: Estimated value"),
  fx_row(C29, "SELF: Self-employed", "_Z: Not applicable", "PS: Persons", 2010, 0, mult = "3: Thousands"),
  fx_row(C29, "SAL: Employees", "_Z: Not applicable", "PS: Persons", 2010, 5, mult = "3: Thousands", status = "M: Missing value"),
  fx_row(C29, "D1: Compensation of employees", "V: Current prices", "XDC: National currency", 2010, 20000),
  fx_row(C29, "P51G: Gross fixed capital formation", "V: Current prices", "XDC: National currency", 2010, 8000),
  fx_row(C29, "P1: Output", "Y: Previous year prices", "XDC: National currency", 2010, 1),   # not kept
  fx_row(C, "B1G: Value added", "V: Current prices", "XDC: National currency", 2010, 400000),
  fx_row(C, "EMP: Total employment", "_Z: Not applicable", "PS: Persons", 2010, 4000, mult = "3: Thousands"),
  fx_row(C29, "B1G: Value added", "V: Current prices", "XDC: National currency", 2012, NA, status = "M: Missing value"))

test_that("STAN rows become schema observations with scaling, statuses and kept combinations only", {
  o <- cs_stan_observations(raw, vintage = "2026-12-16")
  expect_true(all(CS_OBS_COLUMNS %in% names(o)))
  expect_equal(nrow(o), nrow(raw) - 1)                     # previous-year-prices output is dropped
  va10 <- o[o$indicator_id == "oecd_stan.value_added" & o$period == "2010" & o$classification_code == "C29", ]
  expect_equal(va10$value, 40000 * 1e6)                    # UNIT_MULT 6 -> national-currency units
  expect_equal(va10$status, "reported"); expect_equal(va10$quality_flag, "good")
  va11 <- o[o$indicator_id == "oecd_stan.value_added" & o$period == "2011", ]
  expect_equal(va11$status, "estimated_by_source"); expect_equal(va11$quality_flag, "caution")
  expect_match(va11$quality_note, "OBS_STATUS=E")
  miss <- o[o$period == "2012", ]
  expect_equal(miss$status, "missing"); expect_true(is.na(miss$value))
  emp <- o[o$indicator_id == "oecd_stan.employment" & o$classification_code == "C29" & o$period == "2010", ]
  expect_equal(emp$value, 300000); expect_equal(emp$unit, "persons"); expect_equal(emp$price_basis, "quantity")
  vol <- o[o$indicator_id == "oecd_stan.value_added_volume" & o$period == "2010", ]
  expect_equal(vol$unit, "national currency, chain-linked volume"); expect_equal(vol$price_basis, "real_chained")
  expect_match(vol$quality_note, "currency=KRW"); expect_match(vol$quality_note, "reference year=2020")
  # one unit per indicator whatever the country or reference year
  expect_true(all(tapply(o$unit, o$indicator_id, function(u) length(unique(u))) == 1))
  z <- o[o$indicator_id == "oecd_stan.self_employed", ]
  expect_equal(z$status, "zero"); expect_equal(z$value, 0)
  m <- o[o$indicator_id == "oecd_stan.employees", ]
  expect_equal(m$status, "missing"); expect_true(is.na(m$value)); expect_equal(m$quality_flag, "unknown")
  expect_equal(unique(o$classification_system), "ISIC")
  expect_equal(vol$source_series_id, "A.KOR.C29.B1G.L.XDC")
  expect_false(any(duplicated(o$observation_id)))
})

test_that("within-country ratios need no currency conversion and never impute", {
  o <- cs_stan_observations(raw, vintage = "2026-12-16")
  r <- cs_stan_ratios(o, activities = "C29", base_year = 2010)
  g <- function(ratio, y) r$value[r$ratio == ratio & r$year == y]
  s <- function(ratio, y) r$ingredient_status[r$ratio == ratio & r$year == y]
  expect_equal(g("lp_index", 2010), 100)
  expect_equal(s("lp_index", 2010), "reported")
  expect_equal(s("lp_index", 2011), "estimated_by_source")   # 2011 employment is an OECD estimate
  expect_true(is.na(s("labour_share", 2011)))
  expect_equal(g("lp_index", 2011), 110)                   # +10% volume, flat employment
  expect_equal(g("va_share_mfg", 2010), 10)
  expect_equal(g("emp_share_mfg", 2010), 7.5)
  expect_equal(g("labour_share", 2010), 50)
  expect_equal(g("invest_rate", 2010), 20)
  expect_true(is.na(g("labour_share", 2011)))              # compensation 2011 missing -> NA, not imputed
  expect_true(is.na(g("va_share_mfg", 2011)))              # manufacturing total missing in 2011
  # an activity with no data is skipped, not an error
  expect_equal(nrow(cs_stan_ratios(o, "C99")), 0)
  expect_equal(unique(cs_stan_ratios(o, c("C29", "C99"))$activity), "C29")
  cv <- cs_stan_ratio_coverage(r, c("KOR", "JPN"), "C29")
  expect_equal(cv$n_years[cv$geo_id == "JPN" & cv$ratio == "lp_index"], 0L)
  expect_equal(cv$n_years[cv$geo_id == "KOR" & cv$ratio == "lp_index"], 2L)
  expect_equal(cv$share_estimated[cv$geo_id == "KOR" & cv$ratio == "lp_index"], 0.5)
})

test_that("URL and code helpers", {
  u <- cs_stan_url(c("USA", "KOR"), start_period = 1990)
  expect_match(u, "DSD_STAN@DF_STAN_2025,1.0/A.USA\\+KOR....\\?startPeriod=1990", fixed = FALSE)
  expect_equal(cs_stan_code("C29: Manufacture of motor vehicles"), "C29")
  expect_equal(cs_stan_label("C29: Manufacture of motor vehicles"), "Manufacture of motor vehicles")
  expect_true(is.na(cs_stan_label("C29")))
  a <- cs_stan_activities(raw)
  expect_equal(sort(a$activity), c("C", "C29"))
})
