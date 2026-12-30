root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
source(file.path(root, "R", "capability_space", "cs_schema.R"))
source(file.path(root, "R", "capability_space", "cs_productivity.R"))

test_that("BLS productivity FRED ids and measure table are consistent", {
  expect_equal(cs_productivity_ip_fred_id("3361", "L00"), "IPUEN3361L000000000")
  expect_equal(cs_productivity_ip_fred_id("336111", "M00"), "IPUEN336111M000000000")
  ms <- cs_productivity_ip_measures()
  expect_false(any(duplicated(ms$measure_code)))
  expect_false(any(duplicated(ms$indicator_id)))
  expect_equal(ms$group[ms$measure_code == "L03"], "kltfp")
  expect_equal(ms$group[ms$measure_code == "L00"], "labor")
  expect_true(all(ms$price_basis %in% c("nominal", "index", "quantity", "ratio")))
})

test_that("fredgraph csv parsing keeps missing distinct from zero", {
  df <- data.frame(observation_date = c("2023-01-01", "2024-01-01", "2025-01-01"),
                   IPUEN3361L000000000 = c("99.5", "", "0"),
                   IPUEN3361M000000000 = c(".", "101.2", "100"), stringsAsFactors = FALSE)
  long <- cs_productivity_fred_long(df)
  expect_equal(nrow(long), 6)
  expect_true(is.na(long$value[long$series_id == "IPUEN3361L000000000" & long$date == "2024-01-01"]))
  expect_equal(long$value[long$series_id == "IPUEN3361L000000000" & long$date == "2025-01-01"], 0)
  expect_true(is.na(long$value[long$series_id == "IPUEN3361M000000000" & long$date == "2023-01-01"]))
  expect_error(cs_productivity_fred_long(data.frame(x = 1)))
})

test_that("FRED observations carry indicator, native NAICS code and missing status", {
  long <- cs_productivity_fred_long(data.frame(observation_date = c("2024-01-01", "2025-01-01"),
                                               IPUEN3361L000000000 = c("", "100.975"), stringsAsFactors = FALSE))
  meta <- data.frame(series_id = "IPUEN3361L000000000", indicator_id = "bls_ip.labor_productivity",
                     classification_code = "3361", classification_version = "2017", unit = "index 2017=100",
                     price_basis = "index", period_type = "annual", stringsAsFactors = FALSE)
  obs <- cs_productivity_fred_obs(long, meta, "bls_ip_via_fred", "2026-12-15", "2026-12-15")
  expect_equal(nrow(obs), 2)
  expect_equal(obs$period, c("2024", "2025"))
  expect_equal(obs$status[obs$period == "2024"], "missing")
  expect_true(is.na(obs$value[obs$period == "2024"]))
  expect_equal(obs$value[obs$period == "2025"], 100.975)
  expect_equal(unique(obs$classification_code), "3361")
  expect_equal(unique(obs$geo_id), "USA")
})

test_that("period labels and frequency inference", {
  expect_equal(cs_productivity_period(c("2024-01-01", "2024-04-01", "2024-11-01"), c("annual", "quarterly", "monthly")),
               c("2024", "2024-Q2", "2024-11"))
  expect_equal(cs_productivity_infer_freq(c("2023-01-01", "2024-01-01", "2025-01-01")), "annual")
  expect_equal(cs_productivity_infer_freq(c("2024-01-01", "2024-02-01", "2024-03-01")), "monthly")
  expect_equal(cs_productivity_infer_freq(c("2024-01-01", "2024-04-01", "2024-07-01")), "quarterly")
})

test_that("FRED page title, units and industry label parsing", {
  html <- paste0("<html><head><title>Labor Productivity for Manufacturing: Motor Vehicle Manufacturing (NAICS 3361) ",
                 "in the United States (IPUEN3361L000000000) | FRED | St. Louis Fed</title></head>",
                 "<span class=\"series-meta-value-units\">Index 2017=100</span>,&nbsp;Not Seasonally Adjusted</div>")
  t <- cs_productivity_fred_title(html)
  expect_match(t, "^Labor Productivity for Manufacturing")
  expect_equal(cs_productivity_ip_industry_label(t), "Manufacturing: Motor Vehicle Manufacturing (NAICS 3361)")
  expect_equal(cs_productivity_fred_units(html), "Index 2017=100, Not Seasonally Adjusted")
  expect_true(is.na(cs_productivity_fred_title("<title>Error - FRED</title>")))
})

test_that("G.17 candidates and aggregate codes", {
  cand <- cs_productivity_g17_candidates(c("3361", "3361T3"))
  expect_true(all(c("IPG3361S", "IPG3361N", "CAPUTLG3361S", "CAPG3361S", "IPG3361T3S") %in% cand$series_id))
  expect_equal(cs_productivity_g17_code(c("3361T3", "3364T9", "3361")), c("3361-3363", "3364-3369", "3361"))
})

test_that("NBER-CES wide rows become per-variable observations with version prefix", {
  df <- data.frame(naics = c("336111", "336111"), year = c("2017", "2018"), vadd = c("40000.5", NA),
                   emp = c("70.1", "71.2"), stringsAsFactors = FALSE)
  o12 <- cs_productivity_nber_obs(df, "2012", "v", "d", "n2012")
  expect_setequal(unique(o12$indicator_id), c("nber_ces.value_added", "nber_ces.employment"))
  expect_true(is.na(o12$value[o12$indicator_id == "nber_ces.value_added" & o12$period == "2018"]))
  expect_equal(unique(o12$classification_version), "2012")
  o97 <- cs_productivity_nber_obs(df, "1997", "v", "d", "n1997")
  expect_true(all(grepl("^nber_ces\\.n1997_", o97$indicator_id)))
})

test_that("CES ids, NAICS mapping, parsing and derived annual averages", {
  expect_equal(cs_productivity_ces_series_id("31336100", "01"), "CES3133610001")
  expect_equal(cs_productivity_ces_naics(c("30000000", "31336001", "31336100", "31336310", "31334413")),
               c("31-33", "3361-3363", "3361", "33631", "334413"))
  mk <- function(y, p, v, fn = list()) list(year = y, period = p, value = v, footnotes = fn)
  months <- lapply(1:12, function(m) mk("2024", sprintf("M%02d", m), as.character(100 + m)))
  resp <- list(status = "REQUEST_SUCCEEDED", Results = list(series = list(
    list(seriesID = "CEU3133610001", data = c(months, list(mk("2024", "M13", "999")))),
    list(seriesID = "CES3133610001", data = list(mk("2025", "M10", "-"), mk("2025", "M11", "290.1", list(list(code = "P"))))))))
  long <- cs_productivity_ces_parse(resp)
  expect_equal(nrow(long), 14)                      # M13 dropped
  expect_true(is.na(long$value[long$period == "2025-10"]))
  obs <- cs_productivity_ces_obs(long, "v", "d")
  ann <- obs[obs$indicator_id == "bls_ces.all_employees_annual_avg", ]
  expect_equal(nrow(ann), 1)
  expect_equal(ann$value, mean(101:112))
  expect_equal(ann$evidence_type, "derived")
  expect_equal(obs$status[obs$period == "2025-10"], "not_available")
  expect_equal(obs$quality_flag[obs$period == "2025-11"], "caution")
  expect_equal(unique(obs$classification_code), "3361")
})

test_that("NAICS prefix candidates keep manufacturing only", {
  expect_equal(cs_productivity_naics_prefixes(c("336111", "336112", "311111", "541330", "33611"), 4), c("3111", "3361"))
})

test_that("PPI candidates are unique and map to vocab classification systems", {
  cand <- cs_productivity_ppi_candidates()
  expect_false(any(duplicated(cand$series_id)))
  expect_true(all(grepl("^(PCU|WPU)", cand$series_id)))
  expect_true(all(c("PCU335311335311", "WPU117409", "WPU101707") %in% cand$series_id))
  meta <- cs_productivity_ppi_meta(cand)
  expect_true(all(meta$classification_system %in% c("NAICS", "CEN_PROD", "NONE")))
  expect_equal(meta$indicator_id[meta$series_id == "PCU335311335311P"], "bls_ppi.industry_primary_products_index")
  expect_equal(meta$classification_code[meta$series_id == "PCU3353113353111"], "3353111")
  expect_equal(meta$classification_system[meta$series_id == "WPU1174"], "NONE")
  expect_match(cs_productivity_ppi_grid_role("WPU101707"), "proxy")
})

test_that("PPI observations are monthly, keep missing months and get distinct ids", {
  long <- cs_productivity_fred_long(data.frame(observation_date = c("2024-01-01", "2024-02-01", "2024-03-01"),
                                               WPU117409 = c("350.1", ".", "352"), stringsAsFactors = FALSE))
  meta <- cs_productivity_ppi_meta(cs_productivity_ppi_candidates()[cs_productivity_ppi_candidates()$series_id == "WPU117409", ])
  meta$title <- "PPI by Commodity: Power and Distribution Transformers"; meta$units <- "Index Dec 1999=100, NSA"
  obs <- cs_productivity_ppi_obs(long, meta, "2026-12-21", "2026-12-21")
  expect_equal(obs$period, c("2024-01", "2024-02", "2024-03"))
  expect_false(any(duplicated(obs$observation_id)))
  expect_equal(obs$status, c("reported", "missing", "reported"))
  expect_true(is.na(obs$value[2]))
  expect_match(obs$quality_note[1], "Dec 1999=100")
})

test_that("PPI annual mean uses complete calendar years only", {
  obs <- data.frame(source_series_id = "X", status = "reported", period_type = "monthly",
                    period = c(sprintf("2024-%02d", 1:12), sprintf("2025-%02d", 1:6)),
                    value = c(rep(100, 12), rep(110, 6)), stringsAsFactors = FALSE)
  a <- cs_productivity_ppi_annual_mean(obs)
  expect_equal(a$year, "2024")
  expect_equal(a$value, 100)
})
