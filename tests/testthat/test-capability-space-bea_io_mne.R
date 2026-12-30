root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
source(file.path(root, "R", "capability_space", "cs_schema.R"))
source(file.path(root, "R", "capability_space", "cs_bea_io_mne.R"))

test_that("matrix sheets parse in detail and summary layouts, totals get BEA codes, flags kept", {
  det <- rbind(c("Use Table", NA, NA, NA), c("Commodities/Industries", NA, "Grain", "Autos"),
               c("Code", "Commodity Description", "1111B0", "336111"),
               c("1111B0", "Grain", "5", NA), c("331110", "Steel", NA, "12.5"), c("T005", "Total Intermediate", "5", "12.5"),
               c("Note. Detail may not add", NA, NA, NA))
  p <- cs_bea_io_mne_parse_matrix_sheet(det)
  expect_equal(p$cols$code, c("1111B0", "336111"))
  expect_equal(p$cols$label, c("Grain", "Autos"))
  expect_equal(nrow(p$long), 4)                                         # blanks dropped (= 0), note row dropped
  expect_equal(p$long$value[p$long$row_code == "331110"], 12.5)
  sumy <- rbind(c(NA, "Commodities/Industries", "111CA", "3361MV", NA),
                c("IOCode", "Name", "Farms", "Motor vehicles", "Total Commodity Output"),
                c("111CA", "Farms", "100", "...", "400"), c(NA, "Total Intermediate", "100", "50", NA))
  s <- cs_bea_io_mne_parse_matrix_sheet(sumy)
  expect_equal(s$cols$code, c("111CA", "3361MV", "T007"))
  expect_true("T005" %in% s$long$row_code)
  f <- s$long[s$long$row_code == "111CA" & s$long$col_code == "3361MV", ]
  expect_true(is.na(f$value)); expect_equal(f$flag, "...")
})

test_that("Leontief inverse, requirements and linkages", {
  A <- matrix(c(0.2, 0.1, 0.3, 0.4), 2, dimnames = list(c("a", "b"), c("a", "b")))
  L <- cs_bea_io_mne_leontief(A)
  expect_equal(unname(L %*% (diag(2) - A)), diag(2))
  expect_equal(dimnames(L), dimnames(A))
  r <- cs_bea_io_mne_rasmussen(L)
  expect_equal(mean(r$backward_index), 1); expect_equal(mean(r$forward_index), 1)
  expect_equal(r$backward_sum, unname(colSums(L)))
  # one industry per commodity, diagonal make: industry technology reduces to Leontief on U/g
  U <- matrix(c(10, 5, 20, 30), 2, dimnames = list(c("c1", "c2"), c("i1", "i2")))
  V <- diag(c(100, 200)); dimnames(V) <- list(c("i1", "i2"), c("c1", "c2"))
  rq <- cs_bea_io_mne_requirements(U, V, g = c(100, 200), q = c(100, 200))
  expect_equal(unname(rq$B), unname(U %*% diag(1 / c(100, 200))))
  expect_equal(unname(rq$IxI), unname(solve(diag(2) - rq$B)))
  expect_equal(cs_bea_io_mne_direct_requirements(U, c(0, 200))[, 1], c(c1 = 0, c2 = 0))   # zero output -> 0 column
  gf <- cs_bea_io_mne_ghosh_forward(U, c(100, 200))
  expect_equal(mean(gf$ghosh_forward_index), 1)
})

test_that("share of sales to target industries and motor-vehicle code sets", {
  U <- matrix(c(10, 0, 30, 5, 60, 0), 2, dimnames = list(c("331110", "334413"), c("336111", "336390", "541100")))
  s <- cs_bea_io_mne_share_of_sales(U, cs_bea_io_mne_mv_codes(colnames(U)), c(200, 0))
  expect_equal(s$share[1], (10 + 30) / 200)
  expect_true(is.na(s$share[2]))                                        # zero output -> NA, not 0
  expect_equal(cs_bea_io_mne_mv_codes(c("336111", "336211", "3363A0", "336411", "3361MV")), c("336111", "336211", "3363A0", "3361MV"))
  expect_equal(cs_bea_io_mne_mv_codes(c("336111", "336211"), assembly_only = TRUE), "336111")
  expect_equal(cs_bea_io_mne_is_core_code(c("336111", "T005", "V00100", "F01000", "TOTAL:x", "Used", "GFGD", "VABAS")),
               c(TRUE, FALSE, FALSE, FALSE, FALSE, TRUE, TRUE, FALSE))
  m <- cs_bea_io_mne_to_matrix(data.frame(row_code = c("a", "b"), col_code = c("x", "x"), value = c(1, NA)), c("a", "b"), c("x", "y"))
  expect_equal(m["b", "x"], 0); expect_equal(nrow(cs_bea_io_mne_to_long(m)), 1)
})

test_that("NAICS sheet hierarchy and mapping quality", {
  x <- rbind(c("Sector", "Summary", "U.Summary", "Detail", NA, "Notes", "Related 2017 NAICS Codes"),
             c("31G", "MANUFACTURING", NA, NA, NA, NA, NA),
             c(NA, "3361MV", "Motor vehicles, bodies and trailers, and parts", NA, NA, NA, NA),
             c(NA, NA, "3361", "Motor vehicle manufacturing", NA, NA, NA),
             c(NA, NA, NA, "336111", "Automobile manufacturing", NA, "336111"),
             c(NA, NA, NA, "336120", "Heavy duty truck manufacturing", NA, "33612"),
             c(NA, NA, NA, "3363A0", "Brakes and steering", NA, "33633-4"),
             c(NA, NA, NA, "S00102", "Other federal", NA, "n.a."))
  h <- cs_bea_io_mne_parse_naics_sheet(x)
  expect_equal(h$level, c("sector", "summary", "u_summary", "detail", "detail", "detail", "detail"))
  expect_equal(h$summary_code[h$bea_code == "336111"], "3361MV")
  e <- cs_bea_io_mne_expand_naics(h[h$level == "detail", ])
  expect_equal(e$mapping_quality[e$bea_code == "336111"], "exact")
  expect_equal(e$mapping_quality[e$bea_code == "336120"], "exact")             # trailing zero: 336120 <-> 33612
  expect_equal(e$naics_code[e$bea_code == "3363A0"], c("33633", "33634"))
  expect_true(all(e$mapping_quality[e$bea_code == "3363A0"] == "inferred"))
  expect_equal(e$mapping_quality[e$bea_code == "S00102"], "ambiguous")
})

test_that("MNE values keep suppression distinct from zero and map UBO countries", {
  st <- cs_bea_io_mne_mne_status(c("1,234.5", "0", "(D)", "(*)", "J", "n.a."))
  expect_equal(st$value[1], 1234.5)
  expect_equal(st$status, c("reported", "zero", "withheld_disclosure", "suppressed", "withheld_disclosure", "not_available"))
  expect_true(all(is.na(st$value[3:6])))
  expect_match(st$quality_note[5], "10,000-24,999")
  d <- data.frame(SeriesID = "8", SeriesName = "Employment", Year = "2023", Row = c("Motor vehicles", "Other-Manufacturing"),
                  RowCode = c("3361", ""), Column = c("Japan", "Other"), ColumnCode = c("614", "0"),
                  ColumnParentCode = c("0", "699"), TableScale = "Thousands of Employees", DataValue = c("100.5", "(D)"),
                  stringsAsFactors = FALSE)
  p <- cs_bea_io_mne_parse_mne(d, "industry", "country")
  expect_equal(p$industry_code, c("3361", "OTHER-Other-Manufacturing"))   # no display order in fixture
  expect_equal(p$country_code, c("614", "OTHER-699-Other"))
  expect_equal(p$unit[1], "thousand persons")
  expect_equal(cs_bea_io_mne_counterpart(c("000", "614", "399")), c(NA, "JPN", "BEA-CTY-399"))
})

test_that("technology I-O targets: code lists, regexes and unions keep the first technology's order", {
  codes <- c("336111", "336112", "336211", "336310", "3361MV", "335311", "331110")
  expect_equal(cs_bea_io_mne_target_codes(codes, pattern = "^336[123][0-9A-Z]{2}$|^3361MV$"), cs_bea_io_mne_mv_codes(codes))
  expect_equal(cs_bea_io_mne_target_codes(codes, pattern = "^3361[0-9A-Z]{2}$"), cs_bea_io_mne_mv_codes(codes, TRUE))
  expect_equal(cs_bea_io_mne_target_codes(codes, targets = list("335311", "335999")), c("335311", "335999"))
  specs <- list(list(summary = "3361MV", detail = c("336111", "335911"),
                     share_of_sales = list(list(indicator = "a", level = "summary", targets = "3361MV"))),
                list(summary = "335", detail = c("335311", "335911"),
                     share_of_sales = list(list(indicator = "b", level = "detail", targets = "335311"),
                                           list(indicator = "a", level = "summary", targets = "335"))))
  expect_equal(cs_bea_io_mne_io_targets(specs, "summary"), c("3361MV", "335"))
  expect_equal(cs_bea_io_mne_io_targets(specs, "detail"), c("336111", "335911", "335311"))
  sh <- cs_bea_io_mne_share_specs(specs)
  expect_equal(vapply(sh, function(x) x$indicator, ""), c("a", "b"))
  expect_equal(sh[[1]]$targets, "3361MV")
  expect_equal(cs_bea_io_mne_share_specs(list(list(summary = "x"))), list())
})
