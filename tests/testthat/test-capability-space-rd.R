root <- normalizePath(file.path(testthat::test_path(), "..", ".."), winslash = "/", mustWork = FALSE)
for (f in c("cs_schema.R", "cs_rd.R")) source(file.path(root, "R", "capability_space", f), local = TRUE)

# A sheet as readxl::read_excel(col_names = FALSE, col_types = "text") returns it: all text, NA for empty cells.
fx_sheet <- function(rows, ncol) {
  m <- t(vapply(rows, function(r) { r <- c(r, rep(NA_character_, ncol))[seq_len(ncol)]; as.character(r) },
                character(ncol)))
  d <- as.data.frame(m, stringsAsFactors = FALSE); names(d) <- paste0("c", seq_len(ncol)); d
}
nb <- "\u00a0"; en <- "\u2013"

# Multi-year Table 58: two years (value + flag columns), industry rows, then company-size rows.
t58 <- fx_sheet(list(
  c("Table 58"),
  c("Domestic R&D paid for by the company and others and performed by the company, by industry and company size: 2008\u201324"),
  c("(Millions of U.S. dollars)"),
  c("Industry and company size", "NAICS code", "2015.0", NA, "2016.0", NA),
  c("All industries", paste0("21", en, "23, 31", en, "33, 42", en, "81"), "355671.0", nb, "378590.0", NA),
  c("Manufacturing industries", paste0("31", en, "33"), "236170.0", nb, "249999.0", NA),
  c("Transportation equipment", "336.0", "49286.0", nb, "51569.0", NA),
  c("Motor vehicles, bodies, trailers, and parts", paste0("3361", en, "63"), "19113.0", nb, "0 - 47,558", NA),
  c("Aerospace products and parts", "3364.0", "27440.0", nb, "1,423 - 48,982", NA),
  c("Aircraft", paste0("336411", en, "13"), "25793.0", nb, "D", NA),
  c("Other transportation", "other 336", "2716.0", "i", "2,549 - 2,586", "i"),
  c("Pharmaceuticals and medicines", "3254.0", "57332.0", nb, "*", NA),
  c("Software publishers", "5112.0", "NA", nb, "0", NA),
  c("All companies (number of domestic employees)a", en, "355671.0", nb, "378590.0", NA),
  c("Small companies", nb),
  c(paste0("10", en, "19"), en, "5674.0", "i", "4930.0", "i")), 6)

# One-year employment table: Worldwide / Domestic / Foreign groups, each Total, R&D, percentage.
emp_hdr <- c("Industry and company size", "NAICS code", "Worldwide employees", NA, NA, NA, NA, NA,
             "Domestic employees", NA, NA, NA, NA, NA, "Foreign employees", NA, NA, NA, NA, NA)
emp_sub <- c(NA, NA, rep(c("Total", NA, "R&D", NA, "\u200b% R&D employees", NA), 3))
emp_row <- function(lab, code, dom_total, dom_rd, dom_pct, flag_rd = nb) {
  c(lab, code, "1.0", nb, "1.0", nb, "1.0", nb, dom_total, nb, dom_rd, flag_rd, dom_pct, nb, "1.0", nb, "1.0", nb, "1.0", nb)
}
t50 <- fx_sheet(list(
  c("Table 50"), c("Worldwide, domestic, and foreign total and R&D employment, by industry and company size: 2015"),
  c("(Thousands)"), emp_hdr, emp_sub,
  emp_row("All industries", paste0("21", en, "23, 31", en, "33, 42", en, "81"), "18915.0", "1543.0", "8.2"),
  emp_row("Manufacturing industries", paste0("31", en, "33"), "10151.0", "916.0", "9.0"),
  emp_row("Automobiles, bodies, trailers, and parts", paste0("3361", en, "63"), "899.0", "101.0", "11.3"),
  emp_row("Military armored vehicles", "336992.0", "3.0", "*", "3.1", flag_rd = "i"),
  emp_row("All companies (number of domestic employees)", en, "18915.0", "1543.0", "8.2")), 20)

cost_hdr <- c("Industry and company size", "NAICS code", "Company-performed R&D (US$millions)", NA, NA, NA, NA, NA,
              "R&D employment (thousands)", NA, NA, NA, NA, NA,
              "Company-performed R&D \nper R&D employee\n(US$thousands per employee)", NA, NA, NA, NA, NA)
cost_sub <- c(NA, NA, rep(c("Worldwide", NA, "Domestic", NA, "Foreign", NA), 3))
cost_row <- function(lab, code, v) c(lab, code, rep(c("5.0", nb), 6), "1.0", nb, v, nb, "1.0", nb)
t51 <- fx_sheet(list(
  c("Table 51"), c("Worldwide, domestic, and foreign R&D ..., R&D employment, and R&D cost per R&D employee, by industry and company size: 2015"),
  c("(Millions of U.S. dollars and cost per employee in thousands of U.S. dollars)"), cost_hdr, cost_sub,
  cost_row("All industries", paste0("21", en, "23, 31", en, "33, 42", en, "81"), "231.0"),
  cost_row("Automobiles, bodies, trailers, and parts", paste0("3361", en, "63"), "188.0")), 20)

test_that("NCSES cells keep statuses distinct and never turn a range or code into a value", {
  p <- cs_rd_parse_cell(c("16733.0", "0", "D", "NA", "*", "0 - 47,558", "23,516 \u2013 23,521", NA, "x", "4854.0", "1.0"),
                        c(nb, NA, NA, NA, NA, NA, NA, NA, NA, "i", "r"))
  expect_equal(p$status, c("reported", "zero", "withheld_disclosure", "not_available", "suppressed", "suppressed",
                           "suppressed", "missing", "not_available", "estimated_by_source", "reported"))
  expect_equal(p$value[c(1, 2, 10)], c(16733, 0, 4854))
  expect_true(all(is.na(p$value[3:9])))
  expect_equal(p$range_lo[6:7], c(0, 23516)); expect_equal(p$range_hi[6:7], c(47558, 23521))
  expect_match(p$cell_note[6], "range instead of an estimate.*0 to 47,558")
  expect_match(p$cell_note[10], "flag i"); expect_match(p$cell_note[11], "flag r: relative standard error above 50%")
  expect_equal(p$quality_flag[c(1, 3, 10, 11)], c("good", "unknown", "caution", "caution"))
  expect_equal(cs_rd_parse_cell("x7", "q")$cell_note, "unrecognised cell text 'x7'; NCSES flag 'q'")
  expect_true(is.na(p$flag[1]))                               # a non-breaking space is no flag
  expect_equal(cs_rd_naics_code(c("311.0", paste0("3361", en, "63"), en, "other 336", "3255, 3259", NA)),
               c("311", "3361-63", NA, "other 336", "3255, 3259", NA))
})

test_that("the multi-year table keeps industry rows only and matches rows on the NAICS cell", {
  x <- cs_rd_parse_berd_multiyear(t58)
  expect_equal(sort(unique(x$year)), c(2015L, 2016L))
  expect_false(any(grepl("^10-19|All companies|Small", x$industry_label)))
  expect_equal(length(unique(x$naics_code)), 9)
  a <- x[x$naics_code == "3361-63", ]
  expect_equal(a$value[a$year == 2015], 19113)
  expect_equal(a$status[a$year == 2016], "suppressed"); expect_true(is.na(a$value[a$year == 2016]))
  expect_equal(a$range_hi[a$year == 2016], 47558)
  o <- x[x$naics_code == "other 336", ]
  expect_equal(o$status, c("estimated_by_source", "suppressed"))
  expect_equal(x$status[x$naics_code == "5112" & x$year == 2016], "zero")
  expect_equal(x$status[x$naics_code == "5112" & x$year == 2015], "not_available")
  dup <- t58; dup[9, 2] <- paste0("3361", en, "63")
  expect_error(cs_rd_parse_berd_multiyear(dup), "duplicate NAICS")
})

test_that("employment and cost tables read the domestic group of each sheet", {
  e <- cs_rd_parse_berd_employment(t50, 2015, "nsf18313", 50)
  g <- function(code, m) e[e$naics_code == code & e$measure == m, ]
  expect_equal(g("3361-63", "rd_employees")$value, 101)
  expect_equal(g("3361-63", "employees")$value, 899)
  expect_equal(g("3361-63", "rd_employee_share")$value, 11.3)
  expect_equal(g("336992", "rd_employees")$status, "suppressed")
  expect_match(g("336992", "rd_employees")$cell_note, "fewer than 500 employees.*flag i")
  expect_equal(nrow(e), 4 * 3)                                 # 4 industry rows x 3 measures; size row dropped
  c51 <- cs_rd_parse_berd_cost(t51, 2015, "nsf18313", 51)
  expect_equal(c51$value[c51$naics_code == "3361-63"], 188)
  expect_equal(unique(c51$measure), "rd_per_rd_employee")
  bad <- t50; bad[4, 9] <- "Domestic staff"
  expect_error(cs_rd_parse_berd_employment(bad, 2015, "nsf18313", 50), "no header group")
})

test_that("BERD observations are schema-conformant, one unit per indicator, break noted", {
  tidy <- rbind(cs_rd_parse_berd_multiyear(t58), cs_rd_parse_berd_employment(t50, 2015, "nsf18313", 50),
                cs_rd_parse_berd_cost(t51, 2015, "nsf18313", 51))
  o <- cs_rd_berd_observations(tidy, vintage = "2026-12-21")
  expect_true(all(CS_OBS_COLUMNS %in% names(o)))
  expect_false(any(duplicated(o$observation_id)))
  expect_equal(nrow(cs_check_observations(o)), 0)
  expect_true(all(tapply(o$unit, o$indicator_id, function(u) length(unique(u))) == 1))
  r <- o[o$indicator_id == "berd.domestic_rd_performed" & o$classification_code == "3361-63" & o$period == "2016", ]
  expect_true(is.na(r$value)); expect_equal(r$status, "suppressed")
  expect_match(r$quality_note, "0 to 47,558"); expect_match(r$quality_note, "coverage break")
  expect_match(r$classification_version, "^NAICS 2012")
  expect_equal(r$source_series_id, "nsf27300-tab058:3361-63:rd_performed")
  expect_equal(unique(o$unit[o$indicator_id == "berd.domestic_rd_employees"]), "thousand persons")
  expect_true(is.na(cs_rd_berd_coverage_note(2018)))
  expect_equal(cs_rd_berd_naics_basis(c(2008, 2013, 2019, 2024)), c("NAICS 2002", "NAICS 2007", "NAICS 2012", "NAICS 2017"))
})

test_that("shares use published values only and give bounds for a published range", {
  x <- cs_rd_parse_berd_multiyear(t58)
  s <- cs_rd_shares(x, "rd_performed")
  expect_equal(s$share_of_all_industries[s$year == 2015], 100 * 19113 / 355671)
  expect_equal(s$share_of_manufacturing_status[s$year == 2015], "reported")
  expect_true(is.na(s$share_of_all_industries[s$year == 2016]))
  expect_equal(s$share_of_manufacturing_lo[s$year == 2016], 0)
  expect_equal(s$share_of_manufacturing_hi[s$year == 2016], 100 * 47558 / 249999)
  s2 <- cs_rd_shares(x, "rd_performed", focal = "other 336")
  expect_equal(s2$share_of_all_industries_status[s2$year == 2015], "estimated_by_source")
})

test_that("rank table ranks non-overlapping leaf rows and bounds the focal rank", {
  x <- cs_rd_parse_berd_multiyear(t58)
  s <- cs_rd_berd_structure(unique(x[, c("naics_code", "industry_label", "row_order")]))
  expect_equal(s$is_parent[match(c("336", "3364", "3361-63", "336411-13", "other 336"), s$naics_code)],
               c(TRUE, TRUE, FALSE, FALSE, FALSE))
  expect_true(all(s$is_total[match(c("21-23, 31-33, 42-81", "31-33"), s$naics_code)]))
  r <- cs_rd_rank_table(x, 2015)
  tb <- r$table
  expect_equal(tb$naics_code[1], "21-23, 31-33, 42-81")         # sorted by the measure, descending
  expect_true(is.na(tb$rank_among_leaf_rows[tb$naics_code == "336"]))
  expect_equal(tb$rank_among_leaf_rows[tb$naics_code == "3254"], 1L)
  expect_equal(tb$rank_among_leaf_rows[tb$naics_code == "336411-13"], 2L)
  expect_equal(tb$rank_among_leaf_rows[tb$naics_code == "3361-63"], 3L)
  expect_equal(r$focal_rank$rank_best, 3L)
  expect_equal(r$focal_rank$rank_worst, 4L)                     # 5112 is 'NA' (not available): may be above
  expect_equal(r$focal_rank$rows_possibly_above, "at most 1 of {5112} (under 21-23, 31-33, 42-81)")
  expect_equal(s$parent_code[match(c("336411-13", "other 336", "3254", "5112", "31-33"), s$naics_code)],
               c("3364", "336", "31-33", "21-23, 31-33, 42-81", "21-23, 31-33, 42-81"))
  # 2016: autos is a range, so no focal rank; a withheld row (D) is unranked
  r16 <- cs_rd_rank_table(x, 2016)
  expect_null(r16$focal_rank)
  expect_true(is.na(r16$table$rank_among_leaf_rows[r16$table$naics_code == "336411-13"]))
  # a published focal with a withheld competitor: rank bounds widen
  x2 <- x; i <- x2$naics_code == "336411-13" & x2$year == 2015
  x2$value[i] <- NA; x2$status[i] <- "withheld_disclosure"; x2$cell[i] <- "D"
  b <- cs_rd_rank_table(x2, 2015)$focal_rank
  expect_equal(c(b$rank_best, b$rank_worst), c(2L, 4L))
  expect_match(b$rows_possibly_above, "at most 1 of {336411-13} (under 3364)", fixed = TRUE)
  # the published parent rules a withheld row out when its residual is below the focal value
  x3 <- x2; x3$value[x3$naics_code == "3364" & x3$year == 2015] <- 18000
  b3 <- cs_rd_rank_table(x3, 2015)$focal_rank
  expect_equal(c(b3$rank_best, b3$rank_worst), c(2L, 3L))
  expect_false(grepl("336411-13", b3$rows_possibly_above))
  # one withheld row per anchor: 3254 under 31-33, 336411-13 under 3364, 5112 under the all-industries total
  x4 <- x2; i4 <- x4$naics_code == "3254" & x4$year == 2015
  x4$value[i4] <- NA; x4$status[i4] <- "withheld_disclosure"; x4$cell[i4] <- "D"
  x4$value[x4$naics_code == "31-33" & x4$year == 2015] <- 49286 + 1.5 * 19113
  b4 <- cs_rd_rank_table(x4, 2015)$focal_rank
  expect_equal(c(b4$rank_best, b4$rank_worst), c(1L, 4L))
  expect_equal(b4$mfg_rank_worst, 3L)
  # two withheld rows under one anchor whose residual is 1.5 x the focal value: only one can be above
  sib <- x[x$naics_code == "336411-13", ]; sib$naics_code <- "336414-15, 336419"; sib$industry_label <- "Missiles"
  sib$row_order <- sib$row_order + 0.5
  x5 <- rbind(x2, sib); i5 <- x5$naics_code == "336414-15, 336419" & x5$year == 2015
  x5$value[i5] <- NA; x5$status[i5] <- "withheld_disclosure"; x5$cell[i5] <- "D"
  x5$value[x5$naics_code == "3364" & x5$year == 2015] <- 1.5 * 19113
  b5 <- cs_rd_rank_table(x5, 2015)$focal_rank
  expect_equal(c(b5$rank_best, b5$rank_worst), c(2L, 4L))      # 3254 above; 1 of the two aircraft rows; 5112
  expect_match(b5$rows_possibly_above, "at most 1 of {336411-13; 336414-15, 336419} (under 3364)", fixed = TRUE)
  expect_equal(b5$mfg_rank_worst, 3L)
  # a range parent is not a frontier: its withheld sub-row shares the residual of the published row above it
  x6 <- x2; i6 <- x6$naics_code == "3364" & x6$year == 2015
  x6$value[i6] <- NA; x6$status[i6] <- "suppressed"; x6$range_lo[i6] <- 10000; x6$range_hi[i6] <- 40000
  b6 <- cs_rd_rank_table(x6, 2015)$focal_rank
  expect_match(b6$rows_possibly_above, "{336411-13} (under 336)", fixed = TRUE)
  expect_equal(b6$rank_worst, 4L)                               # 336 leaves 49286 - 19113 - 2716 for 336411-13
  # one anchor holding manufacturing and nonmanufacturing candidates counts once; manufacturing gets its own cap
  x7 <- x; for (k in c("31-33", "3254")) { j <- x7$naics_code == k & x7$year == 2015
    x7$value[j] <- NA; x7$status[j] <- "withheld_disclosure"; x7$cell[j] <- "D" }
  b7 <- cs_rd_rank_table(x7, 2015)$focal_rank
  expect_equal(lengths(regmatches(b7$rows_possibly_above, gregexpr("at most", b7$rows_possibly_above))), 1L)
  expect_equal(b7$rank_worst - b7$rank_best, 2L)                # 3254 and 5112 under the all-industries total
  expect_equal(b7$mfg_rank_worst - b7$mfg_rank_best, 1L)        # only 3254 is manufacturing
})

test_that("intensity table is wide by row and year with statuses", {
  e <- rbind(cs_rd_parse_berd_employment(t50, 2015, "nsf18313", 50), cs_rd_parse_berd_cost(t51, 2015, "nsf18313", 51))
  it <- cs_rd_intensity(e, c("3361-63", "31-33"))
  a <- it[it$naics_code == "3361-63", ]
  expect_equal(c(a$employees, a$rd_employees, a$rd_employee_share, a$rd_per_rd_employee), c(899, 101, 11.3, 188))
  m <- it[it$naics_code == "31-33", ]
  expect_true(is.na(m$rd_per_rd_employee)); expect_equal(m$rd_per_rd_employee_status, "missing")
  expect_equal(a$release_id, "nsf18313"); expect_match(a$coverage_note, "coverage break")
})

# BEA API NIPA rows for T50605 (subset of lines; the R&D block sits between software and entertainment lines).
bea_row <- function(line, desc, code, year, v) data.frame(TableName = "T50605", SeriesCode = code, LineNumber = as.character(line),
  LineDescription = desc, TimePeriod = as.character(year), METRIC_NAME = "Current Dollars", CL_UNIT = "Level",
  UNIT_MULT = "6", DataValue = v, NoteRef = "T50605", stringsAsFactors = FALSE)
bea <- rbind(
  bea_row(2, "Software", "B985RC", 2024, "700,000"),
  bea_row(6, "Research and development", "Y006RC", 2024, "820,000"),
  bea_row(7, "Business", "Y007RC", 2024, "780,000"), bea_row(7, "Business", "Y007RC", 2023, "740,000"),
  bea_row(8, "Manufacturing", "Y027RC", 2024, "410,000"), bea_row(8, "Manufacturing", "Y027RC", 2023, "(D)"),
  bea_row(13, "Motor vehicles, bodies and trailers, and parts manufacturing", "Y014RC", 2024, "34,134"),
  bea_row(13, "Motor vehicles, bodies and trailers, and parts manufacturing", "Y014RC", 2023, "35,129"),
  bea_row(26, "Entertainment, literary, and artistic originals", "Y020RC", 2024, "110,000"))

test_that("BEA T50605 R&D block is parsed by description and shares need published values", {
  t <- cs_rd_parse_bea_t50605(bea)
  expect_equal(sort(unique(t$line_number)), c(6L, 7L, 8L, 13L))
  expect_equal(t$value[t$role == "motor_vehicles" & t$year == 2024], 34134)
  expect_equal(t$status[t$role == "manufacturing" & t$year == 2023], "withheld_disclosure")
  s <- cs_rd_bea_shares(t)
  expect_equal(s$mv_share_of_business[s$year == 2024], 100 * 34134 / 780000)
  expect_true(is.na(s$mv_share_of_manufacturing[s$year == 2023]))
  expect_true(is.na(s$mv_share_of_rd_total[s$year == 2023]))       # no R&D total row for 2023
  o <- cs_rd_bea_observations(t, vintage = "2026-12-21")
  expect_equal(nrow(cs_check_observations(o)), 0)
  expect_equal(unique(o$unit), "USD millions")
  expect_equal(o$classification_code[o$period == "2024" & grepl("line13", o$source_series_id)], "T50605_line13")
  wrong <- bea; wrong$UNIT_MULT <- "9"
  expect_error(cs_rd_parse_bea_t50605(wrong), "millions")
})

test_that("release specification gives the verified URLs", {
  expect_equal(cs_rd_berd_url("nsf27300", 58), "https://ncses.nsf.gov/pubs/nsf27300/assets/data-tables/tables/nsf27300-tab058.xlsx")
  expect_equal(cs_rd_berd_url("nsf18313"), "https://ncses.nsf.gov/pubs/nsf18313/assets/data-tables/data-tables-tables.zip")
  expect_equal(cs_rd_berd_table_file("nsf19318", 53), "brdis16-dst-tab053.xlsx")
  r <- cs_rd_berd_releases()
  expect_equal(r$emp_table[r$survey_year %in% c(2015, 2019, 2020, 2024)], c(50L, 55L, 47L, 46L))
})
