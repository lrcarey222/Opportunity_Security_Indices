root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
source(file.path(root, "R", "capability_space", "cs_schema.R"))
source(file.path(root, "R", "capability_space", "cs_acs_occupations.R"))

test_that("code-set versions follow the ACS revisions", {
  expect_equal(cs_acs_occupations_versions(2005)[c("ind_version", "occ_version", "schl_bachelor_min", "adj_var")],
               list(ind_version = "2002", occ_version = "2002", schl_bachelor_min = 13L, adj_var = "ADJUST"))
  expect_equal(cs_acs_occupations_versions(2010)$occ_version, "2010")
  expect_equal(cs_acs_occupations_versions(2012)$ind_version, "2007")
  expect_equal(cs_acs_occupations_versions(2015)$occ_version, "2012")
  expect_equal(cs_acs_occupations_versions(2019)$ind_version, "2017")
  expect_equal(cs_acs_occupations_versions(2024)$ind_version, "2022")
  expect_equal(cs_acs_occupations_versions(2024)$soc_version, "2018")
})

test_that("API frame drops echoed predicate columns and clean keeps employed persons only", {
  m <- rbind(c("PWGTP", "OCCP", "ESR", "SCHL", "WAGP", "WKHP", "ADJINC", "INDP", "ESR"),
             c("10", "430", "1", "21", "50000", "40", "1019518", "3570", "1"),
             c("20", "7750", "6", "16", "0", "0", "1.019518", "3570", "6"),
             c("30", "7750", "2", "16", "30000", "20", "1.019518", "3570", "2"))
  d <- cs_acs_occupations_api_frame(m)
  expect_equal(names(d), c("PWGTP", "OCCP", "ESR", "SCHL", "WAGP", "WKHP", "ADJINC", "INDP"))
  cl <- cs_acs_occupations_clean(d, 2023)
  expect_equal(nrow(cl), 2)                         # ESR 6 (not in labour force) dropped
  expect_equal(cl$occp, c("0430", "7750"))          # zero padded
  expect_equal(cl$wage, c(50000, 30000) * 1.019518) # both ADJINC spellings give the same factor
  expect_equal(cl$bachelor_plus, c(TRUE, FALSE))
  expect_equal(nrow(cs_acs_occupations_api_frame(m[1, , drop = FALSE])), 0)
})

test_that("weighted median and aggregation", {
  skip_if_not_installed("data.table")
  expect_equal(cs_acs_occupations_wmedian(c(1, 2, 3), c(1, 1, 10)), 3)
  expect_equal(cs_acs_occupations_wmedian(c(5, 1), c(1, 1)), 1)
  expect_true(is.na(cs_acs_occupations_wmedian(numeric(), numeric())))
  micro <- data.frame(year = 2023L, indp = "3570", occp = c("7750", "7750", "1460"), pwgtp = c(10, 30, 60),
                      esr = 1, schl = c(16, 21, 22), wkhp = c(40, NA, 50), wage = c(100, 200, 0),
                      bachelor_plus = c(FALSE, TRUE, TRUE), serialno = c("a", "b", "c"), sporder = "1",
                      stringsAsFactors = FALSE)
  a <- cs_acs_occupations_aggregate(micro, min_n = 2)
  x <- a[a$occp == "7750", ]
  expect_equal(x$employment, 40); expect_equal(x$sample_n, 2L)
  expect_equal(x$mean_usual_hours, 40)
  expect_equal(x$share_bachelor_plus, 0.75)
  expect_equal(x$median_wage, 200)
  expect_true(is.na(a$median_wage[a$occp == "1460"]))   # no wage earners
  tot <- a[a$occp == "ALL", ]
  expect_equal(tot$employment, 100); expect_equal(tot$sample_n, 3L)
  expect_true(all(is.na(a$employment_se)))
  rep <- data.frame(serialno = c("a", "b", "c"), sporder = "1", stringsAsFactors = FALSE)
  for (k in 1:80) rep[[paste0("PWGTP", k)]] <- micro$pwgtp + ifelse(k %% 2 == 0, 1, -1)
  a2 <- cs_acs_occupations_aggregate(micro, rep, min_n = 2)
  # each replicate of the 7750 cell deviates by +-2: SE = sqrt(4/80 * 80 * 4) = 4
  expect_equal(a2$employment_se[a2$occp == "7750"], 4)
})

test_that("NAICS cells parse into exact, partial and ambiguous tokens", {
  p <- cs_acs_occupations_parse_naics("3361, 3362, 3363")
  expect_equal(p$naics, c("3361", "3362", "3363")); expect_true(all(p$mapping_quality == "partial"))
  expect_equal(cs_acs_occupations_parse_naics("3231")$mapping_quality, "exact")
  e <- cs_acs_occupations_parse_naics("3325, 3326, 3329 exc. 332992, 332993")
  expect_equal(e$naics, c("3325", "3326", "3329"))
  expect_match(e$note[3], "excludes NAICS 332992, 332993")
  expect_true(is.na(e$note[1]) || !grepl("excludes", e$note[1]))
  expect_equal(cs_acs_occupations_parse_naics("3118 exc. 311811")$mapping_quality, "partial")
  expect_true(all(cs_acs_occupations_parse_naics("Part of 31, 32, 33")$mapping_quality == "ambiguous"))
  q <- cs_acs_occupations_parse_naics("922, pt. 92115")
  expect_equal(q$mapping_quality, c("partial", "ambiguous"))
  expect_equal(nrow(cs_acs_occupations_parse_naics("none")), 0)
  expect_equal(nrow(cs_acs_occupations_parse_naics(NA)), 0)
})

test_that("code-list sheets become schema-shaped concordances", {
  ind <- rbind(c(NA, "Manufacturing", NA, "1070-3990", "31-33"),
               c(NA, "Motor vehicles and motor vehicle equipment", NA, "3570", "3361, 3362, 3363"),
               c(NA, "Printing", NA, "1990", "3231"))
  ci <- cs_acs_occupations_ind_concordance(ind, "2017", "2017", "acs_pums_ind_occ", "fixture.xlsx")
  expect_equal(nrow(ci), 4)
  expect_equal(ci$mapping_quality[ci$from_code == "1990"], "exact")
  expect_equal(ci$from_label[1], "Motor vehicles and motor vehicle equipment")
  occ <- rbind(c("0010", "11-1011", "Chief executives"),
               c("1530", "17-21YY", "Other engineers"),
               c(NA, "Combines:", NA),
               c(NA, "17-2161", "1510 - Nuclear engineers"),
               c(NA, "17-2199", "1530 - Engineers, all other"),
               c("7750", "51-20XX", "Other assemblers and fabricators"))
  co <- cs_acs_occupations_occ_concordance(occ, "2018", "2018", "acs_pums_ind_occ", "fixture.xlsx")
  expect_false(any(grepl("Y", co$to_code)))
  expect_equal(sort(co$to_code[co$from_code == "1530"]), c("17-2161", "17-2199"))
  expect_true(all(co$mapping_quality[co$from_code == "1530"] == "partial"))
  expect_equal(co$from_label[co$from_code == "1530"][1], "Other engineers")
  expect_equal(co$mapping_quality[co$from_code == "0010"], "exact")
  expect_equal(co$mapping_quality[co$from_code == "7750"], "partial")
})

test_that("observations carry the documented code convention and statuses", {
  cells <- data.frame(year = 2023L, indp = "3570", occp = c("7750", "ALL"), employment = c(40, 100),
                      sample_n = c(20L, 300L), hours_n = c(20L, 300L), mean_usual_hours = c(40, 42),
                      educ_n = c(20L, 300L), share_bachelor_plus = c(0.1, 0.2), wage_n = c(20L, 300L),
                      median_wage = c(NA, 50000), employment_se = c(5, 10), ind_version = "2022", occ_version = "2018",
                      stringsAsFactors = FALSE)
  o <- cs_acs_occupations_observations(cells, "acs_pums_ind_occ", "2026-12-15", "2026-12-15", min_n = 30)
  expect_equal(nrow(o), 10)
  expect_setequal(unique(o$classification_code), c("3570x7750", "3570xALL"))
  expect_equal(unique(o$classification_version), "IND2022xOCC2018")
  w <- o[o$indicator_id == "acs_indocc.median_wage" & o$classification_code == "3570x7750", ]
  expect_equal(w$status, "suppressed"); expect_true(is.na(w$value))
  e <- o[o$indicator_id == "acs_indocc.employment", ]
  expect_equal(e$quality_flag, c("caution", "good"))
  expect_equal(e$uncertainty, c(5, 10))
  expect_true(all(o$evidence_type == "derived"))
  expect_equal(nrow(cs_check_observations(o)), 0)
})
