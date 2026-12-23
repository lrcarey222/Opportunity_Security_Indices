root <- normalizePath(file.path(testthat::test_path(), "..", ".."), winslash = "/", mustWork = FALSE)
for (f in c("cs_schema.R", "cs_capex.R")) source(file.path(root, "R", "capability_space", f), local = TRUE)

# Fixtures mimic readxl::read_excel(col_names = FALSE, col_types = "text") output of the published files.
txt_df <- function(rows) {
  n <- max(lengths(rows))
  m <- t(vapply(rows, function(r) c(r, rep(NA_character_, n - length(r))), character(n)))
  d <- as.data.frame(m, stringsAsFactors = FALSE); names(d) <- paste0("...", seq_len(n)); d
}

# ---- BEA Detailed Fixed Assets --------------------------------------------------------------------------------
fa_datasets <- txt_df(list(
  c(NA, "1996", "1997", "1998"),
  c("I3N336M1EI30.A", "5000", "5981", "6100"),
  c("I3N336M1EI40.A", "0", "0", "10"),
  c("I3N33301EI30.A", "15000", "20000", "18000"),
  c("I3N33301EI40.A", "100", "200", NA),
  c("I3N53201EI30.A", "2000", "3581", "3900"),
  c("I3N53201EI40.A", "0", "0", "0"),
  c("I2N336M1EI30.A", "5100", "6000", "6050")))

fa_readme <- txt_df(list(
  c("Investment in Private Nonresidential Fixed Assets"),
  c("INDUSTRY TITLE", "BEA CODE", NA, "2017 NAICS Codes"),
  c("Manufacturing", "--------", NA, "31-33"),
  c("      Machinery", "3330", NA, "333"),
  c("      Motor vehicles, bodies and trailers, and parts", "336M", NA, "3361-3"),
  c("   Rental and leasing services and lessors of intangible assets", "5320", NA, "532533")))

fa_sheet <- txt_df(list(
  c("336M - Motor Vehicles, Bodies and Trailers, and Parts"),
  c("Updated September 30, 2026"),
  c("Asset Codes", "NIPA Asset Types", "1901"),
  c(NA),
  c("EQUIPMENT", "TOTAL EQUIPMENT", "77"),
  c("EI30", "Metalworking machinery", "0"),
  c("EI40", "Special industrial machinery", "0"),
  c("STRUCTURES", "TOTAL STRUCTURES", "1"),
  c("SI00", "Manufacturing", "1"),
  c("IPP", "TOTAL INTELLECTUAL PROPERTY PRODUCTS", "0"),
  c("ENS1", "Prepackaged software", "0"),
  c("RD31", "Motor vehicles and parts manufacturing", "0")))

test_that("Datasets sheet parses to a long table with industry and asset split from the series id", {
  long <- cs_fa_detail_parse(fa_datasets)
  expect_equal(nrow(long), 7 * 3)
  x <- long[long$series_id == "I3N336M1EI30.A" & long$year == 1997, ]
  expect_equal(x$industry_code, "336M"); expect_equal(x$asset_code, "EI30"); expect_equal(x$value, 5981)
  expect_true(is.na(long$value[long$series_id == "I3N33301EI40.A" & long$year == 1998]))
  bad <- rbind(fa_datasets, txt_df(list(c("I3N3330EI30.A", "1", "1", "1"))))
  expect_error(cs_fa_detail_parse(bad), "Unrecognised")
  p <- cs_fa_detail_series_parts(c("I2N336M1EI30.A", "junk"))
  expect_equal(p$prefix, c("I2N", NA)); expect_equal(p$valid, c(TRUE, FALSE))
})

test_that("readme industries and sheet asset labels are read, totals recoded", {
  ind <- cs_fa_detail_industries(fa_readme)
  expect_equal(ind$industry_code, c("3330", "336M", "5320"))
  expect_equal(ind$naics_2017[ind$industry_code == "336M"], "3361-3")
  a <- cs_fa_detail_assets(fa_sheet)
  expect_equal(a$asset_code, c("EQ00", "EI30", "EI40", "ST00", "SI00", "IP00", "ENS1", "RD31"))
  expect_equal(a$asset_group, c("equipment", "equipment", "equipment", "structures", "structures",
                                "intellectual_property", "intellectual_property", "intellectual_property"))
  expect_equal(a$is_total, c(TRUE, FALSE, FALSE, TRUE, FALSE, TRUE, FALSE, FALSE))
  expect_true(a$production_equipment[a$asset_code == "EI30"])
  expect_false(a$production_equipment[a$asset_code == "EQ00"])
})

test_that("Fixed Assets observations: encoding, statuses, caveat, one unit per indicator", {
  long <- cs_fa_detail_parse(fa_datasets)
  a <- cs_fa_detail_assets(fa_sheet)
  o <- cs_fa_detail_observations(long, "current", a, vintage = "2026-12-21", start_year = 1997)
  expect_true(all(CS_OBS_COLUMNS %in% names(o)))
  expect_equal(nrow(o), 6 * 2)                               # 6 current series, 1997-1998
  x <- o[o$classification_code == "336M|EI30" & o$period == "1997", ]
  expect_equal(x$value, 5981); expect_equal(x$status, "reported"); expect_equal(x$unit, "USD millions")
  expect_equal(x$source_series_id, "I3N336M1EI30.A"); expect_equal(x$quality_flag, "caution")
  expect_match(x$quality_note, "judgmental"); expect_match(x$quality_note, "Metalworking machinery")
  z <- o[o$classification_code == "336M|EI40" & o$period == "1997", ]
  expect_equal(z$status, "zero"); expect_equal(z$value, 0)
  m <- o[o$classification_code == "3330|EI40" & o$period == "1998", ]
  expect_equal(m$status, "missing"); expect_true(is.na(m$value))
  r <- cs_fa_detail_observations(long, "real", a, vintage = "2026-12-21", start_year = 1997)
  expect_equal(nrow(r), 2); expect_equal(unique(r$price_basis), "real_constant")
  expect_equal(unique(r$indicator_id), "bea_fa_detail.investment_real")
  both <- rbind(o, r)
  expect_true(all(tapply(both$unit, both$indicator_id, function(u) length(unique(u))) == 1))
  expect_false(any(duplicated(both$observation_id)))
})

test_that("industry share of the all-industry sum never imputes a missing cell", {
  long <- cs_fa_detail_parse(fa_datasets)
  long <- long[long$prefix == "I3N", ]
  s <- cs_fa_detail_industry_share(long, "336M", assets = c("EI30", "EI40"))
  e97 <- s[s$asset_code == "EI30" & s$year == 1997, ]
  expect_equal(e97$all_industry_sum, 5981 + 20000 + 3581)
  expect_equal(e97$share, 5981 / 29562); expect_equal(e97$industry_rank, 2L); expect_equal(e97$n_industries, 3L)
  z <- s[s$asset_code == "EI40" & s$year == 1997, ]
  expect_equal(z$share, 0); expect_equal(z$share_status, "zero"); expect_true(is.na(z$industry_rank))
  m <- s[s$asset_code == "EI40" & s$year == 1998, ]            # machinery EI40 1998 is blank
  expect_true(is.na(m$share)); expect_equal(m$share_status, "missing"); expect_equal(m$n_industries_reported, 2L)
})

# ---- BEA 1997 capital flow table ------------------------------------------------------------------------------
cft <- txt_df(list(
  c(NA, NA, "All values are in millions of 1997 dollars.", "Machinery", "Motor vehicle manufacturing",
    "Motor vehicle body, trailer, and parts manufacturing", "Truck transportation", NA),
  c(NA, NA, "Line number and Industry code", "1", "2", "3", "4", NA),
  c("Line", "Commodity", "Commodity Description", "3330", "3361", "336A", "4840", "Total"),
  c("1", "333512", "Metal cutting machine tools", "1000", "1500", "634", "0", "3134"),
  c("2", "333514", "Special tools, dies, jigs, and fixtures", "4000", "900", "963", "100", "5963"),
  c("3", "336120", "Heavy duty trucks", "0", "0", "0", "5000", "5000"),
  c(NA, NA, NA),
  c(NA, NA, "Total new equipment, software and structures", "5000", "2400", "1597", "5100", "14097")))

test_that("capital flow table parses commodities, using industries and the published total", {
  p <- cs_cft97_parse(cft)
  expect_equal(p$industries$industry_code, c("3330", "3361", "336A", "4840"))
  expect_equal(p$industries$industry_label[2], "Motor vehicle manufacturing")
  expect_equal(nrow(p$totals), 3)                            # stops at the blank row before the column total
  expect_equal(p$totals$published_total, p$totals$row_sum)
  expect_equal(nrow(p$cells), 3 * 4)
  o <- cs_cft97_observations(p, vintage = "2026-12-21")
  expect_true(all(CS_OBS_COLUMNS %in% names(o)))
  f <- o[o$classification_code == "333512|3361", ]
  expect_equal(f$value, 1500); expect_equal(f$period_type, "benchmark_year"); expect_equal(f$classification_system, "BEA_IO")
  expect_equal(o$status[o$classification_code == "336120|3361"], "zero")
  expect_equal(o$value[o$indicator_id == "bea_cft97.investment_total" & o$classification_code == "333514"], 5963)
  expect_false(any(duplicated(o$observation_id)))
})

test_that("auto group share of each commodity's investment purchases, with rank against single industries", {
  s <- cs_cft97_group_shares(cs_cft97_parse(cft))
  mt <- s[s$commodity_code == "333512", ]
  expect_equal(mt$group_value, 2134); expect_equal(mt$share, 2134 / 3134); expect_equal(mt$group_rank, 1L)
  expect_equal(mt$largest_other_industry, "3330")
  d <- s[s$commodity_code == "333514", ]
  expect_equal(d$group_rank, 2L)                             # machinery 4000 > autos 1863
  h <- s[s$commodity_code == "336120", ]
  expect_equal(h$share, 0); expect_equal(h$share_status, "zero"); expect_true(is.na(h$group_rank))
  expect_error(cs_cft97_group_shares(cs_cft97_parse(cft), c("3361", "9999")), "no using industry")
})

# ---- Census ACES robotics -------------------------------------------------------------------------------------
aces_a <- txt_df(list(
  c("Table 2a. Capital Expenditures for Robotic Equipment by Industry: 2021"),
  c("[Millions of current dollars.]"),
  c("NAICS code", "Industry", "Total robotic expenditures"),
  c(NA), c(NA, "Total Expenditures by Industry", "11536"),
  c("31-33", "Manufacturing", "8581"),
  c("3361, 3362, 3363", "Motor vehicle, body, trailer, and parts manufacturing", "1923"),
  c("3364", "Aerospace product and parts manufacturing", "D"),
  c("316", "Leather and allied product manufacturing", "Z"),
  c("3346", "Manufacturing and reproducing magnetic and optical media", "X"),
  c("2111", "Oil and gas extraction", "0"),
  c("481", "Air transportation", "Q"),
  c("The estimates are subject to sampling/non-sampling errors.")))
aces_b <- txt_df(list(
  c("Table 2b. Relative Standard Errors ...: 2021"),
  c("NAICS code", "Industry", "Total robotic expenditures"),
  c(NA), c(NA, "Total Expenditures by Industry", "10.8"),
  c("31-33", "Manufacturing", "14.8"),
  c("3361, 3362, 3363", "Motor vehicle, body, trailer, and parts manufacturing", "28.9"),
  c("2111", "Oil and gas extraction", "Z")))

test_that("ACES robotics tables: symbols keep distinct statuses, RSE goes to uncertainty", {
  v <- cs_aces_robotics_parse(aces_a, 2021)
  expect_equal(nrow(v), 8)
  expect_equal(v$naics_code[1], "all_industries")
  r <- cs_aces_robotics_parse(aces_b, 2021, value_header = "robotic")
  o <- cs_aces_robotics_observations(v, r, vintage = "2026-12-21")
  expect_true(all(CS_OBS_COLUMNS %in% names(o)))
  g <- function(code) o[o$classification_code == code, ]
  expect_equal(g(CS_ACES_AUTO_CODE)$value, 1923); expect_equal(g(CS_ACES_AUTO_CODE)$uncertainty, 28.9)
  expect_equal(g(CS_ACES_AUTO_CODE)$quality_flag, "caution")
  expect_equal(g("all_industries")$quality_flag, "good")
  expect_equal(g("3364")$status, "withheld_disclosure"); expect_true(is.na(g("3364")$value))
  expect_equal(g("316")$status, "suppressed"); expect_true(is.na(g("316")$value)); expect_match(g("316")$quality_note, "0 to 0.5")
  expect_equal(g("3346")$status, "suppressed")
  expect_equal(g("2111")$status, "zero"); expect_equal(g("2111")$value, 0); expect_match(g("2111")$quality_note, "RSE published as 'Z'")
  expect_equal(g("481")$status, "not_available")
  # a numeric cell carries no symbol note; a blank cell is missing, never the literal 'NA' symbol
  expect_false(grepl("not applicable", g(CS_ACES_AUTO_CODE)$quality_note))
  expect_true(is.na(cs_aces_symbol_index(NA_character_, 2021L)))
  vb <- v; vb$value[vb$naics_code == "2111"] <- NA; vb$raw_value[vb$naics_code == "2111"] <- NA
  ob <- cs_aces_robotics_observations(vb, NULL, vintage = "2026-12-21")
  expect_equal(ob$status[ob$classification_code == "2111"], "missing")
  # the 2019 tables use X where 2020-2022 use Z: year-specific note, same status
  expect_match(CS_ACES_SYMBOLS$note[cs_aces_symbol_index("X", 2019L)], "2019 table")
  expect_match(CS_ACES_SYMBOLS$note[cs_aces_symbol_index("X", 2021L)], "cannot be calculated")
  expect_equal(CS_ACES_SYMBOLS$note[cs_aces_symbol_index("NA", 2021L)], "NA: not applicable")
  expect_equal(unique(o$unit), "USD millions")
  s <- cs_aces_robotics_shares(o)
  expect_equal(s$share_of_all, 1923 / 11536); expect_equal(s$share_of_manufacturing, 1923 / 8581)
  expect_equal(s$autos_rse, 28.9)
  dup <- rbind(aces_a, txt_df(list(c("3364", "Aerospace again", "5"))))
  expect_error(cs_aces_robotics_parse(dup[c(1:12, 14, 13), ], 2021), "duplicated")
})
