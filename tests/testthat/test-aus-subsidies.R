root <- testthat::test_path("..", "..")
source(file.path(root, "R", "federal_spending", "fs_engine.R"))
source(file.path(root, "R", "aus_subsidies", "as_engine.R"))

test_that("detail fields are cut at the next label", {
  expect_equal(as_clean_field("21-Mar-2018 Publish Date: 9-Aug-2018"), "21-Mar-2018")
  expect_equal(as_clean_field("74 117 145 516 Grant Recipient Location Suburb: BRISBANE"), "74 117 145 516")
  expect_true(is.na(as_clean_field("NA")))
})

test_that("grants take the approval year and programme from details, and the GO title spreads to sibling awards", {
  aw <- data.frame(GA.ID = c("GA1", "GA2", "GA3"), Agency = "DISR", Recipient.Name = c("A", "B", "C"), Grant.Activity = c("x", "y", "z"),
                   GO.ID = c("GO9", "GO9", "NA"), Category = "Industry", Value..AUD. = c("100", "200", "300"), approval_year = c("2022", "2023", "2024"),
                   stringsAsFactors = FALSE)
  det <- data.frame(GA.ID = "GA1", grant_program = "Critical Minerals Accelerator Initiative", go_title = "NA", purpose = "Refinery Purpose: x",
                    approval_date = "21-Mar-2021 Publish Date: 9-Aug-2021", stringsAsFactors = FALSE)
  g <- as_prepare_grants(aw, det)
  expect_equal(g$year, c(2021L, 2023L, 2024L))
  expect_equal(g$program, c("Critical Minerals Accelerator Initiative", "Critical Minerals Accelerator Initiative", ""))
  expect_equal(g$purpose[1], "Refinery")
})

test_that("programme and technology rules combine; forced programmes and unmatched grants behave", {
  df <- data.frame(activity = c("Rare earth separation plant", "Battery cell research", "Clubhouse with solar panels", "Footbridge", "Battery workforce"),
                   purpose = "", program = c("Critical Minerals Accelerator", "CRC Projects", "Building Better Regions", "", "IGC"),
                   recipient = c("ARAFURA", "UNIVERSITY", "CLUB", "COUNCIL", "POWERING AUSTRALIA"), agency = "DISR",
                   go_id = c("GO1", "GO2", "GO3", "NA", "GO4"), stringsAsFactors = FALSE)
  prog <- data.frame(priority = c("1", "2", "3", "4"), go_id_regex = c("^GO1$", "^GO2$", "^GO3$", "^GO4$"), program_regex = "", recipient_regex = "",
                     archetype = c("capital_grant", "rd_grant_mission", "out_of_scope", "workforce_skills"),
                     cells = c("", "", "Out of scope|All", "Batteries|All"), force_cells = c("", "", "TRUE", ""),
                     policy_id = c("AUS-CRITICAL-MINERALS-GRANTS", "", "", ""), program_label = c("CMAI", "CRC-P", "BBRF", "IGC"),
                     confidence = "medium", stringsAsFactors = FALSE)
  tech <- data.frame(priority = c("1", "2", "3"), text_regex = c("rare.?earth", "batter(y|ies).*(cell|pack)", "solar"), recipient_regex = "",
                     cells = c("Wind|Refining:0.5;Electric Vehicles|Refining:0.5", "Batteries|Assembly", "Solar|Deployment"),
                     cim_group = c("rare_earth", "battery", ""), policy_id = "", confidence = "high", stringsAsFactors = FALSE)
  out <- as_classify(df, prog, tech)
  expect_equal(out$cells, c("Wind|Refining:0.5;Electric Vehicles|Refining:0.5", "Batteries|Assembly", "Out of scope|All", "Out of scope|All", "Batteries|All"))
  expect_equal(out$archetype, c("capital_grant", "rd_grant_mission", "out_of_scope", "out_of_scope", "workforce_skills"))
  expect_equal(out$cim_group, c("rare_earth", "", "", "", ""))   # R&D drops out of CEEPR's scope
  expect_equal(out$policy_id[1], "AUS-CRITICAL-MINERALS-GRANTS")
})

test_that("subsidy value uses the record ratio, then agency x instrument, then the default; unknown stays NA", {
  ratios <- data.frame(agency = c("*", "Export Finance Australia", "*"), instrument = c("grant", "loan", "guarantee"),
                       subsidy_ratio = c("1", "0.011", ""), stringsAsFactors = FALSE)
  df <- data.frame(agency = c("DISR", "Export Finance Australia", "National Reconstruction Fund Corporation", "X"),
                   instrument = c("grant", "loan", "convertible_note", "guarantee"), face_value_lcu = c(10, 1000, 200, 50),
                   subsidy_ratio = c(NA, NA, "0.134", NA), stringsAsFactors = FALSE)
  v <- as_value(df, ratios)
  expect_equal(v$subsidy_lcu[1:3], c(10, 11, 26.8))
  expect_true(is.na(v$subsidy_lcu[4]))
  expect_equal(v$ratio_basis[4], "missing")
})

test_that("amounts convert to 2024 USD with the annual rate and the rebased deflator", {
  fx <- data.frame(observation_date = c("2023-01-01", "2024-01-01"), AEXUSAL = c("0.70", "0.66"))
  defl <- data.frame(observation_date = c("2023-01-01", "2023-07-01", "2024-01-01", "2024-07-01"), v = c("98", "102", "110", "110"))
  fxt <- as_fx_table(fx, defl)
  expect_equal(as_to_usd2024(100, 2023L, fxt), 100 * 0.70 * 1.1)
  expect_equal(as_to_usd2024(100, 2024L, fxt), 66)
})

test_that("the ledger splits face and subsidy value across cells and counts CEEPR-scope totals without R&D", {
  fxt <- data.frame(year = 2024L, usd_per_lcu = 0.5, to_2024 = 1)
  recs <- data.frame(record_id = c("a", "b", "c"), source = "grant", year = 2024L, agency = "DISR", program = "", program_label = "", recipient = "",
                     activity = "", instrument = c("grant", "loan", "grant"), archetype = c("capital_grant", "concessional_loan", "rd_grant_mission"),
                     scope = "in", confidence = "high", policy_id = "", cim_group = c("rare_earth", "rare_earth", "battery"), rule = "1",
                     cells = c("Wind|Refining:0.5;Electric Vehicles|Refining:0.5", "Wind|Refining", "Batteries|Components"),
                     face_value_lcu = c(100, 1000, 40), subsidy_ratio = c(1, 0.011, 1), ratio_basis = "", subsidy_lcu = c(100, 11, 40), status = "",
                     stringsAsFactors = FALSE)
  l <- as_ledger(recs, fxt)
  expect_equal(nrow(l), 4)
  expect_equal(sum(l$subsidy_usd2024), (100 + 11 + 40) * 0.5)
  s <- as_cim_summary(l)
  expect_equal(sum(s$subsidy_usd2024), (100 + 11) * 0.5)
  expect_equal(sum(s$face_value_usd2024), (100 + 1000) * 0.5)
})

test_that("ARENA projects drop duplicates and Headstart ceilings, and GrantConnect copies of ARENA awards are dropped", {
  a <- data.frame(id = c("1", "2", "3", "4"), title = c("Solar Foundry", "Solar Foundry", "Hunter H2", "VSPC cathode"),
                  technology_label = "x", portfolio_name = "y", gms_number = c("P1", "P1", "P2", "P3"),
                  arena_funding_provided = c("151500000", "151500000", "432000000", "27000000"), lead_organisation = "org",
                  start_date = c("20251202", "20251202", "20260630", "20250101"), program = c("Solar Sunshot", "Solar Sunshot", "Hydrogen Headstart Round 1", NA),
                  stringsAsFactors = FALSE)
  ar <- as_prepare_arena(a)
  expect_equal(ar$record_id, c("ARENA-1", "ARENA-4"))
  expect_equal(ar$year, c(2025L, 2025L))
  expect_equal(ar$program[2], "")
  g <- data.frame(agency = c("Australian Renewable Energy Agency", "Australian Renewable Energy Agency", "DISR"),
                  face_value_lcu = c(151500000, 814340000, 151500000), stringsAsFactors = FALSE)
  expect_equal(nrow(as_drop_arena_duplicates(g, ar)), 2)
})

test_that("the FX table carries the latest annual rate into years without one", {
  fx <- data.frame(observation_date = c("2024-01-01", "2025-01-01"), v = c("0.0066", "0.0065"))
  defl <- data.frame(observation_date = c("2024-01-01", "2025-01-01", "2026-01-01"), v = c("110", "111", "112"))
  fxt <- as_fx_table(fx, defl)
  expect_equal(fxt$year, 2024:2026)
  expect_equal(fxt$usd_per_lcu[3], 0.0065)
  expect_equal(as_to_usd2024(1000, 2026L, fxt), 1000 * 0.0065 * 110 / 112)
})

test_that("NEIS-coverage comparison keeps RD&D, drops only out-of-scope lines, and splits support into stage panels", {
  source(file.path(root, "R", "aus_subsidies", "as_compare.R"))
  expect_equal(as_support_type(c("grant", "grant", "loan", "tax_credit"), c("rd_grant_mission", "capital_grant", "concessional_loan", "investment_tax_credit")),
               c("RD&D", "Grants", "Loans and equity (subsidy value)", "Tax credits"))
  df <- data.frame(year = 2022L, scope = c("in", "in", "in", "out"), archetype = c("rd_grant_mission", "capital_grant", "program_administration", "capital_grant"),
                   stage = c("All", "Assembly", "Deployment", "Assembly"), type = c("RD&D", "Grants", "Grants", "Grants"), usd = c(10, 5, 3, 7))
  t <- as_country_totals(df, "X", 2021:2025)
  expect_equal(sum(t$usd), 15)
  expect_equal(sum(t$usd[t$measure == "Midstream (components, assembly and recovery)"]), 5)
  expect_equal(sum(t$usd[t$measure == "Not stage-specific (RD&D and cross-cutting)"]), 10)
  expect_equal(as_stage_panel(c("Extraction", "Refining", "Recovery", "Deployment", "All", "Assembly"), c("Grants", "Grants", "Grants", "Grants", "Grants", "RD&D")),
               AS_STAGE_PANELS[c(1, 1, 2, 3, 4, 4)])
  iea <- data.frame(iso3 = "JPN", year = c("2022", "2023"), tech = "TOTAL", lcu_m = c("300000", "330000"))
  r <- as_iea_rdd_rows(iea, "JPN", function(y) rep(0.01, length(y)))
  expect_equal(r$usd, c(300000, 330000) * 1e6 * 0.01)
  expect_equal(as_spread_fund(100, 2021:2030)$usd, rep(10, 10))
})

test_that("support to fossil fuels and to non-EV transport become their own segments, except RD&D", {
  expect_equal(as_segment_type(c("Grants", "RD&D", "Loans and equity (subsidy value)", "Tax credits", "Grants", "Tax credits", "RD&D"),
                               c("Oil", "Coal", "Gas", "Solar", NA, "Transport (non-EV)", "Transport (non-EV)")),
               c("Fossil fuel producer support", "RD&D", "Fossil fuel producer support", "Tax credits", "Grants",
                 "Non-EV vehicles and transport", "RD&D"))
  expect_true(all(AS_SET_ASIDE_TYPES %in% AS_SUPPORT_TYPES))
})

test_that("IEA RD&D in national currency keeps public RD&D rows only", {
  source(file.path(root, "R", "utils", "iea_rdd.R"))
  raw <- data.frame(COUNTRY = c("JAPAN", "JAPAN", "JAPAN"), RDD_SECTOR = c("PUBLIC", "GOV", "PUBLIC"), RDD_TYPE = "RDD",
                    RDD_TECH = "TOTAL", UNIT = c("NC_N", "NC_N", "USD_R"), TIME_PERIOD = "2024", OBS_VALUE = c("408419.666", "1", "2"))
  v <- iea_rdd_public_lcu(raw)
  expect_equal(nrow(v), 1); expect_equal(v$usd_m, 408419.666); expect_equal(v$iso3, "JPN")
})
