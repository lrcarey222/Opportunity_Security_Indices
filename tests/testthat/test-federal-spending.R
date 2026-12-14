# Federal spending tracker (R/federal_spending/fs_engine.R, config/federal_spending/;
# docs/federal-spending-tracker-methodology.md). Engine mechanics on synthetic rows; config tables checked for validity.

fst_root <- function() normalizePath(test_path("..", ".."), winslash = "/", mustWork = TRUE)
source(file.path(fst_root(), "R", "federal_spending", "fs_engine.R"))
fst_cfg <- function(f) utils::read.csv(file.path(fst_root(), "config", "federal_spending", f), colClasses = "character", na.strings = character(0))

fst_b <- function(...) {
  d <- data.frame(fiscal_year = 2025L, agency = "DOE", federal_account_symbol = "089-0321", federal_account_name = "EERE",
                  treasury_account_symbol = "089-X-0321-000", beginning_period_of_availability = "", ending_period_of_availability = "",
                  program_activity_name = "SOLAR ENERGY", object_class_code = "41.0", disaster_emergency_fund_code = "Q",
                  direct_or_reimbursable_funding_source = "D", obligations_incurred = "100", gross_outlay_amount_FYB_to_period_end = "40",
                  stringsAsFactors = FALSE)
  over <- list(...); for (k in names(over)) d[[k]] <- over[[k]]
  d
}

test_that("cell strings parse, take the remaining share and validate", {
  p <- fs_parse_cells("Solar|Deployment:0.6;Wind|Deployment")
  expect_equal(p$tech, c("Solar", "Wind")); expect_equal(p$share, c(0.6, 0.4))
  expect_true(fs_cells_valid("Nuclear|Assembly:0.5;Nuclear|Deployment:0.5"))
  expect_false(fs_cells_valid("Solar|Deployment:0.6;Wind|Deployment:0.6"))
  expect_equal(fs_parse_cells(NA)$tech, "Unclassified")
})

test_that("legislation tags follow DEFC, then the CHIPS fund, then IRA accounts, else base (DEFC 8 is not CHIPS)", {
  rules <- fst_cfg("legislation_rules.csv")
  d <- rbind(fst_b(disaster_emergency_fund_code = "Z"), fst_b(disaster_emergency_fund_code = "1"), fst_b(federal_account_symbol = "013-0520"), fst_b(disaster_emergency_fund_code = "8"),
             fst_b(beginning_period_of_availability = "2022", ending_period_of_availability = "2031"),
             fst_b(beginning_period_of_availability = "2024", ending_period_of_availability = "2025"), fst_b())
  expect_equal(fs_tag_legislation(d, rules), c("IIJA", "IIJA", "CHIPS", "Base", "IRA", "Base", "Base"))
})

test_that("the most specific program row wins and reimbursable work is dropped", {
  pmap <- data.frame(map_id = c("A", "B"), federal_account = "089-0321", pa_regex = c(".*", "SOLAR"), cells = c("Cross-cutting energy|All", "Solar|Components"),
                     archetype = "rd_grant_mission", archetype_by_family = "", innovation_stage = "Applied Innovation", scope = c("adjacent", "in"),
                     confidence = "high", ips_records = c("", "US-DOE-SETO-RDD"), support_override = "", note = "", stringsAsFactors = FALSE)
  out <- fs_classify_file_b(rbind(fst_b(), fst_b(program_activity_name = "WIND ENERGY"), fst_b(direct_or_reimbursable_funding_source = "R")),
                            pmap, fst_cfg("object_class_map.csv"), fst_cfg("legislation_rules.csv"))
  expect_equal(nrow(out), 2)
  expect_equal(out$map_id, c("B", "A")); expect_equal(out$tech, c("Solar", "Cross-cutting energy"))
  expect_equal(out$ips_records[1], "US-DOE-SETO-RDD")
})

test_that("object classes give instrument families by longest prefix; overhead is not support", {
  oc <- fs_object_class(c("41.0", "25.5", "25.4", "11.1", "33.0", "99.9"), fst_cfg("object_class_map.csv"))
  expect_equal(oc$instrument_family, c("grant_or_subsidy", "rd_contract", "laboratory_operations", "administration", "loan_or_investment", "other"))
  expect_equal(oc$counts_as_support, c(TRUE, TRUE, TRUE, FALSE, TRUE, FALSE))
  expect_equal(fs_archetype(c("rd_grant_mission", "rd_grant_mission"), c("grant_or_subsidy=capital_grant", ""), c("grant_or_subsidy", "rd_contract"), c(TRUE, TRUE)),
               c("capital_grant", "rd_grant_mission"))
  expect_equal(fs_archetype("loan_guarantee", "", "administration", FALSE), "program_administration")
})

test_that("splitting across cells and allocating budget authority conserve totals", {
  pmap <- data.frame(map_id = "A", federal_account = "089-0321", pa_regex = ".*", cells = "Solar|Deployment:0.25;Wind|Deployment:0.75", archetype = "capital_grant",
                     archetype_by_family = "", innovation_stage = "", scope = "in", confidence = "high", ips_records = "", support_override = "", note = "",
                     stringsAsFactors = FALSE)
  out <- fs_classify_file_b(fst_b(), pmap, fst_cfg("object_class_map.csv"), fst_cfg("legislation_rules.csv"))
  expect_equal(sum(out$obligations), 100); expect_equal(sum(out$outlays), 40)
  a <- data.frame(fiscal_year = 2025L, agency = "DOE", federal_account_symbol = c("089-0321", "089-0999"), treasury_account_symbol = c("089-X-0321-000", "089-X-0999-000"),
                  budget_authority_appropriated_amount = c("1000", "50"), stringsAsFactors = FALSE)
  ba <- fs_allocate_budget_authority(a, out)
  expect_equal(sum(ba$budget_authority), 1050)
  expect_equal(ba$budget_authority[ba$tech == "Wind"], 750)
  expect_equal(ba$basis[ba$federal_account_symbol == "089-0999"], "none")
})

test_that("Treasury OTA sheets parse into long rows with the first year flagged", {
  # the real workbooks put the year header over the value columns (from column 3)
  sheet <- data.frame(V1 = c(NA, "Table 1. ESTIMATES", NA, NA, "Energy:", "22", "23"),
                      V2 = c(NA, NA, NA, NA, NA, "Energy production credit  1/", "Energy investment credit  1/"),
                      V3 = c(NA, NA, NA, "2025", NA, "9850", "19980"), V4 = c(NA, NA, NA, "2026", NA, "11610", "15640"),
                      V5 = c(NA, NA, NA, "2027", NA, "13290", "9720"), V6 = c(NA, NA, NA, "2028", NA, "1", "2"),
                      V7 = c(NA, NA, NA, "2029", NA, "3", "4"), stringsAsFactors = FALSE)
  te <- fs_parse_ota_sheet(sheet, "FY2027", "revenue_loss")
  expect_equal(sort(unique(te$fiscal_year)), 2025:2029)
  expect_equal(te$amount_musd[te$line == "Energy production credit" & te$fiscal_year == 2025], 9850)
  expect_true(all(te$first_year == (te$fiscal_year == 2025)))
  cl <- fs_classify_tax_expenditures(te, fst_cfg("tax_expenditure_map.csv"))
  expect_equal(sum(cl$amount[cl$fiscal_year == 2025 & cl$provision == "45 / 45Y"]), 9850e6)
})

test_that("config tables are valid: cells sum to 1, archetypes are known, GTA types cover them", {
  inst <- utils::read.csv(file.path(fst_root(), "config", "industrial_policy", "instruments.csv"), colClasses = "character")$instrument_id
  extra <- c("program_administration", "out_of_scope", "unclassified")
  gta <- fst_cfg("archetype_gta_map.csv")
  for (f in c("program_map.csv", "legislation_provisions.csv", "tax_expenditure_map.csv", "award_rules.csv")) {
    x <- fst_cfg(f)
    expect_true(all(vapply(setdiff(x$cells, "AWARD_MIX"), fs_cells_valid, logical(1))), info = f)
    expect_true(all(x$archetype %in% c(inst, extra)), info = paste(f, paste(setdiff(x$archetype, c(inst, extra)), collapse = ",")))
  }
  pm <- fst_cfg("program_map.csv")
  expect_true(all(setdiff(pm$archetype, c("out_of_scope", "unclassified")) %in% gta$archetype))
  expect_true(all(pm$scope %in% c("in", "adjacent", "out")))
  expect_true(all(grepl("^[0-9]{3}-([0-9]{4}|[*])$", pm$federal_account)))
  stages <- c("Extraction", "Refining", "Components", "Assembly", "Deployment", "Recovery", "All")
  st <- unlist(lapply(setdiff(pm$cells, "AWARD_MIX"), function(x) fs_parse_cells(x)$stage))
  expect_true(all(st %in% stages))
  # US policy records named in the map exist
  ids <- unique(unlist(strsplit(pm$ips_records[nzchar(pm$ips_records)], ";")))
  recs <- readLines(file.path(fst_root(), "data", "reference", "industrial_policy", "us_pilot", "records.yml"))
  known <- sub("^\\s*- policy_id: ", "", grep("^\\s*- policy_id: ", recs, value = TRUE))
  expect_equal(setdiff(ids, known), character(0))
  prov <- fst_cfg("legislation_provisions.csv")
  expect_equal(nrow(prov), 129)
  expect_equal(sum(as.numeric(prov$amount_usd[prov$legislation == "IIJA" & prov$counted_in_total == "TRUE"])) / 1e9, 76.4, tolerance = 0.05)
})

# ---- Award level ------------------------------------------------------------------------------------------------

fst_aw <- function(...) {
  d <- data.frame(pull_id = "t", assistance_award_unique_key = "K1", award_id_fain = "F1", award_base_action_date_fiscal_year = "2024",
                  recipient_name = "BLUEOVAL SK, LLC", prime_award_base_transaction_description = "LOAN A1031",
                  cfda_numbers_and_titles = "81.126: FEDERAL LOAN GUARANTEES FOR INNOVATIVE ENERGY TECHNOLOGIES",
                  treasury_accounts_funding_this_award = "", program_activities_funding_this_award = "", disaster_emergency_fund_codes = "",
                  total_obligated_amount = "0", total_outlayed_amount = "0", total_face_value_of_loan = "9000000000", total_loan_subsidy_cost = "100000000",
                  stringsAsFactors = FALSE)
  over <- list(...); for (k in names(over)) d[[k]] <- over[[k]]
  d
}

test_that("Treasury account strings parse to federal account and availability", {
  p <- fs_parse_tas(c("068-2022/2024-0103-000", "089-X-0321-000;089-X-0222-000", ""))
  expect_equal(p$federal_account_symbol, c("068-0103", "089-0321", ""))
  expect_equal(p$beginning_period_of_availability, c("2022", "", ""))
  expect_equal(p$ending_period_of_availability, c("2024", "", ""))
})

test_that("awards take technology from recipient rules and law from DEFC, loan number or account", {
  ar <- fst_cfg("award_rules.csv"); ap <- fst_cfg("award_programs.csv"); lr <- fst_cfg("legislation_rules.csv")
  aw <- rbind(fst_aw(),
              fst_aw(assistance_award_unique_key = "K2", recipient_name = "PACIFIC GAS AND ELECTRIC COMPANY", prime_award_base_transaction_description = "PG&E LOAN EIR0005"),
              fst_aw(assistance_award_unique_key = "K3", recipient_name = "SOME TOWN", cfda_numbers_and_titles = "66.045: CLEAN SCHOOL BUS",
                     disaster_emergency_fund_codes = "Z: Infrastructure Investment and Jobs Act", total_obligated_amount = "1000000",
                     total_face_value_of_loan = "0", total_loan_subsidy_cost = "0"),
              fst_aw(assistance_award_unique_key = "K4", recipient_name = "A GREEN BANK", cfda_numbers_and_titles = "66.959: SOLAR FOR ALL",
                     treasury_accounts_funding_this_award = "068-2022/2024-0103-000", total_obligated_amount = "200",
                     total_face_value_of_loan = "0", total_loan_subsidy_cost = "0"))
  out <- fs_classify_awards(aw, ar, ap, lr)
  k1 <- out[out$award_key == "K1", ]
  expect_equal(k1$tech, "Batteries"); expect_equal(k1$program, "ATVM"); expect_equal(k1$loan_face_value, 9e9)
  k2 <- out[out$award_key == "K2", ]
  expect_equal(unique(k2$legislation), "IRA"); expect_equal(sum(k2$loan_face_value), 9e9)
  expect_equal(out$scope[out$award_key == "K2" & out$tech == "Hydropower"], "adjacent")
  expect_equal(unique(out$legislation[out$award_key == "K3"]), "IIJA")
  expect_equal(unique(out$legislation[out$award_key == "K4"]), "IRA")
  expect_equal(sum(out$obligations[out$award_key == "K4" & out$tech == "Solar"]), 160)
  mix <- fs_award_mix(out)
  expect_true("TAS:068-2022/2024-0103-000" %in% names(mix) && "FA:068-0103" %in% names(mix))
  expect_true(fs_cells_valid(mix[["TAS:068-2022/2024-0103-000"]]))
})

test_that("AWARD_MIX account lines are split by the awards of the same Treasury account", {
  pmap <- data.frame(map_id = "E", federal_account = "068-0103", pa_regex = ".*", cells = "AWARD_MIX", archetype = "capital_grant", archetype_by_family = "",
                     innovation_stage = "", scope = "in", confidence = "low", ips_records = "", support_override = "", note = "", stringsAsFactors = FALSE)
  mix <- c("TAS:068-2022/2024-0103-000" = "Solar|Deployment:0.8;Batteries|Deployment:0.2", "FA:068-0103" = "Out of scope|All")
  b <- rbind(fst_b(federal_account_symbol = "068-0103", treasury_account_symbol = "068-2022/2024-0103-000", program_activity_name = "UNKNOWN"),
             fst_b(federal_account_symbol = "068-0103", treasury_account_symbol = "068-X-0103-000", program_activity_name = "UNKNOWN"))
  out <- fs_classify_file_b(b, pmap, fst_cfg("object_class_map.csv"), fst_cfg("legislation_rules.csv"), mix)
  expect_equal(sum(out$obligations[out$tech == "Solar"]), 80)
  expect_equal(out$scope[out$tech == "Out of scope"], "out")
  expect_equal(sum(out$obligations), 200)
})

test_that("loan face value comes from the latest transaction and duplicate awards for one loan are superseded", {
  tx <- data.frame(assistance_award_unique_key = c("A", "A", "A", "B", "B"), action_date = c("2023-06-22", "2024-03-28", "2024-12-13", "2024-12-13", "2026-04-10"),
                   modification_number = c("", "0001", "0003", "", "0001"), face_value_of_loan = c("9200", "9200", "9200", "9633", "8081"),
                   original_loan_subsidy_cost = c("56", "56", "56", "65", "65"),
                   transaction_description = c("LOAN A1031 BLUE OVAL SK, LLC", "LOAN A1031", "LOAN A1031", "LOAN A1031", "DEOBLIGATE"),
                   prime_award_base_transaction_description = "LOAN A1031", stringsAsFactors = FALSE)
  t <- fs_loan_terms(tx)
  expect_equal(t$loan_face_value[t$award_key == "B"], 8081); expect_equal(t$loan_face_peak[t$award_key == "B"], 9633)
  expect_equal(t$loan_face_value[t$award_key == "A"], 9200); expect_equal(unique(t$loan_number), "A1031")
  aw <- data.frame(assistance_award_unique_key = c("A", "B"), recipient_name = "BLUEOVAL SK, LLC", award_base_action_date = c("2023-06-22", "2024-12-13"),
                   total_face_value_of_loan = c("27600", "17714"), total_loan_subsidy_cost = c("167", "130"), stringsAsFactors = FALSE)
  out <- fs_apply_loan_terms(aw, t)
  expect_equal(as.numeric(out$total_face_value_of_loan), c(0, 8081))
  expect_equal(out$superseded, c(TRUE, FALSE))
})

test_that("a map row with a DEFC filter takes only that money; the rest falls to the account or agency rows", {
  pm <- fst_cfg("program_map.csv")
  d <- rbind(fst_b(federal_account_symbol = "069-0548", program_activity_name = "HIGHWAY INFRASTRUCTURE PROGRAMS", disaster_emergency_fund_code = "Z"),
             fst_b(federal_account_symbol = "069-0548", program_activity_name = "HIGHWAY INFRASTRUCTURE PROGRAMS", disaster_emergency_fund_code = "Q"))
  m <- fs_match_program(d, pm)
  expect_equal(m$map$ips_records[m$index[1]], "US-NEVI-CFI")
  expect_equal(m$map$federal_account[m$index[2]], "069-*")
})

test_that("Treasury credit accounts and HUD's retrofit fund are IRA; normal multi-year money elsewhere is base", {
  rules <- fst_cfg("legislation_rules.csv")
  d <- rbind(fst_b(federal_account_symbol = "020-0963"), fst_b(federal_account_symbol = "020-0962"), fst_b(federal_account_symbol = "086-0482"),
             fst_b(federal_account_symbol = "086-0302", beginning_period_of_availability = "2022", ending_period_of_availability = "2025"),
             fst_b(federal_account_symbol = "069-8107", beginning_period_of_availability = "2022", ending_period_of_availability = "2024"),
             fst_b(federal_account_symbol = "047-4542", beginning_period_of_availability = "2022", ending_period_of_availability = "2026"))
  expect_equal(fs_tag_legislation(d, rules), c("IRA", "CHIPS", "IRA", "Base", "Base", "IRA"))
})

test_that("IIJA agency totals split by the agency's IIJA obligation mix; agencies outside the pull stay unmapped", {
  cl <- data.frame(federal_account_symbol = c("089-0321", "089-0321", "089-0240"), legislation = c("IIJA", "IIJA", "Base"),
                   counts_as_support = TRUE, obligations = c(30, 10, 99), tech = c("Solar", "Wind", "Out of scope"), stage = "Deployment",
                   archetype = "capital_grant", scope = c("in", "in", "out"), stringsAsFactors = FALSE)
  defc <- data.frame(code = c("089", "096"), description = c("DOE", "Corps"), total_budgetary_resources = c(100, 50), obligation = 0, outlay = 0)
  out <- fs_allocate_defc_totals(defc, cl)
  expect_equal(out$budget_authority[out$code == "089"], c(75, 25))
  expect_equal(out$scope[out$code == "096"], "unmapped")
  expect_equal(sum(out$budget_authority), 150)
})

test_that("File C rows split an IIJA account line by the IIJA money each award draws from it", {
  ar <- fst_cfg("award_rules.csv")
  fc <- data.frame(treasury_account_symbol = "069-X-2812-000", federal_account_symbol = "069-2812",
                   disaster_emergency_fund_code = c("Z", "Z", "Z", "Q", "Z"), transaction_obligated_amount = c("60", "30", "10", "500", "-5"),
                   cfda_number = c("20.526", "20.526", "20.525", "20.526", "20.526"),
                   cfda_title = c("BUSES AND BUS FACILITIES", "BUSES AND BUS FACILITIES", "STATE OF GOOD REPAIR GRANTS PROGRAM", "BUSES AND BUS FACILITIES", "BUSES AND BUS FACILITIES"),
                   recipient_name = "CITY", prime_award_base_transaction_description = c("40 BATTERY ELECTRIC BUSES AND CHARGERS", "REPLACE 12 CNG BUSES",
                                                                                          "TRACK REHABILITATION", "ELECTRIC BUSES", "COMPRESSED NATURAL GAS BUSES"),
                   stringsAsFactors = FALSE)
  mix <- fs_award_financial_mix(fc, ar)
  p <- fs_parse_cells(mix[["IIJA-TAS:069-X-2812-000"]])
  # IIJA rows only: EV 60, CNG 30 - 5 deobligated, state of good repair 10 (out); the DEFC Q row is left out.
  expect_equal(p$share[p$tech == "Electric Vehicles"], 60 / 95, tolerance = 1e-5)
  expect_equal(p$share[p$tech == "Transport (non-EV)"], 25 / 95, tolerance = 1e-5)
  expect_equal(p$share[p$tech == "Out of scope"], 10 / 95, tolerance = 1e-5)
  pa <- fs_parse_cells(mix[["TAS:069-X-2812-000"]])   # all money: the DEFC Q electric-bus row counts here
  expect_equal(pa$share[pa$tech == "Electric Vehicles"], 560 / 595, tolerance = 1e-5)
  pmap <- data.frame(map_id = "F", federal_account = "069-2812", pa_regex = ".*", cells = "AWARD_MIX", archetype = "capital_grant", archetype_by_family = "",
                     innovation_stage = "", scope = "in", confidence = "medium", ips_records = "", support_override = "", note = "", stringsAsFactors = FALSE)
  b <- fst_b(federal_account_symbol = "069-2812", treasury_account_symbol = "069-X-2812-000", program_activity_name = "IIJA ACT, 2021", disaster_emergency_fund_code = "Z")
  out <- fs_classify_file_b(b, pmap, fst_cfg("object_class_map.csv"), fst_cfg("legislation_rules.csv"), c(mix, "TAS:069-X-2812-000" = "Out of scope|All"))
  expect_equal(sum(out$obligations[out$tech == "Electric Vehicles"]), 60 / 95 * 100, tolerance = 1e-4)   # IIJA key beats the TAS key
  # With fiscal years, a line takes its own year's mix: FY2025 money here is all electric, FY2026 all CNG.
  fc$fiscal_year <- c(2025, 2026, 2026, 2025, 2026)
  mix2 <- fs_award_financial_mix(fc, ar)
  expect_equal(mix2[["FY2025:IIJA-TAS:069-X-2812-000"]], "Electric Vehicles|Deployment:1")
  out2 <- fs_classify_file_b(b, pmap, fst_cfg("object_class_map.csv"), fst_cfg("legislation_rules.csv"), mix2)
  expect_equal(sum(out2$obligations[out2$tech == "Electric Vehicles"]), 100)
})
