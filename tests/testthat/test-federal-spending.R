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

test_that("legislation tags follow DEFC first, then IRA accounts, else base", {
  rules <- fst_cfg("legislation_rules.csv")
  d <- rbind(fst_b(disaster_emergency_fund_code = "Z"), fst_b(disaster_emergency_fund_code = "1"), fst_b(disaster_emergency_fund_code = "8"),
             fst_b(beginning_period_of_availability = "2022", ending_period_of_availability = "2031"),
             fst_b(beginning_period_of_availability = "2024", ending_period_of_availability = "2025"), fst_b())
  expect_equal(fs_tag_legislation(d, rules), c("IIJA", "IIJA", "CHIPS", "IRA", "Base", "Base"))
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
  for (f in c("program_map.csv", "legislation_provisions.csv", "tax_expenditure_map.csv")) {
    x <- fst_cfg(f)
    expect_true(all(vapply(x$cells, fs_cells_valid, logical(1))), info = f)
    expect_true(all(x$archetype %in% c(inst, extra)), info = paste(f, paste(setdiff(x$archetype, c(inst, extra)), collapse = ",")))
  }
  pm <- fst_cfg("program_map.csv")
  expect_true(all(setdiff(pm$archetype, c("out_of_scope", "unclassified")) %in% gta$archetype))
  expect_true(all(pm$scope %in% c("in", "adjacent", "out")))
  expect_true(all(grepl("^[0-9]{3}-([0-9]{4}|[*])$", pm$federal_account)))
  stages <- c("Extraction", "Refining", "Components", "Assembly", "Deployment", "Recovery", "All")
  st <- unlist(lapply(pm$cells, function(x) fs_parse_cells(x)$stage))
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
