# US Industrial Policy Institutional Atlas: engine tests on a fixture, plus integrity tests on the real dataset.

ia_repo <- normalizePath(test_path("..", ".."), winslash = "/", mustWork = TRUE)
source(file.path(ia_repo, "scripts", "utils", "institutional_atlas_io.R"), local = FALSE)
ia_source_engine(ia_repo)
ia_fixture <- file.path(ia_repo, "tests", "testthat", "fixtures", "institutional_atlas")

ia_fixture_inputs <- function() {
  withr::local_envvar(OPSI_IA_DATA = ia_fixture, OPSI_FS_OUT_DIR = file.path(tempdir(), "no-fedspend"))
  ia_read_inputs(ia_repo)
}
ia_build <- function(inp) {
  comp <- ia_compile(inp)
  comp$registry_funding <- ia_registry_funding(inp$programs, comp$xw$program_appropriations)
  comp
}
ia_refs <- function(inp, ...) {
  utils::modifyList(list(as_of = "2026-12-13", committees_api = NULL, bill_status = NULL,
                         evidence_ids = c("gao2025doe-f1"), node_ids = ia_compact_node_ids(inp$compacts)), list(...))
}
ia_checks <- function(iss) unique(iss$check[iss$severity == "error"])

test_that("fixture compiles and validates with no errors beyond missing benchmarks", {
  inp <- ia_fixture_inputs()
  comp <- ia_build(inp)
  expect_equal(nrow(comp$registries$institutions), 5)
  expect_true(all(c("prov_source_ids", "verification_status") %in% names(comp$registries$programs)))
  iss <- ia_validate(comp, inp, ia_refs(inp))
  expect_setequal(ia_checks(iss), "benchmarks")
})

test_that("large dollar amounts survive YAML parsing (no integer overflow)", {
  inp <- ia_fixture_inputs()
  f <- inp$programs[[1]]$funding[[1]]$amount_usd
  expect_equal(f, 30600000000)
})

test_that("IPS mappings are kept for comparison and never counted as coverage (v0.2)", {
  inp <- ia_fixture_inputs()
  comp <- ia_build(inp)
  expect_false(any(comp$program_sector_all$basis %in% "ips_mapping"))
  ips <- comp$ips_sector_rows
  expect_gt(nrow(ips), 0)
  expect_true(all(ips$program_id == "US-IRC-45X"))
  expect_true(all(ips$ips_policy_id %in% c("US-45X-BATT", "US-45X-SOLAR")))
  cmp <- ia_ips_comparison(comp)
  expect_true(all(cmp$comparison == "no_independent_evidence"))
  expect_true(all(cmp$verdict == "not_reviewed"))
  # an independent formal-eligibility row on the same cell makes the IPS mapping "independently supported"
  inp$xw$program_sector_node <- rbind(inp$xw$program_sector_node, transform(inp$xw$program_sector_node[1, ], program_id = "US-IRC-45X",
    tech = cmp$tech[1], stage = cmp$stage[1], sector_id = NA, node_id = NA, basis = "formal_eligibility", coverage_type = "explicit_node"))
  cmp2 <- ia_ips_comparison(ia_build(inp))
  expect_equal(cmp2$comparison[1], "independently_supported")
})

test_that("v0.2 rules: snapshots, financial positions, dates and blanket mapping are validated", {
  inp <- ia_fixture_inputs()
  inp$programs[[1]]$snapshots <- list(list(date = "2021-01-01", status = "not_yet_in_force", change = "not_yet_in_force"),
                                      list(date = "2023-05-05", status = "active", change = "grew"))
  inp$institutions[[3]]$financial_position <- list(list(measure = "loan_principal_total", amount_usd = 1, as_of = "2026-09-30"),
                                                   list(measure = "statutory_ceiling", amount_usd = 1e9))
  inp$xw$program_sector_node$valid_from <- c("2027-01-01", NA); inp$xw$program_sector_node$valid_to <- c("2026-01-01", NA)
  iss <- ia_validate(ia_build(inp), inp, ia_refs(inp))
  e <- iss[iss$severity == "error", ]
  expect_true(any(e$field == "snapshots.date") && any(e$field == "snapshots.change"))
  expect_true(any(e$field == "financial_position.measure") && any(e$check == "missing_provenance" & e$field == "financial_position"))
  expect_true(any(e$check == "inconsistent_dates" & e$record_type == "program_sector_node"))
})

test_that("v0.2 tables compute on the fixture", {
  inp <- ia_fixture_inputs()
  comp <- ia_build(inp)
  t <- ia_v02_tables(comp, inp, comp$xw$legislation_committee)
  expect_true(all(c("ips_comparison", "coverage_before_after", "congress_function_layers") %in% names(t)))
  expect_true("Tax incentives" %in% t$congress_function_layers$policy_function)
  expect_equal(nrow(t$coverage_before_after), nrow(comp$sectors))
})

test_that("expired authority recorded as active is an error", {
  inp <- ia_fixture_inputs()
  inp$authorities[[1]]$expiration$date <- "2025-09-30"
  inp$authorities[[1]]$legal_status <- "in_force"
  iss <- ia_validate(ia_build(inp), inp, ia_refs(inp))
  expect_true("expired_recorded_active" %in% ia_checks(iss))
})

test_that("proposed legislation classified as enacted is an error", {
  inp <- ia_fixture_inputs()
  inp$legislation[[1]]$public_law <- NULL
  iss <- ia_validate(ia_build(inp), inp, ia_refs(inp))
  expect_true("proposed_as_enacted" %in% ia_checks(iss))
  inp <- ia_fixture_inputs()
  inp$legislation[[1]]$legislative_status <- "introduced"
  iss <- ia_validate(ia_build(inp), inp, ia_refs(inp))
  expect_true("proposed_as_enacted" %in% ia_checks(iss))
  bs <- data.frame(legislation_id = "hr5376-117", public_law = "", stringsAsFactors = FALSE)
  inp <- ia_fixture_inputs()
  iss <- ia_validate(ia_build(inp), inp, ia_refs(inp, bill_status = bs))
  expect_true("proposed_as_enacted" %in% ia_checks(iss))
})

test_that("authorization vs appropriation confusion is caught", {
  inp <- ia_fixture_inputs()
  inp$provisions[[2]]$fiscal_measure <- "authorized"
  iss <- ia_validate(ia_build(inp), inp, ia_refs(inp))
  expect_true("authorization_vs_appropriation" %in% ia_checks(iss))
  inp <- ia_fixture_inputs()
  inp$xw$program_appropriations <- data.frame(program_id = "US-DOE-LPO-1706", account_id = "089-0208", fiscal_year = "2024",
    legislation_id = "hr5376-117", fiscal_measure = "authorized", amount_usd = "1", funding_type = "discretionary",
    house_subcommittee_id = NA, senate_subcommittee_id = NA, availability = NA, note = NA, source_id = "fx_statute",
    source_location = "x", effective_date = NA, date_accessed = NA, geography = NA, verification_status = "ai_extracted",
    limitations = NA, stringsAsFactors = FALSE)
  iss <- ia_validate(ia_build(inp), inp, ia_refs(inp))
  expect_true("authorization_vs_appropriation" %in% ia_checks(iss))
})

test_that("loan subsidy above principal and exposure from account lines are errors", {
  inp <- ia_fixture_inputs()
  inp$programs[[2]]$funding <- list(list(fiscal_measure = "loan_principal", amount_usd = 100),
                                    list(fiscal_measure = "loan_subsidy_cost", amount_usd = 500))
  iss <- ia_validate(ia_build(inp), inp, ia_refs(inp))
  expect_true("loan_principal_vs_subsidy" %in% ia_checks(iss))
  comp <- ia_build(ia_fixture_inputs())
  fis <- data.frame(program_id = "US-DOE-LPO-1706", fiscal_year = "2024", tech = "Batteries", stage = "Refining",
                    account_id = "089-0208", legislation = "IRA", fiscal_measure = "loan_principal", amount_usd = 1e9,
                    source = "federal_spending:file_b_lines", shared = FALSE, basis = "account_line", stringsAsFactors = FALSE)
  inp <- ia_fixture_inputs()
  iss <- ia_validate(comp, inp, ia_refs(inp, fiscal = fis))
  expect_true("loan_principal_vs_subsidy" %in% ia_checks(iss))
})

test_that("invalid taxonomy ids, roles and referential breaks are errors", {
  inp <- ia_fixture_inputs()
  inp$xw$program_instrument$instrument_id[1] <- "not_an_instrument"
  inp$xw$institution_program_role$role[1] <- "boss"
  inp$xw$program_sector_node$stage[1] <- "Midstream"
  inp$xw$program_authority$authority_id[1] <- "no_such_authority"
  iss <- ia_validate(ia_build(inp), inp, ia_refs(inp))
  expect_true(all(c("referential_integrity", "invalid_vocabulary") %in% ia_checks(iss)))
  inp <- ia_fixture_inputs()
  inp$xw$institution_program_role$role[inp$xw$institution_program_role$actor_id == "gao"] <- "administrator"
  iss <- ia_validate(ia_build(inp), inp, ia_refs(inp))
  expect_true("inconsistent_roles" %in% ia_checks(iss))
  inp <- ia_fixture_inputs()
  inp$xw$institution_program_role$actor_type[inp$xw$institution_program_role$actor_id == "treasury"] <- "institution"
  inp$xw$institution_program_role$role[inp$xw$institution_program_role$actor_id == "treasury"] <- "authorizer"
  iss <- ia_validate(ia_build(inp), inp, ia_refs(inp))
  expect_true("inconsistent_roles" %in% ia_checks(iss))
})

test_that("duplicates, missing provenance and missing citations are errors", {
  inp <- ia_fixture_inputs()
  inp$institutions[[6]] <- inp$institutions[[1]]
  inp$authorities[[1]]$usc_citation <- NULL
  inp$programs[[1]]$provenance$sources <- list()
  iss <- ia_validate(ia_build(inp), inp, ia_refs(inp))
  expect_true(all(c("duplicates", "missing_legal_citation", "missing_provenance") %in% ia_checks(iss)))
})

test_that("unsupported sector coverage and invalid congressional mappings are caught", {
  inp <- ia_fixture_inputs()
  inp$xw$program_sector_node$basis[1] <- NA
  inp$xw$authority_committee$rule_citation[1] <- NA
  iss <- ia_validate(ia_build(inp), inp, ia_refs(inp))
  expect_true(all(c("unsupported_sector_coverage", "invalid_congressional_mapping") %in% ia_checks(iss)))
})

test_that("non-enacted bill provisions cannot establish in-force authority", {
  inp <- ia_fixture_inputs()
  inp$legislation[[1]]$legislative_status <- "introduced"
  inp$legislation[[1]]$public_law <- NULL
  iss <- ia_validate(ia_build(inp), inp, ia_refs(inp))
  expect_true(any(iss$record_type == "provision_authority" & iss$check == "proposed_as_enacted"))
})

test_that("fiscal attribution flags shared lines and never sources exposure from accounts", {
  comp <- ia_build(ia_fixture_inputs())
  comp$registries$programs$fedspend_map_ids[comp$registries$programs$program_id == "US-DOE-LPO-1706"] <- "PM9999"
  fb <- data.frame(fiscal_year = c("2024", "2024"), federal_account_symbol = "089-0208", map_id = c("PM9999", "PM0001"),
                   ips_records = c("US-45X-BATT", NA), obligations = c("100", "50"), outlays = c("10", "5"),
                   tech = "Batteries", stage = "Refining", legislation = "IRA", stringsAsFactors = FALSE)
  fis <- ia_program_fiscal(comp, list(file_b = fb, awards = NULL, tax = NULL))
  expect_true(all(fis$fiscal_measure %in% c("obligated", "outlaid")))
  shared <- fis[fis$fiscal_measure == "obligated" & fis$shared, ]
  expect_setequal(shared$program_id, c("US-DOE-LPO-1706", "US-IRC-45X"))
  expect_equal(sum(fis$amount_usd[fis$fiscal_measure == "obligated" & !fis$shared]), 0)
  tx <- data.frame(edition = c("FY2026", "FY2027", "FY2027"), table = "revenue_loss", fiscal_year = c("2024", "2025", "2026"),
                   first_year = c("TRUE", "TRUE", "FALSE"), provision = "45X", amount = c("1", "2", "3"),
                   tech = "Batteries", stage = "Components", stringsAsFactors = FALSE)
  fis <- ia_program_fiscal(comp, list(file_b = NULL, awards = NULL, tax = tx))
  expect_equal(sort(fis$amount_usd), c(1, 2, 3))
  expect_true(all(fis$fiscal_measure == "tax_expenditure_revenue_loss"))
})

test_that("views are reproducible and every cell carries program ids", {
  comp <- ia_build(ia_fixture_inputs())
  obs <- ia_observed_cells(ia_program_fiscal(comp, list()))
  v1 <- ia_build_views(comp, ia_program_fiscal(comp, list()), obs)
  v2 <- ia_build_views(ia_build(ia_fixture_inputs()), ia_program_fiscal(comp, list()), obs)
  expect_identical(ia_views_fingerprint(v1), ia_views_fingerprint(v2))
  expect_true(all(!is.na(v1$institution_x_instrument$program_ids)))
  expect_true("statutory_permission" %in% v1$authority_x_instrument$basis)
  expect_true(all(c("ssfi00", "hswm00") %in% v1$committee_x_instrument$committee_id))
})

test_that("query presets run and profiles/exports render", {
  inp <- ia_fixture_inputs()
  comp <- ia_build(inp)
  for (q in names(IA_QUERY_PRESETS)) expect_s3_class(ia_query_preset(q, comp, NULL, data.frame()), "data.frame")
  expect_equal(ia_query_preset("authorized_not_funded", comp)$program_id, "US-FX-AUTH-ONLY")
  intl <- ia_query_preset("international_investment", comp)
  expect_true("exim" %in% intl$institution_id)
  views <- ia_build_views(comp, ia_program_fiscal(comp, list()), ia_observed_cells(ia_program_fiscal(comp, list())))
  md <- ia_institution_profile("doe_lpo", comp, views, ia_program_fiscal(comp, list()), NULL)
  expect_match(md, "Legal authorities")
  comp$pam_crosswalk <- list()
  pam <- ia_pam_export(comp, data.frame(), "2026-12-13")
  expect_equal(pam$schema, IA_PAM_SCHEMA)
  p <- pam$programs[[which(vapply(pam$programs, `[[`, "", "program_id") == "US-IRC-45X")]]
  expect_equal(p$existing_statutory_authority, "yes")
  expect_equal(p$appropriation_status, "tax_expenditure_no_appropriation_required")
  expect_null(p$feasibility_score)
})

test_that("technologies.csv mirrors the IPS US contexts", {
  tech <- ia_read_csv(file.path(ia_repo, "config", "institutional_atlas", "technologies.csv"))
  ctx <- ia_read_csv(file.path(ia_repo, "data", "reference", "industrial_policy", "us_pilot", "contexts.csv"))
  expect_setequal(tech$tech, unique(ctx$tech))
  sec <- ia_read_csv(file.path(ia_repo, "config", "institutional_atlas", "sectors.csv"))
  st <- unlist(strsplit(stats::na.omit(sec$stages), ";"))
  expect_true(all(st %in% SUPPLY_CHAIN_STAGES))
  expect_true(all(unlist(strsplit(stats::na.omit(sec$techs), ";")) %in% tech$tech))
})

test_that("the real Atlas dataset compiles without validation errors", {
  skip_if_not(file.exists(file.path(ia_repo, "data", "institutional_atlas", "institutions.yml")), "Atlas data not built")
  withr::local_envvar(OPSI_FS_OUT_DIR = file.path(tempdir(), "no-fedspend"))
  inp <- ia_read_inputs(ia_repo)
  comp <- ia_build(inp)
  ev <- ia_read_evidence_index(ia_repo)
  refs <- list(as_of = inp$vocab$as_of, committees_api = inp$congress$committees_api, bill_status = inp$congress$bills,
               evidence_ids = unique(c(ev$findings$finding_id, ev$studies$study_id, ev$cases$policy_case_id, ev$institutional_cases$case_id)),
               node_ids = ia_compact_node_ids(inp$compacts))
  iss <- ia_validate(comp, inp, refs)
  errs <- iss[iss$severity == "error", ]
  expect_equal(nrow(errs), 0, info = paste(utils::head(paste(errs$check, errs$record_id, errs$message), 10), collapse = "\n"))
  expect_true(all(IA_BENCHMARKS$authority_id %in% comp$registries$authorities$authority_id))
  expect_true(all(IA_BENCHMARKS$program_id %in% comp$registries$programs$program_id))
})

test_that("registry funding counts a line once when both programs.yml and the crosswalk record it", {
  inp <- ia_fixture_inputs()
  xa <- data.frame(program_id = "US-DOE-LPO-1706", account_id = "089-0208", fiscal_year = "2022", legislation_id = "hr5376-117",
                   fiscal_measure = "appropriated", amount_usd = "5000000000", funding_type = "mandatory", house_subcommittee_id = NA,
                   senate_subcommittee_id = NA, availability = NA, note = NA, source_id = "fx_statute", source_location = "s.50141",
                   effective_date = NA, date_accessed = NA, geography = NA, verification_status = "source_checked", limitations = NA,
                   stringsAsFactors = FALSE)
  f <- ia_registry_funding(inp$programs, xa)
  ap <- f[f$program_id == "US-DOE-LPO-1706" & f$fiscal_measure == "appropriated", ]
  expect_equal(sum(ap$amount_usd), 5e9)
  expect_equal(sum(f$amount_usd[f$program_id == "US-DOE-LPO-1706" & f$fiscal_measure == "loan_authority"]), 2.5e11)
})

test_that("sectors without a stage list match every stage of their technologies", {
  sec <- data.frame(sector_id = c("hydrogen", "grid"), techs = c("Green Hydrogen", "Electric Grid"), stages = c(NA, "Components"),
                    stringsAsFactors = FALSE)
  expect_equal(ia_cell_sectors("Green Hydrogen", "Deployment", sec), "hydrogen")
  expect_equal(ia_cell_sectors("Electric Grid", "Components", sec), "grid")
  expect_length(ia_cell_sectors("Electric Grid", "Deployment", sec), 0)
})
