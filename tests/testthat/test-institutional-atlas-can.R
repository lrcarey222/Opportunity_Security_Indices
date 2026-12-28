# Canadian Industrial Policy Institutional Atlas: config, amounts in Canadian dollars, committee labels, real dataset.

ia_repo <- normalizePath(test_path("..", ".."), winslash = "/", mustWork = TRUE)
source(file.path(ia_repo, "scripts", "utils", "institutional_atlas_io.R"), local = FALSE)
ia_source_engine(ia_repo)
can_cfg <- function(f, c = "can") file.path(ia_repo, "config", "institutional_atlas", c, f)

test_that("Canadian config is complete and shares the EU taxonomies and lists", {
  eu <- yaml::read_yaml(can_cfg("vocab.yml", "eu"))
  v <- yaml::read_yaml(can_cfg("vocab.yml")); cty <- ia_country(v)
  for (f in c("technologies.csv", "sectors.csv")) expect_identical(ia_read_csv(can_cfg(f)), ia_read_csv(can_cfg(f, "eu")), info = f)
  expect_equal(cty$iso3, "CAN"); expect_equal(cty$currency, "CAD"); expect_equal(cty$currency_symbol, "C$")
  expect_equal(v$baseline_congress, 45); expect_true(v$as_of %in% v$snapshot_dates)
  bm <- ia_benchmarks(v)
  expect_equal(nrow(bm), 10); expect_false(anyNA(bm)); expect_true(all(grepl("^CAN-", bm$program_id)))
  txt <- paste(c(unlist(lapply(c(cty$l10n, cty$l10n_ui), function(r) r$to)), unlist(cty$handbook)), collapse = " ")
  expect_false(grepl("Australia|Japan|United Kingdom|\\bUK\\b|House of Lords|\\bDiet\\b|Korea|Congress|European Parliament|Bundes|Germany|France", txt))
  for (k in c("coverage_bases", "roles", "financial_forms", "evidence_classes", "evidence_themes", "verification_statuses", "fiscal_measures",
              "ips_review_verdicts", "financial_position_measures", "international_functions", "geographic_scopes"))
    expect_setequal(names(v[[k]]) %||% unlist(v[[k]]), names(eu[[k]]) %||% unlist(eu[[k]]))
})

test_that("committee chart labels are short and show the chamber", {
  C <- data.frame(committee_id = c("a", "b"), parent_id = NA_character_, committee_kind = NA_character_,
                  name = c("Standing Committee on Natural Resources", "Standing Senate Committee on National Finance"),
                  chamber = c("House of Commons", "Senate"), stringsAsFactors = FALSE)
  comp <- list(registries = list(committees = C), country = ia_country(yaml::read_yaml(can_cfg("vocab.yml"))))
  expect_equal(ia_committee_labels(comp, C$committee_id), c("Natural Resources (H)", "National Finance (S)"))
})

test_that("Canadian dollar amounts are read from the ledger, records and positions", {
  ledger <- data.frame(record_id = c("a", "b"), source = "research", year = c("2024", "2025"), policy_id = c("CAN-X", "CAN-X"),
    instrument = c("grant", "guarantee"), tech = "Batteries", stage = "Assembly", face_value_cad = c("1000", "5000"),
    subsidy_cad = c("50", "0"), subsidy_known = "TRUE", status = "awarded", ratio_basis = "test", stringsAsFactors = FALSE)
  f <- ia_fiscal_ledger(ledger, data.frame(program_id = "P1", key_type = "ips", key = "CAN-X", stringsAsFactors = FALSE))
  got <- stats::setNames(f$amount, f$fiscal_measure)
  expect_equal(unname(got[c("obligated", "guarantee_exposure")]), c(1000, 5000))   # grants at full value
  expect_equal(ia_amt(list(amount_cad = 2e9, amount_usd = 1)), 2e9)
  fp <- ia_financial_positions(list(list(institution_id = "x", name = "X", financial_position = list(list(measure = "paid_in_capital", amount_cad = 2e9)))))
  old <- options(ia.currency_symbol = "C$"); on.exit(options(old))
  expect_equal(ia_fmt_position(fp), "C$2.00bn")
})

test_that("the real Canadian dataset compiles without validation errors", {
  ev <- ia_read_evidence_index(ia_repo)
  withr::local_envvar(OPSI_IA_COUNTRY = "can", OPSI_IA_DATA = NA, OPSI_IA_LEDGER = file.path(tempdir(), "no-ledger.csv"))
  inp <- ia_read_inputs(ia_repo)
  expect_true(all(grepl("^CAN-", vapply(inp$ips_records, function(r) r$policy_id, ""))))
  comp <- ia_compile(inp)
  comp$registry_funding <- ia_registry_funding(inp$programs, comp$xw$program_appropriations)
  refs <- list(as_of = inp$vocab$as_of, committees_api = NULL, bill_status = NULL,
               evidence_ids = unique(c(ev$findings$finding_id, ev$studies$study_id, ev$cases$policy_case_id, ev$institutional_cases$case_id)),
               node_ids = ia_compact_node_ids(inp$compacts))
  iss <- ia_validate(comp, inp, refs); errs <- iss[iss$severity == "error", ]
  expect_equal(nrow(errs), 0, info = paste(utils::head(paste(errs$check, errs$record_id, errs$message), 10), collapse = "\n"))
  bm <- ia_benchmarks(inp$vocab)
  expect_true(all(bm$authority_id %in% comp$registries$authorities$authority_id)); expect_true(all(bm$program_id %in% comp$registries$programs$program_id))
  expect_true(all(c("House of Commons", "Senate", "Joint") %in% comp$registries$committees$chamber))
  ap <- comp$xw$program_appropriations   # one row per amount
  expect_true(all(ap$house_subcommittee_id == "ca_hc_supply")); expect_true(all(ap$senate_subcommittee_id == "ca_sen_nffn"))
  expect_false(any(duplicated(ap[c("program_id", "account_id", "fiscal_year", "fiscal_measure", "amount", "note")])))
  expect_true(any(comp$registry_funding$amount > 0, na.rm = TRUE))   # amount_cad is read
  expect_false("researcher_verified" %in% unlist(lapply(inp$programs, function(p) p$provenance$verification_status)))
  # provincial programs have no federal parliamentary role
  prov <- vapply(inp$programs, function(p) if (identical(p$jurisdiction_level, "state")) p$program_id else NA_character_, "")
  ro <- comp$xw$institution_program_role
  expect_false(any(ro$program_id %in% stats::na.omit(prov) & ro$role %in% c("authorizer", "appropriator")))
  expect_null(comp$xw$eu_program_link)   # not a member state
})
