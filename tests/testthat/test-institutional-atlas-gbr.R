# UK Industrial Policy Institutional Atlas: config, amounts in pounds, committee labels, real dataset.

ia_repo <- normalizePath(test_path("..", ".."), winslash = "/", mustWork = TRUE)
source(file.path(ia_repo, "scripts", "utils", "institutional_atlas_io.R"), local = FALSE)
ia_source_engine(ia_repo)
gbr_cfg <- function(f, c = "gbr") file.path(ia_repo, "config", "institutional_atlas", c, f)

test_that("UK config is complete and shares the EU taxonomies and lists", {
  eu <- yaml::read_yaml(gbr_cfg("vocab.yml", "eu"))
  v <- yaml::read_yaml(gbr_cfg("vocab.yml")); cty <- ia_country(v)
  for (f in c("technologies.csv", "sectors.csv")) expect_identical(ia_read_csv(gbr_cfg(f)), ia_read_csv(gbr_cfg(f, "eu")), info = f)
  expect_equal(cty$iso3, "GBR"); expect_equal(cty$currency, "GBP"); expect_equal(cty$currency_symbol, "\u00a3")
  expect_equal(v$baseline_congress, 59); expect_true(v$as_of %in% v$snapshot_dates)
  bm <- ia_benchmarks(v)
  expect_equal(nrow(bm), 10); expect_false(anyNA(bm)); expect_true(all(grepl("^UK-", bm$program_id)))
  txt <- paste(c(unlist(lapply(c(cty$l10n, cty$l10n_ui), function(r) r$to)), unlist(cty$handbook)), collapse = " ")
  expect_false(grepl("Australia|Japan|\\bDiet\\b|Korea|Congress|European Parliament|Bundes|Germany|France", txt))
  for (k in c("coverage_bases", "roles", "financial_forms", "evidence_classes", "evidence_themes", "verification_statuses", "fiscal_measures",
              "ips_review_verdicts", "financial_position_measures", "international_functions", "geographic_scopes"))
    expect_setequal(names(v[[k]]) %||% unlist(v[[k]]), names(eu[[k]]) %||% unlist(eu[[k]]))
})

test_that("committee chart labels tell the two Houses apart and use the short names", {
  C <- data.frame(committee_id = c("a", "b", "c"), parent_id = NA_character_, committee_kind = NA_character_,
                  name = c("Science and Technology Committee (Commons)", "Science and Technology Committee (Lords)", "Joint Committee on the National Security Strategy"),
                  chamber = c("House of Commons", "House of Lords", "Joint"), stringsAsFactors = FALSE)
  comp <- list(registries = list(committees = C), country = ia_country(yaml::read_yaml(gbr_cfg("vocab.yml"))))
  expect_equal(ia_committee_labels(comp, C$committee_id), c("Science and Technology (HC)", "Science and Technology (HL)", "National Security Strategy (J)"))
})

test_that("pound amounts are read from the ledger, records and positions", {
  ledger <- data.frame(record_id = c("a", "b"), source = "research", year = c("2024", "2025"), policy_id = c("UK-X", "UK-X"),
    instrument = c("grant", "guarantee"), tech = "Batteries", stage = "Assembly", face_value_gbp = c("1000", "5000"),
    subsidy_gbp = c("50", "0"), subsidy_known = "TRUE", status = "awarded", ratio_basis = "test", stringsAsFactors = FALSE)
  f <- ia_fiscal_ledger(ledger, data.frame(program_id = "P1", key_type = "ips", key = "UK-X", stringsAsFactors = FALSE))
  got <- stats::setNames(f$amount, f$fiscal_measure)
  expect_equal(unname(got[c("obligated", "guarantee_exposure")]), c(1000, 5000))   # grants at full value
  expect_equal(ia_amt(list(amount_gbp = 2e9, amount_usd = 1)), 2e9)
  fp <- ia_financial_positions(list(list(institution_id = "x", name = "X", financial_position = list(list(measure = "paid_in_capital", amount_gbp = 2e9)))))
  old <- options(ia.currency_symbol = "\u00a3"); on.exit(options(old))
  expect_equal(ia_fmt_position(fp), "\u00a32.00bn")
})

test_that("the real UK dataset compiles without validation errors", {
  ev <- ia_read_evidence_index(ia_repo)
  withr::local_envvar(OPSI_IA_COUNTRY = "gbr", OPSI_IA_DATA = NA, OPSI_IA_LEDGER = file.path(tempdir(), "no-ledger.csv"))
  inp <- ia_read_inputs(ia_repo)
  expect_true(all(grepl("^UK-", vapply(inp$ips_records, function(r) r$policy_id, ""))))
  comp <- ia_compile(inp)
  comp$registry_funding <- ia_registry_funding(inp$programs, comp$xw$program_appropriations)
  refs <- list(as_of = inp$vocab$as_of, committees_api = NULL, bill_status = NULL,
               evidence_ids = unique(c(ev$findings$finding_id, ev$studies$study_id, ev$cases$policy_case_id, ev$institutional_cases$case_id)),
               node_ids = ia_compact_node_ids(inp$compacts))
  iss <- ia_validate(comp, inp, refs); errs <- iss[iss$severity == "error", ]
  expect_equal(nrow(errs), 0, info = paste(utils::head(paste(errs$check, errs$record_id, errs$message), 10), collapse = "\n"))
  bm <- ia_benchmarks(inp$vocab)
  expect_true(all(bm$authority_id %in% comp$registries$authorities$authority_id)); expect_true(all(bm$program_id %in% comp$registries$programs$program_id))
  expect_true(all(c("House of Commons", "House of Lords", "Joint") %in% comp$registries$committees$chamber))
  ap <- comp$xw$program_appropriations   # Supply belongs to the House of Commons; one row per amount
  expect_true(all(ap$house_subcommittee_id == "uk_hc_supply")); expect_true(all(is.na(ap$senate_subcommittee_id) | ap$senate_subcommittee_id == ""))
  expect_false(any(duplicated(ap[c("program_id", "account_id", "fiscal_year", "fiscal_measure", "amount", "note")])))
  expect_true(any(comp$registry_funding$amount > 0, na.rm = TRUE))   # amount_gbp is read
  expect_false("researcher_verified" %in% unlist(lapply(inp$programs, function(p) p$provenance$verification_status)))
  expect_null(comp$xw$eu_program_link)   # not a member state
})
