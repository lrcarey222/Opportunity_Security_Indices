# Korean Industrial Policy Institutional Atlas: config, KRW ledger columns, single-chamber wording, real dataset.

ia_repo <- normalizePath(test_path("..", ".."), winslash = "/", mustWork = TRUE)
source(file.path(ia_repo, "scripts", "utils", "institutional_atlas_io.R"), local = FALSE)
ia_source_engine(ia_repo)
kor_cfg <- file.path(ia_repo, "config", "institutional_atlas", "kor")

test_that("Korean taxonomy files are exact copies of the shared ones", {
  for (f in c("sectors.csv", "technologies.csv"))
    expect_identical(ia_read_csv(file.path(kor_cfg, f)), ia_read_csv(file.path(ia_repo, "config", "institutional_atlas", f)), info = f)
})

test_that("Korean vocabulary carries a complete country block", {
  v <- yaml::read_yaml(file.path(kor_cfg, "vocab.yml"))
  cty <- ia_country(v)
  expect_equal(cty$iso3, "KOR"); expect_equal(cty$currency, "KRW"); expect_equal(cty$currency_symbol, "\u20a9")
  bm <- ia_benchmarks(v)
  expect_equal(nrow(bm), 10); expect_false(anyNA(bm)); expect_true(all(grepl("^KOR-", bm$program_id)))
  expect_true(v$as_of %in% v$snapshot_dates)
  expect_equal(v$baseline_congress, 22)
  txt <- paste(c(unlist(lapply(c(cty$l10n, cty$l10n_ui), function(r) r$to)), unlist(cty$handbook)), collapse = " ")
  expect_false(grepl("Commonwealth|Australia|Parliament|Senate|Japan|\\bDiet\\b|JOGMEC|NEDO", txt))
  u <- yaml::read_yaml(file.path(ia_repo, "config", "institutional_atlas", "jpn", "vocab.yml"))
  for (k in c("coverage_bases", "roles", "financial_forms", "evidence_classes", "evidence_themes", "verification_statuses", "fiscal_measures",
              "ips_review_verdicts", "financial_position_measures", "international_functions", "geographic_scopes"))
    expect_setequal(names(v[[k]]) %||% unlist(v[[k]]), names(u[[k]]) %||% unlist(u[[k]]))
})

test_that("won amounts are read from the ledger, records and positions", {
  ledger <- data.frame(record_id = c("a", "b"), source = "research", year = c("2024", "2025"), policy_id = c("KOR-X", "KOR-X"),
    instrument = c("grant", "guarantee"), tech = "Batteries", stage = "Assembly", face_value_krw = c("1000", "5000"),
    subsidy_krw = c("1000", "0"), subsidy_known = "TRUE", status = "awarded", ratio_basis = "test", stringsAsFactors = FALSE)
  f <- ia_fiscal_ledger(ledger, data.frame(program_id = "P1", key_type = "ips", key = "KOR-X", stringsAsFactors = FALSE))
  got <- stats::setNames(f$amount, f$fiscal_measure)
  expect_equal(unname(got[c("obligated", "guarantee_exposure")]), c(1000, 5000))
  expect_equal(ia_amt(list(amount_krw = 2e12, amount_usd = 1)), 2e12)
  fp <- ia_financial_positions(list(list(institution_id = "x", name = "X", financial_position = list(list(measure = "paid_in_capital", amount_krw = 2e12)))))
  old <- options(ia.currency_symbol = "\u20a9"); on.exit(options(old))
  expect_equal(ia_fmt_position(fp), "\u20a92.00tn")
})

test_that("the real Korean Atlas dataset compiles without validation errors", {
  skip_if_not(file.exists(file.path(ia_repo, "data", "institutional_atlas", "kor", "institutions.yml")), "Korean Atlas data not built")
  withr::local_envvar(OPSI_IA_COUNTRY = "kor", OPSI_IA_DATA = NA, OPSI_IA_LEDGER = file.path(tempdir(), "no-ledger.csv"))
  inp <- ia_read_inputs(ia_repo)
  expect_equal(ia_country(inp$vocab)$iso3, "KOR")
  comp <- ia_compile(inp)
  comp$registry_funding <- ia_registry_funding(inp$programs, comp$xw$program_appropriations)
  ev <- ia_read_evidence_index(ia_repo)
  refs <- list(as_of = inp$vocab$as_of, committees_api = NULL, bill_status = NULL,
               evidence_ids = unique(c(ev$findings$finding_id, ev$studies$study_id, ev$cases$policy_case_id, ev$institutional_cases$case_id)),
               node_ids = ia_compact_node_ids(inp$compacts))
  iss <- ia_validate(comp, inp, refs)
  errs <- iss[iss$severity == "error", ]
  expect_equal(nrow(errs), 0, info = paste(utils::head(paste(errs$check, errs$record_id, errs$message), 10), collapse = "\n"))
  bm <- ia_benchmarks(inp$vocab)
  expect_true(all(bm$authority_id %in% comp$registries$authorities$authority_id))
  expect_true(all(bm$program_id %in% comp$registries$programs$program_id))
  expect_true(all(comp$registries$committees$chamber == "National Assembly"))
  st <- comp$xw$program_appropriations$senate_subcommittee_id   # one chamber: the second-chamber column stays empty
  expect_true(all(is.na(st) | !nzchar(st)))
  prov <- unlist(lapply(inp$programs, function(p) p$provenance$verification_status))
  expect_false("researcher_verified" %in% prov)
})
