# Australian Industrial Policy Institutional Atlas (country layer v0.3): config, ledger adapter, wording, real dataset.

ia_repo <- normalizePath(test_path("..", ".."), winslash = "/", mustWork = TRUE)
source(file.path(ia_repo, "scripts", "utils", "institutional_atlas_io.R"), local = FALSE)
ia_source_engine(ia_repo)
aus_cfg <- file.path(ia_repo, "config", "institutional_atlas", "aus")

test_that("Australian taxonomy files are exact copies of the shared ones", {
  for (f in c("sectors.csv", "technologies.csv")) {
    a <- ia_read_csv(file.path(aus_cfg, f)); u <- ia_read_csv(file.path(ia_repo, "config", "institutional_atlas", f))
    expect_identical(a, u, info = f)
  }
})

test_that("Australian vocabulary carries a complete country block", {
  v <- yaml::read_yaml(file.path(aus_cfg, "vocab.yml"))
  cty <- ia_country(v)
  expect_equal(cty$iso3, "AUS"); expect_equal(cty$currency, "AUD"); expect_equal(cty$currency_symbol, "A$")
  expect_false(ia_is_us(v)); expect_true(ia_is_us(list()))
  bm <- ia_benchmarks(v)
  expect_equal(nrow(bm), 10); expect_false(anyNA(bm)); expect_true(all(grepl("^AUS-", bm$program_id)))
  expect_true(all(vapply(cty$l10n, function(r) is.character(r$from) && is.character(r$to), logical(1))))
  expect_true(v$as_of %in% v$snapshot_dates)
  # the shared vocabularies the engine relies on are unchanged
  u <- yaml::read_yaml(file.path(ia_repo, "config", "institutional_atlas", "vocab.yml"))
  for (k in c("coverage_bases", "roles", "financial_forms", "evidence_classes", "evidence_themes", "verification_statuses",
              "ips_review_verdicts", "financial_position_measures", "international_functions", "geographic_scopes"))
    expect_setequal(names(v[[k]]) %||% unlist(v[[k]]), names(u[[k]]) %||% unlist(u[[k]]))
  expect_true(all(u$fiscal_measures %in% v$fiscal_measures))
})

test_that("country paths switch folders and leave the US default untouched", {
  withr::local_envvar(OPSI_IA_DATA = NA, OPSI_IA_OUT = NA, OPSI_IA_LEDGER = NA)
  us <- ia_paths(ia_repo, "usa"); au <- ia_paths(ia_repo, "aus")
  expect_equal(basename(us$data), "institutional_atlas"); expect_equal(basename(au$data), "aus")
  expect_equal(basename(au$out), "aus"); expect_equal(basename(au$config), "aus")
  expect_equal(basename(au$ips_us), "aus"); expect_equal(basename(us$ips_us), "us_pilot")
  expect_match(au$ledger, "aus_subsidy_records\\.csv$")
  withr::local_envvar(OPSI_IA_COUNTRY = NA); expect_equal(ia_country_code(), "usa")
})

test_that("the ledger adapter attributes linked awards by instrument and never guesses a program", {
  ledger <- data.frame(
    record_id = c("a", "b", "c", "d", "e"), source = c("grant", "financing", "financing", "grant", "contract"),
    year = c("2023", "2024", "2024", "2024", "2025"),
    policy_id = c("AUS-X", "AUS-X", "AUS-Y", "", "AUS-Y"), instrument = c("grant", "loan", "equity", "grant", "production_payment_paid"),
    tech = c("Solar", "Batteries", "Batteries", "Solar", "Batteries"), stage = c("Components", "Refining", "Refining", "Deployment", "Deployment"),
    face_value_aud = c("100", "1000", "50", "999", "7"), subsidy_aud = c("100", "30", "0", "999", "7"),
    subsidy_known = "TRUE", status = "awarded", ratio_basis = "test", stringsAsFactors = FALSE)
  keys <- data.frame(program_id = c("P1", "P2"), key_type = "ips", key = c("AUS-X", "AUS-Y"), stringsAsFactors = FALSE)
  f <- ia_fiscal_ledger(ledger, keys)
  got <- stats::setNames(f$amount, paste(f$program_id, f$fiscal_measure))
  expect_equal(unname(got["P1 obligated"]), 100)
  expect_equal(unname(got["P1 loan_principal"]), 1000)
  expect_equal(unname(got["P1 loan_subsidy_cost"]), 30)
  expect_equal(unname(got["P2 equity_exposure"]), 50)
  expect_equal(unname(got["P2 outlaid"]), 7)
  expect_false(any(f$amount == 999))                      # unlinked award (no policy_id) is not attributed
  obs <- ia_observed_cells(cbind(f, account_id = NA, legislation = NA, shared = FALSE), ia_country(yaml::read_yaml(file.path(aus_cfg, "vocab.yml"))))
  expect_true(all(obs$source_id == "neis_aus_subsidy_ledger"))
  expect_true("P2" %in% obs$program_id)                    # equity and paid production payments count as observed use
})

test_that("country wording applies to Australia and is a no-op for the US", {
  v <- yaml::read_yaml(file.path(aus_cfg, "vocab.yml"))
  expect_equal(ia_l10n("Congressional jurisdictions by sector", list()), "Congressional jurisdictions by sector")
  expect_equal(ia_l10n("Congressional jurisdictions by sector", v), "Parliamentary committees by sector")
  expect_equal(ia_fmt_money(2.5e9, "A$"), "A$2.50bn")
  tpl <- paste(readLines(file.path(ia_repo, "scripts", "utils", "atlas_explorer_template.html"), warn = FALSE), collapse = "\n")
  expect_match(tpl, "l10nNode", fixed = TRUE); expect_false(grepl("119th Congress", tpl, fixed = TRUE))
})

test_that("the real Australian Atlas dataset compiles without validation errors", {
  skip_if_not(file.exists(file.path(ia_repo, "data", "institutional_atlas", "aus", "institutions.yml")), "Australian Atlas data not built")
  withr::local_envvar(OPSI_IA_COUNTRY = "aus", OPSI_IA_DATA = NA, OPSI_IA_LEDGER = file.path(tempdir(), "no-ledger.csv"))
  inp <- ia_read_inputs(ia_repo)
  expect_equal(ia_country(inp$vocab)$iso3, "AUS")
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
  expect_true(all(comp$registries$programs$program_id %in% c(vapply(inp$ips_records, function(r) r$policy_id, ""),
                                                             comp$registries$programs$program_id[comp$registries$programs$program_origin == "atlas"])))
})
