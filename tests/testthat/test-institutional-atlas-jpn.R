# Japanese Industrial Policy Institutional Atlas (country layer v0.3): config, JPY ledger columns, wording, real dataset.

ia_repo <- normalizePath(test_path("..", ".."), winslash = "/", mustWork = TRUE)
source(file.path(ia_repo, "scripts", "utils", "institutional_atlas_io.R"), local = FALSE)
ia_source_engine(ia_repo)
jpn_cfg <- file.path(ia_repo, "config", "institutional_atlas", "jpn")

test_that("Japanese taxonomy files are exact copies of the shared ones", {
  for (f in c("sectors.csv", "technologies.csv")) {
    a <- ia_read_csv(file.path(jpn_cfg, f)); u <- ia_read_csv(file.path(ia_repo, "config", "institutional_atlas", f))
    expect_identical(a, u, info = f)
  }
})

test_that("Japanese vocabulary carries a complete country block", {
  v <- yaml::read_yaml(file.path(jpn_cfg, "vocab.yml"))
  cty <- ia_country(v)
  expect_equal(cty$iso3, "JPN"); expect_equal(cty$currency, "JPY"); expect_equal(cty$currency_symbol, "\u00a5")
  bm <- ia_benchmarks(v)
  expect_equal(nrow(bm), 10); expect_false(anyNA(bm)); expect_true(all(grepl("^JPN-", bm$program_id)))
  expect_true(v$as_of %in% v$snapshot_dates)
  expect_true(v$baseline_congress > 0)
  txt <- paste(unlist(lapply(c(cty$l10n, cty$l10n_ui), function(r) r$to)), collapse = " ")
  expect_false(grepl("Commonwealth|Australia|Parliament|Senate", txt))
  u <- yaml::read_yaml(file.path(ia_repo, "config", "institutional_atlas", "vocab.yml"))
  extra <- c("associational_research", "paid_in_capital", "paid_in_to_funds", "guarantee_ceiling")   # Japan-only additions
  for (k in c("coverage_bases", "roles", "financial_forms", "evidence_classes", "evidence_themes", "verification_statuses",
              "ips_review_verdicts", "financial_position_measures", "international_functions", "geographic_scopes"))
    expect_setequal(setdiff(names(v[[k]]) %||% unlist(v[[k]]), extra), names(u[[k]]) %||% unlist(u[[k]]))
})

test_that("ordinals and JPY ledger columns are handled", {
  expect_equal(ia_ordinal(c(1, 2, 3, 11, 13, 21, 48, 119, 221, 222, 223)),
               c("1st", "2nd", "3rd", "11th", "13th", "21st", "48th", "119th", "221st", "222nd", "223rd"))
  ledger <- data.frame(record_id = c("a", "b", "c"), source = "research", year = c("2024", "2024", "2025"),
    policy_id = c("JPN-X", "JPN-X", "JPN-Y"), instrument = c("grant", "loan", "production_payment"),
    tech = c("Batteries", "Batteries", "Green Hydrogen"), stage = c("Components", "Refining", "Refining"),
    face_value_jpy = c("1000", "5000", "70"), subsidy_jpy = c("1000", "50", "70"), subsidy_known = "TRUE",
    status = "awarded", ratio_basis = "test", stringsAsFactors = FALSE)
  keys <- data.frame(program_id = c("P1", "P2"), key_type = "ips", key = c("JPN-X", "JPN-Y"), stringsAsFactors = FALSE)
  f <- ia_fiscal_ledger(ledger, keys)
  got <- stats::setNames(f$amount, paste(f$program_id, f$fiscal_measure))
  expect_equal(unname(got[c("P1 obligated", "P1 loan_principal", "P1 loan_subsidy_cost", "P2 obligated")]), c(1000, 5000, 50, 70))
  expect_equal(ia_amt(list(amount_jpy = 5e12)), 5e12)
  ov <- data.frame(record_id = c("a", "c"), program_id = c("P2", "P1"), fiscal_measure = c("", "authorized"), stringsAsFactors = FALSE)
  g <- ia_fiscal_ledger(ledger, rbind(keys, data.frame(program_id = c("P1", "P2"), key_type = "ips", key = c("P1", "P2"))),
                        overrides = ov, label = "jpn_subsidy_ledger")
  got <- stats::setNames(g$amount, paste(g$program_id, g$fiscal_measure))
  expect_equal(unname(got[c("P2 obligated", "P1 authorized", "P1 loan_principal")]), c(1000, 70, 5000))
  expect_true(all(startsWith(g$source, "jpn_subsidy_ledger:")))
})

test_that("the real Japanese Atlas dataset compiles without validation errors", {
  skip_if_not(file.exists(file.path(ia_repo, "data", "institutional_atlas", "jpn", "institutions.yml")), "Japanese Atlas data not built")
  withr::local_envvar(OPSI_IA_COUNTRY = "jpn", OPSI_IA_DATA = NA, OPSI_IA_LEDGER = file.path(tempdir(), "no-ledger.csv"))
  inp <- ia_read_inputs(ia_repo)
  expect_equal(ia_country(inp$vocab)$iso3, "JPN")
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

  # formal jurisdiction comes from the House Rules links only, not from every Act an allocated institution touches
  lay <- ia_congress_layers(comp); lay <- lay[lay$layer == "formal_jurisdiction", ]
  formal <- unique(unlist(Map(paste, lay$committee_id, strsplit(lay$authority_ids, "; ", fixed = TRUE))))
  ac <- comp$xw$authority_committee
  expect_setequal(formal, unique(paste(ac$committee_id, ac$authority_id)[ac$jurisdiction_basis %in% c("formal_rule", "rule_interpretation")]))

  # an institution with two delivery roles on a program (JBIC: financier and allocator) counts the money once
  obs <- data.frame(program_id = "JPN-JBIC-NEXI-ENERGY-EXPORTS", tech = "Wind", stage = "Deployment", sector_id = NA_character_, node_id = NA_character_,
                    basis = "observed_use", source_id = "x", source_location = "test (loan_principal)", observed_amount = 100, observed_measure = "loan_principal",
                    stringsAsFactors = FALSE)
  vw <- ia_build_views(comp, comp$fiscal %||% data.frame(), obs)$institution_x_sector_x_observed
  expect_equal(unique(vw$observed_amount[vw$institution_id == "jp_jbic"]), 100)
})

test_that("financial positions keep staff counts and US-dollar amounts out of the yen format", {
  inst <- list(list(institution_id = "x", name = "X", financial_position = list(
    list(measure = "staffing", amount_jpy = 15952), list(measure = "outstanding_commitments", amount_usd = 100.8e9),
    list(measure = "available_funding", amount_jpy = 8582.7e9), list(measure = "annual_appropriation", amount_jpy = 70e9))))
  fp <- ia_financial_positions(inst)
  old <- options(ia.currency_symbol = "\u00a5"); on.exit(options(old))
  expect_equal(ia_fmt_position(fp), c("15,952 staff", "US$100.80bn", "\u00a58.58tn", "\u00a570.00bn"))
  us <- ia_financial_positions(list(list(institution_id = "u", name = "U", financial_position = list(list(measure = "available_funding", amount_usd = 5e9)))))
  expect_false("unit" %in% names(us))
})

test_that("a Diet-approved budget counts as in force without an Act number", {
  expect_true("budget_approved" %in% IA_ENACTED_STATUSES)
})
