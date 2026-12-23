# EU Industrial Policy Institutional Atlas: config, member state IPS sets, EUR ledger columns, link table, real dataset.

ia_repo <- normalizePath(test_path("..", ".."), winslash = "/", mustWork = TRUE)
source(file.path(ia_repo, "scripts", "utils", "institutional_atlas_io.R"), local = FALSE)
ia_source_engine(ia_repo)
eu_cfg <- file.path(ia_repo, "config", "institutional_atlas", "eu")

test_that("EU taxonomy files match the shared ones apart from the ledger labels joined to sectors", {
  for (f in c("technologies.csv", "sectors.csv")) {
    drop <- function(d) d[setdiff(names(d), c("fedspend_techs", "note"))]   # sectors: the EU joins fewer ledger labels (non-EV transport and energy in general stay out)
    expect_identical(drop(ia_read_csv(file.path(eu_cfg, f))), drop(ia_read_csv(file.path(ia_repo, "config", "institutional_atlas", f))), info = f)
  }
})

test_that("EU vocabulary carries a complete country block", {
  v <- yaml::read_yaml(file.path(eu_cfg, "vocab.yml"))
  cty <- ia_country(v)
  expect_equal(cty$iso3, "EU"); expect_equal(cty$currency, "EUR"); expect_equal(cty$currency_symbol, "\u20ac")
  bm <- ia_benchmarks(v)
  expect_equal(nrow(bm), 10); expect_false(anyNA(bm)); expect_true(all(grepl("^EU-", bm$program_id)))
  expect_true(v$as_of %in% v$snapshot_dates)
  expect_equal(v$baseline_congress, 10)
  txt <- paste(c(unlist(lapply(c(cty$l10n, cty$l10n_ui), function(r) r$to)), unlist(cty$handbook)), collapse = " ")
  expect_false(grepl("Commonwealth|Australia|Senate|Japan|\\bDiet\\b|Korea|National Assembly|Congress", txt))
  u <- yaml::read_yaml(file.path(ia_repo, "config", "institutional_atlas", "jpn", "vocab.yml"))
  for (k in c("coverage_bases", "roles", "financial_forms", "evidence_classes", "evidence_themes", "verification_statuses", "fiscal_measures",
              "ips_review_verdicts", "financial_position_measures", "international_functions", "geographic_scopes"))
    # EU only: money an executive agency manages is neither exposure nor its own budget
    expect_setequal(setdiff(names(v[[k]]) %||% unlist(v[[k]]), "funding_under_management"), names(u[[k]]) %||% unlist(u[[k]]))
})

test_that("euro amounts are read from the ledger, records and positions", {
  ledger <- data.frame(record_id = c("a", "b"), source = "research", year = c("2024", "2025"), policy_id = c("EU-X", "EU-X"),
    instrument = c("grant", "guarantee"), tech = "Batteries", stage = "Assembly", face_value_eur = c("1000", "5000"),
    subsidy_eur = c("1000", "0"), subsidy_known = "TRUE", status = "awarded", ratio_basis = "test", stringsAsFactors = FALSE)
  f <- ia_fiscal_ledger(ledger, data.frame(program_id = "P1", key_type = "ips", key = "EU-X", stringsAsFactors = FALSE))
  got <- stats::setNames(f$amount, f$fiscal_measure)
  expect_equal(unname(got[c("obligated", "guarantee_exposure")]), c(1000, 5000))
  expect_equal(ia_amt(list(amount_eur = 2e12, amount_usd = 1)), 2e12)
  fp <- ia_financial_positions(list(list(institution_id = "x", name = "X", financial_position = list(list(measure = "paid_in_capital", amount_eur = 2e9)))))
  old <- options(ia.currency_symbol = "\u20ac"); on.exit(options(old))
  expect_equal(ia_fmt_position(fp), "\u20ac2.00bn")
})

test_that("the real EU Atlas dataset compiles without validation errors", {
  skip_if_not(file.exists(file.path(ia_repo, "data", "institutional_atlas", "eu", "institutions.yml")), "EU Atlas data not built")
  withr::local_envvar(OPSI_IA_COUNTRY = "eu", OPSI_IA_DATA = NA, OPSI_IA_LEDGER = file.path(tempdir(), "no-ledger.csv"))
  inp <- ia_read_inputs(ia_repo)
  expect_equal(ia_country(inp$vocab)$iso3, "EU")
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
  expect_setequal(unique(comp$registries$committees$chamber), c("European Parliament", "Council of the European Union"))
  ap <- comp$xw$program_appropriations   # both arms of the budgetary authority adopt every budget line
  expect_true(all(ap$house_subcommittee_id == "eu_ep_budg")); expect_true(all(ap$senate_subcommittee_id == "eu_co_budget"))
  prov <- unlist(lapply(inp$programs, function(p) p$provenance$verification_status))
  expect_false("researcher_verified" %in% prov)
})

test_that("EU-level IPS records are merged across the member state sets", {
  m <- function(...) lapply(list(...), function(x) list(tech = x[1], stage = x[2]))
  a <- list(list(policy_id = "EU-X", country = "DEU", mappings = m(c("Wind", "Components"))), list(policy_id = "DEU-Y", mappings = list()))
  b <- list(list(policy_id = "EU-X", country = "FRA", mappings = m(c("Wind", "Components"), c("Solar", "Assembly"))))
  got <- ia_merge_member_ips(list(a, b))
  expect_length(got, 1); expect_equal(got[[1]]$country, "EU")
  expect_equal(vapply(got[[1]]$mappings, function(x) x$tech, ""), c("Wind", "Solar"))
})

test_that("the ledger link table files awards under programs the Atlas minted", {
  ledger <- data.frame(record_id = c("a", "b"), source = "grant", year = "2024", policy_id = c("", NA), instrument = "grant", tech = "Wind", stage = "Components",
    face_value_eur = c("10", "20"), subsidy_eur = c("10", "20"), subsidy_known = "TRUE", status = "binding", ratio_basis = "test", stringsAsFactors = FALSE)
  keys <- data.frame(program_id = "EU-Z", key_type = "ips", key = "EU-Z", stringsAsFactors = FALSE)
  f <- ia_fiscal_ledger(ledger, keys, overrides = data.frame(record_id = "a", program_id = "EU-NEW", fiscal_measure = NA_character_, stringsAsFactors = FALSE))
  expect_equal(f$program_id, "EU-NEW"); expect_equal(f$amount, 10)
})

test_that("audit reports outside the Evidence Base are read as findings and need an audit source", {
  row <- function(ref, src) data.frame(program_id = "EU-X", evidence_ref_type = "audit_report", evidence_ref = ref, evidence_class = "descriptive_audit", theme = "program_implementation",
    note = "The auditors report a delay.", source_id = src, source_location = "para. 1", verification_status = "source_checked", stringsAsFactors = FALSE)
  src <- data.frame(source_id = c("eca", "web"), title = c("Special report 1/2026", "Web page"), source_type = c("audit_evaluation", "other"), stringsAsFactors = FALSE)
  f <- ia_audit_findings(list(program_evidence = rbind(row("eca-sr-2026-01-f1", "eca"), row("eca-sr-2026-01-f2", "eca")), institution_evidence = row("eca-sr-2026-01-f1", "eca")), src)
  expect_equal(f$finding_id, c("eca-sr-2026-01-f1", "eca-sr-2026-01-f2"))
  expect_equal(unique(f$study_label), "Special report 1/2026"); expect_equal(unique(f$study_id), "eca-sr-2026-01")
  expect_null(ia_audit_findings(list(program_evidence = row("x", "eca")[0, ], institution_evidence = NULL), src))
  b <- ia_evidence_block(transform(row("eca-sr-2026-01-f1", "eca"), note = "Member state finding (Germany): a result."), NULL)
  expect_match(b, "[member state finding: Germany]", fixed = TRUE)
})

test_that("proposals are left out of sector counts only where the country asks for it", {
  comp <- list(country = list(separate_proposals = TRUE),
    registries = list(programs = data.frame(program_id = c("A", "B"), name = c("Law", "Fund (proposal)"), implementation_status = c("active", "proposed"))),
    program_sector_all = data.frame(program_id = c("A", "B", "B"), stage = "All"), xw = list(program_instrument = data.frame(program_id = c("A", "B"), instrument_id = "i")))
  out <- ia_without_proposals(comp)
  expect_equal(out$program_sector_all$program_id, "A")
  expect_equal(nrow(out$program_sector_with_proposals), 3)
  expect_equal(out$proposal_names, "Fund")
  comp$country <- list()
  expect_identical(ia_without_proposals(comp), comp)
})

test_that("evidence notes replace the finding text only for the declared references", {
  xw <- list(program_evidence = data.frame(evidence_ref = c("eca1-f1", "INST-1", "other-f1"),
      note = c("European Court of Auditors: the auditors report X.", "Member state finding (Germany): curated institutional case.", "note")),
    institution_evidence = data.frame(evidence_ref = character(), note = character()))
  f <- data.frame(finding_id = c("eca1-f1", "other-f1"), principal_result = c("X.", "Y."))
  expect_equal(ia_findings_from_notes(f, xw, list(evidence_note_pattern = "^(eca|INST)"))$principal_result, c("European Court of Auditors: the auditors report X.", "Y."))
  expect_identical(ia_findings_from_notes(f, xw, list()), f)
  expect_equal(unname(ia_evidence_note_text(xw, list(evidence_note_pattern = "^INST"))), "Curated institutional case.")
})

test_that("structured amounts read as text and ledger reductions are netted on request", {
  x <- '[{"fiscal_year":"2026","fiscal_measure":"appropriated","amount_eur":2500000000,"note":"Section I."}]'
  op <- options(ia.currency_symbol = "\u20ac"); on.exit(options(op))
  expect_equal(ia_amount_lines(x), "2026: \u20ac2.50bn appropriated. Section I")
  expect_equal(ia_amount_lines("plain text"), "plain text")
  fis <- data.frame(program_id = "P", tech = "Wind", stage = "Deployment", fiscal_measure = "obligated", amount = c(100, -40), source = "eu_subsidy_ledger:x")
  cty <- list(iso3 = "EU", name = "European Union", fiscal_source_id = "s")
  expect_equal(ia_observed_cells(fis, cty)$observed_amount, 100)
  expect_equal(ia_observed_cells(fis, c(cty, net_ledger_adjustments = TRUE))$observed_amount, 60)
})
