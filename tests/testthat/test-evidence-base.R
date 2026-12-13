# NEIS Industrial Policy Evidence Base: validation, synthesis, export-gate, reproducibility and benchmark tests.

eb_repo <- normalizePath(test_path("..", ".."), winslash = "/", mustWork = TRUE)
source(file.path(eb_repo, "scripts", "utils", "evidence_base_io.R"), local = FALSE)
eb_source_engine(eb_repo)
eb_v <- eb_read_vocab(eb_repo)

# A minimal valid study record; tests mutate copies of it.
eb_fixture <- function(id = "doe2020test", n_find = 1) {
  list(
    study = list(study_id = id, title = paste("A test study", id), authors = list("Doe, J"), year = 2020,
                 journal_or_publisher = "Test Journal", doi = paste0("10.1234/", id), url = "https://example.org",
                 publication_status = "journal_article", peer_review_status = "peer_reviewed",
                 summary = "Summary.", research_designs = list("difference_in_differences"),
                 primary_design = "difference_in_differences", pillars = list("tools"), countries = list("USA"),
                 technologies = list("manufacturing_general"), full_text_availability = "open_access",
                 sources_consulted = list("https://example.org"), review_status = "draft_extraction",
                 extraction = list(extracted_by = "ai_agent", extraction_date = "2026-12-09")),
    quality = list(assessed_by = "ai_provisional",
                   dimensions = setNames(lapply(names(eb_v$quality_dimensions), function(k) list(rating = "moderate", note = "x")),
                                         names(eb_v$quality_dimensions)),
                   bias_risks = setNames(lapply(names(eb_v$bias_risks), function(k) list(level = "unclear", note = "x")),
                                         names(eb_v$bias_risks)),
                   us_applicability = list(rating = "moderate", note = "x")),
    policy_cases = list(list(policy_case_id = paste0(id, "-pc1"), program = "P", instrument_ids = list("capital_grant"),
                             barriers = list("high_upfront_capital"), rationales = list("none_identified"),
                             country = "USA", geographic_scale = "national", technologies = list("manufacturing_general"),
                             supply_chain_nodes = list("cross_stage"), technical_maturity = "mature_competition",
                             commercial_maturity = "mature_competition", industrial_maturity = "mature_competition")),
    findings = lapply(seq_len(n_find), function(k) list(
      finding_id = paste0(id, "-f", k), policy_case_id = paste0(id, "-pc1"), research_question = "q", pillar = "tools",
      outcome_id = "capital_expenditure", effect_sign = "increase", assessment = "favourable",
      causal_designation = "causal_quasi_experimental", principal_result = paste("Result", k), source_location = "Table 2",
      relevance = "high", verification_status = "draft_extraction")),
    effect_estimates = list(list(estimate_id = paste0(id, "-e1"), finding_id = paste0(id, "-f1"), outcome_measure = "capex",
                                 treatment_measure = "grant", estimate = 0.1, unit = "log points",
                                 estimate_type = "observed_causal", ci_lower = 0.05, ci_upper = 0.15, ci_level = 0.95,
                                 significance = "p_lt_0.01", source_location = "Table 2, col 1",
                                 verification_status = "draft_extraction"))
  )
}
eb_errs <- function(recs, cur = list()) {
  t <- eb_compile(recs)
  i <- eb_validate_all(t, eb_v, cur)
  i[i$severity == "error", ]
}

test_that("a well-formed record validates cleanly", {
  expect_equal(nrow(eb_errs(list(eb_fixture()))), 0)
})

test_that("referential integrity: dangling policy case and finding ids are errors", {
  r <- eb_fixture(); r$findings[[1]]$policy_case_id <- "doe2020test-pc9"
  expect_true("referential_integrity" %in% eb_errs(list(r))$check)
  r <- eb_fixture(); r$effect_estimates[[1]]$finding_id <- "doe2020test-f9"
  expect_true("referential_integrity" %in% eb_errs(list(r))$check)
})

test_that("duplicate studies, findings and publication versions are caught", {
  expect_true("duplicate_study" %in% eb_errs(list(eb_fixture(), eb_fixture()))$check)
  a <- eb_fixture("doe2020test"); b <- eb_fixture("doe2018test"); b$study$doi <- "10.9999/wp"
  b$study$title <- a$study$title
  expect_true("publication_version_duplication" %in% eb_errs(list(a, b))$check)
  a <- eb_fixture("doe2020test"); b <- eb_fixture("doe2018working"); b$study$doi <- NULL
  b$study$title <- "Different"; b$study$url <- "https://wp.example.org/x"
  a$study$related_versions <- list(list(label = "WP", url = "https://wp.example.org/x", relation = "earlier_working_paper"))
  expect_true("publication_version_duplication" %in% eb_errs(list(a, b))$check)
  r <- eb_fixture(n_find = 2); r$findings[[2]]$principal_result <- r$findings[[1]]$principal_result
  i <- eb_validate_all(eb_compile(list(r)), eb_v)
  expect_true(any(i$check == "duplicate_record" & i$table == "findings"))
})

test_that("missing provenance and source locations are errors for estimates", {
  r <- eb_fixture(); r$study$doi <- NULL; r$study$url <- NULL
  expect_true("missing_provenance" %in% eb_errs(list(r))$check)
  r <- eb_fixture(); r$effect_estimates[[1]]$source_location <- NULL
  expect_true("missing_source_location" %in% eb_errs(list(r))$check)
})

test_that("invalid identifiers are rejected", {
  r <- eb_fixture(); r$findings[[1]]$finding_id <- "finding-1"
  r$effect_estimates[[1]]$finding_id <- "finding-1"
  expect_true("invalid_identifier" %in% eb_errs(list(r))$check)
  r <- eb_fixture(); r$study$doi <- "https://doi.org/10.1/x"
  expect_true("invalid_identifier" %in% eb_errs(list(r))$check)
})

test_that("units and confidence intervals are checked", {
  r <- eb_fixture(); r$effect_estimates[[1]]$unit <- NULL
  expect_true("inconsistent_units" %in% eb_errs(list(r))$check)
  r <- eb_fixture(); r$effect_estimates[[1]]$normalized_estimate <- 2
  expect_true("inconsistent_units" %in% eb_errs(list(r))$check)
  r <- eb_fixture(); r$effect_estimates[[1]]$ci_lower <- 0.2
  expect_true("invalid_confidence_interval" %in% eb_errs(list(r))$check)
  r <- eb_fixture(); r$effect_estimates[[1]]$ci_upper <- NULL
  expect_true("invalid_confidence_interval" %in% eb_errs(list(r))$check)
  r <- eb_fixture(); r$effect_estimates[[1]]$ci_level <- 95
  expect_true("invalid_confidence_interval" %in% eb_errs(list(r))$check)
})

test_that("contradictory classifications are errors", {
  r <- eb_fixture(); r$study$research_designs <- list("theoretical"); r$study$primary_design <- "theoretical"
  expect_true("contradictory_classification" %in% eb_errs(list(r))$check)
  r <- eb_fixture(); r$findings[[1]]$effect_sign <- "no_detectable_effect"
  expect_true("contradictory_classification" %in% eb_errs(list(r))$check)
  r <- eb_fixture(); r$effect_estimates[[1]]$estimate_type <- "calibrated_simulation"
  expect_true("contradictory_classification" %in% eb_errs(list(r))$check)
})

test_that("taxonomy values must come from the vocabularies", {
  r <- eb_fixture(); r$policy_cases[[1]]$instrument_ids <- list("magic_subsidy")
  expect_true("taxonomy" %in% eb_errs(list(r))$check)
  r <- eb_fixture(); r$findings[[1]]$outcome_id <- "happiness"
  expect_true("taxonomy" %in% eb_errs(list(r))$check)
})

test_that("crosswalks resolve to the IPS ontology", {
  ips <- eb_read_ips_ids(eb_repo)
  i <- eb_validate_crosswalks(eb_v, ips$instruments, ips$constraints)
  expect_equal(nrow(i), 0, info = paste(i$id, i$message, collapse = "; "))
  v2 <- eb_v; v2$instruments$ips_instrument_id[1] <- "not_an_archetype"
  expect_gt(nrow(eb_validate_crosswalks(v2, ips$instruments, ips$constraints)), 0)
  expect_true(all(eb_v$maturity_phases$ips_maturity_id[!is.na(eb_v$maturity_phases$ips_maturity_id)] %in%
                    eb_read_csv(file.path(eb_repo, "config", "industrial_policy", "maturity_stages.csv"))$maturity_id))
})

test_that("human-only statuses need a named human", {
  r <- eb_fixture(); r$findings[[1]]$verification_status <- "researcher_verified"
  r$findings[[1]]$verified_by <- "ai_second_pass"
  expect_true("unverified_human_status" %in% eb_errs(list(r))$check)
  r$findings[[1]]$verified_by <- "A. Researcher"
  expect_false("unverified_human_status" %in% eb_errs(list(r))$check)
})

param <- function(...) {
  base <- list(parameter_id = "P-test", mechanism = "m", central_estimate = 0.1, lower_bound = 0.05, upper_bound = 0.2,
               original_units = "u", model_units = "u", source_estimate_ids = "doe2020test-e1",
               calibration_status = "observed_estimate", human_approval_status = "approved", approved_by = "A. Researcher")
  eb_flatten_records(list(modifyList(base, list(...))))
}

test_that("unverified quantitative parameters cannot be approved or exported", {
  t <- eb_compile(list(eb_fixture()))
  i <- eb_validate_parameters(param(), t, eb_v)
  expect_true("unverified_quantitative_parameter" %in% i$check)
  pam <- eb_pam_export(param(), t, eb_v)
  expect_length(pam$model_ready, 0)
  expect_equal(pam$parameters_table$export_status, "blocked_unverified_sources")
  expect_null(pam$blocked[[1]]$central_estimate)
  r <- eb_fixture()
  r$findings[[1]]$verification_status <- "approved_for_model_calibration"; r$findings[[1]]$verified_by <- "A. Researcher"
  r$effect_estimates[[1]]$verification_status <- "approved_for_model_calibration"
  r$effect_estimates[[1]]$verified_by <- "A. Researcher"
  t2 <- eb_compile(list(r))
  expect_equal(nrow(eb_validate_parameters(param(), t2, eb_v)), 0)
  pam2 <- eb_pam_export(param(), t2, eb_v)
  expect_length(pam2$model_ready, 1)
  expect_equal(pam2$model_ready[[1]]$central_estimate, 0.1)
  expect_equal(eb_pam_export(param(human_approval_status = "not_reviewed"), t2, eb_v)$parameters_table$export_status,
               "blocked_pending_review")
})

test_that("data gaps cannot carry invented values", {
  t <- eb_compile(list(eb_fixture()))
  i <- eb_validate_parameters(param(calibration_status = "data_gap", human_approval_status = "not_reviewed"), t, eb_v)
  expect_true("unsupported_model_export" %in% i$check)
  ok <- param(calibration_status = "data_gap", central_estimate = NA, lower_bound = NA, upper_bound = NA,
              source_estimate_ids = NA, human_approval_status = "not_reviewed")
  expect_equal(eb_pam_export(ok, t, eb_v)$parameters_table$export_status, "data_gap")
})

test_that("aggregation surfaces contradictions and does not count reviews as evidence", {
  mk <- function(study, a, cls) data.frame(study_id = study, finding_id = paste0(study, a), assessment = a,
                                           evidence_class = cls, stringsAsFactors = FALSE)
  expect_equal(eb_categorize(rbind(mk("s1", "favourable", "causal"), mk("s2", "null", "causal"))), "mixed")
  expect_equal(eb_categorize(rbind(mk("s1", "favourable", "causal"), mk("s2", "favourable", "causal"))), "supported")
  expect_equal(eb_categorize(rbind(mk("s1", "favourable", "causal"), mk("s2", "favourable", "synthesis"))), "conditional")
  expect_equal(eb_categorize(mk("s1", "favourable", "theory")), "theoretical_only")
  expect_equal(eb_categorize(rbind(mk("s1", "adverse", "causal"), mk("s2", "adverse", "associational"))), "adverse")
  expect_equal(eb_categorize(mk("s1", "favourable", "associational")), "conditional")
  expect_equal(eb_categorize(mk("s1", "favourable", "causal")[0, ]), "evidence_gap")
})

test_that("unverified-below-threshold findings are excluded from synthesis", {
  r <- eb_fixture(); r$findings[[1]]$verification_status <- "screened"
  expect_equal(nrow(eb_eligible_findings(eb_compile(list(r)), eb_v)), 0)
})

# ---- The committed corpus -------------------------------------------------------------------------------------------

eb_corpus <- local({
  st <- eb_read_studies(eb_repo)
  if (!length(st$records)) NULL else list(t = eb_compile(st$records, st$files),
                                          cur = lapply(eb_read_curated(eb_repo), eb_flatten_records))
})

test_that("the committed corpus validates with no errors", {
  skip_if(is.null(eb_corpus), "no study records")
  ips <- eb_read_ips_ids(eb_repo)
  i <- eb_validate_all(eb_corpus$t, eb_v, eb_corpus$cur, ips$instruments, ips$constraints)
  err <- i[i$severity == "error", ]
  expect_equal(nrow(err), 0, info = paste(utils::head(paste(err$id, err$message), 20), collapse = "\n"))
})

test_that("the corpus includes adverse, null and mixed findings and no AI-set human statuses", {
  skip_if(is.null(eb_corpus), "no study records")
  f <- eb_corpus$t$findings
  expect_true(all(c("adverse", "null", "mixed") %in% f$assessment))
  expect_false(any(f$verification_status %in% eb_v$human_only_statuses & eb_is_ai(f$verified_by)))
})

test_that("compilation and synthesis are reproducible", {
  skip_if(is.null(eb_corpus), "no study records")
  st <- eb_read_studies(eb_repo)
  t2 <- eb_compile(st$records, st$files)
  expect_identical(t2, eb_corpus$t)
  s1 <- eb_synthesize(eb_corpus$t, eb_v, eb_corpus$cur); s2 <- eb_synthesize(t2, eb_v, eb_corpus$cur)
  expect_identical(s1$evidence_map, s2$evidence_map)
})

test_that("no parameter in the registry is exported with a value unless approved", {
  skip_if(is.null(eb_corpus) || is.null(eb_corpus$cur$parameter_registry), "no parameter registry")
  pam <- eb_pam_export(eb_corpus$cur$parameter_registry, eb_corpus$t, eb_v)
  ready <- pam$parameters_table$export_status == "model_ready"
  expect_true(all(eb_corpus$cur$parameter_registry$human_approval_status[ready] == "approved"))
  expect_true(all(vapply(pam$blocked, function(b) is.null(b$central_estimate), logical(1))))
})

# Benchmark extractions: values checked against the original publications (fixture records who checked and where).
test_that("benchmark extractions match the checked values", {
  bm_path <- test_path("fixtures", "evidence_base_benchmarks.csv")
  skip_if(is.null(eb_corpus) || !file.exists(bm_path), "no benchmarks")
  bm <- eb_read_csv(bm_path)
  e <- eb_corpus$t$effect_estimates
  for (k in seq_len(nrow(bm))) {
    row <- e[e$estimate_id == bm$estimate_id[k], ]
    expect_equal(nrow(row), 1, info = bm$estimate_id[k])
    expect_equal(row$estimate, bm$estimate[k], tolerance = 1e-9, info = bm$estimate_id[k])
    expect_equal(row$unit, bm$unit[k], info = bm$estimate_id[k])
    expect_equal(row$estimate_type, bm$estimate_type[k], info = bm$estimate_id[k])
  }
})

test_that("discovery helpers deduplicate and detect versions", {
  st <- data.frame(study_id = "doe2020test", doi = "10.1234/x", title = "Some causal effects of an industrial policy",
                   year = "2019", stringsAsFactors = FALSE)
  cand <- data.frame(query_id = "Q", title = c("Some Causal Effects of an Industrial Policy", "Some causal effects of an industrial policy: evidence",
                                               "Unrelated paper"),
                     doi = c("10.1234/x", "10.5555/wp", "10.1/z"), year = c("2019", "2016", "2020"),
                     abstract = c("subsidy", "subsidy", "clinical patients"), stringsAsFactors = FALSE)
  d <- eb_dedupe_candidates(cand, st)
  expect_equal(d$corpus_match[1], "doe2020test")
  expect_equal(d$possible_version_of[2], "doe2020test")
  s <- eb_screen_candidates(d, list(screening = list(include_any = c("subsid"), exclude_any = c("patients"), min_year = 1990)))
  expect_equal(s$screen_decision, c("already_in_corpus", "screened_in", "screened_out"))
})

test_that("pre-signed download URLs are stripped of their credentials", {
  u <- "https://bucket.s3.amazonaws.com/a.pdf?X-Amz-Algorithm=AWS4-HMAC-SHA256&X-Amz-Credential=AKIAEXAMPLE"
  expect_equal(eb_strip_signed_url(u), "https://bucket.s3.amazonaws.com/a.pdf")
  expect_equal(eb_strip_signed_url("https://example.org/p.pdf?id=3"), "https://example.org/p.pdf?id=3")
  expect_true(is.na(eb_strip_signed_url(NA_character_)))
})

test_that("review ledgers are built, validated and applied without touching the source records", {
  t <- eb_compile(list(eb_fixture()))
  cur <- list(claim_registry = eb_flatten_records(list(list(claim_id = "C01", statement = "s", confidence = "low",
                                                            review_status = "ai_provisional", history = "h"))),
              parameter_registry = param(human_approval_status = "not_reviewed", approved_by = NA))
  sh <- eb_review_sheets(t, cur, eb_v)
  expect_setequal(names(sh), c("Estimates", "Findings", "Claims", "Parameters", "Lists"))
  expect_equal(sh$Estimates$priority, 1L)
  sh$Estimates$decision <- "corrected"; sh$Estimates$corrected_estimate <- "0.12"
  sh$Estimates$approve_for_model <- "yes"; sh$Estimates$reviewer <- "A. Researcher"
  sh$Estimates$review_date <- "2026-12-11"
  sh$Findings$decision <- "rejected"; sh$Findings$reviewer <- "A. Researcher"; sh$Findings$review_date <- "2026-12-11"
  sh$Claims$decision <- "disagree"; sh$Claims$proposed_confidence <- "very_low"
  sh$Claims$reviewer <- "A. Researcher"; sh$Claims$review_date <- "2026-12-11"
  led <- eb_review_ledger(sh)
  expect_equal(nrow(eb_validate_ledger(led, t, cur, eb_v)), 0)
  a <- eb_apply_reviews(t, cur, led)
  expect_equal(a$tables$effect_estimates$estimate, 0.12)
  expect_equal(a$tables$effect_estimates$verification_status, "approved_for_model_calibration")
  expect_equal(a$tables$findings$verification_status, "screened")
  expect_equal(nrow(eb_eligible_findings(a$tables, eb_v)), 0)
  expect_equal(a$curated$claim_registry$confidence, "very_low")
  expect_equal(a$curated$claim_registry$review_status, "researcher_reviewed")
  expect_equal(t$effect_estimates$estimate, 0.1)  # the compiled AI record is unchanged
  expect_true(all(c("estimate", "verification_status") %in% a$log$field))
  bad <- led; bad$reviewer <- "ai_second_pass"
  expect_true(any(eb_validate_ledger(bad, t, cur, eb_v)$severity == "error"))
  bad <- led; bad$record_id[1] <- "nope2020x-e9"
  expect_true(any(eb_validate_ledger(bad, t, cur, eb_v)$severity == "error"))
})

test_that("package findings never decide an instrument category, and the review queue ranks and imports", {
  r <- eb_fixture()
  r$policy_cases[[1]]$instrument_ids <- list("capital_grant", "workforce_development")
  t <- eb_compile(list(r))
  links <- eb_finding_links(t, eb_v)
  expect_true(all(links$attribution == "package"))
  m <- eb_evidence_map(links)
  expect_true(all(m$category == "package_evidence_only"))
  r$policy_cases[[1]]$primary_instrument <- "capital_grant"
  r$findings[[1]]$instrument_attribution <- "primary"
  t2 <- eb_compile(list(r))
  m2 <- eb_evidence_map(eb_finding_links(t2, eb_v))
  expect_equal(m2$category[m2$eb_instrument_id == "capital_grant"], "conditional")
  expect_equal(m2$category[m2$eb_instrument_id == "workforce_development"], "package_evidence_only")
  r$findings[[1]]$instrument_attribution <- "primary"; r$policy_cases[[1]]$primary_instrument <- NULL
  expect_true(any(eb_validate_all(eb_compile(list(r)), eb_v)$check == "contradictory_classification"))
  q <- eb_review_queue(t2, list(parameter_registry = param(human_approval_status = "not_reviewed")), eb_v,
                       cited_ids = "doe2020test-f1")
  expect_true(nrow(q) >= 1 && q$record_type[1] == "estimate")
  q$decision[1] <- "verified"; q$approve_for_model[1] <- "yes"; q$reviewer <- "A. Researcher"; q$review_date <- "2026-12-12"
  led <- eb_review_ledger(list(Queue = q[1, ]))
  expect_equal(nrow(eb_validate_ledger(led, t2, list(), eb_v)), 0)
  expect_equal(eb_apply_reviews(t2, list(), led)$tables$effect_estimates$verification_status,
               "approved_for_model_calibration")
})
