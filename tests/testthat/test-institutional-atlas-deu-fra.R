# German and French Industrial Policy Institutional Atlases: config, national IPS records, links to the EU Atlas, real datasets.

ia_repo <- normalizePath(test_path("..", ".."), winslash = "/", mustWork = TRUE)
source(file.path(ia_repo, "scripts", "utils", "institutional_atlas_io.R"), local = FALSE)
ia_source_engine(ia_repo)
IA_MEMBER <- list(
  deu = list(iso3 = "DEU", prefix = "^DEU-", term = 21, chambers = c("Bundestag", "Bundesrat"), budget = c("de_bt_haushalt", "de_br_finanzen")),
  fra = list(iso3 = "FRA", prefix = "^FRA-", term = 17, chambers = c("National Assembly", "Senate"), budget = c("fr_an_finances", "fr_se_finances")))
member_cfg <- function(c, f) file.path(ia_repo, "config", "institutional_atlas", c, f)

test_that("German and French config is complete and shares the EU taxonomies and lists", {
  eu <- yaml::read_yaml(member_cfg("eu", "vocab.yml"))
  for (c in names(IA_MEMBER)) {
    m <- IA_MEMBER[[c]]; v <- yaml::read_yaml(member_cfg(c, "vocab.yml")); cty <- ia_country(v)
    for (f in c("technologies.csv", "sectors.csv")) expect_identical(ia_read_csv(member_cfg(c, f)), ia_read_csv(member_cfg("eu", f)), info = paste(c, f))
    expect_equal(cty$iso3, m$iso3); expect_equal(cty$currency, "EUR"); expect_equal(cty$currency_symbol, "\u20ac")
    expect_equal(v$baseline_congress, m$term); expect_true(v$as_of %in% v$snapshot_dates)
    bm <- ia_benchmarks(v)
    expect_equal(nrow(bm), 10); expect_false(anyNA(bm)); expect_true(all(grepl(m$prefix, bm$program_id)))
    txt <- paste(c(unlist(lapply(c(cty$l10n, cty$l10n_ui), function(r) r$to)), unlist(cty$handbook)), collapse = " ")
    expect_false(grepl("Commonwealth|Australia|Japan|\\bDiet\\b|Korea|Congress|European Parliament", txt), info = c)
    for (k in c("coverage_bases", "roles", "financial_forms", "evidence_classes", "evidence_themes", "verification_statuses", "fiscal_measures",
                "ips_review_verdicts", "financial_position_measures", "international_functions", "geographic_scopes"))
      expect_setequal(names(v[[k]]) %||% unlist(v[[k]]), names(eu[[k]]) %||% unlist(eu[[k]]))
  }
})

test_that("a member state Atlas reads its own IPS records and leaves the EU-level ones out", {
  recs <- list(list(list(policy_id = "EU-X", country = "DEU", mappings = list()), list(policy_id = "DEU-Y", mappings = list(list(tech = "Wind", stage = "Components")))))
  got <- ia_merge_member_ips(recs, "^DEU-", "DEU")
  expect_length(got, 1); expect_equal(got[[1]]$policy_id, "DEU-Y"); expect_equal(got[[1]]$country, "DEU")
})

test_that("the real German and French datasets compile without validation errors", {
  ev <- ia_read_evidence_index(ia_repo)
  for (c in names(IA_MEMBER)) {
    m <- IA_MEMBER[[c]]
    withr::local_envvar(OPSI_IA_COUNTRY = c, OPSI_IA_DATA = NA, OPSI_IA_LEDGER = file.path(tempdir(), "no-ledger.csv"))
    inp <- ia_read_inputs(ia_repo)
    expect_false(any(grepl("^EU-", vapply(inp$ips_records, function(r) r$policy_id, ""))))
    comp <- ia_compile(inp)
    comp$registry_funding <- ia_registry_funding(inp$programs, comp$xw$program_appropriations)
    refs <- list(as_of = inp$vocab$as_of, committees_api = NULL, bill_status = NULL,
                 evidence_ids = unique(c(ev$findings$finding_id, ev$studies$study_id, ev$cases$policy_case_id, ev$institutional_cases$case_id)),
                 node_ids = ia_compact_node_ids(inp$compacts))
    iss <- ia_validate(comp, inp, refs); errs <- iss[iss$severity == "error", ]
    expect_equal(nrow(errs), 0, info = paste(c, utils::head(paste(errs$check, errs$record_id, errs$message), 10), collapse = "\n"))
    bm <- ia_benchmarks(inp$vocab)
    expect_true(all(bm$authority_id %in% comp$registries$authorities$authority_id)); expect_true(all(bm$program_id %in% comp$registries$programs$program_id))
    expect_true(all(m$chambers %in% comp$registries$committees$chamber))
    ap <- comp$xw$program_appropriations   # the budget is adopted by both chambers; one row per amount
    expect_true(all(ap$house_subcommittee_id == m$budget[1])); expect_true(all(ap$senate_subcommittee_id == m$budget[2]))
    expect_false(any(duplicated(ap[c("program_id", "account_id", "fiscal_year", "fiscal_measure", "amount", "note")])))
    expect_false("researcher_verified" %in% unlist(lapply(inp$programs, function(p) p$provenance$verification_status)))
    # EU bodies are reference copies: their own money stays in the EU Atlas
    eu_bodies <- Filter(function(r) grepl("^eu_", r$institution_id), inp$institutions)
    expect_true(length(eu_bodies) > 0); expect_true(all(vapply(eu_bodies, function(r) is.null(r$financial_position), NA)))
    lk <- comp$xw$eu_program_link
    expect_gt(nrow(lk), 0); expect_false(anyNA(lk$eu_program_name)); expect_true(all(lk$relation %in% IA_EU_LINK_RELATIONS))
  }
})

test_that("links to the EU Atlas are checked, and only written where a country has them", {
  withr::local_envvar(OPSI_IA_COUNTRY = "fra", OPSI_IA_DATA = NA, OPSI_IA_LEDGER = file.path(tempdir(), "no-ledger.csv"))
  inp <- ia_read_inputs(ia_repo)
  bad <- inp; bad$xw$eu_program_link <- bad$xw$eu_program_link[1:2, ]
  bad$xw$eu_program_link$eu_program_name[1] <- NA; bad$xw$eu_program_link$relation[2] <- "same_as"
  comp <- ia_compile(bad); comp$registry_funding <- ia_registry_funding(bad$programs, comp$xw$program_appropriations)
  iss <- ia_validate(comp, bad, list(as_of = inp$vocab$as_of)); iss <- iss[iss$record_type == "eu_program_link", ]
  expect_setequal(iss$check, c("referential_integrity", "invalid_vocabulary"))
  none <- inp; none$xw$eu_program_link <- NULL
  expect_false("eu_program_link" %in% names(ia_compile(none)$xw))
})
