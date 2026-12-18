# Industrial Policy Strength (R/industrial_policy/, config/industrial_policy/; docs/industrial-policy-strength-methodology.md).
# The analytical behaviours (tests A-J of the module brief) run against the real ontology, so an edit to a
# matrix or a scale that breaks one of them fails here; the engine mechanics use synthetic records and needs.

ipt_root <- function() normalizePath(test_path("..", ".."), winslash = "/", mustWork = TRUE)
source(file.path(ipt_root(), "scripts", "utils", "industrial_policy_io.R"))
ips_source_engine(ipt_root())
onto <- ips_read_config(ipt_root())
# The 0.9.0 maturity rule (instrument x maturity / position fit scored, capped and in context fit), kept selectable for the
# 0.9.0 / 0.10.0 comparison (scripts/61). Since 0.10.0 the same judgement is reported, not scored (test-ips-revision.R).
onto09m <- onto; onto09m$methodology$revision$maturity_mode <- "instrument_fit"

# Entries folded by the policy register's screen (nipo_screen_register.csv, scripts/utils/ips_register_screen.py; also
# copied into nipo_ids): checked for valid decisions and record ids, and returned so the nipo_ids comparison includes them.
ipt_register_folded <- function(d, recs) {
  f <- file.path(d, "nipo_screen_register.csv")
  if (!file.exists(f)) return(character())
  x <- utils::read.csv(f, stringsAsFactors = FALSE, colClasses = "character")
  expect_true(all(x$decision %in% c("programme", "excluded", "review")))
  expect_true(all(nzchar(x$reason[x$decision != "programme"])))
  expect_true(all(x$record_id[x$decision == "programme"] %in% names(recs)))
  x$entry_id[x$decision == "programme"]
}

ipt_need <- function(...) {
  w <- c(...)
  data.frame(profile_id = "test", constraint_id = names(w), weight = unname(w), gateway = FALSE, rationale = "",
             sources = "", confidence = "high", review_status = "test", stringsAsFactors = FALSE)
}
ipt_ctx <- function(tech = "Batteries", stage = "Assembly", maturity = "scale_up", need = ipt_need(learning_curve_cost = 1),
                    objectives = character(0)) {
  list(country = "USA", tech = tech, stage = stage, maturity = maturity, maturity_confidence = "high",
       objectives = objectives, need = need)
}
ipt_full_evidence <- function(...) {
  e <- list(
    objective_statement = list(value = "explicit", confidence = "high"),
    legal_form = list(value = "statute", confidence = "high"),
    duration_years = list(value = 10, confidence = "high"),
    reversal_risk = list(value = "low", confidence = "high"),
    materiality_price_wedge = list(value = 0.30, confidence = "high"),
    coverage_band = list(value = "market_wide", confidence = "high"),
    additionality = list(value = "catalytic", confidence = "high"),
    owner = list(value = "Agency", confidence = "high"),
    implementation_capacity = list(value = "strong", confidence = "high"),
    bundle_design = list(value = "complementary", confidence = "high"),
    conditionality = list(value = "performance_linked", confidence = "high"),
    monitoring = list(value = "metrics_review_adjust", confidence = "high"),
    durability = list(value = "stable", confidence = "high"),
    exit_logic = list(value = "scheduled_taper", confidence = "high"))
  over <- list(...)
  e[names(over)] <- over
  Filter(Negate(is.null), e)
}
ipt_rec <- function(id = "P1", archetype = "production_incentive", cells = list(c("Batteries", "Assembly")),
                    reach = "direct", evidence = ipt_full_evidence(), country = "USA") {
  ips_normalize_record(list(
    policy_id = id, country = country, policy_name = id, instrument_archetype = archetype,
    mappings = lapply(cells, function(x) list(tech = x[1], stage = x[2], reach = reach, confidence = "high")),
    evidence = evidence), onto)
}

# ---- Ontology and versioning ------------------------------------------------------------------------------

test_that("the ontology is valid and the methodology adds up to 100", {
  expect_identical(ips_validate_ontology(onto), character(0))
  tot <- sum(vapply(onto$methodology$subscores, function(s) as.numeric(s$max), numeric(1)))
  expect_equal(tot, 100)
})

test_that("validation catches broken need weights, non-canonical stages and matrix drift", {
  bad <- onto
  bad$need_profiles$weight[1] <- bad$need_profiles$weight[1] + 0.1
  expect_true(any(grepl("sum to 1", ips_validate_ontology(bad))))
  bad <- onto
  bad$need_profiles$stage[1] <- "Midstream"
  expect_true(any(grepl("non-canonical stages", ips_validate_ontology(bad))))
  bad <- onto
  i <- which(bad$fit_constraint$instrument_id == "capital_grant" & bad$fit_constraint$constraint_id == "high_capital_cost")
  bad$fit_constraint$fit[i] <- 2
  expect_true(any(grepl("primary_constraints", ips_validate_ontology(bad))))
})

test_that("design-attribute constraints stay out of need profiles (NEIS decision D1)", {
  expect_true("regulatory_uncertainty" %in% onto$constraints$constraint_id[onto$constraints$coverage_mode == "design_attribute"])
  expect_false("regulatory_uncertainty" %in% onto$need_profiles$constraint_id)
  bad <- onto
  bad$need_profiles <- rbind(bad$need_profiles, transform(bad$need_profiles[1, ], constraint_id = "regulatory_uncertainty", weight = 0))
  expect_true(any(grepl("design-attribute", ips_validate_ontology(bad))))
})

test_that("tariffs and content rules are directly appropriate at scale-up only (NEIS decision F2)", {
  for (a in c("import_tariff_or_restriction", "domestic_content_rule")) {
    expect_equal(ips_fit_maturity(onto, a, "scale_up")$fit, 3)
    expect_lt(ips_fit_maturity(onto, a, "mature")$fit, 3)
    expect_equal(ips_fit_maturity(onto, a, "research")$fit, 0)
  }
})

test_that("the config fingerprint is recorded for the current methodology version", {
  fp <- ips_config_fingerprint(ipt_root())
  expect_silent(ips_check_version(onto, fp))
  expect_error(ips_check_version(onto, "0000"), "changed without a version record")
})

test_that("every GTA intervention type has an archetype mapping row", {
  posture <- ips_read_csv(file.path(ipt_root(), "config", "nipo_instrument_posture.csv"))
  expect_setequal(onto$nipo_map$gta_intervention_type, posture$gta_intervention_type)
})

# ---- Tests A-D: fit ------------------------------------------------------------------------------------------------

test_that("A: FOAK capability + FOAK commercial support gets a strong maturity fit", {
  s <- ips_score_policy(ipt_rec(archetype = "foak_commercial_support", cells = list(c("Nuclear", "Deployment"))),
                        ipt_ctx("Nuclear", "Deployment", "foak", ipt_need(high_capital_cost = 1)), onto09m)
  expect_equal(s$subscores$maturity$status, "observed")
  expect_equal(s$subscores$maturity$score, 15)
  expect_false("wrong_maturity" %in% s$caps_triggered$cap_id)
  # 0.10.0: the same judgement is reported (not scored) with its theoretical fit
  s10 <- ips_score_policy(ipt_rec(archetype = "foak_commercial_support", cells = list(c("Nuclear", "Deployment"))),
                          ipt_ctx("Nuclear", "Deployment", "foak", ipt_need(high_capital_cost = 1)), onto)
  expect_equal(s10$subscores$maturity$status, "not_applicable")
  expect_equal(s10$subscores$maturity$detail$theoretical_fit, 3)
})

test_that("B: mature capability + basic R&D grant does not get a strong maturity fit", {
  s <- ips_score_policy(ipt_rec(archetype = "rd_grant_mission", cells = list(c("Solar", "Components"))),
                        ipt_ctx("Solar", "Components", "mature", ipt_need(rd_underinvestment = 1)), onto09m)
  expect_lte(s$subscores$maturity$score, 5)
  a <- ips_score_policy(ipt_rec(archetype = "rd_grant_mission", cells = list(c("Solar", "Components"))),
                        ipt_ctx("Solar", "Components", "research", ipt_need(rd_underinvestment = 1)), onto09m)
  expect_gt(a$subscores$maturity$score, s$subscores$maturity$score)
})

test_that("C: cheap capital does not get a strong binding-constraint fit when counterparty risk binds", {
  need <- ipt_need(counterparty_credit_risk = 0.6, high_capital_cost = 0.2, demand_creation = 0.2)
  ctx <- ipt_ctx("Nuclear", "Deployment", "foak", need)
  loan <- ips_score_policy(ipt_rec(archetype = "concessional_loan", cells = list(c("Nuclear", "Deployment")),
    evidence = ipt_full_evidence(targeted_constraints = list(value = "high_capital_cost", confidence = "high"))), ctx, onto)
  expect_lt(loan$subscores$binding_constraint$score, 0.5 * 20)
  # the loan's fit to counterparty risk itself is weak even when nothing is said about its targets
  inferred <- ips_score_policy(ipt_rec(archetype = "concessional_loan", cells = list(c("Nuclear", "Deployment"))), ctx, onto)
  expect_lt(inferred$subscores$binding_constraint$score, 0.5 * 20)
  # a partial-risk guarantee, which does address buyer default, scores higher
  prg <- ips_score_policy(ipt_rec(archetype = "loan_guarantee", cells = list(c("Nuclear", "Deployment")),
    evidence = ipt_full_evidence(targeted_constraints = list(value = "counterparty_credit_risk", confidence = "high"))), ctx, onto)
  expect_gt(prg$subscores$binding_constraint$score, loan$subscores$binding_constraint$score)
})

test_that("D: a deployment-only policy does not score strongly upstream", {
  rec <- ipt_rec(archetype = "demand_mandate", cells = list(c("Batteries", "Deployment")))
  up <- ips_score_policy(rec, ipt_ctx("Batteries", "Refining", "scale_up", ipt_need(demand_creation = 1)), onto)
  expect_equal(up$subscores$supply_chain$score, 0)
  expect_true("wrong_stage" %in% up$caps_triggered$cap_id)
  expect_lte(up$final_score, 50)
  down <- ips_score_policy(rec, ipt_ctx("Batteries", "Deployment", "scale_up", ipt_need(demand_creation = 1)), onto)
  expect_gt(down$final_score, up$final_score)
  # reaching upstream indirectly (demand pull) earns only the indirect share of stage fit
  ind <- ipt_rec(archetype = "long_term_offtake", cells = list(c("Batteries", "Refining")), reach = "indirect")
  dir <- ipt_rec(archetype = "long_term_offtake", cells = list(c("Batteries", "Refining")))
  ctx <- ipt_ctx("Batteries", "Refining", "scale_up", ipt_need(demand_creation = 1))
  expect_equal(ips_score_policy(ind, ctx, onto)$subscores$supply_chain$score,
               onto$methodology$indirect_reach_factor * ips_score_policy(dir, ctx, onto)$subscores$supply_chain$score)
})

# ---- Tests E-F: force and missing data -----------------------------------------------------------------------------

test_that("E: scale matters: identical interventions with different materiality get different Force", {
  ctx <- ipt_ctx()
  big <- ips_score_policy(ipt_rec(evidence = ipt_full_evidence(materiality_price_wedge = list(value = 0.30, confidence = "high"))), ctx, onto)
  small <- ips_score_policy(ipt_rec(evidence = ipt_full_evidence(materiality_price_wedge = list(value = 0.01, confidence = "high"))), ctx, onto)
  pf <- function(s) s$pillars$points[s$pillars$pillar == "force"]
  expect_gt(pf(big), pf(small))
  expect_equal(big$subscores$materiality$score, 8)
  expect_equal(small$subscores$materiality$score, 2)
  # materiality is not spending: a stringency band counts when no ratio exists
  reg <- ips_score_policy(ipt_rec(evidence = ipt_full_evidence(materiality_price_wedge = NULL,
    materiality_stringency_band = list(value = "high", confidence = "medium"))), ctx, onto)
  expect_equal(reg$subscores$materiality$score, 8)
})

test_that("F: unknown implementation details are unknown, not zero", {
  thin <- ipt_rec(evidence = list(objective_statement = list(value = "explicit", confidence = "high")))
  s <- ips_score_policy(thin, ipt_ctx(), onto)
  for (id in c("materiality", "coverage", "additionality", "certainty", "political_durability", "conditionality", "evaluation_exit",
              "enforcement")) {
    expect_equal(s$subscores[[id]]$status, "unknown", info = id)
    expect_true(is.na(s$subscores[[id]]$score), info = id)
    expect_gt(length(s$subscores[[id]]$missing_fields), 0)
  }
  expect_equal(s$subscores$implementation$status, "unknown")
  expect_lt(s$completeness, 0.8)
  expect_lt(s$final_lower, s$final_score)
  expect_gte(s$final_upper, s$final_score)
  expect_lt(s$raw_score_lower, s$raw_score_upper)
  expect_true(s$display_status %in% c("incomplete", "insufficient_evidence"))
  # an observed absence ("none") is scored, an unknown is not
  none <- ips_score_policy(ipt_rec(evidence = ipt_full_evidence(conditionality = list(value = "none", confidence = "high"))), ipt_ctx(), onto)
  expect_equal(none$subscores$conditionality$score, 0)
  expect_equal(none$subscores$conditionality$status, "observed")
  # half a two-part sub-score is partial (0.10.0: evaluation and exit = monitoring + exit logic)
  part <- ips_score_policy(ipt_rec(evidence = ipt_full_evidence(exit_logic = NULL)), ipt_ctx(), onto)
  expect_equal(part$subscores$evaluation_exit$status, "partial")
  expect_equal(part$subscores$evaluation_exit$observed_max, 2)
  # no need profile -> the binding-constraint fit is unknown and the headline is withheld
  nn <- ips_score_policy(ipt_rec(), ipt_ctx(need = NULL), onto)
  expect_equal(nn$subscores$binding_constraint$status, "unknown")
  expect_equal(nn$display_status, "insufficient_evidence")
})

# ---- Tests G-H: aggregation --------------------------------------------------------------------------------------

test_that("G: five overlapping policies on the same constraint do not give five times the coverage", {
  ctx <- ipt_ctx("Batteries", "Refining", "foak", ipt_need(high_capital_cost = 0.5, demand_creation = 0.5))
  one <- list(ipt_rec("G1", "capital_grant", list(c("Batteries", "Refining"))))
  five <- lapply(1:5, function(i) ipt_rec(paste0("G", i), "capital_grant", list(c("Batteries", "Refining"))))
  c1 <- ips_score_cell(ctx, one, onto); c5 <- ips_score_cell(ctx, five, onto)
  expect_equal(c5$summary$strength, c1$summary$strength)
  expect_true("duplication" %in% c5$flags$flag)
  # near-substitutes sharing a mechanism (grant and investment tax credit) do not stack either
  mix <- list(ipt_rec("G1", "capital_grant", list(c("Batteries", "Refining"))),
              ipt_rec("G2", "investment_tax_credit", list(c("Batteries", "Refining"))))
  cm <- ips_score_cell(ctx, mix, onto)
  expect_lte(cm$coverage$coverage[cm$coverage$constraint_id == "high_capital_cost"],
             max(cm$contributions$e[cm$contributions$constraint_id == "high_capital_cost"], na.rm = TRUE) + 1e-12)
})

test_that("H: a coherent finance + demand + infrastructure bundle beats any single instrument", {
  ctx <- ipt_ctx("Batteries", "Refining", "foak",
                 ipt_need(high_capital_cost = 0.34, demand_creation = 0.33, network_coordination = 0.33))
  p <- list(fin = ipt_rec("H1", "capital_grant", list(c("Batteries", "Refining"))),
            dem = ipt_rec("H2", "long_term_offtake", list(c("Batteries", "Refining"))),
            inf = ipt_rec("H3", "enabling_infrastructure", list(c("Batteries", "Refining"))))
  singles <- vapply(p, function(r) ips_score_cell(ctx, list(r), onto)$summary$strength, numeric(1))
  bundle <- ips_score_cell(ctx, unname(p), onto)$summary$strength
  expect_gt(bundle, max(singles) + 20)
  # and the bundle's coverage is traceable to the policies behind each constraint
  cl <- ips_score_cell(ctx, unname(p), onto)
  expect_setequal(cl$coverage$best_policy[cl$coverage$weight > 0], c("H1", "H2", "H3"))
})

test_that("an uncovered gateway constraint caps the cell score and is flagged", {
  need <- ipt_need(price_volatility_forward_markets = 0.4, high_capital_cost = 0.6)
  need$gateway <- need$constraint_id == "price_volatility_forward_markets"
  ctx <- ipt_ctx("Electric Vehicles", "Refining", "foak", need)
  cl <- ips_score_cell(ctx, list(ipt_rec("K1", "capital_grant", list(c("Electric Vehicles", "Refining")))), onto)
  expect_true(cl$summary$gateway_capped)
  expect_lte(cl$summary$strength, onto$methodology$aggregation$gateway_cap)
  expect_true("gateway_uncovered" %in% cl$flags$flag)
})

# ---- Test I: caps --------------------------------------------------------------------------------------------------

test_that("I: a large but mis-targeted intervention triggers the cap", {
  big <- ipt_rec(archetype = "import_tariff_or_restriction", cells = list(c("Solar", "Deployment")),
                 evidence = ipt_full_evidence(materiality_price_wedge = list(value = 0.5, confidence = "high")))
  s <- ips_score_policy(big, ipt_ctx("Solar", "Deployment", "research", ipt_need(demand_creation = 1)), onto09m)
  expect_equal(s$subscores$materiality$score, 8)
  expect_true("both_wrong" %in% s$caps_triggered$cap_id)
  expect_lte(s$final_score, 30)
  expect_lt(s$final_score, s$pre_cap_score)
  # 0.10.0: maturity no longer caps; the wrong stage still does
  s10 <- ips_score_policy(big, ipt_ctx("Solar", "Deployment", "research", ipt_need(demand_creation = 1)), onto)
  expect_true("wrong_stage" %in% s10$caps_triggered$cap_id)
  expect_false(any(c("both_wrong", "wrong_maturity") %in% s10$caps_triggered$cap_id))
  expect_lte(s10$final_score, 50)
  # an announcement without an operational instrument is capped at 40
  ann <- ipt_rec(archetype = "strategy_or_announcement", evidence = ipt_full_evidence(legal_form = list(value = "strategy_or_announcement", confidence = "high")))
  a <- ips_score_policy(ann, ipt_ctx(), onto)
  expect_true("announcement_only" %in% a$caps_triggered$cap_id)
  expect_lte(a$final_score, 40)
  # the caps are configurable
  o2 <- onto09m; o2$methodology$caps$both_wrong$max_score <- 10
  expect_lte(ips_score_policy(big, ipt_ctx("Solar", "Deployment", "research", ipt_need(demand_creation = 1)), o2)$final_score, 10)
})

# ---- Test J: policy gap --------------------------------------------------------------------------------------------

test_that("J: high need + low strength gives a much larger gap than low need + low strength", {
  g <- ips_policy_gap(c(0.9, 0.2, 0.9, 0.2), c(20, 20, 80, 80), onto)
  expect_gt(g$gap[1], 3 * g$gap[2])
  expect_equal(g$quadrant, c("major_policy_gap", "limited_need", "supported_priority", "possible_over_support"))
  expect_true(is.na(ips_policy_gap(NA, 50, onto)$gap))
})

# ---- Determinism, records, NIPO, pilot -----------------------------------------------------------------------------

test_that("scoring is deterministic", {
  r <- ipt_rec(); ctx <- ipt_ctx()
  expect_identical(ips_score_policy(r, ctx, onto), ips_score_policy(r, ctx, onto))
})

test_that("a policy mapped to several cells is one record scored in each cell", {
  r <- ipt_rec(cells = list(c("Electric Vehicles", "Refining"), c("Wind", "Refining")), archetype = "price_floor_cfd")
  expect_equal(nrow(r$mappings), 2)
  need <- ipt_need(price_volatility_forward_markets = 1)
  a <- ips_score_cell(ipt_ctx("Electric Vehicles", "Refining", "foak", need), list(r), onto)
  b <- ips_score_cell(ipt_ctx("Wind", "Refining", "foak", need), list(r), onto)
  expect_equal(a$summary$n_records, 1); expect_equal(b$summary$n_records, 1)
  expect_error(ips_normalize_record(list(policy_id = "X", country = "USA", policy_name = "X", instrument_archetype = "capital_grant",
    mappings = list(list(tech = "Solar", stage = "Midstream"))), onto), "non-canonical stage")
})

test_that("a NIPO row becomes a record with raw fields kept and design evidence unknown", {
  row <- list(`Entry ID` = "999", `State Act ID` = "77", Title = "Testland: grant to a cell plant", URL = "https://example.org",
              `Implementing Jurisdiction` = "Testland", `GTA Intervention Type` = "Financial grant",
              `Announcement Date` = "2026-01-02 00:00:00", `Implementation Date` = "2026-02-01 00:00:00", `Removal Date` = "None",
              `Product: HS 6-digit (2022)` = "850760,854142", `Motive: Strategic Competitiveness` = "True",
              `Size of Subsidy (USD Million)` = "12.5")
  hs6 <- data.frame(hs6 = c("850760", "854142"), tech = c("Batteries", "Solar"), stage = c("Assembly", "Components"), stringsAsFactors = FALSE)
  raw <- ips_record_from_nipo(row, onto$nipo_map, hs6, iso3_of = function(x) "TST")
  r <- ips_normalize_record(raw, onto)
  expect_equal(r$instrument_archetype, "capital_grant")
  expect_equal(r$country, "TST")
  expect_equal(nrow(r$mappings), 2)
  expect_equal(r$financial_value_usd, 12.5e6)
  expect_equal(r$raw$`Entry ID`, "999")
  expect_equal(r$stated_objectives, "competitiveness")
  s <- ips_score_policy(r, ipt_ctx(need = ipt_need(high_capital_cost = 1)), onto)
  expect_equal(s$subscores$conditionality$status, "unknown")
  # NIPO gives Fit (through the archetype, the HS6 cells and the context) but no Force or Delivery evidence:
  # the subsidy amount has no denominator yet, so even materiality is unknown
  expect_equal(s$pillars$observed_max[s$pillars$pillar == "force"], 0)
  expect_equal(s$pillars$observed_max[s$pillars$pillar == "delivery"], 0)
  expect_lte(s$completeness, 0.6 + 1e-9)
})

test_that("the pilot review sheet and comparison work", {
  ctx <- ipt_ctx()
  cl <- ips_score_cell(ctx, list(ipt_rec()), onto)
  rv <- ips_review_template(list(cl), "0.1.0")
  expect_true(all(IPS_REVIEW_COLUMNS %in% names(rv)))
  expect_equal(sum(rv$level == "subscore"), 13)
  expect_true(all(rv$review_status == "unreviewed"))
  expect_identical(ips_validate_reviews(rv), character(0))
  rv$expert_score <- rv$algorithm_score
  rv$expert_score[1] <- 0; rv$review_status[1] <- "disagreed"
  expect_true(any(grepl("disagreement_reason", ips_validate_reviews(rv))))
  rv$disagreement_reason[1] <- "wrong_fit_matrix_value"
  expect_identical(ips_validate_reviews(rv), character(0))
  cmp <- ips_compare_reviews(rv)
  expect_gt(cmp$n, 0)
  expect_equal(cmp$by_reason$reason, "wrong_fit_matrix_value")
})

test_that("effectiveness stays a separate, unscored interface", {
  cl <- ips_score_cell(ipt_ctx(), list(ipt_rec()), onto)
  expect_true(all(cl$effectiveness$status == "not_assessed"))
  expect_true(all(is.na(cl$effectiveness$value)))
})

test_that("the illustrative records and contexts load and score", {
  recs <- ips_read_records(file.path(ipt_root(), "data", "reference", "industrial_policy", "illustrative_records.yml"), onto)
  ctxs <- ips_read_contexts(file.path(ipt_root(), "data", "reference", "industrial_policy", "illustrative_contexts.csv"), onto)
  cells <- lapply(ctxs, ips_score_cell, records = recs, onto = onto)
  st <- vapply(cells, function(x) x$summary$display_status, character(1))
  expect_true(all(st %in% c("complete", "incomplete", "insufficient_evidence", "no_records", "no_need_profile")))
  sc <- vapply(Filter(function(x) x$status == "scored", cells), function(x) x$summary$strength, numeric(1))
  expect_true(all(sc >= 0 & sc <= 100))
  q <- ips_review_queue(onto)
  expect_gt(nrow(q), 0)
})

test_that("the US records, contexts and NIPO and PAMS screens are consistent", {
  d <- file.path(ipt_root(), "data", "reference", "industrial_policy", "us_pilot")
  recs <- ips_read_records(file.path(d, "records.yml"), onto)
  ctxs <- ips_read_contexts(file.path(d, "contexts.csv"), onto)
  expect_equal(length(ctxs), 66)                            # 11 headline technologies x six stages
  expect_true(all(vapply(ctxs, function(x) !is.null(x$need), logical(1))))
  scr <- utils::read.csv(file.path(d, "nipo_screen.csv"), stringsAsFactors = FALSE, colClasses = "character")
  expect_true(all(scr$decision %in% c("programme", "excluded")))
  expect_true(all(nzchar(scr$reason[scr$decision == "excluded"])))
  expect_true(all(scr$record_id[scr$decision == "programme"] %in% names(recs)))
  folded <- unique(unlist(lapply(recs, `[[`, "nipo_ids")))
  expect_setequal(folded, c(scr$entry_id[scr$decision == "programme"], ipt_register_folded(d, recs)))
  ps <- utils::read.csv(file.path(d, "pams_screen.csv"), stringsAsFactors = FALSE, colClasses = "character")
  expect_true(all(ps$decision %in% c("programme", "excluded")))
  expect_true(all(nzchar(ps$reason[ps$decision == "excluded"])))
  expect_true(all(ps$record_id[ps$decision == "programme"] %in% names(recs)))
  expect_setequal(unique(unlist(lapply(recs, `[[`, "pams_ids"))), ps$policy_id[ps$decision == "programme"])
  cells <- lapply(ctxs, ips_score_cell, records = recs, onto = onto)
  expect_true(all(vapply(cells, function(x) x$summary$strength >= 0 && x$summary$strength <= 100, logical(1))))
})

test_that("the country sets (JPN, KOR, AUS, CAN, GBR, FRA, DEU, IND, ITA) are complete and consistent with their screens", {
  for (set in c("jpn", "kor", "aus", "can", "gbr", "fra", "deu", "ind", "ita", "arg", "bra", "chn", "idn", "mex", "rus", "sau", "zaf", "tur")) {
    d <- file.path(ipt_root(), "data", "reference", "industrial_policy", set)
    recs <- ips_read_records(file.path(d, "records.yml"), onto)
    ctxs <- ips_read_contexts(file.path(d, "contexts.csv"), onto)
    expect_equal(length(ctxs), 66)
    expect_setequal(unique(vapply(ctxs, `[[`, character(1), "country")), toupper(set))
    expect_true(all(vapply(recs, function(r) identical(r$country, toupper(set)), logical(1))))
    scs <- list(c("nipo_screen.csv", "entry_id", "nipo_ids"), c("pams_screen.csv", "policy_id", "pams_ids"))
    if (file.exists(file.path(d, "eu_nipo_screen.csv"))) scs <- c(scs, list(c("eu_nipo_screen.csv", "entry_id", "eu_nipo_ids"),
                                                                           c("eu_pams_screen.csv", "policy_id", "eu_pams_ids")))
    for (sc in scs) {
      x <- utils::read.csv(file.path(d, sc[1]), stringsAsFactors = FALSE, colClasses = "character")
      expect_true(all(x$decision %in% c("programme", "excluded")))
      expect_true(all(nzchar(x$reason[x$decision == "excluded"])))
      expect_true(all(x$record_id[x$decision == "programme"] %in% names(recs)))
      extra <- if (sc[1] == "nipo_screen.csv") ipt_register_folded(d, recs) else character()
      expect_setequal(unique(unlist(lapply(recs, `[[`, sc[3]))), c(x[[sc[2]]][x$decision == "programme"], extra))
    }
    cells <- lapply(ctxs, ips_score_cell, records = recs, onto = onto)
    expect_true(all(vapply(cells, function(x) x$summary$strength >= 0 && x$summary$strength <= 100, logical(1))))
  }
})

# ---- Competitive position (0.6.0) -------------------------------------------------------------------------------

ipt_pctx <- function(position, stage = "Assembly", maturity = "mature") {
  x <- ipt_ctx(stage = stage, maturity = maturity)
  x$competitive_position <- position; x$position_source <- "derived"
  x
}

test_that("positions derive from the share of the leader's score, momentum and transition maturity", {
  pr <- onto$methodology$competitive_position
  expect_equal(ips_derive_position(0.95, 0.5, "mature", pr), "leader")
  expect_equal(ips_derive_position(0.70, 0.5, "mature", pr), "contender")
  expect_equal(ips_derive_position(0.70, 0.10, "mature", pr), "lagging")      # a contender losing share
  expect_equal(ips_derive_position(0.45, 0.9, "mature", pr), "lagging")
  expect_equal(ips_derive_position(0.20, 0.9, "scale_up", pr), "absent")
  expect_equal(ips_derive_position(0.95, 0.9, "transition", pr), "declining")
  expect_true(is.na(ips_derive_position(NA, 0.5, "mature", pr)))
})

test_that("a subsidy to a mature industry that trails the frontier is not marked down as windfall", {
  rec <- ipt_rec("PI", "production_incentive")
  lead <- ips_score_policy(rec, ipt_pctx("leader"), onto09m)$subscores$maturity
  lag <- ips_score_policy(rec, ipt_pctx("lagging"), onto09m)$subscores$maturity
  old <- ips_score_policy(rec, ipt_ctx(maturity = "mature"), onto09m)$subscores$maturity      # no position: technology only
  expect_gt(lag$score, lead$score)
  expect_equal(lag$score, 15)                                     # production incentive x lagging = 3/3
  expect_equal(old$score, 15 * onto$fit_maturity$mature[onto$fit_maturity$instrument_id == "production_incentive"] / 3)
  expect_equal(lag$detail$basis, "position")
})

test_that("technology-risk instruments ignore position; 'both' averages; Deployment cells fall back to technology", {
  rd <- ipt_rec("RD", "rd_grant_mission")
  a <- ips_score_policy(rd, ipt_pctx("leader"), onto09m)$subscores$maturity$score
  b <- ips_score_policy(rd, ipt_pctx("absent"), onto09m)$subscores$maturity$score
  expect_equal(a, b)
  cg <- ipt_rec("CG", "capital_grant")
  m <- ips_score_policy(cg, ipt_pctx("lagging"), onto09m)$subscores$maturity
  tf <- onto$fit_maturity$mature[onto$fit_maturity$instrument_id == "capital_grant"]
  pf <- onto$fit_position$lagging[onto$fit_position$instrument_id == "capital_grant"]
  expect_equal(m$score, 15 * mean(c(tf, pf)) / 3)
  dep <- ipt_rec("DEP", "production_incentive", cells = list(c("Batteries", "Deployment")))
  d <- ips_score_policy(dep, ipt_pctx("lagging", stage = "Deployment"), onto09m)$subscores$maturity
  expect_true(is.na(d$detail$position))
  expect_match(d$reasoning, "not applied at this stage")
})

test_that("additionality defaults by position only when the record gives none, and only for cost-gap instruments", {
  noadd <- ipt_full_evidence(additionality = NULL)
  pi <- ipt_rec("PI", "production_incentive", evidence = noadd)
  lead <- ips_score_policy(pi, ipt_pctx("leader"), onto)$subscores$additionality
  lag <- ips_score_policy(pi, ipt_pctx("lagging"), onto)$subscores$additionality
  expect_true(isTRUE(lag$flags$position_default))
  expect_equal(lag$confidence, "low")
  expect_gt(lag$score, lead$score)
  given <- ips_score_policy(ipt_rec("PI2", "production_incentive"), ipt_pctx("leader"), onto)$subscores$additionality
  expect_null(given$flags$position_default)                       # record evidence wins
  rd <- ips_score_policy(ipt_rec("RD", "rd_grant_mission", evidence = noadd), ipt_pctx("lagging"), onto)$subscores$additionality
  expect_equal(rd$status, "unknown")
})

test_that("an established demand base moves the gateway off demand creation and keeps weights summing to 1", {
  base <- ipt_need(demand_creation = 0.3, import_price_competition = 0.2, high_capital_cost = 0.2, state_capacity_workforce = 0.3)
  base$gateway <- base$constraint_id == "demand_creation"
  pr <- onto$methodology$demand_base
  est <- ips_adjust_need_for_demand(base, "established", "Assembly", pr)
  expect_equal(sum(est$weight), 1)
  expect_equal(est$weight[est$constraint_id == "demand_creation"], 0.075)
  expect_false(est$gateway[est$constraint_id == "demand_creation"])
  expect_true(est$gateway[est$constraint_id == "import_price_competition"])
  expect_equal(est$weight[est$constraint_id == "state_capacity_workforce"], 0.3)   # freed weight goes to cost-gap constraints
  part <- ips_adjust_need_for_demand(base, "partial", "Assembly", pr)
  expect_true(part$gateway[part$constraint_id == "demand_creation"])
  expect_equal(sum(part$weight), 1)
  expect_identical(ips_adjust_need_for_demand(base, "established", "Deployment", pr), base)
  expect_identical(ips_adjust_need_for_demand(base, NA_character_, "Assembly", pr), base)
  ctd <- ips_adjust_need_for_demand(base, "established", "Assembly", pr, position = "contender")
  expect_false(any(ctd$gateway))                                  # a competitive industry with buyers has no gateway
  lag <- ips_adjust_need_for_demand(base, "established", "Assembly", pr, position = "lagging")
  expect_true(lag$gateway[lag$constraint_id == "import_price_competition"])
})

test_that("the competitiveness gap separates cells that need no support from cells that need it but lack it", {
  g <- function(s, pos, ch, st = "Assembly") ips_competitiveness_gap(s, pos, ch, st, onto)
  lag <- g(10, "lagging", "catch_up")
  expect_equal(lag$required_strength, 70)
  expect_equal(lag$competitiveness_gap, 60)
  expect_equal(lag$competitiveness_class, "needed_missing")
  expect_equal(g(10, "leader", "preserve")$competitiveness_class, "not_needed")       # competitive already
  expect_equal(g(5, "lagging", "watch")$competitiveness_class, "not_needed")          # not a domestic-production aim
  expect_equal(g(80, "leader", "preserve")$competitiveness_class, "beyond_need")
  expect_equal(g(50, "lagging", "catch_up")$competitiveness_class, "partly_met")
  expect_equal(g(65, "lagging", "catch_up")$competitiveness_class, "met")
  expect_equal(g(10, "lagging", "catch_up", "Deployment")$competitiveness_class, "not_assessed")
  expect_equal(g(10, NA, "catch_up")$competitiveness_class, "not_assessed")
  expect_equal(g(NA, "absent", NA)$required_strength, 85 * 0.3)                      # no records = strength 0; unknown intent 0.3
  expect_equal(g(60, "lagging", "secure")$competitiveness_class, "security_led")   # security support is not over-support
})

test_that("support intensity counts active support whatever its fit, without stacking substitutes", {
  live <- function(r) { r$status <- "in_force"; r }
  ctx <- ipt_ctx()
  one <- live(ipt_rec("P1", "production_incentive"))
  expect_equal(ips_support_intensity(list(one), ctx, onto)$intensity, 60)                       # unit x 1 x 1 x 1 x 1
  same <- live(ipt_rec("P2", "production_incentive"))
  expect_equal(ips_support_intensity(list(one, same), ctx, onto)$intensity, 60)                 # same mechanism: strongest only
  loan <- live(ipt_rec("P3", "concessional_loan"))
  expect_equal(ips_support_intensity(list(one, loan), ctx, onto)$intensity, 100 * (1 - 0.4^2))  # complements add, with diminishing returns
  ann <- live(ipt_rec("P4", "strategy_or_announcement", evidence = ipt_full_evidence(legal_form = list(value = "strategy_or_announcement"))))
  expect_equal(ips_support_intensity(list(ann), ctx, onto)$intensity, 0)                        # an announcement is not support
  ind <- live(ipt_rec("P5", "production_incentive", reach = "indirect", evidence = ipt_full_evidence(coverage_band = list(value = "segment"))))
  expect_equal(ips_support_intensity(list(ind), ctx, onto)$intensity, 60 * 0.5 * 0.5)
  expect_equal(ips_support_intensity(list(), ctx, onto)$intensity, 0)
  # intensity ignores fit: an R&D grant to a mature cell keeps its intensity while its strength is low
  mature <- ipt_ctx(maturity = "mature")
  rd <- live(ipt_rec("P6", "rd_grant_mission"))
  cell <- ips_score_cell(mature, list(rd), onto)
  expect_equal(cell$summary$intensity, 60)
  expect_lt(cell$summary$strength, 25)
  expect_equal(cell$summary$support_pattern, "heavy_unmatched")
  expect_equal(nrow(cell$intensity), 1)
})

test_that("the support pattern reads intensity against strength", {
  pt <- function(i, s) ips_support_pattern(i, s, onto)$pattern
  expect_equal(pt(70, 10), "heavy_unmatched")
  expect_equal(pt(70, 40), "heavy_matched")
  expect_equal(pt(20, 5), "light")
  expect_equal(pt(0, 0), "none")
  expect_true(is.na(pt(NA, 10)))
})

test_that("the review sample is deterministic and keeps cells, top contributors and capped scores", {
  need <- ipt_need(high_capital_cost = 0.5, demand_creation = 0.5)
  c1 <- ips_score_cell(ipt_ctx("Batteries", "Refining", "foak", need),
                       list(ipt_rec("S1", "capital_grant", list(c("Batteries", "Refining"))),
                            ipt_rec("S2", "rd_grant_mission", list(c("Batteries", "Refining")))), onto)
  c2 <- ips_score_cell(ipt_ctx("Solar", "Deployment", "research", ipt_need(demand_creation = 1)),
                       list(ipt_rec("S3", "import_tariff_or_restriction", list(c("Solar", "Deployment")))), onto)
  tpl <- ips_review_template(list(c1, c2), "test")
  s <- ips_review_sample(tpl, list(c1, c2))
  expect_identical(s, ips_review_sample(tpl, list(c1, c2)))
  expect_equal(sum(s$level == "cell"), 2)
  expect_true("S1" %in% s$policy_id)                       # largest contributor
  expect_true(any(grepl("cap:", s$sample_reason[s$policy_id %in% "S3"])))
  expect_true(all(s$item[s$level == "subscore"] %in% c("objective", "binding_constraint", "maturity", "supply_chain", "materiality", "certainty")))
  expect_lt(nrow(s), nrow(tpl))
})
