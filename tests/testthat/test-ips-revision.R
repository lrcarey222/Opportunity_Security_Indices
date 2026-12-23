# Industrial Policy Strength methodology 0.10.0 (R/industrial_policy/ips_revision.R, ips_evidence.R;
# docs/industrial_policy_strength_0_10_0_review.md): diagnosis, max within a constraint, coherence, gateway requirements,
# interoperability and the evidence layer. None of the new assessments may change strength except the diagnosis and the
# within-constraint rule.

ipr_root <- function() normalizePath(test_path("..", ".."), winslash = "/", mustWork = TRUE)
source(file.path(ipr_root(), "scripts", "utils", "industrial_policy_io.R"))
ips_source_engine(ipr_root())
onto <- ips_read_config(ipr_root())

ipr_need <- function(..., gateway = character(0)) {
  w <- c(...)
  data.frame(profile_id = "test", constraint_id = names(w), weight = unname(w), gateway = names(w) %in% gateway, rationale = "",
             sources = "", confidence = "high", review_status = "test", stringsAsFactors = FALSE)
}
ipr_ctx <- function(country = "USA", tech = "Batteries", stage = "Assembly", maturity = "scale_up", need = ipr_need(learning_curve_cost = 1),
                    position = NA_character_, demand_base = NA_character_, partners = NULL, frontier = maturity) {
  list(country = country, tech = tech, stage = stage, maturity = maturity, frontier_maturity = frontier, maturity_confidence = "high", objectives = character(0),
       need = need, competitive_position = position, position_source = "analyst", demand_base = demand_base, partners = partners)
}
ipr_ev <- function(...) {
  e <- list(objective_statement = list(value = "explicit", confidence = "high"), legal_form = list(value = "statute", confidence = "high"),
            duration_years = list(value = 10, confidence = "high"), coverage_band = list(value = "market_wide", confidence = "high"),
            materiality_price_wedge = list(value = 0.30, confidence = "high"), owner = list(value = "Agency", confidence = "high"))
  over <- list(...); e[names(over)] <- over; Filter(Negate(is.null), e)
}
ipr_rec <- function(id, archetype, cells = list(c("Batteries", "Assembly")), evidence = ipr_ev(), country = "USA") {
  ips_normalize_record(list(policy_id = id, country = country, policy_name = id, instrument_archetype = archetype,
    mappings = lapply(cells, function(x) list(tech = x[1], stage = x[2], reach = "direct", confidence = "high")),
    evidence = evidence), onto)
}
with_rev <- function(...) { o <- onto; v <- list(...); o$methodology$revision[names(v)] <- v; o }

test_that("0.10.0 is the configured methodology with the diagnosis and max-within-constraint switches", {
  expect_identical(onto$methodology$methodology_version, "0.10.0")
  expect_identical(onto$methodology$revision$maturity_mode, "diagnosis")
  expect_identical(onto$methodology$revision$combine_within_constraint, "max")
  expect_false(isTRUE(onto$methodology$revision$certainty_includes_reversal))
  expect_true(all(c("political_durability", "evaluation_exit", "enforcement") %in% names(onto$methodology$subscores)))
  expect_false("bundle" %in% names(onto$methodology$subscores))
  expect_identical(onto$methodology$subscores$additionality$pillar, "delivery")
})

test_that("diagnosis: research maturity makes learning-curve cost less binding and removes it as a gateway", {
  need <- ipr_need(learning_curve_cost = 0.5, technology_performance_risk = 0.3, rd_underinvestment = 0.2, gateway = "learning_curve_cost")
  d <- ips_diagnose_need(need, ipr_ctx(maturity = "research", need = need), onto)
  w <- setNames(d$need$weight, d$need$constraint_id)
  expect_equal(sum(w), 1, tolerance = 1e-6)
  expect_lt(w[["learning_curve_cost"]], 0.5)
  expect_gt(w[["technology_performance_risk"]], 0.3)
  expect_false(d$need$gateway[d$need$constraint_id == "learning_curve_cost"])
  expect_true("mat_research_learning" %in% d$log$rule_id)
})

test_that("diagnosis: early-stage rules key on the frontier, so a globally mature industry new to a country keeps its cost gaps", {
  need <- ipr_need(learning_curve_cost = 0.4, import_price_competition = 0.3, high_capital_cost = 0.1, technology_performance_risk = 0.2)
  new_home <- ips_diagnose_need(need, ipr_ctx(maturity = "research", frontier = "mature", need = need), onto)
  expect_equal(new_home$need$weight, need$weight)
  frontier_new <- ips_diagnose_need(need, ipr_ctx(maturity = "research", frontier = "research", need = need), onto)
  expect_lt(frontier_new$need$weight[frontier_new$need$constraint_id == "import_price_competition"], 0.3)
  expect_identical(ips_frontier_maturity(c("research", "foak", NA)), "foak")
  expect_identical(ips_frontier_maturity(c("research", "transition")), "mature")
})

test_that("diagnosis: a leader has no learning-curve or import-price gap; rules do not compound", {
  need <- ipr_need(learning_curve_cost = 0.4, import_price_competition = 0.4, high_capital_cost = 0.2)
  d <- ips_diagnose_need(need, ipr_ctx(maturity = "mature", position = "leader", need = need), onto)
  w <- setNames(d$need$weight, d$need$constraint_id)
  # both cost-gap constraints at 0.4 x 0.25 = 0.1 before renormalising, high capital cost 0.2 -> 0.25 / 0.25 / 0.5
  expect_equal(unname(w[c("learning_curve_cost", "import_price_competition", "high_capital_cost")]), c(0.25, 0.25, 0.5), tolerance = 1e-4)
})

test_that("diagnosis: inactive geography rules never fire", {
  need <- ipr_need(first_mover_coordination = 0.5, high_capital_cost = 0.5)
  ctx <- ipr_ctx(need = need); ctx$geography <- "no_supplier_base"
  d <- ips_diagnose_need(need, ctx, onto)
  expect_equal(d$need$weight, need$weight)
})

test_that("diagnosis mode: maturity is reported, not scored, and no longer caps or scales contributions", {
  ctx <- ipr_ctx(maturity = "pilot_demo", need = ipr_need(high_capital_cost = 1))
  r <- ipr_rec("P1", "production_incentive")
  s <- ips_score_policy(r, ctx, onto)
  expect_identical(s$subscores$maturity$status, "not_applicable")
  expect_false("wrong_maturity" %in% s$caps_triggered$cap_id)
  s9 <- ips_score_policy(r, ctx, with_rev(maturity_mode = "instrument_fit"))
  expect_identical(s9$subscores$maturity$status, "observed")
})

test_that("max within a constraint: a second mechanism on the same constraint adds nothing; different constraints still add", {
  need <- ipr_need(high_capital_cost = 0.5, demand_creation = 0.5)
  ctx <- ipr_ctx(need = need, maturity = "scale_up")
  part <- ipr_ev(coverage_band = list(value = "segment", confidence = "high"), materiality_price_wedge = list(value = 0.05, confidence = "high"))
  grant <- ipr_rec("G", "capital_grant", evidence = part); loan <- ipr_rec("L", "concessional_loan", evidence = part)
  offt <- ipr_rec("O", "long_term_offtake", evidence = part)
  one <- ips_score_cell(ctx, list(grant), onto)$summary$strength
  two <- ips_score_cell(ctx, list(grant, loan), onto)$summary$strength
  both <- ips_score_cell(ctx, list(grant, offt), onto)$summary$strength
  stacked_or <- ips_score_cell(ctx, list(grant, loan), with_rev(combine_within_constraint = "noisy_or"))$summary$strength
  expect_equal(two, max(one, ips_score_cell(ctx, list(loan), onto)$summary$strength), tolerance = 1e-9)
  expect_gt(stacked_or, two)
  expect_gt(both, one)
})

test_that("coherence: upstream protection against a supported downstream stage is a documented conflict and does not move strength", {
  need <- ipr_need(high_capital_cost = 1)
  ctx <- ipr_ctx(stage = "Assembly", need = need)
  tariff <- ipr_rec("T", "import_tariff_or_restriction", cells = list(c("Batteries", "Components")))
  grant <- ipr_rec("G", "capital_grant")
  cl <- ips_score_cell(ctx, list(tariff, grant), onto)
  expect_identical(cl$summary$coherence_class, "documented_conflict")
  expect_true("upstream_protection_vs_downstream_support" %in% cl$coherence$rule_id)
  alone <- ips_score_cell(ctx, list(grant), onto)
  expect_equal(cl$summary$strength, alone$summary$strength)
})

test_that("coherence: positive complementarity is never credited", {
  expect_false(any(onto$interactions$interaction_type == "positive_complementarity"))
})

test_that("gateways: protection without demand or learning potential is unmet; deployment support without grid access is unmet", {
  need <- ipr_need(import_price_competition = 0.6, demand_creation = 0.4)
  ctx <- ipr_ctx(maturity = "mature", need = need)
  cl <- ips_score_cell(ctx, list(ipr_rec("T", "import_tariff_or_restriction")), onto)
  st <- setNames(cl$gateways$status, cl$gateways$requirement_id)
  expect_identical(st[["protection_needs_learning_potential"]], "unmet")
  expect_identical(st[["protection_needs_demand"]], "unmet")
  dep <- ipr_ctx(stage = "Deployment", maturity = "mature", need = ipr_need(network_coordination = 0.5, demand_creation = 0.5))
  cd <- ips_score_cell(dep, list(ipr_rec("C", "price_floor_cfd", cells = list(c("Batteries", "Deployment")))), onto)
  expect_identical(cd$gateways$status[cd$gateways$requirement_id == "deployment_needs_network"], "unmet")
})

test_that("gateways: an established demand base meets the demand requirement", {
  ctx <- ipr_ctx(maturity = "scale_up", need = ipr_need(import_price_competition = 0.6, demand_creation = 0.4), demand_base = "established")
  cl <- ips_score_cell(ctx, list(ipr_rec("T", "trade_remedy")), onto)
  expect_identical(cl$gateways$status[cl$gateways$requirement_id == "protection_needs_demand"], "met")
})

test_that("interoperability: China is not assessed; a content rule against a strong partner may undermine it", {
  partners <- data.frame(country = "KOR", tech = "Batteries", stage = "Assembly", competitive_position = "leader", stringsAsFactors = FALSE)
  chn <- ips_score_cell(ipr_ctx(country = "CHN", partners = partners), list(ipr_rec("X", "domestic_content_rule", country = "CHN")), onto)
  expect_identical(chn$summary$interop_class, "not_assessed")
  usa <- ips_score_cell(ipr_ctx(partners = partners), list(ipr_rec("X", "domestic_content_rule")), onto)
  expect_identical(usa$summary$interop_class, "may_undermine")
  incl <- ipr_rec("X", "domestic_content_rule", evidence = ipr_ev(partner_treatment = list(value = "partner_inclusive", confidence = "high")))
  expect_false(identical(ips_score_cell(ipr_ctx(partners = partners), list(incl), onto)$summary$interop_class, "may_undermine"))
})

test_that("evidence layer: categories follow the Evidence Base rule and a gap never changes strength", {
  d <- data.frame(evidence_class = c("causal", "causal"), assessment = c("favourable", "favourable"), study_id = c("a", "b"))
  expect_identical(ips_eb_categorize(d), "supported")
  expect_identical(ips_eb_categorize(d[1, ]), "conditional")
  expect_identical(ips_eb_categorize(d[0, ]), "evidence_gap")
  d$assessment[2] <- "null"; expect_identical(ips_eb_categorize(d), "mixed")
  lk <- ips_evidence_lookup(onto$evidence, "circularity_mandate", "_any", "mature")
  expect_identical(lk$category_all, "evidence_gap")
  ctx <- ipr_ctx(need = ipr_need(high_capital_cost = 1))
  o2 <- onto; o2$evidence <- NULL
  expect_equal(ips_score_cell(ctx, list(ipr_rec("G", "capital_grant")), onto)$summary$strength,
               ips_score_cell(ctx, list(ipr_rec("G", "capital_grant")), o2)$summary$strength)
})

test_that("delivery: reversal risk is judged once, under political durability", {
  ctx <- ipr_ctx(need = ipr_need(learning_curve_cost = 1))
  hi <- ips_score_policy(ipr_rec("P", "production_incentive", evidence = ipr_ev(reversal_risk = list(value = "high", confidence = "high"))), ctx, onto)
  lo <- ips_score_policy(ipr_rec("P", "production_incentive", evidence = ipr_ev(reversal_risk = list(value = "low", confidence = "high"))), ctx, onto)
  expect_equal(hi$subscores$certainty$score, lo$subscores$certainty$score)
  expect_lt(hi$subscores$political_durability$score, lo$subscores$political_durability$score)
})
