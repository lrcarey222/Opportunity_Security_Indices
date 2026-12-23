# NEIS integration (R/neis_integration, scripts/neis_integration): the contract between the Explorer, Capability Space, Atlas and
# PAM, the links and feedback on disk, and one portfolio re-solved from scratch.

ni_t_root <- function() normalizePath(test_path("..", ".."), winslash = "/", mustWork = TRUE)
ni_t_env <- local({ e <- new.env(parent = globalenv()); for (d in c("portfolio", "neis_integration")) for (f in sort(list.files(file.path(ni_t_root(), "R", d), "\\.R$", full.names = TRUE))) sys.source(f, e); e })
attach(ni_t_env, name = "ni_t_env", warn.conflicts = FALSE); withr::defer(detach("ni_t_env"), teardown_env())
P <- function(...) file.path(ni_t_root(), ...); Y <- function(...) yaml::read_yaml(P(...)); J <- function(...) jsonlite::fromJSON(P(...), simplifyVector = FALSE)
C <- function(...) utils::read.csv(P(...), stringsAsFactors = FALSE, na.strings = c("", "NA"), check.names = FALSE); CF <- "config/neis_integration/usa_batteries"; O <- "outputs/neis_integration/usa_batteries"
md5 <- function(p) { x <- readBin(p, "raw", file.size(p)); tf <- tempfile(); on.exit(unlink(tf)); writeBin(x[x != as.raw(13)], tf); unname(tools::md5sum(tf)) }
module <- Y("config/neis_integration/module.yml"); chain <- Y(CF, "chain.yml"); ids <- names(chain$capabilities)

test_that("information flows forward, every variable has one owner, and a broken contract is caught", {
  expect_equal(nrow(ni_check_edges(module)), 0); expect_equal(nrow(ni_check_sources(C("config/neis_integration/authoritative_sources.csv"), module)), 0)
  bad <- module; bad$edges <- c(bad$edges, list(list(from = "feedback", to = "links"))); expect_match(ni_check_edges(bad)$problem, "backwards")
  a <- C("config/neis_integration/authoritative_sources.csv"); expect_true(any(ni_check_sources(rbind(a, a[1, ]), module)$problem == "more than one owner"))
  for (e in module$edges) expect_true(file.exists(P(e$script)), info = e$script)
})

test_that("no upstream module, link script or PAM dataset script reads the feedback", {
  f <- c("scripts/neis_integration/01_build_links.R", "scripts/neis_integration/02_run_portfolios.R", "scripts/59_build_portfolio_graphite_dataset.R", "scripts/61_build_portfolio_battery_chain.R",
         list.files(P("R/portfolio"), "\\.R$"), list.files(P("R/strategic_position"), "\\.R$"))
  f <- ifelse(file.exists(P(f)), P(f), ifelse(file.exists(P("R/portfolio", f)), P("R/portfolio", f), P("R/strategic_position", f))); txt <- stats::setNames(lapply(f, readLines, warn = FALSE), basename(f))
  expect_length(ni_check_no_feedback_read(txt), 0)
  expect_equal(ni_check_no_feedback_read(list(x = "outputs/neis_integration/usa_batteries/feedback/current.json")), "x")
  expect_false(any(grepl("feedback", vapply(module$sources, function(s) s$path, character(1)))))
})

test_that("links were built from the inputs on disk", {
  m <- J(O, "links/manifest.json"); for (x in m$inputs) expect_identical(md5(P(x$path)), x$md5, info = paste(x$id, "changed: rerun scripts/neis_integration/01_build_links.R"))
  b <- J("dashboard/country-memos/USA/brief.facts.json"); expect_equal(nrow(ni_check_release(b, J("dashboard/public/data/posture/manifest.json"))), 0)
})

test_that("shared identifiers cover PAM's seven steps and reach its dataset", {
  cp <- C("config/portfolio/pilot_battery_chain/capabilities.csv"); cl <- C(O, "links/capability_links.csv"); iv <- C("config/portfolio/pilot_battery_chain/interventions.csv"); il <- C(O, "links/instrument_links.csv")
  expect_setequal(cp$capability_id, ids); m <- match(cp$capability_id, cl$pam_capability)
  expect_identical(cp$stage_id, cl$aib_stage[m]); expect_identical(cp$strategic_choice, cl$aib_choice[m])
  d <- iv[grepl("_DOM_CFD$|_ALLY_OFFTAKE$|_STOCKPILE$", iv$intervention_id), ]; expect_equal(d$authority_ends, il$last_signing_year[match(ni_family_of(d), il$pam_kind)])
})

test_that("the pinned copy of the capability activities agrees with the module's own file once that lands", {
  own <- module$sources$cap_mapping$path; skip_if_not(file.exists(P(own)), "the Capability module's battery extension is not on this branch")
  a <- Y(own)$activities; b <- Y(module$sources$cap_mapping$snapshot)$activities; pick <- function(x, i) Filter(function(z) z$id == i, x)[[1]]$requires
  key <- function(r) sort(vapply(r, function(z) paste(z$cap, z$need), character(1))); for (i in vapply(b, function(x) x$id, character(1))) expect_identical(key(pick(a, i)), key(pick(b, i)), info = i)
})

test_that("a strategic choice never sets a coverage number", {
  p <- Y(CF, "portfolios.yml")$portfolios; w <- c("secure", "catch_up", "preserve", "partner", "deploy")
  for (x in p) expect_false(any(tolower(unlist(x)) %in% w)); src <- unlist(lapply(P(c("R/neis_integration/ni_evaluate.R", "scripts/neis_integration/02_run_portfolios.R")), readLines, warn = FALSE))
  expect_false(any(grepl("aib_choice|strategic_choice|aib_posture", src)))
})

test_that("a blank allied capacity is not measured, and gross capacity is not supply for US buyers", {
  expect_equal(ni_supply_reading("covered", NA), "not measured"); expect_equal(ni_supply_reading("gap", 0.017), "gap")
  s <- C(O, "links/supply_ladder.csv"); g <- s[s$pam_capability == "US_GRAPHITE", ]; g <- g[order(g$rung_order), ]
  expect_true(g$value_2035[1] > 3 * g$value_2035[2]); expect_equal(g$value_2035[g$rung == "Reaching the United States"], 73.8); expect_true(is.na(g$value_2035[g$rung == "Qualified and contracted"]))
})

test_that("engine additions change nothing by default", {
  expect_equal(pm_contract_years(list()), 15); lc <- list(b = -0.1, by_capability = list(X = list(b = 0)))
  expect_equal(pm_learning_for(lc, "X")$b, 0); expect_equal(pm_learning_for(lc, "Y")$b, -0.1)
})

test_that("learning: no doubling, no fall; counting today's plants slows it; support left for the nth plant never rises", {
  bc <- Y("config/portfolio/pilot_us/battery_chain.yml"); p <- bc$plants$cells_nmc_us; f <- function(...) ni_after_support(p, p$price, ...)
  l <- list(b = -0.113, opex_learning_annual = 0, opex_learning_years = 0); expect_equal(f(modifyList(l, list(b = 0)), k = 8)$full_cost, f(l, k = 1)$full_cost)
  expect_equal(f(l, k = 2)$running_cost / f(l, k = 1)$running_cost, 2^-0.113, tolerance = 0.02); expect_gt(f(l, k = 8, base = 10)$full_cost, f(l, k = 8)$full_cost)
  t <- C(O, "assessment/taper.csv"); expect_true(all(t$gap_8th <= t$gap_1st + 1e-6)); expect_true(all(t$support[t$learning_case == "evidence_only" & !grepl("^US_CELLS", t$pam_capability) & t$gap_1st > 0] == "stays"))
})

test_that("authority dates are read as last signing years and unknown stays unknown", {
  expect_equal(ni_expiry_year("date: 2028-10-01; rule: x"), 2028); expect_true(is.na(ni_expiry_year(NULL))); expect_true(is.na(ni_expiry_year("no date")))
  il <- C(O, "links/instrument_links.csv"); expect_true(all(il$legal_finding %in% c("existing", "existing_with_limits", "not_shown", "new_law", "new_money"))); expect_true(all(il$legal_review == "none"))
  m <- C(O, "links/money.csv"); expect_false(any(m$usable_as_budget & m$measure %in% c("statutory_ceiling", "remaining_authority", "budget_request", "historical_deployment")))
})

test_that("solved portfolios are complete, optimal and from these inputs; the central case matches the corrected memo model", {
  r <- C(O, "portfolios/runs.csv"); pf <- Y(CF, "portfolios.yml"); m <- J(O, "portfolios/run_manifest.json"); want <- unlist(lapply(pf$runs, function(x) outer(unlist(x$cases), unlist(x$portfolios), paste)))
  expect_setequal(paste(r$case, r$portfolio), want); expect_true(all(r$status == "optimal")); expect_false(any(r$time_limited)); expect_identical(m$inputs_id, J(O, "links/manifest.json")$inputs_id)
  expect_identical(m$portfolios_md5, md5(P(CF, "portfolios.yml"))); for (f in names(m$engine)) expect_identical(md5(P(f)), m$engine[[f]], info = paste(f, "changed: rerun 02_run_portfolios.R"))
  s <- C(O, "pam_faults/states.csv"); s <- s[s$state == "corrected", ]; v <- function(p) r[r$case == "central" & r$portfolio == p, ]
  expect_equal(v("high_cover")$fiscal_pv, s$fiscal_pv[s$scenario == "CELLS80_2035"], tolerance = 1e-3); expect_equal(v("half_cover")$fiscal_pv, s$fiscal_pv[s$scenario == "CELLS50_2035"], tolerance = 1e-3)
  expect_equal(v("mixed")$coverage_cells_min, s$coverage_min[s$scenario == "B500_2035"], tolerance = 1e-3)
})

test_that("the four faults explain the whole move from commit 11afa2d9", {
  a <- C(O, "pam_faults/attribution.csv"); for (s in unique(a$scenario)) { d <- a[a$scenario == s, ]; expect_equal(sum(d$effect_average), d$corrected[1] - d$all_faults[1], tolerance = 1e-6) }
  expect_equal(a$all_faults[a$scenario == "CELLS80_2035"][1], 12823.84, tolerance = 1e-4)
})

test_that("recorded limits bind: no contract after its power ends, no family without a shown power", {
  p <- C(O, "portfolios/projects.csv"); il <- C(O, "links/instrument_links.csv"); x <- p[p$case == "existing_law_atlas", ]
  if (nrow(x)) { expect_true(all(x$start_year <= il$last_signing_year[match(x$family, il$pam_kind)])); expect_false(any(x$family %in% c("offtake", "allied_jv", "cells"))) }
  r <- C(O, "portfolios/runs.csv"); g <- function(cs, pf) r$coverage_cells_min[r$case == cs & r$portfolio == pf]; expect_lte(g("existing_law_atlas", "existing_law_funded"), g("central", "existing_law_funded") + 1e-6)
})

test_that("objectives stay separate, and induced investment never exceeds the total", {
  o <- C(O, "assessment/objectives.csv"); expect_false(any(grepl("score|composite|weighted|index", names(o)))); expect_true(all(o$investment_induced <= o$investment_expected + 1e-6))
  expect_equal(o$capability_stand_alone + o$capability_keep_running + o$capability_stop, o$capability_us_plants, tolerance = 1e-6)
  h <- data.frame(a = c(1, 2, 2), cost = c(1, 1, 3)); expect_equal(ni_not_dominated(h, "a", "cost"), c(FALSE, TRUE, FALSE))
})

test_that("the matching matrix reads strength from PAM and permission from the Atlas", {
  expect_equal(ni_match_reading(TRUE, "existing_with_limits"), "existing power, tighter terms"); expect_equal(ni_match_reading(FALSE, "existing"), "too weak alone"); expect_equal(ni_match_reading(NA, "new_law"), "needs a new law")
  m <- C(O, "assessment/matching.csv"); expect_true(all(m$reading[!m$reaches_even_odds] == "too weak alone")); expect_equal(nrow(m), 8 * 7)
})

test_that("support for one plant reproduces the battery memo on PAM's own terms", {
  bc <- Y("config/portfolio/pilot_us/battery_chain.yml"); d <- C("docs/portfolio/pam_battery_memo/data/economics_minimum_support.csv"); d <- d[d$plant == "LFP cathode" & d$basis == "untariffed" & d$target_p == 0.5, ]
  x <- ni_support_on_terms(bc$plants$cathode_lfp_us, list(cf = bc$packages$counterfactual_eam, loan = bc$packages$loan_eam), bc$response, bc$learning, list(years = 15, credit_rate = bc$credit_rate))
  for (t in list(c("loan_and_price", "Loan + price contract"), c("price_contract", "Price contract only"))) { a <- x[x$tool == t[1], ]; b <- d[d$tool == t[2], ]; expect_equal(a$setting, b$setting, tolerance = 2e-3); expect_equal(a$cost_new_m, b$fed_pv_new_m, tolerance = 2e-2) }
})

test_that("feedback is versioned, current and never overwritten", {
  ix <- J(O, "feedback/index.json"); cur <- J(O, "feedback/current.json"); expect_identical(ix$current, cur$release_id); expect_identical(cur$inputs_id, J(O, "links/manifest.json")$inputs_id); expect_identical(cur$schema, module$feedback_schema)
  for (r in ix$releases) expect_identical(md5(P(O, "feedback/releases", paste0(r$release_id, ".json"))), r$md5, info = r$release_id)
  expect_setequal(vapply(cur$capabilities, function(x) x$pam_capability, character(1)), ids); am <- J(O, "assessment/manifest.json"); for (t in am$tables) expect_identical(md5(P(O, "assessment", t$file)), t$md5, info = paste(t$file, "edited by hand"))
})

test_that("sources that copy PAM are declared, so agreement with them is not counted as confirmation", {
  f <- vapply(module$not_independent, function(x) x$file, character(1)); expect_true(any(grepl("us_battery_chain_facilities", f))); expect_true(any(grepl("pcam.par", f)))
})

test_that("a portfolio re-solved from the dataset gives the stored answer", {
  skip_if_not_installed("highs"); d <- P("config/portfolio/pilot_battery_chain"); fs <- list.files(d, "\\.csv$", full.names = TRUE)
  x <- stats::setNames(lapply(fs, function(f) utils::read.csv(f, colClasses = "character", na.strings = "", check.names = FALSE)), sub("\\.csv$", "", basename(fs))); data <- pm_coerce(x[intersect(names(x), names(pm_schema()))])
  pf <- Y(CF, "portfolios.yml"); cfg <- Y("config/portfolio/scenarios_pilot_battery_chain.yml"); q <- pf$portfolios$buy_and_store; sc <- ni_scenario(cfg, q, pf$cases$central, data$interventions, pf$existing_law)
  data$interventions <- data$interventions[data$interventions$intervention_id %in% ni_portfolio_options(data$interventions, q$options), ]; z <- ni_read_run(pm_run(data, sc, duals = FALSE), data, sc, list(case = "central", portfolio = "buy_and_store"))$run
  r <- C(O, "portfolios/runs.csv"); r <- r[r$case == "central" & r$portfolio == "buy_and_store", ]; expect_equal(z$fiscal_pv, r$fiscal_pv, tolerance = 2e-3); expect_equal(z$coverage_cells_min, r$coverage_cells_min, tolerance = 2e-3)
})
