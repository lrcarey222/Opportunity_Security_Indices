# NEIS integration (R/neis_integration, scripts/neis_integration): the contract between the Explorer, Capability Space, Atlas and
# PAM, the links and feedback on disk, and one portfolio re-solved from scratch.

ni_t_root <- function() normalizePath(test_path("..", ".."), winslash = "/", mustWork = TRUE)
ni_t_env <- local({ e <- new.env(parent = globalenv()); for (d in c("portfolio", "neis_integration")) for (f in sort(list.files(file.path(ni_t_root(), "R", d), "\\.R$", full.names = TRUE))) sys.source(f, e); e })
sys.source(file.path(ni_t_root(), "scripts/neis_integration/_common.R"), ni_t_env)   # readers and ni_build_links
attach(ni_t_env, name = "ni_t_env", warn.conflicts = FALSE); withr::defer(detach("ni_t_env"), teardown_env())
P <- function(...) file.path(ni_t_root(), ...); Y <- function(...) yaml::read_yaml(P(...)); J <- function(...) jsonlite::fromJSON(P(...), simplifyVector = FALSE)
C <- function(...) utils::read.csv(P(...), stringsAsFactors = FALSE, na.strings = c("", "NA"), check.names = FALSE); CF <- "config/neis_integration/usa_batteries"; O <- "outputs/neis_integration/usa_batteries"
md5 <- function(p) { x <- readBin(p, "raw", file.size(p)); tf <- tempfile(); on.exit(unlink(tf)); writeBin(x[x != as.raw(13)], tf); paste0("md5:", unname(tools::md5sum(tf))) }   # hashes are stored with a prefix: a bare one looks like an API key to the secret scan
module <- Y("config/neis_integration/module.yml"); chain <- Y(CF, "chain.yml"); ids <- names(chain$capabilities)

test_that("information flows forward, every variable has one owner, and a broken contract is caught", {
  expect_equal(nrow(ni_check_edges(module)), 0); expect_equal(nrow(ni_check_sources(C("config/neis_integration/authoritative_sources.csv"), module)), 0)
  bad <- module; bad$edges <- c(bad$edges, list(list(from = "feedback", to = "links"))); expect_match(ni_check_edges(bad)$problem, "backwards")
  a <- C("config/neis_integration/authoritative_sources.csv"); expect_true(any(ni_check_sources(rbind(a, a[1, ]), module)$problem == "more than one owner"))
  for (e in module$edges) expect_true(file.exists(P(e$script)), info = e$script)
})

test_that("nothing upstream reads a result of this integration", {
  files <- function(dirs) unlist(lapply(dirs, function(d) list.files(P(d), "\\.(R|py|mjs|js|ts|tsx|ya?ml)$", recursive = TRUE, full.names = TRUE))); rel <- function(f) sub(paste0(P(), "/"), "", f, fixed = TRUE)
  f <- c(files(c("R", "scripts", "src", "subnational/scripts", "subnational/config", "config", "dashboard/scripts", "dashboard/src")), list.files(P(), "\\.R$", full.names = TRUE)); f <- f[!grepl("/(R|scripts|config)/neis_integration/|/node_modules/|/__tests__/", f)]; expect_gt(length(f), 400)
  shown <- c("dashboard/src/posture/BuildHereSection.tsx", "dashboard/src/posture/portfolioFeedback.ts",   # the panel that shows the feedback, and the file that fetches it for the panel
             "scripts/method_note/build.py", "scripts/method_note/check_facts.py")   # the methodology note: one writes results into the document, the other checks its wording
  texts <- stats::setNames(lapply(f, readLines, warn = FALSE), rel(f))
  expect_setequal(ni_check_no_feedback_read(texts, allowed = "scripts/61_build_portfolio_battery_chain.R"), shown)
  other <- texts[!startsWith(names(texts), "scripts/method_note/")]; expect_identical(names(other)[vapply(other, function(x) any(grepl("method_note|how_neis_thinks", x, useBytes = TRUE)), logical(1))], character(0))   # nothing may read the note back
  expect_identical(ni_check_no_feedback_read(list("scripts/x.R" = "list.files(file.path(root, 'outputs', 'neis_integration'), 'objectives', recursive = TRUE)"), allowed = character(0)), "scripts/x.R")
  own <- function(x, stages) ni_check_no_feedback_read(stats::setNames(list(readLines(P("scripts/neis_integration", x), warn = FALSE)), x), stages)
  expect_length(own("01_build_links.R", c("feedback", "assessment", "portfolios")), 0); expect_length(own("02_run_portfolios.R", c("feedback", "assessment")), 0); expect_length(own("03_assess.R", "feedback"), 0)
  expect_identical(ni_check_no_feedback_read(list("dashboard/src/posture/derive.ts" = "import { useFeedbackSteps } from './portfolioFeedback.ts';"), allowed = character(0)), "dashboard/src/posture/derive.ts")   # a scoring file may not import it either
  way <- list(a = "read_link('../assessment/objectives.csv')", b = "file.path(dirname(link_dir), 'assessment', 'objectives.csv')", c = "ni_out(file.path(\"feedback\", \"current.json\"))", d = "list.files(ni_out(), recursive = TRUE)"); expect_setequal(ni_check_no_feedback_read(way), names(way))
  bad <- list(path = "outputs/neis_integration/usa_batteries/feedback/current.json", pieces = c("file.path('outputs', 'neis_integration',", "  'usa_batteries', 'assessment', 'objectives.csv')"), helper = "ni_out(\"portfolios\", \"runs.csv\")", explorer = "public/data/portfolio-feedback/usa-batteries.json")
  expect_setequal(ni_check_no_feedback_read(bad), names(bad)); expect_length(ni_check_no_feedback_read(list(links = "outputs/neis_integration/usa_batteries/links/manifest.json", cfg = "config/neis_integration/usa_batteries/portfolios.yml")), 0)
  expect_false(any(grepl("feedback|outputs/neis_integration", vapply(module$sources, function(s) s$path, character(1)))))
})

test_that("links on disk are what the current sources give", {
  m <- J(O, "links/manifest.json"); for (x in m$inputs) expect_identical(md5(P(x$path)), x$md5, info = paste(x$id, "changed: rerun scripts/neis_integration/01_build_links.R"))
  expect_length(m$tables, 7); expect_no_error(ni_require_inputs(m)); bad <- m; bad$inputs[[1]]$md5 <- "md5:0"; expect_error(ni_require_inputs(bad), "changed since the links were built"); bad <- m; bad$tables[[1]]$md5 <- "md5:0"; expect_error(ni_require_inputs(bad), "changed after it was written")
  capture.output(new <- ni_build_links(ni_yaml(P("config/neis_integration/module.yml")))); tf <- withr::local_tempfile(fileext = ".csv")
  for (k in names(new)) { ni_write(new[[k]], tf); expect_equal(C(O, "links", paste0(k, ".csv")), utils::read.csv(tf, stringsAsFactors = FALSE, na.strings = c("", "NA"), check.names = FALSE), info = k) }
})

test_that("a number typed here that has another owner must match the owner", {
  bc <- Y("config/portfolio/pilot_us/battery_chain.yml"); pr <- Y(CF, "parameters.yml"); vt <- Y(CF, "portfolios.yml")$value_test; cv <- bc$vehicles$value_added_usd; e <- ni_yaml(P(module$sources$evidence_params$path))$parameter_registry; e <- stats::setNames(e, vapply(e, function(x) x$parameter_id, character(1)))
  f <- function(l = bc$learning, v = vt) ni_check_owned_values(pr, e, l, bc$trade$cutoff_probability_annual, v, cv); expect_equal(nrow(f()), 0); cv <- 15000; expect_equal(nrow(f()), 1); cv <- bc$vehicles$value_added_usd
  law <- Y(CF, "portfolios.yml")$existing_law; ins <- Y(CF, "instruments.yml"); expect_equal(nrow(ni_check_law_limits(law, ins)), 0); expect_equal(ni_check_law_limits(modifyList(law, list(contract_years = 12)), ins)$id, "contract_years"); expect_equal(ni_check_law_limits(modifyList(law, list(matching_loan_share = 0.5)), ins)$id, "loan_share_max")
  open <- ins; open$families$materials$powers[[1]]$contract_years_max <- NULL; expect_equal(nrow(ni_check_law_limits(law, open)), 1)
  expect_true(any(grepl(sprintf("at %.2f%%", 100 * law$osc_subsidy_rate), readLines(P("data/institutional_atlas/institutions.yml"), warn = FALSE), fixed = TRUE)))   # the Atlas holds this rate only as text
  expect_gt(nrow(f(l = modifyList(bc$learning, list(b = -0.2)))), 0); expect_equal(nrow(f(v = modifyList(vt, list(pam_cutoff_odds = 0.1)))), 1)
  s <- C(O, "links/supply_ladder.csv"); g <- function(id) s$value_2035[s$pam_capability == id & s$rung == "Counted by PAM as partner supply"]; expect_equal(g("US_GRAPHITE"), bc$baseline$central$graphite[["par"]][["2035"]]); expect_equal(g("US_CELLS_NMC"), 10.4)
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
  expect_identical(g$rung[1], "Gross capacity outside China"); expect_true(g$value_2035[1] > 3 * g$value_2035[2]); expect_equal(g$value_2035[g$rung == "Reaching the United States"], 73.8); expect_true(is.na(g$value_2035[g$rung == "Qualified and contracted"]))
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
  il <- C(O, "links/instrument_links.csv"); expect_true(all(il$legal_finding %in% c("existing", "existing_with_limits", "existing_unsettled", "not_shown", "new_law", "new_money"))); expect_true(all(il$legal_review == "none"))
  expect_equal(il$last_signing_year, pmin(il$power_end, il$money_end, na.rm = TRUE))   # signing stops when the power or the money does, whichever is first
})

test_that("only a current, unrestricted balance counts as money, and every power has a money record", {
  m <- C(O, "links/money.csv"); ins <- Y(CF, "instruments.yml"); expect_true(all(m$measure[m$usable_as_budget] %in% c("available_funding", "credit_subsidy_available"))); expect_false(any(m$usable_as_budget & grepl("old or restricted", m$reading)))
  a <- m[m$reading == "appropriated, balance not recorded", ]; expect_setequal(a$usd_m, c(3300, 5000, 2000)); expect_false(any(a$usable_as_budget))
  expect_equal(nrow(ni_check_money(m, ins)), 0); expect_equal(ni_check_money(m[m$institution != "dod_ibp", ], ins)$id, "dod_ibp")
})

test_that("solved portfolios are complete, optimal and from these inputs; the central case matches the corrected memo model", {
  r <- C(O, "portfolios/runs.csv"); pf <- Y(CF, "portfolios.yml"); m <- J(O, "portfolios/run_manifest.json"); want <- unlist(lapply(pf$runs, function(x) outer(unlist(x$cases), unlist(x$portfolios), paste)))
  expect_setequal(paste(r$case, r$portfolio), want); law <- vapply(r$case, function(k) !is.null(pf$cases[[k]]$law), logical(1)); expect_true(all(r$status == "optimal" | (law & r$status == "infeasible"))); expect_false(any(r$time_limited)); expect_identical(m$inputs_id, J(O, "links/manifest.json")$inputs_id)
  expect_true(ni_require_fresh(m, P(O, "portfolios"), "02_run_portfolios.R")); expect_length(m$tables, 4); expect_gt(length(m$functions), 10)   # tables as written, engine and run set-up as they were
  fm <- J(O, "pam_faults/manifest.json"); expect_true(ni_require_fresh(fm, P(O, "pam_faults"), "05_pam_fault_decomposition.R")); expect_length(fm$tables, 4)
  bad <- m; bad$functions[[1]] <- "md5:0"; expect_error(ni_require_fresh(bad, P(O, "portfolios"), "02"), "changed since the results were made"); expect_true(all(c("config/portfolio/pilot_us/battery_chain_scenarios.yml", "outputs/portfolio/pilot_us/graphite/graphite_demand_paths.csv") %in% names(m$engine))); bad <- m; bad$tables[[1]]$md5 <- "md5:0"; expect_error(ni_require_fresh(bad, P(O, "portfolios"), "02"), "changed after it was written")
  s <- C(O, "pam_faults/states.csv"); s <- s[s$state == "corrected", ]; v <- function(p) r[r$case == "central" & r$portfolio == p, ]
  expect_equal(v("high_cover")$fiscal_pv, s$fiscal_pv[s$scenario == "CELLS80_2035"], tolerance = 1e-3); expect_equal(v("half_cover")$fiscal_pv, s$fiscal_pv[s$scenario == "CELLS50_2035"], tolerance = 1e-3)
  expect_equal(v("mixed")$coverage_cells_min, s$coverage_min[s$scenario == "B500_2035"], tolerance = 1e-3)
})

test_that("every case buys whole US plants, so costs can be compared across learning cases", {
  p <- C(O, "portfolios/projects.csv"); u <- p$units[p$us_offers > 0]; expect_gt(length(u), 50); expect_equal(u, round(u), tolerance = 1e-4)
  iv <- data.frame(intervention_id = c("A_CFD", "A_GRANT", "A_COMMITTED_US", "A_ALLY_OFFTAKE"), delivery = c("domestic", "domestic", "domestic", "sourcing"), n_tranches = 4, tranche_cost_mult = NA); cfg <- Y("config/portfolio/scenarios_pilot_battery_chain.yml")
  o <- ni_scenario(cfg, Y(CF, "portfolios.yml")$portfolios$mixed, list(), iv)$overrides; w <- Filter(function(x) identical(x$column, "tranche_cost_mult"), o); expect_length(w, 1); expect_identical(w[[1]]$id, c("A_CFD", "A_GRANT"))
})

test_that("PAM counts partner precursor once in every case but its own named case, which brings the old treatment back", {
  bc <- Y("config/portfolio/pilot_us/battery_chain.yml"); pf <- Y(CF, "portfolios.yml"); expect_equal(unlist(bc$baseline$central$pcam[["par"]]), c("2030" = 0, "2035" = 0)); expect_false(bc$allied$PCAM_ALLY_OFFTAKE$enabled)
  old <- bc$settings_cases$precursor_twice$set; expect_equal(old[["baseline.central.pcam.par.2030"]], 85); expect_equal(old[["baseline.central.pcam.par.2035"]], 110); expect_true(old[["allied.PCAM_ALLY_OFFTAKE.enabled"]])
  iv <- C("config/portfolio/pilot_battery_chain/interventions.csv"); expect_false(any(c("PCAM_ALLY_OFFTAKE", "PCAM_COMMITTED_PAR") %in% iv$intervention_id))
  named <- Filter(Negate(is.null), lapply(pf$cases, function(k) k$pam_case)); expect_identical(named, list(precursor_twice = "precursor_twice")); expect_true(all(unlist(named) %in% names(bc$settings_cases)))
  r <- C(O, "portfolios/runs.csv"); f <- function(cs, p) r$fiscal_pv[r$case == cs & r$portfolio == p]; expect_gt(f("central", "high_cover"), 1.02 * f("precursor_twice", "high_cover")); expect_gt(f("central", "half_cover"), f("precursor_twice", "half_cover")); expect_lt(f("central", "half_cover"), 1.05 * f("precursor_twice", "half_cover")); expect_equal(f("precursor_twice", "car_output") / f("central", "car_output"), 1 / 3, tolerance = 0.05)   # a third of the cost, as EG-17 says
  s <- C(O, "portfolios/stages.csv"); s <- s[s$portfolio == "no_new_money" & s$pam_capability == "US_PCAM", ]; expect_true(all(s$coverage[s$case != "precursor_twice"] < 0.05)); w <- s[s$case == "precursor_twice", ]; own <- s$trusted_supply[s$case == "central"]; expect_equal(own + (w$trusted_supply - own) / bc$crisis_survival_partner, 89, tolerance = 1e-6); expect_equal(w$coverage, (own + bc$crisis_survival_partner * (89 - own)) / w$demand, tolerance = 1e-6)   # 89 kt was counted until 2026-12-28; partner trade now arrives at the crisis delivery rate, so 95% of need became 86%
  k <- C(O, "portfolios/stages.csv"); k <- k[k$case == "central" & k$portfolio == "no_new_money", ]; g <- Filter(function(x) x$id == "EG-17", Y(CF, "evidence_gaps.yml")$gaps)[[1]]$effect
  for (t in sprintf(c("%.0f%% of precursor need", "%.0f%% of nickel cathode need"), 100 * k$coverage[match(c("US_PCAM", "US_CAM_NMC"), k$pam_capability)])) expect_true(grepl(t, g, fixed = TRUE), info = t)
})

test_that("PAM's stored results and the central case agree with no special case", {
  s <- C("outputs/portfolio/pilot_battery_chain/scenario_summary.csv"); r <- C(O, "portfolios/runs.csv"); r <- r[r$case == "central", ]; p <- function(x) s$fiscal_pv[s$scenario == x]; f <- function(x) r$fiscal_pv[r$portfolio == x]
  expect_equal(f("half_cover"), p("CELLS50_2035"), tolerance = 1e-3); expect_equal(f("high_cover"), p("CELLS80_2035"), tolerance = 1e-3)
  expect_equal(f("car_output"), p("EVLOSS30_2035"), tolerance = 0.02); expect_equal(f("value_led"), p("EVVALUE_EXPECTED_2035"), tolerance = 0.02)   # PAM may buy part of a precursor plant, this integration only whole ones
})

test_that("the seven corrections explain the whole move from commit 11afa2d9", {
  a <- C(O, "pam_faults/attribution.csv"); for (s in unique(a$scenario)) { d <- a[a$scenario == s, ]; expect_equal(sum(d$effect_average), d$corrected[1] - d$all_faults[1], tolerance = 1e-6) }
  expect_equal(a$all_faults[a$scenario == "CELLS80_2035"][1], 12823.84, tolerance = 1e-4); expect_equal(sum(a$scenario == "CELLS80_2035"), 7)
})

test_that("each reading of the law binds: nothing signed after its power or money ends, no family it leaves out, and a wider reach never does worse", {
  p <- C(O, "portfolios/projects.csv"); il <- C(O, "links/instrument_links.csv"); pf <- Y(CF, "portfolios.yml"); r <- C(O, "portfolios/runs.csv"); law <- Filter(function(k) !is.null(k$law), pf$cases); expect_gt(length(law), 5)
  for (cs in names(law)) { rd <- pf$law_readings[[law[[cs]]$law]]; x <- p[p$case == cs & !p$follows_unaided, ]; expect_false(any(x$family %in% unlist(rd$excluded)), info = cs)
    now <- x$portfolio %in% c("existing_law_label", "existing_law_lapse") | identical(rd$sign_until, "money"); k <- match(x$family, il$pam_kind); end <- ifelse(now, il$last_signing_year[k], il$power_end[k]); expect_true(all(is.na(end) | x$start_year <= end), info = cs) }
  g <- function(cs, k = "existing_law_funded") r$coverage_cells_min[r$case == cs & r$portfolio == k]; e <- 2e-3
  expect_gte(g("law_us") + e, g("law_stockpile")); expect_gte(g("law_us_allied") + e, g("law_us")); expect_gte(g("law_us_cells") + e, g("law_us")); expect_gte(g("law_all") + e, g("law_us_allied")); expect_gte(g("law_us_longer") + e, g("law_us")); expect_gte(g("law_us") + e, g("law_us_2029"))
  expect_gte(g("law_all") + e, g("law_all", "existing_law_label")); expect_gte(g("law_all", "existing_law_label") + e, g("law_all", "existing_law_lapse"))
})

test_that("the lasting-plants portfolio follows its rule: a first plant outlives support on measured learning, and US demand has room for one", {
  co <- C(O, "assessment/competitiveness.csv"); co <- co[co$price_basis == "untariffed" & co$learning_case == "evidence_only", ]; ok <- co$plant[co$after_support_first != "stops" & co$us_room_new_plants >= 1]
  prog <- unlist(lapply(chain$capabilities, function(x) stats::setNames(unlist(x$programmes), unlist(x$plants)))); names(prog) <- unlist(lapply(chain$capabilities, function(x) unlist(x$plants)))
  d <- Y(CF, "portfolios.yml")$portfolios$durable_plants; expect_setequal(unlist(d$plants), unname(prog[ok]))
  b <- C(O, "assessment/built_plants.csv"); b <- b[b$portfolio == "durable_plants", ]; expect_true(all(b$units == 1 | b$us_offers == 1)); expect_false(any(b$after_support == "stops")); expect_setequal(unique(b$plant), ok)
  p <- C(O, "portfolios/projects.csv"); expect_identical(unique(p$portfolio[grepl("^(LI|CAMN)_DOM_CFD", p$intervention_id)]), "durable_plants")   # the page says no security portfolio funds them
})

test_that("objectives stay separate, and induced investment never exceeds the total", {
  o <- C(O, "assessment/objectives.csv"); expect_false(any(grepl("score|composite|weighted|index", names(o)))); expect_true(all(o$investment_induced <= o$investment_expected + 1e-6))
  expect_equal(o$capability_stand_alone + o$capability_keep_running + o$capability_stop, o$capability_us_plants, tolerance = 1e-6)
  h <- data.frame(a = c(1, 2, 2), cost = c(1, 1, 3)); expect_equal(ni_not_dominated(h, "a", "cost"), c(FALSE, TRUE, FALSE))
})

test_that("with no policy, nothing is added: supply with and without agree, and no car output is credited", {
  b <- C(O, "assessment/baseline_vs_induced.csv"); r <- C(O, "portfolios/runs.csv"); z <- paste(r$case, r$portfolio)[r$portfolio == "no_new_money"]; expect_gt(length(z), 5)
  x <- b[paste(b$case, b$portfolio) %in% z, ]; expect_equal(x$supply_added, rep(0, nrow(x))); expect_true(all(x[, c("us_capacity_built", "us_capacity_induced", "allied_contracted", "stockpile_bought")] == 0))
  o <- C(O, "assessment/objectives.csv"); o <- o[o$portfolio == "no_new_money", ]; expect_equal(o$security_ev_output_protected, rep(0, nrow(o))); expect_equal(o$security_ev_output_protected_shared, rep(0, nrow(o)))
})

test_that("the matching matrix reads strength from PAM and permission from the Atlas", {
  expect_equal(ni_match_reading(TRUE, "existing_with_limits"), "existing power, tighter terms"); expect_equal(ni_match_reading(FALSE, "existing"), "too weak alone"); expect_equal(ni_match_reading(NA, "new_law"), "needs a new law")
  m <- C(O, "assessment/matching.csv"); expect_true(all(m$reading[!m$reaches_even_odds] == "too weak alone")); expect_equal(nrow(m), 8 * 7)
  k <- !is.na(m$setting_clock_from_signing); expect_true(all(m$setting_clock_from_signing[k] >= m$setting_recorded_terms[k])); expect_true(all(m$setting_recorded_terms[k] >= m$setting[k] - 1e-6))   # fewer years of support need a higher price
  s <- C(O, "assessment/matching_supply.csv"); expect_identical(unique(s$reading[s$tool == "stockpile"]), "existing power, tighter terms"); expect_identical(unique(s$reading[s$tool == "offtake"]), "existing power, reach unsettled")
  t <- m[m$tool == "tariff", ]; expect_true(all(is.na(t$atlas_program[grepl("lithium|cathode|precursor|synthetic", t$plant, ignore.case = TRUE)]))); expect_equal(m$federal_cost_new_m[m$tool %in% c("credit_45x", "tariff")], rep(0, 16))
})

test_that("support for all eight plants reproduces the battery memo on PAM's own terms, and a stale memo table is caught", {
  bc <- Y("config/portfolio/pilot_us/battery_chain.yml"); gp <- Y("config/portfolio/pilot_us/graphite_plants.yml"); d <- C("docs/portfolio/pam_battery_memo/data/economics_minimum_support.csv"); pl <- ni_plants(chain, bc, gp)
  nm <- c("Lithium chemicals" = "lithium_us", "NMC precursor (pCAM)" = "pcam_us", "NMC cathode" = "cathode_us", "LFP cathode" = "cathode_lfp_us", "Anode graphite, natural" = "natural_us", "Anode graphite, synthetic" = "synthetic_us", "NMC cells" = "cells_nmc_us", "LFP cells" = "cells_lfp_us")
  f <- function(b) { x <- do.call(rbind, lapply(names(nm), function(n) { p <- pl[[nm[[n]]]]; q <- p$plant; if (nm[[n]] == "lithium_us") q$price <- q$price * b; cbind(plant = n, ni_support_on_terms(q, ni_plant_packages(p$capability, bc, gp), bc$response, bc$learning, list(years = 15, credit_rate = bc$credit_rate))) })); x$setting <- x$setting / ifelse(grepl("cells", x$plant), 1e6, 1); x }
  expect_equal(nrow(ni_check_support(d, f(1))), 0); expect_true(all(grepl("Lithium", ni_check_support(d, f(1.2))$id)))
})

test_that("feedback is versioned by its whole content, current and never overwritten", {
  ix <- J(O, "feedback/index.json"); cur <- J(O, "feedback/current.json"); expect_identical(ix$current, cur$release_id); expect_identical(cur$inputs_id, J(O, "links/manifest.json")$inputs_id); expect_identical(cur$schema, module$feedback_schema)
  for (r in ix$releases) { f <- P(O, "feedback/releases", paste0(r$release_id, ".json")); expect_identical(md5(f), r$md5, info = r$release_id)
    tf <- withr::local_tempfile(); writeLines(sub(r$release_id, "", readLines(f, encoding = "UTF-8"), fixed = TRUE), tf, useBytes = TRUE); expect_identical(paste0("fb-", substr(md5(tf), 5, 16)), r$release_id) }   # any change to the content is a new release
  expect_setequal(list.files(P(O, "feedback/releases")), paste0(vapply(ix$releases, function(r) r$release_id, character(1)), ".json"))
  expect_setequal(vapply(cur$capabilities, function(x) x$pam_capability, character(1)), ids); am <- J(O, "assessment/manifest.json"); expect_true(ni_require_fresh(am, P(O, "assessment"), "03_assess.R")); expect_true(all(c("facts.json", "stockpile_no_resale.csv") %in% vapply(am$tables, function(t) t$file, character(1)))); expect_true(all(c(file.path(O, "portfolios/run_manifest.json"), file.path(CF, "evidence_gaps.yml"), "R/neis_integration/ni_evaluate.R") %in% names(am$made_from)))
  expect_length(ix$made_from, 4); expect_no_error(ni_require_fresh(list(made_from = ix$made_from), P(O, "feedback"), "04_feedback.R"))
  expect_identical(md5(P(O, "feedback/current.json")), md5(P(O, "feedback/releases", paste0(ix$current, ".json")))); expect_equal(vapply(cur$requests, function(r) r$detail, character(1)), vapply(Y(CF, "feedback_requests.yml")$requests, function(r) r$detail, character(1)))
  again <- jsonlite::fromJSON(jsonlite::toJSON(ni_explorer_copy(cur, chain$capabilities), auto_unbox = TRUE, null = "null", na = "null", digits = 6), simplifyVector = FALSE); expect_equal(J("dashboard/public/data/portfolio-feedback/usa-batteries.json"), again)   # the Explorer's copy holds nothing of its own
})

test_that("the page was built from the current results", {
  h <- paste(readLines(P("docs/integration/us_battery_assessment/index.html"), warn = FALSE, encoding = "UTF-8"), collapse = "\n"); m <- jsonlite::fromJSON(sub('.*id="made-from">([^<]*)</script>.*', "\\1", h), simplifyVector = FALSE); expect_length(m, 4)
  for (f in names(m)) expect_identical(md5(P(f)), m[[f]], info = paste(f, "changed: rerun scripts/neis_integration/06_build_page.py")); expect_false(grepl("\\{\\{|\\[\\[", h))
})

test_that("hashes ignore comments and nothing else, and no function that sets up a run is defined twice", {
  h <- function(x, f = ni_md5_settings, ext = ".yml") { tf <- withr::local_tempfile(fileext = ext); writeLines(x, tf); f(tf) }
  expect_identical(h(c("a: 1   # note", "# another", "b: 2")), h(c("a: 1", "b: 2"))); expect_false(h('a: "x #1"') == h('a: "x #2"')); expect_false(h("a: 1") == h("a: 2"))
  expect_identical(h(c("f <- function(x) x + 1   # note"), ni_md5_code, ".R"), h(c("# note", "f <- function(x)", "  x + 1"), ni_md5_code, ".R")); expect_false(h("f <- 1", ni_md5_code, ".R") == h("f <- 2", ni_md5_code, ".R"))
  src <- unlist(lapply(c("R/portfolio", "R/neis_integration", "scripts/neis_integration"), function(d) list.files(P(d), "\\.R$", full.names = TRUE))); src <- unlist(lapply(src, readLines, warn = FALSE))
  for (n in unlist(ni_run_functions)) expect_equal(sum(startsWith(src, paste0(n, " <- function"))), 1, info = n)
})

test_that("a stockpile that cannot be resold costs its full price, and the gap register quotes that case", {
  iv <- data.frame(intervention_id = c("S", "P"), delivery = c("stockpile", "domestic"), gross_capacity = c(10, 5), equity_gross = c(60, 0), equity_recovery_rate = c(0.9, 0), procurement_incremental_annual = c(1.8, 0), admin_annual = c(1, 0))
  d <- ni_stockpile_no_resale(data.frame(case = "c", portfolio = "p", intervention_id = c("S", "P"), capacity = c(20, 5), start_year = c(2028, 2027)), iv, data.frame(case = "c", portfolio = "p", fiscal_pv = 100, odds_fiscal_low = 0.01, odds_fiscal_high = 0.02))
  expect_equal(nrow(d), 1); expect_equal(d$purchase_price, 120); expect_equal(d$yearly_carrying_cost, 5.6); expect_equal(d$fiscal_pv_no_resale, 100 + 108 / 1.03); expect_equal(d$odds_high, 0.02 * d$fiscal_pv_no_resale / 100)
  s <- C(O, "assessment/stockpile_no_resale.csv"); k <- function(p, m) s[[m]][s$case == "central" & s$portfolio == p]; g <- Filter(function(x) x$id == "EG-20", Y(CF, "evidence_gaps.yml")$gaps)[[1]]$effect
  for (t in c(sprintf("$%.1fbn, not $%.1fbn", k("car_output", "fiscal_pv_no_resale") / 1000, k("car_output", "fiscal_pv") / 1000), sprintf("%.1f%% to %.1f%%", 100 * k("car_output", "odds_low"), 100 * k("car_output", "odds_high")), sprintf("$%.1fbn, not $%.1fbn", k("half_cover", "fiscal_pv_no_resale") / 1000, k("half_cover", "fiscal_pv") / 1000))) expect_true(grepl(t, g, fixed = TRUE), info = t)
})

test_that("the gap register quotes the input screen, the iron case and the size of the 80% plan as they are on file", {
  q <- function(i) { g <- Filter(function(x) x$id == i, Y(CF, "evidence_gaps.yml")$gaps)[[1]]; paste(g$gap, g$effect) }; D <- "outputs/portfolio/pilot_us/battery_chain"; has <- function(i, t) for (k in t) expect_true(grepl(k, q(i), fixed = TRUE), info = paste(i, k))
  s <- C(D, "input_screen/fixed_portfolio.csv"); s <- s[s$portfolio == "80%" & s$inputs == "ALL", ]; v <- function(k) sprintf("%.0f%%", 100 * s$lowest_coverage[s$case == k]); has("EG-07", c(paste("covers about", v("central")), paste("range of", v("adverse"), "to", v("favourable"))))
  i <- C(D, "input_screen/sensitivities.csv"); has("EG-21", sprintf("covers %.0f%%", 100 * i$lowest_coverage[i$id == "fepo4_35_alone"]))
  p <- C(O, "portfolios/projects.csv"); n <- sum(p$us_offers[p$case == "central" & p$portfolio == "high_cover" & p$pam_capability == "US_CAM_LFP" & !p$follows_unaided]); cap <- Y("config/portfolio/pilot_us/battery_chain.yml")$plants$cathode_lfp_us$capacity / 1000
  a <- C(D, "research/pipeline_plants.csv"); a <- a[a$stage == "cam" & a$chem_group == "lfp" & a$status != "cancelled" & a$chinese_link != "owned", ]; expect_true(all(a$status == "announced")); has("EG-22", c(sprintf("%.0f plants, or %.0f kt", n, n * cap), sprintf("announced %.0f kt", sum(a$nameplate))))
  st <- C(O, "pam_faults/states.csv"); st <- st$fiscal_pv[st$state %in% c("corrected", "allied") & st$scenario == "CELLS50_2035"]; has("EG-23", sprintf("half of cells cost $%.1fbn, against $%.1fbn now", min(st) / 1000, max(st) / 1000))
})
test_that("sources that copy PAM are declared, so agreement with them is not counted as confirmation", {
  f <- vapply(module$not_independent, function(x) x$file, character(1)); expect_true(any(grepl("us_battery_chain_facilities", f))); expect_true(any(grepl("pcam.par", f)))
})

test_that("a portfolio re-solved from the dataset gives the stored answer", {
  skip_if_not_installed("highs"); d <- P("config/portfolio/pilot_battery_chain"); fs <- list.files(d, "\\.csv$", full.names = TRUE)
  x <- stats::setNames(lapply(fs, function(f) utils::read.csv(f, colClasses = "character", na.strings = "", check.names = FALSE)), sub("\\.csv$", "", basename(fs))); data <- pm_coerce(x[intersect(names(x), names(pm_schema()))])
  pf <- Y(CF, "portfolios.yml"); cfg <- Y("config/portfolio/scenarios_pilot_battery_chain.yml"); q <- pf$portfolios$buy_and_store; sc <- ni_scenario(cfg, q, pf$cases$central, data$interventions, pf$law_readings, C(O, "links/instrument_links.csv"))
  data$interventions <- data$interventions[data$interventions$intervention_id %in% ni_portfolio_options(data$interventions, q$options, q$plants), ]; z <- ni_read_run(pm_run(data, sc, duals = FALSE), data, sc, list(case = "central", portfolio = "buy_and_store"))$run
  r <- C(O, "portfolios/runs.csv"); r <- r[r$case == "central" & r$portfolio == "buy_and_store", ]; expect_equal(z$fiscal_pv, r$fiscal_pv, tolerance = 2e-3); expect_equal(z$coverage_cells_min, r$coverage_cells_min, tolerance = 2e-3)
})
