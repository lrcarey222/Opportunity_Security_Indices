# Deployment cases and kinds of Watch in the country strategy briefs (R/dashboard/country/country_brief_objects.R):
# the compact case scores, the case words, the Watch kind read from the engine's Watch reasons, the yearly growth
# of an observed trend, and the Figure 4 label.

repo_root <- normalizePath(test_path("..", ".."), winslash = "/", mustWork = TRUE)
for (f in c("R/dashboard/country/country_util.R", "R/dashboard/country/country_brief.R",
            "R/dashboard/country/country_brief_objects.R")) source(file.path(repo_root, f))
words <- yaml::read_yaml(file.path(repo_root, "config", "country_brief.yml"))$words
cfg <- list(words = words)

test_that("case scores read the compact security;climate;demand;integration string", {
  sc <- country_brief_deploy_case_scores("nm;49;49;79")
  expect_equal(unname(sc), c(NA, 0.49, 0.49, 0.79))
  expect_equal(names(sc), c("security", "climate", "demand", "integration"))
  expect_equal(unname(country_brief_deploy_case_scores("44*;x;23;nm")), c(0.44, NA, 0.23, NA))   # "*" below the material bar still scores
  expect_true(all(is.na(country_brief_deploy_case_scores(NULL))))
  expect_true(all(is.na(country_brief_deploy_case_scores("1;2"))))
})

test_that("case codes read in the Explorer's words, none reads as no case", {
  expect_equal(country_brief_deploy_case_words("integration", words$deploy_case), "grid integration")
  expect_equal(country_brief_deploy_case_words("climate+security", words$deploy_case), "climate and energy security")
  expect_true(is.na(country_brief_deploy_case_words("none", words$deploy_case)))
  expect_true(is.na(country_brief_deploy_case_words(NULL, words$deploy_case)))
})

test_that("the Watch kind follows the engine's reasons, phase-down first", {
  expect_equal(country_brief_watch_kind("low_deployment_need;phase_down"), "phase_down")
  expect_equal(country_brief_watch_kind("low_deployment_need;strong_momentum"), "strong_momentum")
  expect_equal(country_brief_watch_kind("low_deployment_need;strong_deployment_case"), "strong_deployment_case")
  expect_equal(country_brief_watch_kind("low_deployment_need"), "low_need")
  expect_true(is.na(country_brief_watch_kind(NULL)))
})

test_that("yearly growth comes from an arrowed trend with its years", {
  expect_equal(country_brief_trend_growth("75.8 -> 211.6 GW (2020-2025)"), (211.6 / 75.8)^(1 / 5) - 1)
  expect_equal(country_brief_trend_growth("oil use 32.53 -> 36.42 EJ (2020-2025)"), (36.42 / 32.53)^(1 / 5) - 1)
  expect_true(is.na(country_brief_trend_growth("mean 1500000 EV car sales a year (2023-2025)")))
  expect_true(is.na(country_brief_trend_growth("0 -> 5 GW (2020-2025)")))
})

test_that("the Figure 4 label names the strong deployment-priority lenses", {
  expect_equal(country_brief_deploy_label(list(deploy_lenses = "s;w;s:bnef_national"), "deploy_high", cfg), "strong: security, climate")
  expect_equal(country_brief_deploy_label(list(deploy_lenses = "w;s;na"), "deploy_medium", cfg), "strong: demand")
  expect_equal(country_brief_deploy_label(list(deploy_lenses = "w;w;w:phase_down"), "deploy_low", cfg), "no strong case")
  expect_equal(country_brief_deploy_label(list(), "deploy_low", cfg), "no strong case")
})

test_that("the lens string reads as the Explorer reads it (detail.ts parseDeployLenses)", {
  ln <- country_brief_lenses(list(deploy_lenses = "s;na;w:iea_world_fossil_share"))
  expect_equal(ln$security, "strong")
  expect_true(is.na(ln$demand))
  expect_equal(ln$climate, "weak")
  expect_equal(ln$basis, "iea_world_fossil_share")
  expect_true(is.na(country_brief_lenses(list(deploy_lenses = "s;w"))$security))
  f <- country_brief_lens_facts(list(deploy_lenses = "s;w;s:enabling"), "Solar deployment", cfg)
  expect_equal(f$lens_security$d, "strong")
  expect_equal(f$lens_demand$d, "weak")
  expect_equal(f$strong_cases$d, "security and climate")
  expect_equal(f$climate_basis$d, "enabling the strongest of solar and wind")
})
