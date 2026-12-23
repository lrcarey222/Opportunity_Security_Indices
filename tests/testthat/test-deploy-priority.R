repo_root <- normalizePath(file.path(testthat::test_path(), "..", ".."), winslash = "/")
source(file.path(repo_root, "R", "strategic_position", "deploy_priority.R"))

dp_test_cfg <- function() {
  cfg <- yaml::read_yaml(file.path(repo_root, "config", "deploy_priority.yml"))
  cfg
}

test_that("the shipped config parses and names every lens setting", {
  cfg <- dp_test_cfg()
  expect_true(all(c("case_min_pct", "high_min", "medium_min", "require_need_lens", "climate", "fossil_cap") %in% names(cfg)))
  expect_true(all(c("Solar", "Wind") %in% cfg$climate$fallback_techs))
})

test_that("case lenses need materiality and the percentile bar; NA stays NA", {
  t <- data.frame(dn_case_security = c(0.8, 0.8, 0.2, NA), dn_case_security_material = c(TRUE, FALSE, TRUE, NA))
  expect_equal(dp_case_lens(t, "security", 0.5), c("strong", "weak", "weak", NA))
})

test_that("priority counts strong lenses, caps fossil and needs a need lens", {
  cfg <- dp_test_cfg()
  s <- c("strong", "strong", "weak", "weak", NA, "strong")
  d <- c("strong", "weak", "weak", "weak", NA, "strong")
  c <- c("weak", "weak", "strong", "weak", "strong", "weak")
  f <- c(FALSE, FALSE, FALSE, FALSE, FALSE, TRUE)
  p <- dp_priority(s, d, c, f, cfg)
  expect_equal(p$deploy_priority, c("high", "medium", "medium", "low", "not_assessed", "medium"))
  expect_equal(p$deploy_fossil_capped, c(FALSE, FALSE, FALSE, FALSE, FALSE, TRUE))
  cfg$fossil_cap <- NULL
  expect_equal(dp_priority(s, d, c, f, cfg)$deploy_priority[6], "high")
})

test_that("climate lens: BNEF value test, fossil-share fallback, context-only and enabling", {
  cfg <- dp_test_cfg()
  tbl <- data.frame(iso3 = c("AAA", "BBB", "CCC", "CCC", "CCC", "CCC", "CCC", "BBB"),
                    tech = c("Solar", "Solar", "Solar", "Geothermal", "Electric Vehicles", "Batteries", "Coal", "Geothermal"),
                    dnm_fossil_power_share = c(NA, NA, 60, 60, 60, 60, 60, NA), stringsAsFactors = FALSE)
  bnef <- data.frame(iso3 = c("AAA", "BBB"), aib_tech = "solar", share = c(0.8, 0.8), efficiency = c(5, 1),
                     phase_down = FALSE, assessed = TRUE)
  world <- data.frame(aib_tech = c("solar", "geothermal", "electric-vehicles"), share = c(0.55, 0.56, 0.7))
  cl <- dp_climate_lens(tbl, bnef, world, cfg)
  expect_equal(cl$climate[1:2], c("strong", "weak"))           # median efficiency bar = 3
  expect_equal(cl$climate_basis[1], "bnef_national")
  expect_equal(cl$climate[3], "strong")                         # world share 0.55, fossil share 60%
  expect_equal(cl$climate_basis[3], "iea_world_fossil_share")
  expect_true(is.na(cl$climate[4]))                             # geothermal: no resource-neutral fallback
  expect_true(is.na(cl$climate[5]))                             # EV world share is context only
  expect_equal(cl$climate[6], "strong")                         # batteries enable the country's strong solar
  expect_equal(cl$climate_basis[7], "phase_down")
  expect_true(is.na(cl$climate[8]))                             # BNEF economy, technology not modelled: no backfill
})

test_that("dp_build keeps one row per Deployment cell with a reason", {
  cfg <- dp_test_cfg()
  sp <- data.frame(iso3 = c("AAA", "AAA"), tech = c("Solar", "Solar"), supply_chain = c("Deployment", "Assembly"),
                   deploy_mode = c("watch", NA), dn_case_security = 0.9, dn_case_security_material = TRUE,
                   dn_case_demand = 0.9, dn_case_demand_material = TRUE, dnm_fossil_power_share = 50, stringsAsFactors = FALSE)
  out <- dp_build(sp, NULL, data.frame(aib_tech = "solar", share = 0.6), cfg)
  expect_equal(nrow(out), 1)
  expect_equal(out$deploy_priority, "high")
  expect_match(out$deploy_priority_reason, "Strong on security and demand and climate")
})
