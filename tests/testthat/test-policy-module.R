# AIB Explorer policy module (pilot sandbox): R/policy_module/pmod.R joins policy-strength cells to the Country module's
# posture core and the AIB module's compact roles and sets the required level of each goal lens.

pm_root <- function() normalizePath(test_path("..", ".."), winslash = "/", mustWork = TRUE)
source(file.path(pm_root(), "R", "policy_module", "pmod.R"))
pm_lenses <- yaml::read_yaml(file.path(pm_root(), "config", "policy_module", "goal_lenses.yml"))
pm_xw <- utils::read.csv(file.path(pm_root(), "config", "policy_module", "aib_tech_crosswalk.csv"), stringsAsFactors = FALSE, na.strings = "")

test_that("the posture core decodes into one row per node with the choice as a verb", {
  core <- list(countries = list(iso3 = list("AAA", "BBB")), meta = list(techs = list("Solar", "Wind"), stages = as.list(PMOD_STAGES)),
               cells = list(c = list(0, 1, 1), t = list(0, 1, 0), s = list(3, 4, 0), p = list("C", "D", "S"), m = list("catch_up", NULL, NULL),
                            dm = list(NULL, "accelerate", NULL), need = list(0.8, 0.5, NULL), prize = list(0.6, NULL, 0.2),
                            al = list("aligned", NULL, "misaligned"), alc = list("high", NULL, "low"), conf = list("high", "moderate", "low"),
                            yd = list("M", "M", "S")))
  d <- pmod_decode_posture(core)
  expect_equal(nrow(d), 3)
  expect_equal(d$iso3, c("AAA", "BBB", "BBB"))
  expect_equal(d$stage, c("Assembly", "Deployment", "Extraction"))
  expect_equal(d$verb, c("catch_up", "accelerate", "secure"))
  expect_true(is.na(d$posture_need[3]))
})

test_that("compact roles land on headline technologies: build roles at the node's stage, demand anchors at Deployment", {
  nodes <- list(list(id = "n1", techs = list("Cells/packs"), stage = "Assembly"), list(id = "n2", techs = list("Power semis"), stage = "Components"),
                list(id = "n3", techs = list("Magnets"), stage = "Components"))
  compacts <- list(list(id = "C1", name = "cells", nodes = list("n1", "n2"), roles = list(list(iso3 = "AAA", role = "Scaling host", member = TRUE, tier = "core"),
                                                                                        list(iso3 = "BBB", role = "Demand anchor", member = TRUE, tier = "core"),
                                                                                        list(iso3 = "CCC", role = "Bridge partner", member = FALSE, tier = NULL))),
                   list(id = "C2", name = "magnets", nodes = list("n3"), roles = list(list(iso3 = "AAA", role = "Technology partner", member = TRUE, tier = "core"))))
  r <- pmod_aib_roles(compacts, nodes, pm_xw, pm_lenses)
  expect_equal(r$stage[r$iso3 == "AAA" & r$compact == "C1"], "Assembly")        # power semis are outside the 11: no place
  expect_equal(r$tech[r$iso3 == "AAA" & r$compact == "C1"], "Batteries")
  expect_equal(r$stage[r$iso3 == "BBB"], "Deployment")
  expect_equal(sort(r$tech[r$compact == "C2"]), c("Electric Vehicles", "Wind"))  # magnets serve both
  expect_equal(r$role_class[r$iso3 == "CCC"], "none")
})

test_that("each lens sets a required level from its goal", {
  cells <- data.frame(country = c("AAA", "AAA", "BBB"), tech = c("Batteries", "Batteries", "Batteries"), stage = c("Assembly", "Deployment", "Deployment"),
                      required_strength = c(70, NA, NA), stringsAsFactors = FALSE)
  posture <- data.frame(iso3 = c("AAA", "AAA", "BBB"), tech = "Batteries", stage = c("Assembly", "Deployment", "Deployment"), posture = c("C", "D", "D"),
                        verb = c("catch_up", "deploy_low", "deploy_high"), posture_need = c(0.8, 0.3, 0.5), prize = NA, alignment = NA, alignment_confidence = NA,
                        posture_confidence = NA, yard = NA, stringsAsFactors = FALSE)
  roles <- data.frame(iso3 = c("AAA", "BBB", "BBB"), tech = "Batteries", stage = c("Assembly", "Deployment", "Deployment"), compact = "C1", compact_name = "c",
                      role = c("Scaling host", "Demand anchor", "Bridge partner"), role_class = c("build", "demand", "none"), member = TRUE, tier = "core",
                      stringsAsFactors = FALSE)
  j <- pmod_required(cells, posture, roles, pm_lenses)
  expect_equal(j$required_need, c(60, 15, 35))
  expect_equal(j$required_choice, c(70, 15, 70))
  expect_equal(j$required_competitiveness, c(70, NA, NA))
  expect_equal(j$required_aib_role, c(60, NA, 50))
  expect_equal(j$n_aib_roles, c(1L, 0L, 2L))
})

test_that("the Explorer slices keep one economy's steps and one technology's rows, with short fields", {
  source(file.path(pm_root(), "R", "policy_module", "pmod_explorer.R"))
  mk <- function(iso, tech, stage, s) list(iso3 = iso, tech = tech, stage = stage, strength = s, strength_lower = s - 5, strength_upper = s + 5,
                                           intensity = s + 10, support_pattern = "light", n_records = 2L, competitive_position = NA, verb = "watch",
                                           posture_need = 0.2, required = list(choice = 15, need = 15, competitiveness = NA, aib_role = NA),
                                           roles = list(list(role = "Bridge partner", role_class = "none", compact = "C1"),
                                                        list(role = "Scaling host", role_class = "build", compact = "C2")),
                                           top = list(list(policy_id = "P1", name = "Programme", strength_contribution = 3.21, intensity_contribution = 40)))
  b <- list(module_version = "0.1.0", classes = list(thresholds = list()), lenses = list(list(id = "choice", label = "Choice", question = "?")),
            countries = list(list(iso3 = "AAA", label = "Aland", set = "aaa", records = 3, mean_strength = 10, mean_intensity = 20),
                             list(iso3 = "BBB", label = "Bland", set = "bbb", records = 1, mean_strength = 5, mean_intensity = 9)),
            cells = list(mk("AAA", "Solar", "Assembly", 40), mk("AAA", "Wind", "Assembly", 10), mk("BBB", "Solar", "Assembly", 20)))
  meta <- list(methodology_version = "0.9.0", nipo_extract = "X", created = "now")
  ct <- pmod_explorer_country(b, "AAA", meta)
  expect_equal(length(ct$cells), 2)
  expect_equal(ct$cells[[1]]$s, 40)
  expect_equal(as.character(ct$cells[[1]]$roles), "Scaling host (C2)")       # roles with no requirement are left out
  expect_equal(ct$cells[[1]]$top[[1]]$s, 3.2)
  se <- pmod_explorer_sector(b, "Solar", meta)
  expect_equal(se$slug, "solar")
  expect_equal(vapply(se$rows, `[[`, character(1), "label"), c("Aland", "Bland"))
  expect_equal(pmod_tech_slug("Electric Grid"), "electric-grid")
})
