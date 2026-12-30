# Industrial Capability Space: core schema, ontology and analysis helpers.
cs_root <- normalizePath(testthat::test_path("..", ".."), winslash = "/", mustWork = TRUE)
for (f in c("cs_schema.R", "cs_ontology.R", "cs_registry.R", "cs_analysis.R")) {
  source(file.path(cs_root, "R", "capability_space", f), local = TRUE)
}
cs_schema_yml <- yaml::read_yaml(file.path(cs_root, "config", "capability_space", "schema.yml"))
cs_vocab_yml <- yaml::read_yaml(file.path(cs_root, "config", "capability_space", "vocab.yml"))

obs_defaults <- list(geo_level = "country", classification_system = "NAICS", period_type = "annual",
                     price_basis = "nominal", source_id = "t", vintage = "2026-12-15",
                     extraction_date = "2026-12-15", evidence_type = "observed")

test_that("observations keep zero, missing and suppressed distinct", {
  o <- cs_make_observations(data.frame(indicator_id = "x", geo_id = "USA", period = c("2020", "2021", "2022"),
                                       value = c(0, NA, NA), unit = "USD", status = c(NA, NA, "suppressed")), obs_defaults)
  expect_equal(o$status, c("zero", "missing", "suppressed"))
  expect_equal(nrow(cs_validate_table(o, "observations", cs_schema_yml, cs_vocab_yml)), 0)
  expect_equal(nrow(cs_check_observations(o)), 0)
  bad <- o; bad$value[3] <- 5
  expect_true("status_value" %in% cs_check_observations(bad)$check)
})

test_that("observation ids are stable and unique per identifying key", {
  a <- cs_make_observations(data.frame(indicator_id = "x", geo_id = "USA", period = c("2020", "2021"), value = 1, unit = "USD"), obs_defaults)
  b <- cs_make_observations(data.frame(indicator_id = "x", geo_id = "USA", period = c("2020", "2021"), value = 2, unit = "USD"), obs_defaults)
  expect_identical(a$observation_id, b$observation_id)
  expect_false(any(duplicated(a$observation_id)))
})

test_that("validator catches vocab, required and foreign-key violations", {
  o <- cs_make_observations(data.frame(indicator_id = "x", geo_id = "USA", period = "2020", value = 1, unit = "USD",
                                       evidence_type = "guess"), obs_defaults)
  iss <- cs_validate_table(o, "observations", cs_schema_yml, cs_vocab_yml,
                           list(indicators = data.frame(indicator_id = "y"), sources = data.frame(source_id = "t")))
  expect_true("vocab" %in% iss$check)
  expect_true("foreign_key" %in% iss$check)
})

test_that("mixed units and bad periods are flagged", {
  o <- cs_make_observations(data.frame(indicator_id = "x", geo_id = "USA", period = c("2020", "20x1"), value = 1,
                                       unit = c("USD", "EUR")), obs_defaults)
  chk <- cs_check_observations(o)
  expect_true(all(c("mixed_units", "period_format") %in% chk$check))
})

test_that("the curated ontology compiles and validates", {
  fam <- yaml::read_yaml(file.path(cs_root, "data", "capability_space", "ontology", "families.yml"))
  caps <- yaml::read_yaml(file.path(cs_root, "data", "capability_space", "ontology", "capabilities.yml"))
  tab <- cs_compile_capabilities(fam, caps)
  expect_equal(sum(tab$level == "family"), 12)
  expect_false(any(duplicated(tab$capability_id)))
  expect_equal(nrow(cs_validate_table(tab, "capabilities", cs_schema_yml, cs_vocab_yml, list(capabilities = tab))), 0)
  rel <- cs_compile_relations(caps)
  expect_equal(nrow(cs_validate_table(rel, "capability_relations", cs_schema_yml, cs_vocab_yml, list(capabilities = tab))), 0)
  maps <- list.files(file.path(cs_root, "data", "capability_space", "mappings"), pattern = "\\.yml$", full.names = TRUE)
  act <- cs_compile_activities(list(activities = unlist(lapply(maps, function(f) yaml::read_yaml(f)$activities), recursive = FALSE)))
  expect_equal(nrow(cs_validate_table(act$applications, "capability_applications", cs_schema_yml, cs_vocab_yml,
                                      list(capabilities = tab, pilot_activities = act$activities))), 0)
  expect_true(all(sprintf("ACT-%02d", 1:20) %in% act$activities$activity_id))
})

test_that("ICE/EV summary classifies by relation set", {
  # GRD-01 is a grid-pilot activity: its not_vehicle_specific row must not reclassify the auto capability
  apps <- data.frame(activity_id = c("ACT-01", "ACT-02", "ACT-01", "ACT-03", "GRD-01"),
                     capability_id = c("CAP-DES-007", "CAP-DES-007", "CAP-PRO-003", "CAP-MFG-002", "CAP-PRO-003"),
                     ice_ev_relation = c("ice_declining", "ice_declining", "ev_new", "shared", "not_vehicle_specific"))
  caps <- data.frame(capability_id = c("CAP-DES-007", "CAP-PRO-003", "CAP-MFG-002"), name = c("a", "b", "c"))
  s <- cs_ice_ev_summary(apps, caps)
  expect_equal(s$classification[s$capability_id == "CAP-DES-007"], "potentially declining")
  expect_equal(s$classification[s$capability_id == "CAP-PRO-003"], "newly required by EVs")
  expect_equal(s$n_activities[s$capability_id == "CAP-PRO-003"], 1L)
  expect_equal(s$classification[s$capability_id == "CAP-MFG-002"], "shared between ICE and EV")
  # without the pilot filter the extension row counts (and changes the class)
  s0 <- cs_ice_ev_summary(apps, caps, pilot_prefix = NULL)
  expect_false(identical(s0$classification[s0$capability_id == "CAP-PRO-003"], "newly required by EVs"))
})

test_that("analysis helpers: cosine, import penetration, HHI, index", {
  m <- cs_long_to_matrix(data.frame(r = c("a", "a", "b", "b", "c"), c = c("x", "y", "x", "y", "x"), v = c(1, 1, 2, 2, 1)), "r", "c", "v")
  s <- cs_cosine_rows(m)
  expect_equal(unname(s["a", "b"]), 1)
  expect_equal(unname(round(s["a", "c"], 6)), round(1 / sqrt(2), 6))
  ip <- cs_import_penetration(c(100, 50, NA), c(20, 10, 5), c(10, 55, 1))
  expect_equal(ip$import_penetration[1], 20 / 110)
  expect_equal(ip$flag[2], "exports_exceed_shipments")
  expect_true(is.na(ip$import_penetration[3]))
  expect_equal(cs_hhi(c(50, 50)), 0.5)
  idx <- cs_index_to_base(data.frame(series = "s", year = 2000:2001, value = c(50, 75)), base = 2000)
  expect_equal(idx$index[idx$year == 2001], 150)
})

test_that("capability-occupation scores use standardized O*NET importance", {
  onet <- data.frame(onetsoc_code = rep(c("17-2141.00", "51-4041.00", "15-1252.00"), each = 2),
                     element_id = rep(c("2.C.3.b", "2.C.3.e"), 3), scale_id = "IM",
                     data_value = c(4.5, 4.6, 3.0, 4.0, 3.5, 1.5))
  sc <- cs_capability_occupation_scores(onet, data.frame(capability_id = "CAP-DES-001", element_id = c("2.C.3.b", "2.C.3.e")))
  expect_equal(sc$onetsoc_code[1], "17-2141.00")
})
