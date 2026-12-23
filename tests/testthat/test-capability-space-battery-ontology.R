# Industrial Capability Space: battery supply-chain extension (BSC-*), its new capabilities, and the ACT-20 HS fix.
cs_root <- normalizePath(testthat::test_path("..", ".."), winslash = "/", mustWork = TRUE)
for (f in c("cs_schema.R", "cs_ontology.R", "cs_registry.R")) {
  source(file.path(cs_root, "R", "capability_space", f), local = TRUE)
}
cs_schema_yml <- yaml::read_yaml(file.path(cs_root, "config", "capability_space", "schema.yml"))
cs_vocab_yml <- yaml::read_yaml(file.path(cs_root, "config", "capability_space", "vocab.yml"))
map_dir <- file.path(cs_root, "data", "capability_space", "mappings")
bsc_file <- file.path(map_dir, "extension_battery_supply_chain.yml")
bsc <- yaml::read_yaml(bsc_file)
fam <- yaml::read_yaml(file.path(cs_root, "data", "capability_space", "ontology", "families.yml"))
caps_yml <- yaml::read_yaml(file.path(cs_root, "data", "capability_space", "ontology", "capabilities.yml"))
caps <- cs_compile_capabilities(fam, caps_yml)
all_maps <- lapply(list.files(map_dir, pattern = "\\.ya?ml$", full.names = TRUE), yaml::read_yaml)
all_act <- cs_compile_activities(list(activities = unlist(lapply(all_maps, `[[`, "activities"), recursive = FALSE)))
stages <- sprintf("BSC-S%d", 1:8)
if (!exists("%||%")) `%||%` <- function(a, b) if (is.null(a)) b else a

test_that("the battery extension is marked DRAFT and compiles against the registry", {
  hdr <- readLines(bsc_file, n = 3, warn = FALSE)
  expect_true(any(grepl("^#\\s*Status:\\s*DRAFT", hdr)))
  act <- cs_compile_activities(bsc)
  expect_true(all(grepl("^BSC-[0-9]{2}$", act$activities$activity_id)))
  expect_false(any(duplicated(act$applications$mapping_id)))
  expect_true(all(act$applications$capability_id %in% caps$capability_id))
  expect_equal(nrow(cs_validate_table(act$applications, "capability_applications", cs_schema_yml, cs_vocab_yml,
                                      list(capabilities = caps, pilot_activities = act$activities))), 0)
  expect_true(all(act$applications$ice_ev_relation == "not_vehicle_specific"))
  # the full build input (every mapping file) stays unique and valid
  expect_false(any(duplicated(all_act$activities$activity_id)))
  expect_equal(nrow(cs_validate_table(all_act$applications, "capability_applications", cs_schema_yml, cs_vocab_yml,
                                      list(capabilities = caps, pilot_activities = all_act$activities))), 0)
})

test_that("every activity has a valid stage; S4-S6 are referenced, not duplicated", {
  st <- vapply(bsc$activities, function(a) a$stage %||% NA_character_, character(1))
  expect_true(all(st %in% stages))
  expect_true(all(c("BSC-S1", "BSC-S2", "BSC-S3", "BSC-S7", "BSC-S8") %in% st))
  expect_false(any(st %in% c("BSC-S4", "BSC-S5", "BSC-S6")))
  cov <- do.call(rbind, lapply(bsc$stage_coverage, as.data.frame))
  expect_true(all(cov$stage %in% stages))
  expect_true(all(c("BSC-S4", "BSC-S5", "BSC-S6") %in% cov$stage))
  expect_true(all(cov$activity %in% all_act$activities$activity_id))
  expect_true(all(c("ACT-09", "ACT-10", "ACT-11") %in% cov$activity))
})

test_that("codes and node ids are well formed and nodes are real AIB node ids", {
  nodes <- names(yaml::read_yaml(file.path(cs_root, "config", "aib_node_functions.yml"))$nodes)
  for (a in bsc$activities) {
    expect_true(all(grepl("^[0-9]{6}$", unlist(a$hs6))), info = a$id)
    expect_true(all(grepl("^[0-9]{4,6}$", unlist(a$naics))), info = a$id)
    expect_true(all(unlist(a$aib_nodes) %in% nodes), info = a$id)
    expect_true(length(a$requires) > 0, info = a$id)
    for (r in a$requires) expect_true(all(c("cap", "nature", "need", "ice_ev", "basis", "confidence", "evidence") %in% names(r)), info = a$id)
  }
})

test_that("unmapped requirements point at real activities and capabilities", {
  un <- do.call(rbind, lapply(bsc$unmapped_requirements, as.data.frame))
  expect_gt(nrow(un), 0)
  expect_true(all(un$activity %in% vapply(bsc$activities, `[[`, "", "id")))
  expect_true(all(un$nearest_existing_cap %in% caps$capability_id))
  expect_true(all(nzchar(un$need) & nzchar(un$why_not_covered)))
})

test_that("new capabilities are draft, defined, and carry transferability", {
  new_ids <- c("CAP-PRO-010", "CAP-PRO-002-separator-film", "CAP-PRO-002-current-collector-foil",
               "CAP-PRO-004-lithium-conversion", "CAP-PRO-004-battery-metal-sulphates", "CAP-PRO-004-graphite-anode",
               "CAP-PRO-004-electrolyte-chemicals", "CAP-PRO-004-black-mass-hydromet")
  x <- caps[match(new_ids, caps$capability_id), ]
  expect_false(any(is.na(x$capability_id)))
  expect_true(all(x$status == "draft"))
  expect_true(all(nzchar(x$definition)))
  expect_true(all(grepl("Not:|does not cover", x$definition)))   # each states what it is not
  expect_true(all(x$transferability_status %in% cs_vocab_yml$evidence_status))
  expect_equal(x$level, c("capability", rep("manifestation", 7)))
  expect_true(all(x$parent_id[-1] %in% caps$capability_id[caps$level == "capability"]))
  expect_equal(nrow(cs_validate_table(caps, "capabilities", cs_schema_yml, cs_vocab_yml, list(capabilities = caps))), 0)
  # every new id is used by at least one requirement row
  expect_true(all(new_ids %in% all_act$applications$capability_id))
  # curated concordances: the new capability carries codes; manifestations cannot (the loader reads capabilities only)
  cc <- cs_compile_capability_concordances(caps_yml)
  expect_true(all(c("SOC", "CPC_PATENT", "NAICS") %in% cc$system[cc$capability_id == "CAP-PRO-010"]))
  expect_false(any(cc$capability_id %in% new_ids[-1]))
})

test_that("manifestation transferability is optional in the compiler", {
  fam1 <- list(families = list(list(id = "CAP-PRO", name = "p", definition = "d", lineage = list("x"))))
  cap1 <- list(capabilities = list(list(id = "CAP-PRO-001", name = "c", definition = "d", family = "CAP-PRO",
    manifestations = list(list(id = "CAP-PRO-001-a", name = "a", technology = "Batteries", note = "n", ice_ev_relation = "ev_new"),
                          list(id = "CAP-PRO-001-b", name = "b", technology = "Batteries", note = "n", ice_ev_relation = "ev_new",
                               transferability = list(status = "hypothesized", note = "why"))))))
  t <- cs_compile_capabilities(fam1, cap1)
  expect_true(is.na(t$transferability_status[t$capability_id == "CAP-PRO-001-a"]))
  expect_equal(t$transferability_status[t$capability_id == "CAP-PRO-001-b"], "hypothesized")
  expect_equal(t$transferability_evidence[t$capability_id == "CAP-PRO-001-b"], "why")
})

test_that("ACT-20 uses lithium-ion battery waste codes, not lead/cadmium/mercury waste", {
  pilot <- yaml::read_yaml(file.path(map_dir, "pilot_activities.yml"))
  a20 <- Filter(function(a) a$id == "ACT-20", pilot$activities)[[1]]
  expect_false("854912" %in% unlist(a20$hs6))
  expect_true(all(c("854913", "854914") %in% unlist(a20$hs6)))
  expect_true(all(sprintf("ACT-%02d", 1:20) %in% vapply(pilot$activities, `[[`, "", "id")))
})
