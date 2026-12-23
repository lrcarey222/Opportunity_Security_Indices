# The posture and AIB method fixes NEIS asked for on 2026-12-10 (docs/QC_RECONCILIATION_2026-12-10.md section 5):
# the shared battery-mineral basket and the near-complete listing rule (GC_010/GC_024/GC_025), transit hubs in
# import exposure (GC_011), the central capability floor (GC_026), the strict position bar (GC_027) and AIB
# exposure on production (GC_031). Synthetic fixtures.

nf_root <- function() normalizePath(test_path("..", ".."), winslash = "/", mustWork = TRUE)
suppressPackageStartupMessages(library(dplyr))
for (f in c("R/utils/supply_chain_stages.R", "R/strategic_position/sp_helpers.R", "R/strategic_position/import_exposure.R",
            "R/strategic_position/supply_structure.R", "R/strategic_position/entrepot.R", "R/strategic_position/posture_engine.R",
            "R/strategic_position/industrial_opportunity.R", "R/strategic_position/strategic_value.R",
            "R/strategic_position/decision_engine.R")) {
  source(file.path(nf_root(), f))
}
source(file.path(nf_root(), "R", "aib", "aib_compacts.R"))
source(file.path(nf_root(), "R", "aib", "aib_quality.R"))

nf_mss <- function() {
  row <- function(tech, mineral, share, iso3, ws, measure = "iea_mineral_mining") {
    tibble::tibble(iso3 = iso3, tech = tech, supply_chain = "Extraction", measure = measure, mineral = mineral,
                   mineral_demand_share = share, year = 2024L, world_share = ws, is_aggregate = FALSE)
  }
  dplyr::bind_rows(
    # lithium: AUS 50%, CHL 45% (95% listed); nickel: IDN 60%, PHL 35% (95%); REE (EVs only): CHN 70%, USA 10% (80%)
    row("Batteries", "Lithium", 0.15, c("AUS", "CHL"), c(0.50, 0.45)),
    row("Electric Vehicles", "Lithium", 0.85, c("AUS", "CHL"), c(0.50, 0.45)),
    row("Batteries", "Nickel", 0.05, c("IDN", "PHL"), c(0.60, 0.35)),
    row("Electric Vehicles", "Nickel", 0.85, c("IDN", "PHL"), c(0.60, 0.35)),
    row("Electric Vehicles", "Rare Earths", 0.50, c("CHN", "USA"), c(0.70, 0.10))
  )
}

test_that("a shared basket gives Batteries and EVs the same minerals at their combined demand share", {
  m <- sp_shared_mineral_baskets(nf_mss(), list(list(techs = c("Batteries", "Electric Vehicles"), stages = "Extraction")))
  b <- m[m$tech == "Batteries", ]
  e <- m[m$tech == "Electric Vehicles", ]
  expect_setequal(unique(b$mineral), c("Lithium", "Nickel", "Rare Earths"))
  expect_equal(nrow(b), nrow(e))
  expect_equal(unique(b$mineral_demand_share[b$mineral == "Lithium"]), 1)
  expect_equal(unique(b$mineral_demand_share[b$mineral == "Nickel"]), 0.9)
  expect_equal(unique(e$mineral_demand_share[e$mineral == "Rare Earths"]), 0.5)
  expect_true(all(m$shared_basket == "Batteries+Electric Vehicles"))
  # no basket: unchanged
  expect_equal(nrow(sp_shared_mineral_baskets(nf_mss(), list())), nrow(nf_mss()))
})

test_that("an economy absent from a listing covering 90% of the world holds 0, not an unknown share", {
  pairs <- tibble::tibble(reporter_iso = "IDN", partner_iso = "AUS", coercive = FALSE, trusted = FALSE)
  m <- sp_shared_mineral_baskets(nf_mss(), list(list(techs = c("Batteries", "Electric Vehicles"), stages = "Extraction")))
  pri <- list(Extraction = list("iea_mineral_mining"))
  old <- sp_supply_structure(m, pairs, 0.1, measure_priority = pri, countries = "IDN", techs = "Batteries")$cells
  new <- sp_supply_structure(m, pairs, 0.1, measure_priority = pri, countries = "IDN", techs = "Batteries", complete_share_min = 0.9)$cells
  ext_old <- old[old$supply_chain == "Extraction", ]
  ext_new <- new[new$supply_chain == "Extraction", ]
  expect_true(is.na(ext_old$home_share))
  # lithium (95% listed) counts IDN as 0; rare earths (80% listed) stay unlisted, so the cell is partial, but the
  # weighted lower bound carries IDN's nickel
  expect_equal(ext_new$home_status, "partial")
  expect_equal(ext_new$home_share_lo, (0.9 * 0.60) / (1 + 0.9 + 0.5))
  # with rare earths listed to 90% too, the cell has a home share
  m2 <- m
  m2$world_share[m2$mineral == "Rare Earths" & m2$iso3 == "USA"] <- 0.20
  ext2 <- sp_supply_structure(m2, pairs, 0.1, measure_priority = pri, countries = "IDN", techs = "Batteries", complete_share_min = 0.9)$cells
  ext2 <- ext2[ext2$supply_chain == "Extraction", ]
  expect_equal(ext2$home_share, (0.9 * 0.60) / 2.4)
  expect_error(sp_supply_structure(m, pairs, 0.1, measure_priority = pri, complete_share_min = 1.5), "complete_share_min")
})

test_that("a transit hub is re-attributed to its own import origins", {
  al <- tibble::tibble(reporter_iso = c("BEL", "BEL", "BEL", "NLD", "NLD"), partner_iso = c("NLD", "NOR", "RUS", "NOR", "RUS"),
                       geo_alignment = c(1, 1, 0, 1, 0))
  pairs <- tibble::tibble(reporter_iso = c("BEL", "BEL", "BEL"), partner_iso = c("NLD", "NOR", "RUS"),
                          coercive = c(FALSE, FALSE, TRUE), trusted = c(TRUE, TRUE, FALSE))
  pc <- tibble::tibble(reporter_iso = c("BEL", "BEL", "NLD", "NLD"), partner_iso = c("NLD", "NOR", "NOR", "RUS"),
                       tech = "Oil", supply_chain = "Extraction", imports_usd = c(98, 2, 75, 25))
  ie <- sp_import_exposure(tibble::tibble(exporter_iso = pc$partner_iso, importer_iso = pc$reporter_iso, tech = "Oil",
                                          supply_chain = "Extraction", value_last = pc$imports_usd),
                           al, tibble::tibble(iso3 = c("BEL", "NLD"), gdp_usd = c(1000, 1000)), coercive_pairs = pairs)
  prod_mss <- tibble::tibble(iso3 = c("NOR", "RUS", "SAU"), tech = "Oil", supply_chain = "Extraction", measure = "ei_production",
                             mineral = NA_character_, world_share = c(0.3, 0.3, 0.35), is_aggregate = FALSE)
  producers <- sp_entrepot_producers(prod_mss)
  expect_false("NLD" %in% producers$iso3)
  # a supplier on a short listing of the same cell is still a producer
  short <- dplyr::bind_rows(prod_mss, tibble::tibble(iso3 = "NLD", tech = "Oil", supply_chain = "Extraction", measure = "ei_mineral_mining",
                                                     mineral = "Other", world_share = 0.4, is_aggregate = FALSE))
  expect_true("NLD" %in% sp_entrepot_producers(short)$iso3)
  out <- sp_entrepot_reattribute(ie, pc, producers, al, coercive_pairs = pairs)
  bel <- out$exposure[out$exposure$importer_iso == "BEL", ]
  expect_equal(bel$entrepot_hubs, "NLD")
  expect_equal(bel$entrepot_status, "reattributed")
  expect_equal(bel$top_supplier_iso3, "NOR")
  expect_equal(bel$top_supplier_share, (2 + 98 * 0.75) / 100)
  expect_equal(bel$coercive_import_share, 98 * 0.25 / 100)
  expect_equal(bel$imports_usd, 100)
  # below coverage: no listing covers the cell, nothing moves
  thin <- sp_entrepot_producers(dplyr::mutate(prod_mss, world_share = world_share / 2))
  expect_equal(nrow(sp_entrepot_reattribute(ie, pc, thin, al, coercive_pairs = pairs)$hubs), 0)
})

test_that("the central capability estimate scores unanswered learning at its midpoint", {
  x <- data.frame(process_knowledge = NA, workforce_suppliers = NA, adjacent_innovation = NA)
  expect_equal(sp_learning_score(x, "low"), 0)
  expect_equal(sp_learning_score(x, "central"), 1.5)
  expect_equal(sp_learning_score(x, "high"), 3)
  cell <- data.frame(supply_chain = "Components", home_share = 0.01, complementary = "partly", cp_within_country_pct = 0.9,
                     process_knowledge = NA, workforce_suppliers = NA, adjacent_innovation = NA, leap_candidate = "no",
                     beyond_novelty = "no", cost_perf_advantage = "no", incumbent_vulnerable = "no", scale_pathway = "no")
  cap <- sp_test_capability(cell, list(position = list(strong = 0.10, moderate = 0.03)))
  expect_equal(cap$strength_lo, "none")
  expect_equal(cap$strength_mid, "moderate")
  # no base to learn from: the midpoint does not help
  cap0 <- sp_test_capability(transform(cell, complementary = "no"), list(position = list(strong = 0.10, moderate = 0.03)))
  expect_equal(cap0$strength_mid, "none")
})

test_that("the floor reads the central estimate and the bar can be strict", {
  tbl <- data.frame(cp_contender_pct = c(0.948, 0.75, 0.80), cp_contender_basis = "contenders", cp_is_contender = TRUE,
                    t3_capability_lo = c("none", "moderate", "none"), t3_capability_mid = c("moderate", "moderate", "none"))
  lower <- sp_choice_thresholds(list())
  expect_equal(sp_choice_high_cp_tbl(tbl, lower), c(FALSE, TRUE, FALSE))
  central <- sp_choice_thresholds(list(capability_floor_basis = "central"))
  expect_equal(sp_choice_high_cp_tbl(tbl, central), c(TRUE, TRUE, FALSE))
  strict <- sp_choice_thresholds(list(capability_floor_basis = "central", cp_preserve_strict = TRUE))
  expect_equal(sp_choice_high_cp_tbl(tbl, strict), c(TRUE, FALSE, FALSE))
  expect_error(sp_choice_floor_capability(tbl, sp_choice_thresholds(list(capability_floor_basis = "mean"))), "lower or central")
  # the shipped configuration uses both
  cfg <- yaml::read_yaml(file.path(nf_root(), "config", "strategic_position.yml"))$decision_framework
  th <- sp_choice_thresholds(cfg)
  expect_true(th$cp_strict)
  expect_equal(th$floor_basis, "central")
})

test_that("an AIB node with diverging complete physical data is classified on production exposure", {
  cls <- list(low_exposure = 0.15, adequate_coverage = 0.9, build_gap = 0.1, coordinate_dividend = 0.05,
              manage_largest_share = 0.4, manage_cap = 0.4, manage_coverage_loss = 0.05)
  nr <- tibble::tibble(node_id = c("poly", "same"), optimize = TRUE, shock_exposure = c(0.117, 0.117), residual_gap = 0.11,
                       existing_coverage = 0.89, optimized_coverage = 0.89, coordination_dividend = 0, optimized_largest_share = 0.45,
                       optimized_largest_supplier = "USA", coverage_loss_at_manage_cap = 0, production_exposure = c(0.93, 0.93), exposure_on_production = c(TRUE, FALSE))
  out <- aib_classify_nodes(nr, cls)
  expect_equal(out$node_classification, c("BUILD", "LOW INTERVENTION"))
  expect_equal(out$exposure_basis, c("production", "trade"))
  expect_equal(out$classification_exposure, c(0.93, 0.117))
  expect_equal(out$shock_exposure, c(0.117, 0.117))
  expect_match(out$classification_reason[1], "exposure measured on production")
  # without the production columns nothing changes
  nr$coverage_loss_at_manage_cap <- 0
  expect_equal(aib_classify_nodes(dplyr::select(nr, -production_exposure, -exposure_on_production), cls)$node_classification[1], "LOW INTERVENTION")
  pe <- aib_production_exposure(tibble::tibble(node_id = c("poly", "poly", "none"), shock_key = c("CHN:1,HKG:1", "CHN:0.5", "CHN:1")),
                                tibble::tibble(node_id = "poly", exporter_iso = c("CHN", "DEU"), production_share = c(0.9, 0.05)))
  expect_equal(pe$production_exposure, c(0.9, 0.45, NA))
})

test_that("the downstream leeway lifts a prize just under the bar where the economy is Preserve or Catch Up downstream", {
  th <- sp_choice_thresholds(list(prize_threshold = 0.6, prize_leeway = list(enabled = TRUE, band = 0.05)))
  tbl <- data.frame(iso3 = c("IND", "IND", "IND", "IND", "USA", "USA"),
                    tech = c("Solar", "Solar", "Solar", "Solar", "Solar", "Solar"),
                    supply_chain = c("Extraction", "Refining", "Components", "Assembly", "Refining", "Components"))
  down <- data.frame(iso3 = tbl$iso3, tech = tbl$tech, supply_chain = tbl$supply_chain,
                     choice = c("watch", "watch", "preserve", "watch", "watch", "partner"))
  prize <- c(0.57, 0.576, 0.59, 0.30, 0.576, 0.59)
  lw <- sp_choice_downstream_leeway(tbl, prize, rep(FALSE, 6), th, down)
  expect_equal(lw, c("Components:preserve", "Components:preserve", NA, NA, NA, NA))
  # outside the band, capped, or disabled: no leeway
  expect_true(is.na(sp_choice_downstream_leeway(tbl[2, ], 0.549, FALSE, th, down)))
  expect_true(is.na(sp_choice_downstream_leeway(tbl[2, ], 0.59, TRUE, th, down)))
  expect_true(all(is.na(sp_choice_downstream_leeway(tbl, prize, rep(FALSE, 6), sp_choice_thresholds(list()), down))))
  # the rule reads the lifted prize; the large-yard Watch stays unless lifts_large_yard
  li <- sp_choice_leeway_inputs(c(0.576, 0.576), c(TRUE, FALSE), c("Components:preserve", NA), th)
  expect_equal(li$prize, c(0.6, 0.576))
  expect_equal(li$large, c(TRUE, FALSE))
  th2 <- sp_choice_thresholds(list(prize_threshold = 0.6, prize_leeway = list(enabled = TRUE, band = 0.05, lifts_large_yard = TRUE)))
  expect_equal(sp_choice_leeway_inputs(0.576, TRUE, "Components:preserve", th2)$large, FALSE)
})

test_that("the leeway turns a near-bar triage cell into Catch Up and records it in the trace and the reason", {
  cfg <- list(prize_threshold = 0.6, need_threshold = 0.67, cp_preserve_pct = 0.75,
              prize_leeway = list(enabled = TRUE, band = 0.05))
  cell <- function(stage, prize, pathway, cp) data.frame(
    Country = "India", iso3 = "IND", tech = "Solar", supply_chain = stage, strategic_posture = "deploy", posture_variant = "deploy",
    posture_exclusion = NA_character_, supply_chain_need = 0.89, industrial_opportunity = prize, strategic_industrial_value = prize, cp_contender_pct = cp,
    cp_contender_basis = "contenders", cp_is_contender = TRUE, t3_capability_lo = "moderate", t3_capability_mid = "moderate",
    pathway_credible = pathway, large_yard_case = FALSE, stringsAsFactors = FALSE)
  tbl <- rbind(cell("Refining", 0.576, "yes", 0.5), cell("Components", 0.9, "yes", 0.95))
  out <- sp_decision_choice(tbl, cfg)
  expect_equal(out$strategic_choice, c("catch_up", "preserve"))
  expect_equal(out$choice_base, c("partner", "preserve"))
  expect_equal(out$prize_leeway, c("Components:preserve", NA))
  expect_equal(out$choice_prize[1], 0.576)
  expect_match(out$decision_trace[1], '"leeway":0.05,"downstream_stage":"Components","downstream_choice":"preserve"', fixed = TRUE)
  expect_match(sp_choice_reason(out, cfg)[1], "within 0.05 of the bar and the economy is Preserve downstream, in Component Manufacturing")
  expect_equal(sp_choice_rerun(out, cfg), out$strategic_choice)
})
