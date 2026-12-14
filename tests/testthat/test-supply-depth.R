# Ownership-adjusted supply, embedded (consumption-based) exposure and export controls in use
# (R/strategic_position/ownership.R, embedded_need.R, export_controls.R; adopted 2026-12-01 from the CTPI
# UK battery assessment). Synthetic fixtures.

sd_repo_root <- function() normalizePath(test_path("..", ".."), winslash = "/", mustWork = TRUE)
suppressPackageStartupMessages(library(dplyr))
for (f in c("R/utils/supply_chain_stages.R", "R/strategic_position/sp_helpers.R", "R/strategic_position/import_exposure.R",
            "R/strategic_position/supply_structure.R", "R/strategic_position/supply_chain_need.R",
            "R/strategic_position/posture_engine.R", "R/strategic_position/ownership.R",
            "R/strategic_position/embedded_need.R", "R/strategic_position/export_controls.R",
            "R/strategic_position/value_at_risk.R")) {
  source(file.path(sd_repo_root(), f))
}

sd_blocs <- c(USA = "U.S.-leaning", GBR = "U.S.-leaning", HUN = "U.S.-leaning", KOR = "U.S.-leaning",
              CHN = "China-leaning", RUS = "China-leaning")
sd_pairs <- function() {
  g <- expand.grid(reporter_iso = names(sd_blocs), partner_iso = names(sd_blocs), stringsAsFactors = FALSE)
  g <- g[g$reporter_iso != g$partner_iso, ]
  g$bloc_reporter <- unname(sd_blocs[g$reporter_iso])
  g$bloc_partner <- unname(sd_blocs[g$partner_iso])
  g$geo_alignment <- ifelse(g$bloc_reporter == g$bloc_partner, 1, 0)
  sp_coercive_pairs(tibble::as_tibble(g))
}
sd_rows <- function(tech, stage, measure, shares, mineral = NA_character_, demand = NA_real_) {
  tibble::tibble(iso3 = names(shares), country = names(shares), tech = tech, supply_chain = stage, measure = measure,
                 mineral = mineral, mineral_demand_share = demand, year = 2025L, world_share = unname(shares), is_aggregate = FALSE)
}
sd_owner <- function(...) {
  rows <- list(...)
  data.frame(
    host_iso3 = vapply(rows, `[[`, "", "host"), tech = "Batteries", supply_chain = vapply(rows, `[[`, "", "stage"),
    mineral = vapply(rows, function(r) r$mineral %||% "", ""), owner_iso3 = vapply(rows, `[[`, "", "owner"),
    owned_share = vapply(rows, `[[`, 0, "share"), basis = "capacity", as_of_year = "2025", source_title = "t",
    source_url = "https://example.org", evidence_confidence = vapply(rows, function(r) r$conf %||% "moderate", ""),
    notes = "", stringsAsFactors = FALSE
  )
}
# cells: HUN 30% (half Chinese-owned), KOR 30%, CHN 40% of world battery assembly (a complete listing).
sd_mss <- function() sd_rows("Batteries", "Assembly", "atlas_export_share", c(CHN = 0.4, HUN = 0.3, KOR = 0.3))
sd_cell <- function(res, iso) res$cells[res$cells$iso3 == iso & res$cells$tech == "Batteries" & res$cells$supply_chain == "Assembly", ]

test_that("the owner register is checked and filtered by confidence", {
  ok <- sd_owner(list(host = "HUN", stage = "Assembly", owner = "CHN", share = 0.5),
                 list(host = "GBR", stage = "Assembly", owner = "CHN", share = 1, conf = "low"))
  expect_equal(nrow(sp_owner_read_check(ok, "moderate")), 1)
  expect_equal(nrow(sp_owner_read_check(ok, "low")), 2)
  dup <- rbind(ok, ok)
  expect_error(sp_owner_read_check(dup), "duplicate")
  over <- sd_owner(list(host = "HUN", stage = "Assembly", owner = "CHN", share = 0.7),
                   list(host = "HUN", stage = "Assembly", owner = "RUS", share = 0.5))
  expect_error(sp_owner_read_check(over), "more than 1")
  expect_error(sp_owner_read_check(sd_owner(list(host = "CHN", stage = "Assembly", owner = "CHN", share = 0.5))), "foreign owner")
})

test_that("control shares move a host's owned share to its owner and keep the world total", {
  own <- sp_owner_read_check(sd_owner(list(host = "HUN", stage = "Assembly", owner = "CHN", share = 0.5)))
  ctl <- sp_owner_control_shares(sd_mss(), own)
  expect_equal(sum(ctl$world_share), 1)
  expect_equal(ctl$world_share[ctl$iso3 == "CHN"], 0.55)
  expect_equal(ctl$world_share[ctl$iso3 == "HUN"], 0.15)
  # an owner the listing did not name is added; a mineral row matches only its mineral
  m <- rbind(sd_rows("Batteries", "Refining", "iea_mineral_refining", c(IDN = 0.5, CHN = 0.5), mineral = "Nickel", demand = 0.5),
             sd_rows("Batteries", "Refining", "iea_mineral_refining", c(IDN = 0.2, CHN = 0.8), mineral = "Cobalt", demand = 0.5))
  o2 <- sp_owner_read_check(sd_owner(list(host = "IDN", stage = "Refining", mineral = "Nickel", owner = "CHN", share = 0.8)))
  c2 <- sp_owner_control_shares(m, o2)
  expect_equal(c2$world_share[c2$iso3 == "CHN" & c2$mineral == "Nickel"], 0.9)
  expect_equal(c2$world_share[c2$iso3 == "IDN" & c2$mineral == "Cobalt"], 0.2)
})

test_that("merging the control run lowers trusted supply but keeps the located home share", {
  cp <- sd_pairs()
  own <- sp_owner_read_check(sd_owner(list(host = "HUN", stage = "Assembly", owner = "CHN", share = 0.5)))
  loc <- sp_supply_structure(sd_mss(), cp, countries = c("USA", "HUN"), techs = "Batteries")
  ctl <- sp_supply_structure(sp_owner_control_shares(sd_mss(), own), cp, countries = c("USA", "HUN"), techs = "Batteries")
  merged <- sp_supply_merge_control(loc, ctl)
  usa <- sd_cell(merged, "USA")
  expect_equal(usa$trusted_world_share, 0.45)          # KOR 0.3 + HUN's own 0.15
  expect_equal(usa$trusted_world_share_located, 0.6)
  expect_equal(usa$coercive_world_share, 0.55)
  expect_true(usa$owner_adjusted)
  hun <- sd_cell(merged, "HUN")
  expect_equal(hun$home_share, 0.3)                    # located
  expect_equal(hun$home_controlled_share, 0.15)
})

test_that("partner capability is discounted by coercive ownership", {
  cap <- data.frame(tech = "Batteries", supply_chain = "Assembly", iso3 = c("HUN", "KOR"), capability = c(0.3, 0.3))
  own <- sp_owner_read_check(sd_owner(list(host = "HUN", stage = "Assembly", owner = "CHN", share = 0.5)))
  out <- sp_owner_discount_capability(cap, own)
  expect_equal(out$capability, c(0.15, 0.3))
  expect_equal(out$owner_coercive_share, c(0.5, 0))
})

test_that("embedded exposure: a cell maker without materials depends on coercive refining", {
  cells <- tibble::tibble(
    iso3 = c("GBR", "GBR", "KOR", "KOR", "USA", "USA"),
    tech = "Batteries", supply_chain = rep(c("Refining", "Assembly"), 3),
    home_share_lo = c(0, 0.01, 0.05, 0.10, 0, 0.001),
    coercive_world_share = c(0.8, 0.5, 0.8, 0.5, 0.8, 0.5),
    trusted_world_share = c(0.15, 0.4, 0.2, 0.5, 0.15, 0.4)
  )
  cons <- sp_embedded_consumers(list("Batteries/Refining" = "Batteries/Assembly"))
  e <- sp_embedded_exposure(cells, NULL, cons, min_consumer_share = 0.005)
  g <- e[e$iso3 == "GBR", ]
  expect_equal(g$embedded_gap, 1)
  expect_equal(g$coercive_embedded_share, 0.8)
  expect_equal(g$embedded_consumer_basis, "located_supply")
  k <- e[e$iso3 == "KOR", ]
  expect_equal(k$embedded_gap, 0.5)
  expect_equal(k$coercive_embedded_share, 0.4)
  u <- e[e$iso3 == "USA", ]
  expect_false(u$embedded_material)                    # 0.1% of world cells: immaterial
  expect_equal(u$embedded_gap, 0)
  # operating capacity, where the monitor covers the consumer, replaces the located share
  cap <- data.frame(iso3 = "USA", tech = "Batteries", supply_chain = "Assembly", operating_share = 0.08)
  e2 <- sp_embedded_exposure(cells, cap, cons)
  expect_equal(e2$embedded_consumer_basis[e2$iso3 == "USA"], "operating_capacity")
  expect_true(e2$embedded_material[e2$iso3 == "USA"])
  expect_equal(e2$embedded_consumer_share[e2$iso3 == "GBR"], 0)   # covered, no row = observed zero
  # the need family ranks within the cell, 0 where immaterial
  fam <- sp_embedded_need_family(dplyr::left_join(cells[cells$supply_chain == "Refining", ], e, by = c("iso3", "tech", "supply_chain")))
  expect_true(is.na(fam$sn_embedded_exposure[fam$iso3 == "USA"]))
  expect_gt(fam$sn_embedded_exposure[fam$iso3 == "GBR"], fam$sn_embedded_exposure[fam$iso3 == "KOR"])
  expect_error(sp_embedded_consumers(list("Batteries/Deployment" = "Batteries/Assembly")), "Deployment")
})

test_that("supply-chain need adds the embedded family only where configured", {
  tbl <- tibble::tibble(
    iso3 = c("A", "B", "C"), tech = "Batteries", supply_chain = "Refining",
    strategic_need_percentile = 0.5, sn_import_dependence = c(0.2, 0.2, 0.2), sn_supplier_concentration = 0.2,
    sn_risky_supplier_exposure = 0.2, sn_import_material = TRUE, home_share = 0, trusted_world_share = NA_real_,
    sn_embedded_exposure = c(1, 0.5, 0)
  )
  off <- sp_supply_chain_need(tbl, list(supply_chain_need = list(embedded_in_need = FALSE)))
  on <- sp_supply_chain_need(tbl, list(supply_chain_need = list(embedded_in_need = TRUE)))
  expect_equal(off$supply_chain_need_score, rep(0.2, 3))
  expect_equal(on$supply_chain_need_score, c(0.4, 0.275, 0.15))
})

sd_ledger <- function() {
  base <- list(instrument = "", title = "", mineral_or_product = "", hs_codes = "", announced_date = "", suspended_from = "",
               suspended_until = "", ended_date = "", source_title = "t", source_url = "https://example.org",
               status_source_url = "", evidence_confidence = "high", notes = "")
  mk <- function(id, layer, stage, eff, status, sfrom = "", sto = "", end = "", tech = "Batteries", ctl = "CHN") {
    r <- base
    r[c("measure_id", "controlling_iso3", "layer", "tech", "supply_chain", "effective_date", "status", "suspended_from", "suspended_until", "ended_date")] <-
      list(id, ctl, layer, tech, stage, eff, status, sfrom, sto, end)
    as.data.frame(r[SP_EC_COLUMNS], stringsAsFactors = FALSE)
  }
  rbind(
    mk("G", "product", "Refining", "2023-12-01", "in_force"),
    mk("T", "technology", "Refining", "2025-07-15", "in_force"),
    mk("A58", "product", "Refining", "2025-11-08", "suspended", "2025-11-07", "2027-01-10"),
    mk("A58", "equipment", "Refining", "2025-11-08", "suspended", "2025-11-07", "2027-01-10"),
    mk("A58", "equipment", "Assembly", "2025-11-08", "suspended", "2025-11-07", "2027-01-10"),
    mk("DRC", "product", "Extraction", "2025-02-22", "lifted", end = "2025-10-15", ctl = "COD"),
    mk("ZWE", "product", "Extraction", "2027-01-01", "legislated_not_in_force", ctl = "ZWE")
  )
}

test_that("export-control layers: in force 1, suspended 0.5, no stacking within a layer, horizon lapses suspensions", {
  l <- sp_export_controls_read_check(sd_ledger())
  lay <- sp_export_control_layers(l, as.Date("2026-12-01"), as.Date("2029-12-01"))
  ref <- lay[lay$controlling_iso3 == "CHN" & lay$supply_chain == "Refining", ]
  expect_equal(ref$ec_layers_now, 2.5)      # product 1 (G beats the suspended A58), technology 1, equipment 0.5
  expect_equal(ref$ec_layers_horizon, 3)    # the suspension ends 2027-01-10
  asm <- lay[lay$controlling_iso3 == "CHN" & lay$supply_chain == "Assembly", ]
  expect_equal(asm$ec_layers_now, 0.5)
  expect_equal(lay$ec_layers_now[lay$controlling_iso3 == "COD"], 0)     # lifted
  expect_equal(lay$ec_layers_now[lay$controlling_iso3 == "ZWE"], 0)
  expect_equal(lay$ec_layers_horizon[lay$controlling_iso3 == "ZWE"], 1) # legislated, in force by the horizon
  bad <- sd_ledger(); bad$layer[1] <- "service"
  expect_error(sp_export_controls_read_check(bad), "layer")
  periph <- cbind(sd_ledger(), applies_to_node = c("no", rep("yes", 6)))
  expect_equal(nrow(sp_export_controls_read_check(periph)), 6)
  x <- data.frame(iso3 = "GBR", tech = "Batteries", supply_chain = c("Refining", "Extraction"), coercive_top_iso3 = c("CHN", NA))
  att <- sp_attach_export_controls(x, lay)
  expect_equal(att$ec_layers_now, c(2.5, 0))
})

sd_phys_row <- function(...) {
  base <- list(iso3 = "GBR", tech = "Batteries", supply_chain = "Refining", layer_id = "stage", layer_type = "stage",
               market_scope = "global", imports_usd = 5e6, imports_to_gdp = 1e-4, coercive_top_iso3 = "CHN",
               coercive_top_share = 0.6, coercive_import_share = 0.1, home_share = 0, substitutability = "hard",
               trusted_world_share = 0.2, qualification_time = NA, reconstitution_time = NA, time_horizon = NA, stockpile = NA)
  as.data.frame(utils::modifyList(base, list(...)), stringsAsFactors = FALSE)
}
# the real posture rules (months, thresholds), with the new switches off unless a test turns them on
sd_cfg <- function(...) {
  cfg <- yaml::read_yaml(file.path(sd_repo_root(), "config", "strategic_position.yml"))$strategic_posture
  cfg$embedded_need <- list(in_test2 = FALSE)
  cfg$export_controls <- list(enabled = FALSE)
  utils::modifyList(cfg, list(...))
}

test_that("Test 2 physical: embedded use counts as own exposure where configured", {
  x <- sd_phys_row(coercive_embedded_share = 0.6, embedded_material = TRUE)
  expect_equal(sp_test_physical(x, sd_cfg())$parts$own, "no")
  expect_equal(sp_test_physical(x, sd_cfg(embedded_need = list(in_test2 = TRUE)))$parts$own, "yes")
  # immaterial direct imports no longer veto the leg when downstream use is material
  y <- sd_phys_row(imports_usd = 1e5, coercive_embedded_share = 0.6, embedded_material = TRUE)
  expect_equal(sp_test_physical(y, sd_cfg(embedded_need = list(in_test2 = TRUE)))$parts$own, "yes")
  # a self-supplied country stays unexposed
  z <- sd_phys_row(home_share = 0.2, coercive_embedded_share = 0.6, embedded_material = TRUE)
  expect_equal(sp_test_physical(z, sd_cfg(embedded_need = list(in_test2 = TRUE)))$parts$own, "no")
})

test_that("Test 2 physical: export controls in use lower the world leg to the marginal line", {
  x <- sd_phys_row(coercive_top_share = 0.45, ec_layers_now = 2)
  expect_equal(sp_test_physical(x, sd_cfg())$parts$world, "no")
  expect_equal(sp_test_physical(x, sd_cfg(export_controls = list(enabled = TRUE, min_layers = 1)))$parts$world, "yes")
  expect_equal(sp_test_physical(sd_phys_row(coercive_top_share = 0.45, ec_layers_now = 0),
                                sd_cfg(export_controls = list(enabled = TRUE, min_layers = 1)))$parts$world, "no")
  expect_equal(sp_test_physical(sd_phys_row(coercive_top_share = 0.35, ec_layers_now = 3),
                                sd_cfg(export_controls = list(enabled = TRUE, min_layers = 1)))$parts$world, "no")
})

test_that("embedded exposure reads a consumer's capacity through the monitor's alias", {
  cells <- tibble::tibble(iso3 = c("HUN", "HUN"), tech = "Batteries", supply_chain = c("Refining", "Assembly"),
                          home_share_lo = c(0, 0.001), coercive_world_share = c(0.9, 0.5), trusted_world_share = c(0.1, 0.4))
  cons <- sp_embedded_consumers(list("Batteries/Refining" = "Batteries/Assembly"))
  cap <- data.frame(iso3 = "HUN", tech = "Batteries", supply_chain = "Components", operating_share = 0.025)
  plain <- sp_embedded_exposure(cells, cap, cons)
  expect_equal(plain$embedded_consumer_basis, "located_supply")   # Assembly is not a capacity node
  aliased <- sp_embedded_exposure(cells, cap, cons, capacity_alias = list("Batteries/Assembly" = "Batteries/Components"))
  expect_equal(aliased$embedded_consumer_share, 0.025)
  expect_equal(aliased$coercive_embedded_share, 0.9)
})

sd_var_x <- function(...) {
  base <- list(iso3 = c("GBR", "GBR", "AAA"), tech = "Batteries", supply_chain = c("Assembly", "Recovery", "Assembly"),
               coercive_import_share = c(0.6, 0.6, 0.6), stockpile = c("lt3m", "lt3m", NA))
  as.data.frame(utils::modifyList(base, list(...)), stringsAsFactors = FALSE)
}
sd_var_months <- list(stockpile = list(none = 0, lt3m = 2, m3to12 = 8, gt12m = 15))

test_that("value at risk: dependent output, stop share, cover and the GDP threshold", {
  deps <- sp_var_dependents(list("Batteries/Assembly" = list("Electric Vehicles/Assembly")))
  out <- data.frame(iso3 = "GBR", tech = "Electric Vehicles", supply_chain = "Assembly", output_usd = 12e9)
  gdp <- data.frame(iso3 = c("GBR", "AAA"), gdp_usd = c(3.6e12, 1e11))
  v <- sp_value_at_risk(sd_var_x(), out, gdp, deps, list(value_added_share = 0.2, gdp_share = 1e-4, default_cover_months = 1), sd_var_months)
  g <- v[v$iso3 == "GBR" & v$supply_chain == "Assembly", ]
  expect_equal(g$var_output_usd, 12e9)
  expect_equal(g$var_value_added_usd, 2.4e9)
  expect_equal(g$var_cover_months, 2)
  expect_equal(g$var_va_6m_usd, 2.4e9 * 0.6 * 4 / 12)         # 480m
  expect_equal(g$var_va_3m_usd, 2.4e9 * 0.6 * 1 / 12)
  expect_equal(g$var_threshold_usd, 3.6e8)
  expect_true(g$var_strategic)
  expect_equal(g$var_months_to_threshold, 2 + 3.6e8 / (2.4e9 * 0.6 / 12))
  # a node without dependents stays NA; an economy without dependent exports reads 0 output
  expect_true(is.na(v$var_output_usd[v$supply_chain == "Recovery"]))
  a <- v[v$iso3 == "AAA", ]
  expect_equal(a$var_output_usd, 0)
  expect_equal(a$var_cover_months, 1)
  expect_false(a$var_strategic)
  # embedded exposure raises the stop share where downstream use is material
  e <- sp_value_at_risk(sd_var_x(coercive_embedded_share = c(0.9, 0.9, 0.9), embedded_material = c(TRUE, TRUE, FALSE)),
                        out, gdp, deps, list(value_added_share = 0.2), sd_var_months)
  expect_equal(e$var_stop_share, c(0.9, NA, 0.6))
  expect_error(sp_var_dependents(list("Batteries/Deployment" = list("Electric Vehicles/Assembly"))), "Deployment")
})

test_that("Test 1: a strategic value at risk makes the consequence acute for that country only", {
  x <- data.frame(consequence = c("moderate", "moderate", "high"), exposed = c(TRUE, TRUE, TRUE),
                  critical_function = "Cells", var_strategic = c(TRUE, FALSE, NA), var_va_6m_usd = c(5e8, 1e8, NA),
                  var_threshold_usd = 3.6e8, var_dependents = "Electric Vehicles Assembly")
  off <- sp_test_consequence(x, list())
  expect_equal(off$state, c("no", "no", "yes"))
  on <- sp_test_consequence(x, list(value_at_risk = list(in_test1 = TRUE)))
  expect_equal(on$state, c("yes", "no", "yes"))
  expect_match(on$detail[1], "$500 million of value added in Electric Vehicles Assembly", fixed = TRUE)
})

test_that("the capacity alias lapses once the monitor files the consumer's product at its own stage", {
  cells <- tibble::tibble(iso3 = c("HUN", "HUN"), tech = "Batteries", supply_chain = c("Refining", "Assembly"),
                          home_share_lo = c(0, 0.001), coercive_world_share = c(0.9, 0.5), trusted_world_share = c(0.1, 0.4))
  cons <- sp_embedded_consumers(list("Batteries/Refining" = "Batteries/Assembly"))
  alias <- list("Batteries/Assembly" = "Batteries/Components")
  remapped <- data.frame(iso3 = "HUN", tech = "Batteries", supply_chain = "Assembly", operating_share = 0.03)
  e <- sp_embedded_exposure(cells, remapped, cons, capacity_alias = alias)
  expect_equal(e$embedded_consumer_share, 0.03)
  expect_equal(e$embedded_consumer_basis, "operating_capacity")
})

test_that("CM-FDI owner rows: foreign-built hosts only, operating projects with disclosed capex, curated rows win", {
  fdi <- data.frame(
    host_iso3 = c("HUN", "HUN", "HUN", "HUN", "KOR", "MYS"),
    owner_iso3 = c("CHN", "KOR", "CHN", "CHN", "CHN", "CHN"),
    technology = c("Battery", "Battery", "Battery", "EV", "Battery", "Battery"),
    activity = "Manufacturing",
    status = c("Operational", "Completed", "Under Construction", "Operational", "Operational", "Completed"),
    capex_usd_m = c("600", "400", "5000", "900", "800", "300"), stringsAsFactors = FALSE)
  d <- sp_owner_from_cm_fdi(fdi, hosts = c("HUN", "MYS"), tech_map = list(Battery = "Batteries"), min_host_capex_usd_m = 500)
  expect_equal(nrow(d), 1)                       # MYS under the capex floor, KOR not a listed host, EV not mapped
  expect_equal(d$host_iso3, "HUN")
  expect_equal(d$owned_share, 0.6)               # under-construction capex left out
  expect_equal(d$basis, "capex")
  curated <- sd_owner(list(host = "HUN", stage = "Assembly", owner = "CHN", share = 0.25, conf = "low"))
  both <- sp_owner_combine(curated, d)
  expect_equal(nrow(both), 1)
  expect_equal(both$owned_share, 0.25)
  other <- sd_owner(list(host = "GBR", stage = "Assembly", owner = "CHN", share = 1))
  expect_equal(nrow(sp_owner_combine(other, d)), 2)
  expect_equal(nrow(sp_owner_read_check(sp_owner_combine(other, d), "moderate")), 2)
})

test_that("value at risk is not measured for re-export hubs", {
  deps <- sp_var_dependents(list("Batteries/Assembly" = list("Electric Vehicles/Assembly")))
  x <- data.frame(iso3 = c("GBR", "SGP"), tech = "Batteries", supply_chain = "Assembly", coercive_import_share = 0.6, stockpile = "lt3m")
  out <- data.frame(iso3 = c("GBR", "SGP"), tech = "Electric Vehicles", supply_chain = "Assembly", output_usd = c(12e9, 5e9))
  gdp <- data.frame(iso3 = c("GBR", "SGP"), gdp_usd = c(3.6e12, 5e11))
  v <- sp_value_at_risk(x, out, gdp, deps, list(value_added_share = 0.2, exclude_output_iso3 = list("SGP")),
                        list(stockpile = list(lt3m = 2)))
  expect_equal(v$var_output_usd[v$iso3 == "GBR"], 12e9)
  expect_true(is.na(v$var_output_usd[v$iso3 == "SGP"]))
  expect_true(is.na(v$var_strategic[v$iso3 == "SGP"]))
  expect_equal(v$var_dependents[v$iso3 == "SGP"], "Electric Vehicles Assembly")
  t1 <- sp_test_consequence(data.frame(consequence = "moderate", exposed = TRUE, critical_function = "Cells",
                                       var_strategic = v$var_strategic[v$iso3 == "SGP"], var_va_6m_usd = NA_real_,
                                       var_threshold_usd = NA_real_, var_dependents = "Electric Vehicles Assembly"),
                            list(value_at_risk = list(in_test1 = TRUE)))
  expect_equal(t1$state, "no")
})
