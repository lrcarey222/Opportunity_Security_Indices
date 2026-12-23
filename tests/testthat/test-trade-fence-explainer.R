repo_root <- normalizePath(test_path("..", ".."), winslash = "/", mustWork = TRUE)
source(file.path(repo_root, "R", "strategic_position", "trade_restrictiveness.R"))
source(file.path(repo_root, "R", "trade_fence_explainer", "explainer_data.R"))
source(file.path(repo_root, "R", "trade_fence_explainer", "tri_regression.R"))

test_that("audit verdicts map to the four explainer verdicts", {
  v <- tfe_verdict4(c("In line", "Taxes trusted partners", "Fence above recommendation", "No tariff fence", "Partial fence", "Not assessed"))
  expect_equal(v, c(TFE_VERDICTS[1:4], TFE_VERDICTS[4], NA))
})

test_that("dollar weighting counts each HS6 once and leaves Deployment out", {
  cells <- data.frame(tech = c("A", "A", "B", "A"), stage = c("Assembly", "Refining", "Assembly", "Deployment"),
                      hs6 = c("111111", "222222", "111111", "111111"))
  verdicts <- data.frame(tech = c("A", "A", "B", "A"), stage = c("Assembly", "Refining", "Assembly", "Deployment"),
                         verdict4 = c("Taxes trusted partners", "Aligned", "Fence above recommendation", "Fence above recommendation"))
  goods <- data.frame(hs6 = c("111111", "111111", "222222"), group = c("Trusted", "Coercive", "Trusted"), w = c(60, 40, 50))
  d <- tfe_dollar_weighted(goods, cells, verdicts)
  ded <- d[d$basis == "dedup_equal_split" & d$suppliers == "All suppliers", ]
  expect_equal(sum(ded$imports_usd), 150)
  expect_equal(ded$imports_usd[ded$verdict == "Taxes trusted partners"], 50)
  expect_equal(ded$imports_usd[ded$verdict == "Fence above recommendation"], 50)
  gross <- d[d$basis == "gross" & d$suppliers == "All suppliers", ]
  expect_equal(sum(gross$imports_usd), 350)
  tr <- d[d$basis == "dedup_equal_split" & d$suppliers == "Trusted partners", ]
  expect_equal(sum(tr$imports_usd), 110)
  dep <- d[d$basis == "dedup_deployment" & d$suppliers == "All suppliers", ]
  expect_equal(dep$imports_usd[dep$verdict == "Fence above recommendation"], 100)
})

test_that("scenario rates add the statutory change, floor at the 2024 rate and cap", {
  expect_equal(tfe_scenario_tau(20, 2, 15, 0), 35)
  expect_equal(tfe_scenario_tau(20, 2, -30, 0), 2)
  expect_equal(tfe_scenario_tau(1, 2, -5, 0), 1)
  expect_equal(tfe_scenario_tau(NA, 3, 10, 0), 13)
  expect_equal(tfe_scenario_tau(50, 0, 40, 30), 100)
})

test_that("China's four-year-review steps: in force by the date, most specific code, the 2024 part netted out", {
  fy <- data.frame(hts = c("8507.60", "8507.60.0020", "2504.10", "8541.42"), old_301_rate = c("7.5", "7.5", "0", "25"),
                   new_rate = c("25", "25", "25", "50"), effective_date = c("2026-01-01", "2024-09-27", "2026-01-01", "2024-09-27"))
  hs10 <- c("8507600020", "8507600010", "2504100000", "8541420000", "8541420000", "9999999999")
  iso3 <- c("CHN", "CHN", "CHN", "CHN", "KOR", "CHN")
  expect_equal(tfe_china_fyr(hs10, iso3, fy, "2025-06-30"), c(17.5 * 270 / 366, 0, 0, 25 * 270 / 366, 0, 0))
  expect_equal(tfe_china_fyr(hs10, iso3, fy, "2026-12-04"), c(17.5 * 270 / 366, 17.5, 25, 25 * 270 / 366, 0, 0))
})

test_that("the corrected statutory change cancels the corrections; without s.232 the floor keeps the 2018-24 duty", {
  tau <- c(25, 14, 3)                                         # steel that paid the 2018 Section 232 duty; a module; other
  s232 <- c("232 metals", "none", "none"); hs6 <- c("730429", "854143", "850760")
  aug <- tfe_statutory_fix(tau, c(50, 15, 10), s232, hs6)
  expect_equal(aug, c(50, 15, 13))                            # no 2018 duty under the current 50%; no safeguard
  expect_equal(tfe_statutory_fix(tau, c(50, 25, 10), s232, hs6) - aug, c(0, 10, 0))
  d232 <- tfe_statutory_fix(tau, c(10, 15, 10), s232, hs6) - aug                  # without s.232: the engine's own change
  expect_equal(d232, c(-40, 0, 0))
  floor <- tfe_statutory_fix(tau, 0, s232, hs6, metals = FALSE)                   # 2024 rate less the safeguard
  expect_equal(floor, c(25, 0, 3))
  expect_equal(tfe_scenario_tau(c(50, 15, 13), floor, d232, 0), c(25, 15, 13))   # steel keeps 25, nothing stacked on it
})

test_that("group rates add a coercive-excluding-China average", {
  x <- data.frame(group = c("Trusted", "Coercive", "Coercive", "Nonaligned"), iso3 = c("JPN", "CHN", "VNM", "MEX"),
                  effective_rate = c(5, 20, 10, 3), imports_usd = c(1, 3, 1, 2))
  g <- tfe_group_rates(x)
  expect_equal(g$effective_rate[g$group == "Coercive"], (60 + 10) / 4)
  expect_equal(g$effective_rate[g$group == "Coercive excl. China"], 10)
})

source(file.path(repo_root, "R", "trade_fence_explainer", "trade_overview.R"))

test_that("stage weights split a code equally across the stages it sits in", {
  pc <- data.frame(tech = c("A", "B", "A"), stage = c("Assembly", "Components", "Refining"), hs6 = c("111111", "111111", "222222"))
  w <- tfe_stage_weights(pc)
  expect_equal(sum(w$weight[w$hs6 == "111111"]), 1)
  expect_equal(w$weight[w$hs6 == "222222"], 1)
})

test_that("sourcing shares sum to one and HHI ignores the unnamed residual", {
  pm <- data.frame(partner = c("China", "Japan", "Mexico", "Rest of world"), iso3 = c("CHN", "JPN", "MEX", "ROW"),
                   group = c("Coercive", "Trusted", "Nonaligned", "Unassigned (rest of world)"), hs6 = "111111", value = c(40, 30, 20, 10))
  s <- tfe_sourcing(pm, "111111")
  expect_equal(s$china_share + s$coercive_excl_china_share + s$trusted_share + s$nonaligned_share + s$unassigned_share, 1)
  expect_equal(s$hhi, 0.4^2 + 0.3^2 + 0.2^2)
  expect_equal(s$top3_share, 0.9)
  expect_equal(s$north_america_share, 0.2)
  expect_equal(s$n_suppliers_1pct, 3)
})

test_that("quadrants follow import growth and China-share change", {
  expect_equal(tfe_quadrant(c(10, -10, 10, -10), c(-1, -1, 1, 1)),
               c("Diversification during expansion", "Diversification through contraction / substitution",
                 "Deepening dependence", "Concentration despite contraction"))
})

test_that("NIPO rows collapse to interventions with one family, scope and jurisdiction group", {
  source(file.path(repo_root, "R", "trade_fence_explainer", "nipo_timeseries.R"))
  eu <- c("Austria", "Belgium", "France", "Germany")
  flags <- names(TFE_NIPO_FLAG_FAMILY)
  row <- function(id, jur, level = "National", assess = "Distortive", date = "2015-03-01", hs = "850760", flag = "Is Subsidy", sanction = FALSE) {
    r <- data.frame(`Entry ID` = id, `State Act ID` = id, Title = paste("t", id), `Implementing Jurisdiction` = jur,
                    `Level of Government Implementation` = level, `Initial Assessment (Change Relative to 1 Jan 2009)` = assess,
                    `Announcement Date` = date, `Implementation Date` = date, `Removal Date` = NA, `GTA Intervention Type` = "x",
                    `Product: HS 6-digit (2022)` = hs, `Is Sanction` = sanction, `Is Horizontal` = FALSE,
                    `Sector: Low Carbon Technology` = FALSE, check.names = FALSE, stringsAsFactors = FALSE)
    for (f in flags) r[[f]] <- f == flag
    r
  }
  raw <- rbind(
    do.call(rbind, lapply(eu, function(j) row(1, j, "Supra-national"))),                       # EU-level, repeated per member
    do.call(rbind, lapply(c(eu, "United Kingdom"), function(j) row(2, j, "Supra-national"))),  # pre-2020 EU set incl. UK
    row(3, "China", flag = "Is Trade Defence"),
    row(4, "United States of America", hs = paste(sprintf("%06d", 1:501), collapse = ",")),  # economy-wide
    row(5, "Germany", "IFI"),
    row(6, "India", assess = "Liberalising"),
    row(7, "Russia", flag = "Is Export Policy", sanction = TRUE),
    row(8, "Brazil", hs = "010101"),
    row(9, "Japan", hs = NA, flag = "Is Localisation Policy"))
  e <- tfe_nipo_entries(raw, eu)
  expect_equal(nrow(e), 9)
  expect_equal(e$n_jurisdictions[e$entry_id == "1"], 4)
  expect_true(all(e$eu_level[e$entry_id %in% c("1", "2")]))
  expect_equal(e$family[e$entry_id == "3"], "Trade defence")
  expect_equal(e$family[e$entry_id == "7"], "Sanctions and other")
  basket <- data.frame(tech = c("Batteries", "Oil"), hs6 = c("850760", "000001"))
  e <- tfe_nipo_scope(e, basket, "Batteries")
  e <- tfe_nipo_classify(e, "Distortive", 500, "IFI", 2010)
  e$jurisdiction_group <- tfe_nipo_jurisdiction_group(e, eu)
  expect_equal(e$jurisdiction_group[match(c("1", "2", "3", "5"), e$entry_id)],
               c("European Union", "European Union", "China", "International financial institutions"))
  expect_equal(e$out_reason[match(c("4", "5", "6", "8", "9"), e$entry_id)],
               c("economy-wide (over 500 HS6 codes)", "international financial institution", "not distortive",
                 "no electro-industrial product", "no product codes"))
  expect_equal(sort(e$entry_id[e$in_scope]), c("1", "2", "3", "7"))
  expect_true(e$touches_clean[e$entry_id == "1"])
  cnt <- tfe_nipo_counts(e[e$in_scope, ], "family", 2014:2015, TFE_NIPO_FAMILIES)
  expect_equal(sum(cnt$n), 4)
  expect_equal(cnt$n[cnt$year == 2015 & cnt$family == "Domestic subsidies"], 2)
})

test_that("NIPO misfit signatures, include-list, HS 2022 successors and the same-window count", {
  source(file.path(repo_root, "R", "trade_fence_explainer", "nipo_timeseries.R"))
  b <- tfe_nipo_basket(data.frame(tech = c("Wind", "Oil"), hs6 = c("681510", "270900")), list(`681510` = c("681511", "681512")))
  expect_setequal(b$hs6[b$tech == "Wind"], c("681510", "681511", "681512"))
  e <- data.frame(entry_id = c("1", "2", "3", "4", "5"), title = c("China: Government subsidies for listed company X in year 2021",
                  "US: grant for water infrastructure", "US: grant for wind port", "US: Exim guarantee for CFM aircraft engines", "EU: tariff on cars"),
                  family = c("Domestic subsidies", "Localisation, procurement and FDI rules", "Localisation, procurement and FDI rules", "Export incentives",
                             "Import tariffs and barriers"),
                  n_hs6 = c(83, 190, 190, 3, 40), basket_hits = c("730890", "722511 730411", "722511 730411", "841181", "870380"),
                  stringsAsFactors = FALSE)
  rules <- list(list(id = "listed", title = "for listed compan(y|ies) .* in year [0-9]{4}"),
                list(id = "steel", family = "Localisation, procurement and FDI rules", min_codes = 100, hits_chapters = c("72", "73"), keep_title = "wind"),
                list(id = "aero", hits_within = c("841181", "841182"), keep_title = "power plant"),
                list(id = "vehicles", hits_chapters = "87", exempt_families = "Import tariffs and barriers", keep_title = "electric"))
  expect_equal(tfe_nipo_signature(e, rules), c("listed", "steel", "", "aero", ""))
  e$assessment <- "Distortive"; e$level <- "National"; e$n_basket_hs6 <- c(1, 2, 2, 1, 0); e$year <- 2020L
  e$title[5] <- "Japan: price cap on Russian oil"; e$basket_hits[5] <- ""
  out <- tfe_nipo_classify(e, "Distortive", 500, "IFI", 2010, 2026, ifi_title = NULL, rules = rules, include_ids = "5")
  expect_equal(out$in_scope, c(FALSE, FALSE, TRUE, FALSE, TRUE))
  expect_true(out$included_by_review[5])
  w <- data.frame(year = c(2025L, 2025L, 2026L), announced = as.Date(c("2025-03-01", "2025-11-01", "2026-02-01")))
  expect_equal(tfe_nipo_same_window(w, 2025:2026, "2026-10-05"), c(1L, 1L))
})

test_that("US need update: import measures, deficit/GDP and the engine-input replacements", {
  source(file.path(repo_root, "R", "utils", "scurve.R"))
  source(file.path(repo_root, "R", "trade_fence_explainer", "need_update.R"))
  cells <- data.frame(tech = c("Batteries", "Batteries"), stage = c("Assembly", "Assembly"), hs6 = c("850760", "850780"))
  pm <- data.frame(hs6 = c("850760", "850760", "850780", "850760"), iso3 = c("CHN", "KOR", "VNM", "ROW"), value = c(50, 20, 10, 20))
  m <- tfe_us_import_measures(pm, cells, opposite_iso3 = c("CHN", "VNM"), annualise = 1.5)
  expect_equal(m$imports_usd, 150)
  expect_equal(m$import_hhi, 0.5^2 + 0.2^2 + 0.1^2)
  expect_equal(m$import_hhi_row_as_one, 0.5^2 + 0.2^2 + 0.1^2 + 0.2^2)
  expect_equal(m$china_share, 0.5); expect_equal(m$opposite_bloc_share, 0.6); expect_equal(m$rest_of_world_share, 0.2)
  dg <- tfe_us_deficit_gdp(data.frame(hs6 = "850760", value = 80), data.frame(hs6 = "850780", value = 20), cells, gdp = 1000, annualise = 1.5)
  expect_equal(dg$deficit_gdp, 0.09)
  ie <- data.frame(importer_iso = c("USA", "DEU"), tech = "Batteries", supply_chain = "Assembly", observed = TRUE, imports_usd = c(1, 2),
                   import_hhi = c(0.9, 0.3), china_share = c(0.9, 0.1), opposite_bloc_share = c(0.9, 0.1), gdp_usd = c(1000, 500), imports_to_gdp = NA)
  ie2 <- tfe_replace_import_exposure(ie, data.frame(tech = "Batteries", stage = "Assembly", imports_usd = 150, import_hhi = 0.3, china_share = 0.5, opposite_bloc_share = 0.6))
  expect_equal(ie2$import_hhi, c(0.3, 0.3)); expect_equal(ie2$imports_to_gdp[1], 0.15); expect_equal(ie2$china_share[2], 0.1)
  raw <- data.frame(Country = c("United States", "Germany", "Japan"), tech = "Batteries", supply_chain = "Assembly", deficit_gdp = c(0.01, 0.02, 0.03))
  es <- data.frame(Country = raw$Country, tech = "Batteries", supply_chain = "Assembly", variable = "deficit_gdp",
                   component_value = tfe_deficit_index(raw)$index)
  expect_equal(es$component_value[1], 1)
  es2 <- tfe_replace_deficit_index(es, raw, data.frame(tech = "Batteries", stage = "Assembly", deficit_gdp = 0.05))
  expect_equal(es2$component_value[es2$Country == "United States"], 0)
  expect_equal(es2$component_value[es2$Country == "Germany"], 1)
})

test_that("intervention coverage rules and the objective matrix", {
  source(file.path(repo_root, "R", "trade_fence_explainer", "intervention_objectives.R"))
  snap <- data.frame(affected_hs_codes = c("8541.43.0010", "", "", ""))
  cov <- data.frame(entry_id = c("1", "2", "3", "4"), row_id = 1:4, coverage_rule = c("hs", "cells", "s232", "hs_row"),
                    cells = c("", "Wind|Components", "232 metals", "1"), stringsAsFactors = FALSE)
  basket <- data.frame(tech = c("Solar", "Wind", "Wind"), stage = c("Assembly", "Components", "Assembly"), hs6 = c("854143", "730820", "730890"))
  lines <- data.frame(hs6 = c("730890", "730890", "854143"), iso3 = c("CAN", "CHN", "CHN"), w = c(90, 10, 50), s232 = c("232 metals", "none", "none"), adcvd = 0)
  cl <- tfe_intervention_cells(snap, cov, basket, lines, min_share = 0.5)
  expect_equal(sort(paste(cl$entry_id, cl$tech, cl$stage)), sort(c("1 Solar Assembly", "2 Wind Components", "3 Wind Assembly", "4 Solar Assembly")))
  expect_equal(cl$import_share_2024[cl$entry_id == "3"], 0.9)
  meta <- data.frame(entry_id = c("1", "2", "3", "4"), instrument = c("A", "B", "C", "A"), in_force = c("yes", "yes", "no", "yes"),
                     primary_objective = c("Security", "Industrial competitiveness", "Security", "Security"))
  mx <- tfe_objective_matrix(cl, meta, c("Solar", "Wind"))
  expect_equal(mx$instruments[mx$tech == "Solar" & mx$objective == "Security"], "A")
  expect_equal(mx$n_instruments[mx$tech == "Wind" & mx$objective == "Security"], 0L)
  expect_equal(mx$instruments[mx$tech == "Wind" & mx$objective == "Industrial competitiveness"], "B")
})
