repo_root <- normalizePath(file.path(testthat::test_path(), "..", ".."), winslash = "/")
source(file.path(repo_root, "R", "climate_additionality", "ta_lens.R"))

ta_test_cfg <- function() {
  list(
    scenarios = list(baseline = "CPS", potential = "NZE", historical = "Historical"),
    base_year = 2024, first_year = 2025, last_year = 2030, report_years = c(2030), discount_rate = 0,
    share_year = 2030, classes = list(mostly_additional = 0.75, partly_additional = 0.4),
    class_labels = list(mostly_additional = "M", partly_additional = "P", mostly_on_track = "O", phase_down = "D",
                        enabling = "E", not_assessed = "N"),
    grid_intensity = list(category = "I", product = "Electricity", flow = "Gen"),
    technologies = list(
      list(id = "sol", label = "Sol", aib_tech = "solar", method = "power",
           activity = list(category = "E", product = "Sol", flow = "Gen"),
           capacity = list(category = "C", product = "Sol", flow = "Cap"), cost = list(irena = "Solar PV"), life_years = 1e9),
      list(id = "coal", label = "Coal", aib_tech = "coal", method = "phase_down", activity = list(category = "E", product = "Coal", flow = "Gen")),
      list(id = "steel", label = "Steel", aib_tech = NULL, method = "sector", emissions = list(category = "X", product = "T", flow = "Steel")),
      list(id = "semi", label = "Semi", aib_tech = "semiconductors", method = "none")
    )
  )
}

ta_test_weo <- function() {
  row <- function(cat, prod, flow, unit, sc, yr, v) data.frame(CATEGORY = cat, PRODUCT = prod, FLOW = flow, UNIT = unit, REGION = "World", SCENARIO = sc, YEAR = yr, VALUE = v)
  rbind(
    # grid intensity 500 g/kWh throughout
    row("I", "Electricity", "Gen", "g", "Historical", 2024, 500), row("I", "Electricity", "Gen", "g", "CPS", 2030, 500), row("I", "Electricity", "Gen", "g", "NZE", 2030, 500),
    # solar generation: 0 -> 60 (CPS) or 120 (NZE) TWh, linear
    row("E", "Sol", "Gen", "TWh", "Historical", 2024, 0), row("E", "Sol", "Gen", "TWh", "CPS", 2030, 60), row("E", "Sol", "Gen", "TWh", "NZE", 2030, 120),
    # solar capacity: 0 -> 60 GW in NZE (10 GW/yr)
    row("C", "Sol", "Cap", "GW", "Historical", 2024, 0), row("C", "Sol", "Cap", "GW", "Historical", 2023, 0),
    row("C", "Sol", "Cap", "GW", "CPS", 2030, 30), row("C", "Sol", "Cap", "GW", "NZE", 2030, 60),
    row("E", "Coal", "Gen", "TWh", "Historical", 2024, 100), row("E", "Coal", "Gen", "TWh", "CPS", 2030, 90), row("E", "Coal", "Gen", "TWh", "NZE", 2030, 10),
    # steel emissions rise in the baseline, fall in the potential path
    row("X", "T", "Steel", "Mt", "Historical", 2024, 100), row("X", "T", "Steel", "Mt", "CPS", 2030, 110), row("X", "T", "Steel", "Mt", "NZE", 2030, 40)
  )
}

test_that("additionality share reads the change the baseline does not deliver", {
  expect_equal(ta_additionality_share(0, 60, 120, "up"), 0.5)
  expect_equal(ta_additionality_share(100, 90, 40, "down"), 50 / 60)
  expect_equal(ta_additionality_share(100, 110, 40, "down"), 1)           # baseline moves the wrong way
  expect_true(is.na(ta_additionality_share(100, 90, 100, "up")))          # no growth needed
  expect_equal(ta_additionality_share(0, 200, 120, "up"), 0)              # baseline overshoots
})

test_that("capex counts gross additions on the potential path at the installed cost", {
  x <- ta_capex_path(c(0, 10, 20), life_years = 1e9, cost_usd_kw = 1000)
  expect_true(is.na(x[1]))
  expect_equal(x[2:3], c(10, 10))                                         # 10 GW x $1000/kW = $10bn
  expect_equal(ta_capex_path(c(100, 100), 10, 1000)[2], 10)               # replacement only: 10 GW/yr
})

test_that("the lens computes potential, efficiency and classes", {
  cfg <- ta_test_cfg()
  costs <- data.frame(item = "Solar PV", cost_usd_kw = 1000)
  l <- ta_lens(ta_test_weo(), costs, cfg)
  sol <- l[l$id == "sol", ]
  expect_equal(sol$share, 0.5)
  expect_equal(sol$class, "partly_additional")
  # 2030 gap 60 TWh x 500 g/kWh / 1000 = 30 Mt; cumulative 2025-30 = 5+10+...+30 = 105 Mt
  expect_equal(sol$tp_2030_mt, 30)
  expect_equal(sol$tp_cum_mt, 105)
  # capex 2025-30: 10 GW/yr x $1000/kW = $60bn; rate 0 -> efficiency 105/60
  expect_equal(sol$efficiency, 105 / 60)
  expect_equal(l$class[l$id == "coal"], "phase_down")
  st <- l[l$id == "steel", ]
  expect_equal(st$share, 1)
  expect_equal(st$tp_2030_mt, 70)
  expect_equal(st$class, "mostly_additional")
  expect_equal(l$class[l$id == "semi"], "not_assessed")
})

test_that("missing series and bad config stop loudly", {
  cfg <- ta_test_cfg()
  w <- ta_test_weo()
  expect_error(ta_lens(w[w$PRODUCT != "Coal", ], data.frame(item = "Solar PV", cost_usd_kw = 1), cfg), "no rows")
  bad <- cfg; bad$technologies[[1]]$method <- "magic"
  expect_error(ta_config_validate(bad), "unknown method")
  bad <- cfg; bad$technologies[[2]]$id <- "sol"
  expect_error(ta_config_validate(bad), "unique")
  expect_error(ta_config_validate(cfg, aib_techs = c("solar", "coal")), "unknown AIB sector")
})

test_that("AIB view and portfolio overlay inherit the served technology and keep unknowns NA", {
  cfg <- ta_test_cfg()
  l <- ta_lens(ta_test_weo(), data.frame(item = "Solar PV", cost_usd_kw = 1000), cfg)
  v <- ta_aib_view(l, c("solar", "coal", "semiconductors", "wind"), cfg)
  expect_equal(v$class, c("partly_additional", "phase_down", "not_assessed", "not_assessed"))
  iv <- data.frame(intervention_id = c("a", "b", "c"), capability_id = c("C1", "C2", "C3"), emissions_mt = c(10, 5, NA))
  cc <- data.frame(capability_id = c("C1", "C2", "C3"), cell = c("solar-refining", "coal-deployment", ""))
  o <- ta_portfolio_overlay(iv, cc, v)
  expect_equal(o$aib_tech, c("solar", "coal", NA))
  expect_equal(o$ta_class, c("partly_additional", "phase_down", "not_assessed"))
  expect_equal(o$transition_mt, c(5, NA, NA))
  cc2 <- data.frame(capability_id = c("C1", "C2"), cell = c("coal-refining", "coal-deployment"))
  o2 <- ta_portfolio_overlay(iv[1:2, ], cc2, v, upstream_serves = list(coal = "solar"))
  expect_equal(o2$aib_tech, c("solar", "coal"))                          # deployment keeps its own sector
  f <- ta_fiscal_by_class(data.frame(ta_class = c("a", "a", "b"), fiscal_pv = c(1, 1, 2)))
  expect_equal(f$share, c(0.5, 0.5))
})

test_that("IRENA and WEI parsers read their layouts", {
  h1 <- data.frame(a = c("Table H.1", NA, "Bioenergy", "Solar PV"), b = c(NA, "(2023 USD/kW)", "3 010", "5 310"),
                   c = c(NA, NA, "2 730", "758"), d = c(NA, NA, "-0.09", "-0.86"), e = c(NA, NA, "72", "14"))
  p <- ta_parse_irena_h1(h1)
  expect_equal(p$item, c("Bioenergy", "Solar PV"))
  expect_equal(p$cost_usd_kw, c(2730, 758))
  wei <- data.frame(a = c(NA, "World", "Total", "Buildings", "Buildings"), b = c(NA, "2023", "1", "2", "9"),
                    c = c(NA, "2024", "3", "4", "9"), d = c(NA, "2025", "5", "6", "9"), e = c(NA, "2026", "7", "8", "9"),
                    f = c(NA, "2022", "0", "0", "9"))
  w <- ta_parse_wei_sheet(wei)
  expect_equal(w$value[w$label == "Buildings" & w$year == 2024], 4)       # first of a repeated label wins
})

# ---- BNEF layer: synthetic numbers only (never BNEF values in a fixture) ------------------------------------------
source(file.path(repo_root, "R", "climate_additionality", "ta_bnef.R"))

ta_bnef_sheet <- function(title, labels, values, years = 2026:2050) {
  n <- length(years) + 2
  pad <- function(x) c(x, rep(NA, n - length(x)))
  rows <- list(pad(c(NA, title)), pad(c(NA, "Units")), c(NA, NA, as.character(years)))
  for (i in seq_along(labels)) rows[[length(rows) + 1]] <- c(NA, labels[i], as.character(values[[i]]))
  rows[[length(rows) + 1]] <- c(NA, "FALSE", rep("FALSE", length(years)))
  rows[[length(rows) + 1]] <- pad(c(NA, "Note: synthetic"))
  as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
}

test_that("NEO chart blocks parse labelled rows and skip FALSE spacers", {
  s <- ta_bnef_sheet("Block A", c("Clean power", "CCS"), list(1:25, rep(2, 25)))
  b <- ta_bnef_block(s, "Block A")
  expect_equal(sort(unique(b$label)), c("CCS", "Clean power"))
  expect_equal(b$value[b$label == "Clean power" & b$year == 2050], 25)
  expect_error(ta_bnef_block(s, "Block B"), "no block")
})

test_that("BNEF levers: share, additive potential, efficiency and capital share", {
  yrs <- 2026:2050
  cfg <- ta_test_cfg(); cfg$last_year <- 2050; cfg$share_year <- 2050; cfg$report_years <- c(2050); cfg$discount_rate <- 0
  ab_e <- ta_bnef_block(ta_bnef_sheet("A", c("Clean power", "CCS", "Total"), list(rep(10, 25), rep(0, 25), rep(10, 25))), "A")
  ab_z <- ta_bnef_block(ta_bnef_sheet("A", c("Clean power", "CCS", "Total"), list(rep(20, 25), rep(5, 25), rep(25, 25))), "A")
  in_e <- ta_bnef_block(ta_bnef_sheet("I", c("Renewable energy", "CCS"), list(rep(0.5, 25), rep(0, 25))), "I")
  in_z <- ta_bnef_block(ta_bnef_sheet("I", c("Renewable energy", "CCS"), list(rep(1, 25), rep(0.1, 25))), "I")
  bcfg <- list(first_year = 2026, investment_to_bn = 1000, total_row = "Total",
               levers = list(list(id = "cp", label = "CP", abatement = "Clean power", investment = "Renewable energy", aib_techs = list("solar")),
                             list(id = "ccs", label = "CCS", abatement = "CCS", investment = "CCS", aib_techs = list())))
  l <- ta_bnef_levers(ab_e, ab_z, in_e, in_z, bcfg, cfg)
  expect_equal(l$share, c(0.5, 1))
  expect_equal(l$tp_cum_mt, c(250, 125))
  expect_equal(l$efficiency, c(250 / 25000, 125 / 2500))      # rate 0: Mt / $bn of all NZS investment
  expect_equal(l$capital_share, c(0.5, 1))
  expect_equal(ta_bnef_lever_coverage(ab_e, ab_z, bcfg, cfg)$covered, 1)
})

test_that("BNEF countries: capacity share, displaced-intensity potential, phase-down", {
  yrs <- 2025:2050
  row <- function(sc, sector, seg, fuel, stat, v) {
    d <- data.frame(scenario = sc, region = "Testland", sector = sector, segment = seg, fuel = fuel, statistic = stat, unit = "u")
    for (i in seq_along(yrs)) d[[paste0("y", yrs[i])]] <- v[i]
    d
  }
  r <- function(x) rep(x, length(yrs))
  db <- rbind(
    row("ETS", "POWER", "ALL", "USPV", "CAPCUM", r(10)), row("NZS", "POWER", "ALL", "USPV", "CAPCUM", c(10, r(30)[-1])),
    row("ETS", "POWER", "ALL", "USPV", "PROD", r(10)), row("NZS", "POWER", "ALL", "USPV", "PROD", r(20)),
    row("ETS", "POWER", "ALL", "COAL", "PROD", r(90)), row("NZS", "POWER", "ALL", "COAL", "PROD", r(80)),
    row("ETS", "POWER", "ALL", "COAL", "EMI", r(100)),
    row("ETS", "POWER", "Power plants", "USPV", "INVEST", r(0)), row("NZS", "POWER", "Power plants", "USPV", "INVEST", r(1000)),
    row("ETS", "POWER", "ALL", "COAL", "CAPCUM", r(50)), row("NZS", "POWER", "ALL", "COAL", "CAPCUM", r(10))
  )
  cfg <- ta_test_cfg(); cfg$last_year <- 2050; cfg$share_year <- 2050; cfg$report_years <- c(2050); cfg$discount_rate <- 0
  bcfg <- list(first_year = 2026, country_base_year = 2025, db_investment_to_bn = 0.001,
               scenarios = list(baseline = "ETS", potential = "NZS"), national = list(TST = "Testland"),
               power_sector = list(sector = "POWER", segment = "ALL", emissions = "EMI", generation = "PROD",
                                   generation_fuels = c("USPV", "COAL"), investment = "INVEST", investment_segment = "Power plants"),
               country_series = list(solar = list(sector = "POWER", segment = "ALL", statistic = "CAPCUM", fuels = "USPV", power = TRUE),
                                     coal = list(sector = "POWER", segment = "ALL", statistic = "CAPCUM", fuels = "COAL", fossil = TRUE),
                                     wind = list(sector = "POWER", segment = "ALL", statistic = "CAPCUM", fuels = "COAL")))
  ct <- ta_bnef_countries(db, bcfg, cfg)
  sol <- ct[ct$aib_tech == "solar", ]
  expect_equal(sol$share, 1)                                  # (30 - 10) / (30 - 10)
  expect_equal(sol$tp_2050_mt, 10 * 1)                        # 10 TWh extra x (100 Mt / 100 TWh)
  expect_equal(sol$tp_cum_mt, 250)
  expect_equal(sol$efficiency, 250 / 25)                      # 25 years x $1bn
  expect_equal(sol$capital_share, 1)
  expect_equal(ct$class[ct$aib_tech == "coal"], "phase_down")
  expect_equal(ct$share[ct$aib_tech == "wind"], 0)                     # a clean sector the potential path builds less of: on track, not phase-down
  expect_equal(ct$class[ct$aib_tech == "wind"], "mostly_on_track")
})
