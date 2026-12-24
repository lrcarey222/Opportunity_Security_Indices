root <- normalizePath(file.path(testthat::test_path(), "..", ".."), winslash = "/", mustWork = FALSE)
for (f in c("cs_schema.R", "cs_battery.R")) source(file.path(root, "R", "capability_space", f), local = TRUE)

df <- function(...) data.frame(..., stringsAsFactors = FALSE)

fx_hs <- function() df(
  hs6 = c("283691", "282520", "850760", "870380", "854913", "741011"),
  stage_id = c("BSC-S2", "BSC-S2", "BSC-S4", "BSC-S6", "BSC-S7", "BSC-S3"),
  product = c("Li carbonate", "Li hydroxide", "Li-ion accumulators", "BEV", "battery waste", "Cu foil"),
  specificity = c("mixed heading", "mixed heading", "battery-specific", "battery-specific", "battery-specific", "broad"),
  census_hs_versions = "HS2012;HS2017;HS2022",
  hs92_equivalent = c("283691", "282520", "850780", "870390", "", "741011"),
  hs92_meaningful = c("yes", "yes", "weak", "no", "no", "yes"),
  in_trade_basket_before_2026_12_21 = c("TRUE", "TRUE", "TRUE", "TRUE", "FALSE", "FALSE"))

fx_imp <- function() df(
  code = c(rep("283691", 4), rep("282520", 3), rep("850760", 3), "854913"),
  partner = c("WLD", "CHN", "CHL", "KOR", "WLD", "CHN", "CHL", "WLD", "CHN", "KOR", "WLD"),
  year = c(2024L, 2024L, 2024L, 2024L, 2024L, 2024L, 2024L, 2024L, 2024L, 2024L, 2024L),
  value = c(100, 10, 60, 30, 50, 40, 10, 1000, 700, 300, NA),
  status = c(rep("reported", 10), "missing"))

test_that("stages are the eight BSC ids in order", {
  expect_equal(CS_BAT_STAGES$stage_id, paste0("BSC-S", 1:8))
  expect_equal(cs_bat_stage_label("BSC-S4"), "S4 Cell manufacturing")
  expect_true(all(is.na(cs_bat_stage_label("BSC-S9"))))
})

test_that("manifestations are told apart from capabilities", {
  ids <- c("CAP-PRO-004", "CAP-PRO-004-cathode-synthesis", "CAP-PRO-010", "CAP-EQP-004")
  expect_equal(cs_bat_is_manifestation(ids), c(FALSE, TRUE, FALSE, FALSE))
  expect_equal(cs_bat_base_capability(ids), c("CAP-PRO-004", "CAP-PRO-004", "CAP-PRO-010", "CAP-EQP-004"))
})

test_that("activity stages and coverage keep before and after apart", {
  ext <- list(activities = list(list(id = "BSC-01", stage = "BSC-S1", naics = list("212393")),
                                list(id = "BSC-17", stage = "BSC-S8", naics = list("333249"))),
              stage_coverage = list(list(stage = "BSC-S4", activity = "ACT-09"), list(stage = "BSC-S8", activity = "ACT-15")),
              unmapped_requirements = list(list(activity = "BSC-01", need = "permitting", nearest_existing_cap = "CAP-SCL-001")))
  st <- cs_bat_activity_stages(ext)
  expect_equal(nrow(st), 4)
  expect_equal(st$origin[st$activity_id == "ACT-09"], "existing_mapping")
  apps <- df(activity_id = c("BSC-01", "BSC-01", "BSC-17", "ACT-09", "ACT-15", "ACT-15"),
             capability_id = c("CAP-PRO-010", "CAP-PRO-004-lithium-conversion", "CAP-EQP-004", "CAP-PRO-002",
                               "CAP-EQP-004", "CAP-PRO-002-electrode-coating"))
  um <- cs_bat_unmapped(ext, st)
  cv <- cs_bat_coverage_activities(st, apps, um)
  g <- function(s, d, col = "n_now") cv[[col]][cv$stage_id == s & cv$dimension == d]
  expect_equal(g("BSC-S8", "activities (ACT, BES, BSC)"), 2)
  expect_equal(g("BSC-S8", "activities (ACT, BES, BSC)", "n_before"), 1)
  expect_equal(g("BSC-S8", "capabilities used (CAP-XXX-NNN)"), 1)          # CAP-EQP-004 counted once
  expect_equal(g("BSC-S8", "manifestations used (sub-capabilities)"), 1)
  expect_equal(g("BSC-S1", "manifestations used (sub-capabilities)", "n_before"), 0)
  expect_equal(g("BSC-S1", "unmapped requirements (listed, not forced onto a capability)"), 1)
  expect_equal(g("BSC-S5", "activities (ACT, BES, BSC)"), 0)                 # every stage present, zeros included
  bad <- ext; bad$activities[[1]]$stage <- "BSC-S9"
  expect_error(cs_bat_activity_stages(bad), "Unknown stage")
})

test_that("NAICS stage map follows module.yml roles and BSC citations", {
  ind <- list(list(naics = "212393", label = "Other chemical mineral mining", role = "battery_chain", group = "mining_extraction", stages = list("BSC-S1")),
              list(naics = "325180", label = "Other inorganic", role = "battery_chain", group = "refining_conversion", stages = list("BSC-S2", "BSC-S3")),
              list(naics = "335911", label = "Storage battery", role = "ev_adjacent", group = "batteries"),
              list(naics = "333249", label = "Other industrial machinery", role = "comparator", group = "machinery"),
              list(naics = "3361", label = "Motor vehicles", role = "focal", group = "vehicles"))
  ext <- list(activities = list(list(id = "BSC-17", stage = "BSC-S8", naics = list("333249", "333994"))))
  m <- cs_bat_naics_stages(ind, ext)
  expect_setequal(paste(m$naics, m$stage_id), c("212393 BSC-S1", "325180 BSC-S2", "325180 BSC-S3", "335911 BSC-S4", "333249 BSC-S8"))
  expect_false(any(m$naics == "3361"))
  expect_equal(m$pre_existing[m$naics == "335911"], TRUE)
  expect_equal(m$pre_existing[m$naics == "212393"], FALSE)
})

test_that("HS coverage flags Census, meaningful Atlas and none separately", {
  c <- cs_bat_hs_coverage(fx_hs(), census_codes = c("283691", "850760", "854913"), atlas_hs92_codes = c("283691", "850780", "870390"))
  expect_equal(c$coverage[c$hs6 == "283691"], "Census and Atlas (meaningful HS92)")
  expect_equal(c$coverage[c$hs6 == "850760"], "Census only (no meaningful HS92 equivalent)")   # weak HS92 is not usable
  expect_equal(c$coverage[c$hs6 == "741011"], "none")                                          # no Atlas row in fixture
  expect_true(c$atlas_series[c$hs6 == "850760"])
  expect_false(c$atlas_data_usable[c$hs6 == "850760"])
})

test_that("import values by stage split code classes and skip missing cells", {
  v <- cs_bat_imports_by_stage(fx_imp(), fx_hs())
  a <- v[v$stage_id == "BSC-S2" & v$code_class == "all codes", ]
  expect_equal(a$imports_usd, 150)
  expect_equal(a$n_codes_with_value, 2)
  expect_equal(v$imports_usd[v$stage_id == "BSC-S2" & v$code_class == "mixed heading"], 150)
  expect_false(any(v$stage_id == "BSC-S7"))           # the only S7 row is missing: no value invented
  dup <- rbind(fx_hs(), fx_hs()[1, ])
  expect_error(cs_bat_imports_by_stage(fx_imp(), dup), "listed twice")
})

test_that("partner shares use the world row as denominator and respect membership years", {
  s <- cs_bat_partner_share(fx_imp(), fx_hs(), df(iso3 = "CHN", since_year = -Inf), "China")
  st <- s[s$level == "stage" & s$stage_id == "BSC-S2" & s$code_class == "all codes", ]
  expect_equal(st$share, 50 / 150)
  expect_equal(s$share[s$level == "hs6" & s$id == "850760"], 0.7)
  f <- cs_bat_partner_share(fx_imp(), fx_hs(), df(iso3 = c("CHL", "KOR"), since_year = c(2004, 2025)), "FTA")
  expect_equal(f$share[f$level == "hs6" & f$id == "283691"], 0.6)      # KOR not yet a member in 2024 (fixture)
  # Census country-group rows (APEC, EU27) overlap countries: never ranked, never in a partner group
  grp <- rbind(fx_imp(), df(code = "283691", partner = c("CENSUS-0026", "EU27"), year = 2024L, value = c(90, 5), status = "reported"))
  tp <- cs_bat_top_partners(grp, fx_hs(), 2024, n = 2)
  expect_equal(tp$partner[tp$stage_id == "BSC-S2"], c("CHL", "CHN"))
  expect_equal(tp$countries_sum_minus_world_usd[tp$stage_id == "BSC-S2"][1], 0)
  g2 <- cs_bat_partner_share(grp, fx_hs(), df(iso3 = c("CHL", "EU27", "CENSUS-0026"), since_year = -Inf), "x")
  expect_equal(g2$share[g2$level == "hs6" & g2$id == "283691"], 0.6)
  expect_equal(cs_bat_is_country(c("CHN", "WLD", "EU27", "CENSUS-0026")), c(TRUE, FALSE, FALSE, FALSE))
})

test_that("FTA members start in the year of entry on 1 January, else the next year", {
  a <- df(iso3 = c("AUS", "COL", "COL", "JPN"), agreement = c("U.S. FTA", "U.S. FTA", "U.S. FTA", "Other"),
          membership_status = "in_force", since = c("2005-01-01", "2012-05-15", "2012-05-15", "2020-01-01"))
  m <- cs_bat_fta_members(a)
  expect_equal(m$iso3, c("AUS", "COL"))
  expect_equal(m$since_year, c(2005L, 2013L))
})

test_that("stage RCA uses meaningful HS92 codes once and reports missing rows as not_available", {
  hs <- fx_hs()
  sc <- cs_bat_stage_codes_hs92(hs, "yes")
  expect_setequal(sc$hs92_equivalent, c("283691", "282520", "741011"))
  atlas <- df(year = 2024L, country_iso3_code = c("CHL", "CHL", "USA"), product_hs92_code = c("283691", "282520", "283691"),
              export_value = c(30, 10, 5), world_product = c(100, 100, 100), world_total = 10000)
  totals <- df(country_iso3_code = c("CHL", "USA", "DEU"), year = 2024L, export_value = c(100, 2000, 1000))
  r <- cs_bat_stage_rca(atlas, totals, sc[sc$stage_id == "BSC-S2", ], c("CHL", "USA", "DEU"))
  expect_equal(r$rca[r$country == "CHL"], (40 / 100) / (200 / 10000))
  expect_equal(r$rca[r$country == "USA"], (5 / 2000) / (200 / 10000))
  expect_true(is.na(r$rca[r$country == "DEU"]))
  expect_equal(r$status[r$country == "DEU"], "not_available")
})

test_that("mineral shares keep withheld and not-listed US cells apart and never impute", {
  obs <- df(
    indicator_id = c(rep("usgs_mcs.lithium_mine_production", 5), rep("iea_cm.lithium_refining_supply", 4)),
    geo_id = c("AUS", "CHL", "USA", "USGS-OTHER", "WLD", "CHN", "CHL", "IEA-ROW", "WLD"),
    geo_level = c("country", "country", "country", "region_custom", "world", "country", "country", "region_custom", "world"),
    classification_code = c(rep("LITHIUM: Mine production", 5), rep("Lithium - Refining", 4)),
    period = c(rep("2025", 5), rep("2025", 4)),
    value = c(90, 60, NA, 0, 200, 70, 20, 10, 100),
    unit = c(rep("metric tons (lithium content)", 5), rep("kt", 4)),
    status = c("estimated_by_source", "reported", "withheld_disclosure", "zero", "estimated_by_source", rep("reported", 4)),
    evidence_type = "observed", quality_note = c(rep("", 4), "Excludes U.S. production.", rep("", 4)),
    source_id = c(rep("usgs_mcs", 5), rep("iea_critical_minerals", 4)))
  sh <- cs_bat_mineral_shares(obs)
  expect_true(is.na(sh$share[sh$geo_id == "USA"]))
  expect_equal(sh$status[sh$geo_id == "USA"], "withheld_disclosure")
  expect_equal(sh$share[sh$geo_id == "AUS"], 0.45)
  expect_equal(unique(sh$stage_id[sh$source_id == "iea_critical_minerals"]), "BSC-S2")
  sm <- cs_bat_mineral_summary(sh)
  u <- sm[sm$source_id == "usgs_mcs", ]
  expect_equal(u$top1, "AUS"); expect_equal(u$us_status, "withheld_disclosure"); expect_true(is.na(u$top3_share))  # only 2 listed with values
  i <- sm[sm$source_id == "iea_critical_minerals", ]
  expect_match(i$us_status, "^not listed")
  expect_equal(i$listed_plus_residual_over_total, 1)
  expect_equal(i$mineral, "lithium")
  # IEA's 2025 column is labelled as the base-year value of the base-case table, not as history
  expect_equal(i$value_basis, "IEA base-year value (from the base-case table)")
  expect_equal(u$value_basis, "USGS mine production as published")
  expect_equal(cs_bat_mineral_value_basis("iea_critical_minerals", "modeled"), "IEA base-case projection (modeled)")
  bad <- obs[obs$geo_level != "world", ]
  expect_error(cs_bat_mineral_shares(bad), "one world row")
})

test_that("patent stage counts sum fractional counts and give the US share", {
  pc <- df(code = c("BSC-S3", "BSC-S3", "BSC-S3", "BSC-S4"), year = c(2020L, 2020L, 2020L, 2020L),
           country = c("USA", "JPN", "KOR", "JPN"), whole = c(3, 4, 1, 2), frac = c(2.5, 3.5, 1, 2))
  k <- cs_bat_patent_stage(pc)
  s3 <- k[k$code == "BSC-S3", ]
  expect_equal(s3$patents, 7); expect_equal(s3$focal_share_frac, 2.5 / 7); expect_equal(s3$focal_share_whole, 3 / 7)
  expect_equal(k$focal_share_frac[k$code == "BSC-S4"], 0)
})

test_that("events are listed per tagged stage; untagged events get no stage", {
  ev <- list(list(event_id = "EVT-A", name = "A", start_date = "2023-12-01", affected_stages = list("BSC-S1", "BSC-S2"), suitability = "neither"),
             list(event_id = "EVT-B", name = "B", start_date = "2022-08-16"))
  e <- cs_bat_events_by_stage(ev)
  expect_equal(nrow(e$by_stage), 2)
  expect_equal(e$untagged, "EVT-B")
  ev[[1]]$affected_stages <- list("BSC-X")
  expect_error(cs_bat_events_by_stage(ev), "Unknown stage")
})

test_that("facility capacity is summed only within a unit and GCIM-linked rows stay apart", {
  fac <- df(stage = c("BSC-S4", "BSC-S4", "BSC-S4", "BSC-S3"), segment = c("cells", "cells", "cells", "separator"),
            status = c("operating", "ramping", "operating", "planned"),
            capacity_value = c("10", "5", "20", NA), capacity_unit = c("GWh/yr", "GWh/yr", "GWh/yr", NA),
            capacity_gcim_flag = c("none", "none", "tag_cites_gcim", "none"),
            data_licence = c("osi_curation", "osi_curation", "osi_curation;gcim_terms_unsettled", "naatbatt_free_with_notice"))
  k <- cs_bat_facility_capacity(fac)
  free <- k[k$stage_id == "BSC-S4" & k$licence_class == "no GCIM link", ]
  expect_equal(free$capacity_sum, 15); expect_equal(free$status_group, "operating or ramping")
  expect_equal(k$capacity_sum[k$licence_class == "GCIM-linked (terms unsettled)"], 20)
  s <- k[k$stage_id == "BSC-S3", ]
  expect_true(is.na(s$capacity_sum)); expect_equal(s$capacity_unit, "(no capacity published)"); expect_equal(s$n_naatbatt_notice_required, 1)
  expect_equal(cs_bat_facility_status_group(c("pre_fid", "under_construction", "odd")),
               c("announced, planned or pre-FID", "under construction", "(status not in groups)"))
})

test_that("the tracked battery inputs are consistent with the stage ids", {
  skip_if_not(file.exists(file.path(root, "data", "capability_space", "concordances", "battery_chain_hs6.csv")))
  hs <- utils::read.csv(file.path(root, "data", "capability_space", "concordances", "battery_chain_hs6.csv"), colClasses = "character")
  expect_true(all(hs$stage_id %in% CS_BAT_STAGES$stage_id))
  expect_silent(cs_bat_check_hs(hs))
  ext <- yaml::read_yaml(file.path(root, "data", "capability_space", "mappings", "extension_battery_supply_chain.yml"))
  st <- cs_bat_activity_stages(ext)
  expect_true(all(st$stage_id %in% CS_BAT_STAGES$stage_id))
  ev_files <- list.files(file.path(root, "data", "capability_space", "events"), pattern = "^EVT-.*\\.yml$", full.names = TRUE)
  e <- cs_bat_events_by_stage(lapply(ev_files, yaml::read_yaml))
  expect_true(all(e$by_stage$stage_id %in% CS_BAT_STAGES$stage_id))
})
