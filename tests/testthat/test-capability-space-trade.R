root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
source(file.path(root, "R", "capability_space", "cs_schema.R"))
source(file.path(root, "R", "capability_space", "cs_trade.R"))

test_that("basket rules use the longest matching prefix", {
  rules <- cs_trade_basket_rules()
  i <- cs_trade_match_rules(c("870380", "870410", "870421", "854231", "999999"), rules$prefix)
  expect_equal(rules$product_group[i[1]], "finished_vehicles_ev")
  expect_equal(rules$prefix[i[2]], "870410")
  expect_equal(rules$prefix[i[3]], "8704")
  expect_equal(rules$product_group[i[4]], "semiconductors")
  expect_true(is.na(i[5]))
  expect_false(any(duplicated(rules$prefix)))
})

test_that("basket build attaches OSI tech, dictionary sector and HS92 equivalents", {
  codes <- data.frame(hs6 = c("870380", "850760", "870321", "010111"), description = c("BEV", "Li-ion", "car", "horse"),
                      hs_versions = c("HS2017;HS2022", "HS2012;HS2017;HS2022", "HS2012", "HS2012"), stringsAsFactors = FALSE)
  osi <- data.frame(tech = c("Electric Vehicles", "Batteries", "Solar"), sub_sector = c("EV Assembly", "Battery Cells", "X"),
                    hs6 = c("870380", "850760", "870321"), excluded = c("FALSE", "FALSE", "TRUE"), stringsAsFactors = FALSE)
  eid <- data.frame(hs6 = "850760", sector = "Cells/packs", segment = "Li-ion", hs1992_join = "850780", hs1992_relationship = "n:1")
  b <- cs_trade_build_basket(codes, cs_trade_basket_rules(), osi, eid, hs92_codes = c("870321", "870390", "850780"))
  expect_equal(nrow(b), 3)                                     # 010111 is not in any rule
  expect_equal(b$osi_tech[b$hs6 == "850760"], "Batteries")
  expect_false(b$osi_in_basket[b$hs6 == "870321"])             # excluded rows are not in the basket
  expect_equal(b$hs92_code[b$hs6 == "850760"], "850780")       # dictionary join wins
  expect_equal(b$hs92_code[b$hs6 == "870321"], "870321")       # same code
  expect_equal(b$hs92_code[b$hs6 == "870380"], "870390")       # manual, flagged as no equivalent
  expect_match(b$hs92_relationship[b$hs6 == "870380"], "no HS92 equivalent")
})

test_that("Census JSON parsing drops repeated predicate columns and maps partners", {
  m <- rbind(c("GEN_VAL_YR", "CTY_CODE", "CTY_NAME", "I_COMMODITY", "time", "I_COMMODITY"),
             c("100", "5700", "CHINA", "870380", "2024-12", "870380"),
             c("250", "-", "TOTAL FOR ALL COUNTRIES", "870380", "2024-12", "870380"),
             c("40", "0003", "EUROPEAN UNION", "870380", "2024-12", "870380"),
             c("5", "9999", "NOWHERE", "870380", "2024-12", "870380"))
  df <- cs_trade_parse_census(m)
  expect_equal(names(df), c("GEN_VAL_YR", "CTY_CODE", "CTY_NAME", "I_COMMODITY", "time"))
  cty <- data.frame(census_code = c("-", "0003", "5700"), iso3 = c("WLD", "EU27", "CHN"),
                    geo_level = c("world", "country_group", "country"), stringsAsFactors = FALSE)
  long <- cs_trade_census_long(df, "I_COMMODITY", "GEN_VAL_YR", "imports", cty)
  expect_equal(long$counterpart_geo_id, c("CHN", "WLD", "EU27", "CENSUS-9999"))
  expect_equal(long$partner_mapped, c(TRUE, TRUE, TRUE, FALSE))
  sh <- cs_trade_partner_shares(long)
  expect_equal(sh$share[sh$counterpart_geo_id == "CHN"], 0.4)
  expect_equal(sh$share[sh$counterpart_geo_id == "EU27"], 0.16)
  obs <- cs_trade_census_obs(long, "trade_hs", "census_trade_hs", "HS2022", "intltrade/imports/hs",
                             list(vintage = "2026-12-15", extraction_date = "2026-12-15"))
  expect_equal(unique(obs$indicator_id), "trade_hs.imports_general")
  expect_equal(obs$quality_flag, c("good", "good", "good", "caution"))
  expect_true(all(obs$status == "reported"))
})

test_that("HHI, growth and balance", {
  l <- data.frame(flow = "imports", variable = "GEN_VAL_YR", code = "x",
                  counterpart_geo_id = c("CHN", "MEX", "WLD", "EU27", "WLD"), partner_level = c("country", "country", "world", "country_group", "world"),
                  year = c("2024", "2024", "2024", "2024", "2023"), value = c(75, 25, 100, 10, 80), stringsAsFactors = FALSE)
  h <- cs_trade_hhi(l)
  expect_equal(h$hhi, 0.75^2 + 0.25^2)
  expect_equal(h$n_partners, 2L)
  g <- cs_trade_growth(l)
  expect_equal(g$growth, 0.25)
  e <- data.frame(code = "x", counterpart_geo_id = c("WLD", "JPN"), year = "2024", variable = "ALL_VAL_YR", value = c(30, 5))
  b <- cs_trade_balance(l, e)
  expect_equal(b$balance[b$counterpart_geo_id == "WLD" & b$year == "2024"], -70)
  expect_equal(b$balance[b$counterpart_geo_id == "JPN"], 5)    # imports absent -> 0
  expect_equal(b$balance[b$counterpart_geo_id == "WLD" & b$year == "2023"], -80)
})

test_that("unit values use only lines counted in vehicles", {
  df <- data.frame(I_COMMODITY = c("8703800010", "8703800020", "8703800090"), GEN_VAL_YR = c("100", "300", "50"),
                   GEN_QY1_YR = c("2", "2", "1000"), UNIT_QY1 = c("NO", "NO", "KG"), CTY_CODE = "5700", time = "2024-12")
  u <- cs_trade_unit_values(df, "I_COMMODITY", "GEN_VAL_YR", "GEN_QY1_YR")
  expect_equal(u$unit_value, 100)
})

test_that("Atlas chunk aggregation, world share and RCA", {
  ch <- data.frame(country_iso3_code = c("A", "A", "B", "B"), product_hs92_code = c("870390", "010111", "870390", "010111"),
                   year = 2020L, export_value = c(10, 90, 30, 70), import_value = 0, global_market_share = 0)
  r <- cs_trade_atlas_chunk(ch, "870390")
  expect_equal(nrow(r$basket), 2)
  expect_equal(sort(r$totals$export_value), c(100, 100))
  x <- cs_trade_atlas_rca(r$basket, r$totals)
  expect_equal(x$world_share[x$country_iso3_code == "A"], 0.25)
  expect_equal(x$rca[x$country_iso3_code == "A"], (10 / 100) / (40 / 200))
  hg <- cs_trade_hs92_groups(data.frame(hs6 = c("870380", "870390"), hs92_code = "870390",
                                        product_group = c("finished_vehicles_ev", "finished_vehicles_ice")))
  expect_equal(hg$product_group, "finished_vehicles_ice")
  expect_equal(cs_trade_hs_version(c(2013, 2017, 2022)), c("HS2012", "HS2017", "HS2022"))
})

test_that("Census codes mapping to the same ISO3 are summed", {
  df <- data.frame(GEN_VAL_YR = c("3", "4"), CTY_CODE = c("5082", "5083"), CTY_NAME = c("GAZA", "WEST BANK"),
                   I_COMMODITY = "870380", time = "2024-12", stringsAsFactors = FALSE)
  cty <- data.frame(census_code = c("5082", "5083"), iso3 = "PSE", geo_level = "country", stringsAsFactors = FALSE)
  l <- cs_trade_census_long(df, "I_COMMODITY", "GEN_VAL_YR", "imports", cty)
  expect_equal(nrow(l), 1)
  expect_equal(l$value, 7)
  expect_equal(l$cty_code, "5082+5083")
})

test_that("codes are enumerated from Census rows with HS versions and latest description", {
  df <- data.frame(I_COMMODITY = c("870380", "870380", "870390", "8703"), I_COMMODITY_SDESC = c("old", "new", "other", "hd"),
                   time = c("2017-12", "2024-12", "2015-12", "2024-12"), stringsAsFactors = FALSE)
  x <- cs_trade_codes_from_census(df, "I_COMMODITY", "I_COMMODITY_SDESC")
  expect_equal(x$hs6, c("870380", "870390"))
  expect_equal(x$description[1], "new")
  expect_equal(x$hs_versions[1], "HS2017;HS2022")
  expect_equal(x$hs_versions[2], "HS2012")
  expect_true(all(nchar(cs_trade_basket_headings()) == 4))
  expect_true("8703" %in% cs_trade_basket_headings())
})

test_that("unit values are re-aggregated when Census codes share an ISO3", {
  uv <- data.frame(flow = "exports", hs6 = "870323", time = "2020-12", v = c(100, 300), q = c(1, 3), stringsAsFactors = FALSE)
  a <- cs_trade_unit_values_partner(uv, c("PSE", "PSE"))
  expect_equal(nrow(a), 1)
  expect_equal(a$unit_value, 100)
})

test_that("NAICS versions and successor codes", {
  expect_equal(cs_trade_naics_version(c(2016, 2017, 2022, 2023)), c("NAICS2012", "NAICS2017", "NAICS2017", "NAICS2022"))
  s <- cs_trade_naics_successors()
  expect_equal(s$successor[s$naics_module == "335911"], "335910")
  expect_true(all(nchar(s$continuous_parent) == 5))
})

test_that("each basket technology has rules; grid rules carry activity ids and keep auto unchanged", {
  expect_setequal(cs_trade_basket_technologies(), c("auto", "grid"))
  auto <- cs_trade_basket_rules()
  expect_identical(auto, cs_trade_basket_rules("auto"))
  expect_false("activity_ids" %in% names(auto))
  grid <- cs_trade_basket_rules("grid")
  expect_false(any(duplicated(grid$prefix)))
  expect_true(all(grid$specificity %in% c("exact", "partial", "ambiguous")))
  expect_true(all(c("8504", "8535", "8536", "8537", "8538", "8544", "8546", "8547", "7225", "7226", "8541", "8501") %in%
                    cs_trade_basket_headings(grid)))
  i <- cs_trade_match_rules(c("853641", "853529", "722511", "854430"), grid$prefix)
  expect_equal(grid$product_group[i[1]], "relays")
  expect_equal(grid$activity_ids[i[1]], "GRD-13")
  expect_equal(grid$product_group[i[2]], "switchgear_hv")
  expect_equal(grid$specificity[i[3]], "exact")
  expect_true(is.na(i[4]))                                     # vehicle wiring harnesses stay auto-only
  expect_error(cs_trade_basket_rules("nope"), "No trade basket rules")
})

test_that("mapping activities become activity_ids on a technology basket", {
  acts <- list(list(id = "GRD-05", hs6 = list("850423")), list(id = "GRD-06", hs6 = c("850422", "850423")),
               list(id = "GRD-02", hs6 = list()))
  m <- cs_trade_mapping_hs6(acts)
  expect_equal(nrow(m), 3)
  expect_equal(nrow(cs_trade_mapping_hs6(list())), 0)
  codes <- data.frame(hs6 = c("850423", "853641", "722519"), description = c("LPT", "relay", "NOES"),
                      hs_versions = "HS2022", stringsAsFactors = FALSE)
  osi <- data.frame(tech = "Electric Grid", sub_sector = "Transformers", hs6 = "850423", excluded = "FALSE", stringsAsFactors = FALSE)
  eid <- data.frame(hs6 = "722519", sector = "Electrical steel", segment = "NGO", hs1992_join = "722510", hs1992_relationship = "n:1")
  b <- cs_trade_build_basket(codes, cs_trade_basket_rules("grid"), osi, eid, hs92_codes = c("850423", "853641"), activities = m)
  expect_equal(b$activity_ids[b$hs6 == "850423"], "GRD-05;GRD-06")
  expect_equal(b$activity_ids[b$hs6 == "853641"], "GRD-13")    # from the rule
  expect_true(is.na(b$activity_ids[b$hs6 == "722519"]))
  expect_equal(b$hs92_code[b$hs6 == "722519"], "722510")
  expect_equal(names(b)[5:6], c("mapping_quality", "activity_ids"))
  ba <- cs_trade_build_basket(codes[1, ], cs_trade_basket_rules("auto"), osi, eid, hs92_codes = "850423")
  expect_false("activity_ids" %in% names(ba))
})

test_that("basket codes round-trip by technology", {
  expect_equal(cs_trade_basket_code("materials"), "basket:materials")
  expect_equal(cs_trade_basket_code("relays", "grid"), "basket:grid:relays")
  expect_equal(cs_trade_basket_tech(c("basket:materials", "basket:grid:relays", "850423", NA)), c("auto", "grid", NA, NA))
  l <- data.frame(flow = "imports", variable = "GEN_VAL_YR", code = c("853641", "853649", "850423"), counterpart_geo_id = "WLD",
                  partner_level = "world", year = "2024", value = c(1, 2, 5), stringsAsFactors = FALSE)
  g <- cs_trade_group_sum(l, data.frame(hs6 = c("853641", "853649"), product_group = "relays"), "grid")
  expect_equal(g$code, "basket:grid:relays"); expect_equal(g$value, 3)
})

test_that("battery-chain rules add separate groups and leave existing basket rows unchanged", {
  rules <- cs_trade_basket_rules()
  i <- cs_trade_match_rules(c("854913", "854912", "283329", "283324", "741011", "903033"), rules$prefix)
  expect_equal(rules$product_group[i[1]], "battery_chain_recycling")
  expect_true(is.na(i[2]))                                       # 854912 = waste containing Pb/Cd/Hg: not in the chain
  expect_equal(rules$product_group[i[3]], "battery_chain_materials")
  expect_equal(rules$product_group[i[4]], "materials")           # pre-existing battery codes keep their group
  expect_equal(rules$product_group[i[5]], "battery_chain_materials")
  expect_equal(rules$product_group[i[6]], "battery_chain_equipment")
  expect_true(all(c("2530", "8549", "8548", "7410", "7607", "9031") %in% cs_trade_basket_headings()))
  basket <- read.csv(file.path(root, "data", "capability_space", "concordances", "auto_trade_hs6.csv"), colClasses = "character", na.strings = "")
  j <- cs_trade_match_rules(basket$hs6, rules$prefix)
  expect_false(any(is.na(j)))
  expect_equal(rules$product_group[j], basket$product_group)    # every row still follows the rules
  expect_equal(rules$prefix[j], basket$rule_prefix)
  expect_false(any(duplicated(basket$hs6)))
})

test_that("dictionary HS92 joins judged unusable are not used for the Atlas pull", {
  codes <- data.frame(hs6 = c("854913", "283329"), description = c("battery waste", "sulphates nesoi"),
                      hs_versions = c("HS2022", "HS2012;HS2017;HS2022"), stringsAsFactors = FALSE)
  osi <- data.frame(tech = "Batteries", sub_sector = "x", hs6 = "854913", excluded = "FALSE", stringsAsFactors = FALSE)
  eid <- data.frame(hs6 = c("854913", "283329"), sector = "s", segment = "g", hs1992_join = c("382390", "283329"),
                    hs1992_relationship = c("n:n", "1:n"), stringsAsFactors = FALSE)
  b <- cs_trade_build_basket(codes, cs_trade_basket_rules(), osi, eid, hs92_codes = c("382390", "283329"))
  expect_true(is.na(b$hs92_code[b$hs6 == "854913"]))
  expect_match(b$hs92_relationship[b$hs6 == "854913"], "no usable HS92 equivalent")
  expect_equal(b$hs92_code[b$hs6 == "283329"], "283329")
  expect_equal(b$product_group, c("battery_chain_materials", "battery_chain_recycling"))
})

test_that("rows keep the vintage of the raw file they come from", {
  hv <- data.frame(flow = c("imports", "exports", "imports", "exports"), heading = c("2833", "2833", "8549", "8549"),
                   vintage = c("2026-12-18", "2026-12-18", "2026-12-21", NA), stringsAsFactors = FALSE)
  basket <- data.frame(hs6 = c("283329", "854913"), product_group = "g", stringsAsFactors = FALSE)
  v <- cs_trade_hs_row_vintage(c("283329", "854913", "854913", "283329", "basket:g", "854913"),
                               c("imports", "imports", "exports", "both", "imports", "both"), hv, basket)
  expect_equal(v, c("2026-12-18", "2026-12-21", NA, "2026-12-18", "2026-12-21", "2026-12-21"))
  # one basket per technology: group codes look up their own basket, single codes need none
  grid <- data.frame(hs6 = "283329", product_group = "g", stringsAsFactors = FALSE)
  bs <- list(auto = basket, grid = grid)
  expect_equal(cs_trade_hs_row_vintage(c("basket:g", "basket:grid:g", "854913"), rep("imports", 3), hv, bs),
               c("2026-12-21", "2026-12-18", "2026-12-21"))
  expect_true(is.na(cs_trade_hs_row_vintage("basket:grid:none", "imports", hv, bs)))
  expect_true(is.na(cs_trade_latest_vintage(c(NA, ""))))
  expect_equal(cs_trade_latest_vintage(c("2026-12-18", "2026-12-21")), "2026-12-21")
})

test_that("extending the basket appends new codes only", {
  old <- data.frame(hs6 = c("850760", "870380"), product_group = c("ev_components", "finished_vehicles_ev"), stringsAsFactors = FALSE)
  new <- data.frame(hs6 = c("854913", "850760"), product_group = c("battery_chain_recycling", "CHANGED"), extra = 1, stringsAsFactors = FALSE)
  x <- cs_trade_extend_basket(old, new)
  expect_equal(x$hs6, c("850760", "854913", "870380"))
  expect_equal(x$product_group[x$hs6 == "850760"], "ev_components")
  expect_equal(names(x), names(old))
})

test_that("battery-chain stage concordance is complete and consistent with the trade basket", {
  bc <- read.csv(file.path(root, "data", "capability_space", "concordances", "battery_chain_hs6.csv"), colClasses = "character", na.strings = "")
  basket <- read.csv(file.path(root, "data", "capability_space", "concordances", "auto_trade_hs6.csv"), colClasses = "character", na.strings = "")
  expect_equal(nrow(cs_trade_check_battery_chain(bc, basket)), 0)
  audit <- c("253090", "260400", "260500", "260200", "283329", "282739", "282010", "282090", "280519", "283699", "282690",
             "292090", "390469", "285390", "283529", "284169", "380190", "741011", "741012", "741021", "741022", "760711",
             "760719", "854913", "854914", "854919", "262099", "810530", "750300", "841939", "842010", "903180", "903033")
  expect_true(all(audit %in% bc$hs6))
  expect_equal(bc$hs_version_first[bc$hs6 %in% c("854913", "854914", "854919")], rep("HS2022", 3))
  expect_false("854912" %in% bc$hs6)
  expect_true(all(bc$mapping_status == "DRAFT"))
  expect_true(all(bc$confidence %in% c("high", "medium", "low")))
  expect_true(all(setdiff(cs_trade_battery_stages()$stage_id, "BSC-S5") %in% bc$stage_id))
  # a bad stage is caught
  bc$stage[1] <- "cell_manufacturing"
  expect_true("bad_stage" %in% cs_trade_check_battery_chain(bc, basket)$check)
})
