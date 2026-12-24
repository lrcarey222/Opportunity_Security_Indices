root <- normalizePath(file.path(testthat::test_path(), "..", ".."), winslash = "/", mustWork = FALSE)
for (f in c("cs_schema.R", "cs_battery_facilities.R")) source(file.path(root, "R", "capability_space", f), local = TRUE)

rd_chr <- function(p) utils::read.csv(p, colClasses = "character", na.strings = character(), check.names = FALSE,
                                      encoding = "UTF-8", fileEncoding = "UTF-8")
df <- function(...) data.frame(..., stringsAsFactors = FALSE)

# Minimal inputs in the column layout of the tracked files (only the columns the builder reads).
fx_pp <- function() df(
  plant_id = c("C01", "C02", "L01", "L02", "L03", "M10", "L16"),
  stage = c("cells", "cells", "lithium", "lithium", "lithium", "cam", "lithium"),
  product = c("NCA cells", "LFP cells", "lithium carbonate (brine)", "lithium hydroxide (conversion of imported carbonate)",
              "lithium carbonate (recycled)", "LFP cathode", "lithium chemicals (small announced)"),
  company = c("Pipeline name A", "Gotion (Big Rapids)", "Albemarle (Silver Peak)", "Arcadium / Rio Tinto", "R3 Lithium",
              "Unidentified project", "Small announced: A, B"),
  owner_country = c("JPN", "CHN", "USA", "GBR/AUS", "USA", "UNK", "USA/AUS"),
  chinese_link = c("none", "owned", "none", "none", "none", "unknown", "none"),
  state = c("NV", "MI", "NV", "NC", "GA", "SC", "various"), city = c("Sparks", "Big Rapids", "Silver Peak", "Bessemer City", "Covington", "", ""),
  nameplate = c("38", "0", "5000", "15000", "2500", "50", "25390"),
  unit = c("GWh/yr", "GWh/yr", "t/yr Li2CO3", "t/yr LiOH", "t/yr Li2CO3", "kt/yr", "t/yr LCE approx"),
  status = c("operating", "cancelled", "operating", "operating", "ramping", "announced", "announced"),
  status_note = c("", "abandoned", "", "", "recycled feed", "owner not identified", ""),
  online_year = c("2017", "", "2025", "2022", "2027", "2028", "2030"),
  gcim_facility_id = c("F000402 (part)", "", "F000449", "F000463", "F000453", "F000414", "various"),
  tag = c("[J] recalled", "[S] ENR", "[S] GCIM", "[S] GCIM; [D] LCE", "[S] GCIM", "[S] GCIM; [J] p", "[S] GCIM"),
  source = c("GCIM row", "https://example.org", "GCIM", "GCIM", "GCIM", "GCIM", "GCIM"))
fx_own <- function() df(plant_id = "USBC001", pipeline_plant_id = "C01", operator = "Panasonic Energy",
                        ultimate_owner = "Panasonic Holdings", owner_hq_iso3 = "JPN", chinese_link = "none",
                        status_dec2026 = "operating", state = "NV", nameplate_gwh = "38")
fx_loc <- function() df(plant_id = c("C01", "L16", "M10"), lat = c("39.5", "38.57", ""), lon = c("-119.4", "-109.5", ""),
                        precision = c("address", "address", "none"), site_differs = c("FALSE", "FALSE", "FALSE"))
fx_nb <- function() df(naat_id = c("3100", "3044", "3045", "3050", "3062"),
                       stage = c("electrolyte", "electrolyte", "electrolyte", "electrolyte", "electrolyte"),
                       company = c("Tinci Materials Texas", "Enchem America LLC", "Enchem America LLC", "Enchem Canada", "Honeywell"),
                       city = c("Baytown", "Commerce", "Commerce", "Windsor", "Geismar"), state = c("TX", "GA", "GA", "ON", "LA"),
                       country = c("US", "US", "US", "Canada", "US"), status = c("construction", "planned", "operating", "planned", "planned"),
                       capacity = c("2e+05", "150000", "20000", "250000", ""), units = c("MT/yr", "MT/yr", "MT/yr", "MT/yr", ""),
                       hq_country = c("China", "Republic of Korea", "Republic of Korea", "Republic of Korea", ""),
                       qc_year = c("2026", "2026", "2023", "2026", "2024"), notes = c("", "Facility will\n\nexpand", "", "", ""))
fx_pcam <- function() df(stage = c("lfp_cam", "pcam"), country = c("USA", "KOR"), site = c("SC / MI", "Gwangyang"),
                         company = c("unidentified GCIM LFP CAM rows", "POSCO"), owner_hq = c("UNK", "KOR"),
                         capacity_kt = c("65", "1"), capacity_note = c("F000414 SC 50 kt", ""), status_2026_12 = c("announced", "operating"),
                         source = c("pipeline.md M10", "x"))
fx_lith <- function() df(project_id = c("US-SILVERPEAK", "CL-SQM"), country = c("USA", "Chile"), owners = c("Albemarle 100%", "SQM"),
                         operator = c("Albemarle", "SQM"), kt_product_2030 = c("5", "210"), status_2030 = c("operating", "operating"),
                         source = c("GCIM", "x"))
fx_xref <- df(source_file = c("pcam_lfp_plants.csv", "lithium_ownership_projects.csv"),
              source_key = c("lfp_cam|USA|SC / MI", "US-SILVERPEAK"), plant_ids = c("M10", "L01"), basis = c("a", "b"))

build_fx <- function() {
  fac <- rbind(cs_bf_from_pipeline(fx_pp(), fx_own(), fx_loc()), cs_bf_from_naatbatt_components(fx_nb()))
  fac <- cs_bf_apply_xrefs(fac, fx_pcam(), fx_lith(), fx_xref)
  fac$site_group <- cs_bf_site_group(fac$operator, fac$city, fac$state)
  fac[, CS_BF_COLUMNS]
}

test_that("stage ids are the eight battery supply-chain stages", {
  expect_equal(CS_BF_STAGES$stage_id, sprintf("BSC-S%d", 1:8))
  expect_equal(CS_BF_STAGES$stage_name[c(1, 4, 7, 8)], c("mining_extraction", "cell_manufacturing", "recycling_recovery", "production_equipment"))
})

test_that("pipeline rows map to stages with the documented override and extraction rule", {
  fac <- build_fx()
  g <- function(id, col) fac[[col]][fac$facility_id == id]
  expect_equal(g("USBF-PL-C01", "stage"), "BSC-S4")
  expect_equal(g("USBF-PL-L01", "stages_covered"), "BSC-S1;BSC-S2")        # brine: on-site extraction
  expect_equal(g("USBF-PL-L02", "stages_covered"), "BSC-S2")                # conversion only
  expect_equal(g("USBF-PL-L03", "stage"), "BSC-S7")                         # recycled feed override
  expect_equal(g("USBF-PL-L03", "stages_covered"), "BSC-S7;BSC-S2")
  expect_equal(g("USBF-PL-L03", "recycled_feed"), "yes")
  expect_true(is.na(g("USBF-PL-L02", "recycled_feed")))                     # not stated, not "no"
  expect_equal(g("USBF-PL-M10", "stage"), "BSC-S3")
})

test_that("owners, HQ codes and missing values are copied, never invented", {
  fac <- build_fx()
  g <- function(id, col) fac[[col]][fac$facility_id == id]
  # Cells take operator / owner / HQ from the ownership table and reference its plant_id.
  expect_equal(g("USBF-PL-C01", "cell_plant_id"), "USBC001")
  expect_equal(g("USBF-PL-C01", "operator"), "Panasonic Energy")
  expect_equal(g("USBF-PL-C01", "ultimate_owner"), "Panasonic Holdings")
  # A cell row without an ownership row keeps the pipeline values and says so.
  expect_true(is.na(g("USBF-PL-C02", "cell_plant_id")))
  expect_equal(g("USBF-PL-C02", "operator"), "Gotion (Big Rapids)")
  expect_match(g("USBF-PL-C02", "notes"), "Not in us_battery_cell_plants_ownership.csv")
  expect_equal(g("USBF-PL-C02", "capacity_value"), "0")                     # source zero kept as zero
  expect_true(is.na(g("USBF-PL-C02", "online_year")))
  expect_equal(g("USBF-PL-L02", "owner_hq_iso3"), "GBR;AUS")
  expect_true(is.na(g("USBF-PL-M10", "owner_hq_iso3")))                     # UNK -> not stated
  expect_true(is.na(g("USBF-PL-L02", "ultimate_owner")))                    # no source states it
  expect_equal(g("USBF-PL-L01", "ultimate_owner"), "Albemarle 100%")        # from lithium_ownership_projects
  expect_match(g("USBF-PL-M10", "also_in"), "pcam_lfp_plants.csv \\[lfp_cam\\|USA\\|SC / MI\\]")
  expect_equal(g("USBF-PL-L16", "record_type"), "aggregate_of_projects")
  expect_true(is.na(g("USBF-PL-L16", "lat")))                               # one site's coordinates not used for an aggregate
  expect_true(is.na(g("USBF-PL-L16", "state")))                             # 'various'
  expect_equal(g("USBF-PL-C01", "lat"), "39.5")
  expect_true(is.na(g("USBF-PL-M10", "location_precision")))                # NAATBatt 'none'
  expect_equal(g("USBF-PL-C01", "capacity_gcim_flag"), "gcim_match_only")
  expect_equal(g("USBF-PL-L01", "capacity_gcim_flag"), "tag_cites_gcim")
  expect_equal(g("USBF-PL-C02", "capacity_gcim_flag"), "none")
  expect_match(g("USBF-PL-L01", "data_licence"), "gcim_terms_unsettled")
  expect_equal(g("USBF-PL-L01", "online_year_basis"), "start_year_in_source")
  expect_equal(g("USBF-PL-M10", "online_year_basis"), "expected_year_in_source")
})

test_that("NAATBatt component rows: US only, statuses mapped, planned kept apart, units verbatim", {
  fac <- build_fx()
  nb <- fac[startsWith(fac$facility_id, "USBF-NB-"), ]
  expect_setequal(nb$facility_id, c("USBF-NB-3100", "USBF-NB-3044", "USBF-NB-3045", "USBF-NB-3062"))   # Canadian row dropped
  expect_equal(nb$status[nb$facility_id == "USBF-NB-3100"], "under_construction")
  expect_equal(nb$status[nb$facility_id == "USBF-NB-3044"], "planned")
  expect_equal(nb$capacity_value[nb$facility_id == "USBF-NB-3100"], "200000")
  expect_true(is.na(nb$capacity_value[nb$facility_id == "USBF-NB-3062"]))
  expect_true(is.na(nb$owner_hq_iso3[nb$facility_id == "USBF-NB-3062"]))
  expect_equal(nb$owner_hq_iso3[nb$facility_id == "USBF-NB-3044"], "KOR")
  expect_equal(nb$notes[nb$facility_id == "USBF-NB-3044"], "Facility will expand")
  expect_true(all(nb$stage == "BSC-S3") && all(nb$data_licence == "naatbatt_free_with_notice"))
  # Phases of one site share a site group.
  expect_equal(nb$site_group[nb$facility_id == "USBF-NB-3044"], nb$site_group[nb$facility_id == "USBF-NB-3045"])
})

test_that("unmapped or stale secondary rows stop the build", {
  fac <- rbind(cs_bf_from_pipeline(fx_pp(), fx_own(), fx_loc()), cs_bf_from_naatbatt_components(fx_nb()))
  expect_error(cs_bf_apply_xrefs(fac, fx_pcam(), fx_lith(), fx_xref[2, ]), "not in CS_BF_SECONDARY_XREF")
  stale <- rbind(fx_xref, df(source_file = "lithium_ownership_projects.csv", source_key = "US-GONE", plant_ids = "L02", basis = "x"))
  expect_error(cs_bf_apply_xrefs(fac, fx_pcam(), fx_lith(), stale), "not found")
  bad <- fx_pp(); bad$status[1] <- "mothballed"
  expect_error(cs_bf_from_pipeline(bad, fx_own(), fx_loc()), "Unknown pipeline status")
  badnb <- fx_nb(); badnb$status[1] <- "idle"
  expect_error(cs_bf_from_naatbatt_components(badnb), "Unknown NAATBatt status")
})

test_that("validator flags duplicates, vocabularies and formats", {
  fac <- build_fx()
  expect_false(any(cs_bf_validate(fac)$severity == "error"))
  bad <- rbind(fac, fac[1, ])
  bad$status[2] <- "mothballed"; bad$owner_hq_iso3[3] <- "Korea"; bad$stage[4] <- "BSC-S9"
  v <- cs_bf_validate(bad)
  expect_true(all(c("duplicate_facility_id", "status_vocab", "owner_hq_iso3_format", "stage_vocab") %in% v$check[v$severity == "error"]))
  expect_true("cell_without_ownership_row" %in% cs_bf_validate(fac)$check)
})

test_that("summaries count records, never sum capacity, and count JVs under each owner HQ", {
  fac <- build_fx()
  m <- cs_bf_stage_status_matrix(fac)
  expect_equal(nrow(m), 8)
  expect_equal(sum(m$total), nrow(fac))
  expect_equal(m$total[m$stage == "BSC-S1"], 0)
  s <- cs_bf_summarise(fac, c("stage", "status"))
  expect_equal(sum(s$n_records), nrow(fac))
  expect_false(any(grepl("capacity_sum|total_capacity", names(s))))
  h <- cs_bf_by_owner_hq(fac, "stage")
  s2 <- h[h$stage == "BSC-S2", ]
  expect_equal(s2$n_joint[s2$owner_hq_iso3 == "GBR"], 1)
  expect_equal(s2$n_sole[s2$owner_hq_iso3 == "USA"], 1)                    # L01 only (L16 is joint USA;AUS)
  expect_true("(not stated)" %in% h$owner_hq_iso3)
})

# ---- the committed table ---------------------------------------------------------------------------------------
committed <- file.path(root, "data", "capability_space", "curated", "us_battery_chain_facilities.csv")
rdir <- file.path(root, CS_BF_RESEARCH_DIR)
inputs <- file.path(rdir, c("pipeline_plants.csv", "naatbatt_locations.csv", "naatbatt_components.csv",
                            "pcam_lfp_plants.csv", "lithium_ownership_projects.csv"))

test_that("the committed facility table is exactly what cs_bf_build() makes from the tracked inputs", {
  skip_if_not(file.exists(committed) && all(file.exists(inputs)) && file.exists(file.path(root, CS_BF_CELL_TABLE)))
  fac <- cs_bf_build(pp = rd_chr(inputs[1]), own = rd_chr(file.path(root, CS_BF_CELL_TABLE)), loc = rd_chr(inputs[2]),
                     nb = rd_chr(inputs[3]), pcam = rd_chr(inputs[4]), lith = rd_chr(inputs[5]))
  cur <- utils::read.csv(committed, colClasses = "character", na.strings = "", check.names = FALSE, encoding = "UTF-8", fileEncoding = "UTF-8")
  fac[] <- lapply(fac, function(x) { x[!is.na(x) & x == ""] <- NA_character_; x })
  expect_equal(names(cur), CS_BF_COLUMNS)
  expect_equal(cur, fac, ignore_attr = TRUE)
  v <- cs_bf_validate(cur)
  expect_false(any(v$severity == "error"), info = paste(v$detail[v$severity == "error"], collapse = "; "))
})

test_that("the committed table agrees with the cell ownership table and covers every input row", {
  skip_if_not(file.exists(committed) && all(file.exists(inputs)) && file.exists(file.path(root, CS_BF_CELL_TABLE)))
  cur <- utils::read.csv(committed, colClasses = "character", na.strings = "", check.names = FALSE, encoding = "UTF-8", fileEncoding = "UTF-8")
  own <- rd_chr(file.path(root, CS_BF_CELL_TABLE)); pp <- rd_chr(inputs[1]); nb <- rd_chr(inputs[3])
  cells <- cur[!is.na(cur$cell_plant_id), ]
  o <- own[match(cells$cell_plant_id, own$plant_id), ]
  expect_equal(nrow(cells), nrow(own))
  expect_equal(cells$state, o$state)
  expect_equal(cells$owner_hq_iso3, o$owner_hq_iso3)
  expect_equal(as.numeric(cells$capacity_value), as.numeric(o$nameplate_gwh))
  expect_true(all(startsWith(o$status_dec2026, cells$status)))             # ownership status text starts with the pipeline status
  # Every pipeline row and every US NAATBatt component row is one record; nothing else is.
  expect_setequal(cur$facility_id, c(paste0("USBF-PL-", pp$plant_id), paste0("USBF-NB-", nb$naat_id[nb$country == "US"])))
  # Cancelled and paused projects are kept.
  expect_equal(sum(cur$status == "cancelled"), sum(pp$status == "cancelled"))
  expect_equal(sum(cur$status == "paused"), sum(pp$status == "paused"))
  expect_true(all(cur$stage %in% c("BSC-S2", "BSC-S3", "BSC-S4", "BSC-S7")))
})
