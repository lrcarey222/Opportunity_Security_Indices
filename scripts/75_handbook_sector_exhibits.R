#!/usr/bin/env Rscript
# US Industrial Policy Handbook 2027 research pack, producer `sectors` (chapters 1 and 4).
# Builds exhibits FIG-S01..S07, S09, S10, S12, the ch01/ch04 analytical tables, the sectors registry fragments
# (facts, evidence, sources) and the two chapter briefs. Facts only: underlying indicators, no composite scores,
# postures or recommendations.
#
# Run from the repo root:
#   OPSI_STAGES_DIR=<supply-chain-stages checkout> Rscript scripts/75_handbook_sector_exhibits.R
# Inputs (located by env var or repo-relative path; nothing hard-coded):
#   $OPSI_STAGES_DIR/data/processed/*.rds   AIB/sector indicator tables (stages commit 3c40c9d6)
#   $OPSI_STAGES_DIR/data/raw/...           raw inputs behind those tables (IEA, Ember, CIM, Comtrade)
#   data/reference/energy_hs6_master.csv    NEIS HS6 basket
#   charts/2026_year_in_review/data/processed/03_abundance   industrial electricity prices, manufacturing value added
#   subnational/outputs/sector_fit/*_plants.csv               AIZ module facility layer (CIM / USGS / EPA points)
#   data/evidence_base/studies/*.yml                          Evidence Base study records

suppressPackageStartupMessages(library(ggplot2))
here <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]), winslash = "/")) else file.path(getwd(), "scripts")
})
source(file.path(here, "utils", "handbook_io.R"))
root <- hb_find_root(); P <- hb_paths(root); hb_source_engine(root)
source(file.path(root, "R", "handbook", "hb_sectors.R"))
R <- hb_renderer(P); FAM <- R$family
OWNER <- "sectors"; SCRIPT <- "scripts/75_handbook_sector_exhibits.R"
SP <- P$stages_processed; SR <- file.path(P$stages, "data", "raw")
if (!dir.exists(SP)) stop("Stages tables not found at ", SP, ". Set OPSI_STAGES_DIR.")
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a
`%|%` <- function(a, b) ifelse(is.na(a), b, a)
fdate <- function(f) format(file.mtime(f), "%Y-%m-%d")
FD <- list()  # file dates for source notes
rds <- function(t) { f <- file.path(SP, paste0(t, ".rds")); FD[[t]] <<- fdate(f); as.data.frame(readRDS(f), stringsAsFactors = FALSE) }
rcsv <- function(key, f, ...) { FD[[key]] <<- fdate(f); utils::read.csv(f, stringsAsFactors = FALSE, check.names = FALSE, ...) }
TXT <- hb_pt(7); TXT_S <- hb_pt(6.3)
thm <- function(grid = "x") hb_theme(family = FAM, grid = grid)
cat("sectors producer: stages tables at ", SP, "\n", sep = "")

EI_TECH <- c("Solar", "Wind", "Batteries", "Electric Vehicles", "Electric Grid", "Nuclear")   # basket electro-industrial techs
FOSSIL <- c("Oil", "Gas", "Coal")
iso_name <- function(x) {
  nm <- if (requireNamespace("countrycode", quietly = TRUE)) suppressWarnings(countrycode::countrycode(x, "iso3c", "country.name")) else rep(NA_character_, length(x))
  nm <- ifelse(x == "EU", "European Union", nm)
  nm <- sub("United States", "US", nm); nm <- sub("South Korea", "Korea", nm); nm <- sub("Congo - Kinshasa", "DR Congo", nm)
  ifelse(is.na(nm), x, nm)
}

# ------------------------------------------------------------------------------------------------------------
# Registries: sources, facts, evidence
# ------------------------------------------------------------------------------------------------------------
SRC <- list()
add_src <- function(id, type, author, year, title, publisher, url, locator, license, key, neis, notes = "") {
  SRC[[id]] <<- hb_rows(HB_SRC_COLS, src_id = id, type = type, author = author, year = year, title = title, publisher = publisher,
                        url = url, accessed = "2026-12-14", locator_note = locator, license = license, bibtex_key = key,
                        neis_dataset = neis, notes = notes)
}
FACTS <- list(); NF <- 1000
addf <- function(statement, value, unit, geography, period, src, location, dataset, record = "", caveats = "", exhibits = "",
                 headline = FALSE, chapter = "1", status = "repository_computed", id = NULL) {
  if (is.null(id)) { NF <<- NF + 1; id <- sprintf("FACT-%04d", NF) }
  if (!is.null(FACTS[[id]])) stop("duplicate fact id ", id)
  FACTS[[id]] <<- hbs_fact(id, statement, value, unit, geography, period, src, location, dataset, record, status, caveats,
                           paste(exhibits, collapse = ";"), if (headline) "TRUE" else "FALSE", chapter)
  id
}
# Facts added from IEA ETP 2026 that have no fixed slot in the sequential numbering take explicit ids from FACT-1500 upward,
# so later sequential ids (FACT-1001..1499) stay stable when they are added or removed.
NX <- 1499
addx <- function(...) { NX <<- NX + 1; addf(..., id = sprintf("FACT-%04d", NX)) }
DISC <- character()   # cross-module discrepancies (returned and written into the briefs)
GAPS <- character()

stages_ds <- function(t) sprintf("NEIS supply-chain-stages table %s.rds (stages 3c40c9d6, file date %s)", t, FD[[t]] %||% "n/a")

# ------------------------------------------------------------------------------------------------------------
# Inputs
# ------------------------------------------------------------------------------------------------------------
mss <- rds("major_supplier_shares_tbl")
msm <- rds("market_share_manufacturing_tbl")
imp <- rds("import_exposure_tbl")
cur <- rds("current_import_exposure_tbl")
tcon <- rds("trade_concentration_tbl")
idep <- rds("import_dependence_tbl")
cmf <- rds("cm_fdi_projects_tbl")
mid <- rcsv("iea_midstream", file.path(SR, "iea_cleantech_Midstream.csv"))
relc <- rcsv("iea_relcost", file.path(SR, "Relative_Costs_IEA.csv"))   # ETP 2024: superseded, written to the audit table only
etp <- rcsv("iea_etp26", file.path(root, "data", "reference", "handbook", "iea_etp_2026_extract.csv"))
E <- function(id) { r <- etp[etp$etp_id == id, ]; if (nrow(r) != 1) stop("ETP 2026 extract row not found: ", id); r }
etv <- function(id) E(id)$value
ETP_DS <- function(ids) sprintf("IEA ETP 2026 extract data/reference/handbook/iea_etp_2026_extract.csv (%s)", paste(ids, collapse = ", "))
ETP_LOC <- function(ids) paste(unique(sprintf("p. %s, %s", vapply(ids, function(i) as.character(E(i)$page), ""), vapply(ids, function(i) E(i)$locator, ""))), collapse = "; ")
# BNEF Energy Transition Supply Chains 2025 (sheet "Figures 1, 3"): manufacturing capacity by facility location, 2024
bnef_f <- file.path(SR, "BNEF_Energy Transition Supply Chains 2025.xlsx")
if (!file.exists(bnef_f)) stop("BNEF workbook not found: ", bnef_f, ". Expected 'BNEF_Energy Transition Supply Chains 2025.xlsx' in $OPSI_STAGES_DIR/data/raw.")
FD$bnef <- fdate(bnef_f)
bn <- hbs_bnef_capacity(suppressMessages(readxl::read_excel(bnef_f, sheet = "Figures 1, 3", col_names = FALSE)))
BMAP <- data.frame(
  expect = c("Module", "Cell", "Wafer", "Polysilicon", "Cell", "Cathode", "Anode", "Electrolyte", "Separator", "Lithium", "Cobalt sulfate", "Nickel sulfate", "Nacelle", "Electrolyzer stack"),
  tech = c(rep("Solar", 4), rep("Batteries", 8), "Wind", "Green Hydrogen"),
  stage = c("Assembly", "Components", "Components", "Refining", "Assembly", rep("Components", 4), rep("Refining", 3), "Assembly", "Assembly"),
  label = c("modules", "cells", "wafers", "polysilicon", "cells", "cathode", "anode", "electrolyte", "separator", "lithium", "cobalt sulfate", "nickel sulfate", "nacelles", "electrolyser stacks"),
  unit = c("MW", "MW", "MW", "t", "MWh", "t", "t", "BNEF unit", "BNEF unit", "t", "t", "t", "MW", "MW"), stringsAsFactors = FALSE)
if (nrow(bn) != 14 || !all(bn$product == BMAP$expect)) stop("BNEF sheet layout changed: products are ", paste(bn$product, collapse = ", "))
bn <- cbind(bn, BMAP[, -1])
B <- function(tech, label) { r <- bn[bn$tech == tech & bn$label == label, ]; if (nrow(r) != 1) stop("BNEF row not found: ", tech, " ", label); r }
bpct <- function(x, d = 1) paste0(formatC(100 * x, format = "f", digits = d), "%")
bpu <- function(x) ifelse(x == 0, "0%", ifelse(x < 0.01, bpct(x, 2), bpct(x, 1)))
bname <- function(r) ifelse(r$tech == "Solar", paste("solar", r$label), ifelse(r$tech == "Batteries", ifelse(r$stage == "Refining", paste(r$label, "refining"), paste("battery", r$label)),
                                                                              ifelse(r$tech == "Wind", paste("wind", r$label), r$label)))
BNEF_DS <- sprintf("BNEF Energy Transition Supply Chains 2025 workbook, sheet 'Figures 1, 3' (stages data/raw, file %s)", FD$bnef)
imo <- rds("investment_momentum_tbl")
cim_mod_gw <- imo$value[imo$data_type == "raw" & imo$iso3c %in% "USA" & imo$tech == "Solar" & imo$supply_chain == "Assembly" & grepl("Operating", imo$variable)][1]
cim_cells <- rcsv("gcim_cells", file.path(root, "outputs", "portfolio", "pilot_us", "graphite", "gcim_us_cell_capacity.csv"))
cim_cell_gwh <- cim_cells$existing_operational[cim_cells$Country == "US"][1]
# GCIM (global Clean Investment Monitor) sheet mfg_ind_capacity: 2025 current operational capacity by economy. Copied to a temp
# file before reading so the shared stages raw folder is never opened in place.
gcim_f <- file.path(SR, "GCIM_Investment_Capacity_aggregated.xlsx")
if (!file.exists(gcim_f)) stop("GCIM workbook not found: ", gcim_f, ". Expected in $OPSI_STAGES_DIR/data/raw.")
FD$gcim <- fdate(gcim_f); gcim_tmp <- tempfile(fileext = ".xlsx"); file.copy(gcim_f, gcim_tmp)
gc <- hbs_gcim_capacity(suppressMessages(readxl::read_excel(gcim_tmp, sheet = "mfg_ind_capacity", col_names = FALSE)))
G <- function(tech, prod) { r <- gc[gc$technology == tech & gc$product == prod, ]; if (nrow(r) != 1) stop("GCIM product not found: ", tech, " ", prod); r }
GCIM_DS <- sprintf("GCIM_Investment_Capacity_aggregated.xlsx, sheet mfg_ind_capacity, status 'Current operational capacity' (stages data/raw, file %s)", FD$gcim)
bu <- rcsv("bnef_updates", file.path(root, "data", "reference", "handbook", "bnef_capacity_updates.csv"), colClasses = c(year = "character"))
bu$value <- as.numeric(gsub('"', "", bu$value))
O26 <- function(product, geo = "United States") { v <- bu$value[grepl("Outlook 2026", bu$bnef_file) & bu$product == product & bu$geography == geo]; if (length(v) != 1) stop("BNEF Outlook 2026 row not found: ", product); v }
o26 <- function(product) O26(product) / O26(product, "World")
U <- function(id) { v <- bu$value[bu$bnef_id == id]; if (length(v) != 1) stop("BNEF update row not found: ", id); v }
# Facts added in the 2025-basis update take ids from FACT-1532 upward (FACT-1515..1531 stay as issued).
NZ <- 1531
addz <- function(...) { NZ <<- NZ + 1; addf(..., id = sprintf("FACT-%04d", NZ)) }
# Facts added in the BNEF update take ids from FACT-1515 upward (FACT-1500..1514 stay as issued).
NY <- 1514
addy <- function(...) { NY <<- NY + 1; addf(..., id = sprintf("FACT-%04d", NY)) }
ETP_CHART <- "Range read from Figure 7.19, approximate (about \u00b15 pp); the figure has no data labels."
ember <- rcsv("ember", file.path(SR, "ember", "release_generation_yearly_global.csv"))
evd <- rcsv("gevo", file.path(SR, "EV data by country 2026.csv"))
cim_f <- file.path(SR, "cim_us", "quarterly_actual_investment.csv")
cim_skip <- grep("^Segment,", readLines(cim_f, n = 30, warn = FALSE))[1] - 1
cim <- rcsv("cim", cim_f, skip = cim_skip)
ct <- rcsv("comtrade", file.path(SR, "comtrade_energy_trade.csv"), colClasses = c(cmd_code = "character"))
basket <- rcsv("basket", file.path(root, "data", "reference", "energy_hs6_master.csv"), colClasses = c(hs6 = "character"))
yir <- file.path(root, "charts", "2026_year_in_review", "data", "processed", "03_abundance")
prices <- rcsv("yir_prices", file.path(yir, "prices_annual.csv"))
panel <- rcsv("yir_panel", file.path(yir, "panel.csv"))
sf_dir <- file.path(root, "subnational", "outputs", "sector_fit")
plants <- do.call(rbind, lapply(c("batteries", "solar", "electric_grid"), function(t) {
  p <- rcsv(paste0("plants_", t), file.path(sf_dir, paste0(t, "_plants.csv"))); p$module_tech <- t
  p[, c("point_id", "source", "technology", "subcategory", "status", "status_group", "capex_musd", "candidate_id", "layer", "stage", "module_tech")]
}))

# US trade by HS6 (Comtrade, 2024, partner = World)
ctu <- ct[ct$reporter_iso == "USA" & ct$partner_iso == "W00", ]
trade_year <- paste(sort(unique(ctu$ref_year)), collapse = ",")
us_trade <- merge(stats::aggregate(primary_value ~ cmd_code, ctu[ctu$flow_code == "M", ], sum),
                  stats::aggregate(primary_value ~ cmd_code, ctu[ctu$flow_code == "X", ], sum), by = "cmd_code", all = TRUE)
names(us_trade) <- c("hs6", "imports", "exports")
ab <- hbs_active_basket(basket)

# ------------------------------------------------------------------------------------------------------------
# Sources
# ------------------------------------------------------------------------------------------------------------
add_src("SRC-1002", "dataset", "International Energy Agency", 2026, "Global EV Outlook 2026: EV data by country", "IEA",
        "https://www.iea.org/data-and-statistics/data-product/global-ev-outlook-2026", "Historical EV sales (cars, BEV/PHEV), USA rows; EV production and sales by region.",
        "IEA terms of use", "iea2026gevo", "NEIS stages raw input iea_ev_outlook (EV data by country 2026.csv); market_share_manufacturing_tbl")
add_src("SRC-1003", "dataset", "International Energy Agency", 2026, "Critical Minerals Dataset (total supply for key minerals)", "IEA",
        "https://www.iea.org/data-and-statistics/data-product/critical-minerals-dataset", "Mining and refining supply by country, base case; USA and world rows.",
        "CC BY 4.0 (workbook Notice sheet)", "iea2026cmd", "NEIS major_supplier_shares_tbl (measures iea_mineral_mining, iea_mineral_refining)")
add_src("SRC-1004", "dataset", "Energy Institute", 2026, "Statistical Review of World Energy 2026", "Energy Institute",
        "https://www.energyinst.org/statistical-review", "Oil (kb/d), gas and coal (EJ) production and consumption by country; mineral production tables (zinc, PGMs, manganese).",
        "Attribution (Energy Institute Statistical Review of World Energy)", "ei2026statreview", "NEIS major_supplier_shares_tbl (ei_production, ei_mineral_mining); import_dependence_tbl")
add_src("SRC-1005", "dataset", "OECD Nuclear Energy Agency and International Atomic Energy Agency", 2026, "Uranium 2026: Resources, Production and Demand (Red Book), NEA No. 7770", "OECD-NEA",
        "https://www.oecd-nea.org/jcms/pl_121658/uranium-2026-resources-production-and-demand", "Table 1.18 (historical uranium production) and Table 1.2a (identified recoverable resources).",
        "OECD terms", "nea2026redbook", "NEIS major_supplier_shares_tbl (uranium_mine_production, uranium_resources)")
add_src("SRC-1006", "dataset", "U.S. Geological Survey", 2026, "Mineral Commodity Summaries 2026", "USGS",
        "https://pubs.usgs.gov/publication/mcs2026", "World Mine Production and Reserves tables, by commodity (reserves at end-2025).",
        "US government work, public domain", "usgs2026mcs", "NEIS major_supplier_shares_tbl (usgs_reserves)")
add_src("SRC-1007", "dataset", "United Nations Statistics Division", 2025, "UN Comtrade database, HS 6-digit annual trade (reporter USA, partner World)", "United Nations",
        "https://comtradeplus.un.org/", sprintf("Annual %s, HS2022 6-digit codes of the NEIS energy basket, flows M and X, primary value (USD).", trade_year),
        "UN Comtrade terms of use", "uncomtrade2025", "NEIS stages raw comtrade_energy_trade.csv; import_exposure_tbl; current_import_exposure_tbl; trade_concentration_tbl")
add_src("SRC-1008", "dataset", "Growth Lab at Harvard University", 2026, "Atlas of Economic Complexity: international trade data (HS92, 6-digit), 2024 release", "Harvard Dataverse",
        "https://atlas.hks.harvard.edu/", "Country-product-year exports, 2024; NEIS sums them over each technology x stage HS6 basket.",
        "CC BY-NC-SA 4.0 (Atlas data; check)", "growthlab2026atlas", "NEIS major_supplier_shares_tbl (atlas_export_share); trade_concentration_tbl (market_share)")
add_src("SRC-1009", "dataset", "Ember", 2026, "Yearly Electricity Data (global)", "Ember",
        "https://ember-energy.org/data/yearly-electricity-data/", "release_generation_yearly_global.csv: generation (TWh) and capacity by area, year and source; USA and World rows.",
        "CC BY 4.0", "ember2026yearly", "NEIS stages raw input ember_yearly_electricity")
add_src("SRC-1010", "dataset", "Rhodium Group and MIT Center for Energy and Environmental Policy Research", 2026, "Clean Investment Monitor data download, release 2026_Q2.20260805.0", "Rhodium Group / MIT CEEPR",
        "https://www.cleaninvestmentmonitor.org/", "quarterly_actual_investment.csv: estimated actual quarterly expenditure by segment, state, technology and subcategory, 2018-Q1 to 2026-Q2, 2024 USD million.",
        "CC BY 4.0", "rhodium2026cim", "NEIS stages raw cim_us/; AIZ sub-national module plant layer")
add_src("SRC-1011", "dataset", "Net Zero Industrial Policy Lab, Johns Hopkins University", 2026, "Cleantech Manufacturing FDI Dataset (CM-FDI)", "Johns Hopkins University",
        "https://cmfdi.netzeropolicylab.com/", "Project-level records: parent, home country, destination, status, technology, announced capital (USD million).",
        "CC BY 4.0", "nzipl2026cmfdi", "NEIS cm_fdi_projects_tbl")
add_src("SRC-1012", "dataset", "World Bank", 2026, "World Development Indicators: Manufacturing, value added (constant 2015 US$), NV.IND.MANF.KD", "World Bank",
        "https://data.worldbank.org/indicator/NV.IND.MANF.KD", "Annual, by economy; EU aggregate.", "CC BY 4.0", "worldbank2026wdi",
        "NEIS 2026 Year in Review panel.csv (mva_kd)")
add_src("SRC-1013", "dataset", "U.S. Energy Information Administration", 2026, "Electric Power Annual, Table 2.4: Average price of electricity to ultimate customers by end-use sector", "EIA",
        "https://www.eia.gov/electricity/annual/xls/epa_02_04.xlsx", "Industrial sector, cents/kWh (average revenue).", "Public domain", "eia2026epa24",
        "NEIS 2026 Year in Review prices_annual.csv")
add_src("SRC-1014", "dataset", "Eurostat", 2026, "Electricity prices for non-household consumers, bi-annual data (nrg_pc_205), band ID", "Eurostat",
        "https://ec.europa.eu/eurostat/databrowser/view/nrg_pc_205/default/table", "Band ID (2,000-19,999 MWh), excluding VAT and recoverable taxes; EU27 aggregate, annual mean of semesters.",
        "Eurostat reuse policy (CC BY 4.0-equivalent)", "eurostat2026nrgpc205", "NEIS 2026 Year in Review prices_annual.csv")
add_src("SRC-1015", "dataset", "Ministry of Economy, Trade and Industry (Japan), Agency for Natural Resources and Energy", 2025, "Energy white paper pamphlet 2025: average electricity unit price, industrial", "METI",
        "https://www.enecho.meti.go.jp/about/pamphlet/energy2025/03.html", "Industrial average unit price, fiscal years; includes renewable surcharge, excludes consumption tax.",
        "Government of Japan Standard Terms of Use", "meti2025energy", "NEIS 2026 Year in Review prices_annual.csv")
add_src("SRC-1016", "dataset", "Korea Power Exchange (EPSIS) / KEPCO", 2026, "Average electricity sales price by use, industrial", "KPX",
        "https://epsis.kpx.or.kr/epsisnew/selectEksaScfChart.do?menuId=060600", "Industrial average sales price, excluding VAT and fund levy.", "KOGL Type 1", "kpx2026epsis",
        "NEIS 2026 Year in Review prices_annual.csv")
add_src("SRC-1017", "neis_dataset", "NEIS Center", 2026, "NEIS energy HS6 basket (energy_hs6_master.csv)", "NEIS Center", "",
        "data/reference/energy_hs6_master.csv at origin/main a8074fc2; rows with excluded = FALSE and legacy_hs = FALSE.", "NEIS internal", "neis2026basket", "energy_hs6_master")
add_src("SRC-1018", "neis_dataset", "NEIS Center", 2026, "AIZ sub-national module, US pilot: sector-fit plant layer", "NEIS Center", "",
        "subnational/outputs/sector_fit/<tech>_plants.csv (facility points from CIM, USGS mines/plants 2003, EPA GHGRP); fit labels and tiers not used.", "NEIS internal; underlying CIM CC BY 4.0", "neis2026aiz", "AIZ sub-national module")
add_src("SRC-1019", "neis_dataset", "NEIS Center", 2026, "Supply-chain-stages indicator tables (AIB Explorer inputs)", "NEIS Center", "",
        "$OPSI_STAGES_DIR/data/processed at stages 3c40c9d6; core tables dated 2026-10-30, current import exposure 2026-11-17.", "NEIS internal", "neis2026stages", "stages data/processed")
add_src("SRC-1020", "neis_dataset", "NEIS Center", 2026, "2026 Year in Review, abundance chart data (industrial electricity prices, electricity and manufacturing panel)", "NEIS Center", "",
        "charts/2026_year_in_review/data/processed/03_abundance (PR #392).", "NEIS internal", "neis2026yir", "2026 Year in Review 03_abundance")
ETP26_URL <- "https://www.iea.org/reports/energy-technology-perspectives-2026"
add_src("SRC-1022", "dataset", "BloombergNEF", 2025, "Energy Transition Supply Chains 2025: clean energy manufacturing capacity by location in 2024 (Figures 1 and 3)", "BloombergNEF", "",
        "Workbook sheet 'Figures 1, 3', rows Mainland China, US, Europe, Japan, South Korea, ROW, Total; columns Solar (module, cell, wafer, polysilicon), Li-ion (cell, cathode, anode, electrolyte, separator), metal refining (lithium, cobalt sulfate, nickel sulfate), wind nacelle, H2 electrolyser stack. Units MW, MWh, metric tons or square metres. Based on the location of production facilities, not corporate parents. Published 2025-04-28; nacelle data corrected 2025-05-12.",
        "BloombergNEF subscription; terms and conditions apply - check redistribution of derived shares before publication", "bnef2025supplychains", "stages data/raw/BNEF_Energy Transition Supply Chains 2025.xlsx")
BNEF_LIC <- "BloombergNEF subscription; terms and conditions apply - check redistribution of derived shares before publication"
add_src("SRC-1023", "dataset", "BloombergNEF", 2026, "Global Wind Turbine Nacelle Manufacturing Capacity 2026 (factory database)", "BloombergNEF", "",
        "File '2026-05-26 - Global Wind Turbine Nacelle Manufacturing Capacity 2026.xlsx', sheet 'Manufacturing capacity database' (capacity by year, by market); data as of 2026-05-26. Values transcribed in data/reference/handbook/bnef_capacity_updates.csv (BNU-001..010).",
        BNEF_LIC, "bnef2026nacelle", "data/reference/handbook/bnef_capacity_updates.csv")
add_src("SRC-1024", "dataset", "BloombergNEF", 2025, "Risk-Adjusted Battery Manufacturing Outlook Under Strain", "BloombergNEF", "",
        "File '2025-05-14 - Risk-Adjusted Battery Manufacturing Outlook Under Strain.xlsx', sheet 'Figure 5' (risk-adjusted cumulative cell capacity); data as of 2025-04-16; 2025 and 2026 are forecasts. Transcribed as BNU-011..017.",
        BNEF_LIC, "bnef2025batteryoutlook", "data/reference/handbook/bnef_capacity_updates.csv")
add_src("SRC-1025", "dataset", "BloombergNEF", 2026, "US Favors Local Solar Manufacturers With Higher Tariffs", "BloombergNEF", "",
        "File '2026-08-31 - US Favors Local Solar Manufacturers With Higher Tariffs.xlsx', sheet 'Domestic manufacturing' (US operational crystalline-silicon capacity by company, August 2026; no world total). Transcribed as BNU-018..021.",
        BNEF_LIC, "bnef2026ussolar", "data/reference/handbook/bnef_capacity_updates.csv")
add_src("SRC-1026", "dataset", "Rhodium Group; MIT Center for Energy and Environmental Policy Research", 2026, "Clean Investment Monitor Global 2026 (Q4 2025 data, released March 2026): manufacturing capacity by economy", "Rhodium Group and MIT CEEPR",
        "https://www.cleaninvestmentmonitor.org/",
        "GCIM_Investment_Capacity_aggregated.xlsx, sheet mfg_ind_capacity: capacity by country, technology, product and status; 'Current operational capacity' (2025). World = all rows including 'Not specified', which is never a country row. Units: solar and wind GW, batteries GWh, EAM kt, ZEVs vehicles.",
        "check terms before publication", "rhodium2026gcim", "stages data/raw/GCIM_Investment_Capacity_aggregated.xlsx")
add_src("SRC-1027", "dataset", "BloombergNEF", 2026, "Energy Transition Supply Chains Outlook 2026 (Figure 7: clean energy manufacturing capacity by location in 2025)", "BloombergNEF", "",
        "File '2026-05-27 - Energy Transition Supply Chains Outlook 2026.xlsx', sheet 'Figure 7': 2025 capacity for 11 products in six regions (China, US, Europe, Japan and South Korea, Southeast Asia, Other). Used as a cross-check only; transcribed as BNU-022..054.",
        BNEF_LIC, "bnef2026supplychainsoutlook", "data/reference/handbook/bnef_capacity_updates.csv")
add_src("SRC-1021", "report", "IEA", 2026, "Energy Technology Perspectives 2026", "International Energy Agency", ETP26_URL,
        "PDF page numbers equal printed page numbers. Pages used: 177 (Ch. 4 highlights), 182-183 (investment, trade), 185 (Figure 4.4, tariffs), 191-192 (Figures 4.6-4.7, US domestic shares), 196 (Figure 4.9, manufacturing capacity), 217, 220, 229-230 (solar PV), 235-236 (wind), 244, 247-248 (batteries, Box 5.5), 259 (heat pumps), 271-272 (Figure 6.1, concentration), 327 (Figure 7.19, cost of manufacturing vs China), 335 (wind turbines), 340 (batteries), 345 (electrolysers). Values transcribed in data/reference/handbook/iea_etp_2026_extract.csv (ETP26-001..074); Figure 7.19 ranges read from the chart (about +/-5 pp).",
        "CC BY 4.0", "iea2026etp", "data/reference/handbook/iea_etp_2026_extract.csv",
        notes = "Supersedes IEA ETP 2024 extracts (stages raw iea_cleantech_Midstream.csv, Relative_Costs_IEA.csv) on 2026-12-15; old values kept in tables/ch01_etp2024_superseded.csv.")

# ------------------------------------------------------------------------------------------------------------
# FIG-S01a: US share of world production / capacity, physical measures
# ------------------------------------------------------------------------------------------------------------
cat("FIG-S01\n")
mid_long <- do.call(rbind, lapply(setdiff(names(mid), ""), function(k) data.frame(region = mid[[1]], key = k, value = mid[[k]] / 100)))
mid_long$product <- sub(" - .*$", "", mid_long$key); mid_long$basis <- sub("^.* - ", "", mid_long$key)
mid_us <- mid_long[mid_long$region == "US", ]
# Manufacturing capacity: GCIM 2025 current operational capacity (SRC-1026) where GCIM covers the product; BNEF ETS 2025 (2024)
# for nodes GCIM does not cover (electrolyte, separator, battery-metal refining); IEA ETP 2026 (2024) for electrolysers and heat
# pumps. GCIM's cobalt and nickel sulfate rows list China only, so BNEF is kept there. A zero is a reported zero, not missing.
GROWS <- data.frame(tech = c(rep("Solar", 4), rep("Batteries", 3), "Wind", "Wind", "Electric Vehicles"),
  product = c("Polysilicon", "Wafers", "Cells", "Modules", "EAM", "Cells", "Modules", "Blades", "Nacelles", "ZEVs"),
  gtech = c(rep("Solar", 4), rep("Batteries", 3), "Wind", "Wind", "Zero Emission Vehicles"),
  stage = c("Refining", "Components", "Components", "Assembly", "Components", "Assembly", "Assembly", "Components", "Assembly", "Assembly"),
  label = c("polysilicon", "wafers", "cells", "modules", "electrode active materials", "cells", "modules and packs", "blades", "nacelles", "zero-emission vehicles"),
  unit = c("GW", "GW", "GW", "GW", "kt", "GWh", "GWh", "GW", "GW", "vehicles"), stringsAsFactors = FALSE)
gr <- do.call(rbind, lapply(seq_len(nrow(GROWS)), function(i) cbind(GROWS[i, ], G(GROWS$gtech[i], GROWS$product[i])[, c("world", "us", "china", "not_specified", "top1", "top1_share", "top3", "top3_share", "us_share", "china_share")])))
R1 <- function(tech, product) gr[gr$tech == tech & gr$product == product, ]
TECH_GRP <- c(Solar = "Solar manufacturing\ncapacity (GCIM 2025)", Batteries = "Battery manufacturing\ncapacity (GCIM 2025; BNEF 2024)",
              Wind = "Wind manufacturing\ncapacity (GCIM 2025)", `Electric Vehicles` = "Vehicles\n(GCIM 2025; IEA GEVO 2026)")
bk <- bn[bn$tech == "Batteries" & bn$label %in% c("electrolyte", "separator", "lithium", "cobalt sulfate", "nickel sulfate"), ]
s01m <- rbind(data.frame(group = TECH_GRP[gr$tech], item = paste0(gr$stage, ": ", gr$label), value = gr$us_share, period = "2025", src = "SRC-1026", tech = gr$tech, stage = gr$stage, stringsAsFactors = FALSE),
              data.frame(group = TECH_GRP[["Batteries"]], item = paste0(bk$stage, ": ", bk$label, " (2024)"), value = bk$us_share, period = "2024", src = "SRC-1022", tech = "Batteries", stage = bk$stage, stringsAsFactors = FALSE))
s01m <- s01m[order(match(s01m$tech, c("Solar", "Batteries", "Wind", "Electric Vehicles")), match(s01m$stage, c("Refining", "Components", "Assembly"))), ]
s01 <- rbind(s01m[s01m$tech != "Electric Vehicles", ],
             data.frame(group = "Hydrogen: electrolysers\n(IEA ETP 2026)", item = "Manufacturing capacity (2024)", value = etv("ETP26-009") / 100, period = "2024", src = "SRC-1021",
                        tech = "Green Hydrogen", stage = "Assembly", stringsAsFactors = FALSE),
             data.frame(group = "Heat pumps, comparator\n(IEA ETP 2026)", item = "Manufacturing capacity (2024)", value = etv("ETP26-012") / 100, period = "2024", src = "SRC-1021",
                        tech = "Heat pumps", stage = "Assembly", stringsAsFactors = FALSE),
             s01m[s01m$tech == "Electric Vehicles", ])
ev_us <- msm[msm$iso3c == "USA" & msm$tech == "Electric Vehicles" & msm$data_type == "raw", ]
ev_share <- ev_us$value[ev_us$variable == "market_share"]; ev_prod <- ev_us$value[ev_us$variable == "Domestic.Production"]; ev_sales <- ev_us$value[ev_us$variable == "Domestic.sales"]
s01 <- rbind(s01, data.frame(group = TECH_GRP[["Electric Vehicles"]], item = "Electric car production, North America (2024)", value = ev_share, period = "2024",
                             src = "SRC-1002", tech = "Electric Vehicles", stage = "Assembly"))
mineral_rows <- function(measure, grp, src, stage) {
  m <- mss[mss$measure == measure & !mss$is_aggregate, c("iso3", "mineral", "year", "value", "unit", "world_share")]
  m <- unique(m); minerals <- sort(unique(m$mineral))
  do.call(rbind, lapply(minerals, function(mn) {
    u <- m[m$mineral == mn & m$iso3 == "USA", ]; yr <- max(m$year[m$mineral == mn])
    data.frame(group = grp, item = mn, value = if (nrow(u)) u$world_share[1] else NA_real_, period = as.character(yr), src = src,
               tech = "Critical minerals", stage = stage)
  }))
}
s01 <- rbind(s01, mineral_rows("iea_mineral_mining", "Mine production\n(IEA CMD)", "SRC-1003", "Extraction"),
             mineral_rows("ei_mineral_mining", "Mine production\n(EI Stat. Review)", "SRC-1004", "Extraction"),
             mineral_rows("iea_mineral_refining", "Refining\n(IEA CMD)", "SRC-1003", "Refining"))
fuel <- unique(mss[mss$measure %in% c("ei_production", "uranium_mine_production") & mss$iso3 == "USA", c("tech", "measure", "year", "value", "unit", "world_share")])
s01 <- rbind(s01, data.frame(group = "Fuel production\n(EI; NEA Red Book)", item = ifelse(fuel$tech == "Nuclear", "Uranium mine production", paste(fuel$tech, "production")),
                             value = fuel$world_share, period = as.character(fuel$year), src = ifelse(fuel$tech == "Nuclear", "SRC-1005", "SRC-1004"),
                             tech = fuel$tech, stage = "Extraction"))
em <- ember[ember$Year == 2025 & ember$`Electricity source` %in% c("Solar", "Wind", "Nuclear", "Gas", "Coal") & ember$Area %in% c("United States", "World"), ]
em_w <- stats::reshape(em[, c("Area", "Electricity source", "Generation (TWh)")], idvar = "Electricity source", timevar = "Area", direction = "wide")
names(em_w) <- c("source", "us", "world")
s01 <- rbind(s01, data.frame(group = "Electricity generation\n(Ember)", item = paste(em_w$source, "generation"), value = em_w$us / em_w$world,
                             period = "2025", src = "SRC-1009", tech = em_w$source, stage = "Deployment"))
s01$label <- ifelse(is.na(s01$value), HB_MISSING_LABEL, ifelse(s01$src %in% c("SRC-1022", "SRC-1026"), bpu(s01$value), hbs_pct(s01$value)))
BAS <- c(g = "2025: GCIM current operational capacity", b = "2024: BNEF ETS 2025 (no 2025 source)", e = "2024: IEA ETP 2026", o = "Other measures (latest year)")
s01$basis <- factor(ifelse(s01$src == "SRC-1026", BAS[["g"]], ifelse(s01$src == "SRC-1022", BAS[["b"]], ifelse(s01$src == "SRC-1021", BAS[["e"]], BAS[["o"]]))), levels = BAS)
s01$group <- factor(s01$group, levels = unique(s01$group))
s01$item_f <- factor(paste(s01$group, s01$item), levels = rev(paste(s01$group, s01$item)))
xmax <- max(s01$value, na.rm = TRUE) * 1.18
p <- ggplot(s01, aes(y = item_f)) +
  geom_col(aes(x = value, fill = basis), width = 0.7, na.rm = TRUE) +
  geom_col(data = s01[is.na(s01$value), ], aes(x = xmax * 0.06), fill = HB_MISSING_FILL, colour = HB_INK[["hairline"]], linewidth = 0.2, width = 0.7) +
  geom_text(aes(x = ifelse(is.na(value), xmax * 0.07, value), label = label), hjust = -0.1, size = TXT, family = FAM, colour = HB_INK[["secondary"]]) +
  scale_fill_manual(values = stats::setNames(c(HB_NEIS[["blue"]], HB_NEIS[["light_blue"]], HB_NEIS[["teal"]], HB_NEIS[["navy"]]), BAS), name = NULL, drop = FALSE) +
  scale_y_discrete(labels = function(x) sub("^[^\n]*\n[^)]*\\) ", "", x)) +
  scale_x_continuous(labels = function(x) paste0(round(100 * x), "%"), limits = c(0, xmax), expand = c(0, 0)) +
  facet_grid(group ~ ., scales = "free_y", space = "free_y") + labs(x = "US share of world total", y = NULL) + thm("x") +
  theme(strip.text.y = element_text(angle = 0, hjust = 0, size = rel(0.85)), panel.spacing.y = unit(0.25, "lines"), legend.position = "top") +
  guides(fill = guide_legend(ncol = 1))
s01_tab <- s01[, c("group", "item", "tech", "stage", "value", "period", "src", "basis")]; s01_tab$group <- gsub("\n", " ", s01_tab$group)
hb_write_csv(s01_tab, file.path(P$tables, "ch01_us_share_world_production.csv"))
# FACT-1001..1008: GCIM 2025 US capacity shares (ids kept); BNEF and IEA as cross-checks; BNEF-only nodes keep 2024 values, labelled.
gnum <- function(x, u) if (u == "vehicles") format(round(x), big.mark = ",") else formatC(x, format = "f", digits = 1, big.mark = ",")
gfact <- function(rows, lead, xcheck = "", headline = FALSE, extra_cav = "")
  addf(sprintf("%s GCIM (current operational capacity, 2025) puts the US at %s.%s", lead,
               paste(sprintf("%s of world %s %s capacity (%s of %s %s; China %s)", bpu(rows$us_share), c(Solar = "solar", Batteries = "battery", Wind = "wind", `Electric Vehicles` = "")[rows$tech], rows$label, mapply(gnum, rows$us, rows$unit), mapply(gnum, rows$world, rows$unit), rows$unit, bpct(rows$china_share)), collapse = "; "),
               if (nzchar(xcheck)) paste0(" Cross-checks: ", xcheck, ".") else ""),
       round(100 * rows$us_share[1], 2), "% of world manufacturing capacity (US, 2025)", "United States", "2025", "SRC-1026", "sheet mfg_ind_capacity, 'Current operational capacity'", GCIM_DS,
       record = paste(rows$gtech, rows$product, sep = " | ", collapse = "; "), exhibits = c("FIG-S01a", "FIG-S06"), headline = headline,
       caveats = paste("World includes capacity whose location GCIM records as 'Not specified'. 'Current operational' excludes plants still ramping, so GCIM can read below BNEF for fast-growing US nodes. GCIM licence: check terms before publication.", extra_cav))
xc <- function(...) paste(c(...), collapse = "; ")
f_s01 <- c(
  gfact(R1("Solar", "Modules"), "Solar PV modules, 2025:", xc(sprintf("BNEF ETS Outlook 2026 %s (2025)", bpct(o26("Modules"))), sprintf("BNEF ETS 2025 %s (2024)", bpct(B("Solar", "modules")$us_share))), TRUE),
  gfact(R1("Batteries", "Cells"), "Lithium-ion battery cells, 2025:", xc(sprintf("BNEF ETS Outlook 2026 %s (2025)", bpct(o26("Battery cells"))), sprintf("BNEF ETS 2025 %s (2024)", bpct(B("Batteries", "cells")$us_share))), TRUE),
  gfact(R1("Wind", "Nacelles"), "Wind nacelles, 2025:", xc(sprintf("BNEF ETS Outlook 2026 %s (2025)", bpct(o26("Nacelles"))), sprintf("BNEF nacelle database %s (2025)", bpct(U("BNU-003") / U("BNU-007"))), sprintf("BNEF ETS 2025 %s (2024)", bpct(B("Wind", "nacelles")$us_share))), TRUE),
  addf(sprintf("Electrolysers: GCIM has no 2025 electrolyser capacity by economy. IEA ETP 2026 puts the US at %s%% of global electrolyser manufacturing capacity in 2024 (shown in FIG-S01a); BNEF gives %s of stack capacity in 2025 (ETS Outlook 2026) and %s in 2024 (ETS 2025).",
               etv("ETP26-009"), bpct(o26("Electrolyser stacks")), bpct(B("Green Hydrogen", "electrolyser stacks")$us_share)),
       etv("ETP26-009"), "% of global electrolyser manufacturing capacity (US, 2024)", "United States", "2024-2025", "SRC-1021", ETP_LOC("ETP26-009"), ETP_DS("ETP26-009"),
       record = "ETP26-009; BNEF Outlook 2026 Figure 7; BNEF ETS 2025", exhibits = c("FIG-S01a", "FIG-S06"), status = "ai_extracted",
       caveats = "IEA electrolysers vs BNEF stacks differ in product scope and source; BNEF subscription data (check redistribution)."),
  gfact(R1("Solar", "Polysilicon"), "Polysilicon, 2025:", xc(sprintf("BNEF ETS Outlook 2026 %s (2025)", bpct(o26("Polysilicon"))), sprintf("BNEF ETS 2025 %s (2024)", bpct(B("Solar", "polysilicon")$us_share)))),
  gfact(rbind(R1("Solar", "Cells"), R1("Solar", "Wafers")), "Solar cells and wafers, 2025:", xc(sprintf("BNEF ETS Outlook 2026 cells %s, wafers %s (2025)", bpu(o26("Cells")), bpu(o26("Wafers"))))),
  gfact(R1("Batteries", "EAM"), "Battery components, 2025 (GCIM electrode active materials, cathode plus anode):",
        xc(sprintf("BNEF ETS 2025 (2024) cathode %s, anode %s, electrolyte %s, separator %s", bpu(B("Batteries", "cathode")$us_share), bpu(B("Batteries", "anode")$us_share), bpu(B("Batteries", "electrolyte")$us_share), bpu(B("Batteries", "separator")$us_share)),
           sprintf("BNEF ETS Outlook 2026 (2025) cathode %s, anode %s, electrolyte %s, separator %s", bpu(o26("Cathode")), bpu(o26("Anode")), bpu(o26("Electrolyte")), bpu(o26("Separator")))),
        extra_cav = "GCIM does not split cathode from anode and has no electrolyte or separator rows; FIG-S01a shows electrolyte and separator at their 2024 BNEF values, labelled."),
  addf(sprintf("Battery metal refining has no 2025 source on one basis; in 2024 BNEF put the US at %s. FIG-S01a shows these 2024 values, labelled.",
               paste(sprintf("%s of world %s capacity", bpu(bn$us_share[bn$tech == "Batteries" & bn$stage == "Refining"]), bname(bn[bn$tech == "Batteries" & bn$stage == "Refining", ])), collapse = "; ")),
       round(100 * B("Batteries", "lithium")$us_share, 2), "% of world manufacturing capacity (US, 2024)", "United States", "2024", "SRC-1022", "Figures 1 and 3 (capacity by location, 2024)", BNEF_DS,
       record = "Batteries | lithium; cobalt sulfate; nickel sulfate", exhibits = c("FIG-S01a", "FIG-S06"),
       caveats = "GCIM's 2025 cobalt and nickel sulfate rows list only China, so they were not used. 0% values are reported zeros. BNEF subscription data: check redistribution before publication."))
etp_cap <- function(k, label) addy(sprintf("IEA ETP 2026 puts world %s manufacturing capacity at %s %s installed as of November 2025, with %s %s committed (final investment decision or under construction) and %s %s at a preliminary stage to 2030.",
                                           label, k$inst, k$unit, k$com, k$unit, k$pre, k$unit),
                                   k$inst, k$unit, "World", "2025 (Nov 2025 cut-off); 2030 pipeline", "SRC-1021", ETP_LOC(k$ids), ETP_DS(k$ids), record = paste(k$ids, collapse = "; "),
                                   status = "ai_extracted", caveats = "Committed and preliminary capacity are announcements, not built capacity. Read from the data labels of Figure 4.9, whose regional pies carry no numeric US share; US shares come from BNEF (FIG-S01a).")
f_etp_cap <- c(
  addy(sprintf("IEA ETP 2026 names China, Europe and the United States as the leading electrolyser manufacturers, with nearly %s%%, %s%% and %s%% of global manufacturing capacity in 2024; BNEF puts the US at %s of electrolyser stack capacity in 2024 (FACT-1004).", etv("ETP26-010"), etv("ETP26-011"), etv("ETP26-009"), bpct(B("Green Hydrogen", "electrolyser stacks")$us_share)),
       etv("ETP26-009"), "% of global manufacturing capacity (US)", "United States; China; Europe", "2024", "SRC-1021", ETP_LOC("ETP26-009"), ETP_DS(c("ETP26-009", "ETP26-010", "ETP26-011")),
       record = "ETP26-009; ETP26-010; ETP26-011", exhibits = "FIG-S01a", status = "ai_extracted",
       caveats = sprintf("Cross-check: IEA 10%% (electrolysers) and BNEF %s (stacks) differ in product scope and source; consistent within the precision of the IEA text. China differs more: IEA nearly 60%% vs BNEF %s of stack capacity (recorded, not reconciled; R67). Europe is a region.", bpct(B("Green Hydrogen", "electrolyser stacks")$us_share), bpct(B("Green Hydrogen", "electrolyser stacks")$china_share))),
  etp_cap(list(ids = c("ETP26-001", "ETP26-002"), inst = etv("ETP26-001"), com = etv("ETP26-002"), pre = 0, unit = "TW per year"), "solar PV module"),
  etp_cap(list(ids = c("ETP26-003", "ETP26-004"), inst = etv("ETP26-003"), com = etv("ETP26-004"), pre = 64, unit = "GW per year"), "wind nacelle"),
  etp_cap(list(ids = c("ETP26-005", "ETP26-006"), inst = etv("ETP26-005"), com = etv("ETP26-006"), pre = 1.7, unit = "TWh per year"), "battery cell"),
  etp_cap(list(ids = "ETP26-007", inst = etv("ETP26-007"), com = 16, pre = 136, unit = "GW per year"), "electrolyser"),
  etp_cap(list(ids = "ETP26-008", inst = etv("ETP26-008"), com = 0, pre = 19, unit = "GW per year"), "heat pump"),
  addy("IEA ETP 2026 reports that US solar PV module and cell manufacturing capacity expanded fivefold between 2022 and 2024 (India: threefold).",
       etv("ETP26-036"), "multiple of 2022 capacity", "United States", "2022-2024", "SRC-1021", ETP_LOC("ETP26-036"), ETP_DS("ETP26-036"), record = "ETP26-036",
       exhibits = "FIG-S01a", status = "ai_extracted", caveats = "Growth multiple only. Levels: BNEF 2024 (FACT-1001) and CIM 2025 (FACT-2196)."))
CROSS_CAV <- "Cross-source, different dates and definitions; indicative only. Superseded as an estimate by the single-source GCIM 2025 shares (FACT-1001, FACT-1002); kept as a sensitivity."
f_sens <- c(
  addy(sprintf("Sensitivity: CIM operating US module capacity in 2025 (%s GW/yr, FACT-2196) divided by IEA ETP 2026 world installed module capacity (%s TW/yr, November 2025) gives about %s.", formatC(cim_mod_gw, format = "f", digits = 1), etv("ETP26-001"), bpct(cim_mod_gw / (1000 * etv("ETP26-001")))),
       round(100 * cim_mod_gw / (1000 * etv("ETP26-001")), 1), "% (indicative US share of world module capacity)", "United States", "2025", "SRC-1010", "CIM/GCIM capacity (investment_momentum_tbl) over ETP 2026 p.196 Figure 4.9",
       paste(stages_ds("investment_momentum_tbl"), "; ", ETP_DS("ETP26-001")), record = "Solar | Assembly | Operating Capacity; ETP26-001", status = "ai_extracted", caveats = CROSS_CAV),
  addy(sprintf("Sensitivity: CIM operating US battery cell capacity (%s GWh/yr, Q4 2025, FACT-2200) divided by IEA ETP 2026 world installed cell capacity (%s TWh/yr, November 2025) gives about %s.", formatC(cim_cell_gwh, format = "f", digits = 1), etv("ETP26-005"), bpct(cim_cell_gwh / (1000 * etv("ETP26-005")))),
       round(100 * cim_cell_gwh / (1000 * etv("ETP26-005")), 1), "% (indicative US share of world cell capacity)", "United States", "2025", "SRC-1010", "CIM facility sheet (cells) over ETP 2026 p.196 Figure 4.9",
       paste("outputs/portfolio/pilot_us/graphite/gcim_us_cell_capacity.csv; ", ETP_DS("ETP26-005")), record = "US | Batteries | Cells; ETP26-005", status = "ai_extracted", caveats = CROSS_CAV),
  addy(sprintf("BNEF records %s GW of US solar module manufacturing capacity in 2024 and CIM records %s GW/yr operating in 2025 (FACT-2196); the two are consistent.", formatC(B("Solar", "modules")$us / 1000, format = "f", digits = 1), formatC(cim_mod_gw, format = "f", digits = 1)),
       round(B("Solar", "modules")$us / 1000, 1), "GW (US module capacity, BNEF 2024)", "United States", "2024-2025", "SRC-1022", "Figures 1 and 3; CIM capacity by status", paste(BNEF_DS, "; ", stages_ds("investment_momentum_tbl")),
       record = "Solar | modules", caveats = "Different sources and dates (end-2024 vs 2025 operating); consistency check, not a reconciliation."))
f_gc_extra <- c(
  gfact_z <- addz(sprintf("GCIM (current operational capacity, 2025) puts the US at %s of world zero-emission vehicle manufacturing capacity (%s of %s vehicles a year; China %s). This is capacity in the United States alone, unlike the IEA North America production share.",
                          bpct(R1("Electric Vehicles", "ZEVs")$us_share), gnum(R1("Electric Vehicles", "ZEVs")$us, "vehicles"), gnum(R1("Electric Vehicles", "ZEVs")$world, "vehicles"), bpct(R1("Electric Vehicles", "ZEVs")$china_share)),
                  round(100 * R1("Electric Vehicles", "ZEVs")$us_share, 2), "% of world ZEV manufacturing capacity (US, 2025)", "United States", "2025", "SRC-1026", "sheet mfg_ind_capacity, 'Current operational capacity'", GCIM_DS,
                  record = "Zero Emission Vehicles | ZEVs", exhibits = c("FIG-S01a", "FIG-S06"), headline = TRUE, caveats = "Capacity, not production. World includes 'Not specified' capacity. GCIM licence: check terms before publication."),
  addz(sprintf("GCIM (2025) puts the US at %s of world wind blade manufacturing capacity and %s of world battery module and pack capacity.", bpct(R1("Wind", "Blades")$us_share), bpct(R1("Batteries", "Modules")$us_share)),
       round(100 * R1("Wind", "Blades")$us_share, 2), "% of world manufacturing capacity (US, 2025)", "United States", "2025", "SRC-1026", "sheet mfg_ind_capacity, 'Current operational capacity'", GCIM_DS,
       record = "Wind | Blades; Batteries | Modules", exhibits = c("FIG-S01a", "FIG-S06"), caveats = "GCIM licence: check terms before publication."))
for (i in which(!is.na(s01$value) & !(s01$src %in% c("SRC-1021", "SRC-1022", "SRC-1026")))) {
  r <- s01[i, ]
  f_s01 <- c(f_s01, addf(if (r$src == "SRC-1002") sprintf("North America (IEA region: United States, Canada and Mexico) accounted for %s of world electric car production in %s; IEA GEVO 2026 does not give US-only production.", r$label, r$period)
                         else sprintf("The US accounted for %s of world %s (%s).", r$label, r$item, r$period), round(100 * r$value, 2), "% of world total",
                         if (r$src == "SRC-1002") "North America (IEA region)" else "United States", r$period, r$src, gsub("\n", " ", as.character(r$group)), stages_ds("major_supplier_shares_tbl"),
                         record = paste(r$tech, r$item, sep = " | "), exhibits = "FIG-S01a",
                         caveats = if (grepl("pipeline", r$item)) "Pipeline share counts announced capacity as recorded in the IEA extract; announced is not built." else if (grepl("capacity", r$item)) "IEA extract gives integer percentages; 0% may be rounding of a small positive share." else "",
                         headline = r$item %in% c("Gas production")))
}
na_rows <- is.na(s01$value) & s01$src != "SRC-1021"; na_items <- s01$item[na_rows]
f_s01 <- c(f_s01, addf(sprintf("The US is not separately listed (n/a, not zero) in the source tables for: %s.", paste(unique(paste0(na_items, " (", gsub("\n.*", "", s01$group[na_rows]), ")")), collapse = "; ")),
                       length(na_items), "items", "United States", "latest", "SRC-1003", "IEA CMD country tables", stages_ds("major_supplier_shares_tbl"),
                       caveats = "Absence from a top-producer list is missing, not zero; small US output may be inside 'rest of world'.", exhibits = "FIG-S01a"))
spec <- hb_figure("FIG-S01a", p, s01_tab, title = "US share of world production and manufacturing capacity, by node",
                  subtitle = "Physical measures only; latest year in each source. Missing (n/a) is not zero.",
                  question = "What share of world production or manufacturing capacity does the US hold at each supply-chain node with a physical measure?",
                  units = "% of world total (capacity, tonnes of contained mineral, EJ/kb/d of fuel, TWh, vehicles)", period = "2023-2025 (latest per source)",
                  denominator = "World total of the same measure in the same source and year",
                  source_note = sprintf("Rhodium Group / MIT CEEPR, Clean Investment Monitor Global 2026 (Q4 2025 data), sheet mfg_ind_capacity, current operational capacity 2025 (file %s); BloombergNEF, Energy Transition Supply Chains 2025, Figures 1 and 3 (2024; workbook file %s); IEA Energy Technology Perspectives 2026 (CC BY 4.0) p.345 (electrolysers) and p.259 (heat pumps); IEA Global EV Outlook 2026 (North America region); IEA Critical Minerals Dataset; Energy Institute Statistical Review 2026; OECD-NEA/IAEA Red Book 2026 Table 1.18; Ember Yearly Electricity Data (file %s). NEIS tables major_supplier_shares_tbl and market_share_manufacturing_tbl (stages 3c40c9d6, %s).",
                                        FD$gcim, FD$bnef, FD$ember, FD$major_supplier_shares_tbl),
                  caveats = c("Measures differ by node (capacity, mine output, generation), so bars are comparable only within a panel.",
                              "Manufacturing capacity is GCIM 2025 current operational capacity by economy (blue). Nodes GCIM does not cover keep their 2024 values: battery electrolyte, separator and metal refining from BNEF ETS 2025 (light blue), electrolysers and heat pumps from IEA ETP 2026 (teal); every 2024 row is labelled (2024). A 0% bar is a reported zero.",
                              "GCIM's world total includes capacity with location 'Not specified'. 'Current operational' excludes ramping plants, so for US battery cells GCIM reads below BNEF ETS Outlook 2026, and above it for modules and nacelles (R67; values in the local cross-check file). Licences: GCIM check terms; BNEF subscription, check redistribution of derived shares.",
                              "The electric-car production row is the IEA North America region (US, Canada, Mexico), not the US alone; US-only ZEV manufacturing capacity is the GCIM row above it.",
                              "Heat pumps are an IEA ETP 2026 comparator outside the 11 AIB technologies (ai_extracted). The ETP 2024 shares this panel used before are in tables/ch01_etp2024_superseded.csv.",
                              "Copper, nickel and rare earths each serve several technologies; each mineral appears once here."),
                  verification_status = "ai_extracted",
                  explanation = "Shows the US share of the world total for each node where a physical production or capacity measure exists, from manufacturing capacity through mining, refining, fuels and generation.",
                  interpretation_risks = c("Capacity is not output; utilisation differs by product and country.", "Not listed in the IEA mineral tables is shown as n/a, not zero; a BNEF zero is a reported zero."),
                  chapter = "1", body_h = 10.8, fact_ids = c(f_s01, f_gc_extra, f_etp_cap[1], f_etp_cap[7], "FACT-1503"), src_ids = c("SRC-1026", "SRC-1022", "SRC-1027", "SRC-1021", "SRC-1002", "SRC-1003", "SRC-1004", "SRC-1005", "SRC-1009", "SRC-1019"), script = SCRIPT)
R$save(spec, "sectors")

# FIG-S01b: US share of world exports by technology x stage (Atlas 2024)
at <- unique(mss[mss$measure == "atlas_export_share" & mss$iso3 == "USA", c("tech", "supply_chain", "world_share", "year")])
techs_at <- intersect(HB_TECH_ORDER, unique(mss$tech[mss$measure == "atlas_export_share"]))
grid_at <- expand.grid(tech = techs_at, supply_chain = HB_STAGE_ORDER, stringsAsFactors = FALSE)
at <- merge(grid_at, at, all.x = TRUE)
at$tech_f <- factor(HB_TECH_SHORT[at$tech], levels = rev(HB_TECH_SHORT[techs_at])); at$stage_f <- factor(HB_STAGE_LABEL[at$supply_chain], levels = HB_STAGE_LABEL)
at$label <- ifelse(is.na(at$world_share), HB_MISSING_LABEL, hbs_pct(at$world_share))
p <- ggplot(at, aes(stage_f, tech_f)) +
  geom_tile(aes(fill = world_share), colour = "white", linewidth = 0.6) +
  geom_text(aes(label = label, colour = !is.na(world_share) & world_share > 0.15), size = TXT, family = FAM) +
  scale_fill_gradientn(colours = HB_SEQ[1:4], na.value = HB_MISSING_FILL, labels = function(x) paste0(round(100 * x), "%"), name = "US share of world exports") +
  scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = HB_INK[["primary"]]), guide = "none") +
  scale_x_discrete(labels = function(x) hb_wrap(x, 12), position = "top") + labs(x = NULL, y = NULL) + thm("none") +
  theme(legend.position = "bottom", legend.key.width = unit(2.2, "lines"), legend.title = element_text(size = rel(0.85)))
at_tab <- at[, c("tech", "supply_chain", "world_share", "year")]
hb_write_csv(at_tab, file.path(P$tables, "ch01_us_share_world_exports_atlas.csv"))
f_s01b <- c()
for (tch in intersect(c(EI_TECH, FOSSIL), techs_at)) {
  u <- at[at$tech == tch & !is.na(at$world_share), ]
  if (!nrow(u)) next
  f_s01b <- c(f_s01b, addf(sprintf("US share of world exports of the NEIS %s basket in 2024: %s.", tch,
                                   paste(sprintf("%s %s", HB_STAGE_LABEL[u$supply_chain], hbs_pct(u$world_share)), collapse = "; ")),
                           paste(round(100 * u$world_share, 1), collapse = "; "), "% of world exports", "United States", "2024", "SRC-1008",
                           "Atlas HS92 6-digit country-product-year, summed over the tech x stage basket", stages_ds("major_supplier_shares_tbl"),
                           record = paste0(tch, " | atlas_export_share"), exhibits = "FIG-S01b",
                           caveats = "Basket codes are shared across technologies (many-to-many), so cells overlap; export share is not production share."))
}
spec <- hb_figure("FIG-S01b", p, at_tab, title = "US share of world exports, by technology and supply-chain stage",
                  subtitle = "Exports of each technology x stage HS6 basket, 2024. Deployment has no traded basket (n/a).",
                  question = "What share of world exports of each technology x stage product basket comes from the US?",
                  units = "% of world exports (USD)", period = "2024", denominator = "World exports of the same HS6 basket (Atlas)",
                  source_note = sprintf("Growth Lab at Harvard, Atlas of Economic Complexity (HS92 6-digit, 2024 release); NEIS energy HS6 basket; NEIS major_supplier_shares_tbl (measure atlas_export_share, stages 3c40c9d6, %s).", FD$major_supplier_shares_tbl),
                  caveats = c("An HS6 code can sit in several technology baskets, so cells are not additive across technologies.",
                              "HS 2812.90 sits in the solar, wind and grid refining baskets but is mostly NF3 and other non-metal halides, not SF6."),
                  verification_status = "repository_computed",
                  explanation = "Each tile is the US share of world exports of the HS6 codes NEIS maps to that technology and stage.",
                  interpretation_risks = c("Export share reflects trade, not domestic production for domestic use.", "Broad HS6 codes (e.g. static converters, cables) carry non-energy uses."),
                  chapter = "1", body_h = 3.6, fact_ids = f_s01b, src_ids = c("SRC-1008", "SRC-1017", "SRC-1019"), script = SCRIPT)
R$save(spec, "sectors")

# ------------------------------------------------------------------------------------------------------------
# FIG-S02: domestic production as % of domestic demand
# ------------------------------------------------------------------------------------------------------------
cat("FIG-S02\n")
ss <- idep[idep$iso3c == "USA" & idep$variable == "Self-sufficiency" & idep$tech %in% FOSSIL, ]
sur <- idep[idep$iso3c == "USA" & idep$variable == "Production surplus/deficit" & idep$tech %in% FOSSIL, ]
ss <- ss[!duplicated(ss$tech), ]; sur <- sur[!duplicated(sur$tech), ]
fos <- merge(ss[, c("tech", "value", "Year")], sur[, c("tech", "value")], by = "tech", suffixes = c("_ss", "_sur"))
fos$consumption <- fos$value_sur / (fos$value_ss / 100 - 1); fos$production <- fos$consumption + fos$value_sur
em_us <- ember[ember$Area == "United States" & ember$Year == 2025, ]
gen <- em_us$`Generation (TWh)`[em_us$`Electricity source` == "Total generation"]; dem <- em_us$`Generation (TWh)`[em_us$`Electricity source` == "Demand"]
s02 <- rbind(
  data.frame(item = "Electric cars, North America (units)", production = ev_prod * 1e6, demand = ev_sales * 1e6, unit = "vehicles", period = "2024", src = "SRC-1002",
             note = "IEA GEVO 2026: production vs sales for the IEA North America region (United States, Canada, Mexico); GEVO gives no US-only production"),
  data.frame(item = paste(fos$tech, "(EJ)"), production = fos$production, demand = fos$consumption, unit = "EJ", period = as.character(fos$Year), src = "SRC-1004",
             note = "EI Statistical Review: production vs consumption (coal production from EIA where EI does not report)"),
  data.frame(item = "Electricity (TWh)", production = gen, demand = dem, unit = "TWh", period = "2025", src = "SRC-1009", note = "Ember: total generation vs demand"),
  data.frame(item = c("Wind nacelles", "Grid equipment (transformers, switchgear, cable)", "Uranium (tU)", "Copper, lithium, nickel, graphite"), production = NA, demand = NA,
             unit = "", period = "", src = "", note = "No consistent domestic production and demand pair in the baseline tables or in IEA ETP 2026"))
s02$ratio <- s02$production / s02$demand
s02$basis <- ifelse(is.na(s02$ratio), "n/a", "Computed: production / demand levels")
# IEA ETP 2026 shares as published (no levels): US PV modules (Figure 4.6, p.191), battery cells (Figure 4.7, p.192), wind blades (p.236)
s02_etp <- data.frame(item = c("Solar PV modules, 2023", "Solar PV modules, 2025e", "Battery cells, 2024", "Battery cells, 2025e", "Wind blades, 2024"),
                      production = NA_real_, demand = NA_real_, unit = "% of supply / demand (IEA)", period = c("2023", "2025e", "2024", "2025e", "2024"), src = "SRC-1021",
                      note = c("IEA ETP 2026 p.191 (Figure 4.6): share of US module supply met by domestic production (ETP26-027)",
                               "IEA ETP 2026 p.191 (Figure 4.6): 2025e estimated from trade data for Q1-Q3 (ETP26-028)",
                               "IEA ETP 2026 p.192 (Figure 4.7): share of US demand met by domestic production eligible for financial support (ETP26-029)",
                               "IEA ETP 2026 p.192 (Figure 4.7): production eligible for financial support; 2025e from Q1-Q3 trade data (ETP26-030)",
                               "IEA ETP 2026 p.236: domestic share of blade production for US demand (ETP26-033)"),
                      ratio = c(etv("ETP26-027"), etv("ETP26-028"), etv("ETP26-029"), etv("ETP26-030"), etv("ETP26-033")) / 100,
                      basis = "Share as published by IEA ETP 2026", stringsAsFactors = FALSE)
na02 <- is.na(s02$ratio)
s02 <- rbind(s02[!na02, ], s02_etp, s02[na02, ])
s02$label <- ifelse(s02$basis == "n/a", "n/a (not zero)", ifelse(s02$src == "SRC-1021", sprintf("%s  (IEA, p.%s)", hbs_pct(s02$ratio, 0), sub(".*p\\.([0-9]+).*", "\\1", s02$note)),
                    sprintf("%s  (%s / %s)", hbs_pct(s02$ratio, 0), hb_fmt(s02$production), hb_fmt(s02$demand))))
s02$item_f <- factor(s02$item, levels = rev(s02$item))
xm <- max(s02$ratio, na.rm = TRUE) * 1.6
p <- ggplot(s02, aes(y = item_f)) +
  geom_col(data = s02[!is.na(s02$ratio), ], aes(x = ratio, fill = basis), width = 0.62) +
  scale_fill_manual(values = c(`Computed: production / demand levels` = HB_NEIS[["blue"]], `Share as published by IEA ETP 2026` = HB_NEIS[["teal"]]), name = NULL) +
  geom_tile(data = s02[is.na(s02$ratio), ], aes(x = xm * 0.025, y = item_f, width = xm * 0.05), height = 0.62, fill = HB_MISSING_FILL, colour = HB_INK[["hairline"]], linewidth = 0.2) +
  geom_vline(xintercept = 1, colour = HB_INK[["muted"]], linetype = "22", linewidth = 0.3) +
  geom_text(aes(x = ifelse(is.na(ratio), xm * 0.06, ratio), label = label), hjust = -0.05, size = TXT, family = FAM, colour = HB_INK[["secondary"]]) +
  annotate("text", x = 1, y = nrow(s02) + 0.55, label = "production = demand", size = TXT_S, family = FAM, colour = HB_INK[["muted"]], hjust = 0.5) +
  scale_x_continuous(labels = function(x) paste0(round(100 * x), "%"), limits = c(0, xm), expand = c(0, 0)) +
  scale_y_discrete(limits = levels(s02$item_f), drop = FALSE, expand = expansion(add = c(0.6, 1))) + labs(x = "Domestic production as % of domestic demand (or of supply, IEA)", y = NULL) + thm("x") +
  theme(legend.position = "bottom") + guides(fill = guide_legend(ncol = 1))
hb_write_csv(s02[, c("item", "production", "demand", "unit", "ratio", "basis", "period", "src", "note")], file.path(P$tables, "ch01_production_vs_demand.csv"))
f_s02 <- c()
for (i in which(!is.na(s02$ratio) & s02$src != "SRC-1021")) {
  r <- s02[i, ]
  f_s02 <- c(f_s02, addf(if (r$src == "SRC-1002") sprintf("Electric car production in the IEA North America region (United States, Canada and Mexico) was %s of the region's electric car sales in %s (production %s; sales %s vehicles). IEA GEVO 2026 does not report US-only production.",
                                                        hbs_pct(r$ratio, 1), r$period, hb_fmt(r$production), hb_fmt(r$demand))
                         else sprintf("US domestic production of %s was %s of domestic demand in %s (production %s %s; demand %s %s).", sub(" \\(.*", "", tolower(r$item)),
                                 hbs_pct(r$ratio, 1), r$period, hb_fmt(r$production), r$unit, hb_fmt(r$demand), r$unit),
                         round(100 * r$ratio, 1), if (r$src == "SRC-1002") "% of regional sales" else "% of domestic demand", if (r$src == "SRC-1002") "North America (IEA region)" else "United States", r$period, r$src, r$note,
                         if (r$src == "SRC-1004") stages_ds("import_dependence_tbl") else if (r$src == "SRC-1002") stages_ds("market_share_manufacturing_tbl") else "Ember yearly electricity (stages raw)",
                         exhibits = "FIG-S02", headline = r$item == "Electric cars, North America (units)",
                         caveats = if (r$src == "SRC-1004") "Consumption derived from EI self-sufficiency and surplus fields in import_dependence_tbl." else if (r$src == "SRC-1002") "Regional figure, not the US alone; corrected 2026-12-16 (earlier versions called it US production). For US-only manufacturing capacity see the GCIM ZEV share (FACT-1532)." else ""))
}
# ETP 2026 domestic-share facts (explicit ids in the free range)
f_s02 <- c(f_s02,
  addx(sprintf("IEA ETP 2026 estimates that the share of US solar PV module supply met by domestic production rose from around %s%% in 2023 to around half (%s%%) in 2025e, an increase of %s percentage points.", etv("ETP26-027"), etv("ETP26-028"), etv("ETP26-031")),
       etv("ETP26-028"), "% of US module supply met by domestic production", "United States", "2023-2025e", "SRC-1021", ETP_LOC(c("ETP26-027", "ETP26-031")),
       ETP_DS(c("ETP26-027", "ETP26-028", "ETP26-031")), record = "ETP26-027; ETP26-028; ETP26-031", exhibits = "FIG-S02", status = "ai_extracted", headline = TRUE,
       caveats = "2025e is estimated by IEA from trade data for the first three quarters of 2025. Share of supply (domestic production plus imports), stated approximately ('around')."),
  addx(sprintf("IEA ETP 2026 estimates that domestic production eligible for financial support met almost %s%% of US battery cell demand in 2024 and %s%% in 2025e (an increase of %s percentage points over 2023-2025).", etv("ETP26-029"), etv("ETP26-030"), etv("ETP26-032")),
       etv("ETP26-030"), "% of US battery cell demand met by domestic production", "United States", "2024-2025e", "SRC-1021", ETP_LOC(c("ETP26-029", "ETP26-032")),
       ETP_DS(c("ETP26-029", "ETP26-030", "ETP26-032")), record = "ETP26-029; ETP26-030; ETP26-032", exhibits = "FIG-S02", status = "ai_extracted", headline = TRUE,
       caveats = "IEA wording (p.192): domestic production 'that was eligible for financial support', not all US cell output. 2025e uses trade data for the first three quarters."),
  addx(sprintf("IEA ETP 2026 puts the domestic share of blade production for US wind demand at %s%% in 2024; in its Stated Policies Scenario the share reaches %s%% by 2030.", etv("ETP26-033"), etv("ETP26-034")),
       etv("ETP26-033"), "% of US blade demand met by domestic production", "United States", "2024 (2030 STEPS)", "SRC-1021", ETP_LOC(c("ETP26-033", "ETP26-034")),
       ETP_DS(c("ETP26-033", "ETP26-034")), record = "ETP26-033; ETP26-034", exhibits = "FIG-S02", status = "ai_extracted",
       caveats = "The 2030 value is a scenario projection (STEPS), not an observation. ETP 2026 gives no observed US domestic share for nacelles."))
spec <- hb_figure("FIG-S02", p, s02[, c("item", "production", "demand", "unit", "ratio", "basis", "period", "src", "note")],
                  title = "US domestic production compared with domestic demand",
                  subtitle = "Production as a share of domestic demand; only where the baseline holds a consistent pair. Missing (n/a) is not zero.",
                  question = "How does US domestic production compare with domestic demand for each technology where both are measured?",
                  units = "% (production / demand); labels give levels in vehicles, EJ or TWh", period = "2024-2025",
                  denominator = "Domestic demand (sales, consumption or electricity demand) in the same unit and year",
                  source_note = sprintf("IEA Global EV Outlook 2026; Energy Institute Statistical Review 2026 (EIA International Energy Statistics for coal production); Ember Yearly Electricity Data (file %s); IEA Energy Technology Perspectives 2026 (CC BY 4.0) p.191 Figure 4.6, p.192 Figure 4.7 and p.236 (teal bars, shares as published). NEIS tables market_share_manufacturing_tbl and import_dependence_tbl (stages 3c40c9d6, %s).", FD$ember, FD$import_dependence_tbl),
                  caveats = c("Blue bars are computed from production and demand levels; teal bars are shares as published by IEA ETP 2026, with no levels.",
                              "IEA's battery-cell share counts domestic production 'eligible for financial support' (p.192 wording); the module share is of supply. 2025e values are IEA estimates from trade data for the first three quarters of 2025.",
                              "Wind nacelles (observed), grid equipment, uranium and critical minerals have no consistent production/demand pair in the baseline or in ETP 2026 (n/a, not zero).",
                              "The electric-car row is the IEA North America region (US, Canada, Mexico), not the US alone, and production includes vehicles later exported."),
                  verification_status = "ai_extracted",
                  explanation = "Compares domestic output with domestic use for electric cars, fossil fuels and electricity, adds the IEA ETP 2026 domestic shares for PV modules, battery cells and wind blades, and shows the remaining gaps.",
                  interpretation_risks = c("A ratio above 100% means net exports in volume terms, not that every product grade is self-supplied.", "IEA shares and computed ratios use different denominators (supply vs demand); compare within a row only."),
                  status = "partial", chapter = "1", body_h = 3.9, fact_ids = f_s02, src_ids = c("SRC-1002", "SRC-1004", "SRC-1009", "SRC-1021", "SRC-1019"), script = SCRIPT)
R$save(spec, "sectors")
GAPS <- c(GAPS, "S02: IEA ETP 2026 now gives US domestic shares for PV modules (2023, 2025e), battery cells (2024, 2025e) and wind blades (2024), but no production and demand levels. There is still no consistent US domestic production vs demand series for wind nacelles (observed), grid equipment, uranium or critical minerals (SEIA/Wood Mackenzie, NREL, EIA uranium marketing data would be needed).")

# ------------------------------------------------------------------------------------------------------------
# FIG-S03: historical trends (generation, EV sales, manufacturing value added)
# ------------------------------------------------------------------------------------------------------------
cat("FIG-S03\n")
src_gen <- c("Solar", "Wind", "Nuclear", "Gas", "Coal", "Hydro")
g <- ember[ember$Area == "United States" & ember$`Electricity source` %in% src_gen & ember$Year >= 2000, c("Year", "Electricity source", "Generation (TWh)", "Capacity (GW)")]
names(g) <- c("year", "source", "twh", "gw"); g$source <- factor(g$source, levels = src_gen)
gcol <- c(HB_TECH_COL[c("Solar", "Wind", "Nuclear", "Gas", "Coal")], Hydro = HB_NEIS[["navy"]])
p <- ggplot(g, aes(year, twh, colour = source)) + geom_line(linewidth = 0.7) +
  scale_colour_manual(values = gcol) + scale_y_continuous(labels = function(x) format(x, big.mark = ",")) +
  labs(x = NULL, y = "Generation (TWh)") + thm("y")
gy <- function(s, y) g$twh[g$source == s & g$year == y]
f_s03 <- c()
for (s in c("Solar", "Wind", "Nuclear", "Gas", "Coal")) {
  f_s03 <- c(f_s03, addf(sprintf("US %s generation was %s TWh in 2025, against %s TWh in 2015 and %s TWh in 2005.", tolower(s), round(gy(s, 2025), 1), round(gy(s, 2015), 1), round(gy(s, 2005), 1)),
                         round(gy(s, 2025), 1), "TWh", "United States", "2005, 2015, 2025", "SRC-1009", "release_generation_yearly_global.csv, Area = United States",
                         "Ember yearly electricity data (stages raw ember/)", record = s, exhibits = "FIG-S03a", headline = s == "Solar"))
}
spec <- hb_figure("FIG-S03a", p, g, title = "US electricity generation by source, 2000-2025",
                  subtitle = "Annual generation, TWh", question = "How has US electricity generation from each technology changed since 2000?",
                  units = "TWh per year", period = "2000-2025", denominator = "",
                  source_note = sprintf("Ember, Yearly Electricity Data (global release, CC BY 4.0; file %s).", FD$ember),
                  caveats = c("Solar includes distributed (small-scale) solar as estimated by Ember.", "Ember 2025 values differ slightly from the Energy Institute Statistical Review used elsewhere (e.g. solar 388.8 vs 392.7 TWh)."),
                  verification_status = "repository_computed",
                  explanation = "Shows long-run deployment output by technology: gas and solar/wind rise while coal falls; nuclear is flat.",
                  interpretation_risks = c("Generation reflects deployment and use, not domestic manufacturing."),
                  chapter = "1", body_h = 3.2, fact_ids = f_s03, src_ids = c("SRC-1009"), script = SCRIPT)
R$save(spec, "sectors")
DISC <- c(DISC, sprintf("US solar generation 2025: Ember %.1f TWh (S03a) vs Energy Institute Statistical Review %.1f TWh (production_depth_momentum_tbl). Different sources and coverage of distributed solar; not reconciled.",
                        gy("Solar", 2025), { x <- rds("production_depth_momentum_tbl"); x$value[x$iso3c == "USA" & x$tech == "Solar" & x$variable == "production_latest" & x$data_type == "raw"][1] }))

ev <- evd[evd$region_country == "USA" & evd$category == "Historical" & evd$parameter == "EV sales" & evd$mode == "Cars" & evd$powertrain %in% c("BEV", "PHEV"), c("year", "powertrain", "value")]
evs <- evd[evd$region_country == "USA" & evd$category == "Historical" & evd$parameter == "EV sales share" & evd$mode == "Cars", c("year", "value")]
ev <- ev[ev$year >= 2012, ]
p <- ggplot(ev, aes(factor(year), value / 1e6, fill = powertrain)) + geom_col(width = 0.72) +
  scale_fill_manual(values = c(BEV = HB_NEIS[["blue"]], PHEV = HB_NEIS[["light_blue"]])) +
  labs(x = NULL, y = "Electric car sales (million)") + thm("y") + theme(axis.text.x = element_text(size = rel(0.8)))
evt <- stats::aggregate(value ~ year, ev, sum)
ev_last <- max(evt$year)
f_s03b <- c(addf(sprintf("US electric car sales (BEV + PHEV) were %s in %d, up from %s in 2020; the EV share of new car sales was %s%% in %d.", hb_fmt(evt$value[evt$year == ev_last]), ev_last,
                         hb_fmt(evt$value[evt$year == 2020]), evs$value[evs$year == ev_last][1], ev_last),
                 evt$value[evt$year == ev_last], "vehicles", "United States", paste0("2020, ", ev_last), "SRC-1002", "EV data by country 2026.csv, parameter EV sales / EV sales share, mode Cars, category Historical",
                 "IEA GEVO 2026 data (stages raw)", exhibits = "FIG-S03b", headline = TRUE))
spec <- hb_figure("FIG-S03b", p, ev, title = "US electric car sales by powertrain",
                  subtitle = "Battery-electric (BEV) and plug-in hybrid (PHEV) cars, annual sales", question = "How have US electric car sales evolved?",
                  units = "million vehicles", period = paste0("2012-", ev_last), denominator = "",
                  source_note = sprintf("IEA, Global EV Outlook 2026, EV data by country (file %s).", FD$gevo),
                  caveats = c("Cars only (no vans, trucks or buses)."), verification_status = "repository_computed",
                  explanation = "Annual US electric car sales, split by powertrain.", interpretation_risks = c("Sales are demand; they include imported vehicles."),
                  chapter = "1", body_h = 2.8, fact_ids = f_s03b, src_ids = c("SRC-1002"), script = SCRIPT)
R$save(spec, "sectors")

mva_iso <- c("USA", "CHN", "EU", "JPN", "KOR")
mv <- panel[panel$iso %in% mva_iso & panel$year >= 2000 & !is.na(panel$mva_kd), c("iso", "year", "mva_kd")]
base <- stats::setNames(mv$mva_kd[mv$year == 2005], mv$iso[mv$year == 2005]); mv$idx <- 100 * mv$mva_kd / base[mv$iso]
mv$name <- iso_name(mv$iso)
p <- ggplot(mv, aes(year, idx, colour = name)) + geom_line(linewidth = 0.7) +
  scale_colour_manual(values = c(US = HB_NEIS[["blue"]], China = HB_NEIS[["orange"]], `European Union` = HB_NEIS[["navy"]], Japan = HB_NEIS[["rose"]], Korea = HB_NEIS[["green"]])) +
  geom_hline(yintercept = 100, colour = HB_INK[["hairline"]], linewidth = 0.3) + labs(x = NULL, y = "Index, 2005 = 100") + thm("y")
mv_last <- max(mv$year[mv$iso == "USA"])
mvu <- function(y, i = "USA") mv$mva_kd[mv$iso == i & mv$year == y]
f_s03c <- c(addf(sprintf("US manufacturing real value added was US$%s (constant 2015 US$) in %d, %s above 2005; China's was US$%s, %s times its 2005 level.",
                         hb_fmt(mvu(mv_last)), mv_last, hbs_pct(mvu(mv_last) / mvu(2005) - 1), hb_fmt(mvu(mv_last, "CHN")), round(mvu(mv_last, "CHN") / mvu(2005, "CHN"), 1)),
                 mvu(mv_last), "constant 2015 USD", "United States; China", paste0("2005-", mv_last), "SRC-1012", "WDI NV.IND.MANF.KD", "NEIS 2026 Year in Review panel.csv (mva_kd)",
                 exhibits = "FIG-S03c", headline = TRUE,
                 caveats = "All manufacturing, not the electro-industrial subset; no electro-industrial value-added series exists in the baseline."),
            addf(sprintf("US manufacturing real value added was %s times China's in 2005 and %s times in %d.", round(mvu(2005) / mvu(2005, "CHN"), 2), round(mvu(mv_last) / mvu(mv_last, "CHN"), 2), mv_last),
                 round(mvu(mv_last) / mvu(mv_last, "CHN"), 2), "ratio", "United States; China", paste0("2005, ", mv_last), "SRC-1012", "WDI NV.IND.MANF.KD", "NEIS 2026 Year in Review panel.csv (mva_kd)",
                 exhibits = "FIG-S03c", caveats = "Constant-price series at market exchange rates; PPP comparisons differ."))
spec <- hb_figure("FIG-S03c", p, mv, title = "Manufacturing real value added, US and peers",
                  subtitle = "Constant 2015 US$, index 2005 = 100", question = "How has US manufacturing output (real value added) grown relative to major peers?",
                  units = "index (2005 = 100) of constant 2015 USD value added", period = paste0("2000-", mv_last), denominator = "Own 2005 value",
                  source_note = sprintf("World Bank, World Development Indicators NV.IND.MANF.KD; NEIS 2026 Year in Review panel.csv (file %s).", FD$yir_panel),
                  caveats = c("Total manufacturing; the baseline has no electro-industrial value-added, employment or productivity series."),
                  verification_status = "repository_computed", explanation = "Indexes real manufacturing value added to 2005 for the US, China, the EU, Japan and Korea.",
                  interpretation_risks = c("Index growth hides level differences; see the facts for levels."),
                  chapter = "1", body_h = 2.9, fact_ids = f_s03c, src_ids = c("SRC-1012", "SRC-1020"), script = SCRIPT)
R$save(spec, "sectors")
GAPS <- c(GAPS, "Ch1: electro-industrial employment, value added and labour productivity by technology are not in the baseline (BLS QCEW/CES by NAICS, BEA GDP by industry and Census ASM would be needed). Only total manufacturing value added (WDI) is shown.")

# ------------------------------------------------------------------------------------------------------------
# FIG-S04: manufacturing investment (CIM) and foreign-parent projects (CM-FDI)
# ------------------------------------------------------------------------------------------------------------
cat("FIG-S04\n")
cm <- cim[cim$Segment == "Manufacturing", ]; cm$year <- hbs_cim_year(cm$quarter)
q_last <- max(cm$quarter); q_first <- min(cm$quarter)
cmy <- stats::aggregate(Estimated_Actual_Quarterly_Expenditure ~ year + Technology, cm, sum); names(cmy)[3] <- "usd_m"
cmy$year_lab <- ifelse(cmy$year == max(cmy$year), paste0(max(cmy$year), "\nH1"), as.character(cmy$year))
tech_cim <- c(Batteries = HB_TECH_COL[["Batteries"]], `Zero Emission Vehicles` = HB_TECH_COL[["Electric Vehicles"]], Solar = HB_TECH_COL[["Solar"]],
              Wind = HB_TECH_COL[["Wind"]], `Critical Minerals` = HB_NEIS[["navy"]], Electrolyzers = HB_TECH_COL[["Green Hydrogen"]], `Fueling Equipment` = HB_NEIS[["grey"]])
cmy$Technology <- factor(cmy$Technology, levels = names(tech_cim))
yl_lev <- unique(cmy$year_lab[order(cmy$year)]); cmy$year_f <- factor(cmy$year_lab, levels = yl_lev)
p <- ggplot(cmy, aes(year_f, usd_m / 1000, fill = Technology)) + geom_col(width = 0.72) +
  scale_fill_manual(values = tech_cim) + labs(x = NULL, y = "US$ billion (2024 dollars)") + thm("y") + guides(fill = guide_legend(nrow = 2))
tot_y <- stats::aggregate(usd_m ~ year, cmy, sum)
hb_write_csv(cmy[, c("year", "Technology", "usd_m")], file.path(P$tables, "ch01_cim_manufacturing_investment_annual.csv"))
cm_tot <- sum(cm$Estimated_Actual_Quarterly_Expenditure)
bt <- stats::aggregate(Estimated_Actual_Quarterly_Expenditure ~ Technology, cm, sum); bt <- bt[order(-bt$Estimated_Actual_Quarterly_Expenditure), ]
qq <- stats::aggregate(Estimated_Actual_Quarterly_Expenditure ~ quarter, cm, sum); qpk <- qq[which.max(qq$Estimated_Actual_Quarterly_Expenditure), ]
f_s04 <- c(addf(sprintf("Estimated actual US clean-technology manufacturing investment totalled US$%s (2024 dollars) from %s to %s.", hb_fmt(cm_tot * 1e6), q_first, q_last),
                round(cm_tot / 1000, 1), "USD billion (2024$)", "United States", paste(q_first, q_last, sep = " to "), "SRC-1010",
                "quarterly_actual_investment.csv, Segment = Manufacturing", "Clean Investment Monitor 2026_Q2 (stages raw cim_us/)", exhibits = "FIG-S04a", headline = TRUE,
                caveats = "Estimated actual expenditure spread over construction periods, not announcements; covers CIM's GHG-reducing technologies only."))
for (y in tot_y$year) f_s04 <- c(f_s04, addf(sprintf("Estimated actual US clean-technology manufacturing investment in %s was US$%s (2024 dollars).", if (y == max(tot_y$year)) paste0(y, " (", sub("^.*-", "", min(cm$quarter[cm$year == y])), " to ", sub("^.*-", "", q_last), ")") else y,
                                                     hb_fmt(tot_y$usd_m[tot_y$year == y] * 1e6)),
                                             round(tot_y$usd_m[tot_y$year == y] / 1000, 2), "USD billion (2024$)", "United States", as.character(y), "SRC-1010",
                                             "quarterly_actual_investment.csv, Segment = Manufacturing", "Clean Investment Monitor 2026_Q2", exhibits = "FIG-S04a", chapter = "1"))
f_s04 <- c(f_s04, addf(sprintf("By technology, %s accounted for %s of cumulative %s-%s manufacturing investment, followed by %s (%s) and %s (%s).",
                               bt$Technology[1], hbs_pct(bt[1, 2] / cm_tot), substr(q_first, 1, 4), substr(q_last, 1, 4), bt$Technology[2], hbs_pct(bt[2, 2] / cm_tot), bt$Technology[3], hbs_pct(bt[3, 2] / cm_tot)),
                       round(100 * bt[1, 2] / cm_tot, 1), "% of cumulative", "United States", paste(q_first, q_last, sep = " to "), "SRC-1010", "Technology field", "Clean Investment Monitor 2026_Q2", exhibits = "FIG-S04a"),
           addf(sprintf("The highest quarterly manufacturing investment in the CIM series was US$%s in %s.", hb_fmt(qpk[1, 2] * 1e6), qpk$quarter),
                round(qpk[1, 2] / 1000, 2), "USD billion (2024$)", "United States", qpk$quarter, "SRC-1010", "quarterly_actual_investment.csv", "Clean Investment Monitor 2026_Q2", exhibits = "FIG-S04a"))
spec <- hb_figure("FIG-S04a", p, cmy[, c("year", "Technology", "usd_m")], title = "Estimated actual US clean-technology manufacturing investment",
                  subtitle = sprintf("By technology, 2024 US$ billion, %s to %s (final bar is a half year)", q_first, q_last),
                  question = "How much has been invested in US clean-technology manufacturing facilities each year, and in which technologies?",
                  units = "USD billion, 2024 dollars", period = paste(q_first, q_last, sep = " to "), denominator = "",
                  source_note = sprintf("Rhodium Group and MIT CEEPR, Clean Investment Monitor, release 2026_Q2.20260805.0 (CC BY 4.0), quarterly_actual_investment.csv, Segment = Manufacturing (file %s).", FD$cim),
                  caveats = c("CIM estimates actual expenditure by spreading each facility's capex over its construction period; it is not announced investment.",
                              "Covers technologies CIM tracks; grid equipment (transformers, cables) and nuclear components are not a CIM manufacturing category."),
                  verification_status = "repository_computed", explanation = "Annual manufacturing capex by technology, from facility-level construction estimates.",
                  interpretation_risks = c("Investment is not capacity or output.", "Recent quarters are revised as facilities report."),
                  chapter = "1", body_h = 3.0, fact_ids = f_s04, src_ids = c("SRC-1010"), script = SCRIPT)
R$save(spec, "sectors")

fd <- cmf[cmf$destination_iso3 == "USA" & cmf$status != "Cancelled", ]
fdh <- stats::aggregate(capital_usd_m ~ home_iso3 + tech, fd, sum, na.rm = TRUE)
top_home <- names(sort(tapply(fdh$capital_usd_m, fdh$home_iso3, sum), decreasing = TRUE))[1:10]
fdh <- fdh[fdh$home_iso3 %in% top_home, ]; fdh$home <- factor(iso_name(fdh$home_iso3), levels = rev(iso_name(top_home)))
p <- ggplot(fdh, aes(capital_usd_m / 1000, home, fill = factor(tech, levels = c("Batteries", "Electric Vehicles", "Solar", "Wind")))) + geom_col(width = 0.68) +
  scale_fill_manual(values = HB_TECH_COL[c("Batteries", "Electric Vehicles", "Solar", "Wind")]) + labs(x = "Announced capital, US$ billion (nominal)", y = NULL) + thm("x")
fd_tab <- stats::aggregate(cbind(capital_usd_m, n = 1) ~ home_iso3 + tech + status, transform(fd, n = 1), sum, na.rm = TRUE)
hb_write_csv(fd_tab, file.path(P$tables, "ch01_cmfdi_us_projects_by_home_status.csv"))
ft <- tapply(fd$capital_usd_m, fd$home_iso3, sum, na.rm = TRUE); ft <- sort(ft, decreasing = TRUE)
f_s04b <- c(addf(sprintf("CM-FDI records %d non-cancelled foreign-parent clean-technology manufacturing projects in the US (batteries, EVs, solar, wind), with US$%s of announced capital; parents from %s (US$%s), %s (US$%s) and %s (US$%s) account for the largest amounts.",
                         nrow(fd), hb_fmt(sum(fd$capital_usd_m, na.rm = TRUE) * 1e6), iso_name(names(ft)[1]), hb_fmt(ft[1] * 1e6), iso_name(names(ft)[2]), hb_fmt(ft[2] * 1e6), iso_name(names(ft)[3]), hb_fmt(ft[3] * 1e6)),
                 nrow(fd), "projects", "United States", paste(range(fd$year_announced, na.rm = TRUE), collapse = "-"), "SRC-1011", "CM-FDI project records, destination USA, status not Cancelled",
                 stages_ds("cm_fdi_projects_tbl"), exhibits = "FIG-S04b", caveats = "Announced capital, nominal USD, includes announced and paused projects; undisclosed amounts are missing."),
            addf(sprintf("Of these foreign-parent US projects, %d are completed or operational, %d under construction, %d announced and %d paused.", sum(fd$status %in% c("Completed", "Operational")),
                         sum(fd$status == "Under Construction"), sum(fd$status == "Announced"), sum(fd$status == "Paused")),
                 sum(fd$status %in% c("Completed", "Operational")), "projects", "United States", "as of the CM-FDI extract", "SRC-1011", "status field", stages_ds("cm_fdi_projects_tbl"), exhibits = "FIG-S04b"))
spec <- hb_figure("FIG-S04b", p, fd_tab, title = "Foreign-parent clean-technology manufacturing projects in the US, by home country",
                  subtitle = "Announced capital of non-cancelled projects, top 10 home countries", question = "Which home countries' firms account for foreign-parent clean-technology manufacturing investment in the US?",
                  units = "USD billion, nominal, announced", period = paste(range(fd$year_announced, na.rm = TRUE), collapse = "-"), denominator = "",
                  source_note = sprintf("Net Zero Industrial Policy Lab (Johns Hopkins), Cleantech Manufacturing FDI Dataset (CC BY 4.0); NEIS cm_fdi_projects_tbl (stages 3c40c9d6, %s).", FD$cm_fdi_projects_tbl),
                  caveats = c("Announced capital, not spend; covers batteries, EVs, solar and wind only.", "Projects with undisclosed capital are counted but add nothing to the bars."),
                  verification_status = "repository_computed", explanation = "Sums announced capital of foreign-parent manufacturing projects in the US by the parent's home country.",
                  interpretation_risks = c("Not comparable with CIM actual expenditure (different scope and measure)."),
                  chapter = "1", body_h = 2.8, fact_ids = f_s04b, src_ids = c("SRC-1011", "SRC-1019"), script = SCRIPT)
R$save(spec, "sectors")
GAPS <- c(GAPS, "S04: manufacturing capacity additions (GW, GWh) by year are not in the baseline as a consistent US series; CIM gives investment and the AIZ module gives battery cell capacity only for registered NAATBatt users.")

# ------------------------------------------------------------------------------------------------------------
# FIG-S05: import dependence and source concentration (US imports, 2024) + trade balances
# ------------------------------------------------------------------------------------------------------------
cat("FIG-S05\n")
techs5 <- c(EI_TECH, "Semiconductors")
iu <- imp[imp$importer_iso == "USA" & imp$tech %in% techs5, ]
tc_us <- tcon[tcon$iso3c == "USA" & tcon$data_type == "raw" & tcon$variable %in% c("exports", "imports", "deficit"), c("tech", "supply_chain", "variable", "value")]
tc_w <- stats::reshape(tc_us, idvar = c("tech", "supply_chain"), timevar = "variable", direction = "wide")
names(tc_w) <- sub("^value\\.", "", names(tc_w))
cu <- cur[cur$importer_iso == "USA", c("tech", "supply_chain", "imports_usd", "top_supplier_iso3", "top_supplier_share", "china_share", "window_start", "window_end", "current_basis")]
names(cu)[3:8] <- paste0("t12m_", names(cu)[3:8])
s05 <- merge(merge(iu[, c("tech", "supply_chain", "imports_usd", "n_suppliers", "top_supplier_iso3", "top_supplier_share", "import_hhi", "china_share", "trade_year")],
                   tc_w, by = c("tech", "supply_chain"), all.x = TRUE), cu, by = c("tech", "supply_chain"), all.x = TRUE)
# Cross-check: Comtrade sum over the active basket codes of each cell
cell_ct <- do.call(rbind, lapply(split(ab, paste(ab$tech, ab$stage)), function(d) data.frame(tech = d$tech[1], supply_chain = d$stage[1],
            ct_imports = sum(us_trade$imports[us_trade$hs6 %in% d$hs6], na.rm = TRUE), ct_exports = sum(us_trade$exports[us_trade$hs6 %in% d$hs6], na.rm = TRUE), n_codes = length(unique(d$hs6)))))
s05 <- merge(s05, cell_ct, by = c("tech", "supply_chain"), all.x = TRUE)
s05 <- s05[order(match(s05$tech, techs5), match(s05$supply_chain, HB_STAGE_ORDER)), ]
hb_write_csv(s05, file.path(P$tables, "ch01_us_trade_by_tech_stage.csv"))
mism <- s05[!is.na(s05$ct_imports) & s05$imports_usd > 0 & abs(s05$ct_imports / s05$imports_usd - 1) > 0.02, ]
if (nrow(mism)) DISC <- c(DISC, sprintf("US imports by tech x stage: import_exposure_tbl differs by more than 2%% from a direct Comtrade sum over the active basket codes in %d of %d cells (e.g. %s: %s vs %s). The stages table may use a different basket vintage or include legacy codes.",
                                        nrow(mism), sum(s05$imports_usd > 0), paste(mism$tech[1], mism$supply_chain[1]), hbs_usd(mism$imports_usd[1]), hbs_usd(mism$ct_imports[1])))
QC_NOTE <- sprintf("Cross-check: US imports in import_exposure_tbl match a direct Comtrade sum over the active basket codes within 2%% in %d of %d tech x stage cells.", sum(s05$imports_usd > 0) - nrow(mism), sum(s05$imports_usd > 0))
d5 <- s05[s05$imports_usd >= 1e6, ]  # cells under US$1 million (e.g. nuclear recovery) are listed in the table only
d5$row <- factor(paste0(HB_TECH_SHORT[d5$tech] %|% d5$tech, " · ", d5$supply_chain), levels = rev(paste0(HB_TECH_SHORT[d5$tech] %|% d5$tech, " · ", d5$supply_chain)))
d5$imp_lab <- paste0("$", hb_fmt(d5$imports_usd))
pts <- rbind(data.frame(row = d5$row, share = d5$top_supplier_share, what = "Largest supplier", lab = d5$top_supplier_iso3),
             data.frame(row = d5$row, share = d5$china_share, what = "China", lab = ""))
p <- ggplot(pts, aes(share, row)) +
  geom_segment(data = d5, aes(x = pmin(china_share, top_supplier_share), xend = pmax(china_share, top_supplier_share), y = row, yend = row), colour = HB_INK[["hairline"]], linewidth = 0.4, inherit.aes = FALSE) +
  geom_point(aes(colour = what, shape = what), size = 1.9) +
  geom_text(data = pts[pts$what == "Largest supplier", ], aes(label = lab), nudge_x = 0.035, size = TXT_S, family = FAM, colour = HB_INK[["secondary"]], hjust = 0) +
  geom_text(data = d5, aes(x = 1.2, y = row, label = imp_lab), size = TXT_S, family = FAM, colour = HB_INK[["muted"]], hjust = 1, inherit.aes = FALSE) +
  annotate("text", x = 1.2, y = nrow(d5) + 0.9, label = "US imports", size = TXT_S, family = FAM, colour = HB_INK[["muted"]], hjust = 1) +
  scale_colour_manual(values = c(`Largest supplier` = HB_NEIS[["blue"]], China = HB_NEIS[["orange"]])) + scale_shape_manual(values = c(`Largest supplier` = 16, China = 17)) +
  scale_x_continuous(labels = function(x) paste0(round(100 * x), "%"), breaks = seq(0, 1, 0.25), limits = c(0, 1.21), expand = c(0, 0)) +
  scale_y_discrete(expand = expansion(add = c(0.6, 1.4))) + labs(x = "Share of US imports of the basket", y = NULL) + thm("x")
f_s05 <- c()
for (i in seq_len(nrow(d5))) {
  r <- d5[i, ]
  f_s05 <- c(f_s05, addf(sprintf("In %s, US imports of the NEIS %s %s basket were %s; the largest supplier was %s (%s)%s.", r$trade_year, r$tech, tolower(HB_STAGE_LABEL[r$supply_chain]),
                                 hbs_usd(r$imports_usd), iso_name(r$top_supplier_iso3), hbs_pct(r$top_supplier_share), if (identical(r$top_supplier_iso3, "CHN")) "" else paste0(" and China supplied ", hbs_pct(r$china_share))),
                         round(r$imports_usd / 1e9, 3), "USD billion", "United States", as.character(r$trade_year), "SRC-1007", "US-reported imports by partner, HS6 basket codes",
                         stages_ds("import_exposure_tbl"), record = paste(r$tech, r$supply_chain, sep = " | "), exhibits = "FIG-S05",
                         headline = paste(r$tech, r$supply_chain) %in% c("Batteries Assembly", "Electric Vehicles Refining"),
                         caveats = "Basket cells overlap across technologies (shared HS6 codes); do not sum cells."))
}
ba <- s05[s05$tech == "Batteries" & s05$supply_chain == "Assembly", ]
ym <- function(x) sub("^(\\d{4})(\\d{2})$", "\\1-\\2", as.character(x)); ba$t12m_window_end <- ym(ba$t12m_window_end); ba$t12m_window_start <- ym(ba$t12m_window_start)
f_s05 <- c(f_s05, addf(sprintf("In the 12 months to %s, China supplied %s of US imports of the battery assembly basket (US$%s), against %s in %s.", ba$t12m_window_end, hbs_pct(ba$t12m_china_share), hb_fmt(ba$t12m_imports_usd), hbs_pct(ba$china_share), ba$trade_year),
                       round(100 * ba$t12m_china_share, 1), "% of US imports", "United States", paste(ba$t12m_window_start, ba$t12m_window_end, sep = "-"), "SRC-1007",
                       "US-reported monthly imports (Comtrade monthly dyads), trailing 12 months", stages_ds("current_import_exposure_tbl"), exhibits = "FIG-S05", headline = TRUE,
                       caveats = "US is the reporter, so the China-has-no-monthly-Comtrade-after-2024-12 gap does not bind here; tariff-driven timing may affect the window."))
spec <- hb_figure("FIG-S05", p, d5[, c("tech", "supply_chain", "imports_usd", "top_supplier_iso3", "top_supplier_share", "china_share", "import_hhi", "n_suppliers", "trade_year")],
                  title = "US imports by technology and stage: largest supplier and China's share",
                  subtitle = sprintf("Share of US imports of each NEIS HS6 basket, %s; value of US imports at right", paste(unique(d5$trade_year), collapse = ",")),
                  question = "How concentrated are US imports of each technology x stage basket, and what share comes from China?",
                  units = "% of US imports (USD); imports in USD", period = paste(unique(d5$trade_year), collapse = ","), denominator = "US imports of the same basket from all partners",
                  source_note = sprintf("UN Comtrade, US-reported imports by partner, HS6 (%s); NEIS energy HS6 basket; NEIS import_exposure_tbl (stages 3c40c9d6, %s).", paste(unique(d5$trade_year), collapse = ","), FD$import_exposure_tbl),
                  caveats = c("Cells overlap: an HS6 code mapped to several technologies is counted in each (do not sum rows).",
                              "Broad codes (static converters, cables, vehicles) carry non-energy uses; Semiconductors is a NEIS enabling basket, not one of the 11 technologies.", "Cells with US imports under US$1 million are omitted (see table)."),
                  verification_status = "repository_computed",
                  explanation = "For each basket, the blue dot is the largest supplier's share (ISO code at right of the dot) and the orange triangle China's share of US imports.",
                  interpretation_risks = c("Import concentration is not dependence on imports relative to domestic supply; domestic production is not in the denominator."),
                  chapter = "1", body_h = 6.4, fact_ids = f_s05, src_ids = c("SRC-1007", "SRC-1017", "SRC-1019"), script = SCRIPT)
R$save(spec, "sectors")

bal_txt <- function(x) ifelse(x < 0, paste0("-US$", hb_fmt(-x), " (deficit)"), paste0("US$", hb_fmt(x), " (surplus)"))
# Deduplicated electro-industrial trade balance (avoids many-to-many double counting)
ei_codes <- unique(ab$hs6[ab$tech %in% EI_TECH])
dd <- hbs_dedup_trade(us_trade, ei_codes)
naive_imp <- sum(s05$imports_usd[s05$tech %in% EI_TECH], na.rm = TRUE)
by_stage <- do.call(rbind, lapply(HB_STAGE_ORDER, function(s) { cds <- unique(ab$hs6[ab$tech %in% EI_TECH & ab$stage == s]); if (!length(cds)) return(NULL)
  x <- hbs_dedup_trade(us_trade, cds); data.frame(stage = s, imports = x[["imports"]], exports = x[["exports"]], balance = x[["exports"]] - x[["imports"]], n_codes = x[["n_codes"]]) }))
dedup_tab <- rbind(by_stage, data.frame(stage = "All stages (distinct codes)", imports = dd[["imports"]], exports = dd[["exports"]], balance = dd[["exports"]] - dd[["imports"]], n_codes = dd[["n_codes"]]))
dedup_tab$naive_cell_sum_imports <- c(rep(NA, nrow(by_stage)), naive_imp)
hb_write_csv(dedup_tab, file.path(P$tables, "ch01_us_electroindustrial_trade_dedup.csv"))
f_bal <- c(addf(sprintf("Counting each HS6 code once, US imports of the electro-industrial basket (solar, wind, batteries, EVs, grid, nuclear; %d codes) were US$%s in %s and exports US$%s, a trade balance of %s.",
                        dd[["n_codes"]], hb_fmt(dd[["imports"]]), trade_year, hb_fmt(dd[["exports"]]), bal_txt(dd[["exports"]] - dd[["imports"]])),
                round((dd[["exports"]] - dd[["imports"]]) / 1e9, 1), "USD billion (exports minus imports)", "United States", trade_year, "SRC-1007",
                "US-reported trade with World, distinct active basket codes", "NEIS stages raw comtrade_energy_trade.csv + energy HS6 basket", headline = TRUE,
                caveats = "Includes broad codes such as passenger vehicles and static converters whose uses go beyond energy."),
           addf(sprintf("Summing the technology x stage cells instead gives US$%s of imports, %s times the distinct-code total, because shared codes are counted once per technology.", hb_fmt(naive_imp), round(naive_imp / dd[["imports"]], 2)),
                round(naive_imp / dd[["imports"]], 2), "ratio", "United States", trade_year, "SRC-1007", "comparison of cell sum and distinct-code sum", stages_ds("import_exposure_tbl"),
                caveats = "Method note for authors: never add cells across technologies."))
for (i in seq_len(nrow(by_stage))) f_bal <- c(f_bal, addf(sprintf("US %s trade in the electro-industrial basket (distinct codes) in %s: imports US$%s, exports US$%s, balance %s.", tolower(HB_STAGE_LABEL[by_stage$stage[i]]), trade_year,
                                                          hb_fmt(by_stage$imports[i]), hb_fmt(by_stage$exports[i]), bal_txt(by_stage$balance[i])),
                                                  round(by_stage$balance[i] / 1e9, 2), "USD billion (exports minus imports)", "United States", trade_year, "SRC-1007", paste("stage", by_stage$stage[i]),
                                                  "NEIS stages raw comtrade_energy_trade.csv + energy HS6 basket", caveats = "A code mapped to different stages for different technologies appears in each of those stages."))

# ------------------------------------------------------------------------------------------------------------
# FIG-S06: global concentration of production / capacity
# ------------------------------------------------------------------------------------------------------------
cat("FIG-S06\n")
# Manufacturing capacity: GCIM 2025 (SRC-1026) top three economies, China and US for the products GCIM covers (real countries;
# 'Not specified' capacity counts in the world total only). BNEF 2024 rows (top three = China plus the next two of US, Europe,
# Japan and South Korea; ROW excluded) for nodes GCIM does not cover. Heat pumps and two production rows from IEA ETP 2026.
GC_GRP <- "Manufacturing capacity (GCIM, 2025)"; BN_GRP <- "Manufacturing capacity, nodes without a 2025 source (BNEF, 2024)"
ETP_CAP_GRP <- "Heat pumps (IEA ETP 2026)"; ETP_PROD_GRP <- "Production (IEA ETP 2026, 2024)"
gr6 <- gr[order(match(gr$tech, c("Solar", "Batteries", "Wind", "Electric Vehicles")), -match(gr$stage, c("Refining", "Components", "Assembly"))), ]
bs6 <- bn[bn$label %in% c("electrolyte", "separator", "lithium", "cobalt sulfate", "nickel sulfate", "electrolyser stacks"), ]
cap1 <- function(nm) paste0(toupper(substr(nm, 1, 1)), substring(nm, 2))
GNAME <- function(r) cap1(paste0(c(Solar = "solar ", Batteries = "battery ", Wind = "wind ", `Electric Vehicles` = "")[r$tech], r$label))
etp_conc <- rbind(
  data.frame(group = GC_GRP, item = paste(GNAME(gr6), "capacity"), top1 = gr6$top1, top1_share = gr6$top1_share, top3_share = gr6$top3_share,
             china_share = gr6$china_share, us_share = gr6$us_share, period = "2025", src = "SRC-1026", stringsAsFactors = FALSE),
  data.frame(group = BN_GRP, item = paste(cap1(bname(bs6)), "capacity"), top1 = bs6$top1, top1_share = bs6$top1_share, top3_share = bs6$top3_share,
             china_share = bs6$china_share, us_share = bs6$us_share, period = "2024", src = "SRC-1022", stringsAsFactors = FALSE),
  data.frame(group = c(ETP_CAP_GRP, ETP_PROD_GRP, ETP_PROD_GRP), item = c("Heat pump capacity", "Cathode active material production", "Battery cell production"), top1 = "China",
             top1_share = c(etv("ETP26-013"), etv("ETP26-019"), etv("ETP26-018")) / 100, top3_share = c(etv("ETP26-013") + etv("ETP26-012") + 20, NA, NA) / 100,
             china_share = c(etv("ETP26-013"), etv("ETP26-019"), etv("ETP26-018")) / 100, us_share = c(etv("ETP26-012"), NA, NA) / 100,
             period = "2024", src = "SRC-1021", stringsAsFactors = FALSE))
conc_m <- function(measure, grp, src, item_fun = function(m) m) {
  m <- unique(mss[mss$measure == measure & !mss$is_aggregate, c("iso3", "mineral", "tech", "year", "world_share")])
  key <- if (all(is.na(m$mineral))) m$tech else m$mineral
  m$key <- key; m <- unique(m[, c("iso3", "key", "year", "world_share")])
  do.call(rbind, lapply(unique(m$key), function(k) { d <- m[m$key == k, ]; d <- d[d$year == max(d$year), ]; o <- order(-d$world_share)
    data.frame(group = grp, item = item_fun(k), top1 = iso_name(d$iso3[o[1]]), top1_share = d$world_share[o[1]], top3_share = sum(d$world_share[o[seq_len(min(3, nrow(d)))]]),
               china_share = if (any(d$iso3 == "CHN")) d$world_share[d$iso3 == "CHN"][1] else NA_real_, us_share = if (any(d$iso3 == "USA")) d$world_share[d$iso3 == "USA"][1] else NA_real_,
               period = as.character(max(d$year)), src = src) }))
}
s06 <- rbind(etp_conc,
             conc_m("iea_mineral_mining", "Mine production (IEA CMD)", "SRC-1003", function(k) paste(k, "mining")),
             conc_m("iea_mineral_refining", "Refining (IEA CMD)", "SRC-1003", function(k) paste(k, "refining")),
             conc_m("ei_production", "Fuel production (EI)", "SRC-1004", function(k) paste(k, "production")),
             conc_m("uranium_mine_production", "Fuel production (EI)", "SRC-1005", function(k) "Uranium mine production"))
s06$top1[s06$top1 == "China"] <- "China"
hb_write_csv(s06, file.path(P$tables, "ch01_global_concentration.csv"))
s06$row <- factor(s06$item, levels = rev(s06$item)); s06$group <- factor(s06$group, levels = unique(s06$group))
pts6 <- rbind(data.frame(row = s06$row, group = s06$group, share = s06$top3_share, what = "Top three producers"),
              data.frame(row = s06$row, group = s06$group, share = s06$china_share, what = "China"),
              data.frame(row = s06$row, group = s06$group, share = s06$us_share, what = "US"))
s06$rlab <- paste0(s06$top1, " ", hbs_pct(s06$top1_share, 0),
                   ifelse(s06$src == "SRC-1021" & is.na(s06$top3_share), "; top 3 n/a", ""), ifelse(s06$src == "SRC-1021" & is.na(s06$us_share), "; US n/a", ""))
p <- ggplot(s06, aes(y = row)) +
  geom_col(data = s06[!is.na(s06$top3_share), ], aes(x = top3_share), fill = HB_NEIS[["pale_blue"]], width = 0.7) +
  geom_tile(data = s06[is.na(s06$top3_share), ], aes(x = 0.03, width = 0.06), height = 0.7, fill = HB_MISSING_FILL, colour = HB_INK[["hairline"]], linewidth = 0.2) +
  geom_point(data = pts6[pts6$what != "Top three producers", ], aes(x = share, colour = what, shape = what), size = 1.8, na.rm = TRUE) +
  geom_text(aes(x = 1.02, label = rlab), hjust = 0, size = TXT_S, family = FAM, colour = HB_INK[["secondary"]]) +
  scale_colour_manual(values = c(China = HB_NEIS[["orange"]], US = HB_NEIS[["navy"]])) + scale_shape_manual(values = c(China = 17, US = 16)) +
  scale_x_continuous(labels = function(x) paste0(round(100 * x), "%"), breaks = seq(0, 1, 0.25), limits = c(0, 1.62), expand = c(0, 0)) +
  facet_grid(group ~ ., scales = "free_y", space = "free_y", labeller = labeller(group = function(x) hb_wrap(x, 16))) +
  labs(x = "Share of world total (bar = top three producers, grey = not stated; label = largest producer)", y = NULL) + thm("x") +
  theme(strip.text.y = element_text(angle = 0, hjust = 0, size = rel(0.8)), panel.spacing.y = unit(0.25, "lines"))
# FACT-1098..1101: BNEF 2024 concentration (ids kept); the ETP 2026 China shares they displace are kept at FACT-1515+ with a consistency note
cfact <- function(rows, lead, headline = FALSE)
  addf(sprintf("%s: %s.", lead, paste(sprintf("%s, top three %s, China %s, US %s (top three = China, %s)", bname(rows), bpct(rows$top3_share), bpct(rows$china_share),
                                              bpu(rows$us_share), rows$top2_peers), collapse = "; ")),
       round(100 * rows$top3_share[1], 1), "% of world manufacturing capacity (top three)", "World", "2024", "SRC-1022", "Figures 1 and 3 (capacity by location, 2024)", BNEF_DS,
       record = paste(rows$tech, rows$label, sep = " | ", collapse = "; "), exhibits = "FIG-S06", headline = headline,
       caveats = "Top three = China plus the next two of US, Europe, Japan and South Korea; ROW is not one producer and is excluded. Europe is a region. Facility location, not parent company. BNEF subscription data: check redistribution before publication.")
gfact6 <- function(rows, lead, headline = FALSE)
  addf(sprintf("%s: %s.", lead, paste(sprintf("%s, top three %s (%s), China %s, US %s", tolower(GNAME(rows)), bpct(rows$top3_share), rows$top3, bpct(rows$china_share), bpu(rows$us_share)), collapse = "; ")),
       round(100 * rows$top3_share[1], 1), "% of world manufacturing capacity (top three economies, 2025)", "World", "2025", "SRC-1026", "sheet mfg_ind_capacity, 'Current operational capacity'", GCIM_DS,
       record = paste(rows$gtech, rows$product, sep = " | ", collapse = "; "), exhibits = "FIG-S06", headline = headline,
       caveats = "Top three are individual economies. Capacity whose location GCIM records as 'Not specified' is in the world total but is never a country row. GCIM licence: check terms before publication.")
f_s06 <- c(
  gfact6(gr[gr$tech == "Solar", ], "GCIM current operational manufacturing capacity in 2025, solar", TRUE),
  gfact6(gr[gr$tech == "Batteries", ], "GCIM current operational manufacturing capacity in 2025, batteries", TRUE),
  gfact6(gr[gr$tech %in% c("Wind", "Electric Vehicles"), ], "GCIM current operational manufacturing capacity in 2025, wind and zero-emission vehicles"),
  cfact(bs6, "Nodes without a 2025 source; BNEF manufacturing capacity by facility location in 2024"))
f_s06 <- c(f_s06,
  addy(sprintf("IEA ETP 2026 puts China's share of global solar PV manufacturing capacity in 2024 at around %s%% for modules and about %s%% for wafers. ETP 2026 does not state the top-three or US shares.", etv("ETP26-014"), etv("ETP26-015")),
       etv("ETP26-014"), "% of global manufacturing capacity (China)", "China", "2024", "SRC-1021", ETP_LOC("ETP26-014"), ETP_DS(c("ETP26-014", "ETP26-015")),
       record = "ETP26-014; ETP26-015", status = "ai_extracted", caveats = sprintf("Capacity, not production; approximate values from the text. Consistent with BNEF 2024 (module %s, wafer %s; FACT-1098).", bpct(B("Solar", "modules")$china_share), bpct(B("Solar", "wafers")$china_share))),
  addy(sprintf("IEA ETP 2026 puts China's share of global battery cell assembly capacity in 2024 at roughly %s%% and of anode active material capacity at as much as %s%%. ETP 2026 does not state the top-three or US shares.", etv("ETP26-016"), etv("ETP26-017")),
       etv("ETP26-016"), "% of global manufacturing capacity (China)", "China", "2024", "SRC-1021", ETP_LOC("ETP26-016"), ETP_DS(c("ETP26-016", "ETP26-017")),
       record = "ETP26-016; ETP26-017", status = "ai_extracted", caveats = sprintf("Capacity, not production. BNEF 2024 gives %s for cells (FACT-1099); the 85 vs %s difference is within source and rounding differences.", bpct(B("Batteries", "cells")$china_share), formatC(100 * B("Batteries", "cells")$china_share, format = "f", digits = 1))),
  addy(sprintf("IEA ETP 2026 reports that in 2024 China produced %s%% of the world's battery cells and almost %s%% of cathode active material, while the European Union and the United States together held about %s%% of global battery production.", etv("ETP26-018"), etv("ETP26-019"), etv("ETP26-021")),
       etv("ETP26-018"), "% of global production (China)", "China; European Union and United States", "2024", "SRC-1021", ETP_LOC(c("ETP26-018", "ETP26-021")),
       ETP_DS(c("ETP26-018", "ETP26-019", "ETP26-021")), record = "ETP26-018; ETP26-019; ETP26-021", exhibits = "FIG-S06", status = "ai_extracted",
       caveats = "Production, not capacity. The EU+US share is a combined figure; ETP 2026 does not give the US share of cell production alone."))
f_s06 <- c(f_s06,
  addx(sprintf("IEA ETP 2026 puts global heat-pump manufacturing capacity at around 145 GW in 2024, led by China (%s%%), the United States (%s%%) and the European Union (20%%).", etv("ETP26-013"), etv("ETP26-012")),
       etv("ETP26-013"), "% of global manufacturing capacity (China)", "China; United States; European Union", "2024", "SRC-1021", ETP_LOC("ETP26-013"), ETP_DS(c("ETP26-012", "ETP26-013")),
       record = "ETP26-012; ETP26-013", exhibits = c("FIG-S01a", "FIG-S06"), status = "ai_extracted", caveats = "Heat pumps are an ETP comparator outside the 11 AIB technologies."),
  addx(sprintf("IEA ETP 2026 reports that China provides over %s%% of the global supply capacity of the solar PV supply chain and %s%% for batteries (value-weighted, Figure 6.1), and just under %s%% for heat pumps.", etv("ETP26-024"), etv("ETP26-025"), etv("ETP26-026")),
       etv("ETP26-024"), "% of global supply capacity, value-weighted (China)", "China", "2024", "SRC-1021", ETP_LOC(c("ETP26-024", "ETP26-026")), ETP_DS(c("ETP26-024", "ETP26-025", "ETP26-026")),
       record = "ETP26-024; ETP26-025; ETP26-026", status = "ai_extracted", caveats = "Value-weighted across supply-chain steps (IEA method); not a single-product share."),
  addx(sprintf("IEA ETP 2026 reports that China produced %s%% of the world's solar PV modules and %s%% of upstream wafers and polysilicon in 2024.", etv("ETP26-022"), etv("ETP26-023")),
       etv("ETP26-022"), "% of global production (China)", "China", "2024", "SRC-1021", ETP_LOC("ETP26-022"), ETP_DS(c("ETP26-022", "ETP26-023")),
       record = "ETP26-022; ETP26-023", status = "ai_extracted", caveats = "Production share (p.217), distinct from the capacity shares on p.272."))
for (i in which(!(s06$src %in% c("SRC-1021", "SRC-1022", "SRC-1026")))) { r <- s06[i, ]
  f_s06 <- c(f_s06, addf(sprintf("The three largest producers held %s of world %s (%s); the largest was %s (%s)%s.", hbs_pct(r$top3_share), tolower(r$item), r$period, r$top1, hbs_pct(r$top1_share),
                                 if (!is.na(r$china_share) && r$top1 != "China") paste0(" and China held ", hbs_pct(r$china_share)) else ""),
                         round(100 * r$top3_share, 1), "% of world total", "World", r$period, r$src, as.character(r$group),
                         stages_ds("major_supplier_shares_tbl"),
                         record = r$item, exhibits = "FIG-S06", headline = r$item %in% c("Graphite refining", "Rare Earths refining"),
                         caveats = "Countries not listed separately in the source sit in 'rest of world' and are excluded.")) }
spec <- hb_figure("FIG-S06", p, s06, title = "Global concentration of production and manufacturing capacity",
                  subtitle = "Share of world total held by the three largest producers, with China and the US marked; latest year per source",
                  question = "How concentrated is world production or manufacturing capacity at each node, and where do China and the US sit?",
                  units = "% of world total", period = "2023-2025", denominator = "World total of the same measure",
                  source_note = sprintf("Rhodium Group / MIT CEEPR, Clean Investment Monitor Global 2026 (Q4 2025 data), sheet mfg_ind_capacity, current operational capacity 2025 (file %s); BloombergNEF, Energy Transition Supply Chains 2025, Figures 1 and 3 (2024; workbook file %s); IEA Energy Technology Perspectives 2026 (CC BY 4.0) p.259 (heat pumps) and p.244 (production); IEA Critical Minerals Dataset (mining, refining); Energy Institute Statistical Review 2026; OECD-NEA/IAEA Red Book 2026. NEIS major_supplier_shares_tbl (stages 3c40c9d6, %s).", FD$gcim, FD$bnef, FD$major_supplier_shares_tbl),
                  caveats = c("GCIM 2025 rows: top three are individual economies; capacity with location 'Not specified' is in the world total only. GCIM licence: check terms before publication.",
                              "BNEF 2024 rows (nodes without a 2025 source): top three = China plus the next two of US, Europe, Japan and South Korea; BNEF's ROW is not one producer and is excluded. Europe is a region, which raises its rank against single countries. A US marker at 0% is a reported zero. BNEF subscription data: check redistribution before publication.",
                              sprintf("China, three sources: modules GCIM 2025 %s, BNEF 2024 79.9%%, IEA 2024 about 80%%; wafers %s, 96.0%%, about 95%%; battery cells %s, 82.3%%, about 85%% (FACT-1525, FACT-1526).",
                                      bpct(R1("Solar", "Modules")$china_share), bpct(R1("Solar", "Wafers")$china_share), bpct(R1("Batteries", "Cells")$china_share)),
                              "Heat pumps (ETP comparator outside the 11 AIB technologies): bar = sum of the three producers ETP 2026 names (China, US, EU). The two 'Production' rows are ETP 2026 production shares; their top three and US share are not stated (grey, n/a, not zero).",
                              "Rest-of-world rows are excluded from the top three. ETP 2024 capacity shares used before are in tables/ch01_etp2024_superseded.csv."),
                  verification_status = "ai_extracted", explanation = "Bars show the combined share of the three largest producers where the source states it (grey = not stated); markers show China (orange) and the US (navy).",
                  interpretation_risks = c("Production concentration is not trade concentration; ownership of foreign assets is not captured."),
                  chapter = "1", body_h = 7.8, fact_ids = Filter(function(id) grepl("FIG-S06", FACTS[[id]]$exhibit_ids), f_s06), src_ids = c("SRC-1026", "SRC-1022", "SRC-1021", "SRC-1003", "SRC-1004", "SRC-1005", "SRC-1019"), script = SCRIPT)
R$save(spec, "sectors")

# reserves table (USGS) for chapter 1 facts
rv <- unique(mss[mss$measure == "usgs_reserves" & !mss$is_aggregate, c("iso3", "mineral", "year", "value", "unit", "world_share")])
rv_us <- rv[rv$iso3 == "USA", ]
hb_write_csv(rv, file.path(P$tables, "ch01_usgs_reserves_by_country.csv"))
f_res <- addf(sprintf("USGS reports US reserves at end-2025 equal to %s of world reserves for %s.", "the following shares",
                      paste(sprintf("%s %s", rv_us$mineral, hbs_pct(rv_us$world_share)), collapse = "; ")),
              paste(round(100 * rv_us$world_share, 2), collapse = "; "), "% of world reserves", "United States", "end-2025", "SRC-1006", "Mineral Commodity Summaries 2026, World Mine Production and Reserves",
              stages_ds("major_supplier_shares_tbl"), caveats = "USGS reports US manganese reserves as zero (a reported value, not missing).")

# ------------------------------------------------------------------------------------------------------------
# FIG-S07: international production cost comparisons and industrial electricity prices
# ------------------------------------------------------------------------------------------------------------
cat("FIG-S07\n")
# Audit trail: ETP 2024 capacity shares and relative costs, superseded by ETP 2026 on 2026-12-15 (not plotted)
sup <- rbind(
  data.frame(measure = "Share of world manufacturing capacity", product = mid_long$product, region = mid_long$region, basis = mid_long$basis,
             value = round(100 * mid_long$value, 2), unit = "% of world manufacturing capacity", reference_year = ifelse(mid_long$basis == "Current", "2023", "announced pipeline"),
             former_use = "FIG-S01a US rows (FACT-1001..1008); FIG-S06 top-three rows (FACT-1098..1101); profiles FACT-2018/2042/2070/2137",
             staged_file = "stages data/raw/iea_cleantech_Midstream.csv", stringsAsFactors = FALSE),
  data.frame(measure = "Levelised cost of production relative to China", product = relc$Product, region = relc$Region, basis = "",
             value = round(relc$Value, 2), unit = "index, China = 100", reference_year = "2023", former_use = "FIG-S07a; US rows were FACT-1119..1126",
             staged_file = "stages data/raw/Relative_Costs_IEA.csv", stringsAsFactors = FALSE))
sup$source <- "IEA, Energy Technology Perspectives 2024 (https://www.iea.org/reports/energy-technology-perspectives-2024); formerly SRC-1001 (sectors) and SRC-2011 (profiles)"
sup$status <- "superseded by IEA Energy Technology Perspectives 2026 (SRC-1021) on 2026-12-15"
hb_write_csv(sup, file.path(P$tables, "ch01_etp2024_superseded.csv"))

# FIG-S07a: additional cost of manufacturing compared with China, IEA ETP 2026 Figure 7.19 (ranges read from the chart) plus US text estimates
PROD7 <- c(Polysilicon = "Solar: polysilicon", Nacelles = "Wind: nacelles", `Battery cells` = "Batteries: cells",
           Electrolysers = "Green hydrogen: electrolysers", `Heat pumps` = "Heat pumps (ETP comparator)")
cg <- etp[etp$etp_id %in% sprintf("ETP26-%03d", 58:67), c("etp_id", "technology", "product", "geography", "value_low", "value_high", "unit", "year", "page", "locator", "extraction")]
cg$prod <- PROD7[cg$product]; cg$y <- match(cg$prod, rev(PROD7))
cg$region <- paste0(cg$geography, " (range)"); cg$off <- ifelse(cg$geography == "Advanced economies", 0.17, -0.17)
cg$rlab <- sprintf("%+d to %+d%%", round(cg$value_low), round(cg$value_high))
M_US24 <- "US 2024, text estimate of production cost (cells: excl. tax credits)"
M_US25 <- "US cells 2025e, after IRA support (incl. 45X credit)"
us7 <- data.frame(etp_id = c("ETP26-046", "ETP26-047", "ETP26-049"), prod = PROD7[c("Polysilicon", "Battery cells", "Battery cells")],
                  value = c(etv("ETP26-046"), etv("ETP26-047"), etv("ETP26-049")), marker = c(M_US24, M_US24, M_US25),
                  lab = c("US +15%", "US +50%", "US ~+10%\n(2025e)"), stringsAsFactors = FALSE)
us7$y <- match(us7$prod, rev(PROD7)) + 0.17
us7$ly <- us7$y + 0.2; us7$lx <- us7$value; us7$hj <- 0.5; us7$vj <- 0
k25 <- us7$marker == M_US25; us7$ly[k25] <- us7$y[k25] - 0.34; us7$lx[k25] <- us7$value[k25] - 2; us7$hj[k25] <- 1; us7$vj[k25] <- 0.5
p <- ggplot() +
  geom_vline(xintercept = 0, colour = HB_INK[["muted"]], linewidth = 0.3, linetype = "22") +
  geom_rect(data = cg, aes(xmin = value_low, xmax = value_high, ymin = y + off - 0.12, ymax = y + off + 0.12, fill = region)) +
  geom_text(data = cg, aes(x = value_high, y = y + off, label = rlab), hjust = -0.1, size = TXT_S, family = FAM, colour = HB_INK[["secondary"]]) +
  geom_point(data = us7, aes(x = value, y = y, shape = marker), size = 2.4, colour = HB_NEIS[["navy"]]) +
  geom_text(data = us7, aes(x = lx, y = ly, label = lab, hjust = hj, vjust = vj), lineheight = 0.85, size = TXT_S, family = FAM, colour = HB_NEIS[["navy"]]) +
  annotate("text", x = 0, y = 0.42, label = "China = 0", size = TXT_S, family = FAM, colour = HB_INK[["muted"]], hjust = -0.08) +
  scale_fill_manual(values = c(`Advanced economies (range)` = HB_NEIS[["light_blue"]], `EMDEs (range)` = HB_NEIS[["light_grey"]]), name = NULL) +
  scale_shape_manual(values = stats::setNames(c(16, 18), c(M_US24, M_US25)), name = NULL) +
  scale_y_continuous(breaks = seq_along(PROD7), labels = rev(unname(PROD7)), expand = expansion(add = c(0.65, 0.6))) +
  scale_x_continuous(labels = function(x) paste0(ifelse(x > 0, "+", ""), x, "%"), breaks = seq(0, 300, 50), limits = c(-45, 320), expand = c(0, 0)) +
  labs(x = "Additional cost of manufacturing compared with China, 2024 (% above China's cost)", y = NULL) + thm("x") +
  theme(legend.position = "bottom", legend.box = "vertical", legend.spacing.y = unit(0.05, "lines")) +
  guides(fill = guide_legend(order = 1, nrow = 1), shape = guide_legend(order = 2, ncol = 1))
s07_tab <- rbind(data.frame(series = cg$region, product = cg$prod, value = NA_real_, value_low = cg$value_low, value_high = cg$value_high, year = cg$year,
                            measure = "Additional cost of manufacturing compared with China (range)", page = cg$page, locator = cg$locator, extraction = cg$extraction, etp_id = cg$etp_id),
                 data.frame(series = us7$marker, product = us7$prod, value = us7$value, value_low = NA_real_, value_high = NA_real_, year = c("2024", "2024", "2025e"),
                            measure = c("Levelised cost of production relative to China", "Levelised cost of production relative to China, excluding tax credits", "Production cost relative to China after IRA support"),
                            page = c(327, 340, 248), locator = c("Chapter 7 (Competitiveness)", "Chapter 7 (Batteries)", "Box 5.5"), extraction = "text", etp_id = us7$etp_id))
hb_write_csv(s07_tab, file.path(P$tables, "ch01_manufacturing_cost_vs_china_etp2026.csv"))
cgv <- function(prod, geo) cg[cg$product == prod & cg$geography == geo, ]
f_s07 <- c(
  addf(sprintf("IEA ETP 2026 estimates the levelised cost of producing polysilicon in the United States at around %s%% above China's in 2024.", etv("ETP26-046")),
       etv("ETP26-046"), "% above China (levelised cost of production)", "United States vs China", "2024", "SRC-1021", ETP_LOC("ETP26-046"), ETP_DS("ETP26-046"), record = "ETP26-046",
       exhibits = "FIG-S07a", status = "ai_extracted", headline = TRUE, caveats = "Measure: levelised cost of production (LCOP), a cost, not a price."),
  addf(sprintf("IEA ETP 2026 estimates the levelised cost of producing NMC battery cells at about %s%% above China's in the United States and the European Union, excluding tax credits, and around %s%% above in Korea (2024).", etv("ETP26-047"), etv("ETP26-048")),
       etv("ETP26-047"), "% above China (levelised cost of production, excluding tax credits)", "United States vs China", "2024", "SRC-1021", ETP_LOC("ETP26-047"), ETP_DS(c("ETP26-047", "ETP26-048")),
       record = "ETP26-047; ETP26-048", exhibits = "FIG-S07a", status = "ai_extracted", headline = TRUE, caveats = "Measure: LCOP excluding tax credits; the 45X credit is not deducted."),
  addf(sprintf("IEA ETP 2026 expects US battery cell production in 2025 to have been almost %s%% more expensive than Chinese production even after IRA support, because of rising costs of imported materials and components; the 45X credit provides up to USD %s/kWh for cells.", etv("ETP26-049"), etv("ETP26-050")),
       etv("ETP26-049"), "% above China (production cost after IRA support)", "United States vs China", "2025e", "SRC-1021", ETP_LOC(c("ETP26-049", "ETP26-050")), ETP_DS(c("ETP26-049", "ETP26-050")),
       record = "ETP26-049; ETP26-050", exhibits = "FIG-S07a", status = "ai_extracted", headline = TRUE,
       caveats = "Measure: production cost after IRA support (includes the 45X credit), an estimate for 2025; not comparable with the excluding-credit 2024 LCOP."),
  addf(sprintf("IEA ETP 2026 reports that the IRA lowers the US levelised cost of producing solar PV modules from around USD %s/W to USD %s/W (2025).", etv("ETP26-051"), etv("ETP26-052")),
       etv("ETP26-052"), "USD per W (levelised cost of production with IRA)", "United States", "2025", "SRC-1021", ETP_LOC("ETP26-051"), ETP_DS(c("ETP26-051", "ETP26-052")),
       record = "ETP26-051; ETP26-052", status = "ai_extracted", caveats = "Measure: LCOP without and with IRA support; a cost, not a price (module prices are in a separate fact)."),
  addf(sprintf("IEA ETP 2026 reports that China's electrolyser manufacturing costs are almost %s%% lower on average than in advanced economies (2024).", abs(etv("ETP26-057"))),
       etv("ETP26-057"), "% difference in manufacturing cost (China vs advanced-economy average)", "China vs advanced economies", "2024", "SRC-1021", ETP_LOC("ETP26-057"), ETP_DS("ETP26-057"),
       record = "ETP26-057", exhibits = "FIG-S07a", status = "ai_extracted", caveats = "Measure: manufacturing cost; advanced-economy average, not the United States alone."),
  addf(sprintf("In IEA ETP 2026 Figure 7.19 the additional cost of manufacturing battery cells in advanced economies compared with China ranges from about %+d%% to %+d%% (2024).", round(cgv("Battery cells", "Advanced economies")$value_low), round(cgv("Battery cells", "Advanced economies")$value_high)),
       sprintf("%s to %s", cgv("Battery cells", "Advanced economies")$value_low, cgv("Battery cells", "Advanced economies")$value_high), "% above China (additional cost of manufacturing, range)",
       "Advanced economies vs China", "2024", "SRC-1021", "p. 327, Figure 7.19", ETP_DS("ETP26-060"), record = "ETP26-060", exhibits = "FIG-S07a", status = "ai_extracted",
       caveats = paste("Measure: additional cost of manufacturing (IEA).", ETP_CHART, "Regional range, not a US value.")),
  addf(sprintf("In IEA ETP 2026 Figure 7.19 the additional cost of manufacturing heat pumps in advanced economies compared with China ranges from about %+d%% to %+d%% (2024).", round(cgv("Heat pumps", "Advanced economies")$value_low), round(cgv("Heat pumps", "Advanced economies")$value_high)),
       sprintf("%s to %s", cgv("Heat pumps", "Advanced economies")$value_low, cgv("Heat pumps", "Advanced economies")$value_high), "% above China (additional cost of manufacturing, range)",
       "Advanced economies vs China", "2024", "SRC-1021", "p. 327, Figure 7.19", ETP_DS("ETP26-061"), record = "ETP26-061", exhibits = "FIG-S07a", status = "ai_extracted",
       caveats = paste("Measure: additional cost of manufacturing (IEA).", ETP_CHART, "Heat pumps are an ETP comparator outside the 11 AIB technologies.")),
  addf(sprintf("IEA ETP 2026 (citing BNEF) reports that wind turbines cost on average around USD %s million per MW in Europe and the United States in 2025, against USD %s million per MW (about 75%% less) in China.", formatC(etv("ETP26-055"), format = "f", digits = 1), formatC(etv("ETP26-056"), format = "f", digits = 2)),
       etv("ETP26-055"), "USD million per MW (turbine price)", "United States and Europe vs China", "2025", "SRC-1021", ETP_LOC("ETP26-055"), ETP_DS(c("ETP26-055", "ETP26-056")),
       record = "ETP26-055; ETP26-056", status = "ai_extracted", caveats = "Measure: turbine price (BNEF 2025c, via IEA), not a production cost; not plotted in FIG-S07a."))
f_s07 <- c(f_s07,
  addx(sprintf("IEA ETP 2026 reports solar PV module prices of close to USD %s/W in the United States in 2025, against USD %s/W for Chinese modules (the global benchmark), which are estimated to sell at a small loss.", formatC(etv("ETP26-053"), format = "f", digits = 2), formatC(etv("ETP26-054"), format = "f", digits = 2)),
       etv("ETP26-053"), "USD per W (module price)", "United States vs China", "2025", "SRC-1021", ETP_LOC("ETP26-053"), ETP_DS(c("ETP26-053", "ETP26-054")),
       record = "ETP26-053; ETP26-054", status = "ai_extracted", caveats = "Measure: module price, not production cost; not plotted in FIG-S07a. India: around USD 0.15/W."))
spec <- hb_figure("FIG-S07a", p, s07_tab, title = "Additional cost of manufacturing compared with China, 2024 (IEA ETP 2026 Figure 7.19)",
                  subtitle = "Range across economies in each group; navy markers are US estimates stated in the IEA text",
                  question = "How much more does it cost to manufacture key clean-technology products in advanced economies, emerging economies and the US than in China?",
                  units = "% above China's cost of manufacturing (China = 0)", period = "2024 (US battery cells after IRA support: 2025e)",
                  denominator = "China's cost of manufacturing the same product",
                  source_note = "IEA, Energy Technology Perspectives 2026 (CC BY 4.0), Figure 7.19 (p.327): ranges read from the chart, approximate (about \u00b15 pp), transcribed as ETP26-058..067 in data/reference/handbook/iea_etp_2026_extract.csv. US markers from the report text: polysilicon p.327 (ETP26-046), NMC cells excluding tax credits p.340 (ETP26-047), cells after IRA support Box 5.5 p.248 (ETP26-049).",
                  caveats = c("Bars were read from Figure 7.19, approximate (about \u00b15 pp); the figure has no data labels. Replace with IEA data files before publication.",
                              "US markers are levelised cost of production estimates stated in the text; the 2024 battery-cell marker excludes tax credits, the 2025e marker (diamond) is after IRA support and includes the 45X credit. Do not compare the two as a trend.",
                              "Costs only: module and turbine prices are reported as separate facts, not plotted.",
                              "Heat pumps are an ETP comparator outside the 11 AIB technologies. The ETP 2024 index (China = 100) used before is in tables/ch01_etp2024_superseded.csv."),
                  verification_status = "ai_extracted", explanation = "Each bar is the IEA range of the additional cost of manufacturing a product compared with China across advanced economies (blue) or emerging market and developing economies (grey); navy markers are US point estimates from the report text.",
                  interpretation_risks = c("Costs are modelled by IEA and exclude tariffs; they are not prices.", "Regional ranges span several economies; the US can sit anywhere in the advanced-economy range."),
                  chapter = "1", body_h = 3.6, fact_ids = Filter(function(id) grepl("FIG-S07a", FACTS[[id]]$exhibit_ids), f_s07), src_ids = c("SRC-1021"), script = SCRIPT)
R$save(spec, "sectors")

pe <- prices[prices$what == "electricity" & prices$iso %in% c("USA", "EU", "JPN", "KOR") & prices$year >= 2010, c("iso", "year", "usd_mwh", "real_usd2024_mwh", "tax", "concept")]
pe$name <- iso_name(pe$iso); pe$name[pe$iso == "JPN"] <- "Japan (fiscal year)"
p <- ggplot(pe, aes(year, usd_mwh, colour = name)) + geom_line(linewidth = 0.7) + geom_point(size = 0.9) +
  scale_colour_manual(values = c(US = HB_NEIS[["blue"]], `European Union` = HB_NEIS[["navy"]], `Japan (fiscal year)` = HB_NEIS[["rose"]], Korea = HB_NEIS[["green"]])) +
  labs(x = NULL, y = "US$ per MWh (nominal, market exchange rates)") + thm("y")
hb_write_csv(pe, file.path(P$tables, "ch04_industrial_electricity_prices.csv"))
pv <- function(i, y) pe$usd_mwh[pe$iso == i & pe$year == y]
yr_c <- 2024
f_s07b <- c(addf(sprintf("In %d US industrial electricity cost US$%.0f/MWh, against US$%.0f in the EU (band ID, excl. VAT), US$%.0f in Japan (fiscal year) and US$%.0f in Korea, at market exchange rates.",
                         yr_c, pv("USA", yr_c), pv("EU", yr_c), pv("JPN", yr_c), pv("KOR", yr_c)),
                 round(pv("USA", yr_c), 1), "USD/MWh (nominal)", "United States; EU; Japan; Korea", as.character(yr_c), "SRC-1013", "EIA EPA Table 2.4 industrial; Eurostat nrg_pc_205 band ID; METI; KEPCO",
                 sprintf("NEIS 2026 Year in Review prices_annual.csv (file %s)", FD$yir_prices), exhibits = c("FIG-S07b"), headline = TRUE, chapter = "4",
                 caveats = "Tax treatment differs: US as billed (average revenue), EU excl. VAT and recoverable taxes, Japan incl. renewable surcharge excl. consumption tax, Korea excl. VAT and fund levy."),
            addf(sprintf("The US industrial electricity price was US$%.1f/MWh in 2025 (EIA average industrial revenue), against US$%.1f in 2021.", pv("USA", 2025), pv("USA", 2021)),
                 round(pv("USA", 2025), 1), "USD/MWh (nominal)", "United States", "2021, 2025", "SRC-1013", "EIA Electric Power Annual Table 2.4, industrial", "NEIS 2026 Year in Review prices_annual.csv", exhibits = "FIG-S07b", chapter = "4"))
spec <- hb_figure("FIG-S07b", p, pe, title = "Industrial electricity prices: US, EU, Japan and Korea",
                  subtitle = "Average industrial price, nominal US$ per MWh at market exchange rates", question = "How do US industrial electricity prices compare with other large industrial economies over time?",
                  units = "USD per MWh, nominal", period = paste0("2010-", max(pe$year)), denominator = "",
                  source_note = sprintf("EIA Electric Power Annual Table 2.4; Eurostat nrg_pc_205 (band ID); METI (Japan); KPX EPSIS / KEPCO (Korea). NEIS 2026 Year in Review prices_annual.csv (file %s).", FD$yir_prices),
                  caveats = c("Tax treatment and consumer bands differ by source (see table).", "Japan is on fiscal years; China and India have no comparable official industrial price series in the dataset."),
                  verification_status = "repository_computed", explanation = "Industrial electricity price series converted to US dollars at market exchange rates.",
                  interpretation_risks = c("Exchange-rate movements drive part of the gap; real local-currency trends differ (see table, real_usd2024_mwh)."),
                  chapter = "1", body_h = 2.9, fact_ids = f_s07b, src_ids = c("SRC-1013", "SRC-1014", "SRC-1015", "SRC-1016", "SRC-1020"), script = SCRIPT)
R$save(spec, "sectors")

# ------------------------------------------------------------------------------------------------------------
# FIG-S09: shared upstream dependencies (documented in the NEIS basket; IEA mineral demand links)
# ------------------------------------------------------------------------------------------------------------
cat("FIG-S09\n")
techs9 <- c(EI_TECH, "Semiconductors")
sh_all <- hbs_shared_codes(ab, techs9)
sh <- sh_all[sh_all$n_tech > 1, ]
sh <- merge(sh, us_trade, by = "hs6", all.x = TRUE); sh <- sh[order(-sh$n_tech, -sh$imports), ]
sh$basis <- "documented in the NEIS basket"
sh$caveat <- ifelse(sh$hs6 == "281290", "HS 2812.90 covers non-metal halides; mostly NF3 (semiconductor/display etching), not SF6; basket files it under cabling/grid refining.", "")
desc <- unique(ctu[, c("cmd_code", "cmd_desc")]); names(desc) <- c("hs6", "description")
sh <- merge(sh, desc, by = "hs6", all.x = TRUE); sh <- sh[order(-sh$n_tech, -sh$imports), ]
hb_write_csv(sh[, c("hs6", "description", "techs", "n_tech", "stage", "sub_sector", "imports", "exports", "basis", "caveat")], file.path(P$tables, "ch04_shared_hs6_codes.csv"))
pm <- hbs_pair_matrix(ab, techs9)
hb_write_csv(pm, file.path(P$tables, "ch04_tech_pair_shared_codes.csv"))
lab9 <- c(HB_TECH_SHORT, Semiconductors = "Semis")
pm$a <- factor(lab9[pm$tech_a], levels = lab9[techs9]); pm$b <- factor(lab9[pm$tech_b], levels = rev(lab9[techs9])); pm$diag <- pm$tech_a == pm$tech_b
p <- ggplot(pm, aes(a, b)) + geom_tile(aes(fill = ifelse(diag, NA, n_codes)), colour = "white", linewidth = 0.6) +
  geom_text(aes(label = ifelse(diag, paste0(n_codes, "\ncodes"), n_codes), colour = !diag & n_codes > 12), size = TXT, family = FAM, lineheight = 0.85) +
  scale_fill_gradientn(colours = HB_SEQ[1:4], na.value = HB_INK[["faint"]], name = "HS6 codes listed under both technologies") +
  scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = HB_INK[["primary"]]), guide = "none") +
  scale_x_discrete(position = "top") + labs(x = NULL, y = NULL) + thm("none") + theme(legend.position = "bottom", legend.key.width = unit(2, "lines"), legend.title = element_text(size = rel(0.85)))
sh_imp <- hbs_dedup_trade(us_trade, sh$hs6[sh$techs != "Semiconductors"])
sh_ei <- unique(sh_all$hs6[sh_all$n_tech > 1 & grepl(paste(EI_TECH, collapse = "|"), sh_all$techs) & lengths(lapply(strsplit(sh_all$techs, "; "), intersect, EI_TECH)) > 1])
sh_ei_imp <- hbs_dedup_trade(us_trade, sh_ei)
top_sh <- head(sh[order(-sh$imports), ], 5)
f_s09 <- c(addf(sprintf("Of %d distinct active HS6 codes in the NEIS basket for solar, wind, batteries, EVs, grid, nuclear and semiconductors, %d are listed under two or more of these technologies (%d under three or more).",
                        length(unique(sh_all$hs6)), nrow(sh), sum(sh$n_tech >= 3)),
                nrow(sh), "HS6 codes", "Basket (global)", "basket at a8074fc2", "SRC-1017", "energy_hs6_master.csv active rows", "NEIS energy HS6 basket", exhibits = "FIG-S09a", chapter = "4", headline = TRUE,
                caveats = "Documented in the NEIS basket: a code listed under several technologies. It shows a shared product classification, not measured physical flows."),
           addf(sprintf("US imports of the %d codes shared by at least two electro-industrial technologies were US$%s in %s, %s of distinct-code electro-industrial basket imports.",
                        length(sh_ei), hb_fmt(sh_ei_imp[["imports"]]), trade_year, hbs_pct(sh_ei_imp[["imports"]] / dd[["imports"]])),
                round(sh_ei_imp[["imports"]] / 1e9, 2), "USD billion", "United States", trade_year, "SRC-1007", "US imports from World of shared codes, each counted once",
                "NEIS stages raw comtrade_energy_trade.csv + energy HS6 basket", exhibits = "FIG-S09a", chapter = "4"))
for (i in seq_len(nrow(top_sh))) f_s09 <- c(f_s09, addf(sprintf("HS %s (%s) is listed under %s in the NEIS basket; US imports were US$%s in %s.", top_sh$hs6[i], substr(top_sh$description[i], 1, 80), top_sh$techs[i], hb_fmt(top_sh$imports[i]), trade_year),
                                                        round(top_sh$imports[i] / 1e9, 2), "USD billion", "United States", trade_year, "SRC-1007", paste("HS", top_sh$hs6[i]), "NEIS energy HS6 basket + Comtrade",
                                                        record = top_sh$hs6[i], exhibits = "FIG-S09a", chapter = "4", caveats = "Broad heading; energy uses are a subset."))
spec <- hb_figure("FIG-S09a", p, pm, title = "Shared product inputs across technologies in the NEIS HS6 basket",
                  subtitle = "Number of HS6 codes listed under both technologies (diagonal: codes per technology); all stages",
                  question = "Which technologies share traded products (HS6 codes) in the NEIS basket, and how many?",
                  units = "count of distinct HS6 codes", period = "basket at origin/main a8074fc2", denominator = "",
                  source_note = "NEIS energy HS6 basket, data/reference/energy_hs6_master.csv (active rows: excluded = FALSE, legacy_hs = FALSE).",
                  caveats = c("Documented shared dependencies: a code listed under two technologies. It does not measure physical input flows (inferred relationships are not shown).",
                              "HS 2812.90 is filed under solar, wind and grid refining but is mostly NF3, not SF6."),
                  verification_status = "repository_computed", explanation = "Off-diagonal cells count codes that appear in both technologies' baskets; batteries and EVs share mineral and cell codes; solar and semiconductors share polysilicon/wafer codes.",
                  interpretation_risks = c("A shared code can reflect a broad heading rather than a shared physical input."),
                  chapter = "4", body_h = 3.6, fact_ids = f_s09, src_ids = c("SRC-1017", "SRC-1007"), script = SCRIPT)
R$save(spec, "sectors")

mt <- unique(mss[!is.na(mss$mineral) & !is.na(mss$mineral_demand_share), c("tech", "mineral", "mineral_demand_share")])
hb_write_csv(transform(mt, basis = "NEIS mapping of IEA Critical Minerals Dataset clean-technology demand (shares across listed technologies)"), file.path(P$tables, "ch04_mineral_tech_links.csv"))
techs_m <- intersect(HB_TECH_ORDER, unique(mt$tech))
gm <- expand.grid(tech = techs_m, mineral = sort(unique(mt$mineral)), stringsAsFactors = FALSE); gm <- merge(gm, mt, all.x = TRUE)
gm$t <- factor(HB_TECH_SHORT[gm$tech], levels = HB_TECH_SHORT[techs_m]); gm$m <- factor(gm$mineral, levels = rev(sort(unique(mt$mineral))))
p <- ggplot(gm, aes(t, m)) + geom_tile(aes(fill = mineral_demand_share), colour = "white", linewidth = 0.6) +
  geom_text(aes(label = ifelse(is.na(mineral_demand_share), "", hbs_pct(mineral_demand_share, 0)), colour = !is.na(mineral_demand_share) & mineral_demand_share > 0.45), size = TXT, family = FAM) +
  scale_fill_gradientn(colours = HB_SEQ[1:4], na.value = HB_INK[["faint"]], labels = function(x) paste0(round(100 * x), "%"), name = "Share of the mineral's clean-technology demand") +
  scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = HB_INK[["primary"]]), guide = "none") + scale_x_discrete(position = "top") +
  labs(x = NULL, y = NULL) + thm("none") + theme(legend.position = "bottom", legend.key.width = unit(2, "lines"), legend.title = element_text(size = rel(0.85)))
multi <- names(which(table(mt$mineral) > 1))
f_s09b <- c(addf(sprintf("In the NEIS mineral-demand mapping, %d of %d minerals serve more than one technology: %s.", length(multi), length(unique(mt$mineral)),
                         paste(sapply(multi, function(m) paste0(m, " (", paste(HB_TECH_SHORT[mt$tech[mt$mineral == m]], collapse = ", "), ")")), collapse = "; ")),
                 length(multi), "minerals", "World", "IEA CMD base case", "SRC-1003", "clean-technology demand by technology", stages_ds("major_supplier_shares_tbl"),
                 exhibits = "FIG-S09b", chapter = "4", caveats = "Shares sum to 1 across the listed technologies only; non-energy demand is excluded."),
             addf(sprintf("Copper demand in the mapping splits %s.", paste(sprintf("%s %s", HB_TECH_SHORT[mt$tech[mt$mineral == "Copper"]], hbs_pct(mt$mineral_demand_share[mt$mineral == "Copper"], 0)), collapse = ", ")),
                  round(100 * mt$mineral_demand_share[mt$mineral == "Copper" & mt$tech == "Electric Grid"], 1), "% of copper clean-tech demand (grid)", "World", "IEA CMD base case", "SRC-1003", "copper demand by technology",
                  stages_ds("major_supplier_shares_tbl"), exhibits = "FIG-S09b", chapter = "4"))
spec <- hb_figure("FIG-S09b", p, gm, title = "Critical minerals shared across technologies",
                  subtitle = "Share of each mineral's clean-technology demand by technology (blank = no link recorded)",
                  question = "Which critical minerals are inputs to more than one electro-industrial technology?",
                  units = "% of the mineral's demand across the listed technologies", period = "IEA Critical Minerals Dataset base case (year as in stages table)", denominator = "Total demand for the mineral across the listed technologies",
                  source_note = sprintf("IEA Critical Minerals Dataset (CC BY 4.0) as mapped by NEIS in major_supplier_shares_tbl (field mineral_demand_share; stages 3c40c9d6, %s).", FD$major_supplier_shares_tbl),
                  caveats = c("Documented link via the IEA demand data; the split is NEIS's mapping and has not been checked against the IEA workbook (manganese 63% wind looks high).",
                              "Batteries = stationary storage; EV batteries sit under EVs."),
                  verification_status = "repository_computed", explanation = "Each column shows how a mineral's clean-technology demand divides across technologies.",
                  interpretation_risks = c("Shares are within clean technologies; they say nothing about total mineral demand."),
                  chapter = "4", body_h = 3.2, width = 6.5, fact_ids = f_s09b, src_ids = c("SRC-1003", "SRC-1019"), script = SCRIPT)
R$save(spec, "sectors")
DISC <- c(DISC, sprintf("Mineral demand mapping (major_supplier_shares_tbl): manganese is assigned %s to wind and %s to EVs; IEA demand data put most clean-tech manganese demand in batteries. Check the mapping before use.",
                        hbs_pct(mt$mineral_demand_share[mt$mineral == "Manganese" & mt$tech == "Wind"], 0), hbs_pct(mt$mineral_demand_share[mt$mineral == "Manganese" & mt$tech == "Electric Vehicles"], 0)))

# Power electronics and semiconductors (chapter 4): semiconductor basket + static converters
se <- s05[s05$tech == "Semiconductors", c("tech", "supply_chain", "imports_usd", "exports", "top_supplier_iso3", "top_supplier_share", "china_share", "trade_year", "t12m_imports_usd", "t12m_top_supplier_iso3", "t12m_top_supplier_share")]
pe_codes <- c("850440", "854231", "854239", "854141", "854143", "850450")
pe_tab <- merge(data.frame(hs6 = pe_codes), merge(us_trade, desc, by = "hs6", all.x = TRUE), all.x = TRUE)
pe_tab$basket_techs <- sapply(pe_tab$hs6, function(h) paste(sort(unique(ab$tech[ab$hs6 == h])), collapse = "; "))
hb_write_csv(se, file.path(P$tables, "ch04_semiconductor_basket_trade.csv")); hb_write_csv(pe_tab, file.path(P$tables, "ch04_power_electronics_codes_trade.csv"))
f_pe <- c()
for (i in seq_len(nrow(se))) f_pe <- c(f_pe, addf(sprintf("In %s, US imports of the NEIS semiconductor %s basket were US$%s (exports US$%s); the largest supplier was %s (%s), and China supplied %s.", se$trade_year[i],
                                                         tolower(HB_STAGE_LABEL[se$supply_chain[i]]), hb_fmt(se$imports_usd[i]), hb_fmt(se$exports[i]), iso_name(se$top_supplier_iso3[i]), hbs_pct(se$top_supplier_share[i]), hbs_pct(se$china_share[i])),
                                                 round(se$imports_usd[i] / 1e9, 2), "USD billion", "United States", as.character(se$trade_year[i]), "SRC-1007", paste("Semiconductors", se$supply_chain[i]),
                                                 stages_ds("import_exposure_tbl"), exhibits = "", chapter = "4", caveats = "NEIS enabling basket (wafers, polysilicon, chips, equipment); not one of the 11 technologies."))
for (i in which(!is.na(pe_tab$imports))) f_pe <- c(f_pe, addf(sprintf("US imports of HS %s (%s) were US$%s in %s and exports US$%s; the NEIS basket lists it under %s.", pe_tab$hs6[i], substr(pe_tab$description[i], 1, 70), hb_fmt(pe_tab$imports[i]), trade_year,
                                                                     hb_fmt(pe_tab$exports[i]), ifelse(nzchar(pe_tab$basket_techs[i]), pe_tab$basket_techs[i], "no technology")),
                                                             round(pe_tab$imports[i] / 1e9, 2), "USD billion", "United States", trade_year, "SRC-1007", paste("HS", pe_tab$hs6[i]), "NEIS stages raw comtrade_energy_trade.csv",
                                                             record = pe_tab$hs6[i], chapter = "4", caveats = "General-purpose power electronics heading; energy uses are one of several."))

# ------------------------------------------------------------------------------------------------------------
# FIG-S10: geography of manufacturing activity (CIM investment by state; AIZ module facilities)
# ------------------------------------------------------------------------------------------------------------
cat("FIG-S10\n")
cs <- stats::aggregate(Estimated_Actual_Quarterly_Expenditure ~ State + Technology, cm, sum); names(cs)[3] <- "usd_m"
st_tot <- sort(tapply(cs$usd_m, cs$State, sum), decreasing = TRUE)
hb_write_csv(cs, file.path(P$tables, "ch04_cim_manufacturing_investment_by_state.csv"))
top_st <- names(st_tot)[1:15]
cs15 <- cs[cs$State %in% top_st, ]; cs15$State <- factor(cs15$State, levels = rev(top_st)); cs15$Technology <- factor(cs15$Technology, levels = names(tech_cim))
p <- ggplot(cs15, aes(usd_m / 1000, State, fill = Technology)) + geom_col(width = 0.7) + scale_fill_manual(values = tech_cim) +
  labs(x = sprintf("US$ billion (2024 dollars), %s to %s", q_first, q_last), y = NULL) + thm("x") + guides(fill = guide_legend(nrow = 2))
top5_share <- sum(st_tot[1:5]) / sum(st_tot)
f_s10 <- c(addf(sprintf("Five states accounted for %s of estimated actual clean-technology manufacturing investment from %s to %s: %s.", hbs_pct(top5_share), q_first, q_last,
                        paste(sprintf("%s (US$%s)", names(st_tot)[1:5], hb_fmt(st_tot[1:5] * 1e6)), collapse = ", ")),
                round(100 * top5_share, 1), "% of US total", "United States (states)", paste(q_first, q_last, sep = " to "), "SRC-1010", "quarterly_actual_investment.csv by State, Segment = Manufacturing",
                "Clean Investment Monitor 2026_Q2", exhibits = "FIG-S10a", chapter = "4", headline = TRUE),
           addf(sprintf("%d states and DC recorded some estimated clean-technology manufacturing investment in the CIM series; the top 15 states held %s of the total.", sum(st_tot > 0) - ("DC" %in% names(st_tot[st_tot > 0])), hbs_pct(sum(st_tot[1:15]) / sum(st_tot))),
                round(100 * sum(st_tot[1:15]) / sum(st_tot), 1), "% of US total (top 15 states)", "United States (states)", paste(q_first, q_last, sep = " to "), "SRC-1010", "State field", "Clean Investment Monitor 2026_Q2",
                exhibits = "FIG-S10a", chapter = "4"))
spec <- hb_figure("FIG-S10a", p, cs, title = "Where US clean-technology manufacturing investment has gone, by state",
                  subtitle = sprintf("Estimated actual manufacturing investment, top 15 states, %s to %s", q_first, q_last),
                  question = "How is US clean-technology manufacturing investment distributed across states and technologies?",
                  units = "USD billion, 2024 dollars", period = paste(q_first, q_last, sep = " to "), denominator = "",
                  source_note = sprintf("Rhodium Group and MIT CEEPR, Clean Investment Monitor 2026_Q2 (CC BY 4.0), quarterly_actual_investment.csv by state (file %s). The same facility data feed the NEIS AIZ sub-national module.", FD$cim),
                  caveats = c("Estimated actual expenditure, cumulative over the period; grid equipment and nuclear components are outside CIM's manufacturing scope."),
                  verification_status = "repository_computed", explanation = "Cumulative manufacturing investment by state, split by technology.",
                  interpretation_risks = c("A few very large plants dominate several states' totals."),
                  chapter = "4", body_h = 3.6, fact_ids = f_s10, src_ids = c("SRC-1010"), script = SCRIPT)
R$save(spec, "sectors")

pl <- plants[plants$stage %in% c("refining", "components", "assembly") & plants$module_tech %in% c("batteries", "solar"), ]
pl$state <- ifelse(is.na(pl$candidate_id) | !nzchar(pl$candidate_id), NA_character_, substr(pl$candidate_id, 1, 2))
n_unassigned <- sum(is.na(pl$state))
pls <- stats::aggregate(point_id ~ state + module_tech + status_group, pl[!is.na(pl$state), ], length); names(pls)[4] <- "facilities"
hb_write_csv(pls, file.path(P$tables, "ch04_aiz_manufacturing_facilities_by_state.csv"))
stp <- sort(tapply(pls$facilities, pls$state, sum), decreasing = TRUE); top_p <- names(stp)[1:15]
pls15 <- pls[pls$state %in% top_p, ]; pls15$state <- factor(pls15$state, levels = rev(top_p))
pls15$grp <- factor(paste(tools::toTitleCase(pls15$module_tech), pls15$status_group), levels = c("Batteries operating", "Batteries pipeline", "Solar operating", "Solar pipeline"))
p <- ggplot(pls15, aes(facilities, state, fill = grp)) + geom_col(width = 0.7) +
  scale_fill_manual(values = c(`Batteries operating` = HB_TECH_COL[["Batteries"]], `Batteries pipeline` = "#c7b8dd", `Solar operating` = HB_TECH_COL[["Solar"]], `Solar pipeline` = "#e6cf8f")) +
  labs(x = "Number of facilities (refining, component and assembly stages)", y = NULL) + thm("x") + guides(fill = guide_legend(nrow = 1))
f_s10b <- c(addf(sprintf("The AIZ module's facility layer lists %d battery and %d solar manufacturing facilities (refining, components, assembly; operating or pipeline) located in candidate geographies; %s holds the most (%d), followed by %s (%d) and %s (%d).",
                         sum(pls$facilities[pls$module_tech == "batteries"]), sum(pls$facilities[pls$module_tech == "solar"]), names(stp)[1], stp[1], names(stp)[2], stp[2], names(stp)[3], stp[3]),
                 sum(pls$facilities), "facilities", "United States (states)", "AIZ module build 2026-12", "SRC-1018", "subnational/outputs/sector_fit/<tech>_plants.csv", "NEIS AIZ sub-national module (CIM facility points)",
                 exhibits = "FIG-S10b", chapter = "4", caveats = sprintf("%d facilities outside any candidate geography have no state in the layer and are excluded; pipeline = under construction or announced.", n_unassigned)))
spec <- hb_figure("FIG-S10b", p, pls, title = "Battery and solar manufacturing facilities by state",
                  subtitle = "Operating and pipeline facilities at refining, component and assembly stages, top 15 states",
                  question = "In which states are battery and solar manufacturing facilities located?",
                  units = "count of facilities", period = "facility status as of CIM 2026_Q2", denominator = "",
                  source_note = "NEIS AIZ sub-national module (US pilot), sector-fit facility layer subnational/outputs/sector_fit/*_plants.csv, built from Clean Investment Monitor facility records (CC BY 4.0). Fit scores and tiers are not used.",
                  caveats = c(sprintf("Facilities outside the module's candidate geographies (%d of %d) carry no state and are excluded.", n_unassigned, nrow(pl)), "Counts ignore plant size."),
                  verification_status = "repository_computed", explanation = "Counts of manufacturing facilities by state and status for batteries and solar.",
                  interpretation_risks = c("Facility counts are not capacity; one gigafactory counts the same as a small component plant."),
                  status = if (n_unassigned > 0) "partial" else "available", chapter = "4", body_h = 3.4, fact_ids = f_s10b, src_ids = c("SRC-1018", "SRC-1010"), script = SCRIPT)
R$save(spec, "sectors")

# ------------------------------------------------------------------------------------------------------------
# FIG-S12: selected Evidence Base findings (learning, spillovers, resilience), side by side, no pooling
# ------------------------------------------------------------------------------------------------------------
cat("FIG-S12\n")
eb_dir <- file.path(root, "data", "evidence_base", "studies")
eb_sel <- data.frame(fid = c("goldberg2024industrial-f1", "goldberg2024industrial-f2", "barwick2025drive-f1", "barwick2025drive-f2", "helveston2022quantifying-f4", "qiu2012price-f1", "qiu2012price-f3",
                             "kavlak2018evaluating-f2", "eashgates2020sources-f1", "berthelemy2015nuclear-f1", "escobarrangel2015revisiting-f3", "barwick2025industrial-f6", "lane2025manufacturing-f4",
                             "bloom2013identifying-f1", "greenstone2010identifying-f2", "branstetter2002research-f3", "barwick2025drive-f4", "gerarden2023demanding-f3",
                             "barrot2016input-f1", "barrot2016input-f2", "carvalho2021supply-f1", "carvalho2021supply-f4", "boehm2019input-f2", "lafrognejoussier2022supply-f1",
                             "lafrognejoussier2022supply-f2", "bonadio2021global-f1", "bonadio2021global-f4"),
                     theme = c(rep("learning_by_doing", 13), rep("knowledge_spillovers", 5), rep("supply_chain_resilience", 9)), stringsAsFactors = FALSE)
type_map <- c(causal_quasi_experimental = "causal", causal_structural = "structural_model", modelled = "structural_model", associational = "descriptive", descriptive = "descriptive",
              qualitative_mechanism = "historical_case", synthesis = "review")
cite <- function(s) {
  au <- unlist(s[["authors"]]); au_s <- if (length(au) > 3) paste0(sub(",.*", "", au[1]), " et al.") else paste(sub(",.*", "", au), collapse = ", ")
  list(short = paste0(au_s, " (", s[["year"]], ")"),
       full = paste0(paste(au, collapse = "; "), " (", s[["year"]], "). ", s[["title"]], ". ", s[["journal_or_publisher"]] %||% "", if (nzchar(s[["doi"]] %||% "")) paste0(". doi:", s[["doi"]]) else ""))
}
EV <- list(); ebrows <- list(); NE <- 999; NS <- 1100; src_of <- list()
for (k in seq_len(nrow(eb_sel))) {
  fid <- eb_sel$fid[k]; sid <- sub("-f[0-9]+$", "", fid)
  y <- yaml::read_yaml(file.path(eb_dir, paste0(sid, ".yml")), handlers = list(int = as.numeric)); s <- y[["study"]]
  fd_ <- Filter(function(z) identical(z[["finding_id"]], fid), y[["findings"]])[[1]]
  pc <- Filter(function(z) identical(z[["policy_case_id"]], fd_[["policy_case_id"]]), y[["policy_cases"]])
  ee <- Filter(function(z) identical(z[["finding_id"]], fid), y[["effect_estimates"]])
  ci <- cite(s)
  if (is.null(src_of[[sid]])) {
    NS <- NS + 1; src_of[[sid]] <- sprintf("SRC-%04d", NS)
    add_src(src_of[[sid]], "study", paste(unlist(s[["authors"]]), collapse = "; "), s[["year"]], s[["title"]], s[["journal_or_publisher"]] %||% "",
            if (nzchar(s[["doi"]] %||% "")) paste0("https://doi.org/", s[["doi"]]) else (s[["url"]] %||% ""), "See finding source locations in the evidence fragment.",
            "", sid, "NEIS Industrial Policy Evidence Base", notes = paste0("Evidence Base study_id: ", sid, "; review_status: ", s[["review_status"]] %||% ""))
  }
  est_txt <- if (length(ee)) paste(sapply(ee, function(z) paste0(z[["estimate"]], " ", z[["unit"]], " (", z[["outcome_measure"]] %||% "", if (!is.null(z[["standard_error"]])) paste0("; SE ", z[["standard_error"]]) else "", "; ", z[["source_location"]] %||% "", ")")), collapse = " | ") else "No estimate extracted"
  NE <- NE + 1; eid <- sprintf("EVID-%04d", NE)
  EV[[eid]] <- hb_rows(HB_EVID_COLS, evid_id = eid, chapter = "4", theme = eb_sel$theme[k], eb_study_id = sid, eb_finding_id = fid, citation = ci$full,
                       research_question = fd_[["research_question"]] %||% "", intervention = if (length(pc)) pc[[1]][["program"]] %||% "" else "",
                       country = paste(unlist(s[["countries"]]), collapse = ";"), sector = paste(unlist(s[["technologies"]]), collapse = ";"), period = s[["study_period"]] %||% "",
                       method = paste(unlist(s[["research_designs"]]), collapse = ";"), evidence_type = type_map[[fd_[["causal_designation"]] %||% "descriptive"]] %||% "other",
                       finding = fd_[["principal_result"]] %||% "", effect_estimate = est_txt, outcome = fd_[["outcome_id"]] %||% "", limitations = fd_[["limitations"]] %||% "",
                       contradictory = "", location = fd_[["source_location"]] %||% "", source_id = src_of[[sid]],
                       verification_status = if (identical(fd_[["verification_status"]], "source_checked")) "ai_source_checked" else "ai_extracted")
  ebrows[[k]] <- data.frame(evid_id = eid, theme = eb_sel$theme[k], fid = fid, study = ci$short, design = s[["primary_design"]] %||% "", causal = fd_[["causal_designation"]] %||% "",
                            techs = paste(unlist(s[["technologies"]]), collapse = ";"), countries = paste(unlist(s[["countries"]]), collapse = ";"), status = fd_[["verification_status"]] %||% "",
                            est1 = if (length(ee)) as.numeric(ee[[1]][["estimate"]]) else NA_real_, unit1 = if (length(ee)) ee[[1]][["unit"]] else "",
                            se1 = if (length(ee) && !is.null(ee[[1]][["standard_error"]])) as.numeric(ee[[1]][["standard_error"]]) else NA_real_,
                            est2 = if (length(ee) > 1) as.numeric(ee[[2]][["estimate"]]) else NA_real_, se2 = if (length(ee) > 1 && !is.null(ee[[2]][["standard_error"]])) as.numeric(ee[[2]][["standard_error"]]) else NA_real_,
                            outcome = fd_[["outcome_id"]] %||% "", result = fd_[["principal_result"]] %||% "", location = fd_[["source_location"]] %||% "", stringsAsFactors = FALSE)
}
ebt <- do.call(rbind, ebrows)
# Contradictory / qualifying pointers within the selected set (stated, not scored)
qual <- c(learning_by_doing = "Within-firm learning rates (Goldberg et al.; Barwick et al. drive) are far below aggregate industry curves (Helveston et al.); nuclear studies find cost escalation or learning only within a reactor model; Barwick et al. (shipbuilding) find no learning-by-doing.",
          knowledge_spillovers = "Technology spillovers raise productivity (Bloom et al.; Greenstone et al.) but cross-border spillovers mean benefits accrue abroad (Goldberg et al.; Barwick et al. drive; Gerarden).",
          supply_chain_resilience = "Firm-level propagation of supplier shocks is measurable (Barrot and Sauvagnat; Carvalho et al.), but modelled renationalisation of supply chains gives no average GDP resilience gain (Bonadio et al.), and diversification across source countries did not protect French firms in 2020 (Lafrogne-Joussier et al.).")
for (nm in names(EV)) EV[[nm]]$contradictory <- qual[[EV[[nm]]$theme]]
hb_write_csv(ebt, file.path(P$tables, "ch04_eb_findings_learning_spillovers_resilience.csv"))

lr <- data.frame(evid = ebt$evid_id, study = ebt$study, fid = ebt$fid, causal = ebt$causal, techs = ebt$techs, status = ebt$status, stringsAsFactors = FALSE)
lr_pts <- rbind(
  data.frame(fid = "goldberg2024industrial-f1", rate = 3.37, what = "Semiconductors (DRAM/foundry), own-technology learning"),
  data.frame(fid = "goldberg2024industrial-f2", rate = 8, what = "Semiconductors, allowing cross-border spillovers (approx.)"),
  data.frame(fid = "barwick2025drive-f1", rate = 100 * (1 - 2^(-0.113)), what = "EV batteries, supplier-level cost"),
  data.frame(fid = "qiu2012price-f1", rate = 4.32, what = "Wind (China), bid price, joint learning"),
  data.frame(fid = "qiu2012price-f3", rate = 5.06, what = "Wind (China), bid price, inter-firm learning"),
  data.frame(fid = "helveston2022quantifying-f4", rate = c(20, 26, 33), what = c("Solar modules, price (Germany)", "Solar modules, price (US)", "Solar modules, price (China)")))
lr_pts <- merge(lr_pts, lr, by = "fid")
lr_pts$method <- c(causal_structural = "structural model", associational = "observational regression", causal_quasi_experimental = "quasi-experimental")[lr_pts$causal]
lr_pts$lab <- paste0(lr_pts$study, " - ", lr_pts$what)
lr_pts <- lr_pts[order(lr_pts$rate), ]; lr_pts$lab_f <- factor(lr_pts$lab, levels = lr_pts$lab)
p <- ggplot(lr_pts, aes(rate, lab_f, colour = method, shape = method)) + geom_point(size = 2.2) +
  geom_text(aes(label = paste0(formatC(rate, format = "f", digits = 1), "%  [", evid, "]")), nudge_x = 1.2, hjust = 0, size = TXT_S, family = FAM, colour = HB_INK[["secondary"]]) +
  scale_colour_manual(values = c(`structural model` = HB_NEIS[["blue"]], `observational regression` = HB_NEIS[["orange"]], `quasi-experimental` = HB_NEIS[["green"]])) +
  scale_shape_manual(values = c(`structural model` = 16, `observational regression` = 17, `quasi-experimental` = 15)) +
  scale_x_continuous(limits = c(0, 46), expand = c(0, 0), labels = function(x) paste0(x, "%")) + scale_y_discrete(labels = function(x) hb_wrap(x, 46)) +
  labs(x = "Learning rate: % cost or price decline per doubling of cumulative output", y = NULL) + thm("x") + theme(axis.text.y = element_text(size = rel(0.82)))
spec <- hb_figure("FIG-S12a", p, lr_pts[, c("evid", "fid", "study", "what", "rate", "method", "status")], title = "Estimated learning rates in electro-industrial manufacturing, by study",
                  subtitle = "Each point is one study's estimate; methods and outcomes differ, so estimates are shown side by side and not pooled",
                  question = "What learning rates do selected empirical studies estimate for semiconductors, batteries, wind and solar?",
                  units = "% decline per doubling of cumulative output (cost or price, as labelled)", period = "Study periods vary (see table)", denominator = "",
                  source_note = "NEIS Industrial Policy Evidence Base (data/evidence_base/studies, origin/main a8074fc2): Goldberg et al. (2024); Barwick et al. (2025, batteries); Qiu and Anadon (2012); Helveston et al. (2022). Original page/table locations in the evidence fragment.",
                  caveats = c("Not shown: US nuclear experience rate of -115% (costs rising with capacity; Eash-Gates et al. 2020) and nuclear same-model coefficients, which are in other units (see table).",
                              "Price-based learning rates (Helveston) include scale, input-price and market effects; Barwick's 7.5% is author-implied from an elasticity."),
                  verification_status = "ai_extracted", explanation = "Within-firm, technology-specific estimates cluster at 3-8%; price-based aggregate curves are 20-33%.",
                  interpretation_risks = c("Different outcomes (unit cost vs price) and designs; no estimate is a pooled or 'true' rate.", "Goldberg et al. is AI source-checked; Barwick, Qiu and Helveston are draft extractions, so the exhibit carries the weaker status (ai_extracted)."),
                  chapter = "4", body_h = 3.3, fact_ids = character(), src_ids = unique(unlist(src_of[unique(sub("-f[0-9]+$", "", lr_pts$fid))])), script = SCRIPT)
R$save(spec, "sectors")

rs <- ebt[ebt$fid %in% c("barrot2016input-f1", "barrot2016input-f2", "carvalho2021supply-f1", "lafrognejoussier2022supply-f1"), ]
rs_pts <- rbind(
  data.frame(fid = "barrot2016input-f1", est = -2.3, se = 0.9, what = "US customers' sales growth when a supplier is hit by a disaster"),
  data.frame(fid = "barrot2016input-f2", est = c(-2.9, -1.4), se = c(1.2, 1.0), what = c("... when the hit supplier is specific (differentiated, R&D-intensive)", "... when the hit supplier is non-specific")),
  data.frame(fid = "carvalho2021supply-f1", est = -3.6, se = 0.7, what = "Japanese firms with direct suppliers in the 2011 disaster area: sales growth"),
  data.frame(fid = "lafrognejoussier2022supply-f1", est = c(-5.0, -5.5), se = c(1.1, 0.7), what = c("French firms sourcing from China, Feb-Jun 2020: exports (log points)", "... domestic sales (log points)")))
rs_pts <- merge(rs_pts, ebt[, c("fid", "evid_id", "study", "causal", "status")], by = "fid")
rs_pts$lab <- paste0(rs_pts$study, " - ", rs_pts$what); rs_pts$lab_f <- factor(rs_pts$lab, levels = rev(rs_pts$lab))
p <- ggplot(rs_pts, aes(est, lab_f)) + geom_vline(xintercept = 0, colour = HB_INK[["muted"]], linewidth = 0.3) +
  geom_errorbarh(aes(xmin = est - 1.96 * se, xmax = est + 1.96 * se), height = 0.25, colour = HB_NEIS[["light_blue"]], linewidth = 0.5) +
  geom_point(colour = HB_NEIS[["blue"]], size = 2.2) +
  geom_text(aes(label = paste0(formatC(est, format = "f", digits = 1), "  [", evid_id, "]")), nudge_y = 0.32, size = TXT_S, family = FAM, colour = HB_INK[["secondary"]]) +
  scale_y_discrete(labels = function(x) hb_wrap(x, 50)) + labs(x = "Estimated effect, percentage points (or log points x 100) with 95% interval", y = NULL) + thm("x") +
  theme(axis.text.y = element_text(size = rel(0.8)))
spec <- hb_figure("FIG-S12b", p, rs_pts[, c("evid_id", "fid", "study", "what", "est", "se", "causal", "status")], title = "Estimated downstream effects of supplier disruptions, by study",
                  subtitle = "Natural-experiment and difference-in-differences estimates; outcomes differ, so they are shown side by side and not pooled",
                  question = "How large are the measured effects on downstream firms when their suppliers are disrupted?",
                  units = "percentage points of sales growth, or log points x 100 (as labelled); bars = +/-1.96 SE", period = "1978-2013 (Barrot), 2011-2012 (Carvalho), Feb-Jun 2020 (Lafrogne-Joussier)", denominator = "",
                  source_note = "NEIS Industrial Policy Evidence Base: Barrot and Sauvagnat (2016, QJE) Tables 5 and 9 (Dec 2014 JMP); Carvalho et al. (2021, QJE) Table A.1 (CWPE 1670); Lafrogne-Joussier, Martin and Mejean (2022) Table 2.",
                  caveats = c("Carvalho's -0.036 log points is shown as -3.6; Lafrogne-Joussier estimates are levels in log points, not growth rates.", "Barrot f1 and Lafrogne-Joussier are draft extractions; Barrot f2 and Carvalho are AI source-checked."),
                  verification_status = "ai_extracted", explanation = "Each point is a study's estimated effect on downstream firms of a disruption at their suppliers.",
                  interpretation_risks = c("Natural disasters and lockdowns are not the same as trade or export-control shocks.", "Firm-level effects do not translate directly into aggregate resilience (see Bonadio et al. in the table)."),
                  chapter = "4", body_h = 3.3, fact_ids = character(), src_ids = unique(unlist(src_of[unique(sub("-f[0-9]+$", "", rs_pts$fid))])), script = SCRIPT)
R$save(spec, "sectors")

# ------------------------------------------------------------------------------------------------------------
# Chapter 4 facts without a dedicated exhibit: electricity availability, workforce, RD&D
# ------------------------------------------------------------------------------------------------------------
pu <- panel[panel$iso == "USA", ]; pu_last <- max(pu$year[!is.na(pu$elec_share_ind)])
f_c4 <- c(addf(sprintf("Electricity supplied %s of US industrial final energy consumption in %d (China %s, EU %s, Japan %s, Korea %s).", hbs_pct(pu$elec_share_ind[pu$year == pu_last], 0), pu_last,
                       hbs_pct(panel$elec_share_ind[panel$iso == "CHN" & panel$year == pu_last], 0), hbs_pct(panel$elec_share_ind[panel$iso == "EU" & panel$year == pu_last], 0),
                       hbs_pct(panel$elec_share_ind[panel$iso == "JPN" & panel$year == pu_last], 0), hbs_pct(panel$elec_share_ind[panel$iso == "KOR" & panel$year == pu_last], 0)),
               round(100 * pu$elec_share_ind[pu$year == pu_last], 1), "% of industrial final energy", "United States; peers", as.character(pu_last), "SRC-1020", "panel.csv elec_share_ind",
               "NEIS 2026 Year in Review panel.csv (IEA World Energy Balances via the YIR build)", chapter = "4", caveats = "Underlying IEA balance source per the YIR methodology; check the YIR sources.csv entry before citing."),
          addf(sprintf("US electricity generation per person was %.1f MWh in %d (Ember generation / population).", pu$gen_mwh_pc[pu$year == max(pu$year[!is.na(pu$gen_mwh_pc)])], max(pu$year[!is.na(pu$gen_mwh_pc)])),
               round(pu$gen_mwh_pc[pu$year == max(pu$year[!is.na(pu$gen_mwh_pc)])], 2), "MWh per person", "United States", as.character(max(pu$year[!is.na(pu$gen_mwh_pc)])), "SRC-1009",
               "panel.csv gen_mwh_pc", "NEIS 2026 Year in Review panel.csv", chapter = "4"))
GAPS <- c(GAPS, "Ch4 workforce and engineering capability: no national electro-industrial employment, occupation or engineering-graduate series in the baseline (BLS OEWS, QCEW by NAICS, NSF NCSES would be needed); the AIZ module holds county QCEW location quotients only for candidate geographies.",
          "Ch4 RD&D and test infrastructure: IEA RD&D budgets and USPTO Y02 patent extracts are not in the snapshot checkouts used here; national laboratory and test-facility inventories sit with the institutions producer (Atlas).",
          "Ch4 grid availability for industry (interconnection queues, large-load connection times) is not in the baseline tables.",
          "Ch4 advanced manufacturing capability (machine tools, robotics density, process equipment) has no indicator in the baseline beyond trade in the NEIS basket.")

# ------------------------------------------------------------------------------------------------------------
# FIG-S01c: US share of world manufacturing capacity since 2024 (BNEF updates; firmness of each estimate)
# ------------------------------------------------------------------------------------------------------------
cat("FIG-S01c\n")
bu <- rcsv("bnef_updates", file.path(root, "data", "reference", "handbook", "bnef_capacity_updates.csv"), colClasses = c(year = "character"))
U <- function(id) { v <- bu$value[bu$bnef_id == id]; if (length(v) != 1) stop("BNEF update row not found: ", id); v }
yr_num <- function(y) ifelse(y == "2026-08", 2026 + 7 / 12, suppressWarnings(as.numeric(sub("e$", "", y))))
VT <- c(rep = "Reported or commissioned", fc = "Forecast made earlier", xs = "Cross-source indicative ratio")
SER <- c(ets = "BNEF ETS 2025, Figure 1 (2024)", nac = "BNEF nacelle factory database (May 2026)", bat = "BNEF risk-adjusted battery outlook (data 2025-04-16)",
         xs = "US (BNEF c-Si) / IEA ETP 2026 world", gc = "GCIM current operational (2025)", o26 = "BNEF ETS Outlook 2026, Figure 7 (2025)")
tl <- rbind(
  data.frame(tech = "Solar modules", year = "2024", us = B("Solar", "modules")$us / 1000, world = B("Solar", "modules")$world / 1000, unit = "GW", type = VT[["rep"]], series = SER[["ets"]], src = "SRC-1022", ids = "FACT-1001"),
  data.frame(tech = c("Solar modules", "Battery cells", "Wind nacelles"), year = "2025", us = c(R1("Solar", "Modules")$us, R1("Batteries", "Cells")$us / 1000, R1("Wind", "Nacelles")$us),
             world = c(R1("Solar", "Modules")$world, R1("Batteries", "Cells")$world / 1000, R1("Wind", "Nacelles")$world), unit = c("GW", "TWh", "GW"), type = VT[["rep"]], series = SER[["gc"]], src = "SRC-1026", ids = c("FACT-1001", "FACT-1002", "FACT-1003")),
  data.frame(tech = c("Solar modules", "Battery cells", "Wind nacelles"), year = "2025", us = c(O26("Modules"), O26("Battery cells") / 1000, O26("Nacelles") / 1000),
             world = c(O26("Modules", "World"), O26("Battery cells", "World") / 1000, O26("Nacelles", "World") / 1000), unit = c("GW", "TWh", "GW"), type = VT[["rep"]], series = SER[["o26"]], src = "SRC-1027", ids = "BNEF Outlook 2026 Figure 7"),
  data.frame(tech = "Solar modules", year = "2026-08", us = U("BNU-021"), world = 1000 * etv("ETP26-001"), unit = "GW (c-Si only)", type = VT[["xs"]], series = SER[["xs"]], src = "SRC-1025; SRC-1021", ids = "BNU-021; ETP26-001"),
  data.frame(tech = "Battery cells", year = "2024", us = B("Batteries", "cells")$us / 1e6, world = B("Batteries", "cells")$world / 1e6, unit = "TWh", type = VT[["rep"]], series = SER[["ets"]], src = "SRC-1022", ids = "FACT-1002"),
  data.frame(tech = "Battery cells", year = c("2024", "2025", "2026"), us = c(U("BNU-011"), U("BNU-012"), U("BNU-013")), world = c(U("BNU-014"), U("BNU-015"), U("BNU-016")), unit = "TWh",
             type = VT[c("rep", "fc", "fc")], series = SER[["bat"]], src = "SRC-1024", ids = c("BNU-011; BNU-014", "BNU-012; BNU-015", "BNU-013; BNU-016")),
  data.frame(tech = "Wind nacelles", year = "2024", us = B("Wind", "nacelles")$us / 1000, world = B("Wind", "nacelles")$world / 1000, unit = "GW", type = VT[["rep"]], series = SER[["ets"]], src = "SRC-1022", ids = "FACT-1003"),
  data.frame(tech = "Wind nacelles", year = c("2023", "2024", "2025", "2026e"), us = c(U("BNU-001"), U("BNU-002"), U("BNU-003"), U("BNU-004")), world = c(U("BNU-005"), U("BNU-006"), U("BNU-007"), U("BNU-008")), unit = "GW",
             type = VT[c("rep", "rep", "rep", "fc")], series = SER[["nac"]], src = "SRC-1023", ids = c("BNU-001; BNU-005", "BNU-002; BNU-006", "BNU-003; BNU-007", "BNU-004; BNU-008")))
tl$share <- tl$us / tl$world
tl$basis <- c(ets = "ETS 2025 capacity by facility location, end-2024", nac = "nacelle factory database, nameplate by year (2026e includes capacity expected to be commissioned)",
              bat = "risk-adjusted cumulative capacity; 2024 commissioned, 2025-2026 forecast as of April 2025", xs = "cross-source ratio: different dates and definitions; indicative only",
              gc = "GCIM current operational capacity by economy, 2025; world includes 'Not specified'", o26 = "BNEF capacity by facility location, 2025; world = sum of six regions")[match(tl$series, SER)]
tl$basis[tl$year == "2026-08"] <- "cross-source ratio: BNEF US operational c-Si modules (Aug 2026) / ETP 2026 world installed (Nov 2025); different dates; c-Si only; indicative"
tl$x <- yr_num(tl$year) + c(-0.12, 0.12, 0, 0, -0.27, 0.27)[match(tl$series, SER)]
tl$tech <- factor(tl$tech, levels = c("Solar modules", "Battery cells", "Wind nacelles"))
hb_write_csv(tl[, c("tech", "year", "share", "us", "world", "unit", "type", "series", "basis", "src", "ids")], file.path(P$tables, "ch01_us_manufacturing_capacity_share_timeline.csv"))
ln <- tl[tl$series %in% SER[c("nac", "bat")], ]
p <- ggplot(tl, aes(x, share)) +
  geom_line(data = ln, aes(group = series, colour = series), linewidth = 0.5) +
  geom_point(aes(colour = series, shape = type, fill = series), size = 2.4, stroke = 0.8) +
  geom_text(data = tl[!(tl$series == SER[["bat"]] & tl$year == "2024") & !(tl$series %in% SER[c("gc", "o26")]), ], aes(label = bpct(share), colour = series, vjust = ifelse(series == SER[["ets"]], 2.1, -1.1)), size = TXT_S, family = FAM, show.legend = FALSE) +
  geom_text(data = tl[tl$series == SER[["gc"]], ], aes(label = bpct(share), colour = series), vjust = -1.1, size = TXT_S, family = FAM, show.legend = FALSE) +
  geom_text(data = tl[tl$series == SER[["o26"]], ], aes(label = bpct(share), colour = series), vjust = 2.1, size = TXT_S, family = FAM, show.legend = FALSE) +
  scale_shape_manual(values = stats::setNames(c(21, 1, 2), VT), name = NULL) +
  scale_colour_manual(values = stats::setNames(c(HB_NEIS[["blue"]], HB_NEIS[["navy"]], HB_NEIS[["green"]], HB_NEIS[["grey"]], HB_NEIS[["orange"]], HB_NEIS[["purple"]]), SER), name = NULL) +
  scale_fill_manual(values = stats::setNames(c(HB_NEIS[["blue"]], HB_NEIS[["navy"]], HB_NEIS[["green"]], HB_NEIS[["grey"]], HB_NEIS[["orange"]], HB_NEIS[["purple"]]), SER), guide = "none") +
  scale_x_continuous(breaks = 2023:2026, labels = c("2023", "2024", "2025", "2026"), limits = c(2022.7, 2027)) +
  scale_y_continuous(labels = function(x) paste0(round(100 * x), "%"), breaks = seq(0, 0.08, 0.02), limits = c(0, 0.09), expand = c(0, 0)) +
  facet_wrap(~tech, nrow = 1) + labs(x = NULL, y = "US share of world manufacturing capacity") + thm("y") +
  theme(legend.position = "bottom", legend.box = "vertical", legend.spacing.y = unit(0.05, "lines")) +
  guides(colour = guide_legend(order = 1, ncol = 2), shape = guide_legend(order = 2, nrow = 1, override.aes = list(colour = HB_INK[["secondary"]], fill = HB_INK[["secondary"]])))
BU_CAV <- "Values transcribed from BNEF workbooks into data/reference/handbook/bnef_capacity_updates.csv by an AI agent (status ai_extracted). BloombergNEF subscription data: check redistribution of derived shares before publication."
f_s01c <- c(
  addy(sprintf("BNEF's nacelle factory database (data as of 2026-05-26) puts US wind nacelle manufacturing capacity at %.1f GW in 2025 (%s of %.1f GW world) and %.1f GW in 2026e (%s of %.1f GW); China had %.1f GW in 2025 and India was third at %.1f GW.",
               U("BNU-003"), bpct(U("BNU-003") / U("BNU-007")), U("BNU-007"), U("BNU-004"), bpct(U("BNU-004") / U("BNU-008")), U("BNU-008"), U("BNU-009"), U("BNU-010")),
       round(100 * U("BNU-003") / U("BNU-007"), 1), "% of world nacelle manufacturing capacity (US, 2025)", "United States; China; India", "2025-2026e", "SRC-1023", "sheet 'Manufacturing capacity database'",
       "data/reference/handbook/bnef_capacity_updates.csv (BNU-003, 004, 007-010)", record = "BNU-003; BNU-004; BNU-007; BNU-008; BNU-009; BNU-010", exhibits = "FIG-S01c", status = "ai_extracted",
       caveats = paste(sprintf("2026e includes capacity expected to be commissioned. The same database gives the US %.1f GW (%s) in 2024, against %s in ETS 2025 Figure 1 (earlier vintage; nacelle data corrected May 2025); both are shown in FIG-S01c.",
                               U("BNU-002"), bpct(U("BNU-002") / U("BNU-006")), bpct(B("Wind", "nacelles")$us_share)), BU_CAV)),
  addy(sprintf("BNEF's risk-adjusted battery manufacturing outlook (data as of 2025-04-16) gives US lithium-ion cell capacity of %.3f TWh in 2024 (commissioned; %s of %.3f TWh world) and forecasts %.3f TWh in 2025 (%s of %.3f TWh) and %.3f TWh in 2026 (%s of %.3f TWh).",
               U("BNU-011"), bpct(U("BNU-011") / U("BNU-014")), U("BNU-014"), U("BNU-012"), bpct(U("BNU-012") / U("BNU-015")), U("BNU-015"), U("BNU-013"), bpct(U("BNU-013") / U("BNU-016")), U("BNU-016")),
       round(100 * U("BNU-012") / U("BNU-015"), 1), "% of world cell manufacturing capacity (US, 2025 forecast)", "United States", "2024-2026 (forecasts made April 2025)", "SRC-1024", "sheet 'Figure 5'",
       "data/reference/handbook/bnef_capacity_updates.csv (BNU-011..016)", record = "BNU-011; BNU-012; BNU-013; BNU-014; BNU-015; BNU-016", exhibits = "FIG-S01c", status = "ai_extracted",
       caveats = paste(sprintf("2025 and 2026 are risk-adjusted forecasts made in April 2025, not observations. CIM records %.1f GWh/yr of US cells operating in Q4 2025 (FACT-2200), above BNEF's 191 GWh forecast: consistent in direction, different methods (risk-adjusted cumulative vs nameplate operating); not reconciled.", cim_cell_gwh), BU_CAV)),
  addy(sprintf("BNEF records US operational crystalline-silicon solar manufacturing capacity in August 2026 of %.1f GW of modules, %.2f GW of cells, %.2f GW of wafers and %.2f GW of polysilicon (at 2.1 g/W).", U("BNU-021"), U("BNU-020"), U("BNU-019"), U("BNU-018")),
       U("BNU-021"), "GW (US operational c-Si module capacity)", "United States", "2026-08", "SRC-1025", "sheet 'Domestic manufacturing'", "data/reference/handbook/bnef_capacity_updates.csv (BNU-018..021)",
       record = "BNU-018; BNU-019; BNU-020; BNU-021", exhibits = "FIG-S01c", status = "ai_extracted",
       caveats = paste("Crystalline silicon only; excludes thin-film (CdTe) capacity. No world total in this file, so no share on one basis.", BU_CAV)),
  addy(sprintf("Indicative only: BNEF's August 2026 US operational c-Si module capacity (%.1f GW) divided by IEA ETP 2026 world installed module capacity (%s TW, November 2025) gives about %s.", U("BNU-021"), etv("ETP26-001"), bpct(U("BNU-021") / (1000 * etv("ETP26-001")))),
       round(100 * U("BNU-021") / (1000 * etv("ETP26-001")), 1), "% (indicative US share of world module capacity)", "United States", "2026-08", "SRC-1025", "BNEF 'Domestic manufacturing' over ETP 2026 p.196 Figure 4.9",
       paste("data/reference/handbook/bnef_capacity_updates.csv (BNU-021); ", ETP_DS("ETP26-001")), record = "BNU-021; ETP26-001", exhibits = "FIG-S01c", status = "ai_extracted",
       caveats = "Cross-source, different dates (Aug 2026 vs Nov 2025), c-Si only; indicative."))
for (id in c("FACT-1001", "FACT-1002", "FACT-1003")) FACTS[[id]]$exhibit_ids <- paste(c(setdiff(strsplit(FACTS[[id]]$exhibit_ids, ";")[[1]], ""), "FIG-S01c"), collapse = ";")
spec <- hb_figure("FIG-S01c", p, tl[, c("tech", "year", "share", "us", "world", "unit", "type", "series", "basis", "src", "ids")],
                  title = "US share of world manufacturing capacity since 2024: solar modules, battery cells and wind nacelles",
                  subtitle = "Filled = reported or commissioned; open circle = forecast made earlier; grey triangle = cross-source indicative ratio",
                  question = "How has the US share of world manufacturing capacity for solar modules, battery cells and wind nacelles changed since 2024, and how firm are the latest estimates?",
                  units = "% of world manufacturing capacity (GW or TWh)", period = "2023-2026 (August 2026 for solar)", denominator = "World capacity of the same product in the same source; for cross-source ratios, IEA ETP 2026 world installed capacity (p.196, Figure 4.9)",
                  source_note = "Rhodium Group / MIT CEEPR, Clean Investment Monitor Global 2026, sheet mfg_ind_capacity (current operational, 2025). BloombergNEF: Energy Transition Supply Chains Outlook 2026, sheet 'Figure 7' (2025; file dated 2026-05-27); Energy Transition Supply Chains 2025, sheet 'Figures 1, 3' (2024); 'Global Wind Turbine Nacelle Manufacturing Capacity 2026', sheet 'Manufacturing capacity database' (data 2026-05-26); 'Risk-Adjusted Battery Manufacturing Outlook Under Strain', sheet 'Figure 5' (data 2025-04-16); 'US Favors Local Solar Manufacturers With Higher Tariffs', sheet 'Domestic manufacturing' (2026-08). IEA Energy Technology Perspectives 2026 (CC BY 4.0) p.196 Figure 4.9 for cross-source denominators; Clean Investment Monitor (FACT-2196, FACT-2200). Transcribed in data/reference/handbook/bnef_capacity_updates.csv.",
                  caveats = c(sprintf("Wind 2024 appears twice: %s in ETS 2025 Figure 1 and %s in the May 2026 nacelle database (different vintages; nacelle data corrected May 2025). Neither is preferred.", bpct(B("Wind", "nacelles")$us_share), bpct(U("BNU-002") / U("BNU-006"))),
                              "Battery 2025 and 2026 values are risk-adjusted forecasts made in April 2025; nacelle 2026e includes capacity expected to be commissioned.",
                              sprintf("2025 now has single-source shares from GCIM (current operational) and BNEF ETS Outlook 2026 (Figure 7), so the 2025 cross-source CIM/ETP triangles were dropped (they remain as sensitivity facts FACT-1522, FACT-1523). The August 2026 solar point (BNEF c-Si / ETP world, about %s) is kept as a demoted grey triangle: cross-source, different dates, c-Si only.", bpct(U("BNU-021") / (1000 * etv("ETP26-001")))),
                              "GCIM 'current operational' excludes ramping plants, so it can read below BNEF for fast-growing US nodes (battery cells 6.4% vs 7.1%).",
                              "BloombergNEF subscription data: terms and conditions apply; check redistribution of derived shares before publication. Values transcribed by an AI agent (ai_extracted)."),
                  verification_status = "ai_extracted", explanation = "Each panel shows the US share of world capacity by year and source; marker shape shows how firm each value is.",
                  interpretation_risks = c("Points from different series are not a single time series; compare within a series.", "Capacity is not output."),
                  status = "partial", chapter = "1", body_h = 3.6, fact_ids = c("FACT-1001", "FACT-1002", "FACT-1003", f_s01c),
                  src_ids = c("SRC-1026", "SRC-1027", "SRC-1022", "SRC-1023", "SRC-1024", "SRC-1025", "SRC-1021"), script = SCRIPT)
R$save(spec, "sectors")

# ------------------------------------------------------------------------------------------------------------
# Other IEA ETP 2026 facts for chapter 1 (no exhibit; explicit ids in the free range)
# ------------------------------------------------------------------------------------------------------------
cim_cav <- sprintf("IEA scope is six technologies (solar PV, wind, EVs and batteries, electrolysers, heat pumps) and differs from the Clean Investment Monitor's manufacturing segment (estimated actual expenditure US$%s in 2024, 2024 dollars; FIG-S04a). Cite both with their scope; do not reconcile.", hb_fmt(tot_y$usd_m[tot_y$year == 2024] * 1e6))
f_etp_other <- c(
  addx(sprintf("IEA ETP 2026 reports that US clean energy technology manufacturing investment rose from over USD %s billion in 2023 to more than USD %s billion in 2024 and is estimated to have declined by around %s%% in 2025.", etv("ETP26-041"), etv("ETP26-042"), abs(etv("ETP26-043"))),
       etv("ETP26-042"), "USD billion (real 2024; lower bound)", "United States", "2023-2025e", "SRC-1021", ETP_LOC("ETP26-041"), ETP_DS(c("ETP26-041", "ETP26-042", "ETP26-043")),
       record = "ETP26-041; ETP26-042; ETP26-043", status = "ai_extracted", headline = TRUE, caveats = cim_cav),
  addx(sprintf("IEA ETP 2026 estimates that the United States and the European Union together accounted for around %s%% of global clean energy technology manufacturing investment in 2025, up from 15%% in 2023; global investment fell to just under USD %s billion in 2024 after peaking at nearly USD 220 billion in 2023.", etv("ETP26-044"), etv("ETP26-045")),
       etv("ETP26-044"), "% of global manufacturing investment (US + EU)", "United States and European Union; World", "2023-2025e", "SRC-1021", ETP_LOC(c("ETP26-044", "ETP26-045")),
       ETP_DS(c("ETP26-044", "ETP26-045")), record = "ETP26-044; ETP26-045", status = "ai_extracted", caveats = "Combined US+EU share; IEA six-technology scope. 2025 is an estimate."),
  addx(sprintf("IEA ETP 2026 estimates that the United States accounted for %s%% of global gross imports of clean energy technologies in 2025 (20%% excluding intra-EU trade), and that US exports were roughly %s%% of its imports by value.", etv("ETP26-068"), etv("ETP26-069")),
       etv("ETP26-068"), "% of global gross clean-technology imports", "United States", "2025e", "SRC-1021", ETP_LOC("ETP26-068"), ETP_DS(c("ETP26-068", "ETP26-069")),
       record = "ETP26-068; ETP26-069", status = "ai_extracted", caveats = "IEA clean-technology trade scope, not the NEIS HS6 basket used in FIG-S05 and the trade facts above."),
  addx(sprintf("IEA ETP 2026 estimates the effective trade-weighted US tariff and duty rate in 2025 at %s%% on average for solar PV (polysilicon to modules), peaking at 315%% for imports from China, and %s%% on average for EVs (148%% for China), up from zero in 2023 for EVs.", etv("ETP26-070"), etv("ETP26-071")),
       etv("ETP26-070"), "% ad valorem (effective, trade-weighted)", "United States", "2025e", "SRC-1021", ETP_LOC("ETP26-070"), ETP_DS(c("ETP26-070", "ETP26-071")),
       record = "ETP26-070; ETP26-071", status = "ai_extracted", caveats = "Effective rates include anti-dumping and countervailing duties as estimated by IEA (Figure 4.4); not statutory rates."),
  addx(sprintf("IEA ETP 2026 reports that the average rate of US tariffs and duties on lithium-ion batteries imported from China rose from nearly 25%% in 2024 to almost %s%% in 2025.", etv("ETP26-072")),
       etv("ETP26-072"), "% (average tariff and duty rate, imports from China)", "United States", "2024-2025e", "SRC-1021", ETP_LOC("ETP26-072"), ETP_DS("ETP26-072"),
       record = "ETP26-072", status = "ai_extracted", caveats = "Approximate ('nearly', 'almost'); imports from China only."),
  addx(sprintf("IEA ETP 2026 estimates that Southeast Asian countries subject to US anti-dumping and countervailing duties supplied more than four-fifths of US solar module imports in 2023 and about half (%s%%) in 2025.", etv("ETP26-073")),
       etv("ETP26-073"), "% of US module imports", "Southeast Asia (AD/CVD countries)", "2023-2025e", "SRC-1021", ETP_LOC("ETP26-073"), ETP_DS("ETP26-073"),
       record = "ETP26-073", status = "ai_extracted", caveats = "2025 is an IEA estimate; approximate ('about half')."),
  addx(sprintf("In the IEA ETP 2026 Stated Policies Scenario, US battery cell production reaches less than %s GWh in 2030 and just over 400 GWh in 2035, under 40%% and 50%% of the nameplate capacity of currently committed projects.", etv("ETP26-039")),
       etv("ETP26-039"), "GWh (upper bound; scenario projection)", "United States", "2030 (STEPS)", "SRC-1021", ETP_LOC("ETP26-039"), ETP_DS("ETP26-039"),
       record = "ETP26-039", status = "ai_extracted", caveats = "Scenario projection (STEPS), not a forecast or an observation."),
  addx(sprintf("IEA ETP 2026 reports that Mexico supplies about %s%% of US wind blade demand (2024).", etv("ETP26-035")),
       etv("ETP26-035"), "% of US blade demand", "Mexico (supplier to the United States)", "2024", "SRC-1021", ETP_LOC("ETP26-035"), ETP_DS("ETP26-035"),
       record = "ETP26-035", status = "ai_extracted", caveats = "Approximate ('about'). Complements the 35% domestic blade share in FIG-S02."))
if (NF >= 1500) stop("sequential fact ids reached the explicit ETP range (FACT-1500+)")

# ------------------------------------------------------------------------------------------------------------
# Write registry fragments
# ------------------------------------------------------------------------------------------------------------
facts <- do.call(rbind, FACTS); srcs <- do.call(rbind, SRC); evid <- do.call(rbind, EV)
hb_write_fragment(facts, "facts", OWNER, P); hb_write_fragment(srcs, "sources", OWNER, P); hb_write_fragment(evid, "evidence", OWNER, P)
cat(sprintf("fragments: %d facts, %d sources, %d evidence\n", nrow(facts), nrow(srcs), nrow(evid)))

# ------------------------------------------------------------------------------------------------------------
# Chapter briefs
# ------------------------------------------------------------------------------------------------------------
metas <- lapply(list.files(P$meta, "^FIG-S(0[1-7]|09|10|12)[a-z]?\\.json$", full.names = TRUE), jsonlite::fromJSON)
ex_tab <- function(ch) {
  m <- Filter(function(x) identical(as.character(x$chapter), ch), metas)
  c("| FIG id | File | Question answered | Status |", "|---|---|---|---|",
    vapply(m, function(x) sprintf("| %s | `%s` | %s | %s |", x$exhibit_id, if (nzchar(x$png)) x$png else x$csv, x$question, x$status), ""))
}
esc <- function(x) gsub("\\|", "/", gsub("\n", " ", x))
fact_tab <- function(ch, max_n = 200) {
  f <- facts[facts$chapter == ch, ]
  f <- f[order(f$headline != "TRUE"), ][seq_len(min(max_n, nrow(f))), ]
  f <- f[order(f$fact_id), ]
  c("| Fact ID | Statement | Value | Unit | Geography | Period | Source | Location | Dataset / record | Status | Caveats |", "|---|---|---|---|---|---|---|---|---|---|---|",
    sprintf("| %s | %s | %s | %s | %s | %s | %s | %s | %s | %s | %s |", f$fact_id, esc(f$statement), esc(f$value), esc(f$unit), esc(f$geography), esc(f$period), f$primary_source_id, esc(f$source_location),
            esc(paste(f$dataset, f$record_id, sep = if (nzchar(paste(f$record_id, collapse = ""))) " | " else "")), f$verification_status, esc(f$caveats)))
}
tables_md <- function(ch) {
  tb <- list.files(P$tables, paste0("^ch0", ch, "_.*\\.csv$"))
  c("| Table | Columns |", "|---|---|", vapply(tb, function(t) sprintf("| `tables/%s` | %s |", t, paste(names(utils::read.csv(file.path(P$tables, t), nrows = 1, check.names = FALSE)), collapse = ", ")), ""))
}
hl <- function(ids) paste(ids, collapse = ", ")
n1 <- sum(facts$chapter == "1"); n4 <- sum(facts$chapter == "4")
brief1 <- c(
  "# Chapter 1. The US electro-industrial economy",
  sprintf("_Snapshot 2026-12-14 · producer sectors · status: partial_ (%d facts, %d exhibits; script `%s`)", n1, sum(sapply(metas, function(x) x$chapter == "1")), SCRIPT), "",
  "## Chapter scope",
  "Factual questions: How large is US production, capacity and demand in each electro-industrial technology, and what share of the world does it represent? How have production and investment changed over time? What does the US import and export, from whom, and how concentrated are those flows? How concentrated is world supply? How do US production costs and industrial energy prices compare internationally?",
  "",
  "Definitions used throughout (consistent across technologies):",
  "- **Technologies and stages** follow the AIB Explorer: 11 technologies (Solar, Wind, Batteries, Electric Vehicles, Electric Grid, Nuclear, Geothermal, Green Hydrogen, Gas, Oil, Coal) and six stages (Extraction, Refining & Processing, Component Manufacturing, Assembly, Deployment & Use, Recovery). Critical minerals are the Extraction and Refining stages. *Semiconductors* appears as a NEIS enabling basket in trade data, not as a 12th technology.",
  "- **Share of world production/capacity** = US value / world total of the same measure in the same source and year (FIG-S01a). Measures differ by node (manufacturing capacity, mine output in contained tonnes, fuel output in EJ or kb/d, generation in TWh), so compare within a measure only.",
  sprintf("- **Trade** = UN Comtrade HS6 trade in %s summed over the NEIS energy HS6 basket for each technology x stage. The basket is many-to-many: one HS6 code can sit in several technologies (e.g. static converters 8504.40 in EVs, grid, solar). **Never add cells across technologies**; for totals use the distinct-code sums in `tables/ch01_us_electroindustrial_trade_dedup.csv`.", trade_year),
  "- **Export share** (FIG-S01b) uses the Harvard Atlas 2024 data; **import concentration** (FIG-S05) uses US-reported imports by partner.",
  "- **Manufacturing investment** = Clean Investment Monitor *estimated actual expenditure* (capex spread over construction), 2024 dollars; distinct from announced capital (CM-FDI).",
  "- **Missing is not zero**: n/a means the source does not report the US separately, or no consistent series exists in the baseline.",
  "",
  "## Key facts",
  sprintf("Headline candidates are flagged `headline = TRUE` in the registry: %s. The full list (all chapter 1 facts) follows.", hl(facts$fact_id[facts$chapter == "1" & facts$headline == "TRUE"])), "",
  fact_tab("1"), "",
  "## Empirical research",
  "Chapter 1 is descriptive. Empirical findings on learning, spillovers and supply-chain resilience that bear on these facts are summarised in chapter 4 (EVID-1000 onward) and in the evidence producer's chapters 2 and 6.", "",
  "## Exhibits", ex_tab("1"), "",
  "Analytical tables (chapter 1):", tables_md(1), "",
  "## Relevant patterns",
  sprintf("- US physical shares are highest in fuels (gas production %s of world, oil %s) and lowest in most mineral refining (FIG-S01a). In GCIM 2025 current operational manufacturing capacity the US holds %s of solar modules, %s of battery cells, %s of wind nacelles and %s of zero-emission vehicles, but %s of solar cells and %s of wafers (FIG-S01a); IEA ETP 2026 gives 10%% for electrolysers and 25%% for heat pumps (2024).",
          hbs_pct(s01$value[s01$item == "Gas production"]), hbs_pct(s01$value[s01$item == "Oil production"]), bpct(R1("Solar", "Modules")$us_share), bpct(R1("Batteries", "Cells")$us_share),
          bpct(R1("Wind", "Nacelles")$us_share), bpct(R1("Electric Vehicles", "ZEVs")$us_share), bpu(R1("Solar", "Cells")$us_share), bpu(R1("Solar", "Wafers")$us_share)),
  sprintf("- Since 2024 (FIG-S01c): for 2025, GCIM gives the US %s of module, %s of cell and %s of nacelle capacity, against %s, %s and %s in BNEF ETS Outlook 2026; the US nacelle share edges down in BNEF's factory database (%s in 2023, %s in 2026e) as China's capacity grows faster, and BNEF's April 2025 forecasts put the US cell share rising to %s in 2026.",
          bpct(R1("Solar", "Modules")$us_share), bpct(R1("Batteries", "Cells")$us_share), bpct(R1("Wind", "Nacelles")$us_share), bpct(o26("Modules")), bpct(o26("Battery cells")), bpct(o26("Nacelles")),
          bpct(U("BNU-001") / U("BNU-005")), bpct(U("BNU-004") / U("BNU-008")), bpct(U("BNU-013") / U("BNU-016"))),
  sprintf("- IEA ETP 2026 domestic shares: US PV module supply met by domestic production rose from around %s%% (2023) to about %s%% (2025e); domestic production eligible for financial support met almost %s%% of US cell demand in 2024 and %s%% in 2025e; %s%% of US blade demand was met domestically in 2024, with Mexico supplying about %s%% (FIG-S02).",
          etv("ETP26-027"), etv("ETP26-028"), etv("ETP26-029"), etv("ETP26-030"), etv("ETP26-033"), etv("ETP26-035")),
  sprintf("- Electric cars: production in the IEA North America region equalled %s of the region's sales in 2024 (FIG-S02); GCIM puts the US alone at %s of world zero-emission vehicle manufacturing capacity in 2025.", hbs_pct(ev_prod / ev_sales), bpct(R1("Electric Vehicles", "ZEVs")$us_share)),
  sprintf("- Solar and wind generation grew from %s TWh and %s TWh in 2015 to %s TWh and %s TWh in 2025 while coal fell from %s TWh to %s TWh (FIG-S03a).",
          round(gy("Solar", 2015)), round(gy("Wind", 2015)), round(gy("Solar", 2025)), round(gy("Wind", 2025)), round(gy("Coal", 2015)), round(gy("Coal", 2025))),
  sprintf("- Estimated actual clean-technology manufacturing investment rose from US$%s in 2018 to US$%s in 2024 and US$%s in 2025 (2024 dollars); batteries are the largest category (FIG-S04a).",
          hb_fmt(tot_y$usd_m[tot_y$year == 2018] * 1e6), hb_fmt(tot_y$usd_m[tot_y$year == 2024] * 1e6), hb_fmt(tot_y$usd_m[tot_y$year == 2025] * 1e6)),
  sprintf("- China's share of US battery-assembly-basket imports was %s in %s and %s in the 12 months to %s; Mexico and Canada are the largest suppliers in most grid, EV, wind and refining baskets (FIG-S05).",
          hbs_pct(ba$china_share), ba$trade_year, hbs_pct(ba$t12m_china_share), ba$t12m_window_end),
  sprintf("- World supply is most concentrated in refining (graphite, rare earths, lithium) and in solar and battery manufacturing capacity: GCIM puts China at %s of wafer, %s of module, %s of battery cell and %s of electrode active material capacity in 2025, consistent with BNEF and IEA (FIG-S06).",
          bpct(R1("Solar", "Wafers")$china_share), bpct(R1("Solar", "Modules")$china_share), bpct(R1("Batteries", "Cells")$china_share), bpct(R1("Batteries", "EAM")$china_share)),
  sprintf("- IEA ETP 2026 Figure 7.19 puts the additional cost of manufacturing above China in every product and region group shown except part of the EMDE polysilicon range; US estimates in the text are about +%s%% for polysilicon and +%s%% for NMC cells excluding tax credits (2024), and almost +%s%% for cells after IRA support (2025e). US industrial electricity (US$%.0f/MWh in 2024) was below the EU, Japan and Korea (FIG-S07a, FIG-S07b).",
          etv("ETP26-046"), etv("ETP26-047"), etv("ETP26-049"), pv("USA", 2024)),
  sprintf("- IEA ETP 2026 estimates US clean-technology manufacturing investment (six technologies) at more than USD %s billion in 2024, about %s%% lower in 2025; US and EU together held around %s%% of global manufacturing investment in 2025. Effective US tariff and duty rates in 2025 averaged %s%% on solar PV and %s%% on EVs.",
          etv("ETP26-042"), abs(etv("ETP26-043")), etv("ETP26-044"), etv("ETP26-070"), etv("ETP26-071")),
  "",
  "## Caveats and outstanding questions",
  paste0("- ", c(DISC, GAPS[grepl("^S0|^Ch1", GAPS)],
                 "IEA ETP 2026 (SRC-1021) replaced the ETP 2024 extracts on 2026-12-15 for manufacturing capacity, concentration and production costs. All ETP 2026 values were extracted by an AI agent from the report (status ai_extracted) and need checking against the cited pages. Figure 7.19 values were read from the chart, approximate (about \u00b15 pp); IEA data files should replace them. Superseded ETP 2024 values: tables/ch01_etp2024_superseded.csv.",
                 "US shares of world manufacturing capacity by product come from GCIM 2025 current operational capacity by economy (SRC-1026; world includes 'Not specified'; licence: check terms). BNEF ETS Outlook 2026 (2025) and ETS 2025 (2024) and IEA ETP 2026 are cross-checks; nodes GCIM does not cover keep 2024 BNEF values, labelled. GCIM excludes ramping plants, so it reads below BNEF for US battery cells.",
                 "IEA's US manufacturing-investment figures (six technologies, ETP 2026 p.182) and the Clean Investment Monitor's manufacturing segment (FIG-S04a) have different scopes and methods; cite both with their scope, do not reconcile.",
                 "Comtrade/Atlas data year is 2024 throughout (current T12M window only where stated). China has no monthly Comtrade reports after 2024-12; this matters for China-as-reporter data, not for US-reported imports from China.",
                 QC_NOTE, "Postures, Yards & Fences, composite indices and IPS scores in the source tables were deliberately not used.")), "")
writeLines(brief1, file.path(P$chapters, "01_industrial_landscape.md"), useBytes = TRUE)

ev_md <- unlist(lapply(names(EV), function(id) { e <- EV[[id]]
  c(sprintf("**%s** (%s; Evidence Base `%s`, finding `%s`; %s)", id, e$theme, e$eb_study_id, e$eb_finding_id, e$verification_status),
    sprintf("- Study: %s", e$citation), sprintf("- Question: %s", e$research_question), sprintf("- Intervention: %s", ifelse(nzchar(e$intervention), e$intervention, "none (descriptive / mechanism)")),
    sprintf("- Country, sector, period: %s; %s; %s", e$country, e$sector, e$period), sprintf("- Method / evidence type: %s / %s", e$method, e$evidence_type),
    sprintf("- Finding: %s", e$finding), sprintf("- Estimate: %s", e$effect_estimate), sprintf("- Outcome: %s", e$outcome), sprintf("- Limitations: %s", ifelse(nzchar(e$limitations), e$limitations, "see study record")),
    sprintf("- Contradictory or qualifying: %s", e$contradictory), sprintf("- Location: %s", e$location), "") }))
brief4 <- c(
  "# Chapter 4. Shared industrial capabilities",
  sprintf("_Snapshot 2026-12-14 · producer sectors · status: partial_ (%d facts, %d evidence entries, %d exhibits; script `%s`)", n4, length(EV), sum(sapply(metas, function(x) x$chapter == "4")), SCRIPT), "",
  "## Chapter scope",
  "Factual questions: Which inputs (traded products, critical minerals) are shared across electro-industrial technologies? What does the US import of power electronics and semiconductors? What does industrial electricity cost in the US compared with peers? Where is clean-technology manufacturing located? What does the empirical literature find on learning-by-doing, knowledge spillovers and supply-chain resilience?",
  "",
  "Definitions:",
  "- **Documented shared dependency (NEIS basket)**: an HS6 code listed under two or more technologies in `data/reference/energy_hs6_master.csv` (active rows). This is a shared product classification, not a measured physical flow.",
  "- **Documented mineral link (IEA)**: a mineral with clean-technology demand recorded for a technology in the IEA Critical Minerals Dataset, as mapped by NEIS (`mineral_demand_share`).",
  "- **Inferred relationships** (e.g. common workforce pools, shared process equipment, co-location economies) are not measured in the baseline and are not shown as data; where the brief mentions them they are labelled as gaps.",
  "- Geography uses facility and investment indicators only (CIM; AIZ module facility layer). AIZ fit scores and tiers are not used.",
  "",
  "## Key facts", fact_tab("4"), "",
  "Chapter 1 facts that also serve this chapter: industrial electricity prices (FIG-S07b facts are filed under chapter 4), relative production costs (FIG-S07a), US imports by stage (FIG-S05).", "",
  "## Empirical research",
  "Selected Evidence Base findings on learning-by-doing, knowledge spillovers and supply-chain resilience. Estimates are reported side by side with their method; they are not pooled and positive/negative findings are not counted. Verification status is the Evidence Base's own (AI source-checked at best).", "",
  ev_md,
  "## Exhibits", ex_tab("4"), "",
  "Analytical tables (chapter 4):", tables_md(4), "",
  "## Relevant patterns",
  sprintf("- %d of %d distinct basket codes for the six electro-industrial technologies plus semiconductors are listed under two or more technologies; batteries and EVs share mineral, chemical and cell codes; solar and semiconductors share polysilicon and wafer codes; solar, wind and grid share cabling codes (FIG-S09a).", nrow(sh), length(unique(sh_all$hs6))),
  sprintf("- Copper links grid, solar, EVs, wind and storage; rare earths link EVs and wind; lithium, nickel, cobalt and graphite link EVs and storage (FIG-S09b)."),
  sprintf("- Clean-technology manufacturing investment is geographically concentrated: five states hold %s of the 2018-2026 total (FIG-S10a).", hbs_pct(top5_share)),
  "- Within-firm learning-rate estimates (3-8% per doubling) are much smaller than price-based industry curves (20-33%); nuclear studies find cost escalation except within a reactor model (FIG-S12a, EVID entries).",
  "- Supplier disruptions measurably reduce downstream sales growth (about 2-4 points), larger for specific inputs, while modelled renationalisation shows no average GDP resilience gain (FIG-S12b).",
  "",
  "## Caveats and outstanding questions",
  paste0("- ", c(GAPS[grepl("^Ch4", GAPS)],
                 "HS 2812.90 is filed under solar, wind and grid refining (cabling sub-sectors) but is mostly NF3 and other non-metal halides, not SF6; treat its trade values with care.",
                 "The mineral-demand split is a NEIS mapping that has not been checked against the IEA workbook (manganese assigned mostly to wind).",
                 sprintf("AIZ facility counts exclude %d facilities outside the module's candidate geographies.", n_unassigned),
                 "Evidence Base records include draft extractions; estimates must be checked against the cited table or page before publication.")), "")
writeLines(brief4, file.path(P$chapters, "04_shared_capabilities.md"), useBytes = TRUE)
cat("briefs written; discrepancies:", length(DISC), " gaps:", length(GAPS), "\n")
