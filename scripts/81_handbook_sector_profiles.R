# US Industrial Policy Handbook 2027 research pack: Chapter 3 (US sector profiles).
# Producer `profiles`. Builds exhibits FIG-S08a-c (market growth and demand projections) and FIG-S11a-l (one
# standardized fact sheet per AIB technology plus critical minerals), the per-technology indicator table, the import
# partner / AIB node / mineral tables, 12 sector profiles, the chapter brief and the registry fragments
# (FACT-2000-2999, EVID-1100-1199, SRC-2000-2999).
#
# Run from the repo root:
#   Rscript scripts/81_handbook_sector_profiles.R
# Inputs (located by environment variables, no hard-coded paths):
#   OPSI_STAGES_DIR   supply-chain-stages checkout whose data/processed holds the AIB tables (default ../stages)
#   outputs/portfolio/pilot_us (battery chain, graphite and magnet inputs; observed inputs only, no model results)
#   data/evidence_base/studies/*.yml (Evidence Base v0.1.0) and docs/source_register.csv
# Facts only: underlying indicators (values, shares, counts, dollars). No composite scores, postures, Yards & Fences,
# competitive-position scores, IPS scores, deployment priorities or portfolio results.

suppressPackageStartupMessages({ library(ggplot2) })
fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]), winslash = "/")) else file.path(getwd(), "scripts")
source(file.path(here, "utils", "handbook_io.R"))
root <- hb_find_root(); P <- hb_paths(root); hb_source_engine(root)
source(file.path(root, "R", "handbook", "hb_profiles.R"))
OWNER <- "profiles"; CH <- "03"; SCRIPT <- "scripts/81_handbook_sector_profiles.R"
R <- hb_renderer(P)
cat("Chapter 3 sector profiles\n  stages tables: ", P$stages_processed, "\n", sep = "")

# ---------------------------------------------------------------------------------------------------------------
# 1. Inputs
# ---------------------------------------------------------------------------------------------------------------
sp <- function(...) file.path(P$stages_processed, ...)
need <- c("trade_concentration_tbl", "current_import_exposure_tbl", "import_partner_cells_tbl",
          "major_supplier_shares_tbl", "critical_minerals_production_tbl", "reserves_tbl", "future_demand_tbl",
          "iea_pathways_values_tbl", "iea_pathways_series_tbl", "iea_pathways_minerals_tbl",
          "deployment_need_measures_tbl", "investment_momentum_tbl", "cm_fdi_projects_tbl",
          "technological_readiness_tbl", "lcoe_competitiveness_tbl", "market_share_manufacturing_tbl")
miss <- need[!file.exists(sp(paste0(need, ".rds")))]
if (length(miss)) stop("Missing AIB tables in ", P$stages_processed, ": ", paste(miss, collapse = ", "),
                       ". Set OPSI_STAGES_DIR to the supply-chain-stages checkout.")
T <- lapply(stats::setNames(need, need), function(t) { x <- readRDS(sp(paste0(t, ".rds"))); a <- attr(x, "trade_year"); x <- as.data.frame(x, stringsAsFactors = FALSE); if (!is.null(a)) attr(x, "trade_year") <- a; x })
FD <- vapply(need, function(t) format(file.info(sp(paste0(t, ".rds")))$mtime, "%Y-%m-%d"), "")
innov_f <- sp("outputs", "innovation", "innovation_theme.csv"); obs_f <- sp("outputs", "aib", "aib_observed_supply.csv")
INNOV <- hb_read_csv(innov_f); OBS <- hb_read_csv(obs_f)
FD[["innovation_theme"]] <- format(file.info(innov_f)$mtime, "%Y-%m-%d")
FD[["aib_observed_supply"]] <- format(file.info(obs_f)$mtime, "%Y-%m-%d")
pilot <- file.path(root, "outputs", "portfolio", "pilot_us")
PIL <- list(cells = hb_read_csv(file.path(pilot, "graphite", "gcim_us_cell_capacity.csv")),
            gcap = hb_read_csv(file.path(pilot, "graphite", "gcim_capacity_graphite.csv")),
            gimp = hb_read_csv(file.path(pilot, "graphite", "us_graphite_import_split_2024.csv")),
            mimp = hb_read_csv(file.path(pilot, "magnets", "us_magnet_import_split_2024.csv")),
            gorig = hb_read_csv(file.path(pilot, "graphite", "us_graphite_imports_by_origin_2024.csv")),
            morig = hb_read_csv(file.path(pilot, "magnets", "us_magnet_imports_by_origin_2024.csv")))
FD[["pilot_us"]] <- format(file.info(file.path(pilot, "pilot_manifest.json"))$mtime, "%Y-%m-%d")
REG <- hb_read_csv(file.path(root, "docs", "source_register.csv"))
reg_lic <- function(id) { l <- REG$licence[REG$source_id == id]; if (length(l) && !is.na(l[1])) l[1] else "" }

# ---------------------------------------------------------------------------------------------------------------
# 2. Source records (SRC-2000..2099 datasets; SRC-2100.. Evidence Base studies)
# ---------------------------------------------------------------------------------------------------------------
S <- hb_rows(HB_SRC_COLS,
  src_id = sprintf("SRC-%04d", 2000:2017),
  type = c(rep("dataset", 16), "dataset", "dataset"),
  author = c("United Nations Statistics Division", "Growth Lab at Harvard University", "International Energy Agency",
             "U.S. Geological Survey", "Energy Institute", "OECD Nuclear Energy Agency; International Atomic Energy Agency",
             "Rhodium Group; MIT Center for Energy and Environmental Policy Research",
             "Net Zero Industrial Policy Lab, Johns Hopkins University", "International Energy Agency",
             "International Energy Agency", "International Energy Agency", "International Energy Agency",
             "International Energy Agency", "United States Patent and Trademark Office", "International Energy Agency",
             "BloombergNEF", "BloombergNEF", "Boston Consulting Group"),
  year = c("2026", "2026", "2026", "2026", "2026", "2026", "2026", "2026", "2025", "2025", "2026", "2024", "2025",
           "2026", "2025", "2026", "2024", ""),
  title = c("UN Comtrade database: energy-technology HS6 trade (annual 2024; monthly reporter-partner flows)",
            "Atlas of Economic Complexity, HS92 country-product-year (6-digit)",
            "Critical Minerals Dataset 2026 (supply by country; demand by technology and scenario)",
            "Mineral Commodity Summaries 2026 data release: world mine production and reserves",
            "Statistical Review of World Energy 2026 (incl. mineral production sheets)",
            "Uranium 2026: Resources, Production and Demand (Red Book)",
            "Clean Investment Monitor: investment and manufacturing capacity (Q4-2025 data)",
            "Cleantech Manufacturing FDI Dataset (CM-FDI), project-level export",
            "World Energy Outlook 2025 free dataset (Annex A, World)",
            "World Energy Outlook 2025 free dataset (regions; United States)",
            "Global EV Outlook 2026: EV data by country",
            "Energy Technology Perspectives 2024 (manufacturing capacity by region)",
            "ETP Clean Energy Technology Guide (technology readiness levels)",
            "USPTO Open Data Portal: granted US utility patents, CPC Y02/Y04S, by inventor country",
            "Energy Technology RD&D Budgets (public sector)",
            "LCOE Data Viewer (2026-08-11 extract)", "New Energy Outlook 2024 (country energy demand)",
            "Market size for technology and supply chain (US serviceable addressable market)"),
  publisher = c("UN Statistics Division", "Harvard Kennedy School", "IEA", "USGS", "Energy Institute", "OECD-NEA/IAEA",
                "Rhodium Group and MIT CEEPR", "Johns Hopkins University", "IEA", "IEA", "IEA", "IEA", "IEA", "USPTO",
                "IEA", "BloombergNEF", "BloombergNEF", "BCG"),
  url = c("https://comtradeplus.un.org/", "https://atlas.hks.harvard.edu/",
          "https://www.iea.org/data-and-statistics/data-product/critical-minerals-dataset",
          "https://doi.org/10.5066/P1WKQ63T", "https://www.energyinst.org/statistical-review",
          "https://www.oecd-nea.org/jcms/pl_121658/uranium-2026-resources-production-and-demand",
          "https://www.cleaninvestmentmonitor.org/", "https://cmfdi.netzeropolicylab.com/",
          "https://www.iea.org/data-and-statistics/data-product/world-energy-outlook-2025-free-dataset",
          "https://www.iea.org/data-and-statistics/data-product/world-energy-outlook-2025-free-dataset",
          "https://www.iea.org/data-and-statistics/data-product/global-ev-outlook-2026",
          "https://www.iea.org/reports/energy-technology-perspectives-2024",
          "https://www.iea.org/data-and-statistics/data-tools/etp-clean-energy-technology-guide",
          "https://data.uspto.gov/", "https://www.iea.org/data-and-statistics/data-product/energy-technology-rdd-budgets",
          "https://about.bnef.com/", "https://about.bnef.com/insights/clean-energy/new-energy-outlook/", ""),
  accessed = "2026-10-30",
  locator_note = c("HS6 baskets per technology x stage (NEIS energy HS6 catalogue); annual 2024 and monthly to 2026-08",
                   "HS92 6-digit exports by country, 2024", "Sheets: Total supply for key minerals; demand sheets 1, 3.1, 3.2",
                   "Commodity Salient U.S. and World Statistics, World Mine Production and Reserves tables",
                   "Mineral P-R sheets; oil/gas/coal production and reserves", "Table 1.18 (production), Table 1.2a (resources)",
                   "Facility sheet; investment by technology and segment; capacity by status",
                   "Project records with status, capital, parent home country", "Annex A World tables: capacity by technology",
                   "United States electricity generation by source, Current Policies Scenario",
                   "EV sales, stock and sales share, United States and North America", "Manufacturing capacity shares by region",
                   "TRL of Guide items mapped to technology x stage", "Grants 2023-2025 vs 2018-2020, fractional by inventor country",
                   "RDDPUBLIC; the United States does not report after 2015", "LCOE 2025 and 2050, Mid scenario",
                   "Country energy demand by technology, 2024 and 2035, ETS scenario", "One value per BCG segment"),
  license = c("UN Comtrade terms of use", "CC BY-NC-SA 4.0 (Atlas data, verify)", reg_lic("iea_critical_minerals"),
              reg_lic("usgs_mcs_world_data"), reg_lic("ei_stat_review"), "OECD terms", "CIM terms (attribution)",
              reg_lic("cm_fdi_projects"), reg_lic("weo_annex_a"), reg_lic("weo_annex_a_regions"), "IEA terms (verify)",
              "IEA terms (verify)", "IEA terms (verify)", reg_lic("uspto_y02_patents"), reg_lic("iea_rdd_public"),
              "subscription (BNEF); redistribution of values needs licence check", "subscription (BNEF)", "proprietary (BCG)"),
  bibtex_key = c("uncomtrade2026", "atlas2026", "iea2026cmd", "usgs2026mcs", "ei2026statreview", "nea2026redbook",
                 "cim2026", "nzipl2026cmfdi", "iea2025weo", "iea2025weoregions", "iea2026gevo", "iea2024etp",
                 "iea2025guide", "uspto2026odp", "iea2025rdd", "bnef2026lcoe", "bnef2024neo", "bcg_marketsize"),
  neis_dataset = c("trade_concentration_tbl; current_import_exposure_tbl; import_partner_cells_tbl; aib_observed_supply.csv",
                   "trade_concentration_tbl (market_share, HHI); major_supplier_shares_tbl (atlas_export_share)",
                   "major_supplier_shares_tbl; iea_pathways_minerals_tbl", "major_supplier_shares_tbl; reserves_tbl",
                   "major_supplier_shares_tbl; critical_minerals_production_tbl", "major_supplier_shares_tbl",
                   "investment_momentum_tbl; outputs/portfolio/pilot_us/graphite/gcim_*.csv", "cm_fdi_projects_tbl",
                   "iea_pathways_values_tbl", "deployment_need_measures_tbl", "future_demand_tbl; market_share_manufacturing_tbl",
                   "major_supplier_shares_tbl (iea_manufacturing_capacity)", "technological_readiness_tbl",
                   "outputs/innovation/innovation_theme.csv", "outputs/innovation/innovation_theme.csv",
                   "lcoe_competitiveness_tbl", "future_demand_tbl", "future_demand_tbl (SAM)"),
  notes = c("register: comtrade_energy_trade, comtrade_monthly_dyads", "register: hs92_country_product_year_6",
            "register: iea_critical_minerals", "register: usgs_mcs_world_data", "register: ei_stat_review",
            "register: uranium_production, uranium_resources", "register: gcim_investment_capacity, gcim_investment_capacity_workbook",
            "register: cm_fdi_projects", "register: weo_annex_a", "register: weo_annex_a_regions", "register: iea_ev_outlook",
            "register: iea_cleantech_midstream", "register: iea_clean_tech_guide", "register: uspto_y02_patents",
            "register: iea_rdd_public", "register: bnef_lcoe_viewer", "register: bnef_neo", "register: bcg_market_size"))
SRC <- stats::setNames(S$src_id, c("comtrade", "atlas", "iea_cm", "usgs", "ei", "redbook", "cim", "cmfdi", "weo",
                                   "weo_us", "gevo", "etp", "guide", "uspto", "rdd", "bnef_lcoe", "bnef_neo", "bcg"))
# IEA ETP 2026 replaces the ETP 2024 manufacturing-capacity shares (SRC-2011, no longer cited; its values are in
# tables/ch01_etp2024_superseded.csv). Values come from the transcribed extract data/reference/handbook/iea_etp_2026_extract.csv.
S <- rbind(S[S$src_id != SRC[["etp"]], ], hb_rows(HB_SRC_COLS, src_id = "SRC-2018", type = "report", author = "IEA", year = "2026",
  title = "Energy Technology Perspectives 2026", publisher = "International Energy Agency", url = "https://www.iea.org/reports/energy-technology-perspectives-2026",
  accessed = "2026-12-15", locator_note = "PDF page numbers equal printed page numbers. Pages used: 191 (Figure 4.6), 192 (Figure 4.7), 196 (Figure 4.9), 235-236 (wind blades), 248 (Box 5.5), 272 (concentration), 335 (wind turbine prices), 340 (batteries), 345 (electrolysers). Transcribed as ETP26-xxx rows in data/reference/handbook/iea_etp_2026_extract.csv.",
  license = "CC BY 4.0", bibtex_key = "iea2026etp", neis_dataset = "data/reference/handbook/iea_etp_2026_extract.csv",
  notes = "Supersedes IEA ETP 2024 manufacturing-capacity shares (SRC-2011) on 2026-12-15."))
SRC[["etp"]] <- NA_character_; SRC[["etp26"]] <- "SRC-2018"
ETP26 <- hb_read_csv(file.path(root, "data", "reference", "handbook", "iea_etp_2026_extract.csv"))
ev26 <- function(id) { v <- ETP26$value[ETP26$etp_id == id]; if (length(v) != 1) stop("ETP 2026 extract row not found: ", id); v }
ETP26_DS <- "IEA ETP 2026 extract (data/reference/handbook/iea_etp_2026_extract.csv)"
# BNEF Energy Transition Supply Chains 2025 (sheet "Figures 1, 3"): 2024 manufacturing capacity by facility location.
# Parsed with the sectors producer's pure helper so both chapters use identical shares.
bnef_f <- file.path(P$stages, "data", "raw", "BNEF_Energy Transition Supply Chains 2025.xlsx")
if (!file.exists(bnef_f)) stop("BNEF workbook not found: ", bnef_f, ". Expected in $OPSI_STAGES_DIR/data/raw.")
FD[["bnef"]] <- format(file.info(bnef_f)$mtime, "%Y-%m-%d")
HBS <- new.env(); sys.source(file.path(root, "R", "handbook", "hb_sectors.R"), HBS)
BN <- HBS$hbs_bnef_capacity(suppressMessages(readxl::read_excel(bnef_f, sheet = "Figures 1, 3", col_names = FALSE)))
BN_MAP <- data.frame(tech = c(rep("Solar", 4), rep("Batteries", 5), rep("Critical Minerals", 3), "Wind", "Green Hydrogen"),
                     stage = c("Assembly", "Components", "Components", "Refining", "Assembly", rep("Components", 4), rep("Refining", 3), "Assembly", "Assembly"),
                     label = c("modules", "cells", "wafers", "polysilicon", "cells", "cathode", "anode", "electrolyte", "separator", "lithium", "cobalt sulfate", "nickel sulfate", "nacelles", "electrolyser stacks"),
                     stringsAsFactors = FALSE)
if (nrow(BN) != 14) stop("BNEF sheet layout changed")
BN <- cbind(BN, BN_MAP)
bns <- function(tech, label, what = "us_share") { v <- BN[[what]][BN$tech == tech & BN$label == label]; if (length(v) != 1) stop("BNEF row not found: ", tech, " ", label); v }
bpc <- function(x, d = 1) if (x == 0) "0%" else paste0(formatC(100 * x, format = "f", digits = d), "%")
# GCIM 2025 current operational capacity by economy (the primary capacity basis since 2026-12-16); copied to a temp file first.
gcim_f <- file.path(P$stages, "data", "raw", "GCIM_Investment_Capacity_aggregated.xlsx")
if (!file.exists(gcim_f)) stop("GCIM workbook not found: ", gcim_f)
gcim_tmp <- tempfile(fileext = ".xlsx"); file.copy(gcim_f, gcim_tmp)
GCM <- HBS$hbs_gcim_capacity(suppressMessages(readxl::read_excel(gcim_tmp, sheet = "mfg_ind_capacity", col_names = FALSE)))
gcs <- function(tech, prod, what = "us_share") { v <- GCM[[what]][GCM$technology == tech & GCM$product == prod]; if (length(v) != 1) stop("GCIM row not found: ", tech, " ", prod); v }
GC_TXT <- function(tech, prod, noun) sprintf("GCIM (current operational capacity, 2025) puts the United States at %s of world %s manufacturing capacity (China %s). ", bpc(gcs(tech, prod)), noun, bpc(gcs(tech, prod, "china_share")))
BNEF_DS <- sprintf("BNEF Energy Transition Supply Chains 2025 workbook, sheet 'Figures 1, 3' (stages data/raw, file %s)", FD[["bnef"]])
S <- rbind(S, hb_rows(HB_SRC_COLS, src_id = "SRC-2019", type = "dataset", author = "BloombergNEF", year = "2025",
  title = "Energy Transition Supply Chains 2025: clean energy manufacturing capacity by location in 2024 (Figures 1 and 3)", publisher = "BloombergNEF", url = "",
  accessed = "2026-12-15", locator_note = "Workbook sheet 'Figures 1, 3': capacity by facility location (not corporate parent), 2024; MW, MWh, metric tons or square metres. Published 2025-04-28; nacelle data corrected 2025-05-12.",
  license = "BloombergNEF subscription; terms and conditions apply - check redistribution of derived shares before publication", bibtex_key = "bnef2025supplychains",
  neis_dataset = "stages data/raw/BNEF_Energy Transition Supply Chains 2025.xlsx", notes = ""))
SRC[["bnef_sc"]] <- "SRC-2019"
BU <- hb_read_csv(file.path(root, "data", "reference", "handbook", "bnef_capacity_updates.csv"))
bu <- function(id) { v <- BU$value[BU$bnef_id == id]; if (length(v) != 1) stop("BNEF update row not found: ", id); v }
LATEST <- c(Solar = sprintf(" Latest: BNEF records %.1f GW of US operational crystalline-silicon module capacity in August 2026 (no BNEF world total; about %s of IEA ETP 2026 world installed capacity, cross-source and indicative; FIG-S01c).",
                            bu("BNU-021"), bpc(bu("BNU-021") / (1000 * ev26("ETP26-001")))),
            Wind = sprintf(" Latest: BNEF's nacelle factory database (May 2026) gives the US %s of world nacelle capacity in 2025 (%.1f of %.1f GW) and %s in 2026e (FIG-S01c).",
                           bpc(bu("BNU-003") / bu("BNU-007")), bu("BNU-003"), bu("BNU-007"), bpc(bu("BNU-004") / bu("BNU-008"))),
            Batteries = sprintf(" Latest: BNEF's risk-adjusted outlook (data as of April 2025) forecasts the US share of world cell capacity at %s in 2025 and %s in 2026; these are forecasts, not observations (FIG-S01c).",
                                bpc(bu("BNU-012") / bu("BNU-015")), bpc(bu("BNU-013") / bu("BNU-016"))))

note_src <- function(primary, dataset, fd) sprintf("%s. NEIS dataset: %s (file dated %s).", primary, dataset, fd)

# ---------------------------------------------------------------------------------------------------------------
# 3. Indicator extraction (US unless stated)
# ---------------------------------------------------------------------------------------------------------------
TECHS <- HB_TECH_ORDER
IND <- list()
add_ind <- function(...) IND[[length(IND) + 1]] <<- hbp_ind(...)

tc <- T$trade_concentration_tbl
tcu <- hbp_raw(tc, "USA", c("exports", "imports", "market_share", "HHI"))
TCW <- reshape(tcu[, c("tech", "supply_chain", "variable", "value")], idvar = c("tech", "supply_chain"),
               timevar = "variable", direction = "wide")
names(TCW) <- sub("^value\\.", "", names(TCW)); names(TCW)[2] <- "stage"
TCW$world_exports <- ifelse(!is.na(TCW$market_share) & TCW$market_share > 0, TCW$exports / TCW$market_share, NA_real_)
TOPX <- hbp_top_exporters(tc)
TCW <- merge(TCW, TOPX[, c("tech", "stage", "top_iso3", "top_share", "second_iso3", "second_share")], by = c("tech", "stage"), all.x = TRUE)
TCW <- TCW[TCW$tech %in% TECHS, ]
for (i in seq_len(nrow(TCW))) with(TCW[i, ], {
  add_ind(tech, stage, "us_exports_usd", exports, "USD", 2024, SRC[["comtrade"]], "trade_concentration_tbl", "Exports of the NEIS HS6 basket to the world")
  add_ind(tech, stage, "us_imports_usd", imports, "USD", 2024, SRC[["comtrade"]], "trade_concentration_tbl", "Imports of the NEIS HS6 basket from the world")
  add_ind(tech, stage, "us_share_world_exports", market_share, "share (0-1)", 2024, SRC[["atlas"]], "trade_concentration_tbl", "US share of world exports of the basket (Atlas HS92)")
  add_ind(tech, stage, "world_exports_usd", world_exports, "USD", 2024, SRC[["atlas"]], "trade_concentration_tbl", "Derived: US exports / US share of world exports", geography = "World")
  add_ind(tech, stage, "world_export_hhi", HHI, "HHI (0-1)", 2024, SRC[["comtrade"]], "trade_concentration_tbl", "HHI of world exports across reporters, HKG re-exports excluded", geography = "World")
  add_ind(tech, stage, "largest_exporter_share", top_share, "share (0-1)", 2024, SRC[["atlas"]], "trade_concentration_tbl", "Largest exporter by world export share", geography = "World", text_value = top_iso3)
})

cie <- T$current_import_exposure_tbl; cie <- cie[cie$importer_iso == "USA" & cie$tech %in% TECHS, ]
names(cie)[names(cie) == "supply_chain"] <- "stage"
win <- range(c(cie$window_start, cie$window_end)); WIN <- sprintf("%s-%s to %s-%s", substr(win[1], 1, 4), substr(win[1], 5, 6), substr(win[2], 1, 4), substr(win[2], 5, 6))
for (i in seq_len(nrow(cie))) with(cie[i, ], {
  nt <- paste0("Trailing 12 months, basis ", current_basis, "; source ", import_source)
  add_ind(tech, stage, "us_imports_t12m_usd", imports_usd, "USD", WIN, SRC[["comtrade"]], "current_import_exposure_tbl", nt)
  add_ind(tech, stage, "n_supplier_countries", n_suppliers, "count", WIN, SRC[["comtrade"]], "current_import_exposure_tbl", nt)
  add_ind(tech, stage, "top_supplier_share", top_supplier_share, "share (0-1)", WIN, SRC[["comtrade"]], "current_import_exposure_tbl", nt, text_value = top_supplier_iso3)
  add_ind(tech, stage, "china_share_imports", china_share, "share (0-1)", WIN, SRC[["comtrade"]], "current_import_exposure_tbl", nt)
  add_ind(tech, stage, "import_hhi", import_hhi, "HHI (0-1)", WIN, SRC[["comtrade"]], "current_import_exposure_tbl", nt)
})

PART <- hbp_top_partners(T$import_partner_cells_tbl, "USA", 5); PART <- PART[PART$tech %in% TECHS, ]
PART_YEAR <- attr(T$import_partner_cells_tbl, "trade_year") %||% NA
for (i in seq_len(nrow(PART))) with(PART[i, ], add_ind(tech, stage, paste0("import_partner_rank", rank, "_share"), share,
  "share (0-1)", PART_YEAR, SRC[["comtrade"]], "import_partner_cells_tbl", "Partner share of US imports of the basket", text_value = partner_iso))

inv <- hbp_raw(T$investment_momentum_tbl, "USA"); inv <- inv[inv$tech %in% TECHS, ]
invA <- inv[inv$variable == "Annual Investment (USD bn, 2024$)", ]
for (i in seq_len(nrow(invA))) with(invA[i, ], add_ind(tech, supply_chain, "gcim_annual_investment_usd_bn", value, "USD bn (2024$)", Year,
  SRC[["cim"]], "investment_momentum_tbl", if (supply_chain %in% c("Components", "Assembly")) "Manufacturing capex replicated onto Components and Assembly: do not sum across stages" else ""))
invC <- inv[grepl("Capacity", inv$variable), ]
CAP_UNIT <- c(Solar = "GW/yr (GCIM)", Wind = "GW/yr (GCIM)", `Electric Vehicles` = "vehicles/yr (GCIM)")
# Solar products are staged by the GCIM Product label: cells and wafers -> Components, modules -> Assembly (stages investment_momentum.R)
cap_unit <- function(tech, s) if (tech == "Solar") c(Components = "GW/yr (cells + wafers; GCIM)", Assembly = "GW/yr (modules; GCIM)")[[s]] else CAP_UNIT[[tech]]
for (i in seq_len(nrow(invC))) with(invC[i, ], {
  u <- if (tech %in% names(CAP_UNIT) && supply_chain %in% c("Assembly", "Components")) cap_unit(tech, supply_chain) else "GCIM raw stage sum (mixed product units)"
  add_ind(tech, supply_chain, if (grepl("Operating", variable)) "gcim_operating_capacity" else "gcim_pipeline_capacity", value, u, Year,
          SRC[["cim"]], "investment_momentum_tbl", "Raw summed capacity by status group; units may differ across products")
})

trl <- T$technological_readiness_tbl; trl <- trl[trl$data_type == "raw" & trl$Country == trl$Country[1], ]
TRL <- reshape(trl[, c("tech", "supply_chain", "variable", "value")], idvar = c("tech", "supply_chain"), timevar = "variable", direction = "wide")
names(TRL)[1:2] <- c("tech", "stage"); names(TRL)[grepl("TRL 2025", names(TRL))] <- "trl_2025"; names(TRL)[grepl("2020", names(TRL))] <- "trl_change"
for (i in seq_len(nrow(TRL))) with(TRL[i, ], {
  add_ind(tech, stage, "trl_2025_mean", trl_2025, "TRL (1-11)", 2025, SRC[["guide"]], "technological_readiness_tbl", "Global; mean of Guide items mapped to the cell", geography = "World")
  add_ind(tech, stage, "trl_change_2020_2025", trl_change, "TRL points", "2020-2025", SRC[["guide"]], "technological_readiness_tbl", "Global", geography = "World")
})

iu <- INNOV[INNOV$Country == "United States" & INNOV$data_type == "raw", ]
INV_VARS <- c(`US patent grants (fractional, inventor country)` = "patent_grants_us_inventors",
              `Share of world US patent grants` = "patent_share_us_grants", `Revealed technological advantage (US grants)` = "patent_rta",
              `Patent growth (log, recent vs five years earlier)` = "patent_growth_log", `Public RD&D (USD m, constant)` = "public_rdd_usd_m")
for (v in names(INV_VARS)) {
  s <- iu[iu$variable == v, ]
  for (i in seq_len(nrow(s))) add_ind(s$tech[i], s$supply_chain[i], INV_VARS[[v]], s$value[i],
    switch(INV_VARS[[v]], patent_grants_us_inventors = "grants (fractional), 2023-2025", patent_share_us_grants = "share (0-1)",
           patent_rta = "ratio", patent_growth_log = "log ratio", public_rdd_usd_m = "USD m (constant)"),
    if (grepl("RD&D", v)) "2022-2024" else "2023-2025", if (grepl("RD&D", v)) SRC[["rdd"]] else SRC[["uspto"]],
    "innovation_theme.csv", s$explanation[i])
}
RDD_US <- iu[iu$variable == "Public RD&D (USD m, constant)", ]

lc <- T$lcoe_competitiveness_tbl; lc <- lc[lc$data_type == "raw" & lc$iso3c %in% c("USA", "CHN", "DEU", "IND", "JPN"), ]
for (i in seq_len(nrow(lc))) with(lc[i, ], add_ind(tech, "Deployment", paste0("lcoe_", ifelse(variable == "lcoe_25", "2025", "2050")),
  ifelse(is.nan(value), NA, value), "USD/MWh (real)", ifelse(variable == "lcoe_25", 2025, 2050), SRC[["bnef_lcoe"]], "lcoe_competitiveness_tbl",
  "BNEF Mid scenario", geography = iso3c))

fdm <- T$future_demand_tbl; fdu <- fdm[fdm$iso3c == "USA" & fdm$data_type == "raw", ]
fdu <- fdu[!duplicated(fdu[, c("tech", "variable", "value", "source")]), ]
bn <- fdu[fdu$source == "BNEF New Energy Outlook" & fdu$variable %in% c("X2024", "X2035"), ]
for (i in seq_len(nrow(bn))) add_ind(bn$tech[i], "Deployment", paste0("bnef_energy_demand_", sub("X", "", bn$variable[i])), bn$value[i], "PJ",
  sub("X", "", bn$variable[i]), SRC[["bnef_neo"]], "future_demand_tbl", "BNEF NEO 2024 ETS scenario; technology-wide")
ev <- fdu[fdu$source == "IEA Global EV Outlook 2026", ]
for (i in seq_len(nrow(ev))) add_ind("Electric Vehicles", "Deployment", paste0("gevo_", ev$variable[i]), ev$value[i],
  if (grepl("^share_\\d", ev$variable[i])) "% of new car sales" else if (grepl("growth", ev$variable[i])) "ratio" else "vehicles",
  if (grepl("2035|forecast", ev$variable[i])) "2035" else "2025", SRC[["gevo"]], "future_demand_tbl", ev$explanation[i])
sam <- fdu[fdu$variable == "SAM", ]; sam$seg <- sub(".*BCG reports ([A-Za-z]+).*", "\\1", sam$explanation)
for (i in seq_len(nrow(sam))) add_ind(sam$tech[i], sam$seg[i], "bcg_us_sam_usd_bn", sam$value[i], "USD bn (2020-2050, as recorded)", "2020-2050",
  SRC[["bcg"]], "future_demand_tbl", "BCG serviceable addressable market, US; segment as reported by BCG (not mapped to the six stages)")

dn <- T$deployment_need_measures_tbl; dn <- dn[dn$iso3 == "USA" & dn$measure == "output_growth" & dn$tech != "Batteries", ]
W <- hbp_parse_weo_context(dn$context); WEOUS <- data.frame(tech = dn$tech, twh_2024 = W[, 1], twh_2035 = W[, 2], system_twh = W[, 5])
for (i in seq_len(nrow(WEOUS))) with(WEOUS[i, ], {
  add_ind(tech, "Deployment", "weo_us_generation_twh_2024", twh_2024, "TWh", 2024, SRC[["weo_us"]], "deployment_need_measures_tbl", "WEO 2025 (historical year)")
  add_ind(tech, "Deployment", "weo_us_generation_twh_2035_cps", twh_2035, "TWh", 2035, SRC[["weo_us"]], "deployment_need_measures_tbl", "WEO 2025 Current Policies Scenario")
})
dg <- T$deployment_need_measures_tbl; dg <- dg[dg$iso3 == "USA" & dg$measure %in% c("demand_growth", "ev_share_growth"), ]
dg <- dg[!duplicated(dg$measure), ]

mss <- T$major_supplier_shares_tbl
# IEA ETP 2026: US share of world manufacturing capacity is published only for electrolysers (p.345); modules, cells and
# nacelles are n/a (Figure 4.9 pies are unlabelled), not zero. Domestic shares of supply/demand from pp.191-192 and 236.
add_ind("Green Hydrogen", "Assembly", "iea_mfg_capacity_share", ev26("ETP26-009") / 100, "share of world capacity (0-1)", 2024, SRC[["etp26"]], ETP26_DS,
  "IEA ETP 2026 p.345 (ETP26-009), electrolysers; ai_extracted. BNEF gives 12.0% of stacks (bnef_mfg_capacity_share)")
add_ind(BN$tech, BN$stage, "bnef_mfg_capacity_share", BN$us_share, "share of world capacity (0-1)", 2024, SRC[["bnef_sc"]], BNEF_DS,
  paste0("BNEF product: ", BN$label, "; facility location; a 0 is a reported zero; China share ", round(BN$china_share, 3)))
add_ind(c("Solar", "Batteries", "Wind"), c("Assembly", "Components", "Components"), "iea_domestic_share",
  c(ev26("ETP26-028"), ev26("ETP26-030"), ev26("ETP26-033")) / 100, "share (0-1)", c("2025e", "2025e", "2024"), SRC[["etp26"]], ETP26_DS,
  c("PV modules: share of US supply met by domestic production; 2025e from Q1-Q3 trade data (ETP26-028, p.191); ai_extracted",
    "Battery cells: share of US demand met by domestic production eligible for financial support; 2025e (ETP26-030, p.192); ai_extracted",
    "Wind blades: domestic share of blade production for US demand (ETP26-033, p.236); ai_extracted"))
msm <- T$market_share_manufacturing_tbl; evna <- msm[msm$iso3c == "USA" & msm$tech == "Electric Vehicles" & msm$data_type == "raw", ]
for (i in seq_len(nrow(evna))) add_ind("Electric Vehicles", evna$supply_chain[i], paste0("iea_ev_", tolower(evna$variable[i])), evna$value[i],
  if (grepl("share|ratio", evna$variable[i])) "share/ratio" else "million vehicles", evna$Year[i], SRC[["gevo"]], "market_share_manufacturing_tbl",
  "IEA region North America (not US alone)", geography = "North America (IEA region)")

fdi <- T$cm_fdi_projects_tbl; fdu_us <- fdi[fdi$destination_iso3 == "USA", ]
FDI <- do.call(rbind, lapply(split(fdu_us, fdu_us$tech), function(s) data.frame(tech = s$tech[1], projects = nrow(s),
  capital_disclosed_usd_m = sum(s$capital_usd_m[s$capital_disclosed %in% TRUE], na.rm = TRUE),
  n_disclosed = sum(s$capital_disclosed %in% TRUE), n_cancelled_paused = sum(s$status %in% c("Cancelled", "Paused")),
  n_operational_completed = sum(s$status %in% c("Operational", "Completed")), n_announced_construction = sum(s$status %in% c("Announced", "Under Construction")),
  top_home = paste(utils::head(names(sort(table(s$home_iso3), decreasing = TRUE)), 3), collapse = ", "),
  china_parent = sum(s$china_parent %in% TRUE), yr_min = min(s$year_announced, na.rm = TRUE), yr_max = max(s$year_announced, na.rm = TRUE))))
for (i in seq_len(nrow(FDI))) with(FDI[i, ], {
  add_ind(tech, "Components/Assembly", "cmfdi_us_projects", projects, "projects", paste0(yr_min, "-", yr_max), SRC[["cmfdi"]], "cm_fdi_projects_tbl", "Foreign-parent cleantech manufacturing FDI projects in the US, all statuses")
  add_ind(tech, "Components/Assembly", "cmfdi_us_capital_disclosed_usd_m", capital_disclosed_usd_m, "USD m (announced capital, disclosed projects)", paste0(yr_min, "-", yr_max), SRC[["cmfdi"]], "cm_fdi_projects_tbl", paste0(n_disclosed, " projects with disclosed capital"))
})

MIN <- hbp_mineral_summary(mss)
fos <- mss[mss$measure %in% c("ei_production", "ei_reserves") & !mss$is_aggregate, ]; fos$mineral <- fos$tech
FOS <- hbp_mineral_summary(fos, c("ei_production", "ei_reserves"))
mshare <- mss[!is.na(mss$mineral) & !is.na(mss$mineral_demand_share) & mss$measure %in% c("iea_mineral_mining", "ei_mineral_mining", "usgs_reserves"), ]
MDS <- unique(mshare[, c("tech", "mineral", "mineral_demand_share")])
MDS <- MDS[!duplicated(MDS[, c("tech", "mineral")]), ]
for (i in seq_len(nrow(MIN))) with(MIN[i, ], {
  st <- if (grepl("refining", measure)) "Refining" else "Extraction"
  add_ind("Critical Minerals", st, paste0(measure, "_largest_share"), top1_share, "share of world (0-1)", year, SRC[[if (grepl("^iea", measure)) "iea_cm" else if (grepl("usgs", measure)) "usgs" else if (grepl("uranium", measure)) "redbook" else "ei"]],
          "major_supplier_shares_tbl", paste(mineral, measure_label, sep = ": "), geography = "World", text_value = top1)
  add_ind("Critical Minerals", st, paste0(measure, "_us_share"), us_share, "share of world (0-1)", year, SRC[[if (grepl("^iea", measure)) "iea_cm" else if (grepl("usgs", measure)) "usgs" else if (grepl("uranium", measure)) "redbook" else "ei"]],
          "major_supplier_shares_tbl", paste0(mineral, if (!us_listed) ": US not itemised in the source (not a zero)" else ""), text_value = mineral)
})

wv <- merge(T$iea_pathways_values_tbl, T$iea_pathways_series_tbl[, c("id", "label", "unit")], by.x = "series", by.y = "id")
CAPW <- wv[wv$series %in% c("cap_solar", "cap_wind", "cap_nuclear", "cap_battery", "cap_geothermal") & wv$year %in% c(2024, 2035, 2050), ]
CAP_TECH <- c(cap_solar = "Solar", cap_wind = "Wind", cap_nuclear = "Nuclear", cap_battery = "Batteries", cap_geothermal = "Geothermal")
for (i in seq_len(nrow(CAPW))) with(CAPW[i, ], add_ind(CAP_TECH[[series]], "Deployment", paste0("weo_world_capacity_gw_", scenario), value, "GW", year,
  SRC[["weo"]], "iea_pathways_values_tbl", label, geography = "World"))

INDT <- do.call(rbind, IND)
INDT$tech <- as.character(INDT$tech)
INDT <- INDT[order(match(INDT$tech, c(TECHS, "Critical Minerals")), match(INDT$stage, HB_STAGE_ORDER), INDT$indicator), ]
cat("  indicator rows: ", nrow(INDT), "\n", sep = "")

# AIB trade-network node shares (US share of the AIB coalition's observed imports of each node).
OBS$tech_mapped <- unname(HBP_NODE_TECH[OBS$techs])
nodes <- unique(OBS[, c("node_id", "node_label", "techs", "tech_mapped", "node_stage", "demand_usd")])
top_n <- OBS[OBS$rank == 1, c("node_id", "exporter_iso", "share")]; names(top_n)[2:3] <- c("largest_exporter", "largest_share")
us_n <- OBS[OBS$exporter_iso == "USA", c("node_id", "share", "rank", "supply_usd")]; names(us_n)[2:4] <- c("us_share", "us_rank", "us_supply_usd")
cn_n <- OBS[OBS$exporter_iso == "CHN", c("node_id", "share")]; names(cn_n)[2] <- "china_share"
NODE <- Reduce(function(a, b) merge(a, b, by = "node_id", all.x = TRUE), list(nodes, top_n, us_n, cn_n))
NODE <- NODE[order(NODE$tech_mapped, NODE$node_stage, -NODE$demand_usd), ]

# ---------------------------------------------------------------------------------------------------------------
# 4. Facts (FACT-2000..)
# ---------------------------------------------------------------------------------------------------------------
# IEA ETP 2026 facts, one per technology (FACT-2018 Solar, 2042 Wind, 2070 Batteries, 2137 Green Hydrogen; ids kept from ETP 2024)
ETP26_FACT <- list(
  Solar = list(statement = sprintf("%sIn 2024 BNEF put the United States at %s of world solar module manufacturing capacity (China %s), %s of cells, 0%% of wafers and %s of polysilicon. IEA ETP 2026 estimates that domestic production met around %s%% of US module supply in 2023 and around half (%s%%) in 2025e.",
                                       GC_TXT("Solar", "Modules", "solar module"), bpc(bns("Solar", "modules")), bpc(bns("Solar", "modules", "china_share")), bpc(bns("Solar", "cells"), 2), bpc(bns("Solar", "polysilicon")), ev26("ETP26-027"), ev26("ETP26-028")),
               value = round(100 * gcs("Solar", "Modules"), 2), unit = "% of world module manufacturing capacity (US, GCIM 2025)", period = "2023-2025e", geography = "United States; China",
               location = "BNEF Figures 1 and 3; ETP 2026 p. 191 (Figure 4.6)", record = "BNEF Solar | modules, cells, wafers, polysilicon; ETP26-027; ETP26-028",
               caveats = "Capacity share from BNEF (subscription; check redistribution). The wafer 0% is a reported zero. 2025e is estimated by IEA from trade data for the first three quarters."),
  Wind = list(statement = sprintf("%sIn 2024 BNEF put the United States at %s of world wind nacelle manufacturing capacity (China %s). IEA ETP 2026 puts the domestic share of blade production for US wind demand at %s%% in 2024, with Mexico supplying about %s%% of US blade demand. Turbine prices averaged around USD %s million per MW in the United States and Europe in 2025, against USD %s million per MW in China.",
                                  GC_TXT("Wind", "Nacelles", "wind nacelle"), bpc(bns("Wind", "nacelles")), bpc(bns("Wind", "nacelles", "china_share")), ev26("ETP26-033"), ev26("ETP26-035"), formatC(ev26("ETP26-055"), format = "f", digits = 1), formatC(ev26("ETP26-056"), format = "f", digits = 2)),
              value = round(100 * gcs("Wind", "Nacelles"), 2), unit = "% of world nacelle manufacturing capacity (US, GCIM 2025)", period = "2024 (prices 2025)", geography = "United States; Mexico; China",
              location = "pp. 235-236 (Chapter 5, Wind); p. 335 (Chapter 7, Wind turbines)", record = "ETP26-033; ETP26-035; ETP26-055; ETP26-056",
              caveats = "Capacity share from BNEF Energy Transition Supply Chains 2025 (subscription; check redistribution). Turbine figures are prices (BNEF, via IEA), not production costs."),
  Batteries = list(statement = sprintf("%sIn 2024 BNEF put the United States at %s of world lithium-ion cell manufacturing capacity (China %s), %s of cathode and %s of anode capacity. IEA ETP 2026 puts China at roughly %s%% of global cell capacity, while the European Union and the United States together held about %s%% of global cell production. Domestic production eligible for financial support met almost %s%% of US cell demand in 2024 and %s%% in 2025e, and US cell production is expected to have been almost %s%% more expensive than Chinese production in 2025 even after IRA support.",
                                       GC_TXT("Batteries", "Cells", "battery cell"), bpc(bns("Batteries", "cells")), bpc(bns("Batteries", "cells", "china_share")), bpc(bns("Batteries", "cathode"), 2), bpc(bns("Batteries", "anode"), 2),
                                       ev26("ETP26-016"), ev26("ETP26-021"), ev26("ETP26-029"), ev26("ETP26-030"), ev26("ETP26-049")),
                   value = round(100 * gcs("Batteries", "Cells"), 2), unit = "% of world cell manufacturing capacity (US, GCIM 2025)", period = "2024-2025e", geography = "United States; China; European Union",
                   location = "p. 272; p. 340; p. 192 (Figure 4.7); p. 248 (Box 5.5)", record = "ETP26-016; ETP26-021; ETP26-029; ETP26-030; ETP26-049",
                   caveats = "Capacity shares from BNEF (subscription; check redistribution). The 15% production share is EU and US combined. The domestic share counts production eligible for financial support (p.192 wording). The 10% cost gap is after IRA support including the 45X credit."),
  `Green Hydrogen` = list(statement = sprintf("GCIM has no 2025 electrolyser capacity by economy. In 2024 BNEF put the United States at %s of world electrolyser stack manufacturing capacity (China %s). IEA ETP 2026 puts the US at %s%% of global electrolyser manufacturing capacity in 2024, against nearly %s%% for China and %s%% for Europe.", bpc(bns("Green Hydrogen", "electrolyser stacks")), bpc(bns("Green Hydrogen", "electrolyser stacks", "china_share")), ev26("ETP26-009"), ev26("ETP26-010"), ev26("ETP26-011")),
                          value = round(100 * bns("Green Hydrogen", "electrolyser stacks"), 2), unit = "% of world electrolyser stack manufacturing capacity (US, BNEF 2024)", period = "2024", geography = "United States",
                          location = "p. 345 (Chapter 7, Electrolysers)", record = "BNEF Green Hydrogen | electrolyser stacks; ETP26-009; ETP26-010; ETP26-011", caveats = "Capacity, not output. BNEF 12.0% (stacks) and IEA 10% (electrolysers) differ in scope and source; consistent within rounding."))
FACTS <- list(); fid <- 1999L
add_fact <- function(tech, section, statement, value, unit, period, src, location, dataset, record, caveats = "",
                     geography = "United States", headline = FALSE, status = "repository_computed") {
  fid <<- fid + 1L; id <- sprintf("FACT-%04d", fid)
  FACTS[[length(FACTS) + 1]] <<- data.frame(fact_id = id, chapter = CH, statement = statement, value = as.character(value), unit = unit,
    geography = geography, period = as.character(period), primary_source_id = src, source_location = location, dataset = dataset,
    record_id = record, verification_status = status, caveats = caveats, exhibit_ids = "", headline = if (headline) "yes" else "",
    tech = tech, section = section, stringsAsFactors = FALSE)
  invisible(id)
}
stg <- function(s) tolower(HB_STAGE_LABEL[[s]])
BASKET_CAV <- "Stage values use the NEIS HS6 basket for the technology x stage; baskets can include multi-use codes and overlap other technologies, so values are not additive across technologies."
HEAD_CELLS <- c("Batteries|Assembly", "Solar|Components", "Electric Grid|Components", "Electric Vehicles|Assembly", "Wind|Components", "Nuclear|Extraction")
for (tech in TECHS) {
  for (s in HBP_TRADE_STAGES) {
    r <- TCW[TCW$tech == tech & TCW$stage == s, ]
    if (nrow(r)) {
      add_fact(tech, "competitiveness", sprintf("In 2024 the United States exported %s of %s %s goods, %s of world exports of the basket.",
        hbp_usd(r$exports), tech, stg(s), hbp_pct(r$market_share)), signif(r$exports, 4), "USD", 2024, SRC[["comtrade"]],
        sprintf("Comtrade HS6 basket %s x %s; Atlas HS92 export share", tech, s), "trade_concentration_tbl", sprintf("USA|%s|%s|exports,market_share", tech, s), BASKET_CAV)
      add_fact(tech, "concentration", sprintf("The largest exporter of %s %s goods in 2024 was %s with %s of world exports (second: %s, %s); the export HHI across reporters was %s.",
        tech, stg(s), r$top_iso3, hbp_pct(r$top_share), r$second_iso3, hbp_pct(r$second_share), formatC(r$HHI, format = "f", digits = 3)),
        signif(r$top_share, 3), "share of world exports", 2024, SRC[["atlas"]], sprintf("Atlas HS92 6-digit exports, basket %s x %s", tech, s),
        "trade_concentration_tbl", sprintf("WLD|%s|%s|market_share,HHI", tech, s), paste(BASKET_CAV, "Exports measure trade, not production; HHI excludes HKG re-exports."), geography = "World")
    }
    q <- cie[cie$tech == tech & cie$stage == s, ]
    if (nrow(q)) {
      add_fact(tech, "imports", sprintf("In the 12 months %s the United States imported %s of %s %s goods from %d countries; the largest source was %s (%s) and China supplied %s.",
        WIN, hbp_usd(q$imports_usd), tech, stg(s), q$n_suppliers, q$top_supplier_iso3, hbp_pct(q$top_supplier_share), hbp_pct(q$china_share)),
        signif(q$imports_usd, 4), "USD", WIN, SRC[["comtrade"]], sprintf("Comtrade monthly reporter-partner flows, basket %s x %s", tech, s),
        "current_import_exposure_tbl", sprintf("USA|%s|%s|%s", tech, s, q$current_basis),
        paste(BASKET_CAV, if (q$import_source == "mirror") "Mirror (partner-reported) data." else "US-reported monthly imports."),
        headline = paste(tech, s, sep = "|") %in% HEAD_CELLS)
    }
  }
  a <- invA[invA$tech == tech, ]
  if (nrow(a)) {
    for (s in intersect(c("Deployment", "Assembly", "Refining"), a$supply_chain)) {
      b <- a[a$supply_chain == s & !is.na(a$value), ]; b <- b[order(b$Year), ]
      lab <- if (s == "Assembly") "manufacturing (components and assembly) investment" else if (s == "Refining") "critical-mineral refining investment attributed to the technology" else "deployment investment"
      add_fact(tech, "investment", sprintf("Clean Investment Monitor records %s in US %s for %s in %d (2024 dollars), against %s in %d; the %d-%d total is %s.",
        paste0("USD ", formatC(b$value[nrow(b)], format = "f", digits = 2), " billion"), lab, tech, b$Year[nrow(b)],
        paste0("USD ", formatC(b$value[1], format = "f", digits = 2), " billion"), b$Year[1], b$Year[1], b$Year[nrow(b)],
        paste0("USD ", formatC(sum(b$value, na.rm = TRUE), format = "f", digits = 1), " billion")),
        round(b$value[nrow(b)], 3), "USD bn (2024$), actual investment", paste0(b$Year[1], "-", b$Year[nrow(b)]), SRC[["cim"]],
        "CIM investment by technology and segment", "investment_momentum_tbl", sprintf("USA|%s|%s|Annual Investment", tech, s),
        paste("Actual investment (CIM), not announcements.", if (s == "Assembly") "The same manufacturing amount is replicated onto Components and Assembly in the NEIS table; counted once here." else "",
              if (s == "Refining") "Refining capex is split between Batteries and Electric Vehicles in the NEIS table." else ""),
        headline = tech %in% c("Batteries", "Solar") && s == "Assembly")
    }
  }
  tr <- TRL[TRL$tech == tech, ]
  if (nrow(tr)) add_fact(tech, "innovation", sprintf("Mean technology readiness of IEA Clean Energy Technology Guide items mapped to %s ranges from TRL %.1f (%s) to TRL %.1f (%s) across the six stages in 2025.",
    tech, min(tr$trl_2025), tr$stage[which.min(tr$trl_2025)], max(tr$trl_2025), tr$stage[which.max(tr$trl_2025)]),
    paste(round(range(tr$trl_2025), 1), collapse = "-"), "TRL (1-11)", 2025, SRC[["guide"]], "Guide items mapped to tech x stage", "technological_readiness_tbl",
    sprintf("%s|all stages|TRL 2025", tech), "Global readiness, not US-specific; stages without mapped items carry the technology-wide mean; a TRL above 9 denotes post-TRL-9 adoption stages.", geography = "World")
  pt <- iu[iu$tech == tech & iu$variable == "US patent grants (fractional, inventor country)", ]
  ps <- iu[iu$tech == tech & iu$variable == "Share of world US patent grants", ]
  pg <- iu[iu$tech == tech & iu$variable == "Patent growth (log, recent vs five years earlier)", ]
  if (nrow(pt)) add_fact(tech, "innovation", sprintf("US-resident inventors received %s fractional US utility patent grants in %s technology classes in 2023-2025, %s of all such grants (log change versus 2018-2020: %s).",
    formatC(pt$value, format = "f", digits = 0, big.mark = ","), tech, hbp_pct(ps$value), if (nrow(pg)) formatC(pg$value, format = "f", digits = 2) else HB_MISSING_LABEL),
    round(pt$value), "fractional patent grants", "2023-2025", SRC[["uspto"]], "USPTO ODP grants, CPC Y02/Y04S groups for the technology", "innovation_theme.csv",
    sprintf("United States|%s|US patent grants", tech), "USPTO grants have a home bias for US inventors; shares are of US grants, not world patenting.")
  rd <- RDD_US[RDD_US$tech == tech, ]
  if (nrow(rd) && tech %in% HB_PRIORITY_TECH) add_fact(tech, "innovation", sprintf("Public energy RD&D for %s is %s for the United States in the IEA RD&D database for 2022-2024 because the United States has not reported to the IEA RD&D survey since 2015.",
    tech, if (is.na(rd$value[1])) "not available" else formatC(rd$value[1], format = "f", digits = 0)), if (is.na(rd$value[1])) "NA" else rd$value[1], "USD m (constant)", "2022-2024",
    SRC[["rdd"]], "RDDPUBLIC, technology's IEA codes", "innovation_theme.csv", sprintf("United States|%s|Public RD&D", tech), "Data gap: US federal RD&D by technology must come from agency budgets.")
  f <- FDI[FDI$tech == tech, ]
  if (nrow(f)) add_fact(tech, "investment", sprintf("The CM-FDI dataset lists %d foreign-parent %s manufacturing-related projects in the United States announced %d-%d, with USD %s million of disclosed capital across %d projects; %d are operational or completed, %d announced or under construction and %d cancelled or paused (largest home countries: %s).",
    f$projects, tech, f$yr_min, f$yr_max, formatC(f$capital_disclosed_usd_m, format = "f", digits = 0, big.mark = ","), f$n_disclosed, f$n_operational_completed,
    f$n_announced_construction, f$n_cancelled_paused, f$top_home), f$projects, "projects", paste0(f$yr_min, "-", f$yr_max), SRC[["cmfdi"]],
    "CM-FDI project export, destination USA", "cm_fdi_projects_tbl", sprintf("destination USA|%s", tech),
    "Foreign-parent projects only; announced capital is not spending; statuses as recorded in the dataset.", headline = tech == "Batteries")
  l <- lc[lc$tech == tech & lc$variable == "lcoe_25", ]
  if (nrow(l) && any(l$iso3c == "USA")) add_fact(tech, "competitiveness", sprintf("BNEF's 2025 levelized cost of electricity for %s is USD %.0f/MWh in the United States, against %s.",
    tech, l$value[l$iso3c == "USA"], paste(sprintf("%s USD %s", l$iso3c[l$iso3c != "USA"], ifelse(is.nan(l$value[l$iso3c != "USA"]) | is.na(l$value[l$iso3c != "USA"]), "n/a", sprintf("%.0f", l$value[l$iso3c != "USA"]))), collapse = ", ")),
    round(l$value[l$iso3c == "USA"], 1), "USD/MWh (real 2025)", 2025, SRC[["bnef_lcoe"]], "BNEF LCOE Data Viewer, Mid scenario", "lcoe_competitiveness_tbl",
    sprintf("USA|%s|lcoe_25", tech), "BNEF subscription data: check redistribution before publishing values. LCOE is a deployment cost, not a manufacturing cost.")
  et <- ETP26_FACT[[tech]]
  if (!is.null(et)) add_fact(tech, "production", paste0(et$statement, if (tech %in% names(LATEST)) LATEST[[tech]] else ""), et$value, et$unit, et$period, if (tech == "Green Hydrogen") SRC[["bnef_sc"]] else SRC[["cim"]], et$location, ETP26_DS, et$record,
    paste(et$caveats, "Also cites IEA ETP 2026 (SRC-2018); ETP values were extracted by an AI agent from the report; check against the cited pages."), geography = et$geography, headline = tech == "Solar", status = "ai_extracted")
  wu <- WEOUS[WEOUS$tech == tech, ]
  if (nrow(wu)) add_fact(tech, "demand", sprintf("In the IEA WEO 2025 Current Policies Scenario, US electricity generation from %s goes from %.0f TWh in 2024 to %.0f TWh in 2035 (system total %.0f TWh in 2035).",
    tolower(tech), wu$twh_2024, wu$twh_2035, wu$system_twh), wu$twh_2035, "TWh", "2024-2035", SRC[["weo_us"]], "WEO 2025 free dataset, United States, Current Policies",
    "deployment_need_measures_tbl", sprintf("USA|%s|output_growth", tech), "Scenario projection, not a forecast. IEA WEO free dataset licence CC BY-NC-SA 4.0.",
    headline = tech == "Solar")
  cw <- CAPW[CAPW$series %in% names(CAP_TECH)[CAP_TECH == tech], ]
  if (nrow(cw)) { g <- function(sc, y) cw$value[cw$scenario == sc & cw$year == y][1]
    add_fact(tech, "demand", sprintf("World %s rises from %s GW in 2024 to %s GW in 2035 under IEA Current Policies, %s GW under Stated Policies and %s GW under Net Zero Emissions (WEO 2025).",
      tolower(cw$label[1]), hb_fmt(g("historical", 2024)), hb_fmt(g("current", 2035)), hb_fmt(g("stated", 2035)), hb_fmt(g("nze", 2035))),
      g("stated", 2035), "GW", "2024-2035", SRC[["weo"]], "WEO 2025 Annex A World, installed capacity", "iea_pathways_values_tbl",
      sprintf("WLD|%s|2024,2035", cw$series[1]), "Scenario projections. IEA WEO free dataset licence CC BY-NC-SA 4.0.", geography = "World") }
  b <- bn[bn$tech == tech, ]
  if (nrow(b) == 2) add_fact(tech, "demand", sprintf("BNEF's New Energy Outlook 2024 (ETS scenario) puts US %s energy demand at %s PJ in 2024 and %s PJ in 2035.",
    tolower(tech), hb_fmt(b$value[b$variable == "X2024"]), hb_fmt(b$value[b$variable == "X2035"])), b$value[b$variable == "X2035"], "PJ", "2024-2035",
    SRC[["bnef_neo"]], "NEO 2024 country energy demand", "future_demand_tbl", sprintf("USA|%s|BNEF X2024,X2035", tech), "BNEF subscription data; scenario projection.")
  sm <- sam[sam$tech == tech, ]
  if (nrow(sm)) add_fact(tech, "market", sprintf("BCG's market-sizing estimate of the US serviceable addressable market for %s, as recorded in the NEIS table, is %s.",
    tech, paste(sprintf("%s USD %s bn", sm$seg, hb_fmt(sm$value)), collapse = "; ")), paste(sm$value, collapse = ";"), "USD bn (2020-2050 as recorded)", "2020-2050",
    SRC[["bcg"]], "BCG market size workbook (Market Size for Technology and Supply Chain.xlsx)", "future_demand_tbl", sprintf("USA|%s|SAM", tech),
    "Proprietary BCG estimate; period definition (cumulative or annual) and segment boundaries must be checked against the source before use; segments are BCG's, not the six stages.")
  md <- MDS[MDS$tech == tech, ]
  if (nrow(md) && tech %in% c("Batteries", "Electric Vehicles", "Electric Grid", "Solar", "Wind", "Green Hydrogen")) add_fact(tech, "structure",
    sprintf("In the NEIS mapping of the IEA Critical Minerals Dataset (base year 2025), %s accounts for %s.", tech,
      paste(sprintf("%s of %s demand", hbp_pct(md$mineral_demand_share), tolower(md$mineral)), collapse = ", ")),
    paste(round(md$mineral_demand_share, 3), collapse = ";"), "share of mineral demand", 2025, SRC[["iea_cm"]], "Demand by technology, base year 2025",
    "major_supplier_shares_tbl", sprintf("%s|mineral_demand_share", tech), "IEA end-use categories are mapped to AIB technologies by NEIS; Batteries here is stationary storage, EVs carry vehicle batteries.", geography = "World")
}
# EV-specific
gv <- function(v) ev$value[ev$variable == v][1]
add_fact("Electric Vehicles", "demand", sprintf("US electric car sales were %s in 2025 (%s%% of new car sales), with a stock of %s; the IEA Global EV Outlook 2026 Stated Policies Scenario projects %s sales (%s%% share) and a stock of %s in 2035.",
  hb_fmt(gv("sales_2025")), gv("share_2025"), hb_fmt(gv("stock_2025")), hb_fmt(gv("sales_2035")), gv("share_2035"), hb_fmt(gv("stock_2035"))), gv("sales_2025"), "vehicles", "2025-2035",
  SRC[["gevo"]], "GEVO 2026 EV data by country, United States, cars", "future_demand_tbl", "USA|Electric Vehicles|sales/share/stock",
  sprintf("The NEIS deployment-need table records a different scenario for the same outlook: %s (Current Policies).", dg$context[dg$measure == "ev_share_growth"]), headline = TRUE)
gn <- function(v) evna$value[evna$variable == v][1]
add_fact("Electric Vehicles", "production", sprintf("North America (IEA region) produced %s million EVs and bought %s million in 2024, %s of world EV production (net export ratio %s).",
  formatC(gn("Domestic.Production"), format = "f", digits = 2), formatC(gn("Domestic.sales"), format = "f", digits = 2), hbp_pct(gn("market_share")), formatC(gn("net_export_ratio"), format = "f", digits = 2)),
  gn("Domestic.Production"), "million vehicles", 2024, SRC[["gevo"]], "IEA Global EV Outlook, EV production and sales by region", "market_share_manufacturing_tbl",
  "North America|Electric Vehicles|2024", "Regional value (United States, Canada, Mexico), not US alone.", geography = "North America (IEA region)")
# GCIM capacity with clear units
for (tech in c("Solar", "Wind", "Electric Vehicles")) for (s in c("Components", "Assembly")) {
  o <- invC[invC$tech == tech & invC$supply_chain == s & grepl("Operating", invC$variable), ]; p <- invC[invC$tech == tech & invC$supply_chain == s & grepl("Pipeline", invC$variable), ]
  if (nrow(o)) add_fact(tech, "production", sprintf("Clean Investment Monitor records %s of operating US %s %s capacity and %s in the pipeline (%d).",
    paste(hb_fmt(o$value), cap_unit(tech, s)), tech, stg(s), paste(hb_fmt(p$value), cap_unit(tech, s)), o$Year), signif(o$value, 4), cap_unit(tech, s), o$Year, SRC[["cim"]],
    "GCIM mfg_ind_capacity sheet via the NEIS investment table: operating = 'Current operational capacity'; pipeline = yet to come online + under construction + announced",
    "investment_momentum_tbl", sprintf("USA|%s|%s|Operating/Pipeline Capacity", tech, s),
    paste("Raw summed nameplate capacity over products in the stage; product units should be checked against the CIM facility sheet before publication.",
          if (tech == "Solar" && s == "Components") "Components sums cell and wafer capacity (GCIM products 'Cells' and 'Wafers'); it does not include modules, which are the Assembly stage (next fact)." else if (tech == "Solar" && s == "Assembly") "Assembly is module capacity only (GCIM product 'Modules')." else ""))
}
# Battery chain (pilot inputs: observed GCIM capacity and Comtrade imports only)
cl <- PIL$cells
add_fact("Batteries", "production", sprintf("Clean Investment Monitor (Q4-2025 data) records %s GWh/yr of US battery cell capacity in operation, %s GWh/yr built but not yet online, %s GWh/yr under construction and %s GWh/yr announced.",
  hb_fmt(cl$existing_operational), hb_fmt(cl$existing_not_yet_online), hb_fmt(cl$committed_under_construction), hb_fmt(cl$announced)), round(cl$existing_operational, 1), "GWh/yr", "Q4 2025",
  SRC[["cim"]], "CIM facility sheet (mfg_ind_capacity), Batteries / Cells", "outputs/portfolio/pilot_us/graphite/gcim_us_cell_capacity.csv", "US|Batteries|Cells",
  "Nameplate capacity; status groups as defined by CIM. Differs from the NEIS investment table's raw stage sum (see caveats).", headline = TRUE)
ga <- PIL$gcap[PIL$gcap$Product == "EAM", ]; gg <- PIL$gcap[PIL$gcap$Product == "Graphite", ]
add_fact("Batteries", "production", sprintf("US electrode active material (cathode plus anode) capacity in operation is %s kt/yr against %s kt/yr in China; a further %s kt/yr is under construction in the United States (CIM).",
  hb_fmt(ga$existing_operational[ga$Country == "US"]), hb_fmt(ga$existing_operational[ga$Country == "China"]), hb_fmt(ga$committed_under_construction[ga$Country == "US"])),
  round(ga$existing_operational[ga$Country == "US"], 1), "kt/yr", "Q4 2025", SRC[["cim"]], "CIM facility sheet, Batteries / EAM", "outputs/portfolio/pilot_us/graphite/gcim_capacity_graphite.csv", "US,China|Batteries|EAM",
  "CIM does not separate cathode from anode material.")
add_fact("Critical Minerals", "production", sprintf("CIM records %s t/yr of US graphite capacity in operation against %s t/yr in China, with %s t/yr under construction in the United States.",
  hb_fmt(gg$existing_operational[gg$Country == "US"]), hb_fmt(gg$existing_operational[gg$Country == "China"]), hb_fmt(gg$committed_under_construction[gg$Country == "US"])),
  round(gg$existing_operational[gg$Country == "US"]), "t/yr", "Q4 2025", SRC[["cim"]], "CIM facility sheet, Critical Minerals / Graphite", "outputs/portfolio/pilot_us/graphite/gcim_capacity_graphite.csv", "US,China|Graphite",
  "CIM does not distinguish natural, synthetic and anode-grade graphite.")
gi <- PIL$gimp; gic <- gi[gi$partner_class == "adversary", ]
for (k in seq_len(nrow(gic))) add_fact("Critical Minerals", "imports", sprintf("In 2024 China supplied %s of the value (%s of tonnage) of US imports under HS %s (total USD %s).",
  hbp_pct(gic$share_usd[k]), hbp_pct(gic$share_t[k]), gic$cmd_code[k], hb_fmt(gic$usd_all[k])), round(gic$share_usd[k], 3), "share of import value", 2024, SRC[["comtrade"]],
  sprintf("Comtrade US imports 2024, HS %s, all partners", gic$cmd_code[k]), "outputs/portfolio/pilot_us/graphite/us_graphite_import_split_2024.csv", sprintf("USA|HS%s|2024", gic$cmd_code[k]),
  "The pilot's 'adversary' class is China (plus any other coercive-state partners listed); the file's partner classes are a NEIS classification.")
mi <- PIL$mimp; mic <- mi[mi$partner_class == "adversary", ]
for (k in seq_len(nrow(mic))) add_fact(if (mic$cmd_code[k] == "850511") "Electric Vehicles" else "Critical Minerals", "imports", sprintf("In 2024 the 'adversary' partner class (China and other coercive states in the NEIS list) supplied %s of the value of US imports under HS %s (total USD %s).",
  hbp_pct(mic$share_usd[k]), mic$cmd_code[k], hb_fmt(mic$usd_all[k])), round(mic$share_usd[k], 3), "share of import value", 2024, SRC[["comtrade"]],
  sprintf("Comtrade US imports 2024, HS %s, all partners", mic$cmd_code[k]), "outputs/portfolio/pilot_us/magnets/us_magnet_import_split_2024.csv", sprintf("USA|HS%s|2024", mic$cmd_code[k]),
  "HS 850511 is permanent magnets of metal (all types, not only NdFeB); partner class is a NEIS classification.", headline = mic$cmd_code[k] == "850511")
# Minerals
MIN_NAME <- c(Lithium = "lithium", Nickel = "nickel", Cobalt = "cobalt", Graphite = "graphite", Copper = "copper", `Rare Earths` = "magnet rare earth elements",
              Manganese = "manganese", PGMs = "platinum-group metals", Zinc = "zinc", Uranium = "uranium")
for (i in seq_len(nrow(MIN))) with(MIN[i, ], {
  what <- switch(measure, iea_mineral_mining = "mine production", ei_mineral_mining = "mine production", iea_mineral_refining = "refined production",
                 usgs_reserves = "reserves", uranium_mine_production = "mine production", uranium_resources = "identified recoverable resources (<USD 260/kgU)")
  srck <- if (grepl("^iea", measure)) "iea_cm" else if (grepl("usgs", measure)) "usgs" else if (grepl("uranium", measure)) "redbook" else "ei"
  usp <- if (us_listed) sprintf("the United States %s (%s %s)", hbp_pct(us_share), hb_fmt(us_value), unit) else "the United States is not itemised in the source table"
  add_fact("Critical Minerals", if (measure %in% c("usgs_reserves", "uranium_resources")) "production" else "concentration",
    sprintf("World %s of %s (%s): %s %s, %s %s, %s %s; %s.", what, if (mineral %in% names(MIN_NAME)) MIN_NAME[[mineral]] else tolower(mineral), year, top1, hbp_pct(top1_share), top2, hbp_pct(top2_share), top3, hbp_pct(top3_share), usp),
    signif(top1_share, 3), "share of world", year, SRC[[srck]], measure_label, "major_supplier_shares_tbl", sprintf("%s|%s", measure, mineral),
    paste(if (!us_listed) "Not itemised is not zero: the source lists major producers and a rest-of-world remainder." else "",
          if (measure == "iea_mineral_refining" && mineral == "Graphite") "Battery-grade graphite." else ""), geography = "World",
    headline = (measure == "iea_mineral_refining" && mineral %in% c("Graphite", "Rare Earths")) || (measure == "usgs_reserves" && mineral == "Lithium"))
})
for (i in seq_len(nrow(FOS))) with(FOS[i, ], add_fact(mineral, "concentration", sprintf("World %s of %s (%s): %s %s, %s %s, %s %s; the United States %s.",
  if (measure == "ei_production") "production" else "proved reserves", tolower(mineral), year, top1, hbp_pct(top1_share), top2, hbp_pct(top2_share), top3, hbp_pct(top3_share),
  if (us_listed) sprintf("%s (%s %s)", hbp_pct(us_share), hb_fmt(us_value), unit) else "is not itemised"), signif(if (us_listed) us_share else top1_share, 3), "share of world", year,
  SRC[["ei"]], measure_label, "major_supplier_shares_tbl", sprintf("%s|%s", measure, mineral), if (measure == "ei_reserves") "Reserves at end-2020 (latest in the EI series used)." else "", geography = "World"))
cmp <- hbp_raw(T$critical_minerals_production_tbl, "USA"); cmp0 <- cmp[cmp$value == 0 & cmp$sub_sector == "All", ]
if (nrow(cmp0)) add_fact("Critical Minerals", "production", sprintf("The EI Statistical Review mineral sheets used by NEIS record zero 2025 US mine production for %s.",
  paste(sub(" Production", "", cmp0$variable), collapse = ", ")), "0", "thousand tonnes", 2025, SRC[["ei"]], "EI mineral P-R sheets", "critical_minerals_production_tbl",
  "USA|Production|zero rows", "Treat with caution: USGS MCS 2026 reports some US nickel and cobalt output from the Eagle mine and byproduct refining; zeros may reflect withheld data. Verify before use.",
  status = "repository_computed")
# Mineral demand projections (IEA CM 2026, STEPS)
md1 <- T$iea_pathways_minerals_tbl; md1 <- md1[md1$sheet == "1" & md1$scenario == "stated", ]
for (mn in c("Lithium", "Nickel", "Cobalt", "Copper", "Graphite (all grades: natural and synthetic)", "Magnet rare earth elements")) {
  a <- md1[md1$mineral == mn & md1$tech == "Total energy technologies", ]; t0 <- md1[md1$mineral == mn & md1$tech == "Total demand", ]
  if (!nrow(a)) next
  v <- function(d, y) d$kt[d$year == y][1]
  add_fact("Critical Minerals", "demand", sprintf("IEA Stated Policies: world %s demand from clean energy technologies rises from %s kt in 2025 (%s of total demand) to %s kt in 2035 and %s kt in 2040.",
    tolower(sub(" \\(.*", "", mn)), hb_fmt(v(a, 2025)), hbp_pct(v(a, 2025) / v(t0, 2025)), hb_fmt(v(a, 2035)), hb_fmt(v(a, 2040))), v(a, 2035), "kt", "2025-2040",
    SRC[["iea_cm"]], "IEA Critical Minerals Dataset 2026, demand sheet 1, Stated Policies", "iea_pathways_minerals_tbl", sprintf("sheet1|%s|stated", mn),
    "Scenario projection.", geography = "World", headline = mn == "Lithium")
}
# AIB node facts for grid equipment, magnets/motors and nuclear
for (tech in c("Electric Grid", "Electric Vehicles", "Nuclear", "Solar", "Wind", "Batteries", "Green Hydrogen")) {
  nd <- NODE[NODE$tech_mapped %in% tech & !is.na(NODE$us_share), ]
  nd <- utils::head(nd[order(-nd$demand_usd), ], if (tech %in% c("Electric Grid")) 6 else 3)
  for (k in seq_len(nrow(nd))) with(nd[k, ], add_fact(tech, "competitiveness", sprintf("The United States supplied %s of the AIB coalition's observed imports of %s (USD %s in total; US rank %d; largest supplier %s with %s; China %s).",
    hbp_pct(us_share), tolower(node_label), hb_fmt(demand_usd), us_rank, largest_exporter, hbp_pct(largest_share), hbp_pct(china_share)), round(us_share, 3),
    "share of coalition imports", "AIB reference trade year", SRC[["comtrade"]], sprintf("AIB trade-network node %s", node_id), "aib_observed_supply.csv", sprintf("node|%s", node_id),
    "Share of imports by the AIB coalition (allied demand scope, including the United States as an importer); excludes domestic supply. Node HS mapping per the AIB dictionary.", geography = "AIB coalition"))
}
FACTT <- do.call(rbind, FACTS)
cat("  facts: ", nrow(FACTT), "\n", sep = "")

# ---------------------------------------------------------------------------------------------------------------
# 5. Evidence (EVID-1100..1199) from Evidence Base study YAMLs
# ---------------------------------------------------------------------------------------------------------------
ydir <- file.path(root, "data", "evidence_base", "studies")
yfs <- sort(list.files(ydir, "\\.yml$", full.names = TRUE))
one <- function(x) if (is.null(x)) "" else paste(unlist(x), collapse = "; ")
fin <- list()
for (f in yfs) {
  y <- yaml::read_yaml(f, handlers = list(int = as.numeric)); s <- y[["study"]]
  pcs <- y[["policy_cases"]]; ees <- y[["effect_estimates"]]
  for (fi in y[["findings"]]) {
    pc <- Filter(function(p) identical(p[["policy_case_id"]], fi[["policy_case_id"]]), pcs)
    ee <- Filter(function(e) identical(e[["finding_id"]], fi[["finding_id"]]), ees)
    est <- if (length(ee)) paste(Filter(nzchar, c(one(ee[[1]][["estimate"]]), one(ee[[1]][["unit"]]),
                                                  if (!is.null(ee[[1]][["outcome_measure"]])) paste0("(", one(ee[[1]][["outcome_measure"]]), ")") else "")), collapse = " ") else ""
    au <- unlist(s[["authors"]]); au <- if (length(au) > 3) paste0(au[1], " et al.") else paste(au, collapse = "; ")
    fin[[length(fin) + 1]] <- data.frame(study_id = s[["study_id"]], finding_id = one(fi[["finding_id"]]),
      study_technologies = paste(unlist(s[["technologies"]]), collapse = ";"), relevance = one(fi[["relevance"]]),
      verification_status = one(fi[["verification_status"]]), causal_designation = one(fi[["causal_designation"]]),
      research_question = one(fi[["research_question"]]), principal_result = one(fi[["principal_result"]]),
      conditions = one(fi[["conditions"]]), limitations = one(fi[["limitations"]]), source_location = one(fi[["source_location"]]),
      outcome = one(fi[["outcome_id"]]), program = if (length(pc)) one(pc[[1]][["program"]]) else "",
      country = if (length(pc)) one(pc[[1]][["country"]]) else one(s[["countries"]]),
      period = one(s[["study_period"]]), design = one(s[["primary_design"]]), estimate = est,
      authors = au, year = one(s[["year"]]), title = one(s[["title"]]), venue = one(s[["journal_or_publisher"]]),
      doi = one(s[["doi"]]), url = one(s[["url"]]), stringsAsFactors = FALSE)
  }
}
FIN <- do.call(rbind, fin)
NPER <- c(stats::setNames(as.list(rep(6, 6)), HB_PRIORITY_TECH), list(`Critical Minerals` = 8, Geothermal = 2, `Green Hydrogen` = 3, Gas = 2, Oil = 2, Coal = 2))
SEL <- hbp_select_findings(FIN, HBP_EB_KEYS, NPER)
SELU <- SEL[!duplicated(SEL$finding_id), ]
SELU$techs <- vapply(SELU$finding_id, function(id) paste(SEL$tech[SEL$finding_id == id], collapse = "; "), "")
SELU <- utils::head(SELU, 100)
SELU$evid_id <- sprintf("EVID-%04d", 1100 + seq_len(nrow(SELU)) - 1)
studies <- unique(SELU[, c("study_id", "authors", "year", "title", "venue", "doi", "url")])
studies$src_id <- sprintf("SRC-%04d", 2100 + seq_len(nrow(studies)) - 1)
SELU$src_id <- studies$src_id[match(SELU$study_id, studies$study_id)]
SELU$citation <- sprintf("%s (%s). %s. %s.%s", SELU$authors, SELU$year, SELU$title, SELU$venue, ifelse(nzchar(SELU$doi), paste0(" doi:", SELU$doi), ""))
SELU$etype <- hbp_evidence_type(SELU$causal_designation, SELU$venue)
EVIDT <- hb_rows(HB_EVID_COLS, evid_id = SELU$evid_id, chapter = CH, theme = paste("sector evidence:", SELU$techs), eb_study_id = SELU$study_id,
  eb_finding_id = SELU$finding_id, citation = SELU$citation, research_question = SELU$research_question, intervention = SELU$program,
  country = SELU$country, sector = SELU$techs, period = SELU$period, method = paste0(SELU$design, " (", SELU$causal_designation, ")"),
  evidence_type = SELU$etype, finding = SELU$principal_result, effect_estimate = SELU$estimate, outcome = SELU$outcome,
  limitations = paste(SELU$limitations, SELU$conditions), contradictory = "Not assessed here; see the Evidence Base sector review and Chapters 2/6 (producer evidence).",
  location = SELU$source_location, source_id = SELU$src_id, verification_status = hbp_verif(SELU$verification_status))
S2 <- hb_rows(HB_SRC_COLS, src_id = studies$src_id, type = "study", author = studies$authors, year = studies$year, title = studies$title,
  publisher = studies$venue, url = ifelse(nzchar(studies$doi), paste0("https://doi.org/", studies$doi), studies$url), accessed = "2026-12-09",
  locator_note = "See EVID location fields", license = "", bibtex_key = studies$study_id, neis_dataset = "data/evidence_base/studies (Evidence Base v0.1.0)",
  notes = paste0("Evidence Base study_id: ", studies$study_id))
SRCT <- rbind(S, S2)
cat("  evidence findings: ", nrow(EVIDT), " from ", nrow(studies), " studies\n", sep = "")

# ---------------------------------------------------------------------------------------------------------------
# 6. Figures
# ---------------------------------------------------------------------------------------------------------------
facts_for <- function(tech, sections = NULL) { k <- FACTT$tech == tech; if (!is.null(sections)) k <- k & FACTT$section %in% sections; FACTT$fact_id[k] }
EXH <- list()
save_fig <- function(spec) { EXH[[spec$id]] <<- spec; R$save(spec, "sectors") }

# S08a: world installed capacity by scenario
cap <- CAPW; cap$tech <- factor(CAP_TECH[cap$series], levels = c("Solar", "Wind", "Batteries", "Nuclear", "Geothermal"))
SCN <- c(historical = "Historical (2024)", current = "Current Policies", stated = "Stated Policies", nze = "Net Zero Emissions")
cap$scenario_lab <- factor(SCN[cap$scenario], levels = SCN); cap$year <- factor(cap$year)
cap$facet <- paste0(as.character(cap$tech), " (", sub(" capacity", "", cap$label), ", GW)")
cap$facet <- factor(cap$facet, levels = unique(cap$facet[order(cap$tech)]))
p <- ggplot(cap, aes(year, value, fill = scenario_lab)) + geom_col(position = position_dodge2(preserve = "single", padding = 0.15), width = 0.8) +
  facet_wrap(~facet, scales = "free_y", ncol = 3, labeller = label_wrap_gen(26)) +
  scale_fill_manual(values = c(HB_INK[["muted"]], HB_NEIS[["light_blue"]], HB_NEIS[["blue"]], HB_NEIS[["navy"]])) +
  scale_y_continuous(labels = function(x) format(x, big.mark = ",", scientific = FALSE), expand = expansion(mult = c(0, 0.06))) +
  labs(x = NULL, y = "GW installed") + hb_theme(grid = "y") + theme(legend.text = element_text(size = 7.5))
save_fig(hb_figure("FIG-S08a", p, cap[, c("series", "label", "unit", "scenario", "year", "value")],
  title = "World installed capacity of electro-industrial technologies, 2024 and IEA scenarios to 2050",
  subtitle = "Gigawatts installed; historical 2024 and three IEA World Energy Outlook 2025 scenarios",
  question = "How much is global installed capacity of solar, wind, battery storage, nuclear and geothermal projected to grow by 2035 and 2050 under IEA scenarios?",
  units = "GW installed", period = "2024 (historical); 2035 and 2050 (scenarios)", denominator = "None (levels)",
  source_note = note_src("IEA, World Energy Outlook 2025 free dataset, Annex A (World), installed capacity tables; licence CC BY-NC-SA 4.0", "iea_pathways_values_tbl", FD[["iea_pathways_values_tbl"]]),
  caveats = c("Scenario projections are not forecasts.", "Free y-axis per panel: compare growth within a panel, not levels across panels.",
              "IEA WEO free dataset is licensed CC BY-NC-SA 4.0 (non-commercial, share-alike)."),
  verification_status = "repository_computed", explanation = "Shows 2024 installed capacity and IEA's 2035 and 2050 values under Current Policies, Stated Policies and Net Zero Emissions for five technologies.",
  interpretation_risks = c("Scenario spread reflects policy assumptions, not uncertainty bands.", "World totals say nothing about where equipment is manufactured."),
  chapter = CH, body_h = 4.2, fact_ids = FACTT$fact_id[grepl("^World .*capacity|^World solar|^World wind|World battery", FACTT$statement) & FACTT$section == "demand"],
  src_ids = SRC[["weo"]], script = SCRIPT))

# S08b: US electricity generation by source, 2024 vs 2035 (WEO 2025 Current Policies)
wb <- rbind(data.frame(tech = WEOUS$tech, year = "2024", twh = WEOUS$twh_2024), data.frame(tech = WEOUS$tech, year = "2035 (Current Policies)", twh = WEOUS$twh_2035))
wb$tech <- factor(wb$tech, levels = WEOUS$tech[order(-WEOUS$twh_2035)])
p <- ggplot(wb, aes(tech, twh, fill = year)) + geom_col(position = position_dodge(width = 0.75), width = 0.7) +
  geom_text(aes(label = format(round(twh), big.mark = ",")), position = position_dodge(width = 0.75), vjust = -0.35, size = hb_pt(7), colour = HB_INK[["secondary"]]) +
  scale_fill_manual(values = c(HB_NEIS[["light_blue"]], HB_NEIS[["dark_blue"]])) + scale_y_continuous(expand = expansion(mult = c(0, 0.1)), labels = function(x) format(x, big.mark = ",")) +
  labs(x = NULL, y = "TWh") + hb_theme(grid = "y")
save_fig(hb_figure("FIG-S08b", p, wb, title = "US electricity generation by source, 2024 and 2035 under IEA Current Policies",
  subtitle = sprintf("Terawatt-hours; IEA World Energy Outlook 2025, United States; 2035 system total %s TWh", format(round(WEOUS$system_twh[1]), big.mark = ",")),
  question = "How does IEA project US electricity generation from solar, wind, nuclear, gas and coal to change between 2024 and 2035 under current policies?",
  units = "TWh per year", period = "2024 and 2035", denominator = "None (levels); 2035 system total given in subtitle",
  source_note = note_src("IEA, World Energy Outlook 2025 free dataset (regions: United States), electricity generation, Current Policies Scenario; licence CC BY-NC-SA 4.0", "deployment_need_measures_tbl (context field)", FD[["deployment_need_measures_tbl"]]),
  caveats = c("Values parsed from the NEIS deployment-need table's context strings, which quote the WEO dataset.", "Current Policies is the IEA's most conservative scenario; Stated Policies values are not in this table.",
              "Oil-fired and other generation not shown."),
  verification_status = "repository_computed", explanation = "Paired bars compare 2024 generation with 2035 generation in the IEA Current Policies Scenario for five sources.",
  interpretation_risks = c("A single scenario; not a forecast.", "Generation growth is not the same as equipment demand (capacity factors differ)."),
  chapter = CH, body_h = 3.4, fact_ids = FACTT$fact_id[grepl("US electricity generation from", FACTT$statement)], src_ids = SRC[["weo_us"]], script = SCRIPT))

# S08c: world mineral demand from clean energy technologies (IEA CM 2026, Stated Policies)
MDN <- c("Lithium", "Nickel", "Cobalt", "Graphite (all grades: natural and synthetic)", "Copper", "Magnet rare earth elements")
USE <- c(`Electric vehicles` = "Electric vehicles", `Grid battery storage` = "Grid battery storage", `Electricity networks` = "Electricity networks",
         `Solar PV` = "Low-emissions power", Wind = "Low-emissions power", `Other low emissions power generation` = "Low-emissions power",
         `Low emissions power generation` = "Low-emissions power", `Hydrogen technologies` = "Hydrogen technologies", `Other uses` = "Other uses")
mdd <- md1[md1$mineral %in% MDN & md1$tech %in% names(USE) & md1$year %in% c(2025, 2030, 2035, 2040), ]
mdd$use <- USE[mdd$tech]
mdd <- stats::aggregate(kt ~ mineral + use + year, mdd, sum)
chk <- merge(stats::aggregate(kt ~ mineral + year, mdd, sum), md1[md1$tech == "Total demand", c("mineral", "year", "kt")], by = c("mineral", "year"), suffixes = c("_sum", "_total"))
chk$resid <- chk$kt_total - chk$kt_sum
mdd$use <- factor(mdd$use, levels = c("Electric vehicles", "Grid battery storage", "Electricity networks", "Low-emissions power", "Hydrogen technologies", "Other uses"))
mdd$mineral_lab <- factor(sub(" \\(all grades.*", " (all grades)", mdd$mineral), levels = sub(" \\(all grades.*", " (all grades)", MDN))
p <- ggplot(mdd, aes(factor(year), kt, fill = use)) + geom_col(width = 0.72) + facet_wrap(~mineral_lab, scales = "free_y", ncol = 3) +
  scale_fill_manual(values = c(HB_NEIS[["blue"]], HB_NEIS[["purple"]], HB_NEIS[["dark_blue"]], HB_NEIS[["gold"]], HB_NEIS[["green"]], HB_NEIS[["light_grey"]])) +
  scale_y_continuous(labels = function(x) format(x, big.mark = ",", scientific = FALSE), expand = expansion(mult = c(0, 0.05))) +
  labs(x = NULL, y = "kt per year") + hb_theme(grid = "y") + theme(legend.text = element_text(size = 7.3), panel.spacing.y = unit(0.9, "lines")) + guides(fill = guide_legend(nrow = 2))
save_fig(hb_figure("FIG-S08c", p, merge(mdd, chk[, c("mineral", "year", "kt_total", "resid")], by = c("mineral", "year")),
  title = "World demand for six critical minerals by end use, 2025-2040 (IEA Stated Policies)",
  subtitle = "Thousand tonnes per year; clean energy end uses and other uses",
  question = "How much of world demand for lithium, nickel, cobalt, graphite, copper and magnet rare earths comes from clean energy technologies, and how is it projected to grow?",
  units = "kt per year (mineral content as defined by IEA)", period = "2025 (base year) to 2040", denominator = "None (levels)",
  source_note = note_src("IEA, Critical Minerals Dataset 2026, demand by technology (sheet 1), Stated Policies Scenario; licence CC BY 4.0", "iea_pathways_minerals_tbl", FD[["iea_pathways_minerals_tbl"]]),
  caveats = c("Low-emissions power combines solar PV, wind and other low-emissions generation.", "Stacks equal IEA 'Total demand' up to rounding (residual in the CSV).",
              "Scenario projection; free y-axis per panel."),
  verification_status = "repository_computed", explanation = "Stacked bars split each mineral's world demand into clean energy end uses and other uses for 2025, 2030, 2035 and 2040.",
  interpretation_risks = c("World demand; US demand is not separately reported in this dataset.", "Graphite includes natural and synthetic, all grades."),
  chapter = CH, body_h = 4.2, fact_ids = FACTT$fact_id[FACTT$section == "demand" & grepl("^IEA Stated Policies", FACTT$statement)], src_ids = SRC[["iea_cm"]], script = SCRIPT))

# S11a-k: technology fact sheets
bnf <- function(x) ifelse(is.na(x), HB_MISSING_LABEL, ifelse(x / 1e9 < 0.01 & x > 0, "<0.01", sprintf(ifelse(x / 1e9 >= 10, "%.1f", "%.2f"), x / 1e9)))
COLS <- c("US exports 2024 (USD bn)", "US share of world exports 2024", "Largest exporter 2024 (share)", sprintf("US imports, %s (USD bn)", WIN),
          "Largest source of US imports (share)", "China share of US imports", "CIM investment 2025 (USD bn, 2024$)", "Mean TRL 2025 (global)")
S11_ETP <- c(Solar = sprintf("US share of world module capacity %s (GCIM 2025; BNEF 2024 %s); module supply met domestically ~%s%% (2023) -> ~%s%% (2025e) (IEA ETP 2026)", bpc(gcs("Solar", "Modules")), bpc(bns("Solar", "modules")), ev26("ETP26-027"), ev26("ETP26-028")),
             Wind = sprintf("US share of world nacelle capacity %s (GCIM 2025; BNEF 2024 %s); blade demand met domestically %s%% (2024, IEA ETP 2026)", bpc(gcs("Wind", "Nacelles")), bpc(bns("Wind", "nacelles")), ev26("ETP26-033")),
             Batteries = sprintf("US share of world cell capacity %s (GCIM 2025; BNEF 2024 %s); cell demand met domestically ~%s%% (2024) -> %s%% (2025e) (IEA ETP 2026)", bpc(gcs("Batteries", "Cells")), bpc(bns("Batteries", "cells")), ev26("ETP26-029"), ev26("ETP26-030")),
             `Green Hydrogen` = sprintf("US share of world electrolyser stack capacity %s (BNEF 2024; IEA ETP 2026: %s%%)", bpc(bns("Green Hydrogen", "electrolyser stacks")), ev26("ETP26-009")))
for (tech in TECHS) {
  cells <- list()
  for (s in HB_STAGE_ORDER) {
    r <- TCW[TCW$tech == tech & TCW$stage == s, ]; q <- cie[cie$tech == tech & cie$stage == s, ]
    a <- invA[invA$tech == tech & invA$supply_chain == s & invA$Year == max(invA$Year), ]; tr <- TRL[TRL$tech == tech & TRL$stage == s, ]
    lab <- c(if (nrow(r)) bnf(r$exports) else NA, if (nrow(r)) hbp_pct(r$market_share) else NA,
             if (nrow(r) && !is.na(r$top_iso3)) sprintf("%s (%s)", r$top_iso3, hbp_pct(r$top_share, 0)) else NA,
             if (nrow(q)) bnf(q$imports_usd) else NA, if (nrow(q)) sprintf("%s (%s)", q$top_supplier_iso3, hbp_pct(q$top_supplier_share, 0)) else NA,
             if (nrow(q)) hbp_pct(q$china_share) else NA,
             if (nrow(a)) paste0(sprintf("%.2f", a$value), if (s %in% c("Components", "Assembly")) "*" else "") else NA,
             if (nrow(tr)) sprintf("%.1f", tr$trl_2025) else NA)
    cells[[s]] <- data.frame(row = HB_STAGE_LABEL[[s]], col = COLS, label = ifelse(is.na(lab), HB_MISSING_LABEL, lab), missing = is.na(lab), stringsAsFactors = FALSE)
  }
  d <- do.call(rbind, cells)
  p <- hbp_sheet_plot(d, unname(HB_STAGE_LABEL[HB_STAGE_ORDER]), COLS)
  n_av <- sum(!d$missing); st <- if (n_av < 0.5 * nrow(d)) "partial" else "available"
  id <- paste0("FIG-S11", HBP_SHEET_LETTER[[tech]])
  dd <- d; dd$tech <- tech
  sub_bits <- c(if (any(WEOUS$tech == tech)) sprintf("US generation %s -> %s TWh 2024-2035 (IEA Current Policies)", round(WEOUS$twh_2024[WEOUS$tech == tech]), round(WEOUS$twh_2035[WEOUS$tech == tech])),
                S11_ETP[tech][!is.na(S11_ETP[tech])],
                if (tech == "Electric Vehicles") sprintf("US EV sales %s in 2025 (%s%% share)", hb_fmt(gv("sales_2025")), gv("share_2025")),
                if (tech == "Batteries") sprintf("US cell capacity %s GWh/yr operating (CIM)", hb_fmt(PIL$cells$existing_operational)))
  save_fig(hb_figure(id, p, dd, title = sprintf("%s: US supply chain fact sheet by stage", tech),
    subtitle = paste(c("Underlying trade, investment and readiness indicators", sub_bits), collapse = "; "),
    question = sprintf("What do trade, investment and technology-readiness indicators show for each stage of the US %s supply chain?", tech),
    units = "USD bn; shares of world exports or US imports; USD bn (2024$); TRL (1-11)", period = sprintf("2024 (annual trade); %s (imports); 2025 (CIM, TRL)", WIN),
    denominator = "World exports of the stage basket (export share); US imports of the stage basket (import shares)",
    source_note = note_src(sprintf("UN Comtrade (energy HS6 baskets; annual 2024 and monthly to %s); Harvard Atlas of Economic Complexity HS92 2024; Rhodium Group/MIT CEEPR Clean Investment Monitor; IEA ETP Clean Energy Technology Guide", substr(win[2], 1, 4)),
      "trade_concentration_tbl, current_import_exposure_tbl, investment_momentum_tbl, technological_readiness_tbl", paste(unique(FD[c("trade_concentration_tbl", "current_import_exposure_tbl", "investment_momentum_tbl", "technological_readiness_tbl")]), collapse = "/")),
    caveats = c("n/a = no data for the cell (grey), not zero; Deployment has no traded basket.", "* manufacturing capex is recorded once and replicated on Components and Assembly: do not add the two rows.",
                "Stage baskets are NEIS HS6 code sets and can include multi-use goods; TRL is a global value, not US-specific.", "ISO3 codes: CHN China, MEX Mexico, KOR Korea, JPN Japan, CAN Canada, DEU Germany, TWN Taiwan.",
                if (tech %in% names(S11_ETP)) "Subtitle: capacity share from GCIM 2025 current operational capacity (licence: check terms) with BNEF Energy Transition Supply Chains 2025 (subscription; check redistribution); IEA ETP 2026 values extracted by an AI agent (pp.191-192, 236, 345), not yet checked. Table cells are repository computations."),
    verification_status = if (tech %in% names(S11_ETP)) "ai_extracted" else "repository_computed", explanation = sprintf("One row per supply-chain stage for %s, showing US exports and their world share, the largest world exporter, US imports over the latest 12 months with the largest source and China's share, Clean Investment Monitor investment in 2025 and mean technology readiness.", tech),
    interpretation_risks = c("Trade shares are not production shares.", "Import shares by value can differ from shares by volume.", "Investment values for Components and Assembly are the same number."),
    chapter = CH, status = st, body_h = 3.0, width = 8, fact_ids = facts_for(tech, c("imports", "competitiveness", "concentration", "investment")),
    src_ids = unname(SRC[c("comtrade", "atlas", "cim", "guide", if (tech %in% names(S11_ETP)) c("etp26", "bnef_sc"))]), script = SCRIPT))
}

# S11l: critical minerals fact sheet
MROWS <- c("Lithium", "Nickel", "Cobalt", "Graphite", "Copper", "Rare Earths", "Manganese", "PGMs", "Zinc", "Uranium")
MCOLS <- c("Largest mine producer (share)", "US share of mine production", "Largest refiner (share)", "US share of refining", "US share of world reserves", "Mine-production source")
cellm <- list()
for (mn in MROWS) {
  mi_ <- MIN[MIN$mineral == mn & MIN$measure %in% c("iea_mineral_mining", "ei_mineral_mining", "uranium_mine_production"), ]
  mi_ <- mi_[order(match(mi_$measure, c("iea_mineral_mining", "uranium_mine_production", "ei_mineral_mining"))), ][1, ]
  rf <- MIN[MIN$mineral == mn & MIN$measure == "iea_mineral_refining", ]; rs <- MIN[MIN$mineral == mn & MIN$measure %in% c("usgs_reserves", "uranium_resources"), ]
  lab <- c(if (!is.na(mi_$top1)) sprintf("%s (%s)", mi_$top1, hbp_pct(mi_$top1_share, 0)) else NA, if (!is.na(mi_$us_share)) hbp_pct(mi_$us_share) else NA,
           if (nrow(rf)) sprintf("%s (%s)", rf$top1, hbp_pct(rf$top1_share, 0)) else NA, if (nrow(rf) && !is.na(rf$us_share)) hbp_pct(rf$us_share) else NA,
           if (nrow(rs) && !is.na(rs$us_share[1])) hbp_pct(rs$us_share[1]) else NA,
           if (!is.na(mi_$measure)) c(iea_mineral_mining = "IEA CMD 2026", ei_mineral_mining = "EI/USGS", uranium_mine_production = "Red Book 2026")[[mi_$measure]] else NA)
  rowlab <- unname(c(Graphite = "Graphite (battery-grade refining)", `Rare Earths` = "Rare earths (magnet REEs)", PGMs = "Platinum-group metals")[mn])
  cellm[[mn]] <- data.frame(row = ifelse(is.na(rowlab), mn, rowlab), col = MCOLS, label = ifelse(is.na(lab), HB_MISSING_LABEL, lab), missing = is.na(lab), stringsAsFactors = FALSE)
}
dm <- do.call(rbind, cellm)
p <- hbp_sheet_plot(dm, unique(dm$row), MCOLS, wrap = 15, ywrap = 24)
save_fig(hb_figure("FIG-S11l", p, dm, title = "Critical minerals: world supply concentration and the US position",
  subtitle = "Shares of world mine production, refined production and reserves; latest year in each source (2024-2025)",
  question = "Which countries dominate mining and refining of the minerals used in electro-industrial technologies, and what share does the United States hold?",
  units = "Shares of world totals", period = "2025 (IEA, EI, USGS); 2024 (uranium production); reserves at end-2025", denominator = "World mine production, refined production or reserves of each mineral",
  source_note = note_src("IEA Critical Minerals Dataset 2026 (CC BY 4.0); USGS Mineral Commodity Summaries 2026 data release (CC0); Energy Institute Statistical Review 2026; OECD-NEA/IAEA Red Book 2026 Tables 1.18 and 1.2a", "major_supplier_shares_tbl", FD[["major_supplier_shares_tbl"]]),
  caveats = c("n/a: the source does not itemise the United States (IEA lists major producers plus rest of world) or has no refining series; n/a is not zero.",
              "Uranium reserves column uses identified recoverable resources below USD 260/kgU.", "USGS withholds some US production figures (for example lithium) to avoid disclosing company data."),
  verification_status = "repository_computed", explanation = "For ten minerals, the largest mine producer and refiner with their world shares, the US shares of mining, refining and reserves, and the mining source used.",
  interpretation_risks = c("Country of production is not country of ownership of the mines or refineries.", "Refining definitions differ by mineral (for graphite: battery-grade material)."),
  chapter = CH, body_h = 3.6, width = 8, fact_ids = facts_for("Critical Minerals", c("concentration", "production")), src_ids = unname(SRC[c("iea_cm", "usgs", "ei", "redbook")]), script = SCRIPT))

# attach exhibit ids to facts
for (sp_ in EXH) if (length(sp_$fact_ids)) { k <- FACTT$fact_id %in% sp_$fact_ids
  FACTT$exhibit_ids[k] <- ifelse(nzchar(FACTT$exhibit_ids[k]), paste(FACTT$exhibit_ids[k], sp_$id, sep = ";"), sp_$id) }

# ---------------------------------------------------------------------------------------------------------------
# 7. Tables
# ---------------------------------------------------------------------------------------------------------------
hb_write_csv(INDT, file.path(P$tables, "ch03_sector_indicators.csv"))
hb_write_csv(PART, file.path(P$tables, "ch03_us_import_partners.csv"))
hb_write_csv(NODE, file.path(P$tables, "ch03_aib_node_us_share.csv"))
MINT <- rbind(MIN, FOS); hb_write_csv(MINT, file.path(P$tables, "ch03_mineral_concentration.csv"))
hb_write_csv(FDI, file.path(P$tables, "ch03_cmfdi_us_projects.csv"))

# ---------------------------------------------------------------------------------------------------------------
# 8. Profiles (Markdown)
# ---------------------------------------------------------------------------------------------------------------
SECTIONS <- c(market = "Global and US market size", demand = "Historical and projected demand", structure = "Supply chain structure (six stages)",
              production = "US production and capacity by node", concentration = "Global production concentration",
              imports = "US import dependence and trading partners", competitiveness = "Competitiveness indicators (underlying indicators only)",
              investment = "Existing and announced investment", innovation = "Technology maturity and innovation", evidence = "Sector-specific empirical research",
              gaps = "Important data gaps")
GAPS_COMMON <- c("No US domestic production or sales series by stage in the AIB tables; exports and imports are trade proxies, and a gap between them is not production.",
                 "US public RD&D by technology is not in the IEA RD&D database after 2015.",
                 "No US unit manufacturing cost series by stage. IEA ETP 2026 cost-gap ranges against China (Figure 7.19) are regional, read from a chart, and sit in chapter 1 (FIG-S07a); the AIB tables' transformed cost indices are not used.")
GAPS_TECH <- list(
  Solar = c("Polysilicon/ingot/wafer capacity units in the CIM raw stage sums need checking against the CIM facility sheet."),
  Wind = c("No offshore-specific supply chain series; the trade baskets mix onshore and offshore components."),
  Batteries = c("CIM capacity status groups differ between the NEIS investment table and the portfolio pilot extract (see caveats).", "No US cell production (as opposed to capacity) series."),
  `Electric Vehicles` = c("IEA production and sales split are for North America, not the United States alone.", "No US EV production series by OEM in the repository."),
  `Electric Grid` = c("No US domestic production or capacity series for transformers, switchgear, cable or grain-oriented electrical steel in the repository; only trade-based indicators.", "No grid deployment-investment series in the CIM extract used."),
  Nuclear = c("No enrichment, conversion or fuel-fabrication capacity series (SWU) in the repository.", "No reactor component manufacturing capacity series."),
  Geothermal = c("No trade basket, manufacturing capacity or supply-chain series; only deployment investment, TRL, patents and a BCG market estimate."),
  `Green Hydrogen` = c("No trade basket in the AIB trade tables; the US electrolyser capacity share comes from BNEF (12.0% of stacks, 2024) and IEA ETP 2026 p.345 (10%, AI-extracted)."),
  Gas = c("Fossil comparator: equipment baskets only; production and reserves from the EI Statistical Review."),
  Oil = c("Fossil comparator: equipment baskets only; production and reserves from the EI Statistical Review."),
  Coal = c("Fossil comparator: equipment baskets only; production and reserves from the EI Statistical Review."),
  `Critical Minerals` = c("US-specific mineral demand is not in the IEA dataset.", "Ownership of foreign mines/refineries by US or allied firms is not in this pack.",
                          "EI-sheet zeros for US cobalt, nickel, graphite and manganese mine output conflict with USGS reporting of small US nickel/cobalt output; verify."))
fmt_fact <- function(f) sprintf("- %s (%s)", f$statement, f$fact_id)
evid_for <- function(tech) EVIDT[grepl(tech, EVIDT$sector, fixed = TRUE), ]
dir.create(file.path(P$profiles, "sectors"), recursive = TRUE, showWarnings = FALSE)
for (tech in c(TECHS, "Critical Minerals")) {
  slug <- HBP_SLUG[[tech]]; prio <- tech %in% c(HB_PRIORITY_TECH, "Critical Minerals")
  fx <- FACTT[FACTT$tech == tech, ]
  L <- c(sprintf("# %s: US sector profile", tech), "",
         sprintf("_Snapshot 2026-12-14 · producer profiles · Chapter 3 · %s_", if (prio) "priority technology (extended profile)" else "standard profile"), "",
         sprintf("Fact sheet: `figures/sectors/FIG-S11%s.png`. Indicator rows: `tables/ch03_sector_indicators.csv` (filter `tech == \"%s\"`). All values are underlying indicators; no composite scores, postures or rankings are used.", HBP_SHEET_LETTER[[tech]], tech), "",
         "**Definitions.** Stages follow the AIB Explorer: Extraction, Refining & Processing, Component Manufacturing, Assembly, Deployment & Use, Recovery. Trade values use NEIS HS6 baskets per technology x stage (UN Comtrade; Atlas of Economic Complexity for world shares). Baskets can include multi-use codes, so they are not additive across technologies.", "")
  for (sec in names(SECTIONS)) {
    L <- c(L, paste0("## ", SECTIONS[[sec]]), "")
    f <- fx[fx$section == sec, ]
    if (sec == "structure") {
      nd <- NODE[NODE$tech_mapped %in% tech, ]
      tc_st <- unique(TCW$stage[TCW$tech == tech])
      L <- c(L, sprintf("- Stages with a traded HS6 basket in the AIB tables: %s. Deployment is measured through investment and generation, not trade.", if (length(tc_st)) paste(tc_st[order(match(tc_st, HB_STAGE_ORDER))], collapse = ", ") else "none"))
      if (nrow(nd)) L <- c(L, sprintf("- AIB trade-network nodes mapped to %s: %s.", tech, paste(sprintf("%s (%s)", nd$node_label, nd$node_stage), collapse = "; ")))
    }
    if (nrow(f)) L <- c(L, fmt_fact(f))
    if (sec == "imports" && prio) {
      pp <- PART[PART$tech == tech, ]
      if (nrow(pp)) { pw <- do.call(rbind, lapply(split(pp, pp$stage), function(z) data.frame(Stage = z$stage[1], `Top partners (share of US imports, 2024)` = paste(sprintf("%s %s", z$partner_iso, hbp_pct(z$share)), collapse = ", "),
                      `US imports 2024 (USD bn)` = sprintf("%.2f", z$total_imports_usd[1] / 1e9), check.names = FALSE)))
        pw <- pw[order(match(pw$Stage, HB_STAGE_ORDER)), ]
        L <- c(L, "", "Top five source countries by stage (UN Comtrade 2024, NEIS `import_partner_cells_tbl`; SRC-2000):", "", hbp_md_table(pw)) }
    }
    if (sec == "competitiveness" && prio && tech %in% NODE$tech_mapped) {
      nd <- NODE[NODE$tech_mapped == tech, c("node_label", "node_stage", "demand_usd", "us_share", "us_rank", "largest_exporter", "largest_share", "china_share")]
      nd$demand_usd <- sprintf("%.2f", nd$demand_usd / 1e9); for (k in c("us_share", "largest_share", "china_share")) nd[[k]] <- hbp_pct(nd[[k]])
      names(nd) <- c("AIB node", "Stage", "Coalition imports (USD bn)", "US share", "US rank", "Largest supplier", "Largest share", "China share")
      L <- c(L, "", "AIB trade-network nodes: shares of the AIB coalition's observed imports (UN Comtrade; NEIS `aib_observed_supply.csv`; SRC-2000):", "", hbp_md_table(nd))
    }
    if (sec == "concentration" && tech == "Critical Minerals") {
      mt <- MIN[, c("mineral", "measure", "year", "top1", "top1_share", "top2", "top2_share", "top3", "top3_share", "us_share")]
      for (k in c("top1_share", "top2_share", "top3_share", "us_share")) mt[[k]] <- hbp_pct(mt[[k]])
      L <- c(L, "", "Full concentration table (`tables/ch03_mineral_concentration.csv`):", "", hbp_md_table(mt))
    }
    if (sec == "evidence") {
      e <- evid_for(tech)
      doc <- if (tech %in% names(HBP_EB_DOC)) sprintf("Sector review: `docs/evidence_base/sectors/%s` (Evidence Base v0.1.0, AI-provisional).", HBP_EB_DOC[[tech]]) else "No sector-specific Evidence Base review; see `docs/evidence_base/sectors/horizontal_capabilities.md`."
      L <- c(L, doc, "")
      if (nrow(e)) L <- c(L, sprintf("- **%s** [%s; %s; %s] %s %s _Estimate:_ %s. _Location:_ %s. (EB `%s`)", e$evid_id, e$evidence_type, e$verification_status,
                                   sub("\\..*", "", e$citation), e$finding, if (any(nzchar(e$intervention))) paste0("_Intervention:_ ", e$intervention, ".") else "",
                                   ifelse(nzchar(e$effect_estimate), e$effect_estimate, "not reported"), e$location, e$eb_finding_id))
      else L <- c(L, "- No Evidence Base finding is tagged to this technology. This is an evidence gap, not evidence of no effect.")
    }
    if (sec == "gaps") L <- c(L, paste0("- ", c(GAPS_TECH[[tech]], GAPS_COMMON)))
    if (!nrow(f) && !(sec %in% c("evidence", "gaps", "structure"))) L <- c(L, "- No indicator in the AIB tables or pilot inputs answers this for this technology (data gap).")
    L <- c(L, "")
  }
  writeLines(L, file.path(P$profiles, "sectors", paste0(slug, ".md")), useBytes = TRUE)
}

# ---------------------------------------------------------------------------------------------------------------
# 9. Chapter brief
# ---------------------------------------------------------------------------------------------------------------
xs <- function(tech, s, col) { r <- TCW[TCW$tech == tech & TCW$stage == s, col]; if (length(r)) r else NA }
xc <- function(tech, s, col) { r <- cie[cie$tech == tech & cie$stage == s, col]; if (length(r)) r else NA }
xi <- function(tech, s) { r <- invA$value[invA$tech == tech & invA$supply_chain == s & invA$Year == max(invA$Year)]; if (length(r)) r else NA }
CT <- data.frame(Technology = TECHS,
  `US share of world exports: components` = hbp_pct(sapply(TECHS, xs, s = "Components", col = "market_share")),
  `US share of world exports: assembly` = hbp_pct(sapply(TECHS, xs, s = "Assembly", col = "market_share")),
  `China share of US imports: components` = hbp_pct(sapply(TECHS, xc, s = "Components", col = "china_share")),
  `China share of US imports: assembly` = hbp_pct(sapply(TECHS, xc, s = "Assembly", col = "china_share")),
  `CIM manufacturing investment 2025 (USD bn)` = ifelse(is.na(sapply(TECHS, xi, s = "Assembly")), HB_MISSING_LABEL, sprintf("%.2f", sapply(TECHS, xi, s = "Assembly"))),
  `CIM deployment investment 2025 (USD bn)` = ifelse(is.na(sapply(TECHS, xi, s = "Deployment")), HB_MISSING_LABEL, sprintf("%.2f", sapply(TECHS, xi, s = "Deployment"))),
  `US share of US patent grants 2023-25` = hbp_pct(sapply(TECHS, function(t) { v <- iu$value[iu$tech == t & iu$variable == "Share of world US patent grants"]; if (length(v)) v else NA })),
  Profile = sprintf("[%s](../profiles/sectors/%s.md)", TECHS, HBP_SLUG[TECHS]), check.names = FALSE, stringsAsFactors = FALSE)
hb_write_csv(CT, file.path(P$tables, "ch03_cross_tech_summary.csv"))
KF <- FACTT[FACTT$headline == "yes", ]
kft <- data.frame(`Fact ID` = KF$fact_id, Statement = KF$statement, Value = KF$value, Unit = KF$unit, Geography = KF$geography, Period = KF$period,
                  `Source (SRC id)` = KF$primary_source_id, Location = KF$source_location, `Dataset / record` = paste(KF$dataset, KF$record_id, sep = " / "),
                  Status = KF$verification_status, Caveats = KF$caveats, check.names = FALSE)
evt <- data.frame(`EVID` = EVIDT$evid_id, Technology = EVIDT$sector, Study = sub("\\. .*", "", EVIDT$citation), Type = EVIDT$evidence_type,
                  Status = EVIDT$verification_status, Finding = substr(EVIDT$finding, 1, 220), Location = EVIDT$location, check.names = FALSE)
exr <- do.call(rbind, lapply(EXH, function(s) data.frame(`FIG id` = s$id, File = sprintf("figures/sectors/%s.png (+ .svg; data figure_data/%s.csv)", s$id, s$id), Question = s$question, Status = s$status, check.names = FALSE)))
rf <- function(mn, col) { v <- MIN[MIN$measure == "iea_mineral_refining" & MIN$mineral == mn, col]; if (length(v)) v[1] else NA }
asm <- cie[cie$stage == "Assembly", ]; mex <- asm[asm$top_supplier_iso3 == "MEX", ]
ba <- invA[invA$tech == "Batteries" & invA$supply_chain == "Assembly", ]; ba <- ba[order(ba$Year), ]
psh <- iu[iu$variable == "Share of world US patent grants", ]; psh <- psh[order(-psh$value), ]
wsol <- WEOUS[WEOUS$tech == "Solar", ]; wnuc <- WEOUS[WEOUS$tech == "Nuclear", ]
dep25 <- invA[invA$supply_chain == "Deployment" & invA$Year == max(invA$Year), ]; man25 <- invA[invA$supply_chain == "Assembly" & invA$Year == max(invA$Year), ]
dm_ <- merge(dep25[, c("tech", "value")], man25[, c("tech", "value")], by = "tech", suffixes = c("_dep", "_man"))
PATTERNS <- c(
  sprintf("- Refining is more concentrated than mining for the battery minerals in the IEA dataset: China holds %s of battery-grade graphite refining, %s of magnet rare-earth refining and %s of lithium refining; the US share is %s, %s and %s respectively.",
          hbp_pct(rf("Graphite", "top1_share"), 0), hbp_pct(rf("Rare Earths", "top1_share"), 0), hbp_pct(rf("Lithium", "top1_share"), 0),
          hbp_pct(rf("Graphite", "us_share")), hbp_pct(rf("Rare Earths", "us_share")), hbp_pct(rf("Lithium", "us_share"))),
  sprintf("- In the latest 12 months China supplied %s of US battery assembly imports by value; for %d of the %d assembly baskets the largest supplier is Mexico, with %s to %s of US imports.",
          hbp_pct(xc("Batteries", "Assembly", "china_share"), 0), nrow(mex), nrow(asm), hbp_pct(min(mex$top_supplier_share), 0), hbp_pct(max(mex$top_supplier_share), 0)),
  sprintf("- In %d, CIM deployment investment exceeded manufacturing investment for %s; battery manufacturing investment was USD %.1f billion in %d against USD %.1f billion in %d.",
          max(invA$Year), paste(dm_$tech[dm_$value_dep > dm_$value_man], collapse = ", "), ba$value[nrow(ba)], ba$Year[nrow(ba)], ba$value[nrow(ba) - 1], ba$Year[nrow(ba) - 1]),
  sprintf("- Under IEA Current Policies, US solar generation rises from %.0f TWh (2024) to %.0f TWh (2035) while nuclear goes from %.0f to %.0f TWh.", wsol$twh_2024, wsol$twh_2035, wnuc$twh_2024, wnuc$twh_2035),
  sprintf("- US-resident inventors' share of US patent grants (2023-2025) is highest in %s and lowest in %s.",
          paste(sprintf("%s (%s)", psh$tech[1:3], hbp_pct(psh$value[1:3], 0)), collapse = ", "), paste(sprintf("%s (%s)", utils::tail(psh$tech, 2), hbp_pct(utils::tail(psh$value, 2), 0)), collapse = " and ")))
nprof <- length(c(TECHS, "Critical Minerals"))
CHL <- c("# Chapter 3. US sector profiles",
  sprintf("_Snapshot 2026-12-14 · producer profiles · status: ready for drafting (trade, investment, minerals, demand); partial (domestic production, costs, grid and nuclear fuel-cycle capacity)_"), "",
  "## Chapter scope", "",
  "Factual profiles of the 11 AIB Explorer technologies (Solar, Wind, Batteries, Electric Vehicles, Electric Grid, Nuclear, Geothermal, Green Hydrogen, and the fossil comparators Gas, Oil and Coal) plus critical minerals, organized by the six AIB stages (Extraction, Refining & Processing, Component Manufacturing, Assembly, Deployment & Use, Recovery). Questions: How large are global and US markets? How is demand projected to grow? Where does the United States produce, export and import along each chain, and from whom? How concentrated is world supply? What investment is recorded? How mature are the technologies and how much US patenting is there? What does the empirical literature in the Evidence Base say for each sector? Where are the data gaps?",
  "",
  "**Definitions.** *Stage basket*: NEIS HS6 code set for a technology x stage (UN Comtrade; Harvard Atlas for world shares). *US share of world exports*: US exports of the basket / world exports (Atlas HS92, 2024). *Largest source / China share*: shares of US imports of the basket by value over the latest 12 months of monthly Comtrade data. *CIM investment*: actual investment recorded by the Rhodium Group/MIT CEEPR Clean Investment Monitor, 2024 dollars. *TRL*: mean IEA Clean Energy Technology Guide readiness of items mapped to the cell (global). Detailed profiles carry every fact; this brief carries the cross-technology view and headline facts.", "",
  sprintf("Profiles (%d): %s.", nprof, paste(sprintf("[%s](../profiles/sectors/%s.md)", c(TECHS, "Critical Minerals"), HBP_SLUG[c(TECHS, "Critical Minerals")]), collapse = ", ")), "",
  "### Cross-technology summary", "", hbp_md_table(CT), "",
  "Source: UN Comtrade and Harvard Atlas (SRC-2000, SRC-2001); Clean Investment Monitor (SRC-2006); USPTO ODP (SRC-2013). Table: `tables/ch03_cross_tech_summary.csv`. n/a = no basket or no data (not zero). Manufacturing investment is the CIM manufacturing figure (recorded once, replicated on Components and Assembly in the NEIS table).", "",
  "## Key facts", "", sprintf("Headline facts (%d of %d chapter facts; all facts are in `registries/fragments/profiles_facts.csv` and the profiles).", nrow(KF), nrow(FACTT)), "", hbp_md_table(kft), "",
  "## Empirical research", "",
  sprintf("%d findings from %d Evidence Base studies are tagged to the technologies (EVID-1100 to EVID-%d; full fields in `registries/fragments/profiles_evidence.csv`). Selection: findings from studies tagged with the technology, relevance high or medium, preferring AI source-checked findings and causal designs. Evidence types are kept separate; effects are not pooled and findings are not counted for or against. Statuses: `ai_source_checked` = AI second-pass check against the source; `ai_extracted` = draft or abstract-only extraction. None is researcher-verified.",
          nrow(EVIDT), nrow(studies), 1099 + nrow(EVIDT)), "", hbp_md_table(evt), "",
  "## Exhibits", "", hbp_md_table(exr), "",
  "Tables: `tables/ch03_sector_indicators.csv` (tech, stage, indicator, value, text_value, unit, year, geography, src_id, dataset, note; one row per tech x stage x indicator; NA = missing), `tables/ch03_us_import_partners.csv` (top five US import partners per tech x stage, 2024: rank, partner_iso, imports_usd, total_imports_usd, share), `tables/ch03_aib_node_us_share.csv` (AIB node, stage, coalition imports, US share and rank, largest supplier, China share), `tables/ch03_mineral_concentration.csv` (mineral x measure: top three countries and US share), `tables/ch03_cmfdi_us_projects.csv` (CM-FDI projects in the US by technology), `tables/ch03_cross_tech_summary.csv`.", "",
  "## Relevant patterns", "",
  PATTERNS, "",
  "## Caveats and outstanding questions", "",
  "- **Trade is not production.** The AIB tables have no US production or sales series by stage (except EV production for the IEA North America region and CIM nameplate capacity). Export and import shares are not production shares.",
  "- **Missing is not zero.** Cells without a basket, sources that do not itemise the United States (IEA Critical Minerals Dataset lists major producers plus rest of world), and the US RD&D series (no IEA reporting since 2015) are shown as n/a.",
  "- **Discrepancy (EV scenarios):** the US 2035 EV sales share is 20% in the GEVO 2026 Stated Policies values (`future_demand_tbl`) and 8% in the Current Policies values (`deployment_need_measures_tbl`). Both are recorded; they are different scenarios.",
  sprintf("- **Discrepancy (battery capacity):** the NEIS investment table's raw operating-capacity sum for battery Assembly is %s (mixed units) while the CIM extract used by the portfolio pilot gives %s GWh/yr of cells operating and %s GWh/yr existing including not-yet-online. Status grouping and product mix differ; use the pilot extract (explicit units) for cell capacity.",
          hb_fmt(invC$value[invC$tech == "Batteries" & invC$supply_chain == "Assembly" & grepl("Operating", invC$variable)]), hb_fmt(PIL$cells$existing_operational), hb_fmt(PIL$cells$existing_total)),
  sprintf("- **Solar manufacturing capacity (two CIM measures, recorded not resolved):** the GCIM capacity sheet staged by NEIS gives %s of operating US Components capacity (cells plus wafers, FACT-2195) and %s of operating US Assembly capacity (modules, FACT-2196) in 2025. The two are different products and must not be added or compared as the same measure. BNEF puts US module capacity at %s GW in 2024 (%s of world), consistent with CIM's 2025 module figure. IEA ETP 2026 estimates that domestic production met around %s%% of US module supply in 2023 and around %s%% in 2025e, and that US module and cell capacity grew fivefold over 2022-2024. The ETP 2024 share used before (0%%, 2023) is superseded (tables/ch01_etp2024_superseded.csv).",
          paste(hb_fmt(invC$value[invC$tech == "Solar" & invC$supply_chain == "Components" & grepl("Operating", invC$variable)]), "GW/yr"),
          paste(hb_fmt(invC$value[invC$tech == "Solar" & invC$supply_chain == "Assembly" & grepl("Operating", invC$variable)]), "GW/yr"),
          formatC(bns("Solar", "modules", "us") / 1000, format = "f", digits = 1), bpc(bns("Solar", "modules")), ev26("ETP26-027"), ev26("ETP26-028")),
  "- **IEA ETP 2026 values** (FACT-2018, 2042, 2070, 2137; fact-sheet subtitles) were extracted by an AI agent from the report and are `ai_extracted`; check them against the cited pages before publication.",
  "- **Discrepancy (mineral zeros):** EI Statistical Review sheets record zero 2025 US mine output for cobalt, graphite, manganese and nickel; USGS reports small US nickel/cobalt output and withholds some figures. Treat the zeros as unverified.",
  "- **Investment double-count trap:** CIM manufacturing capex has no product detail; the NEIS table replicates it onto Components and Assembly. Never add the two stages. Refining capex is split between Batteries and EVs.",
  "- **Licences:** IEA WEO 2025 free dataset is CC BY-NC-SA 4.0 (non-commercial, share-alike); IEA Critical Minerals Dataset CC BY 4.0; BNEF (LCOE, NEO) and BCG values are proprietary and need licence checks before publication.",
  "- **Grid and nuclear depth:** no US production or capacity series for transformers, switchgear, cable, electrical steel, enrichment or fuel fabrication in the repository. Profiles rely on trade-based indicators for these.",
  "- **Evidence gaps:** no quasi-experimental evaluation of US manufacturing credits (45X), 30D sourcing rules, grid-equipment programmes or nuclear fuel-cycle support in the Evidence Base corpus.",
  "- Pending (not in baseline): IPS 0.10.0 (draft PR #420) and deployment priority (draft PR #422) are not used.")
writeLines(CHL, file.path(P$chapters, "03_sector_profiles.md"), useBytes = TRUE)

# ---------------------------------------------------------------------------------------------------------------
# 10. Registry fragments
# ---------------------------------------------------------------------------------------------------------------
hb_write_fragment(FACTT, "facts", OWNER, P)
hb_write_fragment(EVIDT, "evidence", OWNER, P)
hb_write_fragment(SRCT, "sources", OWNER, P)
cat(sprintf("  wrote %d facts, %d evidence rows, %d sources, %d exhibits, %d profiles\n", nrow(FACTT), nrow(EVIDT), nrow(SRCT), length(EXH), nprof))
cat("  mineral-demand stack residual (max abs kt): ", signif(max(abs(chk$resid), na.rm = TRUE), 3), "\n", sep = "")
