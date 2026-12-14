# Chart family 4: build the 2026 international industrial cooperation database (4A) and chart inputs.
#
#   Rscript scripts/40_trade_data.R          (YIR_REFRESH=1 re-downloads WDI and the WTO RTA export)
#
# Inputs (copied, never edited in place):
#   - NEIS partnership layer of this repo (data/reference/partnership_agreements, partnership_evidence,
#     config/partnership_agreements.yml) -> data/raw/04_trade/neis/
#   - DESTA list of treaties and GSP partnership documents from the agreements backup
#     (env OPSI_AGR_BACKUP, default the removed-worktree backup) -> DESTA copied, GSP reduced to year counts
#   - Hand-verified 2026 records, finance ladder, delivery evidence: data/raw/04_trade/manual/
#   - World Bank WDI manufacturing value added (NV.IND.MANF.CD) and country metadata (API)
#   - WTO RTA database export (rtais.wto.org)
# Outputs: data/processed/04_trade/*.csv
source(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])), "lib_render.R"))
source(yir_path("R", "trade_coop.R"))
FAMD <- "04_trade"
rd <- function(f, ...) utils::read.csv(f, stringsAsFactors = FALSE, check.names = FALSE, na.strings = c("", "NA"), encoding = "UTF-8", ...)
out <- function(df, name) { f <- yir_processed(FAMD, name); utils::write.csv(df, f, row.names = FALSE, na = ""); message("wrote ", f, " (", nrow(df), " rows)"); invisible(f) }

# ---- 1. Copy the NEIS partnership layer ------------------------------------------------------------------------------
neis_files <- c("data/reference/partnership_agreements/curated_agreements.csv", "data/reference/partnership_agreements/README.md",
                "config/partnership_agreements.yml", "data/reference/partnership_evidence/bilateral_mechanisms.csv",
                "data/reference/partnership_evidence/plurilateral_mechanisms.csv", "data/reference/partnership_evidence/policy_evidence.csv",
                "data/reference/partnership_evidence/institutions.csv", "data/reference/partnership_evidence/README.md")
for (f in neis_files) {
  src <- file.path(REPO_ROOT, f); dst <- yir_raw(FAMD, "neis", basename(f))
  if (file.exists(src)) file.copy(src, dst, overwrite = TRUE) else if (!file.exists(dst)) stop("missing NEIS input ", src)
}
curated <- rd(yir_raw(FAMD, "neis", "curated_agreements.csv"))
yir_register_source("neis_partnership_agreements", "NEIS partnership agreements layer (curated agreements, 66 rows)", "NEIS Center",
  "data/reference/partnership_agreements/curated_agreements.csv (repo)", FAMD, published = "2026-11-06",
  units = "agreements", coverage = "EU and US agreements 2021-2026, each citing an official source", status = "observed",
  licence = "project-authored", limitations = "Built in 2026: pre-2025 years under-covered except EU raw-materials partnerships",
  local_file = "data/raw/04_trade/neis/curated_agreements.csv")
yir_register_source("neis_partnership_evidence", "NEIS partnership evidence tables (mechanisms and policy evidence)", "NEIS Center",
  "data/reference/partnership_evidence/ (repo)", FAMD, published = "2026-11-17", units = "evidence items",
  coverage = "Allied pairs (US, JPN, KOR, AUS, IND, CAN, EU, DEU) and compacts", status = "observed",
  licence = "project-authored; each row cites its source", limitations = "Allied-pair focus; China and emerging-economy links absent",
  local_file = "data/raw/04_trade/neis/policy_evidence.csv")

# ---- 2. DESTA and GSP (historical context) ---------------------------------------------------------------------------
# OPSI_AGR_BACKUP: folder holding the NEIS agreements layer's raw DESTA/GSP files (git-ignored); needed only when the
# cached copy in data/raw/04_trade/desta is absent.
bk <- Sys.getenv("OPSI_AGR_BACKUP")
desta_dst <- yir_raw(FAMD, "desta", "desta_list_of_treaties.csv")
if (nzchar(bk) && file.exists(file.path(bk, "desta_list_of_treaties.csv"))) invisible(file.copy(file.path(bk, "desta_list_of_treaties.csv"), desta_dst, overwrite = TRUE))
if (!file.exists(desta_dst)) stop("DESTA list not cached: set OPSI_AGR_BACKUP to the agreements layer's data/raw folder")
desta <- utils::read.csv(desta_dst, stringsAsFactors = FALSE, encoding = "latin1")
yir_register_source("desta_2_3", "Design of Trade Agreements (DESTA) list of treaties, v2.3", "Dur, Baccini and Elsig",
  "https://www.designoftradeagreements.org/downloads/", FAMD, published = "2025-09", units = "trade agreements (base treaties)",
  coverage = "1948-Sep 2025", frequency = "irregular", licence = "citation requested; derived counts only",
  limitations = "Ends Sep 2025; 2025 partial", local_file = "data/raw/04_trade/desta/desta_list_of_treaties.csv")
gsp_counts_f <- yir_raw(FAMD, "gsp", "gsp_documents_by_year.csv")
if (file.exists(file.path(bk, "gsp_partnership_documents.csv"))) {
  g <- utils::read.csv(file.path(bk, "gsp_partnership_documents.csv"), stringsAsFactors = FALSE, encoding = "UTF-8")
  g <- unique(g[, c("doc_id", "year")])
  gc <- as.data.frame(table(year = g$year), stringsAsFactors = FALSE); names(gc)[2] <- "n_documents"
  utils::write.csv(gc, gsp_counts_f, row.names = FALSE)
}
gsp_counts <- if (file.exists(gsp_counts_f)) rd(gsp_counts_f) else NULL
yir_register_source("gsp_v1", "Global Strategic Partnership Dataset 1990-2020 (document counts by year)", "Chang-Liao and Fu (Harvard Dataverse)",
  "https://doi.org/10.7910/DVN/UJD7LW", FAMD, published = "2025", units = "partnership documents", coverage = "1990-2020",
  licence = "CC0-1.0", limitations = "Ends 2020", local_file = "data/raw/04_trade/gsp/gsp_documents_by_year.csv")

# ---- 3. WTO RTA export ----------------------------------------------------------------------------------------------
wto_f <- yir_fetch("https://rtais.wto.org/UI/ExportAllRTAList.aspx", file.path(FAMD, "wto", "wto_rta_all.xlsx"))
wto <- as.data.frame(readxl::read_excel(wto_f))
yir_register_source("wto_rtais", "WTO Regional Trade Agreements database (all RTAs export)", "World Trade Organization",
  "https://rtais.wto.org/UI/ExportAllRTAList.aspx", FAMD, units = "RTAs notified", coverage = "1948-2026",
  frequency = "continuous", licence = "WTO terms of use", limitations = "Notification lags signature; some agreements (e.g. RCEP goods notification) can be missing or late; 2026 is partial",
  local_file = "data/raw/04_trade/wto/wto_rta_all.xlsx")

# ---- 4. World Bank: manufacturing value added + country metadata ------------------------------------------------------
mva_f <- yir_fetch("https://api.worldbank.org/v2/country/all/indicator/NV.IND.MANF.CD?format=json&per_page=20000&date=2019:2025",
                   file.path(FAMD, "wdi", "wdi_nv_ind_manf_cd.json"))
cty_f <- yir_fetch("https://api.worldbank.org/v2/country?format=json&per_page=400", file.path(FAMD, "wdi", "wb_countries.json"))
mj <- jsonlite::fromJSON(mva_f)[[2]]
mva_all <- data.frame(iso3 = mj$countryiso3code, year = as.integer(mj$date), value = mj$value, stringsAsFactors = FALSE)
mva_all <- mva_all[!is.na(mva_all$value) & nzchar(mva_all$iso3), ]
mva_all <- mva_all[order(mva_all$iso3, -mva_all$year), ]
mva <- mva_all[!duplicated(mva_all$iso3), ]; names(mva)[3] <- "mva_usd"
mva$iso3[mva$iso3 == "EUU"] <- "EU"
cj <- jsonlite::fromJSON(cty_f)[[2]]
countries <- data.frame(iso3 = cj$id, name = cj$name, region = cj$region$value, lon = suppressWarnings(as.numeric(cj$longitude)),
                        lat = suppressWarnings(as.numeric(cj$latitude)), stringsAsFactors = FALSE)
countries$iso3[countries$iso3 == "EUU"] <- "EU"
# Places the World Bank API does not list or locate: coordinates of the capital (Avarua, Taipei) or a centroid
# for the African bloc node, and Brussels for the EU.
extra <- data.frame(iso3 = c("COK", "TWN", "AFR53"), name = c("Cook Islands", "Taiwan", "53 African countries"),
                    region = c("East Asia & Pacific", "East Asia & Pacific", "Sub-Saharan Africa"),
                    lon = c(-159.78, 121.56, 20), lat = c(-21.21, 25.04, 3), stringsAsFactors = FALSE)
countries <- rbind(countries[!countries$iso3 %in% extra$iso3, ], extra)
countries[countries$iso3 == "EU", c("lon", "lat")] <- countries[countries$iso3 == "BEL", c("lon", "lat")]
countries$region[countries$iso3 == "EU"] <- "Europe & Central Asia"
valid_iso3 <- unique(c(countries$iso3[countries$region != "Aggregates" & !is.na(countries$region)], "COK", "TWN"))
valid_iso3 <- setdiff(valid_iso3, "EU")
yir_register_source("wdi_mva", "Manufacturing, value added (current US$), NV.IND.MANF.CD", "World Bank WDI",
  "https://api.worldbank.org/v2/country/all/indicator/NV.IND.MANF.CD", FAMD, units = "current US$", coverage = "latest year 2019-2025 per country",
  frequency = "annual", licence = "CC BY 4.0", limitations = "Latest available year differs by country (mostly 2023-2024); Taiwan and Cook Islands absent; EU aggregate = EUU",
  local_file = "data/raw/04_trade/wdi/wdi_nv_ind_manf_cd.json")

# ---- 5. 2026 database ----------------------------------------------------------------------------------------------
rec <- rd(yir_raw(FAMD, "manual", "agreements_2026_records.csv"), colClasses = "character")
fin <- rd(yir_raw(FAMD, "manual", "finance_ladder.csv"))
fin$nested_in[is.na(fin$nested_in)] <- ""
dlv <- rd(yir_raw(FAMD, "manual", "delivery_evidence.csv"))
unv <- rd(yir_raw(FAMD, "manual", "unverified_candidates.csv"))
rec <- coop_fill_from_neis(rec, curated)
probs <- coop_validate(rec, valid_iso3, fin, dlv)
if (length(probs)) stop("4A validation failed:\n- ", paste(probs, collapse = "\n- "))
rec$status_label <- unname(COOP_STATUS[rec$status])
rec$class_label <- unname(COOP_CLASS[rec$arrangement_class])
rec$international <- rec$form != "national_programme"
rec$n_delivery_items <- as.integer(table(factor(dlv$agreement_id, rec$agreement_id)))
yir_register_source("yir_agreements_2026", "NEIS 2026 agreements database (hand-verified records, finance ladder, delivery evidence)",
  "NEIS Center (this project)", "data/raw/04_trade/manual/agreements_2026_records.csv", FAMD, retrieved = "2026-12-02",
  units = "agreements", coverage = "Agreements announced, concluded, expanded or operationalised in 2026", status = "announced",
  licence = "project-authored; each row cites its source", limitations = "Not exhaustive: allied architecture over-represented relative to China-led and South-South agreements; see unverified_candidates.csv",
  local_file = "data/raw/04_trade/manual/agreements_2026_records.csv")

out(rec, "agreements_2026.csv")
out(coop_participants_long(rec), "agreements_2026_participants.csv")
out(coop_instruments_long(rec), "agreements_2026_instruments.csv")
out(coop_tech_long(rec), "agreements_2026_technologies.csv")
out(fin, "finance_ladder.csv")
out(coop_finance_totals(fin), "finance_totals_investment.csv")
out(coop_finance_totals(fin, "purchase_commitment"), "finance_totals_purchases.csv")
out(dlv, "delivery_evidence.csv")
out(unv, "unverified_candidates.csv")

# ---- 6. Network, matrix and status inputs ----------------------------------------------------------------------------
names_map <- c(YIR_COUNTRY_SHORT, EU = "EU", AFR53 = "Africa (53)",
               stats::setNames(countries$name, countries$iso3)[setdiff(countries$iso3, names(YIR_COUNTRY_SHORT))])
names_map[c("ARE", "GBR", "COD", "KOR", "SAU", "LAO", "KHM", "MMR", "BRN", "VNM", "EGY", "SVK", "COK", "NCL", "UZB", "QAT", "KAZ", "GIN")] <-
  c("UAE", "UK", "DR Congo", "Korea", "Saudi Arabia", "Laos", "Cambodia", "Myanmar", "Brunei", "Vietnam", "Egypt", "Slovakia",
    "Cook Islands", "New Caledonia", "Uzbekistan", "Qatar", "Kazakhstan", "Guinea")
nodes <- coop_nodes(rec, mva, names_map)
nodes$region <- countries$region[match(nodes$id, countries$iso3)]
out(nodes, "network_nodes.csv")
out(coop_pair_edges(rec), "network_pair_edges.csv")
out(coop_hyper_edges(rec), "network_hyper_edges.csv")
out(countries[, c("iso3", "name", "region", "lon", "lat")], "country_coords.csv")
out(mva, "wdi_mva_latest.csv")
for (b in c("country", "technology", "instrument", "form", "class")) out(coop_status_by(rec, b), paste0("status_by_", b, ".csv"))

# ---- 7. 4E historical series -----------------------------------------------------------------------------------------
hist_cur <- data.frame(id = curated$curated_id, year = as.integer(substr(ifelse(is.na(curated$announcement_date), curated$signature_date,
  curated$announcement_date), 1, 4)), arrangement_class = coop_class_from_curated(curated), source = "neis_curated", stringsAsFactors = FALSE)
in_cur <- vapply(coop_split(rec$neis_ref), function(v) any(v %in% curated$curated_id), TRUE)
new26 <- rec[!in_cur, ]  # records that cite a curated row are counted once, through the curated row
new26 <- new26[new26$international, ]
first_year <- as.integer(substr(ifelse(coop_blank(new26$announce_date), new26$sign_date, new26$announce_date), 1, 4))
hist_new <- data.frame(id = new26$agreement_id, year = first_year, arrangement_class = new26$arrangement_class,
                       source = "yir_2026", stringsAsFactors = FALSE)
# Records of the 2026 database that are NEIS mechanisms first agreed earlier (e.g. the 2025 US-Japan MOU) keep their
# original year; curated rows already in hist_cur are not added twice.
hist_new <- hist_new[!hist_new$id %in% hist_cur$id, ]
hist <- rbind(hist_cur, hist_new)
hist <- hist[!(hist$id == "EU-CRM-USA-2026"), ]  # duplicate of US-CRM-EUU-2026 in the NEIS layer
fta_hist <- hist$arrangement_class == "conventional_fta"
series_class <- coop_class_series(hist[!fta_hist, ])
series_class$source <- "NEIS records (curated layer + 2026 database)"
out(hist, "history_records.csv")
out(series_class, "history_by_class.csv")
fta <- rbind(coop_wto_series(wto), coop_desta_series(desta))
if (!is.null(gsp_counts)) fta <- rbind(fta, data.frame(year = 2015:2026, n = ifelse(2015:2026 <= 2020,
  gsp_counts$n_documents[match(2015:2026, gsp_counts$year)], NA), series = "GSP strategic-partnership documents"))
out(fta, "history_fta_series.csv")
message("4A database: ", nrow(rec), " records (", sum(rec$international), " international); validation passed")
