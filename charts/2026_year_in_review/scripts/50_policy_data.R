# Chart family 5 (industrial policy), step 1: copy the read-only NEIS inputs into data/raw/05_industrial_policy/ and
# build the processed tables every chart reads (data/processed/05_industrial_policy/).
#
# Inputs (other worktrees are READ-ONLY; nothing is written there). Paths come from env vars, defaulting to sibling
# worktrees of this one (osi-worktrees/<name>):
#   POL_IPS_DIR       ipstrength  (feat/industrial-policy-strength, methodology 0.9.0, commit 38bc8312)
#   POL_SUBSIDY_DIR   ausub       (feat/aus-subsidy-ledger, 7f9aeca6): ledgers + comparison inputs
#   POL_FEDSPEND_DIR  fedspend    (feat/federal-spending-tracker): US obligations + tax expenditures
#   POL_STAGES_DIR    stages      (AIB strategic_position_tbl.csv, scripts/26)
#
# Usage: Rscript scripts/50_policy_data.R
source(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])), "lib_render.R"))
source(yir_path("R", "policy_data.R"))
FAMD <- "05_industrial_policy"
wt <- dirname(REPO_ROOT)
env_dir <- function(v, d) { x <- Sys.getenv(v, file.path(wt, d)); if (!dir.exists(x)) stop(v, " not found: ", x); normalizePath(x, winslash = "/") }
IPS <- env_dir("POL_IPS_DIR", "ipstrength"); SUB <- env_dir("POL_SUBSIDY_DIR", "ausub")
FED <- env_dir("POL_FEDSPEND_DIR", "fedspend"); STG <- env_dir("POL_STAGES_DIR", "stages")
raw <- function(...) yir_raw(FAMD, ...)
out <- function(...) yir_processed(FAMD, ...)
cp <- function(from, to) { stopifnot(file.exists(from)); file.copy(from, to, overwrite = TRUE); invisible(to) }
rd <- function(f) utils::read.csv(f, stringsAsFactors = FALSE, check.names = FALSE, encoding = "UTF-8")
wcsv <- function(x, f) utils::write.csv(x, f, row.names = FALSE, na = "")
git_head <- function(d) tryCatch(system2("git", c("-C", shQuote(d), "rev-parse", "--short", "HEAD"), stdout = TRUE), error = function(e) NA)

# ---- 1. IPS outputs and inputs (19 country sets) ----------------------------------------------------------------------
ips_rows <- list()
for (s in names(POL_SETS)) {
  dir.create(raw("ips", s), recursive = TRUE, showWarnings = FALSE)
  for (f in c("cell_scores.csv", "policy_scores.csv")) cp(file.path(IPS, "data", "processed", "industrial_policy", s, f), raw("ips", s, f))
  for (f in c("records.yml", "contexts.csv")) cp(file.path(IPS, "data", "reference", "industrial_policy", s, f), raw("ips", s, f))
  x <- rd(raw("ips", s, "cell_scores.csv")); x$set <- s
  ips_rows[[s]] <- x
}
ips <- do.call(rbind, ips_rows); rownames(ips) <- NULL
stopifnot(all(ips$methodology_version == "0.9.0"), !anyDuplicated(ips[, c("country", "tech", "stage")]),
          all(ips$stage %in% POL_STAGES), all(ips$tech %in% POL_TECHS), nrow(ips) == 66 * length(POL_SETS))
wcsv(ips, out("ips_cells.csv"))
ips_commit <- git_head(IPS)
yir_register_source("ips_cell_scores", "NEIS Industrial Policy Strength module, cell scores (19 country sets)", "NEIS Center (internal)",
  "osi-worktrees/ipstrength data/processed/industrial_policy/<set>/cell_scores.csv", FAMD, published = "2026-11-30",
  units = "strength 0-100 (need-weighted coverage of binding constraints); intensity 0-100", coverage = "19 countries x 11 technologies x 6 stages",
  frequency = "snapshot", status = "estimate", licence = "internal",
  limitations = paste0("Methodology 0.9.0, draft, unreviewed outside the US Batteries/Solar/Grid pilot; record depth differs by country (US 123 records, others 10-55); commit ", ips_commit),
  local_file = sprintf("data/raw/%s/ips/", FAMD))

# Record inventory (status, dates, legal form, dollars) for the methodology review and the cutoff variants.
inv <- do.call(rbind, lapply(names(POL_SETS), function(s) {
  y <- yaml::read_yaml(raw("ips", s, "records.yml"))$records
  do.call(rbind, lapply(y, function(r) {
    g <- function(k) if (is.null(r[[k]])) NA_character_ else as.character(r[[k]])[1]
    ev <- function(k) if (is.null(r$evidence[[k]]$value)) NA_character_ else paste(unlist(r$evidence[[k]]$value), collapse = ";")
    mp <- r$mappings
    data.frame(set = s, country = g("country"), policy_id = g("policy_id"), policy_name = g("policy_name"), status = g("status"),
               announcement_date = g("announcement_date"), implementation_date = g("implementation_date"),
               legal_form = ev("legal_form"), archetype = g("instrument_archetype"), source_database = g("source_database"),
               financial_value_usd = suppressWarnings(as.numeric(g("financial_value_usd"))), n_cells = length(mp),
               eu_wide = grepl("^EU-", g("policy_id")), materiality_basis = paste(sub("^materiality_", "", grep("^materiality_", names(r$evidence), value = TRUE)), collapse = ";"),
               techs = paste(unique(vapply(mp, function(m) as.character(m$tech), character(1))), collapse = ";"),
               stringsAsFactors = FALSE)
  }))
}))
inv$record_date <- as.character(pol_record_date(inv$announcement_date, inv$implementation_date))
wcsv(inv, out("ips_record_inventory.csv"))
message(sprintf("IPS: %d cells, %d records (%d dated after 2025-12-01; %d undated)", nrow(ips), nrow(inv),
                sum(as.Date(inv$record_date) > as.Date("2025-12-01"), na.rm = TRUE), sum(is.na(inv$record_date))))

# ---- 2. AIB strategic position extract ---------------------------------------------------------------------------------
spt <- data.table::fread(file.path(STG, "data", "processed", "outputs", "strategic_position_tbl.csv"),
  select = c("iso3", "tech", "supply_chain", "competitive_position_score", "competitive_position_percentile", "strategic_need_score",
             "supply_chain_need", "deployment_need", "industrial_opportunity", "strategic_posture", "trade_benchmark_exports",
             "trade_benchmark_share", "trade_benchmark_rca", "imports_usd", "trade_benchmark_period", "china_share", "import_hhi"),
  data.table = FALSE)
spt <- spt[spt$iso3 %in% c(POL_SETS, "EU"), ]
names(spt)[names(spt) == "supply_chain"] <- "stage"
wcsv(spt, raw("aib_strategic_position_extract.csv"))
yir_register_source("aib_strategic_position", "AIB Explorer strategic position table (competitive position, strategic need, opportunity, trade benchmark)",
  "NEIS Center (internal)", "osi-worktrees/stages data/processed/outputs/strategic_position_tbl.csv (scripts/26)", FAMD,
  published = as.character(as.Date(file.info(file.path(STG, "data", "processed", "outputs", "strategic_position_tbl.csv"))$mtime)),
  units = "scores 0-1; trade USD (2022-2024 average)", coverage = "country x 11 technologies x 6 stages", frequency = "snapshot",
  status = "estimate", licence = "internal", limitations = "Same vintage the IPS build used for strategic need and competitive positions.",
  local_file = sprintf("data/raw/%s/aib_strategic_position_extract.csv", FAMD))

# ---- 3. Fiscal ledgers at technology x stage detail ----------------------------------------------------------------------
# Rules follow ausub scripts/53 (docs/subsidy-comparison-methodology.md): scope in/adjacent; programme administration and
# out-of-scope lines dropped; subsidy value (CEEPR apples-to-apples); IEA public RD&D replaces ledger R&D rows where the
# IEA reports the country (not the EU, which keeps its Horizon rows), here by IEA technology; Japan's Green Innovation
# Fund theme ceilings spread over FY2021-30; demand-side purchase incentives for AUS/JPN/KOR from the curated file with
# the two overlap exclusions; the EU ledger holds RRF energy spending of the 24 member states without their own ledger
# (DEU/FRA/ITA RRF rows sit in their national ledgers), so EU + members add up. All values 2024 USD (FRED annual FX x BEA
# nonresidential fixed investment deflator, as the ledgers do).
dir.create(raw("ledgers"), showWarnings = FALSE)
for (iso in POL_LEDGER_ISO) cp(file.path(SUB, "data", "processed", paste0(iso, "_subsidies"), paste0(iso, "_subsidy_records.csv")),
                               raw("ledgers", paste0(iso, "_subsidy_records.csv")))
cp(file.path(SUB, "data", "processed", "subsidy_comparison", "iea_rdd_lcu.csv"), raw("iea_rdd_lcu.csv"))
cp(file.path(SUB, "data", "processed", "subsidy_comparison", "imf_ngdpd.json"), raw("imf_ngdpd.json"))
cp(file.path(SUB, "data", "processed", "subsidy_comparison", "subsidy_gdp_comparison.csv"), raw("ausub_subsidy_gdp_comparison.csv"))
cp(file.path(SUB, "data", "reference", "demand_side", "demand_side.csv"), raw("demand_side.csv"))
cp(file.path(SUB, "config", "fx_series.csv"), raw("fx_series.csv"))
cur <- rbind(data.frame(iso = "aus", currency = "AUD"), rd(file.path(SUB, "config", "subsidy_currencies.csv")))
cur <- cur[cur$iso %in% POL_LEDGER_ISO, ]
fxs <- rd(raw("fx_series.csv"))
defl_f <- cp(file.path(SUB, "data", "raw", "jpn_subsidies", "fred_A008RD3Q086SBEA.csv"), raw("fred_A008RD3Q086SBEA.csv"))
dq <- rd(defl_f); dq$year <- as.integer(substr(dq[[1]], 1, 4)); dq$v <- suppressWarnings(as.numeric(dq[[2]]))
defl <- stats::aggregate(v ~ year, data = dq[!is.na(dq$v), ], FUN = mean); names(defl)[2] <- "value"
to2024 <- function(y) 1 / pol_deflator(defl, y)
fx_fun <- function(iso) {   # USD per LCU by year (latest rate carried forward)
  ccy <- cur$currency[cur$iso == iso]; x <- fxs[fxs$currency == ccy, ]
  f <- cp(file.path(SUB, "data", "raw", paste0(iso, "_subsidies"), paste0("fred_", x$fred_series, ".csv")), raw(paste0("fred_", x$fred_series, ".csv")))
  d <- rd(f); d <- data.frame(year = as.integer(substr(d[[1]], 1, 4)), v = suppressWarnings(as.numeric(d[[2]]))); d <- d[!is.na(d$v), ]
  if (x$quote == "lcu_per_usd") d$v <- 1 / d$v
  function(y) vapply(y, function(yy) d$v[which.max(ifelse(d$year <= yy, d$year, -Inf))], numeric(1))
}
num <- function(x) { v <- suppressWarnings(as.numeric(x)); v[is.na(v)] <- 0; v }
iea <- rd(raw("iea_rdd_lcu.csv"))
ledger_rows <- function(iso) {
  r <- rd(raw("ledgers", paste0(iso, "_subsidy_records.csv")))
  ccy <- tolower(cur$currency[cur$iso == iso]); ISO <- toupper(iso)
  dem <- if (is.null(r$demand_side)) rep(FALSE, nrow(r)) else r$demand_side %in% c("TRUE", TRUE)
  d <- data.frame(country = ISO, year = as.integer(r$year), scope = r$scope, archetype = r$archetype, tech = r$tech, stage = r$stage,
                  type = ifelse(dem, "Purchase and deployment incentives", pol_support_type(r$instrument, r$archetype)),
                  usd2024 = num(r$subsidy_usd2024), program = r$program, source = paste0(iso, " ledger"), stringsAsFactors = FALSE)
  d <- d[d$scope %in% c("in", "adjacent") & !d$archetype %in% POL_DROP_ARCHETYPES, ]
  has_iea <- any(iea$iso3 == ISO & iea$tech == "TOTAL") && ISO != "EU"
  if (!has_iea) return(d)
  usd <- fx_fun(iso)
  gi <- d[grepl("グリーンイノベーション", d$program), , drop = FALSE]   # Green Innovation Fund
  d <- d[d$type != "RD&D", , drop = FALSE]
  x <- iea[iea$iso3 == ISO, ]; x$usd2024 <- num(x$lcu_m) * 1e6 * usd(as.integer(x$year)) * to2024(as.integer(x$year))
  tot <- x[x$tech == "TOTAL", ]; byt <- x[x$tech != "TOTAL", ]
  rest <- merge(tot[, c("year", "usd2024")], stats::aggregate(usd2024 ~ year, data = byt, FUN = sum), by = "year", suffixes = c("", "_t"))
  rows <- rbind(data.frame(year = byt$year, tech = byt$tech, usd2024 = byt$usd2024),
                data.frame(year = rest$year, tech = "RD&D (other / unallocated)", usd2024 = rest$usd2024 - rest$usd2024_t))
  d <- rbind(d, data.frame(country = ISO, year = as.integer(rows$year), scope = "in", archetype = "rd_grant_mission", tech = rows$tech,
                           stage = "All", type = "RD&D", usd2024 = rows$usd2024, program = "IEA public energy RD&D", source = "IEA RD&D"))
  if (nrow(gi)) {   # theme ceilings spread evenly over FY2021-FY2030 (the ledger rows are converted at their own year)
    g <- stats::aggregate(usd2024 ~ tech, data = gi, FUN = sum)
    d <- rbind(d, do.call(rbind, lapply(2021:2030, function(y) data.frame(country = ISO, year = y, scope = "in", archetype = "rd_grant_mission",
      tech = g$tech, stage = "All", type = "RD&D", usd2024 = g$usd2024 / 10, program = "Green Innovation Fund (spread FY2021-30)", source = "jpn ledger"))))
  }
  d
}
fiscal <- do.call(rbind, lapply(POL_LEDGER_ISO, ledger_rows))

# Demand side (AUS, JPN, KOR), grants and tax expenditures only, with the comparison's overlap exclusions.
ds <- rd(raw("demand_side.csv")); names(ds)[1] <- sub("^﻿", "", names(ds)[1])
ds <- ds[ds$instrument %in% c("grant", "tax_expenditure") & tolower(ds$country) %in% POL_LEDGER_ISO, ]
ds <- ds[!(ds$country == "JPN" & ds$technology == "grid batteries") &
           !(ds$country == "KOR" & grepl("feed-in", ds$program, ignore.case = TRUE) & as.integer(ds$calendar_year_assigned) <= 2023), ]
ds_rows <- do.call(rbind, lapply(unique(ds$country), function(iso) {
  x <- ds[ds$country == iso, ]; y <- as.integer(x$calendar_year_assigned); usd <- fx_fun(tolower(iso))
  data.frame(country = iso, year = y, scope = "in", archetype = "capital_grant", tech = pol_demand_tech(x$technology), stage = "Deployment",
             type = "Purchase and deployment incentives", usd2024 = num(x$amount_lcu) * usd(y) * to2024(y), program = x$program,
             source = "demand-side file", stringsAsFactors = FALSE)
}))
fiscal <- rbind(fiscal, ds_rows)

# United States: tracker obligations (support lines, not Treasury accounts 020-) + Treasury tax expenditures (first-year
# estimates by fiscal year); consumer credits 25D / 30D count as purchase incentives. Fiscal years, nominal -> 2024 USD.
b <- data.table::fread(file.path(FED, "data", "processed", "federal_spending", "file_b_lines.csv"),
                       select = c("fiscal_year", "federal_account_symbol", "counts_as_support", "scope", "archetype", "tech", "stage", "obligations", "legislation"),
                       data.table = FALSE, colClasses = list(character = "federal_account_symbol"))
b <- b[as.logical(b$counts_as_support) & !startsWith(b$federal_account_symbol, "020-"), ]
bs <- stats::aggregate(obligations ~ fiscal_year + scope + archetype + tech + stage + legislation, data = b, FUN = sum)
wcsv(bs, raw("us_file_b_support_aggregated.csv"))
te <- rd(file.path(FED, "data", "processed", "federal_spending", "tax_expenditures.csv")); te <- te[te$first_year %in% c("TRUE", TRUE), ]
wcsv(te, raw("us_tax_expenditures_first_year.csv"))
us <- rbind(
  data.frame(country = "USA", year = as.integer(bs$fiscal_year), scope = bs$scope, archetype = bs$archetype, tech = bs$tech, stage = bs$stage,
             type = pol_support_type("", bs$archetype), usd2024 = bs$obligations * to2024(as.integer(bs$fiscal_year)), program = bs$legislation,
             source = "US tracker obligations"),
  data.frame(country = "USA", year = as.integer(te$fiscal_year), scope = te$scope, archetype = te$archetype, tech = te$tech, stage = te$stage,
             type = ifelse(grepl("^25D$|30D", te$provision), "Purchase and deployment incentives", "Tax credits"),
             usd2024 = num(te$amount) * to2024(as.integer(te$fiscal_year)), program = te$provision, source = "US tax expenditures"))
us <- us[us$scope %in% c("in", "adjacent") & !us$archetype %in% POL_DROP_ARCHETYPES, ]
fiscal <- rbind(fiscal, us)
fiscal$stage[is.na(fiscal$stage) | !nzchar(fiscal$stage)] <- "All"
# Project-level adjustment (documented in notes/05_industrial_policy.md): the Italy ledger files the whole Superbonus
# 110% building tax credit (EUR 166bn, mostly insulation, heating, windows and seismic works) under Solar | Deployment.
# Charts use it as Buildings efficiency (outside the 11 technologies); `*_as_filed` columns keep the ledger's filing.
sb <- fiscal$country == "ITA" & grepl("Superbonus", fiscal$program) & fiscal$tech %in% "Solar"
sb_avg <- sum(fiscal$usd2024[sb & fiscal$year %in% POL_FISCAL_YEARS]) / length(POL_FISCAL_YEARS)
fiscal$tech[sb] <- "Buildings efficiency"; fiscal$adjusted <- ifelse(sb, "ITA Superbonus moved from Solar to Buildings efficiency", "")
message(sprintf("Italy Superbonus reclassified: USD %.1fbn a year (2021-25, 2024 USD) out of Solar | Deployment", sb_avg / 1e9))
wcsv(fiscal, out("fiscal_rows.csv"))

cells <- pol_window_avg(fiscal)
cells$type_group <- ifelse(cells$tech %in% POL_FOSSIL_TECHS & cells$type != "RD&D", "Fossil fuel producer support",
                    ifelse(cells$tech == "Transport (non-EV)" & cells$type != "RD&D", "Non-EV vehicles and transport", cells$type))
wcsv(cells, out("fiscal_cells_2021_25.csv"))
yearly <- stats::aggregate(usd2024 ~ country + year + tech, data = transform(fiscal, tech = ifelse(is.na(tech), "(none)", tech)), FUN = sum)
wcsv(yearly, out("fiscal_country_tech_year.csv"))

# Cross-check against the published comparison (2021-25, nominal USD there, 2024 USD here: ~5-15% apart is expected).
cmp <- rd(raw("ausub_subsidy_gdp_comparison.csv"))
cn <- c(USA = "United States", AUS = "Australia", JPN = "Japan", KOR = "Korea", CAN = "Canada", DEU = "Germany", FRA = "France", ITA = "Italy",
        GBR = "United Kingdom", IND = "India", BRA = "Brazil", ARG = "Argentina", MEX = "Mexico", IDN = "Indonesia", SAU = "Saudi Arabia",
        ZAF = "South Africa", TUR = "Turkiye", EU = "European Union", CHN = "China")
mine <- stats::aggregate(usd2024 ~ country, data = cells, FUN = sum)
qc <- data.frame(country = names(cn), ausub_total_usd_nominal_5yr = vapply(cn, function(n) sum(cmp$usd[cmp$country == n]), numeric(1)))
qc$yir_total_usd2024_5yr <- 5 * mine$usd2024[match(qc$country, mine$country)]
qc$ratio <- qc$yir_total_usd2024_5yr / qc$ausub_total_usd_nominal_5yr
wcsv(qc, out("qc_fiscal_vs_ausub_comparison.csv"))
print(qc, digits = 3)

# GDP (IMF WEO NGDPD, current USD bn) -> 2024 USD with the same deflator.
gj <- jsonlite::fromJSON(raw("imf_ngdpd.json"))$values$NGDPD
gdp <- do.call(rbind, lapply(c(unname(POL_SETS), "EU"), function(iso) { v <- gj[[iso]]; y <- as.integer(names(v))
  data.frame(country = iso, year = y, gdp_usd = 1e9 * unlist(v), gdp_usd2024 = 1e9 * unlist(v) * to2024(y)) }))
gdp <- gdp[gdp$year %in% 2018:2026, ]
wcsv(gdp, out("gdp.csv"))

for (src in list(
  list("subsidy_ledgers", "NEIS subsidy-value ledgers (18: 17 G20 economies ex-US + EU) at technology x stage", "NEIS Center (internal)",
       "osi-worktrees/ausub data/processed/<iso>_subsidies/<iso>_subsidy_records.csv", "2024 USD subsidy value (CEEPR apples-to-apples)",
       "Central/federal government only (China: central only, provincial support excluded); EU = EU budget, EU funds, EIB Group and the RRF energy spending of the 24 member states without a ledger"),
  list("us_federal_spending_tracker", "NEIS federal spending tracker: Treasury File B obligations and tax expenditures", "NEIS Center (internal) from USAspending / Treasury OTA",
       "osi-worktrees/fedspend data/processed/federal_spending/{file_b_lines,tax_expenditures}.csv", "nominal USD by fiscal year, converted to 2024 USD",
       "Obligations, not outlays; tax expenditures are Treasury first-year estimates (claims-based)"),
  list("iea_rdd", "IEA Energy Technology RD&D Budgets (public, national currency), via ausub scripts/54", "IEA", "https://www.iea.org/data-and-statistics/data-product/energy-technology-rd-and-d-budget-database-2",
       "LCU million, nominal", "No US data after 2015 (US uses tracker R&D obligations); EU keeps its own Horizon rows"),
  list("imf_weo_ngdpd", "IMF World Economic Outlook nominal GDP (NGDPD)", "IMF", "https://www.imf.org/external/datamapper/api/v1/NGDPD", "USD bn, current", "WEO projections for 2026 onward"),
  list("bea_deflator", "BEA implicit price deflator, private nonresidential fixed investment (FRED A008RD3Q086SBEA)", "BEA via FRED",
       "https://fred.stlouisfed.org/series/A008RD3Q086SBEA", "index, quarterly -> annual mean, 2024 = 1", "Same deflator the ledgers use (CEEPR method)"),
  list("fred_fx", "Federal Reserve H.10 / OECD MEI annual exchange rates via FRED", "Federal Reserve / OECD via FRED", "https://fred.stlouisfed.org/", "LCU per USD", "Annual averages"),
  list("demand_side", "Curated demand-side purchase incentives (AUS, JPN, KOR)", "NEIS Center (internal)", "osi-worktrees/ausub data/reference/demand_side/demand_side.csv",
       "LCU", "Only AUS/JPN/KOR; other ledgers flag their own demand-side rows")))
  yir_register_source(src[[1]], src[[2]], src[[3]], src[[4]], FAMD, units = src[[5]], limitations = src[[6]], status = "estimate",
                      frequency = "annual", local_file = sprintf("data/raw/%s/", FAMD))

# ---- 4. Country x technology table (5B, 5C, 5G) ------------------------------------------------------------------------
ts <- pol_tech_strength(ips)
tsn <- pol_tech_strength(ips, "need"); ts$strength_needw <- tsn$strength[match(paste(ts$country, ts$tech), paste(tsn$country, tsn$tech))]
tsx <- pol_tech_strength(ips, "max"); ts$strength_max <- tsx$strength[match(paste(ts$country, ts$tech), paste(tsx$country, tsx$tech))]
intens <- ips; intens$strength <- intens$intensity
ti <- pol_tech_strength(intens); ts$intensity <- ti$strength[match(paste(ts$country, ts$tech), paste(ti$country, ti$tech))]
tf <- pol_tech_fiscal(cells)
manuf <- cells[cells$stage %in% POL_PRODUCING & cells$type != "RD&D", ]
tfm <- pol_tech_fiscal(manuf)
tdep <- pol_tech_fiscal(cells[cells$stage == "Deployment", ])
trd <- pol_tech_fiscal(cells[cells$type == "RD&D", ])
grid_ct <- expand.grid(country = POL_ROWS, tech = c(POL_TECHS, "Critical minerals"), stringsAsFactors = FALSE)
ct <- merge(grid_ct, ts, by = c("country", "tech"), all.x = TRUE)
k <- paste(ct$country, ct$tech)
ct$fiscal_usd2024 <- tf$usd2024[match(k, paste(tf$country, tf$tech))]
ct$fiscal_manuf_usd2024 <- tfm$usd2024[match(k, paste(tfm$country, tfm$tech))]
ct$fiscal_deploy_usd2024 <- tdep$usd2024[match(k, paste(tdep$country, tdep$tech))]
ct$fiscal_rdd_usd2024 <- trd$usd2024[match(k, paste(trd$country, trd$tech))]
has_ledger <- ct$country %in% c(toupper(POL_LEDGER_ISO), "USA")
for (v in c("fiscal_usd2024", "fiscal_manuf_usd2024", "fiscal_deploy_usd2024", "fiscal_rdd_usd2024")) ct[[v]][has_ledger & is.na(ct[[v]])] <- 0
ct$fiscal_status <- pol_fiscal_status(ct$fiscal_usd2024, has_ledger)
g5 <- stats::aggregate(gdp_usd2024 ~ country, data = gdp[gdp$year %in% POL_FISCAL_YEARS, ], FUN = mean)
ct$gdp_usd2024_avg <- g5$gdp_usd2024[match(ct$country, g5$country)]
ct$fiscal_pct_gdp <- 100 * ct$fiscal_usd2024 / ct$gdp_usd2024_avg
# Sectoral activity proxy: the country's goods trade (exports + imports, AIB trade benchmark, 2022-24 average) in the
# technology's producing stages; compared with manufacturing-side support only (deployment and RD&D excluded).
spt$trade <- rowSums(cbind(spt$trade_benchmark_exports, spt$imports_usd), na.rm = TRUE)
sp_p <- spt[spt$stage %in% POL_PRODUCING, ]
tr <- stats::aggregate(trade ~ iso3 + tech, data = sp_p, FUN = sum)
cmt <- merge(sp_p, POL_CRITMIN_CELLS, by = c("tech", "stage")); trc <- stats::aggregate(trade ~ iso3, data = cmt, FUN = sum); trc$tech <- "Critical minerals"
tr <- rbind(tr, trc[, c("iso3", "tech", "trade")])
ct$trade_usd <- tr$trade[match(k, paste(tr$iso3, tr$tech))]
ct$fiscal_manuf_per_100_trade <- ifelse(ct$trade_usd > 0, 100 * ct$fiscal_manuf_usd2024 / ct$trade_usd, NA)
ct$fiscal_usd2024_as_filed <- ct$fiscal_usd2024
ct$fiscal_usd2024_as_filed[ct$country == "ITA" & ct$tech == "Solar"] <- ct$fiscal_usd2024[ct$country == "ITA" & ct$tech == "Solar"] + sb_avg
ct$fiscal_negative_net <- has_ledger & !is.na(ct$fiscal_usd2024) & ct$fiscal_usd2024 < 0
ct$glyph <- pol_glyph(ct$strength, ct$fiscal_status)
ct <- ct[order(match(ct$country, POL_ROWS), match(ct$tech, c(POL_TECHS, "Critical minerals"))), ]
wcsv(ct, out("country_tech.csv"))

# Cell level (5D, 5F): IPS cells + fiscal at stage + AIB capability.
cf <- stats::aggregate(usd2024 ~ country + tech + stage, data = cells[cells$tech %in% POL_TECHS & cells$stage %in% POL_STAGES & cells$type != "RD&D", ], FUN = sum)
cl <- ips[, c("country", "tech", "stage", "maturity", "competitive_position", "strength", "strength_lower", "strength_upper", "intensity",
              "support_pattern", "n_records", "completeness", "confidence", "display_status", "need", "gap", "quadrant", "aib_choice",
              "competitiveness_class", "gateway_capped")]
cl$fiscal_usd2024 <- cf$usd2024[match(paste(cl$country, cl$tech, cl$stage), paste(cf$country, cf$tech, cf$stage))]
cl$fiscal_usd2024[is.na(cl$fiscal_usd2024) & cl$country %in% c(toupper(POL_LEDGER_ISO), "USA")] <- 0
sk <- match(paste(cl$country, cl$tech, cl$stage), paste(spt$iso3, spt$tech, spt$stage))
for (v in c("competitive_position_score", "competitive_position_percentile", "strategic_need_score", "industrial_opportunity", "strategic_posture",
            "trade_benchmark_share", "trade_benchmark_rca", "china_share")) cl[[v]] <- spt[[v]][sk]
wcsv(cl, out("cells.csv"))
message("Processed tables written to ", out())
