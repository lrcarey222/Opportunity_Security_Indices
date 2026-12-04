# Chart family 2 (The financial and physical economies of AI): retrieve, register and process the national data.
#
#   Rscript charts/2026_year_in_review/scripts/20_ai_data.R      (YIR_REFRESH=1 re-downloads)
#
# Writes data/processed/02_ai/*.csv, read by 22_ai_charts.R and 23_ai_sensitivity.R. Regional EIA-930 data are in
# 21_ai_regional_data.R (large downloads, kept separate).
source(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])), "lib_render.R"))
source(yir_path("R", "ai_data.R"))
suppressPackageStartupMessages(library(readxl))
FAMILY <- "02_ai"
rd <- function(f, ...) utils::read.csv(f, stringsAsFactors = FALSE, check.names = FALSE, na.strings = c("", "NA", "."), ...)
out <- function(df, name) { utils::write.csv(df, yir_processed(FAMILY, name), row.names = FALSE, na = ""); invisible(df) }
SEC_UA <- Sys.getenv("YIR_SEC_UA", "NEIS-Center research-data-bot research-data@example.org")  # generic, no personal data
Q_FROM <- "2021Q1"; Q_TO <- "2026Q4"
QS <- ai_qseq(Q_FROM, Q_TO)

series <- list()   # quarterly long table: series_id, quarter, value, unit, kind (price|flow_t4q|stock|flow_rate)
add <- function(id, quarter, value, unit, kind, note = "") {
  series[[id]] <<- data.frame(series_id = id, quarter = quarter, value = value, unit = unit, kind = kind, note = note,
                              stringsAsFactors = FALSE)
}

`%s+%` <- function(a, b) paste0(a, b)

# ---- 1. Equity indices (price return) ---------------------------------------------------------------------------------
fred_ids <- c(NASDAQ100 = "Nasdaq-100 (price index)", SP500 = "S&P 500 (price index)",
              CPIAUCSL = "CPI-U all items (SA)", GDPDEF = "GDP implicit price deflator")
fred <- lapply(names(fred_ids), function(s) {
  url <- paste0("https://fred.stlouisfed.org/graph/fredgraph.csv?id=", s)
  f <- yir_fetch(url, file.path(FAMILY, "fred", paste0(s, ".csv")))
  d <- rd(f); names(d) <- c("date", "value"); d$date <- as.Date(d$date); d$value <- suppressWarnings(as.numeric(d$value))
  yir_register_source(paste0("ai_fred_", s), fred_ids[[s]], if (s %in% c("NASDAQ100")) "Nasdaq via FRED" else
                        if (s == "SP500") "S&P Dow Jones Indices via FRED" else if (s == "CPIAUCSL") "BLS via FRED" else "BEA via FRED",
                      url, FAMILY, units = if (s %in% c("NASDAQ100", "SP500")) "Index level (price return, USD)" else "Index",
                      coverage = "United States", frequency = if (s == "GDPDEF") "quarterly" else if (s == "CPIAUCSL") "monthly" else "daily",
                      licence = if (s == "SP500") "S&P DJI licence via FRED: 10-year window only, cite source" else "Public / FRED terms",
                      limitations = if (s %in% c("NASDAQ100", "SP500")) "Price index: excludes dividends (price return, not total return)" else NA,
                      local_file = f)
  d[!is.na(d$value), ]
}); names(fred) <- names(fred_ids)

giw <- c(SOX = "PHLX Semiconductor Index (SOX)", NQINTEL = "Nasdaq CTA Artificial Intelligence Index",
         NQUSB10 = "Nasdaq US Benchmark Technology Index", NQJP10 = "Nasdaq Japan Technology Index",
         NQKR10 = "Nasdaq Korea Technology Index", NQCN10 = "Nasdaq China Technology Index",
         NQEU10 = "Nasdaq Europe Technology Index", NQTW10 = "Nasdaq Taiwan Technology Index")
equity_daily <- do.call(rbind, lapply(names(giw), function(s) {
  url <- sprintf("https://indexes.nasdaqomx.com/Index/ExportHistory/%s?startDate=2019-01-01T00:00:00.000&endDate=%sT00:00:00.000&timeOfDay=EOD",
                 s, format(Sys.Date(), "%Y-%m-%d"))
  f <- tryCatch(yir_fetch(url, file.path(FAMILY, "nasdaq_giw", paste0(s, ".xlsx"))), error = function(e) NA)
  if (is.na(f)) { message("Nasdaq GIW download failed for ", s); return(NULL) }
  d <- tryCatch(read_excel(f), error = function(e) NULL)
  if (is.null(d) || !nrow(d)) { message("Could not read ", s); return(NULL) }
  yir_register_source(paste0("ai_giw_", s), giw[[s]], "Nasdaq Global Indexes (indexes.nasdaqomx.com, public history export)",
                      "https://indexes.nasdaqomx.com/Index/History/" %s+% s, FAMILY, units = "Index level, USD, price return",
                      coverage = if (s %in% c("SOX", "NQINTEL", "NQUSB10")) "US-listed" else sub("Nasdaq | Technology Index", "", giw[[s]]),
                      frequency = "daily", licence = "Nasdaq website terms; index values cited, not redistributed in bulk",
                      limitations = paste("Price index (no dividends).", if (s == "SOX") "Modified-cap-weighted, 30 US-listed semiconductor firms incl. ADRs (TSMC, ASML)." else
                        if (s == "NQINTEL") "Thematic index (Consumer Technology Association classification); membership changes over time." else
                        "ICB Technology industry, Nasdaq Global methodology, same rules in every country (comparable across countries)."),
                      local_file = f)
  data.frame(index = s, date = as.Date(d[[1]]), value = as.numeric(d[[2]]), stringsAsFactors = FALSE)
}))
equity_daily <- rbind(equity_daily,
  data.frame(index = "NDX", date = fred$NASDAQ100$date, value = fred$NASDAQ100$value),
  data.frame(index = "SPX", date = fred$SP500$date, value = fred$SP500$value))
equity_daily <- equity_daily[!is.na(equity_daily$value) & equity_daily$date >= as.Date("2019-01-01"), ]
equity_daily <- equity_daily[order(equity_daily$index, equity_daily$date), ]
equity_daily <- equity_daily[!duplicated(equity_daily[, c("index", "date")]), ]
out(equity_daily, "equity_daily.csv")
for (s in unique(equity_daily$index)) {
  e <- equity_daily[equity_daily$index == s, ]
  q <- ai_quarterly_mean(e$date, e$value)
  add(paste0("eq_", s), q$quarter, q$value, "index level (quarterly average of daily closes)", "price",
      sprintf("last obs %s", max(e$date)))
}

# ---- 2. Hyperscaler and AI-infrastructure capex (SEC EDGAR XBRL companyfacts) ------------------------------------------
companies <- data.frame(
  ticker = c("MSFT", "GOOGL", "AMZN", "META", "ORCL", "CRWV"),
  cik = c(789019, 1652044, 1018724, 1326801, 1341439, 1769628),
  name = c("Microsoft", "Alphabet", "Amazon", "Meta", "Oracle", "CoreWeave"),
  capex_concept = c("PaymentsToAcquirePropertyPlantAndEquipment", "PaymentsToAcquirePropertyPlantAndEquipment",
                    "PaymentsToAcquireProductiveAssets", "PaymentsToAcquirePropertyPlantAndEquipment",
                    "PaymentsToAcquirePropertyPlantAndEquipment", "PaymentsToAcquirePropertyPlantAndEquipment"),
  stringsAsFactors = FALSE)
sec_facts <- function(js, concept) {
  u <- js$facts$`us-gaap`[[concept]]$units$USD
  if (is.null(u)) return(NULL)
  u <- as.data.frame(u, stringsAsFactors = FALSE)
  u <- u[u$form %in% c("10-Q", "10-K", "10-Q/A", "10-K/A") & !is.na(u$start), ]
  data.frame(start = u$start, end = u$end, val = u$val, filed = u$filed, form = u$form, stringsAsFactors = FALSE)
}
capex <- do.call(rbind, lapply(seq_len(nrow(companies)), function(i) {
  cc <- companies[i, ]
  url <- sprintf("https://data.sec.gov/api/xbrl/companyfacts/CIK%010d.json", cc$cik)
  f <- yir_fetch(url, file.path(FAMILY, "sec", paste0(cc$ticker, ".json")), ua = SEC_UA)
  Sys.sleep(0.2)
  js <- jsonlite::fromJSON(f, simplifyVector = TRUE)
  yir_register_source(paste0("ai_sec_", cc$ticker), paste(cc$name, "cash capital expenditure (XBRL companyfacts)"),
                      "U.S. SEC EDGAR (company 10-Q/10-K filings)", url, FAMILY, units = "USD, quarterly flow",
                      coverage = paste(cc$name, "company-wide (global)"), frequency = "quarterly (YTD differenced)",
                      licence = "Public domain (SEC filings)",
                      limitations = paste0("Concept ", cc$capex_concept, ": cash purchases of property and equipment, company-wide (not AI-specific), ",
                                           "excludes assets acquired under finance leases (reported separately as RightOfUseAssetObtainedInExchangeForFinanceLeaseLiability).",
                                           if (cc$ticker == "ORCL") " Fiscal quarters end Aug/Nov/Feb/May (mapped to calendar Q3/Q4/Q1/Q2)." else "",
                                           if (cc$ticker == "MSFT") " Fiscal year ends June." else "",
                                           if (cc$ticker == "CRWV") " Listed March 2025; quarterly history from the S-1/10-Q comparatives only." else ""),
                      local_file = f)
  res <- list()
  cx <- sec_facts(js, cc$capex_concept)
  if (!is.null(cx)) { q <- ai_sec_quarters(cx); if (nrow(q)) { q$measure <- "cash_capex"; res$c <- q } }
  fl <- sec_facts(js, "RightOfUseAssetObtainedInExchangeForFinanceLeaseLiability")
  if (!is.null(fl)) { q <- ai_sec_quarters(fl); if (nrow(q)) { q$measure <- "finance_lease_assets"; res$f <- q } }
  r <- do.call(rbind, res); r$ticker <- cc$ticker; r$company <- cc$name; r
}))
capex <- capex[capex$quarter >= "2019Q1", ]
out(capex, "capex_quarterly.csv")
cx <- capex[capex$measure == "cash_capex", ]
big4 <- c("MSFT", "GOOGL", "AMZN", "META")
t4q_sum <- function(tick, measure = "cash_capex") {
  w <- capex[capex$measure == measure & capex$ticker %in% tick, ]
  v <- sapply(QS, function(q) { z <- w$value[w$quarter == q]; if (length(unique(w$ticker[w$quarter == q])) < length(tick)) NA else sum(z) })
  data.frame(quarter = QS, q = v, t4q = ai_trailing_sum(v, 4L))
}
b4 <- t4q_sum(big4); add("capex_big4", b4$quarter, b4$t4q, "USD, trailing four quarters", "flow_t4q",
                         "Microsoft+Alphabet+Amazon+Meta cash capex, company-wide")
b6 <- t4q_sum(c(big4, "ORCL")); add("capex_big4_orcl", b6$quarter, b6$t4q, "USD, trailing four quarters", "flow_t4q",
                                     "Big four + Oracle cash capex")
for (tk in companies$ticker) { z <- t4q_sum(tk); add(paste0("capex_", tk), z$quarter, z$t4q, "USD, trailing four quarters", "flow_t4q") }
# Finance-lease sensitivity: Microsoft + Amazon (the two with a continuous finance-lease disclosure since 2021):
# cash capex vs cash capex + right-of-use assets obtained under finance leases. Alphabet/Meta tag the item only in some years.
fl2 <- function(measure) { w <- capex[capex$measure == measure & capex$ticker %in% c("MSFT", "AMZN"), ]
  sapply(QS, function(q) { z <- w[w$quarter == q, ]; if (length(unique(z$ticker)) < 2) NA else sum(z$value) }) }
ma_cash <- fl2("cash_capex"); ma_fl <- fl2("finance_lease_assets")
add("capex_msft_amzn", QS, ai_trailing_sum(ma_cash, 4L), "USD, trailing four quarters", "flow_t4q", "Microsoft + Amazon cash capex")
add("capex_msft_amzn_incl_fl", QS, ai_trailing_sum(ma_cash + ma_fl, 4L), "USD, trailing four quarters", "flow_t4q",
    "Microsoft + Amazon cash capex + assets obtained under finance leases")

# ---- 3. US construction spending (Census Value of Construction Put in Place) -------------------------------------------
vip_url <- "https://www.census.gov/construction/c30/xlsx/privsatime.xlsx"
vf <- yir_fetch(vip_url, file.path(FAMILY, "census", "privsatime.xlsx"))
v <- read_excel(vf, skip = 3)
v <- v[grepl("^[A-Z][a-z]{2}-[0-9]{2}", v$Date), ]
v$month <- as.Date(paste0("01-", substr(v$Date, 1, 6)), "%d-%b-%y")
v$flag <- sub("^[A-Za-z]{3}-[0-9]{2}", "", v$Date)
vip <- data.frame(month = v$month, flag = v$flag, data_center = v$`Data center`, electric = v$Electric,
                  power = v$`Power (inc. Gas and Oil)`, mfg_total = v$Manufacturing,
                  mfg_computer = v$`Computer/ electronic/ electrical`, nonres_total = v$Nonresidential, stringsAsFactors = FALSE)
vip <- vip[order(vip$month), ]
out(vip, "census_vip_monthly.csv")
yir_register_source("ai_census_vip", "Value of Private Construction Put in Place, seasonally adjusted annual rate (privsatime)",
                    "U.S. Census Bureau", vip_url, FAMILY, units = "USD million, SAAR, nominal",
                    coverage = "United States, private construction: Data center (office subcategory), Electric power, Manufacturing: computer/electronic/electrical",
                    frequency = "monthly", licence = "Public domain",
                    limitations = "Nominal; latest two months preliminary/revised (p/r flags); construction put in place (spend as work is done), not announcements. Data-centre series covers building/shell and site work, not servers/IT equipment.",
                    local_file = vf)
for (k in c("data_center", "electric", "mfg_computer", "mfg_total")) {
  q <- ai_quarterly_mean(vip$month, vip[[k]])
  q$value[q$n_obs < 3] <- NA
  add(paste0("vip_", k), q$quarter, q$value * 1e6, "USD, SAAR (quarterly average of monthly)", "flow_rate")
}

# ---- 4. Semiconductor equipment billings (SEMI WWSEMS via SEAJ; hand-entered) ---------------------------------------
semi <- rd(yir_path("data", "raw", FAMILY, "manual", "semi_billings.csv"))
yir_register_source("ai_semi_wwsems", "Worldwide semiconductor equipment billings by region (SEMI WWSEMS)",
                    "SEMI / SEAJ (Japan figures from SEAJ)", "https://www.seaj.or.jp/statistics/71971156823934.pdf", FAMILY,
                    units = "USD billion, quarterly and annual", coverage = "World; China, Taiwan, Korea, Japan, North America, Europe, Rest of World",
                    frequency = "quarterly", licence = "Cited figures from public releases",
                    limitations = "Hand-entered (data/raw/02_ai/manual/semi_billings.csv, source URL per row). Billings by location of the equipment installed (physical location, not company nationality). Latest vintage Sep 2026 (2026Q2); 2026Q3 not yet released at retrieval.",
                    local_file = "data/raw/02_ai/manual/semi_billings.csv")
semiq <- semi[semi$period_type == "quarter", ]
for (r in unique(semiq$region)) {
  z <- semiq[semiq$region == r, ]
  v <- z$value_usd_bn[match(QS, z$period)] * 1e9
  add(paste0("semi_", gsub("[^a-z]", "", tolower(r))), QS, ai_trailing_sum(v, 4L), "USD, trailing four quarters", "flow_t4q")
}

# ---- 5. US electricity: retail sales by state and sector (EIA-861M) -------------------------------------------------------
s_url <- "https://www.eia.gov/electricity/data/eia861m/xls/sales_revenue.xlsx"
sf <- yir_fetch(s_url, file.path(FAMILY, "eia", "eia861m_sales_revenue.xlsx"))
s <- suppressMessages(read_excel(sf, sheet = "Monthly-States", skip = 3, col_names = FALSE))
s <- data.frame(year = as.integer(s[[1]]), month = as.integer(s[[2]]), state = s[[3]], status = s[[4]],
                residential = as.numeric(s[[6]]), commercial = as.numeric(s[[10]]), industrial = as.numeric(s[[14]]),
                total = as.numeric(s[[22]]), stringsAsFactors = FALSE)
s <- s[!is.na(s$year) & nchar(s$state) == 2 & s$state != "US", ]
s$date <- as.Date(sprintf("%d-%02d-01", s$year, s$month))
out(s[s$year >= 2015, ], "eia861m_sales_state_monthly.csv")
yir_register_source("ai_eia861m", "Monthly electricity sales to ultimate customers by state and sector (EIA-861M)",
                    "U.S. Energy Information Administration", s_url, FAMILY, units = "MWh", coverage = "50 states + DC",
                    frequency = "monthly", licence = "Public domain",
                    limitations = "Latest months preliminary (Data Status column); retail sales only (excludes direct-use/behind-the-meter). Commercial sector includes most data centres, but also offices, retail etc.; some large data centres are billed as industrial.",
                    local_file = sf)
us_tot <- stats::aggregate(cbind(total, commercial, industrial) ~ date, s, sum)
q <- ai_t12m_quarterly(us_tot$date, us_tot$total); add("elec_us_sales", q$quarter, q$value * 1e3, "kWh, trailing 12 months", "flow_t4q")
q <- ai_t12m_quarterly(us_tot$date, us_tot$commercial); add("elec_us_commercial", q$quarter, q$value * 1e3, "kWh, trailing 12 months", "flow_t4q")
va <- s[s$state == "VA", ]
q <- ai_t12m_quarterly(va$date, va$commercial); add("elec_va_commercial", q$quarter, q$value * 1e3, "kWh, trailing 12 months", "flow_t4q",
                                                    "Virginia commercial-sector retail sales (data-centre proxy)")
dc_states <- c("VA", "TX", "GA", "OH", "AZ", "IL", "OR", "IA", "NV", "NE")
ds <- stats::aggregate(commercial ~ date, s[s$state %in% dc_states, ], sum)
q <- ai_t12m_quarterly(ds$date, ds$commercial); add("elec_dcstates_commercial", q$quarter, q$value * 1e3, "kWh, trailing 12 months", "flow_t4q",
                                                    paste("Commercial sales in", paste(dc_states, collapse = ",")))

# ---- 6. Ember monthly generation / demand (US, China, Japan, Korea, EU) ---------------------------------------------------
em_url <- "https://files.ember-energy.org/public-downloads/generation/outputs/release_generation_monthly_global.csv"
ef <- yir_fetch(em_url, file.path(FAMILY, "ember", "release_generation_monthly_global.csv"))
em <- rd(ef)
em <- em[(em$`ISO 3 code` %in% c("USA", "CHN", "JPN", "KOR") & em$`Area type` == "Country or economy") | em$Area == "EU", ]
em$iso <- ifelse(em$Area == "EU", "EU", em$`ISO 3 code`)
em <- em[em$`Electricity source` %in% c("Demand", "Total generation", "Coal", "Gas", "Other fossil", "Nuclear", "Hydro",
                                        "Bioenergy", "Other renewables", "Solar", "Wind", "Net imports"),
         c("iso", "Date", "Electricity source", "Generation (TWh)")]
names(em) <- c("iso", "date", "source", "twh"); em$date <- as.Date(em$date)
out(em, "ember_monthly.csv")
yir_register_source("ai_ember_monthly", "Ember monthly electricity data (generation by source, demand)", "Ember", em_url, FAMILY,
                    units = "TWh", coverage = "US, China, Japan, South Korea, EU-27", frequency = "monthly",
                    licence = "CC BY 4.0", limitations = "Recent months partly estimated by Ember; Demand = generation + net imports (gross, includes losses). China monthly data from NBS (above-scale generation scaled to total).",
                    local_file = ef)
for (iso in c("USA", "CHN", "JPN", "KOR", "EU")) for (src in c("Demand", "Total generation")) {
  z <- em[em$iso == iso & em$source == src, ]
  if (!nrow(z)) next
  q <- ai_t12m_quarterly(z$date, z$twh)
  add(sprintf("ember_%s_%s", tolower(iso), if (src == "Demand") "demand" else "gen"), q$quarter, q$value * 1e9, "kWh, trailing 12 months", "flow_t4q")
}

# ---- 7. US generating capacity (EIA-860M generator inventory) --------------------------------------------------------------
g_url <- Sys.getenv("YIR_EIA860M_URL", "https://www.eia.gov/electricity/data/eia860m/xls/october_generator2026.xlsx")
gf <- yir_fetch(g_url, file.path(FAMILY, "eia", basename(g_url)))
rdg <- function(sheet) { x <- suppressMessages(read_excel(gf, sheet = sheet, skip = 2)); x[!is.na(x$`Plant ID`) & !is.na(suppressWarnings(as.numeric(x$`Plant ID`))), ] }
op <- rdg("Operating"); re <- rdg("Retired"); pl <- rdg("Planned")
num <- function(x) suppressWarnings(as.numeric(x))
mk <- function(x, status, opm, opy, rm = NULL, ry = NULL) data.frame(
  status = status, state = x$`Plant State`, ba = x$`Balancing Authority Code`, tech = x$Technology,
  mw = num(x$`Net Summer Capacity (MW)`), mw_nameplate = num(x$`Nameplate Capacity (MW)`),
  op_date = as.Date(sprintf("%d-%02d-01", num(x[[opy]]), num(x[[opm]]))),
  ret_date = if (is.null(rm)) as.Date(NA) else as.Date(sprintf("%d-%02d-01", num(x[[ry]]), num(x[[rm]]))),
  plan_status = if ("Status" %in% names(x)) x$Status else NA_character_, stringsAsFactors = FALSE)
gens <- rbind(mk(op, "operating", "Operating Month", "Operating Year"),
              mk(re, "retired", "Operating Month", "Operating Year", "Retirement Month", "Retirement Year"))
gens$group <- ai_tech_group(gens$tech); gens$firm <- ai_is_firm(gens$group)
planned <- mk(pl, "planned", "Planned Operation Month", "Planned Operation Year")
planned$group <- ai_tech_group(planned$tech); planned$firm <- ai_is_firm(planned$group)
out(gens[, c("status", "state", "ba", "tech", "group", "firm", "mw", "mw_nameplate", "op_date", "ret_date")], "eia860m_generators.csv")
out(planned[, c("state", "ba", "tech", "group", "firm", "mw", "mw_nameplate", "op_date", "plan_status")], "eia860m_planned.csv")
yir_register_source("ai_eia860m", "Preliminary Monthly Electric Generator Inventory (EIA-860M), October 2026 edition",
                    "U.S. Energy Information Administration", g_url, FAMILY, units = "MW (net summer and nameplate)",
                    coverage = "United States utility-scale generators >= 1 MW (excl. Puerto Rico sheets)", frequency = "monthly inventory",
                    licence = "Public domain",
                    limitations = "Historical capacity stock reconstructed from current Operating + Retired sheets (ignores uprates/derates and units retired before 2002). Planned units are developer-reported; status codes P/L/T/U/V/TS (planned, regulatory approvals pending, received, under construction <=50%, >50%, testing). Many planned units slip or cancel. Small-scale (rooftop) solar excluded.",
                    local_file = gf)
qe <- ai_qend(QS)
add("cap_us_total", QS, ai_capacity_stock(gens, qe) * 1e3, "kW net summer, quarter end", "stock")
add("cap_us_firm", QS, ai_capacity_stock(gens[gens$firm, ], qe) * 1e3, "kW net summer, quarter end", "stock",
    "Dispatchable: gas, coal, nuclear, hydro, geothermal, oil/other (excludes solar, wind, batteries)")
add("cap_us_storage", QS, ai_capacity_stock(gens[gens$group == "Battery storage", ], qe) * 1e3, "kW net summer, quarter end", "stock")

# ---- 8. US peak demand and US48 hourly demand (EIA-930) ---------------------------------------------------------------------
p_url <- "https://www.eia.gov/electricity/gridmonitor/knownissues/xls/Region_US48.xlsx"
pf <- yir_fetch(p_url, file.path(FAMILY, "eia930", "Region_US48.xlsx"))
h <- suppressWarnings(read_excel(pf, sheet = "Published Hourly Data", range = cellranger::cell_cols("C:I")))
h <- data.frame(local = as.POSIXct(h$`Local time`, tz = "UTC"), demand = num(h$Demand), ng = num(h$`Net generation`))
h <- h[!is.na(h$demand) & h$demand > 2e5 & h$demand < 1e6, ]   # drop obvious unit glitches
h$year <- as.integer(format(h$local, "%Y")); h$quarter <- ai_quarter(as.Date(h$local))
peak_y <- stats::aggregate(demand ~ year, h, max); peak_y$hours <- as.vector(table(h$year)[as.character(peak_y$year)])
out(peak_y, "eia930_us48_annual_peak.csv")
# quarterly: peak demand over the trailing four quarters (captures summer peaks consistently)
pq <- stats::aggregate(demand ~ quarter, h, max)
pv <- pq$demand[match(QS, pq$quarter)]
roll_max <- sapply(seq_along(QS), function(i) if (i < 4 || anyNA(pv[(i - 3):i])) NA else max(pv[(i - 3):i]))
add("peak_us48", QS, roll_max * 1e3, "kW, max hourly demand over trailing four quarters", "stock",
    "US Lower 48 hourly demand peak (EIA-930)")
yir_register_source("ai_eia930_us48", "Hourly Electric Grid Monitor (EIA-930), Lower 48 region file", "U.S. Energy Information Administration",
                    p_url, FAMILY, units = "MWh per hour (MW)", coverage = "US Lower 48", frequency = "hourly",
                    licence = "Public domain", limitations = "Operational (balancing-authority) data, subject to revision; hours with implausible totals dropped.",
                    local_file = pf)

# ---- 9. Data-centre electricity (LBNL, IEA; hand-entered with page citations) -----------------------------------------------
lbnl <- rd(yir_path("data", "raw", FAMILY, "manual", "lbnl_us_datacentre_2025update.csv"))
yir_register_source("ai_lbnl_2025update", "United States Data Center Energy Usage Report: 2025 Update (LBNL-2001758), Fig. 1 / Table 2",
                    "Lawrence Berkeley National Laboratory", "https://www.energy.gov/documents/united-states-data-center-energy-usage-report-2025-update",
                    FAMILY, published = "2026-06", units = "TWh per year", coverage = "United States", frequency = "annual",
                    status = "estimate (history) / forecast (2025+)", licence = "US government report",
                    limitations = "Copied from the NEIS BAAJA Australia-US package (charts/baaja_aus_us chart04; values digitized from raster Fig. 1, +/-2 TWh history, +/-5-8 TWh bands; values stated in the text replace digitized ones). Bottom-up model, total facility use. Earlier LBNL 2024 report: 176 TWh in 2023, 325-580 TWh in 2028.",
                    local_file = "data/raw/02_ai/manual/lbnl_us_datacentre_2025update.csv")
iea <- rd(yir_path("data", "raw", FAMILY, "manual", "iea_datacentre_projections.csv"))
yir_register_source("ai_iea_keyq_2026", "Key Questions on Energy and AI (Annex A Table A.4) and Electricity 2026 (annex)",
                    "International Energy Agency", "https://www.iea.org/files/3179f7f8-01f6-4dd6-bffa-c9f7b73f1dc9/KeyQuestionsonEnergyandAI.pdf",
                    FAMILY, published = "2026-04-16", units = "TWh", coverage = "World, US, China, Europe (IEA region)", frequency = "annual",
                    status = "estimate / forecast", licence = "Annex A CC BY-NC-SA 4.0; report CC BY 4.0",
                    limitations = "Hand-entered from p.110 Table A.4; 2030 = Base Case. Japan and Korea not broken out. US total demand from Electricity 2026 annex p.216 (net demand).",
                    local_file = "data/raw/02_ai/manual/iea_datacentre_projections.csv")

# ---- 10. Assemble ------------------------------------------------------------------------------------------------------------
qs <- do.call(rbind, series); rownames(qs) <- NULL
qs <- qs[qs$quarter %in% QS, ]
out(qs, "quarterly_series_raw.csv")
message(sprintf("02_ai data: %d series, %d rows", length(unique(qs$series_id)), nrow(qs)))
print(stats::aggregate(quarter ~ series_id, qs[!is.na(qs$value), ], max))
