# Chart family 3 (Electricity abundance and national competitiveness): retrieve, register and process data.
#
#   Rscript charts/2026_year_in_review/scripts/31_abundance_data.R      (YIR_REFRESH=1 re-downloads)
#
# Run 30_abundance_fetch_japan.R first (slow, resumable download of the Japanese workbooks). Writes
# data/processed/03_abundance/*.csv, read by 32_abundance_charts.R. Every download is cached in data/raw/03_abundance
# and registered in data/sources_03_abundance.csv.
source(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])), "lib_render.R"))
source(yir_path("R", "abundance_data.R"))
FAMILY <- "03_abundance"
rd <- function(f, ...) utils::read.csv(f, stringsAsFactors = FALSE, check.names = FALSE, na.strings = c("", "NA", "."), ...)
out <- function(df, name) { utils::write.csv(df, yir_processed(FAMILY, name), row.names = FALSE, na = ""); invisible(df) }
rel <- function(f) sub(paste0(YIR_DIR, "/"), "", normalizePath(f, winslash = "/"), fixed = TRUE)
today <- as.character(Sys.Date())
refresh <- identical(Sys.getenv("YIR_REFRESH"), "1")
CTRY <- ab_countries()


# ---- 1. Ember yearly electricity data ---------------------------------------------------------------------------------
ember_url <- "https://files.ember-energy.org/public-downloads/generation/outputs/release_generation_yearly_global.csv"
f <- yir_fetch(ember_url, file.path(FAMILY, "ember_yearly_global.csv"))
yir_register_source("ab_ember_yearly", "Ember Yearly Electricity Data (global, release_generation_yearly_global.csv)", "Ember",
  "https://ember-energy.org/data/yearly-electricity-data/", FAMILY, published = "2026-12-01 (page 'Last updated')",
  units = "Generation and demand TWh; capacity GW (end of year); emissions MtCO2e", coverage = "215 areas incl. EU aggregate, 2000-2025 (2025 for ~80 areas)",
  frequency = "annual", licence = "CC BY 4.0", limitations = "Capacity excludes battery storage; hydro capacity excludes pumped storage for most countries; 2025 values for some countries are Ember estimates from monthly data; demand = generation + net imports",
  local_file = rel(f))
ember_raw <- rd(f)
ember <- ab_ember_tidy(ember_raw, CTRY)
stopifnot(!anyDuplicated(ember[, c("iso", "year", "source")]))
out(ember, "ember_tidy.csv")
sys <- ab_ember_system(ember)

# ---- 2. World Bank WDI (population, manufacturing value added, deflators, FX, PPP) ------------------------------------
wdi_ind <- c(pop = "SP.POP.TOTL", mva_kd = "NV.IND.MANF.KD", mva_cd = "NV.IND.MANF.CD", ind_kd = "NV.IND.TOTL.KD",
             gdp_kd = "NY.GDP.MKTP.KD", gdp_cd = "NY.GDP.MKTP.CD", defl = "NY.GDP.DEFL.ZS", fx = "PA.NUS.FCRF", ppp = "PA.NUS.PPP")
wb_codes <- unique(c(CTRY$wb, "EMU"))
wdi <- NULL
for (k in names(wdi_ind)) {
  url <- sprintf("https://api.worldbank.org/v2/country/%s/indicator/%s?format=json&per_page=20000&date=1995:2025",
                 paste(wb_codes, collapse = ";"), wdi_ind[[k]])
  fj <- yir_fetch(url, file.path(FAMILY, "wdi", paste0(wdi_ind[[k]], ".json")))
  j <- jsonlite::fromJSON(fj)
  d <- j[[2]]
  wdi <- rbind(wdi, data.frame(wb = d$countryiso3code, year = as.integer(d$date), var = k, value = d$value, stringsAsFactors = FALSE))
}
yir_register_source("ab_wdi", "World Development Indicators (SP.POP.TOTL, NV.IND.MANF.KD/CD, NV.IND.TOTL.KD, NY.GDP.MKTP.KD/CD, NY.GDP.DEFL.ZS, PA.NUS.FCRF, PA.NUS.PPP)",
  "World Bank", "https://api.worldbank.org/v2/", FAMILY, units = "persons; constant 2015 USD; current USD; index; LCU per USD; LCU per international $",
  coverage = "Countries in ab_countries() + EU (EUU) + euro area (EMU, for the EUR exchange rate)", frequency = "annual", licence = "CC BY 4.0",
  limitations = "2025 values missing for some series/countries; EU exchange rate taken from the euro area (EMU) because EUU is blank; EU PPP unavailable; EU deflator from Eurostat (separate source)",
  local_file = "data/raw/03_abundance/wdi/")
wdi_w <- stats::reshape(wdi, idvar = c("wb", "year"), timevar = "var", direction = "wide")
names(wdi_w) <- sub("^value\\.", "", names(wdi_w))
# EU: FX and PPP from the euro area (EMU) where the EU aggregate is blank.
emu <- wdi_w[wdi_w$wb == "EMU", ]
for (v in c("fx", "ppp")) {
  i <- which(wdi_w$wb == "EUU" & is.na(wdi_w[[v]]))
  wdi_w[[v]][i] <- emu[[v]][match(wdi_w$year[i], emu$year)]
}
# The World Bank has no GDP deflator for the EU or euro-area aggregates: use Eurostat's EU-27 GDP price index (2015 = 100).
eu_defl_url <- "https://ec.europa.eu/eurostat/api/dissemination/sdmx/2.1/data/nama_10_gdp/A.PD15_EUR.B1GQ.EU27_2020/?format=SDMX-CSV&compressed=false"
f <- yir_fetch(eu_defl_url, file.path(FAMILY, "eurostat_nama_10_gdp_eu_deflator.csv"))
ed <- rd(f)
i <- which(wdi_w$wb == "EUU")
wdi_w$defl[i] <- ed$OBS_VALUE[match(wdi_w$year[i], as.integer(ed$TIME_PERIOD))]
yir_register_source("ab_eurostat_eu_deflator", "EU-27 GDP price index (nama_10_gdp, PD15_EUR, B1GQ)", "Eurostat",
  "https://ec.europa.eu/eurostat/databrowser/view/nama_10_gdp/default/table", FAMILY, units = "Index 2015 = 100", coverage = "EU27_2020, 1995-2025",
  frequency = "annual", licence = "Eurostat copyright policy (CC BY 4.0-equivalent reuse)", limitations = "Used only to deflate EU aggregate prices; the World Bank has no EU/euro-area deflator. EU PPP not available from WDI.",
  local_file = rel(f))
# WDI constant-price manufacturing VA has only the 2015 point for the US and China. Splice:
#  US: BEA real value added in manufacturing (FRED RVAMA, chained 2017 USD) indexed onto the WDI 2015 level; nominal MVA
#      after 2021 = GDP x manufacturing share of GDP (FRED VAPGDPMA).
#  China: WDI industry value added (constant 2015 USD, incl. construction and utilities) growth before and after 2015 - a proxy, flagged.
fred_annual <- function(id) {
  f <- yir_fetch(paste0("https://fred.stlouisfed.org/graph/fredgraph.csv?id=", id), file.path(FAMILY, "fred", paste0(id, ".csv")))
  d <- rd(f); names(d) <- c("date", "v"); d$v <- suppressWarnings(as.numeric(d$v)); d$year <- as.integer(substr(d$date, 1, 4))
  a <- stats::aggregate(v ~ year, d, function(z) if (length(z) == 4) mean(z) else NA_real_, na.action = na.pass)
  a[!is.na(a$v), ]
}
rva <- fred_annual("RVAMA"); vsh <- fred_annual("VAPGDPMA")
wdi_w$mva_kd_method <- ifelse(is.na(wdi_w$mva_kd), NA, "WDI NV.IND.MANF.KD")
u <- which(wdi_w$wb == "USA"); l15 <- wdi_w$mva_kd[u][wdi_w$year[u] == 2015]
r15 <- rva$v[rva$year == 2015]
ii <- u[wdi_w$year[u] %in% rva$year & wdi_w$year[u] != 2015]
wdi_w$mva_kd[ii] <- l15 * rva$v[match(wdi_w$year[ii], rva$year)] / r15; wdi_w$mva_kd_method[ii] <- "BEA real VA (FRED RVAMA) spliced to WDI 2015"
ii <- u[is.na(wdi_w$mva_cd[u]) & wdi_w$year[u] %in% vsh$year]
wdi_w$mva_cd[ii] <- wdi_w$gdp_cd[ii] * vsh$v[match(wdi_w$year[ii], vsh$year)] / 100
cc <- which(wdi_w$wb == "CHN"); ly <- max(wdi_w$year[cc][!is.na(wdi_w$mva_kd[cc])])
base_m <- wdi_w$mva_kd[cc][wdi_w$year[cc] == ly]; base_i <- wdi_w$ind_kd[cc][wdi_w$year[cc] == ly]
ii <- cc[wdi_w$year[cc] != ly & is.na(wdi_w$mva_kd[cc]) & !is.na(wdi_w$ind_kd[cc])]
wdi_w$mva_kd[ii] <- base_m * wdi_w$ind_kd[ii] / base_i; wdi_w$mva_kd_method[ii] <- "PROXY: WDI industry VA growth spliced to WDI 2015 MVA"
for (id in c("RVAMA", "VAPGDPMA")) yir_register_source(paste0("ab_fred_", id), paste("FRED", id, if (id == "RVAMA") "(Real value added: manufacturing, chained 2017 USD, BEA)" else "(Value added: manufacturing, % of GDP, BEA)"),
  "U.S. BEA via FRED", paste0("https://fred.stlouisfed.org/series/", id), FAMILY, units = if (id == "RVAMA") "billions of chained 2017 USD, SAAR" else "percent of GDP",
  coverage = "United States, 2005-2026 (quarterly; annual = mean of 4 quarters)", frequency = "quarterly", licence = "Public domain (BEA)",
  limitations = "Spliced onto WDI 2015 manufacturing level because WDI stops in 2015 for the US", local_file = sprintf("data/raw/03_abundance/fred/%s.csv", id))
wdi_w$iso <- CTRY$iso[match(wdi_w$wb, CTRY$wb)]
wdi_w <- wdi_w[!is.na(wdi_w$iso), ]
out(wdi_w[order(wdi_w$iso, wdi_w$year), ], "wdi.csv")

# ---- 3. IEA World Energy Balances Highlights (free; IEA Energy Statistics Data Browser JSON) -------------------------
iea <- NULL
for (i in seq_len(nrow(CTRY))) {
  code <- CTRY$iea[i]
  url <- sprintf("https://api.iea.org/stats/?countries=%s&series=BALANCES", code)
  fj <- yir_fetch(url, file.path(FAMILY, "iea", paste0(code, ".json")), ua = "Mozilla/5.0")
  j <- jsonlite::fromJSON(fj)
  if (!length(j) || !all(j$short == code)) { message("IEA: no data for ", code); next }
  s <- ab_iea_shares(j[, c("year", "flow", "product", "value")])
  s$iso <- CTRY$iso[i]
  iea <- rbind(iea, s)
}
yir_register_source("ab_iea_balances", "World Energy Balances Highlights (via IEA Energy Statistics Data Browser)", "International Energy Agency",
  "https://www.iea.org/data-and-statistics/data-tools/energy-statistics-data-browser", FAMILY,
  published = "World Energy Balances Highlights 2026 edition (product page updated 14/10/2026)",
  units = "TJ (net calorific value); derived shares", coverage = paste(nrow(CTRY), "countries/aggregates, 1990-2024 (2025 provisional for OECD members)"),
  frequency = "annual", licence = "IEA Terms of Use for Non-CC Material (free product; attribution required). Not CC BY - check before republishing tables",
  limitations = "The xlsx download requires an IEA login, so the same free highlights data were read from the public data browser endpoint (api.iea.org/stats, unauthenticated). TFC includes non-energy use (IEA convention); TFEC variant excludes it. 2025 values provisional and OECD-only.",
  local_file = "data/raw/03_abundance/iea/")
iea <- iea[order(iea$iso, iea$year), ]
stopifnot(!anyDuplicated(iea[, c("iso", "year")]))
out(iea, "iea_electrification.csv")

# ---- 4. Prices ---------------------------------------------------------------------------------------------------------
# 4a. US industrial electricity (EIA average price by state by provider) and industrial natural gas (EIA).
eia_el_url <- "https://www.eia.gov/electricity/data/state/avgprice_annual.xlsx"
f <- yir_fetch(eia_el_url, file.path(FAMILY, "eia_avgprice_annual.xlsx"))
us_el <- do.call(rbind, lapply(readxl::excel_sheets(f), function(sh) {
  x <- suppressWarnings(readxl::read_excel(f, sheet = sh, col_names = FALSE))
  hr <- which(apply(x, 1, function(r) any(r %in% "Year") && any(r %in% "Industrial")))[1]
  if (is.na(hr)) return(NULL)
  names(x) <- as.character(unlist(x[hr, ])); x <- x[-(1:hr), ]
  x <- x[x$State %in% "US" & x$`Industry Sector Category` %in% "Total Electric Industry", c("Year", "Industrial")]
  data.frame(year = as.integer(x$Year), usd_cents_kwh = suppressWarnings(as.numeric(x$Industrial)))
}))
us_el <- us_el[!duplicated(us_el$year), ]
# avgprice_annual.xlsx stops in 2020; Electric Power Annual Table 2.4 (Total Electric Industry block) carries 2015-latest.
epa_url <- "https://www.eia.gov/electricity/annual/xls/epa_02_04.xlsx"
f2 <- yir_fetch(epa_url, file.path(FAMILY, "eia_epa_02_04.xlsx"))
x <- suppressMessages(readxl::read_excel(f2, col_names = FALSE, col_types = "text"))
blk <- which(grepl("^Total Electric", x[[1]]))[1]; nxt <- which(!grepl("^[0-9]{4}$", x[[1]]) & seq_len(nrow(x)) > blk)[1]
hdr <- unlist(x[which(x[[1]] %in% "Year")[1], ])
epa <- data.frame(year = as.integer(x[[1]][(blk + 1):(nxt - 1)]), usd_cents_kwh = as.numeric(x[[which(hdr == "Industrial")]][(blk + 1):(nxt - 1)]))
chk <- merge(us_el, epa, by = "year")
if (nrow(chk) && max(abs(chk$usd_cents_kwh.x - chk$usd_cents_kwh.y)) > 0.05) warning("EIA price files disagree on overlap years")
us_el <- rbind(us_el[!us_el$year %in% epa$year, ], epa); us_el <- us_el[order(us_el$year), ]
yir_register_source("ab_eia_epa_2_4", "Electric Power Annual Table 2.4: Average price of electricity to ultimate customers by end-use sector", "U.S. EIA",
  epa_url, FAMILY, units = "US cents per kWh, nominal", coverage = "United States, 2015-2025", frequency = "annual", licence = "Public domain (U.S. government)",
  limitations = "Total electric industry (full-service + competitive suppliers); 2025 data from EPA released Oct 2026", local_file = rel(f2))
yir_register_source("ab_eia_elec_price", "Average price of electricity to ultimate customers by state, industrial sector (avgprice_annual.xlsx)", "U.S. EIA (Form EIA-861)",
  eia_el_url, FAMILY, units = "US cents per kWh, nominal", coverage = "United States, 1990-latest", frequency = "annual", licence = "Public domain (U.S. government)",
  limitations = "Average revenue per kWh sold (includes pass-through taxes/fees billed by the utility; excludes self-generation); includes all industrial customers, not a single consumption band",
  local_file = rel(f))
eia_ng_url <- "https://www.eia.gov/dnav/ng/hist_xls/N3035US3a.xls"
f <- yir_fetch(eia_ng_url, file.path(FAMILY, "eia_ng_industrial_N3035US3a.xls"))
x <- readxl::read_excel(f, sheet = "Data 1", skip = 2)
us_gas <- data.frame(year = as.integer(format(as.Date(x[[1]]), "%Y")), usd_mcf = as.numeric(x[[2]]))
us_gas <- us_gas[!is.na(us_gas$usd_mcf), ]
yir_register_source("ab_eia_gas_price", "U.S. natural gas industrial price (N3035US3, annual)", "U.S. EIA (Natural Gas Annual/Monthly)", eia_ng_url, FAMILY,
  units = "USD per thousand cubic feet, nominal; converted at 1.036 MMBtu/Mcf", coverage = "United States, 1997-latest", frequency = "annual",
  licence = "Public domain (U.S. government)", limitations = "Covers only gas delivered by local distribution companies to industrial customers (~15-20% of industrial volumes in recent years per EIA); large users buying directly pay less, so the electricity/gas ratio is a conservative (low-gas-price-understated) proxy",
  local_file = rel(f))

# 4b. Eurostat non-household electricity (band ID, 2,000-19,999 MWh) and gas (band I3, 10,000-99,999 GJ).
es <- list(nrg_pc_205 = list(band = "MWH2000-19999", what = "electricity"), nrg_pc_203 = list(band = "GJ10000-99999", what = "gas"))
eu_prices <- NULL
for (ds in names(es)) {
  url <- sprintf("https://ec.europa.eu/eurostat/api/dissemination/sdmx/2.1/data/%s/?format=SDMX-CSV&compressed=false", ds)
  f <- yir_fetch(url, file.path(FAMILY, paste0("eurostat_", ds, ".csv")), timeout = 600)
  d <- rd(f)
  d <- d[d$nrg_cons == es[[ds]]$band & d$unit == "KWH" & d$currency %in% c("EUR", "NAC") &
           d$geo %in% stats::na.omit(CTRY$eurostat), ]
  for (tx in c("X_TAX", "X_VAT", "I_TAX")) for (cur in c("EUR", "NAC")) {
    a <- ab_eurostat_annual(d[d$tax == tx & d$currency == cur, ])
    if (!nrow(a)) next
    a$what <- es[[ds]]$what; a$tax <- tx; a$currency <- cur
    eu_prices <- rbind(eu_prices, a)
  }
  yir_register_source(paste0("ab_eurostat_", ds), sprintf("Eurostat %s: %s prices for non-household consumers, band %s (semi-annual)", ds, es[[ds]]$what, es[[ds]]$band),
    "Eurostat", sprintf("https://ec.europa.eu/eurostat/databrowser/view/%s/default/table", ds), FAMILY,
    units = "EUR (and national currency) per kWh; gas per kWh GCV", coverage = "EU27_2020 aggregate and member states, 2007-S1 to 2026-S1",
    frequency = "semi-annual (annual = mean of S1 and S2; years with one semester dropped)", licence = "Eurostat copyright policy (CC BY 4.0-equivalent reuse)",
    limitations = "Single consumption band (medium-large industry); X_VAT = excluding VAT and other recoverable taxes (headline), X_TAX and I_TAX as sensitivities; EU aggregate is consumption-weighted by Eurostat",
    local_file = rel(f))
}
eu_prices$iso <- CTRY$iso[match(eu_prices$geo, CTRY$eurostat)]
# The EU aggregate is published in EUR only; EUR is its national currency for the conversions below.
eu_nac <- eu_prices[eu_prices$iso == "EU" & eu_prices$currency == "EUR", ]; eu_nac$currency <- "NAC"
eu_prices <- rbind(eu_prices[!(eu_prices$iso == "EU" & eu_prices$currency == "NAC"), ], eu_nac)
out(eu_prices, "eurostat_prices_annual.csv")

# 4c. Japan: EGC electricity trading report (電力取引報), monthly sales volume and revenue by voltage class.
egc_pages <- c("https://www.egc.meti.go.jp/info/business/report/results.html",
               "https://www.egc.meti.go.jp/info/business/report/results_log.html")
# Downloaded (slowly, resumably) by 30_abundance_fetch_japan.R; here we only parse what is cached.
jp_files <- list.files(dirname(yir_raw(FAMILY, "egc", "x")), pattern = "\\.xlsx$", full.names = TRUE)
jp_files <- jp_files[file.info(jp_files)$size > 2000]
egc_month <- function(f) {
  sh <- readxl::excel_sheets(f)
  sv <- sh[grepl("販売電力量", sh)][1]; sr <- sh[grepl("販売額", sh)][1]
  v <- suppressMessages(readxl::read_excel(f, sheet = sv, col_names = FALSE, col_types = "text"))
  r <- suppressMessages(readxl::read_excel(f, sheet = sr, col_names = FALSE, col_types = "text"))
  mon <- ab_parse_jp_month(v[[1]][1]); if (is.na(mon)) mon <- ab_parse_jp_month(stats::na.omit(unlist(v[1, ]))[1])
  hdr <- which(apply(v, 1, function(z) sum(z %in% "特別高圧") >= 3))[1]
  tot <- which(v[[1]] %in% "合計")[1]
  ce <- which(unlist(v[hdr, ]) %in% "特別高圧")[3]; ch <- which(unlist(v[hdr, ]) %in% "高圧")[3]
  mwh <- as.numeric(v[[ce]][tot]) + as.numeric(v[[ch]][tot])
  nat <- which(r[[1]] %in% "全国")
  kyen <- sum(as.numeric(r[[2]][nat[1:2]]), as.numeric(r[[3]][nat[1:2]]))
  data.frame(month = mon, mwh_hv = mwh, kyen_hv = kyen, file = basename(f))
}
jp_m <- do.call(rbind, lapply(unique(jp_files), function(f) tryCatch(egc_month(f), error = function(e) { message("EGC parse failed: ", basename(f), " ", conditionMessage(e)); NULL })))
jp_m <- jp_m[!is.na(jp_m$month), ]; jp_m <- jp_m[order(jp_m$month), ]; jp_m <- jp_m[!duplicated(jp_m$month, fromLast = TRUE), ]
jp_m$yen_kwh <- jp_m$kyen_hv / jp_m$mwh_hv   # thousand yen / MWh = yen / kWh
out(jp_m, "japan_egc_monthly.csv")
jp_m$year <- as.integer(format(jp_m$month, "%Y"))
jp_y <- stats::aggregate(cbind(mwh_hv, kyen_hv) ~ year, data = jp_m, FUN = sum)
jp_y$n_months <- as.integer(table(jp_m$year)[as.character(jp_y$year)])
jp_y$yen_kwh <- jp_y$kyen_hv / jp_y$mwh_hv
yir_register_source("ab_jp_egc", "Electricity trading report results (電力取引報 集計結果): sales volume and revenue, extra-high and high voltage", "Electricity and Gas Market Surveillance Commission (METI)",
  egc_pages[1], FAMILY, units = "MWh; thousand yen; derived yen per kWh", coverage = "Japan, all retail suppliers, Apr 2016 - latest month published",
  frequency = "monthly (calendar-year average = revenue/volume over 12 months)", licence = "Government of Japan Standard Terms of Use (CC BY 4.0 compatible)",
  limitations = "Extra-high + high voltage (特別高圧+高圧) includes commercial/business users, not only industry; revenue excludes the renewable energy surcharge (再エネ賦課金, 3.98 yen/kWh in FY2025, largely exempted for energy-intensive users) and consumption tax; files fetched with a browser user agent and the listing page as referer",
  local_file = "data/raw/03_abundance/egc/")

# Headline Japan series: METI/ANRE average industrial (電力) unit price by fiscal year, hand-entered from the published
# figure's data labels (the EGC monthly workbooks above are a cross-check and the 2026 partial-year read).
jp_meti <- rd(yir_raw(FAMILY, "manual", "japan_meti_tariff_fy.csv"))
yir_register_source("ab_jp_meti", "Average electricity unit price, industrial (電力平均単価 産業用), FY2010-FY2024", "Agency for Natural Resources and Energy (METI), 'Japan's Energy 2025' Figure 3-1",
  "https://www.enecho.meti.go.jp/about/pamphlet/energy2025/03.html", FAMILY, published = "2026-04-10 (page last updated)",
  units = "JPY per kWh, nominal, fiscal year (Apr-Mar)", coverage = "Japan, FY2010-FY2024", frequency = "annual (fiscal)", status = "observed",
  licence = "Government of Japan Standard Terms of Use (CC BY 4.0 compatible)",
  limitations = "Values read from the figure's printed data labels (hand-entered, data/raw/03_abundance/manual/japan_meti_tariff_fy.csv); fiscal not calendar year; METI does not state tax treatment on the page - an EGC cross-check implies the renewable surcharge is included; no FY2025 value yet",
  local_file = "data/raw/03_abundance/manual/japan_meti_tariff_fy.csv")

# 4d. Korea: KEPCO average sales price by use (EPSIS, KPX).
epsis_url <- "https://epsis.kpx.or.kr/epsisnew/selectEksaScfChart.do?menuId=060600"
f <- yir_fetch(epsis_url, file.path(FAMILY, "kepco", "epsis_sales_price_by_use.html"), ua = "Mozilla/5.0")
kr <- ab_parse_epsis_price(readLines(f, warn = FALSE, encoding = "UTF-8"))
out(kr, "korea_kepco_sales_price.csv")
kr_ind <- kr[kr$use == "산업용", c("year", "won_per_kwh")]
yir_register_source("ab_kr_epsis", "KEPCO average electricity sales price by use (판매단가, 산업용 = industrial)", "Korea Power Exchange EPSIS (KEPCO data)",
  epsis_url, FAMILY, units = "KRW per kWh, nominal", coverage = "South Korea, 1990-2025", frequency = "annual", licence = "Korea Public Data (KOGL Type 1, attribution)",
  limitations = "Average revenue per kWh for the industrial tariff class; excludes VAT and the Electric Power Industry Basis Fund levy", local_file = rel(f))

# 4e. Assemble electricity and gas price panel (local currency per kWh), then convert.
pr <- rbind(
  data.frame(iso = "USA", year = us_el$year, what = "electricity", lcu_kwh = us_el$usd_cents_kwh / 100, tax = "as billed (avg revenue)", concept = "EIA average industrial revenue per kWh"),
  data.frame(iso = "USA", year = us_gas$year, what = "gas", lcu_kwh = ab_usd_mcf_to_mwh(us_gas$usd_mcf) / 1000, tax = "as billed (avg revenue)", concept = "EIA industrial gas price (LDC deliveries)"),
  data.frame(iso = "JPN", year = jp_meti$fiscal_year, what = "electricity", lcu_kwh = jp_meti$industrial_yen_kwh, tax = "incl. renewable surcharge, excl. consumption tax", concept = "METI average power (industrial) unit price, fiscal year Apr-Mar"),
  data.frame(iso = "KOR", year = kr_ind$year, what = "electricity", lcu_kwh = kr_ind$won_per_kwh, tax = "excl. VAT and fund levy", concept = "KEPCO industrial average sales price"),
  with(eu_prices[eu_prices$tax == "X_VAT" & eu_prices$currency == "NAC" & !is.na(eu_prices$value), ],
       data.frame(iso = iso, year = year, what = what, lcu_kwh = value, tax = "excl. VAT and recoverable taxes", concept = ifelse(what == "electricity", "Eurostat band ID (2-20 GWh/yr)", "Eurostat band I3 (10-100 TJ/yr)"))))
# The EU aggregate in national currency is EUR.
pr <- merge(pr, wdi_w[, c("iso", "year", "fx", "ppp", "defl")], by = c("iso", "year"), all.x = TRUE)
pr$fx[pr$iso == "USA"] <- 1; pr$ppp[pr$iso == "USA"] <- 1
pr$usd_mwh <- ab_to_usd_mwh(pr$lcu_kwh, pr$fx)
pr$ppp_mwh <- ab_to_usd_mwh(pr$lcu_kwh, pr$ppp)
# Real index (2015 = 100) and real 2024 USD at 2024 FX.
pr <- pr[order(pr$iso, pr$what, pr$year), ]
pr$real_idx_2015 <- NA_real_; pr$real_usd2024_mwh <- NA_real_
for (k in unique(paste(pr$iso, pr$what))) {
  i <- which(paste(pr$iso, pr$what) == k)
  pr$real_idx_2015[i] <- ab_real_index(pr$lcu_kwh[i], pr$defl[i], pr$year[i], 2015)
  d24 <- pr$defl[i][pr$year[i] == 2024]; fx24 <- pr$fx[i][pr$year[i] == 2024]
  if (length(d24) && !is.na(d24)) pr$real_usd2024_mwh[i] <- ab_to_usd_mwh(pr$lcu_kwh[i] * d24 / pr$defl[i], fx24)
}
out(pr, "prices_annual.csv")
# Electricity-to-gas price ratio (same tax basis within each source).
el <- pr[pr$what == "electricity", c("iso", "year", "lcu_kwh")]; ga <- pr[pr$what == "gas", c("iso", "year", "lcu_kwh")]
ratio <- merge(el, ga, by = c("iso", "year"), suffixes = c("_elec", "_gas"))
ratio$ratio <- ratio$lcu_kwh_elec / ratio$lcu_kwh_gas
# Tax-basis sensitivities for Eurostat members.
for (tx in c("X_TAX", "I_TAX")) {
  e2 <- eu_prices[eu_prices$tax == tx & eu_prices$currency == "NAC", ]
  w <- merge(e2[e2$what == "electricity", c("iso", "year", "value")], e2[e2$what == "gas", c("iso", "year", "value")], by = c("iso", "year"))
  ratio <- merge(ratio, setNames(data.frame(w$iso, w$year, w$value.x / w$value.y), c("iso", "year", paste0("ratio_", tolower(tx)))), by = c("iso", "year"), all.x = TRUE)
}
out(ratio, "elec_gas_ratio.csv")

# ---- 5. Storage (separate from generation) -------------------------------------------------------------------------
# 5a. US: EIA-860M operating battery inventory at December 2021 and December 2025.
st <- NULL
for (y in c(2021, 2025)) {
  url <- sprintf("https://www.eia.gov/electricity/data/eia860m/archive/xls/december_generator%d.xlsx", y)
  f <- yir_fetch(url, file.path(FAMILY, "eia860m", sprintf("december_generator%d.xlsx", y)))
  sh <- readxl::excel_sheets(f); sh <- sh[grepl("^Operating", sh)][1]
  x <- suppressWarnings(readxl::read_excel(f, sheet = sh, skip = 2))
  if (!"Technology" %in% names(x)) x <- suppressWarnings(readxl::read_excel(f, sheet = sh, skip = 1))
  b <- x[x$Technology %in% "Batteries", ]
  mwcol <- grep("^Nameplate Capacity", names(b), value = TRUE)[1]
  ecol <- grep("Energy Capacity", names(b), value = TRUE)[1]
  st <- rbind(st, data.frame(iso = "USA", year = y, gw = sum(as.numeric(b[[mwcol]]), na.rm = TRUE) / 1000,
                             gwh = if (!is.na(ecol)) sum(as.numeric(b[[ecol]]), na.rm = TRUE) / 1000 else NA_real_,
                             basis = "EIA-860M operating utility-scale batteries (nameplate), December inventory", bound = "point",
                             source_url = url))
}
yir_register_source("ab_eia860m", "EIA-860M Monthly Update to the Annual Electric Generator Report, December 2021 and December 2025", "U.S. EIA",
  "https://www.eia.gov/electricity/data/eia860m/", FAMILY, units = "MW nameplate; MWh energy capacity", coverage = "US utility-scale (>=1 MW) generators",
  frequency = "monthly", licence = "Public domain (U.S. government)", limitations = "Excludes small-scale/behind-the-meter batteries", local_file = "data/raw/03_abundance/eia860m/")
# 5b. Hand-entered official figures (China NEA) with source per row.
man <- rd(yir_raw(FAMILY, "manual", "storage_manual.csv"))
st <- rbind(st, man[, names(st)])
yir_register_source("ab_storage_manual", "Battery / new-type storage stock, hand-entered official figures (China NEA)", "National Energy Administration (China), via cited reports",
  "data/raw/03_abundance/manual/storage_manual.csv", FAMILY, units = "GW; GWh", coverage = "China end-2021 and end-2025", frequency = "annual",
  status = "observed", licence = "Facts (official statistics)", limitations = "China 'new-type storage' includes non-battery technologies (compressed air, flywheel) - batteries are >95%; end-2021 is reported as 'more than 4 GW' (lower bound)",
  local_file = "data/raw/03_abundance/manual/storage_manual.csv")
out(st, "storage.csv")

# ---- 6. Assemble the country-year panel ------------------------------------------------------------------------------
panel <- merge(sys, wdi_w[, c("iso", "year", "pop", "mva_kd", "mva_cd", "ind_kd", "gdp_kd", "gdp_cd")], by = c("iso", "year"), all.x = TRUE)
panel <- merge(panel, iea[, c("iso", "year", "elec_share_tfc", "elec_share_tfec", "elec_share_ind", "ind_elec_twh", "tfc_elec_twh")], by = c("iso", "year"), all.x = TRUE)
panel$gen_mwh_pc <- 1e6 * panel$gen_twh / panel$pop
panel$demand_mwh_pc <- 1e6 * panel$demand_twh / panel$pop
panel$ind_elec_kwh_per_usd_mva <- 1e9 * panel$ind_elec_twh / panel$mva_kd   # kWh per constant-2015 USD of manufacturing VA
panel$gen_kwh_per_usd_mva <- 1e9 * panel$gen_twh / panel$mva_kd
panel$role <- CTRY$role[match(panel$iso, CTRY$iso)]
panel <- panel[panel$year >= 2000, ]
stopifnot(!anyDuplicated(panel[, c("iso", "year")]))
out(panel, "panel.csv")

# ---- 7. 3C: capacity and generation change 2021 -> latest ---------------------------------------------------------
cap_latest <- ab_latest(ember[ember$source == "Solar" & !is.na(ember$gw), c("iso", "year", "gw")], "gw")
gen_latest <- ab_latest(sys[!is.na(sys$gen_twh), ], "gen_twh")
chg <- NULL
for (iso in unique(ember$iso)) {
  yc <- cap_latest$year[cap_latest$iso == iso]; yg <- gen_latest$year[gen_latest$iso == iso]
  e <- ember[ember$iso == iso, ]
  if (length(yc)) chg <- rbind(chg, ab_change_by_tech(e, 2021, yc, "gw"))
  if (length(yg)) chg <- rbind(chg, ab_change_by_tech(e, 2021, yg, "twh"))
}
out(chg, "change_2021_latest.csv")
message("Done: ", nrow(panel), " panel rows; prices ", nrow(pr), "; Japan months ", nrow(jp_m), "; storage ", nrow(st))
