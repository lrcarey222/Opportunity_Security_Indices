# Chart family 1 (Hormuz and the electrification response): retrieve, register and process data.
#
#   Rscript charts/2026_year_in_review/scripts/10_hormuz_data.R      (YIR_REFRESH=1 re-downloads)
#
# Writes data/processed/01_hormuz/*.csv, read by 11_hormuz_charts.R and 12_hormuz_sensitivity.R.
source(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])), "lib_render.R"))
source(yir_path("R", "hormuz_data.R"))
FAMILY <- "01_hormuz"
rd <- function(f, ...) utils::read.csv(f, stringsAsFactors = FALSE, check.names = FALSE, na.strings = c("", "NA", "."), ...)
out <- function(df, name) { utils::write.csv(df, yir_processed(FAMILY, name), row.names = FALSE, na = ""); invisible(df) }
today <- as.character(Sys.Date())

# ---- 1. Prices (FRED) ------------------------------------------------------------------------------------------------
fred <- list(
  DCOILBRENTEU = list(unit = "USD per barrel", label = "Brent crude", name = "Brent crude spot price (daily)",
                      pub = "U.S. EIA via FRED", freq = "daily"),
  PNGASEUUSDM = list(unit = "USD per MMBtu", label = "European gas (TTF)", name = "Global price of Natural Gas, EU (TTF-based)",
                     pub = "IMF Primary Commodity Prices via FRED", freq = "monthly"),
  PNGASJPUSDM = list(unit = "USD per MMBtu", label = "Japan LNG import price", name = "Global price of LNG, Asia (Japan import price)",
                     pub = "IMF Primary Commodity Prices via FRED", freq = "monthly"),
  GASREGW = list(unit = "USD per gallon", label = "US retail gasoline", name = "US regular all formulations gas price (weekly)",
                 pub = "U.S. EIA via FRED", freq = "weekly"))
prices <- do.call(rbind, lapply(names(fred), function(s) {
  url <- paste0("https://fred.stlouisfed.org/graph/fredgraph.csv?id=", s)
  f <- yir_fetch(url, file.path(FAMILY, "fred", paste0(s, ".csv")))
  m <- fred[[s]]
  yir_register_source(paste0("hz_fred_", s), m$name, m$pub, url, FAMILY, units = m$unit, coverage = "Global benchmark",
                      frequency = m$freq, licence = "Public domain (EIA) / IMF terms via FRED",
                      limitations = if (s == "PNGASJPUSDM") "Japan LNG import (largely oil-indexed contract) price, not spot JKM; lags spot by months" else
                        if (s == "PNGASEUUSDM") "Monthly average; daily TTF not freely redistributable" else "Monthly averages computed from daily/weekly observations",
                      local_file = sub(paste0(YIR_DIR, "/"), "", f, fixed = TRUE))
  hz_fred_monthly(rd(f), s, m$unit, m$label)
}))
# Drop the current (incomplete) month: a monthly average needs the whole month.
prices <- prices[prices$date >= as.Date("2019-01-01") & prices$date < hz_month(Sys.Date()), ]
out(prices, "prices_monthly.csv")
# Daily Brent for the publication panel.
brent_d <- rd(yir_raw(FAMILY, "fred", "DCOILBRENTEU.csv")); names(brent_d) <- c("date", "value")
brent_d$date <- as.Date(brent_d$date); brent_d$value <- suppressWarnings(as.numeric(brent_d$value))
out(brent_d[!is.na(brent_d$value) & brent_d$date >= as.Date("2021-06-01"), ], "brent_daily.csv")

# ---- 2. EV sales (Ember monthly EV sales) ----------------------------------------------------------------------------
ev_url <- "https://files.ember-energy.org/public-downloads/transport/outputs/monthly_ev_sales.csv"
ev_f <- yir_fetch(ev_url, file.path(FAMILY, "ember", "monthly_ev_sales.csv"))
yir_register_source("hz_ember_ev", "Monthly EV sales (new car registrations by drivetrain)", "Ember", ev_url, FAMILY,
                    published = "2026-11 (methodology dated October 2026)", units = "vehicles; share of new car registrations (%)",
                    coverage = "59 countries, EU-27, World (estimate); 2005/2012-2026-10/11", frequency = "monthly",
                    licence = "CC BY 4.0",
                    limitations = "National sources differ: China CPCA retail car sales; US Argonne all light-duty vehicles; Korea incl. commercial; Thailand incl. pickups; Indonesia wholesales; Malaysia/Viet Nam PHEVs inside hybrids; World is Ember estimate scaled to IEA annual totals",
                    local_file = sub(paste0(YIR_DIR, "/"), "", ev_f, fixed = TRUE))
ev_raw <- data.table::fread(ev_f, encoding = "UTF-8", data.table = FALSE, colClasses = "character")
ev <- hz_ev_tidy(ev_raw)
# Southeast Asia aggregate (markets reporting monthly; Philippines not in the dataset).
sea <- hz_ev_aggregate(ev, c("THA", "IDN", "MYS", "VNM", "SGP"), "SEA5", "Southeast Asia (5)", "Asia")
# EU-4 for the 2022 comparison (EU aggregate starts 2023).
eu4 <- hz_ev_aggregate(ev, c("DEU", "FRA", "ITA", "ESP"), "EU4", "EU big four (DEU, FRA, ITA, ESP)", "Europe")
# World excluding China.
wx <- ev[ev$iso %in% c("World", "CHN"), ]
wxc <- merge(wx[wx$iso == "World", c("date", "bev", "phev", "ev", "all")], wx[wx$iso == "CHN", c("date", "bev", "phev", "ev", "all")],
             by = "date", suffixes = c("", ".c"))
wexc <- data.frame(iso = "WXC", area = "World excl. China", date = wxc$date, bev = wxc$bev - wxc$bev.c, phev = wxc$phev - wxc$phev.c,
                   ev = wxc$ev - wxc$ev.c, all = wxc$all - wxc$all.c, region = NA, asean = FALSE, eu_member = FALSE)
wexc$share_ev <- 100 * wexc$ev / wexc$all; wexc$share_bev <- 100 * wexc$bev / wexc$all
ev <- rbind(ev, sea, eu4, wexc)
ev <- hz_ev_metrics(ev)
stopifnot(!anyDuplicated(ev[, c("iso", "date")]))
out(ev, "ev_monthly.csv")

# ---- 3. China clean-tech exports (Ember, Chinese customs) -----------------------------------------------------------
ce_url <- "https://files.ember-energy.org/public-downloads/customs/outputs/clean_tech_exports_full_release_monthly_lower.csv"
ce_f <- yir_fetch(ce_url, file.path(FAMILY, "ember", "clean_tech_exports_monthly_lower.csv"))
yir_register_source("hz_ember_cn_exports", "China cleantech exports (monthly, by destination and HS code)", "Ember (from China General Administration of Customs)",
                    ce_url, FAMILY, units = "USD (nominal)", coverage = "China exports to ~250 destinations, 2018-01 onward",
                    frequency = "monthly", licence = "CC BY 4.0",
                    limitations = "Exports/shipments by value, not deployment; values move with prices (module prices fell); April 2026 PV export-rebate removal pulled shipments into Q1 2026",
                    local_file = sub(paste0(YIR_DIR, "/"), "", ce_f, fixed = TRUE))
ce <- data.table::fread(ce_f, encoding = "UTF-8", data.table = FALSE,
                        select = c("Area", "Date", "Area type", "Region", "Commodity category", "Commodity sub-category", "Amount (USD)"))
groups <- list(solar = list(category = "Solar PV"), li_batteries = list(category = "Batteries", sub = "Lithium ion batteries"),
               ev_cars = list(category = "EVs", sub = c("Cars BEVs", "Cars PHEVs")),
               heat_pumps = list(category = "Heating and cooling systems", sub = "Heat pumps"))
cex <- hz_cn_exports_monthly(ce, groups)
cex$usd_yoy_pct <- hz_yoy(cex)
out(cex, "cn_exports_monthly_region.csv")
# Destination-country detail for the main importers (used in 1A analytical / notes).
ce_c <- ce[ce[["Area type"]] == "Country or economy", ]
ce_c$group <- NA_character_
for (g in names(groups)) { r <- groups[[g]]; hit <- ce_c[["Commodity category"]] %in% r$category
  if (!is.null(r$sub)) hit <- hit & ce_c[["Commodity sub-category"]] %in% r$sub; ce_c$group[hit] <- g }
ce_c <- ce_c[!is.na(ce_c$group), ]
cec <- stats::aggregate(`Amount (USD)` ~ Area + Date + group, ce_c, sum)
names(cec) <- c("area", "date", "group", "usd"); cec$date <- as.Date(cec$date)
out(cec[cec$date >= as.Date("2023-01-01"), ], "cn_exports_monthly_country.csv")
rm(ce, ce_c); invisible(gc())

# ---- 4. Ember monthly electricity (solar generation; deployment proxy) -----------------------------------------------
gen_url <- "https://files.ember-energy.org/public-downloads/generation/outputs/release_generation_monthly_lower.csv"
gen_f <- yir_fetch(gen_url, file.path(FAMILY, "ember", "generation_monthly_lower.csv"))
yir_register_source("hz_ember_gen", "Monthly electricity data (generation by source)", "Ember", gen_url, FAMILY,
                    units = "TWh", coverage = "~90 countries + regions", frequency = "monthly", licence = "CC BY 4.0",
                    limitations = "Generation reflects capacity installed over prior years and weather; a lagging, indirect deployment proxy",
                    local_file = sub(paste0(YIR_DIR, "/"), "", gen_f, fixed = TRUE))
gen <- data.table::fread(gen_f, encoding = "UTF-8", data.table = FALSE,
                         select = c("Area", "ISO 3 code", "Date", "Area type", "Electricity source", "Generation (TWh)", "Share of generation (%)"))
gen <- gen[gen[["Electricity source"]] %in% c("Solar", "Total Generation") & gen$Date >= "2022-01-01", ]
names(gen) <- c("area", "iso", "date", "area_type", "source", "twh", "share_pct")
gen$iso[is.na(gen$iso) | gen$iso == ""] <- gen$area[is.na(gen$iso) | gen$iso == ""]
gen$date <- as.Date(gen$date)
out(gen, "generation_solar_monthly.csv")

# ---- 5. Exposure: net oil and gas import dependence (OWID energy data, from EI Statistical Review) ----------------------
owid_url <- "https://raw.githubusercontent.com/owid/energy-data/master/owid-energy-data.csv"
owid_f <- yir_fetch(owid_url, file.path(FAMILY, "owid", "owid-energy-data.csv"))
yir_register_source("hz_owid_energy", "OWID energy dataset (oil and gas consumption and production)", "Our World in Data, from Energy Institute Statistical Review of World Energy",
                    owid_url, FAMILY, units = "TWh (primary energy)", coverage = "Countries and EU-27, to 2024", frequency = "annual",
                    licence = "CC BY 4.0 (OWID); EI Statistical Review terms",
                    limitations = "Net imports = consumption - production; ignores stock changes and bunkers; small producers may lack production rows",
                    local_file = sub(paste0(YIR_DIR, "/"), "", owid_f, fixed = TRUE))
owid <- data.table::fread(owid_f, data.table = FALSE)
owid$iso_code[owid$country == "European Union (27)"] <- "EU"
yr <- max(owid$year[!is.na(owid$oil_consumption) & owid$iso_code %in% c("USA", "CHN", "JPN")])
isos <- setdiff(unique(ev$iso), c("World", "SEA5", "EU4", "WXC"))
dep <- hz_import_dependence(owid, isos, yr)

# ---- 6. Exposure: Gulf share of crude/products and LNG imports (UN Comtrade, 2024) --------------------------------------
if (nzchar(Sys.getenv("OPSI_RENVIRON"))) readRenviron(Sys.getenv("OPSI_RENVIRON"))   # supplies COMTRADE_API_KEY
ct_key <- Sys.getenv("COMTRADE_API_KEY")
ref_f <- yir_fetch("https://comtradeapi.un.org/files/v1/app/reference/Reporters.json", file.path(FAMILY, "comtrade", "reporters.json"))
ref <- jsonlite::fromJSON(ref_f)$results
ref <- ref[!ref$isGroup & (is.na(ref$entryExpiredDate) | ref$entryExpiredDate == ""), c("reporterCode", "reporterCodeIsoAlpha3")]
eu27 <- c("AUT","BEL","BGR","HRV","CYP","CZE","DNK","EST","FIN","FRA","DEU","GRC","HUN","IRL","ITA","LVA","LTU","LUX","MLT","NLD","POL","PRT","ROU","SVK","SVN","ESP","SWE")
ct_isos <- unique(c(setdiff(isos, c("EU", "TWN")), eu27))
ct_codes <- ref$reporterCode[match(ct_isos, ref$reporterCodeIsoAlpha3)]
gulf_codes <- c(SAU = 682, IRQ = 368, KWT = 414, QAT = 634, ARE = 784, IRN = 364, BHR = 48)
ct_file <- yir_raw(FAMILY, "comtrade", "energy_imports_2024.csv")
ct_url <- "https://comtradeapi.un.org/data/v1/get/C/A/HS"
if (!file.exists(ct_file) || identical(Sys.getenv("YIR_REFRESH"), "1")) {
  stopifnot(nzchar(ct_key))
  chunks <- split(ct_codes[!is.na(ct_codes)], ceiling(seq_along(ct_codes[!is.na(ct_codes)]) / 15))
  res <- list()
  for (yr_ct in c(2024, 2023)) for (ch in chunks) {
    q <- list(reporterCode = paste(ch, collapse = ","), period = yr_ct, partnerCode = paste(c(0, gulf_codes), collapse = ","),
              partner2Code = 0, cmdCode = "2709,2710,271111", flowCode = "M", customsCode = "C00", motCode = 0, includeDesc = "false")
    r <- httr::GET(ct_url, query = q, httr::add_headers(`Ocp-Apim-Subscription-Key` = ct_key), httr::timeout(120))
    if (httr::status_code(r) != 200) { message("Comtrade HTTP ", httr::status_code(r)); Sys.sleep(5); next }
    d <- jsonlite::fromJSON(httr::content(r, "text", encoding = "UTF-8"))$data
    if (length(d) && nrow(d)) res[[length(res) + 1]] <- d[, c("reporterCode", "period", "partnerCode", "cmdCode", "primaryValue")]
    Sys.sleep(1.5)
  }
  ct <- do.call(rbind, res)
  utils::write.csv(ct, ct_file, row.names = FALSE)
}
yir_register_source("hz_comtrade_energy", "Imports of crude oil (2709), oil products (2710) and LNG (271111) by partner", "UN Comtrade",
                    ct_url, FAMILY, units = "USD (nominal), reporter-declared imports", coverage = "Importers in the EV dataset + EU-27 members; 2024 (2023 where 2024 missing)",
                    frequency = "annual", licence = "UN Comtrade terms of use",
                    limitations = "Partner = declared origin; Iranian crude relabelled (e.g. as Malaysian) understates Gulf shares, esp. for China; UAE/Saudi exports partly bypass Hormuz via Fujairah and the East-West pipeline",
                    local_file = sub(paste0(YIR_DIR, "/"), "", ct_file, fixed = TRUE))
ct <- rd(ct_file)
ct$iso <- ref$reporterCodeIsoAlpha3[match(ct$reporterCode, ref$reporterCode)]
# Prefer 2024 per reporter, else 2023.
best <- tapply(ct$period, ct$iso, max); ct <- ct[ct$period == best[ct$iso], ]
ct$fuel <- ifelse(ct$cmdCode == 271111, "lng", "oil")
ct$is_gulf <- ct$partnerCode %in% gulf_codes
ct$is_gulf_ex_are <- ct$partnerCode %in% setdiff(gulf_codes, 784)
gshare <- function(x, flag) { tot <- sum(x$primaryValue[x$partnerCode == 0]); if (tot <= 0) NA_real_ else sum(x$primaryValue[x[[flag]]]) / tot }
gl <- do.call(rbind, lapply(split(ct, ct$iso), function(x) {
  o <- x[x$fuel == "oil", ]; l <- x[x$fuel == "lng", ]
  data.frame(iso = x$iso[1], ct_year = x$period[1], oil_gulf_share = gshare(o, "is_gulf"), lng_gulf_share = if (nrow(l)) gshare(l, "is_gulf") else NA_real_,
             oil_gulf_share_ex_are = gshare(o, "is_gulf_ex_are"), lng_gulf_share_ex_are = if (nrow(l)) gshare(l, "is_gulf_ex_are") else NA_real_,
             oil_imports_usd = sum(o$primaryValue[o$partnerCode == 0]), gulf_oil_imports_usd = sum(o$primaryValue[o$is_gulf]),
             lng_imports_usd = sum(l$primaryValue[l$partnerCode == 0]), gulf_lng_imports_usd = sum(l$primaryValue[l$is_gulf]))
}))
# EU-27 aggregate from members (includes intra-EU product flows in the denominator).
eum <- gl[gl$iso %in% eu27, ]
gl <- rbind(gl, data.frame(iso = "EU", ct_year = max(eum$ct_year), oil_gulf_share = sum(eum$gulf_oil_imports_usd) / sum(eum$oil_imports_usd),
                           lng_gulf_share = sum(eum$gulf_lng_imports_usd) / sum(eum$lng_imports_usd),
                           oil_gulf_share_ex_are = NA_real_, lng_gulf_share_ex_are = NA_real_,
                           oil_imports_usd = sum(eum$oil_imports_usd), gulf_oil_imports_usd = sum(eum$gulf_oil_imports_usd),
                           lng_imports_usd = sum(eum$lng_imports_usd), gulf_lng_imports_usd = sum(eum$gulf_lng_imports_usd)))
expo <- hz_hormuz_exposure(dep, gl)
# Sensitivity: exposure excluding UAE (Fujairah bypass).
gl2 <- gl; gl2$oil_gulf_share <- gl2$oil_gulf_share_ex_are; gl2$lng_gulf_share <- gl2$lng_gulf_share_ex_are
e2 <- hz_hormuz_exposure(dep, gl2); expo$hormuz_exposure_ex_are <- e2$hormuz_exposure[match(expo$iso, e2$iso)]
# Vehicle market size (2025 new car registrations) and region.
ev25 <- ev[format(ev$date, "%Y") == "2025", ]
mk <- stats::aggregate(all ~ iso, ev25, function(v) if (length(v) == 12) sum(v) else NA_real_, na.action = stats::na.pass)
expo$car_sales_2025 <- mk$all[match(expo$iso, mk$iso)]
expo$region <- ev$region[match(expo$iso, ev$iso)]; expo$region[expo$iso == "EU"] <- "Europe"
out(expo, "exposure.csv")

# ---- 7. Events ------------------------------------------------------------------------------------------------------------
ev_events <- rd(yir_raw(FAMILY, "manual", "hormuz_events.csv"))
yir_register_source("hz_events", "Verified 2026 Hormuz crisis and policy dates (hand-compiled)", "NEIS from cited news/official sources",
                    "data/raw/01_hormuz/manual/hormuz_events.csv", FAMILY, units = "dates", coverage = "2022-2026", frequency = "event",
                    status = "observed", limitations = "Source URL per row; Wikipedia rows corroborated by a news or official source",
                    local_file = "data/raw/01_hormuz/manual/hormuz_events.csv")
out(ev_events, "events.csv")
message("Latest EV month by area: ", paste(utils::capture.output(print(tapply(ev$date, ev$iso, max)[c("CHN", "USA", "EU", "JPN", "KOR", "IND", "SEA5", "World")])), collapse = " "))
message("Done: data/processed/01_hormuz")
