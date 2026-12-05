# Chart family 3 (Electricity abundance and national competitiveness): pure data transforms. No IO.
# scripts/30_abundance_data.R reads the raw files and calls these; tests/test_03_abundance.R checks them.

# ---- Country frame --------------------------------------------------------------------------------------------------
# iso = YIR code (EU is the aggregate "EU"); ember = Ember "Area"; iea = IEA data-browser code; wb = World Bank code;
# role: core (the six economies in the brief), peer (Australia, Canada), comparator, eu_member (sensitivities only).
ab_countries <- function() {
  core <- data.frame(
    iso = c("USA", "CHN", "EU", "JPN", "KOR", "IND", "AUS", "CAN",
            "GBR", "BRA", "MEX", "IDN", "TUR", "ZAF", "SAU", "VNM", "THA", "MYS", "RUS", "ARG", "NOR"),
    ember = c("United States", "China", "EU", "Japan", "South Korea", "India", "Australia", "Canada",
              "United Kingdom", "Brazil", "Mexico", "Indonesia", "Türkiye", "South Africa", "Saudi Arabia", "Viet Nam",
              "Thailand", "Malaysia", "Russia", "Argentina", "Norway"),
    iea = c("USA", "CHINA", "EU27_2020", "JAPAN", "KOREA", "INDIA", "AUSTRALI", "CANADA",
            "UK", "BRAZIL", "MEXICO", "INDONESIA", "TURKEY", "SOUTHAFRIC", "SAUDIARABI", "VIETNAM", "THAILAND", "MALAYSIA",
            "RUSSIA", "ARGENTINA", "NORWAY"),
    wb = c("USA", "CHN", "EUU", "JPN", "KOR", "IND", "AUS", "CAN", "GBR", "BRA", "MEX", "IDN", "TUR", "ZAF", "SAU", "VNM",
           "THA", "MYS", "RUS", "ARG", "NOR"),
    role = c(rep("core", 6), "peer", "peer", rep("comparator", 13)), stringsAsFactors = FALSE)
  eu <- data.frame(
    iso = c("AUT", "BEL", "BGR", "HRV", "CYP", "CZE", "DNK", "EST", "FIN", "FRA", "DEU", "GRC", "HUN", "IRL", "ITA", "LVA",
            "LTU", "LUX", "MLT", "NLD", "POL", "PRT", "ROU", "SVK", "SVN", "ESP", "SWE"),
    ember = c("Austria", "Belgium", "Bulgaria", "Croatia", "Cyprus", "Czechia", "Denmark", "Estonia", "Finland", "France",
              "Germany", "Greece", "Hungary", "Ireland", "Italy", "Latvia", "Lithuania", "Luxembourg", "Malta",
              "Netherlands", "Poland", "Portugal", "Romania", "Slovakia", "Slovenia", "Spain", "Sweden"),
    iea = c("AUSTRIA", "BELGIUM", "BULGARIA", "CROATIA", "CYPRUS", "CZECH", "DENMARK", "ESTONIA", "FINLAND", "FRANCE",
            "GERMANY", "GREECE", "HUNGARY", "IRELAND", "ITALY", "LATVIA", "LITHUANIA", "LUXEMBOU", "MALTA", "NETHLAND",
            "POLAND", "PORTUGAL", "ROMANIA", "SLOVAKIA", "SLOVENIA", "SPAIN", "SWEDEN"),
    stringsAsFactors = FALSE)
  eu$wb <- eu$iso; eu$role <- "eu_member"
  eu$eurostat <- c("AT", "BE", "BG", "HR", "CY", "CZ", "DK", "EE", "FI", "FR", "DE", "EL", "HU", "IE", "IT", "LV", "LT", "LU",
                   "MT", "NL", "PL", "PT", "RO", "SK", "SI", "ES", "SE")
  core$eurostat <- ifelse(core$iso == "EU", "EU27_2020", NA_character_)
  rbind(core, eu)
}

# Short display names for every code in ab_countries().
ab_name <- function(iso) {
  extra <- c(NOR = "Norway", MYS = "Malaysia", AUT = "Austria", BEL = "Belgium", BGR = "Bulgaria", HRV = "Croatia",
             CYP = "Cyprus", CZE = "Czechia", DNK = "Denmark", EST = "Estonia", FIN = "Finland", GRC = "Greece",
             HUN = "Hungary", IRL = "Ireland", LVA = "Latvia", LTU = "Lithuania", LUX = "Luxembourg", MLT = "Malta",
             NLD = "Netherlands", POL = "Poland", PRT = "Portugal", ROU = "Romania", SVK = "Slovakia", SVN = "Slovenia",
             ESP = "Spain", SWE = "Sweden")
  nm <- c(YIR_COUNTRY_SHORT, extra)
  out <- unname(nm[iso]); out[is.na(out)] <- iso[is.na(out)]; out
}

# ---- Ember yearly ---------------------------------------------------------------------------------------------------
# Tidy Ember's yearly file to one row per iso x year x source with generation (TWh), capacity (GW), emissions intensity.
ab_ember_tidy <- function(raw, countries = ab_countries()) {
  keep <- raw[raw$Area %in% countries$ember, c("Area", "Year", "Electricity source", "Generation (TWh)", "Capacity (GW)",
                                               "Emissions (MtCO2e)", "Emissions intensity (gCO2e/kWh)")]
  names(keep) <- c("area", "year", "source", "twh", "gw", "mtco2", "gco2_kwh")
  keep$iso <- countries$iso[match(keep$area, countries$ember)]
  keep$year <- as.integer(keep$year)
  for (k in c("twh", "gw", "mtco2", "gco2_kwh")) keep[[k]] <- suppressWarnings(as.numeric(keep[[k]]))
  keep[order(keep$iso, keep$year, keep$source), c("iso", "year", "source", "twh", "gw", "mtco2", "gco2_kwh")]
}

# Technology groups used in chart 3C (Ember source -> group). Aggregates (Fossil, Clean, ...) map to NA.
AB_TECH <- c(Coal = "Fossil (unabated)", Gas = "Fossil (unabated)", "Other fossil" = "Fossil (unabated)",
             Nuclear = "Nuclear", Hydro = "Hydro", Bioenergy = "Bioenergy, geothermal & other",
             "Other renewables" = "Bioenergy, geothermal & other", Solar = "Solar", Wind = "Wind")
AB_TECH_ORDER <- c("Fossil (unabated)", "Nuclear", "Hydro", "Bioenergy, geothermal & other", "Wind", "Solar")
ab_tech_group <- function(source) unname(AB_TECH[source])

# Change between two years by technology group (capacity GW or generation TWh). Missing in either year -> NA (not 0).
ab_change_by_tech <- function(ember, y0, y1, var = c("gw", "twh")) {
  var <- match.arg(var)
  e <- ember[!is.na(ab_tech_group(ember$source)) & ember$year %in% c(y0, y1), ]
  e$tech <- ab_tech_group(e$source)
  agg <- stats::aggregate(e[[var]], by = list(iso = e$iso, year = e$year, tech = e$tech),
                          FUN = function(v) if (all(is.na(v))) NA_real_ else sum(v, na.rm = TRUE))
  w <- stats::reshape(agg, idvar = c("iso", "tech"), timevar = "year", direction = "wide")
  a <- paste0("x.", y0); b <- paste0("x.", y1)
  if (!a %in% names(w)) w[[a]] <- NA_real_
  if (!b %in% names(w)) w[[b]] <- NA_real_
  data.frame(iso = w$iso, tech = w$tech, start = w[[a]], end = w[[b]], change = w[[b]] - w[[a]], var = var,
             y0 = y0, y1 = y1, stringsAsFactors = FALSE)
}

# Wide country-year frame of system totals from Ember: generation, demand, fossil/clean shares, capacity, intensity.
ab_ember_system <- function(ember) {
  pick <- function(src, var) { s <- ember[ember$source == src, c("iso", "year", var)]; names(s)[3] <- paste0(var, "_", gsub("[^a-z]", "", tolower(src))); s }
  out <- Reduce(function(a, b) merge(a, b, by = c("iso", "year"), all = TRUE), list(
    pick("Total generation", "twh"), pick("Demand", "twh"), pick("Clean", "twh"), pick("Fossil", "twh"),
    pick("Wind and solar", "twh"), pick("Nuclear", "twh"), pick("Total generation", "gco2_kwh")))
  names(out) <- c("iso", "year", "gen_twh", "demand_twh", "clean_twh", "fossil_twh", "windsolar_twh", "nuclear_twh", "gco2_kwh")
  cap <- ember[!is.na(ab_tech_group(ember$source)), ]
  capt <- stats::aggregate(cap$gw, by = list(iso = cap$iso, year = cap$year),
                           FUN = function(v) if (all(is.na(v))) NA_real_ else sum(v, na.rm = TRUE))
  names(capt)[3] <- "cap_gw"
  out <- merge(out, capt, by = c("iso", "year"), all.x = TRUE)
  out$clean_share <- out$clean_twh / out$gen_twh
  out$windsolar_share <- out$windsolar_twh / out$gen_twh
  out[order(out$iso, out$year), ]
}

# ---- IEA balances (World Energy Balances Highlights, data-browser JSON) -------------------------------------------------
# rows: year, flow, product, value (TJ). Returns per year: TFC, TFC excl. non-energy use, industry, and the electricity
# in each (TJ and TWh), and the shares. Denominators: TFC includes non-energy use (IEA convention); TFEC excludes it.
ab_iea_shares <- function(bal) {
  bal$value <- as.numeric(bal$value)
  g <- function(flow, product) { s <- bal[bal$flow == flow & bal$product == product, c("year", "value")]; names(s)[2] <- paste(flow, product, sep = "_"); s }
  parts <- list(g("TFC", "TOTAL"), g("TFC", "ELECTR"), g("NONENUSE", "TOTAL"), g("NONENUSE", "ELECTR"),
                g("TOTIND", "TOTAL"), g("TOTIND", "ELECTR"), g("TOTIND", "NATGAS"), g("TFC", "NATGAS"))
  w <- Reduce(function(a, b) merge(a, b, by = "year", all = TRUE), parts)
  w$NONENUSE_ELECTR[is.na(w$NONENUSE_ELECTR)] <- 0  # electricity is never reported as non-energy use
  w$year <- as.integer(w$year)
  data.frame(year = w$year, tfc_tj = w$TFC_TOTAL, tfc_elec_tj = w$TFC_ELECTR,
             tfec_tj = w$TFC_TOTAL - w$NONENUSE_TOTAL, ind_tj = w$TOTIND_TOTAL, ind_elec_tj = w$TOTIND_ELECTR,
             ind_gas_tj = w$TOTIND_NATGAS, tfc_gas_tj = w$TFC_NATGAS,
             elec_share_tfc = w$TFC_ELECTR / w$TFC_TOTAL,
             elec_share_tfec = w$TFC_ELECTR / (w$TFC_TOTAL - w$NONENUSE_TOTAL),
             elec_share_ind = w$TOTIND_ELECTR / w$TOTIND_TOTAL,
             ind_elec_twh = w$TOTIND_ELECTR / 3600, tfc_elec_twh = w$TFC_ELECTR / 3600, stringsAsFactors = FALSE)
}

# ---- Units and prices ------------------------------------------------------------------------------------------------
AB_KWH_PER_MMBTU <- 293.07107
AB_MMBTU_PER_MCF <- 1.036   # EIA average heat content of US natural gas deliveries (Btu per cubic foot ~1,036)
AB_KWH_PER_GJ <- 277.7778
# USD per Mcf -> USD per MWh (gross calorific value).
ab_usd_mcf_to_mwh <- function(x, mmbtu_per_mcf = AB_MMBTU_PER_MCF) x / (mmbtu_per_mcf * AB_KWH_PER_MMBTU / 1000)
# Local currency per kWh -> USD per MWh at a market exchange rate (LCU per USD).
ab_to_usd_mwh <- function(lcu_per_kwh, lcu_per_usd) 1000 * lcu_per_kwh / lcu_per_usd

# Eurostat semi-annual SDMX-CSV -> annual mean of the two semesters (NA unless both semesters are reported, so a lone
# semester never stands in for a year). Returns geo, year, value, n_sem.
ab_eurostat_annual <- function(df, require_both = TRUE) {
  df$year <- as.integer(substr(df$TIME_PERIOD, 1, 4))
  df$OBS_VALUE <- suppressWarnings(as.numeric(df$OBS_VALUE))
  df <- df[!is.na(df$OBS_VALUE) & df$OBS_VALUE > 0, ]
  a <- stats::aggregate(df$OBS_VALUE, by = list(geo = df$geo, year = df$year), FUN = function(v) c(mean(v), length(v)))
  out <- data.frame(geo = a$geo, year = a$year, value = a$x[, 1], n_sem = a$x[, 2], stringsAsFactors = FALSE)
  if (require_both) out$value[out$n_sem < 2] <- NA
  out[order(out$geo, out$year), ]
}

# KEPCO/EPSIS sales-price page: the grid values are embedded as textFormmat("<value>",count) calls in year blocks.
# Returns year, use (c1..c8 labels), won_per_kwh.
ab_parse_epsis_price <- function(html_lines) {
  txt <- paste(html_lines, collapse = "\n")
  cols <- regmatches(txt, gregexpr('dataField="(c[0-9])" headerText="[^"]+"', txt))[[1]]
  lab <- sub('.*headerText="([^"]+)".*', "\\1", cols); names(lab) <- sub('dataField="(c[0-9])".*', "\\1", cols)
  blocks <- strsplit(txt, 'if\\("(?=[0-9]{4}" >= beginDate)', perl = TRUE)[[1]][-1]
  out <- lapply(blocks, function(b) {
    yr <- as.integer(substr(b, 1, 4))
    m <- regmatches(b, gregexpr('(c[0-9]) = textFormmat\\("([0-9.,-]*)"', b))[[1]]
    if (!length(m)) return(NULL)
    data.frame(year = yr, col = sub(" =.*", "", m), won_per_kwh = suppressWarnings(as.numeric(gsub(",", "", sub('.*\\("([^"]*)"', "\\1", m)))),
               stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, out)
  out$use <- unname(lab[out$col])
  out[!duplicated(out[, c("year", "col")]), c("year", "use", "won_per_kwh")]
}

# Japanese era month label ("平成28年5月度", "令和元年9月度", "2026-07-01") -> Date (first of month).
ab_parse_jp_month <- function(x) {
  x <- as.character(x)
  if (grepl("^[0-9]{4}-[0-9]{2}", x)) return(as.Date(paste0(substr(x, 1, 7), "-01")))
  if (grepl("^[0-9]{5}(\\.[0-9]+)?$", x)) return(as.Date(as.numeric(x), origin = "1899-12-30"))  # Excel serial
  era <- if (grepl("平成", x)) 1988L else if (grepl("令和", x)) 2018L else NA_integer_
  y <- sub(".*(平成|令和)([0-9元]+)年.*", "\\2", x)
  y <- if (y == "元") 1L else suppressWarnings(as.integer(y))
  m <- suppressWarnings(as.integer(sub(".*年([0-9]+)月.*", "\\1", x)))
  if (is.na(era) || is.na(y) || is.na(m)) return(as.Date(NA))
  as.Date(sprintf("%d-%02d-01", era + y, m))
}

# Real price index: nominal local-currency price deflated by the GDP deflator and indexed to base year(s) = 100.
ab_real_index <- function(nominal, deflator, years, base_years) {
  real <- nominal / deflator
  yir_index(real, years %in% base_years)
}

# Compound annual growth rate between two values over n years (NA if either is missing or non-positive).
ab_cagr <- function(v0, v1, n) ifelse(is.na(v0) | is.na(v1) | v0 <= 0 | v1 <= 0 | n <= 0, NA_real_, (v1 / v0)^(1 / n) - 1)

# Latest year with a non-missing value per iso (optionally capped).
ab_latest <- function(df, var, cap = Inf) {
  d <- df[!is.na(df[[var]]) & df$year <= cap, ]
  d <- d[order(d$iso, -d$year), ]
  d[!duplicated(d$iso), ]
}
