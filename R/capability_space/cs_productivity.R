# Industrial Capability Space: productivity workstream (pure; no IO).
# Sources: BLS industry productivity (via FRED), NBER-CES Manufacturing Industry Database, Federal Reserve
# G.17 industrial production and capacity (via FRED), BLS Current Employment Statistics (BLS API v2).
# Parsers take already-read data (data.frames, parsed JSON lists, character vectors) and return tidy tables.

# --- BLS productivity measure codes (FRED series IPUEN<naics><measure><duration>000000) -----------------
# Meanings and units confirmed against FRED series-page titles for NAICS 3361 (retrieved 2026-12-15).
cs_productivity_ip_measures <- function() {
  m <- data.frame(
    measure_code = c("L00", "L01", "L20", "L02", "L03", "T01", "T30", "U10", "U11", "U12",
                     "W00", "W01", "W20", "M00", "M01", "M02", "C00", "C01", "C02", "C03",
                     "P00", "P01", "P02", "P03"),
    measure = c("labor_productivity", "hours_index", "hours", "labor_compensation", "labor_share",
                "real_output_index", "sectoral_output", "unit_labor_costs", "labor_compensation_index",
                "hourly_compensation_index", "output_per_worker", "employment_index", "employment",
                "tfp", "combined_inputs_index", "combined_inputs_costs", "capital_productivity",
                "capital_input_index", "capital_costs", "capital_share", "intermediate_productivity",
                "intermediate_inputs_index", "intermediate_inputs_costs", "intermediate_inputs_share"),
    fred_title = c("Labor Productivity", "Hours Worked", "Hours Worked", "Labor Compensation", "Labor Share",
                   "Real Sectoral Output", "Sectoral Output", "Unit Labor Costs", "Labor Compensation",
                   "Hourly Compensation", "Output per Worker", "Employment", "Employment",
                   "Total Factor Productivity", "Combined Inputs", "Combined Inputs Costs", "Capital Productivity",
                   "Capital Input", "Capital Costs", "Capital Share", "Intermediate Inputs Productivity",
                   "Intermediate Inputs", "Intermediate Inputs Costs", "Intermediate Inputs Share"),
    unit = c("index 2017=100", "index 2017=100", "million hours", "USD millions", "percent",
             "index 2017=100", "USD millions", "index 2017=100", "index 2017=100", "index 2017=100",
             "index 2017=100", "index 2017=100", "thousand jobs", "index 2017=100", "index 2017=100",
             "USD millions", "index 2017=100", "index 2017=100", "USD millions", "percent",
             "index 2017=100", "index 2017=100", "USD millions", "percent"),
    price_basis = c("index", "index", "quantity", "nominal", "ratio", "index", "nominal", "index", "index",
                    "index", "index", "index", "quantity", "index", "index", "nominal", "index", "index",
                    "nominal", "ratio", "index", "index", "nominal", "ratio"),
    # Labor share (L03) is published only where BLS also publishes TFP, so it is fetched with that group.
    group = c(rep("labor", 4), "kltfp", rep("labor", 8), rep("kltfp", 11)),
    stringsAsFactors = FALSE)
  m$indicator_id <- paste0("bls_ip.", m$measure)
  m
}

# FRED id for a BLS industry productivity series (duration '0' = level/index; '1' = annual % change).
cs_productivity_ip_fred_id <- function(naics, measure_code, duration = "0") {
  paste0("IPUEN", naics, measure_code, duration, "000000")
}

# --- FRED fredgraph.csv parsing -------------------------------------------------------------------------
# `df` is fredgraph.csv as read with all columns character. Returns long: series_id, date, value_raw, value.
# FRED writes missing as "" (current) or "." (older files): both become NA with status 'missing'.
cs_productivity_fred_long <- function(df) {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  dcol <- intersect(c("observation_date", "DATE", "date"), names(df))[1]
  if (is.na(dcol)) stop("fredgraph csv without a date column")
  ids <- setdiff(names(df), dcol)
  if (!length(ids)) return(data.frame(series_id = character(), date = character(), value_raw = character(),
                                      value = numeric(), stringsAsFactors = FALSE))
  out <- do.call(rbind, lapply(ids, function(id) {
    v <- as.character(df[[id]])
    data.frame(series_id = id, date = as.character(df[[dcol]]), value_raw = v,
               value = suppressWarnings(as.numeric(ifelse(v %in% c("", "."), NA, v))), stringsAsFactors = FALSE)
  }))
  rownames(out) <- NULL
  out
}

# Period label from an ISO date and a frequency ('annual', 'quarterly', 'monthly').
cs_productivity_period <- function(date, period_type) {
  y <- substr(date, 1, 4); m <- as.integer(substr(date, 6, 7))
  ifelse(period_type == "annual", y,
         ifelse(period_type == "quarterly", paste0(y, "-Q", (m - 1) %/% 3 + 1), paste0(y, "-", sprintf("%02d", m))))
}

# Infer frequency from the spacing of dates in one series.
cs_productivity_infer_freq <- function(dates) {
  d <- sort(unique(as.Date(dates)))
  if (length(d) < 2) return("annual")
  gap <- stats::median(as.numeric(diff(d)))
  if (gap > 300) "annual" else if (gap > 80) "quarterly" else "monthly"
}

# Observations for FRED-hosted series. `long` from cs_productivity_fred_long(); `meta` one row per series_id
# with indicator_id, classification_code, classification_version, unit, price_basis, period_type, and
# optionally quality_note. Missing values keep status 'missing'.
cs_productivity_fred_obs <- function(long, meta, source_id, vintage, extraction_date) {
  x <- merge(long, meta, by = "series_id", all.x = FALSE)
  if (!nrow(x)) return(cs_make_observations(data.frame(indicator_id = character(), geo_id = character(),
                                                       period = character(), value = numeric(), unit = character())))
  x$period <- cs_productivity_period(x$date, x$period_type)
  x$status <- ifelse(is.na(x$value), "missing", NA_character_)
  if (!"quality_note" %in% names(x)) x$quality_note <- NA_character_
  cs_make_observations(data.frame(
    indicator_id = x$indicator_id, geo_id = "USA", geo_level = "country", classification_system = "NAICS",
    classification_version = x$classification_version, classification_code = x$classification_code,
    period = x$period, period_type = x$period_type, value = x$value, unit = x$unit,
    price_basis = x$price_basis, status = x$status, source_series_id = x$series_id,
    quality_flag = ifelse(is.na(x$value), "unknown", "good"), quality_note = x$quality_note,
    stringsAsFactors = FALSE),
    defaults = list(source_id = source_id, vintage = vintage, extraction_date = extraction_date,
                    evidence_type = "observed"))
}

# Pull the series title out of a FRED series HTML page (character, whole page).
cs_productivity_fred_title <- function(html) {
  t <- regmatches(html, regexpr("<title>[^<]*</title>", html))
  if (!length(t)) return(NA_character_)
  t <- sub("^<title>", "", sub("</title>$", "", t))
  t <- trimws(sub("\\s*\\|\\s*FRED.*$", "", t))
  t <- gsub("&amp;", "&", t, fixed = TRUE)
  if (grepl("^Error", t)) NA_character_ else t
}

# Units text (e.g. "Millions of Units, Seasonally Adjusted Annual Rate") from a FRED series page.
cs_productivity_fred_units <- function(html) {
  html <- paste(html, collapse = "\n")
  m <- regmatches(html, regexec(
    "series-meta-value-units\">\\s*([^<]*)</span>,(?:</div><div class=\"default-text\">|&nbsp;)\\s*([^<]*)", html, perl = TRUE))[[1]]
  if (length(m) < 3) return(NA_character_)
  u <- paste0(trimws(m[2]), ", ", trimws(gsub("\\s+", " ", m[3])))
  gsub("\\s+", " ", u)
}

# Industry label from a BLS productivity FRED title,
# e.g. "Labor Productivity for Manufacturing: Motor Vehicle Manufacturing (NAICS 3361) in the United States (ID)".
cs_productivity_ip_industry_label <- function(title) {
  x <- sub("^.*? for ", "", title)
  x <- sub(" in the United States.*$", "", x)
  trimws(x)
}

# --- Federal Reserve G.17 via FRED ------------------------------------------------------------------------
# Candidate ids for a set of G.17 industry codes (NAICS or Fed aggregates like '3361T3').
cs_productivity_g17_candidates <- function(codes) {
  pat <- data.frame(prefix = c("IPG", "IPG", "CAPUTLG", "CAPG"), suffix = c("S", "N", "S", "S"),
                    measure = c("ip_index_sa", "ip_index_nsa", "capacity_utilization", "capacity_index"),
                    unit = c("index 2022=100", "index 2022=100", "percent of capacity", "index 2022=100"),
                    price_basis = c("index", "index", "ratio", "index"), stringsAsFactors = FALSE)
  g <- expand.grid(i = seq_len(nrow(pat)), code = codes, stringsAsFactors = FALSE)
  out <- data.frame(series_id = paste0(pat$prefix[g$i], g$code, pat$suffix[g$i]),
                    classification_code = g$code, measure = pat$measure[g$i], unit = pat$unit[g$i],
                    price_basis = pat$price_basis[g$i], stringsAsFactors = FALSE)
  out$indicator_id <- paste0("frb_g17.", out$measure)
  out
}

# Fed aggregate codes (e.g. '3361T3' = NAICS 3361-3) as a readable NAICS code range.
cs_productivity_g17_code <- function(code) {
  m <- regmatches(code, regexec("^([0-9]+)T([0-9]+)$", code))
  vapply(seq_along(code), function(i) {
    if (length(m[[i]]) == 3) {
      lo <- m[[i]][2]; hi <- m[[i]][3]
      paste0(lo, "-", substr(lo, 1, nchar(lo) - nchar(hi)), hi)
    } else code[i]
  }, character(1))
}

# --- NBER-CES ------------------------------------------------------------------------------------------
cs_productivity_nber_vars <- function() {
  data.frame(
    var = c("emp", "pay", "prode", "prodh", "prodw", "vship", "matcost", "vadd", "invest", "invent", "energy",
            "cap", "equip", "plant", "piship", "pimat", "piinv", "pien", "dtfp5", "tfp5", "dtfp4", "tfp4"),
    measure = c("employment", "payroll", "production_workers", "production_hours", "production_wages",
                "shipments", "material_cost", "value_added", "investment", "inventories", "energy_cost",
                "capital_stock_real", "equipment_stock_real", "plant_stock_real", "price_shipments",
                "price_materials", "price_investment", "price_energy", "tfp5_growth", "tfp5_index",
                "tfp4_growth", "tfp4_index"),
    unit = c("thousand employees", "USD millions", "thousand employees", "million hours", "USD millions",
             "USD millions", "USD millions", "USD millions", "USD millions", "USD millions", "USD millions",
             "USD millions (2012 dollars)", "USD millions (2012 dollars)", "USD millions (2012 dollars)",
             "index 2012=1", "index 2012=1", "index 2012=1", "index 2012=1", "log change",
             "index 2012=1", "log change", "index 2012=1"),
    price_basis = c("quantity", "nominal", "quantity", "quantity", "nominal", "nominal", "nominal", "nominal",
                    "nominal", "nominal", "nominal", "real_constant", "real_constant", "real_constant",
                    "index", "index", "index", "index", "ratio", "index", "ratio", "index"),
    stringsAsFactors = FALSE)
}

# Wide NBER-CES (naics, year, vars...) to observations. `version` is the NAICS vintage of the file
# ('2012' or '1997'). Values NA in the file are 'missing' (the database imputes, it does not suppress).
cs_productivity_nber_obs <- function(df, version, vintage, extraction_date, file_label) {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  vars <- cs_productivity_nber_vars()
  vars <- vars[vars$var %in% names(df), ]
  code <- as.character(df$naics)
  long <- do.call(rbind, lapply(seq_len(nrow(vars)), function(i) {
    v <- suppressWarnings(as.numeric(df[[vars$var[i]]]))
    data.frame(indicator_id = paste0("nber_ces.", vars$measure[i]), classification_code = code,
               period = as.character(df$year), value = v, unit = vars$unit[i], price_basis = vars$price_basis[i],
               source_series_id = paste0(file_label, ":", vars$var[i]), stringsAsFactors = FALSE)
  }))
  if (version == "1997") long$indicator_id <- sub("^nber_ces\\.", "nber_ces.n1997_", long$indicator_id)
  cs_make_observations(long, defaults = list(
    geo_id = "USA", geo_level = "country", classification_system = "NAICS", classification_version = version,
    period_type = "annual", source_id = "nber_ces", vintage = vintage, extraction_date = extraction_date,
    evidence_type = "observed", quality_flag = "good",
    quality_note = "NBER-CES harmonised series: includes NBER imputations for non-Census years and concordance splits"))
}

# --- BLS CES (API v2) -------------------------------------------------------------------------------------
cs_productivity_ces_datatypes <- function() {
  data.frame(
    datatype = c("01", "06", "02", "03", "07", "08"),
    measure = c("all_employees", "production_employees", "avg_weekly_hours_all", "avg_hourly_earnings_all",
                "avg_weekly_hours_production", "avg_hourly_earnings_production"),
    unit = c("thousand persons", "thousand persons", "hours per week", "USD per hour", "hours per week", "USD per hour"),
    price_basis = c("quantity", "quantity", "quantity", "nominal", "quantity", "nominal"),
    stringsAsFactors = FALSE)
}

# CES series id: CE + S/U + 8-digit CES industry code + 2-digit data type.
cs_productivity_ces_series_id <- function(industry8, datatype, seasonal = "S") {
  paste0("CE", seasonal, industry8, datatype)
}

# CES 8-digit industry code -> NAICS code (manufacturing: '30000000' = 31-33; '31336100' = 3361).
cs_productivity_ces_naics <- function(industry8) {
  ifelse(industry8 == "30000000", "31-33", ifelse(industry8 == "31336001", "3361-3363",
         ifelse(industry8 == "31000000", "Durable goods",
                sub("0+$", "", substr(industry8, 3, 8)))))
}

# Parse one BLS API v2 response (list from jsonlite::fromJSON(simplifyVector = FALSE)) into long rows:
# series_id, period ('YYYY-MM'), value_raw, value, footnotes. Annual M13 rows are dropped.
cs_productivity_ces_parse <- function(resp) {
  series <- resp$Results$series
  if (is.null(series) || !length(series)) return(data.frame(series_id = character(), period = character(),
    value_raw = character(), value = numeric(), footnotes = character(), stringsAsFactors = FALSE))
  rows <- lapply(series, function(s) {
    d <- s$data
    if (!length(d)) return(NULL)
    data.frame(series_id = s$seriesID,
               year = vapply(d, function(z) as.character(z$year), ""),
               per = vapply(d, function(z) as.character(z$period), ""),
               value_raw = vapply(d, function(z) as.character(z$value), ""),
               footnotes = vapply(d, function(z) {
                 f <- unlist(lapply(z$footnotes, function(q) q$code)); if (length(f)) paste(f, collapse = ";") else ""
               }, ""), stringsAsFactors = FALSE)
  })
  x <- do.call(rbind, rows)
  if (is.null(x)) return(cs_productivity_ces_parse(list()))
  x <- x[grepl("^M(0[1-9]|1[0-2])$", x$per), ]
  x$period <- paste0(x$year, "-", substr(x$per, 2, 3))
  x$value <- suppressWarnings(as.numeric(ifelse(x$value_raw %in% c("-", ""), NA, x$value_raw)))
  x[, c("series_id", "period", "value_raw", "value", "footnotes")]
}

# Split CES series ids into id parts.
cs_productivity_ces_meta <- function(series_id) {
  dt <- cs_productivity_ces_datatypes()
  ind <- substr(series_id, 4, 11); typ <- substr(series_id, 12, 13); sa <- substr(series_id, 3, 3)
  k <- match(typ, dt$datatype)
  data.frame(series_id = series_id, industry8 = ind, naics = cs_productivity_ces_naics(ind), seasonal = sa,
             measure = dt$measure[k], unit = dt$unit[k], price_basis = dt$price_basis[k], stringsAsFactors = FALSE)
}

# CES monthly observations (observed) + annual averages of complete NSA years (derived; the BLS publishes
# its own annual averages from NSA data, so only NSA series are averaged).
cs_productivity_ces_obs <- function(long, vintage, extraction_date) {
  if (!nrow(long)) return(cs_make_observations(data.frame(indicator_id = character(), geo_id = character(),
                                                          period = character(), value = numeric(), unit = character())))
  m <- cs_productivity_ces_meta(long$series_id)
  ind <- paste0("bls_ces.", m$measure, ifelse(m$seasonal == "S", "_sa", "_nsa"))
  prelim <- grepl("P", long$footnotes)
  status <- ifelse(is.na(long$value), "not_available", NA_character_)
  monthly <- data.frame(indicator_id = ind, classification_code = m$naics, period = long$period,
                        period_type = "monthly", value = long$value, unit = m$unit, price_basis = m$price_basis,
                        status = status, source_series_id = long$series_id, evidence_type = "observed",
                        quality_flag = ifelse(prelim, "caution", ifelse(is.na(long$value), "unknown", "good")),
                        quality_note = ifelse(prelim, "preliminary (BLS footnote P)", NA_character_),
                        stringsAsFactors = FALSE)
  nsa <- monthly[m$seasonal == "U" & !is.na(monthly$value), ]
  ann <- NULL
  if (nrow(nsa)) {
    nsa$year <- substr(nsa$period, 1, 4)
    key <- paste(nsa$source_series_id, nsa$year, sep = "|")
    agg <- stats::aggregate(value ~ key, data = data.frame(key = key, value = nsa$value), FUN = function(v) c(mean(v), length(v)))
    agg <- data.frame(key = agg$key, mean = agg$value[, 1], n = agg$value[, 2], stringsAsFactors = FALSE)
    agg <- agg[agg$n == 12, ]
    if (nrow(agg)) {
      parts <- do.call(rbind, strsplit(agg$key, "|", fixed = TRUE))
      mm <- cs_productivity_ces_meta(parts[, 1])
      ann <- data.frame(indicator_id = paste0("bls_ces.", mm$measure, "_annual_avg"), classification_code = mm$naics,
                        period = parts[, 2], period_type = "annual", value = round(agg$mean, 3), unit = mm$unit,
                        price_basis = mm$price_basis, status = NA_character_, source_series_id = parts[, 1],
                        evidence_type = "derived", quality_flag = "good",
                        quality_note = "mean of 12 not-seasonally-adjusted monthly values", stringsAsFactors = FALSE)
    }
  }
  cs_make_observations(rbind(monthly, ann), defaults = list(
    geo_id = "USA", geo_level = "country", classification_system = "NAICS", classification_version = "2022",
    source_id = "bls_ces", vintage = vintage, extraction_date = extraction_date))
}

# --- candidate NAICS lists ---------------------------------------------------------------------------------
# All manufacturing NAICS prefixes of length `n` found in a vector of 6-digit codes (e.g. NBER-CES naics).
cs_productivity_naics_prefixes <- function(codes6, n) {
  codes6 <- as.character(codes6)
  codes6 <- codes6[grepl("^3[1-3][0-9]{4}$", codes6)]
  sort(unique(substr(codes6, 1, n)))
}

# --- BLS producer price indexes via FRED (grid pilot) ----------------------------------------------------
# FRED ids: PCU<industry 6><product> (industry-based PPI; product = industry code again for the industry
# net-output index, <industry>P for primary products, a 7-character BLS/Census product code for a product
# line) and WPU<commodity code> (commodity-based PPI). Candidates were probed against fredgraph.csv on
# 2026-12-21; ids that returned 404 are kept in the list so the probe record (probe_status.csv) shows them.
# BLS publishes no electrical (grain-oriented / silicon) steel PPI; cold rolled sheet and strip (WPU101707,
# the product family electrical steel belongs to) is the nearest proxy and is labelled as such.
cs_productivity_ppi_candidates <- function() {
  ind <- c("335311", "335313", "335314", "335921", "335929", "335931", "335999", "331110")
  d <- rbind(
    data.frame(series_id = paste0("PCU", ind, ind), family = "industry", classification_code = ind,
               stringsAsFactors = FALSE),
    data.frame(series_id = c("PCU3353133531", "PCU33533353"), family = "industry", classification_code = c("33531", "3353"),
               stringsAsFactors = FALSE),
    data.frame(series_id = paste0("PCU", c("335311", "335313", "335929", "335931", "331110"),
                                  c("335311", "335313", "335929", "335931", "331110"), "P"),
               family = "primary_products", classification_code = c("335311", "335313", "335929", "335931", "331110"),
               stringsAsFactors = FALSE),
    data.frame(series_id = c("PCU3353113353111", "PCU3353113353112", "PCU3311103311107", "PCU3311103311103"),
               family = "product_line", classification_code = c("3353111", "3353112", "3311107", "3311103"),
               stringsAsFactors = FALSE),
    data.frame(series_id = paste0("WPU", c("117", "1173", "1174", "11740", "117401", "117403", "117409", "11740999",
                                           "117411", "1175", "1026", "1017", "10170", "101707", "10170710", "1017061")),
               family = "commodity",
               classification_code = c("117", "1173", "1174", "11740", "117401", "117403", "117409", "11740999",
                                       "117411", "1175", "1026", "1017", "10170", "101707", "10170710", "1017061"),
               stringsAsFactors = FALSE))
  d$grid_role <- cs_productivity_ppi_grid_role(d$series_id)
  d
}

# What each series stands for in the grid pilot (NA for ids kept only as a probe record).
cs_productivity_ppi_grid_role <- function(series_id) {
  roles <- c(PCU335311335311 = "transformers (industry)", PCU335311335311P = "transformers (industry)",
             PCU3353113353111 = "power and distribution transformers", WPU1174 = "transformers and power regulators",
             WPU117409 = "power and distribution transformers", WPU11740999 = "power and distribution transformers",
             WPU117411 = "other transformers and transformer parts",
             PCU335313335313 = "switchgear (industry)", PCU335313335313P = "switchgear (industry)",
             WPU1175 = "switchgear, switchboard and industrial controls",
             PCU335314335314 = "relays and industrial controls (industry)",
             PCU335921335921 = "fiber optic cable (industry)",
             PCU335929335929 = "other communication and energy wire (industry)",
             PCU335929335929P = "other communication and energy wire (industry)",
             WPU1026 = "nonferrous wire and cable",
             PCU335931335931 = "current-carrying wiring devices (industry)",
             PCU335931335931P = "current-carrying wiring devices (industry)",
             PCU335999335999 = "miscellaneous electrical equipment (industry)",
             PCU3353133531 = "electrical equipment (aggregate)", PCU33533353 = "electrical equipment (aggregate)",
             WPU117 = "electrical machinery and equipment (aggregate)", WPU1173 = "motors and generators",
             PCU331110331110 = "steel mills (industry)", PCU331110331110P = "steel mills (industry)",
             WPU1017 = "steel mill products", PCU3311103311107 = "hot rolled bars, plates and shapes",
             PCU3311103311103 = "steel ingots and semifinished products",
             WPU101707 = "electrical steel proxy: cold rolled sheet and strip",
             WPU10170710 = "electrical steel proxy: cold rolled sheet and strip")
  unname(roles[as.character(series_id)])
}

# Indicator id, classification and units for the PPI families.
cs_productivity_ppi_meta <- function(cand) {
  fam <- c(industry = "bls_ppi.industry_index", primary_products = "bls_ppi.industry_primary_products_index",
           product_line = "bls_ppi.product_line_index", commodity = "bls_ppi.commodity_index")
  sys <- c(industry = "NAICS", primary_products = "NAICS", product_line = "CEN_PROD", commodity = "NONE")
  ver <- c(industry = "2017", primary_products = "2017", product_line = "BLS PPI product code (NAICS 2017 basis)",
           commodity = "BLS PPI commodity code")
  data.frame(series_id = cand$series_id, indicator_id = unname(fam[cand$family]),
             classification_system = unname(sys[cand$family]), classification_version = unname(ver[cand$family]),
             classification_code = cand$classification_code, unit = "index (base period per series; see quality_note)",
             price_basis = "index", grid_role = cand$grid_role, stringsAsFactors = FALSE)
}

# PPI observations (monthly, not seasonally adjusted). `meta` = cs_productivity_ppi_meta() rows for the kept
# series plus title / units from the FRED series page. FRED writes '.' (or an empty cell) for months BLS did
# not publish; those rows are status 'missing' (NA value), never 0.
cs_productivity_ppi_obs <- function(long, meta, vintage, extraction_date, source_id = "bls_ppi_via_fred") {
  m <- meta
  m$period_type <- "monthly"
  m$quality_note <- paste0("FRED title: ", m$title, " | units: ", m$units,
                           ifelse(is.na(m$grid_role), "", paste0(" | grid role: ", m$grid_role)))
  x <- merge(long, m, by = "series_id", all.x = FALSE)
  if (!nrow(x)) return(cs_make_observations(data.frame(indicator_id = character(), geo_id = character(),
                                                       period = character(), value = numeric(), unit = character())))
  cs_make_observations(data.frame(
    indicator_id = x$indicator_id, geo_id = "USA", geo_level = "country",
    classification_system = x$classification_system, classification_version = x$classification_version,
    classification_code = x$classification_code, period = cs_productivity_period(x$date, x$period_type),
    period_type = "monthly", value = x$value, unit = x$unit, price_basis = x$price_basis,
    status = ifelse(is.na(x$value), "missing", NA_character_), source_series_id = x$series_id,
    quality_flag = ifelse(is.na(x$value), "unknown", "good"),
    quality_note = ifelse(is.na(x$value), paste0(x$quality_note, " | FRED value '", x$value_raw, "' (not published)"),
                          x$quality_note), stringsAsFactors = FALSE),
    defaults = list(source_id = source_id, vintage = vintage, extraction_date = extraction_date,
                    evidence_type = "observed"))
}

# Annual mean of a monthly index (calendar years with all 12 months reported only).
cs_productivity_ppi_annual_mean <- function(obs) {
  r <- obs[obs$status == "reported" & obs$period_type == "monthly", , drop = FALSE]
  if (!nrow(r)) return(data.frame(source_series_id = character(), year = character(), value = numeric(), n = integer()))
  r$year <- substr(r$period, 1, 4)
  a <- stats::aggregate(value ~ source_series_id + year, data = r, FUN = mean)
  n <- stats::aggregate(value ~ source_series_id + year, data = r, FUN = length)
  names(n)[3] <- "n"
  a <- merge(a, n, by = c("source_series_id", "year"))
  a[a$n == 12, , drop = FALSE]
}
