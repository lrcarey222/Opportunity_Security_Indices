# Industrial Capability Space: BEA industry accounts (pure parsers; no IO).
# Used by scripts/capability_space/fetch_bea_industry.R for four sources:
#   bea_gdp_by_industry            BEA API dataset GDPbyIndustry (summary + sector, 1997+)
#   bea_underlying_gdp_by_industry BEA API dataset UnderlyingGDPbyIndustry (underlying + IO detail level)
#   bea_nipa_industry_employment   NIPA Section 6 tables (6.2-6.6), D = NAICS (BEA API), A/B/C = SIC (DBnomics mirror)
#   bea_fixed_assets               BEA API dataset FixedAssets, Section 3 tables by industry
# Native classifications are kept: GDP-by-industry codes (e.g. 3361MV), BEA detail IO codes (e.g. 3363A0),
# and NIPA / Fixed Assets industry LINES, which carry no code in the source and are identified by a slug of
# the line description (see cs_bea_industry_line_codes()).

# --- table specifications ------------------------------------------------------------------------------

# One row per published table that is acquired. `kind`: 'level' (one value per industry) or 'components'
# (several rows per industry, mapped by cs_bea_industry_component_map(); `keep` lists the components taken
# from that table, so a component published in two tables is acquired once). Percent-change and contribution
# tables are not acquired: they are derivable from the levels and indexes.
cs_bea_industry_gdp_specs <- function() {
  s <- function(dataset, table_id, measure, price_basis, kind = "level", cls = "BEA_GDP", keep = NA_character_) {
    data.frame(dataset = dataset, table_id = as.character(table_id), measure = measure, price_basis = price_basis,
               kind = kind, classification_system = cls, keep = keep, stringsAsFactors = FALSE)
  }
  g <- "GDPbyIndustry"; u <- "UnderlyingGDPbyIndustry"
  rbind(
    s(g, 1, "value_added", "nominal"),
    s(g, 5, "value_added_pct_gdp", "ratio"),
    s(g, 6, "components", "nominal", "components", keep = "compensation;gross_operating_surplus;taxes_less_subsidies"),
    s(g, 8, "value_added_qi", "index"),
    s(g, 10, "real_value_added", "real_chained"),
    s(g, 11, "value_added_pi", "index"),
    s(g, 15, "gross_output", "nominal"),
    s(g, 16, "gross_output_qi", "index"),
    s(g, 18, "gross_output_pi", "index"),
    s(g, 208, "real_gross_output", "real_chained"),
    s(g, 20, "intermediate_inputs", "nominal"),
    s(g, 21, "intermediate_inputs_qi", "index"),
    s(g, 23, "intermediate_inputs_pi", "index"),
    s(g, 209, "real_intermediate_inputs", "real_chained"),
    s(g, 25, "components", "nominal", "components", keep = "energy_inputs;materials_inputs;purchased_services_inputs"),
    s(g, 31, "energy_inputs_qi", "index"),
    s(g, 33, "energy_inputs_pi", "index"),
    s(g, 35, "materials_inputs_qi", "index"),
    s(g, 37, "materials_inputs_pi", "index"),
    s(g, 39, "purchased_services_inputs_qi", "index"),
    s(g, 41, "purchased_services_inputs_pi", "index"),
    s(u, 210, "value_added", "nominal"),
    s(u, 212, "value_added_qi", "index"),
    s(u, 214, "real_value_added", "real_chained"),
    s(u, 215, "value_added_pi", "index"),
    s(u, 219, "gross_output", "nominal"),
    s(u, 221, "gross_output_qi", "index"),
    s(u, 225, "gross_output_pi", "index"),
    s(u, 234, "real_gross_output", "real_chained"),
    s(u, 229, "intermediate_inputs", "nominal"),
    s(u, 230, "intermediate_inputs_qi", "index"),
    s(u, 232, "intermediate_inputs_pi", "index"),
    s(u, 236, "real_intermediate_inputs", "real_chained"),
    s(u, 237, "gross_output_detail", "nominal", cls = "BEA_IO"),
    s(u, 238, "gross_output_detail_qi", "index", cls = "BEA_IO"),
    s(u, 240, "gross_output_detail_pi", "index", cls = "BEA_IO"),
    s(u, 242, "real_gross_output_detail", "real_chained", cls = "BEA_IO")
  )
}

# Component rows of the 'components' tables: row description -> measure. Rows whose description equals the
# industry's own label are the table total (already acquired from the level tables) and are dropped.
cs_bea_industry_component_map <- function() {
  c("Compensation of employees" = "compensation",
    "Gross operating surplus" = "gross_operating_surplus",
    "Taxes on production and imports less subsidies" = "taxes_less_subsidies",
    "Energy inputs" = "energy_inputs",
    "Materials inputs" = "materials_inputs",
    "Purchased-services inputs" = "purchased_services_inputs",
    "Purchased services inputs" = "purchased_services_inputs",
    "Intermediate inputs" = NA, "Value added" = NA, "Gross output" = NA)
}

# NIPA Section 6 tables by industry. Edition letter -> classification and indicator suffix, so that series on
# different classifications never share an indicator id (no splicing).
cs_bea_industry_nipa_specs <- function() {
  # unit_override: tables whose API metadata says only "Ratio" (6.6 is dollars per FTE employee).
  # Not acquired: 6.7 (self-employed) and 6.8 (persons engaged in production). BEA discontinued 6.8D "due to
  # budget constraints" (API error 201, checked 2026-12-15), 6.7D returned HTTP 503, and no edition of either is
  # on the DBnomics mirror. sic_editions stays as a switch for tables that exist only in edition D.
  base <- data.frame(table = c("T602", "T603", "T604", "T605", "T606"),
                     measure = c("compensation", "wages_salaries", "ft_pt_employees", "fte_employees", "wages_per_fte"),
                     price_basis = c("nominal", "nominal", "not_applicable", "not_applicable", "nominal"),
                     unit_override = c(NA, NA, NA, NA, "USD per FTE employee"),
                     sic_editions = c(TRUE, TRUE, TRUE, TRUE, TRUE),
                     stringsAsFactors = FALSE)
  ed <- data.frame(edition = c("A", "B", "C", "D"),
                   classification_system = c("SIC", "SIC", "SIC", "NAICS"),
                   classification_version = c("SIC pre-1972 edition (NIPA 6.xA, 1929-1948)", "SIC 1972 (NIPA 6.xB, 1948-1987)",
                                              "SIC 1987 (NIPA 6.xC, 1987-2000)", "NAICS 2017 basis (NIPA 6.xD, 1998+)"),
                   suffix = c("_sic_pre1972", "_sic1972", "_sic1987", ""),
                   via = c("dbnomics", "dbnomics", "dbnomics", "bea_api"), stringsAsFactors = FALSE)
  out <- merge(base, ed, by = NULL)
  out <- out[out$sic_editions | out$edition == "D", setdiff(names(out), "sic_editions")]
  out$table_name <- paste0(out$table, "00", out$edition)
  out$measure_id <- paste0(out$measure, out$suffix)
  out[order(out$table, out$edition), ]
}

# Fixed Assets Section 3 tables: 3.1 current-cost net stock, 3.2 quantity index net stock, 3.4 current-cost
# depreciation, 3.7 investment, 3.8 quantity index investment, 3.9 current-cost average age; each for
# ESI (all private fixed assets), E (equipment), S (structures), I (IPP).
cs_bea_industry_fa_specs <- function() {
  t <- data.frame(num = c("301", "302", "304", "307", "308", "309"),
                  measure = c("net_stock", "net_stock_qi", "depreciation", "investment", "investment_qi", "average_age"),
                  price_basis = c("nominal", "index", "nominal", "nominal", "index", "not_applicable"),
                  stringsAsFactors = FALSE)
  a <- data.frame(asset = c("ESI", "E", "S", "I"), asset_label = c("all", "equipment", "structures", "ipp"),
                  stringsAsFactors = FALSE)
  out <- merge(t, a, by = NULL)
  out$table_name <- paste0("FAAt", out$num, out$asset)
  out$measure_id <- paste0(out$measure, "_", out$asset_label)
  out[order(out$num, out$asset), ]
}

# --- value parsing --------------------------------------------------------------------------------------

# Published cell -> numeric value + status. BEA codes: (D) withheld to avoid disclosure; (NA), n.a., ...,
# --- not available; (S) suppressed (quality); (*) less than half the unit shown (value not published).
cs_bea_industry_parse_value <- function(x) {
  x <- trimws(as.character(x))
  num <- suppressWarnings(as.numeric(gsub(",", "", x)))
  status <- ifelse(!is.na(num), ifelse(num == 0, "zero", "reported"), NA_character_)
  flag <- ifelse(is.na(num), x, NA_character_)
  status[is.na(num) & x %in% c("(D)")] <- "withheld_disclosure"
  status[is.na(num) & x %in% c("(S)")] <- "suppressed"
  status[is.na(num) & toupper(x) %in% c("(NA)", "N.A.", "NA", "...", "…", "---", "--", "(X)", "(*)")] <- "not_available"
  status[is.na(num) & (is.na(x) | x == "")] <- "missing"
  status[is.na(status)] <- "not_available"
  data.frame(value = num, status = status, source_flag = flag, stringsAsFactors = FALSE)
}

# Unit label from BEA metadata. GDP-by-industry tables carry it in the last note: "... [Billions of dollars]".
cs_bea_industry_unit_from_note <- function(note_text) {
  m <- regmatches(note_text, regexpr("\\[[^]]+\\]\\s*$", note_text))
  if (!length(m)) return(NA_character_)
  u <- tolower(gsub("^\\[|\\]\\s*$", "", m))
  if (grepl("chain", u)) {
    yr <- regmatches(u, regexpr("[0-9]{4}", u))
    sc <- if (grepl("billion", u)) "billions" else if (grepl("million", u)) "millions" else "units"
    return(sprintf("USD %s, chained %s", sc, yr))
  }
  if (grepl("^billions of dollars", u)) return("USD billions")
  if (grepl("^millions of dollars", u)) return("USD millions")
  if (grepl("index|=\\s*100", u)) return(sprintf("index %s=100", regmatches(u, regexpr("[0-9]{4}", u))))
  if (grepl("percent", u)) return("percent")
  u
}

# Unit from NIPA / Fixed Assets API metadata (METRIC_NAME, CL_UNIT, UNIT_MULT).
cs_bea_industry_unit_from_meta <- function(metric, cl_unit, mult, index_base = "2017") {
  metric <- tolower(metric); mult <- as.integer(mult)
  if (grepl("index", metric)) return(sprintf("index %s=100", index_base))
  if (grepl("dollar|historical cost|current cost", metric)) {
    return(switch(as.character(mult), "0" = "USD", "3" = "USD thousands", "6" = "USD millions", "9" = "USD billions",
                  paste0("USD x10^", mult)))
  }
  if (grepl("person", metric)) return(switch(as.character(mult), "0" = "persons", "3" = "thousand persons", paste0("persons x10^", mult)))
  if (grepl("year", metric) || grepl("age", metric)) return("years")
  paste(metric, cl_unit, mult)
}

# Unit from the DBnomics 'metric' dimension of BEA NIPA series.
cs_bea_industry_unit_from_dbnomics <- function(metric) {
  m <- tolower(metric)
  out <- ifelse(m == "thousands-of-persons", "thousand persons",
         ifelse(m %in% c("millions-of-dollars", "millions-of-current-dollars"), "USD millions",
         ifelse(m %in% c("billions-of-dollars", "billions-of-current-dollars"), "USD billions",
         ifelse(m == "dollars", "USD", m))))
  out
}

# --- industry line identifiers -------------------------------------------------------------------------

cs_bea_industry_slug <- function(x) {
  x <- tolower(iconv(x, to = "ASCII//TRANSLIT"))
  x <- gsub("\\\\[0-9]+\\\\|[0-9]+/$", "", x)       # footnote markers such as \1\ or trailing 1/
  x <- gsub("&", " and ", x, fixed = TRUE)
  x <- gsub("[^a-z0-9]+", "_", x)
  gsub("^_+|_+$", "", x)
}

# NIPA and Fixed Assets tables identify industries by line description only. Code = slug of the description;
# a description repeated within one table (e.g. 'Durable goods' under manufacturing and under wholesale
# trade) is prefixed with the slug of the nearest preceding parent line from `parents`.
cs_bea_industry_line_codes <- function(desc, line_number,
                                       parents = c("Manufacturing", "Wholesale trade", "Retail trade", "Federal",
                                                   "State and local", "Government", "Finance, insurance, and real estate",
                                                   "Transportation and public utilities", "Transportation", "Services")) {
  ord <- order(as.integer(line_number))
  d <- desc[ord]
  code <- cs_bea_industry_slug(d)
  dup <- duplicated(code) | duplicated(code, fromLast = TRUE)
  par_slug <- NA_character_
  pre <- character(length(d))
  for (i in seq_along(d)) {
    pre[i] <- par_slug
    if (d[i] %in% parents) par_slug <- cs_bea_industry_slug(d[i])
  }
  code[dup] <- ifelse(is.na(pre[dup]), paste0(code[dup], "_line", line_number[ord][dup]), paste0(pre[dup], ".", code[dup]))
  # still duplicated (same parent): fall back to the line number
  dup2 <- duplicated(code) | duplicated(code, fromLast = TRUE)
  code[dup2] <- paste0(code[dup2], "_line", line_number[ord][dup2])
  out <- character(length(desc)); out[ord] <- code
  out
}

# --- parsers ------------------------------------------------------------------------------------------

# Strip HTML footnote markup that some BEA tables put in labels ("... industries <sup>3</sup>").
cs_bea_industry_clean_label <- function(x) {
  x <- gsub("<sup>[^<]*</sup>", "", x, perl = TRUE)
  trimws(gsub("\\s+", " ", gsub("<[^>]+>", "", x)))
}

# GDPbyIndustry / UnderlyingGDPbyIndustry GetData 'Data' frame -> tidy rows (one per industry x measure x year).
# `spec` is one row of cs_bea_industry_gdp_specs(); `labels` a named vector industry code -> label (used to
# tell component rows from total rows).
cs_bea_industry_parse_gdp <- function(data, spec, labels = NULL) {
  d <- as.data.frame(data, stringsAsFactors = FALSE)
  names(d)[tolower(names(d)) == "industrydescription"] <- "row_description"
  d$row_description <- cs_bea_industry_clean_label(d$row_description)
  if (!is.null(labels)) labels <- stats::setNames(cs_bea_industry_clean_label(labels), names(labels))
  if (is.null(labels)) labels <- tapply(d$row_description, d$Industry, function(z) z[1])
  d <- d[d$Frequency == "A", , drop = FALSE]
  if (spec$kind == "components") {
    own <- unname(labels[d$Industry])
    d <- d[is.na(own) | d$row_description != own, , drop = FALSE]
    cmap <- cs_bea_industry_component_map()
    unknown <- setdiff(unique(d$row_description), names(cmap))
    if (length(unknown)) stop("Unmapped component rows in table ", spec$table_id, ": ", paste(utils::head(unknown, 6), collapse = "; "))
    d$measure <- unname(cmap[d$row_description])
    keep <- if (is.null(spec$keep) || is.na(spec$keep)) unique(stats::na.omit(cmap)) else strsplit(spec$keep, ";")[[1]]
    d <- d[!is.na(d$measure) & d$measure %in% keep, , drop = FALSE]
    d$industry_label <- unname(labels[d$Industry])
  } else {
    d$measure <- spec$measure
    d$industry_label <- d$row_description
  }
  v <- cs_bea_industry_parse_value(d$DataValue)
  data.frame(dataset = spec$dataset, table_id = spec$table_id, measure = d$measure, price_basis = spec$price_basis,
             classification_system = spec$classification_system, industry_code = d$Industry,
             industry_label = d$industry_label, year = as.character(d$Year), value = v$value, status = v$status,
             source_flag = v$source_flag, stringsAsFactors = FALSE)
}

# NIPA / Fixed Assets GetData 'Data' frame -> tidy rows. `measure_id` names the measure.
cs_bea_industry_parse_lines <- function(data, table_name, measure_id, price_basis, index_base = "2017",
                                        unit_override = NA_character_) {
  d <- as.data.frame(data, stringsAsFactors = FALSE)
  lines <- unique(d[, c("LineNumber", "LineDescription")])
  lines$line_code <- cs_bea_industry_line_codes(lines$LineDescription, lines$LineNumber)
  d$line_code <- lines$line_code[match(paste(d$LineNumber, d$LineDescription), paste(lines$LineNumber, lines$LineDescription))]
  units <- unique(mapply(cs_bea_industry_unit_from_meta, d$METRIC_NAME, d$CL_UNIT, d$UNIT_MULT,
                         MoreArgs = list(index_base = index_base)))
  if (length(units) != 1) stop("Table ", table_name, " mixes units: ", paste(units, collapse = ", "))
  if (!is.na(unit_override)) units <- unit_override
  v <- cs_bea_industry_parse_value(d$DataValue)
  data.frame(table_name = table_name, measure = measure_id, price_basis = price_basis,
             line_number = as.integer(d$LineNumber), line_description = d$LineDescription, line_code = d$line_code,
             series_code = d$SeriesCode, year = as.character(d$TimePeriod), value = v$value, status = v$status,
             source_flag = v$source_flag, unit = units, stringsAsFactors = FALSE)
}

# DBnomics series docs (jsonlite-simplified data.frame with list columns period/value) -> tidy rows in the
# same shape as cs_bea_industry_parse_lines().
cs_bea_industry_parse_dbnomics <- function(docs, table_name, measure_id, price_basis, unit_override = NA_character_) {
  if (!nrow(docs)) return(NULL)
  nm <- docs$series_name
  line <- as.integer(sub(".*\\(line ([0-9]+)\\)\\s*$", "\\1", nm))
  desc <- trimws(sub("\\s*\\(line [0-9]+\\)\\s*$", "", nm))
  code <- cs_bea_industry_line_codes(desc, line)
  metric <- if (is.data.frame(docs$dimensions)) docs$dimensions$metric else NA_character_
  rows <- lapply(seq_len(nrow(docs)), function(i) {
    p <- unlist(docs$period[[i]]); val <- unlist(docs$value[[i]])
    v <- cs_bea_industry_parse_value(ifelse(is.na(val), "(NA)", as.character(val)))
    data.frame(table_name = table_name, measure = measure_id, price_basis = price_basis, line_number = line[i],
               line_description = desc[i], line_code = code[i], series_code = sub("-A$", "", docs$series_code[i]),
               year = as.character(p), value = v$value, status = v$status, source_flag = v$source_flag,
               unit = cs_bea_industry_unit_from_dbnomics(metric[i]), stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  if (!is.na(unit_override)) out$unit <- unit_override
  u <- unique(out$unit)
  if (length(u) != 1) stop("Table ", table_name, " mixes units: ", paste(u, collapse = ", "))
  out
}

# --- observations ----------------------------------------------------------------------------------------

# Tidy GDP-by-industry rows -> observation input (before cs_make_observations).
cs_bea_industry_gdp_obs <- function(tidy, prefix, source_id, unit_by_table, classification_version, vintage, extraction_date) {
  unit <- unname(unit_by_table[tidy$table_id])
  data.frame(indicator_id = paste0(prefix, ".", tidy$measure), geo_id = "USA", geo_level = "country",
             classification_system = tidy$classification_system,
             classification_version = unname(classification_version[tidy$classification_system]),
             classification_code = tidy$industry_code, period = tidy$year, period_type = "annual",
             value = tidy$value, unit = unit, price_basis = tidy$price_basis, status = tidy$status,
             source_id = source_id, source_series_id = paste0(tidy$dataset, ":TableID=", tidy$table_id),
             vintage = vintage, extraction_date = extraction_date, evidence_type = "observed",
             quality_flag = ifelse(tidy$dataset == "UnderlyingGDPbyIndustry", "caution", "good"),
             quality_note = ifelse(!is.na(tidy$source_flag), paste("source flag", tidy$source_flag),
                              ifelse(tidy$dataset == "UnderlyingGDPbyIndustry",
                                     "BEA underlying detail: lower quality than published tables", NA_character_)),
             stringsAsFactors = FALSE)
}

# Tidy NIPA / Fixed Assets line rows -> observation input.
cs_bea_industry_line_obs <- function(tidy, prefix, source_id, classification_system, classification_version,
                                     vintage, extraction_date, quality_note = NA_character_) {
  qn <- ifelse(!is.na(tidy$source_flag), paste("source flag", tidy$source_flag), quality_note)
  data.frame(indicator_id = paste0(prefix, ".", tidy$measure), geo_id = "USA", geo_level = "country",
             classification_system = classification_system, classification_version = classification_version,
             classification_code = tidy$line_code, period = tidy$year, period_type = "annual",
             value = tidy$value, unit = tidy$unit, price_basis = tidy$price_basis, status = tidy$status,
             source_id = source_id, source_series_id = paste0(tidy$table_name, ":line", tidy$line_number, ":", tidy$series_code),
             vintage = vintage, extraction_date = extraction_date, evidence_type = "observed",
             quality_flag = "good", quality_note = qn, stringsAsFactors = FALSE)
}

# Wide normalized table: one row per industry x year, one column per measure.
cs_bea_industry_wide <- function(tidy, id_cols, measure_col = "measure", value_col = "value") {
  t <- tidy[, c(id_cols, measure_col, value_col)]
  t <- t[!duplicated(t[, c(id_cols, measure_col)]), ]
  w <- stats::reshape(t, idvar = id_cols, timevar = measure_col, direction = "wide")
  names(w) <- sub(paste0("^", value_col, "\\."), "", names(w))
  rownames(w) <- NULL
  w
}

# Label concordance: NIPA / Fixed Assets line -> GDP-by-industry code where the normalised labels match
# exactly. Unmatched lines are returned with NA code.
cs_bea_industry_line_to_gdp <- function(lines, gdp_labels) {
  key <- function(x) gsub("_", "", cs_bea_industry_slug(x))
  gl <- data.frame(gdp_code = names(gdp_labels), gdp_label = unname(gdp_labels), k = key(gdp_labels), stringsAsFactors = FALSE)
  gl <- gl[!duplicated(gl$k), ]
  lines$k <- key(lines$line_description)
  out <- merge(lines, gl, by = "k", all.x = TRUE)
  out$mapping_quality <- ifelse(is.na(out$gdp_code), NA_character_, "exact")
  out$k <- NULL
  out
}
