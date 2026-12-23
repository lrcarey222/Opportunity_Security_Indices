# Autos as a buyer of capital equipment (Output J6): pure parsers and share helpers for three sources.
#   bea_fixed_assets_detail  BEA Detailed Fixed Assets, investment in private nonresidential fixed assets by industry
#                            and asset type (detailnonres_inv1.xlsx current dollars, detailnonres_inv2.xlsx fixed-cost
#                            2017 dollars). Inputs: the 'Datasets', 'readme' and one industry sheet, read with
#                            readxl::read_excel(col_names = FALSE, col_types = "text").
#   bea_capital_flow_1997    BEA 1997 Capital Flow Table (flow1997.xls), sheet '180x123Combined': I-O commodities x
#                            123 using industries, millions of 1997 dollars, producers' prices. The last capital flow
#                            table BEA produced.
#   census_aces_robotics     Census ACES capital expenditures for robotic equipment by industry, Table 2a (values)
#                            and Table 2b (relative standard errors), 2019 onward.
# Nothing here reads or writes files (scripts/capability_space/fetch_capex.R does the IO).
#
# Classification encoding (documented in the source fragments): an observation that is a cell of an
# industry x asset (or commodity x using-industry) matrix carries both codes in classification_code as
# '<industry>|<asset>' (BEA Fixed Assets) or '<commodity>|<using industry>' (capital flow table), with
# classification_version naming both code lists. Codes are never summed across the two halves.

# ---- BEA Detailed Fixed Assets ------------------------------------------------------------------------------
CS_FA_DETAIL_SOURCE <- "bea_fixed_assets_detail"
CS_FA_DETAIL_CLASS_VERSION <- "BEA Fixed Assets industry code (2017 NAICS basis) | NIPA asset type code"
CS_FA_DETAIL_CAVEAT <- paste(
  "BEA detailed industry-by-asset estimate: not published in the Survey of Current Business tables because its",
  "quality is significantly lower than the aggregates (more likely based on judgmental trends, trends in the",
  "higher-level aggregate, or less reliable source data)")

# Totals rows of an industry sheet (code column text -> Datasets asset code).
CS_FA_DETAIL_TOTAL_CODES <- c(EQUIPMENT = "EQ00", STRUCTURES = "ST00", IPP = "IP00")

# Asset types the module treats as production equipment for J6: the NIPA "industrial equipment" group (EI*)
# plus non-medical instruments (EP36, which include industrial process and measuring instruments). EI30
# metalworking machinery (machine tools, dies, molds, welding) is the core asset for auto production.
CS_FA_DETAIL_PRODUCTION_ASSETS <- c("EI30", "EI40", "EI50", "EI60", "EI21", "EI22", "EI12", "EI11", "EP36")

# Series id I3N336M1EI30.A: prefix (I3N current dollars, I2N fixed-cost dollars), industry = chars 4-7,
# a '1', asset = chars 9-12, '.A' annual.
cs_fa_detail_series_parts <- function(id) {
  id <- as.character(id)
  ok <- grepl("^I[0-9]N[0-9A-Z]{4}1[0-9A-Z]{4}\\.A$", id)
  data.frame(series_id = id, prefix = ifelse(ok, substr(id, 1, 3), NA_character_),
             industry_code = ifelse(ok, substr(id, 4, 7), NA_character_),
             asset_code = ifelse(ok, substr(id, 9, 12), NA_character_), valid = ok, stringsAsFactors = FALSE)
}

# 'Datasets' sheet (row 1 = years, column 1 = series ids) -> long table. Cells are numbers in millions; a blank
# cell stays NA (missing). Non-numeric text cells are kept in raw_value and give NA value.
cs_fa_detail_parse <- function(sheet) {
  sheet <- as.data.frame(sheet, stringsAsFactors = FALSE)
  years <- suppressWarnings(as.integer(unlist(sheet[1, -1], use.names = FALSE)))
  keep <- which(!is.na(years))
  body <- sheet[-1, , drop = FALSE]
  body <- body[!is.na(body[[1]]) & nzchar(trimws(body[[1]])), , drop = FALSE]
  parts <- cs_fa_detail_series_parts(trimws(body[[1]]))
  if (any(!parts$valid)) stop("Unrecognised BEA Fixed Assets series ids: ",
                              paste(utils::head(parts$series_id[!parts$valid], 5), collapse = ", "))
  raw <- as.matrix(body[, keep + 1, drop = FALSE])
  n <- nrow(body)
  data.frame(series_id = rep(parts$series_id, times = length(keep)),
             prefix = rep(parts$prefix, times = length(keep)),
             industry_code = rep(parts$industry_code, times = length(keep)),
             asset_code = rep(parts$asset_code, times = length(keep)),
             year = rep(years[keep], each = n),
             raw_value = as.vector(raw),
             value = suppressWarnings(as.numeric(as.vector(raw))),
             stringsAsFactors = FALSE)
}

# Industry codes and labels from the 'readme' sheet (rows: label in column 1, BEA code in column 2, NAICS in 4).
cs_fa_detail_industries <- function(readme) {
  r <- as.data.frame(readme, stringsAsFactors = FALSE)
  if (ncol(r) < 4) stop("readme sheet has fewer than 4 columns")
  code <- trimws(as.character(r[[2]]))
  ok <- !is.na(code) & grepl("^[0-9A-Z]{4}$", code)
  out <- data.frame(industry_code = code[ok], industry_label = trimws(as.character(r[[1]][ok])),
                    naics_2017 = trimws(as.character(r[[4]][ok])), stringsAsFactors = FALSE)
  out[!duplicated(out$industry_code), ]
}

# Asset codes and labels from one industry sheet (column 1 code, column 2 label, from the 'Asset Codes' row).
# Section headers EQUIPMENT / STRUCTURES / IPP carry the totals and become EQ00 / ST00 / IP00.
cs_fa_detail_assets <- function(industry_sheet) {
  s <- as.data.frame(industry_sheet, stringsAsFactors = FALSE)
  c1 <- trimws(as.character(s[[1]])); c2 <- trimws(as.character(s[[2]]))
  start <- which(c1 == "Asset Codes")
  if (!length(start)) stop("industry sheet has no 'Asset Codes' row")
  idx <- seq(start[1] + 1, nrow(s))
  idx <- idx[!is.na(c1[idx]) & nzchar(c1[idx]) & !is.na(c2[idx])]
  code <- c1[idx]
  code <- ifelse(code %in% names(CS_FA_DETAIL_TOTAL_CODES), CS_FA_DETAIL_TOTAL_CODES[code], code)
  # group by the sheet section a row sits in (after its EQUIPMENT / STRUCTURES / IPP total row), not by the first
  # letter: software codes ENS1-ENS3 sit in the intellectual property section
  sec <- c(EQ00 = "equipment", ST00 = "structures", IP00 = "intellectual_property")[code]
  group <- unname(sec)
  for (i in seq_along(group)) if (is.na(group[i]) && i > 1) group[i] <- group[i - 1]
  if (anyNA(group)) stop("industry sheet: asset rows before the first section total row")
  out <- data.frame(asset_code = unname(code), asset_label = c2[idx], asset_group = group,
                    is_total = code %in% CS_FA_DETAIL_TOTAL_CODES,
                    production_equipment = code %in% CS_FA_DETAIL_PRODUCTION_ASSETS, stringsAsFactors = FALSE)
  out <- out[grepl("^[0-9A-Z]{4}$", out$asset_code), ]
  out[!duplicated(out$asset_code), ]
}

# Long table (cs_fa_detail_parse) -> schema observations. measure: "current" (I3N, current dollars) or "real"
# (I2N, fixed-cost 2017 dollars). Published 0 -> zero (cells are rounded to whole millions, so 0 includes
# amounts under $0.5 million); blank -> missing; numbers -> reported. Every row has quality_flag caution (the BEA
# readme caveat). Years before start_year are dropped.
cs_fa_detail_observations <- function(long, measure = c("current", "real"), assets = NULL,
                                      source_id = CS_FA_DETAIL_SOURCE, vintage, extraction_date = vintage,
                                      start_year = 1947L, release_note = NULL) {
  measure <- match.arg(measure)
  want <- if (measure == "current") "I3N" else "I2N"
  d <- long[long$prefix == want & long$year >= start_year, , drop = FALSE]
  if (!nrow(d)) return(cs_make_observations(data.frame(indicator_id = character(), geo_id = character(),
                                                       period = character(), value = numeric(), unit = character())))
  lab <- if (!is.null(assets)) assets$asset_label[match(d$asset_code, assets$asset_code)] else rep(NA_character_, nrow(d))
  st <- ifelse(is.na(d$value), "missing", ifelse(d$value == 0, "zero", "reported"))
  note <- paste0(CS_FA_DETAIL_CAVEAT, "; asset: ", ifelse(is.na(lab), d$asset_code, lab),
                 ifelse(st == "zero", "; published 0 (cells rounded to whole millions)", ""),
                 ifelse(!is.na(d$raw_value) & is.na(d$value), paste0("; published text '", d$raw_value, "'"), ""),
                 if (!is.null(release_note)) paste0("; ", release_note) else "")
  cs_make_observations(data.frame(
    indicator_id = paste0("bea_fa_detail.investment_", measure), geo_id = "USA", geo_level = "country",
    classification_system = "BEA_ISI", classification_version = CS_FA_DETAIL_CLASS_VERSION,
    classification_code = paste(d$industry_code, d$asset_code, sep = "|"), period = as.character(d$year),
    period_type = "annual", value = d$value,
    unit = if (measure == "current") "USD millions" else "USD millions, fixed-cost 2017 dollars",
    price_basis = if (measure == "current") "nominal" else "real_constant", status = st, source_id = source_id,
    source_series_id = d$series_id, vintage = vintage, extraction_date = extraction_date,
    evidence_type = "observed", quality_flag = "caution", quality_note = note, stringsAsFactors = FALSE))
}

# One industry's share of the all-industry sum, by asset type and year. Input: long table with industry_code,
# asset_code, year, value (current dollars). The denominator is the sum of the published (rounded) industry cells,
# because the file has no all-industry total; n_industries_reported counts industries with a non-missing cell.
# share is NA when the denominator is 0 or any industry cell for that asset-year is missing (never imputed).
cs_fa_detail_industry_share <- function(long, industry = "336M", assets = NULL) {
  d <- long
  if (!is.null(assets)) d <- d[d$asset_code %in% assets, , drop = FALSE]
  key <- paste(d$asset_code, d$year)
  tot <- tapply(d$value, key, function(v) if (any(is.na(v))) NA_real_ else sum(v))
  nrep <- tapply(!is.na(d$value), key, sum)
  nind <- tapply(d$industry_code, key, function(v) length(unique(v)))
  own <- d[d$industry_code == industry, , drop = FALSE]
  okey <- paste(own$asset_code, own$year)
  # rank = 1 + number of industries with a strictly larger cell (NA when any cell is missing or own value <= 0)
  own_v <- own$value[match(key, okey)]
  above <- tapply(d$value > own_v, key, function(z) if (any(is.na(z))) NA_integer_ else sum(z))
  out <- data.frame(industry_code = industry, asset_code = own$asset_code, year = own$year,
                    industry_value = own$value, all_industry_sum = as.numeric(tot[okey]),
                    n_industries = as.integer(nind[okey]), n_industries_reported = as.integer(nrep[okey]),
                    stringsAsFactors = FALSE)
  out$share <- ifelse(is.na(out$all_industry_sum) | out$all_industry_sum <= 0 | is.na(out$industry_value), NA_real_,
                      out$industry_value / out$all_industry_sum)
  out$share_status <- ifelse(is.na(out$industry_value) | is.na(out$all_industry_sum), "missing",
                      ifelse(out$all_industry_sum <= 0, "not_applicable",
                      ifelse(out$industry_value == 0, "zero", "reported")))
  out$industry_rank <- ifelse(is.na(out$industry_value) | out$industry_value <= 0, NA_integer_,
                              as.integer(above[okey]) + 1L)
  out[order(out$asset_code, out$year), ]
}

# ---- BEA 1997 Capital Flow Table ----------------------------------------------------------------------------
CS_CFT97_SOURCE <- "bea_capital_flow_1997"
CS_CFT97_CLASS_VERSION <- "1997 benchmark I-O commodity (NAICS 1997 basis) | 1997 capital flow table using industry (123)"
CS_CFT97_AUTO_INDUSTRIES <- c("3361", "336A")   # motor vehicles; motor vehicle bodies, trailers and parts

# '180x123Combined' sheet -> list(cells = commodity x using-industry long table, totals = published Total column
# by commodity, industries = using-industry codes and labels). Layout: a header row with 'Commodity' in column
# 2 holds the industry codes from column 4 (and 'Total'); the industry names sit two rows above; commodity rows
# follow until the first blank code; the 'Total new equipment, software and structures' row is the column total.
cs_cft97_parse <- function(sheet) {
  s <- as.data.frame(sheet, stringsAsFactors = FALSE)
  c2 <- trimws(as.character(s[[2]]))
  hdr <- which(c2 == "Commodity")
  if (!length(hdr)) stop("capital flow sheet has no 'Commodity' header row")
  hdr <- hdr[1]
  codes <- trimws(as.character(unlist(s[hdr, ], use.names = FALSE)))
  names_row <- trimws(as.character(unlist(s[max(1, hdr - 2), ], use.names = FALSE)))
  tot_col <- which(codes == "Total")
  if (length(tot_col) != 1) stop("capital flow sheet: expected one 'Total' column")
  ind_cols <- setdiff(which(seq_along(codes) >= 4 & !is.na(codes) & nzchar(codes)), tot_col)
  ind_cols <- ind_cols[ind_cols < tot_col]
  rows <- seq(hdr + 1, nrow(s))
  first_blank <- rows[is.na(c2[rows]) | !nzchar(c2[rows])]
  if (length(first_blank)) rows <- rows[rows < first_blank[1]]
  com_code <- c2[rows]; com_label <- trimws(as.character(s[[3]][rows]))
  num <- function(x) suppressWarnings(as.numeric(as.character(x)))
  vals <- sapply(ind_cols, function(j) num(s[[j]][rows]))
  if (is.null(dim(vals))) vals <- matrix(vals, nrow = length(rows))
  raw <- sapply(ind_cols, function(j) as.character(s[[j]][rows]))
  if (is.null(dim(raw))) raw <- matrix(raw, nrow = length(rows))
  cells <- data.frame(commodity_code = rep(com_code, times = length(ind_cols)),
                      industry_code = rep(codes[ind_cols], each = length(rows)),
                      raw_value = as.vector(raw), value = as.vector(vals), stringsAsFactors = FALSE)
  totals <- data.frame(commodity_code = com_code, commodity_label = com_label,
                       published_total = num(s[[tot_col]][rows]),
                       row_sum = rowSums(vals), stringsAsFactors = FALSE)
  industries <- data.frame(industry_code = codes[ind_cols], industry_label = names_row[ind_cols],
                           stringsAsFactors = FALSE)
  list(cells = cells, totals = totals, industries = industries)
}

# Parsed table -> schema observations: bea_cft97.investment_flow (one per commodity x using industry) and
# bea_cft97.investment_total (published Total column, one per commodity). Blank cells -> missing (none in the
# 1997 file); published 0 -> zero (rounded to whole millions).
cs_cft97_observations <- function(parsed, source_id = CS_CFT97_SOURCE, vintage, extraction_date = vintage) {
  cl <- parsed$cells; tt <- parsed$totals
  st <- function(v) ifelse(is.na(v), "missing", ifelse(v == 0, "zero", "reported"))
  note_c <- ifelse(is.na(cl$value) & !is.na(cl$raw_value), paste0("published text '", cl$raw_value, "'"),
                   ifelse(!is.na(cl$value) & cl$value == 0, "published 0 (cells rounded to whole millions)", NA_character_))
  flows <- data.frame(
    indicator_id = "bea_cft97.investment_flow", geo_id = "USA", geo_level = "country",
    classification_system = "BEA_IO", classification_version = CS_CFT97_CLASS_VERSION,
    classification_code = paste(cl$commodity_code, cl$industry_code, sep = "|"), period = "1997",
    period_type = "benchmark_year", value = cl$value, unit = "USD millions, 1997 producers' prices",
    price_basis = "nominal", status = st(cl$value), source_id = source_id,
    source_series_id = paste0("180x123Combined:", cl$commodity_code, ":", cl$industry_code), vintage = vintage,
    extraction_date = extraction_date, evidence_type = "observed", quality_flag = "caution",
    quality_note = ifelse(is.na(note_c), "1997 benchmark (the last capital flow table BEA produced)",
                          paste0("1997 benchmark (the last capital flow table BEA produced); ", note_c)),
    stringsAsFactors = FALSE)
  tots <- data.frame(
    indicator_id = "bea_cft97.investment_total", geo_id = "USA", geo_level = "country",
    classification_system = "BEA_IO", classification_version = "1997 benchmark I-O commodity (NAICS 1997 basis)",
    classification_code = tt$commodity_code, period = "1997", period_type = "benchmark_year",
    value = tt$published_total, unit = "USD millions, 1997 producers' prices", price_basis = "nominal",
    status = st(tt$published_total), source_id = source_id,
    source_series_id = paste0("180x123Combined:", tt$commodity_code, ":Total"), vintage = vintage,
    extraction_date = extraction_date, evidence_type = "observed", quality_flag = "caution",
    quality_note = paste0("Published Total column (all 123 using industries); commodity: ", tt$commodity_label),
    stringsAsFactors = FALSE)
  cs_make_observations(rbind(flows, tots))
}

# Share of each commodity's total investment purchases bought by a set of using industries (default: autos =
# 3361 + 336A), against the published Total. group_rank ranks the combined group among the other individual
# using industries (1 = larger than every other single industry); ties count as above.
cs_cft97_group_shares <- function(parsed, industries = CS_CFT97_AUTO_INDUSTRIES) {
  cl <- parsed$cells; tt <- parsed$totals
  missing_ind <- setdiff(industries, unique(cl$industry_code))
  if (length(missing_ind)) stop("capital flow table has no using industry ", paste(missing_ind, collapse = ", "))
  g <- cl[cl$industry_code %in% industries, ]
  gv <- tapply(g$value, g$commodity_code, function(v) if (any(is.na(v))) NA_real_ else sum(v))
  o <- cl[!cl$industry_code %in% industries, ]
  top_other <- tapply(seq_len(nrow(o)), o$commodity_code, function(i) {
    i <- i[order(-o$value[i])][1]; c(o$industry_code[i], o$value[i]) })
  out <- data.frame(commodity_code = tt$commodity_code, commodity_label = tt$commodity_label,
                    group_value = as.numeric(gv[tt$commodity_code]), published_total = tt$published_total,
                    row_sum = tt$row_sum, stringsAsFactors = FALSE)
  out$share <- ifelse(is.na(out$published_total) | out$published_total <= 0 | is.na(out$group_value), NA_real_,
                      out$group_value / out$published_total)
  out$share_status <- ifelse(is.na(out$group_value) | is.na(out$published_total), "missing",
                      ifelse(out$published_total <= 0, "not_applicable",
                      ifelse(out$group_value == 0, "zero", "reported")))
  out$largest_other_industry <- vapply(out$commodity_code, function(k) top_other[[k]][1], character(1))
  out$largest_other_value <- vapply(out$commodity_code, function(k) as.numeric(top_other[[k]][2]), numeric(1))
  out$group_rank <- vapply(seq_len(nrow(out)), function(i) {
    if (is.na(out$group_value[i]) || out$group_value[i] <= 0) return(NA_integer_)
    as.integer(sum(o$value[o$commodity_code == out$commodity_code[i]] >= out$group_value[i], na.rm = TRUE) + 1L)
  }, integer(1))
  out
}

# ---- Census ACES robotics -----------------------------------------------------------------------------------
CS_ACES_ROBOTICS_SOURCE <- "census_aces_robotics"
CS_ACES_AUTO_CODE <- "3361, 3362, 3363"
# ACES symbols. D, X and Z are defined on the Census ACES survey description page (S and '-' follow general Census
# table conventions; neither occurs in the 2019-2022 robotics tables). D is a disclosure withholding; X and S are
# not published values; Z is a positive amount that rounds to zero (a range, kept as a note, not a value).
# Year-specific use, read from the downloaded tables (no symbol key is printed in them): in 2020-2022 a value cell
# Z pairs with an RSE cell X; in 2019 the pairing is reversed (value X, RSE Z) and RSE Z also stands beside numeric
# values. So the 2019 value symbol X is noted as playing the role Z plays in 2020-2022; this reading is inferred
# from the tables, not from a published 2019 key. Every one of these symbols gives value NA and status suppressed
# (or withheld_disclosure for D), so the year difference changes notes only. `year` NA = default for all years.
CS_ACES_SYMBOLS <- data.frame(
  symbol = c("D", "S", "X", "Z", "-", "NA", "X"),
  year = c(NA, NA, NA, NA, NA, NA, 2019L),
  status = c("withheld_disclosure", "suppressed", "suppressed", "suppressed", "zero", "not_applicable", "suppressed"),
  note = c("D: withheld to avoid disclosing data for individual companies",
           "S: estimate does not meet publication standards",
           "X: not published (the quality of the estimate, its relative standard error, cannot be calculated reliably)",
           "Z: greater than 0 but rounds to zero in the published units (range 0 to 0.5 million dollars)",
           "-: published dash (zero)",
           "NA: not applicable",
           paste("X (2019 table): not published; its RSE cell is Z, the reverse of the 2020-2022 pairing (value Z,",
                 "RSE X), so it likely marks an amount that rounds to zero (inferred from the tables; no 2019 key)")),
  stringsAsFactors = FALSE)

# Row of CS_ACES_SYMBOLS for each (symbol, year): a year-specific row wins over the default.
# A missing symbol (a numeric or blank cell) gives NA, never the literal 'NA' symbol row.
cs_aces_symbol_index <- function(symbol, year) {
  key <- paste(CS_ACES_SYMBOLS$symbol, CS_ACES_SYMBOLS$year, sep = "\r")
  k <- match(paste(symbol, year, sep = "\r"), key)
  d <- match(paste(symbol, NA, sep = "\r"), key)
  out <- ifelse(is.na(k), d, k)
  out[is.na(symbol)] <- NA_integer_
  out
}

# One ACES robotics table (2a values or 2b relative standard errors) -> one row per industry line. The header
# row has 'NAICS code' in column 1; the value column is the first column whose header matches value_header.
# The all-industry line has no NAICS code and gets naics_code 'all_industries'. Rows with
# no industry label (the sampling-error footnote) are dropped.
cs_aces_robotics_parse <- function(sheet, year, value_header = "Total robotic") {
  s <- as.data.frame(sheet, stringsAsFactors = FALSE)
  c1 <- trimws(as.character(s[[1]]))
  hdr <- which(c1 == "NAICS code")
  if (!length(hdr)) stop("ACES robotics table has no 'NAICS code' header row")
  hdr <- hdr[1]
  heads <- trimws(as.character(unlist(s[hdr, ], use.names = FALSE)))
  vcol <- which(grepl(value_header, heads, ignore.case = TRUE))
  if (!length(vcol)) stop("ACES robotics table has no column matching '", value_header, "'")
  vcol <- vcol[1]
  lab <- trimws(as.character(s[[2]]))
  rows <- seq(hdr + 1, nrow(s))
  rows <- rows[!is.na(lab[rows]) | !is.na(c1[rows])]
  rows <- rows[!is.na(lab[rows]) & nzchar(lab[rows])]
  raw <- trimws(gsub("\\(|\\)", "", as.character(s[[vcol]][rows])))
  code <- c1[rows]
  is_total <- (is.na(code) | !nzchar(code)) & grepl("^Total", lab[rows])
  code[is_total] <- "all_industries"
  out <- data.frame(year = as.integer(year), naics_code = code, industry_label = lab[rows], raw_value = raw,
                    value = suppressWarnings(as.numeric(raw)), stringsAsFactors = FALSE)
  out$symbol <- ifelse(is.na(out$value) & !is.na(out$raw_value) & nzchar(out$raw_value), out$raw_value, NA_character_)
  out <- out[!is.na(out$naics_code), ]
  if (any(duplicated(out$naics_code))) stop("ACES robotics ", year, ": duplicated NAICS lines ",
                                            paste(unique(out$naics_code[duplicated(out$naics_code)]), collapse = ", "))
  out
}

# Values (Table 2a parse) + relative standard errors (Table 2b parse, optional) -> schema observations,
# indicator census_aces.robotic_capex. A symbol gives NA value and the status in CS_ACES_SYMBOLS; an unknown
# symbol gives not_available. RSE goes to uncertainty (percent) when numeric; an RSE symbol goes to quality_note.
cs_aces_robotics_observations <- function(values, rse = NULL, source_id = CS_ACES_ROBOTICS_SOURCE, vintage,
                                          extraction_date = vintage) {
  v <- values
  m <- if (!is.null(rse)) match(paste(v$year, v$naics_code), paste(rse$year, rse$naics_code)) else rep(NA_integer_, nrow(v))
  r_val <- if (!is.null(rse)) rse$value[m] else rep(NA_real_, nrow(v))
  r_raw <- if (!is.null(rse)) rse$raw_value[m] else rep(NA_character_, nrow(v))
  si <- cs_aces_symbol_index(v$symbol, v$year)
  st <- ifelse(!is.na(v$value), ifelse(v$value == 0, "zero", "reported"),
        ifelse(!is.na(si), CS_ACES_SYMBOLS$status[si], ifelse(is.na(v$symbol), "missing", "not_available")))
  val <- ifelse(st == "zero" & is.na(v$value), 0, v$value)
  note <- ifelse(!is.na(si), CS_ACES_SYMBOLS$note[si],
          ifelse(!is.na(v$symbol), paste0("unrecognised symbol '", v$symbol, "'"), NA_character_))
  rnote <- ifelse(is.na(r_val) & !is.na(r_raw) & nzchar(r_raw), paste0("RSE published as '", r_raw, "'"), NA_character_)
  note <- ifelse(is.na(note), rnote, ifelse(is.na(rnote), note, paste(note, rnote, sep = "; ")))
  note <- paste0("Industry line: ", v$industry_label, ifelse(is.na(note), "", paste0("; ", note)))
  qf <- ifelse(is.na(val), "unknown", ifelse(!is.na(r_val) & r_val > 30, "poor",
        ifelse(!is.na(r_val) & r_val > 15, "caution", ifelse(is.na(r_val), "unknown", "good"))))
  cs_make_observations(data.frame(
    indicator_id = "census_aces.robotic_capex", geo_id = "USA", geo_level = "country",
    classification_system = "NAICS", classification_version = "NAICS 2017 (ACES industry lines; codes as published)",
    classification_code = v$naics_code, period = as.character(v$year), period_type = "annual", value = val,
    unit = "USD millions", price_basis = "nominal", status = st, uncertainty = r_val,
    uncertainty_type = ifelse(is.na(r_val), NA_character_, "relative standard error (percent)"),
    source_id = source_id, source_series_id = paste0("ACES ", v$year, " robotics Table 2a:", v$naics_code),
    vintage = vintage, extraction_date = extraction_date, evidence_type = "observed", quality_flag = qf,
    quality_note = note, stringsAsFactors = FALSE))
}

# Autos' share of all-industry (and manufacturing) robotic capital expenditure by year, from observations.
# A share is NA when either value is not a published number.
cs_aces_robotics_shares <- function(obs, code = CS_ACES_AUTO_CODE, manufacturing = "31-33") {
  o <- obs[obs$indicator_id == "census_aces.robotic_capex", ]
  get <- function(k, col = "value") { x <- o[o$classification_code == k, ]; x[[col]][match(yrs, x$period)] }
  yrs <- sort(unique(o$period))
  a <- get(code); tot <- get("all_industries"); mfg <- get(manufacturing)
  data.frame(year = as.integer(yrs), autos = a, autos_status = get(code, "status"), autos_rse = get(code, "uncertainty"),
             all_industries = tot, all_industries_rse = get("all_industries", "uncertainty"),
             manufacturing = mfg, share_of_all = ifelse(tot > 0, a / tot, NA_real_),
             share_of_manufacturing = ifelse(mfg > 0, a / mfg, NA_real_), stringsAsFactors = FALSE)
}
