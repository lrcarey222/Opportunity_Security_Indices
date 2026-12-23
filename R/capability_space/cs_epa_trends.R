# Industrial Capability Space: EPA Automotive Trends parsers (pure; no IO).
# Inputs are already-read objects: the report's page text (pdftools::pdf_text output, one string per page)
# and the model-year detailed fuel economy and technology CSV as a data.frame. Outputs are long tables that
# cs_epa_trends_observations() turns into schema-conformant observations.
#
# What "production" means here: EPA counts vehicles PRODUCED FOR SALE IN THE US, wherever they were built.
# It is not US assembly output. CAFE domestic/import fleet codes (passenger cars only) are the only
# location signal in these data, and they are a content threshold, not an assembly-location flag.

# Report tables the module reads: id, exact title, column names (left to right, after the year/manufacturer).
CS_EPA_REPORT_TABLES <- list(
  t2_1 = list(title = "Table 2.1. Production and Fuel Economy for Model Year", key = "year", blocks = 2,
              columns = c("production_thousand", "real_world_fe_mpg")),
  t3_1 = list(title = "Table 3.1. Vehicle Attributes by Model Year", key = "year", blocks = 1,
              columns = c("real_world_fe_mpg", "weight_lbs", "horsepower_hp", "zero_to_sixty_s",
                          "footprint_ft2", "car_share_pct", "truck_share_pct")),
  t4_2 = list(title = "Table 4.2. Production Share by Powertrain", key = "year", blocks = 1,
              columns = c("diesel", "gasoline_ice_no_stop_start", "gasoline_ice_stop_start", "mild_hybrid",
                          "strong_hybrid", "phev", "bev", "fcev", "other")),
  t3_3 = list(title = "Table 3.3. Model Year 2024 Vehicle Attributes by Manufacturer", key = "manufacturer",
              blocks = 1, columns = c("real_world_fe_mpg", "weight_lbs", "horsepower_hp", "zero_to_sixty_s",
                                      "footprint_ft2"))
)

# Index of the page carrying a table. The title also appears in the list of tables (with dot leaders), so
# take the page where the title is followed by something other than dot leaders.
cs_epa_find_page <- function(pages, title) {
  hits <- which(vapply(pages, function(p) {
    ln <- strsplit(p, "\n", fixed = TRUE)[[1]]
    any(grepl(title, ln, fixed = TRUE) & !grepl("\\.{5,}", ln))
  }, logical(1)))
  if (!length(hits)) stop("Table not found in report text: ", title)
  unname(hits[1])
}

cs_epa_num <- function(x) {
  x <- trimws(gsub("[,%]", "", x))
  x[x %in% c("-", "")] <- NA
  suppressWarnings(as.numeric(x))
}

# Parse a year-keyed table. Each data line holds `blocks` side-by-side records "<year>[ (prelim)] v1 v2 ...".
# Values are right-aligned to the columns when a record has fewer values than columns (a blank cell, e.g.
# preliminary production); '-' is a published missing marker and keeps its position.
cs_epa_parse_year_table <- function(page, columns, blocks = 1) {
  ln <- strsplit(page, "\n", fixed = TRUE)[[1]]
  ln <- ln[grepl("^\\s*(19|20)[0-9]{2}\\b", ln)]
  out <- list()
  for (l in ln) {
    l <- gsub("\\(prelim\\)", "PRELIM", l)
    tok <- strsplit(trimws(l), "\\s+")[[1]]
    # A bare four-digit 19xx/20xx token starts a record (published values carry commas, decimals or %).
    starts <- which(grepl("^(19|20)[0-9]{2}$", tok))
    starts <- starts[seq_len(min(length(starts), blocks))]
    bounds <- c(starts, length(tok) + 1)
    for (i in seq_along(starts)) {
      rec <- tok[starts[i]:(bounds[i + 1] - 1)]
      prelim <- length(rec) > 1 && rec[2] == "PRELIM"
      vals <- rec[-seq_len(1 + prelim)]
      if (length(vals) > length(columns)) stop("Too many values for year ", rec[1], ": ", paste(vals, collapse = " "))
      vals <- c(rep(NA_character_, length(columns) - length(vals)), vals)
      out[[length(out) + 1]] <- data.frame(key = rec[1], preliminary = prelim, column = columns,
                                           value = cs_epa_num(vals), stringsAsFactors = FALSE)
    }
  }
  do.call(rbind, out)
}

# Parse a manufacturer-keyed table: lines whose trailing tokens are all numeric; the name is the rest.
cs_epa_parse_name_table <- function(page, columns) {
  ln <- strsplit(page, "\n", fixed = TRUE)[[1]]
  k <- length(columns)
  out <- list()
  for (l in ln) {
    tok <- strsplit(trimws(l), "\\s+")[[1]]
    if (length(tok) <= k) next
    vals <- utils::tail(tok, k)
    if (!all(grepl("^-?[0-9][0-9,.]*%?$", vals))) next
    name <- paste(utils::head(tok, length(tok) - k), collapse = " ")
    if (grepl("^(19|20)[0-9]{2}$", name)) next
    out[[length(out) + 1]] <- data.frame(key = name, preliminary = FALSE, column = columns,
                                         value = cs_epa_num(vals), stringsAsFactors = FALSE)
  }
  do.call(rbind, out)
}

# Parse all report tables in CS_EPA_REPORT_TABLES from the page text. Returns a long data.frame with
# table_id, key (year or manufacturer), preliminary, column, value, page (1-based PDF page index).
cs_epa_parse_report <- function(pages, specs = CS_EPA_REPORT_TABLES) {
  res <- lapply(names(specs), function(id) {
    s <- specs[[id]]
    p <- cs_epa_find_page(pages, s$title)
    df <- if (s$key == "year") cs_epa_parse_year_table(pages[p], s$columns, s$blocks) else
      cs_epa_parse_name_table(pages[p], s$columns)
    df$table_id <- id
    df$page <- p
    df
  })
  do.call(rbind, res)
}

# Classify each model type in the detailed CSV into a powertrain and sum production.
# A model type is CAFE manufacturer x compliance category x MODEL_TYPE_INDEX; hybrids carry one row per
# drive source (C combustion, E electric), so the volume is taken once per model type.
#   BEV  = electric drive source only, fuel electricity;  FCEV = electric only, fuel hydrogen
#   PHEV = both drive sources and a charge-depleting fuel economy approach
#   HEV  = both drive sources, no charge-depleting approach (includes mild hybrids)
#   ICE  = combustion only (gasoline, diesel, E85 flex)
# Checked against report Table 4.2 for MY2024 (BEV 7.2%, PHEV 2.5%, MHEV+HEV 14.8%).
cs_epa_model_types <- function(d) {
  nm <- function(x) if (x %in% names(d)) d[[x]] else stop("Detailed CSV lacks column ", x)
  key <- paste(nm("CAFE Mfr Name"), nm("Compliance Category"), nm("MODEL_TYPE_INDEX"), sep = "|")
  cdx <- nm("CHARGE_DEPLETING_FE_CALC_APPR")
  cd <- !is.na(cdx) & nzchar(trimws(cdx))
  src <- nm("DRIVE_SOURCE"); fuel <- nm("FUEL_USAGE")
  di <- nm("CAFE Domestic/Import Cd"); di[is.na(di)] <- ""
  vol <- suppressWarnings(as.numeric(nm("Model_Type_Actual_Prod_Vol")))
  my <- nm("MODEL_YEAR")
  idx <- split(seq_along(key), key)
  data.frame(
    model_type = names(idx),
    model_year = vapply(idx, function(i) as.character(my[i[1]]), character(1)),
    manufacturer = vapply(idx, function(i) trimws(nm("CAFE Mfr Name")[i[1]]), character(1)),
    compliance_category = vapply(idx, function(i) nm("Compliance Category")[i[1]], character(1)),
    cafe_fleet = vapply(idx, function(i) { v <- unique(di[i][nzchar(di[i])]); if (length(v) == 1) v else if (!length(v)) "none" else "mixed" }, character(1)),
    powertrain = vapply(idx, function(i) {
      s <- unique(src[i]); f <- unique(fuel[i])
      if (all(s == "E")) { if (any(grepl("^H", f))) "FCEV" else "BEV" }
      else if (all(s == "C")) "ICE"
      else if (any(cd[i])) "PHEV" else "HEV"
    }, character(1)),
    volume = vapply(idx, function(i) { v <- unique(vol[i]); if (length(v) != 1) NA_real_ else v }, numeric(1)),
    stringsAsFactors = FALSE, row.names = NULL
  )
}

# Production by manufacturer x powertrain x CAFE fleet (cafe_fleet: D domestic / I import passenger-car
# fleets; 'none' for light trucks, which have no domestic/import split).
cs_epa_mfr_powertrain <- function(mt) {
  if (any(is.na(mt$volume))) stop("Model types with inconsistent volumes: ", sum(is.na(mt$volume)))
  a <- stats::aggregate(volume ~ model_year + manufacturer + powertrain + cafe_fleet, data = mt, FUN = sum)
  a[order(a$manufacturer, a$powertrain, a$cafe_fleet), ]
}

CS_EPA_INDICATORS <- c(
  production_thousand = "epa_trends.production", real_world_fe_mpg = "epa_trends.real_world_fe",
  weight_lbs = "epa_trends.weight", horsepower_hp = "epa_trends.horsepower",
  zero_to_sixty_s = "epa_trends.zero_to_sixty", footprint_ft2 = "epa_trends.footprint",
  car_share_pct = "epa_trends.car_share", truck_share_pct = "epa_trends.truck_share"
)
CS_EPA_UNITS <- c(
  "epa_trends.production" = "thousand vehicles", "epa_trends.real_world_fe" = "mpg (real-world; mpge for EVs)",
  "epa_trends.weight" = "lbs", "epa_trends.horsepower" = "hp", "epa_trends.zero_to_sixty" = "seconds",
  "epa_trends.footprint" = "ft2", "epa_trends.car_share" = "percent of production",
  "epa_trends.truck_share" = "percent of production", "epa_trends.powertrain_share" = "percent of production",
  "epa_trends.production_by_mfr_powertrain" = "vehicles",
  "epa_trends.mfr_real_world_fe" = "mpg (real-world; mpge for EVs)", "epa_trends.mfr_weight" = "lbs",
  "epa_trends.mfr_horsepower" = "hp", "epa_trends.mfr_zero_to_sixty" = "seconds", "epa_trends.mfr_footprint" = "ft2"
)

# Build observations. `report` from cs_epa_parse_report(); `mfr_pt` from cs_epa_mfr_powertrain();
# `report_label` e.g. "EPA-420-R-26-001". Table 2.1 and 3.1 both give fleet real-world FE; Table 2.1
# (all years) is used, Table 3.1 FE is dropped as a duplicate.
cs_epa_trends_observations <- function(report, mfr_pt, vintage, extraction_date, report_label,
                                       source_id = "epa_auto_trends") {
  r <- report
  yr <- r[r$table_id %in% c("t2_1", "t3_1", "t4_2"), ]
  yr <- yr[!(yr$table_id == "t3_1" & yr$column == "real_world_fe_mpg"), ]
  is_pt <- yr$table_id == "t4_2"
  yr$indicator_id <- ifelse(is_pt, "epa_trends.powertrain_share", CS_EPA_INDICATORS[yr$column])
  yr$classification_code <- ifelse(is_pt, paste0("powertrain:", yr$column), NA)
  yr$geo_id <- rep("USA", nrow(yr)); yr$geo_level <- rep("country", nrow(yr)); yr$period <- yr$key
  yr$source_location <- sprintf("%s, %s (PDF page %d)", report_label,
    c(t2_1 = "Table 2.1", t3_1 = "Table 3.1", t4_2 = "Table 4.2")[yr$table_id], yr$page)

  mf <- r[r$table_id == "t3_3", ]
  mf$indicator_id <- sprintf("epa_trends.mfr_%s", sub("_(mpg|lbs|hp|s|ft2)$", "", mf$column))
  mf$classification_code <- sprintf("mfr:%s", mf$key)
  mf$geo_id <- rep("USA", nrow(mf)); mf$geo_level <- rep("country", nrow(mf)); mf$period <- rep("2024", nrow(mf))
  mf$source_location <- sprintf("%s, Table 3.3 (PDF page %d)", report_label, mf$page)

  both <- rbind(yr[, c("indicator_id", "classification_code", "geo_id", "geo_level", "period", "value", "preliminary", "source_location")],
                mf[, c("indicator_id", "classification_code", "geo_id", "geo_level", "period", "value", "preliminary", "source_location")])
  both$quality_flag <- ifelse(both$preliminary, "caution", "good")
  both$quality_note <- ifelse(both$preliminary, paste("Preliminary model year;", both$source_location), both$source_location)
  both$status <- ifelse(is.na(both$value), "not_available", NA)
  # A published 0.0% is a rounded small share, not a true zero: keep it 'reported' and say so.
  r0 <- !is.na(both$value) & both$value == 0
  both$status[r0] <- "reported"
  both$quality_note[r0] <- paste("Published as 0.0 (rounded; may be a small positive share);", both$quality_note[r0])
  both$evidence_type <- "observed"

  pt <- data.frame(indicator_id = "epa_trends.production_by_mfr_powertrain",
                   classification_code = sprintf("mfr:%s|powertrain:%s|cafe_fleet:%s", mfr_pt$manufacturer, mfr_pt$powertrain, mfr_pt$cafe_fleet),
                   geo_id = "USA", geo_level = "country", period = mfr_pt$model_year, value = mfr_pt$volume,
                   preliminary = FALSE, source_location = "MY detailed fuel economy and technology CSV, Model_Type_Actual_Prod_Vol",
                   quality_flag = "good", status = NA, evidence_type = "derived",
                   quality_note = "Summed once per model type (CAFE mfr x compliance category x MODEL_TYPE_INDEX); powertrain derived (see cs_epa_model_types)",
                   stringsAsFactors = FALSE)
  all <- rbind(both, pt[, names(both)])
  all$unit <- CS_EPA_UNITS[all$indicator_id]
  all$price_basis <- ifelse(grepl("production$|by_mfr_powertrain$", all$indicator_id), "quantity",
                            ifelse(grepl("share", all$indicator_id), "ratio", "not_applicable"))
  all$preliminary <- NULL; all$source_location <- NULL
  cs_make_observations(all, defaults = list(
    classification_system = "NONE", period_type = "annual", source_id = source_id,
    source_series_id = report_label, vintage = vintage, extraction_date = extraction_date))
}
