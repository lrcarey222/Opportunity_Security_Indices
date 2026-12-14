# Portfolio allocation model: NAATBatt / NLR North American Li-ion supply-chain facility database as a cross-check.
# Pure functions (no IO). scripts/62_naatbatt_crosscheck.R reads the workbook and writes the diagnostics.
#
# NAATBatt is used to FLAG plant status, capacity and chemistry conflicts in research/pipeline_plants.csv, to find
# candidate plants the pipeline misses, and to supply plant coordinates (backlog P22). It is never an automatic
# baseline: units are free text (and often wrong for lithium), statuses lag, and ownership is HQ country only.
# Licence: free use and copying with the notice kept; credit DOE/NLR/Alliance/NAATBatt in any publication.

# Parse a capacity cell to a number. Returns NA for blanks, "<1", ranges and "GWh-equivalent" style text.
naat_parse_number <- function(x) {
  x <- trimws(as.character(x))
  x[is.na(x)] <- ""
  out <- rep(NA_real_, length(x))
  ok <- grepl("^[0-9][0-9,]*(\\.[0-9]+)?([eE]-?[0-9]+)?(\\s*\\(planned\\))?$", x, ignore.case = TRUE)
  out[ok] <- suppressWarnings(as.numeric(gsub(",|\\s*\\(planned\\)", "", x[ok], ignore.case = TRUE)))
  out
}

# Map NAATBatt status text to the pipeline's status classes.
naat_status <- function(x) {
  s <- tolower(gsub("[^a-z]", "", tolower(as.character(x))))
  out <- rep(NA_character_, length(s))
  out[s %in% c("commercial")] <- "operating"
  out[s %in% c("underconstruction")] <- "construction"
  out[s %in% c("planned", "precommercialstartup")] <- "planned"
  out[grepl("^paused", s)] <- "paused"
  out[s %in% c("canceled", "cancelled")] <- "cancelled"
  out
}

# Map pipeline_plants.csv status to the same classes.
naat_model_status <- function(x) {
  x <- as.character(x)
  out <- rep(NA_character_, length(x))
  out[x %in% c("operating", "ramping")] <- "operating"
  out[x %in% c("under_construction")] <- "construction"
  out[x %in% c("announced", "pre_fid")] <- "planned"
  out[x %in% c("paused")] <- "paused"
  out[x %in% c("cancelled")] <- "cancelled"
  out
}

# Latest year in a QC Date cell. The field holds several dates, ISO timestamps or Excel serials (e.g. 45339).
naat_qc_year <- function(x) {
  vapply(as.character(x), function(s) {
    if (is.na(s) || !nzchar(s)) return(NA_integer_)
    yrs <- as.integer(regmatches(s, gregexpr("(?<![0-9])20[0-9]{2}(?![0-9])", s, perl = TRUE))[[1]])
    ser <- as.numeric(regmatches(s, gregexpr("(?<![0-9/.-])4[0-9]{4}(\\.[0-9]+)?(?![0-9/])", s, perl = TRUE))[[1]])
    if (length(ser)) yrs <- c(yrs, as.integer(format(as.Date(ser, origin = "1899-12-30"), "%Y")))
    if (!length(yrs)) NA_integer_ else max(yrs)
  }, integer(1), USE.NAMES = FALSE)
}

# Chemistry group from product text: "lfp", "nmc_nca" or NA.
naat_chem <- function(product) {
  p <- tolower(as.character(product))
  out <- rep(NA_character_, length(p))
  lfp <- grepl("lfp|iron phosphate|lmfp", p)
  nmc <- grepl("nmc|ncm|nca|nickel|cobalt", p)
  out[lfp & !nmc] <- "lfp"
  out[nmc & !lfp] <- "nmc_nca"
  out[lfp & nmc] <- "mixed"
  out
}

# Stage of a NAATBatt row, from its sheet, facility type and product.
naat_stage <- function(sheet, type, product) {
  t <- tolower(paste(type, product))
  out <- rep(NA_character_, length(t))
  out[sheet == "cells" & !grepl("lead|agm|flooded|nimh|nickel metal", t)] <- "cells"
  bgm <- sheet %in% c("bgm", "raw")
  out[bgm & grepl("precursor|pcam", t)] <- "pcam"
  out[bgm & is.na(out) & grepl("cathode active|nickel manganese|lithium iron phosphate|lfp|nca|nmc", t) &
        !grepl("raw material|sulfate|hydroxide|carbonate", t)] <- "cam"
  out[bgm & is.na(out) & grepl("graphite", t) & !grepl("anode raw", t)] <- "anode"
  out[bgm & is.na(out) & grepl("lithium (hydroxide|carbonate)|lithium refining|lithium salts", t)] <- "lithium"
  out[sheet == "other" & grepl("electrolyte", t) & !grepl("solvent", t)] <- "electrolyte"
  out[sheet == "other" & grepl("separator", t)] <- "separator"
  out[sheet == "other" & grepl("current collector|copper foil|aluminum foil|aluminium foil", t)] <- "foil"
  out
}

# Capacity in the model's unit for a stage: GWh/yr (cells), kt/yr (cam, pcam, anode, electrolyte, foil),
# kt LCE/yr (lithium). Returns NA where the unit cannot be converted safely. "contained Li" labels are converted
# at face value (x 5.323) but flagged by naat_unit_flag(), because NAATBatt often uses that label for LCE or
# concentrate tonnes.
naat_capacity_model <- function(value, units, product, stage) {
  u <- tolower(as.character(units)); u[is.na(u)] <- ""
  p <- tolower(as.character(product)); p[is.na(p)] <- ""
  f <- rep(NA_real_, length(u))
  gwh <- grepl("gwh", u) & !grepl("equivalent", u)
  f[gwh] <- 1
  f[grepl("mwh", u)] <- 1e-3
  tonnes <- grepl("(^|[^a-z])(mt|t|tons?|tonnes?)([^a-z]|$)", u) & !gwh & !grepl("mwh|mm|sq|m2|units", u)
  is_li <- stage %in% "lithium"
  f[tonnes & !is_li] <- 1e-3
  li_t <- tonnes & is_li
  f[li_t & grepl("contained li", u)] <- 5.323e-3
  f[li_t & grepl("lce", u)] <- 1e-3
  f[li_t & is.na(f) & grepl("hydroxide", paste(u, p))] <- 0.88e-3
  f[li_t & is.na(f)] <- 1e-3
  f[!stage %in% c("cells") & gwh] <- NA_real_
  f[stage %in% "cells" & !(gwh | grepl("mwh", u))] <- NA_real_
  value * f
}

naat_unit_flag <- function(units, stage) {
  u <- tolower(as.character(units)); u[is.na(u)] <- ""
  ifelse(stage %in% "lithium" & grepl("contained li", u), "contained-Li label: often LCE or concentrate tonnes", "")
}

# Standardise one exported sheet (data frame of text columns) to a common shape.
naat_prepare <- function(df, sheet) {
  g <- function(...) { for (n in c(...)) if (n %in% names(df)) return(as.character(df[[n]])); rep(NA_character_, nrow(df)) }
  out <- data.frame(
    naat_id = g("ID"), sheet = sheet, company = trimws(g("Company")), facility = g("Facility Name"),
    type = g("Product/Facility Type"), product = g("Product"), status_raw = g("Status"),
    city = trimws(g("Facility City")), state = trimws(g("Facility State or Province")), country = trimws(g("Facility Country")),
    zip = g("Facility Zip"), lat = suppressWarnings(as.numeric(g("Latitude"))), lon = suppressWarnings(as.numeric(g("Longitude"))),
    workforce_raw = g("Facility Workforce"), capacity_raw = g("Production Capacity", "Capacity"),
    units = g("Production Units", "Capacity Units"), hq_country = trimws(g("HQ Country")), qc_raw = g("QC Date"),
    notes = g("Notes"), stringsAsFactors = FALSE)
  out <- out[!is.na(out$naat_id) & nzchar(out$naat_id), , drop = FALSE]
  out$status <- naat_status(out$status_raw)
  out$qc_year <- naat_qc_year(out$qc_raw)
  out$stage <- naat_stage(sheet, out$type, out$product)
  out$chem <- naat_chem(paste(out$type, out$product))
  out$capacity <- naat_parse_number(out$capacity_raw)
  out$capacity_model <- naat_capacity_model(out$capacity, out$units, out$product, out$stage)
  out$unit_flag <- naat_unit_flag(out$units, out$stage)
  out$workforce <- naat_parse_number(sub("\\s*\\(planned\\)", "", out$workforce_raw, ignore.case = TRUE))
  out$workforce_planned <- grepl("planned", out$workforce_raw, ignore.case = TRUE)
  out
}

# Compare crosswalked NAATBatt rows with pipeline plants. One row per crosswalk entry with role primary.
# pipeline: pipeline_plants.csv; crosswalk: plant_id, naat_id, role, match_note; qc_cutoff: rows checked
# before this year are marked stale and their conflicts are informational.
naat_compare <- function(naat, pipeline, crosswalk, qc_cutoff = 2026L, cap_tol = 0.25) {
  cw <- crosswalk[crosswalk$role == "primary" & nzchar(crosswalk$naat_id), , drop = FALSE]
  m <- merge(cw, naat, by = "naat_id", all.x = TRUE, sort = FALSE)
  pp <- pipeline[, c("plant_id", "stage", "chem_group", "company", "status", "nameplate_model", "online_year", "p_central")]
  names(pp)[-1] <- paste0("model_", sub("nameplate_model", "nameplate", names(pp)[-1]))
  m <- merge(pp, m, by = "plant_id", sort = FALSE)
  m$model_status_class <- naat_model_status(m$model_status)
  m$status_conflict <- !is.na(m$status) & m$status != m$model_status_class
  ratio <- m$capacity_model / m$model_nameplate
  m$capacity_ratio <- round(ratio, 2)
  m$capacity_conflict <- !is.na(ratio) & m$model_nameplate > 0 & abs(ratio - 1) > cap_tol
  mc <- ifelse(m$model_chem_group %in% c("lfp", "nmc_nca"), m$model_chem_group, NA_character_)
  m$chem_conflict <- !is.na(mc) & m$chem %in% c("lfp", "nmc_nca") & m$chem != mc
  m$stale <- is.na(m$qc_year) | m$qc_year < qc_cutoff
  m$any_conflict <- m$status_conflict | m$capacity_conflict | m$chem_conflict
  m$review <- m$any_conflict & !m$stale
  keep <- c("plant_id", "naat_id", "model_stage", "model_company", "model_status", "status", "status_raw", "status_conflict",
            "model_nameplate", "capacity_model", "units", "capacity_ratio", "capacity_conflict", "model_chem_group", "chem",
            "chem_conflict", "qc_year", "stale", "review", "unit_flag", "notes", "match_note")
  m <- m[order(!m$review, !m$any_conflict, m$plant_id), keep]
  rownames(m) <- NULL
  m
}

# Plant coordinates for backlog P22: the primary NAATBatt row, else the first secondary/location row.
# precision is "address" where a street address or ZIP exists, else "town" (municipal reference point).
naat_locations <- function(naat, crosswalk, pipeline) {
  cw <- crosswalk[nzchar(crosswalk$naat_id) & crosswalk$role != "none", , drop = FALSE]
  cw$rank <- match(cw$role, c("primary", "secondary", "location"))
  cw <- cw[order(cw$plant_id, cw$rank), ]
  cw <- cw[!duplicated(cw$plant_id), c("plant_id", "naat_id", "role")]
  m <- merge(cw, naat[, c("naat_id", "city", "state", "country", "zip", "lat", "lon")], by = "naat_id", all.x = TRUE)
  m <- merge(pipeline[, c("plant_id", "stage", "company", "state", "city")], m, by = "plant_id", all.x = TRUE,
             suffixes = c("_model", "_naat"))
  m$precision <- ifelse(is.na(m$lat), "none", ifelse(!is.na(m$zip) & nzchar(m$zip), "address", "town"))
  m$site_differs <- !is.na(m$city_naat) & !mapply(function(a, b) grepl(tolower(trimws(b)), tolower(a), fixed = TRUE) ||
                                                      grepl(tolower(trimws(a)), tolower(b), fixed = TRUE),
                                                    m$city_model, m$city_naat)
  m[order(m$plant_id), ]
}

# NAATBatt rows not in the crosswalk that look like model-stage capacity: candidates for pipeline review.
naat_candidates <- function(naat, crosswalk, countries = c("US", "Canada", "Mexico"),
                            min_cap = c(cells = 1, cam = 5, pcam = 5, anode = 5, lithium = 3)) {
  x <- naat[!naat$naat_id %in% crosswalk$naat_id & naat$stage %in% names(min_cap) & naat$country %in% countries, , drop = FALSE]
  x <- x[!x$status %in% "cancelled", , drop = FALSE]
  thr <- min_cap[x$stage]
  x <- x[!is.na(x$capacity_model) & x$capacity_model >= thr, , drop = FALSE]
  x[order(x$stage, x$country, -x$capacity_model), c("naat_id", "sheet", "stage", "chem", "company", "facility", "city", "state",
                                                   "country", "status", "status_raw", "capacity_model", "units", "unit_flag",
                                                   "hq_country", "qc_year", "notes")]
}

# Component capacity (electrolyte, separator, foil) by country, status and HQ country. Electrolyte and foil in kt/yr;
# separator rows are listed with their raw units (no safe conversion).
naat_components <- function(naat, countries = c("US", "Canada")) {
  x <- naat[naat$stage %in% c("electrolyte", "separator", "foil") & naat$country %in% countries, , drop = FALSE]
  x <- x[!x$status %in% "cancelled", , drop = FALSE]
  x[order(x$stage, x$country, x$status, -ifelse(is.na(x$capacity_model), -1, x$capacity_model)),
    c("naat_id", "stage", "company", "city", "state", "country", "status", "capacity", "units", "capacity_model", "hq_country", "qc_year", "notes")]
}

# Workforce per unit of capacity for rows with both, as a range check on outcomes.jobs_per_unit.
naat_workforce_intensity <- function(naat, stages = c("cells", "cam", "pcam", "anode", "lithium"), min_cap = 0) {
  x <- naat[naat$stage %in% stages & !is.na(naat$workforce) & !is.na(naat$capacity_model) & naat$capacity_model > min_cap, , drop = FALSE]
  x$jobs_per_unit <- x$workforce / x$capacity_model
  x[order(x$stage, x$jobs_per_unit), c("naat_id", "stage", "chem", "company", "city", "state", "status", "workforce",
                                         "workforce_planned", "capacity_model", "jobs_per_unit", "qc_year")]
}
