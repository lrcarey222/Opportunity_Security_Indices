# Industrial Capability Space: acquire BEA industry accounts (IO script).
#   bea_gdp_by_industry            GDPbyIndustry API dataset, all industries, annual 1997-latest
#   bea_underlying_gdp_by_industry UnderlyingGDPbyIndustry API dataset (underlying + IO detail level)
#   bea_nipa_industry_employment   NIPA Tables 6.2-6.6: D editions (NAICS, 1998+) from the BEA API; A/B/C
#                                  editions (SIC, 1929-2000) from the DBnomics mirror of BEA NIPA (the BEA API
#                                  and flat files no longer serve them)
#   bea_fixed_assets               FixedAssets API dataset, Section 3 tables by industry, 1947-latest
# Usage (from the repo root): Rscript scripts/capability_space/fetch_bea_industry.R
# Key: BEA_KEY (config/capability_space/module.yml). BEA echoes the UserID inside every JSON response, so
# each raw response is scrubbed of the key right after download (recorded in MANIFEST.csv as
# 'userid_redacted'). Raw responses are never printed.

suppressPackageStartupMessages({ library(dplyr) })
root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]))) else getwd()
  d <- normalizePath(here, winslash = "/")
  while (!file.exists(file.path(d, "scripts", "utils", "capability_space_io.R")) && dirname(d) != d) d <- dirname(d)
  d
})
source(file.path(root, "scripts", "utils", "capability_space_io.R"))
cfg <- cs_config(cs_find_root(root))
cs_source_engine(cfg$root)

vintage <- cs_vintage()
extraction_date <- format(Sys.Date(), "%Y-%m-%d")
bea_key <- cs_key(cfg, "bea")
BEA_API <- "https://apps.bea.gov/api/data"
DBN_API <- "https://api.db.nomics.world/v22/series/BEA"
SRC <- c(gdp = "bea_gdp_by_industry", ugdp = "bea_underlying_gdp_by_industry",
         nipa = "bea_nipa_industry_employment", fa = "bea_fixed_assets")

# --- fetch helpers ------------------------------------------------------------------------------------------

bea_get <- function(source_id, params, file) {
  url <- paste0(BEA_API, "?UserID=", bea_key, "&", params, "&ResultFormat=JSON")
  p <- cs_download(cfg, source_id, url, file, vintage = vintage)
  if (is.na(p)) return(NULL)
  txt <- readChar(p, file.size(p), useBytes = TRUE)
  if (grepl(bea_key, txt, fixed = TRUE)) {
    writeChar(gsub(bea_key, "<redacted>", txt, fixed = TRUE), p, eos = NULL, useBytes = TRUE)
    cs_manifest_append(dirname(p), p, url, "userid_redacted")
  }
  j <- tryCatch(jsonlite::fromJSON(p), error = function(e) NULL)
  err <- if (is.null(j)) "unparseable JSON" else j$BEAAPI$Error %||% j$BEAAPI$Results$Error
  if (!is.null(err)) {
    msg <- if (is.character(err)) err else paste(unlist(err), collapse = " | ")
    cs_log(cfg, source_id, paste("BEA API error for", file, "-", substr(cs_redact(msg), 1, 300)))
    unlink(p)   # do not cache an error response
    return(NULL)
  }
  Sys.sleep(1)  # BEA limit: 100 requests and 100 MB per minute
  j$BEAAPI$Results
}
`%||%` <- function(a, b) if (is.null(a)) b else a

results_part <- function(r, part) {
  x <- r[[part]]
  if (is.data.frame(r) || (is.list(x) && !is.data.frame(x) && length(x) == 1 && is.data.frame(x[[1]]))) x <- x[[1]]
  x
}

notes_unit <- function(notes) {
  if (is.null(notes) || !nrow(notes)) return(NA_character_)
  hit <- grep("\\[[^]]+\\]\\s*$", notes$NoteText, value = TRUE)
  if (!length(hit)) return(NA_character_)
  cs_bea_industry_unit_from_note(hit[length(hit)])
}

notes_index_base <- function(notes) {
  if (is.null(notes) || !nrow(notes)) return("2017")
  m <- regmatches(notes$NoteText, regexpr("[0-9]{4}\\s*=\\s*100", notes$NoteText))
  if (length(m)) sub("\\s*=.*", "", m[1]) else "2017"
}

read_indicators <- function(source_id) {
  f <- file.path(cs_path(cfg, "sources"), paste0(source_id, ".yml"))
  if (!file.exists(f)) return(NULL)
  y <- yaml::read_yaml(f)
  dplyr::bind_rows(lapply(y$indicators, function(i) {
    i$capability_dimensions <- cs_collapse(unlist(i$capability_dimensions)); as.data.frame(i, stringsAsFactors = FALSE)
  }))
}

finish <- function(obs, source_id) {
  obs <- cs_make_observations(obs, defaults = list())
  ind <- read_indicators(source_id)
  iss <- rbind(cs_validate_table(obs, "observations", cfg$schema, cfg$vocab),
               cs_check_observations(obs, ind))
  if (nrow(iss)) { cs_log(cfg, source_id, paste("validation:", paste(iss$severity, iss$check, iss$detail, collapse = " || "))) }
  cs_write_observations(cfg, obs, source_id)
  invisible(obs)
}

# --- 1 + 2: GDP by industry and underlying ---------------------------------------------------------------

gdp_cls_version <- c(BEA_GDP = "BEA GDP-by-industry codes, 2017 NAICS basis",
                     BEA_IO = "BEA detail industry codes, 2017 NAICS basis")
specs <- cs_bea_industry_gdp_specs()

run_gdp <- function(dataset, source_id, prefix) {
  sp <- specs[specs$dataset == dataset, ]
  raw <- list(); units <- c()
  for (i in seq_len(nrow(sp))) {
    tid <- sp$table_id[i]
    r <- bea_get(source_id, sprintf("method=GetData&DatasetName=%s&TableID=%s&Frequency=A&Year=ALL&Industry=ALL", dataset, tid),
                 sprintf("%s_table%s.json", dataset, tid))
    if (is.null(r)) next
    raw[[tid]] <- results_part(r, "Data")
    units[tid] <- notes_unit(results_part(r, "Notes"))
  }
  lvl <- sp$table_id[sp$kind == "level" & sp$table_id %in% names(raw)]
  labels <- unlist(lapply(lvl, function(t) { d <- raw[[t]]; nm <- names(d)[tolower(names(d)) == "industrydescription"]
                                            stats::setNames(cs_bea_industry_clean_label(d[[nm]]), d$Industry) }))
  labels <- labels[!duplicated(names(labels))]
  tidy <- bind_rows(lapply(names(raw), function(t) cs_bea_industry_parse_gdp(raw[[t]], sp[sp$table_id == t, ], labels)))
  miss_u <- names(units)[is.na(units)]
  if (length(miss_u)) stop(source_id, ": no unit note for tables ", paste(miss_u, collapse = ", "))
  cs_log(cfg, source_id, sprintf("%d tables, %d tidy rows, years %s-%s", length(raw), nrow(tidy), min(tidy$year), max(tidy$year)))
  obs <- cs_bea_industry_gdp_obs(tidy, prefix, source_id, units, gdp_cls_version, vintage, extraction_date)
  # normalized wide tables: one per classification level
  for (cls in unique(tidy$classification_system)) {
    t <- tidy[tidy$classification_system == cls, ]
    t$industry_label <- ifelse(is.na(t$industry_label), labels[t$industry_code], t$industry_label)
    w <- cs_bea_industry_wide(t, c("industry_code", "year"))
    w <- cbind(industry_label = unname(labels[w$industry_code]), w)
    w <- w[order(w$industry_code, w$year), c("industry_code", "industry_label", setdiff(names(w), c("industry_code", "industry_label")))]
    cs_write_normalized(cfg, w, source_id, paste0(tolower(dataset), "_", tolower(cls), "_wide"))
  }
  cs_write_normalized(cfg, data.frame(table_id = names(units), unit = unname(units)), source_id, "table_units")
  list(obs = finish(obs, source_id), labels = labels)
}

gdp <- run_gdp("GDPbyIndustry", SRC[["gdp"]], "bea_gdpind")
ugdp <- run_gdp("UnderlyingGDPbyIndustry", SRC[["ugdp"]], "bea_ugdp")
gdp_labels <- c(gdp$labels, ugdp$labels[setdiff(names(ugdp$labels), names(gdp$labels))])

# --- 3: NIPA Section 6 industry tables -----------------------------------------------------------------

nsp <- cs_bea_industry_nipa_specs()
nipa_tidy <- list()
for (i in seq_len(nrow(nsp))) {
  s <- nsp[i, ]
  if (s$via == "bea_api") {
    r <- bea_get(SRC[["nipa"]], sprintf("method=GetData&DatasetName=NIPA&TableName=%s&Frequency=A&Year=ALL", s$table_name),
                 paste0("NIPA_", s$table_name, ".json"))
    if (is.null(r)) next
    t <- cs_bea_industry_parse_lines(r$Data, s$table_name, s$measure_id, s$price_basis, unit_override = s$unit_override)
  } else {
    p <- cs_download(cfg, SRC[["nipa"]], sprintf("%s/NIPA-%s?observations=1&limit=1000&format=json", DBN_API, s$table_name),
                     paste0("dbnomics_NIPA-", s$table_name, ".json"), vintage = vintage)
    if (is.na(p)) next
    j <- jsonlite::fromJSON(p)
    docs <- j$series$docs
    if (is.null(docs) || !nrow(docs)) { cs_log(cfg, SRC[["nipa"]], paste("DBnomics: no series for", s$table_name)); next }
    t <- cs_bea_industry_parse_dbnomics(docs, s$table_name, s$measure_id, s$price_basis, unit_override = s$unit_override)
    t$last_revised <- sub(".*LastRevised:\\s*", "", docs$dataset_name[1])
  }
  t$edition <- s$edition; t$classification_system <- s$classification_system; t$classification_version <- s$classification_version
  nipa_tidy[[s$table_name]] <- t
}
nipa_tidy <- bind_rows(nipa_tidy)
nipa_obs <- bind_rows(lapply(split(nipa_tidy, nipa_tidy$edition), function(t) {
  qn <- if (t$edition[1] == "D") NA_character_ else
    paste0("BEA NIPA historical SIC table retrieved via DBnomics mirror (BEA last revised ", t$last_revised[1], ")")
  cs_bea_industry_line_obs(t, "bea_nipa", SRC[["nipa"]], t$classification_system[1], t$classification_version[1],
                           vintage, extraction_date, quality_note = qn)
}))
nipa_obs <- finish(nipa_obs, SRC[["nipa"]])
for (ed in unique(nipa_tidy$edition)) {
  t <- nipa_tidy[nipa_tidy$edition == ed, ]
  t$measure <- sub("_sic.*$", "", t$measure)
  lab <- t[!duplicated(t$line_code), c("line_code", "line_description")]
  w <- cs_bea_industry_wide(t, c("line_code", "year"))
  w <- cbind(edition = ed, classification_version = t$classification_version[1],
             line_description = lab$line_description[match(w$line_code, lab$line_code)], w)
  cs_write_normalized(cfg, w[order(w$line_code, w$year), ], SRC[["nipa"]], paste0("nipa_section6_", ed, "_wide"))
}
cs_log(cfg, SRC[["nipa"]], sprintf("%d tables; editions %s", length(unique(nipa_tidy$table_name)),
                                     paste(unique(nipa_tidy$edition), collapse = ",")))

# --- 4: Fixed Assets ------------------------------------------------------------------------------------

fsp <- cs_bea_industry_fa_specs()
fa_tidy <- list()
for (i in seq_len(nrow(fsp))) {
  s <- fsp[i, ]
  r <- bea_get(SRC[["fa"]], sprintf("method=GetData&DatasetName=FixedAssets&TableName=%s&Year=ALL", s$table_name),
               paste0("FA_", s$table_name, ".json"))
  if (is.null(r)) next
  fa_tidy[[s$table_name]] <- cs_bea_industry_parse_lines(r$Data, s$table_name, s$measure_id, s$price_basis,
                                                         index_base = notes_index_base(r$Notes))
}
fa_tidy <- bind_rows(fa_tidy)
fa_obs <- finish(cs_bea_industry_line_obs(fa_tidy, "bea_fa", SRC[["fa"]], "NAICS", "NAICS 2017 basis (Fixed Assets industry lines)",
                                          vintage, extraction_date), SRC[["fa"]])
lab <- fa_tidy[!duplicated(fa_tidy$line_code), c("line_code", "line_description")]
w <- cs_bea_industry_wide(fa_tidy, c("line_code", "year"))
w <- cbind(line_description = lab$line_description[match(w$line_code, lab$line_code)], w)
cs_write_normalized(cfg, w[order(w$line_code, w$year), ], SRC[["fa"]], "fixed_assets_section3_wide")

# --- label concordance: NIPA (D) and Fixed Assets lines -> GDP-by-industry codes ------------------------------

lines <- bind_rows(
  transform(unique(nipa_tidy[nipa_tidy$edition == "D", c("line_code", "line_description")]), source_id = SRC[["nipa"]]),
  transform(unique(fa_tidy[, c("line_code", "line_description")]), source_id = SRC[["fa"]]))
lines <- lines[!duplicated(lines[, c("source_id", "line_code")]), ]
conc <- cs_bea_industry_line_to_gdp(lines, gdp$labels)
cs_write_normalized(cfg, conc[order(conc$source_id, conc$line_code), ], SRC[["nipa"]], "line_to_gdp_code")
cs_write_normalized(cfg, conc[order(conc$source_id, conc$line_code), ], SRC[["fa"]], "line_to_gdp_code")
cs_log(cfg, "bea_industry", sprintf("line->GDP label concordance: %d of %d lines matched exactly",
                                     sum(!is.na(conc$gdp_code)), nrow(conc)))
message("done")
