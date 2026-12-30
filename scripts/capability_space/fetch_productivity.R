# Industrial Capability Space: productivity workstream acquisition (IO).
#   bls_ip_via_fred   BLS detailed-industry labor productivity, costs and total factor productivity (FRED keyless CSV;
#                     download.bls.gov bulk files are 403 to scripted clients and are not used)
#   nber_ces          NBER-CES Manufacturing Industry Database 1958-2018 (NAICS 2012 and NAICS 1997 files)
#   frb_g17_via_fred  Federal Reserve G.17 industrial production, capacity, utilization; motor vehicle assemblies
#   bls_ces           BLS Current Employment Statistics, national, via BLS Public Data API v2 (BLS_KEY)
# Usage (from the repo root):  Rscript scripts/capability_space/fetch_productivity.R [nber] [ip] [g17] [ces]
# No argument = all four. Raw files are cached per vintage (re-runs reuse them; probe results are cached too).

suppressPackageStartupMessages({ library(readr) })
local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]), winslash = "/")) else getwd()
  source(file.path(here, "..", "utils", "capability_space_io.R"))
})
root <- cs_find_root()
cs_source_engine(root)
cfg <- cs_config(root)
vintage <- cs_vintage()
today <- format(Sys.Date(), "%Y-%m-%d")
args <- commandArgs(trailingOnly = TRUE)
parts <- if (length(args)) args else c("nber", "ip", "g17", "ces", "ppi")

read_chr <- function(p) readr::read_csv(p, col_types = readr::cols(.default = "c"), progress = FALSE)
is_fred_csv <- function(p) !is.na(p) && file.exists(p) && grepl("^observation_date|^DATE", readLines(p, n = 1, warn = FALSE))

# Probe cache: FRED 404s are not files, so remember them to avoid re-asking on re-runs of the same vintage.
probe_file <- function(src) file.path(cs_raw_dir(cfg, src, vintage), "probe_status.csv")
probe_cache <- new.env()
probe_load <- function(src) {
  f <- probe_file(src)
  probe_cache[[src]] <- if (file.exists(f)) read_chr(f) else data.frame(series_id = character(), exists = character())
}
probe_save <- function(src) readr::write_csv(probe_cache[[src]], probe_file(src))
# FRED downloader. R's bundled libcurl (8.3.0, Schannel) gets no bytes back from fred.stlouisfed.org with the
# module user agent (requests stall until timeout; tested 2026-12-15), while the system curl executable with the
# SAME user agent is served normally. So FRED requests go through the system curl (no header/UA changes),
# with the module pause, a short timeout, and the same cache + MANIFEST logging as cs_download.
curl_exe <- Sys.which("curl")
fred_download <- function(src, url, file) {
  if (!nzchar(curl_exe)) return(cs_download(cfg, src, url, file, vintage = vintage))
  dir <- cs_raw_dir(cfg, src, vintage); dest <- file.path(dir, file)
  if (file.exists(dest) && file.size(dest) > 0) return(dest)
  tmp <- paste0(dest, ".part"); code <- "000"
  for (i in 1:2) {
    Sys.sleep(cfg$http$pause_seconds)
    code <- suppressWarnings(system2(curl_exe, c("-s", "-L", "-m", "45", "-A", shQuote(cfg$http$user_agent),
      "-o", shQuote(tmp), "-w", "%{http_code}", shQuote(url)), stdout = TRUE, stderr = FALSE))
    code <- if (length(code)) code[length(code)] else "000"
    if (code %in% c("200", "404", "400")) break
    Sys.sleep(2^i)
  }
  if (code == "200" && file.exists(tmp)) {
    file.rename(tmp, dest); cs_manifest_append(dir, dest, url, 200); return(dest)
  }
  if (file.exists(tmp)) unlink(tmp)
  cs_manifest_append(dir, dest, url, paste("failed: HTTP", code))
  NA_character_
}
fred_csv <- function(src, ids, file) {
  pc <- probe_cache[[src]]
  if (length(ids) == 1 && ids %in% pc$series_id[pc$exists == "FALSE"]) return(NA_character_)
  url <- paste0("https://fred.stlouisfed.org/graph/fredgraph.csv?id=", paste(ids, collapse = ","))
  p <- fred_download(src, url, file)
  ok <- is_fred_csv(p)
  if (!is.na(p) && !ok) unlink(p)
  if (length(ids) == 1) probe_cache[[src]] <- rbind(pc[pc$series_id != ids, ], data.frame(series_id = ids, exists = as.character(ok)))
  if (ok) p else NA_character_
}
fred_page <- function(src, id) {
  p <- fred_download(src, paste0("https://fred.stlouisfed.org/series/", id), paste0("page_", id, ".html"))
  if (is.na(p)) return(c(title = NA_character_, units = NA_character_))
  h <- paste(readLines(p, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  c(title = cs_productivity_fred_title(h), units = cs_productivity_fred_units(h))
}

# Candidate industry list: Census 2017 NAICS 6-digit code file (kept with the BLS productivity raw files).
nber_codes6 <- character()
if ("ip" %in% parts || "g17" %in% parts) {
  pn <- cs_download(cfg, "bls_ip_via_fred", "https://www.census.gov/naics/2017NAICS/6-digit_2017_Codes.xlsx",
                    "census_6-digit_2017_Codes.xlsx", vintage = vintage)
  if (is.na(pn)) stop("Census NAICS 2017 code list download failed")
  nx <- readxl::read_excel(pn, col_types = "text")
  nber_codes6 <- unique(stats::na.omit(sub("\\.0$", "", nx[[1]])))
}

# ---- 1. NBER-CES ----------------------------------------------------------------------------------------
if ("nber" %in% parts) {
  src <- "nber_ces"
  base <- "https://data.nber.org/nberces/nberces5818v1/"
  p12 <- cs_download(cfg, src, paste0(base, "nberces5818v1_n2012.csv"), "nberces5818v1_n2012.csv", vintage = vintage)
  if (is.na(p12)) cs_log(cfg, src, "NBER-CES download failed (data.nber.org unreachable); source not acquired this vintage")
  if (!is.na(p12)) {
    n12 <- read_chr(p12)
    p97 <- cs_download(cfg, src, paste0(base, "nberces5818v1_n1997.csv"), "nberces5818v1_n1997.csv", vintage = vintage)
    for (f in c("nberces5818v1_technical_notes_Mar2021.pdf", "conc_naics97_naics12.csv"))
      cs_download(cfg, src, paste0(base, f), f, vintage = vintage)
    obs <- cs_productivity_nber_obs(n12, "2012", vintage, today, "nberces5818v1_n2012")
    if (!is.na(p97)) obs <- rbind(obs, cs_productivity_nber_obs(read_chr(p97), "1997", vintage, today, "nberces5818v1_n1997"))
    cs_write_normalized(cfg, n12, src, "nberces5818v1_n2012")
    cs_write_observations(cfg, obs, src)
  }
}

# ---- 2. BLS industry productivity via FRED ------------------------------------------------------------------
if ("ip" %in% parts) {
  src <- "bls_ip_via_fred"
  probe_load(src)
  ms <- cs_productivity_ip_measures()
  mod <- vapply(cfg$industries, function(z) z$naics, "")
  cands <- unique(c(cs_productivity_naics_prefixes(nber_codes6, 3), cs_productivity_naics_prefixes(nber_codes6, 4),
                    cs_productivity_naics_prefixes(nber_codes6, 5), mod[grepl("^[0-9]{3,6}$", mod)]))
  cs_log(cfg, src, sprintf("probing %d candidate industries (L00)", length(cands)))
  found <- character(); longs <- list()
  for (i in seq_along(cands)) {
    n <- cands[i]
    id <- cs_productivity_ip_fred_id(n, "L00")
    p <- fred_csv(src, id, paste0(id, ".csv"))
    if (i %% 25 == 0) { probe_save(src); message(sprintf("  %d/%d probed, %d found", i, length(cands), length(found))) }
    if (is.na(p)) next
    found <- c(found, n)
    longs[[length(longs) + 1]] <- cs_productivity_fred_long(read_chr(p))
    for (g in c("labor", "kltfp")) {
      codes <- setdiff(ms$measure_code[ms$group == g], "L00")
      if (g == "kltfp") {   # TFP group exists only for some industries: probe M00 alone first
        pm <- fred_csv(src, cs_productivity_ip_fred_id(n, "M00"), paste0(cs_productivity_ip_fred_id(n, "M00"), ".csv"))
        if (is.na(pm)) next
        longs[[length(longs) + 1]] <- cs_productivity_fred_long(read_chr(pm))
        codes <- setdiff(codes, "M00")
      }
      ids <- cs_productivity_ip_fred_id(n, codes)
      pb <- fred_csv(src, ids, sprintf("ip_%s_%s.csv", n, g))
      if (!is.na(pb)) { longs[[length(longs) + 1]] <- cs_productivity_fred_long(read_chr(pb)); next }
      for (id in ids) {   # batch refused (one id missing): fall back to one request per id
        pi <- fred_csv(src, id, paste0(id, ".csv"))
        if (!is.na(pi)) longs[[length(longs) + 1]] <- cs_productivity_fred_long(read_chr(pi))
      }
    }
  }
  probe_save(src)
  long <- do.call(rbind, longs)
  long <- long[!duplicated(long[, c("series_id", "date")]), ]
  # Titles: one FRED series page per industry (labor productivity), plus every measure for NAICS 3361.
  titles <- do.call(rbind, lapply(found, function(n) {
    t <- fred_page(src, cs_productivity_ip_fred_id(n, "L00"))
    data.frame(naics = n, series_id = cs_productivity_ip_fred_id(n, "L00"), title = t[["title"]], units = t[["units"]],
               industry_label = cs_productivity_ip_industry_label(t[["title"]]), stringsAsFactors = FALSE)
  }))
  mtitles <- do.call(rbind, lapply(ms$measure_code, function(m) {
    t <- fred_page(src, cs_productivity_ip_fred_id("3361", m))
    data.frame(measure_code = m, title = t[["title"]], units = t[["units"]], stringsAsFactors = FALSE)
  }))
  cs_write_normalized(cfg, titles, src, "industry_titles")
  cs_write_normalized(cfg, mtitles, src, "measure_titles_3361")
  ids <- unique(long$series_id)
  naics <- sub("^IPUEN([0-9]+)[A-Z][0-9]{2}0000000$", "\\1", ids)
  mc <- substr(ids, 6 + nchar(naics), 8 + nchar(naics))
  meta <- data.frame(series_id = ids, classification_code = naics, measure_code = mc, stringsAsFactors = FALSE)
  meta <- merge(meta, ms[, c("measure_code", "indicator_id", "unit", "price_basis")], by = "measure_code")
  meta$classification_version <- "2017"
  meta$period_type <- "annual"
  obs <- cs_productivity_fred_obs(long, meta, src, vintage, today)
  cs_write_normalized(cfg, long, src, "fred_long")
  cs_write_observations(cfg, obs, src)
}

# ---- 3. Federal Reserve G.17 via FRED -----------------------------------------------------------------------
if ("g17" %in% parts) {
  src <- "frb_g17_via_fred"
  probe_load(src)
  mod <- vapply(cfg$industries, function(z) z$naics, "")
  codes <- unique(c(cs_productivity_naics_prefixes(nber_codes6, 3), mod[grepl("^[0-9]{4,5}$", mod)],
                    "33611", "33612", "3361T3", "3364T9", "3359", "3351", "3352", "3363", "3362"))
  cand <- cs_productivity_g17_candidates(codes)
  extra <- data.frame(
    series_id = c("IPMAN", "IPGMFN", "MCUMFN", "CUMFNS", "CAPGMFS", "MVAAUTOASS", "MVALTTRCKS", "MVAHMTRCKS",
                  "MVATRUCKSS", "MVAAUTLTTS", "MVATOTASSS", "MVATOTASSN", "DAUPSA", "DAUPNSA"),
    classification_code = c(rep("31-33", 5), "336111", "336112", "336120", "3361", "3361", "3361", "3361", "336111", "336111"),
    measure = c("ip_index_sa", "ip_index_nsa", "capacity_utilization", "capacity_utilization_sic_basis", "capacity_index",
                "assemblies_autos", "assemblies_light_trucks", "assemblies_heavy_medium_trucks", "assemblies_trucks",
                "assemblies_autos_light_trucks", "assemblies_total_sa", "assemblies_total_nsa",
                "domestic_auto_production_sa", "domestic_auto_production_nsa"),
    unit = c("index 2022=100", "index 2022=100", "percent of capacity", "percent of capacity", "index 2022=100",
             rep("million units, annual rate", 7), "thousand units", "thousand units"),
    price_basis = c("index", "index", "ratio", "ratio", "index", rep("quantity", 9)), stringsAsFactors = FALSE)
  extra$indicator_id <- paste0("frb_g17.", extra$measure)
  cand <- rbind(cand, extra)
  cs_log(cfg, src, sprintf("probing %d candidate series", nrow(cand)))
  longs <- list(); keep <- character()
  for (i in seq_len(nrow(cand))) {
    p <- fred_csv(src, cand$series_id[i], paste0(cand$series_id[i], ".csv"))
    if (i %% 25 == 0) probe_save(src)
    if (is.na(p)) next
    keep <- c(keep, cand$series_id[i])
    longs[[length(longs) + 1]] <- cs_productivity_fred_long(read_chr(p))
  }
  probe_save(src)
  long <- do.call(rbind, longs)
  meta <- cand[cand$series_id %in% keep, ]
  # Title + units from the series page for every kept series (records what FRED says each id is).
  tu <- do.call(rbind, lapply(meta$series_id, function(id) { t <- fred_page(src, id); data.frame(series_id = id,
    title = t[["title"]], units = t[["units"]], stringsAsFactors = FALSE) }))
  meta <- merge(meta, tu, by = "series_id")
  meta$classification_code <- cs_productivity_g17_code(meta$classification_code)
  meta$classification_version <- "2017"
  meta$period_type <- vapply(meta$series_id, function(id) cs_productivity_infer_freq(long$date[long$series_id == id]), "")
  meta$quality_note <- paste0("FRED title: ", meta$title, " | units: ", meta$units)
  obs <- cs_productivity_fred_obs(long, meta, src, vintage, today)
  cs_write_normalized(cfg, meta, src, "series_meta")
  cs_write_normalized(cfg, long, src, "fred_long")
  cs_write_observations(cfg, obs, src)
}

# ---- 4. BLS CES (API v2) ------------------------------------------------------------------------------------
if ("ces" %in% parts) {
  src <- "bls_ces"
  key <- cs_key(cfg, "bls")
  inds <- c("30000000", "31336100", "31336111", "31336112", "31336120", "31336200", "31336300", "31336310",
            "31336320", "31336330", "31336340", "31336350", "31336360", "31336370", "31336390", "31335300",
            "31335900", "31335910", "31336400", "31334400", "31334413", "31333500", "31333200")
  dt <- cs_productivity_ces_datatypes()
  sids <- unique(as.vector(outer(inds, dt$datatype, function(a, b) paste0(a, b))))
  sids <- c(paste0("CES", sids), paste0("CEU", sids))
  # Added after the first run; appended so the cached batches above keep their composition.
  extra <- as.vector(outer("31336001", dt$datatype, paste0))   # motor vehicles and parts (NAICS 3361-3363)
  sids <- c(sids, paste0("CES", extra), paste0("CEU", extra))
  batches <- split(sids, ceiling(seq_along(sids) / 50))
  windows <- list(c(1990, 2006), c(2007, as.integer(format(Sys.Date(), "%Y"))))
  calls <- 0; longs <- list()
  for (b in seq_along(batches)) for (w in windows) {
    f <- sprintf("ces_%s_%d_%d.json", substr(digest::digest(paste(batches[[b]], collapse = ","), algo = "md5", serialize = FALSE), 1, 10), w[1], w[2])
    body <- jsonlite::toJSON(list(seriesid = batches[[b]], startyear = as.character(w[1]), endyear = as.character(w[2]),
                                  registrationkey = key), auto_unbox = TRUE)
    cached <- file.exists(file.path(cs_raw_dir(cfg, src, vintage), f))
    p <- cs_download(cfg, src, "https://api.bls.gov/publicAPI/v2/timeseries/data/", f, vintage = vintage,
                     headers = c(`Content-Type` = "application/json"), body = as.character(body))
    if (!cached) calls <- calls + 1
    if (is.na(p)) next
    resp <- jsonlite::fromJSON(p, simplifyVector = FALSE)
    if (!identical(resp$status, "REQUEST_SUCCEEDED")) {
      cs_log(cfg, src, paste("BLS API status", resp$status, "for", f, "- file removed"))
      unlink(p); next
    }
    longs[[length(longs) + 1]] <- cs_productivity_ces_parse(resp)
  }
  cs_log(cfg, src, sprintf("BLS API calls this run: %d", calls))
  long <- do.call(rbind, longs)
  long <- long[!duplicated(long[, c("series_id", "period")]), ]
  cs_log(cfg, src, sprintf("%d of %d requested CES series returned data", length(unique(long$series_id)), length(sids)))
  obs <- cs_productivity_ces_obs(long, vintage, today)
  cs_write_normalized(cfg, long, src, "ces_long")
  cs_write_observations(cfg, obs, src)
}

# ---- 5. BLS producer price indexes via FRED (grid pilot) ----------------------------------------------------
# One fredgraph CSV per candidate id (probe results cached in probe_status.csv), plus the FRED series page of
# every id that exists (title and units: base period and seasonal adjustment differ by series).
if ("ppi" %in% parts) {
  src <- "bls_ppi_via_fred"
  probe_load(src)
  cand <- cs_productivity_ppi_candidates()
  cs_log(cfg, src, sprintf("probing %d candidate PPI series", nrow(cand)))
  longs <- list(); keep <- character()
  for (id in cand$series_id) {
    p <- fred_csv(src, id, paste0(id, ".csv"))
    if (is.na(p)) next
    keep <- c(keep, id)
    longs[[length(longs) + 1]] <- cs_productivity_fred_long(read_chr(p))
  }
  probe_save(src)
  cs_log(cfg, src, sprintf("%d of %d candidate ids exist on FRED; absent: %s", length(keep), nrow(cand),
                           paste(setdiff(cand$series_id, keep), collapse = ", ")))
  long <- do.call(rbind, longs)
  meta <- cs_productivity_ppi_meta(cand[cand$series_id %in% keep, ])
  tu <- do.call(rbind, lapply(meta$series_id, function(id) { t <- fred_page(src, id); data.frame(series_id = id,
    title = t[["title"]], units = t[["units"]], stringsAsFactors = FALSE) }))
  meta <- merge(meta, tu, by = "series_id")
  obs <- cs_productivity_ppi_obs(long, meta, vintage, today)
  cs_write_normalized(cfg, merge(cand, probe_cache[[src]], by = "series_id", all.x = TRUE), src, "probe_candidates")
  cs_write_normalized(cfg, meta, src, "series_meta")
  cs_write_normalized(cfg, long, src, "fred_long")
  cs_write_observations(cfg, obs, src)
}
