# BLS total factor productivity for 4-digit NAICS manufacturing industries, from the BLS Public Data API v2 (BLS_KEY),
# and the BEA price index for R&D investment (NIPA Table 5.6.4, BEA API). Inputs of Output L6 (test B3).
# IO script; pure helpers in R/capability_space/cs_spillover_tfp.R.
#
# Usage (from the repo root):  Rscript scripts/capability_space/fetch_bls_tfp_detail.R
#
# Series ids are not guessed: every id is sent with catalog = true and kept only if BLS's own title names total factor
# productivity and the intended NAICS code. Candidate codes are the 4-digit industries already verified for the same
# survey in normalized/bls_ip_via_fred (FRED mirror); the two copies are compared value by value and logged.
# bls.gov bulk files refuse scripted clients and are not used. BEA echoes the key in its response, so it is scrubbed.
# Writes normalized/bls_tfp_detail/: tfp_index, tfp_series, rd_price_index (.csv.gz, git-ignored).

local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]))) else getwd()
  source(file.path(here, "..", "utils", "capability_space_io.R"))
})
root <- cs_find_root(); cfg <- cs_config(root); vintage <- cs_vintage()
source(file.path(root, "R", "capability_space", "cs_spillover_tfp.R"))
SRC <- "bls_tfp_detail"

# ---- 1. BLS total factor productivity --------------------------------------------------------------------------
tf <- cs_path(cfg, "normalized", "bls_ip_via_fred", "industry_titles.csv.gz")
if (!file.exists(tf)) stop("Run scripts/capability_space/fetch_productivity.R ip first (list of published industries).")
cand <- readr::read_csv(tf, col_types = readr::cols(.default = "c"), progress = FALSE)$naics
cand <- sort(unique(cand[grepl("^3[1-3][0-9]{2}$", cand)]))
ids <- cs_tfp_bls_id(cand)
key <- cs_key(cfg, "bls")
this_year <- as.integer(format(Sys.Date(), "%Y"))
batches <- split(ids, ceiling(seq_along(ids) / 50))
parsed <- list()
for (b in seq_along(batches)) for (w in list(c(1987L, 2006L), c(2007L, this_year))) {
  f <- sprintf("tfp_b%d_%d_%d.json", b, w[1], w[2])
  body <- jsonlite::toJSON(list(seriesid = batches[[b]], startyear = as.character(w[1]), endyear = as.character(w[2]),
                                catalog = TRUE, registrationkey = key), auto_unbox = TRUE)
  p <- cs_download(cfg, SRC, "https://api.bls.gov/publicAPI/v2/timeseries/data/", f, vintage = vintage,
                   headers = c(`Content-Type` = "application/json"), body = as.character(body))
  if (is.na(p)) stop("BLS API request failed; see the acquisition log")
  r <- jsonlite::fromJSON(p, simplifyVector = FALSE)
  if (!identical(r$status, "REQUEST_SUCCEEDED")) { unlink(p); stop("BLS API status ", r$status) }
  parsed[[length(parsed) + 1]] <- cs_tfp_parse_api(r)
}
tfp <- do.call(rbind, lapply(parsed, `[[`, "data"))
cat <- unique(do.call(rbind, lapply(parsed, `[[`, "catalog")))
cat$title_ok <- cs_tfp_title_ok(cat$title, cat$naics)
if (any(!cat$title_ok)) cs_log(cfg, SRC, paste("title check failed, dropped:", paste(cat$series_id[!cat$title_ok], collapse = ", ")))
tfp <- tfp[tfp$series_id %in% cat$series_id[cat$title_ok] & !is.na(tfp$value), ]
tfp <- tfp[order(tfp$naics, tfp$year), ]
if (anyDuplicated(tfp[, c("naics", "year")])) stop("duplicate industry x year rows")
none <- setdiff(cand, tfp$naics)
cs_log(cfg, SRC, sprintf("total factor productivity: %d industries, %d-%d, %d values; no series for %s", length(unique(tfp$naics)),
                         min(tfp$year), max(tfp$year), nrow(tfp), if (length(none)) paste(none, collapse = ", ") else "none"))

fred <- cs_read_observations(cfg, "bls_ip_via_fred")
fred <- fred[fred$indicator_id == "bls_ip.tfp", ]
m <- merge(tfp, data.frame(naics = fred$classification_code, year = as.integer(fred$period), fred = fred$value), by = c("naics", "year"))
cs_log(cfg, SRC, sprintf("FRED mirror check: %d common values, %d differ by more than 0.001, largest difference %.3f",
                         nrow(m), sum(abs(m$value - m$fred) > 0.001), max(abs(m$value - m$fred))))
cs_write_normalized(cfg, tfp, SRC, "tfp_index")
cs_write_normalized(cfg, cat, SRC, "tfp_series")

# ---- 2. BEA price index for R&D investment -----------------------------------------------------------------------
bea <- cs_key(cfg, "bea")
url <- paste0("https://apps.bea.gov/api/data?UserID=", bea,
              "&method=GetData&DatasetName=NIPA&TableName=T50604&Frequency=A&Year=ALL&ResultFormat=JSON")
p <- cs_download(cfg, SRC, url, "NIPA_T50604.json", vintage = vintage)
if (is.na(p)) stop("BEA: download failed for T50604; see the acquisition log")
txt <- readChar(p, file.size(p), useBytes = TRUE)
if (grepl(bea, txt, fixed = TRUE)) {
  writeChar(gsub(bea, "<redacted>", txt, fixed = TRUE), p, eos = NULL, useBytes = TRUE)
  cs_manifest_append(dirname(p), p, url, "userid_redacted")
}
j <- jsonlite::fromJSON(p)
dat <- j$BEAAPI$Results$Data
if (is.null(dat)) { unlink(p); stop("BEA API returned no data for T50604") }
price <- cs_tfp_parse_price(if (is.data.frame(dat)) dat else dat[[1]])
cs_log(cfg, SRC, sprintf("T50604 R&D price index: %d lines, %d-%d", length(unique(price$line_number)), min(price$year), max(price$year)))
cs_write_normalized(cfg, price, SRC, "rd_price_index")
message("done")
