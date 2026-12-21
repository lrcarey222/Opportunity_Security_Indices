# Inputs of the carbon-intensity / implicit-carbon-tariff build (21_build_carbon_tariff.R), into config
# `carbon_tariff.raw_dir` (data/raw/carbon_intensity, not committed), with a manifest (URL, date, bytes, MD5, licence):
#   - OECD Greenhouse Gas Footprints 2025 edition, emissions embodied in production by scope (bulk CSV; OECD data are
#     CC BY 4.0);
#   - OECD TiVA 2025 edition gross output PROD by country x activity (bulk CSV; CC BY 4.0; the ICIO 2025 vintage the GHG
#     footprints are built on: the 2026 TiVA edition revises output and shrinks the rest-of-world residual);
#   - Supply Chain GHG Emission Factors for US Commodities v1.4.0 (Cornerstone / ex-EPA USEEIO, kg CO2e per 2024 $,
#     NAICS-6; Zenodo 17202747, CC BY 4.0);
#   - Census import concordance HS10 -> NAICS (2022, latest published; US government work);
#   - EU CBAM default values, definitive period (Implementing Regulation (EU) 2026/1740 correcting 2025/2621; the
#     Commission's information copy; EU reuse policy, Decision 2011/833/EU);
#   - OECD GHG embodied in US gross imports by exporter, 2019-2022 (SDMX; a check on the totals);
#   - Census 2024 HS10 general imports with quantities for the CBAM headings (international trade API; needs
#     CENSUS_API_KEY, or OPSI_RENVIRON naming the .Renviron that holds it).
# Files already present are kept unless OPSI_CARBON_REFRESH=true.
#
# Usage: Rscript scripts/trade_fence_explainer/20_fetch_carbon_inputs.R

fa <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
repo_root <- normalizePath(file.path(dirname(sub("^--file=", "", fa[1])), "..", ".."), winslash = "/")
cfg <- yaml::read_yaml(Sys.getenv("OPSI_TRADE_FENCE_EXPLAINER", file.path(repo_root, "config", "trade_fence_explainer.yml")))
cc <- cfg$carbon_tariff
raw_dir <- file.path(repo_root, cc$raw_dir)
dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)
refresh <- tolower(Sys.getenv("OPSI_CARBON_REFRESH", "false")) %in% c("1", "true", "yes")

fetch <- function(url, dest) {
  if (file.exists(dest) && !refresh) return(invisible(dest))
  message("Downloading ", basename(dest))
  st <- try(utils::download.file(url, dest, mode = "wb", quiet = TRUE, method = "libcurl",
                                 headers = c("User-Agent" = "Mozilla/5.0 (research data download)")), silent = TRUE)
  if (inherits(st, "try-error") || !file.exists(dest) || file.size(dest) < 1000) {
    # fall back to the system curl (some hosts refuse R's client)
    st <- system2("curl", c("-s", "-L", "-m", "600", "-A", shQuote("Mozilla/5.0"), "-o", shQuote(dest), shQuote(url)))
    if (st != 0 || !file.exists(dest)) stop("Download failed: ", url)
  }
  invisible(dest)
}

files <- data.frame(
  key = c("oecd_scope", "tiva_prod", "epa_sef", "census_concordance", "cbam_default_values", "oecd_trade_ghg_usa"),
  file = c("oecd_ghgfp2025_scope_csv.zip", "oecd_tiva2025_prod.zip", "supply_chain_ghg_factors_v1.4.0.xlsx",
           "census_impconcord22.xlsx", "cbam_default_values_2026_1740.xlsx", "oecd_ghgfp2025_trade_usa_imports.csv"),
  licence = c("OECD terms (CC BY 4.0)", "OECD terms (CC BY 4.0)", "CC BY 4.0", "US government work (public domain)",
              "EU reuse policy (Decision 2011/833/EU, CC BY 4.0 equivalent); information copy, not legally binding",
              "OECD terms (CC BY 4.0)"),
  stringsAsFactors = FALSE)
files$url <- vapply(files$key, function(k) cc$sources[[k]], character(1))
for (i in seq_len(nrow(files))) fetch(files$url[i], file.path(raw_dir, files$file[i]))
for (z in c("oecd_ghgfp2025_scope_csv.zip", "oecd_tiva2025_prod.zip")) {
  utils::unzip(file.path(raw_dir, z), exdir = file.path(raw_dir, sub("\\.zip$", "", z)), overwrite = TRUE)
}

# --- Census 2024 HS10 imports with quantities, CBAM headings -------------------------------------------------------
if (!nzchar(Sys.getenv("CENSUS_API_KEY")) && nzchar(Sys.getenv("OPSI_RENVIRON"))) readRenviron(Sys.getenv("OPSI_RENVIRON"))
key <- Sys.getenv("CENSUS_API_KEY")
qty_file <- file.path(raw_dir, sprintf("census_imports_qty_cbam_%s.csv", gsub("-", "", cc$census_month)))
if (!file.exists(qty_file) || refresh) {
  if (!nzchar(key)) stop("Set CENSUS_API_KEY (or OPSI_RENVIRON to the .Renviron that holds it).")
  base <- "https://api.census.gov/data/timeseries/intltrade/imports/hs"
  rows <- lapply(unlist(cc$cbam_hs4), function(h4) {
    url <- sprintf("%s?get=CTY_CODE,I_COMMODITY,GEN_VAL_YR,GEN_QY1_YR,UNIT_QY1&time=%s&COMM_LVL=HS10&I_COMMODITY=%s*&key=%s",
                   base, cc$census_month, h4, key)
    txt <- NULL
    for (a in 1:4) {
      txt <- tryCatch(paste(readLines(url(url), warn = FALSE), collapse = ""), error = function(e) NULL)
      if (!is.null(txt) && nzchar(txt)) break
      Sys.sleep(2 * a)
    }
    if (is.null(txt) || !nzchar(txt)) { message("No Census reply for ", h4); return(NULL) }
    m <- jsonlite::fromJSON(txt)
    d <- as.data.frame(m[-1, 1:5, drop = FALSE], stringsAsFactors = FALSE)
    names(d) <- c("cty_code", "hs10", "value", "qty", "unit")
    d$value <- as.numeric(d$value); d$qty <- as.numeric(d$qty)
    d
  })
  q <- do.call(rbind, rows)
  utils::write.csv(q, qty_file, row.names = FALSE)
  message(sprintf("Census quantities: %d rows, %d HS10 lines", nrow(q), length(unique(q$hs10))))
}

man <- rbind(files[c("key", "file", "url", "licence")],
             data.frame(key = "census_qty", file = basename(qty_file),
                        url = "https://api.census.gov/data/timeseries/intltrade/imports/hs (GEN_VAL_YR, GEN_QY1_YR, UNIT_QY1; key not stored)",
                        licence = "US government work (public domain)"))
man$bytes <- file.size(file.path(raw_dir, man$file))
man$md5 <- unname(tools::md5sum(file.path(raw_dir, man$file)))
man$retrieved <- format(file.mtime(file.path(raw_dir, man$file)), "%Y-%m-%d")
utils::write.csv(man, file.path(raw_dir, "MANIFEST.csv"), row.names = FALSE)
message("Wrote ", file.path(raw_dir, "MANIFEST.csv"))
