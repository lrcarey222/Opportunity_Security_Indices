# Industrial Capability Space: R&D by industry for Output J5 (autos as an R&D anchor). IO script.
#   nsf_berd                NCSES Business Enterprise R&D Survey data tables (xlsx):
#                             - 2024 release nsf27300 Table 58: domestic R&D performed by industry, 2008-2024
#                               (the multi-year table; earlier years as revised in that release);
#                             - for each survey year 2015-2024, the total and R&D employment table and the R&D
#                               per R&D employee table of that year's own release (original vintages; table
#                               numbers in cs_rd_berd_releases()). 2015-2019 releases publish tables only inside
#                               a data-tables zip, which is cached whole and the two tables extracted from it.
#   bea_nipa_rd_investment  BEA NIPA Table 5.6.5 (T50605), R&D block: private fixed investment in R&D by funding
#                           business industry, current dollars, annual 1959-latest, via the BEA API.
# Writes outputs/capability_space/observations/{nsf_berd,bea_nipa_rd_investment}.csv.gz and normalized tidy
# tables (outputs/capability_space/normalized/<source_id>/) that keep published ranges and flags.
#
# Requests: one request per file, generic user agent from module.yml, cached by vintage (OPSI_CS_VINTAGE).
# apps.bea.gov's robots.txt disallows crawlers; this script makes a single API request for one published table
# (no crawling) through cs_download, like the other BEA fetchers. Key: BEA_KEY via cs_key(); BEA echoes the
# UserID inside its JSON response, so the saved raw file is scrubbed of the key right after download.
# Usage (from the repo root): Rscript scripts/capability_space/fetch_rd.R [--only=berd|bea]

local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]))) else getwd()
  source(file.path(here, "..", "utils", "capability_space_io.R"))
})
root <- cs_find_root()
cfg <- cs_config(root)
# Only the helpers this script needs (other workstreams add R/capability_space files concurrently).
for (f in c("cs_schema.R", "cs_rd.R")) source(file.path(root, "R", "capability_space", f))

args <- commandArgs(trailingOnly = TRUE)
only <- sub("^--only=", "", grep("^--only=", args, value = TRUE))
run <- function(part) !length(only) || part %in% only
vintage <- cs_vintage()
extraction_date <- format(Sys.Date(), "%Y-%m-%d")
`%||%` <- function(a, b) if (is.null(a)) b else a

read_indicators <- function(source_id) {
  y <- yaml::read_yaml(file.path(cs_path(cfg, "sources"), paste0(source_id, ".yml")))
  dplyr::bind_rows(lapply(y$indicators, function(i) {
    i$capability_dimensions <- cs_collapse(unlist(i$capability_dimensions)); as.data.frame(i, stringsAsFactors = FALSE)
  }))
}
finish <- function(obs, source_id) {
  iss <- rbind(cs_validate_table(obs, "observations", cfg$schema, cfg$vocab),
               cs_check_observations(obs, read_indicators(source_id)))
  if (nrow(iss)) {
    cs_log(cfg, source_id, paste("validation:", paste(iss$severity, iss$check, iss$detail, collapse = " || ")))
    if (any(iss$severity == "error")) stop(source_id, ": observation validation errors (see the acquisition log)")
  }
  if (any(duplicated(obs$observation_id))) stop(source_id, ": duplicate observation ids")
  cs_write_observations(cfg, obs, source_id)
  cat(sprintf("%s: %d observations; status: %s\n", source_id, nrow(obs),
              paste(names(table(obs$status)), table(obs$status), sep = "=", collapse = ", ")))
  invisible(obs)
}
read_sheet <- function(path) as.data.frame(suppressMessages(
  readxl::read_excel(path, col_names = FALSE, col_types = "text", .name_repair = "minimal")), stringsAsFactors = FALSE)

# --- NCSES BERD -------------------------------------------------------------------------------------------

if (run("berd")) {
  SRC <- "nsf_berd"
  rel <- cs_rd_berd_releases()
  dir <- cs_raw_dir(cfg, SRC, vintage)

  # One BERD table as a local xlsx: from the release's zip (2015-2019) or its own URL (2020+).
  get_table <- function(release, tab) {
    r <- rel[rel$release_id == release, ]
    member <- cs_rd_berd_table_file(release, tab)
    if (nrow(r) == 1 && !is.na(r$zip_name)) {
      z <- cs_download(cfg, SRC, cs_rd_berd_url(release), paste0(release, "_", r$zip_name), vintage = vintage,
                       timeout = 600)
      if (is.na(z)) stop("BERD: download failed for ", release, " data-tables zip")
      dest <- file.path(dir, member)
      if (!file.exists(dest)) {
        inzip <- utils::unzip(z, list = TRUE)$Name
        hit <- inzip[basename(inzip) == member]
        if (length(hit) != 1) stop("BERD: ", member, " not found in ", basename(z))
        utils::unzip(z, files = hit, exdir = dir, junkpaths = TRUE)
        cs_manifest_append(dir, dest, paste0(cs_rd_berd_url(release), "#", hit), "extracted_from_zip")
      }
      return(dest)
    }
    p <- cs_download(cfg, SRC, cs_rd_berd_url(release, tab), member, vintage = vintage)
    if (is.na(p)) stop("BERD: download failed for ", member)
    p
  }
  check_title <- function(raw, pattern, what) {
    m <- cs_rd_sheet_meta(raw)
    if (!grepl(pattern, m$title, ignore.case = TRUE)) stop("BERD ", what, ": unexpected title '", m$title, "'")
    m
  }

  # Multi-year Table 58 (2024 release)
  p58 <- get_table("nsf27300", 58L)
  raw58 <- read_sheet(p58)
  check_title(raw58, "^Domestic R&D paid for by the company and others and performed by the company, by industry and company size: 2008", "Table 58")
  perf <- cs_rd_parse_berd_multiyear(raw58, "nsf27300", 58L)
  cs_log(cfg, SRC, sprintf("Table 58: %d industry rows x %d years", length(unique(perf$naics_code)), length(unique(perf$year))))

  # Employment and R&D-per-R&D-employee tables, one release per survey year
  emp <- list()
  for (i in seq_len(nrow(rel))) {
    r <- rel[i, ]
    re <- read_sheet(get_table(r$release_id, r$emp_table))
    check_title(re, sprintf("total and R&D employment, by industry and company size: %d", r$survey_year),
                paste(r$release_id, "employment table"))
    rc <- read_sheet(get_table(r$release_id, r$cost_table))
    check_title(rc, sprintf("R&D cost per R&D employee, by industry and company size: %d", r$survey_year),
                paste(r$release_id, "cost table"))
    emp[[length(emp) + 1]] <- cs_rd_parse_berd_employment(re, r$survey_year, r$release_id, r$emp_table)
    emp[[length(emp) + 1]] <- cs_rd_parse_berd_cost(rc, r$survey_year, r$release_id, r$cost_table)
  }
  emp <- do.call(rbind, emp)
  tidy <- rbind(perf, emp)

  a <- tidy[tidy$naics_code == CS_RD_AUTOS, ]
  if (!nrow(a)) stop("BERD: no autos row (NAICS cell 3361-63)")
  for (m in unique(a$measure)) {
    x <- a[a$measure == m, ]
    cs_log(cfg, SRC, sprintf("autos %s: %s", m, paste0(x$year, "=", ifelse(is.na(x$value), x$cell, x$value), collapse = ", ")))
  }
  cs_write_normalized(cfg, tidy[order(tidy$measure, tidy$year, tidy$row_order), ], SRC, "berd_tidy")
  inds <- unique(tidy[, c("release_id", "table_id", "year", "row_order", "naics_code", "naics_cell", "industry_label")])
  inds <- inds[!duplicated(inds[, c("release_id", "table_id", "naics_code")]), ]
  cs_write_normalized(cfg, inds[order(inds$release_id, inds$table_id, inds$row_order), ], SRC, "berd_industry_rows")
  finish(cs_rd_berd_observations(tidy, SRC, vintage, extraction_date), SRC)
}

# --- BEA NIPA Table 5.6.5 ------------------------------------------------------------------------------------

if (run("bea")) {
  SRC <- "bea_nipa_rd_investment"
  bea_key <- cs_key(cfg, "bea")
  url <- paste0("https://apps.bea.gov/api/data?UserID=", bea_key,
                "&method=GetData&DatasetName=NIPA&TableName=T50605&Frequency=A&Year=ALL&ResultFormat=JSON")
  p <- cs_download(cfg, SRC, url, "NIPA_T50605.json", vintage = vintage)
  if (is.na(p)) stop("BEA: download failed for T50605; see the acquisition log")
  txt <- readChar(p, file.size(p), useBytes = TRUE)
  if (grepl(bea_key, txt, fixed = TRUE)) {
    writeChar(gsub(bea_key, "<redacted>", txt, fixed = TRUE), p, eos = NULL, useBytes = TRUE)
    cs_manifest_append(dirname(p), p, url, "userid_redacted")
  }
  j <- tryCatch(jsonlite::fromJSON(p), error = function(e) NULL)
  err <- if (is.null(j)) "unparseable JSON" else j$BEAAPI$Error %||% j$BEAAPI$Results$Error
  if (!is.null(err)) {
    unlink(p)  # do not cache an error response
    stop("BEA API error for T50605: ", substr(cs_redact(paste(unlist(err), collapse = " | ")), 1, 300))
  }
  res <- j$BEAAPI$Results
  dat <- if (is.data.frame(res$Data)) res$Data else res$Data[[1]]
  tidy <- cs_rd_parse_bea_t50605(dat)
  mv <- tidy[tidy$role == "motor_vehicles", ]
  cs_log(cfg, SRC, sprintf("T50605 R&D block: %d lines, years %d-%d; motor vehicles line %d, %d = %s",
                           length(unique(tidy$line_number)), min(tidy$year), max(tidy$year), mv$line_number[1],
                           max(mv$year), format(mv$value[which.max(mv$year)], big.mark = ",")))
  cs_write_normalized(cfg, tidy, SRC, "t50605_rd_lines")
  finish(cs_rd_bea_observations(tidy, SRC, vintage, extraction_date), SRC)
}
message("done")
