# Industrial Capability Space: ACS 1-year PUMS industry x occupation matrix (source acs_pums_ind_occ).
# Downloads person records for every manufacturing industry (INDP 1070-3990) and a few comparators,
# employed persons only (ESR 1,2,4,5, filtered by the API), from api.census.gov; aggregates to
# INDP x OCCP x year; downloads the Census industry/occupation code lists and writes ACS->NAICS and
# ACS->SOC concordances. Pure logic lives in R/capability_space/cs_acs_occupations.R.
#
# Run from the repo root:  Rscript scripts/capability_space/fetch_acs_occupations.R
# Env (optional): CS_ACS_YEARS="2019,2023"  CS_ACS_REP_YEARS="2023,2024"  CS_ACS_MAX_CODES=3 (debug)
#                 OPSI_CS_VINTAGE=YYYY-MM-DD to reuse an earlier raw vintage.
# Needs CENSUS_API_KEY. Keys are only ever passed to cs_download (manifest URLs are redacted).

local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]))) else getwd()
  f <- file.path(here, "..", "utils", "capability_space_io.R")
  if (!file.exists(f)) f <- file.path(getwd(), "scripts", "utils", "capability_space_io.R")
  source(f)
})
root <- cs_find_root()
cfg <- cs_config(root)
cs_source_engine(root)
suppressPackageStartupMessages(library(data.table))

SOURCE_ID <- "acs_pums_ind_occ"
env_years <- function(name, default) {
  v <- Sys.getenv(name, "")
  if (nzchar(v)) as.integer(strsplit(v, ",")[[1]]) else default
}
YEARS <- env_years("CS_ACS_YEARS", c(2005L, 2008L, 2010L, 2012L, 2015L, 2017L, 2019L, 2021L, 2023L, 2024L))
REP_YEARS <- env_years("CS_ACS_REP_YEARS", c(2023L, 2024L))
MAX_CODES <- suppressWarnings(as.integer(Sys.getenv("CS_ACS_MAX_CODES", "")))
# Comparators outside manufacturing (kept only where the code exists in that year's code set):
# utilities, motor-vehicle wholesale and dealers, A&E services, computer systems design, scientific R&D,
# automotive repair.
COMPARATORS <- c("0570", "0580", "0590", "0670", "0680", "0690", "4070", "4670", "7290", "7380", "7460", "8770")
MIN_N <- 30L

key <- cs_key(cfg, "census")
vintage <- cs_vintage()
raw_dir <- cs_raw_dir(cfg, SOURCE_ID, vintage)
api <- function(y) sprintf("https://api.census.gov/data/%d/acs/acs1/pums", y)
read_api <- function(p) {
  if (is.na(p) || !file.exists(p) || file.size(p) == 0) return(data.frame())
  cs_acs_occupations_api_frame(jsonlite::fromJSON(p, simplifyVector = TRUE))
}

# 1. Person records by year x INDP --------------------------------------------------------------------
cells_all <- list(); labels_all <- list(); gaps <- list()
for (y in YEARS) {
  v <- cs_acs_occupations_versions(y)
  lab <- list()
  for (var in c("INDP", "OCCP")) {
    p <- cs_download(cfg, SOURCE_ID, sprintf("%s/variables/%s.json", api(y), var), sprintf("vars_%d_%s.json", y, var), vintage)
    if (is.na(p)) stop("Cannot read ", var, " metadata for ", y)
    lab[[var]] <- cs_acs_occupations_code_labels(jsonlite::fromJSON(p), y, var)
  }
  labels_all[[as.character(y)]] <- rbind(lab$INDP, lab$OCCP)
  codes <- cs_acs_occupations_select_indp(lab$INDP, COMPARATORS)
  codes <- codes[order(codes$code), ]
  if (!is.na(MAX_CODES)) codes <- utils::head(codes[codes$code >= "3500", ], MAX_CODES)
  getv <- c("PWGTP", "OCCP", "ESR", "SCHL", "WAGP", "WKHP", "COW", v$adj_var)
  rep_y <- y %in% REP_YEARS
  if (rep_y) getv <- c("SERIALNO", "SPORDER", getv)
  pred <- "&ESR=1&ESR=2&ESR=4&ESR=5"
  cs_log(cfg, SOURCE_ID, sprintf("%d: %d INDP codes, replicate weights %s", y, nrow(codes), if (rep_y) "yes" else "no"))
  micro <- list(); reps <- list()
  for (i in seq_len(nrow(codes))) {
    cd <- codes$api_code[i]
    u <- sprintf("%s?get=%s&INDP=%s%s&key=%s", api(y), paste(getv, collapse = ","), cd, pred, key)
    p <- cs_download(cfg, SOURCE_ID, u, sprintf("pums_%d_indp%s.json", y, codes$code[i]), vintage)
    if (is.na(p)) { gaps[[length(gaps) + 1]] <- data.frame(year = y, indp = codes$code[i], part = "main"); next }
    d <- read_api(p)
    if (!nrow(d)) next
    micro[[cd]] <- cs_acs_occupations_clean(d, y)
    if (rep_y) {
      rr <- list()
      for (h in 1:2) {
        rv <- c("SERIALNO", "SPORDER", paste0("PWGTP", if (h == 1) 1:40 else 41:80))
        u2 <- sprintf("%s?get=%s&INDP=%s%s&key=%s", api(y), paste(rv, collapse = ","), cd, pred, key)
        p2 <- cs_download(cfg, SOURCE_ID, u2, sprintf("pums_%d_indp%s_rep%d.json", y, codes$code[i], h), vintage)
        rr[[h]] <- read_api(p2)
      }
      if (nrow(rr[[1]]) && nrow(rr[[2]])) {
        r <- merge(rr[[1]][, setdiff(names(rr[[1]]), c("INDP", "ESR"))], rr[[2]][, setdiff(names(rr[[2]]), c("INDP", "ESR"))],
                   by = c("SERIALNO", "SPORDER"))
        names(r)[1:2] <- c("serialno", "sporder")
        reps[[cd]] <- r
      } else gaps[[length(gaps) + 1]] <- data.frame(year = y, indp = codes$code[i], part = "replicates")
    }
    if (i %% 20 == 0) cs_log(cfg, SOURCE_ID, sprintf("%d: %d/%d codes", y, i, nrow(codes)))
  }
  m <- data.table::rbindlist(micro, fill = TRUE)
  rp <- if (rep_y && length(reps)) data.table::rbindlist(reps, fill = TRUE) else NULL
  cells <- cs_acs_occupations_aggregate(m, rp, min_n = MIN_N)
  cells$ind_version <- v$ind_version; cells$occ_version <- v$occ_version
  cells_all[[as.character(y)]] <- cells
  cs_log(cfg, SOURCE_ID, sprintf("%d: %d person records, %d cells", y, nrow(m), nrow(cells)))
  rm(micro, reps, m, rp); invisible(gc())
}
cells <- data.table::rbindlist(cells_all, fill = TRUE)
labels <- data.table::rbindlist(labels_all, fill = TRUE)
lab_ind <- labels[variable == "INDP", .(year, indp = code, indp_label = label)]
lab_occ <- labels[variable == "OCCP", .(year, occp = code, occp_label = label)]
cells_out <- merge(merge(cells, lab_ind, by = c("year", "indp"), all.x = TRUE), lab_occ, by = c("year", "occp"), all.x = TRUE)
cs_write_normalized(cfg, as.data.frame(cells_out), SOURCE_ID, "ind_occ_cells")
cs_write_normalized(cfg, as.data.frame(labels), SOURCE_ID, "api_code_labels")
if (length(gaps)) {
  g <- do.call(rbind, gaps); cs_write_normalized(cfg, g, SOURCE_ID, "download_gaps")
  cs_log(cfg, SOURCE_ID, sprintf("%d download gaps (see normalized/download_gaps)", nrow(g)))
}

# 2. Observations ------------------------------------------------------------------------------------
obs <- cs_acs_occupations_observations(as.data.frame(cells), SOURCE_ID, vintage, format(Sys.Date()), MIN_N)
frag <- yaml::read_yaml(file.path(cs_path(cfg, "sources"), paste0(SOURCE_ID, ".yml")))
inds <- do.call(rbind, lapply(frag$indicators, function(x) data.frame(indicator_id = x$indicator_id)))
issues <- rbind(cs_validate_table(obs, "observations", cfg$schema, cfg$vocab), cs_check_observations(obs, inds))
if (nrow(issues)) { print(issues); if (any(issues$severity == "error")) stop("Observation validation failed") }
cs_write_observations(cfg, obs, SOURCE_ID)

# 3. Concordances from the Census code lists ---------------------------------------------------------
base <- "https://www2.census.gov/programs-surveys/demo/guidance/industry-occupation/"
ind_lists <- list(
  list(file = "2002-acs-ind-codes.xls", sheet = 1, ver = "2002", naics = "2002"),
  list(file = "2007-acs-ind-codes.xls", sheet = 1, ver = "2007", naics = "2007"),
  list(file = "2013-ACS-1-yr-2014-SIPP-PUMS-industry-code-list.xlsx", sheet = "2013 Industry PUMS Code List", ver = "2012", naics = "2012"),
  list(file = "2018-ACS-PUMS-and-2018-SIPP-Public-Use-Industry-Code-List.xlsx", sheet = "ACS", ver = "2017", naics = "2017"),
  list(file = "2023-ACS-PUMS-and-2024-SIPP-Public-Use-Industry-Code-List.xlsx", sheet = "ACS", ver = "2022", naics = "2022"))
occ_lists <- list(
  list(file = "2002-census-occupation-codes.xls", sheet = 1, ver = "2002", soc = "2000"),
  list(file = "2010-occ-codes-with-crosswalk-from-2002-2011.xls", sheet = "2010OccCodeList", ver = "2010", soc = "2010"),
  list(file = "2013-acs-1-year-and-2014-sipp-pums-occupation-code-list2.xlsx", sheet = 1, ver = "2012", soc = "2010"),
  list(file = "2018-ACS-PUMS-and-2018-SIPP-Public-Use-Occupation-Code-List.xlsx", sheet = "ACS", ver = "2018", soc = "2018"))
read_sheet <- function(spec) {
  p <- cs_download(cfg, SOURCE_ID, paste0(base, spec$file), spec$file, vintage)
  if (is.na(p)) stop("Cannot download ", spec$file)
  as.matrix(suppressMessages(readxl::read_excel(p, sheet = spec$sheet, col_names = FALSE, col_types = "text")))
}
ind_conc <- do.call(rbind, lapply(ind_lists, function(s)
  cs_acs_occupations_ind_concordance(read_sheet(s), s$ver, s$naics, SOURCE_ID, s$file)))
occ_conc <- do.call(rbind, lapply(occ_lists, function(s)
  cs_acs_occupations_occ_concordance(read_sheet(s), s$ver, s$soc, SOURCE_ID, s$file)))
for (nm in c("ind_conc", "occ_conc")) {
  iss <- cs_validate_table(get(nm), "concordances", cfg$schema, cfg$vocab)
  if (nrow(iss)) { print(iss); stop("Concordance validation failed: ", nm) }
}
cdir <- cs_path(cfg, "concordances"); dir.create(cdir, recursive = TRUE, showWarnings = FALSE)
readr::write_csv(ind_conc, file.path(cdir, "acs_ind_naics.csv"), na = "")
readr::write_csv(occ_conc, file.path(cdir, "acs_occ_soc.csv"), na = "")

# Coverage of the codes actually observed by the concordances (by code-set version).
cov_ind <- unique(cells[occp != "ALL", .(version = ind_version, code = indp)])
cov_ind$in_concordance <- paste(cov_ind$version, cov_ind$code) %in% paste(ind_conc$from_version, ind_conc$from_code)
cov_occ <- unique(cells[occp != "ALL", .(version = occ_version, code = occp)])
cov_occ$in_concordance <- paste(cov_occ$version, cov_occ$code) %in% paste(occ_conc$from_version, occ_conc$from_code)
cov <- rbind(cbind(system = "ACS_IND", cov_ind), cbind(system = "ACS_OCC", cov_occ))
cs_write_normalized(cfg, as.data.frame(cov), SOURCE_ID, "concordance_coverage")
cs_log(cfg, SOURCE_ID, sprintf("concordances: %d IND->NAICS rows, %d OCC->SOC rows; observed codes missing: IND %d/%d, OCC %d/%d",
  nrow(ind_conc), nrow(occ_conc), sum(!cov_ind$in_concordance), nrow(cov_ind), sum(!cov_occ$in_concordance), nrow(cov_occ)))
