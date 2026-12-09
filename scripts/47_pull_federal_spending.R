# Federal spending tracker: pull USAspending account data (docs/federal-spending-tracker-methodology.md).
#
# For each agency in config/federal_spending/agencies.csv and each fiscal year requested, requests the USAspending
# account download for the year to date at period 12 and saves, under <raw>/usaspending/<toptier_code>/FY<year>/:
#   account_balances.csv                File A: budgetary resources by Treasury Account Symbol (TAS), including
#                                       budget_authority_appropriated_amount, obligations and gross outlays
#   object_class_program_activity.csv   File B: obligations and outlays by TAS x program activity x object class x
#                                       Disaster Emergency Fund Code (DEFC; Z and 1 = IIJA, 8 = CHIPS)
# Agencies with `federal_account_ids` set (USAspending internal account ids) are downloaded for those accounts only
# (DoD: Defense Production Act Purchases).
# Existing files are kept unless --refresh is given. Also saves the DEFC reference list and:
#   <raw>/usaspending_defc/defc_<codes>.json   cumulative budgetary resources, obligations and outlays by federal account
#                                              and TAS for DEFC Z+1 (IIJA) and 8 (CHIPS) - File A carries no DEFC
#   <raw>/treasury_te/Tax-Expenditures-<edition>.xlsx   Treasury OTA tax expenditure tables (FY2023 edition onward)
# --skip-accounts skips the File A/B downloads (DEFC and Treasury files only).
#
# Usage:
#   Rscript scripts/47_pull_federal_spending.R [--years 2018:2025] [--agencies 089,068] [--refresh]
# Environment:
#   OPSI_FS_RAW_DIR   raw directory (default data/raw/federal_spending under the repo root)

repo_root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  starts <- c(if (length(fa)) dirname(sub("^--file=", "", fa[1])), getwd())
  for (start in starts) {
    d <- normalizePath(start, winslash = "/", mustWork = FALSE)
    repeat {
      if (dir.exists(file.path(d, "config", "federal_spending"))) return(d)
      if (dirname(d) == d) break
      d <- dirname(d)
    }
  }
  stop("Cannot find the repo root (a folder holding config/federal_spending).")
})
args <- commandArgs(trailingOnly = TRUE)
arg_val <- function(flag, default) { i <- match(flag, args); if (is.na(i) || i == length(args)) default else args[i + 1] }
years <- eval(parse(text = arg_val("--years", "2018:2025")))
refresh <- "--refresh" %in% args
raw_dir <- Sys.getenv("OPSI_FS_RAW_DIR", file.path(repo_root, "data", "raw", "federal_spending"))
agencies <- utils::read.csv(file.path(repo_root, "config", "federal_spending", "agencies.csv"), colClasses = "character")
pick <- arg_val("--agencies", "")
if (nzchar(pick)) agencies <- agencies[agencies$toptier_code %in% strsplit(pick, ",")[[1]], , drop = FALSE]

api <- "https://api.usaspending.gov/api/v2/"
# api.usaspending.gov intermittently drops TLS connections on one IP family ("server closed abruptly"; IPv6 and IPv4
# alternated on 2026-11-28), so each retry rotates the address family: default, IPv4, IPv6.
fetch <- function(url, body = NULL, timeout = 300) {
  r <- NULL
  for (attempt in 1:6) {
    h <- curl::new_handle(timeout = timeout, ipresolve = c(0L, 1L, 2L)[(attempt - 1) %% 3 + 1])
    if (!is.null(body)) {
      curl::handle_setheaders(h, "Content-Type" = "application/json")
      curl::handle_setopt(h, postfields = jsonlite::toJSON(body, auto_unbox = TRUE))
    }
    r <- tryCatch(curl::curl_fetch_memory(url, handle = h), error = function(e) NULL)
    if (!is.null(r) && r$status_code == 200) return(r$content)
    if (attempt %% 3 == 0) Sys.sleep(60 * attempt / 3)
  }
  stop("Request failed: ", url, if (!is.null(r)) paste0(" (HTTP ", r$status_code, ": ", substr(rawToChar(r$content), 1, 200), ")"))
}

download_account_file <- function(agency_id, fy, submission, federal_account_id = NULL) {
  flt <- list(submission_types = I(submission), fy = as.character(fy), period = 12L, agency = as.character(agency_id))
  if (!is.null(federal_account_id)) flt$federal_account <- as.character(federal_account_id)
  req <- jsonlite::fromJSON(rawToChar(fetch(paste0(api, "download/accounts/"), list(
    account_level = "treasury_account", file_format = "csv", filters = flt))))
  for (i in 1:60) {
    st <- jsonlite::fromJSON(rawToChar(fetch(req$status_url)))
    if (st$status %in% c("finished", "failed")) break
    Sys.sleep(30)
  }
  if (st$status != "finished") stop("Download did not finish: ", req$file_name, " (", st$status, ")")
  zf <- tempfile(fileext = ".zip"); writeBin(fetch(req$file_url), zf)
  ex <- tempfile(); utils::unzip(zf, exdir = ex)
  csvs <- list.files(ex, pattern = "\\.csv$", full.names = TRUE, recursive = TRUE)
  rows <- do.call(rbind, lapply(csvs, utils::read.csv, colClasses = "character", check.names = FALSE))
  if (is.null(rows)) rows <- data.frame()
  unlink(c(zf, ex), recursive = TRUE)
  rows
}

dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)
writeBin(fetch(paste0(api, "references/def_codes/")), file.path(raw_dir, "def_codes.json"))
for (a in seq_len(nrow(agencies) * !("--skip-accounts" %in% args))) {
  ag <- agencies[a, ]
  account_ids <- if (nzchar(ag$federal_account_ids)) strsplit(ag$federal_account_ids, ";")[[1]] else NULL
  for (fy in years) {
    out <- file.path(raw_dir, "usaspending", ag$toptier_code, paste0("FY", fy))
    dir.create(out, recursive = TRUE, showWarnings = FALSE)
    for (sub in c("account_balances", "object_class_program_activity")) {
      f <- file.path(out, paste0(sub, ".csv"))
      if (file.exists(f) && !refresh) next
      rows <- tryCatch(if (is.null(account_ids)) download_account_file(ag$download_agency_id, fy, sub) else
        do.call(rbind, lapply(account_ids, function(id) download_account_file(ag$download_agency_id, fy, sub, id))),
        error = function(e) { message(sprintf("FAILED %s FY%d %s: %s", ag$abbreviation, fy, sub, conditionMessage(e))); NULL })
      if (is.null(rows)) next
      utils::write.csv(rows, f, row.names = FALSE)
      Sys.sleep(20)   # one request stream, spaced out: parallel pulls got this IP throttled (2026-11-28)
      message(sprintf("%s FY%d %s: %d rows", ag$abbreviation, fy, sub, nrow(rows)))
    }
  }
}
# DEFC account-level totals (cumulative to the latest period). The endpoint times out when sorted by amount, so sort by
# description and page through.
defc_dir <- file.path(raw_dir, "usaspending_defc"); dir.create(defc_dir, recursive = TRUE, showWarnings = FALSE)
# DEFC 8 is not CHIPS (CHIPS lines carry DEFC Q; the build tags them by account). For IIJA (Z, 1) the federal-account
# query hits the API gateway's 60 s limit (502/504, 2026-11-28), so the agency-level totals are always saved too (defc_<codes>_agency.json) and a failed account query is skipped.
defc_pages <- function(endpoint, codes) {
  pages <- list(); page <- 1
  repeat {
    res <- jsonlite::fromJSON(rawToChar(fetch(paste0(api, endpoint), list(
      filter = list(def_codes = I(codes)), spending_type = "total",
      pagination = list(limit = 25L, page = page, sort = "description", order = "asc")), timeout = 600)), simplifyVector = FALSE)
    pages <- c(pages, res$results)
    if (!isTRUE(res$page_metadata$hasNext)) break
    page <- page + 1
  }
  pages
}
for (codes in list(c("Z", "1"))) {
  tag <- paste(codes, collapse = "")
  for (lvl in c("agency", "federal_account")) {
    f <- file.path(defc_dir, paste0("defc_", tag, if (lvl == "agency") "_agency", ".json"))
    if (file.exists(f) && !refresh) next
    pages <- tryCatch(defc_pages(paste0("disaster/", lvl, "/spending/"), codes), error = function(e) {
      message(sprintf("FAILED DEFC %s %s: %s", tag, lvl, substr(conditionMessage(e), 1, 120))); NULL })
    if (is.null(pages)) next
    writeLines(jsonlite::toJSON(pages, auto_unbox = TRUE, null = "null", digits = NA), f)
    message(sprintf("DEFC %s: %d %s rows", tag, length(pages), lvl))
  }
}

# Treasury OTA tax expenditure workbooks.
te_dir <- file.path(raw_dir, "treasury_te"); dir.create(te_dir, recursive = TRUE, showWarnings = FALSE)
# FY2020-FY2022 editions give FY2018-FY2020 as their first (current-law) year, so the series starts in FY2018. Treasury
# posts the FY2021 edition without the "FY" (Tax-Expenditures-2021.xlsx); it is saved under the FY name scripts/48 reads.
te_src <- c("FY2020" = "FY2020", "FY2021" = "2021", "FY2022" = "FY2022", "FY2023" = "FY2023", "FY2024-update" = "FY2024-update",
            "FY2025" = "FY2025", "FY2026" = "FY2026", "FY2027" = "FY2027")
for (ed in names(te_src)) {
  f <- file.path(te_dir, paste0("Tax-Expenditures-", ed, ".xlsx"))
  if (file.exists(f) && !refresh) next
  writeBin(fetch(paste0("https://home.treasury.gov/system/files/131/Tax-Expenditures-", te_src[[ed]], ".xlsx")), f)
}
message("Raw files in ", raw_dir)
