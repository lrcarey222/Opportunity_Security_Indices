# Australian subsidy ledger: pull federal grant awards from GrantConnect (docs/aus-subsidy-ledger-methodology.md).
#
# GrantConnect (grants.gov.au) has no API, but its Grant Award List search has a "Download Results" xlsx export (up to
# 50,000 records a search). This script runs one search per GrantConnect category and approval year, so each award
# carries the year the grant was approved (the export itself has publish, start and end dates only), and saves
# <raw>/grantconnect/ga_<category>_<year>.csv plus a combined grantconnect_awards.csv.
#
# The export gives the current value of each award (variations update it in place), which is the amount the ledger
# uses: the latest amendment governs, as in CEEPR RC-2026-10.
#
# Usage:   Rscript scripts/50_pull_aus_subsidies.R [--categories 211,261,321,351] [--years 2018:2025] [--refresh]
# Environment: OPSI_AUS_RAW_DIR (default data/raw/aus_subsidies)

repo_root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  starts <- c(if (length(fa)) dirname(sub("^--file=", "", fa[1])), getwd())
  for (start in starts) {
    d <- normalizePath(start, winslash = "/", mustWork = FALSE)
    repeat {
      if (dir.exists(file.path(d, "config", "aus_subsidies"))) return(d)
      if (dirname(d) == d) break
      d <- dirname(d)
    }
  }
  stop("Cannot find the repo root (a folder holding config/aus_subsidies).")
})
args <- commandArgs(trailingOnly = TRUE)
arg_val <- function(flag, default) { i <- match(flag, args); if (is.na(i) || i == length(args)) default else args[i + 1] }
refresh <- "--refresh" %in% args
raw_dir <- Sys.getenv("OPSI_AUS_RAW_DIR", file.path(repo_root, "data", "raw", "aus_subsidies"))
out_dir <- file.path(raw_dir, "grantconnect"); dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# GrantConnect categories: 211 Environment, Energy and Resources; 261 Industry; 321 Science and Technology;
# 351 Transport and Infrastructure (EV charging, hydrogen refuelling).
categories <- strsplit(arg_val("--categories", "211,261,321,351"), ",")[[1]]
years <- eval(parse(text = arg_val("--years", "2018:2025")))
ua <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/130.0 Safari/537.36"

fetch_xlsx <- function(url, dest, attempts = 4) {
  for (k in seq_len(attempts)) {
    h <- curl::new_handle(useragent = ua, timeout = 600, followlocation = TRUE)
    r <- tryCatch(curl::curl_fetch_disk(url, dest, handle = h), error = function(e) NULL)
    if (!is.null(r) && r$status_code == 200 && grepl("spreadsheetml", r$type %||% "")) return(TRUE)
    Sys.sleep(30 * k)
  }
  FALSE
}
`%||%` <- function(a, b) if (is.null(a)) b else a

read_export <- function(xlsx) {
  raw <- readxl::read_excel(xlsx, col_names = FALSE, col_types = "text", .name_repair = "minimal")
  hdr <- which(raw[[1]] == "GA ID" & raw[[2]] == "Grant Activity")[1]   # the criteria summary above also has a "GA ID" row
  if (is.na(hdr)) return(data.frame())
  d <- raw[-seq_len(hdr), , drop = FALSE]
  names(d) <- make.names(as.character(unlist(raw[hdr, ])), unique = TRUE)
  d <- as.data.frame(d[!is.na(d[[1]]) & nzchar(d[[1]]), , drop = FALSE], stringsAsFactors = FALSE)
  d[, !grepl("^NA", names(d)), drop = FALSE]
}

for (cat_id in categories) for (yr in years) {
  f <- file.path(out_dir, sprintf("ga_%s_%d.csv", cat_id, yr))
  if (file.exists(f) && !refresh) next
  q <- sprintf("Type=Ga&AgencyStatus=-1&Category=%s&DateType=Approval%%20Date&DateStart=01-Jan-%d&DateEnd=31-Dec-%d", cat_id, yr, yr)
  tmp <- tempfile(fileext = ".xlsx")
  if (!fetch_xlsx(paste0("https://www.grants.gov.au/Ga/DownloadResult?", q), tmp)) { message("FAILED ", cat_id, " ", yr); next }
  d <- read_export(tmp); unlink(tmp)
  if (nrow(d) >= 50000) warning("Category ", cat_id, " ", yr, " hit the 50,000-record cap; split the search further.")
  d$category_query <- cat_id; d$approval_year <- yr
  utils::write.csv(d, f, row.names = FALSE)
  message(sprintf("category %s, %d: %d awards", cat_id, yr, nrow(d)))
  Sys.sleep(5)
}

# Exchange rate and deflator for 2024 US dollars, as in CEEPR RC-2026-10: annual USD per AUD (FRED AEXUSAL, Federal
# Reserve H.10 annual average; CEEPR uses IMF annual averages) and the BEA nonresidential fixed investment implicit
# price deflator (FRED A008RD3Q086SBEA, quarterly; the build averages quarters to years and rebases to 2024).
for (s in c("AEXUSAL", "A008RD3Q086SBEA")) {
  f <- file.path(raw_dir, paste0("fred_", s, ".csv"))
  if (file.exists(f) && !refresh) next
  # FRED stalls R's default user agent (2026-11-29); a curl-style agent and a timeout work.
  h <- curl::new_handle(timeout = 60, useragent = "curl/8.0")
  ok <- tryCatch(curl::curl_fetch_disk(paste0("https://fred.stlouisfed.org/graph/fredgraph.csv?id=", s), f, handle = h)$status_code == 200,
                 error = function(e) { message("FAILED FRED ", s, ": ", conditionMessage(e)); FALSE })
  if (ok) message("FRED ", s, " saved")
}

# ARENA projects: the arena.gov.au projects grid reads a WordPress REST endpoint; all_posts=true (the site's own
# parameter) returns all projects in one response. Contact fields are left out.
arena_f <- file.path(raw_dir, "arena_projects.json")
if (!file.exists(arena_f) || refresh) {
  flds <- paste("id,date,modified,slug,status,link,title,state,technology_label,portfolio_name,class_list,acf.gms_number,acf.arena_funding_provided",
                "acf.total_project_value,acf.lead_organisation,acf.project_partners,acf.start_date,acf.end_date,acf.project_closed",
                "acf.primary_location,acf.arena_program_funding", sep = ",")
  h <- curl::new_handle(useragent = ua, timeout = 300)
  ok <- tryCatch(curl::curl_fetch_disk(paste0("https://arena.gov.au/wp-json/wp/v2/projects?all_posts=true&_fields=", flds), arena_f, handle = h)$status_code == 200,
                 error = function(e) { message("FAILED ARENA: ", conditionMessage(e)); FALSE })
  if (ok) message("ARENA projects saved: ", length(jsonlite::fromJSON(arena_f, simplifyVector = FALSE)))
}

parts <- Sys.glob(file.path(out_dir, "ga_*_*.csv"))
all <- do.call(rbind, lapply(parts, function(p) utils::read.csv(p, colClasses = "character", check.names = FALSE, na.strings = character(0))))
all <- all[!duplicated(all$GA.ID), , drop = FALSE]   # an award is filed under one category, but guard anyway
utils::write.csv(all, file.path(raw_dir, "grantconnect_awards.csv"), row.names = FALSE)
message(sprintf("%d awards in %s", nrow(all), file.path(raw_dir, "grantconnect_awards.csv")))

# Award detail pages (programme, GO title, purpose, approval date, latest variation) for (a) awards matching
# config/aus_subsidies/grant_detail_filter.csv and (b) the largest award of every grant opportunity (GO title for the
# rest of its awards). Two requests an award (search by GA ID for the page link, then the page); cached one row an
# award in <raw>/grantconnect_details.csv, so a rerun resumes. --skip-details skips this step.
if (!"--skip-details" %in% args) {
  val <- suppressWarnings(as.numeric(all$Value..AUD.)); val[is.na(val)] <- 0
  flt <- utils::read.csv(file.path(repo_root, "config", "aus_subsidies", "grant_detail_filter.csv"), colClasses = "character")
  txt <- paste(all$Grant.Activity, all$Recipient.Name)
  want <- Reduce(`|`, lapply(seq_len(nrow(flt)), function(k) grepl(flt$regex[k], txt, perl = TRUE, ignore.case = TRUE) & val >= as.numeric(flt$min_value_aud[k])))
  by_go <- tapply(seq_len(nrow(all)), all$GO.ID, function(i) i[which.max(val[i])])
  want[unlist(by_go[names(by_go) != "NA"])] <- TRUE
  det_file <- file.path(raw_dir, "grantconnect_details.csv")
  done <- if (file.exists(det_file)) utils::read.csv(det_file, colClasses = "character")$GA.ID else character(0)
  todo <- setdiff(all$GA.ID[want], done)
  message(sprintf("Award details: %d wanted, %d cached, %d to fetch", sum(want), length(done), length(todo)))
  fields <- c(ga_id_version = "GA ID", approval_date = "Approval Date", variation_date = "Variation Date", varies = "Varies",
              pbs_program = "PBS Program Name", grant_program = "Grant Program", purpose = "Purpose", go_title = "GO Title",
              selection_process = "Selection Process", recipient_abn = "Recipient ABN", delivery_state = "State/Territory")
  get_page <- function(url) {
    for (k in 1:3) {
      r <- tryCatch(curl::curl_fetch_memory(url, handle = curl::new_handle(useragent = ua, timeout = 90, followlocation = TRUE)), error = function(e) NULL)
      if (!is.null(r) && r$status_code == 200) return(rawToChar(r$content))
      Sys.sleep(20 * k)
    }
    NA_character_
  }
  page_text <- function(h) { x <- gsub("<[^>]+>", " ", h); x <- gsub("&nbsp;|&#160;", " ", x); x <- gsub("&amp;", "&", x); x <- gsub("&#39;", "'", x); gsub("[[:space:]]+", " ", x) }
  # Field values are cut at the next label; the build cuts again at any label (R/aus_subsidies/as_engine.R as_clean_field).
  labels <- c(unname(fields), "Agency", "Publish Date", "Grant Activity", "Confidentiality - Contract", "InternalReferenceId", "Grant Recipient Details",
              "Recipient Name", "Grant Recipient Location", "Postcode", "Variation Publish Date", "Category", "Grant Term", "Value \\(AUD\\)", "One-off/Ad hoc")
  field_val <- function(t, lab) {
    m <- regmatches(t, regexpr(paste0(lab, ": (.*?) (", paste(labels, collapse = "|"), "):"), t, perl = TRUE))
    if (!length(m)) return(NA_character_)
    trimws(sub(paste0("^", lab, ": "), "", sub(paste0(" (", paste(labels, collapse = "|"), "):$"), "", m)))
  }
  for (ga in todo) {
    s <- get_page(paste0("https://www.grants.gov.au/Ga/List?AgencySearchType=1&GaId=", ga, "&SearchButton=true"))
    link <- if (is.na(s)) character(0) else regmatches(s, regexpr("/Ga/Show/[0-9a-f-]{36}", s))
    row <- data.frame(GA.ID = ga, uuid = if (length(link)) sub("/Ga/Show/", "", link[1]) else NA_character_, stringsAsFactors = FALSE)
    for (f in names(fields)) row[[f]] <- NA_character_
    if (length(link)) {
      Sys.sleep(1.5)
      p <- get_page(paste0("https://www.grants.gov.au", link[1]))
      if (!is.na(p)) { t <- page_text(p); for (f in names(fields)) row[[f]] <- field_val(t, fields[[f]]) }
    }
    utils::write.table(row, det_file, sep = ",", row.names = FALSE, col.names = !file.exists(det_file), append = file.exists(det_file), qmethod = "double")
    Sys.sleep(1.5)
  }
  message("Award details in ", det_file)
}
