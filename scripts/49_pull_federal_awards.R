# Federal spending tracker: pull USAspending prime award summaries (docs/federal-spending-tracker-methodology.md, sec. 2b).
#
# For each row of config/federal_spending/award_pulls.csv, requests the award download (prime awards only) for the
# agency (optionally a sub-agency), award types, action-date window and (optionally) funding federal accounts, and saves the prime award summary file as
# <raw>/usaspending_awards/<pull_id>.csv with the columns the build uses: award ids, recipient, assistance listing,
# description, obligations and outlays, loan face value and subsidy cost, the Treasury and federal accounts and program
# activities funding the award, DEFCs, place of performance and dates.
#
# Run after (or between) scripts/47 runs, never at the same time: parallel request streams get throttled.
#
# Usage:   Rscript scripts/49_pull_federal_awards.R [--pulls loans_doe,grants_epa] [--refresh]
# Environment: OPSI_FS_RAW_DIR (default data/raw/federal_spending)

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
source(file.path(repo_root, "scripts", "utils", "fs_usaspending_io.R"))
args <- commandArgs(trailingOnly = TRUE)
arg_val <- function(flag, default) { i <- match(flag, args); if (is.na(i) || i == length(args)) default else args[i + 1] }
refresh <- "--refresh" %in% args
raw_dir <- Sys.getenv("OPSI_FS_RAW_DIR", file.path(repo_root, "data", "raw", "federal_spending"))
out_dir <- file.path(raw_dir, "usaspending_awards"); dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
pulls <- utils::read.csv(file.path(repo_root, "config", "federal_spending", "award_pulls.csv"), colClasses = "character", na.strings = character(0))
pick <- arg_val("--pulls", "")
if (nzchar(pick)) pulls <- pulls[pulls$pull_id %in% strsplit(pick, ",")[[1]], , drop = FALSE]

keep <- c("award_id_fain", "award_id_uri", "assistance_award_unique_key", "contract_award_unique_key", "award_id_piid", "award_type_code", "award_type",
          "awarding_agency_name", "awarding_sub_agency_name", "funding_agency_name", "funding_sub_agency_name", "recipient_name", "recipient_uei",
          "recipient_state_code", "primary_place_of_performance_state_code", "primary_place_of_performance_county_name", "cfda_number", "cfda_title",
          "assistance_listing_number", "assistance_listing_title", "prime_award_base_transaction_description", "award_description",
          "total_obligated_amount", "total_outlayed_amount", "total_face_value_of_loan", "total_loan_subsidy_cost",
          "original_loan_subsidy_cost", "face_value_of_loan", "disaster_emergency_fund_codes_for_overall_award", "treasury_accounts_funding_this_award",
          "federal_accounts_funding_this_award", "program_activities_funding_this_award", "object_classes_funding_this_award",
          "period_of_performance_start_date", "period_of_performance_current_end_date", "award_base_action_date", "last_modified_date")

keep_pattern <- "cfda|assistance_listing|award_type|place_of_performance|recipient_(name|uei|state|parent)|description|loan|outlay|obligat|disaster|accounts_funding|program_activit|object_class|action_date|period_of_performance|award_id|unique_key"

for (k in seq_len(nrow(pulls))) {
  p <- pulls[k, ]
  f <- file.path(out_dir, paste0(p$pull_id, ".csv"))
  if (file.exists(f) && !refresh) next
  agency <- list(type = "awarding", tier = "toptier", name = p$toptier_agency)
  if (nzchar(p$subtier_agency)) agency <- list(type = "awarding", tier = "subtier", name = p$subtier_agency, toptier_name = p$toptier_agency)
  flt <- list(award_type_codes = I(strsplit(p$award_type_codes, ";")[[1]]), agencies = list(agency),
              time_period = list(list(start_date = p$start_date, end_date = if (nzchar(p$end_date)) p$end_date else format(Sys.Date(), "%Y-%m-%d"))))
  if (nzchar(p$assistance_listings)) flt$program_numbers <- I(strsplit(p$assistance_listings, ";")[[1]])
  # Optional federal accounts ("069-0548;069-2812"): only awards funded from them (tree filter: agency, then account).
  if (!is.null(p$tas_codes) && nzchar(p$tas_codes))
    flt$tas_codes <- list(require = lapply(strsplit(p$tas_codes, ";")[[1]], function(fa) list(substr(fa, 1, 3), fa)))
  res <- tryCatch(fs_download("download/awards/", list(filters = flt, file_format = "csv")),
                  error = function(e) { message("FAILED ", p$pull_id, ": ", conditionMessage(e)); NULL })
  if (is.null(res)) next
  summ <- res$files[grepl("PrimeAwardSummaries", basename(res$files))]
  rows <- fs_rbind_union(lapply(summ, function(x) {
    d <- utils::read.csv(x, colClasses = "character", check.names = FALSE, na.strings = character(0))
    d[, union(intersect(keep, names(d)), grep(keep_pattern, names(d), value = TRUE)), drop = FALSE]
  }))
  # Transactions too for loan pulls (the transactions endpoint): award summaries add up the face value restated on each
  # modification, so the build takes each award's face value from its transactions instead.
  if (grepl("07|08|09", p$award_type_codes)) {
    txres <- tryCatch(fs_download("download/transactions/", list(filters = flt, file_format = "csv")),
                      error = function(e) { message("FAILED transactions ", p$pull_id, ": ", conditionMessage(e)); NULL })
    if (!is.null(txres)) {
      tx <- txres$files[grepl("Assistance", basename(txres$files))]
      tcols <- "unique_key|award_id|action_date|action_type|modification_number|face_value|subsidy_cost|federal_action_obligation|transaction_description|cfda|recipient_name$"
      txr <- fs_rbind_union(lapply(tx, function(x) { d <- utils::read.csv(x, colClasses = "character", check.names = FALSE, na.strings = character(0)); d[, grep(tcols, names(d)), drop = FALSE] }))
      if (!is.null(txr)) utils::write.csv(txr, file.path(out_dir, paste0(p$pull_id, "_transactions.csv")), row.names = FALSE)
      message(sprintf("%s: %d transactions", p$pull_id, if (is.null(txr)) 0L else nrow(txr)))
      unlink(txres$dir, recursive = TRUE)
      Sys.sleep(20)
    }
  }
  unlink(res$dir, recursive = TRUE)
  if (is.null(rows)) rows <- data.frame()
  utils::write.csv(rows, f, row.names = FALSE)
  message(sprintf("%s: %d prime awards (%s)", p$pull_id, nrow(rows), paste(basename(summ), collapse = ", ")))
  Sys.sleep(20)
}
message("Award files in ", out_dir)

# File C (award financial) for account-filtered pulls: each award's obligations from those federal accounts by Treasury
# account and DEFC, with its assistance listing and description. The build splits AWARD_MIX account lines by these
# (award summaries give only each award's total across all the accounts funding it). Assistance awards only.
fc_dir <- file.path(raw_dir, "usaspending_award_financial"); dir.create(fc_dir, recursive = TRUE, showWarnings = FALSE)
agencies <- utils::read.csv(file.path(repo_root, "config", "federal_spending", "agencies.csv"), colClasses = "character")
fc_cols <- c("submission_period", "treasury_account_symbol", "federal_account_symbol", "program_activity_name", "object_class_code",
             "direct_or_reimbursable_funding_source", "disaster_emergency_fund_code", "transaction_obligated_amount",
             "gross_outlay_amount_FYB_to_period_end", "award_unique_key", "award_id_fain", "cfda_number", "cfda_title", "recipient_name",
             "prime_award_base_transaction_description")
last_fy <- as.integer(format(Sys.Date(), "%Y")) + (as.integer(format(Sys.Date(), "%m")) >= 10) - 1   # latest complete fiscal year
for (k in which(nzchar(if (is.null(pulls$tas_codes)) rep("", nrow(pulls)) else pulls$tas_codes))) {
  p <- pulls[k, ]
  f <- file.path(fc_dir, paste0(p$pull_id, ".csv"))
  if (file.exists(f) && !refresh) next
  first_fy <- as.integer(substr(p$start_date, 1, 4)) + (as.integer(substr(p$start_date, 6, 7)) >= 10)
  parts <- list(); failed <- FALSE
  for (fa in strsplit(p$tas_codes, ";")[[1]]) {
    ag_id <- agencies$download_agency_id[agencies$toptier_code == substr(fa, 1, 3)]
    fa_id <- jsonlite::fromJSON(rawToChar(fs_fetch(paste0(fs_api, "federal_accounts/", fa, "/"))))$id
    for (fy in first_fy:last_fy) {
      res <- tryCatch(fs_download("download/accounts/", list(account_level = "treasury_account", file_format = "csv", filters = list(
        submission_types = I("award_financial"), fy = as.character(fy), period = 12L, agency = ag_id, federal_account = as.character(fa_id)))),
        error = function(e) { message(sprintf("FAILED File C %s %s FY%d: %s", p$pull_id, fa, fy, conditionMessage(e))); NULL })
      if (is.null(res)) { failed <- TRUE; next }
      d <- fs_rbind_union(lapply(res$files[grepl("Assistance", basename(res$files))], function(x) {
        d <- utils::read.csv(x, colClasses = "character", check.names = FALSE, na.strings = character(0)); d[, intersect(fc_cols, names(d)), drop = FALSE] }))
      unlink(res$dir, recursive = TRUE)
      if (!is.null(d)) { d$fiscal_year <- fy; parts[[length(parts) + 1]] <- d }
      message(sprintf("%s %s FY%d: %d File C rows", p$pull_id, fa, fy, if (is.null(d)) 0L else nrow(d)))
      Sys.sleep(20)
    }
  }
  fc <- fs_rbind_union(parts)
  if (failed) message("Not saving ", basename(f), ": a year failed; rerun to retry.") else if (!is.null(fc)) utils::write.csv(fc, f, row.names = FALSE)
}
message("Award financial (File C) files in ", fc_dir)
