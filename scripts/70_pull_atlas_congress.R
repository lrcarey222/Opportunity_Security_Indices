# Institutional Atlas: pull congressional source data (docs/institutional_atlas/METHODOLOGY.md, section 6).
#
#   1. GovInfo BILLSTATUS XML (bulk data, no key) for every bill in config/institutional_atlas/bills.csv
#      -> committee referrals and activities, committee reports, milestone actions, public law numbers.
#   2. Congress.gov API committee lists for the baseline Congress (house, senate, joint)
#      -> official committee and subcommittee system codes. Uses CONGRESS_GOV_API_KEY if set,
#         otherwise the public DEMO_KEY (rate-limited: 30 calls/hour).
#
# Raw downloads are cached in data/institutional_atlas/sources/cache/ (git-ignored); re-running skips cached
# files unless --refresh is given. Parsed tables are written to data/institutional_atlas/sources/congress/
# and are versioned.
#
# Usage: Rscript scripts/70_pull_atlas_congress.R [--refresh] [--congress 119]

for (p in c("xml2", "jsonlite", "curl")) if (!requireNamespace(p, quietly = TRUE)) stop("Package '", p, "' is required.")
local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]), winslash = "/")) else "scripts"
  source(file.path(here, "utils", "institutional_atlas_io.R"), local = FALSE)
})
repo_root <- ia_find_root()
ia_source_engine(repo_root)
paths <- ia_paths(repo_root)
args <- commandArgs(trailingOnly = TRUE)
refresh <- "--refresh" %in% args
congress <- if ("--congress" %in% args) args[which(args == "--congress") + 1] else "119"
accessed <- format(Sys.Date())

cache <- file.path(paths$cache, "congress")
dir.create(file.path(cache, "billstatus"), recursive = TRUE, showWarnings = FALSE)
out_dir <- file.path(paths$sources, "congress")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

fetch <- function(url, dest) {
  if (file.exists(dest) && !refresh && file.size(dest) > 0) return(TRUE)
  h <- curl::new_handle(useragent = "opsi-institutional-atlas/0.1 (research)")
  ok <- tryCatch({ curl::curl_download(url, dest, handle = h, quiet = TRUE); TRUE },
                 error = function(e) { message("  failed: ", url, " (", conditionMessage(e), ")"); FALSE })
  if (!ok && file.exists(dest)) unlink(dest)
  ok
}

# ---- 1. BILLSTATUS ----
bills <- ia_read_csv(file.path(paths$config, "bills.csv"))
parsed <- list()
for (i in seq_len(nrow(bills))) {
  b <- bills[i, ]
  url <- sprintf("https://www.govinfo.gov/bulkdata/BILLSTATUS/%s/%s/BILLSTATUS-%s%s%s.xml",
                 b$congress, b$bill_type, b$congress, b$bill_type, b$bill_number)
  dest <- file.path(cache, "billstatus", sprintf("BILLSTATUS-%s%s%s.xml", b$congress, b$bill_type, b$bill_number))
  if (!fetch(url, dest)) next
  doc <- tryCatch(xml2::read_xml(dest), error = function(e) NULL)
  if (is.null(doc)) { message("  unreadable XML: ", dest); next }
  parsed[[b$legislation_id]] <- ia_parse_billstatus(doc, b$legislation_id, url, accessed)
  cat(sprintf("%-12s %s  PL %s\n", b$legislation_id, substr(parsed[[b$legislation_id]]$bill$title, 1, 70),
              parsed[[b$legislation_id]]$bill$public_law))
}
bind <- function(k) do.call(rbind, lapply(parsed, `[[`, k))
bill_status <- bind("bill")
# Flag mismatches between the expected public law in bills.csv and BILLSTATUS (never silently reconciled).
exp_pl <- setNames(bills$expected_public_law, bills$legislation_id)
bill_status$expected_public_law <- unname(exp_pl[bill_status$legislation_id])
bill_status$public_law_check <- ifelse(is.na(bill_status$expected_public_law) | bill_status$expected_public_law == "",
  ifelse(bill_status$public_law == "", "ok_not_enacted", "unexpected_law"),
  ifelse(mapply(function(e, a) grepl(e, a, fixed = TRUE), bill_status$expected_public_law, bill_status$public_law), "ok", "mismatch"))
ia_write_csv(bill_status, file.path(out_dir, "bill_status.csv"))
ia_write_csv(bind("committees"), file.path(out_dir, "bill_committees.csv"))
ia_write_csv(bind("reports"), file.path(out_dir, "bill_reports.csv"))
ia_write_csv(bind("actions"), file.path(out_dir, "bill_actions.csv"))
cat(sprintf("BILLSTATUS: %d of %d bills parsed; public-law check: %s\n", length(parsed), nrow(bills),
            paste(names(table(bill_status$public_law_check)), table(bill_status$public_law_check), collapse = ", ")))

# ---- 2. Committee lists ----
key <- Sys.getenv("CONGRESS_GOV_API_KEY", "DEMO_KEY")
cm <- list()
for (ch in c("house", "senate", "joint")) {
  dest <- file.path(cache, sprintf("committees_%s_%s.json", congress, ch))
  url <- sprintf("https://api.congress.gov/v3/committee/%s/%s?format=json&limit=250&api_key=%s", congress, ch, key)
  if (!fetch(url, dest)) next
  cm[[ch]] <- ia_parse_committee_list(jsonlite::fromJSON(dest, simplifyVector = FALSE), congress, accessed)
}
if (length(cm)) {
  cm_df <- do.call(rbind, cm)
  cm_df$source_url <- sprintf("https://api.congress.gov/v3/committee/%s/%s", congress, tolower(cm_df$chamber))
  ia_write_csv(cm_df[order(cm_df$chamber, cm_df$committee_code), ], file.path(out_dir, "committees_api.csv"))
  cat(sprintf("Committees (%s Congress): %d rows\n", congress, nrow(cm_df)))
}

# ---- 3. legislation_committee crosswalk (bills in legislation.yml) + billstatus source rows ----
leg_ids <- vapply(ia_read_yaml_list(file.path(paths$data, "legislation.yml"), "legislation"), function(r) r[["legislation_id"]], "")
lc <- ia_legislation_committee_rows(bind("committees"), leg_ids, accessed)
if (!is.null(lc)) {
  ia_write_csv(lc, file.path(paths$crosswalks, "legislation_committee.csv"))
  cat(sprintf("legislation_committee.csv: %d rows for %d bills\n", nrow(lc), length(unique(lc$legislation_id))))
}
src <- ia_read_csv(file.path(paths$sources, "sources.csv"))
new <- bill_status[!paste0("billstatus_", bill_status$legislation_id) %in% src$source_id, ]
if (nrow(new)) {
  add <- data.frame(source_id = paste0("billstatus_", new$legislation_id), title = paste0("BILLSTATUS ", new$legislation_id, ": ", new$title),
                    publisher = "GovInfo (U.S. Government Publishing Office)", source_type = "congressional_record", url = new$source_url,
                    date_published = NA, date_accessed = accessed, licence = "public domain", note = NA, stringsAsFactors = FALSE)
  ia_write_csv(rbind(src, add[names(src)]), file.path(paths$sources, "sources.csv"))
  cat(sprintf("sources.csv: %d BILLSTATUS sources added\n", nrow(add)))
}
