# NEIS Industrial Policy Evidence Base: literature discovery (docs/evidence_base/LITERATURE_REVIEW_PROTOCOL.md).
#
# Runs the queries in config/evidence_base/search_protocol.yml against OpenAlex, deduplicates the results against each
# other and against the corpus (data/evidence_base/studies/), applies the rule-based first screen, and writes:
#   data/evidence_base/discovery/search_log.csv   one row per query run (appended; never overwritten)
#   data/evidence_base/discovery/candidates.csv   screened candidates (replaced each run; earlier runs in git history)
#
# Usage: Rscript scripts/51_discover_literature.R [--queries Q01,Q05] [--dry-run]
#   --dry-run  print the URLs only
# Environment: OPSI_EB_SEARCH_DATE (default today) to stamp the log reproducibly.
# OpenAlex asks polite clients to identify themselves; set OPSI_OPENALEX_MAILTO yourself if you want the polite pool.
# The script never sends personal details by default.

for (p in c("yaml", "jsonlite", "curl")) if (!requireNamespace(p, quietly = TRUE)) stop("Package '", p, "' is required.")
local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]), winslash = "/")) else "scripts"
  source(file.path(here, "utils", "evidence_base_io.R"), local = FALSE)
})
repo_root <- eb_find_root()
eb_source_engine(repo_root)
paths <- eb_paths(repo_root)
args <- commandArgs(trailingOnly = TRUE)
dry <- "--dry-run" %in% args
qsel <- if ("--queries" %in% args) strsplit(args[which(args == "--queries") + 1], ",")[[1]] else NULL

protocol <- yaml::read_yaml(file.path(paths$config, "search_protocol.yml"))
search_date <- Sys.getenv("OPSI_EB_SEARCH_DATE", format(Sys.Date()))
mailto <- Sys.getenv("OPSI_OPENALEX_MAILTO", "")
queries <- Filter(function(q) is.null(qsel) || q$id %in% qsel, protocol$queries)

fetch_json <- function(url) {
  h <- curl::new_handle(useragent = "neis-evidence-base/0.1 (research tool)")
  r <- curl::curl_fetch_memory(url, handle = h)
  if (r$status_code != 200) stop("HTTP ", r$status_code, " for ", url)
  jsonlite::fromJSON(rawToChar(r$content), simplifyVector = FALSE)
}

log_rows <- list(); cands <- list()
for (q in queries) {
  url <- eb_openalex_url(q$query, protocol$date_range$from_year, protocol$date_range$to_year, protocol$per_query_results)
  if (nzchar(mailto)) url <- paste0(url, "&mailto=", utils::URLencode(mailto, reserved = TRUE))
  if (dry) { cat(q$id, url, "\n"); next }
  res <- tryCatch(fetch_json(url), error = function(e) { message(q$id, ": ", conditionMessage(e)); NULL })
  parsed <- if (is.null(res)) data.frame() else eb_parse_openalex(res, q$id)
  log_rows[[q$id]] <- data.frame(
    run_date = search_date, query_id = q$id, module = q$module, stance = q$stance, database = "openalex",
    query = q$query, date_range = paste0(protocol$date_range$from_year, "-", protocol$date_range$to_year),
    n_total_hits = if (is.null(res)) NA else res$meta$count, n_retrieved = nrow(parsed),
    protocol_version = protocol$protocol_version, status = if (is.null(res)) "error" else "ok",
    stringsAsFactors = FALSE)
  if (nrow(parsed)) cands[[q$id]] <- parsed
  Sys.sleep(0.2)
}
if (dry) quit(status = 0)

st <- eb_compile(eb_read_studies(repo_root)$records)$studies
cand <- if (length(cands)) do.call(rbind, cands) else data.frame()
if (nrow(cand)) {
  n_raw <- nrow(cand)
  cand <- eb_dedupe_candidates(cand, st)
  cand <- eb_screen_candidates(cand, protocol)
  cand$screen_date <- search_date
  cand$screened_by <- "rule_based_first_screen"
  cat(sprintf("Retrieved %d records, %d after deduplication; %d screened in, %d already in corpus, %d possible versions\n",
              n_raw, nrow(cand), sum(cand$screen_decision == "screened_in"),
              sum(cand$screen_decision == "already_in_corpus"), sum(!is.na(cand$possible_version_of))))
}
log <- do.call(rbind, log_rows)
log_path <- file.path(paths$discovery, "search_log.csv")
if (file.exists(log_path)) log <- rbind(eb_read_csv(log_path), log)
eb_write_csv(log, log_path)
cand$norm_title <- NULL
eb_write_csv(cand, file.path(paths$discovery, "candidates.csv"))
cat("Wrote ", log_path, " and candidates.csv\n", sep = "")
