# Industrial Capability Space: compact patent tables (Parquet) for the auto spillover tests
# (docs/capability_space/AUTO_SPILLOVER_TEST_PLAN.md). Data preparation only: no rate, transition or test
# statistic is computed here. Field definitions and SQL builders: R/capability_space/cs_patent_fields.R.
#
# Usage (from the repo root):
#   Rscript scripts/capability_space/build_patent_panels.R [--steps=titles,patent,application,cpc,patents,inventors,firms,citations,checks]
#           [--tmp=<scratch dir>] [--force] [--memory=3GB] [--min-free-gb=10]
#
# Reads the cached raw PatentsView zips (fetch_patents.R --stage=download); downloads nothing. Each step writes
# one file and is skipped when that file exists (--force rebuilds the steps named), so a rerun resumes. One
# member is unzipped at a time to the scratch dir and deleted once its Parquet exists. All joins run in DuckDB
# with a memory limit and on-disk spill; no full table is loaded into R.
#
# Outputs: outputs/capability_space/normalized/uspto_patentsview/panels/ (git-ignored)
#   patents.parquet, inventors.parquet, firms.parquet, citations.parquet, checks_*.csv
# Intermediate tables (raw_*.parquet) stay in --tmp.

args <- commandArgs(trailingOnly = TRUE)
arg <- function(name, default) sub(paste0("^--", name, "="), "", c(grep(paste0("^--", name, "="), args, value = TRUE), paste0("--", name, "=", default))[1])
ALL_STEPS <- c("titles", "patent", "application", "cpc", "patents", "inventors", "firms", "citations", "checks")
steps <- strsplit(arg("steps", paste(ALL_STEPS, collapse = ",")), ",")[[1]]
if (length(bad <- setdiff(steps, ALL_STEPS))) stop("Unknown step: ", paste(bad, collapse = ", "))
force <- "--force" %in% args
min_free <- as.numeric(arg("min-free-gb", "10"))

root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  start <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]), mustWork = FALSE)) else getwd()
  d <- normalizePath(start, winslash = "/", mustWork = FALSE)
  while (dirname(d) != d && !file.exists(file.path(d, "scripts", "utils", "capability_space_io.R"))) d <- dirname(d)
  d
})
source(file.path(root, "scripts", "utils", "capability_space_io.R"))
cfg <- cs_config(cs_find_root(root))
source(file.path(cfg$root, "R", "capability_space", "cs_patent_fields.R"))

SOURCE_ID <- "uspto_patentsview"
raw_dir <- local({
  v <- Sys.getenv("OPSI_CS_VINTAGE", "")
  if (!nzchar(v)) {
    ex <- list.dirs(cs_path(cfg, "raw", SOURCE_ID), full.names = FALSE, recursive = FALSE)
    v <- utils::tail(sort(ex[grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", ex)]), 1)
  }
  if (!length(v)) stop("No cached PatentsView vintage; run fetch_patents.R --stage=download.")
  cs_path(cfg, "raw", SOURCE_ID, v)
})
out_dir <- cs_path(cfg, "normalized", SOURCE_ID, "panels")
tmp <- normalizePath(arg("tmp", file.path(tempdir(), "patent_panels")), winslash = "/", mustWork = FALSE)
for (d in c(out_dir, tmp, file.path(tmp, "duck"))) dir.create(d, recursive = TRUE, showWarnings = FALSE)

t0 <- Sys.time()
say <- function(...) message(sprintf("[build_patent_panels %.1f min] ", as.numeric(difftime(Sys.time(), t0, units = "mins"))), ...)

con <- DBI::dbConnect(duckdb::duckdb())
sql <- function(...) invisible(DBI::dbExecute(con, paste0(...)))
ask <- function(...) DBI::dbGetQuery(con, paste0(...))
q <- function(p) paste0("'", gsub("'", "''", p, fixed = TRUE), "'")
sql("SET memory_limit='", arg("memory", "3GB"), "'")
sql("SET threads=4"); sql("SET preserve_insertion_order=false")
sql("SET temp_directory=", q(file.path(tmp, "duck")))

# --- helpers ------------------------------------------------------------------------------------------------
check_disk <- function(need_gb = 0) {
  # -P keeps one line per filesystem; the available column is in 1024-byte blocks.
  o <- tryCatch(system2("df", c("-Pk", shQuote(tmp)), stdout = TRUE), error = function(e) character())
  if (length(o) < 2) stop("Cannot read free disk space (df not found); run from a shell that has it.")
  free <- as.numeric(strsplit(trimws(sub("^.*?\\s([0-9]+\\s+[0-9]+\\s+[0-9]+\\s+[0-9]+%).*$", "\\1", o[2], perl = TRUE)), "\\s+")[[1]][3]) / 1024^2
  if (is.na(free)) stop("Cannot parse free disk space.")
  if (free - need_gb < min_free) stop(sprintf("Free disk %.1f GB; the step needs %.1f GB and %.0f GB must stay free.", free, need_gb, min_free))
  say(sprintf("free disk %.1f GB (step needs up to about %.1f GB)", free, need_gb))
}

# Extract one raw member, hand its path to fun(), always delete it.
with_member <- function(stem, spill_gb = 0, fun) {
  z <- file.path(raw_dir, paste0(stem, ".tsv.zip"))
  if (!file.exists(z)) stop("Missing raw file ", basename(z))
  member <- paste0(stem, ".tsv")
  check_disk(utils::unzip(z, list = TRUE)$Length[1] / 1024^3 + spill_gb)
  path <- file.path(tmp, member)
  on.exit(unlink(path))
  uz <- Sys.which("unzip")
  if (nzchar(uz)) {
    if (system2(uz, c("-o", "-q", shQuote(z), shQuote(member), "-d", shQuote(tmp))) != 0) stop("unzip failed for ", stem)
  } else utils::unzip(z, files = member, exdir = tmp, overwrite = TRUE)
  fun(path)
}

# All columns as text; a malformed row stops the run rather than being skipped.
tsv <- function(path) paste0("read_csv(", q(path), ", delim='\t', header=true, quote='\"', escape='\"', all_varchar=true, nullstr='')")
pq <- function(path) paste0("read_parquet(", q(path), ")")
copy_to <- function(query, dest) {
  part <- paste0(dest, ".part")
  unlink(part)
  n <- sql("COPY (", query, ") TO ", q(part), " (FORMAT parquet, COMPRESSION zstd, ROW_GROUP_SIZE 500000)")
  if (file.exists(dest)) unlink(dest)
  if (!file.rename(part, dest)) stop("Cannot rename ", basename(part))
  say(sprintf("wrote %s: %s rows, %.0f MB", basename(dest), format(n, big.mark = ","), file.size(dest) / 1024^2))
  invisible(n)
}
todo <- function(step, dest) {
  if (!step %in% steps) return(FALSE)
  if (all(file.exists(dest)) && !force) { say("step ", step, ": exists, skipped"); return(FALSE) }
  say("step ", step); TRUE
}
write_check <- function(df, name) { utils::write.csv(df, file.path(out_dir, name), row.names = FALSE, na = ""); say("wrote ", name) }

raw <- function(x) file.path(tmp, paste0("raw_", x, ".parquet"))
out <- function(x) file.path(out_dir, paste0(x, ".parquet"))
need <- function(...) for (f in c(...)) if (!file.exists(f)) stop("Missing ", basename(f), "; run the earlier step.")
# Integer id of a utility patent; lettered documents and numbers too long to be a patent number become NULL.
UTIL_ID <- function(col) sprintf("CASE WHEN regexp_full_match(%s, '[0-9]+') THEN TRY_CAST(%s AS INTEGER) END", col, col)

# --- 0. CPC titles of every symbol in the plan ------------------------------------------------------------------
if (todo("titles", file.path(out_dir, "checks_cpc_symbols.csv"))) with_member("g_cpc_title", 0, function(p) {
  s <- cs_pf_symbols()
  tt <- ask("SELECT cpc_group, cpc_class_title, cpc_subclass_title, cpc_group_title FROM ", tsv(p), " WHERE cpc_group IS NOT NULL")
  s[c("n_symbols_in_title_table", "title")] <- list(0L, NA_character_)
  for (i in seq_len(nrow(s))) {
    h <- tt[startsWith(tt$cpc_group, s$prefix[i]), ]
    s$n_symbols_in_title_table[i] <- nrow(h)
    h <- h[order(nchar(h$cpc_group), h$cpc_group), ]
    if (nrow(h)) s$title[i] <- trimws(h[[c("cpc_class_title", "cpc_subclass_title", "cpc_group_title")[min(nchar(s$prefix[i]) - 2, 3)]]][1])
  }
  write_check(s, "checks_cpc_symbols.csv")
})

# --- 1. Raw tables, reduced ----------------------------------------------------------------------------------------
if (todo("patent", raw("patent"))) with_member("g_patent", 0.5, function(p) {
  ty <- ask("SELECT patent_type, withdrawn, count(*) AS n FROM ", tsv(p), " GROUP BY ALL ORDER BY n DESC")
  write_check(ty, "checks_patent_types.csv")
  copy_to(paste0("SELECT ", UTIL_ID("patent_id"), " AS patent_id, patent_date AS grant_date, TRY_CAST(num_claims AS INTEGER) AS n_claims FROM ",
                 tsv(p), " WHERE patent_type = 'utility' AND (withdrawn IS NULL OR withdrawn = '0') AND regexp_full_match(patent_id, '[0-9]+')"),
          raw("patent"))
})

if (todo("application", raw("application"))) with_member("g_application", 0.5, function(p) {
  # A patent has one application row; if it ever has more, the earliest plausible filing date is kept.
  copy_to(paste0("SELECT patent_id, coalesce(min(filing_date) FILTER (WHERE filing_date >= '1900'), min(filing_date)) AS filing_date, count(*) AS n_rows FROM (SELECT ",
                 UTIL_ID("patent_id"), " AS patent_id, filing_date FROM ", tsv(p), ") WHERE patent_id IS NOT NULL GROUP BY patent_id"),
          raw("application"))
})

if (todo("cpc", raw("cpc"))) with_member("g_cpc_current", 1, function(p) {
  copy_to(paste0("SELECT ", UTIL_ID("patent_id"), " AS patent_id, CAST(cpc_sequence AS SMALLINT) AS cpc_sequence, cpc_group, cpc_type FROM ",
                 tsv(p), " WHERE regexp_full_match(patent_id, '[0-9]+') AND cpc_group IS NOT NULL"), raw("cpc"))
})

# --- 2. patents --------------------------------------------------------------------------------------------------------
if (todo("patents", out("patents"))) {
  need(raw("patent"), raw("application"), raw("cpc")); check_disk(4)
  copy_to(cs_pf_sql_cpc_by_patent(pq(raw("cpc"))), raw("cpc_by_patent"))
  copy_to(paste0(cs_pf_sql_patents(pq(raw("patent")), pq(raw("application")), pq(raw("cpc_by_patent"))), " ORDER BY patent_id"), out("patents"))
}

# --- 3. inventors --------------------------------------------------------------------------------------------------------
# country is the ISO-2 code of the inventor's disambiguated location on that patent; NULL when the source gives no
# location, and is_us is then NULL too (unknown, not foreign).
location_table <- function() with_member("g_location_disambiguated", 0, function(p)
  sql("CREATE OR REPLACE TABLE loc AS SELECT location_id, min(disambig_country) AS country FROM ", tsv(p), " GROUP BY location_id"))
if (todo("inventors", out("inventors"))) {
  need(out("patents")); location_table()
  if (force || !file.exists(raw("inventor"))) with_member("g_inventor_disambiguated", 3, function(p) {
    copy_to(paste0("SELECT ", UTIL_ID("patent_id"), " AS patent_id, inventor_id, CAST(inventor_sequence AS SMALLINT) AS inventor_sequence, location_id FROM ",
                   tsv(p), " WHERE regexp_full_match(patent_id, '[0-9]+')"), raw("inventor"))
  })
  copy_to(paste0("SELECT i.patent_id, i.inventor_id, i.inventor_sequence, l.country, l.country = 'US' AS is_us FROM ", pq(raw("inventor")),
                 " i SEMI JOIN ", pq(out("patents")), " p USING (patent_id) LEFT JOIN loc l USING (location_id)"), out("inventors"))
}

# --- 4. firms ------------------------------------------------------------------------------------------------------------
if (todo("firms", out("firms"))) {
  need(out("patents"))
  if (force || !file.exists(raw("assignee"))) with_member("g_assignee_disambiguated", 2, function(p) {
    copy_to(paste0("SELECT ", UTIL_ID("patent_id"), " AS patent_id, assignee_id, disambig_assignee_organization AS organization, ",
                   "CAST(assignee_type AS SMALLINT) AS assignee_type FROM ", tsv(p), " WHERE regexp_full_match(patent_id, '[0-9]+')"), raw("assignee"))
  })
  sql("CREATE OR REPLACE VIEW asg AS SELECT a.* FROM ", pq(raw("assignee")), " a SEMI JOIN ", pq(out("patents")), " p USING (patent_id)")
  copy_to(cs_pf_sql_firms("asg"), out("firms"))
}

# --- 5. citations ----------------------------------------------------------------------------------------------------------
# Citing side: patents in the panel. Cited side: any US utility patent number, including grants before 1976 that
# are not in the panel (cited_in_panel = FALSE). Citations of US design, plant, reissue and other lettered
# documents, and numbers above the last patent issued (typing errors in the source), are left out and counted by
# reason in checks_citations_dropped.csv.
if (todo("citations", out("citations"))) {
  need(out("patents"))
  if (force || !file.exists(raw("citation"))) with_member("g_us_patent_citation", 3, function(p) {
    copy_to(paste0("SELECT ", UTIL_ID("patent_id"), " AS citing_id, ", UTIL_ID("citation_patent_id"), " AS cited_id, citation_category, ",
                   "regexp_extract(citation_patent_id, '^[A-Za-z]*') AS cited_prefix FROM ", tsv(p),
                   " WHERE regexp_full_match(patent_id, '[0-9]+')"), raw("citation"))
  })
  check_disk(4)
  last_id <- ask("SELECT max(patent_id) FROM ", pq(out("patents")))[1, 1]
  write_check(ask("SELECT CASE WHEN citing_id NOT IN (SELECT patent_id FROM ", pq(out("patents")), ") THEN 'dropped: citing patent not in the panel' ",
                  "WHEN cited_prefix <> '' THEN 'dropped: lettered document' WHEN cited_id IS NULL OR cited_id > ", last_id,
                  " THEN 'dropped: not a possible patent number' ELSE 'kept' END AS status, ",
                  "CASE WHEN cited_prefix <> '' THEN cited_prefix END AS cited_prefix, count(*) AS n FROM ", pq(raw("citation")), " GROUP BY ALL ORDER BY n DESC"),
              "checks_citations_dropped.csv")
  sql("CREATE OR REPLACE VIEW cit AS SELECT c.* FROM ", pq(raw("citation")), " c SEMI JOIN ", pq(out("patents")),
      " p ON c.citing_id = p.patent_id WHERE c.cited_id <= ", last_id)
  sql("CREATE OR REPLACE VIEW cit1 AS ", cs_pf_sql_citations("cit"))
  copy_to(paste0("SELECT c.*, d.patent_id IS NOT NULL AS cited_in_panel FROM cit1 c LEFT JOIN ", pq(out("patents")),
                 " d ON c.cited_id = d.patent_id"), out("citations"))
}

# --- 6. checks -------------------------------------------------------------------------------------------------------------
if ("checks" %in% steps) {
  need(out("patents"), out("inventors"), out("firms"), out("citations"), raw("cpc")); check_disk(3)
  say("step checks")
  view <- function(name, f) { sql("CREATE OR REPLACE VIEW ", name, " AS SELECT * FROM ", pq(f)); name }
  P <- view("v_pat", out("patents")); I <- view("v_inv", out("inventors")); F <- view("v_firm", out("firms"))
  C <- view("v_cit", out("citations")); X <- view("v_cpc", raw("cpc"))
  per <- "CASE WHEN grant_year < 2001 THEN '1976-2000' WHEN grant_year <= 2005 THEN '2001-2005' WHEN grant_year <= 2010 THEN '2006-2010' WHEN grant_year <= 2015 THEN '2011-2015' WHEN grant_year <= 2020 THEN '2016-2020' WHEN grant_year <= 2025 THEN '2021-2025' ELSE '2026+' END"
  fp <- ask("SELECT field, ", per, " AS period, count(*) AS patents, count(*) FILTER (WHERE any_vehicle) AS patents_with_vehicle_code, ",
            "count(*) FILTER (WHERE NOT any_vehicle) AS patents_without_vehicle_code FROM ", P, " GROUP BY ALL ORDER BY 1, 2")
  write_check(merge(cs_pf_fields()[c("field", "role", "label")], fp, by = "field", all.y = TRUE), "checks_field_by_period.csv")
  write_check(ask("SELECT grant_year, count(*) AS patents, max(grant_date) AS last_grant_date, ",
                  "count(*) FILTER (WHERE cpc_status = 'no_cpc') AS no_cpc, count(*) FILTER (WHERE cpc_status = 'additional_only') AS additional_only, ",
                  "count(*) FILTER (WHERE filing_year IS NULL) AS no_filing_year, count(*) FILTER (WHERE n_claims IS NULL) AS no_claims FROM ", P,
                  " GROUP BY 1 ORDER BY 1"), "checks_patents_by_year.csv")

  # Against the counts written by fetch_patents.R (fractional counts over inventor countries sum to patents).
  old_t <- utils::read.csv(gzfile(cs_path(cfg, "normalized", SOURCE_ID, "counts_total_grant_year.csv.gz")), stringsAsFactors = FALSE)
  old_s <- utils::read.csv(gzfile(cs_path(cfg, "normalized", SOURCE_ID, "counts_subclass_grant_year.csv.gz")), stringsAsFactors = FALSE)
  old_s <- old_s[old_s$code %in% c("B25J", "H01M"), ]
  old <- rbind(old_t[c("code", "year", "frac")], old_s[c("code", "year", "frac")])
  old <- stats::aggregate(frac ~ code + year, old, sum)
  new <- ask("SELECT 'ALL' AS code, grant_year AS year, count(*) AS panel FROM ", P, " GROUP BY 2 UNION ALL ",
             "SELECT substr(cpc_group, 1, 4) AS code, grant_year AS year, count(DISTINCT patent_id) AS panel FROM ", X,
             " JOIN ", P, " USING (patent_id) WHERE starts_with(cpc_group, 'B25J') OR starts_with(cpc_group, 'H01M') GROUP BY 1, 2")
  cmp <- merge(old, new, by = c("code", "year"), all = TRUE)
  names(cmp)[names(cmp) == "frac"] <- "fetch_patents_count"
  cmp$difference <- cmp$panel - cmp$fetch_patents_count
  write_check(cmp, "checks_against_counts.csv")

  one <- function(check, query) data.frame(check = check, value = as.numeric(ask(query)[1, 1]))
  qc <- list(
    one("patents: rows", paste0("SELECT count(*) FROM ", P)),
    one("patents: distinct patent_id", paste0("SELECT count(DISTINCT patent_id) FROM ", P)),
    one("cpc: repeated (patent, sequence) pairs", paste0("SELECT count(*) FROM (SELECT 1 FROM ", X, " GROUP BY patent_id, cpc_sequence HAVING count(*) > 1)")),
    one("application: patents with more than one row", paste0("SELECT count(*) FROM ", pq(raw("application")), " WHERE n_rows > 1")),
    one("patents: primary code not the first listed code", paste0("SELECT count(*) FROM ", P, " p JOIN ", X, " c USING (patent_id) WHERE c.cpc_sequence = 0 AND c.cpc_group <> p.primary_cpc")),
    one("inventors: rows", paste0("SELECT count(*) FROM ", I)),
    one("inventors: distinct inventor_id", paste0("SELECT count(DISTINCT inventor_id) FROM ", I)),
    one("inventors: rows without inventor_id", paste0("SELECT count(*) FROM ", I, " WHERE inventor_id IS NULL")),
    one("inventors: repeated (patent, inventor) pairs", paste0("SELECT count(*) - count(DISTINCT (patent_id, inventor_id)) FROM ", I, " WHERE inventor_id IS NOT NULL")),
    one("inventors: rows without a country", paste0("SELECT count(*) FROM ", I, " WHERE country IS NULL")),
    one("inventors: US rows", paste0("SELECT count(*) FROM ", I, " WHERE is_us")),
    one("inventors: patents with no inventor row", paste0("SELECT count(*) FROM ", P, " p ANTI JOIN ", I, " i USING (patent_id)")),
    one("inventors: ids with more than 500 patents", paste0("SELECT count(*) FROM (SELECT 1 FROM ", I, " WHERE inventor_id IS NOT NULL GROUP BY inventor_id HAVING count(*) > 500)")),
    one("inventors: ids whose patents span more than 45 grant years", paste0("SELECT count(*) FROM (SELECT 1 FROM ", I, " JOIN ", P, " USING (patent_id) WHERE inventor_id IS NOT NULL GROUP BY inventor_id HAVING max(grant_year) - min(grant_year) > 45)")),
    one("firms: rows", paste0("SELECT count(*) FROM ", F)),
    one("firms: distinct assignee_id", paste0("SELECT count(DISTINCT assignee_id) FROM ", F)),
    one("firms: distinct organization names", paste0("SELECT count(DISTINCT organization) FROM ", F)),
    one("firms: names carried by more than one assignee_id", paste0("SELECT count(*) FROM (SELECT 1 FROM ", F, " GROUP BY organization HAVING count(DISTINCT assignee_id) > 1)")),
    one("firms: patents with an organization", paste0("SELECT count(DISTINCT patent_id) FROM ", F)),
    one("firms: patents with several organizations", paste0("SELECT count(DISTINCT patent_id) FROM ", F, " WHERE n_org_assignees > 1")),
    one("firms: sum of weights", paste0("SELECT sum(weight) FROM ", F)),
    one("citations: rows", paste0("SELECT count(*) FROM ", C)),
    one("citations: cited patent in the panel", paste0("SELECT count(*) FROM ", C, " WHERE cited_in_panel")),
    one("citations: cited number in the 1976+ range but not in the panel", paste0("SELECT count(*) FROM ", C, " WHERE NOT cited_in_panel AND cited_id >= (SELECT min(patent_id) FROM ", P, ")")),
    one("citations: cited patent granted after the citing patent", paste0("SELECT count(*) FROM ", C, " c JOIN ", P, " a ON c.citing_id = a.patent_id JOIN ", P, " b ON c.cited_id = b.patent_id WHERE b.grant_date > a.grant_date")),
    one("citations: self-citing rows (same patent)", paste0("SELECT count(*) FROM ", C, " WHERE citing_id = cited_id")))
  # Repeated pairs were merged; counted here in the raw table, in slices of citing patents to bound memory.
  dup <- vapply(c(raw("citation"), out("citations")), function(f) sum(vapply(0:15, function(k) as.numeric(ask(
    "SELECT count(*) - count(DISTINCT cited_id::BIGINT * 100000000 + citing_id) FROM ", pq(f), " WHERE cited_id IS NOT NULL AND citing_id % 16 = ", k)[1, 1]), 0)), 0)
  qc <- c(qc, list(data.frame(check = c("citations: repeated pairs in the source (merged)", "citations: repeated pairs in the panel"), value = unname(dup))))
  write_check(do.call(rbind, qc), "checks_summary.csv")
  write_check(ask("SELECT p.grant_year AS citing_year, c.citation_category, count(*) AS n FROM ", C, " c JOIN ", P, " p ON c.citing_id = p.patent_id GROUP BY ALL ORDER BY 1, 2"),
              "checks_citation_category_by_year.csv")
  write_check(ask("SELECT assignee_type, count(*) AS n FROM ", F, " GROUP BY 1 ORDER BY n DESC"), "checks_assignee_types.csv")
  write_check(ask("SELECT p.grant_year, count(*) AS inventor_rows, count(*) FILTER (WHERE country IS NULL) AS no_country, count(*) FILTER (WHERE is_us) AS us FROM ",
                  I, " i JOIN ", P, " p USING (patent_id) GROUP BY 1 ORDER BY 1"), "checks_inventors_by_year.csv")
}

DBI::dbDisconnect(con, shutdown = TRUE)
say("done")
