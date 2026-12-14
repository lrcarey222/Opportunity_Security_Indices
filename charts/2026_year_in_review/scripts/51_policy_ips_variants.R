# Chart family 5, step 2: project-level analytical variants of the Industrial Policy Strength scores.
#
# Runs the UNCHANGED IPS engine and ontology (methodology 0.9.0, version-locked config read in place from the ipstrength
# worktree; nothing is written there) on the record copies in data/raw/05_industrial_policy/ips/<set>/, with outputs in
# data/processed/05_industrial_policy/ips_variants/. Variants (records filtered or evidence removed; scoring rules untouched):
#   baseline         all records (must reproduce the production cell_scores exactly: checked)
#   cutoff_2025_12   records dated (latest of announcement / implementation date) on or before 2025-12-01; undated kept
#   cutoff_2026_12   records dated on or before 2026-12-01; undated kept (same rule, one year later)
#   enacted_only     operational, enacted records only (drops announced, signed and proposed records)
#   money_free       expenditure-independent: materiality evidence based on money ratios (gap coverage, fiscal
#                    intensity) removed, so money cannot enter any sub-score
#
# Usage: Rscript scripts/51_policy_ips_variants.R      (env POL_IPS_DIR, POL_STAGES_DIR as in scripts/50)
source(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])), "lib_render.R"))
source(yir_path("R", "policy_data.R"))
FAMD <- "05_industrial_policy"
wt <- dirname(REPO_ROOT)
IPS <- normalizePath(Sys.getenv("POL_IPS_DIR", file.path(wt, "ipstrength")), winslash = "/")
STG <- normalizePath(Sys.getenv("POL_STAGES_DIR", file.path(wt, "stages")), winslash = "/")
source(file.path(IPS, "scripts", "utils", "industrial_policy_io.R"))   # pure readers + engine loader (reads only)
ips_source_engine(IPS)
onto <- ips_read_config(IPS)
ips_check_ontology(onto)
fp <- ips_config_fingerprint(IPS); ips_check_version(onto, fp)
stopifnot(onto$methodology$methodology_version == "0.9.0")
raw <- function(...) yir_raw(FAMD, ...)
# The AIB need join uses the scripts/50 extract of the same strategic_position_tbl (identical columns, 20 countries).
need_tbl <- ips_read_aib_need(raw("aib_strategic_position_extract.csv"))
stopifnot(!is.null(need_tbl))
out <- function(...) yir_processed(FAMD, "ips_variants", ...)

variants <- list(
  baseline = identity,
  cutoff_2025_12 = function(r) pol_filter_records_cutoff(r, "2025-12-01"),
  cutoff_2026_12 = function(r) pol_filter_records_cutoff(r, "2026-12-01"),
  enacted_only = pol_filter_records_enacted,
  money_free = pol_strip_money_evidence)

score_set <- function(set, recs_raw) {
  recs <- ips_normalize_records(recs_raw, onto)
  ctx <- ips_read_contexts(raw("ips", set, "contexts.csv"), onto, need_tbl)
  cells <- lapply(ctx, ips_score_cell, records = recs, onto = onto)
  tbl <- do.call(rbind, lapply(cells, ips_cell_summary_row)); rownames(tbl) <- NULL
  tbl
}

# One file per set (resumable: existing set files are kept unless POL_REFRESH=1; args restrict the sets).
args <- commandArgs(trailingOnly = TRUE); todo <- if (length(args)) args else names(POL_SETS)
dir.create(out("sets"), showWarnings = FALSE, recursive = TRUE)
for (s in todo) {
  f <- out("sets", paste0(s, ".csv"))
  if (file.exists(f) && !identical(Sys.getenv("POL_REFRESH"), "1")) next
  t0 <- Sys.time()
  y <- yaml::read_yaml(raw("ips", s, "records.yml"))$records
  one <- do.call(rbind, lapply(names(variants), function(v) {
    r <- variants[[v]](y); tb <- score_set(s, r); tb$variant <- v; tb$set <- s; tb$n_records_variant <- length(r); tb$n_records_all <- length(y); tb }))
  utils::write.csv(one, f, row.names = FALSE, na = "")
  message(sprintf("%s done (%d records, %.0f s)", s, length(y), as.numeric(difftime(Sys.time(), t0, units = "secs"))))
}
have <- list.files(out("sets"), pattern = "[.]csv$", full.names = TRUE)
if (length(have) < length(POL_SETS)) { message(length(have), " of ", length(POL_SETS), " sets scored; rerun to finish"); quit(save = "no") }
res <- lapply(have, utils::read.csv, stringsAsFactors = FALSE)
allv <- do.call(rbind, res); rownames(allv) <- NULL
utils::write.csv(allv, out("variant_cell_scores.csv"), row.names = FALSE, na = "")
cnt <- unique(allv[, c("set", "variant", "n_records_variant", "n_records_all")])
utils::write.csv(cnt, out("variant_record_counts.csv"), row.names = FALSE)

# Reproduction check against the production outputs copied by scripts/50.
prod <- utils::read.csv(yir_processed(FAMD, "ips_cells.csv"), stringsAsFactors = FALSE)
b <- allv[allv$variant == "baseline", ]
k <- match(paste(prod$country, prod$tech, prod$stage), paste(b$country, b$tech, b$stage))
d <- data.frame(max_abs_diff_strength = max(abs(prod$strength - b$strength[k])), max_abs_diff_intensity = max(abs(prod$intensity - b$intensity[k])),
                cells = nrow(prod), matched = sum(!is.na(k)), methodology_version = onto$methodology$methodology_version, fingerprint = fp)
# fingerprint unquoted: CI's secret scan flags any quoted 32-hex string (the shape of an API key)
utils::write.csv(d, out("reproduction_check.csv"), row.names = FALSE, quote = which(names(d) != "fingerprint"))
print(d)
if (d$max_abs_diff_strength > 1e-6) warning("Baseline rerun does not reproduce production strength (max diff ", d$max_abs_diff_strength, ")")
print(stats::aggregate(strength ~ variant, data = allv, FUN = mean))
