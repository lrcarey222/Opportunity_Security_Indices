# Industrial Policy Strength prototype build (docs/industrial-policy-strength-methodology.md;
# docs/industrial_policy_strength_dev.md).
#
# Reads the ontology (config/industrial_policy/), checks the methodology version lock, scores the illustrative
# records (data/reference/industrial_policy/) in every context cell, and writes:
#   data/processed/industrial_policy/policy_scores.csv      one row per policy x cell
#   data/processed/industrial_policy/subscores.csv          one row per policy x cell x sub-score
#   data/processed/industrial_policy/cell_scores.csv        one row per cell
#   data/processed/industrial_policy/cell_coverage.csv      one row per cell x constraint
#   data/processed/industrial_policy/review_template.csv    the pilot review sheet (expert columns blank)
#   data/processed/industrial_policy/review_queue.csv       open ontology judgements
#   data/processed/industrial_policy/results.rds            everything, as lists
#   dashboard/public/data/policy-strength/policy-strength.json   the prototype bundle (/lab/policy-strength)
#
# Usage:
#   Rscript scripts/44_build_industrial_policy_strength.R [--check]
#     --check   validate the ontology and version lock only; write nothing
# Environment:
#   OPSI_IPS_RECORDS    records YAML (default data/reference/industrial_policy/illustrative_records.yml)
#   OPSI_IPS_CONTEXTS   contexts CSV (default data/reference/industrial_policy/illustrative_contexts.csv)
#   OPSI_IPS_NEED_TABLE strategic_position_tbl.csv from scripts/26 to join AIB strategic need (optional)

# The repo root: the first parent of this script (or of the working directory) holding config/industrial_policy.
# This script needs only yaml and jsonlite, so it does not load the pipeline bootstrap and its package set.
repo_root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  starts <- c(if (length(fa)) dirname(sub("^--file=", "", fa[1])), getwd())
  for (start in starts) {
    d <- normalizePath(start, winslash = "/", mustWork = FALSE)
    repeat {
      if (dir.exists(file.path(d, "config", "industrial_policy"))) return(d)
      if (dirname(d) == d) break
      d <- dirname(d)
    }
  }
  stop("Unable to find the repo root (a parent directory holding config/industrial_policy).")
})
for (p in c("yaml", "jsonlite")) if (!requireNamespace(p, quietly = TRUE)) stop("Package '", p, "' is required.")

args <- commandArgs(trailingOnly = TRUE)
check_only <- "--check" %in% args

source(file.path(repo_root, "scripts", "utils", "industrial_policy_io.R"))
ips_source_engine(repo_root)

onto <- ips_read_config(repo_root)
ips_check_ontology(onto)
fp <- ips_config_fingerprint(repo_root)
ips_check_version(onto, fp)
message(sprintf("Ontology valid; methodology %s, fingerprint %s.", onto$methodology$methodology_version, fp))
if (check_only) quit(save = "no", status = 0)

env_or <- function(var, default) { v <- Sys.getenv(var); if (nzchar(v)) v else default }
rec_path <- env_or("OPSI_IPS_RECORDS", file.path(repo_root, "data", "reference", "industrial_policy", "illustrative_records.yml"))
ctx_path <- env_or("OPSI_IPS_CONTEXTS", file.path(repo_root, "data", "reference", "industrial_policy", "illustrative_contexts.csv"))
need_tbl <- ips_read_aib_need(Sys.getenv("OPSI_IPS_NEED_TABLE"))
if (is.null(need_tbl)) message("No AIB need table (OPSI_IPS_NEED_TABLE): policy gap left blank.")

records <- ips_read_records(rec_path, onto)
contexts <- ips_read_contexts(ctx_path, onto, need_tbl)
unscored <- setdiff(
  unique(unlist(lapply(records, function(r) paste(r$country, r$mappings$tech, r$mappings$stage, sep = " | ")))),
  vapply(contexts, function(x) paste(x$country, x$tech, x$stage, sep = " | "), character(1)))
if (length(unscored)) message("Cells reached by records but without a context (not scored): ", paste(unscored, collapse = "; "))

cells <- lapply(contexts, ips_score_cell, records = records, onto = onto)
names(cells) <- vapply(contexts, function(x) paste(x$country, x$tech, x$stage, sep = "|"), character(1))

all_scores <- unlist(lapply(cells, `[[`, "policy_scores"), recursive = FALSE)
policy_tbl <- do.call(rbind, lapply(all_scores, ips_policy_score_row))
sub_tbl <- do.call(rbind, lapply(all_scores, ips_subscore_rows))
cell_tbl <- do.call(rbind, lapply(cells, ips_cell_summary_row))
cov_tbl <- do.call(rbind, lapply(cells, function(cl) if (is.null(cl$coverage)) NULL else
  cbind(data.frame(country = cl$cell$country, tech = cl$cell$tech, stage = cl$cell$stage, stringsAsFactors = FALSE), cl$coverage)))
queue <- ips_review_queue(onto)
review <- ips_review_template(cells, onto$methodology$methodology_version)

out_dir <- file.path(repo_root, "data", "processed", "industrial_policy")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
wcsv <- function(x, f) utils::write.csv(x, file.path(out_dir, f), row.names = FALSE, na = "")
rownames(policy_tbl) <- rownames(sub_tbl) <- rownames(cell_tbl) <- NULL
wcsv(policy_tbl, "policy_scores.csv"); wcsv(sub_tbl, "subscores.csv"); wcsv(cell_tbl, "cell_scores.csv")
wcsv(cov_tbl, "cell_coverage.csv"); wcsv(review, "review_template.csv"); wcsv(queue, "review_queue.csv")
saveRDS(list(methodology_version = onto$methodology$methodology_version, fingerprint = fp, records = records, cells = cells),
        file.path(out_dir, "results.rds"))

bundle <- ips_dashboard_bundle(onto, records, cells, fp, queue)
dash_dir <- file.path(repo_root, "dashboard", "public", "data", "policy-strength")
dir.create(dash_dir, recursive = TRUE, showWarnings = FALSE)
jsonlite::write_json(bundle, file.path(dash_dir, "policy-strength.json"), auto_unbox = TRUE, null = "null", na = "null",
                     digits = 6, pretty = FALSE)

message(sprintf("Scored %d records in %d cells (%d policy x cell scores). Outputs: %s", length(records), length(cells),
                nrow(policy_tbl), out_dir))
print(cell_tbl[, c("tech", "stage", "maturity", "strength", "strength_lower", "strength_upper", "n_records", "completeness",
                   "confidence", "display_status")], row.names = FALSE, digits = 3)
