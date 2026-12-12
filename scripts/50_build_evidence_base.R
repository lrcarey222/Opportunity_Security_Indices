# NEIS Industrial Policy Evidence Base build (docs/evidence_base/EVIDENCE_BASE_ARCHITECTURE.md).
#
# Reads the study records (data/evidence_base/studies/*.yml), curated cross-study tables (data/evidence_base/curated/)
# and vocabularies (config/evidence_base/), compiles the relational tables, validates them, and writes to
# outputs/evidence_base/:
#   tables/*.csv                 studies, policy_cases, findings, effect_estimates, quality_assessments,
#                                bias_assessments, link tables, curated tables
#   validation_report.csv        every issue (error / warning)
#   evidence_map.csv             instrument x barrier coverage by assessment and evidence class
#   instrument_outcome_synthesis.csv  synthesis categories per instrument x outcome category
#   gap_map.csv                  instrument x barrier cells without empirical evidence
#   claim_summary.csv            NEIS claim registry with evidence counts
#   interaction_matrix.csv       instrument pairs by interaction type
#   pam_export.json              Portfolio Allocation Model export (approved parameters only + data-gap flags)
#   evidence_base.json           everything the explorer needs (scripts/52)
#
# Usage:
#   Rscript scripts/50_build_evidence_base.R [--check] [--files a.yml,b.yml]
#     --check   validate only; print issues; write nothing. Exit status 1 when any error remains.
#     --files   restrict to these study files (paths relative to data/evidence_base/studies/); implies --check
# Environment:
#   OPSI_EB_STUDIES   alternative studies directory (tests)
#   OPSI_EB_OUT       alternative output directory

for (p in c("yaml", "jsonlite")) if (!requireNamespace(p, quietly = TRUE)) stop("Package '", p, "' is required.")
local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]), winslash = "/")) else "scripts"
  source(file.path(here, "utils", "evidence_base_io.R"), local = FALSE)
})
repo_root <- eb_find_root()
eb_source_engine(repo_root)

args <- commandArgs(trailingOnly = TRUE)
check_only <- "--check" %in% args
files_arg <- if ("--files" %in% args) args[which(args == "--files") + 1] else NA_character_
paths <- eb_paths(repo_root)

vocab <- eb_read_vocab(repo_root)
ips <- eb_read_ips_ids(repo_root)
files <- NULL
if (!is.na(files_arg)) {
  files <- file.path(paths$studies, strsplit(files_arg, ",", fixed = TRUE)[[1]])
  check_only <- TRUE
}
st <- eb_read_studies(repo_root, files)
tables <- eb_compile(st$records, st$files)
curated_raw <- if (is.na(files_arg)) eb_read_curated(repo_root) else list()
curated <- lapply(curated_raw, eb_flatten_records)

# Researcher reviews (scripts/60 --import) are applied on top of the AI records; the YAML is never rewritten.
ledger <- if (is.na(files_arg)) eb_read_ledgers(repo_root) else data.frame()
ledger_issues <- if (nrow(ledger)) eb_validate_ledger(ledger, tables, curated, vocab) else NULL
review_log <- data.frame()
if (nrow(ledger) && (is.null(ledger_issues) || !any(ledger_issues$severity == "error"))) {
  applied <- eb_apply_reviews(tables, curated, ledger)
  tables <- applied$tables; curated <- applied$curated; review_log <- applied$log
  cat(sprintf("Applied %d review ledger rows (%d record changes)\n", nrow(ledger), nrow(review_log)))
}

issues <- eb_bind_issues(list(eb_validate_all(tables, vocab, curated, ips$instruments, ips$constraints), ledger_issues))
n_err <- sum(issues$severity == "error"); n_warn <- sum(issues$severity == "warning")
cat(sprintf("Evidence base: %d studies, %d policy cases, %d findings, %d effect estimates\n",
            nrow(tables$studies), nrow(tables$policy_cases), nrow(tables$findings), nrow(tables$effect_estimates)))
cat(sprintf("Validation: %d errors, %d warnings\n", n_err, n_warn))
if (nrow(issues)) {
  show <- issues[order(issues$severity != "error"), ]
  print(utils::head(show, if (check_only) 200 else 40), row.names = FALSE, right = FALSE)
}

if (check_only) quit(status = if (n_err > 0) 1 else 0)
if (n_err > 0) stop("Validation errors: fix them before exporting (run with --check to list them).")

out <- paths$out
for (nm in names(tables)) eb_write_csv(tables[[nm]], file.path(out, "tables", paste0(nm, ".csv")))
for (nm in names(curated)) eb_write_csv(curated[[nm]], file.path(out, "tables", paste0(nm, ".csv")))
eb_write_csv(issues, file.path(out, "validation_report.csv"))
eb_write_csv(review_log, file.path(out, "review_log.csv"))

ips_fit <- eb_read_csv(file.path(paths$ips_config, "fit_instrument_constraint.csv"))
syn <- eb_synthesize(tables, vocab, curated, ips_fit)
eb_write_csv(syn$evidence_map, file.path(out, "evidence_map.csv"))
eb_write_csv(syn$instrument_outcome, file.path(out, "instrument_outcome_synthesis.csv"))
eb_write_csv(syn$gap_map, file.path(out, "gap_map.csv"))
eb_write_csv(syn$claim_summary, file.path(out, "claim_summary.csv"))
eb_write_csv(syn$interaction_matrix, file.path(out, "interaction_matrix.csv"))
eb_write_csv(syn$design_profile, file.path(out, "design_profile.csv"))

pam <- eb_pam_export(curated$parameter_registry, tables, vocab)
eb_write_json(pam, file.path(out, "pam_export.json"))
eb_write_csv(pam$parameters_table, file.path(out, "pam_parameter_status.csv"))

bundle <- eb_explorer_bundle(tables, curated, syn, pam, vocab, issues)
eb_write_json(bundle, file.path(out, "evidence_base.json"))
cat("Wrote outputs to ", out, "\n", sep = "")
