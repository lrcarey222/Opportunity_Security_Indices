# NEIS Industrial Policy Evidence Base: researcher review workbook (docs/evidence_base/REVIEW_GUIDE.md).
#
# Build:   Rscript scripts/60_evidence_review_pack.R [--tag <label>] [--queue-estimates 40] [--queue-findings 60]
#          Writes outputs/evidence_base/review_pack/evidence_review_pack_<tag>.xlsx (sheets Guide, Estimates, Findings,
#          Claims, Parameters) from the current corpus, with reviewer columns and dropdowns, plus a ranked Queue sheet
#          (the estimates and findings that matter most to NEIS recommendations and the Portfolio Allocation Model), also
#          written to docs/evidence_base/REVIEW_QUEUE.md. Records already reviewed in
#          earlier ledgers show their current (reviewed) state.
# Import:  Rscript scripts/60_evidence_review_pack.R --import <filled.xlsx> [--label <label>]
#          Reads the reviewer columns of a filled workbook, validates them, and writes the review ledger
#          data/evidence_base/reviews/review_<date>_<label>.csv. Then run scripts/50 to apply it. Nothing in the study
#          YAML files is rewritten.
# Needs: yaml, jsonlite, readxl (import); python with openpyxl (build). Set OPSI_PYTHON to choose the interpreter.

for (p in c("yaml", "jsonlite")) if (!requireNamespace(p, quietly = TRUE)) stop("Package '", p, "' is required.")
local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]), winslash = "/")) else "scripts"
  source(file.path(here, "utils", "evidence_base_io.R"), local = FALSE)
})
repo_root <- eb_find_root()
eb_source_engine(repo_root)
paths <- eb_paths(repo_root)
args <- commandArgs(trailingOnly = TRUE)
arg <- function(flag, default = NA_character_) if (flag %in% args) args[which(args == flag) + 1] else default

vocab <- eb_read_vocab(repo_root)
st <- eb_read_studies(repo_root)
tables <- eb_compile(st$records, st$files)
curated <- lapply(eb_read_curated(repo_root), eb_flatten_records)
ledger <- eb_read_ledgers(repo_root)
if (nrow(ledger)) {
  li <- eb_validate_ledger(ledger, tables, curated, vocab)
  if (nrow(li) && any(li$severity == "error")) stop("Existing review ledgers have errors; run scripts/50 --check.")
  applied <- eb_apply_reviews(tables, curated, ledger)
  tables <- applied$tables; curated <- applied$curated
}

import_path <- arg("--import")
if (!is.na(import_path)) {
  if (!requireNamespace("readxl", quietly = TRUE)) stop("Package 'readxl' is required for --import.")
  sheets <- list()
  for (nm in c("Queue", "Estimates", "Findings", "Claims", "Parameters")) {
    if (nm %in% readxl::excel_sheets(import_path)) {
      sheets[[nm]] <- as.data.frame(readxl::read_excel(import_path, sheet = nm, col_types = "text"))
    }
  }
  new <- eb_review_ledger(sheets, source_file = basename(import_path))
  if (!nrow(new)) { cat("No reviewer decisions found in ", import_path, "\n", sep = ""); quit(status = 0) }
  # Excel may store dates as serial numbers.
  serial <- grepl("^[0-9]{5}(\\.0+)?$", new$review_date)
  new$review_date[serial] <- format(as.Date(as.numeric(new$review_date[serial]), origin = "1899-12-30"))
  new$review_date[is.na(new$review_date)] <- format(Sys.Date())
  issues <- eb_validate_ledger(new, tables, curated, vocab)
  if (nrow(issues)) print(issues, row.names = FALSE, right = FALSE)
  if (any(issues$severity == "error")) stop("Fix the workbook and import again; nothing was written.")
  label <- gsub("[^A-Za-z0-9_-]", "_", arg("--label", tools::file_path_sans_ext(basename(import_path))))
  out <- file.path(repo_root, "data", "evidence_base", "reviews", paste0("review_", format(Sys.Date()), "_", label, ".csv"))
  eb_write_csv(new, out)
  dec <- new[new$field == "decision", ]
  cat(sprintf("Wrote %s: %d decisions (%s)\n", out, nrow(dec),
              paste(names(table(dec$value)), table(dec$value), sep = "=", collapse = ", ")))
  cat("Now run scripts/50_build_evidence_base.R to apply it.\n")
  quit(status = 0)
}

tag <- arg("--tag", format(Sys.Date()))
sheets <- eb_review_sheets(tables, curated, vocab)
# Ids cited in the NEIS-facing synthesis documents raise a record's review priority.
cite_docs <- file.path(repo_root, "docs", "evidence_base", c("DESIGN_GUIDANCE.md", "POLICY_IMPLICATIONS_REPORT.md",
                                                             "NEIS_CLAIM_ASSESSMENT.md"))
cited <- unique(unlist(lapply(cite_docs[file.exists(cite_docs)], function(f) {
  regmatches(readLines(f, warn = FALSE, encoding = "UTF-8"),
             gregexpr("[a-z][a-z]+[0-9]{4}[a-z0-9]+-[fe][0-9]+", readLines(f, warn = FALSE, encoding = "UTF-8")))
}), use.names = FALSE))
queue <- eb_review_queue(tables, curated, vocab, cited_ids = cited,
                         n_estimates = as.integer(arg("--queue-estimates", "40")),
                         n_findings = as.integer(arg("--queue-findings", "60")))
sheets <- c(list(Queue = queue), sheets)
qmd <- c("# Researcher review queue", "",
         paste0("Generated ", format(Sys.Date()), " by `scripts/60_evidence_review_pack.R` (sheet Queue of the review workbook). ",
                nrow(queue), " records ranked by importance to NEIS recommendations and the Portfolio Allocation Model: ",
                "parameter use, citation in DESIGN_GUIDANCE / POLICY_IMPLICATIONS_REPORT / NEIS_CLAIM_ASSESSMENT, genuine ",
                "contradictions of NEIS claims, causal identification and single-instrument attribution. Review top-down; ",
                "fill the Queue sheet and import it (REVIEW_GUIDE.md). Nothing here is verified until a named researcher signs it off."),
         "", "| Rank | Type | Record | Study | Source location | Recorded | Why it matters |", "|---|---|---|---|---|---|---|",
         sprintf("| %d | %s | %s | %s | %s | %s | %s |", queue$rank, queue$record_type, queue$record_id,
                 gsub("\\|", "/", queue$study), gsub("\\|", "/", queue$source_location),
                 gsub("\\|", "/", substr(queue$recorded, 1, 90)), gsub("\\|", "/", queue$why_it_matters)))
writeLines(qmd, file.path(repo_root, "docs", "evidence_base", "REVIEW_QUEUE.md"), useBytes = TRUE)
guide <- data.frame(Guide = c(
  "NEIS Industrial Policy Evidence Base: researcher review workbook",
  paste0("Built ", format(Sys.Date()), " from ", nrow(tables$studies), " studies, ", nrow(tables$findings),
         " findings and ", nrow(tables$effect_estimates), " effect estimates. Everything here was extracted by AI; ",
         "your review is what makes it citable."),
  "",
  "START WITH THE QUEUE SHEET: a ranked list of about 100 estimates and findings that matter most to NEIS recommendations and the Portfolio Allocation Model, each with its source location and what to check. The other sheets hold every record for wider review.",
  "",
  "HOW TO REVIEW",
  "1. Work in priority order (column 'priority'): 1 = used by a Portfolio Allocation Model parameter (estimates) or a causal/structural finding linked to a NEIS claim (findings); 2 = linked to a claim; 3 = the rest. Filter by your sector or study.",
  "2. Open the study via 'link' and go to 'source_location'. Check sign, magnitude, units, population, treatment, time horizon, uncertainty, whether it is causal / descriptive / modelled, and whether the authors actually make the interpretation stated.",
  "3. Fill the yellow columns only. 'decision' is required; 'reviewer' must be your name; 'review_date' as YYYY-MM-DD.",
  "   Estimates and findings: verified = correct as recorded; corrected = fill the corrected_* columns you changed; rejected = wrong or not in the source (it leaves synthesis and models); cannot_check = no access.",
  "   Estimates: approve_for_model = yes only if you are content for the number to feed the Portfolio Allocation Model in the stated context.",
  "   Claims: agree / partly_agree / disagree with the AI verdict; optionally a proposed_confidence and a proposed_formulation.",
  "   Parameters: approve only when its source estimates are approved for model calibration (the build refuses otherwise); reject; or needs_more_evidence.",
  "4. Leave rows you did not review blank. Partial reviews are fine; import as often as you like.",
  "5. Return the file. It is imported with: Rscript scripts/60_evidence_review_pack.R --import <file.xlsx> --label <your-initials>, then scripts/50 applies it. The original AI extraction is never overwritten; every change is logged (outputs/evidence_base/review_log.csv).",
  "",
  "Do not edit the grey columns, add or reorder columns, or rename sheets."), stringsAsFactors = FALSE)
csv_dir <- file.path(paths$out, "review_pack", paste0("csv_", tag))
dir.create(csv_dir, recursive = TRUE, showWarnings = FALSE)
eb_write_csv(guide, file.path(csv_dir, "Guide.csv"))
for (nm in names(sheets)) eb_write_csv(sheets[[nm]], file.path(csv_dir, paste0(nm, ".csv")))
xlsx <- file.path(paths$out, "review_pack", paste0("evidence_review_pack_", tag, ".xlsx"))
py <- Sys.getenv("OPSI_PYTHON", "python")
status <- system2(py, c(shQuote(file.path(repo_root, "scripts", "utils", "eb_write_review_xlsx.py")),
                        shQuote(csv_dir), shQuote(xlsx)))
if (!identical(status, 0L)) stop("Workbook writer failed (python + openpyxl needed).")
cat(sprintf("Queue %d; ", nrow(queue)))
cat(sprintf("Estimates %d (priority 1: %d), findings %d (priority 1: %d), claims %d, parameters %d\n",
            nrow(sheets$Estimates), sum(sheets$Estimates$priority == 1), nrow(sheets$Findings),
            sum(sheets$Findings$priority == 1), nrow(sheets$Claims), nrow(sheets$Parameters)))
