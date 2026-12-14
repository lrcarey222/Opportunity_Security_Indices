# US pilot expert review pack (docs/industrial-policy-strength-methodology.md section 12).
#
# Build: reads data/processed/industrial_policy/us_pilot/results.rds (scripts/44 --set us_pilot), takes the deterministic
# sample of ips_review_sample() and writes
#   data/processed/industrial_policy/us_pilot/review_pack_<version>.xlsx   sheets Guide, Cells, Policies, Sub-scores,
#                                                                         Questions (+ hidden Lists for the dropdowns)
#   data/processed/industrial_policy/us_pilot/review_pack_<version>.csv    the same rows, flat
# Import: reads a filled pack back, validates it (ips_validate_reviews), writes
#   data/reference/industrial_policy/pilot/reviews_<version>_<reviewer>.csv   score reviews
#   data/reference/industrial_policy/pilot/questions_<version>_<reviewer>.csv method questions
# and prints agreement by item (ips_compare_reviews).
#
# Usage:
#   Rscript scripts/45_build_us_pilot_review_pack.R [--set us_pilot|jpn|kor] [--tag <label>]   (the tag is appended to the file name)
#   Rscript scripts/45_build_us_pilot_review_pack.R --import <filled.xlsx>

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
  stop("Unable to find the repo root.")
})
for (p in c("yaml", "readxl")) if (!requireNamespace(p, quietly = TRUE)) stop("Package '", p, "' is required.")
source(file.path(repo_root, "scripts", "utils", "industrial_policy_io.R"))
ips_source_engine(repo_root)

args <- commandArgs(trailingOnly = TRUE)
set_name <- if ("--set" %in% args) args[which(args == "--set") + 1L] else "us_pilot"
if (!grepl("^[a-z0-9_]+$", set_name)) stop("--set must be a set folder name (us_pilot, jpn, kor, ...)")
out_dir <- file.path(repo_root, "data", "processed", "industrial_policy", set_name)
res <- readRDS(file.path(out_dir, "results.rds"))
version <- res$methodology_version
REVIEW_STATUS_DEFAULT <- "unreviewed"
EXPERT_COLS <- c("expert_score", "expert_comments", "disagreement_reason", "recommended_adjustment", "review_status", "reviewer", "reviewed_on")

QUESTIONS <- data.frame(
  question_id = c("Q1", "Q2", "Q3", "Q4"),
  question = c(
    "AD/CVD orders on transformers and aluminium wire and cable score as aimed at a constraint the Grid | Assembly and Grid | Components profiles do not weight (import price competition). Should those profiles weight import price competition?",
    "The deployment credit (48E/45Y) reaches Solar | Assembly only through demand pull, but every investment tax credit has fit 0 to demand creation ('creates no buyer'). Should deployment credits be a separate instrument type, or should the demand-pull fit depend on the stage a credit is applied at?",
    "The Transmission Facilitation Program hits the wrong-maturity cap because Grid | Deployment is judged mature and anchor commitments fit only pre-commercial markets. Should maturity at Deployment be judged on the market (anchored merchant lines are new) rather than the technology?",
    "Proposed in 0.4.0: interconnection rules get their own instrument type (network access rules), rated 2 against network coordination (they speed access to the existing network but add no capacity) and 1 against market design. Before, as market-design reform, they gave Batteries | Deployment market-design coverage and Solar and Grid Deployment none on network coordination. Do you agree with the type and the ratings?"),
  current_behaviour = c("AD/CVD orders on these products get the 'no objective or constraint' cap (60) and add no coverage.",
                        "48E/45Y adds no coverage to Solar | Assembly demand creation.",
                        "TFP is capped at 50 and its contribution scaled down.",
                        "FERC small-generator interconnection now covers part of the network-coordination gateway of Solar, Batteries and Grid Deployment and little market design."),
  options = c("A: add import price competition to both profiles | B: keep as is | C: other",
              "A: separate deployment-credit type | B: stage-dependent fit | C: keep as is | D: other",
              "A: judge Deployment maturity on the market | B: keep technology maturity | C: rate the anchor commitment differently | D: other",
              "A: agree | B: agree with the type, change the ratings (give values) | C: fold back into market-design reform | D: other"),
  expert_answer = NA_character_, expert_comments = NA_character_, reviewer = NA_character_, stringsAsFactors = FALSE)

# ---- Import -----------------------------------------------------------------------------------------------------
if ("--import" %in% args) {
  f <- args[which(args == "--import") + 1L]
  rd <- function(sh) { x <- as.data.frame(readxl::read_excel(f, sheet = sh, col_types = "text")); x[, intersect(IPS_REVIEW_COLUMNS, names(x)), drop = FALSE] }
  rv <- do.call(rbind, lapply(c("Cells", "Policies", "Sub-scores"), rd))
  rv$expert_score <- suppressWarnings(as.numeric(rv$expert_score))
  rv$algorithm_score <- suppressWarnings(as.numeric(rv$algorithm_score))
  rv$algorithm_max <- suppressWarnings(as.numeric(rv$algorithm_max))
  for (cl in setdiff(IPS_REVIEW_COLUMNS, c("expert_score", "algorithm_score", "algorithm_max"))) rv[[cl]] <- as.character(rv[[cl]])
  p <- ips_validate_reviews(rv)
  if (length(p)) stop("The filled pack has problems:\n  - ", paste(p, collapse = "\n  - "), call. = FALSE)
  if (any(rv$methodology_version != version)) stop("The pack was built for another methodology version.")
  who <- unique(na.omit(rv$reviewer)); who <- if (length(who)) gsub("[^A-Za-z0-9]+", "_", who[1]) else "anonymous"
  pd <- file.path(repo_root, "data", "reference", "industrial_policy", "pilot"); dir.create(pd, showWarnings = FALSE)
  utils::write.csv(rv, file.path(pd, sprintf("reviews_%s_%s.csv", version, who)), row.names = FALSE, na = "")
  q <- as.data.frame(readxl::read_excel(f, sheet = "Questions", col_types = "text"))
  utils::write.csv(q, file.path(pd, sprintf("questions_%s_%s.csv", version, who)), row.names = FALSE, na = "")
  cmp <- ips_compare_reviews(rv)
  message(sprintf("Imported %d rows (%d with an expert score) from %s.", nrow(rv), cmp$n, who))
  if (!is.null(cmp$by_item)) print(cmp$by_item, row.names = FALSE, digits = 2)
  if (!is.null(cmp$by_reason)) print(cmp$by_reason, row.names = FALSE)
  quit(save = "no", status = 0)
}

# ---- Build ------------------------------------------------------------------------------------------------------
tpl <- ips_review_template(res$cells, version)
smp <- ips_review_sample(tpl, res$cells)
rec <- res$records
cell_of <- function(r) res$cells[[paste(r$country, r$tech, r$stage, sep = "|")]]
fmt <- function(x, d = 0) ifelse(is.na(x), "", formatC(x, format = "f", digits = d))

ctx_cell <- function(r) {
  cl <- cell_of(r); s <- cl$summary
  cov <- cl$coverage
  needtxt <- if (is.null(cov)) "" else {
    x <- cov[cov$weight > 0, ]
    paste(sprintf("%s%s: weight %.2f, covered %.0f%%", x$label, ifelse(x$gateway, " (gateway)", ""), x$weight, 100 * x$coverage), collapse = "\n")
  }
  data.frame(maturity = cl$cell$maturity, objectives = paste(cl$cell$objectives, collapse = ", "),
             strategic_need = fmt(cl$gap$need, 2), policy_gap = fmt(cl$gap$gap, 2), quadrant = ifelse(is.na(cl$gap$quadrant_label), "", cl$gap$quadrant_label),
             strength_range = sprintf("%s-%s", fmt(s$strength_lower), fmt(s$strength_upper)), completeness = fmt(s$completeness, 2),
             confidence = s$confidence, n_records = s$n_records, need_and_coverage = needtxt,
             flags = if (is.null(cl$flags) || !nrow(cl$flags)) "" else paste(sprintf("%s: %s", cl$flags$flag, cl$flags$message), collapse = "\n"),
             stringsAsFactors = FALSE)
}
ctx_policy <- function(r) {
  cl <- cell_of(r); sc <- cl$policy_scores[[r$policy_id]]; rc <- rec[[r$policy_id]]
  data.frame(policy_name = rc$policy_name, instrument = sc$instrument_archetype, sources = paste(c(rc$source_ids, if (length(rc$nipo_ids)) sprintf("NIPO x%d", length(rc$nipo_ids)), if (length(rc$pams_ids)) sprintf("IEA PAMS x%d", length(rc$pams_ids))), collapse = ", "),
             caps = paste(sc$caps_triggered$label, collapse = "; "), completeness = fmt(sc$completeness, 2), confidence = sc$confidence,
             display_status = sc$display_status, stringsAsFactors = FALSE)
}

sheet_rows <- function(level) {
  x <- smp[smp$level == level, , drop = FALSE]
  ctx <- do.call(rbind, lapply(seq_len(nrow(x)), function(i) if (level == "cell") ctx_cell(x[i, ]) else ctx_policy(x[i, ])))
  lead <- x[, c("review_id", "level", "country", "tech", "stage", "policy_id", "item", "sample_reason")]
  alg <- x[, c("algorithm_score", "algorithm_max", "algorithm_confidence", "algorithm_reasoning")]
  alg$algorithm_score <- round(alg$algorithm_score, 1)
  cbind(lead, ctx, alg, x[, EXPERT_COLS], methodology_version = x$methodology_version)
}
sheets <- list(Cells = sheet_rows("cell"), Policies = sheet_rows("policy"), `Sub-scores` = sheet_rows("subscore"))
for (nm in names(sheets)) sheets[[nm]]$review_status <- REVIEW_STATUS_DEFAULT

guide <- data.frame(Guide = c(
  sprintf("Industrial Policy Strength: US pilot review pack (methodology %s). %d cell scores, %d policy scores, %d sub-scores, %d method questions.",
          version, nrow(sheets$Cells), nrow(sheets$Policies), nrow(sheets$`Sub-scores`), nrow(QUESTIONS)),
  "Purpose: calibration and falsification. The US is not treated as best practice; say where the score is wrong and which assumption makes it wrong.",
  "How to review: for each row, read the algorithm score and its reasoning, enter your own score in expert_score (0 to algorithm_max), set review_status (agreed or disagreed), and when you disagree pick a disagreement_reason and write a recommended_adjustment.",
  "Cells (0-100): need-weighted coverage of the cell's constraints by its policies. need_and_coverage lists each constraint's weight and how much of it the policies cover; a gateway constraint below 25% caps the cell at 50.",
  "Policies (0-100): Fit 60 (objective 10, binding constraint 20, maturity 15, stage 15), Force 20, Delivery 20. Unknown evidence is never scored as zero: the score is on observed evidence and completeness says how much was observed.",
  "Sub-scores: the Fit sub-scores, materiality and certainty of each sampled policy. Score on the sub-score's own maximum (algorithm_max).",
  "Disagreement reasons point at what to change: wrong_constraint_mapping, wrong_need_weight, wrong_fit_matrix_value, wrong_maturity, wrong_materiality_threshold, wrong_evidence, missing_evidence, aggregation_rule, cap_rule, other.",
  "Questions: three method choices the pilot results put in doubt. Answer with an option letter and a comment.",
  "Leave rows you do not review as 'unreviewed'. Do not edit review_id or the algorithm columns; the import matches rows on review_id.",
  "Sources: records cite policy_evidence.csv ids, GTA NIPO entries, IEA PAMS records, adcvd_orders.csv or statute (data/reference/industrial_policy/us_pilot/records.yml).",
  "Return the filled workbook; it is imported with: Rscript scripts/45_build_us_pilot_review_pack.R --import <file.xlsx>"),
  stringsAsFactors = FALSE)

# The workbook is laid out by scripts/utils/ips_write_review_xlsx.py (openpyxl): openxlsx-built workbooks lose their
# xl/drawings parts on this machine and Excel refuses them. R writes one CSV per sheet; Python adds styles and dropdowns.
lists <- data.frame(disagreement_reason = names(IPS_DISAGREEMENT_REASONS), review_status = NA_character_,
                    meaning = unname(IPS_DISAGREEMENT_REASONS), stringsAsFactors = FALSE)
lists$review_status[seq_along(IPS_REVIEW_STATUSES)] <- IPS_REVIEW_STATUSES
csv_dir <- file.path(out_dir, sprintf("review_pack_%s_sheets", version))
dir.create(csv_dir, showWarnings = FALSE)
wcsv <- function(x, nm) utils::write.csv(x, file.path(csv_dir, paste0(nm, ".csv")), row.names = FALSE, na = "", fileEncoding = "UTF-8")
wcsv(guide, "Guide"); for (nm in names(sheets)) wcsv(sheets[[nm]], nm); wcsv(QUESTIONS, "Questions"); wcsv(lists, "Lists")
tag <- if ("--tag" %in% args) paste0("_", args[which(args == "--tag") + 1L]) else ""
xf <- file.path(out_dir, sprintf("review_pack_%s%s.xlsx", version, tag))
if (file.exists(xf) && !file.remove(xf)) stop(xf, " is open (close it in Excel) or read-only; or build under another name with --tag.")
py <- Sys.getenv("OPSI_PYTHON", "python")
st <- system2(py, c(shQuote(file.path(repo_root, "scripts", "utils", "ips_write_review_xlsx.py")), shQuote(csv_dir), shQuote(xf)))
if (!identical(st, 0L)) stop("Writing the workbook failed (python with openpyxl is required; set OPSI_PYTHON).")
flat <- do.call(rbind, lapply(names(sheets), function(nm) sheets[[nm]][, c(IPS_REVIEW_COLUMNS, "sample_reason")]))
utils::write.csv(flat, file.path(out_dir, sprintf("review_pack_%s%s.csv", version, tag)), row.names = FALSE, na = "")
message(sprintf("Review pack: %d cells, %d policies, %d sub-scores (of %d template rows) -> %s",
                nrow(sheets$Cells), nrow(sheets$Policies), nrow(sheets$`Sub-scores`), nrow(tpl), xf))
