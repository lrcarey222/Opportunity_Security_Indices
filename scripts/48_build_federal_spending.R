# Federal spending tracker: build (docs/federal-spending-tracker-methodology.md).
#
# Reads the raw USAspending account files (scripts/47_pull_federal_spending.R), award summaries and File C award
# financial rows (scripts/49_pull_federal_awards.R), the Treasury OTA tax expenditure
# workbooks and the statute tables in config/federal_spending/, classifies every line to NIPO technology x stage cells
# and instrument archetypes (R/federal_spending/fs_engine.R), and writes under data/processed/federal_spending/:
#   file_b_lines.csv        File B lines (direct funding) split across cells: obligations and outlays
#   budget_authority.csv    File A appropriated budget authority by TAS, split across cells by the TAS obligation mix
#   tax_expenditures.csv    Treasury revenue-loss (Table 1) and outlay (Table 5) estimates by edition, split across cells
#   statutory_cells.csv     authorized / appropriated / scored amounts in law (legislation_provisions.csv), split across cells
#   ledger_cells.csv        one row per fiscal year x ledger x legislation x scope x tech x stage x archetype (the five ledgers)
#   ips_record_links.csv    obligations and outlays of the program lines that fund each US policy record, beside the
#                           record's NIPO award value (data/reference/industrial_policy/us_pilot/records.yml)
#   unmapped_lines.csv      direct support obligations whose account and program activity have no map row (to curate)
#   awards_classified.csv   prime awards (scripts/49) split across cells: obligations, outlays, loan face value, subsidy cost
#   unmapped_awards.csv     awards no award rule matches (to curate)
#   iija_budget_authority.csv  IIJA cumulative budgetary resources by agency (DEFC endpoint) split by its IIJA obligation mix
#   iija_reconciliation.csv    by agency: DEFC budgetary resources, obligations and outlays beside File A / File B IIJA totals
#
# Usage: Rscript scripts/48_build_federal_spending.R
# Environment: OPSI_FS_RAW_DIR (default data/raw/federal_spending), OPSI_FS_OUT_DIR (default data/processed/federal_spending)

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
source(file.path(repo_root, "R", "federal_spending", "fs_engine.R"))
raw_dir <- Sys.getenv("OPSI_FS_RAW_DIR", file.path(repo_root, "data", "raw", "federal_spending"))
out_dir <- Sys.getenv("OPSI_FS_OUT_DIR", file.path(repo_root, "data", "processed", "federal_spending"))
cfg <- function(f) utils::read.csv(file.path(repo_root, "config", "federal_spending", f), colClasses = "character", na.strings = character(0))
agencies <- cfg("agencies.csv"); pmap <- cfg("program_map.csv"); ocmap <- cfg("object_class_map.csv"); rules <- cfg("legislation_rules.csv")
temap <- cfg("tax_expenditure_map.csv"); prov <- cfg("legislation_provisions.csv"); gta <- cfg("archetype_gta_map.csv")
arules <- cfg("award_rules.csv"); aprog <- cfg("award_programs.csv")
stopifnot(all(vapply(arules$cells, fs_cells_valid, logical(1))))
stopifnot(all(vapply(setdiff(pmap$cells, "AWARD_MIX"), fs_cells_valid, logical(1))), all(vapply(prov$cells, fs_cells_valid, logical(1))), all(vapply(temap$cells, fs_cells_valid, logical(1))))

read_raw <- function(file) {
  fs <- Sys.glob(file.path(raw_dir, "usaspending", "*", "FY*", file))
  do.call(rbind, lapply(fs, function(f) {
    d <- utils::read.csv(f, colClasses = "character", check.names = FALSE, na.strings = character(0))
    if (!nrow(d)) return(NULL)
    d$fiscal_year <- as.integer(sub("^FY", "", basename(dirname(f))))
    d$agency <- agencies$abbreviation[match(basename(dirname(dirname(f))), agencies$toptier_code)]
    d
  }))
}
b <- read_raw("object_class_program_activity.csv"); a <- read_raw("account_balances.csv")
message(sprintf("File B: %d rows; File A: %d rows; agencies: %s", nrow(b), nrow(a), paste(sort(unique(b$agency)), collapse = ", ")))

# Award level (scripts/49): classify prime awards, then use their per-account mix for AWARD_MIX account lines.
aw_files <- Sys.glob(file.path(raw_dir, "usaspending_awards", "*.csv"))
aw_files <- aw_files[!grepl("_transactions[.]csv$", aw_files)]
rd_chr <- function(f) utils::read.csv(f, colClasses = "character", check.names = FALSE, na.strings = character(0))
aw_list <- lapply(aw_files, function(f) {
  d <- rd_chr(f)
  if (!nrow(d)) return(NULL)
  d$pull_id <- sub("[.]csv$", "", basename(f))
  txf <- sub("[.]csv$", "_transactions.csv", f)   # loan pulls: current face value and subsidy cost from transactions
  d <- fs_apply_loan_terms(d, if (file.exists(txf)) fs_loan_terms(rd_chr(txf)) else data.frame())
  d
})
common <- Reduce(union, lapply(Filter(Negate(is.null), aw_list), names))
aw_raw <- do.call(rbind, lapply(Filter(Negate(is.null), aw_list), function(d) { for (m in setdiff(common, names(d))) d[[m]] <- NA; d[, common] }))
awards <- if (is.null(aw_raw)) data.frame() else fs_classify_awards(aw_raw, arules, aprog, rules)
if (nrow(awards)) awards$gta_intervention_type <- gta$gta_intervention_type[match(awards$archetype, gta$archetype)]
award_mix <- if (nrow(awards)) fs_award_mix(awards) else character(0)
message(sprintf("Awards: %d prime awards from %s", if (is.null(aw_raw)) 0L else nrow(aw_raw), paste(basename(aw_files), collapse = ", ")))
# File C (award financial, scripts/49 account-filtered pulls): per-account award obligations. Their mixes go first.
fc_files <- Sys.glob(file.path(raw_dir, "usaspending_award_financial", "*.csv"))
fc <- if (length(fc_files)) do.call(rbind, lapply(fc_files, function(f) rd_chr(f)[, c("treasury_account_symbol", "federal_account_symbol",
  "direct_or_reimbursable_funding_source", "disaster_emergency_fund_code", "transaction_obligated_amount", "cfda_number", "cfda_title",
  "recipient_name", "prime_award_base_transaction_description", "fiscal_year")])) else NULL
if (!is.null(fc)) fc <- fc[toupper(fc$direct_or_reimbursable_funding_source) != "R", , drop = FALSE]
award_mix <- c(fs_award_financial_mix(fc, arules), award_mix)
message(sprintf("File C: %d award x account rows from %s", if (is.null(fc)) 0L else nrow(fc), paste(basename(fc_files), collapse = ", ")))

lines <- fs_classify_file_b(b, pmap, ocmap, rules, award_mix)
lines$gta_intervention_type <- gta$gta_intervention_type[match(lines$archetype, gta$archetype)]
a$legislation <- fs_tag_legislation(transform(a, disaster_emergency_fund_code = "", program_activity_name = ""), rules)
ba <- fs_allocate_budget_authority(a, lines)

# IIJA cumulative budgetary resources by agency (scripts/47 saves the DEFC endpoint's agency totals; File A has no DEFC).
defc_f <- file.path(raw_dir, "usaspending_defc", "defc_Z1_agency.json")
iija_ba <- iija_rec <- data.frame()
if (file.exists(defc_f)) {
  dj <- jsonlite::fromJSON(defc_f, simplifyVector = TRUE)
  defc <- data.frame(code = dj$code, description = dj$description, total_budgetary_resources = dj$total_budgetary_resources,
                     obligation = dj$obligation, outlay = dj$outlay, stringsAsFactors = FALSE)
  iija_ba <- fs_allocate_defc_totals(defc, lines)
  il <- lines[lines$legislation == "IIJA", , drop = FALSE]; il$code <- substr(il$federal_account_symbol, 1, 3)
  ib <- ba[!is.na(ba$legislation) & ba$legislation == "IIJA", , drop = FALSE]; ib$code <- substr(ib$federal_account_symbol, 1, 3)
  sum_by <- function(d, v) if (nrow(d)) tapply(d[[v]], d$code, sum) else numeric(0)
  pick <- function(x, k) ifelse(k %in% names(x), x[k], 0)
  ob <- sum_by(il, "obligations"); ou <- sum_by(il, "outlays"); fa <- sum_by(ib, "budget_authority")
  insc <- tapply(iija_ba$budget_authority * (iija_ba$scope %in% c("in", "adjacent")), iija_ba$code, sum)
  iija_rec <- data.frame(code = defc$code, agency_name = defc$description, in_pull = defc$code %in% agencies$toptier_code,
                         defc_budgetary_resources = defc$total_budgetary_resources, defc_obligations = defc$obligation, defc_outlays = defc$outlay,
                         file_b_obligations = pick(ob, defc$code), file_b_outlays = pick(ou, defc$code), file_a_budget_authority = pick(fa, defc$code),
                         in_or_adjacent_budgetary_resources = pick(insc, defc$code), stringsAsFactors = FALSE)
  iija_rec <- iija_rec[order(-iija_rec$defc_budgetary_resources), ]
}

# Treasury OTA tax expenditures: Table 1 (revenue loss) and Table 5 (outlays), every edition present.
te_files <- Sys.glob(file.path(raw_dir, "treasury_te", "Tax-Expenditures-*.xlsx"))
te <- do.call(rbind, lapply(te_files, function(f) {
  ed <- sub("^Tax-Expenditures-(FY[0-9]{4}).*$", "\\1", basename(f)); sh <- readxl::excel_sheets(f)
  rd <- function(s, tab) fs_parse_ota_sheet(suppressMessages(readxl::read_excel(f, sheet = s, col_names = FALSE, col_types = "text")), ed, tab)
  rbind(rd(sh[grepl("^Table 1", sh)][1], "revenue_loss"), if (any(grepl("^Table 5", sh))) rd(sh[grepl("^Table 5", sh)][1], "outlays"))
}))
te_cells <- fs_classify_tax_expenditures(te, temap)
stat <- fs_statutory_cells(prov)

# Five ledgers in one long table (never add across ledgers).
by <- c("fiscal_year", "legislation", "scope", "tech", "stage", "archetype")
sup <- lines[lines$counts_as_support, , drop = FALSE]
led <- rbind(
  transform(fs_total(sup, by, "obligations"), ledger = "obligated", amount = obligations, obligations = NULL),
  transform(fs_total(sup, by, "outlays"), ledger = "outlaid", amount = outlays, outlays = NULL),
  transform(fs_total(ba[ba$scope != "unmapped" | TRUE, ], by, "budget_authority"), ledger = "appropriated", amount = budget_authority, budget_authority = NULL))
latest <- te_cells[te_cells$first_year | te_cells$edition == max(te_cells$edition), , drop = FALSE]
latest <- latest[latest$first_year | !latest$fiscal_year %in% latest$fiscal_year[latest$first_year], , drop = FALSE]
te_led <- fs_total(transform(latest, legislation = "Tax code", ledger = ifelse(table == "outlays", "tax_expenditure_outlays", "tax_expenditure_revenue_loss")),
                   c(by, "ledger"), "amount")
led <- rbind(led[, c(by, "ledger", "amount")], te_led[, c(by, "ledger", "amount")])
# Credit volume from award data (loan face value and subsidy cost by commitment year); a separate measure, not spending.
if (nrow(awards)) {
  ln <- awards[awards$loan_face_value != 0 | awards$loan_subsidy_cost != 0, , drop = FALSE]
  if (nrow(ln)) led <- rbind(led,
    transform(fs_total(ln, by, "loan_face_value"), ledger = "loan_face_value", amount = loan_face_value, loan_face_value = NULL)[, c(by, "ledger", "amount")],
    transform(fs_total(ln, by, "loan_subsidy_cost"), ledger = "loan_subsidy_cost", amount = loan_subsidy_cost, loan_subsidy_cost = NULL)[, c(by, "ledger", "amount")])
}
led$gta_intervention_type <- gta$gta_intervention_type[match(led$archetype, gta$archetype)]

# Program lines that fund each US policy record (a line linked to several records is shown in each, flagged shared).
# Only the line's in-scope cells count: a statutory-share line (FHWA highway programmes for NEVI, the DPA Fund) carries the
# record on its out-of-scope remainder too.
links <- sup[!is.na(sup$ips_records) & nzchar(sup$ips_records) & sup$scope != "out", , drop = FALSE]
lk <- do.call(rbind, lapply(seq_len(nrow(links)), function(i) {
  ids <- strsplit(links$ips_records[i], ";", fixed = TRUE)[[1]]
  data.frame(policy_id = ids, fiscal_year = links$fiscal_year[i], legislation = links$legislation[i], obligations = links$obligations[i],
             outlays = links$outlays[i], shared = length(ids) > 1, stringsAsFactors = FALSE)
}))
lk_sum <- if (is.null(lk)) data.frame() else Reduce(function(x, y) merge(x, y, all.x = TRUE), list(
  stats::aggregate(cbind(obligations, outlays) ~ policy_id, data = lk, FUN = sum),
  stats::aggregate(cbind(obligations_fy2022_on = obligations, outlays_fy2022_on = outlays) ~ policy_id, data = lk[lk$fiscal_year >= 2022, ], FUN = sum),
  stats::aggregate(cbind(shared_lines = shared) ~ policy_id, data = lk, FUN = any)))
recs <- yaml::read_yaml(file.path(repo_root, "data", "reference", "industrial_policy", "us_pilot", "records.yml"))$records
rec_tab <- data.frame(policy_id = vapply(recs, `[[`, character(1), "policy_id"),
                      policy_name = vapply(recs, function(r) r$policy_name %||% "", character(1)),
                      instrument_archetype = vapply(recs, function(r) r$instrument_archetype %||% "", character(1)),
                      nipo_entries = vapply(recs, function(r) length(r$nipo_ids), integer(1)),
                      nipo_value_usd = vapply(recs, function(r) as.numeric(r$financial_value_usd %||% NA_real_), numeric(1)), stringsAsFactors = FALSE)
aw_lk <- if (nrow(awards)) awards[!is.na(awards$ips_records) & nzchar(awards$ips_records), , drop = FALSE] else data.frame()
aw_sum <- if (nrow(aw_lk)) {
  x <- do.call(rbind, lapply(seq_len(nrow(aw_lk)), function(i) data.frame(policy_id = strsplit(aw_lk$ips_records[i], ";", fixed = TRUE)[[1]],
    award_loan_face_value = aw_lk$loan_face_value[i], award_loan_subsidy_cost = aw_lk$loan_subsidy_cost[i], award_obligations = aw_lk$obligations[i],
    award_count = 1L, stringsAsFactors = FALSE)))
  stats::aggregate(cbind(award_loan_face_value, award_loan_subsidy_cost, award_obligations, award_count) ~ policy_id, data = x, FUN = sum)
} else data.frame(policy_id = character())
ids_all <- union(lk_sum$policy_id, aw_sum$policy_id)
ips_links <- Reduce(function(x, y) merge(x, y, by = "policy_id", all.x = TRUE), list(rec_tab[rec_tab$policy_id %in% ids_all, ], lk_sum, aw_sum))

unm <- sup[sup$scope == "unmapped", , drop = FALSE]
unm_sum <- if (nrow(unm)) fs_total(unm, c("agency", "federal_account_symbol", "federal_account_name", "program_activity_name"), "obligations") else data.frame()
if (nrow(unm_sum)) unm_sum <- unm_sum[order(-abs(unm_sum$obligations)), ]

dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
w <- function(x, f) utils::write.csv(x, file.path(out_dir, f), row.names = FALSE)
w(lines, "file_b_lines.csv"); w(ba, "budget_authority.csv"); w(te_cells, "tax_expenditures.csv"); w(stat, "statutory_cells.csv")
w(led, "ledger_cells.csv"); w(ips_links, "ips_record_links.csv"); w(unm_sum, "unmapped_lines.csv"); w(awards, "awards_classified.csv")
if (nrow(iija_ba)) { w(iija_ba, "iija_budget_authority.csv"); w(iija_rec, "iija_reconciliation.csv") }
if (nrow(awards)) w(fs_total(awards[awards$scope == "unmapped", , drop = FALSE], c("pull_id", "cfda", "recipient_name"), "obligations"), "unmapped_awards.csv")
tot <- function(l, s) sum(led$amount[led$ledger == l & led$scope %in% s]) / 1e9
message(sprintf("Ledgers FY%s-%s (USD bn, in-scope / adjacent): appropriated %.1f / %.1f; obligated %.1f / %.1f; outlaid %.1f / %.1f; unmapped support obligations %.1f",
                min(led$fiscal_year), max(led$fiscal_year), tot("appropriated", "in"), tot("appropriated", "adjacent"), tot("obligated", "in"),
                tot("obligated", "adjacent"), tot("outlaid", "in"), tot("outlaid", "adjacent"), sum(unm$obligations) / 1e9))
message("Outputs in ", out_dir)
