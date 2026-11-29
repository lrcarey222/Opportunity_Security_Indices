# Australian subsidy ledger: build (docs/aus-subsidy-ledger-methodology.md).
#
# Reads the GrantConnect pull (scripts/50) and the curated financing and contract records in config/aus_subsidies/,
# classifies every record to NIPO technology x stage cells and an instrument archetype, values it at its subsidy value
# (CEEPR RC-2026-10 method) and writes, to <out>/:
#   aus_subsidy_records.csv   one row per record and cell: face value and subsidy value (AUD and 2024 USD), ratio basis
#   aus_subsidy_cells.csv     year x tech x stage x archetype x instrument totals (in / adjacent scope only)
#   aus_subsidy_cim.csv       totals in CEEPR's scope (battery, EV, rare-earth and wind manufacturing) by group and instrument
#   aus_subsidy_policy.csv    totals by Industrial Policy Strength record (data/reference/industrial_policy/aus policy_id)
#   aus_grants_unmatched.csv  energy-keyword grants that no rule matched (review list)
#
# Usage:   Rscript scripts/51_build_aus_subsidies.R
# Environment: OPSI_AUS_RAW_DIR (default data/raw/aus_subsidies), OPSI_AUS_OUT_DIR (default data/processed/aus_subsidies)

repo_root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  starts <- c(if (length(fa)) dirname(sub("^--file=", "", fa[1])), getwd())
  for (start in starts) {
    d <- normalizePath(start, winslash = "/", mustWork = FALSE)
    repeat {
      if (dir.exists(file.path(d, "config", "aus_subsidies"))) return(d)
      if (dirname(d) == d) break
      d <- dirname(d)
    }
  }
  stop("Cannot find the repo root (a folder holding config/aus_subsidies).")
})
source(file.path(repo_root, "R", "federal_spending", "fs_engine.R"))
source(file.path(repo_root, "R", "aus_subsidies", "as_engine.R"))
raw_dir <- Sys.getenv("OPSI_AUS_RAW_DIR", file.path(repo_root, "data", "raw", "aus_subsidies"))
out_dir <- Sys.getenv("OPSI_AUS_OUT_DIR", file.path(repo_root, "data", "processed", "aus_subsidies"))
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
cfg <- function(f) utils::read.csv(file.path(repo_root, "config", "aus_subsidies", f), colClasses = "character", na.strings = character(0))
rd <- function(f) utils::read.csv(f, colClasses = "character", check.names = FALSE, na.strings = character(0))

prules <- cfg("program_rules.csv"); trules <- cfg("tech_rules.csv"); ratios <- cfg("subsidy_ratios.csv"); fin <- cfg("financing_commitments.csv")
contracts <- cfg("contract_payments.csv")
stopifnot(all(vapply(c(Filter(nzchar, prules$cells), trules$cells, fin$cells, contracts$cells), fs_cells_valid, logical(1))))

# Grants.
awards <- rd(file.path(raw_dir, "grantconnect_awards.csv"))
det_f <- file.path(raw_dir, "grantconnect_details.csv")
details <- if (file.exists(det_f)) rd(det_f) else NULL
fxt <- as_fx_table(rd(file.path(raw_dir, "fred_AEXUSAL.csv")), rd(file.path(raw_dir, "fred_A008RD3Q086SBEA.csv")))

# ARENA projects (scripts/50 saves the arena.gov.au API response).
aj <- jsonlite::fromJSON(file.path(raw_dir, "arena_projects.json"), simplifyVector = FALSE)
fld <- function(x, ...) { for (k in c(...)) { if (is.null(x) || !is.list(x)) return(NA_character_); x <- x[[k]] }; if (is.null(x) || isFALSE(x)) NA_character_ else as.character(x) }
arena_raw <- data.frame(id = vapply(aj, fld, "", "id"), title = vapply(aj, fld, "", "title", "rendered"),
                        technology_label = vapply(aj, fld, "", "technology_label"), portfolio_name = vapply(aj, fld, "", "portfolio_name"),
                        gms_number = vapply(aj, fld, "", "acf", "gms_number"), arena_funding_provided = vapply(aj, fld, "", "acf", "arena_funding_provided"),
                        lead_organisation = vapply(aj, fld, "", "acf", "lead_organisation"), start_date = vapply(aj, fld, "", "acf", "start_date"),
                        program = vapply(aj, fld, "", "acf", "arena_program_funding", "post_title"), stringsAsFactors = FALSE)
arena_raw$title <- gsub("&#8211;", "-", gsub("&#038;|&amp;", "&", arena_raw$title))
arena <- as_classify(as_prepare_arena(arena_raw), prules, trules)
arena$status <- "awarded"

grants <- as_classify(as_prepare_grants(awards, details), prules, trules)
grants <- as_drop_arena_duplicates(grants, arena)
grants$status <- "awarded"
message(sprintf("Grants: %d GrantConnect awards (%d with details; %d matched a rule); %d ARENA projects", nrow(grants),
                if (is.null(details)) 0L else nrow(details), sum(!is.na(grants$rule)), nrow(arena)))

# Financing (loans, notes, equity): binding commitments only, counted when they become binding (repaid loans still
# count: the subsidy was given when the terms were set). USD commitments convert at the year's rate. Production- or
# revenue-contingent contracts count at what has been paid.
fin <- fin[fin$status %in% c("binding", "repaid"), , drop = FALSE]
fin$source <- rep("financing", nrow(fin)); fin$year <- as.integer(substr(fin$commitment_date, 1, 4))
fin$face_value_lcu <- ifelse(fin$currency == "USD", as_num(fin$face_value) / fxt$usd_per_lcu[match(fin$year, fxt$year)], as_num(fin$face_value))
contracts$source <- rep("contract", nrow(contracts)); contracts$face_value_lcu <- as_num(contracts$paid_aud); contracts$year <- as.integer(contracts$year)
contracts$instrument <- rep("production_payment_paid", nrow(contracts))
fin$activity <- fin$project; contracts$activity <- contracts$program
for (nm in c("fin", "contracts")) { d <- get(nm); d$scope <- ifelse(d$cells == "Out of scope|All", "out", "in"); d$program_label <- d$program; assign(nm, d) }

rbind_union <- function(dfs) { dfs <- Filter(nrow, dfs); cols <- Reduce(union, lapply(dfs, names)); do.call(rbind, lapply(dfs, function(d) { for (m in setdiff(cols, names(d))) d[[m]] <- NA; d[, cols] })) }
records <- as_value(rbind_union(list(grants, arena, fin, contracts)), ratios)
ledger <- as_ledger(records, fxt)
ledger <- ledger[ledger$year >= 2018, , drop = FALSE]
aud <- function(d) { names(d) <- sub("_lcu$", "_aud", names(d)); d }   # the engine works in local currency units
utils::write.csv(aud(ledger), file.path(out_dir, "aus_subsidy_records.csv"), row.names = FALSE)

sup <- ledger[ledger$scope %in% c("in", "adjacent"), , drop = FALSE]
cells <- stats::aggregate(cbind(face_value_lcu, subsidy_lcu, face_value_usd2024, subsidy_usd2024) ~ year + scope + tech + stage + archetype + instrument + source,
                          data = sup, FUN = sum)
utils::write.csv(aud(cells), file.path(out_dir, "aus_subsidy_cells.csv"), row.names = FALSE)
cim <- as_cim_summary(ledger)
utils::write.csv(cim, file.path(out_dir, "aus_subsidy_cim.csv"), row.names = FALSE)
pol <- sup[nzchar(sup$policy_id), , drop = FALSE]
if (nrow(pol)) utils::write.csv(aud(stats::aggregate(cbind(face_value_lcu, subsidy_lcu, subsidy_usd2024) ~ policy_id, data = pol, FUN = sum)),
                                file.path(out_dir, "aus_subsidy_policy.csv"), row.names = FALSE)

flt <- cfg("grant_detail_filter.csv")
kw <- Reduce(`|`, lapply(flt$regex, function(p) grepl(p, paste(grants$activity, grants$recipient), perl = TRUE, ignore.case = TRUE)))
um <- grants[kw & is.na(grants$rule) & grants$face_value_lcu >= 1e5, c("record_id", "year", "agency", "go_id", "program", "recipient", "activity", "face_value_lcu")]
utils::write.csv(aud(um[order(-um$face_value_lcu), ]), file.path(out_dir, "aus_grants_unmatched.csv"), row.names = FALSE)

tot <- function(x, v) sum(x[[v]]) / 1e9
message(sprintf("2018-2025, in/adjacent: face value USD %.2fbn, subsidy value USD %.2fbn (2024 dollars)", tot(sup[sup$year <= 2025, ], "face_value_usd2024"), tot(sup[sup$year <= 2025, ], "subsidy_usd2024")))
if (nrow(cim)) message(sprintf("CEEPR scope: subsidy value USD %.0fm (CEEPR: about USD 100m; rare earths USD 91m); by group: %s", sum(cim$subsidy_usd2024[cim$cim_group %in% AS_CIM_GROUPS]) / 1e6,
                              paste(sprintf("%s %.0fm", names(tapply(cim$subsidy_usd2024, cim$cim_group, sum)), tapply(cim$subsidy_usd2024, cim$cim_group, sum) / 1e6), collapse = ", ")))
message(sprintf("Unmatched energy-keyword grants >= AUD 100k: %d (AUD %.0fm)", nrow(um), sum(um$face_value_lcu) / 1e6))
