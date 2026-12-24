# Industrial Policy Institutional Atlas build (US default; --country aus for Australia) (docs/institutional_atlas/INSTITUTIONAL_ATLAS_ARCHITECTURE.md).
#
# Reads the registries (data/institutional_atlas/*.yml), crosswalks (data/institutional_atlas/crosswalks/*.csv),
# congressional source tables (data/institutional_atlas/sources/congress/), the IPS US records, the federal spending
# tracker outputs (outputs/federal_spending) and the Evidence Base; compiles, validates and writes:
#
#   outputs/institutional_atlas/
#     tables/            flattened registries, all crosswalks (incl. derived sector rows), fiscal attribution,
#                        long views (one row per matrix cell with program/authority/source ids) and wide matrices
#     queries/           the eight preset queries of the brief
#     institution_profiles/, sector_profiles/, congressional_profiles/   markdown
#     exports/           pam_institutional_export.json, sector_roadmap_export.json
#     atlas_bundle.json  explorer bundle (scripts/72)
#     validation_report.csv, coverage.json, views_fingerprint.txt
#   data/institutional_atlas/review_queue/review_queue.csv   (versioned)
#
# Usage: Rscript scripts/71_build_institutional_atlas.R [--country aus] [--check] [--no-fiscal]
#   --country    country folder (default usa = the root folders; aus = */institutional_atlas/aus)
#   --check      compile + validate only, print issues, write nothing; exit 1 on any error
#   --no-fiscal  skip the federal spending join (faster; fiscal views empty)
# Environment: OPSI_IA_DATA, OPSI_IA_OUT, OPSI_FS_OUT_DIR (see scripts/utils/institutional_atlas_io.R)

for (p in c("yaml", "jsonlite")) if (!requireNamespace(p, quietly = TRUE)) stop("Package '", p, "' is required.")
local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]), winslash = "/")) else "scripts"
  source(file.path(here, "utils", "institutional_atlas_io.R"), local = FALSE)
})
repo_root <- ia_find_root()
ia_source_engine(repo_root)
args <- commandArgs(trailingOnly = TRUE)
ia_apply_country_arg(args)
check_only <- "--check" %in% args
paths <- ia_paths(repo_root)

t0 <- Sys.time()
inp <- ia_read_inputs(repo_root)
if ("--no-fiscal" %in% args) { inp$fedspend[c("file_b", "awards", "tax")] <- list(NULL); inp$ledger <- NULL }
ia_set_country_options(inp$vocab)
ev <- ia_read_evidence_index(repo_root)
comp <- ia_compile(inp)
ev$findings <- ia_findings_from_notes(rbind(ev$findings, ia_audit_findings(comp$xw, comp$sources)), comp$xw, comp$country)
comp$registry_funding <- ia_registry_funding(inp$programs, comp$xw$program_appropriations)
as_of <- inp$vocab$as_of

fiscal <- ia_program_fiscal(comp, inp$fedspend, inp$ledger)
observed <- ia_observed_cells(fiscal, comp$country)
fb_total <- if (!is.null(inp$fedspend$file_b)) sum(ia_num(inp$fedspend$file_b$obligations)) else NULL

evidence_ids <- unique(c(ev$findings$finding_id, ev$studies$study_id, ev$cases$policy_case_id, ev$institutional_cases$case_id))
refs <- list(as_of = as_of, committees_api = inp$congress$committees_api, bill_status = inp$congress$bills,
             evidence_ids = evidence_ids, node_ids = ia_compact_node_ids(inp$compacts), fiscal = fiscal, file_b_total = fb_total)
issues <- ia_validate(comp, inp, refs)
n_err <- sum(issues$severity == "error"); n_warn <- sum(issues$severity == "warning")
cat(sprintf("Registries: %s\n", paste(sprintf("%s %d", names(comp$registries), vapply(comp$registries, nrow, 1L)), collapse = ", ")))
cat(sprintf("Crosswalk rows: %s\n", paste(sprintf("%s %d", names(comp$xw), vapply(comp$xw, nrow, 1L)), collapse = ", ")))
cat(sprintf("Validation: %d errors, %d warnings\n", n_err, n_warn))
if (n_err) print(utils::head(issues[issues$severity == "error", c("check", "record_type", "record_id", "field", "message")], 40), right = FALSE)
if (check_only) quit(status = if (n_err) 1 else 0)

out <- paths$out
for (d in c("tables", "queries", "institution_profiles", "sector_profiles", "congressional_profiles", "exports"))
  dir.create(file.path(out, d), recursive = TRUE, showWarnings = FALSE)
ia_write_csv(issues, file.path(out, "validation_report.csv"))

# ---- tables ----
for (n in names(comp$registries)) ia_write_csv(comp$registries[[n]], file.path(out, "tables", paste0(n, ".csv")))
for (n in names(comp$xw)) ia_write_csv(comp$xw[[n]], file.path(out, "tables", paste0("xw_", n, ".csv")))
ia_write_csv(comp$program_sector_all, file.path(out, "tables", "program_sector_node_all.csv"))
ia_write_csv(observed, file.path(out, "tables", "program_sector_observed.csv"))
ia_write_csv(fiscal, file.path(out, "tables", "program_fiscal_attribution.csv"))
ia_write_csv(comp$registry_funding, file.path(out, "tables", "program_registry_funding.csv"))

# ---- views ----
by_inst <- ia_ledger_by_institution(comp, inp$ledger)
views <- ia_build_views(comp, fiscal, observed, by_inst)
l10n_df <- function(d) { if (is.data.frame(d)) for (c in names(d)) if (is.character(d[[c]])) d[[c]] <- ia_l10n(d[[c]]); d }
views <- lapply(views, l10n_df)
for (n in names(views)) ia_write_csv(views[[n]], file.path(out, "tables", paste0("view_", n, ".csv")))
wide <- ia_wide_views(views)
for (n in names(wide)) ia_write_csv(wide[[n]], file.path(out, "tables", paste0("matrix_", n, ".csv")))
fp <- digest_fp <- ia_views_fingerprint(views)
writeLines(sprintf("%s  views fingerprint (length %d)", if (requireNamespace("digest", quietly = TRUE)) digest::digest(fp, "md5", serialize = FALSE) else nchar(fp), nchar(fp)),
           file.path(out, "views_fingerprint.txt"))

# ---- v0.2 tables: IPS comparison, before/after coverage, status, snapshots, finance, congressional layers ----
legis_cmte <- comp$xw$legislation_committee
if (!nrow(legis_cmte) && !is.null(inp$congress$bill_committees)) legis_cmte <- inp$congress$bill_committees
v02 <- ia_v02_tables(comp, inp, legis_cmte)
for (n in names(v02)) ia_write_csv(v02[[n]], file.path(out, "tables", paste0("v02_", n, ".csv")))
cat(sprintf("v0.2 tables: %s\n", paste(sprintf("%s %d", names(v02), vapply(v02, NROW, 1L)), collapse = ", ")))

# ---- queries ----
queries <- list()
for (q in names(IA_QUERY_PRESETS)) {
  res <- tryCatch(ia_query_preset(q, comp, observed, fiscal), error = function(e) { message("query ", q, ": ", conditionMessage(e)); data.frame() })
  res <- l10n_df(res)
  ia_write_csv(res, file.path(out, "queries", paste0(q, ".csv")))
  queries[[q]] <- list(question = ia_l10n(unname(IA_QUERY_PRESETS[q])), n = nrow(res), rows = if (nrow(res)) res else list())
  cat(sprintf("  query %-38s %4d rows\n", q, nrow(res)))
}

# ---- profiles ----
for (id in comp$registries$institutions$institution_id) {
  md <- ia_institution_profile(id, comp, views, fiscal, ev$findings, v02$financial_positions, by_inst)
  if (!is.null(md)) writeLines(ia_l10n(md), file.path(out, "institution_profiles", paste0(id, ".md")), useBytes = TRUE)
}
for (pid in unique(stats::na.omit(comp$sectors$profile_id))) {
  md <- ia_sector_profile(pid, comp, views, fiscal, observed, ev$findings)
  if (!is.null(md)) writeLines(ia_l10n(md), file.path(out, "sector_profiles", paste0(pid, ".md")), useBytes = TRUE)
}
cm <- comp$registries$committees
for (id in unique(cm$committee_id[is.na(cm$parent_id) | cm$committee_kind %in% c("appropriations_subcommittee")])) {
  md <- ia_committee_profile(id, comp, views, legis_cmte)
  if (!is.null(md)) writeLines(ia_l10n(md), file.path(out, "congressional_profiles", paste0(id, ".md")), useBytes = TRUE)
}

# ---- review queue, coverage, exports ----
rq <- ia_review_queue(comp, inp, issues)
man_path <- file.path(paths$review, "manual_items.csv")
if (file.exists(man_path)) {   # reviewer-authored items (never overwritten by the build) are carried into the queue
  man <- ia_read_csv(man_path)
  if (nrow(man)) {
    man <- data.frame(queue_id = man$item_id, priority = as.integer(man$priority), record_type = man$record_type,
                      record_id = man$record_id, field = man$field, issue = man$issue,
                      question_for_reviewer = man$question_for_reviewer, suggested_reviewer = man$suggested_reviewer,
                      status = man$status, stringsAsFactors = FALSE)
    rq <- rbind(rq, man[names(rq)])
    rq <- rq[order(rq$priority, rq$record_type, rq$record_id), ]
  }
}
ia_write_csv(rq, file.path(paths$review, "review_queue.csv"))
coverage <- ia_coverage_stats(comp, inp, fiscal)
jsonlite::write_json(coverage, file.path(out, "coverage.json"), auto_unbox = TRUE, pretty = TRUE, na = "null")
pam_xw <- do.call(rbind, lapply(inp$institutions, function(r) {
  pc <- r[["external_ids"]]$pam_code; if (is.null(pc)) return(NULL)
  data.frame(pam_code = unlist(pc), institution_id = r$institution_id, stringsAsFactors = FALSE)
}))
comp$pam_crosswalk <- if (is.null(pam_xw)) list() else pam_xw
jsonlite::write_json(ia_pam_export(comp, fiscal, as_of), file.path(out, "exports", "pam_institutional_export.json"),
                     auto_unbox = TRUE, pretty = TRUE, na = "null", null = "null")
jsonlite::write_json(ia_roadmap_export(comp, views, as_of), file.path(out, "exports", "sector_roadmap_export.json"),
                     auto_unbox = TRUE, pretty = TRUE, na = "null", null = "null")
raw <- lapply(c(institutions = "institutions", authorities = "authorities", programs = "programs", committees = "committees",
                legislation = "legislation", provisions = "provisions", accounts = "accounts", arrangements = "arrangements"),
              function(n) inp[[n]])
bundle <- ia_explorer_bundle(comp, views, queries, coverage, as_of, raw = raw)
jsonlite::write_json(bundle, file.path(out, "atlas_bundle.json"), auto_unbox = TRUE, na = "null", null = "null", digits = NA)
cat(sprintf("Review queue: %d items (%d priority 1). Wrote %s in %.0f s\n", nrow(rq), sum(rq$priority == 1), out,
            as.numeric(difftime(Sys.time(), t0, units = "secs"))))
if (n_err) { cat("Build completed WITH validation errors (see validation_report.csv)\n"); quit(status = 1) }
