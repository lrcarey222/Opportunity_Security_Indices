# Portfolio allocation model: assemble the US empirical pilot from existing repo outputs and report what is missing.
# It does NOT run a calibrated optimisation: core quantitative parameters are gaps, and the model refuses to invent them.
#
# Inputs (all tracked in the repo):
#   dashboard/country-memos/USA/brief.facts.json        US strategy memo facts, data release 2 Dec 2026
#   outputs/federal_spending/ledger_cells.csv.gz         federal spending tracker ledgers (PR #398)
#   config/portfolio/pilot_us/capability_map.csv         curated crosswalk pilot capability -> repo cell / layer
#   config/portfolio/pilot_us/interventions_curated.csv  curated candidate packages (qualitative fields only)
# Writes outputs/portfolio/pilot_us/: capabilities_derived.csv, policy_baseline.csv, interventions_skeleton.csv,
#   data_gaps.csv, gap_catalogue.csv, institutional_feasibility.csv, validation_report.csv, pilot_manifest.json, charts/
# Usage: Rscript scripts/56_build_portfolio_pilot_us.R
# Environment: OPSI_PM_OUT_DIR (default outputs/portfolio)

repo_root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  starts <- c(if (length(fa)) dirname(sub("^--file=", "", fa[1])), getwd())
  for (start in starts) {
    d <- normalizePath(start, winslash = "/", mustWork = FALSE)
    repeat { if (dir.exists(file.path(d, "R", "portfolio"))) return(d); if (dirname(d) == d) break; d <- dirname(d) }
  }
  stop("Cannot find the repo root (a folder holding R/portfolio).")
})
for (f in sort(list.files(file.path(repo_root, "R", "portfolio"), "\\.R$", full.names = TRUE))) source(f)
out_dir <- file.path(Sys.getenv("OPSI_PM_OUT_DIR", file.path(repo_root, "outputs", "portfolio")), "pilot_us")
dir.create(file.path(out_dir, "charts"), recursive = TRUE, showWarnings = FALSE)
rd <- function(...) utils::read.csv(file.path(repo_root, ...), colClasses = "character", na.strings = "", check.names = FALSE)
wcsv <- function(x, name) utils::write.csv(x, file.path(out_dir, name), row.names = FALSE, na = "")

facts <- jsonlite::fromJSON(file.path(repo_root, "dashboard", "country-memos", "USA", "brief.facts.json"), simplifyVector = FALSE)
cmap <- rd("config", "portfolio", "pilot_us", "capability_map.csv"); cmap[is.na(cmap)] <- ""
cur <- rd("config", "portfolio", "pilot_us", "interventions_curated.csv"); cur[is.na(cur)] <- ""
ledger <- utils::read.csv(gzfile(file.path(repo_root, "outputs", "federal_spending", "ledger_cells.csv.gz")), colClasses = "character")

caps <- pm_pilot_capabilities(facts, cmap); wcsv(caps, "capabilities_derived.csv")
base <- pm_pilot_policy_baseline(ledger, caps); wcsv(base, "policy_baseline.csv")
iv <- pm_pilot_interventions(cur); wcsv(iv, "interventions_skeleton.csv")
data <- pm_coerce(list(capabilities = caps[, unlist(pm_schema()$capabilities)], interventions = iv[, setdiff(names(iv), "dependencies")]))
val <- pm_validate(data, require_complete = TRUE); wcsv(val, "validation_report.csv")
gcat <- pm_gap_catalogue(); wcsv(gcat, "gap_catalogue.csv")
num <- pm_schema()$interventions$num
gaps <- do.call(rbind, lapply(seq_len(nrow(iv)), function(i) data.frame(
  intervention_id = iv$intervention_id[i], capability_id = iv$capability_id[i], delivery = iv$delivery[i],
  n_missing_numeric = sum(is.na(unlist(iv[i, num]))), core_missing = paste(c("earliest_start", "lead_time_years", "life_years", "gross_capacity", "additionality")[is.na(unlist(iv[i, c("earliest_start", "lead_time_years", "life_years", "gross_capacity", "additionality")]))], collapse = ";"),
  authority_note = iv$authority[i], legal_status = "provisional: not validated by qualified experts")))
wcsv(gaps, "data_gaps.csv")
inst <- pm_institutional_table(data); wcsv(inst, "institutional_feasibility.csv")
ggplot2::ggsave(file.path(out_dir, "charts", "institutional_feasibility.png"), pm_chart_institutions(inst, "pilot"), width = 7, height = 4.5, dpi = 150, bg = "white")

runnable <- sum(pm_eligibility(data, pm_default_scenario())$eligible)
manifest <- list(dataset = "pilot_us", memo_release = facts$meta$as_of_label$v %||% "2 December 2026", memo_git_commit = facts$meta$git_commit,
                 posture_created = facts$meta$posture_created, aib_created = facts$meta$aib_created,
                 capabilities = nrow(caps), interventions = nrow(iv), interventions_with_complete_core_parameters = runnable,
                 calibrated_optimisation = if (runnable == 0) "not run: no intervention has its core parameters (see data_gaps.csv)" else "partial",
                 classification_conflicts = caps$capability_id[caps$named_layer_vs_step_conflict | caps$classification_differs_from_prompt])
jsonlite::write_json(manifest, file.path(out_dir, "pilot_manifest.json"), auto_unbox = TRUE, pretty = TRUE)
cat(sprintf("Pilot: %d capabilities, %d interventions, %d runnable; outputs in %s\n", nrow(caps), nrow(iv), runnable, out_dir))
