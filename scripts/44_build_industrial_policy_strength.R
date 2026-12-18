# Industrial Policy Strength prototype build (docs/industrial-policy-strength-methodology.md;
# docs/industrial_policy_strength_dev.md).
#
# Reads the ontology (config/industrial_policy/), checks the methodology version lock, scores a record set in every
# context cell, and writes, under data/processed/industrial_policy/<set>/:
#   policy_scores.csv      one row per policy x cell
#   subscores.csv          one row per policy x cell x sub-score
#   cell_scores.csv        one row per cell
#   cell_coverage.csv      one row per cell x constraint
#   review_template.csv    the pilot review sheet (expert columns blank)
#   review_queue.csv       open ontology judgements
#   results.rds            everything, as lists
# and the /lab/policy-strength bundle for the set in dashboard/public/data/policy-strength/: policy-strength.json for
# us_pilot (the default the lab opens), policy-strength-<set>.json for the other country sets, and the index
# policy-strength-sets.json that lists them (the entry for this set is replaced; other entries are kept).
#
# Usage:
#   Rscript scripts/44_build_industrial_policy_strength.R [--set us_pilot|jpn|kor|<folder>|illustrative] [--check]
#     --set     us_pilot (default): data/reference/industrial_policy/us_pilot/{records.yml,contexts.csv}
#               jpn, kor or any other folder of data/reference/industrial_policy holding records.yml and contexts.csv
#               (one country set each)
#               illustrative: data/reference/industrial_policy/illustrative_{records.yml,contexts.csv}
#     --check   validate the ontology and version lock only; write nothing
# Environment:
#   OPSI_IPS_RECORDS    records YAML (overrides the set's)
#   OPSI_IPS_CONTEXTS   contexts CSV (overrides the set's)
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
set_name <- if ("--set" %in% args) args[which(args == "--set") + 1L] else "us_pilot"
if (!grepl("^[a-z0-9_]+$", set_name)) stop("--set must be a lower-case folder name (us_pilot, jpn, kor, ...) or illustrative")

source(file.path(repo_root, "scripts", "utils", "industrial_policy_io.R"))
ips_source_engine(repo_root)

onto <- ips_read_config(repo_root)
ips_check_ontology(onto)
fp <- ips_config_fingerprint(repo_root)
ips_check_version(onto, fp)
message(sprintf("Ontology valid; methodology %s, fingerprint %s.", onto$methodology$methodology_version, fp))
if (check_only) quit(save = "no", status = 0)

env_or <- function(var, default) { v <- Sys.getenv(var); if (nzchar(v)) v else default }
ref <- file.path(repo_root, "data", "reference", "industrial_policy")
set_paths <- if (set_name == "illustrative") file.path(ref, c("illustrative_records.yml", "illustrative_contexts.csv")) else
  file.path(ref, set_name, c("records.yml", "contexts.csv"))
if (!all(file.exists(set_paths)) && !nzchar(Sys.getenv("OPSI_IPS_RECORDS"))) stop("Set '", set_name, "' has no records.yml and contexts.csv in ", ref)
rec_path <- env_or("OPSI_IPS_RECORDS", set_paths[1])
ctx_path <- env_or("OPSI_IPS_CONTEXTS", set_paths[2])
need_tbl <- ips_read_aib_need(Sys.getenv("OPSI_IPS_NEED_TABLE"))
if (is.null(need_tbl)) message("No AIB need table (OPSI_IPS_NEED_TABLE): policy gap left blank.")

records <- ips_read_records(rec_path, onto)
contexts <- ips_attach_partners(ips_read_contexts(ctx_path, onto, need_tbl), ref, onto)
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

out_dir <- file.path(repo_root, "data", "processed", "industrial_policy", set_name)
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
wcsv <- function(x, f) utils::write.csv(x, file.path(out_dir, f), row.names = FALSE, na = "")
rownames(policy_tbl) <- rownames(sub_tbl) <- rownames(cell_tbl) <- NULL
wcsv(policy_tbl, "policy_scores.csv"); wcsv(sub_tbl, "subscores.csv"); wcsv(cell_tbl, "cell_scores.csv")
wcsv(cov_tbl, "cell_coverage.csv"); wcsv(review, "review_template.csv"); wcsv(queue, "review_queue.csv")
saveRDS(list(methodology_version = onto$methodology$methodology_version, fingerprint = fp, records = records, cells = cells),
        file.path(out_dir, "results.rds"))

if (set_name != "illustrative") {
  labels <- c(USA = "United States", JPN = "Japan", KOR = "Korea", AUS = "Australia", CAN = "Canada", GBR = "United Kingdom",
              FRA = "France", DEU = "Germany", IND = "India", ITA = "Italy", ARG = "Argentina", BRA = "Brazil",
              CHN = "China", IDN = "Indonesia", MEX = "Mexico", RUS = "Russia", SAU = "Saudi Arabia", ZAF = "South Africa",
              TUR = "Türkiye")
  iso <- unique(vapply(contexts, `[[`, character(1), "country"))[1]
  label <- if (iso %in% names(labels)) unname(labels[iso]) else iso
  notice <- if (set_name == "us_pilot") IPS_DEFAULT_NOTICE else paste0(label, ": draft, unreviewed. Records from GTA NIPO, IEA PAMS and statute (facts ",
    "not in the repo's evidence are marked verify); maturity, demand-base and competitive-position calls are drafts; not authoritative. ",
    "Record coverage is thinner than the US set, so cross-country comparisons are not yet like for like.")
  file_name <- if (set_name == "us_pilot") "policy-strength.json" else paste0("policy-strength-", set_name, ".json")
  bundle <- ips_dashboard_bundle(onto, records, cells, fp, queue, notice = notice, set_info = list(set = set_name, country = iso, label = label))
  dash_dir <- file.path(repo_root, "dashboard", "public", "data", "policy-strength")
  dir.create(dash_dir, recursive = TRUE, showWarnings = FALSE)
  jsonlite::write_json(bundle, file.path(dash_dir, file_name), auto_unbox = TRUE, null = "null", na = "null", digits = 6, pretty = FALSE)
  idx_path <- file.path(dash_dir, "policy-strength-sets.json")
  idx <- if (file.exists(idx_path)) jsonlite::fromJSON(idx_path, simplifyVector = FALSE)$sets else list()
  idx <- Filter(function(e) !identical(e$set, set_name), idx)
  st <- vapply(cells, function(cl) as.numeric(cl$summary$strength %||% 0), numeric(1))
  it <- vapply(cells, function(cl) as.numeric(cl$summary$intensity %||% 0), numeric(1))
  idx[[length(idx) + 1]] <- list(set = set_name, country = iso, label = label, file = file_name, records = length(records),
                                 cells = length(cells), mean_strength = round(mean(st, na.rm = TRUE), 1), mean_intensity = round(mean(it, na.rm = TRUE), 1),
                                 methodology_version = onto$methodology$methodology_version)
  order_key <- match(vapply(idx, `[[`, character(1), "country"), names(labels))
  idx <- idx[order(ifelse(is.na(order_key), 99L, order_key))]
  jsonlite::write_json(list(schema = "osi-policy-strength-sets", sets = idx), idx_path, auto_unbox = TRUE, pretty = TRUE, digits = 6)
}

message(sprintf("Scored %d records in %d cells (%d policy x cell scores). Outputs: %s", length(records), length(cells),
                nrow(policy_tbl), out_dir))
print(cell_tbl[, c("tech", "stage", "maturity", "strength", "strength_lower", "strength_upper", "n_records", "completeness",
                   "confidence", "display_status")], row.names = FALSE, digits = 3)
