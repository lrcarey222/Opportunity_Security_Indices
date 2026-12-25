# Industrial Capability Space: compile and validate the module's relational tables
# (docs/capability_space/DATA_ARCHITECTURE.md).
#
# Reads the curated ontology, mappings, registry fragments, events, literature links and curated facts, plus
# every observations/<source_id>.csv.gz the acquisition scripts wrote (scripts/capability_space/fetch_*.R),
# and writes:
#   outputs/capability_space/tables/   capabilities, capability_relations, capability_concordances,
#                                      pilot_activities, capability_applications, sources, indicators,
#                                      events, relationship_links (+ observations_index.csv)
#   outputs/capability_space/observations/curated_*.csv.gz   curated facts as observations
#   outputs/capability_space/qa/validation_report.csv        every issue (error / warning)
#   outputs/capability_space/qa/discontinuities.csv.gz       year-on-year jumps > x3 for manual review (git-ignored)
#   outputs/capability_space/qa/discontinuities_summary.csv  jumps by source x indicator (committed)
#   outputs/capability_space/qa/coverage.csv                 observations by source x indicator x geography x years
#   outputs/capability_space/qa/coverage_by_source.csv       the same rolled up to sources, with access and status
#
# Usage: Rscript scripts/66_build_capability_space.R [--strict]   (--strict: exit 1 on any error)

local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]), winslash = "/")) else "scripts"
  source(file.path(here, "utils", "capability_space_io.R"), local = FALSE)
})
root <- cs_find_root(); cs_source_engine(root); cfg <- cs_config(root)
strict <- "--strict" %in% commandArgs(trailingOnly = TRUE)
vintage <- cs_vintage()
rd <- function(...) yaml::read_yaml(file.path(root, ...))

# --- ontology and mappings ---------------------------------------------------------------------------
families <- rd(cfg$paths$ontology, "families.yml")
caps_yml <- rd(cfg$paths$ontology, "capabilities.yml")
# Every mapping file with an `activities:` list (the auto pilot plus extension_*.yml technology mappings).
map_files <- sort(list.files(file.path(root, cfg$paths$mappings), pattern = "\\.ya?ml$", full.names = TRUE))
# Each file declares its technology pilot (`technology:`, default auto); it is stamped on every activity.
pilot <- list(activities = unlist(lapply(map_files, function(f) {
  y <- yaml::read_yaml(f); tech <- if (is.null(y$technology)) "auto" else y$technology
  lapply(y$activities, function(a) { a$technology <- tech; a })
}), recursive = FALSE))
domains <- rd(cfg$paths$ontology, "application_domains.yml")

capabilities <- cs_compile_capabilities(families, caps_yml)
relations <- cs_compile_relations(caps_yml)

onet_el <- NULL
onet_dir <- cs_path(cfg, "normalized", "onet_db")
onet_cands <- list.files(onet_dir, pattern = "content_model|element", full.names = TRUE)
if (length(onet_cands)) {
  cm <- readr::read_csv(onet_cands[1], show_col_types = FALSE, progress = FALSE)
  idc <- intersect(c("element_id", "Element ID"), names(cm))[1]; nmc <- intersect(c("element_name", "Element Name"), names(cm))[1]
  if (!is.na(idc) && !is.na(nmc)) onet_el <- data.frame(element_id = cm[[idc]], element_name = cm[[nmc]])
}
cap_conc <- cs_compile_capability_concordances(caps_yml, onet_el)
scored <- file.path(root, cfg$paths$tables, "capability_concordances_scored.csv")
if (file.exists(scored)) cap_conc <- rbind(cap_conc, readr::read_csv(scored, col_types = readr::cols(.default = "c", score = "d"))[, names(cap_conc)])
act <- cs_compile_activities(pilot)

# --- registries --------------------------------------------------------------------------------------
frags <- cs_read_source_fragments(cfg)
frags <- frags[!startsWith(names(frags), "_")]
sources <- cs_compile_sources(frags)
indicators <- cs_compile_indicators(frags)

ev_files <- list.files(file.path(root, cfg$paths$events), pattern = "\\.ya?ml$", full.names = TRUE)
events <- if (length(ev_files)) cs_compile_events(lapply(ev_files, yaml::read_yaml)) else NULL

link_files <- list.files(file.path(root, cfg$paths$literature_links), pattern = "^links_.*\\.csv$", full.names = TRUE)
links <- if (length(link_files)) dplyr::bind_rows(lapply(link_files, readr::read_csv, col_types = readr::cols(.default = "c"))) else NULL

# --- curated facts -> observations ------------------------------------------------------------------
# Files under restricted/ are git-ignored licensed rows (cite-only, e.g. Ward's via Atsumi 2017); they are
# read when present and skipped with a message on a clone that lacks them (curated/restricted/README.md).
curated_map <- list(
  curated_auto_history = c("auto_history_observations.csv", "restricted/auto_history_wards_atsumi2017.csv"),
  curated_mfg_performance = "mfg_performance_facts.csv")
for (sid in names(curated_map)) {
  fs <- file.path(root, cfg$paths$curated, curated_map[[sid]])
  missing_restricted <- fs[!file.exists(fs) & grepl("/restricted/", fs, fixed = TRUE)]
  if (length(missing_restricted))
    message(sid, ": restricted file not present, built without it: ", paste(basename(missing_restricted), collapse = ", "))
  fs <- fs[file.exists(fs)]
  if (!length(fs)) next
  df <- dplyr::bind_rows(lapply(fs, readr::read_csv, col_types = readr::cols(.default = "c")))
  if (!"source_citation" %in% names(df)) next
  if (!"note" %in% names(df)) df$note <- df$quality_note %||% NA_character_
  df$value <- suppressWarnings(as.numeric(df$value))
  cs_write_observations(cfg, cs_curated_to_observations(df, sid, vintage), sid)
}

# --- validation -----------------------------------------------------------------------------------------
tabs <- list(capabilities = capabilities, capability_relations = relations, capability_concordances = cap_conc,
             pilot_activities = act$activities, capability_applications = act$applications,
             sources = sources, indicators = indicators)
if (!is.null(links)) tabs$relationship_links <- links
issues <- list()
for (nm in names(tabs)) issues[[nm]] <- cs_validate_table(tabs[[nm]], nm, cfg$schema, cfg$vocab, tabs)
if (!is.null(events)) issues$events <- cs_validate_table(events, "events", cfg$schema, cfg$vocab, tabs)
# each requirement's transition relation must come from its own technology's set (shared + transition_values);
# technologies without a spec in module.yml (the light extension_*.yml mappings) are checked against vocab only
ap <- tabs$capability_applications
ap <- ap[ap$technology %in% names(cfg$technologies), ]
ok_rel <- mapply(function(tech, rel) rel %in% c("shared", unlist(cfg$technologies[[tech]]$transition_values)), ap$technology, ap$transition_relation)
if (any(!ok_rel)) issues$transition <- data.frame(table = "capability_applications", check = "transition_relation_technology", severity = "error",
  detail = paste(ap$mapping_id[!ok_rel], ap$transition_relation[!ok_rel], sep = ": "))

# Ontology-specific checks
dom_bad <- setdiff(unlist(lapply(capabilities$applications[capabilities$level == "capability"], cs_split)), names(domains$domains))
if (length(dom_bad)) issues$domains <- data.frame(table = "capabilities", check = "application_domain", severity = "error", detail = paste(dom_bad, collapse = ", "))
unres <- cap_conc[cap_conc$system == "ONET_ELEMENT" & cap_conc$mapping_quality == "ambiguous", ]
if (nrow(unres)) issues$onet <- data.frame(table = "capability_concordances", check = "onet_unresolved",
  severity = if (is.null(onet_el)) "warning" else "error", detail = paste(unique(unres$code_label), collapse = ", "))
weak <- cs_unsupported_assignments(act$applications)
if (nrow(weak)) issues$weak <- data.frame(table = "capability_applications", check = "weakly_supported_assignment", severity = "warning",
  detail = paste(weak$mapping_id, collapse = ", "))
dup_ind <- indicators$indicator_id[duplicated(indicators$indicator_id)]
if (length(dup_ind)) issues$dup_ind <- data.frame(table = "indicators", check = "duplicate_indicator_across_fragments", severity = "error", detail = paste(unique(dup_ind), collapse = ", "))

# Observations are validated one source file at a time (the store is ~10M rows; binding it all is memory-heavy).
obs_files <- list.files(cs_path(cfg, "observations"), pattern = "\\.csv\\.gz$", full.names = TRUE)
only <- sub("^--only=", "", grep("^--only=", commandArgs(trailingOnly = TRUE), value = TRUE))
if (length(only)) obs_files <- obs_files[sub("\\.csv\\.gz$", "", basename(obs_files)) %in% strsplit(only, ",")[[1]]]
cov_list <- list(); disc_list <- list(); n_obs <- 0; seen_ids <- character()
ct <- readr::cols(.default = readr::col_character(), value = readr::col_double(), uncertainty = readr::col_double())
for (f in obs_files) {
  sid <- sub("\\.csv\\.gz$", "", basename(f))
  obs <- readr::read_csv(f, col_types = ct, progress = FALSE)
  n_obs <- n_obs + nrow(obs)
  iss <- dplyr::bind_rows(cs_validate_table(obs, "observations", cfg$schema, cfg$vocab, tabs),
                          cs_check_observations(obs, indicators))
  if (nrow(iss)) { iss$detail <- paste0("[", sid, "] ", iss$detail); issues[[paste0("obs_", sid)]] <- iss }
  dup <- sum(duplicated(obs$observation_id))
  if (dup) issues[[paste0("dup_", sid)]] <- data.frame(table = "observations", check = "duplicate_observation_id", severity = "error", detail = sprintf("[%s] %d", sid, dup))
  # Double counting: the same indicator for the same geo/period/code under two classification versions.
  dd <- obs[obs$status == "reported", c("indicator_id", "geo_id", "period", "classification_code", "counterpart_geo_id", "classification_version", "source_series_id")]
  if (nrow(dd)) {
    dkey <- paste(dd$indicator_id, dd$geo_id, dd$period, dd$classification_code, dd$counterpart_geo_id, dd$source_series_id)
    vv <- tapply(dd$classification_version, dkey, function(v) length(unique(v)))
    if (any(vv > 1, na.rm = TRUE)) issues[[paste0("ver_", sid)]] <- data.frame(table = "observations", check = "classification_version_overlap", severity = "warning",
      detail = sprintf("[%s] %d keys reported under more than one classification version (do not sum across versions)", sid, sum(vv > 1, na.rm = TRUE)))
  }
  if (any(obs$period_type == "annual")) disc_list[[sid]] <- cs_discontinuities(obs[obs$geo_level %in% c("country", "world"), ])
  obs$year <- substr(obs$period, 1, 4)
  cov_list[[sid]] <- obs |>
    dplyr::group_by(source_id, indicator_id, geo_level, period_type) |>
    dplyr::summarise(n = dplyr::n(), n_reported = sum(status %in% c("reported", "zero", "estimated_by_source")),
                     n_suppressed = sum(status %in% c("suppressed", "withheld_disclosure")),
                     n_missing = sum(status %in% c("missing", "not_available")),
                     n_geo = dplyr::n_distinct(geo_id), n_codes = dplyr::n_distinct(classification_code),
                     first = min(year), last = max(year), .groups = "drop")
  cat(sprintf("  %-34s %9d rows, %d issue rows\n", sid, nrow(obs), nrow(iss)))
  rm(obs, dd); invisible(gc())
}
if (length(cov_list)) {
  cov <- dplyr::bind_rows(cov_list)
  nosrc <- setdiff(unique(cov$source_id), sources$source_id)
  if (length(nosrc)) issues$obs_src <- data.frame(table = "observations", check = "missing_source_metadata", severity = "error", detail = paste(nosrc, collapse = ", "))
  if (!length(only)) {
    cs_write_table(cfg, cov, "qa", "coverage.csv")
    cs_write_table(cfg, cs_coverage_by_source(as.data.frame(cov), as.data.frame(sources)), "qa", "coverage_by_source.csv")
    disc <- dplyr::bind_rows(disc_list)
    cs_write_table(cfg, disc, "qa", "discontinuities.csv.gz")            # full list, git-ignored (large)
    cs_write_table(cfg, cs_discontinuity_summary(disc), "qa", "discontinuities_summary.csv")
  }
}

report <- dplyr::bind_rows(issues)
cs_write_table(cfg, report, "qa", "validation_report.csv")

# --- write tables -----------------------------------------------------------------------------------------
for (nm in names(tabs)) cs_write_table(cfg, tabs[[nm]], "tables", paste0(nm, ".csv"))
if (!is.null(events)) cs_write_table(cfg, events, "tables", "events.csv")
# Per-technology views. The auto files keep their names and content (auto activities only, so other pilots
# never leak into Outputs B and I); every other technology with a module.yml spec gets capability_matrix_<tech>.csv and
# capability_transition_summary_<tech>.csv with its own transition classes (config technologies:).
for (tech in intersect(names(cfg$technologies), unique(act$applications$technology))) {
  ap <- act$applications[act$applications$technology == tech, , drop = FALSE]
  if (tech == "auto") {
    cs_write_table(cfg, cs_capability_matrix(ap, capabilities), "tables", "capability_matrix.csv")
    cs_write_table(cfg, cs_ice_ev_summary(ap, capabilities), "tables", "capability_ice_ev_summary.csv")
  } else {
    spec <- cfg$technologies[[tech]]
    cs_write_table(cfg, cs_capability_matrix(ap, capabilities, relation = "transition_relation"), "tables", paste0("capability_matrix_", tech, ".csv"))
    cs_write_table(cfg, cs_transition_summary(ap, capabilities, spec), "tables", paste0("capability_transition_summary_", tech, ".csv"))
  }
}

n_err <- sum(report$severity == "error"); n_warn <- sum(report$severity == "warning")
cat(sprintf("Capabilities: %d (%d families, %d capabilities, %d manifestations); activities %d; mappings %d\n",
            nrow(capabilities), sum(capabilities$level == "family"), sum(capabilities$level == "capability"),
            sum(capabilities$level == "manifestation"), nrow(act$activities), nrow(act$applications)))
cat(sprintf("Sources %d; indicators %d; observations %d; events %s; literature links %s\n", nrow(sources), nrow(indicators),
            n_obs, if (is.null(events)) 0 else nrow(events), if (is.null(links)) 0 else nrow(links)))
cat(sprintf("Validation: %d errors, %d warnings (outputs/capability_space/qa/validation_report.csv)\n", n_err, n_warn))
if (n_err) print(utils::head(report[report$severity == "error", ], 30))
if (strict && n_err) quit(status = 1)
