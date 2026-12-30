source(local({
  resolve_bootstrap_path <- function() {
    candidate_starts <- character()
    fa <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
    if (length(fa) > 0) candidate_starts <- c(candidate_starts, dirname(sub("^--file=", "", fa[1])))
    sf <- tryCatch(sys.frame(1)$ofile, error = function(e) "")
    if (!is.null(sf) && nzchar(sf)) candidate_starts <- c(candidate_starts, dirname(sf))
    candidate_starts <- unique(c(candidate_starts, getwd()))
    for (start in candidate_starts) {
      d <- normalizePath(start, winslash = "/", mustWork = FALSE)
      while (dirname(d) != d) {
        bootstrap <- file.path(d, "scripts", "utils", "bootstrap.R")
        if (file.exists(bootstrap)) return(bootstrap)
        d <- dirname(d)
      }
    }
    stop("Unable to resolve script path for bootstrap.")
  }
  resolve_bootstrap_path()
}))

# The Explorer's six-stage posture bundle, schema 2 (dashboard/public/data/posture): the canonical
# decision of the strategic position framework (scripts/26: Need -> Prize -> Position -> Choice -> Policy
# alignment), its Secure rationale, partner recommendations and AIB status, trade freshness and the allied
# division of labour, for the Country, Sector and AIB views (dashboard/src/posture/contract.ts).
# Writes manifest.json, posture-core.<md5>.json and posture-detail-<ISO3>.<md5>.json, and stops if the core
# is over 3 MiB or a detail document over 128 KiB. The manifest, the core and (since 2026-11-21) every detail
# document carry created and git_commit.
#   --out-dir DIR   default dashboard/public/data/posture
#   --no-vintages   skip the change layer (scripts/45), which otherwise runs after an export to the default dir
#   --created TIME  reuse a release time (YYYY-MM-DDTHH:MM:SSZ) instead of now: for re-exporting an engine run that
#                   main already published (this branch adds the change-layer columns and stamps), so the country
#                   briefs built on main's release still name this release (the NEIS integration checks they match)

library(dplyr)
for (f in c("R/utils/supply_chain_stages.R", "R/dashboard/posture/posture_export.R", "R/dashboard/posture/posture_signals.R",
            "R/dashboard/posture/posture_context.R")) source(file.path(repo_root, f))

config <- getOption("opportunity_security.config")
processed_dir <- file.path(repo_root, config$processed_dir)
outputs_dir <- if (!is.null(config$outputs_dir) && nzchar(config$outputs_dir)) file.path(repo_root, config$outputs_dir) else file.path(processed_dir, "outputs")
sp_cfg <- yaml::read_yaml(Sys.getenv("OPSI_STRATEGIC_POSITION", file.path(repo_root, "config", "strategic_position.yml")))

args <- commandArgs(trailingOnly = TRUE)
arg_value <- function(name, default = NULL) {
  i <- match(name, args)
  if (is.na(i) || i == length(args)) default else args[i + 1]
}
out_dir <- arg_value("--out-dir", file.path(repo_root, "dashboard", "public", "data", "posture"))
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

tbl <- readRDS(file.path(outputs_dir, "strategic_position_tbl.rds"))
if (!"strategic_choice" %in% names(tbl)) stop("strategic_position_tbl.rds predates the canonical choice: rerun scripts/26.")
# the evidence basis per cell for the change layer (cells.es: the dominant variable-stage evidence status of the
# competitive-position evidence, e.g. P proxy -> E exact)
source(file.path(repo_root, "R", "change", "posture_vintage.R"))
tbl$evidence_status_code <- unname(EVIDENCE_STATUS_CODE[evidence_status_from_shares(tbl, "_cp")])
stage_cfg <- yaml::read_yaml(file.path(repo_root, "config", "supply_chain_stages.yml"))
stage_display <- stats::setNames(vapply(stage_cfg$stages, function(s) s$label, ""),
                                 vapply(stage_cfg$stages, function(s) paste0(toupper(substr(s$id, 1, 1)), substr(s$id, 2, nchar(s$id))), ""))
stopifnot(setequal(names(stage_display), SUPPLY_CHAIN_STAGES))
division <- readRDS(file.path(outputs_dir, "strategic_aib_division_tbl.rds"))
coalition <- readRDS(file.path(processed_dir, "coalition_tbl.rds"))
countries <- data.frame(iso3 = coalition$iso3, name = coalition$country, tier = coalition$tier, stringsAsFactors = FALSE)
created <- arg_value("--created", format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))
if (!grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}Z$", created)) stop("--created must look like 2026-12-16T14:41:38Z, not ", created)
# The commit that wrote the bundle; "-dirty" where R/, scripts/ or config/ have uncommitted changes.
git_sha <- tryCatch(system2("git", c("-C", shQuote(repo_root), "rev-parse", "--short", "HEAD"), stdout = TRUE, stderr = FALSE)[1],
                    error = function(e) NA_character_)
git_porcelain <- tryCatch(system2("git", c("-C", shQuote(repo_root), "status", "--porcelain", "--", "R", "scripts", "config"),
                                  stdout = TRUE, stderr = FALSE), error = function(e) "unknown")
git_commit <- posture_commit_stamp(git_sha, git_porcelain)

to_json <- function(x) as.character(jsonlite::toJSON(x, auto_unbox = TRUE, na = "null", null = "null", digits = NA))
md5_8 <- function(txt) {
  tf <- tempfile()
  on.exit(unlink(tf))
  writeBin(charToRaw(enc2utf8(txt)), tf)
  substr(unname(tools::md5sum(tf)), 1, 8)
}
write_doc <- function(prefix, doc) {
  txt <- to_json(doc)
  file <- sprintf("%s.%s.json", prefix, md5_8(txt))
  writeLines(txt, file.path(out_dir, file), useBytes = TRUE)
  list(file = file, bytes = nchar(txt, type = "bytes"))
}

# Remove the previous bundle's files first (names change with their content).
old <- list.files(out_dir, pattern = "^posture-.*\\.json$", full.names = TRUE)
unlink(old)

# the sensitive layers, for the node-level Yards & Fences evidence the core carries once (labels, large-yard
# case, the country-invariant strategic-value families)
layers_path <- file.path(outputs_dir, "strategic_posture_layers_tbl.rds")
layers <- if (file.exists(layers_path)) readRDS(layers_path) else NULL
# the economies treated as allied beyond the coalition tiers (the one place that list is kept): the AIB header
# counts the trusted network, the same set scripts/26 and the AIB use
layer_path <- file.path(repo_root, "config", "aib_strategic_layer.yml")
treat_as_allied <- if (file.exists(layer_path)) toupper(as.character(unlist(yaml::read_yaml(layer_path)$allied$treat_as_allied))) else character()
core <- posture_core_doc(tbl, division, countries, sp_cfg, created, git_commit, stage_display = stage_display, layers = layers,
                         treat_as_allied = treat_as_allied)
core_file <- write_doc("posture-core", core)
if (core_file$bytes > POSTURE_BUDGET_CORE) stop("posture core is ", core_file$bytes, " bytes, over the 3 MiB budget.")
isos <- core$countries$iso3
# Home's landing signals (export growth, rising China dependence): one small document instead of the core and drawers
signals_file <- write_doc("posture-signals", posture_signals_doc(tbl, techs = unlist(core$meta$techs), countries = countries,
                                                                 treat_as_allied = treat_as_allied, created = created, git_commit = git_commit,
                                                                 meta = core$meta))
techs <- unlist(sp_cfg$headline_techs %||% sort(unique(tbl$tech)))
yf_nodes <- if ("large_yard_case" %in% names(tbl)) posture_yf_node_rows(tbl[tbl$tech %in% techs, , drop = FALSE]) else NULL
details <- lapply(isos, function(iso) write_doc(paste0("posture-detail-", iso), posture_detail_doc(tbl, iso, sp_cfg, created, yf_nodes, git_commit = git_commit)))
detail_bytes <- vapply(details, function(d) d$bytes, numeric(1))
if (any(detail_bytes > POSTURE_BUDGET_DETAIL)) {
  stop("posture detail over the ", POSTURE_BUDGET_DETAIL / 1024, " KiB budget: ", paste(isos[detail_bytes > POSTURE_BUDGET_DETAIL], collapse = ", "))
}
# Change-layer stamps (docs/change-layer-architecture.md 2, 4): the fingerprint of the code this bundle was built
# with (engine + upstream decide attribution; presentation is recorded), the engine input ledger scripts/26 wrote
# for this run and the resolved raw-input vintages, so scripts/45 can tell a method change from a data change.
for (f in c("R/change/posture_vintage.R", "scripts/utils/change_stamps.R")) source(file.path(repo_root, f))
cl_cfg <- yaml::read_yaml(file.path(repo_root, "config", "change_layer.yml"))
ledger_path <- file.path(outputs_dir, cl_cfg$engine_inputs_file %||% "strategic_position_inputs.json")
tbl_path <- file.path(outputs_dir, "strategic_position_tbl.rds")
ledger <- if (file.exists(ledger_path) && file.mtime(ledger_path) >= file.mtime(tbl_path) - 5) jsonlite::fromJSON(ledger_path, simplifyVector = FALSE) else NULL
if (is.null(ledger)) message("No engine input ledger from the run that wrote strategic_position_tbl.rds (", ledger_path,
                             "): rerun scripts/26 so the change layer can verify this bundle's data.")
change_stamps <- list(
  method = change_method_stamp(repo_root, cl_cfg$method_paths, label = cl_cfg$method_label),
  inputs = if (is.null(ledger)) NULL else list(id = paste0("i-", change_hash(paste0(names(ledger$files), "=", unlist(ledger$files)))),
                                               created = ledger$created, n = length(ledger$files), files = ledger$files),
  raw_inputs = change_raw_inputs_stamp(file.path(repo_root, config$raw_data_dir, "raw_inputs_resolved.yml"))
)
# The cell context NEIS Intelligence reads for its AIB lens (R/dashboard/posture/posture_context.R): written beside the
# change data, where NEIS reads it (AIB_DATA_SOURCE), only for the shipped location; scripts/45 names it in the
# changes manifest. It carries the Explorer's labels: NEIS takes its vocabulary from here.
if (identical(normalizePath(out_dir, winslash = "/", mustWork = FALSE),
              normalizePath(file.path(repo_root, "dashboard", "public", "data", "posture"), winslash = "/", mustWork = FALSE))) {
  ctx_dir <- file.path(repo_root, "dashboard", "public", "data", "changes")
  dir.create(ctx_dir, recursive = TRUE, showWarnings = FALSE)
  ctx_labels <- cl_cfg$labels
  ctx <- posture_context_doc(tbl, techs = unlist(core$meta$techs), stage_display = stage_display, thresholds = core$meta$thresholds,
                             labels = ctx_labels, created = created, git_commit = git_commit, core_file = core_file$file,
                             id_prefix = cl_cfg$assessment_id_prefix %||% "aib:posture")
  ctx_txt <- to_json(ctx)
  unlink(list.files(ctx_dir, pattern = "^cell-context[.].*[.]json$", full.names = TRUE))
  writeLines(ctx_txt, file.path(ctx_dir, sprintf("cell-context.%s.json", md5_8(ctx_txt))), useBytes = TRUE)
}
manifest <- list(
  schema = POSTURE_SCHEMA, schema_version = POSTURE_SCHEMA_VERSION, created = created, git_commit = git_commit,
  core = core_file$file, core_bytes = core_file$bytes, signals = signals_file$file,
  details = stats::setNames(lapply(details, function(d) d$file), isos),
  counts = list(countries = length(isos), cells = length(core$cells$p), division_nodes = length(core$division$t),
                choices = as.list(table(factor(tbl$strategic_choice[!is.na(tbl$strategic_choice)],
                                               c("secure", "preserve", "catch_up", "partner", "deploy_high", "deploy_medium", "deploy_low", "watch", "not_assessed"))))),
  stamps = change_stamps
)
writeLines(to_json(manifest), file.path(out_dir, "manifest.json"), useBytes = TRUE)
message("Posture bundle (schema ", POSTURE_SCHEMA_VERSION, "): ", length(isos), " countries, ", format(length(core$cells$p), big.mark = ","),
        " cells, core ", round(core_file$bytes / 1024), " kB, largest detail ", round(max(detail_bytes) / 1024), " kB, written to ", out_dir)

# The change layer: archive this bundle as a posture vintage and rebuild what changed (scripts/45). Only for the
# shipped location; --no-vintages skips it.
default_out <- normalizePath(file.path(repo_root, "dashboard", "public", "data", "posture"), winslash = "/", mustWork = FALSE)
if (!"--no-vintages" %in% args && identical(normalizePath(out_dir, winslash = "/", mustWork = FALSE), default_out)) {
  status <- system2(file.path(R.home("bin"), "Rscript"),
                    c(change_qpath(file.path(repo_root, "scripts", "45_build_posture_vintages.R")), "--include-worktree"))
  if (!identical(as.integer(status), 0L)) warning("scripts/45_build_posture_vintages.R failed (status ", status, "): the change bundle is stale.")
}
