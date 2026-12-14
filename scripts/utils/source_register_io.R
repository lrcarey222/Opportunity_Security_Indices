# File IO for the source register (pure logic: R/sources/source_register.R).
#
# Shared by scripts/03_build_source_register.R and tests/testthat/test-source-register.R, so the
# committed docs/source_register.csv and the in-test rebuild can never disagree.

source_register_config_path <- function(repo_root) {
  file.path(repo_root, "config", "source_register.yml")
}

source_register_output_path <- function(repo_root) {
  file.path(repo_root, "docs", "source_register.csv")
}

# Project registers: any data/sources.csv under charts/ or docs/. Per-family files
# (sources_<family>.csv) are inputs to a project's own merged sources.csv and are skipped.
source_register_project_files <- function(repo_root) {
  roots <- file.path(repo_root, c("charts", "docs"))
  roots <- roots[dir.exists(roots)]
  if (length(roots) == 0) return(character())
  files <- unlist(lapply(roots, list.files, pattern = "^sources\\.csv$", recursive = TRUE, full.names = TRUE))
  files <- gsub("\\\\", "/", files)
  files <- files[basename(dirname(files)) == "data"]
  sort(unique(files))
}

source_register_rel <- function(path, repo_root) {
  root <- gsub("\\\\", "/", normalizePath(repo_root, winslash = "/", mustWork = TRUE))
  path <- gsub("\\\\", "/", normalizePath(path, winslash = "/", mustWork = FALSE))
  sub(paste0("^", gsub("([.|()\\^{}+$*?\\[\\]])", "\\\\\\1", root), "/?"), "", path)
}

read_source_register_config <- function(path) {
  if (!file.exists(path)) return(list())
  doc <- yaml::read_yaml(path)
  if (is.null(doc$sources)) list() else doc$sources
}

read_project_register <- function(path) {
  utils::read.csv(path, colClasses = "character", na.strings = c("", "NA"), check.names = FALSE, encoding = "UTF-8")
}

# The combined register for a checkout. Needs scripts/utils/raw_inputs.R and
# R/sources/source_register.R sourced.
build_source_register <- function(repo_root) {
  manifest <- read_raw_inputs_manifest(raw_inputs_manifest_path(repo_root))
  parts <- list(
    source_register_from_manifest(manifest),
    source_register_from_entries(read_source_register_config(source_register_config_path(repo_root)))
  )
  for (f in source_register_project_files(repo_root)) {
    rel <- source_register_rel(f, repo_root)
    parts[[length(parts) + 1L]] <- source_register_from_project(
      read_project_register(f),
      project_dir = dirname(dirname(rel)),
      origin = rel
    )
  }
  combine_source_registers(parts)
}

# Manifest patterns, so the drift check counts vintage-named files as registered.
source_register_raw_patterns <- function(repo_root) {
  manifest <- read_raw_inputs_manifest(raw_inputs_manifest_path(repo_root))
  pats <- vapply(manifest, function(e) e$pattern, character(1))
  unname(pats[!is.na(pats)])
}

# Names under data/raw that are bookkeeping, not sources. `_archive/` holds files moved out of use
# (each subfolder has a README saying what superseded them), so the check leaves it alone.
SOURCE_REGISTER_RAW_IGNORE <- c(
  "README.md", "raw_inputs_resolved.yml", ".gitkeep", "desktop.ini", "Thumbs.db", "_archive"
)

write_source_register_csv <- function(register, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(register, path, row.names = FALSE, na = "", fileEncoding = "UTF-8")
}
