# Build docs/source_register.csv: one row per external source the repository uses.
#
# Combines config/raw_inputs_manifest.yml (pipeline files), config/source_register.yml (folder,
# chart-only and branch-only sources) and every <project>/data/sources.csv under charts/ or docs/.
# Then checks the local raw-data folder for top-level files or folders no row accounts for.
#
# Usage:
#   Rscript scripts/03_build_source_register.R            # write the CSV, report gaps
#   Rscript scripts/03_build_source_register.R --strict   # also exit 1 on errors or unregistered raw data
#
# The raw-data folder is OPSI_RAW_DIR when set, else <repo>/data/raw. A missing folder skips the check.

args <- commandArgs(trailingOnly = TRUE)
strict <- "--strict" %in% args

script_dir <- local({
  fa <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(fa) > 0) dirname(normalizePath(sub("^--file=", "", fa[1]), mustWork = FALSE)) else getwd()
})
repo_root <- normalizePath(file.path(script_dir, ".."), winslash = "/", mustWork = TRUE)
if (!file.exists(file.path(repo_root, "scripts", "utils", "raw_inputs.R"))) {
  repo_root <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
}

source(file.path(repo_root, "scripts", "utils", "raw_inputs.R"))
source(file.path(repo_root, "R", "sources", "source_register.R"))
source(file.path(repo_root, "scripts", "utils", "source_register_io.R"))

register <- build_source_register(repo_root)
out_path <- source_register_output_path(repo_root)
write_source_register_csv(register, out_path)

message("Wrote ", out_path, " (", nrow(register), " sources)")
for (s in c(SOURCE_STATUS, NA)) {
  n <- if (is.na(s)) sum(is.na(register$status)) else sum(register$status %in% s)
  if (n > 0) message("  ", if (is.na(s)) "(no status)" else s, ": ", n)
}

issues <- validate_source_register(register)
errors <- issues[issues$severity == "error", , drop = FALSE]
warnings <- issues[issues$severity == "warning", , drop = FALSE]
if (nrow(errors) > 0) {
  message("\nErrors:\n", paste0("  - ", errors$source_id, ": ", errors$issue, collapse = "\n"))
}
if (nrow(warnings) > 0) {
  tally <- sort(table(warnings$issue), decreasing = TRUE)
  message("\nCuration gaps (warnings):\n", paste0("  - ", names(tally), ": ", as.integer(tally), collapse = "\n"))
}

raw_dir <- Sys.getenv("OPSI_RAW_DIR", file.path(repo_root, "data", "raw"))
unregistered <- character()
if (dir.exists(raw_dir) && length(list.files(raw_dir)) > 0) {
  unregistered <- unregistered_raw_entries(
    list.files(raw_dir, all.files = FALSE, no.. = TRUE),
    register,
    patterns = source_register_raw_patterns(repo_root),
    ignore = SOURCE_REGISTER_RAW_IGNORE
  )
  if (length(unregistered) > 0) {
    message(
      "\n", length(unregistered), " entr(ies) in ", raw_dir, " have no register row:\n",
      paste0("  - ", unregistered, collapse = "\n"),
      "\nAdd each to config/source_register.yml (or the manifest, if the pipeline reads it),",
      "\nor move a leftover to data/raw/_archive/<label>/ with a README saying what superseded it."
    )
  } else {
    message("\nEvery entry in ", raw_dir, " is registered.")
  }
} else {
  message("\nNo raw-data folder at ", raw_dir, "; skipped the unregistered-data check.")
}

if (strict && (nrow(errors) > 0 || length(unregistered) > 0)) {
  quit(status = 1)
}
