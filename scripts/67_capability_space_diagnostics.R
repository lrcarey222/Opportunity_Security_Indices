# Industrial Capability Space: run every diagnostic (brief Outputs A-I) in dependency order, each in its own
# R process (the industry and networks steps read multi-million-row observation files; separate processes keep
# peak memory bounded).
#
#   diag_industry.R     A industrial transformation, G competitive exposure
#   diag_occupations.R  C occupational profile, occupational methods of E, scored capability-occupation
#                       concordance (outputs/capability_space/tables/capability_concordances_scored.csv)
#   diag_networks.R     D innovation profile, F production network, patent / I-O / co-location methods of E,
#                       E method agreement (needs the occupational files, so it runs after diag_occupations)
#   diag_registry.R     B capability map, H evidence inventory, I preservation matrix
#
# Outputs: outputs/capability_space/diagnostics/<letter>_<name>/ (each with a README.md where written).
# Prerequisites: the fetchers (scripts/capability_space/fetch_*.R), scripts/50 (Evidence Base) and scripts/66.
# Usage: Rscript scripts/67_capability_space_diagnostics.R [--only=industry,occupations,networks,registry]

local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]), winslash = "/")) else "scripts"
  source(file.path(here, "utils", "capability_space_io.R"), local = FALSE)
})
root <- cs_find_root()
steps <- c("industry", "occupations", "networks", "registry")
arg <- grep("^--only=", commandArgs(trailingOnly = TRUE), value = TRUE)
if (length(arg)) {
  want <- strsplit(sub("^--only=", "", arg), ",")[[1]]
  bad <- setdiff(want, steps)
  if (length(bad)) stop("Unknown step(s): ", paste(bad, collapse = ", "))
  steps <- steps[steps %in% want]
}
rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
status <- integer(0)
for (s in steps) {
  f <- file.path(root, "scripts", "capability_space", paste0("diag_", s, ".R"))
  cat(sprintf("\n=== %s (%s) ===\n", s, format(Sys.time(), "%H:%M:%S")))
  rc <- system2(rscript, shQuote(f))
  status[s] <- rc
  if (rc != 0) cat(sprintf("!! %s exited with status %d\n", s, rc))
}
cat("\nDiagnostics:", paste(sprintf("%s=%s", names(status), ifelse(status == 0, "ok", "FAILED")), collapse = ", "), "\n")
if (any(status != 0)) quit(status = 1)
