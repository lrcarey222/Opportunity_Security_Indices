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
# Technologies (config/capability_space/module.yml technologies; per-diagnostic specs in
# config/capability_space/technologies/<id>/<step>.yml): auto (US auto/EV, the default) and grid (US grid
# equipment). Each diag script gets --technology=<id>; --technology=all runs every step for each technology in
# module.yml order (auto first).
# Outputs: auto -> outputs/capability_space/diagnostics/<letter>_<name>/; grid -> .../diagnostics/grid/<letter>_<name>/
# (each with a README.md where written).
# Prerequisites: the fetchers (scripts/capability_space/fetch_*.R), scripts/50 (Evidence Base) and scripts/66.
# Usage: Rscript scripts/67_capability_space_diagnostics.R [--only=industry,occupations,networks,registry]
#                                                          [--technology=auto|grid|all]

local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]), winslash = "/")) else "scripts"
  source(file.path(here, "utils", "capability_space_io.R"), local = FALSE)
})
root <- cs_find_root()
cfg <- cs_config(root)
steps <- c("industry", "occupations", "networks", "registry")
arg <- grep("^--only=", commandArgs(trailingOnly = TRUE), value = TRUE)
if (length(arg)) {
  want <- strsplit(sub("^--only=", "", arg), ",")[[1]]
  bad <- setdiff(want, steps)
  if (length(bad)) stop("Unknown step(s): ", paste(bad, collapse = ", "))
  steps <- steps[steps %in% want]
}
targ <- grep("^--technology=", commandArgs(trailingOnly = TRUE), value = TRUE)
techs <- if (length(targ)) sub("^--technology=", "", targ[1]) else "auto"
techs <- if (identical(techs, "all")) names(cfg$technologies) else strsplit(techs, ",")[[1]]
bad <- setdiff(techs, names(cfg$technologies))
if (length(bad)) stop("Unknown technology: ", paste(bad, collapse = ", "), " (module.yml technologies: ",
                      paste(names(cfg$technologies), collapse = ", "), ")")
rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
status <- integer(0)
for (tech in techs) for (s in steps) {
  f <- file.path(root, "scripts", "capability_space", paste0("diag_", s, ".R"))
  key <- if (length(techs) > 1) paste0(tech, ":", s) else s
  cat(sprintf("\n=== %s, technology %s (%s) ===\n", s, tech, format(Sys.time(), "%H:%M:%S")))
  rc <- system2(rscript, c(shQuote(f), paste0("--technology=", tech)))
  status[key] <- rc
  if (rc != 0) cat(sprintf("!! %s (%s) exited with status %d\n", s, tech, rc))
}
cat("\nDiagnostics:", paste(sprintf("%s=%s", names(status), ifelse(status == 0, "ok", "FAILED")), collapse = ", "), "\n")
if (any(status != 0)) quit(status = 1)
