# Industrial Policy Institutional Atlas: query CLI (US default; add --country aus for Australia).
#
# Usage:
#   Rscript scripts/74_query_institutional_atlas.R --list
#   Rscript scripts/74_query_institutional_atlas.R --preset critical_minerals_processing_finance [--csv out.csv]
#   Rscript scripts/74_query_institutional_atlas.R --preset all
#   Rscript scripts/74_query_institutional_atlas.R --sector batteries [--stage Refining] [--role financier]
#   Rscript scripts/74_query_institutional_atlas.R --institution doe_lpo
# Results describe formal authority and documented use; they are not assessments of adequacy.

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
arg <- function(k) if (k %in% args) args[which(args == k) + 1] else NULL
if ("--list" %in% args || !length(args)) {
  cat("Presets:\n"); for (n in names(IA_QUERY_PRESETS)) cat(sprintf("  %-38s %s\n", n, IA_QUERY_PRESETS[[n]])); quit(status = 0)
}
inp <- ia_read_inputs(repo_root)
ia_set_country_options(inp$vocab)
comp <- ia_compile(inp)
comp$registry_funding <- ia_registry_funding(inp$programs, comp$xw$program_appropriations)
fiscal <- ia_program_fiscal(comp, inp$fedspend, inp$ledger)
observed <- ia_observed_cells(fiscal, comp$country)
show <- function(res, title) {
  cat("\n== ", title, " (", nrow(res), " rows) ==\n", sep = "")
  if (nrow(res)) print(utils::head(res, 50), right = FALSE, row.names = FALSE)
  out <- arg("--csv"); if (!is.null(out)) ia_write_csv(res, out)
}
if (!is.null(arg("--preset"))) {
  ps <- if (arg("--preset") == "all") names(IA_QUERY_PRESETS) else arg("--preset")
  for (p in ps) show(ia_query_preset(p, comp, observed, fiscal), IA_QUERY_PRESETS[[p]])
} else if (!is.null(arg("--sector"))) {
  cells <- ia_q_program_cells(comp, sector = arg("--sector"), stages = arg("--stage"), include_observed = TRUE, observed = observed)
  roles <- if (is.null(arg("--role"))) IA_DELIVERY_ROLES else arg("--role")
  show(ia_q_summarise(cells, ia_q_roles(comp, unique(cells$program_id), roles), comp), sprintf("Institutions for sector %s", arg("--sector")))
} else if (!is.null(arg("--institution"))) {
  id <- arg("--institution")
  r <- comp$xw$institution_program_role[comp$xw$institution_program_role$actor_id == id, c("program_id", "role", "verification_status")]
  r$program <- comp$registries$programs$name[match(r$program_id, comp$registries$programs$program_id)]
  show(r, sprintf("Programs and roles of %s", id))
  a <- comp$xw$institution_authority[comp$xw$institution_authority$institution_id == id, c("authority_id", "relation", "delegation_citation")]
  show(a, sprintf("Authorities of %s", id))
}
