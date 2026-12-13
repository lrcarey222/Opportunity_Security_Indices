# NEIS Industrial Policy Evidence Base: research interface (docs/evidence_base/README.md).
#
# Embeds outputs/evidence_base/evidence_base.json (from scripts/50) into the self-contained HTML template
# scripts/utils/evidence_explorer_template.html and writes outputs/evidence_base/explorer.html. No network access is
# needed to open it. Views: evidence map, instrument profiles, query, interactions, sequencing, sector profiles,
# context and transferability, institutions, interoperability, claim tracker, research gaps, parameters, studies.
#
# Usage: Rscript scripts/52_build_evidence_explorer.R

local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]), winslash = "/")) else "scripts"
  source(file.path(here, "utils", "evidence_base_io.R"), local = FALSE)
})
repo_root <- eb_find_root()
paths <- eb_paths(repo_root)
json_path <- file.path(paths$out, "evidence_base.json")
if (!file.exists(json_path)) stop("Run scripts/50_build_evidence_base.R first (", json_path, " missing).")
json <- paste(readLines(json_path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
json <- gsub("</", "<\\/", json, fixed = TRUE)  # keep the JSON from closing the <script> element
tpl <- paste(readLines(file.path(repo_root, "scripts", "utils", "evidence_explorer_template.html"), warn = FALSE,
                       encoding = "UTF-8"), collapse = "\n")
parts <- strsplit(tpl, "__EVIDENCE_JSON__", fixed = TRUE)[[1]]
if (length(parts) != 2) stop("Template must contain exactly one __EVIDENCE_JSON__ placeholder.")
out <- file.path(paths$out, "explorer.html")
con <- file(out, open = "w", encoding = "UTF-8")
writeLines(c(parts[1], json, parts[2]), con, sep = "")
close(con)
cat("Wrote ", out, " (", round(file.size(out) / 1024), " kB)\n", sep = "")
