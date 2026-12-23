# Industrial Policy Institutional Atlas: offline explorer (US default; --country aus) (docs/institutional_atlas/README.md).
#
# Embeds outputs/institutional_atlas/atlas_bundle.json (from scripts/71) into the self-contained template
# scripts/utils/atlas_explorer_template.html and writes outputs/institutional_atlas/explorer.html. Opens with no network.
# Views: coverage and verification overview, institutions, authorities, programs, committees, matrices (click a cell
# for the programs and authorities behind it), preset queries.
#
# Usage: Rscript scripts/72_build_atlas_explorer.R [--country aus]

local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]), winslash = "/")) else "scripts"
  source(file.path(here, "utils", "institutional_atlas_io.R"), local = FALSE)
})
repo_root <- ia_find_root()
ia_apply_country_arg(commandArgs(trailingOnly = TRUE))
paths <- ia_paths(repo_root)
json_path <- file.path(paths$out, "atlas_bundle.json")
if (!file.exists(json_path)) stop("Run scripts/71_build_institutional_atlas.R first (", json_path, " missing).")
json <- paste(readLines(json_path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
json <- gsub("</", "<\\/", json, fixed = TRUE)
tpl <- paste(readLines(file.path(repo_root, "scripts", "utils", "atlas_explorer_template.html"), warn = FALSE,
                       encoding = "UTF-8"), collapse = "\n")
parts <- strsplit(tpl, "__ATLAS_JSON__", fixed = TRUE)[[1]]
ttl <- jsonlite::fromJSON(json_path, simplifyVector = FALSE)$meta$country$atlas_title
if (length(ttl)) parts[1] <- sub("<title>[^<]*</title>", paste0("<title>", ttl, "</title>"), parts[1])
if (length(parts) != 2) stop("Template must contain exactly one __ATLAS_JSON__ placeholder.")
out <- file.path(paths$out, "explorer.html")
con <- file(out, open = "w", encoding = "UTF-8")
writeLines(c(parts[1], json, parts[2]), con, sep = "")
close(con)
cat("Wrote ", out, " (", round(file.size(out) / 1024), " kB)\n", sep = "")
