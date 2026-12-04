# 2026 Year in Review: list the files the published gallery (publish/index.html) needs, as a JSON map
# {"published/path": "source/path"} for the Artifact `files` parameter. Paths are relative to the project folder.
#
#   Rscript charts/2026_year_in_review/scripts/92_stage_publish.R    -> publish/files.json
#
# Published set: every chart's white and navy PNG and its CSV, the three Markdown documents and data/sources.csv
# (SVG and PDF stay in the repository folder to keep the publish under the 255-file limit).

fa <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
yir_dir <- normalizePath(file.path(dirname(sub("^--file=", "", fa[1])), ".."), winslash = "/")
html <- paste(readLines(file.path(yir_dir, "publish", "index.html"), warn = FALSE), collapse = "\n")
refs <- unique(regmatches(html, gregexpr('(?<=(src|href)=")[^"#:]+(?=")', html, perl = TRUE))[[1]])
refs <- refs[!grepl("^(https?|mailto):", refs)]
missing <- refs[!file.exists(file.path(yir_dir, refs))]
if (length(missing)) stop("Referenced but missing: ", paste(missing, collapse = ", "))
files <- stats::setNames(as.list(refs), refs)
jsonlite::write_json(files, file.path(yir_dir, "publish", "files.json"), auto_unbox = TRUE, pretty = TRUE)
sz <- sum(file.info(file.path(yir_dir, refs))$size) / 1e6
message(sprintf("%d files, %.1f MB -> publish/files.json", length(refs), sz))
