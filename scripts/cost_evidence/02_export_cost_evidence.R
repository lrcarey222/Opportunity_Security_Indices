# Export the cost evidence table for the test page /lab/cost-evidence.
#
# Inputs (repo-relative): data/reference/cost_evidence/cost_evidence.csv (hand-kept, one row per published figure),
#   config/cost_evidence.yml (products, sources, reading rules), data/reference/handbook/iea_etp_2026_extract.csv
#   (China's share of world capacity).
# Output: dashboard/public/data/cost-evidence/cost-evidence.json. A standalone file: it is in no bundle manifest, so it
#   does not change the review release id, and no score or choice reads it.
# Usage: Rscript scripts/cost_evidence/02_export_cost_evidence.R

suppressMessages({ library(jsonlite); library(yaml) })
repo_root <- normalizePath(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])), "..", ".."), winslash = "/")
p <- function(...) file.path(repo_root, ...)
source(p("R", "cost_evidence", "cost_evidence.R"))

read_table <- function(path) utils::read.csv(path, stringsAsFactors = FALSE, na.strings = c("", "NA"), encoding = "UTF-8")
rows <- read_table(p("data", "reference", "cost_evidence", "cost_evidence.csv"))
cfg <- yaml::read_yaml(p("config", "cost_evidence.yml"))
etp <- read_table(p("data", "reference", "handbook", "iea_etp_2026_extract.csv"))

bundle <- ce_bundle(rows, cfg, etp)
out <- p("dashboard", "public", "data", "cost-evidence", "cost-evidence.json")
dir.create(dirname(out), showWarnings = FALSE, recursive = TRUE)
con <- file(out, open = "wb")   # LF on every platform
writeLines(enc2utf8(jsonlite::toJSON(bundle, auto_unbox = TRUE, na = "null", null = "null", digits = NA, pretty = TRUE)), con, sep = "\n", useBytes = TRUE)
close(con)

message(sprintf("Cost evidence: %d rows, %d products, %d sources -> %s (%.0f KB)", nrow(rows), length(bundle$products), length(bundle$sources),
                sub(paste0(repo_root, "/"), "", out, fixed = TRUE), file.size(out) / 1024))
for (x in bundle$products) {
  message(sprintf("  %-26s %s", x$label, paste(vapply(names(x$readings), function(g) {
    r <- x$readings[[g]]
    if (r$status == "not_measured") sprintf("%s -", g) else sprintf("%s %s %.0f..%.0f (%d)", g, r$status, r$low, r$high, r$n_publishers)
  }, character(1)), collapse = " | ")))
}
