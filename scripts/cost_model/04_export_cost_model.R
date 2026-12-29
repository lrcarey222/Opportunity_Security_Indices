# Export what the test page /lab/cost-evidence shows of the cost model.
#
# Inputs (repo-relative): data/reference/cost_model/iea_cost_shares.csv, company_cost_shares.csv, locations.csv,
#   parameters.csv, test_summary.csv and test_comparisons.csv (written by 02_test_model.R) and the same two in run_1/ and
#   run_2/ (the earlier runs, kept as they were); config/cost_model.yml.
# Output: dashboard/public/data/cost-evidence/cost-model.json. A standalone file: it is in no bundle manifest, so it does
#   not change the review release id, and no score or choice reads it.
# Usage: Rscript scripts/cost_model/04_export_cost_model.R

suppressMessages({ library(jsonlite); library(yaml) })
repo_root <- normalizePath(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])), "..", ".."), winslash = "/")
p <- function(...) file.path(repo_root, ...)
source(p("R", "cost_model", "cost_model.R"))
source(p("R", "cost_model", "cost_model_bundle.R"))
source(p("scripts", "cost_model", "read_inputs.R"))

m <- cm_read_inputs(p)
stored <- function(r, name) cm_read_table(p("data", "reference", "cost_model", r$results, name))
results <- lapply(m$cfg$test$runs, function(r) list(summary = stored(r, "test_summary.csv"), comparisons = stored(r, "test_comparisons.csv")))
bundle <- cm_bundle(m$shares, results, m$cfg)
out <- p("dashboard", "public", "data", "cost-evidence", "cost-model.json")
con <- file(out, open = "wb")   # LF on every platform
writeLines(enc2utf8(jsonlite::toJSON(bundle, auto_unbox = TRUE, na = "null", null = "null", digits = NA, pretty = TRUE)), con, sep = "\n", useBytes = TRUE)
close(con)
message(sprintf("Cost model: %d products, %d test runs, no estimates -> %.0f KB", length(bundle$makeup), length(bundle$runs), file.size(out) / 1024))
for (x in bundle$makeup) message(sprintf("  %-28s materials %3.0f  energy %3.0f  labour %3.0f  plant %3.0f  other %3.0f", x$label, x$materials, x$energy, x$labour, x$plant, x$other))
