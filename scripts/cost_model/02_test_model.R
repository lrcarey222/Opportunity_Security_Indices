# Test the cost model against published costs, as set in config/cost_model.yml, and say which groups pass.
#
# Inputs (repo-relative): data/reference/cost_model/iea_cost_shares.csv, company_cost_shares.csv, locations.csv,
#   parameters.csv and secondary_checks.csv; data/reference/cost_evidence/cost_evidence.csv (the published costs);
#   config/cost_model.yml, config/cost_evidence.yml (the bands).
# Outputs: data/reference/cost_model/test_summary.csv (each group and version against the four marks), test_comparisons.csv
#   (every published gap beside the model's), test_secondary.csv (checks that do not count).
# Usage: Rscript scripts/cost_model/02_test_model.R

suppressMessages(library(yaml))
repo_root <- normalizePath(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])), "..", ".."), winslash = "/")
p <- function(...) file.path(repo_root, ...)
source(p("R", "cost_evidence", "cost_evidence.R"))
source(p("R", "cost_model", "cost_model.R"))
source(p("scripts", "cost_model", "read_inputs.R"))

m <- cm_read_inputs(p)
cfg <- m$cfg
all_d <- cm_comparisons(m$evidence, cfg)
unknown <- setdiff(all_d$economy, names(cfg$matching$economies))
if (length(unknown)) stop("economy with no match in config/cost_model.yml: ", paste(unknown, collapse = ", "))
all_d$has_model <- all_d$product %in% names(cfg$products)

write_out <- function(d, name) {
  con <- file(p("data", "reference", "cost_model", name), open = "wb"); on.exit(close(con))
  utils::write.csv(d, con, row.names = FALSE, na = "", eol = "\n")
}

comparisons <- do.call(rbind, lapply(CM_VERSIONS, function(v) {
  d <- all_d[all_d$has_model, ]
  d$version <- v
  d$estimate <- vapply(seq_len(nrow(d)), function(i) cm_gap(m$shares, cfg$products[[d$product[i]]], unlist(cfg$matching$economies[[d$economy[i]]]), m$ratios_for(v)), numeric(1))
  d
}))
comparisons$simple_rule <- cm_simple_rule(all_d)[match(comparisons$row_id, all_d$row_id)]

summary <- do.call(rbind, lapply(CM_VERSIONS, function(v) do.call(rbind, lapply(unique(comparisons$product_group), function(g) {
  d <- comparisons[comparisons$version == v & comparisons$product_group == g, ]
  r <- cm_test(d, all_d, cfg$test$marks, m$bands, cfg$test$min_comparisons_per_group)
  get <- function(k) if (is.null(r[[k]])) NA else r[[k]]
  ch <- function(k) if (is.null(r$checks)) NA else r$checks[[k]]
  data.frame(group = g, version = v, comparisons = r$n, median_abs_error = get("median_abs_error"), publisher_disagreement = get("publisher_disagreement"),
             as_close_as_publishers = ch("as_close_as_publishers"), share_in_band_or_range = get("share_hit"), band_or_range = ch("band_or_range"),
             median_signed_error = get("median_signed_error"), no_lean = ch("no_lean"), model_error_where_simple = get("model_abs_error_where_simple"),
             simple_rule_error = get("simple_abs_error"), beats_simple_rule = ch("beats_simple_rule"), error_80 = get("error_80"), passed = r$passed)
}))))

sec <- m$secondary
sec$estimate <- vapply(seq_len(nrow(sec)), function(i) {
  ratios <- m$ratios_for(sec$version[i]); pr <- cfg$products[[sec$product[i]]]; eco <- strsplit(sec$economies[i], " ")[[1]]
  if (sec$kind[i] == "gap") return(cm_gap(m$shares, pr, eco, ratios))
  if (sec$kind[i] == "gap_parts_at_china_price") return(cm_gap_parts_at_china_price(m$shares, pr, eco, ratios))
  mean(vapply(eco, function(e) sum(cm_causes(m$shares, pr, e, ratios)[strsplit(sec$cause[i], "+", fixed = TRUE)[[1]]]), numeric(1)))
}, numeric(1))

num <- function(d) { i <- vapply(d, is.double, logical(1)); d[i] <- lapply(d[i], round, 3); d }
write_out(num(summary), "test_summary.csv")
write_out(num(comparisons[c("version", "row_id", "product_group", "product", "group", "economy", "publisher", "independent", "published", "estimate", "simple_rule")]), "test_comparisons.csv")
write_out(num(sec), "test_secondary.csv")

for (i in seq_len(nrow(summary))) with(summary[i, ], message(sprintf(
  "%-10s %-14s n=%d  median error %.1f (publishers %.1f)  in band or range %.0f%%  lean %+.1f  simple rule %.1f v model %.1f  -> %s",
  group, version, comparisons, median_abs_error, publisher_disagreement, 100 * share_in_band_or_range, median_signed_error, simple_rule_error, model_error_where_simple,
  if (passed) "PASS" else "fail")))
