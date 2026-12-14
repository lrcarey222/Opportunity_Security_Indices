# Industrial Policy Strength: compare methodology 0.9.0 with 0.10.0 on every country set, and attribute the change.
#
# Reads the 0.9.0 cell scores written by scripts/44 on main (a copy of data/processed/industrial_policy/ from a 0.9.0
# run), scores every set with the current (0.10.0) engine under variants that switch one 0.10.0 element back at a time,
# and writes the comparison tables. Nothing here feeds a production output.
#
# Variants (methodology.yml `revision` switches, set in memory only):
#   v1_delivery   0.10.0 policy score (delivery restructure) with 0.9.0 maturity handling and noisy-OR
#   v2a_no_maturity_term  v1 without the 0.9.0 maturity sub-score, cap and context-fit term, diagnostic rules off (factor 1)
#   v2_diagnosis  v2a + the diagnostic rules (maturity, frontier maturity and position make constraints less binding)
#   v3_full       v2 + max within a constraint (= methodology 0.10.0 as configured)
#   s_factor_050  v3 with diagnostic less_binding_factor 0.5 (sensitivity)
#   s_factor_000  v3 with diagnostic less_binding_factor 0 (a less-binding constraint stops binding; sensitivity)
#
# usage:
#   OPSI_IPS_BASELINE_DIR=<0.9.0 processed dir> OPSI_IPS_NEED_TABLE=<strategic_position_tbl.csv> \
#     Rscript scripts/61_compare_ips_methodologies.R [--sets us_pilot,jpn,...]
# writes outputs/ips_method_comparison/{cell_comparison,country_summary,set_assessments,diagnosis_log}.csv
# (OPSI_IPS_CMP_OUT names another folder under outputs/, so several processes can each run a subset of sets)

local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]), winslash = "/")) else "scripts"
  repo_root <<- normalizePath(file.path(here, ".."), winslash = "/")
})
source(file.path(repo_root, "scripts", "utils", "industrial_policy_io.R"))
ips_source_engine(repo_root)

args <- commandArgs(trailingOnly = TRUE)
all_sets <- c("us_pilot", "arg", "aus", "bra", "can", "chn", "deu", "fra", "gbr", "idn", "ind", "ita", "jpn", "kor", "mex",
              "rus", "sau", "tur", "zaf")
sets <- if ("--sets" %in% args) strsplit(args[which(args == "--sets") + 1L], ",", fixed = TRUE)[[1]] else all_sets
base_dir <- Sys.getenv("OPSI_IPS_BASELINE_DIR")
if (!nzchar(base_dir) || !dir.exists(base_dir)) stop("Set OPSI_IPS_BASELINE_DIR to a copy of the 0.9.0 data/processed/industrial_policy/.", call. = FALSE)

onto <- ips_read_config(repo_root)
ips_check_ontology(onto)
ips_check_version(onto, ips_config_fingerprint(repo_root))
need_tbl <- ips_read_aib_need(Sys.getenv("OPSI_IPS_NEED_TABLE"))
ref <- file.path(repo_root, "data", "reference", "industrial_policy")

variant <- function(name) {
  o <- onto
  rv <- o$methodology$revision
  if (name == "v1_delivery") { rv$maturity_mode <- "instrument_fit"; rv$combine_within_constraint <- "noisy_or" }
  if (name == "v2a_no_maturity_term") { rv$combine_within_constraint <- "noisy_or"; o$methodology$diagnosis$less_binding_factor <- 1 }
  if (name == "v2_diagnosis") { rv$combine_within_constraint <- "noisy_or" }
  if (name == "s_factor_050") o$methodology$diagnosis$less_binding_factor <- 0.5
  if (name == "s_factor_000") o$methodology$diagnosis$less_binding_factor <- 0
  o$methodology$revision <- rv
  o
}
variants <- c("v1_delivery", "v2a_no_maturity_term", "v2_diagnosis", "v3_full", "s_factor_050", "s_factor_000")
ontos <- setNames(lapply(variants, variant), variants)

cell_rows <- list(); assess_rows <- list(); diag_rows <- list()
for (s in sets) {
  message(sprintf("%s %s", format(Sys.time(), "%H:%M:%S"), s))
  records <- ips_read_records(file.path(ref, s, "records.yml"), onto)
  contexts <- ips_attach_partners(ips_read_contexts(file.path(ref, s, "contexts.csv"), onto, need_tbl), ref, onto)
  base <- utils::read.csv(file.path(base_dir, s, "cell_scores.csv"), stringsAsFactors = FALSE, na.strings = c("", "NA"))
  key <- function(d) paste(d$country, d$tech, d$stage, sep = "|")
  out <- data.frame(country = vapply(contexts, `[[`, character(1), "country"), tech = vapply(contexts, `[[`, character(1), "tech"),
                    stage = vapply(contexts, `[[`, character(1), "stage"), stringsAsFactors = FALSE)
  out$maturity <- vapply(contexts, function(x) x$maturity %||% NA_character_, character(1))
  out$competitive_position <- vapply(contexts, function(x) ips_cell_position(x, onto), character(1))
  out$frontier_maturity <- vapply(contexts, function(x) x$frontier_maturity %||% NA_character_, character(1))
  out$strength_090 <- base$strength[match(key(out), key(base))]
  out$n_records <- base$n_records[match(key(out), key(base))]
  for (v in variants) {
    cells <- lapply(contexts, ips_score_cell, records = records, onto = ontos[[v]])
    out[[paste0("strength_", v)]] <- vapply(cells, function(cl) cl$summary$strength %||% NA_real_, numeric(1))
    if (v == "v3_full") {
      out$gateway_capped_v3 <- vapply(cells, function(cl) isTRUE(cl$summary$gateway_capped), logical(1))
      out$competitiveness_class_090 <- base$competitiveness_class[match(key(out), key(base))]
      out$competitiveness_class_v3 <- vapply(cells, function(cl) cl$gap$competitiveness_class %||% NA_character_, character(1))
      assess_rows[[s]] <- do.call(rbind, lapply(cells, function(cl) {
        sm <- cl$summary
        data.frame(country = cl$cell$country, tech = cl$cell$tech, stage = cl$cell$stage, strength = sm$strength %||% NA_real_,
                   n_records = sm$n_records %||% 0L,
                   coherence_class = sm$coherence_class %||% NA_character_, n_conflicts_documented = sm$n_conflicts_documented %||% 0L,
                   n_conflicts_hypothesised = sm$n_conflicts_hypothesised %||% 0L, n_overlaps = sm$n_overlaps %||% 0L,
                   gateway_requirements = sm$n_requirements %||% 0L, gateway_unmet = sm$n_unmet %||% 0L,
                   gateway_unknown = sm$n_unknown %||% 0L, unmet_requirements = sm$unmet %||% "",
                   interop_class = sm$interop_class %||% NA_character_, n_may_undermine = sm$n_may_undermine %||% 0L,
                   n_may_reinforce = sm$n_may_reinforce %||% 0L,
                   evidence_share_favourable_only = sm$coverage_share_favourable_only %||% NA_real_,
                   evidence_share_contested_or_negative = sm$coverage_share_contested_or_negative %||% NA_real_,
                   evidence_share_gap_or_theory = sum(c(sm$coverage_share_evidence_gap, sm$coverage_share_theory_only), na.rm = TRUE),
                   stringsAsFactors = FALSE)
      }))
      diag_rows[[s]] <- do.call(rbind, lapply(cells, function(cl) if (is.null(cl$diagnosis) || !nrow(cl$diagnosis)) NULL else
        cbind(data.frame(country = cl$cell$country, tech = cl$cell$tech, stage = cl$cell$stage, stringsAsFactors = FALSE), cl$diagnosis)))
    }
  }
  cell_rows[[s]] <- out
}
cmp <- do.call(rbind, cell_rows); rownames(cmp) <- NULL
cmp$delta_total <- cmp$strength_v3_full - cmp$strength_090
cmp$delta_delivery <- cmp$strength_v1_delivery - cmp$strength_090
cmp$delta_maturity_term <- cmp$strength_v2a_no_maturity_term - cmp$strength_v1_delivery
cmp$delta_reweighting <- cmp$strength_v2_diagnosis - cmp$strength_v2a_no_maturity_term
cmp$delta_diagnosis <- cmp$strength_v2_diagnosis - cmp$strength_v1_delivery
cmp$delta_max_within <- cmp$strength_v3_full - cmp$strength_v2_diagnosis

summ <- do.call(rbind, lapply(split(cmp, cmp$country), function(d) {
  r <- d[!is.na(d$strength_090), ]
  data.frame(country = d$country[1], cells = nrow(d), cells_with_records = sum(r$n_records > 0, na.rm = TRUE),
             mean_090 = mean(r$strength_090), mean_v1 = mean(r$strength_v1_delivery), mean_v2 = mean(r$strength_v2_diagnosis),
             mean_v3 = mean(r$strength_v3_full), mean_f050 = mean(r$strength_s_factor_050), mean_f000 = mean(r$strength_s_factor_000),
             mean_delta_delivery = mean(r$delta_delivery), mean_delta_maturity_term = mean(r$delta_maturity_term),
             mean_delta_reweighting = mean(r$delta_reweighting), mean_delta_diagnosis = mean(r$delta_diagnosis),
             mean_delta_max_within = mean(r$delta_max_within),
             cells_up_5 = sum(r$delta_total >= 5), cells_down_5 = sum(r$delta_total <= -5),
             competitiveness_class_changed = sum(r$competitiveness_class_090 != r$competitiveness_class_v3, na.rm = TRUE),
             stringsAsFactors = FALSE)
}))
summ$rank_090 <- rank(-summ$mean_090, ties.method = "min"); summ$rank_v3 <- rank(-summ$mean_v3, ties.method = "min")

od <- file.path(repo_root, "outputs", Sys.getenv("OPSI_IPS_CMP_OUT", "ips_method_comparison"))  # override to run sets in parallel
dir.create(od, recursive = TRUE, showWarnings = FALSE)
w <- function(x, f) utils::write.csv(x, file.path(od, f), row.names = FALSE, na = "")
w(cmp, "cell_comparison.csv"); w(summ[order(summ$rank_v3), ], "country_summary.csv")
w(do.call(rbind, assess_rows), "set_assessments.csv"); w(do.call(rbind, diag_rows), "diagnosis_log.csv")
message(sprintf("Wrote %d cells for %d sets to %s", nrow(cmp), length(sets), od))
