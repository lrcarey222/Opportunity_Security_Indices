# Industrial Policy Strength: calibration (US pilot) and the effectiveness interface
# (docs/industrial-policy-strength-methodology.md, sections 12-13). Pure.
#
# The pilot compares algorithm scores with expert scores, sub-score by sub-score and cell by cell, to find
# which analytical assumption (a matrix value, a need weight, a materiality band, an aggregation rule) is
# wrong. Expert scores are evidence for calibration and falsification, not ground truth; US policy is not
# assumed to be well designed.

IPS_REVIEW_COLUMNS <- c(
  "review_id", "methodology_version", "level", "policy_id", "country", "tech", "stage", "item",
  "algorithm_score", "algorithm_max", "algorithm_confidence", "algorithm_reasoning",
  "expert_score", "expert_comments", "disagreement_reason", "recommended_adjustment",
  "review_status", "reviewer", "reviewed_on"
)

# The controlled vocabulary for why an expert disagrees; each points at the part of the system to adjust.
IPS_DISAGREEMENT_REASONS <- c(
  wrong_constraint_mapping = "The policy targets a different constraint than recorded",
  wrong_need_weight = "The cell's constraint need weights are wrong",
  wrong_fit_matrix_value = "A fit matrix value is wrong",
  wrong_maturity = "The cell's industrial maturity is wrong",
  wrong_materiality_threshold = "A materiality or coverage band is wrong",
  wrong_evidence = "The record's evidence is wrong or out of date",
  missing_evidence = "Evidence exists that the record lacks",
  aggregation_rule = "The cell aggregation rule gives the wrong answer",
  cap_rule = "A cap fired (or failed to fire) wrongly",
  other = "Other (explain in comments)"
)
IPS_REVIEW_STATUSES <- c("unreviewed", "in_review", "agreed", "disagreed", "resolved")

# One row per policy x cell x sub-score, plus a policy total and a cell total, ready for experts to fill.
ips_review_template <- function(cells, version) {
  rows <- list()
  for (cell in cells) {
    k <- cell$cell
    for (s in cell$policy_scores) {
      for (x in s$subscores) {
        rows[[length(rows) + 1]] <- data.frame(level = "subscore", policy_id = s$policy_id, country = k$country, tech = k$tech,
          stage = k$stage, item = x$id, algorithm_score = x$score, algorithm_max = x$max, algorithm_confidence = x$confidence,
          algorithm_reasoning = x$reasoning, stringsAsFactors = FALSE)
      }
      rows[[length(rows) + 1]] <- data.frame(level = "policy", policy_id = s$policy_id, country = k$country, tech = k$tech,
        stage = k$stage, item = "final_score", algorithm_score = s$final_score, algorithm_max = 100,
        algorithm_confidence = s$confidence, algorithm_reasoning = s$explanation, stringsAsFactors = FALSE)
    }
    if (identical(cell$status, "scored")) {
      rows[[length(rows) + 1]] <- data.frame(level = "cell", policy_id = NA_character_, country = k$country, tech = k$tech,
        stage = k$stage, item = "cell_strength", algorithm_score = cell$summary$strength, algorithm_max = 100,
        algorithm_confidence = cell$summary$confidence,
        algorithm_reasoning = sprintf("Need-weighted coverage of %d constraints by %d record(s).", nrow(cell$need), cell$summary$n_records),
        stringsAsFactors = FALSE)
    }
  }
  if (!length(rows)) return(as.data.frame(setNames(replicate(length(IPS_REVIEW_COLUMNS), character(0), simplify = FALSE), IPS_REVIEW_COLUMNS)))
  out <- do.call(rbind, rows)
  out$review_id <- sprintf("R%04d", seq_len(nrow(out)))
  out$methodology_version <- version
  out$expert_score <- NA_real_
  out$expert_comments <- NA_character_
  out$disagreement_reason <- NA_character_
  out$recommended_adjustment <- NA_character_
  out$review_status <- "unreviewed"
  out$reviewer <- NA_character_
  out$reviewed_on <- NA_character_
  out[, IPS_REVIEW_COLUMNS]
}

# Checks a filled review table; returns problems (character, empty = valid).
ips_validate_reviews <- function(reviews) {
  p <- character(0)
  miss <- setdiff(IPS_REVIEW_COLUMNS, names(reviews))
  if (length(miss)) return(paste("missing columns:", paste(miss, collapse = ", ")))
  bad <- setdiff(reviews$review_status[!is.na(reviews$review_status)], IPS_REVIEW_STATUSES)
  if (length(bad)) p <- c(p, paste("unknown review_status:", paste(bad, collapse = ", ")))
  bad <- setdiff(reviews$disagreement_reason[!is.na(reviews$disagreement_reason) & nzchar(reviews$disagreement_reason)], names(IPS_DISAGREEMENT_REASONS))
  if (length(bad)) p <- c(p, paste("unknown disagreement_reason:", paste(bad, collapse = ", ")))
  dis <- reviews$review_status %in% "disagreed" & (is.na(reviews$disagreement_reason) | !nzchar(reviews$disagreement_reason))
  if (any(dis)) p <- c(p, sprintf("%d disagreed row(s) without a disagreement_reason", sum(dis)))
  over <- !is.na(reviews$expert_score) & !is.na(reviews$algorithm_max) & (reviews$expert_score < 0 | reviews$expert_score > reviews$algorithm_max)
  if (any(over)) p <- c(p, sprintf("%d expert score(s) outside 0-max", sum(over)))
  p
}

# Agreement by item and by disagreement reason: n reviewed, mean absolute error as a share of max, share
# within `tolerance` (share of max). Rows without an expert score are ignored.
ips_compare_reviews <- function(reviews, tolerance = 0.15) {
  r <- reviews[!is.na(reviews$expert_score) & !is.na(reviews$algorithm_score), , drop = FALSE]
  if (!nrow(r)) return(list(by_item = NULL, by_reason = NULL, n = 0L))
  r$err <- (r$algorithm_score - r$expert_score) / r$algorithm_max
  by_item <- do.call(rbind, lapply(split(r, paste(r$level, r$item)), function(d) data.frame(
    level = d$level[1], item = d$item[1], n = nrow(d), mean_abs_error = mean(abs(d$err)), mean_bias = mean(d$err),
    within_tolerance = mean(abs(d$err) <= tolerance), stringsAsFactors = FALSE)))
  dr <- r[!is.na(r$disagreement_reason) & nzchar(r$disagreement_reason), , drop = FALSE]
  by_reason <- if (nrow(dr)) as.data.frame(table(reason = dr$disagreement_reason), stringsAsFactors = FALSE) else NULL
  list(by_item = by_item[order(-by_item$mean_abs_error), ], by_reason = by_reason, n = nrow(r))
}

# ---- Effectiveness (ex post): interface only ----------------------------------------------------------------------
# Policy Strength is an ex-ante judgement of design and force; effectiveness is what happened afterwards. They
# stay separate: nothing here feeds the strength score, and no causal effect is assigned in v0.1.

ips_effectiveness_placeholder <- function(onto) {
  em <- onto$effectiveness
  if (is.null(em)) return(NULL)
  data.frame(metric_id = em$metric_id, family = em$family, label = em$label, value = NA_real_, baseline = NA_real_,
             status = "not_assessed", candidate_source = em$candidate_source, stringsAsFactors = FALSE)
}

# ---- Sampled review pack -------------------------------------------------------------------------------------------
# Experts cannot review every row of the template (one row per policy x cell x sub-score), so the pack takes a
# deterministic sample (no random draw, so the same results always give the same pack):
#   * every cell score;
#   * policies: each cell's largest need-weighted contributor, every capped policy x cell score, and the top instance of
#     any instrument archetype not yet covered;
#   * for each sampled policy x cell, its final score and the sub-scores in `subscores` (default: the four Fit
#     sub-scores, materiality and certainty, where the judgement calls concentrate).
# Returns the template rows kept, with `sample_reason`.
ips_review_sample <- function(template, cells,
                              subscores = c("objective", "binding_constraint", "maturity", "supply_chain", "materiality", "certainty")) {
  key <- function(pid, ctry, tech, stage) paste(pid, ctry, tech, stage, sep = "|")
  picks <- list()
  pick <- function(k, why) if (is.null(picks[[k]])) picks[[k]] <<- why else picks[[k]] <<- paste(picks[[k]], why, sep = "; ")
  arch_best <- list()
  for (cell in cells) {
    k <- cell$cell
    if (!is.null(cell$strongest) && nrow(cell$strongest)) {
      top <- cell$strongest$policy_id[1]
      pick(key(top, k$country, k$tech, k$stage), "largest contributor in the cell")
      for (i in seq_len(nrow(cell$strongest))) {
        pid <- cell$strongest$policy_id[i]
        a <- cell$policy_scores[[pid]]$instrument_archetype
        v <- cell$strongest$need_weighted_contribution[i]
        if (!is.na(a) && (is.null(arch_best[[a]]) || v > arch_best[[a]]$v)) arch_best[[a]] <- list(v = v, k = key(pid, k$country, k$tech, k$stage))
      }
    }
    for (s in cell$policy_scores) if (nrow(s$caps_triggered)) {
      pick(key(s$policy_id, k$country, k$tech, k$stage), paste("cap:", paste(s$caps_triggered$cap_id, collapse = ",")))
    }
  }
  covered <- unique(vapply(names(picks), function(k) {
    p <- strsplit(k, "|", fixed = TRUE)[[1]]
    for (cell in cells) if (cell$cell$tech == p[3] && cell$cell$stage == p[4] && !is.null(cell$policy_scores[[p[1]]])) return(cell$policy_scores[[p[1]]]$instrument_archetype)
    NA_character_
  }, character(1)))
  for (a in setdiff(names(arch_best), covered)) pick(arch_best[[a]]$k, paste("instrument type not otherwise sampled:", a))

  tk <- key(template$policy_id, template$country, template$tech, template$stage)
  keep_policy <- tk %in% names(picks) & (template$level == "policy" | (template$level == "subscore" & template$item %in% subscores))
  keep_cell <- template$level == "cell"
  out <- template[keep_policy | keep_cell, , drop = FALSE]
  out$sample_reason <- ifelse(out$level == "cell", "every cell score", unlist(picks[key(out$policy_id, out$country, out$tech, out$stage)]))
  out
}
