# NEIS Industrial Policy Evidence Base: researcher review. Pure functions.
#
# Workflow (docs/evidence_base/REVIEW_GUIDE.md):
#   1. scripts/60 builds a review workbook from eb_review_sheets(): estimates, findings, claims, parameters, each with
#      reviewer columns.
#   2. Researchers fill decisions. scripts/60 --import turns the filled workbook into a long review ledger
#      (eb_review_ledger()) saved under data/evidence_base/reviews/. The study YAML files are never rewritten.
#   3. scripts/50 applies every ledger in date order on top of the AI records (eb_apply_reviews()). The original
#      values stay in the YAML; each change is logged in review_log.csv.

EB_REVIEW_DECISIONS <- list(
  estimate = c("verified", "corrected", "rejected", "cannot_check"),
  finding = c("verified", "corrected", "rejected", "cannot_check"),
  claim = c("agree", "partly_agree", "disagree"),
  parameter = c("approve", "reject", "needs_more_evidence")
)

# Fields a reviewer may correct, by record type (workbook column -> table column).
EB_REVIEW_CORRECTIONS <- list(
  estimate = c(corrected_estimate = "estimate", corrected_unit = "unit", corrected_estimate_type = "estimate_type",
               corrected_source_location = "source_location"),
  finding = c(corrected_assessment = "assessment", corrected_effect_sign = "effect_sign",
              corrected_causal_designation = "causal_designation", corrected_principal_result = "principal_result"),
  claim = c(proposed_confidence = "confidence", proposed_formulation = "revised_formulation"),
  parameter = character(0)
)

EB_REVIEWER_COLS <- c("decision", "reviewer", "review_date", "reviewer_note")

eb_cite <- function(studies, ids) {
  s <- studies[match(ids, studies$study_id), ]
  au <- strsplit(as.character(ifelse(is.na(s$authors), "", s$authors)), "|", fixed = TRUE)
  sur <- function(x) trimws(sub(",.*$", "", x))
  lab <- vapply(au, function(a) {
    if (!length(a)) return("")
    if (length(a) == 1) sur(a[1]) else if (length(a) == 2) paste(sur(a[1]), "and", sur(a[2])) else paste(sur(a[1]), "et al.")
  }, character(1))
  paste0(lab, " (", s$year, ")")
}

eb_link <- function(studies, ids) {
  s <- studies[match(ids, studies$study_id), ]
  ifelse(!is.na(s$doi), paste0("https://doi.org/", s$doi), s$url)
}

eb_blank_cols <- function(df, cols) {
  for (k in cols) df[[k]] <- NA_character_
  df
}

# The review workbook content. Priority 1 = used by a model parameter (estimates) or linked to a NEIS claim with causal or
# structural identification (findings); 2 = linked to any claim; 3 = the rest.
eb_review_sheets <- function(t, cur, v) {
  e <- t$effect_estimates; f <- t$findings; s <- t$studies
  pr <- cur$parameter_registry; ce <- cur$claim_evidence; cr <- cur$claim_registry
  param_ids <- if (!is.null(pr) && nrow(pr)) unique(unlist(lapply(pr$source_estimate_ids, eb_split))) else character(0)
  claim_f <- if (!is.null(ce) && nrow(ce)) ce$finding_id else character(0)
  params_using <- vapply(e$estimate_id, function(id) {
    if (is.null(pr) || !nrow(pr)) return(NA_character_)
    hit <- pr$parameter_id[vapply(pr$source_estimate_ids, function(x) id %in% eb_split(x), logical(1))]
    if (length(hit)) paste(hit, collapse = "|") else NA_character_
  }, character(1))
  fi <- match(e$finding_id, f$finding_id)
  est <- data.frame(
    priority = ifelse(e$estimate_id %in% param_ids, 1L, ifelse(e$finding_id %in% claim_f, 2L, 3L)),
    estimate_id = e$estimate_id, study = eb_cite(s, e$study_id), title = s$title[match(e$study_id, s$study_id)],
    link = eb_link(s, e$study_id), finding_id = e$finding_id, finding = f$principal_result[fi],
    outcome_measure = e$outcome_measure, treatment_measure = e$treatment_measure, estimate = e$estimate, unit = e$unit,
    estimate_type = e$estimate_type, standard_error = e$standard_error, ci_lower = e$ci_lower, ci_upper = e$ci_upper,
    ci_level = e$ci_level, significance = e$significance, sample_size = e$sample_size, time_horizon = e$time_horizon,
    source_location = e$source_location, ai_status = e$verification_status, ai_check_note = e$check_note,
    parameters_using = params_using, stringsAsFactors = FALSE)
  est <- eb_blank_cols(est, c("decision", names(EB_REVIEW_CORRECTIONS$estimate), "approve_for_model",
                              "reviewer", "review_date", "reviewer_note"))
  est <- est[order(est$priority, est$study, est$estimate_id), ]

  cls <- unname(EB_CLASS[f$causal_designation])
  claims_linked <- vapply(f$finding_id, function(id) {
    if (!length(claim_f)) return(NA_character_)
    x <- ce[ce$finding_id == id, ]
    if (!nrow(x)) NA_character_ else paste(paste0(x$claim_id, ":", x$stance), collapse = "|")
  }, character(1))
  fnd <- data.frame(
    priority = ifelse(f$finding_id %in% claim_f & cls %in% c("causal", "structural"), 1L,
                      ifelse(f$finding_id %in% claim_f, 2L, 3L)),
    finding_id = f$finding_id, study = eb_cite(s, f$study_id), title = s$title[match(f$study_id, s$study_id)],
    link = eb_link(s, f$study_id), outcome_id = f$outcome_id, effect_sign = f$effect_sign, assessment = f$assessment,
    causal_designation = f$causal_designation, principal_result = f$principal_result, conditions = f$conditions,
    limitations = f$limitations, source_location = f$source_location, ai_status = f$verification_status,
    claims_linked = claims_linked, stringsAsFactors = FALSE)
  fnd <- eb_blank_cols(fnd, c("decision", names(EB_REVIEW_CORRECTIONS$finding), "reviewer", "review_date",
                              "reviewer_note"))
  fnd <- fnd[order(fnd$priority, fnd$study, fnd$finding_id), ]

  cs <- eb_claim_summary(cur, t, v)
  cc <- function(k) if (k %in% names(cr)) cr[[k]] else rep(NA_character_, nrow(cr))
  clm <- if (is.null(cr) || !nrow(cr)) data.frame() else data.frame(
    claim_id = cr$claim_id, statement = cc("statement"), current_confidence = cc("confidence"),
    n_supports = cs$n_supports[match(cr$claim_id, cs$claim_id)],
    n_contradicts = cs$n_contradicts[match(cr$claim_id, cs$claim_id)],
    n_qualifies = cs$n_qualifies[match(cr$claim_id, cs$claim_id)],
    revised_formulation = cc("revised_formulation"), qualifications = cc("qualifications"),
    evidence_gaps = cc("evidence_gaps"), stringsAsFactors = FALSE)
  if (nrow(clm)) clm <- eb_blank_cols(clm, c("decision", names(EB_REVIEW_CORRECTIONS$claim), "reviewer", "review_date",
                                             "reviewer_note"))

  par <- if (is.null(pr) || !nrow(pr)) data.frame() else {
    src_status <- vapply(pr$source_estimate_ids, function(x) {
      ids <- eb_split(x)
      if (!length(ids)) return(NA_character_)
      paste(paste0(ids, "=", e$verification_status[match(ids, e$estimate_id)]), collapse = "|")
    }, character(1))
    pc <- function(k) if (k %in% names(pr)) pr[[k]] else rep(NA_character_, nrow(pr))
    data.frame(parameter_id = pr$parameter_id, mechanism = pc("mechanism"), calibration_status = pc("calibration_status"),
               central_estimate = pc("central_estimate"), lower_bound = pc("lower_bound"),
               upper_bound = pc("upper_bound"), original_units = pc("original_units"), model_units = pc("model_units"),
               source_estimates = src_status, context = pc("context"),
               transferability_limitations = pc("transferability_limitations"),
               current_approval = pc("human_approval_status"), stringsAsFactors = FALSE)
  }
  if (nrow(par)) par <- eb_blank_cols(par, c("decision", "reviewer", "review_date", "reviewer_note"))

  lists <- list(
    estimate_decision = EB_REVIEW_DECISIONS$estimate, finding_decision = EB_REVIEW_DECISIONS$finding,
    claim_decision = EB_REVIEW_DECISIONS$claim, parameter_decision = EB_REVIEW_DECISIONS$parameter,
    approve_for_model = c("yes", "no"), estimate_type = v$estimate_type, assessment = v$assessment,
    effect_sign = v$effect_sign, causal_designation = names(v$causal_designation), confidence = v$claim_confidence)
  n <- max(lengths(lists))
  lst <- as.data.frame(lapply(lists, function(x) c(x, rep(NA_character_, n - length(x)))), stringsAsFactors = FALSE)
  list(Estimates = est, Findings = fnd, Claims = clm, Parameters = par, Lists = lst)
}

# Filled workbook sheets (data frames) -> long ledger. One "decision" row per reviewed record plus one row per corrected
# field. Rows without a decision are ignored.
eb_review_ledger <- function(sheets, source_file = NA_character_) {
  spec <- list(Estimates = c("estimate", "estimate_id"), Findings = c("finding", "finding_id"),
               Claims = c("claim", "claim_id"), Parameters = c("parameter", "parameter_id"))
  rows <- list()
  for (nm in names(spec)) {
    df <- sheets[[nm]]
    if (is.null(df) || !nrow(df) || !"decision" %in% names(df)) next
    type <- spec[[nm]][1]; idc <- spec[[nm]][2]
    df <- df[!is.na(df$decision) & nzchar(trimws(as.character(df$decision))), , drop = FALSE]
    for (i in seq_len(nrow(df))) {
      base <- list(record_type = type, record_id = as.character(df[[idc]][i]),
                   reviewer = trimws(as.character(df$reviewer[i])), review_date = as.character(df$review_date[i]),
                   note = as.character(df$reviewer_note[i]), source_file = source_file)
      rows[[length(rows) + 1]] <- c(base, field = "decision", value = trimws(as.character(df$decision[i])))
      corr <- EB_REVIEW_CORRECTIONS[[type]]
      if (type == "estimate" && "approve_for_model" %in% names(df) && !is.na(df$approve_for_model[i]))
        corr <- c(corr, approve_for_model = "approve_for_model")
      for (k in names(corr)) {
        if (!k %in% names(df)) next
        val <- df[[k]][i]
        if (is.na(val) || !nzchar(trimws(as.character(val)))) next
        rows[[length(rows) + 1]] <- c(base, field = unname(corr[k]), value = trimws(as.character(val)))
      }
    }
  }
  # The Queue sheet mixes estimates and findings; its record_type column says which.
  qd <- sheets$Queue
  if (!is.null(qd) && nrow(qd) && "decision" %in% names(qd)) {
    qd <- qd[!is.na(qd$decision) & nzchar(trimws(as.character(qd$decision))), , drop = FALSE]
    qmap <- list(estimate = c(corrected_estimate = "estimate", corrected_source_location = "source_location",
                              approve_for_model = "approve_for_model"),
                 finding = c(corrected_assessment = "assessment"))
    for (i in seq_len(nrow(qd))) {
      type <- as.character(qd$record_type[i])
      base <- list(record_type = type, record_id = as.character(qd$record_id[i]),
                   reviewer = trimws(as.character(qd$reviewer[i])), review_date = as.character(qd$review_date[i]),
                   note = as.character(qd$reviewer_note[i]), source_file = source_file)
      rows[[length(rows) + 1]] <- c(base, field = "decision", value = trimws(as.character(qd$decision[i])))
      for (k in names(qmap[[type]])) {
        if (!k %in% names(qd)) next
        val <- qd[[k]][i]
        if (is.na(val) || !nzchar(trimws(as.character(val)))) next
        rows[[length(rows) + 1]] <- c(base, field = unname(qmap[[type]][k]), value = trimws(as.character(val)))
      }
    }
  }
  if (!length(rows)) return(data.frame(record_type = character(0), record_id = character(0), reviewer = character(0),
                                       review_date = character(0), note = character(0), source_file = character(0),
                                       field = character(0), value = character(0)))
  out <- do.call(rbind, lapply(rows, function(r) as.data.frame(as.list(r), stringsAsFactors = FALSE)))
  out$note[out$note %in% c("NA", "")] <- NA_character_
  out
}

eb_validate_ledger <- function(ledger, t, cur, v) {
  if (!nrow(ledger)) return(eb_issue(character(0), character(0), character(0), character(0), character(0)))
  out <- list()
  ids <- list(estimate = t$effect_estimates$estimate_id, finding = t$findings$finding_id,
              claim = cur$claim_registry$claim_id, parameter = cur$parameter_registry$parameter_id)
  for (i in seq_len(nrow(ledger))) {
    r <- ledger[i, ]
    tag <- paste0(r$record_type, " ", r$record_id)
    if (!r$record_type %in% names(ids)) { out[[length(out) + 1]] <- eb_issue("error", "review_ledger", "reviews", tag, "unknown record type"); next }
    if (!r$record_id %in% ids[[r$record_type]])
      out[[length(out) + 1]] <- eb_issue("error", "review_ledger", "reviews", tag, "record id not found")
    if (eb_is_ai(r$reviewer) || is.na(r$reviewer) || r$reviewer %in% c("NA", ""))
      out[[length(out) + 1]] <- eb_issue("error", "review_ledger", "reviews", tag, "reviewer must be a named person")
    if (r$field == "decision" && !r$value %in% EB_REVIEW_DECISIONS[[r$record_type]])
      out[[length(out) + 1]] <- eb_issue("error", "review_ledger", "reviews", tag, paste0("unknown decision: ", r$value))
    if (r$field == "estimate" && is.na(suppressWarnings(as.numeric(r$value))))
      out[[length(out) + 1]] <- eb_issue("error", "review_ledger", "reviews", tag, "corrected estimate is not numeric")
    allowed <- list(estimate_type = v$estimate_type, assessment = v$assessment, effect_sign = v$effect_sign,
                    causal_designation = names(v$causal_designation), confidence = v$claim_confidence,
                    approve_for_model = c("yes", "no"))
    if (r$field %in% names(allowed) && !r$value %in% allowed[[r$field]])
      out[[length(out) + 1]] <- eb_issue("error", "review_ledger", "reviews", tag,
                                         paste0("invalid value for ", r$field, ": ", r$value))
  }
  eb_bind_issues(out)
}

# Apply ledger rows (in review_date order) to the compiled tables and curated tables. Returns list(tables, curated, log).
# Rejected findings and estimates drop to 'screened', below the synthesis threshold, so they leave synthesis and models.
eb_apply_reviews <- function(t, cur, ledger) {
  log <- list()
  if (!nrow(ledger)) return(list(tables = t, curated = cur, log = data.frame()))
  ledger <- ledger[order(ledger$review_date, ledger$record_type, ledger$record_id, ledger$field != "decision"), ]
  note_add <- function(old, add) ifelse(is.na(old) | !nzchar(old), add, paste(old, add, sep = " | "))
  keys <- unique(ledger[, c("record_type", "record_id", "review_date", "reviewer")])
  for (k in seq_len(nrow(keys))) {
    kk <- keys[k, ]
    rows <- ledger[ledger$record_type == kk$record_type & ledger$record_id == kk$record_id &
                     ledger$review_date == kk$review_date & ledger$reviewer == kk$reviewer, ]
    dec <- rows$value[rows$field == "decision"][1]
    corr <- rows[rows$field != "decision", ]
    note <- rows$note[!is.na(rows$note)][1]
    stamp <- paste0("Researcher review ", kk$review_date, " by ", kk$reviewer, ": ", dec,
                    if (!is.na(note)) paste0(" (", note, ")") else "")
    if (kk$record_type %in% c("estimate", "finding")) {
      tb <- if (kk$record_type == "estimate") "effect_estimates" else "findings"
      idc <- if (kk$record_type == "estimate") "estimate_id" else "finding_id"
      i <- match(kk$record_id, t[[tb]][[idc]])
      if (is.na(i)) next
      for (j in seq_len(nrow(corr))) {
        fld <- corr$field[j]
        if (fld == "approve_for_model") next
        old <- t[[tb]][[fld]][i]
        new <- if (fld == "estimate") as.numeric(corr$value[j]) else corr$value[j]
        t[[tb]][[fld]][i] <- new
        log[[length(log) + 1]] <- data.frame(record_type = kk$record_type, record_id = kk$record_id, field = fld,
                                             old_value = as.character(old), new_value = as.character(new),
                                             reviewer = kk$reviewer, review_date = kk$review_date,
                                             stringsAsFactors = FALSE)
      }
      st <- switch(dec, verified = "researcher_verified", corrected = "researcher_verified", rejected = "screened",
                   cannot_check = t[[tb]]$verification_status[i])
      if (kk$record_type == "estimate" && dec %in% c("verified", "corrected") &&
          identical(corr$value[corr$field == "approve_for_model"][1], "yes")) st <- "approved_for_model_calibration"
      log[[length(log) + 1]] <- data.frame(record_type = kk$record_type, record_id = kk$record_id,
                                           field = "verification_status",
                                           old_value = t[[tb]]$verification_status[i], new_value = st,
                                           reviewer = kk$reviewer, review_date = kk$review_date,
                                           stringsAsFactors = FALSE)
      t[[tb]]$verification_status[i] <- st
      if (dec != "cannot_check") t[[tb]]$verified_by[i] <- kk$reviewer
      t[[tb]]$check_note[i] <- note_add(t[[tb]]$check_note[i], stamp)
    } else if (kk$record_type == "claim") {
      cr <- cur$claim_registry; i <- match(kk$record_id, cr$claim_id)
      if (is.na(i)) next
      for (j in seq_len(nrow(corr))) {
        fld <- corr$field[j]
        log[[length(log) + 1]] <- data.frame(record_type = "claim", record_id = kk$record_id, field = fld,
                                             old_value = cr[[fld]][i], new_value = corr$value[j],
                                             reviewer = kk$reviewer, review_date = kk$review_date,
                                             stringsAsFactors = FALSE)
        cr[[fld]][i] <- corr$value[j]
      }
      cr$review_status[i] <- "researcher_reviewed"
      if (!"reviewed_by" %in% names(cr)) cr$reviewed_by <- NA_character_
      cr$reviewed_by[i] <- kk$reviewer
      cr$history[i] <- note_add(cr$history[i], stamp)
      cur$claim_registry <- cr
    } else if (kk$record_type == "parameter") {
      pr <- cur$parameter_registry; i <- match(kk$record_id, pr$parameter_id)
      if (is.na(i)) next
      new <- switch(dec, approve = "approved", reject = "rejected", needs_more_evidence = "under_review")
      log[[length(log) + 1]] <- data.frame(record_type = "parameter", record_id = kk$record_id,
                                           field = "human_approval_status", old_value = pr$human_approval_status[i],
                                           new_value = new, reviewer = kk$reviewer, review_date = kk$review_date,
                                           stringsAsFactors = FALSE)
      pr$human_approval_status[i] <- new
      if (!"approved_by" %in% names(pr)) pr$approved_by <- NA_character_
      pr$approved_by[i] <- if (new == "approved") kk$reviewer else pr$approved_by[i]
      cur$parameter_registry <- pr
    }
  }
  list(tables = t, curated = cur, log = if (length(log)) do.call(rbind, log) else data.frame())
}

# ---- Researcher-review queue -----------------------------------------------------------------------------------------
# A short, ranked list of the estimates and findings whose verification matters most for NEIS recommendations and the
# Portfolio Allocation Model. Score components (documented in REVIEW_GUIDE.md):
#   estimate used by a model parameter                       +6
#   finding/estimate cited in DESIGN_GUIDANCE, POLICY_IMPLICATIONS_REPORT or NEIS_CLAIM_ASSESSMENT   +3
#   linked to a claim as a genuine contradiction              +4 ; any other claim link +1 per claim (max 3)
#   causal or structural identification                        +2
#   single or primary instrument attribution                   +1 (package results matter less for instrument advice)
#   already source-checked by the AI pass (fast to confirm)    +1
#   abstract-only study                                        -3 (cannot be verified without the full text)
eb_review_queue <- function(t, cur, v, cited_ids = character(0), n_estimates = 40, n_findings = 60) {
  f <- t$findings; e <- t$effect_estimates; s <- t$studies
  pr <- cur$parameter_registry; ce <- cur$claim_evidence
  param_ids <- if (!is.null(pr) && nrow(pr)) unique(unlist(lapply(pr$source_estimate_ids, eb_split))) else character(0)
  abstract_only <- s$study_id[s$full_text_availability %in% c("abstract_only", "paywalled_not_read", "book_not_read")]
  cls <- unname(EB_CLASS[f$causal_designation])
  attr <- if ("instrument_attribution" %in% names(f)) f$instrument_attribution else rep(NA_character_, nrow(f))
  claim_n <- function(id) if (is.null(ce) || !nrow(ce)) 0L else length(unique(ce$claim_id[ce$finding_id == id]))
  genuine <- function(id) {
    if (is.null(ce) || !nrow(ce)) return(FALSE)
    x <- ce[ce$finding_id == id & ce$stance == "contradicts", , drop = FALSE]
    if (!nrow(x)) return(FALSE)
    if ("strength" %in% names(x)) any(is.na(x$strength) | x$strength == "genuine_contradiction") else TRUE
  }
  fscore <- vapply(seq_len(nrow(f)), function(i) {
    id <- f$finding_id[i]
    3 * (id %in% cited_ids) + 4 * genuine(id) + min(claim_n(id), 3) + 2 * (cls[i] %in% c("causal", "structural")) +
      1 * (!is.na(attr[i]) && attr[i] %in% c("single", "primary")) +
      1 * (f$verification_status[i] == "source_checked") - 3 * (f$study_id[i] %in% abstract_only)
  }, numeric(1))
  fi <- match(e$finding_id, f$finding_id)
  escore <- 6 * (e$estimate_id %in% param_ids) + 3 * (e$estimate_id %in% cited_ids | e$finding_id %in% cited_ids) +
    fscore[fi] - 3 * (f$finding_id[fi] %in% cited_ids) + 1 * (e$verification_status == "source_checked")
  why_f <- function(i) {
    id <- f$finding_id[i]
    paste(c(if (id %in% cited_ids) "cited in NEIS synthesis", if (genuine(id)) "genuine contradiction of a NEIS claim",
            if (claim_n(id)) paste0("linked to ", claim_n(id), " claim(s)"),
            if (cls[i] %in% c("causal", "structural")) cls[i]), collapse = "; ")
  }
  rev_e <- order(-escore)[seq_len(min(n_estimates, nrow(e)))]
  rev_e <- rev_e[escore[rev_e] > 0 & !e$verification_status[rev_e] %in% v$human_only_statuses]
  rev_f <- order(-fscore)[seq_len(min(n_findings * 2, nrow(f)))]
  rev_f <- rev_f[fscore[rev_f] > 0 & !f$verification_status[rev_f] %in% v$human_only_statuses &
                   !f$finding_id[rev_f] %in% e$finding_id[rev_e]][seq_len(min(n_findings, length(rev_f)))]
  rev_f <- rev_f[!is.na(rev_f)]
  est_rows <- if (!length(rev_e)) NULL else data.frame(
    record_type = "estimate", record_id = e$estimate_id[rev_e], score = escore[rev_e],
    why_it_matters = paste0(ifelse(e$estimate_id[rev_e] %in% param_ids, "feeds a model parameter; ", ""),
                            vapply(fi[rev_e], why_f, character(1))),
    study = eb_cite(s, e$study_id[rev_e]), link = eb_link(s, e$study_id[rev_e]),
    source_location = e$source_location[rev_e],
    recorded = paste0(e$estimate[rev_e], " ", e$unit[rev_e], " (", e$estimate_type[rev_e],
                      ifelse(is.na(e$standard_error[rev_e]), "", paste0("; SE ", e$standard_error[rev_e])), ")"),
    context = paste0(e$outcome_measure[rev_e], " | ", f$principal_result[fi[rev_e]]),
    what_to_check = "Open the source at the location; confirm value, sign, unit, SE/CI, sample, horizon and that it is the authors' preferred specification.",
    ai_status = e$verification_status[rev_e], stringsAsFactors = FALSE)
  fnd_rows <- if (!length(rev_f)) NULL else data.frame(
    record_type = "finding", record_id = f$finding_id[rev_f], score = fscore[rev_f],
    why_it_matters = vapply(rev_f, why_f, character(1)),
    study = eb_cite(s, f$study_id[rev_f]), link = eb_link(s, f$study_id[rev_f]),
    source_location = f$source_location[rev_f],
    recorded = paste0(f$assessment[rev_f], " / ", f$effect_sign[rev_f], " / ", f$causal_designation[rev_f],
                      ifelse(is.na(attr[rev_f]), "", paste0(" / attribution: ", attr[rev_f]))),
    context = f$principal_result[rev_f],
    what_to_check = "Confirm the direction, the causal designation and that the authors make this interpretation (not a stronger one); check the instrument attribution.",
    ai_status = f$verification_status[rev_f], stringsAsFactors = FALSE)
  q <- rbind(est_rows, fnd_rows)
  q <- q[order(-q$score), ]
  q$rank <- seq_len(nrow(q))
  q <- q[, c("rank", setdiff(names(q), "rank"))]
  eb_blank_cols(q, c("decision", "corrected_estimate", "corrected_source_location", "corrected_assessment",
                     "approve_for_model", "reviewer", "review_date", "reviewer_note"))
}
