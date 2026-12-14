# NEIS Industrial Policy Evidence Base: compile study records into relational tables.
# Pure functions: inputs are parsed YAML lists, outputs are data frames. No IO (see scripts/utils/evidence_base_io.R).

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

eb_scalar <- function(x) {
  if (is.null(x) || length(x) == 0) return(NA_character_)
  if (is.list(x)) x <- unlist(x, use.names = FALSE)
  if (length(x) == 0) return(NA_character_)
  out <- as.character(x[[1]])
  if (identical(out, "")) NA_character_ else out
}

eb_num <- function(x) {
  if (is.null(x) || length(x) == 0) return(NA_real_)
  if (is.list(x)) x <- unlist(x, use.names = FALSE)
  if (length(x) == 0 || is.na(x[[1]]) || identical(as.character(x[[1]]), "")) return(NA_real_)
  suppressWarnings(as.numeric(x[[1]]))
}

# Multi-valued field -> pipe-joined string (wide tables) ; NA when empty.
eb_pipe <- function(x) {
  if (is.null(x) || length(x) == 0) return(NA_character_)
  v <- as.character(unlist(x, use.names = FALSE))
  v <- v[!is.na(v) & nzchar(v)]
  if (length(v) == 0) NA_character_ else paste(v, collapse = "|")
}

eb_split <- function(x) {
  if (length(x) == 0 || is.na(x) || !nzchar(x)) return(character(0))
  strsplit(x, "|", fixed = TRUE)[[1]]
}

eb_rows <- function(rows, cols) {
  if (length(rows) == 0) {
    return(as.data.frame(setNames(replicate(length(cols), character(0), simplify = FALSE), cols),
                         stringsAsFactors = FALSE))
  }
  df <- do.call(rbind, lapply(rows, function(r) {
    r <- r[cols]
    names(r) <- cols
    r <- lapply(r, function(v) if (is.null(v) || length(v) == 0) NA else v)
    as.data.frame(r, stringsAsFactors = FALSE)
  }))
  rownames(df) <- NULL
  df
}

STUDY_COLS <- c("study_id", "title", "authors", "year", "journal_or_publisher", "doi", "working_paper_id", "url",
                "publication_status", "peer_review_status", "summary", "research_designs", "primary_design",
                "pillars", "themes", "countries", "technologies", "study_period", "funding_conflicts",
                "full_text_availability", "sources_consulted", "review_status", "related_versions",
                "extracted_by", "extraction_date", "verified_by", "source_file")

POLICY_CASE_COLS <- c("policy_case_id", "study_id", "program", "legislation", "instrument_ids", "primary_instrument", "objective", "rationales",
                      "rationale_evidence", "barriers", "country", "geographic_scale", "technologies",
                      "supply_chain_nodes", "technical_maturity", "commercial_maturity", "industrial_maturity",
                      "trl", "mrl", "global_vs_domestic_maturity", "implementation_period", "policy_intensity",
                      "eligibility", "conditionality", "design_features", "complementary_policies",
                      "institutional_arrangements")

FINDING_COLS <- c("finding_id", "study_id", "policy_case_id", "research_question", "pillar", "outcome_id",
                  "effect_sign", "assessment", "causal_designation", "principal_result", "mechanism", "conditions",
                  "limitations", "design_features_tested", "instrument_attribution", "source_location", "strategic_choices", "relevance",
                  "verification_status", "verified_by", "check_note")

ESTIMATE_COLS <- c("estimate_id", "finding_id", "study_id", "outcome_measure", "treatment_measure", "estimate", "unit",
                   "estimate_type", "normalized_estimate", "normalized_unit", "standard_error", "ci_lower", "ci_upper",
                   "ci_level", "significance", "sample_size", "estimation_method", "specification", "time_horizon",
                   "baseline", "geography", "technology", "transferability", "source_location",
                   "verification_status", "verified_by", "check_note")

eb_compile_study <- function(rec, source_file = NA_character_) {
  s <- rec$study %||% list()
  sid <- eb_scalar(s$study_id)
  versions <- vapply(s$related_versions %||% list(), function(v) {
    paste(c(eb_scalar(v$relation), eb_scalar(v$label), eb_scalar(v$doi), eb_scalar(v$url)), collapse = " :: ")
  }, character(1))
  study <- list(
    study_id = sid, title = eb_scalar(s$title), authors = eb_pipe(s$authors), year = eb_scalar(s$year),
    journal_or_publisher = eb_scalar(s$journal_or_publisher), doi = eb_scalar(s$doi),
    working_paper_id = eb_scalar(s$working_paper_id), url = eb_scalar(s$url),
    publication_status = eb_scalar(s$publication_status), peer_review_status = eb_scalar(s$peer_review_status),
    summary = eb_scalar(s$summary), research_designs = eb_pipe(s$research_designs),
    primary_design = eb_scalar(s$primary_design), pillars = eb_pipe(s$pillars), themes = eb_pipe(s$themes),
    countries = eb_pipe(s$countries), technologies = eb_pipe(s$technologies), study_period = eb_scalar(s$study_period),
    funding_conflicts = eb_scalar(s$funding_conflicts), full_text_availability = eb_scalar(s$full_text_availability),
    sources_consulted = eb_pipe(s$sources_consulted), review_status = eb_scalar(s$review_status),
    related_versions = eb_pipe(versions), extracted_by = eb_scalar(s$extraction$extracted_by),
    extraction_date = eb_scalar(s$extraction$extraction_date), verified_by = eb_scalar(s$verified_by),
    source_file = source_file
  )
  pcs <- lapply(rec$policy_cases %||% list(), function(p) {
    list(policy_case_id = eb_scalar(p$policy_case_id), study_id = sid, program = eb_scalar(p$program),
         legislation = eb_pipe(p$legislation),
         instrument_ids = eb_pipe(p$instrument_ids), primary_instrument = eb_scalar(p$primary_instrument),
         objective = eb_scalar(p$objective),
         rationales = eb_pipe(p$rationales), rationale_evidence = eb_scalar(p$rationale_evidence),
         barriers = eb_pipe(p$barriers), country = eb_scalar(p$country), geographic_scale = eb_scalar(p$geographic_scale),
         technologies = eb_pipe(p$technologies), supply_chain_nodes = eb_pipe(p$supply_chain_nodes),
         technical_maturity = eb_scalar(p$technical_maturity), commercial_maturity = eb_scalar(p$commercial_maturity),
         industrial_maturity = eb_scalar(p$industrial_maturity), trl = eb_scalar(p$trl), mrl = eb_scalar(p$mrl),
         global_vs_domestic_maturity = eb_scalar(p$global_vs_domestic_maturity),
         implementation_period = eb_scalar(p$implementation_period), policy_intensity = eb_scalar(p$policy_intensity),
         eligibility = eb_scalar(p$eligibility), conditionality = eb_scalar(p$conditionality),
         design_features = eb_pipe(p$design_features), complementary_policies = eb_scalar(p$complementary_policies),
         institutional_arrangements = eb_scalar(p$institutional_arrangements))
  })
  fds <- lapply(rec$findings %||% list(), function(f) {
    dft <- vapply(f$design_features_tested %||% list(), function(d) {
      paste0(eb_scalar(d$feature), ": ", eb_scalar(d$result))
    }, character(1))
    list(finding_id = eb_scalar(f$finding_id), study_id = sid, policy_case_id = eb_scalar(f$policy_case_id),
         research_question = eb_scalar(f$research_question), pillar = eb_scalar(f$pillar),
         outcome_id = eb_scalar(f$outcome_id), effect_sign = eb_scalar(f$effect_sign),
         assessment = eb_scalar(f$assessment), causal_designation = eb_scalar(f$causal_designation),
         principal_result = eb_scalar(f$principal_result), mechanism = eb_scalar(f$mechanism),
         conditions = eb_scalar(f$conditions), limitations = eb_scalar(f$limitations),
         design_features_tested = eb_pipe(dft), instrument_attribution = eb_scalar(f$instrument_attribution),
         source_location = eb_scalar(f$source_location),
         strategic_choices = eb_pipe(f$strategic_choices), relevance = eb_scalar(f$relevance),
         verification_status = eb_scalar(f$verification_status), verified_by = eb_scalar(f$verified_by),
         check_note = eb_scalar(f$check_note))
  })
  ests <- lapply(rec$effect_estimates %||% list(), function(e) {
    list(estimate_id = eb_scalar(e$estimate_id), finding_id = eb_scalar(e$finding_id), study_id = sid,
         outcome_measure = eb_scalar(e$outcome_measure), treatment_measure = eb_scalar(e$treatment_measure),
         estimate = eb_num(e$estimate), unit = eb_scalar(e$unit), estimate_type = eb_scalar(e$estimate_type),
         normalized_estimate = eb_num(e$normalized_estimate), normalized_unit = eb_scalar(e$normalized_unit),
         standard_error = eb_num(e$standard_error), ci_lower = eb_num(e$ci_lower), ci_upper = eb_num(e$ci_upper),
         ci_level = eb_num(e$ci_level), significance = eb_scalar(e$significance), sample_size = eb_scalar(e$sample_size),
         estimation_method = eb_scalar(e$estimation_method), specification = eb_scalar(e$specification),
         time_horizon = eb_scalar(e$time_horizon), baseline = eb_scalar(e$baseline), geography = eb_scalar(e$geography),
         technology = eb_scalar(e$technology), transferability = eb_scalar(e$transferability),
         source_location = eb_scalar(e$source_location), verification_status = eb_scalar(e$verification_status),
         verified_by = eb_scalar(e$verified_by), check_note = eb_scalar(e$check_note))
  })
  q <- rec$quality %||% list()
  qd <- lapply(names(q$dimensions %||% list()), function(k) {
    list(study_id = sid, dimension = k, rating = eb_scalar(q$dimensions[[k]]$rating),
         note = eb_scalar(q$dimensions[[k]]$note), assessed_by = eb_scalar(q$assessed_by))
  })
  qd <- c(qd, list(list(study_id = sid, dimension = "us_applicability", rating = eb_scalar(q$us_applicability$rating),
                        note = eb_scalar(q$us_applicability$note), assessed_by = eb_scalar(q$assessed_by))))
  br <- lapply(names(q$bias_risks %||% list()), function(k) {
    list(study_id = sid, risk = k, level = eb_scalar(q$bias_risks[[k]]$level), note = eb_scalar(q$bias_risks[[k]]$note),
         assessed_by = eb_scalar(q$assessed_by))
  })
  list(study = study, policy_cases = pcs, findings = fds, effect_estimates = ests, quality = qd, bias = br)
}

eb_compile <- function(records, source_files = NULL) {
  if (is.null(source_files)) source_files <- rep(NA_character_, length(records))
  parts <- Map(eb_compile_study, records, source_files)
  studies <- eb_rows(lapply(parts, `[[`, "study"), STUDY_COLS)
  pcs <- eb_rows(unlist(lapply(parts, `[[`, "policy_cases"), recursive = FALSE), POLICY_CASE_COLS)
  fds <- eb_rows(unlist(lapply(parts, `[[`, "findings"), recursive = FALSE), FINDING_COLS)
  ests <- eb_rows(unlist(lapply(parts, `[[`, "effect_estimates"), recursive = FALSE), ESTIMATE_COLS)
  for (k in c("estimate", "normalized_estimate", "standard_error", "ci_lower", "ci_upper", "ci_level")) {
    ests[[k]] <- suppressWarnings(as.numeric(ests[[k]]))
  }
  qual <- eb_rows(unlist(lapply(parts, `[[`, "quality"), recursive = FALSE),
                  c("study_id", "dimension", "rating", "note", "assessed_by"))
  bias <- eb_rows(unlist(lapply(parts, `[[`, "bias"), recursive = FALSE),
                  c("study_id", "risk", "level", "note", "assessed_by"))
  list(studies = studies, policy_cases = pcs, findings = fds, effect_estimates = ests,
       quality_assessments = qual, bias_assessments = bias,
       policy_case_instruments = eb_long(pcs, "policy_case_id", "instrument_ids", "eb_instrument_id"),
       policy_case_barriers = eb_long(pcs, "policy_case_id", "barriers", "barrier_id"),
       study_designs = eb_long(studies, "study_id", "research_designs", "design_id"))
}

# Long link table from a pipe-joined column.
eb_long <- function(df, id_col, multi_col, out_col) {
  if (nrow(df) == 0) return(setNames(data.frame(character(0), character(0)), c(id_col, out_col)))
  rows <- lapply(seq_len(nrow(df)), function(i) {
    v <- eb_split(df[[multi_col]][i])
    if (length(v) == 0) return(NULL)
    setNames(data.frame(df[[id_col]][i], v, stringsAsFactors = FALSE), c(id_col, out_col))
  })
  out <- do.call(rbind, rows)
  if (is.null(out)) out <- setNames(data.frame(character(0), character(0)), c(id_col, out_col))
  out
}

# Curated cross-study tables: lists of records -> data frames with pipe-joined list fields.
eb_flatten_records <- function(recs) {
  if (length(recs) == 0) return(data.frame())
  cols <- unique(unlist(lapply(recs, names)))
  rows <- lapply(recs, function(r) {
    out <- lapply(cols, function(k) {
      v <- r[[k]]
      if (is.null(v) || length(v) == 0) return(NA_character_)
      if (is.list(v) && !is.null(names(v)) && all(nzchar(names(v)))) {
        return(paste(paste0(names(v), "=", vapply(v, eb_pipe, character(1))), collapse = "; "))
      }
      if (length(unlist(v)) > 1 || is.list(v)) return(eb_pipe(v))
      if (is.numeric(v)) return(as.character(v))
      eb_scalar(v)
    })
    names(out) <- cols
    as.data.frame(out, stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}
