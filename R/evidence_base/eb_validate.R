# NEIS Industrial Policy Evidence Base: validation. Pure: takes compiled tables, vocabularies and curated tables,
# returns a data frame of issues (severity error / warning). The build refuses to export when any error remains.

eb_issue <- function(severity, check, table, id, message) {
  data.frame(severity = severity, check = check, table = table, id = as.character(id), message = message,
             stringsAsFactors = FALSE)
}

eb_bind_issues <- function(lst) {
  lst <- Filter(function(x) !is.null(x) && nrow(x) > 0, lst)
  if (length(lst) == 0) return(eb_issue(character(0), character(0), character(0), character(0), character(0)))
  out <- do.call(rbind, lst)
  rownames(out) <- NULL
  out
}

eb_status_rank <- function(status, vocab) match(status, vocab$verification_statuses)

eb_is_ai <- function(x) is.na(x) | !nzchar(x) | grepl("^(ai|claude|llm|agent)", tolower(x))

eb_norm_title <- function(x) {
  x <- tolower(iconv(x, to = "ASCII//TRANSLIT", sub = ""))
  x <- gsub("[^a-z0-9 ]", " ", x)
  trimws(gsub("\\s+", " ", x))
}

# Check that every value of a (possibly pipe-joined) column is in an allowed set.
eb_check_vocab <- function(df, col, allowed, table, id_col, check = "taxonomy", allow_na = TRUE, severity = "error") {
  if (nrow(df) == 0 || !col %in% names(df)) return(NULL)
  bad <- lapply(seq_len(nrow(df)), function(i) {
    v <- df[[col]][i]
    if (is.na(v) || !nzchar(v)) {
      if (allow_na) return(NULL)
      return(eb_issue(severity, "missing_field", table, df[[id_col]][i],
                      paste0(col, " is empty (YAML reads unquoted null as missing: write \"null\")")))
    }
    vals <- eb_split(v)
    off <- setdiff(vals, allowed)
    if (length(off) == 0) return(NULL)
    eb_issue(severity, check, table, df[[id_col]][i], paste0(col, " has unknown value(s): ", paste(off, collapse = ", ")))
  })
  eb_bind_issues(bad)
}

eb_validate_ids <- function(t) {
  out <- list()
  s <- t$studies
  out$sid_fmt <- if (nrow(s)) {
    bad <- s$study_id[is.na(s$study_id) | !grepl("^[a-z][a-z0-9]*[0-9]{4}[a-z0-9]+$", s$study_id)]
    if (length(bad)) eb_issue("error", "invalid_identifier", "studies", bad, "study_id must look like surname2020word")
  }
  dup <- s$study_id[duplicated(s$study_id)]
  out$sid_dup <- if (length(dup)) eb_issue("error", "duplicate_study", "studies", dup, "duplicate study_id")
  if (nrow(s) && "source_file" %in% names(s)) {
    mism <- !is.na(s$source_file) & basename(s$source_file) != paste0(s$study_id, ".yml")
    if (any(mism)) out$file <- eb_issue("error", "invalid_identifier", "studies", s$study_id[mism],
                                        "file name must be <study_id>.yml")
  }
  chk_child <- function(df, id_col, suffix, table) {
    if (nrow(df) == 0) return(NULL)
    pat <- paste0("^", df$study_id, "-", suffix, "[0-9]+$")
    bad <- !mapply(grepl, pat, df[[id_col]])
    r <- list()
    if (any(bad)) r[[1]] <- eb_issue("error", "invalid_identifier", table, df[[id_col]][bad],
                                     paste0(id_col, " must be <study_id>-", suffix, "<n>"))
    d <- df[[id_col]][duplicated(df[[id_col]])]
    if (length(d)) r[[2]] <- eb_issue("error", "duplicate_record", table, d, paste0("duplicate ", id_col))
    eb_bind_issues(r)
  }
  out$pc <- chk_child(t$policy_cases, "policy_case_id", "pc", "policy_cases")
  out$f <- chk_child(t$findings, "finding_id", "f", "findings")
  out$e <- chk_child(t$effect_estimates, "estimate_id", "e", "effect_estimates")
  eb_bind_issues(out)
}

eb_validate_references <- function(t) {
  out <- list()
  f <- t$findings; pc <- t$policy_cases; e <- t$effect_estimates
  if (nrow(f)) {
    has_pc <- !is.na(f$policy_case_id)
    bad <- has_pc & !f$policy_case_id %in% pc$policy_case_id
    if (any(bad)) out$f_pc <- eb_issue("error", "referential_integrity", "findings", f$finding_id[bad],
                                       "policy_case_id not found")
    pc_study <- pc$study_id[match(f$policy_case_id, pc$policy_case_id)]
    cross <- has_pc & !bad & pc_study != f$study_id
    if (any(cross)) out$f_cross <- eb_issue("error", "referential_integrity", "findings", f$finding_id[cross],
                                            "policy case belongs to another study")
  }
  if (nrow(e)) {
    bad <- !e$finding_id %in% f$finding_id
    if (any(bad)) out$e_f <- eb_issue("error", "referential_integrity", "effect_estimates", e$estimate_id[bad],
                                      "finding_id not found")
  }
  if (nrow(t$studies)) {
    nof <- setdiff(t$studies$study_id, f$study_id)
    if (length(nof)) out$nof <- eb_issue("warning", "empty_study", "studies", nof, "study has no findings")
  }
  eb_bind_issues(out)
}

eb_validate_taxonomy <- function(t, v) {
  s <- t$studies; pc <- t$policy_cases; f <- t$findings; e <- t$effect_estimates
  q <- t$quality_assessments; b <- t$bias_assessments
  inst <- v$instruments$eb_instrument_id; bar <- v$barriers$barrier_id; rat <- v$rationales$rationale_id
  tech <- v$technologies$tech_id; ph <- v$maturity_phases$phase_id; des <- v$designs$design_id
  out <- list(
    eb_check_vocab(s, "research_designs", des, "studies", "study_id", allow_na = FALSE),
    eb_check_vocab(s, "primary_design", des, "studies", "study_id", allow_na = FALSE),
    eb_check_vocab(s, "publication_status", v$publication_status, "studies", "study_id", allow_na = FALSE),
    eb_check_vocab(s, "peer_review_status", v$peer_review_status, "studies", "study_id", allow_na = FALSE),
    eb_check_vocab(s, "full_text_availability", v$full_text_availability, "studies", "study_id", allow_na = FALSE),
    eb_check_vocab(s, "pillars", v$pillars, "studies", "study_id", allow_na = FALSE),
    eb_check_vocab(s, "themes", v$cross_cutting_themes, "studies", "study_id"),
    eb_check_vocab(s, "technologies", tech, "studies", "study_id"),
    eb_check_vocab(s, "review_status", v$verification_statuses, "studies", "study_id", allow_na = FALSE),
    eb_check_vocab(pc, "instrument_ids", inst, "policy_cases", "policy_case_id", allow_na = FALSE),
    eb_check_vocab(pc, "barriers", bar, "policy_cases", "policy_case_id"),
    eb_check_vocab(pc, "rationales", rat, "policy_cases", "policy_case_id"),
    eb_check_vocab(pc, "technologies", tech, "policy_cases", "policy_case_id"),
    eb_check_vocab(pc, "supply_chain_nodes", v$supply_chain_nodes, "policy_cases", "policy_case_id"),
    eb_check_vocab(pc, "geographic_scale", v$geographic_scale, "policy_cases", "policy_case_id"),
    eb_check_vocab(pc, "technical_maturity", ph, "policy_cases", "policy_case_id"),
    eb_check_vocab(pc, "commercial_maturity", ph, "policy_cases", "policy_case_id"),
    eb_check_vocab(pc, "industrial_maturity", ph, "policy_cases", "policy_case_id"),
    eb_check_vocab(pc, "design_features", names(v$design_features), "policy_cases", "policy_case_id"),
    eb_check_vocab(f, "outcome_id", v$outcomes$outcome_id, "findings", "finding_id", allow_na = FALSE),
    eb_check_vocab(f, "pillar", v$pillars, "findings", "finding_id", allow_na = FALSE),
    eb_check_vocab(f, "effect_sign", v$effect_sign, "findings", "finding_id", allow_na = FALSE),
    eb_check_vocab(f, "assessment", v$assessment, "findings", "finding_id", allow_na = FALSE),
    eb_check_vocab(f, "causal_designation", names(v$causal_designation), "findings", "finding_id", allow_na = FALSE),
    eb_check_vocab(f, "strategic_choices", v$strategic_choices, "findings", "finding_id"),
    eb_check_vocab(f, "relevance", v$relevance, "findings", "finding_id", allow_na = FALSE),
    eb_check_vocab(f, "instrument_attribution", v$instrument_attribution, "findings", "finding_id"),
    eb_check_vocab(pc, "primary_instrument", inst, "policy_cases", "policy_case_id"),
    eb_check_vocab(f, "verification_status", v$verification_statuses, "findings", "finding_id", allow_na = FALSE),
    eb_check_vocab(e, "estimate_type", v$estimate_type, "effect_estimates", "estimate_id", allow_na = FALSE),
    eb_check_vocab(e, "significance", v$significance, "effect_estimates", "estimate_id"),
    eb_check_vocab(e, "technology", tech, "effect_estimates", "estimate_id"),
    eb_check_vocab(e, "verification_status", v$verification_statuses, "effect_estimates", "estimate_id", allow_na = FALSE),
    eb_check_vocab(q, "dimension", c(names(v$quality_dimensions), "us_applicability"), "quality_assessments", "study_id"),
    eb_check_vocab(q, "rating", unique(c(v$quality_ratings, v$us_applicability)), "quality_assessments", "study_id",
                   allow_na = FALSE),
    eb_check_vocab(b, "risk", names(v$bias_risks), "bias_assessments", "study_id"),
    eb_check_vocab(b, "level", v$bias_levels, "bias_assessments", "study_id", allow_na = FALSE)
  )
  # A primary instrument must be one of the case's instruments; 'primary' attribution needs one.
  if (nrow(pc) && "primary_instrument" %in% names(pc)) {
    bad <- !is.na(pc$primary_instrument) & !mapply(function(p, l) p %in% eb_split(l), pc$primary_instrument, pc$instrument_ids)
    if (any(bad)) out <- c(out, list(eb_issue("error", "taxonomy", "policy_cases", pc$policy_case_id[bad],
                                              "primary_instrument is not among instrument_ids")))
  }
  if (nrow(f) && "instrument_attribution" %in% names(f)) {
    pri <- pc$primary_instrument[match(f$policy_case_id, pc$policy_case_id)]
    bad <- !is.na(f$instrument_attribution) & f$instrument_attribution == "primary" & is.na(pri)
    if (any(bad)) out <- c(out, list(eb_issue("error", "contradictory_classification", "findings", f$finding_id[bad],
                                              "attribution 'primary' but the policy case has no primary_instrument")))
  }
  # Quality block completeness: every dimension and every bias risk present.
  if (nrow(s)) {
    miss <- lapply(s$study_id, function(id) {
      dims <- q$dimension[q$study_id == id]; risks <- b$risk[b$study_id == id]
      md <- setdiff(c(names(v$quality_dimensions), "us_applicability"), dims)
      mr <- setdiff(names(v$bias_risks), risks)
      if (!length(md) && !length(mr)) return(NULL)
      eb_issue("warning", "incomplete_quality", "quality_assessments", id,
               paste0("missing: ", paste(c(md, mr), collapse = ", ")))
    })
    out <- c(out, miss)
  }
  eb_bind_issues(out)
}

# Crosswalks must point at IDs that exist in the IPS ontology (config/industrial_policy/).
eb_validate_crosswalks <- function(v, ips_instruments, ips_constraints) {
  out <- list()
  ci <- v$instruments
  bad <- ci$mapping_quality != "none" & !ci$ips_instrument_id %in% ips_instruments
  if (any(bad)) out$i <- eb_issue("error", "taxonomy_crosswalk", "instrument_crosswalk", ci$eb_instrument_id[bad],
                                  "ips_instrument_id not in config/industrial_policy/instruments.csv")
  none_bad <- ci$mapping_quality == "none" & !is.na(ci$ips_instrument_id) & nzchar(ci$ips_instrument_id)
  if (any(none_bad)) out$n <- eb_issue("error", "taxonomy_crosswalk", "instrument_crosswalk",
                                       ci$eb_instrument_id[none_bad], "mapping_quality none but an IPS id is set")
  fam <- !ci$family_id %in% v$families$family_id
  if (any(fam)) out$f <- eb_issue("error", "taxonomy_crosswalk", "instrument_crosswalk", ci$eb_instrument_id[fam],
                                  "unknown family_id")
  cb <- v$barriers
  bad <- !cb$ips_constraint_id %in% ips_constraints
  if (any(bad)) out$b <- eb_issue("error", "taxonomy_crosswalk", "barrier_crosswalk", cb$barrier_id[bad],
                                  "ips_constraint_id not in config/industrial_policy/constraints.csv")
  rr <- v$rationales
  bad <- !is.na(rr$ips_constraint_id) & nzchar(rr$ips_constraint_id) & !rr$ips_constraint_id %in% ips_constraints
  if (any(bad)) out$r <- eb_issue("error", "taxonomy_crosswalk", "rationales", rr$rationale_id[bad],
                                  "ips_constraint_id not in IPS constraints")
  dd <- c(ci$eb_instrument_id[duplicated(ci$eb_instrument_id)], cb$barrier_id[duplicated(cb$barrier_id)])
  if (length(dd)) out$d <- eb_issue("error", "taxonomy_crosswalk", "crosswalk", dd, "duplicate vocabulary id")
  eb_bind_issues(out)
}

eb_validate_provenance <- function(t) {
  out <- list()
  s <- t$studies; f <- t$findings; e <- t$effect_estimates
  if (nrow(s)) {
    nolink <- is.na(s$doi) & is.na(s$url)
    if (any(nolink)) out$link <- eb_issue("error", "missing_provenance", "studies", s$study_id[nolink],
                                          "study needs a DOI or URL")
    nosrc <- is.na(s$sources_consulted)
    if (any(nosrc)) out$src <- eb_issue("error", "missing_provenance", "studies", s$study_id[nosrc],
                                        "sources_consulted is empty")
    nosum <- is.na(s$summary)
    if (any(nosum)) out$sum <- eb_issue("warning", "missing_provenance", "studies", s$study_id[nosum], "no summary")
    doi_bad <- !is.na(s$doi) & !grepl("^10\\.[0-9]{4,9}/\\S+$", s$doi)
    if (any(doi_bad)) out$doi <- eb_issue("error", "invalid_identifier", "studies", s$study_id[doi_bad],
                                          "DOI must be bare (10.xxxx/...)")
  }
  if (nrow(f)) {
    noloc <- is.na(f$source_location)
    if (any(noloc)) out$floc <- eb_issue("warning", "missing_source_location", "findings", f$finding_id[noloc],
                                         "finding has no source location")
    nores <- is.na(f$principal_result)
    if (any(nores)) out$fres <- eb_issue("error", "missing_field", "findings", f$finding_id[nores],
                                         "principal_result is empty")
  }
  if (nrow(e)) {
    noloc <- is.na(e$source_location)
    if (any(noloc)) out$eloc <- eb_issue("error", "missing_source_location", "effect_estimates", e$estimate_id[noloc],
                                         "quantitative estimate needs a precise source location")
    vague <- !noloc & !grepl("(table|tab\\.|fig|figure|p\\.|page|pp\\.|eq|equation|section|sec\\.|appendix|col)",
                             tolower(e$source_location))
    if (any(vague)) out$evague <- eb_issue("warning", "missing_source_location", "effect_estimates",
                                           e$estimate_id[vague], "source location is not a page/table/figure/equation")
  }
  eb_bind_issues(out)
}

eb_validate_estimates <- function(t, v) {
  out <- list()
  e <- t$effect_estimates; f <- t$findings
  if (nrow(e) == 0) return(eb_bind_issues(out))
  noval <- is.na(e$estimate)
  if (any(noval)) out$val <- eb_issue("error", "missing_field", "effect_estimates", e$estimate_id[noval],
                                      "estimate is not numeric")
  nounit <- is.na(e$unit)
  if (any(nounit)) out$unit <- eb_issue("error", "inconsistent_units", "effect_estimates", e$estimate_id[nounit],
                                        "unit is required")
  nu <- !is.na(e$normalized_estimate) & is.na(e$normalized_unit)
  if (any(nu)) out$nu <- eb_issue("error", "inconsistent_units", "effect_estimates", e$estimate_id[nu],
                                  "normalized_estimate without normalized_unit")
  both <- !is.na(e$ci_lower) & !is.na(e$ci_upper)
  inv <- both & e$ci_lower > e$ci_upper
  if (any(inv)) out$ci1 <- eb_issue("error", "invalid_confidence_interval", "effect_estimates", e$estimate_id[inv],
                                    "ci_lower > ci_upper")
  outside <- both & !inv & !noval & (e$estimate < e$ci_lower - 1e-9 | e$estimate > e$ci_upper + 1e-9)
  if (any(outside)) out$ci2 <- eb_issue("error", "invalid_confidence_interval", "effect_estimates",
                                        e$estimate_id[outside], "estimate outside its confidence interval")
  half <- xor(!is.na(e$ci_lower), !is.na(e$ci_upper))
  if (any(half)) out$ci3 <- eb_issue("error", "invalid_confidence_interval", "effect_estimates", e$estimate_id[half],
                                     "only one CI bound given")
  lvl <- both & (is.na(e$ci_level) | e$ci_level <= 0 | e$ci_level >= 1)
  if (any(lvl)) out$ci4 <- eb_issue("error", "invalid_confidence_interval", "effect_estimates", e$estimate_id[lvl],
                                    "ci_level must be in (0, 1)")
  se <- !is.na(e$standard_error) & e$standard_error < 0
  if (any(se)) out$se <- eb_issue("error", "invalid_confidence_interval", "effect_estimates", e$estimate_id[se],
                                  "negative standard error")
  # Unit consistency within an outcome measure of one finding.
  key <- paste(e$finding_id, tolower(e$outcome_measure))
  for (k in unique(key[duplicated(key)])) {
    u <- unique(e$unit[key == k])
    if (length(u) > 1) out[[paste0("u", k)]] <- eb_issue("warning", "inconsistent_units", "effect_estimates",
                                                         e$estimate_id[key == k][1],
                                                         paste0("same outcome measure reported in units: ",
                                                                paste(u, collapse = " / ")))
  }
  # Estimate type must be compatible with the finding's causal designation.
  des <- f$causal_designation[match(e$finding_id, f$finding_id)]
  ok <- mapply(function(d, ty) is.na(d) || is.na(ty) || ty %in% v$estimate_type_by_designation[[d]], des, e$estimate_type)
  if (any(!ok)) out$ty <- eb_issue("error", "contradictory_classification", "effect_estimates", e$estimate_id[!ok],
                                   paste0("estimate_type incompatible with finding designation: ",
                                          des[!ok], " / ", e$estimate_type[!ok]))
  # Significance vs CI: a 95% CI excluding zero cannot be 'not_significant'.
  ns <- both & !is.na(e$significance) & e$significance == "not_significant" & !is.na(e$ci_level) &
    abs(e$ci_level - 0.95) < 1e-9 & (e$ci_lower > 0 | e$ci_upper < 0)
  if (any(ns)) out$sig <- eb_issue("warning", "contradictory_classification", "effect_estimates", e$estimate_id[ns],
                                   "95% CI excludes zero but marked not_significant")
  eb_bind_issues(out)
}

eb_validate_classifications <- function(t, v) {
  out <- list()
  f <- t$findings; s <- t$studies
  if (nrow(f) == 0) return(eb_bind_issues(out))
  designs <- s$research_designs[match(f$study_id, s$study_id)]
  req <- v$causal_design_requirements
  bad <- mapply(function(d, ds) {
    if (is.na(d) || is.null(req[[d]])) return(FALSE)
    !any(eb_split(ds) %in% req[[d]])
  }, f$causal_designation, designs)
  if (any(bad)) out$cd <- eb_issue("error", "contradictory_classification", "findings", f$finding_id[bad],
                                   paste0(f$causal_designation[bad], " requires a matching research design"))
  # Theory-only studies cannot carry empirical designations.
  theory_only <- vapply(designs, function(ds) all(eb_split(ds) %in% c("theoretical", "literature_review")), logical(1))
  emp <- theory_only & f$causal_designation %in% c("causal_experimental", "causal_quasi_experimental",
                                                   "associational", "descriptive")
  if (any(emp)) out$th <- eb_issue("error", "contradictory_classification", "findings", f$finding_id[emp],
                                   "theory/review-only study recorded an empirical designation")
  # Sign and assessment must agree.
  nullsign <- f$effect_sign == "no_detectable_effect" & !f$assessment %in% c("null", "mixed")
  if (any(nullsign, na.rm = TRUE)) out$ns <- eb_issue("error", "contradictory_classification", "findings",
                                                      f$finding_id[which(nullsign)],
                                                      "no_detectable_effect must be assessed null or mixed")
  nullass <- f$assessment == "null" & !f$effect_sign %in% c("no_detectable_effect", "mixed")
  if (any(nullass, na.rm = TRUE)) out$na <- eb_issue("error", "contradictory_classification", "findings",
                                                     f$finding_id[which(nullass)],
                                                     "assessment null needs effect_sign no_detectable_effect or mixed")
  mech <- f$assessment == "mechanism_only" & !f$causal_designation %in% c("theoretical_mechanism",
                                                                          "qualitative_mechanism", "modelled",
                                                                          "synthesis", "causal_structural")
  if (any(mech, na.rm = TRUE)) out$me <- eb_issue("warning", "contradictory_classification", "findings",
                                                  f$finding_id[which(mech)],
                                                  "mechanism_only assessment on an empirical finding")
  # Activity outcomes cannot be assessed on welfare/competitiveness words alone: flag favourable activity findings that
  # claim productivity or competitiveness in their text (principle: never infer them from activity).
  act <- v$outcomes$activity_measure[match(f$outcome_id, v$outcomes$outcome_id)]
  claims <- grepl("competitiv|productiv|welfare", tolower(f$principal_result)) & !is.na(act) & act &
    f$assessment == "favourable"
  if (any(claims)) out$act <- eb_issue("warning", "activity_vs_welfare", "findings", f$finding_id[claims],
                                       "activity outcome described in productivity/competitiveness/welfare terms; split into a separate finding")
  eb_bind_issues(out)
}

eb_validate_verification <- function(t, v) {
  out <- list()
  human <- v$human_only_statuses
  chk <- function(df, id_col, table) {
    if (nrow(df) == 0) return(NULL)
    vb <- if ("verified_by" %in% names(df)) df$verified_by else rep(NA_character_, nrow(df))
    st <- if ("verification_status" %in% names(df)) df$verification_status else df$review_status
    bad <- st %in% human & eb_is_ai(vb)
    if (any(bad)) eb_issue("error", "unverified_human_status", table, df[[id_col]][bad],
                           "researcher_verified / approved statuses need a named human verified_by")
  }
  out$s <- chk(t$studies, "study_id", "studies")
  out$f <- chk(t$findings, "finding_id", "findings")
  out$e <- chk(t$effect_estimates, "estimate_id", "effect_estimates")
  # An estimate cannot be more verified than its finding.
  e <- t$effect_estimates; f <- t$findings
  if (nrow(e)) {
    fr <- eb_status_rank(f$verification_status[match(e$finding_id, f$finding_id)], v)
    er <- eb_status_rank(e$verification_status, v)
    bad <- !is.na(fr) & !is.na(er) & er > fr
    if (any(bad)) out$ef <- eb_issue("warning", "verification_order", "effect_estimates", e$estimate_id[bad],
                                     "estimate verified further than its finding")
  }
  eb_bind_issues(out)
}

# Duplicate studies and publication-version duplication (WP and journal versions recorded twice).
eb_validate_duplicates <- function(t) {
  out <- list()
  # Duplicate findings: same study, outcome and near-identical result text.
  f <- t$findings
  if (nrow(f) > 1) {
    k <- paste(f$study_id, f$policy_case_id, f$outcome_id, substr(eb_norm_title(f$principal_result), 1, 80))
    dd <- f$finding_id[duplicated(k)]
    if (length(dd)) out$fd <- eb_issue("warning", "duplicate_record", "findings", dd, "possible duplicate finding")
  }
  s <- t$studies
  if (nrow(s) < 2) return(eb_bind_issues(out))
  doi <- tolower(s$doi)
  d <- unique(doi[!is.na(doi) & duplicated(doi)])
  if (length(d)) out$doi <- eb_issue("error", "duplicate_study", "studies", s$study_id[doi %in% d], "duplicate DOI")
  nt <- eb_norm_title(s$title)
  d <- unique(nt[!is.na(nt) & duplicated(nt)])
  if (length(d)) out$title <- eb_issue("error", "publication_version_duplication", "studies",
                                       s$study_id[nt %in% d], "same title recorded as separate studies")
  # A related version pointing at another study's DOI or URL.
  # Only entries that claim to be another version of the same work (working paper, preprint, published, earlier or later
  # version) count; follow-up reports and companion works (relation related_report / related_work) are separate studies.
  for (i in seq_len(nrow(s))) {
    rv <- tolower(s$related_versions[i])
    if (is.na(rv)) next
    ents <- strsplit(rv, "|", fixed = TRUE)[[1]]
    ents <- ents[grepl("^\\s*[^:]*(version|working_paper|preprint|published|discussion_paper|wp)", ents)]
    if (!length(ents)) next
    rv <- paste(ents, collapse = "|")
    others <- setdiff(seq_len(nrow(s)), i)
    hit <- others[vapply(others, function(j) {
      any(vapply(c(tolower(s$doi[j]), tolower(s$url[j])), function(k) !is.na(k) && nchar(k) > 8 &&
                   grepl(k, rv, fixed = TRUE), logical(1)))
    }, logical(1))]
    if (length(hit)) out[[paste0("rv", i)]] <- eb_issue("error", "publication_version_duplication", "studies",
                                                        s$study_id[i], paste0("related version is study ",
                                                                              paste(s$study_id[hit], collapse = ", ")))
  }
  eb_bind_issues(out)
}

# Curated cross-study tables: every source id must resolve; controlled values must be valid.
eb_validate_curated <- function(cur, t, v) {
  out <- list()
  fids <- t$findings$finding_id; sids <- t$studies$study_id; eids <- t$effect_estimates$estimate_id
  inst <- v$instruments$eb_instrument_id
  ref_check <- function(df, col, valid, table, id_col, sev = "error") {
    if (is.null(df) || nrow(df) == 0 || !col %in% names(df)) return(NULL)
    eb_check_vocab(df, col, valid, table, id_col, check = "referential_integrity", severity = sev)
  }
  pi <- cur$policy_interactions
  if (!is.null(pi) && nrow(pi)) {
    out <- c(out, list(
      ref_check(pi, "source_finding_ids", fids, "policy_interactions", "interaction_id"),
      ref_check(pi, "source_study_ids", sids, "policy_interactions", "interaction_id"),
      eb_check_vocab(pi, "intervention_a", inst, "policy_interactions", "interaction_id", allow_na = FALSE),
      eb_check_vocab(pi, "intervention_b", inst, "policy_interactions", "interaction_id", allow_na = FALSE),
      eb_check_vocab(pi, "additional_interventions", inst, "policy_interactions", "interaction_id"),
      eb_check_vocab(pi, "interaction_type", names(v$interaction_types), "policy_interactions", "interaction_id",
                     allow_na = FALSE),
      eb_check_vocab(pi, "evidence_basis", v$interaction_evidence_basis, "policy_interactions", "interaction_id",
                     allow_na = FALSE)))
    emp <- pi$evidence_basis == "empirically_established" & is.na(pi$source_finding_ids)
    if (any(emp)) out$pie <- eb_issue("error", "missing_provenance", "policy_interactions", pi$interaction_id[emp],
                                      "empirically_established interaction needs source findings")
  }
  sq <- cur$sequencing_cases
  if (!is.null(sq) && nrow(sq)) {
    out <- c(out, list(
      ref_check(sq, "source_finding_ids", fids, "sequencing_cases", "sequence_id"),
      eb_check_vocab(sq, "sequencing_type", v$sequencing_types, "sequencing_cases", "sequence_id", allow_na = FALSE),
      eb_check_vocab(sq, "evidence_basis", v$sequencing_evidence_basis, "sequencing_cases", "sequence_id",
                     allow_na = FALSE)))
  }
  for (nm in c("institutional_cases", "interoperability_cases")) {
    df <- cur[[nm]]
    if (!is.null(df) && nrow(df)) out <- c(out, list(
      ref_check(df, "source_study_ids", sids, nm, "case_id"),
      ref_check(df, "source_finding_ids", fids, nm, "case_id")))
  }
  cl <- cur$claim_evidence
  if (!is.null(cl) && nrow(cl)) {
    out <- c(out, list(
      ref_check(cl, "finding_id", fids, "claim_evidence", "claim_id"),
      eb_check_vocab(cl, "stance", v$claim_stance, "claim_evidence", "claim_id", allow_na = FALSE)))
  }
  cr <- cur$claim_registry
  if (!is.null(cr) && nrow(cr)) {
    out <- c(out, list(eb_check_vocab(cr, "confidence", v$claim_confidence, "claim_registry", "claim_id",
                                      allow_na = FALSE),
                       eb_check_vocab(cr, "claim_type", v$claim_type, "claim_registry", "claim_id")))
    if (!is.null(cl) && nrow(cl)) {
      orphan <- setdiff(cl$claim_id, cr$claim_id)
      if (length(orphan)) out$orph <- eb_issue("error", "referential_integrity", "claim_evidence", orphan,
                                               "claim_id not in claim registry")
    }
  }
  pr <- cur$parameter_registry
  if (!is.null(pr) && nrow(pr)) out <- c(out, list(eb_validate_parameters(pr, t, v)))
  eb_bind_issues(out)
}

# Parameters: observed estimates must cite effect estimates; approved parameters need approved, human-verified sources.
eb_validate_parameters <- function(pr, t, v) {
  out <- list()
  eids <- t$effect_estimates$estimate_id
  out$st <- eb_check_vocab(pr, "calibration_status", v$parameter_calibration_status, "parameter_registry",
                           "parameter_id", allow_na = FALSE)
  out$ap <- eb_check_vocab(pr, "human_approval_status", v$parameter_approval_status, "parameter_registry",
                           "parameter_id", allow_na = FALSE)
  out$ref <- eb_check_vocab(pr, "source_estimate_ids", eids, "parameter_registry", "parameter_id",
                            check = "referential_integrity")
  num <- function(x) suppressWarnings(as.numeric(x))
  obs <- pr$calibration_status == "observed_estimate" & is.na(pr$source_estimate_ids)
  if (any(obs)) out$obs <- eb_issue("error", "missing_provenance", "parameter_registry", pr$parameter_id[obs],
                                    "observed_estimate parameter cites no effect estimate")
  gap_val <- pr$calibration_status == "data_gap" & !is.na(num(pr$central_estimate))
  if (any(gap_val)) out$gap <- eb_issue("error", "unsupported_model_export", "parameter_registry",
                                        pr$parameter_id[gap_val], "a data_gap parameter must not carry a value")
  has_val <- !is.na(num(pr$central_estimate))
  nounit <- has_val & (is.na(pr$original_units) | is.na(pr$model_units))
  if (any(nounit)) out$u <- eb_issue("error", "inconsistent_units", "parameter_registry", pr$parameter_id[nounit],
                                     "parameter value needs original_units and model_units")
  lo <- num(pr$lower_bound); hi <- num(pr$upper_bound); ce <- num(pr$central_estimate)
  bnd <- !is.na(lo) & !is.na(hi) & (lo > hi | (!is.na(ce) & (ce < lo | ce > hi)))
  if (any(bnd)) out$b <- eb_issue("error", "invalid_confidence_interval", "parameter_registry",
                                  pr$parameter_id[bnd], "bounds inconsistent with central estimate")
  appr <- pr$human_approval_status == "approved"
  if (any(appr)) {
    e <- t$effect_estimates
    for (i in which(appr)) {
      src <- eb_split(pr$source_estimate_ids[i])
      st <- e$verification_status[match(src, e$estimate_id)]
      if (!length(src) || any(is.na(st)) ||
          any(eb_status_rank(st, v) < eb_status_rank(v$model_min_status, v))) {
        out[[paste0("a", i)]] <- eb_issue("error", "unverified_quantitative_parameter", "parameter_registry",
                                          pr$parameter_id[i],
                                          "approved parameter rests on estimates not approved for model calibration")
      }
      if (eb_is_ai(pr$approved_by[i])) out[[paste0("h", i)]] <- eb_issue("error", "unverified_human_status",
                                                                        "parameter_registry", pr$parameter_id[i],
                                                                        "approved parameter needs a named human approver")
    }
  }
  eb_bind_issues(out)
}

eb_validate_all <- function(t, v, cur = list(), ips_instruments = NULL, ips_constraints = NULL) {
  eb_bind_issues(list(
    eb_validate_ids(t),
    eb_validate_references(t),
    eb_validate_taxonomy(t, v),
    if (!is.null(ips_instruments)) eb_validate_crosswalks(v, ips_instruments, ips_constraints),
    eb_validate_provenance(t),
    eb_validate_estimates(t, v),
    eb_validate_classifications(t, v),
    eb_validate_verification(t, v),
    eb_validate_duplicates(t),
    eb_validate_curated(cur, t, v)
  ))
}
