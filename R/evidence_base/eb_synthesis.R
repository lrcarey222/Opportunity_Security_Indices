# NEIS Industrial Policy Evidence Base: synthesis. Pure functions over compiled tables.
#
# Synthesis rules (docs/evidence_base/EVIDENCE_QUALITY_FRAMEWORK.md, section "From findings to synthesis categories"):
# * Only findings at or above vocab$synthesis_min_status count.
# * Evidence class of a finding comes from its causal_designation:
#     causal      causal_experimental, causal_quasi_experimental
#     structural  causal_structural
#     associational / descriptive
#     modelled    modelled
#     theory      theoretical_mechanism
#     qualitative qualitative_mechanism
#     synthesis   synthesis (reviews: listed, never counted as independent evidence)
# * Empirical = causal, structural, associational, descriptive, qualitative.
# * Categories per instrument x outcome category (never a ranking across instruments):
#     evidence_gap        no findings
#     theoretical_only    findings exist but none empirical
#     adverse             empirical findings all adverse
#     null                empirical findings all null
#     mixed               empirical findings disagree (favourable with null or adverse, or a mixed finding)
#     supported           favourable only, from >= 2 independent studies with causal or structural identification
#     conditional         favourable only, but from one study, or without causal identification
#   Every category row lists the study and finding ids so a reader can audit it.

EB_CLASS <- c(causal_experimental = "causal", causal_quasi_experimental = "causal", causal_structural = "structural",
              associational = "associational", descriptive = "descriptive", modelled = "modelled",
              theoretical_mechanism = "theory", qualitative_mechanism = "qualitative", synthesis = "synthesis")
EB_EMPIRICAL <- c("causal", "structural", "associational", "descriptive", "qualitative")

eb_eligible_findings <- function(t, v) {
  f <- t$findings
  if (nrow(f) == 0) return(f)
  r <- eb_status_rank(f$verification_status, v)
  f <- f[!is.na(r) & r >= eb_status_rank(v$synthesis_min_status, v), , drop = FALSE]
  f$evidence_class <- unname(EB_CLASS[f$causal_designation])
  f$outcome_category <- v$outcomes$category[match(f$outcome_id, v$outcomes$outcome_id)]
  f
}

# Findings joined to instruments and barriers (one row per finding x instrument x barrier).
eb_finding_links <- function(t, v) {
  f <- eb_eligible_findings(t, v)
  if (nrow(f) == 0) return(data.frame())
  pci <- t$policy_case_instruments; pcb <- t$policy_case_barriers
  rows <- lapply(seq_len(nrow(f)), function(i) {
    pc <- f$policy_case_id[i]
    ins <- if (is.na(pc)) "none" else pci$eb_instrument_id[pci$policy_case_id == pc]
    attr <- f$instrument_attribution[i]
    prim <- if (is.na(pc)) NA_character_ else t$policy_cases$primary_instrument[match(pc, t$policy_cases$policy_case_id)]
    if (is.na(attr) || !nzchar(attr)) attr <- if (length(ins) <= 1) "single" else "package"
    if (attr == "primary" && !is.na(prim)) {
      # credited to the primary instrument only; the others are recorded as package context
      credited <- ifelse(ins == prim, "primary", "package_context")
    } else {
      credited <- rep(if (length(ins) <= 1 && attr != "package") "single" else "package", length(ins))
    }
    bar <- if (is.na(pc)) "none" else pcb$barrier_id[pcb$policy_case_id == pc]
    if (!length(ins)) ins <- "none"
    if (!length(bar)) bar <- "unspecified"
    g <- expand.grid(eb_instrument_id = ins, barrier_id = bar, stringsAsFactors = FALSE)
    g$attribution <- credited[match(g$eb_instrument_id, ins)]
    cbind(f[rep(i, nrow(g)), c("finding_id", "study_id", "policy_case_id", "outcome_id", "outcome_category",
                                "effect_sign", "assessment", "causal_designation", "evidence_class",
                                "verification_status", "relevance", "conditions")], g)
  })
  out <- do.call(rbind, rows)
  out$family_id <- v$instruments$family_id[match(out$eb_instrument_id, v$instruments$eb_instrument_id)]
  rownames(out) <- NULL
  out
}

eb_categorize <- function(df) {
  if (nrow(df) == 0) return("evidence_gap")
  emp <- df[df$evidence_class %in% EB_EMPIRICAL, , drop = FALSE]
  if (nrow(emp) == 0) return("theoretical_only")
  a <- emp$assessment
  a <- a[!is.na(a) & a != "mechanism_only"]
  if (!length(a)) return("theoretical_only")
  if (all(a == "adverse")) return("adverse")
  if (all(a == "null")) return("null")
  if (any(a == "mixed") || (any(a == "favourable") && any(a %in% c("null", "adverse"))) ||
      (any(a == "null") && any(a == "adverse"))) return("mixed")
  fav <- emp[emp$assessment == "favourable", , drop = FALSE]
  strong <- unique(fav$study_id[fav$evidence_class %in% c("causal", "structural")])
  if (length(strong) >= 2) "supported" else "conditional"
}

eb_count_by <- function(df, keys) {
  if (nrow(df) == 0) return(data.frame())
  if (!"attribution" %in% names(df)) df$attribution <- "single"
  grp <- interaction(df[keys], drop = TRUE, sep = "\r")
  out <- lapply(split(df, grp), function(d) {
    # Package findings are reported but never decide an instrument-level category.
    pkg <- d[d$attribution %in% c("package", "package_context"), , drop = FALSE]
    d <- d[!d$attribution %in% c("package", "package_context"), , drop = FALSE]
    if (!nrow(d)) {
      return(cbind(pkg[1, keys, drop = FALSE], data.frame(
        n_studies = 0L, n_findings = 0L, n_causal_findings = 0L, n_favourable = 0L, n_null = 0L, n_adverse = 0L,
        n_mixed = 0L, n_theory_or_model = 0L, n_source_checked = 0L, category = "package_evidence_only",
        study_ids = NA_character_, finding_ids = NA_character_,
        n_package_findings = length(unique(pkg$finding_id)),
        package_finding_ids = paste(sort(unique(pkg$finding_id)), collapse = "|"), stringsAsFactors = FALSE)))
    }
    emp <- d[d$evidence_class %in% EB_EMPIRICAL, , drop = FALSE]
    cbind(d[1, keys, drop = FALSE], data.frame(
      n_studies = length(unique(d$study_id)),
      n_findings = length(unique(d$finding_id)),
      n_causal_findings = length(unique(d$finding_id[d$evidence_class %in% c("causal", "structural")])),
      n_favourable = length(unique(emp$finding_id[emp$assessment == "favourable"])),
      n_null = length(unique(emp$finding_id[emp$assessment == "null"])),
      n_adverse = length(unique(emp$finding_id[emp$assessment == "adverse"])),
      n_mixed = length(unique(emp$finding_id[emp$assessment == "mixed"])),
      n_theory_or_model = length(unique(d$finding_id[d$evidence_class %in% c("theory", "modelled")])),
      n_source_checked = length(unique(d$finding_id[d$verification_status %in%
                                                       c("source_checked", "researcher_verified",
                                                         "approved_for_model_calibration")])),
      category = eb_categorize(d),
      study_ids = paste(sort(unique(d$study_id)), collapse = "|"),
      finding_ids = paste(sort(unique(d$finding_id)), collapse = "|"),
      n_package_findings = length(unique(pkg$finding_id)),
      package_finding_ids = if (nrow(pkg)) paste(sort(unique(pkg$finding_id)), collapse = "|") else NA_character_,
      stringsAsFactors = FALSE))
  })
  out <- do.call(rbind, out)
  rownames(out) <- NULL
  out[do.call(order, unname(as.list(out[keys]))), , drop = FALSE]
}

eb_evidence_map <- function(links) eb_count_by(links, c("family_id", "eb_instrument_id", "barrier_id"))

eb_instrument_outcome <- function(links) eb_count_by(links, c("family_id", "eb_instrument_id", "outcome_category"))

# Gap map: every instrument x barrier pair the IPS fit matrix rates >= 2 (the pairs NEIS treats as a match) and any
# pair with findings, with the empirical evidence available. ips_fit is optional (data frame of instrument_id,
# constraint_id, fit).
eb_gap_map <- function(evmap, v, ips_fit = NULL) {
  pairs <- unique(evmap[, c("eb_instrument_id", "barrier_id")])
  if (!is.null(ips_fit) && nrow(ips_fit)) {
    hi <- ips_fit[!is.na(ips_fit$fit) & ips_fit$fit >= 2, c("instrument_id", "constraint_id")]
    ext <- merge(v$instruments[, c("eb_instrument_id", "ips_instrument_id")], hi,
                 by.x = "ips_instrument_id", by.y = "instrument_id")
    ext <- merge(ext, v$barriers[, c("barrier_id", "ips_constraint_id")], by.x = "constraint_id",
                 by.y = "ips_constraint_id")
    pairs <- unique(rbind(pairs, ext[, c("eb_instrument_id", "barrier_id")]))
  }
  out <- merge(pairs, evmap, by = c("eb_instrument_id", "barrier_id"), all.x = TRUE)
  out$family_id <- v$instruments$family_id[match(out$eb_instrument_id, v$instruments$eb_instrument_id)]
  for (k in c("n_studies", "n_findings", "n_causal_findings")) out[[k]][is.na(out[[k]])] <- 0L
  out$category[is.na(out$category)] <- "evidence_gap"
  out$neis_fit_rated <- FALSE
  if (!is.null(ips_fit) && nrow(ips_fit)) {
    key_ext <- paste(ext$eb_instrument_id, ext$barrier_id)
    out$neis_fit_rated <- paste(out$eb_instrument_id, out$barrier_id) %in% key_ext
  }
  out$gap_status <- ifelse(out$n_findings == 0, "no_evidence",
                    ifelse(out$n_causal_findings == 0, "no_causal_evidence",
                    ifelse(out$n_studies < 2, "single_study", "covered")))
  out <- out[out$barrier_id != "unspecified" & out$eb_instrument_id != "none", , drop = FALSE]
  out[order(out$gap_status, out$family_id, out$eb_instrument_id), c("family_id", "eb_instrument_id", "barrier_id",
                                                                   "neis_fit_rated", "n_studies", "n_findings",
                                                                   "n_causal_findings", "category", "gap_status")]
}

eb_claim_summary <- function(cur, t, v) {
  cr <- cur$claim_registry; ce <- cur$claim_evidence
  if (is.null(cr) || !nrow(cr)) return(data.frame())
  f <- eb_eligible_findings(t, v)
  rows <- lapply(seq_len(nrow(cr)), function(i) {
    id <- cr$claim_id[i]
    e <- if (!is.null(ce) && nrow(ce)) ce[ce$claim_id == id, , drop = FALSE] else data.frame()
    cls <- if (nrow(e)) f$evidence_class[match(e$finding_id, f$finding_id)] else character(0)
    cnt <- function(st) if (nrow(e)) sum(e$stance == st) else 0L
    cntc <- function(st) if (nrow(e)) sum(e$stance == st & cls %in% c("causal", "structural"), na.rm = TRUE) else 0L
    col <- function(k) if (k %in% names(cr)) cr[[k]][i] else NA_character_
    data.frame(claim_id = id, statement = col("statement"), pillar = col("pillar"), confidence = col("confidence"),
               n_supports = cnt("supports"), n_contradicts = cnt("contradicts"), n_qualifies = cnt("qualifies"),
               n_supports_causal = cntc("supports"), n_contradicts_causal = cntc("contradicts"),
               n_studies = if (nrow(e)) length(unique(sub("-f[0-9]+$", "", e$finding_id))) else 0L,
               stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

eb_interaction_matrix <- function(cur) {
  pi <- cur$policy_interactions
  if (is.null(pi) || !nrow(pi)) return(data.frame())
  out <- pi[, intersect(c("interaction_id", "intervention_a", "intervention_b", "interaction_type", "evidence_basis",
                          "outcome_affected", "source_study_ids"), names(pi)), drop = FALSE]
  out[order(out$interaction_type, out$intervention_a), , drop = FALSE]
}

# Design profile: what kinds of evidence the base holds (guards against reading theory as evidence).
eb_design_profile <- function(t, v) {
  sd <- t$study_designs
  if (!nrow(sd)) return(data.frame())
  sd$evidence_class <- v$designs$evidence_class[match(sd$design_id, v$designs$design_id)]
  tab <- as.data.frame(table(sd$design_id), stringsAsFactors = FALSE)
  names(tab) <- c("design_id", "n_studies")
  tab$evidence_class <- v$designs$evidence_class[match(tab$design_id, v$designs$design_id)]
  tab[order(-tab$n_studies), ]
}

eb_synthesize <- function(t, v, cur = list(), ips_fit = NULL) {
  links <- eb_finding_links(t, v)
  evmap <- if (nrow(links)) eb_evidence_map(links) else data.frame()
  list(links = links, evidence_map = evmap,
       instrument_outcome = if (nrow(links)) eb_instrument_outcome(links) else data.frame(),
       gap_map = if (nrow(evmap)) eb_gap_map(evmap, v, ips_fit) else data.frame(),
       claim_summary = eb_claim_summary(cur, t, v),
       interaction_matrix = eb_interaction_matrix(cur),
       design_profile = eb_design_profile(t, v))
}

# Query engine (section 23): filter findings and return them grouped into the seven synthesis categories.
# filters: named list with any of instrument, family, barrier, outcome, outcome_category, technology, country,
# maturity, strategic_choice, min_status.
eb_query <- function(t, v, filters = list()) {
  links <- eb_finding_links(t, v)
  if (!nrow(links)) return(list(category = "evidence_gap", findings = links, by_category = list()))
  keep <- rep(TRUE, nrow(links))
  pc <- t$policy_cases[match(links$policy_case_id, t$policy_cases$policy_case_id), , drop = FALSE]
  has <- function(col, val) vapply(col, function(x) any(eb_split(x) %in% val), logical(1))
  if (!is.null(filters$instrument)) keep <- keep & links$eb_instrument_id %in% filters$instrument
  if (!is.null(filters$family)) keep <- keep & links$family_id %in% filters$family
  if (!is.null(filters$barrier)) keep <- keep & links$barrier_id %in% filters$barrier
  if (!is.null(filters$outcome)) keep <- keep & links$outcome_id %in% filters$outcome
  if (!is.null(filters$outcome_category)) keep <- keep & links$outcome_category %in% filters$outcome_category
  if (!is.null(filters$technology)) keep <- keep & has(pc$technologies, filters$technology)
  if (!is.null(filters$country)) keep <- keep & pc$country %in% filters$country
  if (!is.null(filters$maturity)) keep <- keep & (pc$commercial_maturity %in% filters$maturity |
                                                    pc$industrial_maturity %in% filters$maturity |
                                                    pc$technical_maturity %in% filters$maturity)
  if (!is.null(filters$min_status)) keep <- keep & eb_status_rank(links$verification_status, v) >=
    eb_status_rank(filters$min_status, v)
  sel <- links[keep, , drop = FALSE]
  if (!"attribution" %in% names(sel)) sel$attribution <- "single"
  pkg_ids <- unique(sel$finding_id[sel$attribution %in% c("package", "package_context")])
  if (!is.null(filters$instrument) || !is.null(filters$family)) sel <- sel[!sel$attribution %in% c("package", "package_context"), , drop = FALSE]
  if (!is.null(filters$strategic_choice)) {
    sc <- t$findings$strategic_choices[match(sel$finding_id, t$findings$finding_id)]
    sel <- sel[has(sc, filters$strategic_choice), , drop = FALSE]
  }
  f <- t$findings[match(unique(sel$finding_id), t$findings$finding_id), , drop = FALSE]
  f$evidence_class <- unname(EB_CLASS[f$causal_designation])
  bucket <- ifelse(f$evidence_class %in% c("theory", "modelled", "synthesis"), "theoretical_or_modelled",
            ifelse(f$assessment == "favourable" & !is.na(f$conditions) & nzchar(f$conditions), "conditional",
            ifelse(f$assessment == "favourable", "supported", f$assessment)))
  list(category = eb_categorize(sel), n_studies = length(unique(sel$study_id)), findings = f,
       by_category = split(f$finding_id, bucket), package_findings = setdiff(pkg_ids, f$finding_id))
}
