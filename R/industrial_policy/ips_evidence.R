# Industrial Policy Strength: the evidence layer (methodology 0.10.0, docs/industrial-policy-strength-methodology.md
# section 10). Pure; no IO.
#
# Policy FIT (does the instrument's mechanism match the cell's binding constraint?) stays a theoretical judgement in
# fit_instrument_constraint.csv. This file reports, BESIDE fit and never multiplied into strength, what the NEIS
# Industrial Policy Evidence Base says about the same instrument x constraint pair: how much empirical evidence exists,
# what it found, how much of it can be attributed to the instrument (rather than to a package it sat in), and at which
# maturity it was observed. Absence of evidence is reported as `evidence_gap`; it never lowers a score.
#
#   ips_eb_categorize(d)                  the Evidence Base synthesis rule (R/evidence_base/eb_synthesis.R, eb_categorize)
#   ips_evidence_snapshot(tables, xw)     instrument x constraint evidence table from compiled Evidence Base tables
#   ips_evidence_lookup(ev, a, c, mat)    one pair's evidence, with applicability at the cell's maturity
#   ips_cell_evidence(contrib, recs, ev, ctx)  per-record rows and a cell summary (coverage shares by evidence status)

# Evidence classes, as the Evidence Base defines them from causal_designation (EVIDENCE_QUALITY_FRAMEWORK.md section 2).
IPS_EB_CLASS <- c(causal_experimental = "causal", causal_quasi_experimental = "causal", causal_structural = "structural",
                  associational = "associational", descriptive = "descriptive", modelled = "modelled",
                  theoretical_mechanism = "theory", qualitative_mechanism = "qualitative", synthesis = "synthesis")
IPS_EB_EMPIRICAL <- c("causal", "structural", "associational", "descriptive", "qualitative")
# The Evidence Base's verification ladder; synthesis counts findings at draft_extraction or above (vocab.yml).
IPS_EB_LADDER <- c("discovered", "screened", "abstract_reviewed", "full_text_reviewed", "draft_extraction", "source_checked",
                   "researcher_verified", "approved_for_model_calibration")

# The Evidence Base category rule, unchanged: a description of the corpus, not a verdict on the instrument.
#   evidence_gap / theoretical_only / adverse / null / mixed / supported (favourable only, >= 2 causal or structural
#   studies) / conditional (favourable only, otherwise).
ips_eb_categorize <- function(d) {
  if (is.null(d) || nrow(d) == 0) return("evidence_gap")
  emp <- d[d$evidence_class %in% IPS_EB_EMPIRICAL, , drop = FALSE]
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

# tables: list(findings, policy_case_instruments, policy_case_barriers, policy_cases) as compiled by the Evidence Base
# (outputs/evidence_base/tables/*.csv). xw: list(instruments = instrument_crosswalk.csv, barriers = barrier_crosswalk.csv,
# maturity = maturity_phases.csv). pool_mappings: which crosswalk qualities pool an Evidence Base instrument or barrier into
# an IPS id. Mirror-image mappings (trade_liberalization is the opposite of a tariff) are never pooled.
#
# One row per IPS instrument x IPS constraint (constraint "_any" = every finding on the instrument, whatever the barrier).
# Two categories: `category_all` uses every finding of a policy case for every instrument tagged on it (as the Evidence
# Base does); `category_attributable` uses only single-instrument policy cases, the findings that can be attributed to
# the instrument. Both are reported; neither is a verdict.
ips_evidence_snapshot <- function(tables, xw, pool_mappings = c("exact", "narrower"), never_pool = c("trade_liberalization")) {
  f <- tables$findings
  rk <- match(f$verification_status, IPS_EB_LADDER)
  f <- f[!is.na(rk) & rk >= match("draft_extraction", IPS_EB_LADDER), , drop = FALSE]
  f$evidence_class <- unname(IPS_EB_CLASS[f$causal_designation])
  pci <- tables$policy_case_instruments; pcb <- tables$policy_case_barriers; pc <- tables$policy_cases
  n_inst <- table(pci$policy_case_id)
  ix <- xw$instruments[xw$instruments$mapping_quality %in% pool_mappings & !is.na(xw$instruments$ips_instrument_id) &
                         nzchar(xw$instruments$ips_instrument_id) & !xw$instruments$eb_instrument_id %in% never_pool, ]
  bx <- xw$barriers[xw$barriers$mapping_quality %in% pool_mappings & !is.na(xw$barriers$ips_constraint_id) &
                      nzchar(xw$barriers$ips_constraint_id), ]
  mat_map <- setNames(xw$maturity$ips_maturity_id, xw$maturity$phase_id)
  links <- do.call(rbind, lapply(seq_len(nrow(f)), function(i) {
    case <- f$policy_case_id[i]
    if (is.na(case) || !nzchar(case)) return(NULL)
    ins <- pci$eb_instrument_id[pci$policy_case_id == case]
    ips_i <- unique(ix$ips_instrument_id[ix$eb_instrument_id %in% ins])
    if (!length(ips_i)) return(NULL)
    bars <- pcb$barrier_id[pcb$policy_case_id == case]
    ips_c <- unique(bx$ips_constraint_id[bx$barrier_id %in% bars])
    m <- pc$industrial_maturity[match(case, pc$policy_case_id)]
    g <- expand.grid(ips_instrument_id = ips_i, ips_constraint_id = c("_any", ips_c), stringsAsFactors = FALSE)
    cbind(g, f[rep(i, nrow(g)), c("finding_id", "study_id", "assessment", "evidence_class", "verification_status")],
          single_instrument = as.integer(n_inst[[case]]) == 1L,
          ips_maturity = if (is.na(m) || is.null(mat_map[m]) || is.na(mat_map[m])) "unknown" else unname(mat_map[m]),
          stringsAsFactors = FALSE, row.names = NULL)
  }))
  if (is.null(links) || !nrow(links)) return(data.frame())
  key <- paste(links$ips_instrument_id, links$ips_constraint_id, sep = "\r")
  out <- lapply(split(links, key), function(d) {
    emp <- d[d$evidence_class %in% IPS_EB_EMPIRICAL, , drop = FALSE]
    att <- d[d$single_instrument, , drop = FALSE]
    mt <- table(d$ips_maturity[!duplicated(d$finding_id)])
    data.frame(ips_instrument_id = d$ips_instrument_id[1], ips_constraint_id = d$ips_constraint_id[1],
               n_studies = length(unique(d$study_id)), n_findings = length(unique(d$finding_id)),
               n_empirical = length(unique(emp$finding_id)),
               n_causal = length(unique(d$finding_id[d$evidence_class %in% c("causal", "structural")])),
               n_source_checked = length(unique(d$finding_id[d$verification_status %in% c("source_checked", "researcher_verified",
                                                                                          "approved_for_model_calibration")])),
               n_favourable = length(unique(emp$finding_id[emp$assessment %in% "favourable"])),
               n_null = length(unique(emp$finding_id[emp$assessment %in% "null"])),
               n_adverse = length(unique(emp$finding_id[emp$assessment %in% "adverse"])),
               n_mixed = length(unique(emp$finding_id[emp$assessment %in% "mixed"])),
               category_all = ips_eb_categorize(d),
               n_findings_attributable = length(unique(att$finding_id)),
               category_attributable = ips_eb_categorize(att),
               findings_by_maturity = paste(sprintf("%s:%d", names(mt), as.integer(mt)), collapse = "|"),
               study_ids = paste(sort(unique(d$study_id)), collapse = "|"),
               stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, out); rownames(out) <- NULL
  out[order(out$ips_instrument_id, out$ips_constraint_id != "_any", out$ips_constraint_id), ]
}

# One instrument x constraint pair, with applicability at the cell's maturity. Never a number that enters a score.
ips_evidence_lookup <- function(ev, archetype, constraint, maturity = NA_character_) {
  empty <- list(ips_instrument_id = archetype, ips_constraint_id = constraint, category_all = "evidence_gap",
                category_attributable = "evidence_gap", n_studies = 0L, n_findings = 0L, n_causal = 0L,
                n_findings_attributable = 0L, n_at_maturity = 0L, applicability = "no_evidence", study_ids = "")
  if (is.null(ev) || !nrow(ev) || is.na(archetype)) return(empty)
  r <- ev[ev$ips_instrument_id == archetype & ev$ips_constraint_id == constraint, , drop = FALSE]
  if (!nrow(r)) return(empty)
  r <- r[1, ]
  bm <- strsplit(strsplit(r$findings_by_maturity, "|", fixed = TRUE)[[1]], ":", fixed = TRUE)
  bm <- setNames(as.integer(vapply(bm, `[`, character(1), 2)), vapply(bm, `[`, character(1), 1))
  k <- if (!is.na(maturity) && maturity %in% names(bm)) bm[[maturity]] else 0L
  app <- if (r$n_findings == 0) "no_evidence" else if (is.na(maturity)) "maturity_unknown" else
    if (k > 0) "observed_at_this_maturity" else "observed_at_other_maturities_only"
  list(ips_instrument_id = archetype, ips_constraint_id = constraint, category_all = r$category_all,
       category_attributable = r$category_attributable, n_studies = r$n_studies, n_findings = r$n_findings,
       n_causal = r$n_causal, n_findings_attributable = r$n_findings_attributable, n_at_maturity = k, applicability = app,
       study_ids = r$study_ids)
}

# Evidence status groups used only to summarise a cell (descriptive; a group is not a verdict).
ips_evidence_group <- function(cat) {
  ifelse(cat %in% c("supported", "conditional"), "favourable_only",
  ifelse(cat %in% c("mixed", "null", "adverse"), "contested_or_negative",
  ifelse(cat %in% "theoretical_only", "theory_only", "evidence_gap")))
}

# Per record in the cell: the evidence for its instrument on the constraint where it contributes most (else "_any"), and
# a cell summary: the share of the cell's coverage (contribution-weighted) resting on each evidence group.
ips_cell_evidence <- function(contrib, recs, ev, ctx) {
  if (is.null(recs) || !length(recs)) return(list(records = NULL, summary = list(n_records = 0L)))
  rows <- lapply(recs, function(r) {
    cr <- if (is.null(contrib) || !nrow(contrib)) NULL else contrib[contrib$policy_id == r$policy_id & !is.na(contrib$e) & contrib$e > 0, ]
    best_c <- if (is.null(cr) || !nrow(cr)) "_any" else cr$constraint_id[which.max(cr$e)]
    e_sum <- if (is.null(cr) || !nrow(cr)) 0 else sum(cr$e)
    lk <- ips_evidence_lookup(ev, r$instrument_archetype, best_c, ctx$maturity %||% NA_character_)
    if (lk$n_findings == 0 && best_c != "_any") {
      any <- ips_evidence_lookup(ev, r$instrument_archetype, "_any", ctx$maturity %||% NA_character_)
      lk$instrument_any_category <- any$category_all; lk$instrument_any_findings <- any$n_findings
    } else { lk$instrument_any_category <- NA_character_; lk$instrument_any_findings <- NA_integer_ }
    data.frame(policy_id = r$policy_id, instrument_archetype = r$instrument_archetype, constraint_id = best_c,
               contribution = e_sum, category_all = lk$category_all, category_attributable = lk$category_attributable,
               n_studies = lk$n_studies, n_causal = lk$n_causal, n_findings_attributable = lk$n_findings_attributable,
               applicability = lk$applicability, instrument_any_category = lk$instrument_any_category,
               instrument_any_findings = lk$instrument_any_findings, study_ids = lk$study_ids, stringsAsFactors = FALSE)
  })
  d <- do.call(rbind, rows)
  d$group <- ips_evidence_group(d$category_all)
  tot <- sum(d$contribution)
  share <- function(g) if (tot > 0) sum(d$contribution[d$group == g]) / tot else NA_real_
  list(records = d, summary = list(
    n_records = nrow(d),
    coverage_share_favourable_only = share("favourable_only"),
    coverage_share_contested_or_negative = share("contested_or_negative"),
    coverage_share_theory_only = share("theory_only"),
    coverage_share_evidence_gap = share("evidence_gap"),
    n_records_attributable_evidence = sum(d$n_findings_attributable > 0),
    n_records_observed_at_maturity = sum(d$applicability == "observed_at_this_maturity")))
}
