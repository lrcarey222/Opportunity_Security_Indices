# Industrial Capability Space: Outputs B (capability map), H (quantitative evidence inventory) and I
# (capability preservation research matrix) built from the registries (pure; no IO).

# Output H categories required by the brief, mapped from relationship types.
CS_EVIDENCE_CATEGORIES <- c(
  competition_innovation = "Competition effects on innovation",
  entry_incumbent_response = "Competition effects on innovation",
  import_exposure_productivity = "Competition effects on productivity",
  input_liberalization_productivity = "Competition effects on productivity",
  fdi_supplier_productivity = "Foreign investment spillovers",
  fdi_horizontal_spillover = "Foreign investment spillovers",
  jv_technology_transfer = "Foreign investment spillovers",
  worker_mobility_diffusion = "Foreign investment spillovers",
  learning_by_doing = "Learning by doing",
  scale_capability_accumulation = "Learning by doing",
  absorptive_capacity = "Supplier development and absorptive capacity",
  clustering_productivity = "Agglomeration effects",
  relatedness_diversification = "Agglomeration effects",
  exit_capability_depreciation = "Industrial exit and capability loss",
  production_network_propagation = "Production networks",
  industrial_policy_outcomes = "Industrial policy outcomes")

# Join relationship links to Evidence Base studies, findings and estimates -> one row per link.
cs_evidence_inventory <- function(links, studies, findings, estimates) {
  l <- links
  l$category <- unname(CS_EVIDENCE_CATEGORIES[l$relationship_type])
  l$category[is.na(l$category)] <- "Other"
  s <- studies[, intersect(c("study_id", "title", "authors", "year", "journal_or_publisher", "doi", "full_text_availability", "review_status", "countries", "study_period"), names(studies))]
  f <- findings[, intersect(c("finding_id", "outcome_id", "effect_sign", "causal_designation", "principal_result", "source_location", "verification_status"), names(findings))]
  names(f)[names(f) == "source_location"] <- "finding_location"
  names(f)[names(f) == "verification_status"] <- "finding_verification"
  e <- estimates[, intersect(c("estimate_id", "outcome_measure", "treatment_measure", "estimate", "unit", "estimate_type", "standard_error", "ci_lower", "ci_upper", "ci_level", "significance", "sample_size", "time_horizon", "geography", "source_location", "verification_status"), names(estimates))]
  names(e)[names(e) == "source_location"] <- "estimate_location"
  names(e)[names(e) == "verification_status"] <- "estimate_verification"
  out <- merge(l, s, by = "study_id", all.x = TRUE)
  out <- merge(out, f, by = "finding_id", all.x = TRUE)
  out$estimate_id[!is.na(out$estimate_id) & !nzchar(out$estimate_id)] <- NA
  out <- merge(out, e, by = "estimate_id", all.x = TRUE)
  out$has_estimate <- !is.na(out$estimate)
  out[order(out$category, out$relationship_type, out$study_id, out$link_id), ]
}

cs_evidence_summary <- function(inv) {
  key <- paste(inv$category, inv$causal_credibility, sep = "|")
  agg <- data.frame(
    category = inv$category, causal_credibility = inv$causal_credibility,
    study_id = inv$study_id, has_estimate = inv$has_estimate, conflict = !is.na(inv$conflicts_with) & nzchar(inv$conflicts_with))
  out <- do.call(rbind, lapply(split(agg, key), function(d) data.frame(
    category = d$category[1], causal_credibility = d$causal_credibility[1], n_links = nrow(d),
    n_studies = length(unique(d$study_id)), n_with_estimate = sum(d$has_estimate), n_flagged_conflict = sum(d$conflict))))
  out[order(out$category, out$causal_credibility), ]
}

# Output I: the curated research matrix (one row per capability x dimension) to a wide display table.
CS_PRESERVATION_DIMENSIONS <- c("direct_productivity", "cross_sector_transferability", "knowledge_spillovers",
  "dependence_on_domestic_auto", "dependence_on_scale", "obsolescence_exposure", "recoverability",
  "competition_benefits", "competition_risks", "international_partnership_access")

# The dimension list of a technology: the auto list with dependence_on_domestic_auto replaced by the
# technology's own focal-dependence dimension (e.g. dependence_on_domestic_grid). The auto list is unchanged.
cs_preservation_dimensions <- function(focal_dimension = "dependence_on_domestic_auto") {
  stopifnot(length(focal_dimension) == 1, nzchar(focal_dimension))
  d <- CS_PRESERVATION_DIMENSIONS
  d[d == "dependence_on_domestic_auto"] <- focal_dimension
  d
}

cs_preservation_wide <- function(pm, dimensions = CS_PRESERVATION_DIMENSIONS) {
  pm <- pm[pm$dimension %in% dimensions, ]
  w <- stats::reshape(pm[, c("capability_id", "dimension", "evidence_status")], idvar = "capability_id",
                      timevar = "dimension", direction = "wide")
  names(w) <- sub("^evidence_status\\.", "", names(w))
  w[, c("capability_id", intersect(dimensions, names(w)))]
}

# ---- Output I, derived layer --------------------------------------------------------------------
# Every cell of the preservation matrix records what the module's registries say about one capability on
# one dimension, and how it got there. Nothing is scored or summed across dimensions. Derivation rules
# (docs/capability_space/DIAGNOSTICS.md, Output I):
#   * link-based dimensions take the relationship links whose capability_ids name the capability or its
#     family. All links are tagged at family level; the draft capability-level resolution in
#     link_capability_tags.csv narrows a link to named capabilities (basis "capability_tags_draft"), otherwise
#     capability cells inherit it (basis "family_links"); a link naming the capability directly in its own
#     capability_ids takes precedence (basis "capability_links").
#   * status: no links -> unknown; a link with a conflicts_with flag (a curated, explicit disagreement) ->
#     contested; effect signs are reported but never used to infer conflict, because their meaning depends on
#     the outcome (fewer defects is a "decrease");
#     any credible_causal / plausibly_causal / structural_model link -> partially_evidenced; otherwise
#     hypothesized. "measured" is never derived: it needs a curated override citing module observations.
#   * cross_sector_transferability carries the ontology's curated transferability status (which can be
#     partially_evidenced where the ontology cites evidence); obsolescence_exposure comes from the pilot
#     mapping's transition relations (auto: ICE/EV) and the focal-dependence dimension (auto:
#     dependence_on_domestic_auto; grid: dependence_on_domestic_grid) from the ontology's application domains
#     against the technology's focal_domains: these two are mapping facts, so they are "hypothesized" at most.
#   * curated overrides (data/capability_space/curated/preservation_overrides.csv) replace a derived cell
#     and keep the derived status in derived_status for audit.
CS_PRESERVATION_RELATIONSHIPS <- list(
  direct_productivity = c("learning_by_doing", "clustering_productivity", "import_exposure_productivity"),
  knowledge_spillovers = c("fdi_supplier_productivity", "fdi_horizontal_spillover", "worker_mobility_diffusion",
                           "clustering_productivity", "absorptive_capacity", "relatedness_diversification"),
  dependence_on_scale = c("scale_capability_accumulation", "learning_by_doing"),
  recoverability = c("exit_capability_depreciation"),
  competition_benefits = c("competition_innovation", "entry_incumbent_response", "import_exposure_productivity",
                           "input_liberalization_productivity"),
  competition_risks = c("competition_innovation", "entry_incumbent_response", "import_exposure_productivity",
                        "exit_capability_depreciation"),
  international_partnership_access = c("jv_technology_transfer", "fdi_supplier_productivity", "fdi_horizontal_spillover"))

# Effect signs kept per dimension (benefits = signs that can show a gain, risks = signs that can show a loss).
CS_PRESERVATION_SIGNS <- list(competition_benefits = c("increase", "mixed", "no_detectable_effect"),
                              competition_risks = c("decrease", "mixed", "no_detectable_effect"))

.cs_strong_cred <- c("credible_causal", "plausibly_causal", "structural_model")
.cs_cred_order <- c("credible_causal", "plausibly_causal", "structural_model", "descriptive_correlation",
                    "qualitative", "theoretical")

.cs_link_cell <- function(lk) {
  if (!nrow(lk)) return(list(status = "unknown", n = 0L, links = "", studies = "", best = NA_character_,
                             signs = "", note = "No relationship link in the literature registry."))
  signs <- lk$effect_sign[!is.na(lk$effect_sign)]
  opposing <- all(c("increase", "decrease") %in% signs)
  conflict <- any(!is.na(lk$conflicts_with) & nzchar(lk$conflicts_with))
  best <- .cs_cred_order[min(match(lk$causal_credibility, .cs_cred_order), na.rm = TRUE)]
  status <- if (conflict) "contested" else if (any(lk$causal_credibility %in% .cs_strong_cred))
    "partially_evidenced" else "hypothesized"
  st <- table(signs)
  list(status = status, n = nrow(lk), links = paste(sort(lk$link_id), collapse = ";"),
       studies = paste(sort(unique(lk$study_id)), collapse = ";"), best = best,
       signs = paste(sprintf("%s:%d", names(st), as.integer(st)), collapse = ";"),
       note = sprintf("%d link(s), %d stud%s; strongest design %s%s%s.", nrow(lk), length(unique(lk$study_id)),
                      if (length(unique(lk$study_id)) == 1) "y" else "ies", best,
                      if (opposing) "; effect signs differ across outcomes" else "", if (conflict) "; conflicts flagged" else ""))
}

# capabilities: compiled capabilities table (capability_id, level, family_id, transferability_status,
#   transferability_evidence, applications ';'-collapsed). links: relationship links with effect_sign joined
#   from the Evidence Base findings. ice_ev: the technology's transition summary (auto:
#   capability_ice_ev_summary; grid: capability_transition_summary_grid). overrides: curated cells or NULL.
#   tags: optional capability-level resolution of family tags (data/capability_space/literature/
#   link_capability_tags.csv: link_id, family_id, resolution, capability_ids). A (link, family) pair resolved
#   "specific" reaches only the listed capabilities (basis "capability_tags_draft"); "family_general",
#   "family_tag_doubtful" or no tag row keep the family-wide inheritance (basis "family_links"). Links that name
#   a capability directly in capability_ids (basis "capability_links") take precedence over both. Family rows
#   are unchanged: they take every link tagged with the family.
# The defaults reproduce the auto pilot. Another technology passes its focal_dimension, focal_domains (module.yml
# technologies.<id>.focal_domains), focal_label (used in notes), relation_label / relation_basis (the
# obsolescence note and basis) and, optionally, capability_ids to keep (e.g. those its activities require, plus
# their families).
cs_preservation_matrix <- function(capabilities, links, ice_ev, overrides = NULL, auto_domains = "automotive",
                                   focal_dimension = "dependence_on_domestic_auto", focal_label = "automotive",
                                   relation_label = "ICE/EV", relation_basis = "pilot_mapping_ice_ev",
                                   capability_ids = NULL, tags = NULL) {
  dims <- cs_preservation_dimensions(focal_dimension)
  spec <- list(focal_dimension = focal_dimension, focal_domains = auto_domains, focal_label = focal_label,
               relation_label = relation_label, relation_basis = relation_basis)
  caps <- capabilities[capabilities$level %in% c("family", "capability"), ]
  if (!is.null(capability_ids)) caps <- caps[caps$capability_id %in% capability_ids, ]
  lk_ids <- strsplit(links$capability_ids, ";", fixed = TRUE)
  tag_spec <- if (!is.null(tags) && nrow(tags)) tags[tags$resolution == "specific", ] else NULL   # not `spec` (above)
  tag_key <- if (is.null(tag_spec)) character() else paste(tag_spec$link_id, tag_spec$family_id)
  tag_ids <- if (is.null(tag_spec)) list() else strsplit(tag_spec$capability_ids, ";", fixed = TRUE)
  rows <- list()
  for (i in seq_len(nrow(caps))) {
    cid <- caps$capability_id[i]; fam <- caps$family_id[i]
    own <- vapply(lk_ids, function(x) cid %in% x, logical(1))
    in_fam <- vapply(lk_ids, function(x) fam %in% x, logical(1)) & !own
    tagged <- rep(FALSE, nrow(links)); general <- in_fam
    if (caps$level[i] == "capability" && length(tag_key)) {
      m <- match(paste(links$link_id, fam), tag_key)
      resolved <- in_fam & !is.na(m)
      tagged <- resolved & vapply(seq_along(m), function(k) !is.na(m[k]) && cid %in% tag_ids[[m[k]]], logical(1))
      general <- in_fam & is.na(m)
    }
    for (dim in dims) {
      if (dim %in% names(CS_PRESERVATION_RELATIONSHIPS)) {
        keep <- links$relationship_type %in% CS_PRESERVATION_RELATIONSHIPS[[dim]]
        if (dim %in% names(CS_PRESERVATION_SIGNS)) keep <- keep & links$effect_sign %in% CS_PRESERVATION_SIGNS[[dim]]
        use <- if (any(own & keep)) own & keep else (tagged | general) & keep
        basis <- if (any(own & keep)) "capability_links" else if (any(tagged & keep)) "capability_tags_draft" else
          if (any(general & keep)) "family_links" else "none"
        cell <- .cs_link_cell(links[use, , drop = FALSE])
        rows[[length(rows) + 1]] <- data.frame(capability_id = cid, level = caps$level[i], dimension = dim,
          evidence_status = cell$status, basis = basis, n_links = cell$n, best_design = cell$best,
          effect_signs = cell$signs, link_ids = cell$links, study_ids = cell$studies, note = cell$note)
      } else {
        rows[[length(rows) + 1]] <- .cs_mapping_cell(caps[i, ], dim, ice_ev, spec)
      }
    }
  }
  out <- do.call(rbind, rows)
  out$derived_status <- out$evidence_status
  out$curated <- FALSE
  out$confidence <- NA_character_
  if (!is.null(overrides) && nrow(overrides)) {
    key <- paste(out$capability_id, out$dimension); okey <- paste(overrides$capability_id, overrides$dimension)
    m <- match(okey, key)
    if (anyNA(m)) stop("Preservation override for unknown cell: ", paste(okey[is.na(m)], collapse = ", "))
    out$evidence_status[m] <- overrides$evidence_status
    out$note[m] <- overrides$note
    out$basis[m] <- "curated_override"
    out$curated[m] <- TRUE
    out$confidence[m] <- overrides$confidence
    out$study_ids[m] <- ifelse(nzchar(overrides$refs), overrides$refs, out$study_ids[m])
  }
  rownames(out) <- NULL
  out
}

# Checks a link_capability_tags table against the links and the compiled capabilities. Returns a data frame of
# problems (empty when clean): unknown link, family not tagged on the link, resolution outside the vocabulary,
# "specific" without ids or other resolutions with ids, ids that are not capability-level members of the family,
# duplicate (link, family) rows.
CS_LINK_TAG_RESOLUTIONS <- c("specific", "family_general", "family_tag_doubtful")
cs_validate_link_tags <- function(tags, links, capabilities) {
  bad <- list()
  add <- function(i, issue) bad[[length(bad) + 1]] <<- data.frame(link_id = tags$link_id[i], family_id = tags$family_id[i],
                                                                   issue = issue)
  lk_ids <- setNames(strsplit(links$capability_ids, ";", fixed = TRUE), links$link_id)
  capl <- capabilities[capabilities$level == "capability", ]
  dup <- duplicated(paste(tags$link_id, tags$family_id))
  for (i in seq_len(nrow(tags))) {
    if (dup[i]) add(i, "duplicate (link, family) row")
    if (!tags$link_id[i] %in% names(lk_ids)) { add(i, "unknown link_id"); next }
    if (!tags$family_id[i] %in% lk_ids[[tags$link_id[i]]]) add(i, "family is not tagged on this link")
    if (!tags$resolution[i] %in% CS_LINK_TAG_RESOLUTIONS) { add(i, paste("unknown resolution", tags$resolution[i])); next }
    ids <- if (is.na(tags$capability_ids[i]) || !nzchar(tags$capability_ids[i])) character() else
      strsplit(tags$capability_ids[i], ";", fixed = TRUE)[[1]]
    if (tags$resolution[i] == "specific" && !length(ids)) add(i, "specific resolution without capability_ids")
    if (tags$resolution[i] != "specific" && length(ids)) add(i, "capability_ids given for a non-specific resolution")
    wrong <- setdiff(ids, capl$capability_id[capl$family_id == tags$family_id[i]])
    if (length(wrong)) add(i, paste("not a capability of the family:", paste(wrong, collapse = ", ")))
  }
  if (length(bad)) do.call(rbind, bad) else data.frame(link_id = character(), family_id = character(), issue = character())
}

.cs_mapping_cell <- function(cap, dim, ice_ev, spec) {
  base <- data.frame(capability_id = cap$capability_id, level = cap$level, dimension = dim,
                     evidence_status = "unknown", basis = "none", n_links = 0L, best_design = NA_character_,
                     effect_signs = "", link_ids = "", study_ids = "", note = "")
  if (dim == "cross_sector_transferability") {
    st <- cap$transferability_status
    base$evidence_status <- if (is.na(st) || !nzchar(st)) "unknown" else st
    base$basis <- "ontology_transferability"
    base$note <- if (is.na(cap$transferability_evidence)) "" else cap$transferability_evidence
  } else if (dim == "obsolescence_exposure") {
    r <- ice_ev[ice_ev$capability_id == cap$capability_id, ]
    if (nrow(r)) {
      base$evidence_status <- "hypothesized"; base$basis <- spec$relation_basis
      base$note <- sprintf("%s (%s relations across %d pilot activities: %s).", r$classification[1],
                           spec$relation_label, r$n_activities[1], r$relations[1])
    } else base$note <- "Not required by any pilot activity."
  } else if (dim == spec$focal_dimension) {
    apps <- strsplit(ifelse(is.na(cap$applications), "", cap$applications), ";", fixed = TRUE)[[1]]
    apps <- apps[nzchar(apps)]
    if (length(apps)) {
      other <- setdiff(apps, spec$focal_domains)
      base$evidence_status <- "hypothesized"; base$basis <- "ontology_applications"
      base$note <- sprintf("%d of %d mapped application domains are outside %s (%s).", length(other),
                           length(apps), spec$focal_label, if (length(other)) paste(other, collapse = ", ") else "none")
    } else base$note <- "No application domains mapped."
  }
  base
}

# ---- Output B: capability map of the pilot ----------------------------------------------------------
# One row per capability required by at least one pilot activity: where it is needed, how essential,
# how the technology transition touches it (auto: ICE-to-EV), and how well each requirement is supported.
# Counts only. relation_col names the matrix's relation column and out_col the output column; the defaults
# reproduce the auto map (grid: transition_relation -> transition_relations).
cs_capability_map <- function(matrix, capabilities, relation_col = "ice_ev_relation", out_col = "ice_ev_relations") {
  if (!relation_col %in% names(matrix)) stop("Capability matrix has no column ", relation_col)
  caps <- capabilities[, c("capability_id", "name", "family_id", "level", "transferability_status")]
  rows <- lapply(split(matrix, matrix$capability_id), function(d) data.frame(
    capability_id = d$capability_id[1],
    n_activities = length(unique(d$activity_id)),
    n_essential = sum(d$essentiality == "essential"),
    activities = paste(sort(unique(d$activity_id)), collapse = ";"),
    relations = paste(sort(unique(d[[relation_col]])), collapse = ";"),
    requirement_natures = paste(sort(unique(d$requirement_nature)), collapse = ";"),
    n_strong = sum(d$evidence_strength == "strong"), n_moderate = sum(d$evidence_strength == "moderate"),
    n_weak = sum(d$evidence_strength == "weak"),
    n_low_confidence = sum(d$confidence == "low")))
  out <- do.call(rbind, rows)
  names(out)[names(out) == "relations"] <- out_col
  out <- merge(out, caps, by = "capability_id", all.x = TRUE)
  out[order(out$family_id, out$capability_id), c("capability_id", "name", "family_id", "level", setdiff(names(out),
    c("capability_id", "name", "family_id", "level")))]
}

# ---- Registry spec helpers ----------------------------------------------------------------------------
# Colour palette of a technology's transition relations: one colour per role (new, increasing, declining,
# shared, not_specific) mapped to the technology's own values (module.yml technologies.<id>.transition_values).
# The auto palette is the original Output B palette.
CS_TRANSITION_ROLE_COLOURS <- c(shared = "#7A8B99", increasing = "#2E86AB", new = "#1B998B", declining = "#E07A5F",
                                not_specific = "#C9B79C")

cs_transition_palette <- function(transition_values) {
  tv <- unlist(transition_values)
  vals <- c(shared = "shared", tv[intersect(c("increasing", "new", "declining", "not_specific"), names(tv))])
  if (anyDuplicated(vals)) stop("Duplicate transition values: ", paste(vals[duplicated(vals)], collapse = ", "))
  stats::setNames(unname(CS_TRANSITION_ROLE_COLOURS[names(vals)]), unname(vals))
}

# Capability ids a technology's matrix touches: the required ids, their base capability (manifestation ids are
# <capability>-<suffix>) and their families. Used to keep the grid preservation matrix to grid capabilities.
cs_required_capability_ids <- function(matrix, capabilities) {
  req <- unique(matrix$capability_id)
  base <- capabilities$parent_id[match(req, capabilities$capability_id)]
  base <- base[!is.na(base) & nzchar(base)]
  ids <- unique(c(req, base))
  fam <- capabilities$family_id[match(ids, capabilities$capability_id)]
  unique(c(ids, fam[!is.na(fam) & nzchar(fam)]))
}

# Curated preservation overrides of one technology. A file without a technology column is treated as auto
# (the column was added for the grid pilot; blank means auto). The technology column is dropped.
cs_preservation_overrides_for <- function(overrides, technology = "auto") {
  if (is.null(overrides) || !nrow(overrides)) return(NULL)
  tech <- if ("technology" %in% names(overrides)) overrides$technology else rep(NA_character_, nrow(overrides))
  tech[is.na(tech) | !nzchar(tech)] <- "auto"
  out <- overrides[tech == technology, setdiff(names(overrides), "technology"), drop = FALSE]
  rownames(out) <- NULL
  if (nrow(out)) out else NULL
}

# Empty-state evidence inventory: the auto inventory's columns with zero rows, so a technology without
# literature links still writes a well-formed file.
cs_evidence_inventory_empty <- function(columns) {
  as.data.frame(stats::setNames(replicate(length(columns), character(0), simplify = FALSE), columns),
                stringsAsFactors = FALSE)
}
