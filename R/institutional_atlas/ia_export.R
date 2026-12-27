# Institutional Atlas: machine-readable exports (pure). docs/institutional_atlas/EXPORT_SPECIFICATIONS.md.
#
# PAM export: descriptive institutional records per program, in the vocabulary the Portfolio Allocation Model
# needs (authority, appropriation status, eligible instruments/sectors, implementing institutions, geographic
# restrictions, availability, limitations). It deliberately carries NO feasibility score and does not set the
# PAM's authority_status (existing / incremental / comprehensive): that mapping is a judgement for NEIS review.

IA_PAM_SCHEMA <- "neis-institutional-atlas-pam/0.1.0"
IA_ROADMAP_SCHEMA <- "neis-institutional-atlas-roadmap/0.1.0"

ia_pam_export <- function(comp, fiscal, as_of) {
  P <- comp$registries$programs; xw <- comp$xw; A <- comp$registries$authorities
  recs <- lapply(seq_len(nrow(P)), function(i) {
    pid <- P$program_id[i]
    pa <- xw$program_authority[xw$program_authority$program_id == pid, ]
    auth <- lapply(seq_len(nrow(pa)), function(k) {
      a <- A[A$authority_id == pa$authority_id[k], ]
      list(authority_id = pa$authority_id[k], relation = pa$relation[k],
           citation = if (nrow(a)) a$citation[1] else NA, legal_status = if (nrow(a)) a$legal_status[1] else NA,
           expiration = if (nrow(a) && "expiration" %in% names(a)) a$expiration[1] else NA,
           verification_status = if (nrow(a)) a$verification_status[1] else NA)
    })
    st <- vapply(auth, function(x) as.character(x[["legal_status"]] %||% NA), "")
    existing <- if (!length(st)) "unknown" else if (any(st %in% c("in_force", "in_force_amended", "in_force_phasing_out"))) "yes" else
      if (all(st %in% "proposed")) "no_proposed_only" else if (all(st %in% c("proposed", "enacted_not_in_force"))) "enacted_not_in_force" else if (any(st %in% c("expired", "repealed", "terminated"))) "lapsed" else "unknown"
    # separate_proposals: a program proposed in a draft act has no law of its own yet, although its treaty basis is in force
    proposed <- isTRUE(comp$country$separate_proposals) && P$implementation_status[i] %in% "proposed"
    if (proposed) existing <- "no_proposed_only"
    rf <- comp$registry_funding
    rf <- if (!is.null(rf) && nrow(rf)) rf[rf$program_id == pid, ] else data.frame()
    measures <- unique(rf$fiscal_measure)
    approp <- if (!length(measures)) "not_recorded" else if (any(measures %in% c("appropriated", "loan_authority", "tax_expenditure_revenue_loss", "score_estimate"))) "recorded" else "authorization_only"
    if (grepl("tax_credit|tax_other", P$financial_forms[i] %||% "")) approp <- "tax_expenditure_no_appropriation_required"
    if (proposed) approp <- if (length(measures)) "proposed_amounts_only" else "not_recorded"
    roles <- xw$institution_program_role[xw$institution_program_role$program_id == pid & xw$institution_program_role$actor_type == "institution", ]
    cells <- comp$program_sector_all[comp$program_sector_all$program_id == pid, ]
    list(
      program_id = pid, name = P$name[i], implementation_status = P$implementation_status[i],
      existing_statutory_authority = existing,
      required_legislative_changes = if (existing %in% c("no_proposed_only", "lapsed")) "new or renewed authorization required (descriptive; see authorities)" else NA,
      appropriation_status = approp,
      eligible_instruments = I(sort(unique(xw$program_instrument$instrument_id[xw$program_instrument$program_id == pid]))),
      financial_forms = I(ia_vals(P$financial_forms[i])),
      eligible_cells = I(sort(unique(paste(cells$tech, cells$stage, sep = "|")[!is.na(cells$tech)]))),
      eligible_cells_basis = I(sort(unique(cells$basis))),
      implementing_institutions = I(sort(unique(roles$actor_id[roles$role %in% IA_DELIVERY_ROLES]))),
      geographic_scope = P$geographic_scope[i],
      jurisdiction_level = P$jurisdiction_level[i],
      authorities = auth,
      verification_status = P$verification_status[i],
      limitations = P$limitations[i],
      export_status = if (identical(P$verification_status[i], "researcher_verified")) "reviewed" else "descriptive_unreviewed"
    )
  })
  list(schema = IA_PAM_SCHEMA, as_of = as_of,
       usage_rules = c("Descriptive records only: no feasibility score, no binding constraint.",
                       "existing_statutory_authority is derived from linked authority legal_status; 'unknown' is not 'no'.",
                       "Mapping to the PAM authority_status enum (existing/incremental/comprehensive) requires NEIS legal review.",
                       "eligible_cells mix formal eligibility, stated targeting and IPS analyst mappings: read eligible_cells_basis."),
       pam_institution_crosswalk = comp$pam_crosswalk,
       programs = recs)
}

# Sector Roadmap export: per tech x stage cell, the institutions, authorities, programs, financing mechanisms and
# committees that bear on it.
ia_roadmap_export <- function(comp, views, as_of) {
  cells <- comp$program_sector_all[!is.na(comp$program_sector_all$tech), ]
  keys <- sort(unique(paste(cells$tech, cells$stage, sep = "|")))
  xw <- comp$xw; P <- comp$registries$programs
  out <- lapply(keys, function(k) {
    progs <- unique(cells$program_id[paste(cells$tech, cells$stage, sep = "|") == k])
    roles <- xw$institution_program_role[xw$institution_program_role$program_id %in% progs & xw$institution_program_role$actor_type == "institution", ]
    pa <- xw$program_authority[xw$program_authority$program_id %in% progs, ]
    ac <- xw$authority_committee[xw$authority_committee$authority_id %in% pa$authority_id, ]
    list(cell = k, tech = sub("\\|.*", "", k), stage = sub(".*\\|", "", k),
         programs = lapply(progs, function(p) list(program_id = p, name = P$name[P$program_id == p][1],
                                                   status = P$implementation_status[P$program_id == p][1],
                                                   financial_forms = I(ia_vals(P$financial_forms[P$program_id == p][1])),
                                                   basis = I(sort(unique(cells$basis[cells$program_id == p & paste(cells$tech, cells$stage, sep = "|") == k]))))),
         institutions = I(sort(unique(roles$actor_id))),
         authorities = I(sort(unique(pa$authority_id))),
         committees = I(sort(unique(ac$committee_id))),
         instruments = I(sort(unique(xw$program_instrument$instrument_id[xw$program_instrument$program_id %in% progs]))))
  })
  list(schema = IA_ROADMAP_SCHEMA, as_of = as_of,
       note = "Identifies relevant institutions, authorities, programs, financing mechanisms and committees for each capability cell. Not a roadmap and not a recommendation.",
       cells = out)
}

# Single JSON bundle for the offline explorer (scripts/72).
ia_explorer_bundle <- function(comp, views, queries, coverage, as_of, raw = NULL) {
  df_rows <- function(d) if (is.null(d) || !nrow(d)) list() else d
  # `raw`: the registries as read from YAML (nested fields intact), so the page can render enacting laws,
  # funding lines and histories as text instead of flattened strings. Falls back to the flat tables.
  pick <- function(n) if (!is.null(raw[[n]]) && length(raw[[n]])) raw[[n]] else df_rows(comp$registries[[n]])
  eul <- comp$xw$eu_program_link   # member state Atlases only
  c(list(
    meta = list(schema = "neis-institutional-atlas-explorer/0.1.0", as_of = as_of,
                status = "AI-provisional: not researcher-verified", baseline_congress = comp$vocab$baseline_congress,
                country = { cc <- ia_country(comp$vocab); c(list(iso3 = cc$iso3, name = cc$name, atlas_title = cc$atlas_title,
                  session_label = cc$session_label, tab_label = cc$tab_label %||% NULL, currency = cc$currency, currency_symbol = cc$currency_symbol,
                  l10n_ui = cc$l10n_ui %||% list()), if (length(cc$value_labels)) list(value_labels = cc$value_labels), if (length(cc$name_in_text)) list(name_in_text = cc$name_in_text)) }),
    institutions = pick("institutions"), authorities = pick("authorities"), programs = pick("programs"),
    committees = pick("committees"), legislation = pick("legislation"), provisions = pick("provisions"),
    accounts = pick("accounts"), arrangements = pick("arrangements"),
    sources = df_rows(comp$sources[c("source_id", "title", "publisher", "url")]),
    roles = df_rows(comp$xw$institution_program_role), program_instrument = df_rows(comp$xw$program_instrument),
    institution_authority = df_rows(comp$xw$institution_authority), committee_institution = df_rows(comp$xw$committee_institution),
    program_evidence = df_rows(comp$xw$program_evidence), institution_evidence = df_rows(comp$xw$institution_evidence),
    program_authority = df_rows(comp$xw$program_authority), authority_committee = df_rows(comp$xw$authority_committee),
    sector_cells = df_rows(comp$program_sector_all[c("program_id", "tech", "stage", "sector_id", "coverage_type", "basis")]),
    sectors = comp$sectors, instruments = comp$instruments[c("instrument_id", "name")],
    views = lapply(views[c("institution_x_instrument", "institution_x_sector", "instrument_x_node", "authority_x_sector",
                           "committee_x_instrument", "committee_x_sector")], df_rows),
    queries = queries, coverage = coverage
  ), if (!is.null(eul) && nrow(eul)) list(eu_links = eul[c("program_id", "eu_program_id", "eu_program_name", "relation", "note", "verification_status")]))
}
