# Institutional Atlas: validation (pure). Returns a data frame of issues; the build fails on any "error".
# Checks follow section 16 of the brief; each issue carries the check name used in VALIDATION_REPORT.

ia_issue <- function(severity, check, record_type, record_id, field, message) {
  n <- max(length(record_id), 1)
  data.frame(severity = rep(severity, n), check = rep(check, n), record_type = rep(record_type, n),
             record_id = if (length(record_id)) as.character(record_id) else NA_character_,
             field = rep(field, n), message = rep(message, length.out = n), stringsAsFactors = FALSE)
}

ia_vals <- function(x) {   # split a flattened multi-value cell
  if (is.null(x) || all(is.na(x))) return(character())
  v <- trimws(unlist(strsplit(x[!is.na(x)], ";", fixed = TRUE)))
  v[nzchar(v)]
}

ia_validate <- function(comp, inp, refs) {
  # refs: list(as_of, committees_api (df), bill_status (df), evidence_ids (chr), node_ids (chr))
  iss <- list()
  add <- function(x) if (!is.null(x) && nrow(x)) iss[[length(iss) + 1]] <<- x
  reg <- comp$registries; xw <- comp$xw; v <- comp$vocab
  as_of <- as.Date(refs$as_of %||% v$as_of)

  # ---- required fields, duplicates, vocab on registries ----
  for (rt in names(IA_REQUIRED)) {
    recs <- inp[[rt]] %||% list()
    idf <- IA_ID_FIELD[[rt]]
    ids <- vapply(recs, function(r) as.character(r[[idf]] %||% NA_character_), "")
    for (k in seq_along(recs)) {
      miss <- IA_REQUIRED[[rt]][!vapply(IA_REQUIRED[[rt]], function(f) !is.null(recs[[k]][[f]]) && length(recs[[k]][[f]]) > 0, logical(1))]
      if (length(miss)) add(ia_issue("error", "required_fields", rt, ids[k], paste(miss, collapse = ","), "missing required field(s)"))
      p <- recs[[k]][["provenance"]]
      if (!is.null(p)) {
        if (!length(p[["sources"]])) add(ia_issue("error", "missing_provenance", rt, ids[k], "provenance.sources", "no source cited"))
        vs <- p[["verification_status"]] %||% NA
        if (!vs %in% v$verification_statuses) add(ia_issue("error", "missing_provenance", rt, ids[k], "verification_status", paste0("invalid '", vs, "'")))
        if (identical(vs, "researcher_verified") && !nzchar(p[["verified_by"]] %||% "")) add(ia_issue("error", "missing_provenance", rt, ids[k], "verified_by", "researcher_verified needs verified_by"))
        for (s in p[["sources"]] %||% list()) if (!is.null(s$source_id) && !s$source_id %in% comp$sources$source_id)
          add(ia_issue("error", "missing_provenance", rt, ids[k], "provenance.sources", paste0("source_id not in sources.csv: ", s$source_id)))
      }
    }
    key <- if (rt == "committees") paste(ids, vapply(recs, function(r) as.character(r$congress %||% NA), "")) else ids
    dup <- unique(key[duplicated(key)])
    if (length(dup)) add(ia_issue("error", "duplicates", rt, dup, idf, "duplicate id"))
  }
  # near-duplicate names (institutions, programs): same normalised name, different id
  for (rt in c("institutions", "programs")) {
    df <- reg[[rt]]
    if (!nrow(df)) next
    nm <- tolower(gsub("[^a-z0-9]", "", tolower(df$name)))
    d <- nm[duplicated(nm) & nzchar(nm)]
    for (x in unique(d)) add(ia_issue("warning", "duplicates", rt, paste(df[[IA_ID_FIELD[[rt]]]][nm == x], collapse = "|"), "name", "same normalised name on several records"))
  }
  chk_vocab <- function(df, field, allowed, rt, sev = "error") {
    if (!nrow(df) || !field %in% names(df)) return()
    for (i in seq_len(nrow(df))) {
      bad <- setdiff(ia_vals(df[[field]][i]), allowed)
      if (length(bad)) add(ia_issue(sev, "invalid_vocabulary", rt, df[[1]][i], field, paste("not in vocab:", paste(bad, collapse = ","))))
    }
  }
  chk_vocab(reg$institutions, "institution_type", v$institution_types, "institutions")
  chk_vocab(reg$institutions, "functional_group", v$functional_groups, "institutions")
  chk_vocab(reg$institutions, "operational_status", v$operational_statuses, "institutions")
  chk_vocab(reg$institutions, "international_functions", v$international_functions, "institutions")
  chk_vocab(reg$authorities, "authority_type", v$authority_types, "authorities")
  chk_vocab(reg$authorities, "legal_status", v$legal_statuses, "authorities")
  chk_vocab(reg$authorities, "financial_forms", v$financial_forms, "authorities")
  chk_vocab(reg$authorities, "geographic_scope", v$geographic_scopes, "authorities")
  chk_vocab(reg$programs, "program_origin", v$program_origins, "programs")
  chk_vocab(reg$programs, "jurisdiction_level", v$jurisdiction_levels, "programs")
  chk_vocab(reg$programs, "implementation_status", v$implementation_statuses, "programs")
  chk_vocab(reg$programs, "financial_forms", v$financial_forms, "programs")
  chk_vocab(reg$programs, "funding_type", v$funding_types, "programs")
  chk_vocab(reg$programs, "geographic_scope", v$geographic_scopes, "programs")
  chk_vocab(reg$committees, "committee_kind", v$committee_kinds, "committees")
  chk_vocab(reg$legislation, "legislative_status", v$legislative_statuses, "legislation")
  chk_vocab(reg$provisions, "effect", v$provision_effects, "provisions")
  chk_vocab(reg$accounts, "funding_type", v$funding_types, "accounts")
  chk_vocab(reg$arrangements, "international_functions", v$international_functions, "arrangements")

  # ---- taxonomy ids (instruments reused from IPS) ----
  instr <- comp$instruments$instrument_id
  chk_vocab(reg$authorities, "permitted_instruments", instr, "authorities")
  chk_vocab(reg$provisions, "instruments", instr, "provisions")
  chk_vocab(reg$provisions, "sectors_affected", comp$sectors$sector_id, "provisions", "warning")

  # ---- crosswalk referential integrity ----
  ids <- list(
    institution = reg$institutions$institution_id, authority = reg$authorities$authority_id,
    program = reg$programs$program_id, legislation = reg$legislation$legislation_id,
    provision = reg$provisions$provision_id, account = reg$accounts$account_id,
    arrangement = reg$arrangements$arrangement_id,
    committee = unique(c(reg$committees$committee_id, refs$committees_api$committee_code))
  )
  ref <- function(xn, col, set, label, sev = "error") {
    d <- xw[[xn]]
    if (!nrow(d)) return()
    bad <- which(!is.na(d[[col]]) & !d[[col]] %in% set)
    if (length(bad)) add(ia_issue(sev, "referential_integrity", xn, paste0("row ", bad + 1), col,
                                  paste0("unknown ", label, ": ", d[[col]][bad])))
    miss <- which(is.na(d[[col]]))
    if (length(miss) && col %in% IA_XW_COLS[[xn]][1:2]) add(if (col == "account_id") ia_issue("warning", "referential_integrity", xn, paste0("row ", miss + 1), col, "no account symbol identified") else ia_issue("error", "referential_integrity", xn, paste0("row ", miss + 1), col, "blank key"))
  }
  ref("institution_authority", "institution_id", ids$institution, "institution")
  ref("institution_authority", "authority_id", ids$authority, "authority")
  ia <- xw$institution_program_role
  if (nrow(ia)) {
    is_c <- ia$actor_type %in% "committee"
    bad <- which(!is_c & !ia$actor_id %in% ids$institution)
    if (length(bad)) add(ia_issue("error", "referential_integrity", "institution_program_role", paste0("row ", bad + 1), "actor_id", paste0("unknown institution: ", ia$actor_id[bad])))
    bad <- which(is_c & !ia$actor_id %in% ids$committee)
    if (length(bad)) add(ia_issue("error", "referential_integrity", "institution_program_role", paste0("row ", bad + 1), "actor_id", paste0("unknown committee: ", ia$actor_id[bad])))
    bad <- which(!ia$actor_type %in% c("institution", "committee"))
    if (length(bad)) add(ia_issue("error", "invalid_vocabulary", "institution_program_role", paste0("row ", bad + 1), "actor_type", "must be institution or committee"))
  }
  ref("institution_program_role", "program_id", ids$program, "program")
  for (xn in c("program_authority", "program_instrument", "program_sector_node", "program_budget_account",
               "program_appropriations", "program_evidence")) ref(xn, "program_id", ids$program, "program")
  ref("program_authority", "authority_id", ids$authority, "authority")
  ref("program_instrument", "instrument_id", instr, "instrument")
  ref("program_budget_account", "account_id", ids$account, "account", "warning")
  ref("program_appropriations", "account_id", ids$account, "account", "warning")
  ref("program_appropriations", "legislation_id", ids$legislation, "legislation", "warning")
  ref("authority_committee", "authority_id", ids$authority, "authority")
  ref("authority_committee", "committee_id", ids$committee, "committee")
  ref("committee_institution", "committee_id", ids$committee, "committee")
  ref("committee_institution", "institution_id", ids$institution, "institution")
  ref("legislation_committee", "legislation_id", ids$legislation, "legislation")
  ref("legislation_committee", "committee_id", ids$committee, "committee", "warning")
  ref("provision_authority", "provision_id", ids$provision, "provision")
  ref("provision_authority", "authority_id", ids$authority, "authority")
  ref("institution_evidence", "institution_id", ids$institution, "institution")
  ref("arrangement_institution", "arrangement_id", ids$arrangement, "arrangement")
  ref("arrangement_institution", "institution_id", ids$institution, "institution")
  if (nrow(reg$provisions)) {
    bad <- which(!reg$provisions$legislation_id %in% ids$legislation)
    if (length(bad)) add(ia_issue("error", "referential_integrity", "provisions", reg$provisions$provision_id[bad], "legislation_id", "unknown legislation"))
  }
  for (f in c("parent_id")) if (nrow(reg$institutions)) {
    bad <- which(!is.na(reg$institutions$parent_id) & !reg$institutions$parent_id %in% ids$institution)
    if (length(bad)) add(ia_issue("error", "referential_integrity", "institutions", reg$institutions$institution_id[bad], "parent_id", "unknown parent"))
  }
  if (nrow(reg$accounts)) for (f in c("house_subcommittee_id", "senate_subcommittee_id", "institution_id")) {
    set <- if (f == "institution_id") ids$institution else ids$committee
    bad <- which(!is.na(reg$accounts[[f]]) & !reg$accounts[[f]] %in% set)
    if (length(bad)) add(ia_issue("error", "invalid_congressional_mapping", "accounts", reg$accounts$account_id[bad], f, "unknown id"))
  }
  # evidence ids must exist in the Evidence Base
  for (xn in c("program_evidence", "institution_evidence")) {
    d <- xw[[xn]]
    if (!nrow(d) || is.null(refs$evidence_ids)) next
    audit <- d$evidence_ref_type %in% "audit_report"   # cites an official audit report directly instead of an Evidence Base record
    ast <- comp$sources$source_type[match(d$source_id, comp$sources$source_id)]
    bad <- which(audit & !ast %in% "audit_evaluation")
    if (length(bad)) add(ia_issue("error", "referential_integrity", xn, paste0("row ", bad + 1), "evidence_ref", paste0("audit_report without an audit_evaluation source: ", d$evidence_ref[bad])))
    bad <- which(!audit & !d$evidence_ref %in% refs$evidence_ids)
    if (length(bad)) add(ia_issue("error", "referential_integrity", xn, paste0("row ", bad + 1), "evidence_ref", paste0("not in Evidence Base: ", d$evidence_ref[bad])))
    chk <- function(col, allowed) { b <- which(!is.na(d[[col]]) & !d[[col]] %in% allowed)
      if (length(b)) add(ia_issue("error", "invalid_vocabulary", xn, paste0("row ", b + 1), col, paste0("not in vocab: ", d[[col]][b]))) }
    chk("evidence_class", names(v$evidence_classes)); chk("theme", v$evidence_themes)
  }

  # ---- crosswalk vocab + provenance ----
  xchk <- function(xn, col, allowed) {
    d <- xw[[xn]]; if (!nrow(d)) return()
    b <- which(!is.na(d[[col]]) & !d[[col]] %in% allowed)
    if (length(b)) add(ia_issue("error", "invalid_vocabulary", xn, paste0("row ", b + 1), col, paste0("not in vocab: ", d[[col]][b])))
  }
  xchk("institution_program_role", "role", names(v$roles))
  xchk("institution_authority", "relation", v$authority_institution_relations)
  xchk("program_sector_node", "coverage_type", names(v$coverage_types))
  xchk("program_sector_node", "basis", names(v$coverage_bases))
  xchk("program_sector_node", "tech", c(comp$technologies$tech, "All"))
  xchk("program_sector_node", "stage", c(SUPPLY_CHAIN_STAGES, "All"))
  xchk("program_sector_node", "sector_id", comp$sectors$sector_id)
  if (!is.null(refs$node_ids)) xchk("program_sector_node", "node_id", refs$node_ids)
  xchk("authority_committee", "jurisdiction_basis", names(v$jurisdiction_bases))
  xchk("provision_authority", "effect", v$provision_effects)
  xchk("program_appropriations", "fiscal_measure", v$fiscal_measures)
  xchk("program_appropriations", "funding_type", v$funding_types)
  xchk("program_instrument", "financial_form", v$financial_forms)
  for (xn in names(xw)) {
    d <- xw[[xn]]; if (!nrow(d) || xn == "legislation_committee") next
    b <- which(is.na(d$source_id) | is.na(d$verification_status))
    if (length(b)) add(ia_issue("error", "missing_provenance", xn, paste0("row ", b + 1), "source_id/verification_status", "crosswalk row without provenance"))
    b <- which(!is.na(d$verification_status) & !d$verification_status %in% v$verification_statuses)
    if (length(b)) add(ia_issue("error", "missing_provenance", xn, paste0("row ", b + 1), "verification_status", "invalid status"))
    b <- which(!is.na(d$source_id) & !d$source_id %in% comp$sources$source_id)
    if (length(b)) add(ia_issue("warning", "missing_provenance", xn, paste0("row ", b + 1), "source_id", paste0("source_id not in sources.csv: ", d$source_id[b])))
    key <- do.call(paste, c(d[IA_XW_COLS[[xn]]], sep = "\u001f"))
    b <- which(duplicated(key))
    if (length(b)) add(ia_issue("warning", "duplicates", xn, paste0("row ", b + 1), "*", "duplicate relationship row"))
  }

  # ---- legal citations ----
  a <- reg$authorities
  if (nrow(a)) {
    cit <- if ("citation_other" %in% names(a)) a$citation_other else rep(NA, nrow(a))
    b <- which(is.na(a$citation) & is.na(cit))
    if (length(b)) add(ia_issue("error", "missing_legal_citation", "authorities", a$authority_id[b], "citation", "no statutory or other legal citation"))
  }
  if (nrow(reg$programs)) {
    fed <- reg$programs$jurisdiction_level %in% c("federal", "federal_state")
    b <- which(fed & !reg$programs$program_id %in% xw$program_authority$program_id)
    if (length(b)) add(ia_issue("warning", "missing_legal_citation", "programs", reg$programs$program_id[b], "program_authority", "federal program with no linked authority"))
  }

  # ---- dates, expiry, enacted vs proposed ----
  dt <- function(x) suppressWarnings(as.Date(ifelse(grepl("^\\d{4}$", x %||% NA), paste0(x, "-01-01"),
                                     ifelse(grepl("^\\d{4}-\\d{2}$", x %||% NA), paste0(x, "-01"), x))))
  for (rt in c("institutions", "authorities", "programs")) {
    recs <- inp[[rt]] %||% list()
    for (r in recs) {
      id <- r[[IA_ID_FIELD[[rt]]]]
      vf <- dt(r[["valid_from"]] %||% NA); vt <- dt(r[["valid_to"]] %||% NA)
      if (!is.na(vf) && !is.na(vt) && vt < vf) add(ia_issue("error", "inconsistent_dates", rt, id, "valid_to", "valid_to before valid_from"))
      ed <- dt(r[["provenance"]]$effective_date %||% NA)
      if (!is.na(ed) && ed > as_of + 3650) add(ia_issue("warning", "inconsistent_dates", rt, id, "effective_date", "effective date more than 10 years after as_of"))
    }
  }
  for (r in inp$authorities %||% list()) {
    fld <- function(x, k) if (is.list(x)) x[[k]] %||% NA else NA   # tolerate scalar fields
    ex <- r[["expiration"]]
    exp_d <- dt(if (is.list(ex)) ex[["date"]] %||% NA else if (is.character(ex) && grepl("^\\d{4}-\\d{2}-\\d{2}$", ex[1])) ex[1] else NA)
    st <- r[["legal_status"]] %||% NA
    if (!is.na(exp_d) && exp_d < as_of && st %in% c("in_force", "in_force_amended", "in_force_phasing_out"))
      add(ia_issue("error", "expired_recorded_active", "authorities", r$authority_id, "legal_status",
                   paste0("expiration ", exp_d, " is before as_of but status is ", st)))
    en <- dt(fld(r[["enacting_law"]], "date"))
    if (!is.na(exp_d) && !is.na(en) && exp_d < en) add(ia_issue("error", "inconsistent_dates", "authorities", r$authority_id, "expiration", "expires before enactment"))
    leg <- fld(r[["enacting_law"]], "legislation_id")
    if (!is.na(leg)) {
      L <- reg$legislation[reg$legislation$legislation_id == leg, ]
      if (nrow(L) && !L$legislative_status[1] %in% IA_ENACTED_STATUSES && st != "proposed")
        add(ia_issue("error", "proposed_as_enacted", "authorities", r$authority_id, "enacting_law", paste0("enacting bill ", leg, " is ", L$legislative_status[1])))
    }
  }
  for (r in inp$programs %||% list()) {
    exp_d <- dt(r[["expiration_date"]] %||% NA)
    if (!is.na(exp_d) && exp_d < as_of && identical(r[["implementation_status"]], "active"))
      add(ia_issue("warning", "expired_recorded_active", "programs", r$program_id, "implementation_status", paste0("expiration_date ", exp_d, " before as_of but status active")))
  }
  L <- reg$legislation
  if (nrow(L)) {
    b <- which(L$legislative_status == "enacted" & is.na(L$public_law))
    if (length(b)) add(ia_issue("error", "proposed_as_enacted", "legislation", L$legislation_id[b], "public_law", "enacted without public law number"))
    b <- which(!L$legislative_status %in% IA_ENACTED_STATUSES & !is.na(L$public_law))
    if (length(b)) add(ia_issue("error", "proposed_as_enacted", "legislation", L$legislation_id[b], "public_law", "public law number on a non-enacted bill"))
    bs <- refs$bill_status
    if (!is.null(bs) && nrow(bs)) {
      m <- merge(L[c("legislation_id", "legislative_status", "public_law")], bs[c("legislation_id", "public_law")], by = "legislation_id", suffixes = c("", "_billstatus"))
      m <- m[m$legislative_status != "signed_awaiting_public_law", ]
      b <- which((m$legislative_status == "enacted") != (!is.na(m$public_law_billstatus) & nzchar(m$public_law_billstatus)))
      if (length(b)) add(ia_issue("error", "proposed_as_enacted", "legislation", m$legislation_id[b], "legislative_status", "disagrees with GovInfo BILLSTATUS"))
    }
    # provisions of non-enacted bills may not establish/amend authority
    pa <- merge(xw$provision_authority, reg$provisions[c("provision_id", "legislation_id")], by = "provision_id")
    pa <- merge(pa, L[c("legislation_id", "legislative_status")], by = "legislation_id")
    b <- which(!pa$legislative_status %in% IA_ENACTED_STATUSES & pa$effect %in% c("establishes", "amends", "extends", "appropriates"))
    if (length(b)) {
      for (k in b) {
        st <- reg$authorities$legal_status[reg$authorities$authority_id == pa$authority_id[k]]
        if (!identical(st, "proposed")) add(ia_issue("error", "proposed_as_enacted", "provision_authority", pa$provision_id[k], "effect",
          paste0("non-enacted bill provision '", pa$effect[k], "' on authority ", pa$authority_id[k], " (status ", paste(st, collapse = ""), ")")))
      }
    }
  }

  # ---- authorization vs appropriation; loan principal vs subsidy ----
  P <- reg$provisions
  if (nrow(P) && "fiscal_measure" %in% names(P)) {
    b <- which(P$effect == "appropriates" & !is.na(P$fiscal_measure) & P$fiscal_measure %in% c("authorized", "score_estimate"))
    if (length(b)) add(ia_issue("error", "authorization_vs_appropriation", "provisions", P$provision_id[b], "fiscal_measure", "effect 'appropriates' recorded with an authorization/score measure"))
    b <- which(P$effect != "appropriates" & !is.na(P$fiscal_measure) & P$fiscal_measure == "appropriated" & !P$effect %in% c("rescinds", "amends", "extends"))
    if (length(b)) add(ia_issue("warning", "authorization_vs_appropriation", "provisions", P$provision_id[b], "fiscal_measure", "appropriated amount on a provision whose effect is not 'appropriates'"))
  }
  pap <- xw$program_appropriations
  if (nrow(pap)) {
    # the same money entered twice (e.g. fiscal_year "2022" vs "FY2022", account given vs blank) is double counting
    fy <- gsub("[^0-9-]", "", pap$fiscal_year)
    amt <- suppressWarnings(as.numeric(pap$amount))
    loc <- tolower(gsub("[^A-Za-z0-9]", "", ifelse(is.na(pap$source_location), "", pap$source_location)))
    acct <- ifelse(is.na(pap$account_id), "", pap$account_id)
    k <- paste(pap$program_id, pap$fiscal_measure, fy, format(amt, scientific = FALSE), pap$legislation_id, sep = "|")
    # rows that differ by account or statutory location are separate lines, unless one has a blank account
    k <- paste(k, ifelse(acct == "", "", paste(acct, loc)), sep = "|")
    b <- which(duplicated(k) & !is.na(amt))
    if (length(b)) add(ia_issue("error", "double_counting", "program_appropriations", paste0("row ", b + 1), "*",
                                paste0("same program/measure/year/amount/law entered twice: ", pap$program_id[b])))
    b <- which(!is.na(pap$fiscal_year) & !grepl("^[0-9]{4}(-[0-9]{2}|-[0-9]{4})?$", pap$fiscal_year))
    if (length(b)) add(ia_issue("error", "invalid_vocabulary", "program_appropriations", paste0("row ", b + 1), "fiscal_year", "fiscal_year must be YYYY, YYYY-YY (Australian financial year) or YYYY-YYYY"))
    b <- which(pap$fiscal_measure %in% c("authorized", "score_estimate", "obligated", "outlaid"))
    if (length(b)) add(ia_issue("error", "authorization_vs_appropriation", "program_appropriations", paste0("row ", b + 1), "fiscal_measure", "program_appropriations holds appropriations/rescissions/credit authority only"))
  }
  for (r in inp$programs %||% list()) {
    f <- r[["funding"]] %||% list()
    ms <- vapply(f, function(e) e$fiscal_measure %||% NA_character_, "")
    bad <- setdiff(ms, v$fiscal_measures)
    if (length(bad)) add(ia_issue("error", "invalid_vocabulary", "programs", r$program_id, "funding.fiscal_measure", paste("not in vocab:", paste(bad, collapse = ","))))
    for (e in f) {
      txt <- tolower(paste(e$note %||% "", e$location %||% ""))
      if (identical(e$fiscal_measure, "appropriated") && grepl("authoriz(ed|ation) to be appropriated", txt))
        add(ia_issue("warning", "authorization_vs_appropriation", "programs", r$program_id, "funding", "note says 'authorized to be appropriated' but measure is appropriated"))
      if (identical(e$fiscal_measure, "loan_subsidy_cost") && grepl("face value|principal|loan authority|loan volume", txt))
        add(ia_issue("warning", "loan_principal_vs_subsidy", "programs", r$program_id, "funding", "subsidy cost entry described as principal/authority"))
      if (identical(e$fiscal_measure, "appropriated") && grepl("loan (authority|volume|limitation)|commitment authority", txt))
        add(ia_issue("warning", "loan_principal_vs_subsidy", "programs", r$program_id, "funding", "credit authority recorded as appropriation"))
    }
    sub <- sum(vapply(f, function(e) if (identical(e$fiscal_measure, "loan_subsidy_cost")) ia_amt(e, 0) else 0, 0), na.rm = TRUE)
    pri <- sum(vapply(f, function(e) if (isTRUE(e$fiscal_measure %in% c("loan_principal", "loan_authority"))) ia_amt(e, 0) else 0, 0), na.rm = TRUE)
    if (pri > 0 && sub > pri) add(ia_issue("error", "loan_principal_vs_subsidy", "programs", r$program_id, "funding", "subsidy cost exceeds loan principal/authority"))
  }
  fis <- refs$fiscal
  if (!is.null(fis) && nrow(fis)) {
    b <- which(fis$fiscal_measure %in% IA_EXPOSURE_MEASURES & grepl("file_b", fis$source))
    if (length(b)) add(ia_issue("error", "loan_principal_vs_subsidy", "fiscal", unique(fis$program_id[b]), "fiscal_measure", "exposure measure sourced from account lines"))
    # double counting: unshared program totals may not exceed the tracker lines they come from
    if (!is.null(refs$file_b_total)) {
      tot <- sum(fis$amount[fis$fiscal_measure == "obligated" & !fis$shared])
      if (tot > refs$file_b_total + 1) add(ia_issue("error", "double_counting", "fiscal", "all", "obligated", "unshared program obligations exceed tracker total"))
    }
  }

  # ---- roles ----
  if (nrow(ia)) {
    cong <- c("authorizer", "appropriator")
    b <- which(ia$actor_type == "institution" & ia$role %in% cong)
    if (length(b)) add(ia_issue("error", "inconsistent_roles", "institution_program_role", paste0("row ", b + 1), "role", "authorizer/appropriator roles belong to committees"))
    b <- which(ia$actor_type == "committee" & !ia$role %in% c(cong, "oversight_body"))
    if (length(b)) add(ia_issue("error", "inconsistent_roles", "institution_program_role", paste0("row ", b + 1), "role", "committee with an executive role"))
    ov <- reg$institutions$institution_id[reg$institutions$institution_type %in% c("legislative_branch_agency", "inspector_general")]
    b <- which(ia$actor_id %in% ov & !ia$role %in% c("evaluator", "oversight_body"))
    if (length(b)) add(ia_issue("error", "inconsistent_roles", "institution_program_role", paste0("row ", b + 1), "role", "oversight agency recorded with an executive role"))
    fedp <- reg$programs$program_id[reg$programs$jurisdiction_level %in% c("federal", "federal_state")]
    noadm <- setdiff(fedp, ia$program_id[ia$role %in% c("administrator", "allocator", "financier", "purchaser", "regulator")])
    if (length(noadm)) add(ia_issue("warning", "inconsistent_roles", "programs", noadm, "institution_program_role", "federal program with no executive delivery role (administrator/allocator/financier/purchaser/regulator)"))
  }

  # ---- unsupported sector coverage ----
  sn <- xw$program_sector_node
  if (nrow(sn)) {
    b <- which(is.na(sn$basis) | is.na(sn$coverage_type) & sn$basis != "observed_use")
    if (length(b)) add(ia_issue("error", "unsupported_sector_coverage", "program_sector_node", paste0("row ", b + 1), "basis/coverage_type", "sector row without basis or coverage type"))
    extra <- if (length(comp$country$award_source_pattern)) paste0("|", comp$country$award_source_pattern) else ""   # award notices named differently in a country's sources
    b <- which(sn$basis == "observed_use" & !grepl(paste0("award|usaspending|federal_spending|subsidy_ledger|grantconnect|recipient|approval|announcement|selection|project|investment|portfolio|ledger|news|release|media|_payees|_winners|_adoption|ltda_results|supply_chain_results|critical_grant_page|ctb_alloc", extra), paste(sn$source_id, sn$source_location), ignore.case = TRUE))
    if (length(b)) add(ia_issue("warning", "unsupported_sector_coverage", "program_sector_node", paste0("row ", b + 1), "basis", "observed_use row not citing award/fiscal data"))
    b <- which(sn$coverage_type == "horizontal" & sn$basis == "stated_targeting")
    if (length(b)) add(ia_issue("warning", "unsupported_sector_coverage", "program_sector_node", paste0("row ", b + 1), "coverage_type", "horizontal coverage cannot be stated targeting"))
    b <- which(is.na(sn$tech) & is.na(sn$sector_id))
    if (length(b)) add(ia_issue("error", "unsupported_sector_coverage", "program_sector_node", paste0("row ", b + 1), "tech/sector_id", "neither a tech cell nor a sector id"))
  }
  # v0.2 mapping rules
  if (nrow(sn)) {
    b <- which(sn$basis %in% "ips_mapping")
    if (length(b)) add(ia_issue("warning", "unsupported_sector_coverage", "program_sector_node", paste0("row ", b + 1), "basis",
                                "IPS mapping stored as an Atlas row: kept for comparison only, not counted as coverage"))
    b <- which(sn$basis %in% "stated_targeting")
    if (length(b)) add(ia_issue("warning", "unsupported_sector_coverage", "program_sector_node", paste0("row ", b + 1), "basis", "legacy basis stated_targeting (now explicit_targeting)"))
    dv <- function(x) suppressWarnings(as.Date(ifelse(grepl("^[0-9]{4}$", x), paste0(x, "-01-01"), x)))
    if (all(c("valid_from", "valid_to") %in% names(sn))) {
      b <- which(!is.na(dv(sn$valid_from)) & !is.na(dv(sn$valid_to)) & dv(sn$valid_to) < dv(sn$valid_from))
      if (length(b)) add(ia_issue("error", "inconsistent_dates", "program_sector_node", paste0("row ", b + 1), "valid_to", "valid_to before valid_from"))
    }
    pot <- sn[sn$basis %in% "potential_applicability" & !is.na(sn$tech) & sn$tech != "All", ]
    if (nrow(pot)) { n <- tapply(pot$tech, pot$program_id, function(x) length(unique(x)))
      b <- names(n)[n > 7]
      if (length(b)) add(ia_issue("warning", "unsupported_sector_coverage", "programs", b, "program_sector_node", "potential applicability mapped to more than seven technologies (blanket mapping)")) }
    b <- which(sn$basis %in% "observed_use" & is.na(sn$source_location))
    if (length(b)) add(ia_issue("warning", "unsupported_sector_coverage", "program_sector_node", paste0("row ", b + 1), "source_location", "observed use without a source location"))
  }
  eul <- xw$eu_program_link
  if (!is.null(eul) && nrow(eul)) {
    ref("eu_program_link", "program_id", ids$program, "program")
    b <- which(is.na(eul$eu_program_name))
    if (length(b)) add(ia_issue("error", "referential_integrity", "eu_program_link", paste0("row ", b + 1), "eu_program_id", paste0("not in the EU Atlas: ", eul$eu_program_id[b])))
    b <- which(!eul$relation %in% IA_EU_LINK_RELATIONS)
    if (length(b)) add(ia_issue("error", "invalid_vocabulary", "eu_program_link", paste0("row ", b + 1), "relation", paste0("not in vocab: ", eul$relation[b])))
  }
  rvw <- xw$ips_mapping_review
  if (!is.null(rvw) && nrow(rvw)) {
    b <- which(!rvw$verdict %in% v$ips_review_verdicts)
    if (length(b)) add(ia_issue("error", "invalid_vocabulary", "ips_mapping_review", paste0("row ", b + 1), "verdict", paste0("not in vocab: ", rvw$verdict[b])))
  }
  for (r in inp$programs %||% list()) for (sp in r[["snapshots"]] %||% list()) {
    if (!as.character(sp[["date"]] %||% "") %in% v$snapshot_dates) add(ia_issue("error", "inconsistent_dates", "programs", r[["program_id"]], "snapshots.date", paste0("snapshot date not in vocab: ", sp[["date"]] %||% "")))
    if (!(sp[["change"]] %||% "unknown") %in% v$snapshot_changes) add(ia_issue("error", "invalid_vocabulary", "programs", r[["program_id"]], "snapshots.change", paste0("not in vocab: ", sp[["change"]])))
    if (!(sp[["status"]] %||% "unknown") %in% c(v$implementation_statuses, "not_yet_in_force")) add(ia_issue("error", "invalid_vocabulary", "programs", r[["program_id"]], "snapshots.status", paste0("not in vocab: ", sp[["status"]])))
  }
  for (r in inp$institutions %||% list()) for (f in r[["financial_position"]] %||% list()) {
    if (!(f[["measure"]] %||% "") %in% v$financial_position_measures) add(ia_issue("error", "invalid_vocabulary", "institutions", r[["institution_id"]], "financial_position.measure", paste0("not in vocab: ", f[["measure"]] %||% "")))
    if (is.null(f[["as_of"]]) && is.null(f[["period"]])) add(ia_issue("warning", "inconsistent_dates", "institutions", r[["institution_id"]], "financial_position", "amount without as_of or period"))
    if (is.null(f[["source_id"]])) add(ia_issue("error", "missing_provenance", "institutions", r[["institution_id"]], "financial_position", "financial position without source"))
    txt <- tolower(paste(f[["program_or_authority"]] %||% "", f[["note"]] %||% ""))
    if (!identical(f[["measure"]], "budget_request") && grepl("proposal, not enacted|legislative proposal|proposed limit", txt))
      add(ia_issue("error", "authorization_vs_appropriation", "institutions", r[["institution_id"]], "financial_position.measure", "budget proposal recorded as an enacted measure"))
  }
  if (nrow(reg$programs) && nrow(xw$program_authority)) {
    st <- reg$authorities$legal_status[match(xw$program_authority$authority_id, reg$authorities$authority_id)]
    lapsed <- tapply(st %in% c("expired", "repealed", "terminated"), xw$program_authority$program_id, all)
    act <- reg$programs$program_id[reg$programs$implementation_status %in% "active"]
    b <- intersect(act, names(lapsed)[lapsed])
    if (length(b)) add(ia_issue("warning", "expired_recorded_active", "programs", b, "implementation_status", "active program whose linked authorities have all lapsed (check legacy-only status or a missing authority)"))
  }

  ips_ids <- vapply(inp$ips_records, function(r) r[["policy_id"]] %||% NA_character_, "")
  b <- setdiff(comp$prog_ips$policy_id, ips_ids)
  if (length(b)) add(ia_issue("error", "referential_integrity", "programs", b, "ips_policy_ids", "IPS policy id not in records.yml"))
  uncovered <- setdiff(ips_ids, comp$prog_ips$policy_id)
  if (length(uncovered)) add(ia_issue("warning", "coverage", "ips_records", uncovered, "program", "IPS record not covered by any Atlas program"))
  atl <- reg$programs$program_id[reg$programs$program_origin == "atlas"]
  b <- intersect(atl, ips_ids)
  if (length(b)) add(ia_issue("error", "duplicates", "programs", b, "program_id", "atlas-minted id collides with an IPS policy_id"))

  # ---- congressional mappings ----
  ac <- xw$authority_committee
  if (nrow(ac)) {
    b <- which(ac$jurisdiction_basis %in% c("formal_rule", "rule_interpretation") & is.na(ac$rule_citation))
    if (length(b)) add(ia_issue("error", "invalid_congressional_mapping", "authority_committee", paste0("row ", b + 1), "rule_citation", "formal jurisdiction without rule citation"))
    b <- which(ac$jurisdiction_basis == "referral")
    if (length(b)) add(ia_issue("warning", "invalid_congressional_mapping", "authority_committee", paste0("row ", b + 1), "jurisdiction_basis", "referral recorded as authority jurisdiction (referral is not exclusive jurisdiction)"))
  }
  api <- refs$committees_api
  if (!is.null(api) && nrow(reg$committees)) {
    k <- paste(reg$committees$committee_id, reg$committees$congress)
    kk <- paste(api$committee_code, api$congress)
    b <- which(!k %in% kk)
    if (length(b)) add(ia_issue("warning", "invalid_congressional_mapping", "committees", reg$committees$committee_id[b], "committee_id", "code not in Congress.gov committee list for that Congress"))
  }
  ap_sub <- api$committee_code[!is.na(api$parent_code) & api$parent_code %in% c("hsap00", "ssap00")]
  if (nrow(reg$accounts) && length(ap_sub)) for (f in c("house_subcommittee_id", "senate_subcommittee_id")) {
    b <- which(!is.na(reg$accounts[[f]]) & !reg$accounts[[f]] %in% ap_sub)
    if (length(b)) add(ia_issue("error", "invalid_congressional_mapping", "accounts", reg$accounts$account_id[b], f, "not an appropriations subcommittee"))
  }

  # ---- benchmarks present ----
  bm <- ia_benchmarks(v)
  b <- setdiff(bm$authority_id, ids$authority)
  if (length(b)) add(ia_issue("error", "benchmarks", "authorities", b, "authority_id", "benchmark authority missing"))
  b <- setdiff(bm$program_id, ids$program)
  if (length(b)) add(ia_issue("warning", "benchmarks", "programs", b, "program_id", "benchmark program missing"))

  if (!length(iss)) return(ia_issue("info", "none", "all", "all", "", "no issues")[0, ])
  out <- do.call(rbind, iss)
  out[order(match(out$severity, c("error", "warning", "info")), out$check, out$record_type), ]
}
