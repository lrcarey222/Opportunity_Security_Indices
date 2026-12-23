# Institutional Atlas: standardized profiles (pure; returns markdown strings).
# Language rule: restrained and factual. Profiles report records and their provenance; no adequacy judgements.

ia_md_escape <- function(x) { x <- ifelse(is.na(x), "", as.character(x)); gsub("\\|", "/", gsub("[\r\n]+", " ", x)) }

ia_md_table <- function(df, cols = names(df), headers = cols, max_rows = 60) {
  if (is.null(df) || !nrow(df)) return("_No records._\n")
  df <- df[seq_len(min(nrow(df), max_rows)), , drop = FALSE]
  h <- paste0("| ", paste(headers, collapse = " | "), " |\n|", paste(rep("---", length(cols)), collapse = "|"), "|\n")
  body <- apply(df[cols], 1, function(r) paste0("| ", paste(ia_md_escape(r), collapse = " | "), " |"))
  more <- if (nrow(df) == max_rows) sprintf("\n_Table truncated at %d rows; full table in outputs/institutional_atlas/tables/._\n", max_rows) else ""
  paste0(h, paste(body, collapse = "\n"), "\n", more)
}


ia_get <- function(df, id_col, id, field) { v <- df[[field]][match(id, df[[id_col]])]; if (is.null(v) || !length(v)) NA_character_ else v }

ia_verification_line <- function(statuses) {
  t <- table(factor(statuses, levels = c("ai_extracted", "source_checked", "researcher_verified")))
  sprintf("Verification: %d AI-extracted, %d source-checked, %d researcher-verified.", t[1], t[2], t[3])
}

# Notes that open like this mark findings pooled over several countries (shared with the Handbook chapters).
IA_POOLED_NOTE <- "^(Pooled|Cross-country finding|Structural (estimate across|model of the global)|Same model|Review:|Calibrated model|[0-9]+-country panel)"

# Findings about one member state's own instrument (EU Atlas).
IA_MEMBER_NOTE <- "^Member state finding *\\(([^)]*)\\).*$"

ia_evidence_block <- function(ev, findings, max_rows = 25) {
  if (is.null(ev) || !nrow(ev)) return("_No linked Evidence Base records._\n")
  ev <- ev[!duplicated(ev[c("theme", "evidence_class", "evidence_ref")]), ]   # one row per finding, however many programs link to it
  ev$detail <- NA_character_
  if (!is.null(findings) && nrow(findings)) {
    ev$detail <- findings$principal_result[match(ev$evidence_ref, findings$finding_id)]
    ev$study <- findings$study_label[match(ev$evidence_ref, findings$finding_id)]
  } else ev$study <- NA_character_
  ev$detail <- ifelse(is.na(ev$detail), if (is.null(getOption("ia.evidence_notes"))) ev$note else ia_evidence_note_lead(ev$note), ev$detail)
  abroad <- grepl("^Comparable instrument outside", ev$note %||% "")
  ev$detail <- ifelse(abroad, paste0("[comparable instrument abroad: ", sub("^Comparable instrument outside [^(]*\\(([^)]*)\\).*$", "\\1", ev$note), "] ", ev$detail), ev$detail)
  ev$detail <- ifelse(!abroad & grepl(IA_POOLED_NOTE, ev$note %||% ""), paste0("[cross-country finding] ", ev$detail), ev$detail)
  member <- grepl(IA_MEMBER_NOTE, ev$note %||% "")
  ev$detail <- ifelse(member, paste0("[member state finding: ", sub(IA_MEMBER_NOTE, "\\1", ev$note), "] ", ev$detail), ev$detail)
  ev$study <- ifelse(is.na(ev$study) & grepl("^Curated institutional case", ev$note %||% ""), "Curated institutional case", ev$study)
  ev <- ev[order(ev$theme, ev$evidence_ref), ]
  ia_md_table(ev, c("theme", "evidence_class", "evidence_ref", "study", "detail"),
              c("Theme", "Evidence class", "Ref", "Study", "What it documents"), max_rows)
}

# Structured amount lines (stored as a JSON list) as one readable sentence per line.
ia_amount_lines <- function(x) {
  if (is.na(x) || !grepl("^\\s*\\[\\{", x)) return(x)
  d <- tryCatch(jsonlite::fromJSON(x, simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(d)) return(x)
  paste(vapply(d, function(r) {
    a <- r[[grep("^amount", names(r), value = TRUE)[1]]]
    paste0(r[["period"]] %||% r[["fiscal_year"]] %||% "", ": ", if (is.numeric(a)) ia_fmt_money(a) else "", " ", gsub("_", " ", r[["fiscal_measure"]] %||% ""), if (!is.null(r[["note"]])) paste0(". ", sub("\\.$", "", r[["note"]])))
  }, ""), collapse = "; ")
}

# Roles in the recorded international arrangements, for countries without a separate responsibilities text.
ia_arrangement_lines <- function(id, comp) {
  x <- comp$xw$arrangement_institution; x <- x[x$institution_id == id, ]
  if (!nrow(x)) return("- **Recorded arrangements.** none recorded\n")
  A <- comp$registries$arrangements; x$nm <- A$name[match(x$arrangement_id, A$arrangement_id)]
  paste(vapply(split(x, x$role), function(d) sprintf("- **%s in %d recorded %s.** %s\n", ia_hum(d$role[1]), nrow(d), if (nrow(d) == 1) "arrangement" else "arrangements",
    ia_md_escape(paste(sort(d$nm), collapse = "; "))), ""), collapse = "")
}

ia_institution_profile <- function(id, comp, views, fiscal, findings, fin_pos = NULL, by_inst = NULL) {
  I <- comp$registries$institutions; xw <- comp$xw
  r <- I[I$institution_id == id, ]
  if (!nrow(r)) return(NULL)
  g <- function(f) if (f %in% names(r)) r[[f]][1] else NA_character_
  out <- c(sprintf("# %s%s\n", g("name"), if (!is.na(g("acronym"))) paste0(" (", g("acronym"), ")") else ""),
           sprintf("`%s` | %s | %s | status: **%s** | parent: %s\n", id, g("institution_type"), g("functional_group"),
                   g("operational_status"), ifelse(is.na(g("parent_id")), "none", g("parent_id"))),
           if (!is.na(g("status_note"))) paste0("> ", g("status_note"), "\n") else "",
           "## Mandate\n", paste0(ia_md_escape(g("statutory_mandate")), "\n"),
           if (!is.na(g("operational_functions"))) paste0("\n**Current operational functions.** ", ia_md_escape(g("operational_functions")), "\n") else "")
  ia_a <- xw$institution_authority[xw$institution_authority$institution_id == id, ]
  if (nrow(ia_a)) {
    A <- comp$registries$authorities
    ia_a$title <- A$title[match(ia_a$authority_id, A$authority_id)]
    ia_a$citation <- A$citation[match(ia_a$authority_id, A$authority_id)]
    ia_a$status <- A$legal_status[match(ia_a$authority_id, A$authority_id)]
  }
  out <- c(out, "\n## Legal authorities\n", ia_md_table(ia_a, c("authority_id", "title", "citation", "relation", "status", "verification_status"),
                                                       c("Authority", "Title", "Citation", "Relation", "Legal status", "Verification")))
  out <- c(out, "\n## Organization and governance\n",
           paste0("- **Structure.** ", ia_md_escape(g("organizational_structure")), "\n"),
           paste0("- **Decision authority.** ", ia_md_escape(g("decision_authority")), "\n"),
           paste0("- **Governance and independence.** ", ia_md_escape(g("governance_independence")), "\n"),
           paste0("- **Staffing.** ", ia_md_escape(ifelse(is.na(g("staffing")), "not recorded", g("staffing"))), "\n"))
  ii <- views$institution_x_instrument[views$institution_x_instrument$institution_id == id, ]
  out <- c(out, "\n## Instruments administered (through programs)\n",
           ia_md_table(ii, c("instrument_id", "n_programs", "program_ids", "bases"), c("Instrument", "Programs", "Program ids", "Roles")))
  roles <- xw$institution_program_role[xw$institution_program_role$actor_id == id & xw$institution_program_role$actor_type == "institution", ]
  if (nrow(roles)) {
    P <- comp$registries$programs
    roles$program <- P$name[match(roles$program_id, P$program_id)]
    roles$status <- P$implementation_status[match(roles$program_id, P$program_id)]
  }
  out <- c(out, "\n## Programs and roles\n", ia_md_table(roles, c("program_id", "program", "role", "status", "verification_status"),
                                                       c("Program", "Name", "Role", "Implementation status", "Verification")))
  fin <- if (nrow(roles) && nrow(fiscal)) {
    f <- fiscal[fiscal$program_id %in% roles$program_id[roles$role %in% c("financier", "administrator", "allocator")] &
                  fiscal$fiscal_year == "2025", ]
    if (nrow(f)) ia_agg(amount ~ program_id + fiscal_measure + shared, data = f, FUN = sum) else NULL
  } else NULL
  if (!is.null(by_inst) && nrow(by_inst)) {   # the ledger names who provided the money: show it under that body only
    b <- by_inst[by_inst$fiscal_year == "2025", ]
    r2 <- roles[roles$role %in% c("financier", "administrator", "allocator"), ]
    m <- if (is.null(fin) || !nrow(fin)) data.frame(program_id = character(), fiscal_measure = character(), amount = numeric()) else fin[c("program_id", "fiscal_measure", "amount")]
    s <- ia_split_by_provider(m, data.frame(institution_id = rep(id, nrow(r2)), program_id = r2$program_id), b, c("program_id", "fiscal_measure"))
    fin <- s[s$institution_id == id, ]
    fin$shared <- ifelse(fin$named, "no: the ledger names this body", ifelse(vapply(fin$program_id, function(p) length(unique(xw$institution_program_role$actor_id[
      xw$institution_program_role$program_id == p & xw$institution_program_role$actor_type == "institution" & xw$institution_program_role$role %in% c("financier", "administrator", "allocator")])) > 1, logical(1)),
      "yes: program total, listed under each institution", "no"))
  }
  if (!is.null(fin) && nrow(fin)) fin$amount <- ia_fmt_money(fin$amount)
  br <- g("budget_resources"); if (isTRUE(comp$country$readable_amounts)) br <- ia_amount_lines(br)
  out <- c(out, "\n## Financial resources and authorities\n",
           paste0("- **Budget resources (registry).** ", ia_md_escape(ifelse(is.na(br), "not recorded", br)), "\n"),
           paste0("- **Financial authorities.** ", ia_md_escape(ifelse(is.na(g("financial_authorities")), "not recorded", g("financial_authorities"))), "\n"),
           "\nFY2025 amounts attributed by the NEIS federal spending tracker to programs this institution administers or finances (measures are not additive; `shared` rows also appear under other programs):\n\n",
           ia_md_table(fin, c("program_id", "fiscal_measure", "amount", "shared"), c("Program", "Measure", "Amount", "Shared")),
           if (!is.null(comp$country$profile_money_note) && any(roles$program_id %in% unlist(comp$country$profile_money_programs))) paste0("\n", comp$country$profile_money_note, "\n") else "")
  if (!is.null(fin_pos) && nrow(fin_pos) && any(fin_pos$institution_id == id)) {
    fp <- fin_pos[fin_pos$institution_id == id, ]
    fp$amount <- ia_fmt_position(fp); fp$measure_l <- gsub("_", " ", fp$measure)
    out <- c(out, "\n### Financial position (measures are not additive)\n",
             if (isTRUE(comp$country$position_notes)) ia_md_table(fp, c("measure_l", "program_or_authority", "amount", "as_of", "basis", "note", "source_id"),
                         c("Measure", "Program or authority", "Amount", "As of", "Basis", "Note", "Source")) else
             ia_md_table(fp, c("measure_l", "program_or_authority", "amount", "as_of", "basis", "source_id"),
                         c("Measure", "Program or authority", "Amount", "As of", "Basis", "Source")))
  }
  is <- views$institution_x_sector[views$institution_x_sector$institution_id == id, ]
  out <- c(out, "\n## Sector coverage\n", "Formal eligibility and explicit targeting, independently sourced; observed use and indirect support are reported in the sector profiles.\n\n",
           ia_md_table(is, c("sector", "n_programs", "program_ids", "bases"), c("Sector", "Programs", "Program ids", "Basis")))
  ci <- xw$committee_institution[xw$committee_institution$institution_id == id, ]
  if (nrow(ci)) {
    ci$committee <- comp$registries$committees$name[match(ci$committee_id, comp$registries$committees$committee_id)]
    inf <- grepl("inferred from", ci$limitations %||% rep("", nrow(ci)), fixed = TRUE)
    ci$rule_citation[inf] <- paste0(ci$rule_citation[inf], " (inferred: the rule does not name this body)")
  }
  out <- c(out, "\n## Congressional jurisdiction\n", ia_md_table(ci, c("committee_id", "committee", "relationship", "rule_citation"),
                                                                c("Committee", "Name", "Relationship", "Basis")))
  out <- c(out, "\n## International functions\n",
           paste0("- **Functions.** ", ia_md_escape(ifelse(is.na(g("international_functions")), "none recorded", g("international_functions"))), "\n"),
           if (isTRUE(comp$country$responsibilities_from_arrangements) && is.na(g("international_responsibilities"))) ia_arrangement_lines(id, comp) else
           paste0("- **Responsibilities.** ", ia_md_escape(ifelse(is.na(g("international_responsibilities")), "none recorded", g("international_responsibilities"))), "\n"))
  ev <- xw$institution_evidence[xw$institution_evidence$institution_id == id, ]
  out <- c(out, "\n## Implementation evidence (Industrial Policy Evidence Base)\n",
           "Audit findings are descriptive; they are not causal estimates of effectiveness.\n\n", ia_evidence_block(ev, findings))
  out <- c(out, "\n## Sources\n", paste0(ia_md_escape(g("prov_source_ids")), "\n\n"), ia_verification_line(g("verification_status")), "\n")
  paste(out, collapse = "")
}

ia_sector_profile <- function(profile_id, comp, views, fiscal, observed, findings) {
  S <- comp$sectors
  sids <- S$sector_id[S$profile_id %in% profile_id]
  if (!length(sids)) return(NULL)
  lab <- paste(S$label[S$sector_id %in% sids], collapse = " / ")
  cells <- ia_explode_sectors(comp$program_sector_all, S)
  cells <- cells[cells$sector %in% sids, ]
  progs <- unique(cells$program_id)
  P <- comp$registries$programs; xw <- comp$xw
  out <- c(sprintf("# Sector profile: %s\n", lab),
           sprintf("Sector ids: %s. Technologies and stages from `config/institutional_atlas/sectors.csv` (reused from the partnership sectors).\n\n", paste(sids, collapse = ", ")))
  # supply chain x institution diagram (text)
  r <- xw$institution_program_role
  r <- r[r$actor_type == "institution" & r$program_id %in% progs & r$role %in% IA_DELIVERY_ROLES, ]
  st <- merge(unique(cells[c("program_id", "stage", "basis")]), r[c("program_id", "actor_id", "role")], by = "program_id")
  if (!identical((comp$country %||% list(iso3 = "USA"))$iso3, "USA") && !is.null(observed) && nrow(observed)) {   # stages known from ledger awards only
    lo <- ia_explode_sectors(observed, S); lo <- lo[lo$sector %in% sids, ]
    if (nrow(lo)) st <- unique(rbind(st, merge(unique(lo[c("program_id", "stage", "basis")]),
      xw$institution_program_role[xw$institution_program_role$actor_type == "institution" & xw$institution_program_role$role %in% IA_DELIVERY_ROLES, c("program_id", "actor_id", "role")], by = "program_id")))
  }
  stages <- c(SUPPLY_CHAIN_STAGES, "All")
  diag <- vapply(stages, function(s) {
    d <- st[st$stage == s, ]
    d <- unique(d[!is.na(d$actor_id) & !is.na(d$program_id), c("actor_id", "program_id")])
    if (!nrow(d)) return(sprintf("- **%s**: no mapped programs", s))
    a <- sort(table(d$actor_id), decreasing = TRUE)
    sprintf("- **%s**: %s", s, paste(sprintf("%s (%d)", names(a), as.integer(a)), collapse = ", "))
  }, "")
  out <- c(out, "## Supply chain and institutions\n", "Institutions with a delivery role (administrator, allocator, financier, purchaser, regulator, policymaker) in programs mapped to each stage; number of programs in brackets. Mapping bases are independently sourced (formal eligibility, explicit targeting, observed use, indirect or potential support).\n\n",
           paste(diag, collapse = "\n"), "\n\n")
  pi <- xw$program_instrument[xw$program_instrument$program_id %in% progs, ]
  it <- if (nrow(pi)) ia_agg(program_id ~ instrument_id, data = pi, FUN = ia_collapse) else data.frame()
  out <- c(out, "## Policy instruments\n", ia_md_table(it, c("instrument_id", "program_id"), c("Instrument", "Programs")))
  as <- views$authority_x_sector[views$authority_x_sector$sector %in% sids, ]
  if (nrow(as)) {
    A <- comp$registries$authorities
    as$citation <- A$citation[match(as$authority_id, A$authority_id)]
    as$status <- A$legal_status[match(as$authority_id, A$authority_id)]
    as <- as[!duplicated(as$authority_id), ]
  }
  out <- c(out, "\n## Applicable statutory authorities\n", ia_md_table(as, c("authority_id", "citation", "status", "program_ids"),
                                                                      c("Authority", "Citation", "Legal status", "Via programs")))
  pr <- P[P$program_id %in% progs, c("program_id", "name", "implementation_status", "financial_forms")]
  pr$basis <- vapply(pr$program_id, function(p) ia_collapse(cells$basis[cells$program_id == p]), "")
  out <- c(out, "\n## Federal programs\n", ia_md_table(pr, c("program_id", "name", "implementation_status", "financial_forms", "basis"),
                                                      c("Program", "Name", "Status", "Financial form", "Coverage basis"), 80))
  ob <- if (!is.null(observed) && nrow(observed)) {
    observed$row_id_tmp <- seq_len(nrow(observed))
    o <- ia_explode_sectors(observed[names(observed) != "observed_measure" | TRUE, ], S)
    keep <- o$sector %in% sids
    # ledger technology labels with no cell in the taxonomy (for example other critical minerals) belong to the sector too
    if (!identical((comp$country %||% list(iso3 = "USA"))$iso3, "USA") && "fedspend_techs" %in% names(S)) {
      ft <- unlist(strsplit(S$fedspend_techs[S$sector_id %in% sids & !is.na(S$fedspend_techs)], ";", fixed = TRUE))
      keep <- keep | o$tech %in% ft
    }
    o <- o[keep, ]; o <- o[!duplicated(o$row_id_tmp), ]
    if (nrow(o)) ia_agg(observed_amount ~ program_id + tech + stage + observed_measure, data = o, FUN = sum) else NULL
  } else NULL
  if (!is.null(ob) && nrow(ob)) { ob$amount <- ia_fmt_money(ob$observed_amount); ob <- ob[order(-ob$observed_amount), ] }
  out <- c(out, "\n## Available expenditure data (observed use)\n",
           "Tracker attribution, FY2018-FY2025 obligations (`obligated`) or loan face value (`loan_principal`); shares by cell often rest on program_map assumptions. Measures are not additive.\n\n",
           ia_md_table(ob, c("program_id", "tech", "stage", "observed_measure", "amount"), c("Program", "Technology", "Stage", "Measure", "Amount"), 40))
  cs <- views$committee_x_sector[views$committee_x_sector$sector %in% sids, ]
  if (nrow(cs) && anyDuplicated(cs$committee_id)) {   # two sectors in one profile: one row per committee
    ids <- function(x) unique(unlist(strsplit(x[!is.na(x)], "; ", fixed = TRUE)))
    cs <- do.call(rbind, lapply(split(cs, cs$committee_id), function(d) { r <- d[1, ]
      r$program_ids <- paste(sort(ids(d$program_ids)), collapse = "; "); r$n_programs <- length(ids(d$program_ids)); r$bases <- paste(sort(ids(d$bases)), collapse = "; "); r }))
  }
  if (nrow(cs)) cs$committee <- comp$registries$committees$name[match(cs$committee_id, comp$registries$committees$committee_id)]
  out <- c(out, "\n## Congressional committee jurisdictions\n", "Committees with jurisdiction over the authorities behind the sector's programs (basis: formal rule, rule interpretation, or inferred - inferred rows are in the review queue).\n\n",
           ia_md_table(cs, c("committee_id", "committee", "n_programs", "bases"), c("Committee", "Name", "Programs", "Basis")))
  ar <- comp$registries$arrangements
  ar_s <- if (nrow(ar) && "sectors" %in% names(ar)) ar[vapply(ar$sectors, function(x) any(ia_vals(x) %in% sids) || grepl(paste(sids, collapse = "|"), x %||% ""), logical(1)), ] else ar[0, ]
  out <- c(out, "\n## International institutional relationships\n",
           ia_md_table(ar_s, intersect(c("arrangement_id", "name", "partners", "status"), names(ar_s)), intersect(c("Id", "Arrangement", "Partners", "Status"), c("Id", "Arrangement", "Partners", "Status")[c("arrangement_id", "name", "partners", "status") %in% names(ar_s)])))
  ev <- xw$program_evidence[xw$program_evidence$program_id %in% progs, ]
  out <- c(out, "\n## Evidence Base\n", ia_evidence_block(ev, findings, 30))
  nb <- function(bs) length(unique(cells$program_id[cells$basis %in% bs]))
  ips_n <- if (!is.null(comp$ips_sector_rows)) { e <- ia_explode_sectors(comp$ips_sector_rows, S); length(unique(e$program_id[e$sector %in% sids])) } else 0
  out <- c(out, "\n## Coverage bases and data limitations\n",
           sprintf("- Programs by basis: %d formal eligibility or explicit targeting, %d observed use, %d indirect enabling or potential applicability (independently sourced). For comparison, %d programs map to the sector in the NEIS Industrial Policy Strength inventory (analyst mappings, not counted as coverage).\n",
                   nb(IA_BASIS_GROUPS$formal_targeting), nb(IA_BASIS_GROUPS$observed), nb(IA_BASIS_GROUPS$indirect_potential), ips_n),
           "- Broad eligibility is not evidence of active sectoral support; observed use is limited to programs the federal spending tracker links (account lines and DOE/EXIM/USDA/DOT/EPA award pulls).\n",
           "- State programs are recorded at a general level only.\n",
           sprintf("- %s\n", ia_verification_line(P$verification_status[P$program_id %in% progs])))
  paste(out, collapse = "")
}

ia_committee_profile <- function(id, comp, views, legis_cmte) {
  C <- comp$registries$committees
  r <- C[C$committee_id == id, ]
  if (!nrow(r)) return(NULL)
  r <- r[nrow(r), ]
  xw <- comp$xw
  out <- c(sprintf("# %s (%s, %s Congress)\n", r$name, r$chamber, r$congress),
           sprintf("`%s` | %s | parent: %s\n\n", id, r$committee_kind, ifelse(is.na(r$parent_id), "none", r$parent_id)),
           "## Formal jurisdiction\n", paste0(ia_md_escape(r$formal_jurisdiction), "\n\n_", ia_md_escape(r$rule_citation), "_\n"))
  ci <- views$committee_x_instrument[views$committee_x_instrument$committee_id == id, ]
  out <- c(out, "\n## Associated industrial policy instruments\n", ia_md_table(ci, c("instrument_id", "n_programs", "authority_ids", "bases"), c("Instrument", "Programs", "Authorities", "Basis")))
  ac <- xw$authority_committee[xw$authority_committee$committee_id == id, ]
  if (nrow(ac)) ac$title <- comp$registries$authorities$title[match(ac$authority_id, comp$registries$authorities$authority_id)]
  out <- c(out, "\n## Statutory authorities\n", ia_md_table(ac, c("authority_id", "title", "jurisdiction_basis", "rule_citation"), c("Authority", "Title", "Basis", "Citation")))
  cin <- xw$committee_institution[xw$committee_institution$committee_id == id, ]
  if (nrow(cin)) { inf <- grepl("inferred from", cin$limitations %||% rep("", nrow(cin)), fixed = TRUE)
    cin$rule_citation[inf] <- paste0(cin$rule_citation[inf], " (inferred: the rule does not name this body)") }
  out <- c(out, "\n## Executive institutions\n", ia_md_table(cin, c("institution_id", "relationship", "rule_citation"), c("Institution", "Relationship", "Basis")))
  cs <- views$committee_x_sector[views$committee_x_sector$committee_id == id, ]
  out <- c(out, "\n## Relevant sectors\n", ia_md_table(cs, c("sector", "n_programs", "bases"), c("Sector", "Programs", "Basis")))
  subs <- C$committee_id[!is.na(C$parent_id) & C$parent_id == id]
  lc <- legis_cmte[legis_cmte$committee_id %in% c(id, subs), ]
  if (nrow(lc)) lc <- lc[order(lc$activity_date, decreasing = TRUE), ]
  out <- c(out, "\n## Recent legislative activity (GovInfo BILLSTATUS, Atlas bill list)\n",
           "Referral and activity do not establish exclusive jurisdiction.\n\n",
           ia_md_table(lc, c("legislation_id", "committee_id", "activity", "activity_date"), c("Bill", "Committee", "Activity", "Date"), 30))
  acc <- comp$registries$accounts
  acc <- acc[acc$house_subcommittee_id %in% c(id, subs) | acc$senate_subcommittee_id %in% c(id, subs), ]
  out <- c(out, "\n## Appropriations and oversight relationships\n", ia_md_table(acc, c("account_id", "title", "institution_id", "funding_type"), c("Account", "Title", "Institution", "Funding type")))
  paste(out, collapse = "")
}
