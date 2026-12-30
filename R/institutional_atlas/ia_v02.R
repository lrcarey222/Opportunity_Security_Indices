# Institutional Atlas v0.2 analyses (pure): IPS comparison, before/after sector coverage, program status changes,
# policy snapshots, institutional financial positions and congressional maps by policy function and layer.

# ---- IPS comparison ----------------------------------------------------------------------------------------------
# One row per IPS analyst mapping (program x tech x stage): the reviewer's verdict where recorded, and whether the
# Atlas holds independently sourced evidence for the same cell (by basis group).
ia_ips_comparison <- function(comp) {
  ips <- comp$ips_sector_rows
  if (is.null(ips) || !nrow(ips)) return(data.frame())
  ips <- unique(ips[!is.na(ips$tech), c("program_id", "ips_policy_id", "tech", "stage", "reach")])
  ind <- comp$program_sector_all
  grp <- function(b) ifelse(b %in% IA_BASIS_GROUPS$formal_targeting, "formal_targeting",
                     ifelse(b %in% IA_BASIS_GROUPS$observed, "observed", ifelse(b %in% IA_BASIS_GROUPS$indirect_potential, "indirect_potential", NA)))
  ind$group <- grp(ind$basis)
  key <- function(p, t, s) paste(p, t, s, sep = "|")
  # an independent row on the same program and technology covers the IPS cell if its stage matches or is "All"
  hit <- function(p, t, s, g) {
    d <- ind[ind$program_id == p & ind$group %in% g & (ind$tech %in% c(t, "All")) & (ind$stage %in% c(s, "All")), ]
    nrow(d) > 0
  }
  ips$independent_formal_targeting <- mapply(hit, ips$program_id, ips$tech, ips$stage, MoreArgs = list(g = "formal_targeting"))
  ips$independent_observed <- mapply(hit, ips$program_id, ips$tech, ips$stage, MoreArgs = list(g = "observed"))
  ips$independent_indirect_potential <- mapply(hit, ips$program_id, ips$tech, ips$stage, MoreArgs = list(g = "indirect_potential"))
  rv <- comp$xw$ips_mapping_review
  if (!is.null(rv) && nrow(rv)) {
    rv <- rv[!duplicated(paste(rv$program_id, rv$ips_policy_id, rv$tech, rv$stage)), ]
    m <- match(paste(ips$program_id, ips$ips_policy_id, ips$tech, ips$stage), paste(rv$program_id, rv$ips_policy_id, rv$tech, rv$stage))
    ips$verdict <- rv$verdict[m]; ips$atlas_basis <- rv$atlas_basis[m]; ips$review_note <- rv$note[m]
  } else { ips$verdict <- NA_character_; ips$atlas_basis <- NA_character_; ips$review_note <- NA_character_ }
  ips$verdict[is.na(ips$verdict)] <- "not_reviewed"
  ips$comparison <- ifelse(ips$independent_formal_targeting | ips$independent_observed, "independently_supported",
                           ifelse(ips$independent_indirect_potential, "indirect_or_potential_only", "no_independent_evidence"))
  ips[order(ips$program_id, ips$tech, ips$stage), ]
}

# ---- before / after sector coverage --------------------------------------------------------------------------------
ia_coverage_before_after <- function(comp, baseline) {
  S <- comp$sectors
  cnt <- function(rows, bases) {
    r <- rows[rows$basis %in% bases, ]
    if (!nrow(r)) return(stats::setNames(integer(0), character(0)))
    e <- ia_explode_sectors(r, S); e <- e[!is.na(e$sector), ]
    if (!nrow(e)) return(stats::setNames(integer(0), character(0)))
    t <- tapply(e$program_id, e$sector, function(x) length(unique(x)))
    stats::setNames(as.integer(t), names(t))
  }
  after <- comp$program_sector_all
  before <- if (is.null(baseline)) after[0, ] else baseline
  for (c in setdiff(names(after), names(before))) before[[c]] <- NA
  before$basis[before$basis %in% "stated_targeting"] <- "explicit_targeting"
  pick <- function(x, s) { v <- unname(x[s]); ifelse(is.na(v), 0L, as.integer(v)) }
  b_all <- cnt(before, c(IA_COVERAGE_BASES, "ips_mapping")); b_ind <- cnt(before, IA_COVERAGE_BASES)
  b_ips <- cnt(before, "ips_mapping")
  a_ft <- cnt(after, IA_BASIS_GROUPS$formal_targeting); a_ob <- cnt(after, IA_BASIS_GROUPS$observed)
  a_ip <- cnt(after, IA_BASIS_GROUPS$indirect_potential)
  ips_now <- cnt(transform(comp$ips_sector_rows, basis = "ips_mapping"), "ips_mapping")
  out <- data.frame(sector = S$sector_id, label = S$label, kind = S$kind,
                    v01_programs_any_basis = pick(b_all, S$sector_id), v01_programs_independent = pick(b_ind, S$sector_id),
                    v01_programs_ips_mapping = pick(b_ips, S$sector_id),
                    v02_formal_targeting = pick(a_ft, S$sector_id), v02_observed = pick(a_ob, S$sector_id),
                    v02_indirect_potential = pick(a_ip, S$sector_id), ips_mapping_programs = pick(ips_now, S$sector_id),
                    stringsAsFactors = FALSE)
  out
}

# Program x cell changes: cells that were covered in v0.1 only through IPS mappings and have no independent row now
# (removed or reclassified), and cells newly evidenced in v0.2.
ia_cell_changes <- function(comp, baseline) {
  if (is.null(baseline) || !nrow(baseline)) return(data.frame())
  k <- function(d) paste(d$program_id, d$tech, d$stage, sep = "|")
  after <- comp$program_sector_all[!is.na(comp$program_sector_all$tech), ]
  bdir <- baseline[!is.na(baseline$tech), ]
  a_keys <- unique(k(after)); b_keys <- unique(k(bdir))
  gone <- setdiff(b_keys, a_keys); new <- setdiff(a_keys, b_keys)
  rows <- data.frame(key = c(gone, new), change = c(rep("v0.1 cell without v0.2 evidence", length(gone)), rep("new in v0.2", length(new))),
                     stringsAsFactors = FALSE)
  if (!nrow(rows)) return(data.frame())
  parts <- do.call(rbind, strsplit(rows$key, "|", fixed = TRUE))
  out <- data.frame(program_id = parts[, 1], tech = parts[, 2], stage = parts[, 3], change = rows$change, stringsAsFactors = FALSE)
  out$v02_bases <- vapply(seq_len(nrow(out)), function(i) ia_collapse(after$basis[after$program_id == out$program_id[i] & after$tech == out$tech[i] & after$stage == out$stage[i]]), "")
  out$v01_bases <- vapply(seq_len(nrow(out)), function(i) ia_collapse(bdir$basis[bdir$program_id == out$program_id[i] & bdir$tech == out$tech[i] & bdir$stage == out$stage[i]]), "")
  out[order(out$change, out$program_id), ]
}

# ---- program status and snapshots ------------------------------------------------------------------------------------
ia_status_changes <- function(comp, baseline_programs) {
  P <- comp$registries$programs
  if (is.null(baseline_programs) || !nrow(baseline_programs)) return(data.frame())
  m <- merge(baseline_programs[c("program_id", "implementation_status")], P[c("program_id", "name", "implementation_status")],
             by = "program_id", suffixes = c("_v01", "_v02"), all.y = TRUE)
  m[is.na(m$implementation_status_v01) | m$implementation_status_v01 != m$implementation_status_v02, ]
}

ia_snapshots <- function(inp_programs) {
  rows <- list()
  for (p in inp_programs) for (s in p[["snapshots"]] %||% list()) {
    rows[[length(rows) + 1]] <- data.frame(program_id = p[["program_id"]], name = p[["name"]] %||% NA_character_,
      date = as.character(s[["date"]] %||% NA), status = as.character(s[["status"]] %||% NA), change = as.character(s[["change"]] %||% NA),
      note = as.character(s[["note"]] %||% NA), source_id = as.character(s[["source_id"]] %||% NA), stringsAsFactors = FALSE)
  }
  if (!length(rows)) return(data.frame())
  do.call(rbind, rows)
}

# ---- institutional financial positions -------------------------------------------------------------------------------
ia_financial_positions <- function(inp_institutions) {
  rows <- list()
  for (r in inp_institutions) for (f in r[["financial_position"]] %||% list()) {
    rows[[length(rows) + 1]] <- data.frame(institution_id = r[["institution_id"]], name = r[["name"]],
      measure = as.character(f[["measure"]] %||% NA), program_or_authority = as.character(f[["program_or_authority"]] %||% NA),
      amount = ia_amt(f), unit = if (identical(f[["measure"]], "staffing")) "staff" else
        if (!is.null(f[["amount_usd"]]) && is.null(f[["amount"]]) && is.null(f[["amount_aud"]]) && is.null(f[["amount_jpy"]]) && is.null(f[["amount_krw"]]) && is.null(f[["amount_eur"]]) && is.null(f[["amount_gbp"]]) && is.null(f[["amount_cad"]])) "USD" else "local",
      as_of = as.character(f[["as_of"]] %||% NA),
      period = as.character(f[["period"]] %||% NA), basis = as.character(f[["basis"]] %||% NA),
      source_id = as.character(f[["source_id"]] %||% NA), location = as.character(f[["location"]] %||% NA),
      note = as.character(f[["note"]] %||% NA), stringsAsFactors = FALSE)
  }
  if (!length(rows)) return(data.frame())
  out <- do.call(rbind, rows)
  if (!any(out$unit == "local")) out$unit <- NULL   # US Atlas: every amount is in dollars
  out
}

# ---- congressional maps by policy function and layer -----------------------------------------------------------------
IA_POLICY_FUNCTION <- c(tax_provision = "Tax incentives", credit_authority = "Credit and equity finance",
  equity_authority = "Credit and equity finance", grant_authority = "Grants and research funding",
  research_authority = "Grants and research funding", appropriation_authority = "Grants and research funding",
  procurement_authority = "Defense production, procurement and stockpiling", priorities_allocations = "Defense production, procurement and stockpiling",
  stockpile_authority = "Defense production, procurement and stockpiling", trade_authority = "Trade measures",
  export_control_authority = "Export controls and investment screening", investment_screening_authority = "Export controls and investment screening",
  domestic_preference = "Domestic sourcing rules", regulatory_authority = "Regulation and permitting",
  organic_mandate = "Institutional mandates", coordination_authority = "Institutional mandates")

ia_congress_layers <- function(comp, legis_cmte = NULL) {
  A <- comp$registries$authorities; xw <- comp$xw
  fn <- function(ids) { t <- A$authority_type[match(ids, A$authority_id)]; v <- unname(IA_POLICY_FUNCTION[t]); v <- ifelse(is.na(v), "Other", v)
    for (r in comp$country$policy_function_labels) v[v == r$from] <- r$to   # country wording, before committees are grouped
    v }
  out <- list()
  ac <- xw$authority_committee
  if (nrow(ac)) {
    layer <- ifelse(ac$jurisdiction_basis %in% c("formal_rule", "rule_interpretation"), "formal_jurisdiction",
             ifelse(ac$jurisdiction_basis %in% "inferred", "inferred_jurisdiction",
             ifelse(ac$jurisdiction_basis %in% "appropriations_allocation", "appropriations", "legislative_activity")))
    out[[1]] <- data.frame(committee_id = ac$committee_id, authority_id = ac$authority_id, layer = layer, stringsAsFactors = FALSE)
  }
  # appropriations: program -> account -> subcommittees, functions of the program's authorities
  pb <- merge(xw$program_budget_account[c("program_id", "account_id")],
              comp$registries$accounts[c("account_id", "house_subcommittee_id", "senate_subcommittee_id")], by = "account_id")
  if (nrow(pb)) {
    pa <- merge(pb, xw$program_authority[c("program_id", "authority_id")], by = "program_id")
    if (nrow(pa)) out[[2]] <- rbind(
      data.frame(committee_id = pa$house_subcommittee_id, authority_id = pa$authority_id, layer = "appropriations", stringsAsFactors = FALSE),
      data.frame(committee_id = pa$senate_subcommittee_id, authority_id = pa$authority_id, layer = "appropriations", stringsAsFactors = FALSE))
  }
  # oversight: committee -> institution (oversight relationship) -> institution's authorities
  # (Parliament: subject allocation = formal jurisdiction; estimates allocation = the appropriations-scrutiny layer)
  rel_layer <- c(oversight = "oversight", authorizing = "formal_jurisdiction", subject_allocation = "formal_jurisdiction",
                 statutory_oversight = "oversight", inquiry = "oversight", estimates_allocation = "appropriations")
  ci <- xw$committee_institution[xw$committee_institution$relationship %in% names(rel_layer), c("committee_id", "institution_id", "relationship")]
  # Where the rules name the matters each committee handles (country option), formal jurisdiction comes from the
  # authority-committee links only; an institution's allocation is not passed on to every Act that institution touches.
  if (identical(comp$country$formal_jurisdiction_source, "authority_committee")) ci <- ci[!ci$relationship %in% c("subject_allocation", "authorizing"), ]
  ia <- merge(ci, xw$institution_authority[c("institution_id", "authority_id")], by = "institution_id")
  if (nrow(ia)) out[[3]] <- data.frame(committee_id = ia$committee_id, authority_id = ia$authority_id,
                                      layer = unname(rel_layer[ia$relationship]), stringsAsFactors = FALSE)
  # actual legislative activity: committees that reported / marked up bills whose provisions touch an authority
  if (!is.null(legis_cmte) && nrow(legis_cmte)) {
    act <- legis_cmte[grepl("report|markup|inquir", tolower(legis_cmte$activity)), c("legislation_id", "committee_id")]
    pr <- merge(comp$registries$provisions[c("provision_id", "legislation_id")], xw$provision_authority[c("provision_id", "authority_id")], by = "provision_id")
    la <- merge(act, pr, by = "legislation_id")
    if (nrow(la)) out[[4]] <- data.frame(committee_id = la$committee_id, authority_id = la$authority_id, layer = "legislative_activity", stringsAsFactors = FALSE)
  }
  e <- unique(do.call(rbind, Filter(Negate(is.null), out)))
  e <- e[!is.na(e$committee_id), ]
  if (!nrow(e)) return(data.frame())
  e$policy_function <- fn(e$authority_id)
  agg <- do.call(rbind, lapply(split(e, paste(e$committee_id, e$policy_function, e$layer)), function(d) data.frame(
    committee_id = d$committee_id[1], policy_function = d$policy_function[1], layer = d$layer[1],
    n_authorities = length(unique(d$authority_id)), authority_ids = ia_collapse(d$authority_id), stringsAsFactors = FALSE)))
  agg[order(agg$committee_id, agg$policy_function, agg$layer), ]
}

# Committee x sector by layer: authorities -> programs -> formal/targeting sector rows.
ia_congress_sector_layers <- function(comp, layers) {
  if (is.null(layers) || !nrow(layers)) return(data.frame())
  ex <- do.call(rbind, lapply(seq_len(nrow(layers)), function(i) data.frame(committee_id = layers$committee_id[i], layer = layers$layer[i],
    authority_id = strsplit(layers$authority_ids[i], "; ", fixed = TRUE)[[1]], stringsAsFactors = FALSE)))
  pa <- merge(unique(ex), comp$xw$program_authority[c("program_id", "authority_id")], by = "authority_id")
  s <- ia_explode_sectors(comp$program_sector_all[comp$program_sector_all$basis %in% IA_BASIS_GROUPS$formal_targeting, ], comp$sectors)
  m <- merge(pa, unique(s[!is.na(s$sector), c("program_id", "sector")]), by = "program_id")
  if (!nrow(m)) return(data.frame())
  do.call(rbind, lapply(split(m, paste(m$committee_id, m$sector, m$layer)), function(d) data.frame(
    committee_id = d$committee_id[1], sector = d$sector[1], layer = d$layer[1], n_programs = length(unique(d$program_id)),
    program_ids = ia_collapse(d$program_id), stringsAsFactors = FALSE)))
}

# All v0.2 tables in one call (used by scripts/71 and scripts/73).
ia_v02_tables <- function(comp, inp, legis_cmte) {
  comp <- ia_without_proposals(comp)
  layers <- ia_congress_layers(comp, legis_cmte)
  list(
    ips_comparison = ia_ips_comparison(comp),
    coverage_before_after = ia_coverage_before_after(comp, inp$baseline_v01),
    cell_changes = ia_cell_changes(comp, inp$baseline_v01),
    status_changes = ia_status_changes(comp, inp$baseline_v01_programs),
    snapshots = ia_snapshots(inp$programs),
    financial_positions = ia_financial_positions(inp$institutions),
    congress_function_layers = layers,
    congress_sector_layers = ia_congress_sector_layers(comp, layers))
}
