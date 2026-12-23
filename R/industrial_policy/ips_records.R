# Industrial Policy Strength: policy records (docs/industrial-policy-strength-methodology.md, section 5).
#
# A record is one instrument of one country, with:
#   * identity and provenance: policy_id, package_id, country, policy_name, source_database, source_ids,
#     source_url, dates, status, instrument_type_raw (as the source names it), instrument_archetype;
#   * mappings: the (tech, stage) cells it reaches, each `direct` or `indirect` (demand pull, a sourcing
#     condition). One record maps to many cells and is never duplicated;
#   * evidence: named items {value, confidence, source, evidence}. Absent, null or "unknown" = UNKNOWN;
#   * spillovers: effects on other cells (direction negative / positive) that are recorded, not scored;
#   * raw: the untouched source fields, for audit.
# Pure functions (no IO); depends on ips_ontology.R and R/utils/supply_chain_stages.R.

IPS_EVIDENCE_FIELDS <- c(
  "objective_statement", "targeted_constraints", "legal_form", "duration_years", "reversal_risk",
  "materiality_gap_coverage", "materiality_price_wedge", "materiality_fiscal_intensity", "materiality_stringency_band",
  "market_share_covered", "coverage_band", "additionality", "owner", "implementation_capacity", "bundle_design",
  "conditionality", "monitoring", "durability", "exit_logic",
  # since 0.10.0, all optional: enforcement of conditions; whether trusted partners qualify (partner_inclusive /
  # partner_exclusive) or whom a trade measure targets; stockpile prerequisites (yes / no)
  "enforcement", "partner_treatment", "release_rules", "demand_data", "sustained_funding"
)

# An evidence item, or NULL when unknown. Accepts a bare value as shorthand (confidence "low").
ips_evidence <- function(rec, field) {
  e <- rec$evidence[[field]]
  if (is.null(e)) return(NULL)
  if (!is.list(e)) e <- list(value = e)
  v <- e$value
  if (is.null(v) || length(v) == 0 || (length(v) == 1 && (is.na(v) || identical(as.character(v), "unknown")))) return(NULL)
  list(value = v, confidence = if (is.null(e$confidence)) "low" else e$confidence,
       source = if (is.null(e$source)) NA_character_ else as.character(e$source),
       evidence = if (is.null(e$evidence)) NA_character_ else as.character(e$evidence))
}

# Normalise one parsed record (a list, e.g. from YAML) against the ontology. Stops on errors that would make
# scoring meaningless (unknown archetype, non-canonical stage); keeps everything else, including raw fields.
ips_normalize_record <- function(rec, onto) {
  req <- c("policy_id", "country", "policy_name")
  miss <- req[vapply(req, function(f) is.null(rec[[f]]) || !nzchar(as.character(rec[[f]])), logical(1))]
  if (length(miss)) stop("policy record lacks ", paste(miss, collapse = ", "), call. = FALSE)
  id <- rec$policy_id
  a <- rec$instrument_archetype
  if (!is.null(a) && !is.na(a) && nzchar(a) && is.null(ips_instrument(onto, a))) {
    stop("policy ", id, ": unknown instrument_archetype '", a, "'", call. = FALSE)
  }
  maps <- rec$mappings
  if (is.null(maps) || length(maps) == 0) {
    mp <- data.frame(tech = character(), stage = character(), reach = character(), confidence = character(),
                     note = character(), stringsAsFactors = FALSE)
  } else {
    mp <- do.call(rbind, lapply(maps, function(m) data.frame(
      tech = as.character(m$tech), stage = as.character(m$stage),
      reach = if (is.null(m$reach)) "direct" else as.character(m$reach),
      confidence = if (is.null(m$confidence)) "low" else as.character(m$confidence),
      note = if (is.null(m$note)) NA_character_ else as.character(m$note), stringsAsFactors = FALSE)))
  }
  bad <- setdiff(mp$stage, SUPPLY_CHAIN_STAGES)
  if (length(bad)) stop("policy ", id, ": non-canonical stage(s) ", paste(bad, collapse = ", "),
                        " (use ", paste(SUPPLY_CHAIN_STAGES, collapse = ", "), ")", call. = FALSE)
  if (!all(mp$reach %in% c("direct", "indirect"))) stop("policy ", id, ": mapping reach must be direct or indirect", call. = FALSE)
  if (any(duplicated(paste(mp$tech, mp$stage)))) stop("policy ", id, ": a cell is mapped twice", call. = FALSE)
  unknown_ev <- setdiff(names(rec$evidence), IPS_EVIDENCE_FIELDS)
  if (length(unknown_ev)) stop("policy ", id, ": unknown evidence field(s) ", paste(unknown_ev, collapse = ", "), call. = FALSE)
  tc <- ips_evidence(rec, "targeted_constraints")
  if (!is.null(tc)) {
    bad <- setdiff(unlist(tc$value), onto$constraints$constraint_id)
    if (length(bad)) stop("policy ", id, ": unknown targeted constraint(s) ", paste(bad, collapse = ", "), call. = FALSE)
  }
  sp <- rec$spillovers
  sp <- if (is.null(sp) || length(sp) == 0) {
    data.frame(tech = character(), stage = character(), direction = character(), mechanism = character(), source = character(), stringsAsFactors = FALSE)
  } else {
    do.call(rbind, lapply(sp, function(s) data.frame(
      tech = as.character(s$tech), stage = as.character(s$stage), direction = as.character(s$direction),
      mechanism = as.character(s$mechanism), source = if (is.null(s$source)) NA_character_ else as.character(s$source),
      stringsAsFactors = FALSE)))
  }
  inst <- ips_instrument(onto, a)
  lf <- ips_evidence(rec, "legal_form")
  non_op <- unlist(onto$methodology$scales$non_operational_forms)
  operational <- if (!is.null(inst) && !isTRUE(as.logical(inst$operational))) FALSE else
    if (!is.null(lf) && lf$value %in% non_op) FALSE else TRUE
  nz <- function(x) if (is.null(x)) NA_character_ else as.character(x)
  list(
    policy_id = id, package_id = nz(rec$package_id), country = rec$country, policy_name = rec$policy_name,
    source_database = nz(rec$source_database), source_ids = as.character(unlist(rec$source_ids)),
    nipo_ids = as.character(unlist(rec$nipo_ids)), pams_ids = as.character(unlist(rec$pams_ids)),
    eu_nipo_ids = as.character(unlist(rec$eu_nipo_ids)), eu_pams_ids = as.character(unlist(rec$eu_pams_ids)),
    source_url = nz(rec$source_url), announcement_date = nz(rec$announcement_date),
    implementation_date = nz(rec$implementation_date), status = nz(rec$status),
    instrument_type_raw = nz(rec$instrument_type_raw), instrument_archetype = nz(a),
    archetype_confidence = if (is.null(rec$archetype_confidence)) "high" else rec$archetype_confidence,
    stated_objectives = as.character(unlist(rec$stated_objectives)),
    mappings = mp, financial_value_usd = if (is.null(rec$financial_value_usd)) NA_real_ else as.numeric(rec$financial_value_usd),
    evidence = if (is.null(rec$evidence)) list() else rec$evidence,
    spillovers = sp, operational = operational,
    analyst_notes = nz(rec$analyst_notes), record_status = nz(rec$record_status),
    raw = if (is.null(rec$raw)) list() else rec$raw
  )
}

ips_normalize_records <- function(recs, onto) {
  out <- lapply(recs, ips_normalize_record, onto = onto)
  ids <- vapply(out, `[[`, character(1), "policy_id")
  if (any(duplicated(ids))) stop("duplicate policy_id: ", paste(unique(ids[duplicated(ids)]), collapse = ", "), call. = FALSE)
  names(out) <- ids
  out
}

# ---- NIPO adapter --------------------------------------------------------------------------------------------

# One GTA NIPO extract row (a named list or one-row data frame, columns as GTA names them) -> a record.
# What NIPO gives is carried as evidence (archetype from the GTA intervention type, dates, values, motive flags
# as stated objectives, HS6 -> cells); what it does not give (binding constraint, conditionality, monitoring,
# capacity, exit logic, legal form) stays UNKNOWN, so a NIPO-only record is scored on few sub-scores and shows
# low completeness. Every raw field is kept under `raw`.
#   hs6_cells: data frame hs6, tech, stage (the HS6 master); nipo_map: config nipo_instrument_map;
#   iso3_of: a function from GTA jurisdiction name to ISO3 (e.g. country_name_to_iso3); identity by default.
ips_record_from_nipo <- function(row, nipo_map, hs6_cells, as_of = NA_character_, iso3_of = identity) {
  row <- as.list(row)
  g <- function(nm) { v <- row[[nm]]; if (is.null(v) || length(v) == 0 || is.na(v) || identical(as.character(v), "None")) NA_character_ else as.character(v) }
  type <- g("GTA Intervention Type")
  hit <- nipo_map[nipo_map$gta_intervention_type == type, , drop = FALSE]
  arche <- if (nrow(hit) && !is.na(hit$instrument_id[1]) && nzchar(hit$instrument_id[1])) hit$instrument_id[1] else NA_character_
  codes <- ips_split(gsub(",", ";", g("Product: HS 6-digit (2022)")))
  codes <- sprintf("%06s", gsub("\\D", "", codes))
  codes <- gsub(" ", "0", codes)
  cells <- unique(hs6_cells[hs6_cells$hs6 %in% codes, c("tech", "stage"), drop = FALSE])
  mappings <- lapply(seq_len(nrow(cells)), function(i) list(tech = cells$tech[i], stage = cells$stage[i], reach = "direct",
    confidence = if (length(codes) > 500) "low" else "medium",
    note = "From the measure's HS6 codes (GTA often codes whole headings; see nipo-hs-coding traps)."))
  # GTA motive flags -> objectives (matched on a phrase, since GTA's column names are long)
  motives <- c("National Security" = "security", "Resilience" = "security",
               "Strategic Competitiveness" = "competitiveness", "Climate Change" = "deployment")
  mcols <- names(row)[startsWith(names(row), "Motive:")]
  objs <- unique(unlist(lapply(mcols, function(cn) {
    if (!identical(toupper(as.character(row[[cn]])), "TRUE")) return(NULL)
    k <- names(motives)[vapply(names(motives), function(p) grepl(p, cn, fixed = TRUE), logical(1))]
    if (length(k)) unname(motives[k[1]]) else NULL
  })))
  removal <- g("Removal Date")
  status <- if (!is.na(removal) && !is.na(as_of) && as.Date(substr(removal, 1, 10)) <= as.Date(as_of)) "removed" else "in_force_or_unknown"
  subsidy <- suppressWarnings(as.numeric(g("Size of Subsidy (USD Million)")))
  ev <- list()
  if (length(objs)) ev$objective_statement <- list(value = "explicit", confidence = "medium", source = "GTA motive flags",
                                                   evidence = paste("GTA codes the motive as", paste(objs, collapse = ", ")))
  list(
    policy_id = paste0("NIPO-", g("Entry ID")), package_id = paste0("NIPO-SA-", g("State Act ID")),
    country = iso3_of(g("Implementing Jurisdiction")), policy_name = g("Title"),
    source_database = "GTA NIPO", source_ids = g("Entry ID"), source_url = g("URL"),
    announcement_date = substr(g("Announcement Date"), 1, 10), implementation_date = substr(g("Implementation Date"), 1, 10),
    status = status, instrument_type_raw = type, instrument_archetype = arche,
    archetype_confidence = if (nrow(hit)) hit$mapping_confidence[1] else "insufficient",
    stated_objectives = objs, mappings = mappings,
    financial_value_usd = if (is.na(subsidy)) NULL else subsidy * 1e6,
    evidence = ev, spillovers = list(),
    analyst_notes = "Ingested from NIPO; design evidence not yet extracted.", record_status = "nipo_unenriched",
    raw = row
  )
}
