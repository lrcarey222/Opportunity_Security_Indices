# Institutional Atlas: compile registries and crosswalks into relational tables (pure; no IO).
# Input: the list returned by ia_read_inputs() (scripts/utils/institutional_atlas_io.R).

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

# Flatten one YAML value into a single string cell.
ia_scalar <- function(x) {
  if (is.null(x) || length(x) == 0) return(NA_character_)
  if (is.atomic(x)) {
    x <- x[!is.na(x)]
    if (!length(x)) return(NA_character_)
    if (is.logical(x)) x <- tolower(as.character(x))
    return(paste(as.character(x), collapse = "; "))
  }
  if (is.list(x) && all(vapply(x, function(e) is.atomic(e) && length(e) <= 1, logical(1)))) {
    v <- unlist(lapply(x, function(e) if (length(e)) as.character(e) else NA_character_))
    v <- v[!is.na(v) & nzchar(v)]
    if (!length(v)) return(NA_character_)
    if (!is.null(names(x)) && all(nzchar(names(x)))) return(paste(paste0(names(x), ": ", v), collapse = "; "))
    return(paste(v, collapse = "; "))
  }
  as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null"))
}

ia_list_field <- function(rec, field) {
  x <- rec[[field]]
  if (is.null(x)) return(character())
  v <- unlist(x, use.names = FALSE)
  v <- as.character(v[!is.na(v)])
  trimws(v[nzchar(trimws(v))])
}

ia_prov_flat <- function(p) {
  srcs <- p[["sources"]] %||% list()
  sid <- unlist(lapply(srcs, function(s) s$source_id %||% NA_character_))
  loc <- unlist(lapply(srcs, function(s) s$location %||% NA_character_))
  g <- function(k) { v <- p[[k]]; if (is.null(v) || !length(v)) NA_character_ else as.character(v[[1]]) }
  data.frame(
    prov_source_ids = if (length(sid)) paste(sid[!is.na(sid)], collapse = "; ") else NA_character_,
    prov_locations = if (length(loc)) paste(loc[!is.na(loc)], collapse = " | ") else NA_character_,
    effective_date = g("effective_date"), date_accessed = g("date_accessed"), geography = g("geography"),
    verification_status = g("verification_status"), verified_by = g("verified_by"),
    conflict = g("conflict"), limitations = g("limitations"),
    stringsAsFactors = FALSE
  )
}

# Registry (list of records) -> data frame; one row per record, one column per top-level field.
ia_flatten_registry <- function(recs, id_field) {
  if (!length(recs)) return(data.frame(stringsAsFactors = FALSE))
  fields <- unique(unlist(lapply(recs, names)))
  fields <- setdiff(fields, "provenance")
  rows <- lapply(recs, function(r) {
    vals <- lapply(fields, function(f) ia_scalar(r[[f]]))
    names(vals) <- fields
    cbind(as.data.frame(vals, stringsAsFactors = FALSE, check.names = FALSE),
          ia_prov_flat(r[["provenance"]] %||% list()))
  })
  out <- do.call(rbind, rows)
  out[c(id_field, setdiff(names(out), id_field))]
}

# Crosswalk: guarantee the documented columns exist and trim values.
ia_normalize_xw <- function(df, name) {
  cols <- c(IA_XW_COLS[[name]], IA_PROV_COLS)
  empty <- function() as.data.frame(stats::setNames(replicate(length(cols), character(), simplify = FALSE), cols), stringsAsFactors = FALSE)
  if (is.null(df) || (!nrow(df) && !ncol(df))) df <- empty()
  if ("amount" %in% cols && !"amount" %in% names(df)) {   # country files carry amount_usd / amount_aud
    src <- intersect(c("amount_usd", "amount_aud", "amount_jpy", "amount_krw"), names(df))
    if (length(src)) names(df)[names(df) == src[1]] <- "amount"
  }
  for (c in cols) if (!c %in% names(df)) df[[c]] <- rep(NA_character_, nrow(df))
  for (c in names(df)) if (is.character(df[[c]])) {
    v <- trimws(df[[c]]); v[v == ""] <- NA_character_; df[[c]] <- v
  }
  df[c(cols, setdiff(names(df), cols))]
}

# tech x stage -> sector ids (config/institutional_atlas/sectors.csv). Stage "All" matches any stage.
ia_cell_sectors <- function(tech, stage, sectors) {
  out <- character()
  for (i in seq_len(nrow(sectors))) {
    # a blank list (NA when read from CSV) means "no restriction" for stages and "no technology cells" for techs
    tx <- sectors$techs[i]; sx <- sectors$stages[i]
    techs <- if (is.null(tx) || is.na(tx)) character() else strsplit(tx, ";", fixed = TRUE)[[1]]
    stages <- if (is.null(sx) || is.na(sx)) character() else strsplit(sx, ";", fixed = TRUE)[[1]]
    techs <- techs[nzchar(techs)]; stages <- stages[nzchar(stages)]
    if (!length(techs) || is.na(tech) || !tech %in% techs) next
    if (length(stages) && !is.na(stage) && stage != "All" && !stage %in% stages) next
    out <- c(out, sectors$sector_id[i])
  }
  out
}

# Program -> the IPS records it covers.
ia_program_ips_ids <- function(programs) {
  if (!nrow(programs)) return(data.frame(program_id = character(), policy_id = character(), stringsAsFactors = FALSE))
  rows <- lapply(seq_len(nrow(programs)), function(i) {
    ids <- if (!is.na(programs$ips_policy_ids[i] %||% NA)) trimws(strsplit(programs$ips_policy_ids[i], ";", fixed = TRUE)[[1]]) else character()
    if (!length(ids) && identical(programs$program_origin[i], "ips_record")) ids <- programs$program_id[i]
    if (!length(ids)) return(NULL)
    data.frame(program_id = programs$program_id[i], policy_id = ids, stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  if (is.null(out)) data.frame(program_id = character(), policy_id = character(), stringsAsFactors = FALSE) else unique(out)
}

# IPS mappings -> program_sector_node rows (basis ips_mapping). The IPS rows are analyst judgements
# (record_status pilot_unreviewed); they are labelled as such and never counted as observed use.
ia_ips_sector_rows <- function(prog_ips, ips_records, country = IA_COUNTRY_DEFAULTS) {
  if (!nrow(prog_ips)) return(ia_normalize_xw(NULL, "program_sector_node"))
  idx <- setNames(seq_along(ips_records), vapply(ips_records, function(r) r[["policy_id"]] %||% NA_character_, ""))
  rows <- list()
  for (k in seq_len(nrow(prog_ips))) {
    i <- idx[prog_ips$policy_id[k]]
    if (is.na(i)) next
    r <- ips_records[[i]]
    for (m in r[["mappings"]] %||% list()) {
      reach <- m$reach %||% NA_character_
      rows[[length(rows) + 1]] <- data.frame(
        program_id = prog_ips$program_id[k], tech = m$tech %||% NA_character_, stage = m$stage %||% NA_character_,
        sector_id = NA_character_, node_id = NA_character_,
        coverage_type = if (identical(reach, "direct")) "explicit_sector" else "indirect_enabling",
        basis = "ips_mapping", reach = reach,
        source_id = country$ips_source_id, source_location = paste0("records.yml ", r[["policy_id"]], " mappings"),
        effective_date = r$implementation_date %||% r$announcement_date %||% NA_character_,
        date_accessed = NA_character_, geography = country$name,
        verification_status = "ai_extracted",
        limitations = paste0("IPS analyst mapping (record_status ", r[["record_status"]] %||% "unknown",
                             ", confidence ", m$confidence %||% "unknown", "); not evidence of use"),
        ips_policy_id = r[["policy_id"]], stringsAsFactors = FALSE)
    }
  }
  if (!length(rows)) return(ia_normalize_xw(NULL, "program_sector_node"))
  ia_normalize_xw(do.call(rbind, rows), "program_sector_node")
}

# Main compile: registries -> data frames; crosswalks normalised; derived sector rows added.
ia_compile <- function(inp) {
  reg <- list(
    institutions = ia_flatten_registry(inp$institutions, "institution_id"),
    authorities = ia_flatten_registry(inp$authorities, "authority_id"),
    programs = ia_flatten_registry(inp$programs, "program_id"),
    committees = ia_flatten_registry(inp$committees, "committee_id"),
    legislation = ia_flatten_registry(inp$legislation, "legislation_id"),
    provisions = ia_flatten_registry(inp$provisions, "provision_id"),
    accounts = ia_flatten_registry(inp$accounts, "account_id"),
    arrangements = ia_flatten_registry(inp$arrangements, "arrangement_id")
  )
  ensure <- function(df, cols) { for (c in cols) if (!c %in% names(df)) df[[c]] <- rep(NA_character_, nrow(df)); df }
  reg$programs <- ensure(reg$programs, c("program_id", "ips_policy_ids", "program_origin", "fedspend_map_ids",
                                         "tax_expenditure_provisions", "implementation_status", "financial_forms",
                                         "geographic_scope", "jurisdiction_level", "name"))
  reg$institutions <- ensure(reg$institutions, c("institution_id", "name", "acronym", "parent_id", "functional_group",
                                                 "international_functions", "operational_status", "institution_type"))
  reg$authorities <- ensure(reg$authorities, c("authority_id", "title", "permitted_instruments", "legal_status",
                                               "usc_citation", "authority_type", "geographic_scope"))
  reg$committees <- ensure(reg$committees, c("committee_id", "congress", "chamber", "name", "parent_id", "committee_kind"))
  reg$accounts <- ensure(reg$accounts, c("account_id", "title", "institution_id", "house_subcommittee_id",
                                         "senate_subcommittee_id", "funding_type"))
  reg$legislation <- ensure(reg$legislation, c("legislation_id", "legislative_status", "public_law", "category"))
  reg$provisions <- ensure(reg$provisions, c("provision_id", "legislation_id", "effect", "sectors_affected",
                                             "institutions_affected", "instruments"))
  reg$arrangements <- ensure(reg$arrangements, c("arrangement_id", "international_functions", "us_institution_ids", "institution_ids"))
  # country-neutral columns: one citation field; one institution list on arrangements
  coalesce <- function(...) { v <- list(...); out <- v[[1]]; for (x in v[-1]) out <- ifelse(is.na(out), x, out); out }
  reg$authorities <- ensure(reg$authorities, c("citation", "citation_other"))
  reg$authorities$citation <- coalesce(reg$authorities$usc_citation, reg$authorities$citation, reg$authorities$citation_other)
  reg$arrangements$institution_ids <- coalesce(reg$arrangements$institution_ids, reg$arrangements$us_institution_ids)
  country <- ia_country(inp$vocab)

  xw <- lapply(names(IA_XW_COLS), function(n) ia_normalize_xw(inp$xw[[n]], n))
  names(xw) <- names(IA_XW_COLS)

  prog_ips <- ia_program_ips_ids(reg$programs)
  ips_rows <- ia_ips_sector_rows(prog_ips, inp$ips_records, country)
  manual_sector <- xw$program_sector_node
  manual_sector$basis[manual_sector$basis %in% "stated_targeting"] <- "explicit_targeting"   # v0.1 name
  manual_sector$ips_policy_id <- rep(NA_character_, nrow(manual_sector))
  # v0.2: coverage = independently sourced rows only; IPS analyst mappings (from records.yml or copied into the
  # crosswalk with basis ips_mapping) are kept apart for comparison and never counted as coverage.
  is_ips <- manual_sector$basis %in% "ips_mapping"
  sector_all <- manual_sector[!is_ips, unique(c(names(ips_rows), "conditions", "valid_from", "valid_to")), drop = FALSE]
  ips_cmp <- rbind(ips_rows, manual_sector[is_ips, names(ips_rows), drop = FALSE])

  list(registries = reg, xw = xw, prog_ips = prog_ips, program_sector_all = sector_all, ips_sector_rows = ips_cmp,
       sectors = inp$sectors, technologies = inp$technologies, instruments = inp$instruments, vocab = inp$vocab,
       sources = inp$sources, country = country)
}

# Explode a sector-node table to one row per (program, sector) using explicit sector_id or the tech x stage map.
ia_explode_sectors <- function(sector_rows, sectors) {
  if (!nrow(sector_rows)) return(cbind(sector_rows, sector = character()))
  out <- lapply(seq_len(nrow(sector_rows)), function(i) {
    s <- if (!is.na(sector_rows$sector_id[i])) strsplit(sector_rows$sector_id[i], ";", fixed = TRUE)[[1]] else
      ia_cell_sectors(sector_rows$tech[i], sector_rows$stage[i], sectors)
    s <- trimws(s[nzchar(trimws(s))])
    if (!length(s)) s <- NA_character_
    cbind(sector_rows[rep(i, length(s)), , drop = FALSE], sector = s, stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}

# aggregate() that returns an empty data frame instead of failing when no complete rows remain.
ia_agg <- function(x, ...) {
  tryCatch(stats::aggregate(x, ...), error = function(e) {
    if (grepl("no rows to aggregate", conditionMessage(e))) data.frame() else stop(e)
  })
}
