# Industrial Capability Space: compile registry fragments (sources, indicators, events, literature links) (pure).

cs_compile_sources <- function(fragments) {
  rows <- lapply(fragments, function(f) {
    s <- f$source
    data.frame(source_id = cs_chr(s$source_id), name = cs_chr(s$name), publisher = cs_chr(s$publisher),
               url = cs_chr(s$url), access = cs_chr(s$access), licence = cs_chr(s$licence),
               redistribution = cs_chr(s$redistribution), citation = cs_chr(s$citation),
               acquisition_script = cs_chr(s$acquisition_script), coverage = cs_chr(s$coverage),
               workstream = cs_chr(s$workstream), status = cs_chr(s$status), notes = cs_chr(s$notes),
               stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  out$fragment <- names(fragments)
  out
}

cs_compile_indicators <- function(fragments) {
  rows <- list()
  for (nm in names(fragments)) {
    f <- fragments[[nm]]
    for (i in f$indicators) rows[[length(rows) + 1]] <- data.frame(
      indicator_id = cs_chr(i$indicator_id), name = cs_chr(i$name), measures = cs_chr(i$measures),
      does_not_measure = cs_chr(i$does_not_measure), concept_dimension = cs_chr(i$concept_dimension),
      capability_dimensions = cs_collapse(unlist(i$capability_dimensions)), unit = cs_chr(i$unit),
      geo_coverage = cs_chr(i$geo_coverage), time_coverage = cs_chr(i$time_coverage), method = cs_chr(i$method),
      known_biases = cs_chr(i$known_biases), source_id = cs_chr(i$source_id %||% f$source$source_id),
      intl_comparability = cs_chr(i$intl_comparability), evidence_type = cs_chr(i$evidence_type),
      fragment = nm, stringsAsFactors = FALSE)
  }
  do.call(rbind, rows)
}

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

cs_compile_events <- function(events) {
  rows <- lapply(events, function(e) data.frame(
    event_id = cs_chr(e$event_id), name = cs_chr(e$name), geo_ids = cs_collapse(unlist(e$geo_ids)),
    counterpart_geo_ids = cs_collapse(unlist(e$counterpart_geo_ids)), event_type = cs_collapse(unlist(e$event_types)),
    start_date = cs_chr(e$start_date), end_date = cs_chr(e$end_date),
    policy_or_market_change = cs_chr(e$policy_or_market_change),
    affected_industries = cs_collapse(vapply(e$affected_industries %||% list(), function(x) if (is.list(x)) paste(unlist(x), collapse = " ") else as.character(x), character(1))),
    capability_mechanisms = cs_collapse(vapply(e$capability_mechanisms %||% list(), function(x) if (is.list(x)) paste(unlist(x), collapse = ": ") else as.character(x), character(1))),
    n_data_sources = length(e$data_available %||% list()),
    n_existing_studies = length(e$existing_studies %||% list()),
    confounders = cs_collapse(unlist(e$confounders)),
    suitability = cs_chr(e$suitability), suitability_reason = cs_chr(e$suitability_reason),
    stringsAsFactors = FALSE))
  do.call(rbind, rows)
}

# Curated facts / history CSVs -> schema observations. `df` columns: indicator_id, geo_id, period, value,
# unit, status, evidence_type, source_citation, source_url, source_location, note (+ optional counterpart_geo_id, entity).
cs_curated_to_observations <- function(df, source_id, vintage) {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  if (!"counterpart_geo_id" %in% names(df)) df$counterpart_geo_id <- NA_character_
  ent <- if ("entity" %in% names(df)) df$entity else NA_character_
  geo_level <- ifelse(grepl("^[A-Z]{3}$", df$geo_id), "country",
               ifelse(grepl("^USA-ST-", df$geo_id), "state", ifelse(grepl("^USA-CO-", df$geo_id), "county",
               ifelse(df$geo_id %in% c("WLD", "World"), "world", "region_custom"))))
  status <- if ("status" %in% names(df)) df$status else NA_character_
  status[is.na(status) | !nzchar(status)] <- NA_character_
  status <- ifelse(status %in% c("observed", "reported_value"), "reported", status)
  # Curated files that carry a row key (fact_id) get it as the observation id, so several entities (plants,
  # firms) for one indicator x geo x period do not collide on the hashed key.
  obs_id <- if ("fact_id" %in% names(df)) paste0(source_id, ":", df$fact_id) else NA_character_
  cs_make_observations(data.frame(
    observation_id = obs_id,
    indicator_id = df$indicator_id, geo_id = df$geo_id, geo_level = geo_level, period = as.character(df$period),
    value = df$value, unit = df$unit, status = status, counterpart_geo_id = df$counterpart_geo_id,
    evidence_type = ifelse(is.na(df$evidence_type) | !nzchar(df$evidence_type), "curated_fact", df$evidence_type),
    source_series_id = ent,
    quality_note = paste0(df$source_citation, " | ", df$source_location, ifelse(is.na(df$note) | !nzchar(df$note), "", paste0(" | ", df$note))),
    stringsAsFactors = FALSE),
    defaults = list(classification_system = "NONE", period_type = "annual", price_basis = "not_applicable",
                    source_id = source_id, vintage = vintage, extraction_date = vintage, quality_flag = "caution"))
}
