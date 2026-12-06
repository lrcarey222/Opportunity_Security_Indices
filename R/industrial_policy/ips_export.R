# Industrial Policy Strength: the prototype bundle (dashboard/public/data/policy-strength/policy-strength.json).
# Pure: returns a list for jsonlite::write_json(auto_unbox = TRUE). Array fields are wrapped in I() so a
# one-item vector stays an array (jsonlite auto_unbox collapses length-one vectors).

ips_arr <- function(x) I(as.character(if (is.null(x)) character(0) else x))

ips_df_records <- function(df) {
  if (is.null(df) || !nrow(df)) return(I(list()))
  I(lapply(seq_len(nrow(df)), function(i) as.list(df[i, , drop = FALSE])))
}

ips_sub_json <- function(x) list(
  id = x$id, label = x$label, pillar = x$pillar, max = x$max, status = x$status, score = x$score,
  observed_max = x$observed_max, confidence = x$confidence, evidence = ips_arr(x$evidence), reasoning = x$reasoning,
  missing_fields = ips_arr(x$missing_fields), source = ips_arr(x$source),
  detail = if (is.data.frame(x$detail)) ips_df_records(x$detail) else NULL)

ips_policy_json <- function(s) list(
  policy_id = s$policy_id, tech = s$tech, stage = s$stage, instrument_archetype = s$instrument_archetype,
  subscores = I(lapply(unname(s$subscores), ips_sub_json)), pillars = ips_df_records(s$pillars),
  pre_cap_score = s$pre_cap_score, raw_score_lower = s$raw_score_lower, raw_score_upper = s$raw_score_upper,
  caps_triggered = ips_df_records(s$caps_triggered), final_score = s$final_score, final_lower = s$final_lower,
  final_upper = s$final_upper, completeness = s$completeness, confidence = s$confidence, display_status = s$display_status,
  headline_missing = ips_arr(s$headline_missing), explanation = s$explanation)

ips_record_json <- function(r) list(
  policy_id = r$policy_id, package_id = r$package_id, country = r$country, policy_name = r$policy_name,
  source_database = r$source_database, source_ids = ips_arr(r$source_ids), nipo_ids = ips_arr(r$nipo_ids), pams_ids = ips_arr(r$pams_ids), eu_nipo_ids = ips_arr(r$eu_nipo_ids), eu_pams_ids = ips_arr(r$eu_pams_ids), source_url = r$source_url,
  announcement_date = r$announcement_date, implementation_date = r$implementation_date, status = r$status,
  instrument_type_raw = r$instrument_type_raw, instrument_archetype = r$instrument_archetype,
  stated_objectives = ips_arr(r$stated_objectives), mappings = ips_df_records(r$mappings),
  financial_value_usd = r$financial_value_usd, operational = r$operational,
  evidence = lapply(r$evidence, function(e) if (is.list(e)) lapply(e, function(v) if (length(v) > 1) I(v) else v) else e),
  spillovers = ips_df_records(r$spillovers), analyst_notes = r$analyst_notes, record_status = r$record_status)

ips_cell_json <- function(cell) list(
  country = cell$cell$country, tech = cell$cell$tech, stage = cell$cell$stage, maturity = cell$cell$maturity,
  maturity_confidence = cell$cell$maturity_confidence, competitive_position = cell$cell$competitive_position,
  demand_base = cell$cell$demand_base,
  objectives = ips_arr(cell$cell$objectives), status = cell$status,
  need = ips_df_records(cell$need), coverage = ips_df_records(cell$coverage), contributions = ips_df_records(cell$contributions),
  strongest = ips_df_records(cell$strongest), flags = ips_df_records(cell$flags), spillovers_in = ips_df_records(cell$spillovers_in),
  summary = c(cell$summary[setdiff(names(cell$summary), "pillars")], list(pillars = ips_df_records(cell$summary$pillars))),
  intensity = ips_df_records(cell$intensity),
  gap = as.list(cell$gap[1, ]), policy_scores = I(lapply(unname(cell$policy_scores), ips_policy_json)),
  effectiveness = ips_df_records(cell$effectiveness))

IPS_DEFAULT_NOTICE <- paste("US pilot, unreviewed. Records assembled from the repo's evidence, GTA NIPO and statute; need profiles and maturity",
                            "calls accepted by NEIS, policy scores not yet reviewed by experts and not authoritative.",
                            "Every score decomposes into sub-scores, matrix judgements and evidence shown here.")

# `set_info`: list(set, country, label) naming the country set the bundle holds (since 0.8.0 the lab shows several).
ips_dashboard_bundle <- function(onto, records, cells, fingerprint, review_queue, notice = IPS_DEFAULT_NOTICE, set_info = NULL) {
  m <- onto$methodology
  list(
    schema = "osi-policy-strength", schema_version = 1L,
    methodology_version = m$methodology_version, config_fingerprint = fingerprint,
    set = set_info,
    notice = notice,
    methodology = list(pillars = m$pillars, subscores = m$subscores, caps = m$caps, aggregation = m$aggregation,
                       policy_gap = m$policy_gap, competitiveness_gap = m$competitiveness_gap, support_intensity = m$support_intensity, materiality = m$materiality, scales = m$scales,
                       completeness_for_headline = m$completeness_for_headline, completeness_for_complete = m$completeness_for_complete,
                       required_for_headline = ips_arr(unlist(m$required_for_headline))),
    ontology = list(families = ips_df_records(onto$families), constraints = ips_df_records(onto$constraints),
                    subconstraints = ips_df_records(onto$subconstraints), instruments = ips_df_records(onto$instruments),
                    maturity = ips_df_records(onto$maturity), positions = ips_df_records(onto$positions), sequencing = ips_df_records(onto$sequencing),
                    stages = ips_arr(SUPPLY_CHAIN_STAGES)),
    matrices = list(constraint = ips_df_records(onto$fit_constraint), maturity = ips_df_records(onto$fit_maturity),
                    stage = ips_df_records(onto$fit_stage), position = ips_df_records(onto$fit_position)),
    need_profiles = ips_df_records(onto$need_profiles),
    records = I(lapply(unname(records), ips_record_json)),
    cells = I(lapply(unname(cells), ips_cell_json)),
    review_queue = ips_df_records(review_queue)
  )
}
