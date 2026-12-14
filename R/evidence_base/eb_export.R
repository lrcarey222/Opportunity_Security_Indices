# NEIS Industrial Policy Evidence Base: exports. Pure functions.
#
# Portfolio Allocation Model export (docs/evidence_base/PAM_EXPORT_SPECIFICATION.md):
#   * model_ready parameters: human_approval_status == approved AND calibration_status != data_gap AND every source
#     estimate at verification status >= vocab$model_min_status. Only these carry numbers.
#   * blocked parameters: anything else with a value. Exported as a flag with the reason and source ids, WITHOUT the
#     number, so an unreviewed value cannot leak into a model run.
#   * data gaps: calibration_status == data_gap. Exported as a flag.

EB_PAM_SCHEMA <- "neis-evidence-base-pam/0.1.0"

eb_param_export_status <- function(pr, t, v) {
  if (is.null(pr) || !nrow(pr)) return(character(0))
  e <- t$effect_estimates
  vapply(seq_len(nrow(pr)), function(i) {
    if (identical(pr$calibration_status[i], "data_gap")) return("data_gap")
    if (!identical(pr$human_approval_status[i], "approved")) return("blocked_pending_review")
    if (identical(pr$calibration_status[i], "illustrative")) return("blocked_illustrative")
    src <- eb_split(pr$source_estimate_ids[i])
    if (identical(pr$calibration_status[i], "observed_estimate")) {
      st <- e$verification_status[match(src, e$estimate_id)]
      if (!length(src) || any(is.na(st)) ||
          any(eb_status_rank(st, v) < eb_status_rank(v$model_min_status, v))) return("blocked_unverified_sources")
    }
    "model_ready"
  }, character(1))
}

eb_pam_export <- function(pr, t, v) {
  if (is.null(pr) || !nrow(pr)) {
    return(list(schema = EB_PAM_SCHEMA, model_ready = list(), blocked = list(), data_gaps = list(),
                parameters_table = data.frame()))
  }
  status <- eb_param_export_status(pr, t, v)
  num <- function(x) suppressWarnings(as.numeric(x))
  ready <- which(status == "model_ready")
  model_ready <- lapply(ready, function(i) list(
    parameter_id = pr$parameter_id[i], mechanism = pr$mechanism[i], central_estimate = num(pr$central_estimate[i]),
    lower_bound = num(pr$lower_bound[i]), upper_bound = num(pr$upper_bound[i]), model_units = pr$model_units[i],
    original_units = pr$original_units[i], calibration_status = pr$calibration_status[i],
    source_estimate_ids = I(eb_split(pr$source_estimate_ids[i])), context = pr$context[i],
    transferability_limitations = pr$transferability_limitations[i],
    permitted_applications = pr$permitted_applications[i], approved_by = pr$approved_by[i]))
  blocked <- lapply(which(grepl("^blocked", status)), function(i) list(
    parameter_id = pr$parameter_id[i], mechanism = pr$mechanism[i], export_status = status[i],
    calibration_status = pr$calibration_status[i], source_estimate_ids = I(eb_split(pr$source_estimate_ids[i])),
    model_units = pr$model_units[i], reason = "Value withheld: not approved for model calibration by a named reviewer."))
  gaps <- lapply(which(status == "data_gap"), function(i) list(
    parameter_id = pr$parameter_id[i], mechanism = pr$mechanism[i], export_status = "data_gap",
    model_units = pr$model_units[i], note = pr$transferability_limitations[i]))
  tab <- pr[, intersect(c("parameter_id", "mechanism", "calibration_status", "human_approval_status", "model_units",
                          "source_estimate_ids"), names(pr)), drop = FALSE]
  tab$export_status <- status
  list(schema = EB_PAM_SCHEMA, model_ready = model_ready, blocked = blocked, data_gaps = gaps, parameters_table = tab)
}

# Everything the explorer page needs, as plain lists.
eb_explorer_bundle <- function(t, cur, syn, pam, v, issues) {
  df_rows <- function(df) if (is.null(df) || !nrow(df)) list() else unname(split(df, seq_len(nrow(df)))) |>
    lapply(function(r) as.list(r))
  list(
    schema = "neis-evidence-base-explorer/0.1.0",
    schema_version = v$schema_version,
    counts = list(studies = nrow(t$studies), findings = nrow(t$findings), estimates = nrow(t$effect_estimates),
                  errors = sum(issues$severity == "error"), warnings = sum(issues$severity == "warning")),
    vocab = list(instruments = df_rows(v$instruments), families = df_rows(v$families), barriers = df_rows(v$barriers),
                 outcomes = df_rows(v$outcomes), designs = df_rows(v$designs),
                 statuses = I(v$verification_statuses)),
    studies = df_rows(t$studies[, setdiff(names(t$studies), "source_file")]),
    policy_cases = df_rows(t$policy_cases),
    findings = df_rows(t$findings),
    estimates = df_rows(t$effect_estimates),
    quality = df_rows(t$quality_assessments),
    evidence_map = df_rows(syn$evidence_map),
    instrument_outcome = df_rows(syn$instrument_outcome),
    gap_map = df_rows(syn$gap_map),
    claims = df_rows(cur$claim_registry),
    claim_evidence = df_rows(cur$claim_evidence),
    claim_summary = df_rows(syn$claim_summary),
    interactions = df_rows(cur$policy_interactions),
    sequencing = df_rows(cur$sequencing_cases),
    institutional = df_rows(cur$institutional_cases),
    interoperability = df_rows(cur$interoperability_cases),
    parameters = df_rows(pam$parameters_table)
  )
}
