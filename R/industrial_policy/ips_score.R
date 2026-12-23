# Industrial Policy Strength: the 100-point score of one policy in one cell
# (docs/industrial-policy-strength-methodology.md, sections 4-7).
#
#   ips_score_policy(rec, ctx, onto)
#
# rec  a normalised record (ips_normalize_record)
# ctx  the cell: list(country, tech, stage, maturity, maturity_confidence, objectives, need), where `need` is
#      ips_need_vector() output (NULL when the cell has no need profile)
# onto the ontology (scripts/utils/industrial_policy_io.R ips_read_config)
#
# Deterministic and pure. Every number comes from onto$methodology or the matrices. A sub-score whose
# evidence is missing is UNKNOWN (score NA, observed_max 0), never 0; durability_exit and implementation can
# be PARTIAL (one half observed). A sub-score that does not apply to the instrument (conditionality of a
# tariff) is NOT_APPLICABLE and leaves the denominator.

# ---- Helpers ------------------------------------------------------------------------------------------------

ips_band <- function(x, bands) {
  for (b in bands) if (x >= as.numeric(b$min)) return(as.numeric(b$fraction))
  0
}

ips_scale_value <- function(scale, value, what) {
  v <- scale[[as.character(value)]]
  if (is.null(v)) stop("no scale value for ", what, " = '", value, "' (config/industrial_policy/methodology.yml scales)", call. = FALSE)
  as.numeric(v)
}

# A sub-score. `score` is observed points (NA when unknown); `observed_max` the part of `max` assessed.
ips_sub <- function(id, onto, status, score = NA_real_, observed_max = 0, confidence = "insufficient",
                    evidence = character(0), reasoning = "", missing = character(0), source = character(0),
                    detail = NULL, flags = list()) {
  def <- onto$methodology$subscores[[id]]
  mx <- as.numeric(def$max)
  if (status == "observed") observed_max <- mx
  if (status %in% c("unknown", "not_applicable")) { observed_max <- 0; score <- NA_real_ }
  if (status %in% c("unknown")) confidence <- "insufficient"
  list(id = id, label = def$label, pillar = def$pillar, max = mx, status = status,
       score = if (is.na(score)) NA_real_ else round(score, 4), observed_max = observed_max,
       confidence = confidence, evidence = as.character(evidence[!is.na(evidence)]), reasoning = reasoning,
       missing_fields = as.character(missing), source = unique(as.character(source[!is.na(source)])),
       detail = detail, flags = flags)
}

ips_ev_text <- function(e) if (is.null(e) || is.na(e$evidence)) character(0) else e$evidence

# A one-evidence categorical sub-score (additionality, bundle, monitoring, conditionality).
ips_rule_categorical <- function(id, field, scale_name, rec, onto) {
  e <- ips_evidence(rec, field)
  mx <- as.numeric(onto$methodology$subscores[[id]]$max)
  if (is.null(e)) return(ips_sub(id, onto, "unknown", missing = field, reasoning = paste0(field, " not known.")))
  f <- ips_scale_value(onto$methodology$scales[[scale_name]], e$value, field)
  ips_sub(id, onto, "observed", score = mx * f, confidence = e$confidence, evidence = ips_ev_text(e), source = e$source,
          reasoning = sprintf("%s = %s -> %.0f%% of %g.", field, e$value, 100 * f, mx))
}

# ---- Fit --------------------------------------------------------------------------------------------------------

ips_rule_objective <- function(rec, ctx, onto) {
  sc <- onto$methodology$scales
  mx <- as.numeric(onto$methodology$subscores$objective$max)
  e <- ips_evidence(rec, "objective_statement")
  if (is.null(e)) return(ips_sub("objective", onto, "unknown", missing = "objective_statement",
                                 reasoning = "Whether the policy states an objective is not known."))
  f <- ips_scale_value(sc$objective_statement, e$value, "objective_statement")
  conf <- e$confidence
  why <- sprintf("Objective %s (%.0f%%).", e$value, 100 * f)
  cell_obj <- as.character(ctx$objectives)
  if (e$value != "none") {
    if (length(cell_obj) && length(rec$stated_objectives)) {
      hit <- intersect(rec$stated_objectives, cell_obj)
      if (length(hit) == 0) {
        f <- f * as.numeric(sc$objective_mismatch_factor)
        why <- paste0(why, sprintf(" Its objectives (%s) are not among this cell's (%s): x%.2f.",
                                   paste(rec$stated_objectives, collapse = ", "), paste(cell_obj, collapse = ", "), sc$objective_mismatch_factor))
      } else {
        why <- paste0(why, " Matches the cell's objective(s): ", paste(hit, collapse = ", "), ".")
      }
    } else {
      conf <- ips_min_confidence(conf, "medium")
      why <- paste0(why, " The match with the cell's objectives cannot be checked (one side unstated).")
    }
  }
  ips_sub("objective", onto, "observed", score = mx * f, confidence = conf, evidence = ips_ev_text(e), source = e$source,
          reasoning = why, flags = list(objective_none = identical(e$value, "none")))
}

# Binding-constraint fit = max over the cell's needed constraints c of
#   (need weight of c / the largest need weight) x (fit of the instrument to c / 3),
# counting only constraints the policy targets (all rated constraints of the archetype if the record does not
# say, at lower confidence). A perfect tool for a secondary constraint scores in proportion to that
# constraint's weight relative to the binding one.
ips_rule_binding <- function(rec, ctx, onto) {
  mx <- as.numeric(onto$methodology$subscores$binding_constraint$max)
  need <- ctx$need
  a <- rec$instrument_archetype
  if (is.null(need) || nrow(need) == 0) return(ips_sub("binding_constraint", onto, "unknown",
    missing = "need_profile", reasoning = sprintf("No need profile for %s | %s.", ctx$tech, ctx$stage)))
  if (is.na(a)) return(ips_sub("binding_constraint", onto, "unknown", missing = "instrument_archetype",
                               reasoning = "Instrument archetype not known."))
  tc <- ips_evidence(rec, "targeted_constraints")
  targets <- if (is.null(tc)) NULL else as.character(unlist(tc$value))
  inferred <- is.null(targets)
  wmax <- max(need$weight)
  rows <- lapply(seq_len(nrow(need)), function(i) {
    c_id <- need$constraint_id[i]
    fi <- ips_fit_constraint(onto, a, c_id)
    targeted <- inferred || c_id %in% targets
    f <- if (!targeted) 0 else fi$fit
    data.frame(constraint_id = c_id, weight = need$weight[i], relative = need$weight[i] / wmax, gateway = need$gateway[i],
               targeted = targeted, fit = f, fit_status = if (!targeted) "not_targeted" else fi$status,
               fit_confidence = fi$confidence, need_confidence = need$confidence[i],
               value = need$weight[i] / wmax * f / 3, stringsAsFactors = FALSE)
  })
  d <- do.call(rbind, rows)
  # The policy's own targets among the needed constraints, and whether the matrix rates any of them. If it
  # targets needed constraints but every one is an open judgement, the fit is unknown, not 0.
  targeted_needed <- d$targeted
  if (all(is.na(d$value)) || (any(targeted_needed) && all(is.na(d$value[targeted_needed])))) {
    open_ids <- d$constraint_id[is.na(d$value)]
    return(ips_sub("binding_constraint", onto, "unknown", detail = d,
      missing = paste0("fit_instrument_constraint[", a, ", ", open_ids, "]"),
      reasoning = sprintf("The policy targets %s, but the matrix has no judgement for %s on %s.",
                          paste(d$constraint_id[targeted_needed], collapse = ", "), a, paste(open_ids, collapse = ", "))))
  }
  best <- which.max(replace(d$value, is.na(d$value), -1))
  frac <- d$value[best]
  top <- d$constraint_id[1]
  conf <- ips_min_confidence(if (inferred) "medium" else tc$confidence, d$fit_confidence[best], d$need_confidence[best])
  if (inferred) conf <- ips_lower_confidence(conf)
  open <- d$constraint_id[is.na(d$value)]
  why <- if (frac == 0) {
    sprintf("The instrument does not address any constraint this cell needs (binding constraint: %s).", top)
  } else {
    sprintf("Best match: %s (need weight %.2f, %.0f%% of the binding constraint %s) with fit %g/3 -> %.0f%%.",
            d$constraint_id[best], d$weight[best], 100 * d$relative[best], top, d$fit[best], 100 * frac)
  }
  if (inferred) why <- paste0(why, " Targets not stated: inferred from the archetype.")
  if (length(open)) why <- paste0(why, " Open matrix judgements: ", paste(open, collapse = ", "), ".")
  ips_sub("binding_constraint", onto, "observed", score = mx * frac, confidence = conf,
          evidence = ips_ev_text(tc), source = if (is.null(tc)) "instrument archetype" else tc$source, reasoning = why,
          missing = if (inferred) "targeted_constraints" else character(0), detail = d,
          flags = list(no_constraint = frac == 0, inferred_targets = inferred))
}

# Two axes since 0.6.0: technology maturity (fit_instrument_maturity) and competitive position against the global
# frontier (fit_instrument_position). The instrument's maturity_basis picks one or averages both; without a position
# for the cell (not set, or a Deployment cell) every instrument is judged on technology maturity.
ips_rule_maturity <- function(rec, ctx, onto) {
  mx <- as.numeric(onto$methodology$subscores$maturity$max)
  a <- rec$instrument_archetype
  mat <- ctx$maturity
  if (is.na(a)) return(ips_sub("maturity", onto, "unknown", missing = "instrument_archetype", reasoning = "Instrument archetype not known."))
  basis <- ips_maturity_basis(onto, a)
  pos <- ips_cell_position(ctx, onto)
  tech <- if (is.null(mat) || is.na(mat)) NULL else ips_fit_maturity(onto, a, mat)
  posf <- if (basis != "technology" && !is.na(pos)) ips_fit_position(onto, a, pos) else NULL
  use_pos <- !is.null(posf) && !is.na(posf$fit)
  use_tech <- !is.null(tech) && !is.na(tech$fit) && (basis != "position" || !use_pos)
  if (!use_pos && !use_tech) {
    if (is.null(tech)) return(ips_sub("maturity", onto, "unknown", missing = "context.maturity",
      reasoning = "The industrial maturity of this capability in this country is not set."))
    return(ips_sub("maturity", onto, "unknown", missing = sprintf("fit_instrument_maturity[%s, %s]", a, mat),
      reasoning = sprintf("Open matrix judgement for %s at %s.", a, mat)))
  }
  fits <- c(if (use_tech) tech$fit, if (use_pos) posf$fit)
  f <- mean(fits)
  parts <- c(if (use_tech) sprintf("technology maturity '%s' fit %g/3", mat, tech$fit),
             if (use_pos) sprintf("competitive position '%s' fit %g/3", pos, posf$fit))
  note <- if (basis != "technology" && !use_pos) {
    if (ctx$stage %in% unlist(onto$methodology$competitive_position$not_applicable_stages)) " (position not applied at this stage)"
    else " (position not set; technology maturity used)"
  } else ""
  conf <- ips_min_confidence(ctx$maturity_confidence, if (use_tech) tech$confidence, if (use_pos) posf$confidence,
                             if (use_pos && identical(ctx$position_source, "derived")) "medium")
  wrong <- f <= as.numeric(onto$methodology$clearly_wrong_fit)
  # Since 0.10.0 (revision.maturity_mode = diagnosis) maturity and position act through the diagnosis of the need
  # vector; the instrument x maturity / position judgement is reported with a mismatch flag but not scored or capped.
  if (identical(onto$methodology$revision$maturity_mode, "diagnosis")) {
    return(ips_sub("maturity", onto, "not_applicable", confidence = conf,
                   source = c(if (use_tech) "fit_instrument_maturity", if (use_pos) "fit_instrument_position"),
                   reasoning = sprintf("Reported, not scored (0.10.0: maturity and position inform the diagnosis). %s (basis %s): %s%s -> %.2f/3%s. %s",
                                       a, basis, paste(parts, collapse = "; "), note, f, if (wrong) " (theoretical mismatch)" else "",
                                       if (use_pos) posf$rationale else tech$rationale),
                   detail = list(basis = basis, technology_fit = if (use_tech) tech$fit else NA_real_,
                                 position = if (use_pos) pos else NA_character_, position_fit = if (use_pos) posf$fit else NA_real_,
                                 theoretical_fit = f),
                   flags = list(clearly_wrong = FALSE, theoretical_mismatch = wrong)))
  }
  ips_sub("maturity", onto, "observed", score = mx * f / 3, confidence = conf,
          source = c(if (use_tech) "fit_instrument_maturity", if (use_pos) "fit_instrument_position"),
          reasoning = sprintf("%s (basis %s): %s%s -> %.2f/3. %s", a, basis, paste(parts, collapse = "; "), note, f,
                              if (use_pos) posf$rationale else tech$rationale),
          detail = list(basis = basis, technology_fit = if (use_tech) tech$fit else NA_real_,
                        position = if (use_pos) pos else NA_character_, position_fit = if (use_pos) posf$fit else NA_real_),
          flags = list(clearly_wrong = wrong))
}

# Additionality from the record; when absent, for position- or both-basis instruments in a cell with a position,
# the default for that position (methodology competitive_position$additionality_default), at low confidence.
ips_rule_additionality <- function(rec, ctx, onto) {
  if (!is.null(ips_evidence(rec, "additionality"))) return(ips_rule_categorical("additionality", "additionality", "additionality", rec, onto))
  pos <- ips_cell_position(ctx, onto)
  dflt <- onto$methodology$competitive_position$additionality_default
  if (is.na(rec$instrument_archetype) || ips_maturity_basis(onto, rec$instrument_archetype) == "technology" || is.na(pos) || is.null(dflt[[pos]])) {
    return(ips_rule_categorical("additionality", "additionality", "additionality", rec, onto))
  }
  v <- dflt[[pos]]
  mx <- as.numeric(onto$methodology$subscores$additionality$max)
  f <- ips_scale_value(onto$methodology$scales$additionality, v, "additionality")
  ips_sub("additionality", onto, "observed", score = mx * f, confidence = "low", source = "competitive position default",
          reasoning = sprintf("No additionality evidence; default for a %s industry = %s -> %.0f%% of %g.", pos, v, 100 * f, mx),
          flags = list(position_default = TRUE))
}

ips_rule_stage <- function(rec, ctx, onto) {
  m <- onto$methodology
  mx <- as.numeric(m$subscores$supply_chain$max)
  a <- rec$instrument_archetype
  mp <- rec$mappings[rec$mappings$tech == ctx$tech & rec$mappings$stage == ctx$stage, , drop = FALSE]
  if (nrow(mp) == 0) {
    reached <- if (nrow(rec$mappings)) paste(paste(rec$mappings$tech, rec$mappings$stage, sep = " | "), collapse = "; ") else "none"
    return(ips_sub("supply_chain", onto, "observed", score = 0, confidence = "high", source = "record mappings",
      reasoning = sprintf("The policy does not reach %s | %s (it reaches: %s).", ctx$tech, ctx$stage, reached),
      flags = list(clearly_wrong = TRUE, reach = "none")))
  }
  if (is.na(a)) return(ips_sub("supply_chain", onto, "unknown", missing = "instrument_archetype", reasoning = "Instrument archetype not known."))
  fi <- ips_fit_stage(onto, a, ctx$stage)
  if (is.na(fi$fit)) return(ips_sub("supply_chain", onto, "unknown", missing = sprintf("fit_instrument_stage[%s, %s]", a, ctx$stage),
    reasoning = "Open matrix judgement."))
  reach <- mp$reach[1]
  factor <- if (reach == "indirect") as.numeric(m$indirect_reach_factor) else 1
  wrong <- fi$fit <= as.numeric(m$clearly_wrong_fit)
  why <- sprintf("%s at %s: fit %g/3. Reach %s%s. %s", a, ctx$stage, fi$fit, reach,
                 if (reach == "indirect") sprintf(" (x%.2f%s)", factor, if (!is.na(mp$note[1])) paste0(": ", mp$note[1]) else "") else "",
                 fi$rationale)
  ips_sub("supply_chain", onto, "observed", score = mx * fi$fit / 3 * factor,
          confidence = ips_min_confidence(mp$confidence[1], fi$confidence), source = c("record mappings", "fit_instrument_stage"),
          reasoning = why, flags = list(clearly_wrong = wrong, reach = reach))
}

# ---- Force ------------------------------------------------------------------------------------------------------

ips_rule_materiality <- function(rec, ctx, onto) {
  mm <- onto$methodology$materiality
  mx <- as.numeric(onto$methodology$subscores$materiality$max)
  for (basis in unlist(mm$order)) {
    e <- ips_evidence(rec, paste0("materiality_", basis))
    if (is.null(e)) next
    if (basis == "stringency_band") {
      f <- ips_scale_value(onto$methodology$scales$stringency_band, e$value, "materiality_stringency_band")
      why <- sprintf("%s: %s -> %.0f%%.", mm$stringency_band$label, e$value, 100 * f)
    } else {
      x <- as.numeric(e$value)
      f <- ips_band(x, mm[[basis]]$bands)
      why <- sprintf("%s = %.3g -> %.0f%%.", mm[[basis]]$label, x, 100 * f)
    }
    return(ips_sub("materiality", onto, "observed", score = mx * f, confidence = e$confidence, evidence = ips_ev_text(e),
                   source = e$source, reasoning = why, detail = data.frame(basis = basis, value = as.character(e$value))))
  }
  ips_sub("materiality", onto, "unknown", missing = paste0("materiality_", unlist(mm$order)),
          reasoning = "No measure of size or stringency relative to the gap, the price or the market.")
}

ips_rule_coverage <- function(rec, ctx, onto) {
  mx <- as.numeric(onto$methodology$subscores$coverage$max)
  e <- ips_evidence(rec, "market_share_covered")
  if (!is.null(e)) {
    x <- as.numeric(e$value); f <- ips_band(x, onto$methodology$coverage$bands)
    return(ips_sub("coverage", onto, "observed", score = mx * f, confidence = e$confidence, evidence = ips_ev_text(e),
                   source = e$source, reasoning = sprintf("Covers %.0f%% of the target market -> %.0f%%.", 100 * x, 100 * f)))
  }
  e <- ips_evidence(rec, "coverage_band")
  if (!is.null(e)) {
    f <- ips_scale_value(onto$methodology$scales$coverage_band, e$value, "coverage_band")
    return(ips_sub("coverage", onto, "observed", score = mx * f, confidence = e$confidence, evidence = ips_ev_text(e),
                   source = e$source, reasoning = sprintf("Coverage %s -> %.0f%%.", e$value, 100 * f)))
  }
  ips_sub("coverage", onto, "unknown", missing = c("market_share_covered", "coverage_band"), reasoning = "Reach not known.")
}

ips_rule_certainty <- function(rec, ctx, onto) {
  sc <- onto$methodology$scales
  mx <- as.numeric(onto$methodology$subscores$certainty$max)
  lf <- ips_evidence(rec, "legal_form")
  if (is.null(lf)) return(ips_sub("certainty", onto, "unknown", missing = "legal_form", reasoning = "Legal basis not known."))
  base <- ips_scale_value(sc$legal_form, lf$value, "legal_form")
  du <- ips_evidence(rec, "duration_years")
  rv <- ips_evidence(rec, "reversal_risk")
  factor <- 1; miss <- character(0); conf <- lf$confidence
  why <- sprintf("Legal form %s (%.0f%%)", lf$value, 100 * base)
  if (!is.null(du)) {
    factor <- ips_band(as.numeric(du$value), lapply(sc$duration_years, function(b) list(min = b$min, fraction = b$factor)))
    why <- paste0(why, sprintf(", %g years (x%.2f)", as.numeric(du$value), factor))
    conf <- ips_min_confidence(conf, du$confidence)
  } else {
    miss <- c(miss, "duration_years"); conf <- ips_lower_confidence(conf)
    why <- paste0(why, ", duration not known (legal form only)")
  }
  pen <- 0
  if (!isTRUE(onto$methodology$revision$certainty_includes_reversal %||% TRUE)) rv <- NULL  # 0.10.0: political durability
  if (!is.null(rv)) {
    pen <- ips_scale_value(sc$reversal_risk_penalty, rv$value, "reversal_risk")
    why <- paste0(why, sprintf(", reversal risk %s (-%.0f%%)", rv$value, 100 * pen))
    conf <- ips_min_confidence(conf, rv$confidence)
  } else if (isTRUE(onto$methodology$revision$certainty_includes_reversal %||% TRUE)) {
    miss <- c(miss, "reversal_risk")
  }
  f <- max(0, base * factor - pen)
  ips_sub("certainty", onto, "observed", score = mx * f, confidence = conf, missing = miss,
          evidence = c(ips_ev_text(lf), ips_ev_text(du), ips_ev_text(rv)), source = c(lf$source, du$source, rv$source),
          reasoning = paste0(why, sprintf(" -> %.0f%%.", 100 * f)))
}

# ---- Delivery ---------------------------------------------------------------------------------------------------

# Two-half sub-scores: each half observed or unknown on its own.
ips_two_halves <- function(id, onto, halves) {
  mx <- as.numeric(onto$methodology$subscores[[id]]$max)
  half <- mx / 2
  seen <- Filter(function(h) !is.null(h$f), halves)
  miss <- unlist(lapply(Filter(function(h) is.null(h$f), halves), `[[`, "field"))
  if (length(seen) == 0) return(ips_sub(id, onto, "unknown", missing = miss,
                                        reasoning = paste(paste(miss, collapse = " and "), "not known.")))
  pts <- sum(vapply(seen, function(h) half * h$f, numeric(1)))
  ips_sub(id, onto, if (length(seen) == length(halves)) "observed" else "partial", score = pts,
          observed_max = half * length(seen), confidence = ips_min_confidence(lapply(seen, `[[`, "confidence")),
          evidence = unlist(lapply(seen, `[[`, "evidence")), source = unlist(lapply(seen, `[[`, "source")), missing = miss,
          reasoning = paste0(paste(vapply(seen, function(h) sprintf("%s = %s (%.0f%%)", h$field, h$value, 100 * h$f), character(1)), collapse = "; "),
                             if (length(miss)) paste0("; not known: ", paste(miss, collapse = ", ")) else "", "."))
}

ips_half <- function(rec, field, scale) {
  e <- ips_evidence(rec, field)
  if (is.null(e)) return(list(field = field, f = NULL))
  list(field = field, value = as.character(e$value), f = scale(e$value), confidence = e$confidence,
       evidence = ips_ev_text(e), source = e$source)
}

ips_rule_implementation <- function(rec, ctx, onto) {
  sc <- onto$methodology$scales
  ips_two_halves("implementation", onto, list(
    ips_half(rec, "owner", function(v) if (identical(as.character(v), "none")) 0 else 1),
    ips_half(rec, "implementation_capacity", function(v) ips_scale_value(sc$implementation_capacity, v, "implementation_capacity"))))
}

ips_rule_durability <- function(rec, ctx, onto) {
  sc <- onto$methodology$scales
  ips_two_halves("durability_exit", onto, list(
    ips_half(rec, "durability", function(v) ips_scale_value(sc$durability, v, "durability")),
    ips_half(rec, "exit_logic", function(v) ips_scale_value(sc$exit_logic, v, "exit_logic"))))
}

# Political durability (since 0.10.0): half stability record, half reversal risk.
ips_rule_political_durability <- function(rec, ctx, onto) {
  sc <- onto$methodology$scales
  ips_two_halves("political_durability", onto, list(
    ips_half(rec, "durability", function(v) ips_scale_value(sc$durability, v, "durability")),
    ips_half(rec, "reversal_risk", function(v) ips_scale_value(sc$reversal_risk_durability, v, "reversal_risk"))))
}

# Evaluation, review and exit (since 0.10.0): half monitoring, half exit logic.
ips_rule_evaluation_exit <- function(rec, ctx, onto) {
  sc <- onto$methodology$scales
  ips_two_halves("evaluation_exit", onto, list(
    ips_half(rec, "monitoring", function(v) ips_scale_value(sc$monitoring, v, "monitoring")),
    ips_half(rec, "exit_logic", function(v) ips_scale_value(sc$exit_logic, v, "exit_logic"))))
}

# Enforcement (since 0.10.0): not applicable where conditionality is not a design feature.
ips_rule_enforcement <- function(rec, ctx, onto) {
  inst <- ips_instrument(onto, rec$instrument_archetype)
  if (!is.null(inst) && !isTRUE(as.logical(inst$conditionality_relevant))) {
    return(ips_sub("enforcement", onto, "not_applicable",
                   reasoning = sprintf("Enforcement of conditions does not apply to %s (instruments.csv conditionality_relevant).", inst$instrument_id)))
  }
  ips_rule_categorical("enforcement", "enforcement", "enforcement", rec, onto)
}

ips_rule_conditionality <- function(rec, ctx, onto) {
  inst <- ips_instrument(onto, rec$instrument_archetype)
  if (!is.null(inst) && !isTRUE(as.logical(inst$conditionality_relevant))) {
    return(ips_sub("conditionality", onto, "not_applicable",
                   reasoning = sprintf("Conditionality is not a design feature of %s (instruments.csv conditionality_relevant).", inst$instrument_id)))
  }
  ips_rule_categorical("conditionality", "conditionality", "conditionality", rec, onto)
}

# ---- The policy score -----------------------------------------------------------------------------------------

ips_score_policy <- function(rec, ctx, onto) {
  m <- onto$methodology
  rules <- list(
    objective = function() ips_rule_objective(rec, ctx, onto),
    binding_constraint = function() ips_rule_binding(rec, ctx, onto),
    maturity = function() ips_rule_maturity(rec, ctx, onto),
    supply_chain = function() ips_rule_stage(rec, ctx, onto),
    materiality = function() ips_rule_materiality(rec, ctx, onto),
    coverage = function() ips_rule_coverage(rec, ctx, onto),
    additionality = function() ips_rule_additionality(rec, ctx, onto),
    certainty = function() ips_rule_certainty(rec, ctx, onto),
    implementation = function() ips_rule_implementation(rec, ctx, onto),
    political_durability = function() ips_rule_political_durability(rec, ctx, onto),
    bundle = function() ips_rule_categorical("bundle", "bundle_design", "bundle_design", rec, onto),
    conditionality = function() ips_rule_conditionality(rec, ctx, onto),
    monitoring = function() ips_rule_categorical("monitoring", "monitoring", "monitoring", rec, onto),
    evaluation_exit = function() ips_rule_evaluation_exit(rec, ctx, onto),
    enforcement = function() ips_rule_enforcement(rec, ctx, onto),
    durability_exit = function() ips_rule_durability(rec, ctx, onto)
  )
  unknown_ids <- setdiff(names(m$subscores), names(rules))
  if (length(unknown_ids)) stop("methodology names sub-scores with no rule: ", paste(unknown_ids, collapse = ", "))
  subs <- lapply(names(m$subscores), function(id) rules[[id]]())
  names(subs) <- names(m$subscores)
  app <- Filter(function(s) s$status != "not_applicable", subs)
  points <- sum(vapply(app, function(s) if (is.na(s$score)) 0 else s$score, numeric(1)))
  obs_max <- sum(vapply(app, `[[`, numeric(1), "observed_max"))
  app_max <- sum(vapply(app, `[[`, numeric(1), "max"))
  observed <- if (obs_max > 0) 100 * points / obs_max else NA_real_
  lower <- 100 * points / app_max
  upper <- 100 * (points + app_max - obs_max) / app_max
  completeness <- obs_max / app_max

  pillars <- do.call(rbind, lapply(names(m$pillars), function(pl) {
    ss <- Filter(function(s) s$pillar == pl, app)
    pts <- sum(vapply(ss, function(s) if (is.na(s$score)) 0 else s$score, numeric(1)))
    om <- sum(vapply(ss, `[[`, numeric(1), "observed_max"))
    data.frame(pillar = pl, label = m$pillars[[pl]]$label, points = pts, max = sum(vapply(ss, `[[`, numeric(1), "max")),
               observed_max = om, observed_fraction = if (om > 0) pts / om else NA_real_, stringsAsFactors = FALSE)
  }))

  caps <- list()
  cap_row <- function(id, reason) data.frame(cap_id = id, label = m$caps[[id]]$label, max_score = as.numeric(m$caps[[id]]$max_score),
                                             reason = reason, stringsAsFactors = FALSE)
  mw <- isTRUE(subs$maturity$flags$clearly_wrong); sw <- isTRUE(subs$supply_chain$flags$clearly_wrong)
  if (mw && sw) caps[[length(caps) + 1]] <- cap_row("both_wrong", "Maturity and stage fit are both clearly wrong.")
  else if (mw) caps[[length(caps) + 1]] <- cap_row("wrong_maturity", subs$maturity$reasoning)
  else if (sw) caps[[length(caps) + 1]] <- cap_row("wrong_stage", subs$supply_chain$reasoning)
  if (!isTRUE(rec$operational)) caps[[length(caps) + 1]] <- cap_row("announcement_only", "No operational instrument (archetype or legal form).")
  if (isTRUE(subs$objective$flags$objective_none) || isTRUE(subs$binding_constraint$flags$no_constraint)) {
    caps[[length(caps) + 1]] <- cap_row("no_objective_or_constraint",
      if (isTRUE(subs$objective$flags$objective_none)) "The record states no objective." else subs$binding_constraint$reasoning)
  }
  caps <- if (length(caps)) do.call(rbind, caps) else cap_row("wrong_stage", "")[0, ]
  cap <- if (nrow(caps)) min(caps$max_score) else Inf
  capf <- function(x) if (is.na(x)) NA_real_ else min(x, cap)

  lv <- unlist(m$confidence_levels)
  conf_score <- sum(vapply(app, function(s) s$observed_max * lv[[s$confidence]], numeric(1))) / app_max
  cb <- m$confidence_bands
  confidence <- if (conf_score >= cb$high) "high" else if (conf_score >= cb$medium) "medium" else if (conf_score >= cb$low) "low" else "insufficient"
  req_missing <- unlist(m$required_for_headline)[vapply(unlist(m$required_for_headline), function(id) subs[[id]]$status == "unknown", logical(1))]
  display <- if (length(req_missing) || completeness < m$completeness_for_headline) "insufficient_evidence" else
    if (completeness < m$completeness_for_complete) "incomplete" else "complete"

  final <- capf(observed)
  fmt <- function(x) if (is.na(x)) "n/a" else sprintf("%.0f", x)
  pp <- function(pl) { r <- pillars[pillars$pillar == pl, ]; sprintf("%s %.1f/%g", r$label, r$points, r$observed_max) }
  expl <- paste0(
    sprintf("Score %s on observed evidence (range %s-%s if the unknowns were 0 or full; completeness %.0f%%, confidence %s). ",
            fmt(final), fmt(capf(lower)), fmt(capf(upper)), 100 * completeness, confidence),
    paste(vapply(names(m$pillars), pp, character(1)), collapse = "; "), " (points of the observed maximum).",
    if (nrow(caps)) paste0(" Cap: ", paste(sprintf("%s (max %g)", caps$label, caps$max_score), collapse = "; "), ".") else "",
    if (length(req_missing)) paste0(" Headline withheld: ", paste(req_missing, collapse = ", "), " unknown.") else "")

  by_pillar <- function(pl) Filter(function(s) s$pillar == pl, subs)
  list(
    policy_id = rec$policy_id, policy_name = rec$policy_name, country = ctx$country, tech = ctx$tech, stage = ctx$stage,
    instrument_archetype = rec$instrument_archetype, methodology_version = m$methodology_version,
    fit = by_pillar("fit"), force = by_pillar("force"), delivery = by_pillar("delivery"), subscores = subs, pillars = pillars,
    pre_cap_score = observed, raw_score_lower = lower, raw_score_upper = upper,
    caps_triggered = caps, final_score = final, final_lower = capf(lower), final_upper = capf(upper),
    cap_ratio = if (!is.na(observed) && observed > 0) final / observed else 1,
    completeness = completeness, confidence = confidence, display_status = display,
    headline_missing = req_missing, explanation = expl
  )
}

# ---- Tables -------------------------------------------------------------------------------------------------------

ips_policy_score_row <- function(s) {
  pv <- function(pl, col) s$pillars[[col]][s$pillars$pillar == pl]
  data.frame(policy_id = s$policy_id, country = s$country, tech = s$tech, stage = s$stage,
             instrument_archetype = s$instrument_archetype, fit_points = pv("fit", "points"), fit_observed_max = pv("fit", "observed_max"),
             force_points = pv("force", "points"), force_observed_max = pv("force", "observed_max"),
             delivery_points = pv("delivery", "points"), delivery_observed_max = pv("delivery", "observed_max"),
             pre_cap_score = s$pre_cap_score, final_score = s$final_score, final_lower = s$final_lower, final_upper = s$final_upper,
             caps = paste(s$caps_triggered$cap_id, collapse = ";"), completeness = s$completeness, confidence = s$confidence,
             display_status = s$display_status, methodology_version = s$methodology_version, stringsAsFactors = FALSE)
}

ips_subscore_rows <- function(s) {
  do.call(rbind, lapply(s$subscores, function(x) data.frame(
    policy_id = s$policy_id, country = s$country, tech = s$tech, stage = s$stage, subscore = x$id, pillar = x$pillar,
    status = x$status, score = x$score, max = x$max, observed_max = x$observed_max, confidence = x$confidence,
    reasoning = x$reasoning, missing_fields = paste(x$missing_fields, collapse = ";"), source = paste(x$source, collapse = ";"),
    stringsAsFactors = FALSE)))
}
