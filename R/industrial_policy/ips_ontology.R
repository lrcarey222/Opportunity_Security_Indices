# Industrial Policy Strength: ontology checks and lookups (docs/industrial-policy-strength-methodology.md).
#
# The ontology is the editable analytical layer in config/industrial_policy/: constraint families,
# constraints and sub-constraints, instrument archetypes, maturity stages, the three fit matrices, need
# profiles, sequencing rules and the methodology parameters. scripts/utils/industrial_policy_io.R reads the
# files into one list (`onto`); everything here takes that list and is pure (no IO).
#
# Depends on R/utils/supply_chain_stages.R (SUPPLY_CHAIN_STAGES), which the caller sources.

IPS_MATURITY_IDS <- c("research", "pilot_demo", "foak", "scale_up", "mature", "transition")
IPS_CONFIDENCE_LEVELS <- c("insufficient", "low", "medium", "high")

# Split a semicolon list into a trimmed character vector (empty string or NA -> character(0)).
ips_split <- function(x) {
  if (length(x) == 0 || is.na(x) || !nzchar(trimws(x))) return(character(0))
  out <- trimws(strsplit(as.character(x), ";", fixed = TRUE)[[1]])
  out[nzchar(out)]
}

# The lower of several confidence labels (NULL / NA ignored; nothing given -> "insufficient").
ips_min_confidence <- function(...) {
  x <- unlist(list(...), use.names = FALSE)
  x <- x[!is.na(x) & x %in% IPS_CONFIDENCE_LEVELS]
  if (length(x) == 0) return("insufficient")
  IPS_CONFIDENCE_LEVELS[min(match(x, IPS_CONFIDENCE_LEVELS))]
}

# One level lower (high -> medium -> low -> low).
ips_lower_confidence <- function(x) {
  i <- match(x, IPS_CONFIDENCE_LEVELS)
  if (is.na(i)) return("low")
  IPS_CONFIDENCE_LEVELS[max(2L, i - 1L)]
}

# ---- Validation -------------------------------------------------------------------------------------------

# Every problem in the ontology at once (character vector; empty = valid). Checks ids, foreign keys, the
# 0-3 fit scale, the canonical six stages and maturity ids, need weights summing to 1, the consistency of
# the instrument table with the matrices, and that the sub-score maxima add up to 100.
ips_validate_ontology <- function(onto) {
  p <- character(0)
  add <- function(...) p <<- c(p, paste0(...))
  m <- onto$methodology

  dup <- function(x, what) {
    d <- unique(x[duplicated(x)])
    if (length(d)) add(what, " ids are duplicated: ", paste(d, collapse = ", "))
  }
  dup(onto$families$family_id, "family")
  dup(onto$constraints$constraint_id, "constraint")
  dup(onto$subconstraints$subconstraint_id, "sub-constraint")
  dup(onto$instruments$instrument_id, "instrument")
  dup(onto$maturity$maturity_id, "maturity")

  cons <- onto$constraints$constraint_id
  inst <- onto$instruments$instrument_id
  bad <- setdiff(onto$constraints$family_id, onto$families$family_id)
  if (length(bad)) add("constraints name unknown families: ", paste(bad, collapse = ", "))
  bad <- setdiff(onto$subconstraints$constraint_id, cons)
  if (length(bad)) add("sub-constraints name unknown constraints: ", paste(bad, collapse = ", "))
  if (!identical(onto$maturity$maturity_id[order(onto$maturity$order)], IPS_MATURITY_IDS)) {
    add("maturity_stages.csv must list exactly, in order: ", paste(IPS_MATURITY_IDS, collapse = ", "))
  }

  fit_ok <- function(v) all(is.na(v) | v %in% 0:3)
  # instrument x constraint
  fc <- onto$fit_constraint
  bad <- setdiff(fc$instrument_id, inst)
  if (length(bad)) add("fit_instrument_constraint names unknown instruments: ", paste(unique(bad), collapse = ", "))
  bad <- setdiff(fc$constraint_id, cons)
  if (length(bad)) add("fit_instrument_constraint names unknown constraints: ", paste(unique(bad), collapse = ", "))
  if (!fit_ok(fc$fit)) add("fit_instrument_constraint has fit values outside 0-3")
  key <- paste(fc$instrument_id, fc$constraint_id)
  if (any(duplicated(key))) add("fit_instrument_constraint repeats pairs: ", paste(unique(key[duplicated(key)]), collapse = "; "))
  miss <- fc$rationale[is.na(fc$rationale) | !nzchar(trimws(fc$rationale))]
  if (length(miss)) add("fit_instrument_constraint has ", length(miss), " row(s) without a rationale")

  # instrument x maturity and x stage: one row per instrument, every column present
  for (nm in c("fit_maturity", "fit_stage")) {
    tb <- onto[[nm]]
    cols <- if (nm == "fit_maturity") IPS_MATURITY_IDS else SUPPLY_CHAIN_STAGES
    miss <- setdiff(cols, names(tb))
    if (length(miss)) add(nm, " lacks columns: ", paste(miss, collapse = ", "))
    if (!setequal(tb$instrument_id, inst)) add(nm, " must have exactly one row per instrument")
    if (any(duplicated(tb$instrument_id))) add(nm, " repeats instruments")
    for (cl in intersect(cols, names(tb))) if (!fit_ok(tb[[cl]])) add(nm, " column ", cl, " has values outside 0-3")
    if (any(is.na(tb$rationale) | !nzchar(trimws(tb$rationale)))) add(nm, " has rows without a rationale")
  }

  # competitive position axis (0.6.0): ids in order; one fit row per instrument with a valid basis; position and
  # both rows rated in every position column
  if (!is.null(onto$positions) && !identical(onto$positions$position_id[order(onto$positions$order)], IPS_POSITION_IDS)) {
    add("competitive_positions.csv must list exactly, in order: ", paste(IPS_POSITION_IDS, collapse = ", "))
  }
  fp <- onto$fit_position
  if (!is.null(fp)) {
    if (!setequal(fp$instrument_id, inst) || any(duplicated(fp$instrument_id))) add("fit_instrument_position must have exactly one row per instrument")
    bad <- setdiff(unique(fp$maturity_basis), c("technology", "position", "both"))
    if (length(bad)) add("fit_instrument_position has unknown maturity_basis: ", paste(bad, collapse = ", "))
    pr <- fp[fp$maturity_basis %in% c("position", "both"), , drop = FALSE]
    for (cl in IPS_POSITION_IDS) {
      if (!cl %in% names(fp)) { add("fit_instrument_position lacks column ", cl); next }
      if (!fit_ok(fp[[cl]])) add("fit_instrument_position column ", cl, " has values outside 0-3")
      if (any(is.na(pr[[cl]]))) add("fit_instrument_position: position-basis rows need a ", cl, " fit")
    }
    if (any(is.na(fp$rationale) | !nzchar(trimws(fp$rationale)))) add("fit_instrument_position has rows without a rationale")
  }

  # instrument table <-> matrices (primary = 3, secondary = 2, typical = 3)
  for (i in seq_len(nrow(onto$instruments))) {
    r <- onto$instruments[i, ]
    rows <- fc[fc$instrument_id == r$instrument_id, , drop = FALSE]
    chk <- function(listed, actual, what) {
      if (!setequal(listed, actual)) add("instrument ", r$instrument_id, ": ", what, " (", paste(listed, collapse = ";"),
                                         ") differ from the matrix (", paste(actual, collapse = ";"), ")")
    }
    chk(ips_split(r$primary_constraints), rows$constraint_id[rows$fit %in% 3], "primary_constraints")
    chk(ips_split(r$secondary_constraints), rows$constraint_id[rows$fit %in% 2], "secondary_constraints")
    fm <- onto$fit_maturity[onto$fit_maturity$instrument_id == r$instrument_id, , drop = FALSE]
    if (nrow(fm) == 1) chk(ips_split(r$typical_maturity_fit), IPS_MATURITY_IDS[unlist(fm[IPS_MATURITY_IDS]) %in% 3], "typical_maturity_fit")
    fs <- onto$fit_stage[onto$fit_stage$instrument_id == r$instrument_id, , drop = FALSE]
    if (nrow(fs) == 1) chk(ips_split(r$typical_supply_chain_fit), SUPPLY_CHAIN_STAGES[unlist(fs[SUPPLY_CHAIN_STAGES]) %in% 3], "typical_supply_chain_fit")
  }

  # coverage mode: "instrument" constraints are covered by policies in a cell; a "design_attribute" (regulatory
  # uncertainty since 0.3.0, NEIS decision D1) is judged by each policy's own sub-scores and stays out of need profiles
  modes <- onto$constraints$coverage_mode
  if (is.null(modes)) modes <- rep("instrument", length(cons))
  bad <- setdiff(unique(modes), c("instrument", "design_attribute"))
  if (length(bad)) add("constraints.csv coverage_mode must be instrument or design_attribute: ", paste(bad, collapse = ", "))
  design_attr <- cons[modes %in% "design_attribute"]

  # need profiles
  np <- onto$need_profiles
  bad <- intersect(np$constraint_id, design_attr)
  if (length(bad)) add("need profiles weight design-attribute constraints (judged by each policy's sub-scores, not covered): ",
                       paste(unique(bad), collapse = ", "))
  bad <- setdiff(np$stage, SUPPLY_CHAIN_STAGES)
  if (length(bad)) add("need profiles use non-canonical stages: ", paste(unique(bad), collapse = ", "),
                       " (use the six stages of config/supply_chain_stages.yml)")
  bad <- setdiff(np$constraint_id, cons)
  if (length(bad)) add("need profiles name unknown constraints: ", paste(unique(bad), collapse = ", "))
  if (any(np$weight < 0, na.rm = TRUE) || any(is.na(np$weight))) add("need profile weights must be non-negative numbers")
  grp <- paste(np$profile_id, np$tech, np$stage, ifelse(is.na(np$country), "", np$country), sep = "|")
  sums <- tapply(np$weight, grp, sum)
  off <- sums[abs(sums - 1) > 1e-6]
  if (length(off)) add("need profile weights must sum to 1: ", paste(sprintf("%s = %.3f", names(off), off), collapse = "; "))
  k <- paste(grp, np$constraint_id)
  if (any(duplicated(k))) add("need profiles repeat a constraint within a profile: ", paste(unique(k[duplicated(k)]), collapse = "; "))

  # sequencing rules
  sq <- onto$sequencing
  bad <- setdiff(c(sq$before_constraint, sq$after_constraint), cons)
  if (length(bad)) add("sequencing rules name unknown constraints: ", paste(unique(bad), collapse = ", "))

  # 0.10.0 tables
  if (!is.null(onto$diagnostic)) {
    dg <- onto$diagnostic
    bad <- setdiff(dg$constraint_id, cons)
    if (length(bad)) add("diagnostic conditions name unknown constraints: ", paste(unique(bad), collapse = ", "))
    if (!all(dg$effect %in% c("less_binding", "more_binding"))) add("diagnostic conditions use unknown effects")
    if (!all(dg$condition_type %in% c("maturity", "frontier_maturity", "position", "geography"))) add("diagnostic conditions use unknown condition types")
    bad <- setdiff(dg$condition_value[dg$condition_type %in% c("maturity", "frontier_maturity")], IPS_MATURITY_IDS)
    if (length(bad)) add("diagnostic conditions name unknown maturity ids: ", paste(bad, collapse = ", "))
    bad <- setdiff(dg$condition_value[dg$condition_type == "position"], IPS_POSITION_IDS)
    if (length(bad)) add("diagnostic conditions name unknown positions: ", paste(bad, collapse = ", "))
  }
  ids_in <- function(x) unique(trimws(unlist(strsplit(x[!is.na(x)], ";", fixed = TRUE))))
  for (tb in c("gateways", "interactions", "interop")) {
    t <- onto[[tb]]
    if (is.null(t)) next
    cols <- intersect(c("instruments", "instruments_a", "instruments_b"), names(t))
    bad <- setdiff(ids_in(unlist(t[cols])), inst)
    if (length(bad)) add(tb, " rules name unknown instruments: ", paste(bad, collapse = ", "))
  }
  if (!is.null(onto$gateways)) {
    bad <- setdiff(ids_in(onto$gateways$target[onto$gateways$test %in% c("coverage_at_least", "demand_present", "proven_technology")]), cons)
    if (length(bad)) add("gateway requirements name unknown constraints: ", paste(bad, collapse = ", "))
  }

  # NIPO map
  nm <- onto$nipo_map
  bad <- setdiff(nm$instrument_id[!is.na(nm$instrument_id) & nzchar(nm$instrument_id)], inst)
  if (length(bad)) add("nipo_instrument_map names unknown instruments: ", paste(unique(bad), collapse = ", "))

  # methodology arithmetic
  subs <- m$subscores
  tot <- sum(vapply(subs, function(s) as.numeric(s$max), numeric(1)))
  if (abs(tot - 100) > 1e-9) add("sub-score maxima add up to ", tot, ", not 100")
  for (pl in names(m$pillars)) {
    pt <- sum(vapply(Filter(function(s) identical(s$pillar, pl), subs), function(s) as.numeric(s$max), numeric(1)))
    if (abs(pt - as.numeric(m$pillars[[pl]]$max)) > 1e-9) add("pillar ", pl, " sub-scores add up to ", pt, ", not ", m$pillars[[pl]]$max)
  }
  for (cp in c("wrong_maturity", "wrong_stage", "both_wrong", "announcement_only", "no_objective_or_constraint")) {
    if (is.null(m$caps[[cp]]$max_score)) add("methodology caps lack ", cp)
  }
  p
}

# Stops with every problem listed, or returns `onto` invisibly.
ips_check_ontology <- function(onto) {
  p <- ips_validate_ontology(onto)
  if (length(p)) stop("Industrial policy ontology is invalid:\n  - ", paste(p, collapse = "\n  - "), call. = FALSE)
  invisible(onto)
}

# ---- Lookups ------------------------------------------------------------------------------------------------

ips_instrument <- function(onto, instrument_id) {
  if (is.null(instrument_id) || is.na(instrument_id)) return(NULL)
  r <- onto$instruments[onto$instruments$instrument_id == instrument_id, , drop = FALSE]
  if (nrow(r) == 0) NULL else as.list(r[1, ])
}

# A matrix judgement: list(fit (0-3 or NA), confidence, rationale, status) where status is
# "rated", "null" (the cell exists but is left for review) or "not_assessed" (no row).
ips_fit_constraint <- function(onto, instrument_id, constraint_id) {
  fc <- onto$fit_constraint
  r <- fc[fc$instrument_id == instrument_id & fc$constraint_id == constraint_id, , drop = FALSE]
  if (nrow(r) == 0) {
    return(list(fit = NA_real_, confidence = "insufficient", status = "not_assessed",
                rationale = "No judgement recorded for this instrument and constraint."))
  }
  list(fit = as.numeric(r$fit[1]), confidence = r$confidence[1], rationale = r$rationale[1],
       status = if (is.na(r$fit[1])) "null" else "rated")
}

ips_fit_wide <- function(tb, instrument_id, column) {
  r <- tb[tb$instrument_id == instrument_id, , drop = FALSE]
  if (nrow(r) == 0 || !column %in% names(tb)) {
    return(list(fit = NA_real_, confidence = "insufficient", status = "not_assessed", rationale = "No judgement recorded."))
  }
  v <- suppressWarnings(as.numeric(r[[column]][1]))
  list(fit = v, confidence = r$confidence[1], rationale = r$rationale[1], status = if (is.na(v)) "null" else "rated")
}
ips_fit_maturity <- function(onto, instrument_id, maturity_id) ips_fit_wide(onto$fit_maturity, instrument_id, maturity_id)
ips_fit_stage <- function(onto, instrument_id, stage) ips_fit_wide(onto$fit_stage, instrument_id, stage)

# The need vector of a cell: the country-specific profile if one exists, else the global (blank-country)
# profile for the technology and stage. NULL when no profile exists.
ips_need_vector <- function(onto, tech, stage, country = NA_character_) {
  np <- onto$need_profiles
  sel <- np$tech == tech & np$stage == stage
  ctry <- !is.na(np$country) & nzchar(np$country)
  own <- sel & ctry & np$country %in% country
  rows <- if (any(own)) np[own, , drop = FALSE] else np[sel & !ctry, , drop = FALSE]
  if (nrow(rows) == 0) return(NULL)
  rows <- rows[rows$weight > 0, , drop = FALSE]
  rows$gateway <- as.logical(rows$gateway)
  rows[order(-rows$weight), c("profile_id", "constraint_id", "weight", "gateway", "rationale", "sources", "confidence", "review_status")]
}

# Adjust a need vector for the cell's demand base (methodology demand_base, since 0.7.0): demand creation's weight is
# scaled, the freed weight goes to the cost-gap constraints present (else all others, pro rata). For an established
# base demand creation stops being the gateway; the gateway moves to the first cost-gap constraint present only when
# the industry trails the frontier (`position` lagging or absent, or not set): a leader or contender with buyers has none.
ips_adjust_need_for_demand <- function(need, demand_base, stage, params, position = NA_character_) {
  if (is.null(need) || is.null(params) || is.na(demand_base) || !nzchar(demand_base)) return(need)
  f <- params$demand_factor[[demand_base]]
  if (is.null(f) || !stage %in% unlist(params$stages) || !"demand_creation" %in% need$constraint_id) return(need)
  i <- which(need$constraint_id == "demand_creation")
  freed <- need$weight[i] * (1 - as.numeric(f))
  need$weight[i] <- need$weight[i] * as.numeric(f)
  cg <- intersect(unlist(params$cost_gap_constraints), need$constraint_id)
  tgt <- if (length(cg)) need$constraint_id %in% cg else need$constraint_id != "demand_creation"
  need$weight[tgt] <- need$weight[tgt] + freed * need$weight[tgt] / sum(need$weight[tgt])
  if (identical(demand_base, "established") && isTRUE(need$gateway[i])) {
    need$gateway[i] <- FALSE
    behind <- is.na(position) || position %in% unlist(params$gateway_to_cost_gap_positions)
    if (length(cg) && behind) need$gateway[need$constraint_id == cg[1]] <- TRUE
  }
  need$rationale[i] <- paste0(need$rationale[i], sprintf(" [Demand base %s: weight x %s (methodology 0.7.0).]", demand_base, f))
  need$weight <- round(need$weight, 4)
  j <- which.max(need$weight); need$weight[j] <- need$weight[j] + (1 - sum(need$weight))   # keep the sum exactly 1
  need[order(-need$weight), , drop = FALSE]
}

# ---- Review queue ---------------------------------------------------------------------------------------------

# What NEIS should look at before the pilot: null matrix cells, needs_review rows, need-profile constraints
# that no instrument addresses strongly, and draft need profiles.
# Rows marked review_status "accepted" are settled (a null left open on purpose included) and leave the queue.
ips_review_queue <- function(onto) {
  out <- list()
  fc <- onto$fit_constraint
  open <- fc$review_status != "accepted"
  q <- fc[open & (is.na(fc$fit) | fc$review_status != "draft"), , drop = FALSE]
  if (nrow(q)) out[[length(out) + 1]] <- data.frame(
    item_type = "fit_instrument_constraint", item = paste(q$instrument_id, "x", q$constraint_id),
    reason = ifelse(is.na(q$fit), "null cell: judgement left open", paste("status", q$review_status)),
    detail = q$rationale, stringsAsFactors = FALSE)
  for (nm in c("fit_maturity", "fit_stage")) {
    tb <- onto[[nm]]
    cols <- if (nm == "fit_maturity") IPS_MATURITY_IDS else SUPPLY_CHAIN_STAGES
    for (i in seq_len(nrow(tb))) {
      if (tb$review_status[i] == "accepted") next
      nas <- cols[is.na(unlist(tb[i, cols]))]
      if (length(nas) || tb$review_status[i] != "draft") out[[length(out) + 1]] <- data.frame(
        item_type = nm, item = tb$instrument_id[i],
        reason = paste0(if (length(nas)) paste0("null cells: ", paste(nas, collapse = ", ")) else "",
                        if (tb$review_status[i] != "draft") paste0(if (length(nas)) "; " else "", "status ", tb$review_status[i]) else ""),
        detail = tb$rationale[i], stringsAsFactors = FALSE)
    }
  }
  np <- onto$need_profiles
  strong <- unique(fc$constraint_id[fc$fit %in% 3])
  weak <- setdiff(unique(np$constraint_id), strong)
  if (length(weak)) out[[length(out) + 1]] <- data.frame(
    item_type = "ontology_gap", item = weak, reason = "need-profile constraint with no instrument rated 3",
    detail = "Either an archetype is missing or the matrix under-rates an instrument.", stringsAsFactors = FALSE)
  prof <- unique(np[np$review_status == "draft", c("profile_id", "tech", "stage")])
  if (nrow(prof)) out[[length(out) + 1]] <- data.frame(
    item_type = "need_profile", item = paste(prof$profile_id, prof$tech, prof$stage, sep = " | "),
    reason = "draft weights", detail = "Weights are illustrative; review before the pilot.", stringsAsFactors = FALSE)
  if (length(out) == 0) return(data.frame(item_type = character(), item = character(), reason = character(), detail = character()))
  do.call(rbind, out)
}
