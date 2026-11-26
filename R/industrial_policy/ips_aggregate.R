# Industrial Policy Strength: a country x technology x stage cell (docs/industrial-policy-strength-methodology.md,
# sections 8-9). Pure; depends on ips_ontology.R, ips_records.R, ips_score.R and ips_intensity.R.
#
#   ips_score_cell(ctx, records, onto)
#
# The cell score is NOT a count, a sum of policy scores, a sum of dollars or an average of policies. It is the
# need-weighted coverage of the cell's constraints:
#
#   e(p, c)  = fit of p's instrument to c / 3                 (0 if p does not target c)
#              x context fit of p in this cell                 (mean of maturity and stage fit; 0 if either is clearly wrong)
#              x strength of p                                 (Force + Delivery points / their observed maximum)
#              x cap ratio of p                                (final / pre-cap score)
#   C(c)     = 1 - prod over mechanisms m of (1 - max_{p in m} e(p, c))
#              substitutes (same mechanism) do not stack; complements (different mechanisms) add with
#              diminishing returns
#   Strength = 100 x sum_c w(c) C(c)                            (w = the cell's need vector, summing to 1)
#              capped at gateway_cap while any gateway constraint is covered below gateway_min_coverage
#
# Unknowns are carried as a range: `lower` treats every unknown factor as 0, `upper` as its maximum, and the
# headline (`strength`) uses observed evidence only (an unknown factor drops that contribution).

ips_noisy_or <- function(e, mech) {
  ok <- !is.na(e) & e > 0
  if (!any(ok)) return(0)
  best <- tapply(e[ok], mech[ok], max)
  1 - prod(1 - best)
}

ips_policy_gap <- function(need, strength, onto) {
  pg <- onto$methodology$policy_gap
  lo <- as.numeric(pg$need_scale$min); hi <- as.numeric(pg$need_scale$max)
  nn <- pmin(1, pmax(0, (as.numeric(need) - lo) / (hi - lo)))
  gap <- nn * (1 - as.numeric(strength) / 100)
  q <- pg$quadrants
  hn <- nn >= as.numeric(pg$need_high); hs <- as.numeric(strength) >= as.numeric(pg$strength_high)
  quad <- ifelse(is.na(nn) | is.na(strength), NA_character_,
          ifelse(hn & !hs, q$high_need_low_strength$id, ifelse(hn & hs, q$high_need_high_strength$id,
          ifelse(!hn & !hs, q$low_need_low_strength$id, q$low_need_high_strength$id))))
  labels <- setNames(vapply(q, `[[`, character(1), "label"), vapply(q, `[[`, character(1), "id"))
  data.frame(need = as.numeric(need), need_normalised = nn, strength = as.numeric(strength), gap = gap,
             quadrant = quad, quadrant_label = unname(ifelse(is.na(quad), NA_character_, labels[quad])), stringsAsFactors = FALSE)
}

# Competitiveness gap (methodology competitiveness_gap, since 0.8.0): the strength a producing cell would need to be
# globally competitive, from its competitive position and the AIB strategic choice, against the strength it has.
# A cell with no policy records has strength 0 here. Returns one row.
ips_competitiveness_gap <- function(strength, position, choice, stage, onto) {
  cg <- onto$methodology$competitiveness_gap
  na_row <- function() data.frame(required_strength = NA_real_, competitiveness_gap = NA_real_, competitiveness_excess = NA_real_,
                                  competitiveness_class = "not_assessed", competitiveness_label = cg$classes$not_assessed,
                                  stringsAsFactors = FALSE)
  if (is.null(cg) || is.null(position) || is.na(position) || !nzchar(position) || !stage %in% unlist(cg$stages)) return(na_row())
  base <- cg$required_by_position[[position]]
  if (is.null(base)) return(na_row())
  ch <- if (is.null(choice) || is.na(choice) || !nzchar(choice)) "not_assessed" else choice
  k <- cg$intent_by_choice[[ch]]; if (is.null(k)) k <- cg$intent_by_choice$not_assessed
  req <- as.numeric(base) * as.numeric(k)
  s <- if (is.null(strength) || is.na(strength)) 0 else as.numeric(strength)
  gap <- max(0, req - s); exc <- s - req; th <- cg$thresholds
  over <- if (ch %in% unlist(cg$security_choices)) "security_led" else "beyond_need"
  cls <- if (exc >= as.numeric(th$beyond_need_excess_min)) over else if (req < as.numeric(th$not_needed_required_max)) "not_needed" else
    if (gap >= as.numeric(th$missing_gap_min)) "needed_missing" else if (gap >= as.numeric(th$partly_gap_min)) "partly_met" else "met"
  data.frame(required_strength = req, competitiveness_gap = gap, competitiveness_excess = exc, competitiveness_class = cls,
             competitiveness_label = cg$classes[[cls]], stringsAsFactors = FALSE)
}

# The records that reach a cell (same country; the cell among their mappings).
ips_cell_records <- function(records, ctx) {
  Filter(function(r) r$country == ctx$country && any(r$mappings$tech == ctx$tech & r$mappings$stage == ctx$stage), records)
}

ips_contribution_rows <- function(rec, s, need, onto) {
  inst <- ips_instrument(onto, rec$instrument_archetype)
  mech <- if (is.null(inst)) "unknown" else inst$primary_mechanism
  tc <- ips_evidence(rec, "targeted_constraints")
  targets <- if (is.null(tc)) NULL else as.character(unlist(tc$value))
  cons <- unique(c(need$constraint_id, targets))
  sub <- s$subscores
  frac <- function(x) if (x$status == "observed") x$score / x$max else NA_real_
  m_f <- frac(sub$maturity); s_f <- frac(sub$supply_chain)
  wrong <- isTRUE(sub$maturity$flags$clearly_wrong) || isTRUE(sub$supply_chain$flags$clearly_wrong)
  ctx_obs <- if (wrong) 0 else if (all(is.na(c(m_f, s_f)))) NA_real_ else mean(c(m_f, s_f), na.rm = TRUE)
  ctx_lo <- if (wrong) 0 else mean(c(ifelse(is.na(m_f), 0, m_f), ifelse(is.na(s_f), 0, s_f)))
  ctx_hi <- if (wrong) 0 else mean(c(ifelse(is.na(m_f), 1, m_f), ifelse(is.na(s_f), 1, s_f)))
  fd <- Filter(function(x) x$pillar %in% c("force", "delivery") && x$status != "not_applicable", sub)
  pts <- sum(vapply(fd, function(x) if (is.na(x$score)) 0 else x$score, numeric(1)))
  om <- sum(vapply(fd, `[[`, numeric(1), "observed_max")); am <- sum(vapply(fd, `[[`, numeric(1), "max"))
  str_obs <- if (om > 0) pts / om else NA_real_
  str_lo <- pts / am; str_hi <- (pts + am - om) / am
  cap <- if (nrow(s$caps_triggered)) min(s$caps_triggered$max_score) else Inf
  ratio <- function(raw) if (is.na(raw) || raw <= 0) 1 else min(1, cap / raw)
  r_obs <- ratio(s$pre_cap_score); r_lo <- ratio(s$raw_score_lower); r_hi <- ratio(s$raw_score_upper)
  do.call(rbind, lapply(cons, function(c_id) {
    fi <- if (is.null(inst)) list(fit = NA_real_, status = "not_assessed") else ips_fit_constraint(onto, rec$instrument_archetype, c_id)
    targeted <- is.null(targets) || c_id %in% targets
    cf <- if (!targeted) 0 else fi$fit
    data.frame(policy_id = rec$policy_id, constraint_id = c_id, mechanism = mech, targeted = targeted,
               fit = cf, fit_status = if (!targeted) "not_targeted" else fi$status,
               context_fit = ctx_obs, strength = str_obs, cap_ratio = r_obs,
               e = cf / 3 * ctx_obs * str_obs * r_obs,
               e_lower = ifelse(is.na(cf), 0, cf) / 3 * ctx_lo * str_lo * r_lo,
               e_upper = ifelse(is.na(cf), 3, cf) / 3 * ctx_hi * str_hi * r_hi,
               stringsAsFactors = FALSE)
  }))
}

ips_score_cell <- function(ctx, records, onto) {
  m <- onto$methodology
  ag <- m$aggregation
  need <- ctx$need
  recs <- ips_cell_records(records, ctx)
  scores <- lapply(recs, ips_score_policy, ctx = ctx, onto = onto)
  names(scores) <- vapply(recs, `[[`, character(1), "policy_id")
  key <- list(country = ctx$country, tech = ctx$tech, stage = ctx$stage, maturity = ctx$maturity,
              maturity_confidence = ctx$maturity_confidence, objectives = ctx$objectives,
              competitive_position = ips_cell_position(ctx, onto), position_ratio = ctx$position_ratio %||% NA_real_,
              demand_base = ctx$demand_base %||% NA_character_, aib_choice = ctx$aib_choice %||% NA_character_)

  # spillovers onto this cell from any record of the same country
  spill <- do.call(rbind, c(list(data.frame(policy_id = character(), direction = character(), mechanism = character(), stringsAsFactors = FALSE)),
    lapply(Filter(function(r) r$country == ctx$country, records), function(r) {
      sp <- r$spillovers[r$spillovers$tech == ctx$tech & r$spillovers$stage == ctx$stage, , drop = FALSE]
      if (nrow(sp)) data.frame(policy_id = r$policy_id, direction = sp$direction, mechanism = sp$mechanism, stringsAsFactors = FALSE) else NULL
    })))

  # support intensity (since 0.9.0): how much active support reaches the cell, whatever its fit to the needs
  intens <- ips_support_intensity(recs, ctx, onto)
  intensity_summary <- function(strength) {
    pt <- ips_support_pattern(intens$intensity, strength, onto)
    list(intensity = intens$intensity, intensity_mechanisms = intens$n_mechanisms, known_value_usd = intens$known_value_usd,
         support_pattern = pt$pattern, support_pattern_label = pt$label)
  }

  if (is.null(need) || nrow(need) == 0) {
    return(list(cell = key, status = "no_need_profile", need = need, policy_scores = scores, coverage = NULL, contributions = NULL,
                summary = c(list(strength = NA_real_, display_status = "no_need_profile"), intensity_summary(NA_real_)),
                intensity = intens$contributions, flags = NULL, spillovers_in = spill,
                gap = cbind(ips_policy_gap(ctx$strategic_need %||% NA_real_, NA_real_, onto),
                            ips_competitiveness_gap(0, ips_cell_position(ctx, onto), ctx$aib_choice %||% NA_character_, ctx$stage, onto))))
  }

  contrib <- if (length(recs)) do.call(rbind, Map(function(r, s) ips_contribution_rows(r, s, need, onto), recs, scores)) else
    data.frame(policy_id = character(), constraint_id = character(), mechanism = character(), targeted = logical(), fit = numeric(),
               fit_status = character(), context_fit = numeric(), strength = numeric(), cap_ratio = numeric(),
               e = numeric(), e_lower = numeric(), e_upper = numeric(), stringsAsFactors = FALSE)

  all_cons <- unique(c(need$constraint_id, contrib$constraint_id))
  label_of <- setNames(onto$constraints$label, onto$constraints$constraint_id)
  cov <- do.call(rbind, lapply(all_cons, function(c_id) {
    w <- if (c_id %in% need$constraint_id) need$weight[need$constraint_id == c_id] else 0
    g <- if (c_id %in% need$constraint_id) need$gateway[need$constraint_id == c_id] else FALSE
    d <- contrib[contrib$constraint_id == c_id, , drop = FALSE]
    eo <- ifelse(is.na(d$e), 0, d$e)
    best <- if (nrow(d) && any(eo > 0)) d$policy_id[which.max(eo)] else NA_character_
    data.frame(constraint_id = c_id, label = unname(label_of[c_id]), weight = w, gateway = isTRUE(g),
               coverage = ips_noisy_or(eo, d$mechanism), coverage_lower = ips_noisy_or(d$e_lower, d$mechanism),
               coverage_upper = ips_noisy_or(d$e_upper, d$mechanism),
               n_policies = sum(eo > 0), n_unknown = sum(is.na(d$e) & d$fit_status != "not_targeted"),
               mechanisms = paste(sort(unique(d$mechanism[eo > 0])), collapse = ";"), best_policy = best,
               stringsAsFactors = FALSE)
  }))
  cov <- cov[order(-cov$weight, -cov$coverage), , drop = FALSE]

  strength_of <- function(col) 100 * sum(cov$weight * cov[[col]])
  s_obs <- strength_of("coverage"); s_lo <- strength_of("coverage_lower"); s_hi <- strength_of("coverage_upper")
  gw <- cov[cov$gateway, , drop = FALSE]
  gmin <- as.numeric(ag$gateway_min_coverage); gcap <- as.numeric(ag$gateway_cap)
  gate <- function(s, col) if (nrow(gw) && any(gw[[col]] < gmin)) min(s, gcap) else s
  gate_hit <- nrow(gw) && any(gw$coverage < gmin)
  pre_gate <- s_obs
  s_obs <- gate(s_obs, "coverage"); s_lo <- gate(s_lo, "coverage_lower"); s_hi <- gate(s_hi, "coverage_upper")

  # policy weights in the cell: need-weighted contribution
  w_of <- setNames(cov$weight, cov$constraint_id)
  pol_w <- function(col) vapply(names(scores), function(pid) {
    d <- contrib[contrib$policy_id == pid, , drop = FALSE]
    sum(w_of[d$constraint_id] * ifelse(is.na(d[[col]]), 0, d[[col]]))
  }, numeric(1))
  v_obs <- if (length(scores)) pol_w("e") else numeric(0)
  v_hi <- if (length(scores)) pol_w("e_upper") else numeric(0)

  pillar_summary <- do.call(rbind, lapply(names(m$pillars), function(pl) {
    fr <- vapply(scores, function(s) s$pillars$observed_fraction[s$pillars$pillar == pl], numeric(1))
    ok <- !is.na(fr) & v_obs > 0
    data.frame(pillar = pl, label = m$pillars[[pl]]$label, max = as.numeric(m$pillars[[pl]]$max),
               value = if (any(ok)) as.numeric(m$pillars[[pl]]$max) * sum(fr[ok] * v_obs[ok]) / sum(v_obs[ok]) else NA_real_,
               stringsAsFactors = FALSE)
  }))

  lv <- unlist(m$confidence_levels)
  comp <- if (length(scores) && sum(v_hi) > 0) sum(vapply(scores, `[[`, numeric(1), "completeness") * v_hi) / sum(v_hi) else NA_real_
  pconf <- if (length(scores) && sum(v_obs) > 0) sum(lv[vapply(scores, `[[`, character(1), "confidence")] * v_obs) / sum(v_obs) else 0
  nconf <- sum(lv[need$confidence] * need$weight)
  cs <- min(pconf, nconf)
  cb <- m$confidence_bands
  confidence <- if (cs >= cb$high) "high" else if (cs >= cb$medium) "medium" else if (cs >= cb$low) "low" else "insufficient"
  display <- if (!length(scores)) "no_records" else if (is.na(comp) || comp < m$completeness_for_headline) "insufficient_evidence" else
    if (comp < m$completeness_for_complete) "incomplete" else "complete"

  # flags
  fl <- list()
  flag <- function(type, severity, item, msg) fl[[length(fl) + 1]] <<- data.frame(flag = type, severity = severity, item = item, message = msg, stringsAsFactors = FALSE)
  for (i in which(cov$weight >= ag$critical_need_weight & cov$coverage < ag$critical_uncovered_below)) {
    flag("critical_uncovered", "high", cov$constraint_id[i],
         sprintf("%s carries need weight %.2f but is covered %.0f%%.", cov$label[i], cov$weight[i], 100 * cov$coverage[i]))
  }
  if (gate_hit) for (i in which(cov$gateway & cov$coverage < gmin)) {
    flag("gateway_uncovered", "high", cov$constraint_id[i],
         sprintf("Gateway constraint %s is covered %.0f%% (< %.0f%%): the cell score is capped at %g (was %.0f).",
                 cov$label[i], 100 * cov$coverage[i], 100 * gmin, gcap, pre_gate))
  }
  if (nrow(contrib)) {
    dd <- contrib[!is.na(contrib$e) & contrib$e >= ag$duplication_min_contribution, , drop = FALSE]
    for (k in unique(paste(dd$constraint_id, dd$mechanism))) {
      x <- dd[paste(dd$constraint_id, dd$mechanism) == k, , drop = FALSE]
      if (nrow(x) >= 2) flag("duplication", "medium", x$constraint_id[1],
        sprintf("%d policies use the same mechanism (%s) on %s; only the strongest counts: %s.",
                nrow(x), x$mechanism[1], x$constraint_id[1], paste(x$policy_id, collapse = ", ")))
    }
  }
  for (i in which(cov$coverage >= ag$over_coverage_min & cov$weight < ag$over_coverage_low_need)) {
    flag("over_coverage", "medium", cov$constraint_id[i],
         sprintf("%s is covered %.0f%% but carries need weight %.2f: possible over-support.", cov$label[i], 100 * cov$coverage[i], cov$weight[i]))
  }
  for (pid in names(scores)) {
    d <- contrib[contrib$policy_id == pid, , drop = FALSE]
    open <- d$constraint_id[is.na(d$fit) & d$fit_status != "not_targeted"]
    if (length(open)) {
      # an unrated fit is unknown, so whether the policy is off-need cannot be judged
      flag("open_judgement", "low", pid, sprintf("%s targets %s, which the matrix does not rate for %s: its contribution is unknown.",
           pid, paste(open, collapse = ", "), scores[[pid]]$instrument_archetype))
      next
    }
    align <- sum(w_of[d$constraint_id] * d$fit / 3)
    if (align < ag$off_need_max_alignment) flag("off_need", "medium", pid,
      sprintf("%s mostly addresses constraints this cell does not need (need-weighted fit %.2f).", pid, align))
  }
  for (j in seq_len(nrow(onto$sequencing))) {
    r <- onto$sequencing[j, ]
    if (!(r$stages == "all" || ctx$stage %in% ips_split(r$stages))) next
    bw <- w_of[r$before_constraint]; bc <- cov$coverage[cov$constraint_id == r$before_constraint]
    after <- contrib[contrib$constraint_id == r$after_constraint & !is.na(contrib$e) & contrib$e > 0, , drop = FALSE]
    if (!is.na(bw) && bw > 0 && length(bc) && bc < ag$sequencing_min_coverage && nrow(after)) {
      flag("sequencing", "medium", r$rule_id, sprintf("%s addressed (%s) while %s is covered %.0f%%. %s",
           r$after_constraint, paste(unique(after$policy_id), collapse = ", "), r$before_constraint, 100 * bc, r$rationale))
    }
  }
  for (i in seq_len(nrow(spill))) if (spill$direction[i] == "negative") {
    flag("negative_spillover", "medium", spill$policy_id[i], paste0(spill$policy_id[i], ": ", spill$mechanism[i]))
  }
  flags <- if (length(fl)) do.call(rbind, fl) else data.frame(flag = character(), severity = character(), item = character(), message = character())

  strongest <- if (length(scores)) {
    o <- order(-v_obs)
    data.frame(policy_id = names(scores)[o], need_weighted_contribution = unname(v_obs[o]),
               final_score = vapply(scores[o], `[[`, numeric(1), "final_score"),
               display_status = vapply(scores[o], `[[`, character(1), "display_status"), stringsAsFactors = FALSE)
  } else NULL

  list(
    cell = key, status = "scored", need = need, policy_scores = scores, coverage = cov, contributions = contrib,
    strongest = strongest, flags = flags, spillovers_in = spill,
    summary = c(list(strength = s_obs, strength_lower = s_lo, strength_upper = s_hi, strength_before_gateway_cap = pre_gate,
                   gateway_capped = gate_hit, pillars = pillar_summary, completeness = comp, confidence = confidence,
                   display_status = display, n_records = length(scores), methodology_version = m$methodology_version),
                intensity_summary(s_obs)),
    intensity = intens$contributions,
    gap = cbind(ips_policy_gap(if (is.null(ctx$strategic_need)) NA_real_ else ctx$strategic_need, s_obs, onto),
                ips_competitiveness_gap(s_obs, ips_cell_position(ctx, onto), ctx$aib_choice %||% NA_character_, ctx$stage, onto)),
    effectiveness = ips_effectiveness_placeholder(onto)
  )
}

ips_cell_summary_row <- function(cell) {
  s <- cell$summary
  data.frame(country = cell$cell$country, tech = cell$cell$tech, stage = cell$cell$stage, maturity = cell$cell$maturity %||% NA_character_,
             competitive_position = cell$cell$competitive_position %||% NA_character_,
             demand_base = cell$cell$demand_base %||% NA_character_,
             strength = s$strength, strength_lower = s$strength_lower %||% NA_real_, strength_upper = s$strength_upper %||% NA_real_,
             intensity = s$intensity %||% NA_real_, intensity_mechanisms = s$intensity_mechanisms %||% NA_integer_,
             support_pattern = s$support_pattern %||% NA_character_, known_value_usd = s$known_value_usd %||% NA_real_,
             gateway_capped = isTRUE(s$gateway_capped), n_records = s$n_records %||% 0L, completeness = s$completeness %||% NA_real_,
             confidence = s$confidence %||% NA_character_, display_status = s$display_status,
             need = cell$gap$need, gap = cell$gap$gap, quadrant = cell$gap$quadrant,
             aib_choice = cell$cell$aib_choice %||% NA_character_, required_strength = cell$gap$required_strength %||% NA_real_,
             competitiveness_gap = cell$gap$competitiveness_gap %||% NA_real_,
             competitiveness_class = cell$gap$competitiveness_class %||% NA_character_,
             methodology_version = s$methodology_version %||% NA_character_, stringsAsFactors = FALSE)
}

`%||%` <- function(a, b) if (is.null(a)) b else a
