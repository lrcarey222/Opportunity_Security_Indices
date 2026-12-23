# Industrial Policy Strength: methodology 0.10.0 assessments (docs/industrial-policy-strength-methodology.md sections 6b,
# 8b-8d). Pure; depends on ips_ontology.R and ips_position.R.
#
#   ips_diagnose_need(need, ctx, onto)        maturity, position and geography -> which constraints bind (the diagnosis)
#   ips_frontier_maturity(maturities)         the most advanced maturity among assessed economies (transition = proven)
#   ips_coherence(ctx, recs, country_recs, contrib, cov, onto)   complements, substitutes, overlaps, conflicts
#   ips_gateways(ctx, recs, cov, onto)        conditional gateway requirements (replaces fixed sequencing rules)
#   ips_interop(ctx, recs, intensity, onto)   where domestic policy reinforces or may undermine trusted partners
#
# None of these returns a coefficient that multiplies strength. The diagnosis changes the need vector the cell is judged
# against; the other three are reported beside strength with the basis of every rule.

IPS_PRODUCING <- c("Extraction", "Refining", "Components", "Assembly")
IPS_CHAIN <- c("Extraction", "Refining", "Components", "Assembly", "Deployment")

ips_stage_matches <- function(stage, spec) {
  if (is.null(spec) || is.na(spec) || !nzchar(spec) || spec == "all") return(TRUE)
  parts <- trimws(strsplit(spec, ";", fixed = TRUE)[[1]])
  (stage %in% parts) || ("producing" %in% parts && stage %in% IPS_PRODUCING)
}
ips_split_list <- function(x) if (is.null(x) || length(x) == 0 || is.na(x) || !nzchar(x)) character(0) else trimws(strsplit(x, ";", fixed = TRUE)[[1]])

# ---- Diagnosis ----------------------------------------------------------------------------------------------------
# A matching rule makes a constraint less binding (weight x less_binding_factor) or more binding (weight / factor);
# rules on the same constraint do not compound (less wins over more). Weights are renormalised pro rata, a less-binding
# constraint stops being a gateway, and weights are rounded to 4 dp with the residual on the largest (as since 0.7.0).
ips_diagnose_need <- function(need, ctx, onto) {
  dg <- onto$methodology$diagnosis
  rules <- onto$diagnostic
  empty_log <- data.frame(rule_id = character(), constraint_id = character(), effect = character(), basis = character(),
                          weight_before = numeric(), weight_after = numeric(), stringsAsFactors = FALSE)
  if (is.null(need) || !nrow(need) || is.null(rules) || !nrow(rules) || is.null(dg)) return(list(need = need, log = empty_log))
  rules <- rules[as.logical(rules$active) %in% TRUE, , drop = FALSE]
  pos <- ips_cell_position(ctx, onto)
  geo <- ips_split_list(ctx$geography %||% NA_character_)
  hit <- vapply(seq_len(nrow(rules)), function(i) {
    r <- rules[i, ]
    if (!ips_stage_matches(ctx$stage, r$stages) || !r$constraint_id %in% need$constraint_id) return(FALSE)
    switch(r$condition_type,
           maturity = isTRUE(!is.na(ctx$maturity %||% NA) && ctx$maturity == r$condition_value),
           frontier_maturity = isTRUE(!is.na(ctx$frontier_maturity %||% NA) && ctx$frontier_maturity == r$condition_value),
           position = isTRUE(!is.na(pos) && pos == r$condition_value),
           geography = r$condition_value %in% geo,
           FALSE)
  }, logical(1))
  rules <- rules[hit, , drop = FALSE]
  if (!nrow(rules)) return(list(need = need, log = empty_log))
  f_less <- as.numeric(dg$less_binding_factor)
  before <- setNames(need$weight, need$constraint_id)
  eff <- tapply(rules$effect, rules$constraint_id, function(e) if (any(e == "less_binding")) "less_binding" else "more_binding")
  for (c_id in names(eff)) {
    i <- which(need$constraint_id == c_id)
    need$weight[i] <- need$weight[i] * if (eff[[c_id]] == "less_binding") f_less else 1 / f_less
    if (eff[[c_id]] == "less_binding") need$gateway[i] <- FALSE
    ids <- rules$rule_id[rules$constraint_id == c_id]
    need$rationale[i] <- paste0(need$rationale[i], sprintf(" [Diagnosis 0.10.0: %s (%s).]", gsub("_", " ", eff[[c_id]]), paste(ids, collapse = ", ")))
  }
  need$weight <- need$weight / sum(need$weight)
  need$weight <- round(need$weight, 4)
  j <- which.max(need$weight); need$weight[j] <- round(need$weight[j] + (1 - sum(need$weight)), 6)
  after <- setNames(need$weight, need$constraint_id)
  log <- data.frame(rule_id = rules$rule_id, constraint_id = rules$constraint_id, effect = rules$effect, basis = rules$basis,
                    weight_before = unname(before[rules$constraint_id]), weight_after = unname(after[rules$constraint_id]),
                    stringsAsFactors = FALSE)
  list(need = need, log = log)
}

# The technology's frontier maturity for a cell: the most advanced maturity any assessed economy has reached. Context
# maturity is the maturity of the capability IN the country, so a country starting a globally mature industry is
# "research" or "foak" at home; early-stage diagnostic rules (no import competition, no learning gap) must key on the
# frontier instead. A transition (declining) technology is proven, so it ranks with mature.
ips_frontier_maturity <- function(maturities) {
  ord <- c(research = 1, pilot_demo = 2, foak = 3, scale_up = 4, mature = 5, transition = 5)
  m <- maturities[!is.na(maturities) & maturities %in% names(ord)]
  if (!length(m)) return(NA_character_)
  top <- max(ord[m])
  if (top == 5) "mature" else names(ord)[match(top, ord)]
}

# ---- Coherence ----------------------------------------------------------------------------------------------------
ips_coherence <- function(ctx, recs, country_recs, contrib, cov, onto) {
  ru <- onto$interactions
  co <- onto$methodology$coherence
  arch <- vapply(recs, function(r) r$instrument_archetype %||% NA_character_, character(1))
  pid <- vapply(recs, `[[`, character(1), "policy_id")
  out <- list()
  add <- function(r, items, msg) out[[length(out) + 1]] <<- data.frame(
    interaction_type = r$interaction_type, rule_id = r$rule_id, policies = paste(items, collapse = ";"), basis = r$basis,
    evidence_refs = r$evidence_refs, message = msg, stringsAsFactors = FALSE)
  if (!is.null(ru) && nrow(ru) && length(recs)) for (i in seq_len(nrow(ru))) {
    r <- ru[i, ]
    if (!ips_stage_matches(ctx$stage, r$stages)) next
    A <- ips_split_list(r$instruments_a); B <- ips_split_list(r$instruments_b)
    if (r$scope == "same_cell") {
      a <- pid[arch %in% A]; b <- pid[arch %in% B]
      # at least one A record and one different B record
      if (length(a) && length(b) && length(union(a, b)) >= 2) add(r, union(a, b), sprintf("%s with %s in this cell. %s", paste(a, collapse = ", "), paste(b, collapse = ", "), r$description))
    } else if (r$scope == "same_constraint" && !is.null(contrib) && nrow(contrib)) {
      thr <- as.numeric(onto$methodology$aggregation$duplication_min_contribution)
      d <- contrib[!is.na(contrib$e) & contrib$e >= thr, , drop = FALSE]
      d$arch <- arch[match(d$policy_id, pid)]
      d <- d[d$arch %in% union(A, B), , drop = FALSE]
      for (c_id in unique(d$constraint_id)) {
        x <- d[d$constraint_id == c_id, , drop = FALSE]
        if (length(unique(x$mechanism)) >= 2) add(r, unique(x$policy_id),
          sprintf("%d mechanisms (%s) each cover at least %.0f%% of %s. %s", length(unique(x$mechanism)),
                  paste(sort(unique(x$mechanism)), collapse = ", "), 100 * thr, c_id, r$description))
      }
    } else if (r$scope == "upstream_protection" && ctx$stage %in% IPS_CHAIN && any(arch %in% B)) {
      k <- match(ctx$stage, IPS_CHAIN)
      if (k <= 1) next
      up <- IPS_CHAIN[seq_len(k - 1)]
      prot <- Filter(function(x) isTRUE(x$instrument_archetype %in% A) && any(x$mappings$tech == ctx$tech & x$mappings$stage %in% up), country_recs)
      if (length(prot)) {
        stg <- unique(unlist(lapply(prot, function(x) x$mappings$stage[x$mappings$tech == ctx$tech & x$mappings$stage %in% up])))
        add(r, c(vapply(prot, `[[`, character(1), "policy_id"), pid[arch %in% B]),
            sprintf("Protection upstream (%s: %s) while this stage is supported (%s). %s", paste(stg, collapse = ", "),
                    paste(vapply(prot, `[[`, character(1), "policy_id"), collapse = ", "), paste(pid[arch %in% B], collapse = ", "), r$description))
      }
    }
  }
  fd <- if (length(out)) do.call(rbind, out) else data.frame(interaction_type = character(), rule_id = character(), policies = character(),
                                                             basis = character(), evidence_refs = character(), message = character())
  strong <- unlist(co$documented_bases)
  neg <- fd$interaction_type == "negative_interaction"
  cls <- if (!length(recs)) "no_records" else if (any(neg & fd$basis %in% strong)) "documented_conflict" else
    if (any(neg)) "possible_conflict" else if (any(fd$interaction_type %in% c("overlapping_support", "substitution"))) "overlapping_support" else
    if (length(recs) == 1) "single_record" else "no_interaction_found"
  list(findings = fd, summary = list(coherence_class = cls, coherence_label = co$classes[[cls]] %||% cls,
    n_conflicts_documented = sum(neg & fd$basis %in% strong), n_conflicts_hypothesised = sum(neg & !fd$basis %in% strong),
    n_overlaps = sum(fd$interaction_type %in% c("overlapping_support", "substitution"))))
}

# ---- Gateway requirements -----------------------------------------------------------------------------------------
# A condition must be met by OTHER policies: a tariff's own pull on domestic demand does not show that a market exists,
# so coverage is computed without the instruments the requirement applies to (best contribution per constraint).
ips_gateways <- function(ctx, recs, cov, onto, contrib = NULL) {
  gr <- onto$gateways
  gm <- as.numeric(onto$methodology$gateway_requirements$min_coverage)
  cap_support <- unlist(onto$methodology$gateway_requirements$capacity_support_instruments)
  arch <- vapply(recs, function(r) r$instrument_archetype %||% NA_character_, character(1))
  pid <- vapply(recs, `[[`, character(1), "policy_id")
  wv <- if (is.null(cov) || !nrow(cov)) numeric(0) else setNames(cov$weight, cov$constraint_id)
  needed <- function(t) t[t %in% names(wv) & wv[t] > 0]
  excl <- character(0)
  best_cov <- function(t) {
    t <- needed(t)
    if (!length(t)) return(NA_real_)
    if (is.null(contrib) || !nrow(contrib)) return(0)
    d <- contrib[contrib$constraint_id %in% t & !contrib$policy_id %in% pid[arch %in% excl] & !is.na(contrib$e), , drop = FALSE]
    if (!nrow(d)) 0 else max(c(0, d$e))
  }
  pos <- ips_cell_position(ctx, onto)
  rows <- list()
  if (!is.null(gr) && nrow(gr) && length(recs)) for (j in seq_along(recs)) for (i in seq_len(nrow(gr))) {
    g <- gr[i, ]
    if (!isTRUE(arch[j] %in% ips_split_list(g$instruments)) || !ips_stage_matches(ctx$stage, g$stages)) next
    tg <- ips_split_list(g$target); vals <- ips_split_list(g$values)
    excl <- ips_split_list(g$instruments)
    st <- switch(g$test,
      demand_present = {
        if (isTRUE((ctx$demand_base %||% NA) %in% vals)) "met" else { bc <- best_cov(tg)
          if (is.na(bc)) "met" else if (bc >= gm) "met" else "unmet" } },
      maturity_in = { m <- ctx$maturity %||% NA_character_; if (is.na(m)) "unknown" else if (m %in% vals) "met" else "unmet" },
      capacity_present = { if (any(arch %in% cap_support)) "met" else if (is.na(pos)) "unknown" else if (pos %in% vals) "met" else "unmet" },
      coverage_at_least = {
        if (g$requirement_id == "credit_needs_revenue" && isTRUE((ctx$demand_base %||% NA) == "established")) "met" else {
          bc <- best_cov(tg); if (is.na(bc)) "met" else if (bc >= gm) "met" else "unmet" } },
      proven_technology = { m <- ctx$maturity %||% NA_character_; bc <- best_cov(tg)
        if (!is.na(m) && m %in% vals) "met" else if (!is.na(bc) && bc >= gm) "met" else if (is.na(m)) "unknown" else "unmet" },
      record_fields = { v <- vapply(tg, function(f) { e <- ips_evidence(recs[[j]], f); if (is.null(e)) NA_character_ else as.character(e$value) }, character(1))
        if (any(v %in% c("no", "none", "false"))) "unmet" else if (all(v %in% c("yes", "true"))) "met" else "unknown" },
      "unknown")
    rows[[length(rows) + 1]] <- data.frame(policy_id = recs[[j]]$policy_id, requirement_id = g$requirement_id,
      condition_kind = g$condition_kind, status = st, label = g$label, basis = g$basis, evidence_refs = g$evidence_refs,
      stringsAsFactors = FALSE)
  }
  d <- if (length(rows)) do.call(rbind, rows) else data.frame(policy_id = character(), requirement_id = character(), condition_kind = character(),
                                                              status = character(), label = character(), basis = character(), evidence_refs = character())
  list(requirements = d, summary = list(n_requirements = nrow(d), n_unmet = sum(d$status == "unmet"), n_unknown = sum(d$status == "unknown"),
       unmet = paste(unique(d$requirement_id[d$status == "unmet"]), collapse = ";")))
}

# ---- International interoperability -------------------------------------------------------------------------------
# ctx$partners: data frame (country, tech, stage, competitive_position) of the OTHER assessed economies in the trusted
# network for this technology (set by the IO layer). A country outside the network is not assessed.
ips_interop <- function(ctx, recs, intensity, onto) {
  io <- onto$methodology$interoperability
  ru <- onto$interop
  na_out <- function(cls) list(findings = NULL, summary = list(interop_class = cls, interop_label = io$classes[[cls]] %||% cls,
                                                               n_may_undermine = 0L, n_may_reinforce = 0L, n_conditional = 0L, strong_partners = ""))
  if (is.null(io) || !ctx$country %in% unlist(io$partner_set)) return(na_out("not_assessed"))
  if (!length(recs)) return(na_out("no_records"))
  pp <- ctx$partners
  strong <- unlist(io$strong_positions)
  pp <- if (is.null(pp) || !nrow(pp)) data.frame(country = character(), stage = character(), competitive_position = character()) else
    pp[pp$country != ctx$country & pp$competitive_position %in% strong, , drop = FALSE]
  here <- unique(pp$country[pp$stage == ctx$stage])
  k <- match(ctx$stage, IPS_CHAIN)
  up_st <- if (is.na(k) || k <= 1) character(0) else IPS_CHAIN[seq_len(k - 1)]
  up_st <- intersect(up_st, IPS_PRODUCING)
  up <- unique(pp$country[pp$stage %in% up_st])
  arch <- vapply(recs, function(r) r$instrument_archetype %||% NA_character_, character(1))
  pos <- ips_cell_position(ctx, onto)
  heavy <- !is.null(intensity) && !is.na(intensity) && intensity >= as.numeric(onto$methodology$support_intensity$patterns$thresholds$heavy_min)
  out <- list()
  for (i in seq_len(nrow(ru))) {
    r <- ru[i, ]
    if (!ips_stage_matches(ctx$stage, r$stages)) next
    js <- which(arch %in% ips_split_list(r$instruments))
    if (!length(js)) next
    partners <- switch(r$partner_condition, partner_strong_here = here, partner_strong_upstream = up,
                       partner_strong_here_or_upstream = union(here, up), any = "any", character(0))
    if (!length(partners)) next
    pt <- function(j) { e <- ips_evidence(recs[[j]], "partner_treatment"); if (is.null(e)) NA_character_ else as.character(e$value) }
    keep <- switch(r$own_condition,
      record_not_partner_inclusive = js[vapply(js, function(j) !identical(pt(j), "partner_inclusive"), logical(1))],
      own_lagging_heavy_support = if (isTRUE(pos %in% c("lagging", "absent")) && heavy) js else integer(0),
      no_content_rule_in_cell = if (!any(arch == "domestic_content_rule", na.rm = TRUE)) js else integer(0),
      record_target_unknown = js[vapply(js, function(j) is.na(pt(j)), logical(1))],
      any = js, integer(0))
    if (!length(keep)) next
    out[[length(out) + 1]] <- data.frame(effect = r$effect, rule_id = r$rule_id,
      policies = paste(vapply(recs[keep], `[[`, character(1), "policy_id"), collapse = ";"),
      partners = paste(partners, collapse = ";"), basis = r$basis, evidence_refs = r$evidence_refs, message = r$description,
      stringsAsFactors = FALSE)
  }
  fd <- if (length(out)) do.call(rbind, out) else NULL
  eff <- if (is.null(fd)) character(0) else fd$effect
  cls <- if (any(eff == "may_undermine") && any(eff == "may_reinforce")) "mixed" else if (any(eff == "may_undermine")) "may_undermine" else
    if (any(eff == "may_reinforce")) "may_reinforce" else if (length(eff)) "conditional" else "no_partner_interaction"
  list(findings = fd, summary = list(interop_class = cls, interop_label = io$classes[[cls]] %||% cls,
    n_may_undermine = sum(eff == "may_undermine"), n_may_reinforce = sum(eff == "may_reinforce"),
    n_conditional = sum(eff %in% c("alignment_dependent", "depends_on_target")), strong_partners = paste(sort(union(here, up)), collapse = ";")))
}
