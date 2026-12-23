# NEIS integration: what PAM tells the other modules (pure; no IO). A read-only export. Nothing upstream may read it as an input
# to a score, a choice or a PAM dataset (ni_check_edges, ni_check_no_feedback_read; tested).

ni_none <- function(x) if (is.null(x) || !length(x) || is.na(x[1])) NULL else x[1]
ni_feedback_capability <- function(id, ca, comp, tap, mt, gr, plant) {
  a <- ca[ca$pam_capability == id, ]; u <- comp[comp$plant == plant & comp$price_basis == "untariffed", ]; t <- tap[tap$plant == plant & tap$price_basis == "untariffed", ]; m <- mt[mt$pam_capability == id & mt$plant == mt$plant[mt$pam_capability == id][1], ]
  s <- m[m$reaches_even_odds, ]; best <- if (nrow(s)) s[order(s$cost_used_m), ][1, ] else NULL; e <- u[u$learning_case == "evidence_only", ]
  list(pam_capability = id, label = a$label, plant = e$plant_label, explorer_choice = a$choice,
    commercial_competitiveness = list(basis = "Untariffed prices, no federal support, first plant", unit = e$unit, market_price = e$market, full_cost = e$full_cost_first, gap_share = e$full_cost_first / e$market - 1, reading_low = a$reading_worst, reading_high = a$reading_best),
    residual_investment_gap = list(chance_built_with_45x = m$chance_with_45x[1], cheapest_tool_reaching_even_odds = ni_none(best$tool_label), federal_cost_per_plant_usd_m = ni_none(best$cost_used_m), cost_basis = ni_none(best$cost_basis), legal_reading = ni_none(best$reading), last_signing_year = ni_none(best$last_signing_year)),
    capability_potential = list(us_plants_running = a$us_plants_running, new_to_us = a$us_plants_running == 0, room_for_new_plants_2035 = a$room_new_us_plants, chance_running_cost_covered = a$chance_running_cost_covered, after_support_evidence_only = a$after_support_evidence, after_support_pam_learning = a$after_support_model,
      support_needed_8th_plant_evidence_only = t$gap_8th[t$learning_case == "evidence_only"], support_needed_8th_plant_pam_learning = t$gap_8th[t$learning_case == "model_central"], basis = "A cost test, not an observation of plants after support ended"),
    security = list(share_kept_in_cutoff_2035_no_new_policy = a$covered_no_policy, same_with_low_allied_graphite = a$covered_no_policy_low_graphite, same_with_partner_precursor_counted_once = a$covered_no_policy_precursor_once, note = "Upper bound: steps outside PAM are assumed to hold"),
    policy = list(legal_finding = a$legal_finding, last_signing_year = a$last_signing_year, legal_review = "none"), evidence_gaps = gr$id[vapply(strsplit(gr$capabilities, ";"), function(x) id %in% x, logical(1))])
}
ni_feedback <- function(ca, comp, tap, mt, gr, obj, hva, reforms, law, plants_main, meta, requests) {
  ob <- function(d) lapply(split(d, seq_len(nrow(d))), as.list)
  c(meta, list(capabilities = lapply(ca$pam_capability, function(id) ni_feedback_capability(id, ca, comp, tap, mt, gr, plants_main[[id]])),
    policy_effectiveness = unname(ob(obj[, c("case", "portfolio", "security_cells_kept", "capability_us_plants", "fiscal_pv", "resource_pv", "investment_induced", "investment_anyway", "odds_fiscal_low", "odds_fiscal_high", "odds_shared_low", "odds_shared_high", "odds_resource_low", "odds_resource_high")])),
    existing_law = unname(ob(law[, c("case", "label", "portfolio", "status", "cells_kept", "fiscal_pv")])), domestic_vs_allied = unname(ob(hva)), institutional_reforms = unname(ob(reforms[, c("pam_kind", "label", "pam_status", "legal_finding", "power_end", "money_end", "last_signing_year", "change_needed")])), requests = requests))
}
# The short copy the Explorer shows: one entry per step, filed under the Explorer's own cell and layer. Shown, never scored.
#   fb: a feedback release, as written or as read back; chain: chain.yml capabilities
ni_explorer_copy <- function(fb, chain) {
  r <- function(x) if (is.null(x) || is.na(x)) NULL else signif(x, 4)
  st <- lapply(fb$capabilities, function(k) { x <- chain[[k$pam_capability]]; co <- k$commercial_competitiveness; g <- k$residual_investment_gap; p <- k$capability_potential
    list(id = k$pam_capability, label = if (startsWith(k$plant, k$label)) k$plant else k$label, cell = x$aib_cell, layer = x$aib_layer, unit = co$unit, market_price = r(co$market_price), full_cost = r(co$full_cost), gap_share = r(co$gap_share),
      reading_low = co$reading_low, reading_high = co$reading_high, chance_built = r(g$chance_built_with_45x), tool = g$cheapest_tool_reaching_even_odds, tool_cost_usd_m = r(g$federal_cost_per_plant_usd_m), tool_legal = g$legal_reading, us_plants_running = p$us_plants_running,
      after_support = p$after_support_evidence_only, after_support_with_learning = p$after_support_pam_learning, chance_running = r(p$chance_running_cost_covered), kept_in_cutoff = r(k$security$share_kept_in_cutoff_2035_no_new_policy), kept_in_cutoff_low = r(k$security$same_with_low_allied_graphite), kept_in_cutoff_once = r(k$security$same_with_partner_precursor_counted_once), last_signing_year = ni_or(g$last_signing_year, k$policy$last_signing_year)) })
  list(schema = "neis-pam-feedback-explorer/0.2.0", release_id = fb$release_id, explorer_release = fb$explorer_release, iso3 = fb$country, technology = fb$technology, status = fb$status, steps = st)
}

# Files that read a downstream result of this integration. Upstream files may not mention the integration at all; those in `allowed`
# (script 61 reads the links) and the integration's own scripts may, but not a later step's folder, however the path is written.
ni_check_no_feedback_read <- function(texts, stages = c("feedback", "assessment", "portfolios", "pam_faults"), allowed = names(texts)) {
  any_rx <- "neis_integration|portfolio-feedback|portfolioFeedback|useFeedbackSteps|neis-pam-feedback|us_battery_assessment"; s <- paste(stages, collapse = "|"); rx <- c(paste0("neis_integration.{0,120}[/\"'](", s, ")[/\"']"), paste0("[/\"'](", s, ")(/[^\"']*)?[\"']"), "ni_out\\(\\)", if ("feedback" %in% stages) c("portfolio-feedback", "neis-pam-feedback", "feedback/(current|index|releases)"))
  hit <- vapply(names(texts), function(n) grepl(if (n %in% allowed) paste(rx, collapse = "|") else any_rx, paste(texts[[n]], collapse = " "), useBytes = TRUE), logical(1)); names(texts)[hit]
}
