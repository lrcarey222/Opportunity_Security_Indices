# NEIS integration: what PAM tells the other modules (pure; no IO). A read-only export. Nothing upstream may read it as an input
# to a score, a choice or a PAM dataset (ni_check_edges, ni_check_no_feedback_read; tested).

ni_none <- function(x) if (is.null(x) || !length(x) || is.na(x[1])) NULL else x[1]
ni_feedback_capability <- function(id, ca, comp, tap, mt, gr, plant) {
  a <- ca[ca$pam_capability == id, ]; u <- comp[comp$plant == plant & comp$price_basis == "untariffed", ]; t <- tap[tap$plant == plant & tap$price_basis == "untariffed", ]; m <- mt[mt$pam_capability == id & mt$plant == mt$plant[mt$pam_capability == id][1], ]
  s <- m[m$reaches_even_odds, ]; best <- if (nrow(s)) s[order(s$cost_used_m), ][1, ] else NULL; e <- u[u$learning_case == "evidence_only", ]
  list(pam_capability = id, label = a$label, explorer_choice = a$choice,
    commercial_competitiveness = list(basis = "Untariffed prices, no federal support", unit = e$unit, market_price = e$market, full_cost = e$full_cost_first, gap_share = e$full_cost_first / e$market - 1, reading_low = a$reading_worst, reading_high = a$reading_best),
    residual_investment_gap = list(chance_built_with_45x = m$chance_with_45x[1], cheapest_tool_reaching_even_odds = ni_none(best$tool_label), federal_cost_per_plant_usd_m = ni_none(best$cost_used_m), cost_basis = ni_none(best$cost_basis), legal_reading = ni_none(best$reading)),
    capability_potential = list(us_plants_running = a$us_plants_running, new_to_us = a$us_plants_running == 0, after_support_evidence_only = a$after_support_evidence, after_support_pam_learning = a$after_support_model,
      support_needed_8th_plant_evidence_only = t$gap_8th[t$learning_case == "evidence_only"], support_needed_8th_plant_pam_learning = t$gap_8th[t$learning_case == "model_central"], basis = "A cost test, not an observation of plants after support ended"),
    security = list(share_kept_in_cutoff_2035_no_new_policy = a$covered_no_policy, same_with_low_allied_graphite = a$covered_no_policy_low_graphite, note = "Upper bound: steps outside PAM are assumed to hold"),
    policy = list(legal_finding = a$legal_finding, last_signing_year = a$last_signing_year, legal_review = "none"), evidence_gaps = gr$id[vapply(strsplit(gr$capabilities, ";"), function(x) id %in% x, logical(1))])
}
ni_feedback <- function(ca, comp, tap, mt, gr, obj, hva, reforms, plants_main, meta, requests) {
  ob <- function(d) lapply(split(d, seq_len(nrow(d))), as.list)
  c(meta, list(capabilities = lapply(ca$pam_capability, function(id) ni_feedback_capability(id, ca, comp, tap, mt, gr, plants_main[[id]])),
    policy_effectiveness = unname(ob(obj[, c("case", "portfolio", "security_cells_kept", "capability_us_plants", "fiscal_pv", "resource_pv", "investment_induced", "investment_anyway", "odds_resource_low", "odds_resource_high")])),
    domestic_vs_allied = unname(ob(hva)), institutional_reforms = unname(ob(reforms[, c("pam_kind", "label", "pam_status", "legal_finding", "last_signing_year", "change_needed")])), requests = requests))
}
# no upstream script or config may mention the feedback folder
ni_check_no_feedback_read <- function(texts) { hit <- vapply(texts, function(x) any(grepl("neis_integration/[^ ]*feedback|\"feedback\"|feedback/current", x)), logical(1)); names(texts)[hit] }
