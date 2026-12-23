# Portfolio allocation model: US empirical pilot assembly from existing repo outputs (pure; no IO).
# Reads nothing itself: scripts/56_build_portfolio_pilot_us.R passes in the parsed US brief facts
# (dashboard/country-memos/USA/brief.facts.json, 2 Dec 2026 release), the federal spending ledger and curated tables.

pm_fact <- function(x) if (is.null(x)) NA else if (is.list(x) && !is.null(x$v)) { v <- x$v; if (is.list(v)) paste(unlist(v), collapse = ";") else v } else NA

pm_quality_from_memo <- function(evidence, confidence) {
  e <- tolower(ifelse(is.na(evidence), "", evidence)); c <- tolower(ifelse(is.na(confidence), "", confidence))
  ifelse(e == "high" & c %in% c("high"), "high", ifelse(e %in% c("high", "medium") & c %in% c("high", "moderate"), "medium", ifelse(nzchar(e), "low", "none")))
}

# Capability table: AIB classification fields are OBSERVED repo outputs (status "observed": they are the Explorer's own
# outputs, not physical measurements); physical demand and baseline capacity are GAPS (trade shares are not capacity).
pm_pilot_capabilities <- function(facts, cmap) {
  rows <- lapply(seq_len(nrow(cmap)), function(i) {
    m <- cmap[i, ]; cell <- if (nzchar(m$cell)) facts$cells[[m$cell]] else NULL
    lay <- if (!is.null(cell) && nzchar(m$layer_id)) cell$layers[[m$layer_id]] else NULL
    f <- function(k) if (is.null(cell)) NA else pm_fact(cell[[k]])
    step_choice <- f("choice"); layer_choice <- if (is.null(lay)) NA else pm_fact(lay$choice)
    choice <- if (!is.na(layer_choice)) layer_choice else step_choice
    data.frame(
      capability_id = m$capability_id, label = m$label, family = m$family,
      tech_id = if (is.null(cell)) "" else f("tech"), stage_id = if (is.null(cell)) "" else f("stage_id"),
      aib_posture = ifelse(is.na(choice), "not in repo", choice), strategic_choice = ifelse(is.na(choice), "", choice),
      unit = "GAP: physical unit to be chosen per capability", evidence_quality = pm_quality_from_memo(f("evidence"), f("confidence")),
      param_status = "gap", source_ids = if (is.null(cell)) "EV-REPO-NOID" else "EV-REPO-BRIEF-USA-20261202",
      demand_target = NA_real_, baseline_domestic = NA_real_, baseline_partner = NA_real_, baseline_adversary = NA_real_,
      demand_sensitive = m$family %in% c("grid_equipment", "deployment"),
      cell = m$cell, layer_id = m$layer_id, step_choice = step_choice, layer_choice = layer_choice,
      prompt_rationale = m$prompt_rationale,
      named_layer_vs_step_conflict = !is.na(layer_choice) & !is.na(step_choice) & layer_choice != step_choice,
      fence = f("fence"), need = f("need"), siv = f("siv"), cp = f("cp"), us_world_supply_share = f("share"),
      china_share_of_us_imports = f("china_share"), coercive_import_share = f("coercive_import_share"),
      largest_coercive_world_share = f("coercive_top_share"), trusted_world_share = f("trusted_share"),
      import_dependence_pctile = f("import_dependence"), substitutability = f("substitutability"), reconstitution = f("reconstitution"),
      memo_evidence = f("evidence"), memo_confidence = f("confidence"), partners = f("partners"), aib_status = f("aib_status"),
      delivery_mode = f("delivery"), policy_priority = f("policy_priority"), alignment = f("alignment"),
      crosswalk_note = m$crosswalk_note, secondary_refs = m$secondary_refs, stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  out$classification_differs_from_prompt <- tolower(gsub("[^a-z]", "", tolower(out$prompt_rationale))) != gsub("_", "", tolower(out$strategic_choice)) &
    !grepl("enabler", tolower(out$prompt_rationale))
  out
}

# Existing-policy baseline per capability cell from the federal spending tracker's five ledgers (never summed across
# ledgers). Cells shared by several capabilities (batteries-refining: graphite + cathode) are flagged, not split.
pm_pilot_policy_baseline <- function(ledger, caps, hist_years = 2022:2025, fwd_years = 2026:2035) {
  ledger <- ledger[ledger$scope == "in", , drop = FALSE]
  ledger$amount <- as.numeric(ledger$amount); ledger$fiscal_year <- as.integer(ledger$fiscal_year)
  cells <- unique(caps[nzchar(caps$cell), c("cell", "tech_id", "stage_id")])
  share_n <- table(caps$cell[nzchar(caps$cell)])
  rows <- list()
  for (k in seq_len(nrow(cells))) {
    d <- ledger[ledger$tech == cells$tech_id[k] & ledger$stage == cells$stage_id[k], , drop = FALSE]
    if (!nrow(d)) next
    g <- unique(d[, c("ledger", "legislation", "archetype")])
    for (q in seq_len(nrow(g))) {
      x <- d[d$ledger == g$ledger[q] & d$legislation == g$legislation[q] & d$archetype == g$archetype[q], ]
      rows[[length(rows) + 1]] <- data.frame(
        cell = cells$cell[k], tech = cells$tech_id[k], stage = cells$stage_id[k], ledger = g$ledger[q], legislation = g$legislation[q],
        archetype = g$archetype[q],
        avg_fy2022_2025_usd = sum(x$amount[x$fiscal_year %in% hist_years]) / length(hist_years),
        total_fy2026_2035_usd = sum(x$amount[x$fiscal_year %in% fwd_years]),
        forward_basis = ifelse(g$ledger[q] %in% c("tax_expenditure_revenue_loss", "tax_expenditure_outlays"), "Treasury OTA projection (pre-P.L. 119-21 editions may overstate)", "no forward projection in ledger"),
        capabilities_sharing_cell = paste(caps$capability_id[caps$cell == cells$cell[k]], collapse = ";"),
        shared_cell = share_n[[cells$cell[k]]] > 1, legally_committed = NA, reformable = NA)
    }
  }
  out <- do.call(rbind, rows)
  out[order(out$cell, out$ledger, -out$avg_fy2022_2025_usd), ]
}

# Intervention skeleton in model schema: curated qualitative fields; every quantitative field a gap.
pm_pilot_interventions <- function(cur) {
  s <- pm_schema()$interventions
  out <- cur
  out$action <- "add"; out$geography <- "US (cluster: GAP)"; out$evidence_quality <- "low"; out$param_status <- "gap"
  for (cc in s$num) out[[cc]] <- NA_real_
  out$learning <- grepl("learning", cur$market_failure)
  out[, c(s$chr, s$num, s$lgl, "dependencies")]
}

# Material parameters, their importance to results and where they should come from.
pm_gap_catalogue <- function() {
  data.frame(
    parameter = c("demand_target", "baseline_domestic/partner/adversary", "gross_capacity", "additionality", "lead_time_years",
                  "grant / equity_gross / procurement", "loan_face + credit_subsidy_rate", "guarantee_exposure + expected_loss_rate",
                  "production_incentive_annual / tax_expenditure_annual", "price_floor_expected_annual / tail", "econ_benefit_pv",
                  "resource_cost_pv", "emissions_mt", "afford_pv", "partner_benefit_pv / partner_outside_pv", "institution_load / max_new_starts",
                  "disruption survival factors", "interaction effects (d_*)"),
    importance = c("high", "high", "high", "high", "medium", "high", "high", "medium", "high", "high", "high", "high", "medium", "medium",
                   "medium", "medium", "high", "medium"),
    readiness = c("estimate-from-repo", "estimate-from-repo", "estimate-from-repo", "external evidence", "external evidence",
                  "external evidence", "estimate-from-repo", "external evidence", "estimate-from-repo", "new research", "new research",
                  "new research", "external evidence", "new research", "new research", "expert judgement", "expert judgement", "new research"),
    recommended_source = c(
      "IEA WEO/Critical Minerals pathways (config/iea_pathways_map.yml), deployment_need.yml, USGS MCS 2026 apparent consumption",
      "GCIM mfg_ind_capacity (operational vs under construction vs announced, US rows), AIB aib_observed_supply.csv, USGS MCS; never trade shares alone",
      "GCIM capacity + company filings for representative plants; CM-FDI for partner plants",
      "Evidence register (Zwick-Mahon, Criscuolo et al., Gerarden) + pm_derive_intervention() with representative plant economics; validate vs CIM announced-to-operating conversion",
      "DOE Pathways to Commercial Liftoff reports; company disclosures; AIB reconstitution field as prior",
      "Agency budget justifications; DPA Title III award notices; USAspending awards (outputs/federal_spending/awards_classified.csv.gz)",
      "LPO conditional commitments (awards_classified loan_face_value / loan_subsidy_cost: observed subsidy rates by programme)",
      "OMB Federal Credit Supplement re-estimates; LPO portfolio history",
      "Treasury OTA (tax_expenditures.csv.gz) per-credit; statutory rates in IRC s.45X as amended (verify)",
      "Price-path scenarios (USGS/Benchmark/Fastmarkets prices - licence check) through pm_price_floor(); DoD-MP 2025 terms as precedent",
      "Disruption value-at-risk (strategic_position value_at_risk; AIB allied_trade_stress_test lost_usd) + spillover literature",
      "Representative plant capex/opex (DOE Liftoff, company filings) vs import parity prices",
      "Lifecycle intensities (IEA, GREET) x additional output; leakage from trade model",
      "Pass-through: BEA IO + transformer/grid cost studies; tariff incidence (Flaaen-Pierce, Fajgelbaum et al.)",
      "AIB allied_investment_partnerships.csv (host gains), partner budgets, CM-FDI, partnership_evidence/policy_evidence.csv status",
      "NEIS domestic policy research + agency interviews; IPS delivery pillar as prior",
      "AIB allied_trade_stress_test (shock_id x node) coverage; export-control ledger for coercion scenarios",
      "Package-level studies; default to no interaction unless evidenced (spec s8)"),
    stringsAsFactors = FALSE)
}
