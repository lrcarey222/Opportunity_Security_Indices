# Institutional Atlas: query presets (pure). Each returns a data frame with the evidence trail (program ids, basis,
# sources). Results describe formal authority and documented use; they do not judge adequacy.

IA_FINANCING_FORMS <- c("grant", "tax_credit", "tax_other", "direct_loan", "loan_guarantee", "insurance", "equity",
                        "procurement", "stockpile_purchase", "capacity_contract")
IA_DEMAND_INSTRUMENTS <- c("demand_mandate", "government_procurement", "advance_market_commitment", "long_term_offtake",
                           "price_floor_cfd", "performance_standard", "enabling_infrastructure")

ia_q_program_cells <- function(comp, sector = NULL, techs = NULL, stages = NULL, include_observed = FALSE, observed = NULL) {
  s <- comp$program_sector_all
  if (include_observed && !is.null(observed) && nrow(observed)) {
    o <- observed[intersect(names(observed), names(s))]; for (c in setdiff(names(s), names(o))) o[[c]] <- NA
    s <- rbind(s, o[names(s)])
  }
  s <- ia_explode_sectors(s, comp$sectors)
  keep <- rep(TRUE, nrow(s))
  if (!is.null(sector)) keep <- keep & s$sector %in% sector
  if (!is.null(techs)) keep <- keep & s$tech %in% techs
  if (!is.null(stages)) keep <- keep & (s$stage %in% c(stages, "All") | is.na(s$stage))
  s[keep, ]
}

ia_q_roles <- function(comp, programs, roles = NULL) {
  r <- comp$xw$institution_program_role
  r <- r[r$program_id %in% programs & r$actor_type == "institution", ]
  if (!is.null(roles)) r <- r[r$role %in% roles, ]
  r
}

ia_q_summarise <- function(cells, roles, comp, extra = NULL) {
  if (!nrow(cells) || !nrow(roles)) return(data.frame())
  m <- merge(roles[c("actor_id", "program_id", "role")], unique(cells[c("program_id", "basis", "coverage_type")]), by = "program_id")
  if (!is.null(extra)) m <- merge(m, extra, by = "program_id")
  pr <- comp$registries$programs[c("program_id", "name", "implementation_status", "financial_forms")]
  m <- merge(m, pr, by = "program_id", all.x = TRUE)
  inst <- comp$registries$institutions[c("institution_id", "name")]; names(inst) <- c("actor_id", "institution_name")
  m <- merge(m, inst, by = "actor_id", all.x = TRUE)
  agg <- do.call(rbind, lapply(split(m, m$actor_id), function(d) data.frame(
    institution_id = d$actor_id[1], institution_name = d$institution_name[1],
    roles = ia_collapse(d$role), n_programs = length(unique(d$program_id)),
    programs = ia_collapse(paste0(d$program_id, " [", d$implementation_status, "]")),
    bases = ia_collapse(d$basis), stringsAsFactors = FALSE)))
  agg[order(-agg$n_programs, agg$institution_id), ]
}

ia_query_preset <- function(name, comp, observed = NULL, fiscal = NULL) {
  P <- comp$registries$programs
  forms_of <- function(ids) { f <- P$financial_forms[match(ids, P$program_id)]; f }
  switch(name,
    critical_minerals_processing_finance = {
      cells <- ia_q_program_cells(comp, sector = "critical_minerals", stages = "Refining", include_observed = TRUE, observed = observed)
      fin <- unique(cells$program_id)
      fin <- fin[vapply(fin, function(p) any(ia_vals(forms_of(p)) %in% IA_FINANCING_FORMS), logical(1))]
      ia_q_summarise(cells[cells$program_id %in% fin, ], ia_q_roles(comp, fin, comp$country$finance_query_roles %||% c("financier", "administrator", "allocator", "purchaser")), comp)
    },
    transformer_authorities = {
      cells <- ia_q_program_cells(comp, techs = "Electric Grid", stages = c("Refining", "Components", "Assembly"))
      nodes <- comp$program_sector_all
      tr <- unique(c(cells$program_id, nodes$program_id[grepl("transformer|goes|electrical-steel", nodes$node_id %||% "", ignore.case = TRUE)]))
      pa <- comp$xw$program_authority[comp$xw$program_authority$program_id %in% tr, ]
      if (!nrow(pa)) return(data.frame())
      a <- comp$registries$authorities[c("authority_id", "title", "citation", "legal_status", "authority_type")]
      bas <- unique(cells[c("program_id", "basis")])
      m <- merge(merge(pa[c("program_id", "authority_id")], a, by = "authority_id", all.x = TRUE), bas, by = "program_id", all.x = TRUE)
      do.call(rbind, lapply(split(m, m$authority_id), function(d) data.frame(
        authority_id = d$authority_id[1], title = d$title[1], citation = d$citation[1], legal_status = d$legal_status[1],
        authority_type = d$authority_type[1], programs = ia_collapse(d$program_id), bases = ia_collapse(d$basis), stringsAsFactors = FALSE)))
    },
    ev_demand_side = {
      cells <- ia_q_program_cells(comp, techs = "Electric Vehicles")
      pi <- comp$xw$program_instrument
      dem <- unique(c(pi$program_id[pi$instrument_id %in% IA_DEMAND_INSTRUMENTS], cells$program_id[cells$stage == "Deployment"]))
      dem <- intersect(dem, cells$program_id)
      ia_q_summarise(cells[cells$program_id %in% dem, ], ia_q_roles(comp, dem, IA_DELIVERY_ROLES), comp)
    },
    nuclear_manufacturing_committees = {
      cells <- ia_q_program_cells(comp, techs = "Nuclear", stages = c("Refining", "Components", "Assembly"))
      progs <- unique(cells$program_id)
      pa <- comp$xw$program_authority[comp$xw$program_authority$program_id %in% progs, c("program_id", "authority_id")]
      ac <- comp$xw$authority_committee
      m <- merge(pa, ac[c("authority_id", "committee_id", "jurisdiction_basis", "rule_citation")], by = "authority_id")
      pi <- comp$xw$program_instrument[c("program_id", "instrument_id")]
      m <- merge(m, pi, by = "program_id", all.x = TRUE)
      if (!nrow(m)) return(data.frame())
      cm <- unique(comp$registries$committees[c("committee_id", "name", "chamber")])
      m <- merge(m, cm[!duplicated(cm$committee_id), ], by = "committee_id", all.x = TRUE)
      do.call(rbind, lapply(split(m, m$committee_id), function(d) data.frame(
        committee_id = d$committee_id[1], committee = d$name[1], chamber = d$chamber[1],
        bases = ia_collapse(d$jurisdiction_basis), instruments = ia_collapse(d$instrument_id),
        authorities = ia_collapse(d$authority_id), programs = ia_collapse(d$program_id), stringsAsFactors = FALSE)))
    },
    authorized_not_funded = {
      if (!"status_note" %in% names(P)) P$status_note <- NA_character_
      st <- P[P$implementation_status %in% "authorized_not_funded", c("program_id", "name", "implementation_status", "status_note")]
      st$basis <- rep("implementation_status = authorized_not_funded", nrow(st))
      rf <- comp$registry_funding
      if (!is.null(rf) && nrow(rf)) {
        au <- unique(rf$program_id[rf$fiscal_measure == "authorized"])
        apx <- unique(rf$program_id[rf$fiscal_measure %in% c("appropriated", "loan_authority")])
        # a program paid from a multi-year fund is funded when that fund's appropriation is recorded under any program
        pb <- comp$xw$program_budget_account; ac <- comp$registries$accounts
        if (!is.null(pb) && nrow(pb) && !is.null(ac) && nrow(ac)) {
          fund <- intersect(ac$account_id[ac$funding_type %in% "multi_year_fund"], rf$account_id[rf$fiscal_measure == "appropriated"])
          apx <- union(apx, pb$program_id[pb$account_id %in% fund])
        }
        # vocab country$account_link_means_funded: a linked budget line or fund pays for the program although no program amount is published
        if (isTRUE(comp$country$account_link_means_funded) && !is.null(pb) && nrow(pb)) apx <- union(apx, pb$program_id[pb$relation %in% "funds"])
        extra <- setdiff(setdiff(au, apx), st$program_id)
        if (length(extra)) {
          e <- P[P$program_id %in% extra, c("program_id", "name", "implementation_status", "status_note")]
          e$basis <- "authorization recorded in the registry, no appropriation recorded (may be incomplete)"
          st <- rbind(st, e)
        }
      }
      st
    },
    funded_limited_observed = {
      if (is.null(fiscal) || !nrow(fiscal)) return(data.frame())
      act <- P$program_id[P$implementation_status %in% c("active", "closed_to_new_awards", "funded_not_launched")]
      f <- fiscal[fiscal$program_id %in% act & !fiscal$shared, ]
      approp <- comp$registry_funding
      ap <- if (!is.null(approp) && nrow(approp)) ia_agg(amount ~ program_id, data = approp[approp$fiscal_measure == "appropriated" & !is.na(approp$amount), ], FUN = sum) else data.frame(program_id = character(), amount = numeric())
      names(ap)[2] <- "appropriated_registry_usd"
      ob <- if (nrow(f)) ia_agg(amount ~ program_id + fiscal_measure, data = f[f$fiscal_measure %in% c("obligated", "outlaid"), ], FUN = sum) else NULL
      ob_w <- if (!is.null(ob) && nrow(ob)) stats::reshape(ob, idvar = "program_id", timevar = "fiscal_measure", direction = "wide") else data.frame(program_id = character())
      m <- merge(ap, ob_w, by = "program_id", all.x = TRUE)
      for (c in c("amount.obligated", "amount.outlaid")) if (!c %in% names(m)) m[[c]] <- NA_real_
      m$outlay_to_appropriation <- round(m$amount.outlaid / m$appropriated_registry_usd, 3)
      m$note <- "Descriptive ratio of tracker outlays (FY2018-FY2025, account lines linked to the program) to appropriations recorded in the Atlas registry; periods differ and linkage is partial - a low ratio is not evidence of non-delivery"
      if (!identical((comp$country %||% list(iso3 = "USA"))$iso3, "USA")) {
        # country ledgers: later budget years have had no time to be used, rescissions reduce what was available, and much of
        # the support is loans, equity or guarantees rather than payments; those are shown beside the budget, never added
        yr <- as.integer(substr(comp$vocab$as_of, 1, 4))
        fy <- suppressWarnings(as.integer(sub("^\\D*(\\d{4}).*$", "\\1", approp$period)))
        use <- approp[!is.na(approp$amount) & (is.na(fy) | fy <= yr) & approp$fiscal_measure %in% c("appropriated", "rescinded"), ]
        use$amount <- ifelse(use$fiscal_measure == "rescinded", -abs(use$amount), use$amount)
        net <- if (nrow(use)) tapply(use$amount, use$program_id, sum) else numeric()
        m$appropriated_registry_usd <- as.numeric(net[m$program_id])
        m <- m[!is.na(m$appropriated_registry_usd), ]
        for (x in c("loan_principal", "equity_exposure", "guarantee_exposure")) {
          g <- f[f$fiscal_measure == x, ]; s <- if (nrow(g)) tapply(g$amount, g$program_id, sum) else numeric()
          m[[x]] <- as.numeric(s[m$program_id]); if (!length(s)) m[[x]] <- NA_real_
        }
        m$outlay_to_appropriation <- round(m$amount.outlaid / m$appropriated_registry_usd, 3)
        m <- m[c(setdiff(names(m), "note"), "note")]
        m$note <- sprintf("Budget lines recorded up to %d, net of recorded cuts, beside ledger awards for the same program. Budget lines, commitments, payments and exposure are different measures and are not added; blank means not recorded, not zero.", yr)
        if (!is.null(comp$country$limited_query_note)) m$note <- paste(m$note, comp$country$limited_query_note)
        names(m)[names(m) == "appropriated_registry_usd"] <- "appropriated_registry"
      }
      m[order(m$outlay_to_appropriation), ]
    },
    battery_multi_stage_agencies = {
      cells <- ia_q_program_cells(comp, techs = "Batteries")
      r <- ia_q_roles(comp, unique(cells$program_id), IA_DELIVERY_ROLES)
      m <- merge(r[c("actor_id", "program_id", "role")], unique(cells[c("program_id", "stage", "basis")]), by = "program_id")
      if (!nrow(m)) return(data.frame())
      out <- do.call(rbind, lapply(split(m, m$actor_id), function(d) data.frame(
        institution_id = d$actor_id[1], n_stages = length(unique(d$stage[!is.na(d$stage) & d$stage != "All"])),
        stages = ia_collapse(d$stage), roles = ia_collapse(d$role), programs = ia_collapse(d$program_id),
        bases = ia_collapse(d$basis), stringsAsFactors = FALSE)))
      out[out$n_stages >= 2, ][order(-out$n_stages[out$n_stages >= 2]), ]
    },
    international_investment = {
      I <- comp$registries$institutions
      fx <- c("export_finance", "development_finance", "investment_screening", "critical_minerals_agreement", "trusted_sourcing")
      by_fn <- I$institution_id[vapply(I$international_functions, function(x) any(ia_vals(x) %in% fx), logical(1))]
      fp <- P$program_id[P$geographic_scope %in% c("domestic_and_foreign", "foreign_only")]
      r <- ia_q_roles(comp, fp, IA_DELIVERY_ROLES)
      ids <- unique(c(by_fn, r$actor_id))
      d <- I[I$institution_id %in% ids, c("institution_id", "name", "international_functions", "operational_status")]
      d$foreign_eligible_programs <- vapply(d$institution_id, function(i) ia_collapse(r$program_id[r$actor_id == i]), "")
      d
    },
    stop("Unknown preset: ", name))
}

IA_QUERY_PRESETS <- c(
  critical_minerals_processing_finance = "Which federal institutions can provide financing for critical-minerals processing?",
  transformer_authorities = "Which statutory authorities permit government intervention in transformer supply chains?",
  ev_demand_side = "Which institutions administer demand-side policies for EVs?",
  nuclear_manufacturing_committees = "Which congressional committees have jurisdiction over the instruments relevant to nuclear manufacturing?",
  authorized_not_funded = "Which programs have been authorized but not funded?",
  funded_limited_observed = "Which instruments have active funding but limited observed deployment?",
  battery_multi_stage_agencies = "Which agencies have responsibilities across multiple stages of a battery supply chain?",
  international_investment = "Which institutions support international industrial investment?"
)
