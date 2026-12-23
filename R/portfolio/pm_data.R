# Portfolio allocation model: data schema and validation (pure; no IO).
#
# A dataset is a named list of data frames, one per table in pm_schema(). Scripts read CSVs into that list
# (scripts/55_build_portfolio_model.R); everything in R/portfolio/ works on the list in memory.
# See docs/portfolio/PORTFOLIO_MODEL_SPEC.md section 7 for the meaning of every column.

pm_status_levels <- c("observed", "estimated", "expert-assessed", "illustrative", "synthetic", "gap")
pm_quality_levels <- c("high", "medium", "low", "none")
pm_delivery_levels <- c("domestic", "partner", "joint", "stockpile", "sourcing", "baseline")
pm_env_levels <- c("existing", "incremental", "comprehensive")

# Required columns per table. Columns marked numeric are coerced; NA is allowed only where the spec says so.
pm_schema <- function() {
  list(
    capabilities = list(
      chr = c("capability_id", "label", "family", "tech_id", "stage_id", "aib_posture", "strategic_choice", "unit",
              "evidence_quality", "param_status", "source_ids"),
      num = c("demand_target", "baseline_domestic", "baseline_partner", "baseline_adversary"),
      lgl = c("demand_sensitive")
    ),
    interventions = list(
      chr = c("intervention_id", "label", "capability_id", "project_id", "action", "instruments", "delivery",
              "partner_country", "strategic_objective", "market_failure", "barrier", "geography", "institution",
              "authority", "authority_status", "exclusive_group", "evidence_quality", "param_status", "source_ids",
              "review_exit"),
      num = c("earliest_start", "lead_time_years", "ramp_years", "life_years", "support_years", "gross_capacity",
              "additionality", "additionality_low", "additionality_high",
              "grant", "equity_gross", "equity_recovery_rate", "loan_face", "credit_subsidy_rate",
              "guarantee_exposure", "expected_loss_rate", "production_incentive_annual",
              "price_floor_expected_annual", "price_floor_tail_annual", "tax_expenditure_annual",
              "procurement_incremental_annual", "admin_annual", "tariff_revenue_annual",
              "econ_benefit_pv", "resource_cost_pv", "emissions_mt", "jobs", "afford_pv", "competitive_share",
              "partner_benefit_pv", "partner_fiscal_pv", "partner_outside_pv", "partner_credibility",
              "n_tranches", "tranche_decay", "institution_load"),
      lgl = c("learning")
    ),
    interactions = list(
      chr = c("interaction_id", "a", "b", "type", "capability_id", "evidence_quality", "param_status", "note"),
      num = c("d_capacity", "d_econ_pv", "d_emissions", "d_afford_pv")
    ),
    prerequisites = list(
      chr = c("intervention_id", "requires_any", "type", "note"),
      num = c("min_lag_years"),
      lgl = c("baseline_satisfied")
    ),
    gateways = list(
      chr = c("intervention_id", "capability_id", "note"),
      num = c("min_trusted_share")
    ),
    resources = list(chr = c("resource_id", "label", "unit"), num = c("year", "available")),
    resource_use = list(chr = c("intervention_id", "resource_id"), num = c("use", "supply")),
    institutions = list(chr = c("institution_id", "env"), num = c("max_new_starts", "max_load")),
    disruptions = list(chr = c("disruption_id", "capability_id", "source_class", "note"), num = c("survival")),
    compacts = list(
      chr = c("compact_id", "partner_country", "members", "note"),
      num = c("coordination_cost_pv", "coordination_fiscal_annual", "partner_outside_pv")
    ),
    # supply-chain links (optional): one unit of `downstream` needs `intensity` units of `input`; partner makers of
    # `downstream` take `partner_china_share` of that input from the adversary (embedded content)
    chain_links = list(
      chr = c("link_id", "downstream", "input", "note"),
      num = c("intensity", "partner_china_share")
    ),
    # outcome parameters (optional): key x capability ("*" = all). Keys used by pm_outcomes(): deploy_avoided_mt_per_unit,
    # forgone_share, disruption_years, construction_job_years_per_usd_m
    outcome_params = list(chr = c("key", "capability_id", "note"), num = c("value"))
  )
}

pm_empty_table <- function(table) {
  s <- pm_schema()[[table]]
  cols <- c(s$chr, s$num, s$lgl)
  as.data.frame(stats::setNames(replicate(length(cols), logical(0), simplify = FALSE), cols))
}

# Coerce column types per the schema and fill optional tables with empty frames. Returns the dataset.
pm_coerce <- function(data) {
  sch <- pm_schema()
  for (tb in names(sch)) {
    d <- data[[tb]]
    if (is.null(d)) { data[[tb]] <- pm_empty_table(tb); next }
    if (tb == "interventions" && !"tranche_cost_mult" %in% names(d)) d$tranche_cost_mult <- ""   # optional column
    if (tb == "interventions") d$tax_years <- if ("tax_years" %in% names(d)) suppressWarnings(as.numeric(d$tax_years)) else rep(NA_real_, nrow(d))   # optional: years of tax expenditure
    if (tb == "interventions") for (cc in c("investment", "investment_private")) d[[cc]] <- if (cc %in% names(d)) suppressWarnings(as.numeric(d[[cc]])) else rep(NA_real_, nrow(d))   # optional: expected capex ($m) per tranche
    # optional: last year in which the legal power behind the row can still be used (binds only when the scenario sets
    # institutional$enforce_end_dates; filled from the Institutional Atlas by scripts/61 --institutions)
    if (tb == "interventions") d$authority_ends <- if ("authority_ends" %in% names(d)) suppressWarnings(as.numeric(d$authority_ends)) else rep(NA_real_, nrow(d))
    # optional: second wave of a programme (pm_follow_on_rows): base intervention, plants it must have finished, plant limit for both
    if (tb == "interventions" && !"by_start" %in% names(d)) d$by_start <- ""   # optional: values that change with the start year
    if (tb == "interventions") d$by_start[is.na(d$by_start)] <- ""
    if (tb == "interventions" && !"follows" %in% names(d)) d$follows <- ""
    if (tb == "interventions") d$follows[is.na(d$follows)] <- ""
    if (tb == "interventions") for (cc in c("follows_min_plants", "follows_max_total")) d[[cc]] <- if (cc %in% names(d)) suppressWarnings(as.numeric(d[[cc]])) else rep(NA_real_, nrow(d))
    if (tb == "interventions" && !"investment_mult" %in% names(d)) d$investment_mult <- ""   # optional: per-tranche capex multipliers (learning)
    if (tb == "interventions" && !"competitive_by_tranche" %in% names(d)) d$competitive_by_tranche <- ""   # optional: per-tranche competitive share
    if (tb == "interventions") d$competitive_by_tranche[is.na(d$competitive_by_tranche)] <- ""
    if (tb == "capabilities") d$baseline_scales_with_demand <- if ("baseline_scales_with_demand" %in% names(d))
      toupper(as.character(d$baseline_scales_with_demand)) %in% c("TRUE", "T", "1") else rep(FALSE, nrow(d))   # optional column
    s <- sch[[tb]]
    for (cc in s$chr) if (cc %in% names(d)) d[[cc]] <- ifelse(is.na(d[[cc]]), "", as.character(d[[cc]]))
    for (cc in s$num) if (cc %in% names(d)) d[[cc]] <- suppressWarnings(as.numeric(d[[cc]]))
    for (cc in s$lgl) if (cc %in% names(d)) d[[cc]] <- toupper(as.character(d[[cc]])) %in% c("TRUE", "T", "1", "YES")
    data[[tb]] <- d
  }
  data
}

# Validate a coerced dataset. Returns a data frame of problems (table, id, problem); zero rows means valid.
# `require_complete = TRUE` additionally flags missing numeric parameters on interventions, which is how an
# empirical pilot reports gaps instead of silently running on invented numbers.
pm_validate <- function(data, require_complete = TRUE) {
  sch <- pm_schema()
  probs <- list()
  add <- function(tb, id, msg) probs[[length(probs) + 1]] <<- data.frame(table = tb, id = id, problem = msg)
  for (tb in names(sch)) {
    d <- data[[tb]]
    miss <- setdiff(unlist(sch[[tb]]), names(d))
    if (length(miss)) add(tb, "", paste("missing columns:", paste(miss, collapse = ", ")))
  }
  if (length(probs)) return(do.call(rbind, probs))
  cap <- data$capabilities; iv <- data$interventions
  if (anyDuplicated(cap$capability_id)) add("capabilities", cap$capability_id[duplicated(cap$capability_id)][1], "duplicate id")
  if (anyDuplicated(iv$intervention_id)) add("interventions", iv$intervention_id[duplicated(iv$intervention_id)][1], "duplicate id")
  bad <- !iv$capability_id %in% cap$capability_id
  for (i in which(bad)) add("interventions", iv$intervention_id[i], paste("unknown capability", iv$capability_id[i]))
  for (i in which(!iv$delivery %in% pm_delivery_levels)) add("interventions", iv$intervention_id[i], paste("bad delivery", iv$delivery[i]))
  for (i in which(!iv$authority_status %in% pm_env_levels)) add("interventions", iv$intervention_id[i], paste("bad authority_status", iv$authority_status[i]))
  for (i in which(!iv$action %in% c("add", "discontinue"))) add("interventions", iv$intervention_id[i], paste("bad action", iv$action[i]))
  for (tb in c("capabilities", "interventions", "interactions")) {
    d <- data[[tb]]
    if (!nrow(d)) next
    idc <- names(d)[1]
    for (i in which(!d$param_status %in% pm_status_levels)) add(tb, d[[idc]][i], paste("bad param_status", d$param_status[i]))
    for (i in which(!d$evidence_quality %in% pm_quality_levels)) add(tb, d[[idc]][i], paste("bad evidence_quality", d$evidence_quality[i]))
  }
  ids <- iv$intervention_id
  fo <- if (is.null(iv$follows)) integer(0) else which(nzchar(iv$follows))
  for (i in fo) if (!iv$follows[i] %in% ids || is.na(iv$follows_min_plants[i]) || is.na(iv$follows_max_total[i])) add("interventions", iv$intervention_id[i], "follows needs a known intervention, follows_min_plants and follows_max_total")
  chk_ref <- function(tb, col) {
    d <- data[[tb]]
    for (i in seq_len(nrow(d))) for (x in strsplit(d[[col]][i], ";", fixed = TRUE)[[1]]) {
      x <- trimws(x); if (nzchar(x) && !x %in% ids) add(tb, d[[1]][i], paste("unknown intervention", x))
    }
  }
  chk_ref("interactions", "a"); chk_ref("interactions", "b"); chk_ref("prerequisites", "intervention_id")
  chk_ref("prerequisites", "requires_any"); chk_ref("gateways", "intervention_id"); chk_ref("resource_use", "intervention_id")
  chk_ref("compacts", "members")
  for (i in which(!data$interactions$type %in% c("complement", "conflict", "shared_infrastructure", "learning", "substitute_partial"))) {
    add("interactions", data$interactions$interaction_id[i], paste("bad type", data$interactions$type[i]))
  }
  ln <- data$chain_links
  if (!is.null(ln) && nrow(ln)) {
    for (i in which(!ln$downstream %in% cap$capability_id | !ln$input %in% cap$capability_id)) add("chain_links", ln$link_id[i], "unknown capability")
    for (i in which(is.na(ln$intensity) | ln$intensity <= 0)) add("chain_links", ln$link_id[i], "intensity must be > 0")
    for (i in which(is.na(ln$partner_china_share) | ln$partner_china_share < 0 | ln$partner_china_share > 1)) add("chain_links", ln$link_id[i], "partner_china_share outside [0, 1]")
    if (anyDuplicated(paste(ln$downstream, ln$input))) add("chain_links", "", "duplicate downstream-input pair")
    if (length(pm_chain_order(ln)) < length(unique(c(ln$downstream, ln$input)))) add("chain_links", "", "links contain a cycle")
  }
  if (any(!data$disruptions$survival >= 0 | !data$disruptions$survival <= 1, na.rm = TRUE)) add("disruptions", "", "survival outside [0, 1]")
  rng <- c("additionality", "additionality_low", "additionality_high", "credit_subsidy_rate", "expected_loss_rate",
           "equity_recovery_rate", "competitive_share", "partner_credibility", "tranche_decay")
  for (cc in rng) for (i in which(!is.na(iv[[cc]]) & (iv[[cc]] < 0 | iv[[cc]] > 1))) add("interventions", iv$intervention_id[i], paste(cc, "outside [0, 1]"))
  lo <- iv$additionality_low; hi <- iv$additionality_high; ce <- iv$additionality
  for (i in which(!is.na(lo) & !is.na(hi) & !is.na(ce) & !(lo <= ce & ce <= hi))) add("interventions", iv$intervention_id[i], "additionality not within [low, high]")
  if (require_complete) {
    core <- c("earliest_start", "lead_time_years", "life_years", "gross_capacity", "additionality")
    for (i in seq_len(nrow(iv))) {
      m <- core[is.na(unlist(iv[i, core]))]
      if (length(m)) add("interventions", iv$intervention_id[i], paste("missing parameters:", paste(m, collapse = ", ")))
    }
  }
  if (!length(probs)) return(data.frame(table = character(0), id = character(0), problem = character(0)))
  do.call(rbind, probs)
}

# Split semicolon lists.
pm_split <- function(x) { v <- trimws(strsplit(x, ";", fixed = TRUE)[[1]]); v[nzchar(v)] }

# Topological order of capabilities in the chain links (inputs before users); shorter than the node set if there is a cycle.
pm_chain_order <- function(ln) {
  nodes <- unique(c(ln$downstream, ln$input)); out <- character(0)
  repeat {
    free <- setdiff(nodes[!nodes %in% ln$downstream[!ln$input %in% out]], out)
    if (!length(free)) break
    out <- c(out, free)
  }
  out
}
