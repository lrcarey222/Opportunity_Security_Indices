# NEIS integration: read PAM results as five separate objectives (pure; no IO). Needs R/portfolio loaded.
#   security      coverage of cell demand in a cutoff, the weakest step behind it, EV output lost
#   capability    US plants opened by step, steps new to the US, how much would survive the end of support
#   competitive   distance of those plants from the market price without support
#   affordability what the support would add to a kWh of battery demand if buyers paid it instead
#   fiscal        federal present value, by instrument
# They are never added into one score.

#   off: options a case takes out because they would count the same supply twice
ni_portfolio_options <- function(iv, options, plants = NULL, off = NULL) {
  iv <- iv[!iv$intervention_id %in% unlist(off), ]; id <- iv$intervention_id; if (!is.null(plants)) return(id[grepl("_COMMITTED_", id) | id %in% unlist(plants)]); keep <- grepl("_COMMITTED_|^MARKET_", id)
  id[switch(options, all = rep(TRUE, length(id)), us_build = keep | iv$delivery == "domestic", us_and_stockpile = keep | iv$delivery %in% c("domestic", "stockpile"),
            allied_and_stockpile = keep | iv$delivery %in% c("sourcing", "partner", "stockpile"), stop("unknown options: ", options))]
}
# the PAM scenario behind one portfolio, plus one reading of existing law where the case asks for it
#   law: portfolios.yml law_readings; links: instrument_links (end dates by family)
ni_set <- function(id, column, value) if (length(id)) list(list(table = "interventions", id = id, column = column, value = value))
ni_scenario <- function(cfg, pf, case, iv, readings = NULL, links = NULL) {
  sc <- pm_compose_scenario(cfg, pf$scenario)
  if (!is.null(pf$budget)) sc$fiscal$budget <- pf$budget
  if (!is.null(pf$floor)) sc <- pm_set_floors(sc, c("US_CELLS_NMC", "US_CELLS_LFP"), pf$floor)
  if (!is.null(pf$plants)) sc$overrides <- c(sc$overrides, ni_set(unlist(pf$plants), "instruments", "existing_policy"), ni_set(unlist(pf$plants), "n_tranches", 1))   # one plant each, fixed on
  part <- iv$delivery == "domestic" & !grepl("_COMMITTED_|^MARKET_", iv$intervention_id) & iv$n_tranches > 1 & (is.na(iv$tranche_cost_mult) | !nzchar(iv$tranche_cost_mult))   # a step with no learning would otherwise be sold in fractions of a plant
  sc$overrides <- c(sc$overrides, ni_set(iv$intervention_id[part], "tranche_cost_mult", "1"))
  if (isTRUE(pf$no_new_appropriations)) { b <- pm_budget(sc); b[pm_years(sc) > max(links$money_end, na.rm = TRUE)] <- 0; sc$fiscal$budget <- b }
  if (!is.null(case$law)) {
    rd <- readings[[case$law]]; if (is.null(rd)) stop("unknown reading of the law: ", case$law)
    sc$institutional <- pm_merge(sc$institutional, cfg$dimensions$institutional$existing); sc$institutional$enforce_end_dates <- TRUE
    fam <- ni_family_of(iv); id <- iv$intervention_id; out <- fam %in% unlist(rd$excluded); inn <- fam != "baseline" & !out; own <- grepl("_U[0-9]+$", id)
    sc$overrides <- c(sc$overrides, ni_set(id[out], "authority_status", "incremental"), ni_set(id[inn], "authority_status", "existing"))
    col <- if (identical(pf$money, "recorded") || identical(rd$sign_until, "money")) "last_signing_year" else "power_end"
    for (f in unique(fam[inn])) sc$overrides <- c(sc$overrides, ni_set(id[inn & fam == f & !own], "authority_ends", as.numeric(links[[col]][match(f, links$pam_kind)])))
  }
  sc
}

# One solved run -> list(run, stages, projects)
ni_read_run <- function(r, data, sc, key) {
  base <- c(key, list(status = r$status, time_limited = isTRUE(r$time_limited)))
  if (!identical(r$status, "optimal")) {
    base$shortfall <- if (!is.null(r$diagnosis) && nrow(r$diagnosis)) max(r$diagnosis$share_unmet, na.rm = TRUE) else NA_real_
    return(list(run = as.data.frame(base, stringsAsFactors = FALSE), stages = NULL, projects = NULL))
  }
  z <- r$results; tt <- z$totals; iv <- data$interventions; fam <- stats::setNames(ni_family_of(iv), iv$intervention_id)
  cv <- z$coverage; cv <- cv[cv$disruption == sc$security$disruptions[[1]] & cv$year == max(cv$year), ]; g <- function(id) { v <- cv$coverage[cv$capability_id == id]; if (length(v)) v[1] else NA_real_ }
  fc <- z$fiscal_by_category; fc$pv <- fc$amount * (1 + sc$discount_rate)^-(fc$year - sc$horizon$start); f <- unname(fam[fc$intervention_id])
  s <- function(i) sum(fc$pv[i]); proc <- fc$category == "procurement_incremental"; build <- f %in% c("materials", "cells")
  yr <- tapply(fc$amount, fc$year, sum); o <- z$outcomes[1, ]
  # car output kept if cells are shared as "cells kept" shares them, next to PAM's own figure, which sends inputs to car cells first
  vk <- vapply(seq_len(nrow(cv)), function(i) { k <- pm_vehicle_coef(data, cv$capability_id[i], cv$year[i])[["value"]]; if (is.na(k)) 0 else k * min(cv$trusted_supply[i], cv$demand[i]) }, numeric(1))
  p <- z$portfolio; p <- p[!grepl("_COMMITTED_|^MARKET_", p$intervention_id) & p$tranches_used > 1e-6, , drop = FALSE]
  pr <- if (nrow(p)) do.call(rbind, lapply(seq_len(nrow(p)), function(i) {
    row <- pm_row_at(iv[iv$intervention_id == p$intervention_id[i], ], p$start_year[i]); n <- p$tranches_used[i]; own <- grepl("_U[0-9]+$", p$intervention_id[i]); dom <- fam[[p$intervention_id[i]]] %in% c("materials", "cells")
    data.frame(intervention_id = p$intervention_id[i], family = fam[[p$intervention_id[i]]], pam_capability = p$capability_id[i], start_year = p$start_year[i], units = n, us_offers = if (dom) n else 0,
               follows_unaided = own, plant_order = if (grepl("_[FU][0-9]+$", p$intervention_id[i])) as.numeric(sub(".*_[FU]([0-9]+)$", "\\1", p$intervention_id[i])) + 1 else 1,
               capacity = row$gross_capacity * n, capacity_additional = row$gross_capacity * n * row$additionality, additionality = row$additionality, fiscal_pv = p$fiscal_pv[i], resource_pv = p$resource_pv[i],
               investment = p$investment[i], investment_induced = p$investment[i] * (if (own) 1 else row$additionality), institution = row$institution, stringsAsFactors = FALSE)
  })) else NULL
  ds <- if (is.null(pr)) pr else pr[pr$us_offers > 0, ]; a <- function(col) if (is.null(ds) || !nrow(ds)) 0 else sum(ds[[col]])
  cells <- cv[grepl("^US_CELLS", cv$capability_id), ]
  run <- as.data.frame(c(base, list(shortfall = 0, coverage_cells_min = min(cells$coverage), coverage_nmc_cells = g("US_CELLS_NMC"), coverage_lfp_cells = g("US_CELLS_LFP"),
    ev_value_lost = ni_or(o$ev_value_lost_usd_m, NA), ev_value_kept_shared = sum(vk),
    fiscal_pv = tt$fiscal_pv, fiscal_price_contracts = s(proc & build), fiscal_allied_purchases = s(f %in% c("offtake", "allied_jv")), fiscal_stockpile = s(f == "stockpile"),
    fiscal_loans = s(fc$category == "credit_subsidy" & build), fiscal_extra_45x = s(fc$category == "tax_expenditure" & build), fiscal_admin_other = s(build & !fc$category %in% c("procurement_incremental", "credit_subsidy", "tax_expenditure")),
    fiscal_peak_year = if (length(yr)) max(yr) else 0, resource_pv = if (is.null(pr)) 0 else sum(pr$resource_pv), us_offers = a("us_offers"),
    investment = a("investment"), investment_induced = a("investment_induced"), investment_anyway = a("investment") - a("investment_induced"), jobs = tt$jobs,
    selected = if (is.null(pr)) "" else paste(sprintf("%s:%.2f", pr$intervention_id, pr$units), collapse = ";"))), stringsAsFactors = FALSE)
  st <- cbind(as.data.frame(key, stringsAsFactors = FALSE), data.frame(pam_capability = cv$capability_id, demand = cv$demand, trusted_supply = cv$trusted_supply, coverage = cv$coverage))
  list(run = run, stages = st, projects = if (!is.null(pr)) cbind(as.data.frame(key, stringsAsFactors = FALSE), pr))
}

# yearly odds of a cutoff at which the federal cost equals the expected EV output protected. The policy protects over the years
# given; the cutoff lasts as long as PAM's (one year). Leaves out storage, grid and defence losses, and any lasting capability.
ni_break_even_odds <- function(fiscal_pv, value_protected, years, discount = 0.03, base_year = 2027) {
  a <- sum((1 + discount)^-(seq(years[1], years[2]) - base_year)); ifelse(value_protected > 0, fiscal_pv / (value_protected * a), NA_real_)
}

# The US plants a run pays for: how many are likely to open, and what each would do after support ends under one learning case.
#   offers   plants the government signs for; expected = offers x PAM's chance that the plant is built
#   order    the plant's place in the build-out, from PAM's follow-on rule
ni_built_plants <- function(projects, plants, programmes, learning_case, contract_years = 15) {
  d <- projects[projects$us_offers > 0, ]; if (!nrow(d)) return(NULL)
  d$plant <- unname(programmes[sub("_(CFD|LPO|GRANT)(_[FU][0-9]+)?$", "", d$intervention_id)]); if (anyNA(d$plant)) stop("no plant for: ", paste(unique(d$intervention_id[is.na(d$plant)]), collapse = ", "))
  out <- lapply(seq_len(nrow(d)), function(i) {
    pl <- plants[[d$plant[i]]]; q <- pl$plant$capacity * pl$plant$utilization / pl$model_div; a <- ni_after_support(pl$plant, pl$plant$price, ni_learning(learning_case, pl$capability), d$plant_order[i], contract_years)
    data.frame(chance_built = d$capacity[i] / d$units[i] / q, expected_plants = d$capacity[i] / q, unsupported_gap = a$full_cost / a$market - 1, after_support = ni_durability(a$keeps_running, a$rebuildable))
  })
  cbind(d[c("case", "portfolio", "intervention_id", "pam_capability", "plant", "plant_order", "start_year", "us_offers", "capacity", "capacity_additional", "investment", "investment_induced", "fiscal_pv")], do.call(rbind, out))
}

# One row per run: five objectives side by side, in their own units. new_steps = steps with no commercial US plant today.
# Car output protected is measured against the same case with no new money, under two ways of sharing scarce cells:
#   cars first   cathode and graphite go to the cells cars use (PAM's own figure; storage cells lose out)
#   shared       both cell types kept at the shares "cells kept" reports
ni_objectives <- function(runs, built, new_steps, demand_kwh_pv, value_years, discount = 0.03, base_year = 2027) {
  do.call(rbind, lapply(which(runs$status == "optimal"), function(i) {
    r <- runs[i, ]; r0 <- runs[runs$case == r$case & runs$portfolio == "no_new_money", ]; if (nrow(r0) != 1) stop("no baseline run for case ", r$case); b <- if (is.null(built)) NULL else built[built$case == r$case & built$portfolio == r$portfolio, ]; n <- if (is.null(b) || !nrow(b)) 0 else sum(b$expected_plants)
    sh <- function(k) if (n > 0) sum(b$expected_plants[b$after_support == k]) else 0; prot <- r0$ev_value_lost - r$ev_value_lost; ps <- r$ev_value_kept_shared - r0$ev_value_kept_shared
    odds <- function(cost, v = prot) vapply(value_years, function(y) ni_break_even_odds(cost, v, y, discount, base_year), numeric(1)); of <- odds(r$fiscal_pv); os <- odds(r$fiscal_pv, ps); or <- odds(r$resource_pv)
    data.frame(case = r$case, portfolio = r$portfolio, status = r$status,
      security_cells_kept = r$coverage_cells_min, security_ev_output_protected = prot, security_ev_output_protected_shared = ps,
      capability_us_plants = n, capability_new_step_plants = if (n > 0) sum(b$expected_plants[b$pam_capability %in% new_steps]) else 0, capability_stand_alone = sh("stands alone"), capability_keep_running = sh("keeps running"), capability_stop = sh("stops"),
      competitive_gap = if (n > 0) sum(b$unsupported_gap * b$expected_plants) / n else NA_real_,
      affordability_usd_per_kwh = r$fiscal_pv / demand_kwh_pv, affordability_buyer_price = "unchanged by assumption",
      fiscal_pv = r$fiscal_pv, fiscal_peak_year = r$fiscal_peak_year, resource_pv = r$resource_pv,
      investment_expected = r$investment, investment_induced = r$investment_induced, investment_anyway = r$investment_anyway,
      odds_fiscal_low = min(of), odds_fiscal_high = max(of), odds_shared_low = min(os), odds_shared_high = max(os), odds_resource_low = min(or), odds_resource_high = max(or), stringsAsFactors = FALSE)
  }))
}

# Loan and price-contract support for one new plant, on given terms: chance of being built, price needed for even odds, new federal
# cost. Same calculation as the battery memo (scripts/pam_memo/02_economics.R); tested to reproduce it on PAM's own terms.
#   packages: list(cf = 45X as enacted, loan = PAM's loan); terms: list(years, credit_rate, loan = overrides of the loan)
ni_support_on_terms <- function(plant, packages, response, learning, terms, target = 0.5) {
  p <- pm_ctx_learning(plant, list(learning = learning, market = plant$price), 1); cf <- pm_package_policy(packages$cf, p); ln <- utils::modifyList(pm_package_policy(packages$loan, p), ni_or(terms$loan, list()))
  der <- function(pol, base = cf) pm_derive_intervention(p, pol, base, resp = response, credit = list(observed_rate = terms$credit_rate)); q <- p$capacity * p$utilization; df <- function(n) if (n > 0) sum(1.03^-(p$build_years + seq_len(n))) else 0
  ctx <- list(market = p$price, social = plant$price, resp = response, learning = learning, credit_rate = terms$credit_rate); x45 <- cf$production_incentive * q * df(cf$incentive_years)
  cost <- function(pol, d) (d$p_invest_policy * (max(0, ni_or(pol$offtake_price, 0) - p$price) * q * df(if (is.null(pol$offtake_price)) 0 else terms$years) + (ni_or(pol$production_incentive, 0) * q * df(ni_or(pol$incentive_years, 0)) - x45)) + d$loan_face * d$credit_subsidy_rate) / 1e6
  row <- function(tool, pol, setting) { d <- der(pol); data.frame(tool = tool, chance = d$p_invest_policy, setting = setting, cost_new_m = cost(pol, d), stringsAsFactors = FALSE) }
  priced <- function(tool, base) { k <- pm_cfd_strike(p, base, cf, ctx, p_target = target, years = terms$years); row(tool, utils::modifyList(base, list(offtake_share = 1, offtake_price = k, floor_years = terms$years)), k) }
  rbind(row("loan_only", ln, NA_real_), priced("price_contract", cf), priced("loan_and_price", ln))
}

# PAM's stored support figures (the battery memo's table) against the same sums on today's settings. A gap means the file is stale.
ni_check_support <- function(stored, now, tools = c(price_contract = "Price contract only", loan_and_price = "Loan + price contract"), target = 0.5, tolerance = 0.02) {
  s <- stored[stored$basis == "untariffed" & stored$target_p == target, ]; n <- now[now$tool %in% names(tools), ]; k <- match(paste(n$plant, tools[n$tool]), paste(s$plant, s$tool))
  off <- is.na(k) | abs(n$setting / s$setting[k] - 1) > tolerance | abs(n$cost_new_m / s$fed_pv_new_m[k] - 1) > tolerance; off[is.na(off)] <- TRUE
  if (any(off)) ni_problem("stored_support", paste(n$plant, n$tool)[off], "the memo's table no longer matches PAM's settings: rerun scripts/pam_memo/02_economics.R") else ni_no_problems()
}

# Policy-to-investment matching: step x instrument. PAM says whether the tool is strong enough on its own; the Atlas says whether
# anyone may use it. The two are read together only here.
#   plant tools: chance that one new plant is built, with today's 45X alone and with the tool (even odds is the test)
ni_match_reading <- function(strong, finding) {
  law <- c(existing = "existing power", existing_with_limits = "existing power, tighter terms", existing_unsettled = "existing power, reach unsettled", not_shown = "legal basis not shown", new_law = "needs a new law", new_money = "needs new money")[finding]
  ifelse(is.na(strong), unname(law), ifelse(strong, unname(law), "too weak alone"))
}
#   on_terms: the same tools on the terms the law allows; loan_cost: subsidy cost of PAM's own loan by plant, 45X left out as elsewhere
#   plant_ids: PAM's plant id by plant name, to look up which plants' products the Atlas tariff record names (instruments.yml)
ni_matching <- function(minsup, layers, instruments, instrument_links, plant_names, on_terms = NULL, loan_cost = NULL, plant_ids = NULL, target = 0.5) {
  fam <- instruments$families; oth <- instruments$other_policies; il <- instrument_links; ma <- minsup[minsup$basis == "untariffed" & minsup$target_p == target, ]; la <- layers
  one <- function(id, plant, tool, label, finding, program, signing, p, cost, setting, note) data.frame(pam_capability = id, plant = plant, tool = tool, tool_label = label, chance_with_45x = la$p_invest[la$plant == plant & la$basis == "untariffed" & la$layer == "45X"], chance_with_tool = p, reaches_even_odds = !is.na(p) && p >= target - 0.005,
    federal_cost_new_m = cost, setting = setting, legal_finding = finding, atlas_program = ni_or(program, NA_character_), last_signing_year = signing, legal_note = note, stringsAsFactors = FALSE)
  L <- function(plant, basis, layer, col) la[[col]][la$plant == plant & la$basis == basis & la$layer == layer]
  out <- do.call(rbind, lapply(names(plant_names), function(plant) {
    id <- plant_names[[plant]]; k <- if (grepl("^US_CELLS", id)) "cells" else "materials"; f <- il[il$pam_kind == k, ]; m <- function(t, col) ma[[col]][ma$plant == plant & ma$tool == t]
    o <- function(k) oth[[k]]; sup <- function(tool, t, label, x) one(id, plant, tool, label, x$legal_finding, x$atlas_program, ni_or(x$signing, NA_real_), m(t, "achieved_p"), m(t, "fed_pv_new_m"), m(t, "setting"), x$note)
    fam_x <- list(legal_finding = f$legal_finding, atlas_program = f$atlas_programs, signing = f$last_signing_year, note = f$change_needed)
    loan_end <- if (is.na(f$top_up_end)) f$last_signing_year else min(f$top_up_end, f$last_signing_year)   # the pair ends with the loan; the contract alone goes on
    fam_l <- fam_x; fam_l$signing <- loan_end; fam_l$atlas_program <- o("loan_only")$atlas_program; k45 <- utils::modifyList(o("credit_45x"), ni_or(o("credit_45x")$by_capability[[id]], list()))
    trf <- id %in% unlist(o("tariff")$atlas_covers) || isTRUE(ni_or(plant_ids[[plant]], "") %in% unlist(o("tariff")$atlas_covers))
    rbind(one(id, plant, "credit_45x", k45$label, k45$legal_finding, k45$atlas_program, ni_num(k45$last_year), L(plant, "untariffed", "45X", "p_invest"), 0, NA, k45$note),
      one(id, plant, "tariff", o("tariff")$label, o("tariff")$legal_finding, if (trf) o("tariff")$atlas_program else NA, NA, L(plant, "duties", "45X", "p_invest"), 0, NA, if (trf) o("tariff")$note else o("tariff")$not_covered_note),
      one(id, plant, "loan_only", o("loan_only")$label, o("loan_only")$legal_finding, o("loan_only")$atlas_program, f$top_up_end, L(plant, "untariffed", "45X + federal loan", "p_invest"), ni_or(loan_cost[[plant]], NA_real_), NA, o("loan_only")$note),
      sup("grant", "Capital grant only", o("grant")$label, utils::modifyList(o("grant"), list(signing = o("grant")$last_year))), sup("credit_45x_longer", "Ten-year production credit", o("credit_45x_longer")$label, o("credit_45x_longer")),
      sup("price_contract", "Price contract only", "Price contract alone", fam_x), sup("loan_and_price", "Loan + price contract", "Loan plus price contract", fam_l))
  }))
  if (!is.null(on_terms)) {   # tools the law allows only on tighter terms are judged on those terms
    k <- match(paste(out$plant, out$tool), paste(on_terms$plant, on_terms$tool)); out$chance_recorded_terms <- on_terms$chance[k]; out$setting_recorded_terms <- on_terms$setting[k]; out$federal_cost_recorded_terms_m <- on_terms$cost_new_m[k]
    lim <- out$legal_finding %in% c("existing_with_limits", "existing_unsettled") & !is.na(k); out$reaches_even_odds[lim] <- out$chance_recorded_terms[lim] >= target - 0.005
  }
  rec <- if (is.null(on_terms)) rep(FALSE, nrow(out)) else out$tool %in% c("loan_only", "price_contract", "loan_and_price") & !is.na(out$federal_cost_recorded_terms_m)
  out$cost_basis <- ifelse(rec, "recorded legal terms", "PAM terms"); out$cost_used_m <- ifelse(rec, out$federal_cost_recorded_terms_m, out$federal_cost_new_m)   # what to quote
  out$reading <- ni_match_reading(out$reaches_even_odds, out$legal_finding); out
}
# supply tools (allied purchases, allied plants, stockpile): what one unit costs and whether anyone may use it
ni_matching_supply <- function(interventions, instrument_links, capability_links) {
  cn <- c(KOR = "South Korea", JPN = "Japan", CAN = "Canada", CHL = "Chile")
  d <- interventions[interventions$delivery %in% c("sourcing", "partner", "stockpile") & !grepl("_COMMITTED_", interventions$intervention_id), ]; fam <- ni_family_of(d); il <- instrument_links[match(fam, instrument_links$pam_kind), ]
  data.frame(pam_capability = d$capability_id, tool = fam, intervention_id = d$intervention_id, partner = d$partner_country, unit_size = d$gross_capacity, units_max = d$n_tranches, legal_finding = il$legal_finding, atlas_program = il$atlas_programs,
             last_signing_year = il$last_signing_year, explorer_lists_partner = mapply(function(p, id) if (is.na(p) || !nzchar(p)) NA else grepl(cn[[p]], capability_links$partners[capability_links$pam_capability == id], fixed = TRUE), d$partner_country, d$capability_id), legal_note = il$change_needed, reading = ni_match_reading(rep(NA, nrow(d)), il$legal_finding), stringsAsFactors = FALSE)
}

# Supply by step without and with a portfolio, and which tool adds it. "Without" is the same case's run with no new money, so the two
# columns are shared out by the same rule. Contracted amounts are gross: inputs at another step can still limit what they deliver.
ni_baseline_vs_induced <- function(stages, projects) {
  b <- stages[stages$portfolio == "no_new_money", ]; d <- stages; d$supply_without_policy <- b$trusted_supply[match(paste(d$case, d$pam_capability), paste(b$case, b$pam_capability))]
  add <- function(i, col) { p <- projects[i, ]; if (!nrow(p)) return(rep(0, nrow(d))); s <- tapply(p[[col]], paste(p$case, p$portfolio, p$pam_capability), sum); v <- unname(s[paste(d$case, d$portfolio, d$pam_capability)]); ifelse(is.na(v), 0, v) }
  us <- projects$us_offers > 0
  data.frame(case = d$case, portfolio = d$portfolio, pam_capability = d$pam_capability, demand = d$demand, supply_without_policy = d$supply_without_policy, supply_with_policy = d$trusted_supply, supply_added = d$trusted_supply - d$supply_without_policy, coverage = d$coverage,
             us_capacity_built = add(us, "capacity"), us_capacity_induced = add(us, "capacity_additional"), allied_contracted = add(projects$family %in% c("offtake", "allied_jv"), "capacity"), stockpile_bought = add(projects$family == "stockpile", "capacity"), stringsAsFactors = FALSE)
}

# What existing powers deliver under each reading of what they reach. "money" = signing stops when today's appropriations do.
ni_law_table <- function(runs, obj, settings) {
  law <- names(Filter(function(k) !is.null(k$law), settings$cases)); d <- runs[runs$portfolio %in% c("no_new_money", "existing_law_label", "existing_law_lapse", "existing_law_funded", "half_cover") & runs$case %in% c("central", law), ]
  o <- match(paste(d$case, d$portfolio), paste(obj$case, obj$portfolio)); rd <- vapply(d$case, function(k) ni_or(settings$cases[[k]]$law, NA_character_), character(1))
  out <- data.frame(case = d$case, label = vapply(d$case, function(k) settings$cases[[k]]$label, character(1)), reading = unname(rd), portfolio = d$portfolio, portfolio_label = vapply(d$portfolio, function(k) settings$portfolios[[k]]$label, character(1)), status = d$status,
    cells_kept = d$coverage_cells_min, shortfall = ifelse(d$status == "optimal", 0, d$shortfall), fiscal_pv = d$fiscal_pv, us_plants = obj$capability_us_plants[o], odds_low = obj$odds_fiscal_low[o], odds_high = obj$odds_fiscal_high[o], stringsAsFactors = FALSE)
  out[order(match(out$case, c("central", law)), match(out$portfolio, names(settings$portfolios))), ]
}

# Building at home against buying from allies, for the same coverage target
ni_home_vs_allied <- function(obj, mixed = "half_cover", home = "half_cover_us") {
  do.call(rbind, lapply(intersect(obj$case[obj$portfolio == mixed], obj$case[obj$portfolio == home]), function(cs) {
    a <- obj[obj$case == cs & obj$portfolio == mixed, ]; h <- obj[obj$case == cs & obj$portfolio == home, ]
    data.frame(case = cs, coverage = a$security_cells_kept, fiscal_mixed = a$fiscal_pv, fiscal_home = h$fiscal_pv, extra_fiscal = h$fiscal_pv - a$fiscal_pv, extra_fiscal_share = h$fiscal_pv / a$fiscal_pv - 1, extra_resource = h$resource_pv - a$resource_pv,
               plants_mixed = a$capability_us_plants, plants_home = h$capability_us_plants, extra_plants = h$capability_us_plants - a$capability_us_plants, cost_per_extra_plant = (h$fiscal_pv - a$fiscal_pv) / (h$capability_us_plants - a$capability_us_plants))
  }))
}

# What a portfolio costs if nothing comes back when its stockpile is sold. PAM charges only the share of the purchase price it expects
# to lose (1 - equity_recovery_rate). This adds the rest back in the year of purchase; the break-even odds rise in proportion.
ni_stockpile_no_resale <- function(projects, interventions, obj, discount = 0.03, base_year = 2027) {
  k <- match(projects$intervention_id, interventions$intervention_id); p <- projects[!is.na(k) & interventions$delivery[k] %in% "stockpile" & projects$capacity > 0, ]; iv <- interventions[match(p$intervention_id, interventions$intervention_id), ]
  n <- p$capacity / iv$gross_capacity; price <- n * iv$equity_gross
  d <- stats::aggregate(data.frame(purchase_price = price, yearly_carrying_cost = n * (iv$procurement_incremental_annual + iv$admin_annual), resale_assumed_pv = price * iv$equity_recovery_rate * (1 + discount)^-(p$start_year - base_year)), p[c("case", "portfolio")], sum)
  o <- obj[match(paste(d$case, d$portfolio), paste(obj$case, obj$portfolio)), ]; d$fiscal_pv <- o$fiscal_pv; d$fiscal_pv_no_resale <- d$fiscal_pv + d$resale_assumed_pv; up <- d$fiscal_pv_no_resale / d$fiscal_pv
  d$odds_low <- o$odds_fiscal_low * up; d$odds_high <- o$odds_fiscal_high * up; d
}

# Effect of closing (or widening) an evidence gap, where a case tests it
ni_gap_register <- function(gaps, runs) {
  v <- function(cs, pf, m) { x <- runs[[m]][runs$case == cs & runs$portfolio == pf]; if (length(x) != 1) stop("no run for the tested gap: ", cs, " ", pf); x }   # from: the case it is compared with (central unless named)
  do.call(rbind, lapply(gaps, function(g) { t <- g$tested
    data.frame(id = g$id, topic = g$topic, gap = g$gap, owner = g$owner, questions = paste(unlist(g$questions), collapse = ";"), capabilities = paste(unlist(g$capabilities), collapse = ";"), effect = g$effect, tested_from = if (is.null(t)) NA_character_ else ni_or(t$from, "central"), tested_case = ni_or(t$case, NA), tested_portfolio = ni_or(t$portfolio, NA), tested_metric = ni_or(t$metric, NA),
      from_value = if (is.null(t)) NA_real_ else v(ni_or(t$from, "central"), t$portfolio, t$metric), case_value = if (is.null(t)) NA_real_ else v(t$case, t$portfolio, t$metric), closes_with = g$closes_with, priority = g$priority, stringsAsFactors = FALSE) }))
}

# Portfolios no other portfolio beats on every objective at once. No weights: a portfolio is dropped only if another is at least
# as good on all of them and better on one.
ni_not_dominated <- function(d, higher, lower) {
  m <- cbind(as.matrix(d[, higher, drop = FALSE]), -as.matrix(d[, lower, drop = FALSE])); m[is.na(m)] <- -Inf
  vapply(seq_len(nrow(m)), function(i) !any(vapply(seq_len(nrow(m)), function(j) j != i && all(m[j, ] >= m[i, ] - 1e-9) && any(m[j, ] > m[i, ] + 1e-9), logical(1))), logical(1))
}
