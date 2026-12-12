# Portfolio allocation model: extract candidate empirical inputs from existing repo datasets (pure; no IO).
# Each function returns a tidy table with its basis and caveats; nothing here is written into a model input table
# automatically. A person promotes a value into config/portfolio/pilot_us/ after review (docs/portfolio/DATA_READINESS.md).

# Observed federal credit subsidy rates per loan from the federal spending tracker's award table.
# Award rows are split across tech x stage cells with the full face value repeated, so rows are de-duplicated on
# (award_key, fiscal_year, face, subsidy) before modifications are summed per award. Placeholder rows (face <= $1)
# and superseded rows are dropped.
pm_credit_subsidy_table <- function(awards, min_face = 1e6) {
  a <- awards
  a$loan_face_value <- suppressWarnings(as.numeric(a$loan_face_value))
  a$loan_subsidy_cost <- suppressWarnings(as.numeric(a$loan_subsidy_cost))
  a <- a[!is.na(a$loan_face_value) & a$loan_face_value > 1 & !(tolower(a$superseded) %in% c("true", "1")), , drop = FALSE]
  a$loan_subsidy_cost[is.na(a$loan_subsidy_cost)] <- 0
  cells <- stats::aggregate(paste(a$tech, a$stage, sep = " / "), list(award_key = a$award_key), function(x) paste(sort(unique(x)), collapse = "; "))
  names(cells)[2] <- "cells"
  u <- a[!duplicated(a[, c("award_key", "fiscal_year", "loan_face_value", "loan_subsidy_cost")]), , drop = FALSE]
  per <- stats::aggregate(cbind(face_usd = u$loan_face_value, subsidy_usd = u$loan_subsidy_cost),
                          list(award_key = u$award_key, pull_id = u$pull_id, program = u$program, recipient = u$recipient_name), sum)
  yrs <- stats::aggregate(as.integer(u$fiscal_year), list(award_key = u$award_key), min); names(yrs)[2] <- "first_fy"
  per <- merge(merge(per, yrs, by = "award_key"), cells, by = "award_key")
  per <- per[per$face_usd >= min_face, , drop = FALSE]
  per$subsidy_rate <- per$subsidy_usd / per$face_usd
  per$battery_refining <- grepl("Batteries / Refining", per$cells)
  per[order(per$pull_id, per$program, -per$face_usd), ]
}

# Programme summary: face-weighted rate, median and range; negative rates (upward re-estimates booked as receipts,
# or EXIM fee income) are kept and flagged rather than dropped.
pm_credit_subsidy_summary <- function(per) {
  sp <- split(per, list(per$pull_id, per$program), drop = TRUE)
  do.call(rbind, lapply(sp, function(d) data.frame(
    pull_id = d$pull_id[1], program = d$program[1], n_loans = nrow(d), face_usd = sum(d$face_usd), subsidy_usd = sum(d$subsidy_usd),
    weighted_rate = sum(d$subsidy_usd) / sum(d$face_usd), median_rate = stats::median(d$subsidy_rate),
    p10_rate = as.numeric(stats::quantile(d$subsidy_rate, 0.1)), p90_rate = as.numeric(stats::quantile(d$subsidy_rate, 0.9)),
    n_negative = sum(d$subsidy_rate < 0))))
}

# GCIM manufacturing capacity by country, product and status, summed over the sheet's repeated sub-rows.
# Status groups: existing = operational + built-not-yet-online; committed = under construction; announced = announced.
pm_gcim_capacity <- function(cap, products, countries = NULL) {
  keep <- cap$Product %in% products
  if (!is.null(countries)) keep <- keep & cap$Country %in% countries
  d <- cap[keep, , drop = FALSE]
  if (!nrow(d)) return(data.frame(Country = character(0), Technology = character(0), Product = character(0), unit = character(0),
                                  existing_operational = numeric(0), existing_not_yet_online = numeric(0), existing_total = numeric(0),
                                  committed_under_construction = numeric(0), announced = numeric(0)))
  d$Value <- as.numeric(d$Value)
  grp <- c("Current operational capacity" = "existing_operational", "Operational yet to come online" = "existing_not_yet_online",
           "Under construction - anticipated capacity" = "committed_under_construction", "Announced - anticipated capacity" = "announced")
  d$status <- unname(grp[d$Category])
  x <- stats::aggregate(Value ~ Country + Technology + Product + status, d, sum)
  w <- stats::reshape(x, idvar = c("Country", "Technology", "Product"), timevar = "status", direction = "wide")
  names(w) <- sub("^Value\\.", "", names(w))
  for (s in unname(grp)) if (!s %in% names(w)) w[[s]] <- NA_real_
  w[unname(grp)][is.na(w[unname(grp)])] <- 0
  w$existing_total <- w$existing_operational + w$existing_not_yet_online
  w$unit <- ifelse(w$Product == "EAM", "kt/yr (cathode + anode active material, not separable)",
            ifelse(w$Product %in% c("Cells", "Modules"), "GWh/yr", "t/yr (GCIM does not define natural vs synthetic vs anode-grade)"))
  w[order(w$Product, -w$existing_total), c("Country", "Technology", "Product", "unit", "existing_operational", "existing_not_yet_online", "existing_total",
                                            "committed_under_construction", "announced")]
}

# AIB allied stress-test coverage for chosen nodes: range across the run's variant rows. Coverage is a share of
# COALITION demand in trade value, not US demand in tonnes; 1 - static coverage is the share of supply lost.
pm_aib_coverage <- function(stress, nodes, scenario = "reallocation") {
  s <- stress[stress$node_id %in% nodes & stress$scenario == scenario, , drop = FALSE]
  num <- c("demand_usd", "lost_usd", "static_coverage", "existing_coverage", "optimized_coverage", "residual_gap_usd")
  for (n in num) s[[n]] <- as.numeric(s[[n]])
  sp <- split(s, list(s$node_id, s$shock_id, s$supply_constraint), drop = TRUE)
  out <- do.call(rbind, lapply(sp, function(d) data.frame(
    node_id = d$node_id[1], shock_id = d$shock_id[1], supply_constraint = d$supply_constraint[1], demand_scope = d$demand_scope[1],
    n_variant_rows = nrow(d), demand_usd = d$demand_usd[1], supply_lost_share = 1 - d$static_coverage[1],
    existing_coverage_min = min(d$existing_coverage), existing_coverage_max = max(d$existing_coverage),
    optimized_coverage_max = max(d$optimized_coverage), residual_gap_usd_min = min(d$residual_gap_usd),
    baseline_largest_supplier = d$baseline_largest_supplier[1], baseline_largest_share = as.numeric(d$baseline_largest_share[1]),
    data_quality = d$data_quality[1])))
  out[order(out$node_id, out$shock_id, out$supply_constraint), ]
}

# Pointers into the Industrial Policy Evidence Base parameter registry (AI-provisional until approved there).
pm_evidence_priors <- function(reg, ids) {
  r <- reg[reg$parameter_id %in% ids, c("parameter_id", "mechanism", "central_estimate", "lower_bound", "upper_bound", "model_units",
                                         "source_estimate_ids", "transferability_limitations", "calibration_status", "human_approval_status"), drop = FALSE]
  missing <- setdiff(ids, r$parameter_id)
  r$populated <- nzchar(ifelse(is.na(r$central_estimate), "", as.character(r$central_estimate)))
  if (length(missing)) r <- rbind(r, data.frame(parameter_id = missing, mechanism = "", central_estimate = NA, lower_bound = NA, upper_bound = NA,
                                                model_units = "", source_estimate_ids = "", transferability_limitations = "", calibration_status = "absent",
                                                human_approval_status = "", populated = FALSE))
  r
}

# Candidate values for the US_GRAPHITE capability and its packages, each with basis, status and caveat. These are
# proposals for review; promotion into config/portfolio/pilot_us/ is a manual, documented step.
pm_graphite_candidates <- function(loans, programs, gcim = NULL, cov = NULL, demand = NULL, origin = NULL) {
  rows <- list()
  add <- function(field, value, unit, basis, status, caveat) rows[[length(rows) + 1]] <<- data.frame(field = field, value = value, unit = unit, basis = basis, status = status, caveat = caveat)
  nov <- loans[grepl("NOVONIX", loans$recipient) & loans$battery_refining, , drop = FALSE]
  if (nrow(nov)) add("credit_subsidy_rate (graphite anode loan)", round(nov$subsidy_rate[1], 4), "share of face", "DOE ATVM loan to Novonix Enterprise South (FY2025): subsidy cost / face value in USAspending",
                     "observed", "One loan; an ATVM-style direct loan, not a Title 17 guarantee")
  for (pg in c("ATVM", "LPO Title 17 (1703 / 1705)", "LPO 1706 Energy Infrastructure Reinvestment")) {
    p <- programs[startsWith(programs$program, pg), , drop = FALSE]
    if (nrow(p)) add(paste0("credit_subsidy_rate range (", pg, ")"), sprintf("%.3f weighted; p10-p90 %.3f-%.3f", p$weighted_rate[1], p$p10_rate[1], p$p90_rate[1]),
                     "share of face", sprintf("%d DOE loans, USD %.1fbn face", p$n_loans[1], p$face_usd[1] / 1e9), "observed", "Programme-level prior; rates vary by project risk and vintage")
  }
  if (!is.null(gcim)) {
    us <- gcim[gcim$Country == "US" & gcim$Product == "Graphite", , drop = FALSE]
    if (nrow(us)) {
      add("baseline_domestic (existing)", round(us$existing_total), "t/yr", "GCIM mfg_ind_capacity US Graphite: operational + operational-not-yet-online", "estimated",
          "GCIM does not say whether this is natural flake, spherical, synthetic or anode-grade; check against company capacities")
      add("committed pipeline (under construction)", round(us$committed_under_construction), "t/yr", "GCIM US Graphite, under construction", "estimated", "Treat as counterfactual (no-new-policy) capacity only with a completion probability")
      add("announced pipeline", round(us$announced), "t/yr", "GCIM US Graphite, announced", "estimated", "Announced is not capability; excluded from baseline")
    }
  }
  if (!is.null(cov)) for (nd in unique(cov$node_id)) {
    x <- cov[cov$node_id == nd & cov$shock_id == "china_100" & cov$supply_constraint == "production_constrained", , drop = FALSE]
    if (nrow(x)) {
      add(paste0("adversary share of supply (", nd, ")"), round(x$supply_lost_share, 3), "share of coalition supply (trade value)", "AIB stress test china_100, 1 - static coverage", "observed (repo output)",
          "Coalition demand in USD, not US demand in tonnes; use as a check on the baseline split, not as the split itself")
      add(paste0("allied coverage after China cutoff (", nd, ")"), sprintf("%.3f-%.3f", x$existing_coverage_min, x$existing_coverage_max), "share of coalition demand", "AIB stress test china_100, existing network, production-constrained", "observed (repo output)",
          "Range across the run's two variant rows; coalition-level")
    }
  }
  if (!is.null(demand) && nrow(demand)) {
    for (y in unique(demand$year)) {
      d <- demand[demand$year == y, ]; v <- stats::setNames(round(d$graphite_demand_t), d$case)
      add(paste0("demand_target ", y, " (US cell-plant anode feedstock)"), sprintf("%d (low %d, high %d)", v[["central"]], v[["low"]], v[["high"]]), "t/yr",
          "GCIM US cell capacity x utilisation x intensity (config/portfolio/pilot_us/graphite_demand.yml)", "estimated (with judgement inputs)",
          "Utilisation and pipeline completion are judgements; intensity central from IEA CM 2026 / GEVO 2026")
    }
  } else add("demand_target", NA, "t/yr", "GAP: US anode graphite demand = US cell output (GWh) x graphite intensity (t/GWh)", "gap", "Run with the GCIM workbook available")
  if (!is.null(origin) && nrow(origin)) {
    sp <- pm_import_split(origin)
    for (cd in c("380110", "250410", "all")) {
      a <- sp[sp$cmd_code == cd & sp$partner_class == "adversary", , drop = FALSE]
      if (nrow(a)) add(paste0("adversary share of US imports, HS ", cd, " (2024)"), sprintf("%.3f by tonnage (%.3f by value); %.0f t of %.0f t", a$share_t, a$share_usd, a$tonnes, a$t_all),
                       "share", "Comtrade US imports by partner; adversary = CHN", "observed",
                       "HS codes include non-battery graphite; anode-grade share of each code unknown")
    }
  }
  add("additionality", NA, "share", "GAP: Evidence Base P-investment_additionality has no estimate", "gap", "Use pm_derive_intervention() with plant economics once collected")
  do.call(rbind, rows)
}

# US anode graphite feedstock demand paths = cell output x intensity. cells: one GCIM row (pm_gcim_capacity) for US
# Cells in GWh/yr; cfg: config/portfolio/pilot_us/graphite_demand.yml. Low/central/high combine the matching
# completion, utilisation and intensity cases, so the band is wide on purpose. Returns t/yr.
pm_graphite_demand <- function(cells, cfg, years = c("2025", "2030", "2035")) {
  stopifnot(nrow(cells) == 1)
  rows <- list()
  for (y in years) for (case in c("low", "central", "high")) {
    comp <- if (y == "2025") list(existing = 1, committed_under_construction = 0, announced = 0) else cfg$pipeline_completion[[y]][[case]]
    # base year: only plants already operating produce; built-not-yet-online plants count from the first projection year
    base <- if (y == years[1]) cells$existing_operational else cells$existing_total
    gwh_cap <- base * comp$existing + cells$committed_under_construction * comp$committed_under_construction + cells$announced * comp$announced
    util <- if (!is.null(cfg$utilization[[y]])) cfg$utilization[[y]][[case]] else cfg$utilization[[case]]
    inten <- pm_graphite_intensity(cfg, case)
    rows[[length(rows) + 1]] <- data.frame(year = as.integer(y), case = case, cell_capacity_gwh = gwh_cap, utilization = util,
                                           cell_output_gwh = gwh_cap * util, intensity_t_per_gwh = inten,
                                           graphite_demand_t = gwh_cap * util * inten)
  }
  do.call(rbind, rows)
}

# Graphite intensity (t/GWh): chemistry-weighted when per-chemistry values are filled in config, otherwise the
# aggregate low/central/high range. Chemistry weighting scales the case range around the mix-weighted central value.
pm_graphite_intensity <- function(cfg, case) {
  ch <- cfg$chemistry
  base <- cfg$intensity_t_per_gwh[[case]]
  if (is.null(ch) || is.null(ch$nmc_t_per_gwh) || is.null(ch$lfp_t_per_gwh)) return(base)
  mix <- ch$us_nickel_share_2025 * ch$nmc_t_per_gwh + (1 - ch$us_nickel_share_2025) * ch$lfp_t_per_gwh
  mix * base / cfg$intensity_t_per_gwh$central
}

# US imports of graphite by origin (Comtrade, kg net weight), with partner class. adversary: ISO3 codes treated as
# potentially coercive suppliers for this capability (a scenario choice, default China).
pm_us_import_origin <- function(trade, codes, year, adversary = "CHN") {
  num <- function(v) suppressWarnings(as.numeric(v))
  d <- trade[trade$reporter_iso == "USA" & trade$flow_code == "M" & trade$cmd_code %in% codes & trade$ref_year == as.character(year) &
               !trade$partner_iso %in% c("W00", "_X", "X1"), , drop = FALSE]
  d$t <- ifelse(is.na(num(d$net_wgt)), num(d$qty), num(d$net_wgt)) / 1000
  d$usd <- num(d$primary_value)
  out <- stats::aggregate(cbind(tonnes = d$t, usd = d$usd), list(cmd_code = d$cmd_code, partner_iso = d$partner_iso), sum, na.rm = TRUE)
  tot <- stats::aggregate(cbind(code_t = out$tonnes, code_usd = out$usd), list(cmd_code = out$cmd_code), sum)
  out <- merge(out, tot, by = "cmd_code")
  out$share_t <- out$tonnes / out$code_t; out$share_usd <- out$usd / out$code_usd
  out$partner_class <- ifelse(out$partner_iso %in% adversary, "adversary", "partner")
  out[order(out$cmd_code, -out$tonnes), c("cmd_code", "partner_iso", "partner_class", "tonnes", "usd", "share_t", "share_usd")]
}

pm_import_split <- function(origin) {
  s <- stats::aggregate(cbind(tonnes = origin$tonnes, usd = origin$usd), list(cmd_code = origin$cmd_code, partner_class = origin$partner_class), sum)
  tot <- stats::aggregate(cbind(t_all = s$tonnes, usd_all = s$usd), list(cmd_code = s$cmd_code), sum)
  s <- merge(s, tot, by = "cmd_code"); s$share_t <- s$tonnes / s$t_all; s$share_usd <- s$usd / s$usd_all
  all <- stats::aggregate(cbind(tonnes = s$tonnes, usd = s$usd), list(partner_class = s$partner_class), sum)
  all$cmd_code <- "all"; all$t_all <- sum(all$tonnes); all$usd_all <- sum(all$usd); all$share_t <- all$tonnes / all$t_all; all$share_usd <- all$usd / all$usd_all
  rbind(s, all[, names(s)])
}

# Parse the IEA Critical Minerals Dataset "2 Total supply" sheet block for one product (e.g. "Graphite - Battery grade")
# into country x year supply (kt). sheet: the sheet read with col_names = FALSE.
pm_iea_supply_block <- function(sheet, label) {
  m <- as.matrix(sheet); m[is.na(m)] <- ""
  hit <- which(m == label, arr.ind = TRUE)
  if (!nrow(hit)) stop("label not found: ", label)
  r0 <- hit[1, "row"]; c0 <- hit[1, "col"]
  ycols <- (c0 + 1):(c0 + 4)
  isyear <- function(x) { v <- suppressWarnings(as.numeric(x)); all(!is.na(v) & v >= 2000 & v <= 2100 & v == round(v)) }
  yr_row <- max(which(vapply(seq_len(r0 - 1), function(i) isyear(m[i, ycols]), logical(1))))
  years <- as.integer(as.numeric(m[yr_row, ycols]))
  out <- list(); r <- r0 + 1
  while (r <= nrow(m) && nzchar(m[r, c0]) && !grepl("^Top", m[r, c0])) {
    out[[length(out) + 1]] <- data.frame(country = m[r, c0], year = years, supply_kt = as.numeric(m[r, ycols]))
    r <- r + 1
  }
  do.call(rbind, out)
}

# Trusted-partner graphite balance: partner battery-grade supply (IEA) minus partners' own cell-plant feedstock demand
# (GCIM cell capacity x completion x utilisation x intensity), and the US pro-rata claim on the pooled trusted supply.
# groups: named list country -> group label for GCIM countries; supply_groups: IEA country -> group (NA = not trusted).
pm_partner_balance <- function(cells, iea, groups, supply_groups, util, completion, intensity_t_gwh, us_demand_kt, us_existing_partner_kt, year) {
  cells$grp <- unname(groups[cells$Country]); cells <- cells[!is.na(cells$grp), ]
  cap <- stats::aggregate(cbind(existing_total, committed_under_construction, announced) ~ grp, cells, sum)
  cap$gwh <- cap$existing_total + completion$committed_under_construction * cap$committed_under_construction + completion$announced * cap$announced
  cap$own_demand_kt <- cap$gwh * util * intensity_t_gwh / 1000
  s <- iea[iea$year == year, ]; s$grp <- unname(supply_groups[s$country]); s <- s[!is.na(s$grp), ]
  sup <- stats::aggregate(supply_kt ~ grp, s, sum)
  bal <- merge(cap[, c("grp", "gwh", "own_demand_kt")], sup, by = "grp", all = TRUE)
  bal[is.na(bal)] <- 0; bal$surplus_kt <- bal$supply_kt - bal$own_demand_kt
  tot_sup <- sum(bal$supply_kt); tot_dem <- sum(bal$own_demand_kt)
  us_share <- us_demand_kt / (us_demand_kt + tot_dem)
  list(by_group = bal, allied_supply_kt = tot_sup, allied_demand_kt = tot_dem, allied_balance_kt = tot_sup - tot_dem,
       us_prorata_claim_kt = us_share * tot_sup, us_prorata_increment_kt = max(0, us_share * tot_sup - us_existing_partner_kt),
       largest_surplus_kt = max(0, max(bal$surplus_kt)), largest_surplus_group = bal$grp[which.max(bal$surplus_kt)])
}
