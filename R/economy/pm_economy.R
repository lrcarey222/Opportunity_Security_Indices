# GDP and supplier jobs of the US plants a battery portfolio funds (pure; no IO). Reporting only: nothing feeds the optimiser.
# Method: docs/portfolio/ECONOMIC_IMPACT.md.
#   direct    value added at the plant = market value of output - purchased inputs (subsidies are not GDP); plant jobs
#   supplier  value added and jobs in the US supply chain of those purchases, from domestic requirements (imports netted out)
# Battery inputs that are stages of the model (cathode, precursor, lithium, graphite) are "tracked": they reduce direct value
# added but generate no supplier effect, because plants the portfolio funds upstream are counted at their own stage.
# Household-spending (induced) effects are left out.

# Domestic input-output model from make, use and import tables in long form (row_code, col_code, value; $m, one year).
#   use, imports: commodity x industry; make: industry x commodity. Value-added rows of use: V00100 (compensation), V00200, V00300.
# Industry-technology model: A_dom = D (U - M) x^-1, D = make / commodity output; L = (I - A_dom)^-1.
pme_io_model <- function(use, make, imports, va_rows = c("V00100", "V00200", "V00300")) {
  tot <- function(z) grepl("^T0", z)
  mk <- make[!tot(make$row_code) & !tot(make$col_code) & is.finite(make$value), ]
  ind <- sort(unique(mk$row_code)); com <- sort(unique(c(mk$col_code, use$row_code[!tot(use$row_code) & !use$row_code %in% va_rows])))
  mat <- function(d, rows, cols) {
    m <- matrix(0, length(rows), length(cols), dimnames = list(rows, cols))
    d <- d[d$row_code %in% rows & d$col_code %in% cols & is.finite(d$value), ]
    i <- cbind(match(d$row_code, rows), match(d$col_code, cols)); m[i] <- d$value; m
  }
  V <- mat(mk, ind, com); U <- mat(use, com, ind); M <- pmin(pmax(mat(imports, com, ind), 0), pmax(U, 0)); W <- mat(use, va_rows, ind)
  x <- rowSums(V); q <- colSums(V)
  D <- sweep(V, 2, ifelse(q > 0, q, 1), "/")
  Bd <- sweep(U - M, 2, ifelse(x > 0, x, 1), "/")
  L <- solve(diag(length(ind)) - D %*% Bd); dimnames(L) <- list(ind, ind)
  # domestic share of purchases: intermediate use, and private fixed investment (equipment and structures bought as capex).
  # A commodity never bought for one purpose takes the other's share; one with US output and no recorded purchase is domestic.
  share <- function(uu, mm) ifelse(uu > 0, 1 - pmin(1, pmax(0, mm) / ifelse(uu > 0, uu, 1)), NA)
  inv <- c("F02E00", "F02N00", "F02R00", "F02S00")
  s_int <- share(rowSums(pmax(U, 0)), rowSums(M)); s_inv <- share(rowSums(pmax(mat(use, com, inv), 0)), rowSums(mat(imports, com, inv)))
  pick <- function(a, b) { z <- ifelse(is.na(a), b, a); ifelse(q > 0, ifelse(is.na(z), 1, z), 0) }
  list(industries = ind, commodities = com, output = x, D = D, L = L, va = colSums(W) / ifelse(x > 0, x, 1), comp = W["V00100", ] / ifelse(x > 0, x, 1),
       dom_share = pick(s_int, s_inv), dom_share_inv = pick(s_inv, s_int))
}

# Compensation per full-time-equivalent worker ($ thousand) for each detailed industry: the longest matching code prefix in
# comp_fte (code, comp_per_fte). Prefixes such as "3361MV" or "44RT" are expanded by the caller. Falls back to `default`.
pme_match_prefix <- function(codes, prefixes, values, default) {
  vapply(codes, function(z) {
    k <- which(startsWith(z, prefixes)); if (!length(k)) return(default)
    values[k[which.max(nchar(prefixes[k]))]]
  }, numeric(1), USE.NAMES = FALSE)
}

# Per $1 of purchases of each commodity: domestic share, US value added, compensation, and jobs per $m (FTE), all suppliers.
# purpose "investment" uses the domestic share of capital purchases (capex), "intermediate" that of operating inputs.
pme_commodity_multipliers <- function(io, comp_per_fte, purpose = c("intermediate", "investment")) {
  ds <- if (match.arg(purpose) == "investment") io$dom_share_inv else io$dom_share
  X <- io$L %*% sweep(io$D, 2, ds, "*")    # industry output per $1 of commodity purchased
  data.frame(bea_code = io$commodities, dom_share = unname(ds), va = as.numeric(crossprod(X, io$va)),
             comp = as.numeric(crossprod(X, io$comp)), jobs_per_m = as.numeric(crossprod(X, io$comp / comp_per_fte)) * 1000, stringsAsFactors = FALSE)
}

# Impact per unit of one recipe (rows: item, bea_code, usd_per_unit, tracked) with an output value per unit (NA for capex,
# where the spending itself is final demand and "direct" is the first-tier contractor, so everything is supplier value added).
# Rows coded LABOUR (payroll), VALUE_ADDED (e.g. property tax) and CAPEX (sustaining capital) are not purchases of the plant's
# operations. UNALLOCATED costs are purchases with no supplier effect (contents unknown). import_share: share of "Process
# equipment" rows bought abroad (capex recipes); other equipment keeps BEA's share. Optional column us_share: US-made share of
# an input, where BEA's average for
# the commodity is wrong for the battery-grade product (e.g. foil, separator, nickel sulphate); NA keeps the table's share.
pme_recipe_impact <- function(recipe, mult, price = NA_real_, import_share = NULL) {
  r <- recipe[recipe$bea_code != "SHARE", ]
  buy <- r[!r$bea_code %in% c("LABOUR", "VALUE_ADDED", "CAPEX"), ]; free <- buy[!buy$tracked & buy$bea_code != "UNALLOCATED", ]
  k <- match(free$bea_code, mult$bea_code); if (anyNA(k)) stop("no multiplier for: ", paste(unique(free$bea_code[is.na(k)]), collapse = ", "))
  scale <- rep(1, nrow(free))
  if (!is.null(free$us_share)) { h <- !is.na(free$us_share); scale[h] <- ifelse(mult$dom_share[k][h] > 0, free$us_share[h] / mult$dom_share[k][h], 0) }
  if (!is.null(import_share) && !is.na(import_share)) {
    e <- grepl("^Process equipment", free$item); ds <- mult$dom_share[k]
    scale[e] <- ifelse(ds[e] > 0, pmin(1, (1 - import_share) / ds[e]), 0)
  }
  data.frame(purchases = sum(buy$usd_per_unit), unallocated = sum(buy$usd_per_unit[buy$bea_code == "UNALLOCATED"]), purchases_tracked = sum(buy$usd_per_unit[buy$tracked]), labour = sum(r$usd_per_unit[r$bea_code == "LABOUR"]),
             direct_va = if (is.na(price)) 0 else price - sum(buy$usd_per_unit),
             supplier_va = sum(free$usd_per_unit * mult$va[k] * scale), supplier_jobs = sum(free$usd_per_unit * mult$jobs_per_m[k] * scale) / 1e6)
}

# Cost at maturity relative to a first plant: (plants finished before this wave + 1)^b, then (1 - annual)^years within the plant.
# Plants started together do not learn from each other (R/portfolio/pm_build.R, pm_follow_on_rows).
pme_learning_factor <- function(finished_before, b = 0, annual = 0, years = 0) (finished_before + 1)^b * (1 - annual)^years

# Intervention rows at the start year each portfolio row uses. row_at(row, year) is pm_row_at: some values change with the year.
pme_rows_at <- function(portfolio, interventions, row_at) {
  for (q in seq_len(nrow(portfolio))) { i <- match(portfolio$intervention_id[q], interventions$intervention_id); if (is.na(i)) stop("portfolio rows missing from interventions")
    r <- row_at(as.list(interventions[i, ]), as.numeric(portfolio$start_year[q])); for (v in intersect(c("gross_capacity", "additionality"), names(r))) interventions[i, v] <- r[[v]] }
  interventions
}

# Steady-state US output added by a solved portfolio, per intervention: tranches x expected plant output x additionality. Counts
# US plants the portfolio brings about: supported plants and the follow-on plants the market then builds at no federal cost
# (instrument follow_on_market). The committed pipeline (existing_policy) is not policy-induced. Investment is scaled by
# additionality too (the portfolio table reports it gross). finished_before: plants of the first wave behind a second-wave row.
pme_added_output <- function(portfolio, interventions) {
  num <- function(z) { z <- suppressWarnings(as.numeric(z)); z[is.na(z)] <- 0; z }
  ins <- portfolio$instruments; if (is.null(ins)) ins <- interventions$instruments[match(portfolio$intervention_id, interventions$intervention_id)]
  p <- portfolio[portfolio$delivery == "domestic" & !ins %in% "existing_policy", , drop = FALSE]
  if (!nrow(p)) return(data.frame(intervention_id = character(0), capability_id = character(0), finished_before = numeric(0), output = numeric(0), jobs = numeric(0), investment = numeric(0)))
  i <- match(p$intervention_id, interventions$intervention_id); if (anyNA(i)) stop("portfolio rows missing from interventions")
  dec <- num(interventions$tranche_decay[i]); dec[dec <= 0] <- 1; n <- num(p$tranches_used); add <- num(interventions$additionality[i])
  eff <- ifelse(abs(dec - 1) < 1e-9, n, (1 - dec^n) / (1 - ifelse(abs(dec - 1) < 1e-9, 0, dec)))
  data.frame(intervention_id = p$intervention_id, capability_id = p$capability_id, finished_before = if (is.null(interventions$follows_min_plants)) 0 else num(interventions$follows_min_plants[i]),
             output = eff * num(interventions$gross_capacity[i]) * add, jobs = num(p$jobs), investment = num(p$investment) * add, stringsAsFactors = FALSE)
}

# Annual (operations) and one-off (construction) GDP and jobs of a portfolio, $m and jobs.
#   stage: per recipe id, price, purchases of tracked and other inputs and the supplier impact per output unit
#          (pme_recipe_impact), capex impact per $ of capex, unit_scale (recipe units per model unit: 1000 t per kt).
#   key_of maps intervention rows to recipe ids. learning: list(b, annual, years) scales purchases of non-tracked inputs and
#          their supplier effect; tracked battery inputs stay at the market price. Empty list = first-plant costs.
#   net_job_share: c(low, central, high) US net jobs per additional DIRECT job (as in pm_outcomes). No net figure for GDP.
pme_portfolio_impact <- function(added, stage, key_of, learning = list(), net_job_share = c(0.05, 0.3, 0.7)) {
  z <- list(output_value = 0, direct_va = 0, supplier_va = 0, direct_jobs = 0, supplier_jobs = 0, construction_va = 0, construction_job_years = 0, investment = 0)
  if (nrow(added)) {
    k <- match(key_of(added), stage$recipe); if (anyNA(k)) stop("no stage recipe for: ", paste(unique(added$intervention_id[is.na(k)]), collapse = ", "))
    u <- added$output * stage$unit_scale[k]
    f <- if (length(learning)) pme_learning_factor(added$finished_before, learning$b, learning$annual, learning$years) else rep(1, nrow(added))
    other <- stage$purchases[k] - stage$purchases_tracked[k]
    z <- list(output_value = sum(u * stage$price[k]) / 1e6, direct_va = sum(u * (stage$price[k] - stage$purchases_tracked[k] - other * f)) / 1e6,
              supplier_va = sum(u * stage$supplier_va[k] * f) / 1e6, direct_jobs = sum(added$jobs), supplier_jobs = sum(u * stage$supplier_jobs[k] * f),
              construction_va = sum(added$investment * stage$capex_va[k]), construction_job_years = sum(added$investment * 1e6 * stage$capex_jobs[k]), investment = sum(added$investment))
  }
  z <- as.data.frame(z)
  z$gdp <- z$direct_va + z$supplier_va; z$jobs <- z$direct_jobs + z$supplier_jobs
  z$direct_jobs_net_low <- z$direct_jobs * net_job_share[1]; z$direct_jobs_net <- z$direct_jobs * net_job_share[2]; z$direct_jobs_net_high <- z$direct_jobs * net_job_share[3]
  z
}

# Value added, jobs and purchases per unit of output of each stage, from its cost recipe (stage_recipes.csv) and plant settings.
# plants: named list of plant settings; case: central, low or high US content. Stops if a recipe no longer sums to the plant's cost.
pme_stage_table <- function(plants, rec, mult, case = "central") do.call(rbind, lapply(names(plants), function(s) {
  p <- plants[[s]]; op <- rec[rec$stage == s & rec$kind == "opex", ]; cx <- rec[rec$stage == s & rec$kind == "capex", ]
  unit_cost <- p$var_cost + p$fixed_opex / (p$capacity * p$utilization); cap_cost <- p$capex / p$capacity
  if (abs(sum(op$usd_per_unit) / unit_cost - 1) > 1e-3) stop(s, ": operating recipe does not sum to the plant config; update stage_recipes.csv")
  if (abs(sum(cx$usd_per_unit[cx$bea_code != "SHARE"]) / cap_cost - 1) > 1e-3) stop(s, ": capex recipe does not sum to the plant config")
  sh <- cx[cx$bea_code == "SHARE", ]; share <- suppressWarnings(as.numeric(switch(case, central = sh$usd_per_unit, low = sh$high, high = sh$low)))   # low US content = high import share
  if (!length(share) || is.na(share)) share <- min(0.95, max(0.05, sh$usd_per_unit + c(low = 0.15, central = 0, high = -0.15)[[case]]))
  op$us_share <- suppressWarnings(as.numeric(op[[paste0("us_", case)]]))
  o <- pme_recipe_impact(op, mult[mult$purpose == "intermediate", ], p$price)
  k <- pme_recipe_impact(cx, mult[mult$purpose == "investment", ], import_share = share)
  data.frame(recipe = s, us_content = case, equipment_import_share = share, price = p$price, unit_scale = if (grepl("CELLS", s)) 1 else 1000, o,
             capex_unallocated = k$unallocated / cap_cost, capex_va = k$supplier_va / cap_cost, capex_jobs = k$supplier_jobs / cap_cost)
}))
