# Battery trade balance of a solved portfolio (pure; no IO). Reporting only. Method: docs/portfolio/ECONOMIC_IMPACT.md, "Trade balance".
# US demand for cells is fixed. At each stage, US use = what US plants downstream draw (chain links); use - US output = net
# imports (negative = exports). A new cell plant therefore cuts cell imports and raises imports of what it buys. Allied
# purchases move imports from China to partners at a premium; they do not change the volume imported.

# Annual volumes by capability in one year from the portfolio table: us (domestic plants, committed ones included) and ally
# (offtake and co-funded partner plants). Start year + lead time, linear ramp, plant life and additionality as in pm_profile.
# Stockpiles are not trade in a normal year.
pmt_volumes <- function(portfolio, interventions, year, caps) {
  num <- function(z) { z <- suppressWarnings(as.numeric(z)); z[is.na(z)] <- 0; z }
  out <- data.frame(capability_id = caps, us = 0, ally = 0)
  if (is.null(portfolio) || !nrow(portfolio)) return(out)
  i <- match(portfolio$intervention_id, interventions$intervention_id); if (anyNA(i)) stop("portfolio rows missing from interventions")
  iv <- interventions[i, ]; dec <- num(iv$tranche_decay); dec[dec <= 0] <- 1; n <- num(portfolio$tranches_used)
  eff <- ifelse(abs(dec - 1) < 1e-9, n, (1 - dec^n) / (1 - ifelse(abs(dec - 1) < 1e-9, 0, dec)))
  age <- year - num(portfolio$start_year) - num(iv$lead_time_years)
  run <- ifelse(age < 0 | age >= num(iv$life_years), 0, pmin(1, (age + 1) / pmax(1, num(iv$ramp_years))))
  v <- eff * num(iv$gross_capacity) * num(iv$additionality) * run
  add <- function(sel) vapply(caps, function(z) sum(v[sel & portfolio$capability_id == z]), numeric(1), USE.NAMES = FALSE)
  out$us <- add(portfolio$delivery == "domestic"); out$ally <- add(portfolio$delivery %in% c("sourcing", "partner", "joint"))
  out
}

# Physical balance. us, ally: total volumes (baseline + portfolio) named by capability; final: fixed US demand for the final
# products (cells); links: downstream, input, intensity (input units per downstream unit). no_origin: stages whose partner volume
# is not a supply for US plants (precursor: the partner baseline is precursor already inside imported cathode); what contracts
# do not cover there is reported as of unknown origin, not as Chinese.
pmt_balance <- function(us, ally, final, links, no_origin = character(0)) {
  caps <- names(us); use <- stats::setNames(numeric(length(caps)), caps); use[names(final)] <- final
  for (j in seq_len(nrow(links))) use[[links$input[j]]] <- use[[links$input[j]]] + links$intensity[j] * us[[links$downstream[j]]]
  net <- use - us; imp <- pmax(net, 0); al <- pmin(imp, ally[caps])
  un <- caps %in% no_origin
  data.frame(capability_id = caps, use = unname(use), us_output = unname(us), imports = unname(imp), imports_ally = unname(al), imports_china = ifelse(un, 0, unname(imp - al)),
             imports_unknown = ifelse(un, unname(imp - al), 0), exports = unname(pmax(-net, 0)))
}

# Values in $m: volume x world price (prices exclude US duties, as customs values do) x units per model unit.
pmt_value <- function(balance, price, unit_scale) {
  k <- price[balance$capability_id] * unit_scale[balance$capability_id] / 1e6
  for (v in c("imports", "imports_ally", "imports_china", "imports_unknown", "exports")) balance[[paste0(v, "_usd_m")]] <- unname(balance[[v]] * k)
  balance
}

# Imported content of the other inputs the funded plants buy each year ($m): purchases outside the battery chain less the US
# value added they support. Costs with unknown contents are assumed to be imported in the same proportion.
pmt_other_imports <- function(other_purchases, unallocated, supplier_va) {
  known <- other_purchases - unallocated
  ifelse(known > 0, (known - supplier_va) * other_purchases / known, 0)
}

# Premium paid to allied suppliers in one year ($m): offtake rows running that year x their annual cost above the market price.
pmt_allied_premium <- function(portfolio, interventions, year) {
  num <- function(z) { z <- suppressWarnings(as.numeric(z)); z[is.na(z)] <- 0; z }
  p <- portfolio[portfolio$delivery == "sourcing" & portfolio$instruments %in% "offtake", , drop = FALSE]; if (!nrow(p)) return(0)
  iv <- interventions[match(p$intervention_id, interventions$intervention_id), ]; age <- year - num(p$start_year) - num(iv$lead_time_years)
  run <- ifelse(age < 0 | age >= num(iv$life_years), 0, pmin(1, (age + 1) / pmax(1, num(iv$ramp_years))))
  sum(num(p$tranches_used) * num(iv$procurement_incremental_annual) * run)
}
