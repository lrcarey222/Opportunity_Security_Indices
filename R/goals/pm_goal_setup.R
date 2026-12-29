# Portfolio allocation model, goal layer: turn one tariff dataset into what pg_add_goals() needs (pure; no IO).
# Used by scripts/100 (tariff menu) and scripts/101 (tariff rates searched). Method: docs/portfolio/GOALS.md.

pg_recipe_key <- function(d) ifelse(grepl("^GRA_SYN_", d$intervention_id), "GRA_SYN", ifelse(d$capability_id == "US_GRAPHITE", "GRA_NAT", d$capability_id))

# What does not change with tariffs. bc, gp, gy: battery_chain.yml, graphite_plants.yml, goals.yml; mult, rec: supply-chain
# multipliers and stage recipes; sites: plant sites; base_iv: interventions of the untariffed dataset.
pg_inputs <- function(bc, gp, gy, mult, rec, sites, base_iv) {
  plants <- list(US_CELLS_NMC = bc$plants$cells_nmc_us, US_CELLS_LFP = bc$plants$cells_lfp_us, US_CAM_NMC = bc$plants$cathode_us, US_CAM_LFP = bc$plants$cathode_lfp_us,
               US_PCAM = bc$plants$pcam_us, US_LI_CHEM = bc$plants$lithium_us, GRA_SYN = gp$plants$synthetic_us, GRA_NAT = gp$plants$natural_us)
  stage <- pme_stage_table(plants, rec, mult, "central")
  lc <- list(b = bc$learning$b, annual = bc$learning$opex_learning_annual, years = bc$learning$opex_learning_years)
  shares <- do.call(rbind, lapply(pol_cap_stage()$capability_id, function(cc) { s <- pol_site_shares(sites, cc, gy$states$rule); cbind(capability_id = cc, stats::aggregate(list(share = s$share), list(state = s$state), sum)) }))
  jpu <- unlist(bc$outcomes$jobs_per_unit) * bc$outcomes$realisation_factor   # jobs per unit of capacity -> per unit of output, as scripts/61
  jpu <- jpu / vapply(names(jpu), function(k) as.numeric(plants[[k]]$utilization), numeric(1)); jpu[["US_GRAPHITE"]] <- jpu[["GRA_NAT"]]
  seg_of <- function(yr) lapply(c(ev = "ev", storage = "storage"), function(s) { v <- bc$segments[[s]]$lfp_share[[yr]]; list(gwh = bc$segments[[s]]$gwh[[yr]]$central, lfp_share = if (is.list(v)) v$central %||% v$default else v) })
  seg <- list("2030" = seg_of("2030"), "2035" = seg_of("2035"))
  list(bc = bc, gy = gy, stage = stage, lc = lc, plants = plants, base_iv = base_iv, seg = seg, jobs_per_unit = jpu, site_shares = shares)
}

# Room the duties leave US makers of each stage: what they add to its US price less what they add to the maker's inputs, as a share of
# the untariffed Chinese price. Below zero, duties on inputs squeeze US makers. The model has no response for plants already running
# (they would cut output or close), so packages that squeeze a stage by more than goals.yml `max_squeeze_share` are ruled out.
pg_duty_room <- function(tr, regime, intensity) { p <- pm_trade_prices(tr, regime, intensity); u <- attr(p, "upstream"); s <- names(p)
  stats::setNames((as.numeric(p) - as.numeric(u[s])) / as.numeric(unlist(tr$china_price)[s]), s) }

# Nickel cells US buyers use in a year under a package, GWh (as pg_credit_options() before any credit).
pg_nickel_use <- function(tr, regime, seg, intensity, yr) { l <- vapply(c("ev", "storage"), function(s) as.numeric(seg[[yr]][[s]]$lfp_share), numeric(1)); g <- vapply(c("ev", "storage"), function(s) as.numeric(seg[[yr]][[s]]$gwh), numeric(1))
  m <- function(r) { d <- pm_trade_prices(tr, r, intensity); pm_trade_mult(tr, vapply(l, function(z) (1 - z) * d[["cells_nmc"]] + z * d[["cells_lfp"]], numeric(1)), yr)[names(l)] }
  sum(g / m(tr$demand_anchor %||% "none") * m(regime) * (1 - l)) }

# One tariff package. regime: its name in bc$trade$regimes; data, y: its dataset and scenario file (scripts/61).
pg_package <- function(data, y, regime, inp, levels = inp$gy$credits$levels) {
  bc <- inp$bc; gy <- inp$gy; stage <- inp$stage; lc <- inp$lc; plants <- inp$plants; base_iv <- inp$base_iv; seg <- inp$seg; key_of <- pg_recipe_key
  sc <- pm_compose_scenario(y, gy$base_scenario); sc$objective <- list(type = "min_fiscal", weights = list(), epsilon = list())
  iv <- data$interventions; caps <- data$capabilities$capability_id
  dm <- stats::setNames(vapply(caps, function(cc) as.numeric(sc$economic$demand_mult[[cc]] %||% 1), numeric(1)), caps)
  op <- function(k) { v <- pm_outcome_param(data, k); if (is.na(v)) 0 else v }
  px <- stats::setNames(vapply(plants, function(p) as.numeric(p$price), numeric(1)), names(plants)); px[["US_GRAPHITE"]] <- px[["GRA_NAT"]]
  us1 <- stats::setNames(ifelse(grepl("CELLS", caps), 1, 1000), caps)
  d <- iv[iv$delivery == "domestic", ]; fin <- pm_num0(d$follows_min_plants)
  oth <- function(k, f) stage$unit_scale[k] * f * pmt_other_imports(stage$purchases[k] - stage$purchases_tracked[k], stage$unallocated[k], stage$supplier_va[k]) / 1e6
  kb <- match(ifelse(caps == "US_GRAPHITE", "GRA_NAT", caps), stage$recipe)
  base <- pg_output_values(data.frame(intervention_id = caps, capability_id = caps, delivery = "domestic"), stage, key_of, list())
  sk <- c(US_LI_CHEM = "lithium", US_PCAM = "pcam", US_CAM_NMC = "cam_nmc", US_CAM_LFP = "cam_lfp", US_GRAPHITE = "aam", US_CELLS_NMC = "cells_nmc", US_CELLS_LFP = "cells_lfp")
  pr <- pm_trade_prices(bc$trade, regime, bc$intensity); mm <- ifelse(grepl("CELLS", names(sk)), 1, 1e-3); rise <- stats::setNames(as.numeric(pr[sk]) * mm, names(sk))   # $/kWh x GWh or $/t x kt / 1e3 = $m
  dk <- c("US_CELLS_NMC", "US_CELLS_LFP", "US_CAM_LFP", "US_GRAPHITE"); du <- bc$trade$regimes[[regime]]                # stages with duty revenue on record
  duty <- list(unit = stats::setNames(vapply(dk, function(k) as.numeric(du[[sk[[k]]]] %||% 0) * as.numeric(bc$trade$china_price[[sk[[k]]]]) * mm[[match(k, names(sk))]], numeric(1)), dk),
               raised = stats::setNames(vapply(dk, function(k) op(paste0("trade_revenue_2035_", sk[[k]])), numeric(1)), dk))
  # stands alone without duties: the untariffed dataset's answer; market follow-on rows it lacks (_U<n>) take the same plant's _F<n> row
  id <- iv$intervention_id; fb <- match(id, base_iv$intervention_id); miss <- is.na(fb); fb[miss] <- match(sub("_U([0-9]+)$", "_F\\1", id[miss]), base_iv$intervention_id)
  if (any(is.na(fb) & !iv$instruments %in% "existing_policy")) stop("no untariffed row for ", paste(id[is.na(fb) & !iv$instruments %in% "existing_policy"], collapse = ", "))
  alone <- stats::setNames(pm_num0(base_iv$competitive_share[fb]), id)
  # duty revenue by year before any new policy, per stage: 2035 by stage from the dataset, and the 2030 total that its present value implies
  pvc <- bc$trade$pv; r35 <- duty$raised; r30 <- if (sum(r35) > 0) (op("trade_revenue_pv_usd_m") - pm_trade_pv(0, 1, pvc) * sum(r35)) / pm_trade_pv(1, 0, pvc) else 0
  # The dataset (scripts/61 adv()) leaves the nickel-cell plants the market builds from 2031 in the import volume: take them out here
  mb <- grepl("^MARKET_", id) & iv$capability_id == "US_CELLS_NMC"; mb <- sum(pm_num0(iv$gross_capacity[mb]) * pm_num0(iv$additionality[mb])); lk <- data$chain_links
  ga <- pm_num0(lk$intensity[lk$input == "US_GRAPHITE" & lk$downstream == "US_CELLS_NMC"])[1]   # their graphite is no longer inside an imported cell, so it pays its own duty
  if (mb > 0 && sum(r35) > 0) { was <- r35; r35[["US_CELLS_NMC"]] <- max(0, r35[["US_CELLS_NMC"]] - mb * duty$unit[["US_CELLS_NMC"]])
    if (duty$unit[["US_CELLS_NMC"]] > 0) r35[["US_GRAPHITE"]] <- r35[["US_GRAPHITE"]] + duty$unit[["US_GRAPHITE"]] * ga * (was - r35)[["US_CELLS_NMC"]] / duty$unit[["US_CELLS_NMC"]]
    early <- was / sum(was) * r30 } else early <- if (sum(r35) > 0) r35 / sum(r35) * r30 else r35
  duty$raised <- r35; yv <- pm_years(sc); dsc <- (1 + pvc$discount)^-(yv - pvc$base_year)
  duty$by_year <- vapply(pm_years(sc), function(v) { z <- pg_path(1, 0, v); early * z + r35 * (1 - z) }, numeric(length(dk))); rownames(duty$by_year) <- dk
  # 45X the package changes: the credit of plants the market builds behind the duties (credit_change_pv_usd_m, paid 2031-32 as the
  # credit phases down), and of today's nickel-cell plants, whose output follows demand, against what they claim under today's duties
  cp <- pm_package_policy(bc$packages$counterfactual_cells, bc$plants$cells_nmc_us, yv[1]); r45 <- numeric(length(yv)); r45[seq_along(cp$incentive_shares)] <- cp$production_incentive * cp$incentive_shares / 1e6   # $m per GWh by year
  cy <- r45 * (yv %in% 2031:2032); cap <- data$capabilities[match("US_CELLS_NMC", data$capabilities$capability_id), ]; ns <- if (isTRUE(cap$baseline_scales_with_demand)) pm_num0(cap$baseline_domestic) / cap$demand_target else 0
  use <- function(r) pg_path(pg_nickel_use(bc$trade, r, seg, bc$intensity, "2030"), pg_nickel_use(bc$trade, r, seg, bc$intensity, "2035"), yv)
  duty$market_credit <- op("credit_change_pv_usd_m") * cy / sum(cy * dsc) + ns * (use(regime) - use(gy$today$regime)) * r45; cpv <- sum(duty$market_credit * dsc)
  window <- c(gy$credits$first_year, gy$credits$last_year); yrs <- pm_years(sc)
  crd <- pg_credit_options(bc$trade, regime, seg, bc$intensity, levels, window, yrs, sc$discount_rate)
  if (!is.null(crd)) { x45 <- sweep(ns * crd$gwh$US_CELLS_NMC, 2, r45, `*`); crd$fiscal <- crd$fiscal + x45; crd$table$fiscal_pv <- crd$table$fiscal_pv + as.numeric(x45 %*% dsc) }   # 45X on the extra US cells a buyer credit sells
  list(regime = regime, data = data, sc = sc, g = list(
    credits = crd,
    output = pg_output_values(iv, stage, key_of, lc), jobs_per_unit = inp$jobs_per_unit,
    other_imports = stats::setNames(oth(match(key_of(d), stage$recipe), pme_learning_factor(fin, lc$b, lc$annual, lc$years)), d$intervention_id),
    base_values = data.frame(capability_id = caps, gdp = base$gdp, supplier_jobs = base$supplier_jobs, other_imports = oth(kb, 1)),
    chain_trade = pg_chain_trade_values(caps, data$chain_links, px, us1), cell_price = px[unlist(gy$cells)] / 1e6,
    price_rise = rise, duty = duty, competitive_share = alone, export_share = gy$export_share_of_use,
    premium = stats::setNames(pm_num0(base_iv$procurement_incremental_annual), base_iv$intervention_id), site_shares = inp$site_shares, state_min_usd_m = gy$states$min_usd_m,
    regime = list(buyer_cost_pv = op("trade_buyer_cost_pv_usd_m"), deadweight_pv = op("trade_deadweight_pv_usd_m"), climate_mt = op("trade_deployment_emissions_mt_cum"),
                  revenue_pv = sum(colSums(duty$by_year) * dsc), market_credit_pv = cpv, foreign_rent_pv = op("trade_foreign_rent_pv_usd_m")),
    demand_mult = as.list(dm), cells = unlist(gy$cells), year = gy$year, disruption = gy$disruption))
}
