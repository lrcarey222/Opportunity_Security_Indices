# Portfolio allocation model: outcomes as goals, in normal years as well as in a cutoff (pure; no IO).
# Method, sources and limits: docs/portfolio/GOALS.md. This layer takes a model already built by pm_build_model() and adds to it,
# so R/portfolio and every stored result stay as they are.
#
# Goals (all "more is better"; each is a linear expression in the model's variables plus a constant for the tariff package):
#   security       lowest trusted share of US cell demand (nickel or LFP) in the cutoff year tested
#   competitive    yearly output of new US plants that could stand alone after learning WITHOUT any duty, $m at untariffed prices
#                  less the battery materials bought from other stages (so stages add up without counting anything twice)
#   gdp            US value added in the test year, $m: funded plants, plants the market builds, and their US suppliers
#   jobs           operating jobs in the test year, plants and US suppliers (gross)
#   trade_balance  US battery trade balance in the test year, $m
#   affordability  what buyers gain, $m PV, against untariffed prices and no credit (so tariffs make it negative)
#   climate        lifetime Mt CO2e avoided: normal-year deployment gained or lost, plus making goods in the US rather than China
#                  (plants running in the test year, output that is sold)
#   states         states expected to receive at least `state_min_usd_m` of investment, each matched to a plant of its own
# Output beyond what US buyers can use (plus an export allowance) earns nothing on any goal: there is no modelled buyer for it.
# Plants that are not yet running in the test year earn nothing either, except that `states` counts plants under construction.
# New lever: buyer credits per kWh for EVs and storage. A credit is paid on every unit bought, not only the extra ones.

pg_goal_names <- c("security", "competitive", "gdp", "jobs", "trade_balance", "affordability", "climate", "states")

# ---- buyer credits ------------------------------------------------------------------------------------------------------

# Yearly values from 2030 and 2035 values: flat before 2030, linear between, flat after (as pm_trade_pv).
pg_path <- function(v30, v35, years) ifelse(years <= 2030, v30, ifelse(years <= 2035, v30 + (v35 - v30) * (years - 2030) / 5, v35))

# One row per segment x credit level under one tariff package. tr: battery_chain.yml trade block; seg: per year ("2030", "2035")
# list(ev, storage) of list(gwh, lfp_share) as configured; intensity: BatPaC block; window: c(first, last) year of the credit.
# Demand responds as it does to a duty (pm_trade_mult), with the credit taken off the price. `fiscal` is a matrix, option x year.
pg_credit_options <- function(tr, regime, seg, intensity, levels, window, years, discount = 0.03, base_year = years[1]) {
  dp <- pm_trade_prices(tr, regime, intensity); dpa <- pm_trade_prices(tr, tr$demand_anchor %||% "none", intensity)
  h <- tr$harberger %||% 0.5; av <- tr$avoided_mt_per_gwh
  mix <- function(d, l) (1 - l) * d[["cells_nmc"]] + l * d[["cells_lfp"]]
  one <- function(s, cr, yr) {
    l <- vapply(c("ev", "storage"), function(q) as.numeric(seg[[yr]][[q]]$lfp_share), numeric(1))
    d <- vapply(l, function(z) mix(dp, z), numeric(1)); da <- vapply(l, function(z) mix(dpa, z), numeric(1))
    u <- seg[[yr]][[s]]$gwh / pm_trade_mult(tr, da, yr)[[s]]
    d1 <- d; d1[[s]] <- d[[s]] - cr
    g0 <- u * pm_trade_mult(tr, d, yr)[[s]]; g1 <- u * pm_trade_mult(tr, d1, yr)[[s]]
    dw <- function(x, g) h * x * (u - g)                      # real loss from a price away from the untariffed cost
    a <- if (s == "ev") (1 - l[["ev"]]) * av$ev_nmc + l[["ev"]] * av$ev_lfp else av$storage
    c(gwh = g1 - g0, nmc = (g1 - g0) * (1 - l[[s]]), lfp = (g1 - g0) * l[[s]], fiscal = cr * g1, saving = cr * (g0 + g1) / 2,
      deadweight = dw(d1[[s]], g1) - dw(d[[s]], g0), mt = (g1 - g0) * a)
  }
  on <- years >= window[1] & years <= window[2]; disc <- (1 + discount)^-(years - base_year)
  rows <- list(); fis <- list(); ny <- list(); ly <- list()
  for (s in names(levels)) for (cr in as.numeric(unlist(levels[[s]]))) {
    a <- one(s, cr, "2030"); b <- one(s, cr, "2035"); y <- function(k) pg_path(a[[k]], b[[k]], years) * on
    fis[[length(fis) + 1]] <- y("fiscal"); ny[[length(ny) + 1]] <- y("nmc"); ly[[length(ly) + 1]] <- y("lfp")
    rows[[length(rows) + 1]] <- data.frame(option_id = sprintf("CREDIT_%s_%g", toupper(s), cr), segment = s, credit_usd_kwh = cr,
      gwh_2035 = b[["gwh"]] * any(on & years == 2035), nmc_2035 = b[["nmc"]] * any(on & years == 2035), lfp_2035 = b[["lfp"]] * any(on & years == 2035),
      nmc_pv = sum(y("nmc") * disc), lfp_pv = sum(y("lfp") * disc),   # discounted GWh, for duty revenue on the extra imports
      fiscal_pv = sum(y("fiscal") * disc), saving_pv = sum(y("saving") * disc), deadweight_pv = sum(y("deadweight") * disc), climate_mt = sum(y("mt")))
  }
  if (!length(rows)) return(NULL)
  list(table = do.call(rbind, rows), fiscal = do.call(rbind, fis), gwh = list(US_CELLS_NMC = do.call(rbind, ny), US_CELLS_LFP = do.call(rbind, ly)))
}

# ---- value of one unit of output ----------------------------------------------------------------------------------------

# GDP and jobs per unit of expected US output of each intervention: data.frame(intervention_id, gdp, supplier_jobs).
# stage: recipe table (pme_recipe_impact per recipe); key_of maps rows to recipes; learning as in pme_portfolio_impact.
pg_output_values <- function(iv, stage, key_of, learning = list()) {
  d <- iv[iv$delivery == "domestic", , drop = FALSE]
  fin <- if (is.null(d$follows_min_plants)) rep(0, nrow(d)) else pm_num0(d$follows_min_plants)
  z <- do.call(rbind, lapply(seq_len(nrow(d)), function(i) pme_portfolio_impact(data.frame(intervention_id = d$intervention_id[i],
    capability_id = d$capability_id[i], finished_before = fin[i], output = 1, jobs = 0, investment = 0), stage, key_of, learning)))
  data.frame(intervention_id = d$intervention_id, gdp = z$gdp, supplier_jobs = z$supplier_jobs, stringsAsFactors = FALSE)
}

# Trade balance change ($m a year) per unit of US output of each capability, inside the battery chain: the output replaces an import
# (or is exported) at the world price, and the inputs it draws are bought at world prices. price: $ per recipe unit; us1: recipe
# units per model unit. Linear counterpart of pmt_balance() + pmt_value().
pg_chain_trade_values <- function(caps, links, price, us1) {
  p <- price[caps] * us1[caps] / 1e6
  stats::setNames(vapply(caps, function(cc) { l <- links[links$downstream == cc, , drop = FALSE]
    p[[cc]] - sum(l$intensity * p[match(l$input, caps)]) }, numeric(1)), caps)
}

# ---- adding goals to a built model --------------------------------------------------------------------------------------

# g: list(credits = pg_credit_options() or NULL, output = pg_output_values(), jobs_per_unit (direct jobs by capability, for output the
#   intervention table gives no jobs for), other_imports (by intervention: $m of other imported inputs per unit), chain_trade
#   (by capability), cell_price (the same for cells), premium (by intervention, $m a year per tranche, untariffed),
#   site_shares (capability_id, state, share), state_min_usd_m, regime = list(buyer_cost_pv, deadweight_pv, climate_mt), cells, year,
#   competitive_share (by intervention, from the untariffed dataset), price_rise ($m per model unit by capability under the duties),
#   duty ($m of duty per model unit imported, by capability), export_share (sales abroad allowed, share of US use)).
pg_add_goals <- function(model, g) {
  m <- model; Z <- m$Z; iv <- m$data$interventions; capt <- m$data$capabilities; years <- m$years; n0 <- nrow(m$var)
  row_i <- match(Z$id, iv$intervention_id); committed <- iv$instruments[row_i] %in% "existing_policy"
  vars <- list(); rows <- list(); A <- list(i = integer(0), j = integer(0), v = numeric(0)); nr <- m$A$nrow; nv <- n0
  addvar <- function(name, type, lb, ub) { nv <<- nv + 1; vars[[length(vars) + 1]] <<- data.frame(name = name, type = type, lb = lb, ub = ub); nv }
  addrow <- function(name, vv, cc, dir, rhs, group = "goal") { nr <<- nr + 1; k <- cc != 0
    A$i <<- c(A$i, rep(nr, sum(k))); A$j <<- c(A$j, vv[k]); A$v <<- c(A$v, cc[k])
    rows[[length(rows) + 1]] <<- data.frame(name = name, group = group, dir = dir, rhs = rhs, requirement = FALSE, scale = 1) }
  addcoef <- function(name, vv, cc) { r <- match(name, m$row$name); if (is.na(r)) stop("goal layer: no row ", name)
    k <- cc != 0; A$i <<- c(A$i, rep(r, sum(k))); A$j <<- c(A$j, vv[k]); A$v <<- c(A$v, cc[k]) }
  ref <- match(max(g$year), years); jj <- function(v) if (nrow(Z)) v else numeric(0)
  num <- function(v) { v[is.na(v)] <- 0; v }
  peak <- jj(apply(m$CY, 1, max)); now <- jj(m$CY[, ref]); run <- num(now / peak)   # run: share of full output reached in the test year

  # --- credits: one level per segment, paid from the budget; the extra demand enters cell demand
  cr <- g$credits$table; q <- integer(0)
  if (!is.null(cr) && nrow(cr)) {
    q <- vapply(seq_len(nrow(cr)), function(k) addvar(sprintf("credit[%s]", cr$option_id[k]), "I", 0, 1), numeric(1))
    for (s in unique(cr$segment)) addrow(sprintf("one_credit[%s]", s), q[cr$segment == s], rep(1, sum(cr$segment == s)), "<=", 1, "exclusive")
    for (yy in seq_along(years)) if (any(g$credits$fiscal[, yy] != 0)) addcoef(sprintf("budget[%d]", years[yy]), q, g$credits$fiscal[, yy])
  } else cr <- data.frame(segment = character(0), nmc_2035 = numeric(0), lfp_2035 = numeric(0), fiscal_pv = numeric(0), saving_pv = numeric(0), deadweight_pv = numeric(0), climate_mt = numeric(0))
  dd <- list(US_CELLS_NMC = cr$nmc_2035, US_CELLS_LFP = cr$lfp_2035)   # extra cell demand per option, GWh
  # baselines defined as a share of demand grow with it (US nickel-cell plants already feed most US-built EVs)
  shr <- function(cid, col) { r <- capt[capt$capability_id == cid, ]; if (isTRUE(r$baseline_scales_with_demand) && r$demand_target > 0) pm_num0(r[[col]]) / r$demand_target else 0 }

  # --- security: lowest trusted share of cell demand. coverage x (demand + extra) is a product of the share and a yes/no choice,
  # replaced exactly by a variable p >= share - (1 - choice), p >= 0 (the share is at most 1)
  dis <- g$disruption; yr <- max(g$year); mv <- addvar("goal_security", "C", 0, 1); prod <- integer(0)
  if (length(q)) { prod <- vapply(q, function(k) addvar(sprintf("security_x_%d", k), "C", 0, 1), numeric(1))
    for (k in seq_along(q)) addrow(sprintf("security_product[%d]", k), c(prod[k], mv, q[k]), c(1, -1, -1), ">=", -1) }
  for (cid in g$cells) {
    key <- paste(cid, dis, yr, sep = "|"); sc <- m$stage_cov[[key]]; if (is.null(sc)) stop("goal layer: no coverage for ", key)
    addrow(sprintf("goal_security[%s]", cid), c(sc$expr$vars, mv, prod), c(sc$expr$coefs, -sc$demand, -dd[[cid]]), ">=", -sc$expr$const)
    if (length(q) && any(dd[[cid]] != 0)) {
      fl <- sprintf("resilience[%s,%s,%d]", cid, dis, yr)
      if (fl %in% m$row$name) addcoef(fl, q, -pm_floor(m$scenario, cid) * dd[[cid]])   # a floor is a share of the larger demand
      sd <- shr(cid, "baseline_domestic") * pm_survival(m$data, dis, cid, "domestic"); sp <- shr(cid, "baseline_partner") * pm_survival(m$data, dis, cid, "partner")
      if (sd > 0) addcoef(sprintf("chain_dom[%s,%s,%d]", cid, dis, yr), q, -sd * dd[[cid]])
      if (sp > 0) {
        addcoef(sprintf("chain_par[%s,%s,%d]", cid, dis, yr), q, -sp * dd[[cid]])
        lk <- m$data$chain_links; lk <- lk[lk$downstream == cid, , drop = FALSE]
        for (l in seq_len(nrow(lk))) { sh <- pm_num0(lk$partner_china_share[l]) * (1 - pm_embedded_survival(m$data, dis, lk$input[l]))
          if (sh > 0) addcoef(sprintf("chain_embedded[%s,%s,%s,%d]", cid, lk$input[l], dis, yr), q, -lk$intensity[l] * (1 - sh) * sp * dd[[cid]]) }
      } } }

  # --- GDP, jobs and trade, all in the test year (the year security is tested in)
  dom <- Z$delivery == "domestic"; o <- match(Z$id, g$output$intervention_id); caps <- capt$capability_id
  gdp_z <- num(ifelse(dom, now * g$output$gdp[o], 0))
  job_z <- num(ifelse(dom, ifelse(committed, now * num(g$jobs_per_unit[Z$capability_id]), m$metrics$jobs * run) + now * g$output$supplier_jobs[o], 0))
  trd_z <- num(ifelse(dom, now * (g$chain_trade[Z$capability_id] - num(g$other_imports[Z$id])), 0))
  # allied offtake costs the untariffed premium or, if higher, the price rise the duties allow the supplier to charge
  rise <- num(g$price_rise[caps]); names(rise) <- caps; ally <- !committed & Z$delivery %in% c("sourcing", "partner")   # offtake and allied joint ventures
  trd_z <- trd_z - num(ifelse(ally, pmax(num(g$premium[Z$id]) * run, now * rise[Z$capability_id]), 0))
  # what the package sets regardless of the portfolio: baseline plants, final demand, and the price rise paid to allied suppliers
  scl <- function(col) stats::setNames(vapply(caps, function(cc) { r <- capt[capt$capability_id == cc, ]
    pm_num0(r[[col]]) * (if (isTRUE(r$baseline_scales_with_demand)) g$demand_mult[[cc]] else 1) }, numeric(1)), caps)
  bd <- scl("baseline_domestic"); bp <- scl("baseline_partner") + vapply(caps, function(cc) sum(now[committed & Z$delivery != "domestic" & Z$capability_id == cc]), numeric(1))
  b <- g$base_values; bk <- match(caps, b$capability_id); final <- stats::setNames(numeric(length(caps)), caps)
  for (cc in g$cells) final[[cc]] <- capt$demand_target[caps == cc] * g$demand_mult[[cc]]
  jb <- num(g$jobs_per_unit[caps]) + b$supplier_jobs[bk]; tb <- g$chain_trade[caps] - b$other_imports[bk]
  cst <- list(gdp = sum(bd * b$gdp[bk]), jobs = sum(bd * jb), trade_balance = sum(bd * tb) - sum(vapply(g$cells, function(cc) g$cell_price[[cc]] * final[[cc]], numeric(1))) - sum(bp * rise))
  per_q <- function(f) if (length(q)) Reduce(`+`, lapply(g$cells, function(cc) dd[[cc]] * f(cc, match(cc, caps), shr(cc, "baseline_domestic")))) else numeric(0)
  gdp_q <- per_q(function(cc, k, s) s * b$gdp[bk[k]]); job_q <- per_q(function(cc, k, s) s * jb[[k]])
  trd_q <- per_q(function(cc, k, s) s * tb[[k]] - g$cell_price[[cc]] - shr(cc, "baseline_partner") * rise[[cc]])

  # --- output no US buyer can use. unsold >= US output - US use - exports allowed; use of an input follows the downstream output
  # that is sold. Surplus that exists before any new policy is taken as sold. Loss per unsold unit = the highest value a unit adds.
  lk <- m$data$chain_links; ord <- caps[order(vapply(caps, function(cc) pg_depth(cc, lk), numeric(1)))]   # buyers before their suppliers
  un <- stats::setNames(vapply(caps, function(cc) addvar(sprintf("unsold[%s]", cc), "C", 0, 1e6), numeric(1)), caps); new <- dom & !committed
  own <- bd + vapply(caps, function(cc) sum(now[committed & dom & Z$capability_id == cc]), numeric(1)); xs <- g$export_share %||% 0
  outv <- lapply(stats::setNames(caps, caps), function(cc) list(v = c(Z$var[new & Z$capability_id == cc], q), c = c(now[new & Z$capability_id == cc], if (cc %in% g$cells) shr(cc, "baseline_domestic") * dd[[cc]] else rep(0, length(q)))))
  use0 <- final; for (cc in ord) for (l in which(lk$input == cc)) use0[[cc]] <- use0[[cc]] + lk$intensity[l] * own[[lk$downstream[l]]]
  for (cc in ord) { l <- which(lk$input == cc); f <- 1 + xs                              # unsold + (1 + exports) x use >= output
    uv <- if (cc %in% g$cells) q else integer(0); uc <- if (cc %in% g$cells) f * dd[[cc]] else numeric(0)
    for (k in l) { d <- lk$downstream[k]; uv <- c(uv, outv[[d]]$v, un[[d]]); uc <- c(uc, f * lk$intensity[k] * c(outv[[d]]$c, -1)) }
    addrow(sprintf("unsold[%s]", cc), c(un[[cc]], uv, outv[[cc]]$v), c(1, uc, -outv[[cc]]$c), ">=", own[[cc]] - f * use0[[cc]] - max(0, own[[cc]] - f * use0[[cc]])) }
  top <- function(z, base) stats::setNames(vapply(caps, function(cc) { k <- new & Z$capability_id == cc & now > 1e-9; max(0, base[[match(cc, caps)]], if (any(k)) z[k] / now[k]) }, numeric(1)), caps)
  gdp_u <- -top(gdp_z, b$gdp[bk]); job_u <- -top(job_z, jb); trd_u <- -top(trd_z, tb); em_z <- m$metrics$emissions * run; em_u <- -top(ifelse(dom, em_z, 0), numeric(length(caps)))

  # --- allied supply no longer needed: US output replaces Chinese imports first, then allied ones. The constant above charges the
  # duties' price rise on all allied supply; `spared` = max(0, allied supply - (US use - US output sold)) takes back what is not
  # bought. The maximum needs one yes/no choice per stage.
  sm <- use0; for (cc in ord) { d <- which(lk$input == cc); sm[[cc]] <- max(own[[cc]], (1 + xs) * ((if (cc %in% g$cells) final[[cc]] + sum(dd[[cc]]) else 0) + sum(lk$intensity[d] * sm[lk$downstream[d]]))) }
  sp <- integer(0); spared0 <- stats::setNames(pmax(0, bp - pmax(0, use0 - own)), caps)
  for (cc in caps[rise > 0 & bp > 0]) { l <- which(lk$input == cc); v <- sp[[cc]] <- addvar(sprintf("spared[%s]", cc), "C", 0, bp[[cc]]); on <- addvar(sprintf("spared_on[%s]", cc), "I", 0, 1)
    cq <- if (cc %in% g$cells) (shr(cc, "baseline_partner") - 1) * dd[[cc]] else rep(0, length(q)); uv <- integer(0); uc <- numeric(0); M <- sm[[cc]] + 1
    for (k in l) { d <- lk$downstream[k]; uv <- c(uv, outv[[d]]$v, un[[d]]); uc <- c(uc, -lk$intensity[k] * c(outv[[d]]$c, -1)) }
    addrow(sprintf("spared[%s]", cc), c(v, on, outv[[cc]]$v, un[[cc]], q, uv), c(-1, -M, outv[[cc]]$c, -1, cq, uc), ">=", use0[[cc]] - own[[cc]] - bp[[cc]] - M)
    addrow(sprintf("spared_off[%s]", cc), c(v, on), c(-1, bp[[cc]]), ">=", 0) }

  # --- competitive output: what could stand alone without duties, and no more than new plants sell
  cs <- num(g$competitive_share[Z$id]); kv <- stats::setNames(vapply(caps, function(cc) addvar(sprintf("stands_alone[%s]", cc), "C", -1e3, 1e6), numeric(1)), caps)
  for (cc in caps) { k <- new & Z$capability_id == cc
    addrow(sprintf("stands_alone[%s]", cc), c(kv[[cc]], Z$var[k]), c(-1, (now * cs)[k]), ">=", 0)
    addrow(sprintf("stands_alone_sold[%s]", cc), c(kv[[cc]], un[[cc]], Z$var[k]), c(-1, -1, now[k]), ">=", 0) }

  # --- states: a state counts when expected investment there reaches the threshold AND a real funded plant can be matched to it.
  # Market follow-on rows and rows expected to bring less than the threshold are not plants; one plant serves one state; and
  # plants whose output nobody buys (unsold output over the output of one full plant) are taken off the count.
  inv <- num(ifelse(new, m$metrics$investment * num(iv$additionality[row_i]), 0))
  plant <- new & m$metrics$fiscal_pv > 1e-9 & !iv$instruments[row_i] %in% "follow_on_market" & inv >= g$state_min_usd_m
  st <- sort(unique(g$site_shares$state)); zs <- vapply(st, function(s) addvar(sprintf("state[%s]", s), "I", 0, 1), numeric(1))
  share_in <- function(s, cc) { h <- g$site_shares[g$site_shares$state == s, ]; num(h$share[match(cc, h$capability_id)]) }
  inv_state <- lapply(st, function(s) inv * share_in(s, Z$capability_id)); names(inv_state) <- st; mt <- list()
  for (s in st) { addrow(sprintf("state_reached[%s]", s), c(Z$var, zs[[s]]), c(inv_state[[s]], -g$state_min_usd_m), ">=", 0)
    cc <- caps[share_in(s, caps) > 0]; y <- vapply(cc, function(z) addvar(sprintf("match[%s,%s]", s, z), "C", 0, 1), numeric(1))
    addrow(sprintf("state_plant[%s]", s), c(y, zs[[s]]), c(rep(1, length(y)), -1), ">=", 0); mt[[s]] <- data.frame(cc = cc, y = unname(y)) }
  mt <- do.call(rbind, mt)
  for (cc in caps) { y <- mt$y[mt$cc == cc]; k <- plant & Z$capability_id == cc; if (length(y)) addrow(sprintf("plants_matched[%s]", cc), c(Z$var[k], y, un[[cc]]), c(rep(1, sum(k)), rep(-1, length(y)), if (any(k)) -1 / max(peak[k]) else 0), ">=", 0) }

  ex <- function(v, cc, const = 0) list(vars = v, coefs = cc, const = const)
  G <- list(security = ex(mv, 1),
    competitive = ex(unname(kv), unname(g$chain_trade[caps])),
    gdp = ex(c(Z$var, q, un), c(gdp_z, gdp_q, gdp_u), cst$gdp), jobs = ex(c(Z$var, q, un), c(job_z, job_q, job_u), cst$jobs),
    trade_balance = ex(c(Z$var, q, un, sp), c(trd_z, trd_q, trd_u, rise[names(sp)]), cst$trade_balance),
    affordability = ex(q, cr$saving_pv, -(g$regime$buyer_cost_pv + g$regime$deadweight_pv)),
    climate = ex(c(Z$var, q, un), c(em_z, cr$climate_mt, em_u), -g$regime$climate_mt),
    states = ex(unname(zs), rep(1, length(zs))))

  m$expr$fiscal_pv <- list(vars = c(m$expr$fiscal_pv$vars, q), coefs = c(m$expr$fiscal_pv$coefs, cr$fiscal_pv))
  mc <- m$scenario$mcpf %||% 0
  m$expr$net_value <- list(vars = c(m$expr$net_value$vars, q), coefs = c(m$expr$net_value$coefs, -cr$deadweight_pv - mc * cr$fiscal_pv))
  m$var <- rbind(m$var, do.call(rbind, vars)); m$row <- rbind(m$row, do.call(rbind, rows))
  m$A <- list(i = c(m$A$i, A$i), j = c(m$A$j, A$j), v = c(m$A$v, A$v), nrow = nr, ncol = nv)
  m$obj <- numeric(nv); m$maximize <- FALSE
  # imports the portfolio replaces (US and allied output for US buyers) and that credits add, per capability, for duty revenue
  rp <- !committed & Z$delivery != "stockpile"
  replaced <- lapply(stats::setNames(caps, caps), function(cc) list(v = c(Z$var[rp & Z$capability_id == cc], if (cc %in% names(un)) un[[cc]]), c = c(now[rp & Z$capability_id == cc], -1)))
  us_made <- lapply(replaced, function(e) list(v = numeric(0), c = numeric(0))); for (cc in g$cells) us_made[[cc]] <- list(v = c(Z$var[new & Z$capability_id == cc], un[[cc]]), c = c(now[new & Z$capability_id == cc], -1))
  m$goals <- G; m$goal_info <- list(us_made = us_made, replaces_us = dom[rp], credits = cr, credit_vars = q, inv_state = inv_state, state_vars = zs, unsold = un, stands_alone = kv, replaced = replaced, spared = sp, spared0 = spared0, rise = rise,
    duty = g$duty, replaces = Z$var[rp], replaces_cap = Z$capability_id[rp], replaces_cy = m$CY[rp, , drop = FALSE], credit_gwh = g$credits$gwh, import_share = vapply(g$cells, function(cc) 1 - shr(cc, "baseline_domestic") - shr(cc, "baseline_partner"), numeric(1)))
  m
}

# Steps from the final product (cells 0, cathode 1, ...), so that buyers are handled before their suppliers.
pg_depth <- function(cc, links) { d <- links$downstream[links$input == cc]; if (!length(d)) 0 else 1 + max(vapply(d, pg_depth, numeric(1), links = links)) }

# Add one row "goal >= value" (or "<=" for spending) to a model with goals. what: a goal name, "fiscal_pv" or "net_value".
pg_limit <- function(m, what, value, dir = ">=") {
  e <- m$goals[[what]] %||% m$expr[[what]]; if (is.null(e)) stop("unknown goal: ", what)
  k <- e$coefs != 0; r <- m$A$nrow + 1
  m$A <- list(i = c(m$A$i, rep(r, sum(k))), j = c(m$A$j, e$vars[k]), v = c(m$A$v, e$coefs[k]), nrow = r, ncol = m$A$ncol)
  m$row <- rbind(m$row, data.frame(name = paste0("limit_", what), group = "limit", dir = dir, rhs = value - (e$const %||% 0), requirement = FALSE, scale = 1)); m
}
pg_value <- function(m, x, what) { e <- m$goals[[what]] %||% m$expr[[what]]; sum(e$coefs * x[e$vars]) + (e$const %||% 0) }
pg_objective <- function(m, terms, maximize) { m$obj <- numeric(m$A$ncol); m$maximize <- maximize
  for (n in names(terms)) { e <- m$goals[[n]] %||% m$expr[[n]]; for (k in seq_along(e$vars)) m$obj[e$vars[k]] <- m$obj[e$vars[k]] + terms[[n]] * e$coefs[k] }
  m }

# Add the balance question to a model with goals: a last variable `progress`, the share of the way from start to best that every goal
# reaches together. balance: data.frame(goal, start, best).
pg_balance_model <- function(m, balance) {
  b <- balance[abs(balance$best - balance$start) > 1e-9, ]
  m$var <- rbind(m$var, data.frame(name = "progress", type = "C", lb = -100, ub = 1)); tv <- nrow(m$var); m$A$ncol <- tv; m$obj <- numeric(tv)
  for (i in seq_len(nrow(b))) { e <- m$goals[[b$goal[i]]]; w <- b$best[i] - b$start[i]; k <- e$coefs != 0; r <- m$A$nrow + 1   # (value - start)/w - t >= 0
    m$A <- list(i = c(m$A$i, rep(r, sum(k) + 1)), j = c(m$A$j, e$vars[k], tv), v = c(m$A$v, e$coefs[k] / w, -1), nrow = r, ncol = tv)
    m$row <- rbind(m$row, data.frame(name = paste0("progress_", b$goal[i]), group = "limit", dir = ">=", rhs = (b$start[i] - (e$const %||% 0)) / w, requirement = FALSE, scale = 1)) }
  m
}

# Solve for one goal or for a set of targets.
#   maximize  a goal name: the most of that goal, then the cheapest portfolio (federal cost) that still delivers it
#   targets   named list goal = minimum value; with `minimize` ("fiscal_pv" or "net_value" for national cost) picks the cheapest
#   balance   data.frame(goal, start, best): the largest share t of the way from start to best that every goal reaches together,
#             then the most total progress at that t, then the cheapest portfolio (federal cost) that delivers both.
#             t can be negative when some goal must lose ground.
# at_least: a value the answer must reach (progress, for balance). A tariff package that cannot reach it comes back infeasible, usually fast.
# quick: stop after the first question (how much?) without looking for the cheapest way; `targets` also work as minimums with maximize.
# tol: share of the best value given up so that the cost-cutting solve has room to work.
# Returns gap (the widest of the solves, as reported by HiGHS; NA when one found no portfolio in time) and bound: no portfolio can do better than this on the first question.
pg_solve <- function(m, maximize = NULL, targets = list(), minimize = "fiscal_pv", balance = NULL, time_limit_s = 300, tol = 1e-3, quick = FALSE, at_least = NULL) {
  for (n in names(targets)) m <- pg_limit(m, n, targets[[n]])
  if (!is.null(at_least) && !is.null(maximize)) m <- pg_limit(m, maximize, at_least)
  info <- function(s, k) { v <- s$raw$info[[k]]; if (is.null(v) || !is.finite(v)) NA_real_ else v }
  late <- function(s) isTRUE(attr(s$status, "time_limited")) || s$status != "optimal"
  fin <- function(ss, s, extra = NULL) c(list(status = as.character(s$status), time_limited = any(vapply(ss, late, logical(1))) && s$status != "infeasible", x = s$x, model = m,
    gap = { v <- vapply(ss, info, numeric(1), k = "mip_gap"); if (anyNA(v)) NA_real_ else max(v) },
    cheapest = length(ss) > 1 && ss[[length(ss)]]$status == "optimal"), extra)   # did the last, cost-cutting solve return a portfolio?
  run <- function(mm, lb = mm$var$lb) pm_solve_model(mm, lb = lb, time_limit_s = time_limit_s)
  if (!is.null(balance)) {
    b <- balance[abs(balance$best - balance$start) > 1e-9, ]; m <- pg_balance_model(m, b); tv <- nrow(m$var); if (!is.null(at_least)) m$var$lb[tv] <- at_least
    m1 <- m; m1$obj[tv] <- 1; m1$maximize <- TRUE; s1 <- run(m1)
    if (s1$status != "optimal" || quick) return(fin(list(s1), s1, list(progress = s1$x[tv], bound = info(s1, "mip_dual_bound"))))
    t0 <- s1$x[tv]; terms <- stats::setNames(as.list(1 / (b$best - b$start)), b$goal); m2 <- pg_objective(m, terms, TRUE); lb <- m$var$lb; lb[tv] <- t0 - tol; s2 <- run(m2, lb)
    best <- if (s2$status == "optimal") s2 else s1
    m3 <- m; tot <- m2$obj; k <- tot != 0; r <- m$A$nrow + 1                                # keep the total progress, spend as little as possible
    m3$A <- list(i = c(m$A$i, rep(r, sum(k))), j = c(m$A$j, which(k)), v = c(m$A$v, tot[k]), nrow = r, ncol = tv)
    m3$row <- rbind(m$row, data.frame(name = "total_progress", group = "limit", dir = ">=", rhs = sum(tot * best$x) - 1e-3, requirement = FALSE, scale = 1))
    s3 <- run(pg_objective(m3, list(fiscal_pv = 1), FALSE), lb); s <- if (s3$status == "optimal") s3 else best
    return(fin(list(s1, s2, s3), s, list(progress = t0, bound = info(s1, "mip_dual_bound"))))
  }
  if (is.null(maximize)) { nv <- minimize == "net_value"; s0 <- run(if (nv) pg_objective(m, list(net_value = 1), TRUE) else pg_objective(m, list(fiscal_pv = 1), FALSE))
    return(fin(list(s0), s0, list(bound = info(s0, "mip_dual_bound") + (m$expr[[minimize]]$const %||% 0)))) }
  s1 <- run(pg_objective(m, stats::setNames(list(1), maximize), TRUE))
  if (s1$status != "optimal" || quick) return(fin(list(s1), s1, list(bound = info(s1, "mip_dual_bound") + (m$goals[[maximize]]$const %||% 0))))
  v <- pg_value(m, s1$x, maximize); m2 <- pg_limit(m, maximize, v - tol * max(1, abs(v)) * (if (maximize == "states") 0 else 1))
  s2 <- run(pg_objective(m2, list(fiscal_pv = 1), FALSE)); s <- if (s2$status == "optimal") s2 else s1
  fin(list(s1, s2), s, list(bound = info(s1, "mip_dual_bound") + (m$goals[[maximize]]$const %||% 0)))
}

# Every goal at a solved portfolio. Security, states, unsold output and stand-alone output are re-solved with the portfolio held
# fixed, because the optimiser leaves them loose when nothing asks for them.
pg_report <- function(m, x) {
  pin <- unique(c(m$Z$var, m$W$var, m$Cv, m$goal_info$credit_vars)); lb <- m$var$lb; ub <- m$var$ub; lb[pin] <- x[pin]; ub[pin] <- x[pin]
  # loosen rows made only of fixed variables by the solver's own tolerance (as pm_flow_max does)
  free <- unique(m$A$i[!(m$A$j %in% pin) & m$A$v != 0]); t <- ifelse(seq_len(nrow(m$row)) %in% free, 1e-9, 1e-5 * pmax(1, abs(m$row$rhs)))
  mm <- m; lim <- m$row$group == "limit"; mm$row$rhs <- ifelse(m$row$dir == "<=", m$row$rhs + t, ifelse(m$row$dir == ">=", m$row$rhs - t, m$row$rhs))
  mm$row$rhs[lim] <- ifelse(m$row$dir[lim] == ">=", -1e9, 1e9)
  mm <- pg_objective(mm, list(security = 1000, states = 1), TRUE); mm$obj[m$goal_info$unsold] <- -10; mm$obj[m$goal_info$spared] <- 1; mm$obj[m$goal_info$stands_alone] <- 1; s <- pm_solve_model(mm, lb = lb, ub = ub)
  xr <- if (s$status == "optimal") s$x else NULL
  v <- vapply(pg_goal_names, function(n) if (is.null(xr) && n != "affordability") NA_real_ else pg_value(m, if (is.null(xr)) x else xr, n), numeric(1))
  gi <- m$goal_info; on <- if (length(gi$credit_vars)) gi$credits[x[gi$credit_vars] > 0.5, , drop = FALSE] else gi$credits
  is <- vapply(gi$inv_state, function(v) sum(v * x[m$Z$var]), numeric(1)); lev <- function(s) if (any(on$segment == s)) on$credit_usd_kwh[on$segment == s] else 0
  us <- if (is.null(xr)) rep(NA_real_, length(gi$unsold)) else xr[gi$unsold]; names(us) <- names(gi$unsold); rv <- pg_duty_change(m, if (is.null(xr)) x else xr, on)
  out <- data.frame(as.list(v), unsold_cells_gwh = sum(us[grepl("CELLS", names(us))]), unsold_materials_kt = sum(us[!grepl("CELLS", names(us))]), rent_saved_2035 = if (is.null(xr)) NA_real_ else sum((xr[gi$spared] - gi$spared0[names(gi$spared)]) * gi$rise[names(gi$spared)]), duty_lost_2035 = rv$lost, duty_credit_pv = rv$extra_pv, fiscal_pv = pg_value(m, x, "fiscal_pv"), net_value_pv = pg_value(m, x, "net_value"), credit_ev_usd_kwh = lev("ev"), credit_storage_usd_kwh = lev("storage"),
             credit_fiscal_pv = sum(on$fiscal_pv), top_state = if (sum(is) > 0) names(is)[which.max(is)] else NA_character_, top_state_share = if (sum(is) > 0) max(is) / sum(is) else NA_real_)
  attr(out, "x") <- if (is.null(xr)) x else xr; out   # the portfolio with unsold output at its true level
}

# Duty revenue the portfolio changes: `lost`, $m a year in the test year, on imports it replaces, capped by stage at what the stage
# raises. New US cells need cathode and graphite that used to arrive, untaxed on their own, inside imported cells: whatever the portfolio
# does not also supply is imported and pays duty, so a material can gain revenue (`lost` below zero). `extra_pv`, on imports the credits add.
pg_duty_change <- function(m, x, on) {
  gi <- m$goal_info; du <- gi$duty; if (is.null(du)) return(list(lost = 0, extra_pv = 0))
  v <- vapply(gi$replaced, function(e) max(0, sum(e$c * x[e$v])), numeric(1)); lk <- m$data$chain_links; cells <- names(gi$import_share)
  us <- vapply(gi$us_made, function(e) max(0, sum(e$c * x[e$v])), numeric(1))
  for (cc in setdiff(names(du$unit), cells)) { l <- lk[lk$input == cc & lk$downstream %in% cells, ]; v[[cc]] <- v[[cc]] - sum(l$intensity * us[l$downstream]) }
  add <- if (nrow(on)) c(US_CELLS_NMC = sum(on$nmc_2035), US_CELLS_LFP = sum(on$lfp_2035)) else c(US_CELLS_NMC = 0, US_CELLS_LFP = 0)
  addp <- if (nrow(on)) c(US_CELLS_NMC = sum(on$nmc_pv), US_CELLS_LFP = sum(on$lfp_pv)) else add
  nz <- names(du$unit); ex <- function(a, cc) if (cc %in% cells) a[[cc]] * gi$import_share[[cc]] * du$unit[[cc]] else 0
  list(lost = sum(vapply(nz, function(cc) min(du$unit[[cc]] * v[[cc]], du$raised[[cc]] + ex(add, cc)), numeric(1))), extra_pv = sum(vapply(nz, function(cc) ex(addp, cc), numeric(1))))
}

# Duty revenue in every year of the horizon at a solved portfolio, $m: what the package raises, less duty on imports the portfolio
# replaces (capped by stage and year at what the stage raises), plus duty on imports the credits add and on materials new US cells
# import. Cells without a buyer in the test year are taken to need no materials in any year.
pg_duty_by_year <- function(m, x) {
  gi <- m$goal_info; du <- gi$duty; ny <- length(m$years); if (is.null(du)) return(numeric(ny)); lk <- m$data$chain_links; cells <- names(gi$import_share)
  vol <- lapply(stats::setNames(nm = names(du$unit)), function(cc) { k <- gi$replaces_cap == cc; if (any(k)) colSums(gi$replaces_cy[k, , drop = FALSE] * x[gi$replaces[k]]) else numeric(ny) })
  made <- lapply(stats::setNames(nm = cells), function(cc) { k <- gi$replaces_cap == cc & gi$replaces_us; (if (any(k)) colSums(gi$replaces_cy[k, , drop = FALSE] * x[gi$replaces[k]]) else numeric(ny)) - x[gi$unsold[[cc]]] })
  inside <- function(cc) { l <- lk[lk$input == cc & lk$downstream %in% cells, ]; Reduce(`+`, lapply(seq_len(nrow(l)), function(i) l$intensity[i] * made[[l$downstream[i]]]), numeric(ny)) }
  Reduce(`+`, lapply(names(du$unit), function(cc) { v <- if (cc %in% cells) vol[[cc]] else vol[[cc]] - inside(cc)
    add <- if (cc %in% cells && length(gi$credit_vars)) du$unit[[cc]] * gi$import_share[[cc]] * colSums(gi$credit_gwh[[cc]] * x[gi$credit_vars]) else 0
    top <- du$by_year[cc, ] + add; top - pmin(du$unit[[cc]] * v, top) }), numeric(ny))
}

# Net budget: each year, new spending less battery duty revenue may not exceed the budget. Turns the rows budget[year] of a model with
# goals from "spending <= budget" into "spending - (duty revenue - offset) <= budget". offset: by year; zero for spending net of all
# battery duties, or today's duty revenue for the change in the federal balance. 45X claimed by plants the market builds behind the
# duties (duty$market_credit) counts as spending. Revenue falls as the portfolio replaces imports,
# down to nothing: `lost` >= min(duty on what is replaced, what the stage raises), which needs a yes/no choice per stage. Years
# up to 2030 share one, and so do years from 2038, when every plant is running; that can only overstate the revenue lost.
pg_net_budget <- function(m, offset = 0) {
  gi <- m$goal_info; du <- gi$duty; ny <- length(m$years); offset <- rep_len(offset, ny); q <- gi$credit_vars; lk <- m$data$chain_links; cells <- names(gi$import_share)
  nv <- nrow(m$var); nr <- m$A$nrow; V <- list(); R <- list(); A <- list(i = integer(0), j = integer(0), v = numeric(0))
  put <- function(r, j, v) { k <- v != 0; A$i <<- c(A$i, rep(r, sum(k))); A$j <<- c(A$j, j[k]); A$v <<- c(A$v, v[k]) }
  var <- function(name, type, ub, lb = 0) { nv <<- nv + 1; V[[length(V) + 1]] <<- data.frame(name = name, type = type, lb = lb, ub = ub); nv }
  row <- function(name, j, v, rhs) { nr <<- nr + 1; R[[length(R) + 1]] <<- data.frame(name = name, group = "duty", dir = ">=", rhs = rhs, requirement = FALSE, scale = 1); put(nr, j, v) }
  b <- match(sprintf("budget[%d]", m$years), m$row$name); m$row$rhs[b] <- m$row$rhs[b] - offset - (du$market_credit %||% 0)
  span <- pmin(pmax(m$years, 2030), 2038)
  for (cc in names(du$unit)[du$unit > 0]) { gone <- list(); for (yy in seq_len(ny)) {
    cap <- du$by_year[[cc, yy]]; add <- if (cc %in% cells && length(q)) du$unit[[cc]] * gi$import_share[[cc]] * gi$credit_gwh[[cc]][, yy] else rep(0, length(q))
    m$row$rhs[b[yy]] <- m$row$rhs[b[yy]] + cap; if (length(q)) put(b[yy], q, -add)
    k <- which(gi$replaces_cap == cc & gi$replaces_cy[, yy] != 0); j <- gi$replaces[k]; v <- gi$replaces_cy[k, yy]
    if (!cc %in% cells) for (l in which(lk$input == cc & lk$downstream %in% cells)) { kk <- which(gi$replaces_cap == lk$downstream[l] & gi$replaces_us & gi$replaces_cy[, yy] != 0)
      if (length(kk)) { j <- c(j, gi$replaces[kk], gi$unsold[[lk$downstream[l]]]); v <- c(v, -lk$intensity[l] * gi$replaces_cy[kk, yy], lk$intensity[l]) } }   # materials US-made cells import
    if (!length(j)) next; uj <- j %in% gi$unsold; most <- du$unit[[cc]] * sum((pmax(0, v) * m$var$ub[j])[!uj]); N <- du$unit[[cc]] * sum((pmax(0, -v) * m$var$ub[j])[!uj])   # most it can lose, most it can gain
    most <- most + du$unit[[cc]] * sum((v * vapply(j, function(z) if (z %in% gi$unsold) { cu <- names(gi$unsold)[match(z, gi$unsold)]; ku <- gi$replaces_cap == cu & gi$replaces_us; sum((apply(gi$replaces_cy[ku, , drop = FALSE], 1, max) * m$var$ub[gi$replaces[ku]])) } else 0, numeric(1)))[uj])
    E <- if (length(q)) sum(add) else 0; L <- var(sprintf("duty_lost[%s,%d]", cc, m$years[yy]), "C", cap + E, -N); put(b[yy], L, 1)
    if (most <= cap) { row(sprintf("duty_lost[%s,%d]", cc, m$years[yy]), c(L, j), c(1, -du$unit[[cc]] * v), 0); next }
    s <- as.character(span[yy]); if (is.null(gone[[s]])) gone[[s]] <- var(sprintf("duty_gone[%s,%s]", cc, s), "I", 1); D <- gone[[s]]
    row(sprintf("duty_lost[%s,%d]", cc, m$years[yy]), c(L, j, D), c(1, -du$unit[[cc]] * v, most), 0)                  # below the cap: duty x volume
    row(sprintf("duty_gone[%s,%d]", cc, m$years[yy]), c(L, D, q), c(1, -(cap + E + N), -add), -E - N)                        # at the cap: all of it
  } }
  m$A <- list(i = c(m$A$i, A$i), j = c(m$A$j, A$j), v = c(m$A$v, A$v), nrow = nr, ncol = nv)
  if (length(V)) { m$var <- rbind(m$var, do.call(rbind, V)); m$row <- rbind(m$row, do.call(rbind, R)) }
  m$obj <- numeric(nv); m
}

# The portfolio itself: one row per intervention chosen (committed plants left out).
pg_portfolio <- function(m, x) {
  Z <- m$Z; iv <- m$data$interventions; k <- x[Z$var] > 1e-6 & !iv$instruments[match(Z$id, iv$intervention_id)] %in% "existing_policy"
  if (!any(k)) return(NULL)
  a <- stats::aggregate(list(units = x[Z$var][k], fiscal_pv = m$metrics$fiscal_pv[k] * x[Z$var][k]), list(intervention_id = Z$id[k]), sum)
  i <- match(a$intervention_id, iv$intervention_id); cbind(a, capability_id = iv$capability_id[i], delivery = iv$delivery[i], instruments = iv$instruments[i])
}

# National cost, $m PV, as in pm_trade_national_cost(), with the duty revenue and foreign rent left after the portfolio: real cost of the portfolio, credits and duties; transfers left out.
pg_national_cost <- function(net_value_pv, regime, mcpf = 0.2, revenue_pv = regime$revenue_pv, foreign_rent_pv = regime$foreign_rent_pv) pm_trade_national_cost(net_value_pv, revenue_pv, regime$deadweight_pv, foreign_rent_pv, mcpf)
