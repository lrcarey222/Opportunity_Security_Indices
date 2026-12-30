root <- test_path("..", "..")
for (p in c("portfolio", "economy", "goals", "political")) for (f in sort(list.files(file.path(root, "R", p), "\\.R$", full.names = TRUE))) source(f)

bc_goals <- yaml::read_yaml(file.path(root, "config", "portfolio", "pilot_us", "battery_chain.yml"))
seg_goals <- function() stats::setNames(lapply(c("2030", "2035"), function(yr) lapply(c(ev = "ev", storage = "storage"), function(s) { v <- bc_goals$segments[[s]]$lfp_share[[yr]]
  list(gwh = bc_goals$segments[[s]]$gwh[[yr]]$central, lfp_share = if (is.list(v)) v$default else v) })), c("2030", "2035"))
credits_goals <- function(regime, levels, window = c(2030, 2040)) pg_credit_options(bc_goals$trade, regime, seg_goals(), bc_goals$intensity, levels, window, 2027:2052)

# the committed no-tariff battery dataset, with the least that the goal layer needs
goal_setup <- function(credits = NULL) {
  cfg <- file.path(root, "config", "portfolio"); ds <- "pilot_battery_chain_trade-none"; fs <- list.files(file.path(cfg, ds), "\\.csv$", full.names = TRUE)
  d <- stats::setNames(lapply(fs, utils::read.csv, colClasses = "character", na.strings = "", check.names = FALSE), sub("\\.csv$", "", basename(fs)))
  data <- pm_coerce(d[intersect(names(d), names(pm_schema()))]); sc <- pm_compose_scenario(yaml::read_yaml(file.path(cfg, paste0("scenarios_", ds, ".yml"))), "B0_2035")
  sc$objective <- list(type = "min_fiscal", weights = list(), epsilon = list()); caps <- data$capabilities$capability_id; iv <- data$interventions; one <- stats::setNames(rep(1, length(caps)), caps)
  g <- list(credits = credits, output = data.frame(intervention_id = iv$intervention_id, gdp = 2, supplier_jobs = 3), jobs_per_unit = one, other_imports = stats::setNames(rep(0.1, nrow(iv)), iv$intervention_id),
            base_values = data.frame(capability_id = caps, gdp = 2, supplier_jobs = 3, other_imports = 0.1), chain_trade = one, competitive_share = stats::setNames(iv$competitive_share, iv$intervention_id), price_rise = 0 * one, cell_price = list(US_CELLS_NMC = 70, US_CELLS_LFP = 50),
            premium = stats::setNames(pm_num0(iv$procurement_incremental_annual), iv$intervention_id), site_shares = data.frame(capability_id = rep(caps, each = 2), state = c("AA", "BB"), share = c(0.75, 0.25)), state_min_usd_m = 100,
            regime = list(buyer_cost_pv = 0, deadweight_pv = 0, climate_mt = 0, revenue_pv = 0, foreign_rent_pv = 0), demand_mult = as.list(vapply(caps, function(z) as.numeric(sc$economic$demand_mult[[z]]), numeric(1))),
            cells = c("US_CELLS_NMC", "US_CELLS_LFP"), year = 2035, disruption = "ADV_CUTOFF")
  list(data = data, sc = sc, g = g)
}

test_that("a buyer credit undoes a duty: the same demand response, buyer gain and real loss as the tariff code", {
  tr <- bc_goals$trade; it <- bc_goals$intensity; s <- seg_goals()[["2035"]]; av <- unlist(tr$avoided_mt_per_gwh); dpa <- pm_trade_prices(tr, "current", it)
  t0 <- pm_trade_deployment(tr, dpa, dpa, s, "2035", av); ev <- t0[t0$segment == "ev", ]
  z <- credits_goals("current", list(ev = ev$price_rise_usd_kwh), c(2035, 2035)); y <- which(2027:2052 == 2035); d <- 1.03^-(2035 - 2027)
  expect_equal(z$table$gwh_2035, ev$gwh_lost); expect_equal(z$fiscal[1, y], ev$price_rise_usd_kwh * ev$gwh_untariffed)
  expect_equal(z$table$saving_pv, (ev$buyer_cost_usd_m + ev$deadweight_usd_m) * d)       # all of the buyers' loss is returned
  expect_equal(z$table$deadweight_pv, -ev$deadweight_usd_m * d); expect_equal(z$table$climate_mt, ev$deployment_emissions_mt)
  expect_equal(sum(z$fiscal != 0), 1)                                                     # one year of credit, one year of cost
})

test_that("without duties a credit costs more than buyers gain, and the gap is the real loss", {
  t <- credits_goals("none", list(ev = c(4, 8), storage = 8))$table
  expect_equal(t$fiscal_pv - t$saving_pv, t$deadweight_pv); expect_true(all(t$deadweight_pv > 0))
  expect_equal(t$gwh_2035[2], 2 * t$gwh_2035[1]); expect_equal(t$nmc_2035 + t$lfp_2035, t$gwh_2035)
})

test_that("trade value of one unit of output matches the trade balance report", {
  caps <- c("CELL", "CAM", "LI"); links <- data.frame(downstream = c("CELL", "CAM"), input = c("CAM", "LI"), intensity = c(2, 0.4)); px <- c(CELL = 7e7, CAM = 25000, LI = 15000); us1 <- c(CELL = 1, CAM = 1000, LI = 1000)
  v <- pg_chain_trade_values(caps, links, px, us1); us <- c(CELL = 10, CAM = 5, LI = 1); z <- stats::setNames(numeric(3), caps)
  net <- function(u) { b <- pmt_value(pmt_balance(u, z, c(CELL = 100), links), px, us1); sum(b$exports_usd_m) - sum(b$imports_usd_m) }
  for (cc in caps) { u <- us; u[[cc]] <- u[[cc]] + 1; expect_equal(net(u) - net(us), v[[cc]]) }
})

test_that("goals on the battery chain: cheapest, best and target solves agree with the engine", {
  skip_if_not(pm_solver_available()); skip_if_not(pm_solver_backend() == "highs")
  p <- goal_setup(credits_goals("none", list(ev = 32, storage = 32))); p$sc$fiscal$budget <- 20000; base <- pm_build_model(p$data, p$sc); m <- pg_add_goals(base, p$g)
  expect_equal(m$A$ncol, nrow(m$var)); expect_equal(m$A$nrow, nrow(m$row)); expect_lte(max(m$A$i), m$A$nrow); expect_lte(max(m$A$j), m$A$ncol)
  s0 <- pg_solve(m); expect_equal(s0$status, "optimal"); r0 <- pg_report(m, s0$x)
  expect_equal(r0$fiscal_pv, 0); expect_equal(c(r0$affordability, r0$climate, r0$states), c(0, 0, 0)); expect_null(pg_portfolio(m, s0$x))

  # the most affordable outcome is both credits; the coverage it leaves equals the engine's with demand raised by the same GWh
  a <- pg_solve(m, maximize = "affordability"); ra <- pg_report(m, a$x); cr <- p$g$credits$table
  expect_equal(ra$affordability, sum(cr$saving_pv), tolerance = 1e-6); expect_equal(c(ra$credit_ev_usd_kwh, ra$credit_storage_usd_kwh), c(32, 32)); expect_equal(ra$fiscal_pv, sum(cr$fiscal_pv), tolerance = 1e-6)
  d2 <- p$data; k <- match(c("US_CELLS_NMC", "US_CELLS_LFP"), d2$capabilities$capability_id); s2 <- p$sc
  for (i in 1:2) { cid <- d2$capabilities$capability_id[k[i]]; dem <- d2$capabilities$demand_target[k[i]] * s2$economic$demand_mult[[cid]]
    s2$economic$demand_mult[[cid]] <- s2$economic$demand_mult[[cid]] * (1 + sum(cr[[c("nmc_2035", "lfp_2035")[i]]]) / dem) }
  s2$fiscal$budget <- 0; s2$objective <- list(type = "max_resilience", capabilities = c("US_CELLS_NMC", "US_CELLS_LFP"), epsilon = list())
  expect_equal(ra$security, pm_run(d2, s2, duals = FALSE)$results$totals$coverage_min, tolerance = 1e-5)
  expect_lt(ra$security, r0$security)                                                     # more batteries sold, the same trusted supply

  # targets hold together, and no state count without the plants and money for it
  t <- pg_solve(m, targets = list(affordability = 1000, states = 1)); rt <- pg_report(m, t$x)
  expect_equal(t$status, "optimal"); expect_gte(rt$affordability, 1000 - 1e-3); expect_gte(rt$states, 1 - 1e-6); expect_gt(rt$gdp, r0$gdp); expect_gt(rt$jobs, r0$jobs)
  expect_gt(nrow(pg_portfolio(m, t$x)), 0)
})

test_that("the balanced solve moves every goal the same share of the way", {
  # two yes/no choices and one divisible one, budget 10: A gives goal u, B gives goal v, C gives both slowly
  v <- data.frame(name = c("a", "b", "c"), type = "C", lb = 0, ub = c(10, 10, 10)); e <- function(cc, k = 0) list(vars = 1:3, coefs = cc, const = k)
  m <- list(var = v, row = data.frame(name = "money", group = "budget", dir = "<=", rhs = 10, requirement = FALSE, scale = 1), A = list(i = rep(1, 3), j = 1:3, v = rep(1, 3), nrow = 1, ncol = 3), obj = numeric(3), maximize = FALSE,
            goals = list(u = e(c(1, 0, 0.4), 5), v = e(c(0, 2, 0.4))), expr = list(fiscal_pv = e(c(1, 1, 1))))
  skip_if_not(pm_solver_available())
  s <- pg_solve(m, balance = data.frame(goal = c("u", "v"), start = c(5, 0), best = c(15, 20)))
  expect_equal(s$progress, 0.5, tolerance = 1e-6); expect_equal(s$x[1:2], c(5, 5), tolerance = 1e-2)
  # a goal already at its best is left out rather than dividing by zero, in both solvers
  z <- data.frame(goal = c("u", "v"), start = c(5, 0), best = c(5, 20)); expect_equal(pg_solve(m, balance = z)$progress, 1, tolerance = 1e-6); expect_equal(pg_solve_fast(m, balance = z, quick = FALSE)$progress, 1, tolerance = 1e-2)
  b <- pg_solve(m, maximize = "u"); expect_equal(pg_value(m, b$x, "u"), 15, tolerance = 2e-3)
  expect_equal(pg_value(m, pg_solve(m, targets = list(u = 8, v = 4))$x, "fiscal_pv"), 5, tolerance = 1e-6)
})

test_that("only output running in the test year, with a buyer, counts; and every state has a plant of its own", {
  skip_if_not(pm_solver_available()); skip_if_not(pm_solver_backend() == "highs")
  p <- goal_setup(); p$sc$fiscal$budget <- 3000; m <- pg_add_goals(pm_build_model(p$data, p$sc), p$g); caps <- p$data$capabilities; lk <- p$data$chain_links
  s <- pg_solve(m, maximize = "gdp", time_limit_s = 20); r <- pg_report(m, s$x); z <- s$x[m$Z$var]; iv <- p$data$interventions
  committed <- iv$instruments[match(m$Z$id, iv$intervention_id)] %in% "existing_policy"; dom <- m$Z$delivery == "domestic"; y <- match(2035, m$years)
  us <- vapply(caps$capability_id, function(cc) { k <- caps[caps$capability_id == cc, ]
    k$baseline_domestic * (if (isTRUE(k$baseline_scales_with_demand)) p$g$demand_mult[[cc]] else 1) + sum((z * m$CY[, y])[dom & m$Z$capability_id == cc]) }, numeric(1))
  own <- us; for (cc in names(us)) own[[cc]] <- us[[cc]] - sum((z * m$CY[, y])[dom & !committed & m$Z$capability_id == cc])
  final <- c(US_CELLS_NMC = 0, US_CELLS_LFP = 0); for (cc in names(final)) final[[cc]] <- caps$demand_target[caps$capability_id == cc] * p$g$demand_mult[[cc]]
  use <- function(u, cc) (if (cc %in% names(final)) final[[cc]] else 0) + sum(vapply(which(lk$input == cc), function(l) lk$intensity[l] * u[[lk$downstream[l]]], numeric(1)))
  sold <- us; for (cc in c("US_CELLS_NMC", "US_CELLS_LFP", "US_CAM_NMC", "US_CAM_LFP", "US_GRAPHITE", "US_PCAM", "US_LI_CHEM")) sold[[cc]] <- min(us[[cc]], use(sold, cc) + max(0, own[[cc]] - use(own, cc)))
  expect_equal(r$gdp, 2 * sum(sold), tolerance = 1e-5); expect_gt(r$gdp, 2 * sum(own))    # $2m a unit in this set-up
  expect_equal(r$unsold_cells_gwh + r$unsold_materials_kt, sum(us - sold), tolerance = 1e-2)
  # states: no more than funded plants that bring at least the threshold, each in a state on the capability's list
  t <- pg_solve(m, maximize = "states", time_limit_s = 20); rt <- pg_report(m, t$x); k <- match(m$Z$id, iv$intervention_id)
  big <- dom & !committed & iv$instruments[k] != "follow_on_market" & m$metrics$investment * iv$additionality[k] >= 100
  expect_gt(rt$states, 0); expect_lte(rt$states, sum(t$x[m$Z$var][big]) + 1e-6)
})

test_that("duty revenue: lost on imports the portfolio replaces, capped at what a stage raises, and gained on imports credits add", {
  lk <- data.frame(downstream = "US_CELLS_LFP", input = "US_CAM_LFP", intensity = 2)
  m <- list(data = list(chain_links = lk), goal_info = list(import_share = c(US_CELLS_LFP = 0.5), duty = list(unit = c(US_CELLS_LFP = 10, US_CAM_LFP = 4), raised = c(US_CELLS_LFP = 60, US_CAM_LFP = 1000)),
    replaced = list(US_CELLS_LFP = list(v = 1, c = 1), US_CAM_LFP = list(v = 2, c = 1)), us_made = list(US_CELLS_LFP = list(v = 3, c = 1))))
  none <- data.frame(lfp_2035 = numeric(0)); expect_equal(pg_duty_change(m, c(5, 13, 5), none)$lost, 5 * 10 + (13 - 10) * 4)   # cathode inside replaced cells was not taxed
  expect_equal(pg_duty_change(m, c(5, 0, 5), none)$lost, 5 * 10 - 10 * 4); expect_equal(pg_duty_change(m, c(5, 13, 0), none)$lost, 5 * 10 + 13 * 4)   # US cells import their cathode; allied cells bring it with them
  expect_equal(pg_duty_change(m, c(9, 18, 9), none)$lost, 60); cr <- data.frame(nmc_2035 = 0, lfp_2035 = 4, nmc_pv = 0, lfp_pv = 30)
  expect_equal(pg_duty_change(m, c(9, 18, 9), cr), list(lost = 80, extra_pv = 30 * 0.5 * 10))
})

test_that("the price rise is paid only on allied supply still needed, and unsold or late plants earn no climate credit", {
  skip_if_not(pm_solver_available()); skip_if_not(pm_solver_backend() == "highs")
  p <- goal_setup(); p$sc$fiscal$budget <- 3000; caps <- p$data$capabilities$capability_id; m0 <- pg_add_goals(pm_build_model(p$data, p$sc), p$g)
  p$g$price_rise <- stats::setNames(rep(1, length(caps)), caps); m <- pg_add_goals(pm_build_model(p$data, p$sc), p$g); s <- pg_solve(m, maximize = "trade_balance", time_limit_s = 20); r <- pg_report(m, s$x)
  iv <- p$data$interventions; k <- match(m$Z$id, iv$intervention_id); com <- iv$instruments[k] %in% "existing_policy"; now <- m$CY[, match(2035, m$years)]; z <- s$x[m$Z$var]; dom <- m$Z$delivery == "domestic"
  cp <- p$data$capabilities; lk <- p$data$chain_links; mu <- ifelse(cp$baseline_scales_with_demand, unlist(p$g$demand_mult[caps]), 1); by <- function(w) vapply(caps, function(cc) sum((z * now)[w & m$Z$capability_id == cc]), numeric(1))
  own <- cp$baseline_domestic * mu + by(dom & com); us <- own + by(dom & !com); ally <- cp$baseline_partner * mu + by(!dom & com); names(own) <- names(us) <- names(ally) <- caps
  fin <- stats::setNames(ifelse(grepl("CELLS", caps), cp$demand_target * unlist(p$g$demand_mult[caps]), 0), caps)
  need <- function(u) { sold <- u; use <- fin; for (cc in c("US_CELLS_NMC", "US_CELLS_LFP", "US_CAM_NMC", "US_CAM_LFP", "US_GRAPHITE", "US_PCAM", "US_LI_CHEM")) { l <- which(lk$input == cc)
    use[[cc]] <- fin[[cc]] + sum(lk$intensity[l] * sold[lk$downstream[l]]); sold[[cc]] <- min(sold[[cc]], max(use[[cc]], if (identical(u, own)) sold[[cc]] else own[[cc]])) }; pmin(ally, pmax(0, use - sold)) }
  expect_equal(r$rent_saved_2035, sum(need(own)) - sum(need(us)), tolerance = 1e-3)
  late <- which(dom & !com & now < 1e-9); expect_gt(length(late), 0); e <- m$goals$climate; expect_true(all(e$coefs[match(m$Z$var[late], e$vars)] == 0))
  i <- m$goal_info$unsold; expect_true(all(e$coefs[match(i, e$vars)] <= 0) && any(e$coefs[match(i, e$vars)] < 0))
})

test_that("net budget: spending less duty revenue stays within the budget in every year, and revenue follows what is replaced", {
  skip_if_not(pm_solver_available()); skip_if_not(pm_solver_backend() == "highs")
  p <- goal_setup(credits_goals("none", list(ev = c(2, 4, 8, 16)), c(2028, 2037))); caps <- p$data$capabilities$capability_id; p$sc$fiscal$budget <- 500; yrs <- pm_years(p$sc)
  by <- rbind(US_CELLS_NMC = rep(100, length(yrs)), US_CELLS_LFP = rep(900, length(yrs))); p$g$duty <- list(unit = c(US_CELLS_NMC = 20, US_CELLS_LFP = 15), raised = by[, 1], by_year = by); p$g$price_rise <- stats::setNames(0 * seq_along(caps), caps)
  g <- pg_add_goals(pm_build_model(p$data, p$sc), p$g); A <- function(m) Matrix::sparseMatrix(i = m$A$i, j = m$A$j, x = m$A$v, dims = c(m$A$nrow, m$A$ncol)); b <- match(sprintf("budget[%d]", yrs), g$row$name)
  spend <- function(x) as.numeric(A(g) %*% x[seq_len(g$A$ncol)])[b]; best <- function(m, w) pg_solve(m, maximize = w, time_limit_s = 15, quick = TRUE)
  s0 <- best(g, "affordability"); n <- pg_net_budget(g); s1 <- best(n, "affordability"); s2 <- best(pg_net_budget(g, 1000), "affordability")
  expect_gt(pg_value(n, s1$x, "affordability"), pg_value(g, s0$x, "affordability"))                      # duty revenue pays for a bigger credit
  expect_equal(pg_value(g, s2$x, "affordability"), pg_value(g, s0$x, "affordability"), tolerance = 0.5)  # revenue already counted elsewhere buys nothing (new imports aside)
  s3 <- best(n, "gdp"); for (x in list(s1$x, s3$x)) expect_lte(max(spend(x) - pg_duty_by_year(n, x)), 500 + 1e-2)
  # by hand for one year: revenue = raised - min(raised, duty x cells replaced), no credits
  z <- s3$x; z[g$goal_info$credit_vars] <- 0; y <- match(2035, yrs); iv <- p$data$interventions; k <- !iv$instruments[match(g$Z$id, iv$intervention_id)] %in% "existing_policy" & g$Z$delivery != "stockpile"
  v <- vapply(rownames(by), function(cc) sum((z[g$Z$var] * g$CY[, y])[k & g$Z$capability_id == cc]), numeric(1)); expect_equal(pg_duty_by_year(n, z)[y], sum(by[, y] - pmin(by[, y], p$g$duty$unit * v)))
})

test_that("duty room: input duties above product duties squeeze US makers, and only the materials-only package does so", {
  tr <- bc_goals$trade; it <- bc_goals$intensity; r <- vapply(unlist(tr$choice$regimes), function(x) min(pg_duty_room(tr, x, it)), numeric(1))
  expect_equal(names(which(r < -0.01)), unlist(tr$choice$regimes)[unlist(tr$choice$regimes) == "materials_only"], ignore_attr = TRUE); expect_equal(r[[which(unlist(tr$choice$regimes) == "none")]], 0)
  tr$regimes$x <- list(cam_lfp = 0.4); p <- pg_duty_room(tr, "x", it); up <- (1 - 0) * it$cam_lfp_t_per_gwh * tr$border_pass_through * tr$price_setting_share$cam_lfp * 0.4 * tr$china_price$cam_lfp / 1e6
  expect_equal(p[["cells_lfp"]], -tr$price_setting_share$cells_lfp * up / tr$china_price$cells_lfp)   # US makers recover only the part of the price they set themselves
})

test_that("a package's duty revenue leaves out nickel cells the market builds, and their 45X is a federal cost", {
  cfg <- file.path(root, "config", "portfolio"); eco <- file.path(cfg, "pilot_us", "economy"); ry <- function(f) yaml::read_yaml(file.path(cfg, f))
  rd <- function(ds) { fs <- list.files(file.path(cfg, ds), "\\.csv$", full.names = TRUE); d <- stats::setNames(lapply(fs, utils::read.csv, colClasses = "character", na.strings = "", check.names = FALSE), sub("\\.csv$", "", basename(fs))); pm_coerce(d[intersect(names(d), names(pm_schema()))]) }
  rec <- utils::read.csv(file.path(eco, "stage_recipes.csv"), colClasses = c(bea_code = "character")); rec$tracked <- rec$tracked %in% c("TRUE", TRUE)
  sites <- utils::read.csv(file.path(cfg, "pilot_us", "political", "plant_sites.csv"), stringsAsFactors = FALSE, colClasses = c(district = "character")); sites$district[!nzchar(sites$district)] <- NA
  inp <- pg_inputs(bc_goals, ry("pilot_us/graphite_plants.yml"), ry("pilot_us/goals.yml"), utils::read.csv(file.path(eco, "io_multipliers.csv"), colClasses = c(bea_code = "character")), rec, sites, rd("pilot_battery_chain_trade-none")$interventions)
  d <- rd("pilot_battery_chain_trade-current"); y <- ry("scenarios_pilot_battery_chain_trade-current.yml"); p <- pg_package(d, y, "current", inp); du <- p$g$duty; yr <- pm_years(p$sc)
  iv <- d$interventions; k <- grepl("^MARKET_", iv$intervention_id) & iv$capability_id == "US_CELLS_NMC"; gwh <- sum(iv$gross_capacity[k] * iv$additionality[k]); op <- function(z) pm_outcome_param(d, z); expect_gt(gwh, 1)
  expect_equal(du$raised[["US_CELLS_NMC"]], op("trade_revenue_2035_cells_nmc")); expect_equal(du$by_year[, yr == 2035], du$raised)   # the dataset leaves those plants out itself: taking them out again would count them twice
  r <- du$by_year["US_CELLS_NMC", ] / colSums(du$by_year); expect_gt(r[yr == 2030], r[yr == 2035])   # they open from 2031, so 2030 still taxes the cells they replace
  disc <- 1.03^-(yr - 2027); expect_equal(sum(du$market_credit * disc), op("credit_change_pv_usd_m")); expect_equal(du$market_credit[yr == 2031] / du$market_credit[yr == 2032], 2); expect_equal(sum(colSums(du$by_year) * disc), p$g$regime$revenue_pv)
  expect_equal(p$g$regime$revenue_pv, op("trade_revenue_pv_usd_m"), tolerance = 1e-6)
})

test_that("a floor turns a goal that cannot be reached into an infeasible solve, and leaves a reachable one alone", {
  skip_if_not(pm_solver_available())
  m <- list(var = data.frame(name = c("a", "b"), type = "C", lb = 0, ub = c(10, 10)), row = data.frame(name = "money", group = "budget", dir = "<=", rhs = 10, requirement = FALSE, scale = 1), A = list(i = c(1, 1), j = 1:2, v = c(1, 1), nrow = 1, ncol = 2), obj = numeric(2), maximize = FALSE,
            goals = list(u = list(vars = 1:2, coefs = c(1, 0), const = 5), v = list(vars = 1:2, coefs = c(0, 2), const = 0)), expr = list(fiscal_pv = list(vars = 1:2, coefs = c(1, 1), const = 0)))
  expect_equal(pg_solve(m, maximize = "u", quick = TRUE, at_least = 14)$x[1], 10); expect_equal(pg_solve(m, maximize = "u", quick = TRUE, at_least = 15.5)$status, "infeasible")
  b <- data.frame(goal = c("u", "v"), start = c(5, 0), best = c(15, 20)); expect_equal(pg_solve(m, balance = b, quick = TRUE, at_least = 0.4)$progress, 0.5, tolerance = 1e-6); expect_equal(pg_solve(m, balance = b, quick = TRUE, at_least = 0.6)$status, "infeasible")
})

test_that("net budget: Chinese cathode bought by new US cells pays duty, and the budget rows agree with the report", {
  skip_if_not(pm_solver_available()); skip_if_not(pm_solver_backend() == "highs")
  p <- goal_setup(); caps <- p$data$capabilities$capability_id; p$sc$fiscal$budget <- 800; yrs <- pm_years(p$sc); lk <- p$data$chain_links
  by <- rbind(US_CELLS_LFP = rep(900, length(yrs)), US_CAM_LFP = rep(100, length(yrs))); p$g$duty <- list(unit = c(US_CELLS_LFP = 15, US_CAM_LFP = 4), raised = by[, 1], by_year = by)
  g <- pg_add_goals(pm_build_model(p$data, p$sc), p$g); n <- pg_net_budget(g); s <- pg_solve(n, maximize = "jobs", time_limit_s = 15, quick = TRUE); x <- s$x; Z <- g$Z; iv <- p$data$interventions; y <- match(2035, yrs)
  com <- iv$instruments[match(Z$id, iv$intervention_id)] %in% "existing_policy"; q <- function(cc, w) sum((x[Z$var] * g$CY[, y])[w & !com & Z$delivery != "stockpile" & Z$capability_id == cc]); it <- lk$intensity[lk$input == "US_CAM_LFP" & lk$downstream == "US_CELLS_LFP"]
  us <- q("US_CELLS_LFP", Z$delivery == "domestic") - x[g$goal_info$unsold[["US_CELLS_LFP"]]]; want <- 1000 - min(900, 15 * q("US_CELLS_LFP", TRUE)) - min(100, 4 * (q("US_CAM_LFP", TRUE) - it * us))
  expect_equal(pg_duty_by_year(n, x)[y], want, tolerance = 1e-5)
  A <- Matrix::sparseMatrix(i = g$A$i, j = g$A$j, x = g$A$v, dims = c(g$A$nrow, g$A$ncol)); b <- match(sprintf("budget[%d]", yrs), g$row$name)
  expect_lte(max(as.numeric(A %*% x[seq_len(g$A$ncol)])[b] - pg_duty_by_year(n, x)), 800 + 1e-2)
  # money for cells alone: forcing cells and no cathode raises cathode duty above what the package raised
  z <- numeric(length(x)); k <- which(Z$delivery == "domestic" & !com & Z$capability_id == "US_CELLS_LFP" & g$CY[, y] > 0)[1]; z[Z$var[k]] <- 1; v <- g$CY[k, y]; expect_equal(pg_duty_by_year(n, z)[y], 1000 - 15 * v + 4 * it * v)
})

test_that("the fast solver returns real portfolios close to the full solver, under its ceiling, and starts from another portfolio", {
  skip_if_not(pm_solver_available()); skip_if_not(pm_solver_backend() == "highs")
  p <- goal_setup(credits_goals("none", list(ev = c(4, 8)), c(2028, 2037))); p$sc$fiscal$budget <- 600; m <- pg_add_goals(pm_build_model(p$data, p$sc), p$g); A <- Matrix::sparseMatrix(i = m$A$i, j = m$A$j, x = m$A$v, dims = c(m$A$nrow, m$A$ncol))
  ok <- function(x) { v <- as.numeric(A %*% x[seq_len(m$A$ncol)]); d <- m$row$dir; r <- m$row$rhs; t <- 1e-4 * pmax(1, abs(r)); all(ifelse(d == "<=", v <= r + t, ifelse(d == ">=", v >= r - t, abs(v - r) <= t))) }
  f <- pg_solve_fast(m, maximize = "affordability", limit = 4, cycles = 1); s <- pg_solve(m, maximize = "affordability", time_limit_s = 15, quick = TRUE); v <- pg_value(m, f$x, "affordability")
  expect_true(ok(f$x)); expect_equal(v, pg_value(m, s$x, "affordability"), tolerance = 2e-3); expect_gte(f$bound, v - 1e-3 * abs(v)); i <- m$var$type == "I"; expect_equal(f$x[seq_along(i)][i], round(f$x[seq_along(i)][i]))
  expect_equal(pg_solve_fast(m, maximize = "affordability", need = 1.1 * f$bound)$status, "infeasible")     # ruled out by the ceiling
  g <- pg_solve_fast(m, maximize = "gdp", limit = 3, cycles = 1); h <- pg_solve_fast(m, maximize = "gdp", start = pg_units(m, g$x), limit = 3, cycles = 1); k <- pg_solve_fast(m, maximize = "gdp", starts = list(pg_units(m, g$x) * 0, pg_units(m, g$x)), limit = 3, cycles = 1); expect_true(ok(k$x)); expect_gte(pg_value(m, k$x, "gdp"), pg_value(m, g$x, "gdp") * (1 - 2e-3)); expect_true(ok(g$x)); expect_gte(pg_value(m, h$x, "gdp"), pg_value(m, g$x, "gdp") * (1 - 2e-3))
})
