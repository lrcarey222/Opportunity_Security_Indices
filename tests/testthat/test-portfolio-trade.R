root <- testthat::test_path("..", "..")
for (f in sort(list.files(file.path(root, "R", "portfolio"), "\\.R$", full.names = TRUE))) source(f)

it <- list(pcam_t_per_t_cam = 1, lce_t_per_t_cam_nmc = 0.5, lce_t_per_t_cam_lfp = 0.25,
           cam_nmc_t_per_gwh = 1000, cam_lfp_t_per_gwh = 2000, aam_t_per_gwh_nmc = 1000, aam_t_per_gwh_lfp = 1000)
tr <- list(
  regimes = list(none = list(), t = list(lithium = 0.1, pcam = 0, cam_nmc = 0, cam_lfp = 0.5, aam = 0.5, cells_nmc = 0, cells_lfp = 0.2)),
  china_price = list(lithium = 10000, pcam = 10000, cam_nmc = 20000, cam_lfp = 8000, aam = 4000, cells_nmc = 60, cells_lfp = 50),
  price_setting_share = list(lithium = 1, pcam = 1, cam_nmc = 0, cam_lfp = 1, aam = 1, cells_nmc = 0, cells_lfp = 0.5),
  border_pass_through = 1,
  ev = list(elasticity = -2, pass_through = 1, pack_kwh = 100, vehicle_price = 50000),
  storage = list(elasticity = list("2030" = -1, "2035" = -1.5), turnkey_price = 200),
  harberger = 0.5, pv = list(first_year = 2030, last_year = 2031, base_year = 2030, discount = 0))

test_that("trade prices cascade through inputs by the price-setting share", {
  dp <- pm_trade_prices(tr, "t", it)
  expect_equal(dp[["lithium"]], 1000)                       # direct, m = 1
  expect_equal(dp[["cam_nmc"]], 1 * 0 + 0.5 * 1000)         # m = 0: input cost only (pCAM 0 + 0.5 t LCE x 1000)
  expect_equal(dp[["cam_lfp"]], 0.5 * 8000)                 # m = 1: direct
  expect_equal(dp[["aam"]], 2000)
  expect_equal(dp[["cells_nmc"]], (1000 * 500 + 1000 * 2000) / 1e6)                     # m = 0: CAM + AAM inputs, $/kWh
  expect_equal(dp[["cells_lfp"]], 0.5 * 0.2 * 50 + 0.5 * (2000 * 4000 + 1000 * 2000) / 1e6)
  expect_equal(attr(dp, "upstream")[["cells_lfp"]], (2000 * 4000 + 1000 * 2000) / 1e6)
  expect_true(all(pm_trade_prices(tr, "none", it) == 0))
  expect_error(pm_trade_prices(tr, "nope", it), "unknown trade regime")
})

test_that("deployment response is anchored on the configured regime; buyer cost, deadweight and emissions vs untariffed", {
  dp <- c(cells_nmc = 2, cells_lfp = 10); dpa <- c(cells_nmc = 1, cells_lfp = 4)
  seg <- list(ev = list(gwh = 100, lfp_share = 0), storage = list(gwh = 50, lfp_share = 1))
  av <- c(ev_nmc = 0.6, ev_lfp = 0.75, storage = 0.1)
  d <- pm_trade_deployment(tr, dp, dpa, seg, "2035", av)
  ev <- d[d$segment == "ev", ]; st <- d[d$segment == "storage", ]
  mev <- 1 - 2 * 2 * 100 / 50000; mev_a <- 1 - 2 * 1 * 100 / 50000     # -2 x 1 x $/kWh x 100 kWh / $50k
  mst <- 1 - 1.5 * 10 / 200; mst_a <- 1 - 1.5 * 4 / 200
  expect_equal(ev$gwh_untariffed, 100 / mev_a)
  expect_equal(ev$gwh_after, 100 * mev / mev_a)
  expect_equal(st$gwh_lost, 50 / mst_a - 50 * mst / mst_a)
  expect_equal(st$buyer_cost_usd_m, 10 * st$gwh_after)
  expect_equal(st$deadweight_usd_m, 0.5 * 10 * st$gwh_lost)
  expect_equal(st$deployment_emissions_mt, st$gwh_lost * 0.1)
  expect_equal(ev$deployment_emissions_mt, ev$gwh_lost * 0.6)
  same <- pm_trade_deployment(tr, dpa, dpa, seg, "2035", av)       # the anchor regime reproduces the configured demand
  expect_equal(same$gwh_after, c(100, 50))
})

test_that("tariff revenue and PV", {
  expect_equal(pm_trade_revenue(tr, "t", c(lithium = 2, cells_lfp = 10)), (0.1 * 10000 * 2e3 + 0.2 * 50 * 10e6) / 1e6)
  expect_equal(pm_trade_pv(100, 200, tr$pv), 100 + 120)        # 2030 = 100, 2031 = 100 + 100/5, no discount
  expect_equal(pm_trade_pv(100, 200, list(first_year = 2028, last_year = 2029, base_year = 2028, discount = 0)), 200)   # flat before 2030
})

test_that("sensitivity cases set nested trade parameters", {
  t2 <- pm_trade_case(tr, list("ev.elasticity" = -0.9, "storage.elasticity.2035" = -3, "price_setting_share.cells_lfp" = 1))
  expect_equal(t2$ev$elasticity, -0.9); expect_equal(t2$storage$elasticity[["2035"]], -3); expect_equal(t2$storage$elasticity[["2030"]], -1)
  expect_equal(t2$price_setting_share$cells_lfp, 1); expect_equal(t2$ev$pack_kwh, 100)
})

test_that("uncertainty draws: triangular quantiles, shared groups, multipliers", {
  expect_equal(pm_qtri(c(0, 0.5, 1), 0, 1, 2), c(0, 1, 2))
  ps <- list(list(path = "a.x", low = 0, mode = 1, high = 2, group = "g"), list(path = "a.y", low = 10, mode = 20, high = 30, group = "g"),
             list(path = "b", low = 0.5, mode = 1, high = 1.5, mult = TRUE), list(path = "c", low = 3, mode = 3, high = 3))
  d <- pm_uncertainty_draws(ps, 200, 1)
  expect_equal(nrow(d), 200); expect_true(all(d[["a.x"]] >= 0 & d[["a.x"]] <= 2))
  expect_equal(d[["a.y"]], 10 + 10 * d[["a.x"]])          # same quantile in a group (symmetric triangles)
  expect_true(all(d[["c"]] == 3))
  cfg <- pm_apply_draw(list(a = list(x = 9, y = 9), b = 4, c = 0), d[1, ], ps)
  expect_equal(cfg$b, 4 * d[["b"]][1]); expect_equal(cfg$a$x, d[["a.x"]][1]); expect_equal(cfg$c, 3)
  expect_identical(pm_uncertainty_draws(ps, 5, 7), pm_uncertainty_draws(ps, 5, 7))
})

test_that("competitiveness: US plants count when their unsupported break-even is within the margin of the market price", {
  bc <- yaml::read_yaml(file.path(root, "config", "portfolio", "pilot_us", "battery_chain.yml"))
  pl <- bc$plants$cathode_us
  ctx <- function(mkt, margin) list(market = mkt, social = mkt, competitive_margin = margin, resp = bc$response, learning = list(b = 0),
                                    credit_rate = bc$credit_rate, capability_id = "X", unit_div = 1000, scale = 1e6)
  pol <- function(p) pm_package_policy(bc$packages[[bc$programmes$CAMN_DOM_CFD$pol]], p)
  cf <- function(p) pm_package_policy(bc$packages[[bc$programmes$CAMN_DOM_CFD$cf]], p)
  be <- pm_breakeven_price(utils::modifyList(pl, list(price = pl$price)), list())
  hi <- pm_cfd_programme("A", "%s", pl, 2, pol, cf, ctx(be * 1.05, 0.10))       # break-even 5% above market: inside a 10% margin
  lo <- pm_cfd_programme("B", "%s", pl, 2, pol, cf, ctx(be / 1.2, 0.10))        # 20% above: outside
  expect_equal(hi$competitive_share, 1); expect_equal(hi$competitive_by_tranche, "")   # one value for every plant started together
  expect_equal(lo$competitive_share, 0)
  expect_equal(pm_cfd_programme("C", "%s", pl, 1, pol, cf, ctx(be * 1.05, NULL))$competitive_share, 0)            # no margin set: off
  expect_equal(pm_cfd_programme("D", "%s", pl, 1, pol, cf, ctx(be * 1.05, 0.10), us_45x = FALSE)$competitive_share, 0)   # abroad: not US capacity
})

test_that("trade choice: national cost, Pareto set and epsilon picks", {
  expect_equal(pm_trade_national_cost(-1000, 500, 20, 30, 0.2), 1000 - 100 + 20 + 30)
  d <- data.frame(regime = c("a", "b", "c", "d"), national_cost_pv = c(10, 8, 12, 9), net_federal_pv = c(5, 6, 4, 6),
                  buyer_cost_pv = c(0, 40, 10, 50), emissions_mt_2035 = c(0, 4, 1, 5))
  ch <- pm_trade_choice(d, buyer_max = c(Inf, 20), emis_max = c(Inf, 0.5))
  expect_equal(ch$table$pareto, c(TRUE, TRUE, TRUE, FALSE))   # d is beaten by b on every criterion
  pk <- ch$picks
  expect_equal(pk$regime[pk$buyer_cost_max_pv == Inf & pk$emissions_max_mt_2035 == Inf], "b")
  expect_equal(pk$regime[pk$buyer_cost_max_pv == 20 & pk$emissions_max_mt_2035 == Inf], "a")
  expect_equal(pk$regime[pk$buyer_cost_max_pv == Inf & pk$emissions_max_mt_2035 == 0.5], "a")
  w <- pm_trade_choice(d, carbon_price = 1)$picks
  expect_equal(tail(w$regime, 1), "a")                          # 10 + 0 < 8 + 4
})

test_that("competitive_by_tranche: missing (NA) values count as not set", {
  d <- pm_coerce(list(interventions = data.frame(intervention_id = c("a", "b"), competitive_by_tranche = c(NA, "1;0"), stringsAsFactors = FALSE)))
  expect_equal(d$interventions$competitive_by_tranche, c("", "1;0"))
})

test_that("a named settings case changes settings that exist, and the dataset holds no option that is switched off", {
  bc <- yaml::read_yaml(file.path(root, "config", "portfolio", "pilot_us", "battery_chain.yml")); expect_true("precursor_twice" %in% names(bc$settings_cases))
  for (cs in names(bc$settings_cases)) for (pth in names(bc$settings_cases[[cs]]$set)) {
    x <- bc; for (k in strsplit(pth, ".", fixed = TRUE)[[1]]) x <- x[[k, exact = TRUE]]   # pm_set_path() would create a misspelt path without a word
    expect_false(is.null(x), info = paste(cs, pth)); expect_false(identical(x, bc$settings_cases[[cs]]$set[[pth]]), info = paste(cs, pth, "changes nothing"))
  }
  off <- names(Filter(function(a) identical(a$enabled, FALSE), bc$allied)); iv <- utils::read.csv(file.path(root, "config", "portfolio", "pilot_battery_chain", "interventions.csv"))
  expect_false(any(off %in% iv$intervention_id)); expect_true(all(setdiff(names(bc$allied), off) %in% sub("_[FU][0-9]+$", "", iv$intervention_id)))
})

test_that("a stockpile's resale money is worth less the later it comes", {
  expect_equal(pm_stockpile_net_share(0.9, 0, 0.03), 0.1); expect_equal(pm_stockpile_net_share(0, 19, 0.03), 1)
  expect_equal(pm_stockpile_net_share(0.5, 19, 0.03), 1 - 0.5 / 1.03^19); expect_equal(round(pm_stockpile_net_share(0.5, 19, 0.03), 2), 0.71)
  expect_error(pm_stockpile_net_share(NULL, 19, 0.03)); expect_error(pm_stockpile_net_share(0.5, NA, 0.03))
  root <- normalizePath(file.path(testthat::test_path(), "..", "..")); iv <- utils::read.csv(file.path(root, "config", "portfolio", "pilot_battery_chain", "interventions.csv"))
  bc <- yaml::read_yaml(file.path(root, "config", "portfolio", "pilot_us", "battery_chain.yml"))
  for (id in names(bc$stockpiles)) { s <- bc$stockpiles[[id]]
    expect_equal(1 - iv$equity_recovery_rate[iv$intervention_id == id], pm_stockpile_net_share(s$resale_share, s$hold_years, bc$trade$pv$discount), tolerance = 1e-4) }
})
