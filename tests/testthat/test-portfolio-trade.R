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
