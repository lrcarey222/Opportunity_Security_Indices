source(file.path(test_path("..", ".."), "R", "political", "pm_political.R"))

pol_fx_sites <- function() data.frame(
  stage = c("cells", "cells", "cells", "cam", "anode"), chem = c("lfp", "lfp", "nmc", "lfp", NA),
  state = c("GA", "MI", "TN", "SC", "GA"), district = c("01", "03", "07", NA, "12"), weight = c(30, 10, 60, 50, 5), stringsAsFactors = FALSE)

test_that("siting rules: cluster, spread and concentrated shares", {
  s <- pol_fx_sites()
  cl <- pol_site_shares(s, "US_CELLS_LFP", "cluster")
  expect_equal(sum(cl$share), 1); expect_equal(cl$share[cl$state == "GA"], 0.75)   # LFP sites only: 30 / (30 + 10)
  sp <- pol_site_shares(s, "US_CELLS_LFP", "spread"); expect_equal(sp$share, c(0.5, 0.5))
  co <- pol_site_shares(s, "US_CELLS_LFP", "concentrated"); expect_equal(nrow(co), 1); expect_equal(co$state, "GA")
  # chemistry with no match falls back to the stage; a state-only site keeps district NA
  cam <- pol_site_shares(s, "US_CAM_NMC", "cluster"); expect_equal(cam$state, "SC"); expect_true(is.na(cam$district))
  # a stage with no sites falls back to every site
  expect_equal(sum(pol_site_shares(s, "US_LI_CHEM")$share), 1)
  expect_error(pol_site_shares(s, "US_NOPE"))
})

test_that("gains: domestic paid rows are sited, other rows go abroad/national, totals are kept", {
  p <- data.frame(intervention_id = c("A", "B", "C", "D"), capability_id = c("US_CELLS_LFP", "US_GRAPHITE", "US_CELLS_NMC", "US_CAM_LFP"),
                  delivery = c("domestic", "domestic", "sourcing", "domestic"), jobs = c(100, 20, 0, 0), investment = c(1000, 200, 0, 0),
                  fiscal_pv = c(400, 50, 300, 0), stringsAsFactors = FALSE)   # D: committed, zero cost, not policy-induced
  g <- pol_allocate_gains(p, pol_fx_sites(), "cluster")
  expect_equal(sum(g$jobs), 120); expect_equal(sum(g$investment), 1200); expect_equal(sum(g$fiscal_pv), 750)
  expect_equal(g$fiscal_pv[g$state == "abroad/national"], 300)
  expect_equal(g$investment[g$state == "GA" & g$district == "01"], 750)
  expect_equal(nrow(pol_allocate_gains(p[0, ], pol_fx_sites())), 0)
})

test_that("breadth: party shares, unsited share and Senate delegations add up", {
  g <- data.frame(state = c("GA", "MI", "SC", "abroad/national"), district = c("01", "03", NA, NA), jobs = 1, investment = c(60, 20, 20, 99), fiscal_pv = 1, stringsAsFactors = FALSE)
  d <- data.frame(state = c("GA", "MI"), district = c("01", "03"), party = c("R", "D"))
  st <- data.frame(state = c("GA", "MI", "SC"), senators_d = c(2, 2, 0), senators_r = c(0, 0, 2), senators_i = 0)
  b <- pol_breadth(g, d, st)
  expect_equal(b$n_states, 3); expect_equal(b$n_districts, 2); expect_equal(b$top_state, "GA")
  expect_equal(b$investment_share_r_districts, 0.6); expect_equal(b$investment_share_d_districts, 0.2); expect_equal(b$investment_unsited_share, 0.2)
  expect_equal(b$investment_share_r_districts + b$investment_share_d_districts + b$investment_share_other_districts + b$investment_unsited_share, 1)
  expect_equal(c(b$senators_d, b$senators_r), c(4, 2)); expect_equal(b$hhi_state_investment, 0.6^2 + 0.2^2 + 0.2^2)
  expect_equal(pol_breadth(g[4, ], d, st)$n_states, 0)
})

test_that("who pays and exposure allocate national totals by state shares", {
  a <- data.frame(state = c("CA", "TX", "GA"), ev_share = c(0.6, 0.3, 0.1), storage_share = c(0.4, 0.6, 0), ev_production_share = c(0.2, 0.3, 0.5))
  w <- pol_who_pays(100, 200, a)
  expect_equal(sum(w$buyer_cost), 300); expect_equal(w$buyer_cost[w$state == "TX"], 30 + 120)
  ev <- data.frame(state = c("GA", "GA", "TX"), district = c("01", "12", NA), ev_output_units = c(300, 100, 50))
  x <- pol_exposure(1000, 50, a, ev)
  expect_equal(sum(x$value_lost), 1000); expect_equal(sum(x$vehicles_lost), 50)
  expect_equal(x$value_lost[x$state == "GA" & x$district == "01"], 375)
  expect_true(is.na(x$district[x$state == "TX"]))   # no districted plant in TX: state only
  expect_error(pol_allocate_states(1, transform(a, ev_share = 0), "ev_share"))
})
