source(file.path(test_path("..", ".."), "R", "economy", "pm_economy.R")); source(file.path(test_path("..", ".."), "R", "economy", "pm_trade_balance.R"))

# Two industries (A, B), one commodity each (a, b). Output A 100, B 200. A buys 20 of b (all US); B buys 40 of a (10 imported).
# Commodity a is also bought as equipment: 50, of which 30 imported. Commodity c is only a final structure made by A's twin C.
eco_fx <- function() {
  cell <- function(r, c, v) data.frame(row_code = r, col_code = c, value = v, stringsAsFactors = FALSE)
  make <- rbind(cell("A", "a", 100), cell("B", "b", 200), cell("C", "c", 10), cell("T007", "a", 100), cell("A", "T008", 100))
  use <- rbind(cell("b", "A", 20), cell("a", "B", 40), cell("a", "F02E00", 50), cell("c", "F02N00", 10),
               cell("V00100", "A", 60), cell("V00300", "A", 20), cell("V00100", "B", 100), cell("V00200", "B", 10), cell("V00300", "B", 50),
               cell("V00100", "C", 10), cell("T008", "A", 100))
  imports <- rbind(cell("a", "B", 10), cell("a", "F02E00", 30), cell("a", "T001", 10))
  pme_io_model(use, make, imports)
}

test_that("domestic input-output model: requirements, value-added ratios and import shares", {
  io <- eco_fx()
  expect_equal(io$industries, c("A", "B", "C")); expect_equal(unname(io$output), c(100, 200, 10))
  expect_equal(unname(io$va), c(0.8, 0.8, 1)); expect_equal(unname(io$comp), c(0.6, 0.5, 1))
  # A_dom[B, A] = 20/100; A_dom[A, B] = (40 - 10)/200; det = 1 - 0.2 x 0.15 = 0.97
  expect_equal(unname(io$L["A", "A"]), 1 / 0.97); expect_equal(unname(io$L["B", "A"]), 0.2 / 0.97); expect_equal(unname(io$L["A", "B"]), 0.15 / 0.97)
  s <- function(v) unname(v[match(c("a", "b", "c"), io$commodities)])
  expect_equal(s(io$dom_share), c(0.75, 1, 1))        # c is never an intermediate input: takes its investment share
  expect_equal(s(io$dom_share_inv), c(0.4, 1, 1))     # equipment a: 1 - 30/50
})

test_that("commodity multipliers: a dollar splits into US value added and imports; jobs follow pay", {
  io <- eco_fx(); m <- pme_commodity_multipliers(io, c(100, 50, 200))      # $ thousand per worker in A, B, C
  a <- m[m$bea_code == "a", ]; b <- m[m$bea_code == "b", ]
  xb <- c(A = 0.15, B = 1) / 0.97
  expect_equal(b$va, 0.8 * sum(xb)); expect_equal(b$va + xb[["B"]] * 10 / 200, 1)   # leakage: B's imported 10 of 200
  expect_equal(b$jobs_per_m, (xb[["A"]] * 0.6 / 100 + xb[["B"]] * 0.5 / 50) * 1000)
  expect_equal(a$va, 0.75 * 0.8 * (1 + 0.2) / 0.97)
  mi <- pme_commodity_multipliers(io, c(100, 50, 200), "investment")
  expect_equal(mi$va[mi$bea_code == "a"], a$va * 0.4 / 0.75)
})

test_that("industry matching uses the longest prefix", {
  expect_equal(pme_match_prefix(c("325180", "336111", "999999"), c("325", "33", "3361"), c(1, 2, 3), 9), c(1, 3, 9))
})

test_that("recipe impact: tracked inputs cut direct value added but have no supplier effect; labour is not a purchase", {
  m <- data.frame(bea_code = c("a", "b"), dom_share = c(0.8, 1), va = c(0.6, 0.9), jobs_per_m = c(4, 5))
  r <- data.frame(item = c("cathode", "foil", "power", "labour"), bea_code = c("a", "a", "b", "LABOUR"), usd_per_unit = c(40, 10, 5, 8), tracked = c(TRUE, FALSE, FALSE, FALSE))
  z <- pme_recipe_impact(r, m, price = 70)
  expect_equal(z$purchases, 55); expect_equal(z$purchases_tracked, 40); expect_equal(z$labour, 8)
  expect_equal(z$direct_va, 15); expect_equal(z$supplier_va, 10 * 0.6 + 5 * 0.9); expect_equal(z$supplier_jobs, (10 * 4 + 5 * 5) / 1e6)
  expect_lt(pme_recipe_impact(r, m, price = 50)$direct_va, 0)        # buying in more than the product sells for: negative at market prices
  # unallocated costs are purchases without a supplier effect; property tax and sustaining capital are not purchases
  r2 <- rbind(r, data.frame(item = c("other", "tax", "replacement"), bea_code = c("UNALLOCATED", "VALUE_ADDED", "CAPEX"), usd_per_unit = c(4, 2, 3), tracked = FALSE))
  z2 <- pme_recipe_impact(r2, m, price = 70)
  expect_equal(z2$purchases, 59); expect_equal(z2$direct_va, 11); expect_equal(z2$supplier_va, z$supplier_va)
  # an input with its own US-made share: only the supplier effect changes
  z3 <- pme_recipe_impact(cbind(r, us_share = c(NA, 0.2, NA, NA)), m, price = 70)
  expect_equal(z3$direct_va, z$direct_va); expect_equal(z3$supplier_va, 10 * 0.6 * 0.2 / 0.8 + 5 * 0.9)
  # capex: equipment bought abroad more than the table says (70% imported against 20%)
  k <- data.frame(item = c("Process equipment: ovens", "building", "share"), bea_code = c("a", "b", "SHARE"), usd_per_unit = c(60, 40, 0.7), tracked = FALSE)
  y <- pme_recipe_impact(k, m, import_share = 0.7)
  expect_equal(y$supplier_va, 60 * 0.6 * 0.3 / 0.8 + 40 * 0.9); expect_equal(y$direct_va, 0)
  expect_error(pme_recipe_impact(transform(r, bea_code = "zz"), m, 70), "no multiplier")
})

test_that("learning factor: a second wave costs (finished + 1)^b of a first plant; a first wave gets no discount", {
  expect_equal(pme_learning_factor(0, -0.113), 1); expect_equal(pme_learning_factor(c(0, 2), -0.1), c(1, 3^-0.1)); expect_equal(pme_learning_factor(0, 0, 0.03, 5), 0.97^5)
})

test_that("rows are read at their start year, and follow-on market plants count although they cost nothing", {
  iv <- data.frame(intervention_id = c("P", "P_F2", "P_U2", "COM"), instruments = c("loan", "loan", "follow_on_market", "existing_policy"), gross_capacity = c(10, 10, 2, 9), additionality = c(0.5, 1, 1, 1), tranche_decay = 1,
                   follows_min_plants = c(NA, 2, 2, NA), by_start = c("2029:gross_capacity*0.9,additionality=0.4", "", "", ""))
  p <- data.frame(intervention_id = iv$intervention_id, capability_id = "X", instruments = iv$instruments, delivery = "domestic", start_year = c(2030, 2032, 2032, 2031), fiscal_pv = c(5, 5, 0, 0), tranches_used = c(2, 3, 1, 1), jobs = c(20, 30, 2, 0), investment = c(100, 90, 8, 0))
  at <- function(r, y) { if (nzchar(r$by_start) && y >= 2029) { r$gross_capacity <- r$gross_capacity * 0.9; r$additionality <- 0.4 }; r }
  a <- pme_added_output(p, pme_rows_at(p, iv, at))
  expect_equal(a$intervention_id, c("P", "P_F2", "P_U2")); expect_equal(a$output, c(2 * 9 * 0.4, 30, 2)); expect_equal(a$finished_before, c(0, 2, 2)); expect_equal(a$investment, c(40, 90, 8))
})

test_that("added output and portfolio totals: domestic paid rows, additionality, decay, learning, net direct jobs", {
  iv <- data.frame(intervention_id = c("P1", "P2", "OFF", "COM"), instruments = c("loan", "loan", "offtake", "existing_policy"), follows_min_plants = c(NA, 1, NA, NA), gross_capacity = c(10, 4, 5, 9), additionality = c(0.5, 1, 1, 1), tranche_decay = c(1, 0.5, NA, NA))
  p <- data.frame(intervention_id = c("P1", "P2", "OFF", "COM"), capability_id = "X", delivery = c("domestic", "domestic", "sourcing", "domestic"),
                  fiscal_pv = c(5, 5, 5, 0), tranches_used = c(3, 2, 1, 1), jobs = c(30, 10, 0, 0), investment = c(100, 50, 0, 0))
  a <- pme_added_output(p, iv)
  expect_equal(a$intervention_id, c("P1", "P2")); expect_equal(a$output, c(3 * 10 * 0.5, (1 + 0.5) * 4)); expect_equal(a$investment, c(100 * 0.5, 50))
  st <- data.frame(recipe = "X", price = 2e6, purchases = 1.5e6, purchases_tracked = 5e5, supplier_va = 5e5, supplier_jobs = 3, capex_va = 0.6, capex_jobs = 4e-6, unit_scale = 1)
  k <- function(d) d$capability_id; z <- pme_portfolio_impact(a, st, k)
  expect_equal(z$output_value, 42); expect_equal(z$direct_va, 10.5); expect_equal(z$supplier_va, 10.5); expect_equal(z$gdp, 21)
  expect_equal(z$direct_jobs, 40); expect_equal(z$supplier_jobs, 63); expect_equal(z$construction_va, 60); expect_equal(z$construction_job_years, 400)
  expect_equal(c(z$direct_jobs_net_low, z$direct_jobs_net, z$direct_jobs_net_high), 40 * c(0.05, 0.3, 0.7))   # direct jobs only, as pm_outcomes
  # learning cuts other purchases (not tracked inputs) and their supplier effect
  l <- list(b = -0.2, annual = 0.03, years = 5); f <- pme_learning_factor(c(0, 1), -0.2, 0.03, 5); w <- pme_portfolio_impact(a, st, k, l)
  expect_equal(w$supplier_va, sum(a$output * 0.5 * f)); expect_equal(w$direct_va, sum(a$output * (2 - 0.5 - f)))
  e <- pme_portfolio_impact(a[0, ], st, k, l); expect_equal(e$gdp, 0); expect_equal(e$jobs, 0)
  expect_error(pme_portfolio_impact(a, transform(st, recipe = "Y"), k), "no stage recipe")
})

test_that("trade volumes follow start, lead time, ramp and life; stockpiles are not trade", {
  iv <- data.frame(intervention_id = c("P", "OFF", "ST"), lead_time_years = c(3, 1, 1), ramp_years = c(3, 1, 1), life_years = c(5, 10, 25), gross_capacity = c(10, 6, 5), additionality = c(0.5, 1, 1), tranche_decay = 1)
  p <- data.frame(intervention_id = c("P", "OFF", "ST"), capability_id = "CELL", delivery = c("domestic", "sourcing", "stockpile"), start_year = c(2028, 2033, 2027), tranches_used = c(2, 1.5, 3))
  v <- function(y) unlist(pmt_volumes(p, iv, y, "CELL")[, c("us", "ally")], use.names = FALSE)
  expect_equal(v(2030), c(0, 0)); expect_equal(v(2031), c(10 / 3, 0)); expect_equal(v(2035), c(10, 9)); expect_equal(v(2036), c(0, 9))   # retired after 5 years
  expect_equal(sum(pmt_volumes(NULL, iv, 2035, "CELL")$us), 0)
})

test_that("trade balance: a cell plant cuts cell imports and raises input imports; surplus is exported; allies replace China first", {
  lk <- data.frame(downstream = "CELL", input = "CAM", intensity = 2)
  b0 <- pmt_balance(c(CELL = 40, CAM = 30), c(CELL = 10, CAM = 20), c(CELL = 100), lk)
  expect_equal(b0$use, c(100, 80)); expect_equal(b0$imports, c(60, 50)); expect_equal(b0$imports_china, c(50, 30)); expect_equal(b0$exports, c(0, 0))
  b1 <- pmt_balance(c(CELL = 50, CAM = 30), c(CELL = 10, CAM = 20), c(CELL = 100), lk)
  expect_equal(b1$imports - b0$imports, c(-10, 20))
  b2 <- pmt_balance(c(CELL = 40, CAM = 90), c(CELL = 10, CAM = 20), c(CELL = 100), lk); expect_equal(b2$exports, c(0, 10)); expect_equal(b2$imports_ally, c(10, 0))
  b3 <- pmt_balance(c(CELL = 40, CAM = 30), c(CELL = 25, CAM = 20), c(CELL = 100), lk); expect_equal(b3$imports, b0$imports); expect_equal(b3$imports_china[1], 35)
  w <- pmt_value(b1, c(CELL = 5e7, CAM = 8000), c(CELL = 1, CAM = 1000)); expect_equal(w$imports_usd_m, c(50 * 50, 70 * 8))
})

test_that("trade gain equals US value added when every purchase is allocated", {
  # one cell plant: price 50, cathode 2 x 8 = 16 (tracked), other inputs 20 of which US value added 12
  oi <- pmt_other_imports(20, 0, 12); expect_equal(oi, 8)
  chain <- 50 - 16; expect_equal(chain - oi, (50 - 16 - 20) + 12)     # change in balance = direct + supplier value added
  expect_equal(pmt_other_imports(20, 5, 9), (15 - 9) * 20 / 15); expect_equal(pmt_other_imports(5, 5, 0), 0)
})

source(file.path(test_path("..", ".."), "R", "economy", "pm_macro.R"))
mm_tiers <- list(tight = list(upto = 0.2, net_share = 0.1), average = list(upto = 0.8, net_share = 0.3), distressed = list(upto = 0.9, net_share = 0.5), severe = list(upto = 1, net_share = 0.68))

test_that("commuting zones pool their counties and are ranked by labour-force-weighted unemployment", {
  co <- data.frame(fips = 1:5, cz = c(1, 1, 2, 3, 4), labour_force = c(10, 10, 60, 10, 10), unemployed = c(0.1, 0.3, 2.4, 0.8, 1))
  z <- pmm_cz_tiers(co, mm_tiers)
  expect_equal(z$rate[z$cz == 1], 0.02); expect_equal(z$percentile, c(0.1, 0.5, 0.85, 0.95)); expect_equal(z$tier, c("tight", "average", "distressed", "severe"))
})

test_that("net jobs rise with local and national slack and stay inside the bounds; unknown sites are average", {
  expect_equal(pmm_net_share(c("tight", "severe", NA), mm_tiers), c(0.1, 0.68, 0.3))
  expect_equal(pmm_net_share(c("tight", "severe"), mm_tiers, 1.5, c(0.05, 0.7)), c(0.15, 0.7)); expect_equal(pmm_net_share("tight", mm_tiers, 0.33, c(0.05, 0.7)), 0.05)
  ad <- data.frame(capability_id = c("A", "B"), jobs = c(100, 50))
  ss <- function(cap) if (cap == "A") data.frame(state = "X", district = c("average", "severe"), share = c(0.75, 0.25)) else data.frame(state = "Y", district = "tight", share = 1)
  z <- pmm_net_jobs(ad, ss, mm_tiers, 1, c(0, 1)); expect_equal(z$direct_jobs, 150); expect_equal(z$net_direct_jobs, 75 * 0.3 + 25 * 0.68 + 50 * 0.1); expect_equal(z$jobs_in_distressed, 25)
})

test_that("rate overrides shift private and federal rates; private lending removes the federal loan", {
  pl <- list(p1 = list(cost_of_debt = 0.08, cost_of_equity = 0.13)); pk <- list(cf = list(label = "x"), loan = list(public_loan_rate = 0.045, debt_share = 0.7))
  f <- pmm_rate_override(pl, pk, 0.02, "federal")
  expect_equal(f, list(plants.p1.cost_of_debt = 0.10, plants.p1.cost_of_equity = 0.15, packages.loan.public_loan_rate = 0.065))
  g <- pmm_rate_override(pl, pk, -0.02, "private", 0.6)
  expect_equal(g$plants.p1.debt_share, 0.6); expect_true(is.na(g$packages.loan.public_loan_rate)); expect_equal(g$packages.loan.debt_share, 0.6)
})

test_that("stages without a usable partner supply report unknown origin; the allied premium covers every offtake row while it runs", {
  lk <- data.frame(downstream = "CELL", input = "PRE", intensity = 1)
  b <- pmt_balance(c(CELL = 40, PRE = 10), c(CELL = 0, PRE = 5), c(CELL = 100), lk, no_origin = "PRE")
  expect_equal(b$imports, c(60, 30)); expect_equal(b$imports_china, c(60, 0)); expect_equal(b$imports_unknown, c(0, 25)); expect_equal(b$imports_ally, c(0, 5))
  iv <- data.frame(intervention_id = c("GRA", "CEL", "COM"), lead_time_years = 1, ramp_years = 1, life_years = 10, procurement_incremental_annual = c(55, 100, 7))
  p <- data.frame(intervention_id = c("GRA", "CEL", "COM"), delivery = "sourcing", instruments = c("offtake", "offtake", "existing_policy"), start_year = c(2033, 2030, 2031), tranches_used = c(2, 1.5, 1))
  expect_equal(pmt_allied_premium(p, iv, 2035), 2 * 55 + 150); expect_equal(pmt_allied_premium(p, iv, 2033), 150); expect_equal(pmt_allied_premium(p, iv, 2042), 110)
  expect_equal(pmt_allied_premium(p[3, ], iv, 2035), 0)
})
