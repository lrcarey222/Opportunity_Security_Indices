root <- testthat::test_path("..", "..")
for (d in c("portfolio", "portfolio_screen")) for (f in sort(list.files(file.path(root, "R", d), "\\.R$", full.names = TRUE))) source(f)

spec <- yaml::read_yaml(file.path(root, "config/portfolio/pilot_us/input_screen.yml"))
cfg <- yaml::read_yaml(file.path(root, "config/portfolio/scenarios_pilot_battery_chain.yml"))
data0 <- local({
  fs <- list.files(file.path(root, "config/portfolio/pilot_battery_chain"), "\\.csv$", full.names = TRUE)
  d <- stats::setNames(lapply(fs, function(f) utils::read.csv(f, colClasses = "character", na.strings = "", check.names = FALSE)), sub("\\.csv$", "", basename(fs)))
  pm_coerce(d[intersect(names(d), names(pm_schema()))])
})
cells <- unlist(spec$cells)
sc <- pis_scenario(cfg, "CELLS80_2035", cells, "ADV_CUTOFF", 2035)
p80 <- utils::read.csv(file.path(root, "outputs/portfolio/pilot_battery_chain/portfolio_CELLS80_2035.csv"))
fixed <- function(inputs) pis_pin(pis_build(pis_only(data0, p80), sc, inputs), p80)
set_supply <- function(inp, id, v) { inp[[id]]$us <- v; inp[[id]]$ally <- 0; inp }

test_that("the parameter file is complete and cases are chosen by effect, not by size", {
  expect_length(pis_check_spec(spec), 0)
  p <- list(low = 1, central = 2, high = 3)
  expect_equal(c(pis_pick(p, "supply", "favourable"), pis_pick(p, "burden", "favourable")), c(3, 1))
  expect_equal(c(pis_pick(p, "supply", "adverse"), pis_pick(p, "burden", "adverse")), c(1, 3))
  # the high nickel share repeats the precursor survival factor, so adverse stops at the central value
  expect_equal(pis_resolve(spec, "US_NI_SULPHATE", "adverse")[[1]]$links$US_PCAM$sh, 0.05)
  bad <- spec; bad$inputs$US_ELYTE$trusted_us_2035$low <- 999
  expect_match(pis_check_spec(bad), "low <= central <= high")
})

test_that("new stages carry a 2035 need on the scenario's basis and never become the target", {
  z <- pis_add_inputs(data0, sc, pis_resolve(spec, names(spec$inputs)))
  cu <- z$data$capabilities[z$data$capabilities$capability_id == "US_CU_FOIL", ]
  expect_equal(cu$demand_target, 0.26 * 134 + 0.50 * 146)
  expect_equal(cu$demand_target * z$sc$economic$demand_mult$US_CU_FOIL, 0.26 * 134 * 1.291 + 0.50 * 146 * 1.4178)
  # salt need follows the electrolyte need, which is itself a new stage
  dm <- z$sc$economic$demand_mult; cp <- z$data$capabilities; full <- function(i) cp$demand_target[cp$capability_id == i] * dm[[i]]
  expect_equal(full("US_LIPF6"), 0.13 * full("US_ELYTE"))
  expect_setequal(unlist(z$sc$objective$capabilities), cells)
  expect_false(any(z$data$interventions$capability_id %in% names(spec$inputs)))
  expect_equal(nrow(data0$capabilities), 7)
})

test_that("the screen keeps the model's own iron loss on allied LFP cathode and adds only what goes beyond it", {
  z <- pis_add_inputs(data0, sc, pis_resolve(spec, "US_FEPO4"))
  s <- pm_survival(z$data, "ADV_CUTOFF", "US_CAM_LFP", "sourcing", "KOR"); expect_equal(s, 0.36)
  left <- function(sh) s * (1 - pis_extra_loss(z$data, "ADV_CUTOFF", "US_CAM_LFP", "US_FEPO4", sh))
  expect_equal(spec$inputs$US_FEPO4$split$partner_china_share$central, 0.60)
  expect_equal(left(0.60), 0.36)            # the model's own share: nothing on top
  expect_equal(left(0.90), 0.9 * 0.10)      # a higher share: 0.09 in all, not 0.36 x 0.10
  expect_equal(left(0.30), 0.36)            # a lower share cannot hand output back
  expect_equal(pis_extra_loss(z$data, "ADV_US_ONLY", "US_CAM_LFP", "US_FEPO4", 0.90), 0)   # allies keep their Chinese iron
  # links other than iron keep the model's values; the averaged comparison does not take the loss twice
  expect_equal(z$data$disruptions, data0$disruptions); expect_equal(z$data$chain_links, data0$chain_links)
  av <- pis_add_inputs(data0, sc, pis_resolve(spec, "US_FEPO4", averaged = TRUE))$data$chain_links
  expect_equal(av$partner_china_share[av$link_id == "SCR_US_CAM_LFP_US_FEPO4"], 0)
})

test_that("the result check finds a set of inputs that does better than one of its members", {
  x <- data.frame(portfolio = "80%", inputs = c("(none)", "A", "ALL"), case = c("", "central", "central"), lowest_coverage = c(0.8, 0.41, 0.43))
  expect_equal(pis_monotone_problems(x, "portfolio")$inputs, "A")
  x$lowest_coverage <- c(0.8, 0.43, 0.43); expect_equal(nrow(pis_monotone_problems(x, "portfolio")), 0)
  x$lowest_coverage <- c(0.8, 0.9, 0.43); expect_equal(pis_monotone_problems(x, "portfolio")$inputs, "A")
})

skip_if_not(pm_solver_available(), "no MILP solver")

test_that("with nothing added the stored portfolios give the stored coverage and cost", {
  m <- fixed(list()); cv <- pis_coverage(m)
  expect_equal(cv$lowest_coverage, 0.8, tolerance = 1e-5)
  expect_equal(pis_fiscal(m), sum(p80$fiscal_pv), tolerance = 1e-6)
  st <- utils::read.csv(file.path(root, "outputs/portfolio/pilot_battery_chain/scenario_summary.csv"))
  expect_equal(pis_coverage(pis_pin(pis_build(pis_only(data0), sc)))$lowest_coverage, st$coverage_min[st$scenario == "B0_2035"], tolerance = 1e-6)
})

lowest <- function(inputs, port = p80) {
  m <- pis_pin(pis_build(pis_only(data0, port), sc, inputs), port); o <- numeric(nrow(m$var)); o[m$mvar] <- 1
  pis_lp(m, o)$x[m$mvar]
}

test_that("adding inputs never raises coverage, with and without purchases", {
  ids <- names(spec$inputs)
  for (port in list(NULL, p80)) {
    none <- lowest(list(), port)
    for (cs in pis_cases) {
      all9 <- lowest(pis_resolve(spec, ids, cs), port)
      one <- vapply(ids, function(i) lowest(pis_resolve(spec, i, cs), port), numeric(1))
      expect_true(all(one <= none + 1e-6), info = paste(cs, paste(ids[one > none + 1e-6], collapse = " ")))
      expect_true(all(one >= all9 - 1e-6), info = paste(cs, paste(ids[one < all9 - 1e-6], collapse = " ")))
    }
  }
  # one at a time, salt first: this is the step (salt, then electrolyte) that used to go up
  ord <- c("US_LIPF6", setdiff(ids, "US_LIPF6")); prev <- lowest(list())
  for (k in seq_along(ord)) { now <- lowest(pis_resolve(spec, ord[seq_len(k)])); expect_lte(now, prev + 1e-6); prev <- now }
})

test_that("iron at its central share leaves allied LFP cathode as the model has it", {
  most <- function(inp) { m <- fixed(inp); o <- numeric(nrow(m$var)); o[pis_vid(m, "y[US_CAM_LFP,ADV_CUTOFF,2035]")] <- 1; pis_value(list(expr = list(vars = which(o == 1), coefs = 1, const = 0)), pis_lp(m, o)$x) }
  expect_equal(most(pis_resolve(spec, "US_FEPO4")), most(list()), tolerance = 1e-6)
})

test_that("an ample input changes nothing and a missing one stops US cells", {
  cu <- pis_resolve(spec, "US_CU_FOIL")
  expect_equal(pis_coverage(fixed(set_supply(cu, "US_CU_FOIL", 1e5)))$lowest_coverage, 0.8, tolerance = 1e-5)
  # only allied cells made with foil from outside China remain
  expect_lt(pis_coverage(fixed(set_supply(cu, "US_CU_FOIL", 0)))$total_share, 0.08)
})

test_that("the salt limits US cells through US electrolyte plants, whether or not electrolyte is screened", {
  s <- pis_resolve(spec, "US_LIPF6")
  a <- pis_coverage(fixed(set_supply(s, "US_LIPF6", 0))); expect_lt(a$total_share, 0.08)
  b <- pis_resolve(spec, c("US_ELYTE", "US_LIPF6"))
  expect_lt(pis_coverage(fixed(b))$lowest_coverage, pis_coverage(fixed(b["US_ELYTE"]))$lowest_coverage)
  # half the salt feeds about half the electrolyte: cells made cannot need more salt than there is
  cv <- pis_coverage(fixed(s)); us <- c(cv$nmc_gwh, cv$lfp_gwh) - c(0.05, 0.15) * c(172.994, 206.9988)
  # 7 kt of US salt, 10 kt of allied salt at 90%, and allied electrolyte made without Chinese salt (30 kt x 90% x 25%)
  expect_equal(pis_delivered(data0, "ADV_CUTOFF", "US_LIPF6", s$US_LIPF6$us, s$US_LIPF6$ally), 16)
  expect_lt(sum(us * c(0.5, 1.15)) * 0.13, 16 + 0.13 * 6.75 + 1e-6)
})

test_that("the reported gap is exactly what restores the target", {
  s <- pis_resolve(spec, "US_SEPARATOR"); g <- pis_gap(fixed(s), 0.8)
  expect_gt(g[["US_SEPARATOR"]], 0)
  up <- s; up$US_SEPARATOR$us <- up$US_SEPARATOR$us + g[["US_SEPARATOR"]]
  expect_equal(pis_coverage(fixed(up))$lowest_coverage, 0.8, tolerance = 1e-5)
  up$US_SEPARATOR$us <- up$US_SEPARATOR$us - 0.02 * g[["US_SEPARATOR"]]
  expect_lt(pis_coverage(fixed(up))$lowest_coverage, 0.7999)
})

test_that("iron phosphate cannot stop more US cathode than the plants that use it", {
  f <- set_supply(pis_resolve(spec, "US_FEPO4"), "US_FEPO4", 0); cv <- pis_coverage(fixed(f))
  expect_gt(cv$lfp_coverage, 0.8 - 10.5 / 2.148 / 206.9988 - 1e-4)
  expect_lt(cv$lfp_coverage, 0.8)
})

test_that("the more funded cathode plants use iron phosphate, the less is covered, and plants that do not use it still run", {
  at <- function(share, a = 0.976) lowest(pis_resolve(spec, "US_FEPO4", change = list(input = "US_FEPO4", us_policy_plant_share = share, intensity_where_used = a)))
  v <- vapply(c(0, 0.35, 0.70, 1), at, numeric(1))
  expect_equal(v[1], lowest(pis_resolve(spec, "US_FEPO4")), tolerance = 1e-6)
  expect_true(all(diff(v) < 0))
  expect_lte(at(1, 0.976), at(1, 0.34) + 1e-6)     # a plant that needs more of the input can never do better
  # without the 35% of funded plants that use it (14 plants, 21.6 kt each) US cathode falls by at most their output
  expect_gt(v[2], 0.8 - (0.35 * 302.4 + 10.5) / 2.148 / 206.9988 - 1e-4)
})
