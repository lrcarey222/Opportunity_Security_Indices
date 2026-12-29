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
  # the stored dataset already takes iron off allied LFP cathode; screening it separately replaces that loss and does not add to it
  expect_equal(z$data$chain_links$partner_china_share[z$data$chain_links$link_id == "CAML_LI"], 0.15)
  s <- function(d, class) pm_survival(d, "ADV_CUTOFF", "US_CAM_LFP", class, "KOR")
  expect_lt(s(data0, "sourcing"), 0.5); expect_equal(s(z$data, "sourcing"), 0.9); expect_equal(s(z$data, "partner"), 0.9)
  keep <- pis_add_inputs(data0, sc, pis_resolve(spec, "US_FEPO4", change = spec$sensitivities$fepo4_us_only))
  expect_equal(s(keep$data, "sourcing"), s(data0, "sourcing"))
})

skip_if_not(pm_solver_available(), "no MILP solver")

test_that("with nothing added the stored portfolios give the stored coverage and cost", {
  m <- fixed(list()); cv <- pis_coverage(m)
  expect_equal(cv$lowest_coverage, 0.8, tolerance = 1e-5)
  expect_equal(pis_fiscal(m), sum(p80$fiscal_pv), tolerance = 1e-6)
  expect_equal(pis_coverage(pis_pin(pis_build(pis_only(data0), sc)))$lowest_coverage, 0.25199760951521, tolerance = 1e-6)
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
  expect_lt(sum(us * c(0.5, 1.15)) * 0.13, 17 + 1e-6)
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
  f <- pis_resolve(spec, "US_FEPO4"); f$US_FEPO4$split$sh <- 0; f$US_FEPO4["reset"] <- list(NULL)
  f <- set_supply(f, "US_FEPO4", 0); cv <- pis_coverage(fixed(f))
  expect_gt(cv$lfp_coverage, 0.8 - 10.5 / 2.148 / 206.9988 - 1e-4)
  expect_lt(cv$lfp_coverage, 0.8)
})
