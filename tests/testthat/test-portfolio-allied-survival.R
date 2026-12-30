# What allied supply is worth to the US in a cutoff of Chinese supply (corrected 2026-12-28): the crisis delivery rate reaches purchase
# contracts, and allied LFP cathode short of iron precursor is not restored by US lithium. Same date: no limit on supported US LFP cathode
# plants, and no duty counted on NMC cells that market-built US plants replace. docs/portfolio/ALLIED_SUPPLY_CORRECTED.md
root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
for (f in sort(list.files(file.path(root, "R", "portfolio"), "\\.R$", full.names = TRUE))) source(f)
bc <- yaml::read_yaml(file.path(root, "config/portfolio/pilot_us/battery_chain.yml"))
rd <- function(dir) {
  fs <- list.files(dir, "\\.csv$", full.names = TRUE)
  d <- stats::setNames(lapply(fs, function(f) utils::read.csv(f, colClasses = "character", na.strings = "", check.names = FALSE)), sub("\\.csv$", "", basename(fs)))
  pm_coerce(d[intersect(names(d), names(pm_schema()))])
}
ds_dir <- file.path(root, "config/portfolio/pilot_battery_chain"); data0 <- rd(ds_dir)
cfg <- yaml::read_yaml(file.path(root, "config/portfolio/scenarios_pilot_battery_chain.yml"))
dlv <- bc$crisis_survival_partner; iron <- bc$partner_china_share[["1"]]$cam_lfp_iron; li <- bc$partner_china_share[["1"]]$cam_lfp_li

# the most allied LFP cathode the US can count on in 2035 with no new money
allied_cathode <- function(data, d = "ADV_CUTOFF") {
  sc <- pm_compose_scenario(cfg, "B0_2035"); sc$security$disruptions <- d
  m <- pm_build_model(data, sc); v <- match(sprintf("y[US_CAM_LFP,%s,2035]", d), m$var$name)
  m$obj[] <- 0; m$obj[v] <- 1; m$maximize <- TRUE; s <- pm_solve_model(m); stopifnot(s$status == "optimal"); s$x[v]
}
set_lithium <- function(data, kt) {
  data$interventions <- data$interventions[data$interventions$capability_id != "US_LI_CHEM", ]
  i <- data$capabilities$capability_id == "US_LI_CHEM"; data$capabilities$baseline_domestic[i] <- kt; data$capabilities$baseline_partner[i] <- 0; data
}
# scripts/61 in a scratch copy of the repository, so that no stored dataset is touched
build <- function(...) {
  t <- tempfile("pam_"); links <- "outputs/neis_integration/usa_batteries/links"; gds <- paste0("config/portfolio/pilot_graphite_", c("china_parity", "tariff_current", "tariff_excess"), "_learn-central_allied-central")
  for (d in c("R/portfolio", "config/portfolio/pilot_us", gds, links)) { dir.create(file.path(t, d), recursive = TRUE); fs <- list.files(file.path(root, d), full.names = TRUE); file.copy(fs[!dir.exists(fs)], file.path(t, d)) }
  dir.create(file.path(t, "scripts")); s <- "scripts/61_build_portfolio_battery_chain.R"; file.copy(file.path(root, s), file.path(t, s))
  x <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), c(shQuote(file.path(t, s)), ...), stdout = TRUE, stderr = TRUE))
  if (!is.null(attr(x, "status"))) stop(paste(utils::tail(x, 5), collapse = " | "))
  list.files(file.path(t, "config/portfolio"), "^pilot_battery_chain", full.names = TRUE)
}

test_that("purchase contracts are delivered at the crisis rate, whatever the country, in both cutoffs", {
  iv <- data0$interventions; ot <- iv[iv$delivery %in% c("sourcing", "partner", "joint"), ]
  expect_true(all(c("KOR", "JPN", "CHL", "CAN") %in% ot$partner_country))
  for (d in c("ADV_CUTOFF", "ADV_US_ONLY")) for (i in seq_len(nrow(ot))) {
    left <- if (d == "ADV_CUTOFF" && ot$capability_id[i] == "US_CAM_LFP") 1 - iron else 1
    expect_equal(pm_survival(data0, d, ot$capability_id[i], ot$delivery[i], ot$partner_country[i]), dlv * left, info = paste(d, ot$intervention_id[i]))
  }
  # existing allied trade and its pipeline growth are treated alike
  for (cid in data0$capabilities$capability_id) expect_equal(pm_survival(data0, "ADV_CUTOFF", cid, "partner"), pm_survival(data0, "ADV_CUTOFF", cid, "sourcing", "KOR"), info = cid)
})

test_that("US lithium cannot restore allied cathode lost to iron, and losses of two inputs are not multiplied", {
  skip_if_not(pm_solver_available())
  kt <- bc$baseline$central$cam_lfp$par[["2035"]]
  expect_equal(allied_cathode(data0), dlv * (1 - iron) * kt, tolerance = 1e-6)
  expect_equal(allied_cathode(set_lithium(data0, 1e4)), dlv * (1 - iron) * kt, tolerance = 1e-6)
  expect_equal(allied_cathode(set_lithium(data0, 0)), dlv * (1 - max(iron, li)) * kt, tolerance = 1e-6)
  expect_equal(allied_cathode(data0, "ADV_US_ONLY"), dlv * kt, tolerance = 1e-6)
})

test_that("when lithium is the scarcer input only the loss beyond iron sits on the lithium link", {
  skip_if_not(pm_solver_available())
  ov <- tempfile(fileext = ".yml"); writeLines("partner_china_share.1.cam_lfp_li: 0.70", ov)
  d <- rd(build(paste0("--override=", shQuote(normalizePath(ov, winslash = "/"))), "--tag=test")); kt <- bc$baseline$central$cam_lfp$par[["2035"]]
  expect_equal(d$chain_links$partner_china_share[d$chain_links$link_id == "CAML_LI"], 1 - (1 - 0.70) / (1 - iron), tolerance = 1e-6)
  expect_equal(allied_cathode(set_lithium(d, 0)), dlv * (1 - 0.70) * kt, tolerance = 1e-5)      # the larger loss, not both
  expect_equal(allied_cathode(set_lithium(d, 1e4)), dlv * (1 - iron) * kt, tolerance = 1e-5)    # lithium gives back its own part only
})

test_that("the case before_2026_12_28 rebuilds the old dataset, and changes nothing else", {
  z <- build("--case=before_2026_12_28"); tab <- function(dir, f) utils::read.csv(file.path(dir, f))
  expect_setequal(list.files(z), list.files(ds_dir))
  for (f in setdiff(list.files(ds_dir), c("disruptions.csv", "chain_links.csv", "interventions.csv"))) expect_equal(tab(z, f), tab(ds_dir, f), info = f)   # as numbers: the last digit written may differ between machines
  a <- tab(z, "interventions.csv"); b <- tab(ds_dir, "interventions.csv"); k <- c("n_tranches", "follows_max_total"); cm <- grepl("^CAML_DOM_CFD", a$intervention_id)
  expect_equal(a[, setdiff(names(a), k)], b[, setdiff(names(b), k)]); expect_equal(a[!cm, k], b[!cm, k])   # only the number of US LFP cathode plants moves
  expect_equal(a$n_tranches[cm], 12 - ifelse(is.na(a$follows_min_plants[cm]), 0, a$follows_min_plants[cm])); expect_true(all(a$follows_max_total[cm][-1] == 12))
  d <- utils::read.csv(file.path(z, "disruptions.csv")); l <- utils::read.csv(file.path(z, "chain_links.csv"))
  expect_equal(paste(d$disruption_id, d$capability_id, d$source_class, d$survival),
               c("ADV_CUTOFF * adversary 0", "ADV_CUTOFF * partner:KOR 0.9", "ADV_CUTOFF * partner:CAN 0.9", "ADV_CUTOFF US_PCAM partner 0.8", "ADV_CUTOFF US_PCAM sourcing 0.8",
                 "ADV_US_ONLY * adversary 0", "ADV_US_ONLY * embedded 1", "ADV_US_ONLY * partner:KOR 0.9", "ADV_US_ONLY * partner:CAN 0.9"))
  expect_equal(l$partner_china_share, c(0.7, 0.75, 0.9, 0.75, 0.25, 0.45, 0.6))
  old <- bc$settings_cases$before_2026_12_28$set; both <- unlist(unname(lapply(bc$settings_cases[c("cathode_iron_as_lithium", "delivery_rate_co_funded_only", "cathode_plant_limit_12", "nmc_cell_duty_gross")], `[[`, "set")), recursive = FALSE)
  expect_mapequal(old, both)
  expect_mapequal(bc$settings_cases$before_2026_12_23$set, c(old, bc$settings_cases$precursor_twice$set, bc$settings_cases$stockpile_undiscounted$set))
})

test_that("with the rate on contracts only, existing allied trade and its growth are not cut, and contracts are cut once", {
  d <- rd(build("--case=delivery_rate_contracts_only")); iv <- d$interventions; ot <- iv[iv$delivery %in% c("sourcing", "partner", "joint"), ]
  own <- function(cid) if (cid == "US_CAM_LFP") 1 - iron else 1
  for (i in seq_len(nrow(ot))) expect_equal(pm_survival(d, "ADV_CUTOFF", ot$capability_id[i], ot$delivery[i], ot$partner_country[i]),
    own(ot$capability_id[i]) * (if (ot$instruments[i] == "existing_policy") 1 else dlv), info = ot$intervention_id[i])
  for (cid in c("US_CAM_LFP", "US_CAM_NMC", "US_GRAPHITE")) expect_equal(pm_survival(d, "ADV_CUTOFF", cid, "partner"), own(cid), info = cid)
})

test_that("inputs added to the uncertainty runs leave every earlier draw as it was", {
  p <- bc$uncertainty$params; new <- vapply(p, function(x) grepl("cam_lfp_(iron|li)$", x$path), logical(1))
  expect_identical(which(new), length(p) - 1:0)
  expect_equal(pm_uncertainty_draws(p, 20, bc$uncertainty$seed)[, c(TRUE, !new)], pm_uncertainty_draws(p[!new], 20, bc$uncertainty$seed), ignore_attr = TRUE)
})

# ---- no limit on supported US LFP cathode plants
cathode_rows <- function(d) d$interventions[grepl("^CAML_DOM_CFD", d$interventions$intervention_id), ]
n_market <- bc$programmes$CAML_DOM_CFD$market_candidate_plants

test_that("the solver's bound on US LFP cathode plants is all of demand, and plants left to the market do not follow it", {
  x <- cathode_rows(data0); base <- x[x$intervention_id == "CAML_DOM_CFD", ]; cp <- data0$capabilities; i <- cp$capability_id == "US_CAM_LFP"
  need <- cp$demand_target[i] * max(1, cfg$dimensions$economic$demand_2035$demand_mult$US_CAM_LFP); out <- base$gross_capacity * base$additionality / base$ramp_years   # first year of production
  expect_identical(bc$programmes$CAML_DOM_CFD$max_plants, "demand")
  expect_gte(base$n_tranches * out, need); expect_lt((base$n_tranches - 1) * out, need)
  f <- x[grepl("_F[0-9]+$", x$intervention_id), ]; u <- x[grepl("_U[0-9]+$", x$intervention_id), ]
  expect_equal(f$n_tranches, base$n_tranches - f$follows_min_plants)
  expect_equal(u$n_tranches, n_market - u$follows_min_plants)
  expect_true(all(c(f$follows_max_total, u$follows_max_total) >= base$n_tranches + max(u$n_tranches)))   # the shared total cannot bind either
  for (id in setdiff(names(bc$programmes), "CAML_DOM_CFD")) expect_equal(data0$interventions$n_tranches[data0$interventions$intervention_id == id], bc$programmes[[id]]$max_plants, info = id)
})

test_that("twice as many plants allowed gives the same plan", {
  skip_if_not(pm_solver_available())
  d <- data0; iv <- d$interventions; k <- iv$intervention_id == "CAML_DOM_CFD"; f <- grepl("^CAML_DOM_CFD_F", iv$intervention_id); w <- grepl("^CAML_DOM_CFD_[FU]", iv$intervention_id); N <- iv$n_tranches[k]
  iv$n_tranches[k | f] <- iv$n_tranches[k | f] + N; iv$follows_max_total[w] <- iv$follows_max_total[w] + N; d$interventions <- iv
  for (s in c("CELLS50_2035", "CELLS50_2030")) {   # plants opening in 2030 are in their first year: the case that needs the most of them
    sc <- pm_compose_scenario(cfg, s); a <- pm_run(data0, sc, duals = FALSE); b <- pm_run(d, sc, duals = FALSE)
    expect_equal(c(a$status, b$status), c("optimal", "optimal"), info = s); expect_equal(b$results$totals$fiscal_pv, a$results$totals$fiscal_pv, tolerance = 1e-5, info = s)
  }
})

test_that("the bound follows demand, not the scale of the programme", {
  a <- cathode_rows(rd(build("--demand=net_zero"))); b <- cathode_rows(rd(build("--demand=net_zero", "--programme-scale=4")))
  expect_gt(a$n_tranches[1], cathode_rows(data0)$n_tranches[1]); expect_equal(b$n_tranches[1], a$n_tranches[1])
  u <- function(x) x[grepl("_U[0-9]+$", x$intervention_id), ]; expect_equal(u(b)$n_tranches, 4 * n_market - u(b)$follows_min_plants)
})

test_that("the bound stays finite where duties alone would build nearly every plant", {
  ov <- tempfile(fileext = ".yml"); writeLines("plants.cathode_lfp_us.price: 14000", ov)   # far above the plant's break-even price, before duty
  b <- cathode_rows(rd(build("--trade=excess_capacity", paste0("--override=", shQuote(normalizePath(ov, winslash = "/"))), "--tag=test"))); b <- b[b$intervention_id == "CAML_DOM_CFD", ]
  need <- data0$capabilities$demand_target[data0$capabilities$capability_id == "US_CAM_LFP"]
  expect_lt(b$additionality, 0.01); expect_true(is.finite(b$n_tranches)); expect_lte(b$n_tranches, ceiling(2 * need * b$ramp_years / (b$gross_capacity * 0.01)))
})

test_that("a programme without a limit must say how many plants the market might build", {
  ov <- tempfile(fileext = ".yml"); writeLines("programmes.LI_DOM_CFD.max_plants: demand", ov); a <- paste0("--override=", shQuote(normalizePath(ov, winslash = "/")))
  expect_error(build(a, "--tag=test"), "market_candidate_plants")
  writeLines(c("programmes.LI_DOM_CFD.max_plants: demand", "programmes.LI_DOM_CFD.market_candidate_plants: 8"), ov)
  x <- rd(build(a, "--tag=test"))$interventions; x <- x[x$intervention_id == "LI_DOM_CFD", ]
  need <- max(data0$capabilities$demand_target[data0$capabilities$capability_id == "US_LI_CHEM"] * c(1, cfg$dimensions$economic$demand_2035$demand_mult$US_LI_CHEM))
  expect_equal(x$n_tranches, ceiling(need * x$ramp_years / (x$gross_capacity * x$additionality)))
})

# ---- duty revenue
test_that("NMC cells that market-built US plants replace pay no duty, and the plant limit does not touch the market's response", {
  now <- build("--trade=current"); old <- build("--trade=current", "--case=before_2026_12_28")
  op <- function(z) { x <- utils::read.csv(file.path(z, "outcome_params.csv")); function(k) x$value[x$key == k] }
  mt <- function(z) { d <- file.path(dirname(dirname(dirname(z))), "outputs/portfolio/pilot_us/battery_chain"); utils::read.csv(list.files(d, "^trade_market_response_", full.names = TRUE)) }
  m <- mt(now); expect_equal(m, mt(old)); q <- m[m$programme == "CELLN_DOM_CFD", ]
  expect_gt(q$market_response, 0); expect_lte(q$market_response, q$import_gap_2035)
  a <- op(now); b <- op(old)
  expect_equal(a("trade_revenue_2035_cells_nmc") / b("trade_revenue_2035_cells_nmc"), 1 - q$market_response / q$import_gap_2035, tolerance = 1e-6)
  expect_gte(a("trade_revenue_2035_cells_nmc"), 0); expect_lt(a("trade_revenue_pv_usd_m"), b("trade_revenue_pv_usd_m"))
  expect_equal(a("trade_revenue_2035_cells_lfp"), b("trade_revenue_2035_cells_lfp"))
})
