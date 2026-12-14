# Portfolio model input extractors (R/portfolio/pm_inputs.R). Pure functions on small fixtures; no solver needed.

pmi_root <- function() normalizePath(test_path("..", ".."), winslash = "/", mustWork = TRUE)
source(file.path(pmi_root(), "R", "portfolio", "pm_inputs.R"), local = FALSE)

test_that("credit subsidy table de-duplicates cell splits, sums modifications and drops placeholders", {
  aw <- data.frame(
    award_key = c("A", "A", "A", "B", "C", "D"), pull_id = "loans_doe", program = c("ATVM", "ATVM", "ATVM", "ATVM", "ATVM", "ATVM"),
    recipient_name = c("Anode Co", "Anode Co", "Anode Co", "Cell Co", "Stub", "Old"), fiscal_year = c("2025", "2025", "2026", "2024", "2023", "2022"),
    loan_face_value = c("100000000", "100000000", "20000000", "50000000", "0.5", "40000000"),
    loan_subsidy_cost = c("8000000", "8000000", "1000000", "1000000", "0.5", "4000000"),
    superseded = c("FALSE", "FALSE", "FALSE", "FALSE", "FALSE", "TRUE"),
    tech = c("Batteries", "Batteries", "Batteries", "Batteries", "Batteries", "Batteries"),
    stage = c("Refining", "Components", "Refining", "Assembly", "Refining", "Refining"), stringsAsFactors = FALSE)
  t <- pm_credit_subsidy_table(aw)
  expect_setequal(t$award_key, c("A", "B"))                    # placeholder and superseded rows dropped
  a <- t[t$award_key == "A", ]
  expect_equal(a$face_usd, 120e6); expect_equal(a$subsidy_usd, 9e6)   # split row counted once, modification added
  expect_equal(a$subsidy_rate, 0.075); expect_true(a$battery_refining); expect_equal(a$first_fy, 2025)
  s <- pm_credit_subsidy_summary(t)
  expect_equal(s$n_loans, 2); expect_equal(s$weighted_rate, 10e6 / 170e6)
})

test_that("GCIM capacity sums sub-rows by status and keeps announced out of existing", {
  cap <- data.frame(Country = "US", Technology = "Critical Minerals", Product = "Graphite",
                    Category = c("Current operational capacity", "Current operational capacity", "Operational yet to come online",
                                 "Under construction - anticipated capacity", "Announced - anticipated capacity"),
                    Value = c(100, 50, 25, 200, 999))
  g <- pm_gcim_capacity(cap, "Graphite")
  expect_equal(g$existing_operational, 150); expect_equal(g$existing_total, 175)
  expect_equal(g$committed_under_construction, 200); expect_equal(g$announced, 999)
  expect_equal(nrow(pm_gcim_capacity(cap, "Graphite", countries = "China")), 0)
})

test_that("AIB coverage reports the range across variant rows and the supply-lost share", {
  st <- data.frame(node_id = "n1", shock_id = "china_100", scenario = "reallocation", supply_constraint = "production_constrained",
                   demand_scope = "coalition", demand_usd = "100", lost_usd = "60", static_coverage = "0.4",
                   existing_coverage = c("0.41", "0.45"), optimized_coverage = c("0.41", "0.46"), residual_gap_usd = c("59", "54"),
                   baseline_largest_supplier = "CHN", baseline_largest_share = "0.6", data_quality = "ok")
  c <- pm_aib_coverage(st, "n1")
  expect_equal(c$supply_lost_share, 0.6); expect_equal(c$existing_coverage_min, 0.41); expect_equal(c$existing_coverage_max, 0.45)
  expect_equal(c$n_variant_rows, 2)
})

test_that("evidence priors mark absent and empty parameters as not populated", {
  reg <- data.frame(parameter_id = c("P-a", "P-b"), mechanism = "", central_estimate = c("1.2", ""), lower_bound = "", upper_bound = "",
                    model_units = "", source_estimate_ids = "", transferability_limitations = "", calibration_status = "", human_approval_status = "")
  p <- pm_evidence_priors(reg, c("P-a", "P-b", "P-c"))
  expect_equal(p$populated[p$parameter_id == "P-a"], TRUE)
  expect_equal(p$populated[p$parameter_id == "P-b"], FALSE)
  expect_equal(p$calibration_status[p$parameter_id == "P-c"], "absent")
})

test_that("graphite candidates never fill demand or additionality", {
  loans <- data.frame(recipient = "NOVONIX X", battery_refining = TRUE, subsidy_rate = 0.078)
  progs <- data.frame(program = "ATVM", weighted_rate = 0.12, p10_rate = 0.01, p90_rate = 0.12, n_loans = 5, face_usd = 1e9)
  c <- pm_graphite_candidates(loans, progs)
  expect_true(all(is.na(c$value[c$field %in% c("demand_target", "additionality")])))
  expect_equal(c$status[c$field == "demand_target"], "gap")
})

test_that("graphite demand paths multiply capacity, utilisation and intensity, and order low <= central <= high", {
  cells <- data.frame(existing_operational = 60, existing_total = 100, committed_under_construction = 200, announced = 50)
  cfg <- list(intensity_t_per_gwh = list(low = 800, central = 1000, high = 1100), utilization = list(low = 0.5, central = 0.65, high = 0.8),
              pipeline_completion = list(`2030` = list(low = list(existing = 1, committed_under_construction = 0.5, announced = 0),
                                                       central = list(existing = 1, committed_under_construction = 0.75, announced = 0.1),
                                                       high = list(existing = 1, committed_under_construction = 1, announced = 0.5))))
  d <- pm_graphite_demand(cells, cfg, years = c("2025", "2030"))
  expect_equal(d$graphite_demand_t[d$year == 2025 & d$case == "central"], 60 * 0.65 * 1000)   # only operating plants in the base year
  expect_equal(d$graphite_demand_t[d$year == 2030 & d$case == "high"], (100 + 200 + 25) * 0.8 * 1100)
  for (y in c(2025, 2030)) expect_true(all(diff(d$graphite_demand_t[d$year == y][match(c("low", "central", "high"), d$case[d$year == y])]) >= 0))
  c <- pm_graphite_candidates(data.frame(recipient = character(0), battery_refining = logical(0), subsidy_rate = numeric(0)),
                              data.frame(program = character(0)), demand = d)
  expect_match(c$value[c$field == "demand_target 2030 (US cell-plant anode feedstock)"], "^\\d+ \\(low \\d+, high \\d+\\)$")
})

test_that("import origin shares use net weight, drop World rows and classify the adversary", {
  tr <- data.frame(reporter_iso = "USA", flow_code = "M", ref_year = "2024", cmd_code = c("380110", "380110", "380110", "250410"),
                   partner_iso = c("CHN", "KOR", "W00", "CHN"), net_wgt = c("3000", "1000", "4000", "NA"), qty = c("3000", "1000", "4000", "2000"),
                   primary_value = c("6", "4", "10", "1"))
  o <- pm_us_import_origin(tr, c("380110", "250410"), 2024)
  expect_false("W00" %in% o$partner_iso)
  expect_equal(o$share_t[o$cmd_code == "380110" & o$partner_iso == "CHN"], 0.75)
  expect_equal(o$tonnes[o$cmd_code == "250410"], 2)                    # falls back to qty when net weight is missing
  s <- pm_import_split(o)
  expect_equal(s$share_t[s$cmd_code == "all" & s$partner_class == "adversary"], 5 / 6)
})

test_that("chemistry-weighted intensity is used only when both chemistry values are present", {
  cfg <- list(intensity_t_per_gwh = list(low = 800, central = 1000, high = 1100), chemistry = list(us_nickel_share_2025 = 0.8, nmc_t_per_gwh = NULL, lfp_t_per_gwh = NULL))
  expect_equal(pm_graphite_intensity(cfg, "high"), 1100)
  cfg$chemistry$nmc_t_per_gwh <- 900; cfg$chemistry$lfp_t_per_gwh <- 1400
  expect_equal(pm_graphite_intensity(cfg, "central"), 0.8 * 900 + 0.2 * 1400)
  expect_equal(pm_graphite_intensity(cfg, "low"), (0.8 * 900 + 0.2 * 1400) * 0.8)
})

test_that("IEA supply block parser finds the year header and stops at the top-3 row", {
  sh <- data.frame(a = c("", "", "Graphite - Battery grade", "Japan", "Korea", "Top 3 share"),
                   b = c("", "2025", "", "68.5", "5.2", "0.9"), c = c("", "2030", "", "149", "10.4", "0.9"),
                   d = c("", "2035", "", "163", "11.1", "0.9"), e = c("", "2040", "", "165", "11.1", "0.9"))
  x <- pm_iea_supply_block(sh, "Graphite - Battery grade")
  expect_equal(sort(unique(x$country)), c("Japan", "Korea"))
  expect_equal(x$supply_kt[x$country == "Japan" & x$year == 2030], 149)
})

test_that("partner balance: own demand, surplus and the US pro-rata increment", {
  cells <- data.frame(Country = c("Japan", "Hungary"), existing_total = c(10, 100), committed_under_construction = c(0, 0), announced = c(0, 0))
  iea <- data.frame(country = c("Japan", "Germany", "Indonesia"), year = 2030, supply_kt = c(60, 10, 90))
  b <- pm_partner_balance(cells, iea, groups = c(Japan = "Japan", Hungary = "EU"), supply_groups = c(Japan = "Japan", Germany = "EU"),
                          util = 0.5, completion = list(committed_under_construction = 1, announced = 0), intensity_t_gwh = 1000,
                          us_demand_kt = 55, us_existing_partner_kt = 20, year = 2030)
  expect_equal(b$allied_demand_kt, 55)                 # (10 + 100) GWh x 0.5 x 1 kt/GWh; Indonesia not trusted
  expect_equal(b$allied_supply_kt, 70)
  expect_equal(b$us_prorata_claim_kt, 35)              # 55 / (55 + 55) x 70
  expect_equal(b$us_prorata_increment_kt, 15)
  expect_equal(b$largest_surplus_group, "Japan")
})
