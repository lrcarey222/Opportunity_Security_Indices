# Portfolio allocation model: assemble the graphite pilot DATASET (model schema) from the graphite inputs and plant
# economics, so the optimiser can cost trusted-supply floors. Each package is a programme of plants: tranche 1 is the
# first plant, tranche k the k-th. Without learning all plants cost the same; with learning the k-th plant's capex and
# variable opex are the first plant's x k^b, and its strike, support cost and resource cost are recomputed
# (tranche_cost_mult, read by pm_profile; plants are then whole and built in order).
#
# Reads config/portfolio/pilot_us/graphite_plants.yml and graphite_demand outputs from scripts/57.
# Writes config/portfolio/pilot_graphite_<price>[_nat<N>][_learn-<case>][_allied-<case>]/ (GENERATED: rerun, don't edit).
# Units: kt/yr capacity, US$m.
#
# Usage: Rscript scripts/59_build_portfolio_graphite_dataset.R [--price=china_parity|protected_premium|high_premium]
#          [--nat=4] [--learning=none|central|high] [--allied=none|low|central|high]
#   --allied=none keeps the base allied option (offtake reservation, 80 kt at $1,500/t) and adds no co-investment;
#   low/central/high allied DEMAND adds US co-funded allied plants and sets the US share of their output and the offtake cap.

repo_root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  starts <- c(if (length(fa)) dirname(sub("^--file=", "", fa[1])), getwd())
  for (start in starts) {
    d <- normalizePath(start, winslash = "/", mustWork = FALSE)
    repeat { if (dir.exists(file.path(d, "R", "portfolio"))) return(d); if (dirname(d) == d) break; d <- dirname(d) }
  }
  stop("Cannot find the repo root (a folder holding R/portfolio).")
})
for (f in sort(list.files(file.path(repo_root, "R", "portfolio"), "\\.R$", full.names = TRUE))) source(f)
opt <- function(name, default) {
  a <- grep(paste0("^--", name, "="), commandArgs(trailingOnly = TRUE), value = TRUE)
  if (length(a)) sub(paste0("^--", name, "="), "", a[1]) else default
}
price_scn <- opt("price", "china_parity"); nat_max_plants <- as.integer(opt("nat", "4"))   # [J] trusted flake caps natural AAM (~24 kt/plant)
learn_case <- opt("learning", "none"); allied_case <- opt("allied", "none")
pc <- yaml::read_yaml(file.path(repo_root, "config", "portfolio", "pilot_us", "graphite_plants.yml"))
lc <- pc$learning_cases[[learn_case]]; if (is.null(lc)) stop("unknown learning case ", learn_case)
gd <- file.path(repo_root, "outputs", "portfolio", "pilot_us", "graphite")
dem <- utils::read.csv(file.path(gd, "graphite_demand_paths.csv"))
cand <- utils::read.csv(file.path(gd, "us_graphite_import_split_2024.csv"))
market <- pc$price_scenarios[[price_scn]]; social <- pc$price_scenarios[[pc$social_price_scenario]]
# competitiveness: a US plant counts if its unsupported break-even (project NPV at WACC = 0) is within the margin of the market price
comp_margin <- pc$competitiveness$margin %||% NA_real_
comp_of <- function(p) if (is.na(comp_margin)) 0 else { be <- pm_breakeven_price(p, list()); as.numeric(is.finite(be) && be <= (1 + comp_margin) * market) }
suffix <- paste0(if (nat_max_plants != 4) paste0("_nat", nat_max_plants) else "", if (learn_case != "none") paste0("_learn-", learn_case) else "",
                 if (allied_case != "none") paste0("_allied-", allied_case) else "")
out_dir <- file.path(repo_root, "config", "portfolio", paste0("pilot_graphite_", price_scn, suffix))
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# --- capability: demand = 2030 central (2035 via demand_mult in scenarios) --------------------------------------------
d30 <- dem$graphite_demand_t[dem$year == 2030 & dem$case == "central"] / 1000
partner_imports <- sum(cand$tonnes[cand$cmd_code == "all" & cand$partner_class == "partner"]) / 1000
dom <- 14.7                                                       # IEA CM 2026 US battery-grade supply 2030 (kt)
caps <- data.frame(capability_id = "US_GRAPHITE", label = "Battery-grade graphite (US cell-plant anode feedstock)", family = "battery_materials",
                   tech_id = "Batteries", stage_id = "Refining", aib_posture = "secure", strategic_choice = "secure", unit = "kt/yr",
                   evidence_quality = "medium", param_status = "estimated", source_ids = "EV-BATPAC6;EV-GCIM-CAP;EV-COMTRADE-GRA;EV-IEA-CM2026",
                   demand_target = round(d30, 1), baseline_domestic = dom, baseline_partner = round(partner_imports, 1),
                   baseline_adversary = round(max(0, d30 - dom - partner_imports), 1), demand_sensitive = TRUE)

# --- plant helpers ---------------------------------------------------------------------------------------------------
# cross_plant = FALSE for allied plants: learning-by-doing abroad builds the partner's capability, not the US's
with_learning <- function(plant, k = 1, cross_plant = TRUE) {
  m <- if (cross_plant) k^lc$b else 1
  utils::modifyList(plant, list(capex = plant$capex * m, var_cost = plant$var_cost * m,
                                opex_learning_annual = lc$opex_learning_annual, opex_learning_years = lc$opex_learning_years))
}
cfd_strike <- function(p, lpo, cfp) {
  pfun <- function(s) pm_derive_intervention(p, utils::modifyList(lpo, list(offtake_share = 1, offtake_price = s, floor_years = 15)), cfp,
                                             resp = pc$response, credit = list(observed_rate = 0.078), social_price = social)$p_invest_policy - 0.9
  stats::uniroot(pfun, c(market, 4 * p$var_cost + 20000), tol = 1)$root
}
# One plant's numbers under a policy. us_share scales the federal cost (co-funded plants), offtake_share the US-secured output.
plant_numbers <- function(p, pol, cf_pol, credit = list(), us_share = 1, offtake_share = 1, us_45x = TRUE) {
  d <- pm_derive_intervention(p, pol, cf_pol, social_rate = 0.03, resp = pc$response, credit = credit, social_price = social)
  out_t <- pm_project_cashflows(p, pol)$output
  off <- pol$offtake_share %||% 0; strike <- pol$offtake_price %||% 0
  cfd_m <- if (off > 0) max(0, strike - market) * out_t * off * d$p_invest_policy / 1e6 else 0
  tax_m <- if (us_45x) (pol$production_incentive %||% 0) * out_t * d$p_invest_policy / 1e6 else 0   # 45X rate from the package (current law)
  disc15 <- sum(1.03^-(1:15)); disc6 <- sum(1.03^-seq_len(pc$packages$counterfactual$incentive_years))
  list(d = d, out_t = out_t, strike = if (off > 0) strike else NA,
       gross_capacity = out_t * d$p_invest_policy * offtake_share / 1000,
       grant = us_share * d$grant / 1e6, loan_face = us_share * d$loan_face / 1e6, credit_subsidy_rate = d$credit_subsidy_rate,
       cfd = us_share * cfd_m, tax = us_share * tax_m,
       resource = us_share * max(0, -d$net_national_value_pv) / 1e6,
       inv = if (us_45x) d$p_invest_policy * p$capex / 1e6 else 0,                                   # expected US plant investment ($m)
       inv_private = if (us_45x) max(0, d$p_invest_policy * p$capex - d$loan_face - d$grant) / 1e6 else 0,
       fiscal_pv_proxy = us_share * (d$grant / 1e6 + d$loan_face / 1e6 * d$credit_subsidy_rate + cfd_m * disc15 + tax_m * disc6))
}
row_from <- function(id, label, n, extra = list()) {
  row <- list(
    intervention_id = id, label = label, capability_id = "US_GRAPHITE", project_id = "", action = "add", instruments = "",
    delivery = "domestic", partner_country = "", strategic_objective = "resilience", market_failure = "security externality; learning",
    barrier = "unit-cost gap vs China (break-even above import parity)", geography = "US", institution = "DOE_LPO",
    authority = "Title 17 / ATVM loan; CfD needs new authority (verify)", authority_status = "existing", exclusive_group = "",
    evidence_quality = "low", param_status = "estimated", source_ids = "EV-NVX-2024;EV-SYR-VIDALIA;EV-JUDG-GRAPLANT",
    review_exit = "exit when unsupported break-even falls below import parity", earliest_start = 2027,
    lead_time_years = 3, ramp_years = 3, life_years = 20, support_years = 6,
    gross_capacity = n$gross_capacity, additionality = n$d$additionality, additionality_low = NA, additionality_high = NA,
    grant = n$grant, equity_gross = 0, equity_recovery_rate = 0, loan_face = n$loan_face, credit_subsidy_rate = n$credit_subsidy_rate,
    guarantee_exposure = 0, expected_loss_rate = 0, production_incentive_annual = 0, price_floor_expected_annual = 0, price_floor_tail_annual = 0,
    tax_expenditure_annual = n$tax, procurement_incremental_annual = n$cfd, admin_annual = 1, tariff_revenue_annual = 0,
    econ_benefit_pv = 0, resource_cost_pv = n$resource, emissions_mt = 0, jobs = 0, afford_pv = 0, competitive_share = 0, competitive_by_tranche = "",
    partner_benefit_pv = NA, partner_fiscal_pv = NA, partner_outside_pv = NA, partner_credibility = NA,
    n_tranches = 15, tranche_decay = 1, institution_load = 1, learning = TRUE, tranche_cost_mult = "",
    tax_years = pc$packages$counterfactual$incentive_years,   # 45X runs for its own years, not the CfD's 15
    investment = n$inv %||% 0, investment_private = n$inv_private %||% 0, investment_mult = "",
    p_invest = n$d$p_invest_policy, p_invest_counterfactual = n$d$p_invest_counterfactual, strike_usd_t = n$strike)
  utils::modifyList(row, extra)
}
# CfD programme with learning across its plants: strike and costs recomputed for each plant k.
cfd_programme <- function(id, label_fmt, plant0, n_max, lpo_fun, cfp_fun, us_share = 1, offtake_share = 1, us_45x = TRUE, extra = list(),
                          cross_plant = TRUE) {
  nums <- lapply(seq_len(n_max), function(k) {
    p <- utils::modifyList(with_learning(plant0, k, cross_plant), list(price = market))
    lpo <- lpo_fun(p); cfp <- cfp_fun(p); s <- cfd_strike(p, lpo, cfp)
    plant_numbers(p, utils::modifyList(lpo, list(offtake_share = 1, offtake_price = s, floor_years = 15)), cfp,
                  credit = list(observed_rate = 0.078), us_share = us_share, offtake_share = offtake_share, us_45x = us_45x)
  })
  n1 <- nums[[1]]
  comp <- if (us_45x) vapply(seq_len(n_max), function(k) comp_of(utils::modifyList(with_learning(plant0, k, cross_plant), list(price = market))), numeric(1)) else rep(0, n_max)
  mult <- vapply(nums, function(x) x$fiscal_pv_proxy / n1$fiscal_pv_proxy, numeric(1))
  imult <- vapply(nums, function(x) if (n1$inv > 0) x$inv / n1$inv else 1, numeric(1))
  row_from(id, sprintf(label_fmt, format(round(n1$strike), big.mark = ","), if (n_max > 1) sprintf("; plant %d strike $%s/t", n_max, format(round(nums[[n_max]]$strike), big.mark = ",")) else ""),
           n1, utils::modifyList(list(instruments = "loan;contract_for_difference;production_incentive", authority_status = "incremental",
                                      lead_time_years = plant0$build_years, life_years = plant0$life, support_years = 15, n_tranches = n_max,
                                      tranche_cost_mult = if (lc$b != 0 && cross_plant) paste(sprintf("%.4f", mult), collapse = ";") else "",
                                      investment_mult = if (any(abs(imult - 1) > 1e-9)) paste(sprintf("%.4f", imult), collapse = ";") else "",
                                      competitive_share = comp[1], competitive_by_tranche = if (n_max > 1) paste(sprintf("%g", comp), collapse = ";") else ""), extra))
}

rows <- list()
for (pl in c("synthetic_us", "natural_us")) {
  plant <- with_learning(pc$plants[[pl]], 1); short <- if (pl == "synthetic_us") "SYN" else "NAT"
  cfp_fun <- function(p) pm_package_policy(pc$packages$counterfactual, p)
  lpo_fun <- function(p) pm_package_policy(pc$packages$US_GRA_LPO, p)
  p1 <- utils::modifyList(plant, list(price = market))
  rows[[length(rows) + 1]] <- row_from(paste0("GRA_", short, "_LPO"), paste(plant$label, "- DOE loan + 45X"),
                                       plant_numbers(p1, lpo_fun(p1), cfp_fun(p1), credit = list(observed_rate = 0.078)),
                                       list(instruments = "loan;production_incentive", exclusive_group = paste0("graphite_", pl), lead_time_years = plant$build_years,
                                            competitive_share = comp_of(p1)))
  rows[[length(rows) + 1]] <- row_from(paste0("GRA_", short, "_GRANT"), paste(plant$label, "- 30% grant + 45X"),
                                       plant_numbers(p1, pm_package_policy(pc$packages$US_GRA_GRANT, p1), cfp_fun(p1)),
                                       list(instruments = "grant;production_incentive", exclusive_group = paste0("graphite_", pl), lead_time_years = plant$build_years,
                                            competitive_share = comp_of(p1)))
  rows[[length(rows) + 1]] <- cfd_programme(paste0("GRA_", short, "_CFD"), paste(plant$label, "- DOE loan + 15-yr CfD at $%s/t + 45X%s"),
                                            pc$plants[[pl]], if (pl == "natural_us") nat_max_plants else 15, lpo_fun, cfp_fun,
                                            extra = list(exclusive_group = paste0("graphite_", pl)))
}
# Allied offtake of existing partner output. Base (--allied=none): 80 kt at $1,500/t [J, original assumption]. With an
# access case: cap and premium from allied_graphite_balance.csv-based config; a late tranche becomes available from 2032.
ad <- if (allied_case != "none") pc$allied_jv$demand_scenarios[[allied_case]] else list(us_offtake_share = NA, offtake_cap_kt = 80, offtake_cap_late_kt = 0, offtake_premium = 1500)
offtake_row <- function(id, cap_kt, earliest, label) utils::modifyList(rows[[1]], list(
  intervention_id = id, label = label, delivery = "sourcing", partner_country = "JPN", institution = "DOD_DPA",
  authority = "DPA Title III purchase commitments (verify)", authority_status = "existing", instruments = "offtake", exclusive_group = "",
  earliest_start = earliest, lead_time_years = 1, ramp_years = 1, life_years = 10, support_years = 10,
  gross_capacity = min(10, cap_kt), additionality = 1, grant = 0, loan_face = 0, credit_subsidy_rate = 0, tax_expenditure_annual = 0,
  procurement_incremental_annual = min(10, cap_kt) * ad$offtake_premium / 1000, resource_cost_pv = min(10, cap_kt) * ad$offtake_premium / 1000 * 8,
  investment = 0, investment_private = 0, investment_mult = "", jobs = 0, emissions_mt = 0, competitive_share = 0, competitive_by_tranche = "",
  n_tranches = max(1, ceiling(cap_kt / 10)), tranche_decay = 1, learning = FALSE, tranche_cost_mult = "", source_ids = "EV-IEA-CM2026;EV-ALLIED-BAL;EV-NMG-2025",
  param_status = if (allied_case == "none") "illustrative" else "estimated", p_invest = 1, p_invest_counterfactual = 0, strike_usd_t = NA,
  review_exit = "allied surplus: outputs/portfolio/pilot_us/graphite/allied_graphite_balance.csv"))
if (ad$offtake_cap_kt > 0) rows[[length(rows) + 1]] <- offtake_row("GRA_ALLY_OFFTAKE", ad$offtake_cap_kt, 2027,
  sprintf("Allied anode offtake (existing JPN/KOR/EU output), up to %g kt at $%s/t premium", ad$offtake_cap_kt, format(ad$offtake_premium, big.mark = ",")))
if (ad$offtake_cap_late_kt > 0) rows[[length(rows) + 1]] <- offtake_row("GRA_ALLY_OFFTAKE_LATE", ad$offtake_cap_late_kt, 2031,
  sprintf("Allied anode offtake, further %g kt available from 2032 as allied supply grows", ad$offtake_cap_late_kt))
# Allied co-investment: new partner plants, US pays us_funding_share of support, receives us_offtake_share of output.
disr <- data.frame(disruption_id = "ADV_CUTOFF", capability_id = "*", source_class = "adversary", survival = 0, note = "China supply cut off")
if (allied_case != "none") {
  aj <- pc$allied_jv
  for (nm in names(aj$plants)) {
    jp <- aj$plants[[nm]]; base <- pc$plants[[jp$base]]
    plant0 <- utils::modifyList(base, list(capex = base$capex * jp$capex_mult, var_cost = base$var_cost * jp$var_cost_mult, build_years = jp$build_years, label = jp$label))
    nolocal <- function(p) list(production_incentive = 0)                         # no US 45X abroad
    lpo_abroad <- function(p) { x <- pm_package_policy(pc$packages$US_GRA_LPO, p); x$production_incentive <- 0; x$incentive_years <- 0; x }
    rows[[length(rows) + 1]] <- cfd_programme(paste0("GRA_ALLY_JV_", if (grepl("synthetic", nm)) "SYN" else "NAT"),
      paste(jp$label, "- partner-financed loan + 15-yr CfD at $%s/t (US share of support and output)%s"), plant0, jp$max_plants, lpo_abroad, nolocal,
      us_share = aj$us_funding_share, offtake_share = ad$us_offtake_share, us_45x = FALSE, cross_plant = FALSE,
      extra = list(delivery = "partner", partner_country = jp$partner, institution = "DOS_DFC", authority = "DFC equity/loan + co-funded CfD (new authority, verify)",
                   authority_status = "incremental", exclusive_group = paste0("graphite_jv_", nm), param_status = "illustrative",
                   source_ids = "EV-JUDG-GRAPLANT", geography = jp$partner))
    disr <- rbind(disr, data.frame(disruption_id = "ADV_CUTOFF", capability_id = "*", source_class = paste0("partner:", jp$partner),
                                   survival = aj$crisis_survival, note = "share of US-contracted allied output delivered in a crisis [J]"))
  }
}
iv <- do.call(rbind, lapply(rows, as.data.frame))
detail <- iv[, c("intervention_id", "label", "p_invest", "p_invest_counterfactual", "strike_usd_t", "gross_capacity", "loan_face",
                 "procurement_incremental_annual", "tax_expenditure_annual", "resource_cost_pv", "n_tranches", "tranche_cost_mult")]
iv <- iv[, setdiff(names(iv), c("p_invest", "p_invest_counterfactual", "strike_usd_t"))]

tabs <- list(
  capabilities = caps, interventions = iv, disruptions = disr,
  institutions = data.frame(institution_id = "DOE_LPO", env = "*", max_new_starts = 3, max_load = NA),
  interactions = pm_empty_table("interactions"), prerequisites = pm_empty_table("prerequisites"), gateways = pm_empty_table("gateways"),
  resources = pm_empty_table("resources"), resource_use = pm_empty_table("resource_use"), compacts = pm_empty_table("compacts"))
probs <- pm_validate(pm_coerce(tabs)); if (nrow(probs)) { print(probs); stop("graphite dataset fails validation") }
for (n in names(tabs)) utils::write.csv(tabs[[n]], file.path(out_dir, paste0(n, ".csv")), row.names = FALSE, na = "")
utils::write.csv(detail, file.path(gd, paste0("graphite_dataset_packages_", basename(out_dir), ".csv")), row.names = FALSE, na = "")
print(detail[, c("intervention_id", "strike_usd_t", "gross_capacity", "procurement_incremental_annual", "n_tranches")], digits = 3)
cat("Wrote graphite dataset to", out_dir, "\n")
