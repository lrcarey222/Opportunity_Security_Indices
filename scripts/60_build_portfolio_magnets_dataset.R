# Portfolio allocation model: rare-earth permanent magnets (NdFeB) pilot dataset, US_REE_MAG.
# Same pipeline as graphite (scripts/57-59): inputs -> plant economics -> model dataset. Inputs and judgements are in
# config/portfolio/pilot_us/magnet_plants.yml ([S]/[D]/[J] tags). Writes:
#   outputs/portfolio/pilot_us/magnets/: us_magnet_imports_by_origin_2024.csv, us_magnet_import_split_2024.csv,
#                                        magnet_demand.csv, magnet_package_economics.csv, magnet_dataset_packages.csv
#   config/portfolio/pilot_magnets[_learn-<case>]/  (GENERATED model dataset; rerun, don't edit)
#
# Usage: Rscript scripts/60_build_portfolio_magnets_dataset.R [--learning=none|central] [--demand=low|central|high] [--basis=direct|consumption]
#          [--completion=low|central|high]   (completion of the committed DoD-MP and e-VAC capacity)
# Environment: OPSI_PM_TRADE_FILE  Comtrade dyad file with US imports by partner (e.g. a worktree's
#              data/raw/comtrade_energy_dyads_all.csv); the imports table is skipped if unset or missing.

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
opt <- function(name, default) { a <- grep(paste0("^--", name, "="), commandArgs(trailingOnly = TRUE), value = TRUE); if (length(a)) sub(paste0("^--", name, "="), "", a[1]) else default }
learn <- opt("learning", "central"); case <- opt("demand", "central"); comp_case <- opt("completion", "central"); basis <- opt("basis", "direct")
mc <- yaml::read_yaml(file.path(repo_root, "config", "portfolio", "pilot_us", "magnet_plants.yml"))
od <- file.path(repo_root, "outputs", "portfolio", "pilot_us", "magnets"); dir.create(od, recursive = TRUE, showWarnings = FALSE)
wcsv <- function(x, name) utils::write.csv(x, file.path(od, name), row.names = FALSE, na = "")
out_dir <- file.path(repo_root, "config", "portfolio", paste0("pilot_magnets", if (learn != "central") paste0("_learn-", learn) else "",
                                                         if (case != "central") paste0("_demand-", case) else "", if (comp_case != "central") paste0("_completion-", comp_case) else "",
                                                         if (basis != "direct") paste0("_basis-", basis) else ""))
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
lc <- if (learn == "none") list(b = 0, opex_learning_annual = 0, opex_learning_years = 0) else mc$learning

# --- imports by origin (repo Comtrade pull) ---------------------------------------------------------------------------
tf <- Sys.getenv("OPSI_PM_TRADE_FILE", "")
if (nzchar(tf) && file.exists(tf)) {
  tr <- utils::read.csv(tf, colClasses = "character", na.strings = character(0))
  tr <- tr[tr$reporter_iso == "USA" & tr$cmd_code %in% c("850511", "284690", "280530"), ]
  o <- pm_us_import_origin(tr, c("850511", "284690", "280530"), 2024)
  wcsv(o, "us_magnet_imports_by_origin_2024.csv"); wcsv(pm_import_split(o), "us_magnet_import_split_2024.csv")
}

# --- demand and baseline ------------------------------------------------------------------------------------------------
dm <- mc$demand
base_by_case <- if (basis == "consumption") dm$consumption_basis$global_magnets_kt_2025 * unlist(dm$consumption_basis$us_share)[c("low", "central", "high")] else
  dm$base_kt_2024 * unlist(dm$ndfeb_share_of_hs850511)[c("low", "central", "high")]
dem <- do.call(rbind, lapply(c("2030", "2035"), function(y) data.frame(year = as.integer(y), case = c("low", "central", "high"), basis = basis,
  demand_kt = base_by_case * unlist(dm$growth[[y]])[c("low", "central", "high")])))
wcsv(dem, paste0("magnet_demand", if (basis != "direct") paste0("_", basis) else "", ".csv"))
d30 <- dem$demand_kt[dem$year == 2030 & dem$case == case]; d35 <- dem$demand_kt[dem$year == 2035 & dem$case == case]
caps <- data.frame(capability_id = "US_REE_MAG", label = "NdFeB permanent magnets (US direct magnet use)", family = "rare_earth_magnets",
                   tech_id = "Electric Vehicles", stage_id = "Components", aib_posture = "secure", strategic_choice = "secure", unit = "kt/yr",
                   evidence_quality = "low", param_status = "estimated", source_ids = "EV-COMTRADE-MAG;EV-IEA-CM2026;EV-JUDG-MAG",
                   demand_target = round(d30, 2), baseline_domestic = dm$domestic_existing_kt, baseline_partner = dm$partner_imports_kt_2024,
                   baseline_adversary = round(max(0, d30 - dm$domestic_existing_kt - dm$partner_imports_kt_2024), 2), demand_sensitive = TRUE)

# --- plant economics and package rows ---------------------------------------------------------------------------------
pc <- list(response = mc$response)
cfp_fun <- function(p) pm_package_policy(mc$packages$counterfactual, p)
lpo_fun <- function(p) pm_package_policy(mc$packages$US_MAG_LPO, p)
with_learning <- function(plant, k = 1, cross = TRUE) utils::modifyList(plant, list(
  capex = plant$capex * (if (cross) k^lc$b else 1), var_cost = plant$var_cost * (if (cross) k^lc$b else 1),
  opex_learning_annual = lc$opex_learning_annual, opex_learning_years = lc$opex_learning_years))
strike_for <- function(p, lpo, cfp) {
  f <- function(s) pm_derive_intervention(p, utils::modifyList(lpo, list(offtake_share = 1, offtake_price = s, floor_years = 15)), cfp, resp = mc$response,
                                          credit = list(observed_rate = 0.078), social_price = mc$social_price)$p_invest_policy - 0.9
  stats::uniroot(f, c(p$price, 10 * p$var_cost + 200000), tol = 1)$root
}
numbers <- function(p, pol, cfp, us_share = 1, offtake = 1, us_45x = TRUE) {
  d <- pm_derive_intervention(p, pol, cfp, social_rate = 0.03, resp = mc$response, credit = list(observed_rate = 0.078), social_price = mc$social_price)
  out_t <- pm_project_cashflows(p, pol)$output
  off <- pol$offtake_share %||% 0; s <- pol$offtake_price %||% 0
  cfd <- if (off > 0) max(0, s - p$price) * out_t * off * d$p_invest_policy / 1e6 else 0
  tax <- if (us_45x) 0.10 * p$var_cost * out_t * d$p_invest_policy / 1e6 else 0
  list(d = d, cap = out_t * d$p_invest_policy * offtake / 1000, cfd = us_share * cfd, tax = us_share * tax, loan = us_share * d$loan_face / 1e6,
       grant = us_share * d$grant / 1e6, res = us_share * max(0, -d$net_national_value_pv) / 1e6, strike = if (off > 0) s else NA,
       pv = us_share * (d$grant / 1e6 + d$loan_face / 1e6 * d$credit_subsidy_rate + cfd * sum(1.03^-(1:15)) + tax * sum(1.03^-(1:6))))
}
base_row <- function(id, label, n, extra) utils::modifyList(list(
  intervention_id = id, label = label, capability_id = "US_REE_MAG", project_id = "", action = "add", instruments = "", delivery = "domestic",
  partner_country = "", strategic_objective = "resilience", market_failure = "security externality; learning", barrier = "conversion-cost gap vs China",
  geography = "US", institution = "DOE_LPO", authority = "Title 17 / DPA Title III (verify)", authority_status = "existing", exclusive_group = "",
  evidence_quality = "low", param_status = "estimated", source_ids = "EV-JUDG-MAG", review_exit = "exit when unsupported conversion cost reaches China parity",
  earliest_start = 2027, lead_time_years = 2, ramp_years = 3, life_years = 20, support_years = 15,
  gross_capacity = n$cap, additionality = n$d$additionality, additionality_low = NA, additionality_high = NA, grant = n$grant, equity_gross = 0,
  equity_recovery_rate = 0, loan_face = n$loan, credit_subsidy_rate = n$d$credit_subsidy_rate, guarantee_exposure = 0, expected_loss_rate = 0,
  production_incentive_annual = 0, price_floor_expected_annual = 0, price_floor_tail_annual = 0, tax_expenditure_annual = n$tax,
  procurement_incremental_annual = n$cfd, admin_annual = 1, tariff_revenue_annual = 0, econ_benefit_pv = 0, resource_cost_pv = n$res, emissions_mt = 0,
  jobs = 0, afford_pv = 0, competitive_share = 0, partner_benefit_pv = NA, partner_fiscal_pv = NA, partner_outside_pv = NA, partner_credibility = NA,
  n_tranches = 1, tranche_decay = 1, institution_load = 1, learning = TRUE, tranche_cost_mult = "", tax_years = 6,   # 45X years, not the CfD's 15
  p_invest = n$d$p_invest_policy, strike_usd_t = n$strike), extra)
programme <- function(id, label_fmt, plant0, n_max, lpo, us_share = 1, offtake = 1, us_45x = TRUE, cross = TRUE, extra = list()) {
  ns <- lapply(seq_len(n_max), function(k) {
    p <- with_learning(plant0, k, cross); l <- lpo(p); cfp <- cfp_fun(p); if (!us_45x) { l$production_incentive <- 0; cfp <- list(production_incentive = 0) }
    s <- strike_for(p, l, cfp)
    numbers(p, utils::modifyList(l, list(offtake_share = 1, offtake_price = s, floor_years = 15)), cfp, us_share, offtake, us_45x)
  })
  mult <- vapply(ns, function(x) x$pv / ns[[1]]$pv, numeric(1))
  base_row(id, sprintf(label_fmt, format(round(ns[[1]]$strike), big.mark = ",")), ns[[1]], utils::modifyList(list(
    instruments = "loan;contract_for_difference;production_incentive", authority_status = "incremental", lead_time_years = plant0$build_years,
    n_tranches = n_max, tranche_cost_mult = if (lc$b != 0 && cross) paste(sprintf("%.4f", mult), collapse = ";") else ""), extra))
}

pl <- mc$plants$magnet_us
p1 <- utils::modifyList(with_learning(pl, 1), list(price = pl$price))
rows <- list()
# committed pipelines under existing policy: zero additional fiscal cost (their existing-policy cost is outside the model)
for (nm in names(mc$committed)) {
  cm <- mc$committed[[nm]]
  rows[[length(rows) + 1]] <- base_row(paste0("MAG_COMMITTED_", toupper(nm)), paste(cm$label, "[existing policy, zero additional cost]"),
    list(d = list(additionality = 1, credit_subsidy_rate = 0, p_invest_policy = 1), cap = cm$capacity_t / 1000 * cm$completion[[comp_case]], cfd = 0, tax = 0, loan = 0, grant = 0, res = 0, strike = NA),
    list(instruments = "existing_policy", institution = "DOD_OSC", authority = "existing (DoD 2025 agreement / existing awards)", earliest_start = cm$start,
         latest_start = cm$start, lead_time_years = cm$lead_years, ramp_years = cm$ramp_years, admin_annual = 0, institution_load = 0, learning = FALSE,
         param_status = "observed", source_ids = "EV-DOD-MP-2025", exclusive_group = paste0("committed_", nm)))
}
rows[[length(rows) + 1]] <- base_row("MAG_DOM_LPO", paste(pl$label, "- loan + 45X"), numbers(p1, lpo_fun(p1), cfp_fun(p1)),
                                     list(instruments = "loan;production_incentive", exclusive_group = "magnet_us", n_tranches = 8, lead_time_years = pl$build_years))
rows[[length(rows) + 1]] <- programme("MAG_DOM_CFD", paste(pl$label, "- loan + 15-yr CfD (conversion margin $%s/t) + 45X"), pl, 8, lpo_fun,
                                      extra = list(exclusive_group = "magnet_us"))
st <- mc$stockpile
rows[[length(rows) + 1]] <- base_row("MAG_STOCKPILE", st$label, list(d = list(additionality = 1, credit_subsidy_rate = 0, p_invest_policy = 1),
    cap = st$tranche_kt / st$disruption_years, cfd = st$stock_value_usd_per_t * st$tranche_kt * 1000 * st$carry_rate / 1e6, tax = 0, loan = 0, grant = 0,
    res = st$stock_value_usd_per_t * st$tranche_kt * 1000 * (st$net_cost_share + st$carry_rate * 15) / 1e6, strike = NA),
  list(delivery = "stockpile", institution = "DLA", authority = "Strategic and Critical Materials Stock Piling Act (appropriation needed - verify)",
       instruments = "stockpile", equity_gross = st$stock_value_usd_per_t * st$tranche_kt * 1000 / 1e6, equity_recovery_rate = 1 - st$net_cost_share,
       lead_time_years = st$lead_years, ramp_years = 1, life_years = 25, support_years = 25, n_tranches = st$max_tranches, learning = FALSE,
       param_status = "illustrative", source_ids = "EV-JUDG-MAG"))
ao <- mc$allied$offtake
rows[[length(rows) + 1]] <- base_row("MAG_ALLY_OFFTAKE", ao$label, list(d = list(additionality = 1, credit_subsidy_rate = 0, p_invest_policy = 1),
    cap = 1, cfd = ao$premium_usd_per_t * 1000 / 1e6, tax = 0, loan = 0, grant = 0, res = ao$premium_usd_per_t * 1000 / 1e6 * 8, strike = NA),
  list(delivery = "sourcing", partner_country = "JPN", institution = "DOD_DPA", instruments = "offtake", lead_time_years = 1, ramp_years = 1,
       life_years = 10, support_years = 10, n_tranches = max(1, ao$cap_kt), learning = FALSE, param_status = "illustrative"))
jv <- mc$allied$jv
pj <- utils::modifyList(pl, list(capex = pl$capex * jv$capex_mult, var_cost = pl$var_cost * jv$var_cost_mult, build_years = jv$build_years, label = jv$label))
rows[[length(rows) + 1]] <- programme("MAG_ALLY_JV", paste(jv$label, "- co-funded CfD (conversion margin $%s/t)"), pj, jv$max_plants, lpo_fun,
                                      us_share = jv$us_funding_share, offtake = jv$us_offtake_share, us_45x = FALSE, cross = FALSE,
                                      extra = list(delivery = "partner", partner_country = jv$partner, institution = "DOS_DFC", exclusive_group = "magnet_jv",
                                                   authority = "DFC / co-funded CfD (new authority, verify)", param_status = "illustrative"))
iv <- do.call(rbind, lapply(rows, function(r) as.data.frame(r[setdiff(names(r), "latest_start")])))
detail <- iv[, c("intervention_id", "label", "p_invest", "strike_usd_t", "gross_capacity", "loan_face", "procurement_incremental_annual", "tax_expenditure_annual", "equity_gross", "resource_cost_pv", "n_tranches")]
wcsv(detail, paste0("magnet_dataset_packages_", basename(out_dir), ".csv"))
iv <- iv[, setdiff(names(iv), c("p_invest", "strike_usd_t"))]

surv <- function(id, cls, s, note) data.frame(disruption_id = id, capability_id = "*", source_class = cls, survival = s, note = note)
hs <- mc$disruption$heavy_ree_survival; fs <- mc$disruption$allied_feed_survival
disr <- rbind(surv("ADV_CUTOFF", "adversary", 0, "China magnet and REE supply cut off"),
              surv("HREE_CUTOFF", "adversary", 0, "China cutoff including heavy REE (Dy/Tb)"),
              surv("HREE_CUTOFF", "domestic", hs, "US magnet output limited by heavy REE [J]"),
              surv("HREE_CUTOFF", "partner", hs, "baseline partner imports limited by heavy REE [J]"),
              surv("HREE_CUTOFF", "sourcing", hs, ""), surv("HREE_CUTOFF", "partner:JPN", hs, ""),
              surv("ADV_FEED", "adversary", 0, "China cutoff that also starves allied magnet makers of Chinese NdPr/Dy/Tb feed"),
              surv("ADV_FEED", "partner", fs, "allied magnets made from Chinese feed lost [J]"), surv("ADV_FEED", "sourcing", fs, ""),
              surv("ADV_FEED", "partner:JPN", fs, ""), surv("ADV_FEED", "domestic", mc$disruption$domestic_feed_survival, "US makers buying some feed abroad [J]"))
tabs <- list(capabilities = caps, interventions = iv, disruptions = disr,
             institutions = data.frame(institution_id = "DOE_LPO", env = "*", max_new_starts = 3, max_load = NA),
             interactions = pm_empty_table("interactions"), prerequisites = pm_empty_table("prerequisites"), gateways = pm_empty_table("gateways"),
             resources = pm_empty_table("resources"), resource_use = pm_empty_table("resource_use"), compacts = pm_empty_table("compacts"))
probs <- pm_validate(pm_coerce(tabs)); if (nrow(probs)) { print(probs); stop("magnet dataset fails validation") }
for (n in names(tabs)) utils::write.csv(tabs[[n]], file.path(out_dir, paste0(n, ".csv")), row.names = FALSE, na = "")
print(detail[, c("intervention_id", "strike_usd_t", "gross_capacity", "procurement_incremental_annual", "equity_gross", "n_tranches")], digits = 3)
cat(sprintf("Demand 2030 %.1f kt, 2035 %.1f kt (demand_mult %.4f). Wrote %s\n", d30, d35, d35 / d30, out_dir))
