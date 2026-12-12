# Portfolio allocation model: US battery supply-chain portfolio dataset (lithium chemicals, cathode, anode graphite, cells).
# One driver (US cell production, IEA GEVO 2026 STEPS) sets every stage's demand through BatPaC intensities; each stage has
# domestic CfD programmes (learning), allied offtake / co-investment and, where storable, stockpiles. Graphite options are
# taken from the graphite pilot dataset (learning, data-based allied access). Config: config/portfolio/pilot_us/battery_chain.yml.
#
# Usage: Rscript scripts/61_build_portfolio_battery_chain.R [--demand=low|central|high] [--disruption-years=1|3]
#          [--graphite-dataset=pilot_graphite_china_parity_learn-central_allied-central]
# Writes config/portfolio/pilot_battery_chain[_demand-<x>][_dy<n>]/ (GENERATED) and
#        outputs/portfolio/pilot_us/battery_chain/chain_packages_<dataset>.csv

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
case <- opt("demand", "central"); dy <- as.numeric(opt("disruption-years", "1"))
gds <- opt("graphite-dataset", "pilot_graphite_china_parity_learn-central_allied-central")
bc <- yaml::read_yaml(file.path(repo_root, "config", "portfolio", "pilot_us", "battery_chain.yml"))
name <- paste0("pilot_battery_chain", if (case != "central") paste0("_demand-", case) else "", if (dy != 1) paste0("_dy", dy) else "")
out_dir <- file.path(repo_root, "config", "portfolio", name); dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
od <- file.path(repo_root, "outputs", "portfolio", "pilot_us", "battery_chain"); dir.create(od, recursive = TRUE, showWarnings = FALSE)

# --- capabilities ---------------------------------------------------------------------------------------------------
g30 <- bc$driver_gwh[["2030"]][[case]]; g35 <- bc$driver_gwh[["2035"]][[case]]
it <- bc$intensity_t_per_gwh; bl <- bc$baseline
cap_row <- function(id, label, unit, D, dom, par, posture, src) data.frame(capability_id = id, label = label, family = "batteries", tech_id = "Batteries",
  stage_id = "", aib_posture = posture, strategic_choice = posture, unit = unit, evidence_quality = "low", param_status = "estimated", source_ids = src,
  demand_target = round(D, 1), baseline_domestic = round(dom, 1), baseline_partner = round(par, 1), baseline_adversary = round(max(0, D - dom - par), 1),
  demand_sensitive = TRUE)
Dli <- g30 * it$lithium_lce / 1000; Dcam <- g30 * it$cathode_cam / 1000; Dgr <- g30 * it$graphite_aam / 1000
caps <- rbind(
  cap_row("US_LI_CHEM", "Battery-grade lithium chemicals (kt LCE)", "kt LCE/yr", Dli, bl$lithium$domestic_kt, bl$lithium$partner_kt, "partner", "EV-IEA-CM2026;EV-GCIM-CAP;EV-COMTRADE-BAT"),
  cap_row("US_CATHODE", "Cathode active material (kt CAM)", "kt/yr", Dcam, bl$cathode$domestic_share * Dcam, bl$cathode$partner_share * Dcam, "catch_up", "EV-IEA-GEVO2026-PDF;EV-BATPAC6"),
  cap_row("US_GRAPHITE", "Battery-grade graphite (kt AAM)", "kt/yr", Dgr, bl$graphite$domestic_kt, bl$graphite$partner_kt, "secure", "EV-BATPAC6;EV-COMTRADE-GRA"),
  cap_row("US_CELLS", "Lithium-ion cells (GWh)", "GWh/yr", g30, bl$cells$domestic_share * g30, bl$cells$partner_share * g30, "preserve", "EV-IEA-GEVO2026-PDF;EV-COMTRADE-BAT"))
caps$stage_id <- c("Refining", "Refining", "Refining", "Assembly")
# cathode and cell baselines are shares of demand (IEA), so they grow with demand; lithium and graphite baselines are absolute
caps$baseline_scales_with_demand <- caps$capability_id %in% c("US_CATHODE", "US_CELLS")

# --- programmes ---------------------------------------------------------------------------------------------------------
rows <- list()
ctx_for <- function(pl, capid, unit_div) list(market = pl$price, social = pl$price, resp = bc$response, learning = bc$learning, credit_rate = bc$credit_rate,
                                              capability_id = capid, unit_div = unit_div, scale = 1e6)
for (id in names(bc$programmes)) {
  pg <- bc$programmes[[id]]; pl <- bc$plants[[pg$plant]]; ctx <- ctx_for(pl, pg$capability, pg$unit_div)
  lpo_fun <- function(p) pm_package_policy(bc$packages[[pg$lpo]], p); cfp_fun <- function(p) pm_package_policy(bc$packages[[pg$cf]], p)
  rows[[length(rows) + 1]] <- pm_cfd_programme(id, paste(pl$label, "- loan + 15-yr CfD at %s + 45X"), pl, pg$max_plants, lpo_fun, cfp_fun, ctx,
                                               extra = list(exclusive_group = id, ramp_years = 3, life_years = pl$life))
}
for (id in names(bc$allied)) {
  a <- bc$allied[[id]]
  if (!is.null(a$plant)) {                         # co-funded allied plant programme
    pl <- bc$plants[[a$plant]]; ctx <- ctx_for(pl, a$capability, 1000)
    p0 <- utils::modifyList(pl, list(capex = pl$capex * a$capex_mult, var_cost = pl$var_cost * a$var_cost_mult, build_years = a$build_years))
    rows[[length(rows) + 1]] <- pm_cfd_programme(id, paste(a$label, "- co-funded CfD at %s"), p0, a$max_plants,
                                                 function(p) pm_package_policy(bc$packages$lpo_materials, p), function(p) list(production_incentive = 0), ctx,
                                                 us_share = a$us_funding_share, offtake_share = a$us_offtake_share, us_45x = FALSE, cross = FALSE,
                                                 extra = list(delivery = "partner", partner_country = a$partner, institution = "DOS_DFC", exclusive_group = id,
                                                              authority = "DFC / co-funded CfD (new authority, verify)", param_status = "illustrative"))
  } else {                                          # offtake of existing allied output
    ctx <- list(capability_id = a$capability)
    ann <- a$tranche * a$premium_per_unit / (if (a$capability == "US_CELLS") 1e6 else 1e3)   # $m per year per tranche
    rows[[length(rows) + 1]] <- pm_row(id, a$label, pm_fixed_numbers(a$tranche, annual = ann, res = ann * 8), ctx,
      list(delivery = "sourcing", partner_country = a$partner, institution = "DOD_DPA", instruments = "offtake", lead_time_years = 1, ramp_years = 1,
           life_years = 10, support_years = 10, n_tranches = max(1, ceiling(a$cap / a$tranche)), learning = FALSE, param_status = "illustrative"))
  }
}
for (id in names(bc$stockpiles)) {
  s <- bc$stockpiles[[id]]; val <- s$tranche * s$value_per_unit / 1e6   # $m per tranche
  rows[[length(rows) + 1]] <- pm_row(id, sprintf("%s; covers a %g-year disruption", s$label, dy),
    pm_fixed_numbers(s$tranche / dy, annual = val * s$carry_rate, res = val * (s$net_cost_share + s$carry_rate * 15)), list(capability_id = s$capability),
    list(delivery = "stockpile", institution = "DLA", instruments = "stockpile", authority = "Strategic and Critical Materials Stock Piling Act (appropriation needed - verify)",
         equity_gross = val, equity_recovery_rate = 1 - s$net_cost_share, lead_time_years = 1, ramp_years = 1, life_years = 25, support_years = 25,
         n_tranches = s$max_tranches, learning = FALSE, param_status = "illustrative"))
}
# Committed cathode capacity: IEA GEVO 2026 p.231 - domestic CAM reaches ~half of demand by 2035 (vs 30% assumed for 2030).
cb <- bc$committed_cathode
rows[[length(rows) + 1]] <- pm_row("CAM_COMMITTED", sprintf("Committed US CAM capacity raising domestic share %.0f%% -> %.0f%% by 2035 [existing policy, zero additional cost]",
                                                           100 * bl$cathode$domestic_share, 100 * cb$domestic_share_2035),
  pm_fixed_numbers((cb$domestic_share_2035 - bl$cathode$domestic_share) * Dcam * g35 / g30), list(capability_id = "US_CATHODE"),
  list(instruments = "existing_policy", institution = "existing", authority = "existing", lead_time_years = cb$lead_years, ramp_years = cb$ramp_years,
       earliest_start = 2027, admin_annual = 0, institution_load = 0, learning = FALSE, param_status = "estimated", source_ids = "EV-IEA-GEVO2026-PDF"))
new <- pm_rows_to_df(rows)

# --- graphite options from the graphite pilot dataset ------------------------------------------------------------------
gdir <- file.path(repo_root, "config", "portfolio", gds)
giv <- utils::read.csv(file.path(gdir, "interventions.csv"), colClasses = "character", na.strings = "")
gdis <- utils::read.csv(file.path(gdir, "disruptions.csv"), colClasses = "character", na.strings = "")
for (cc in setdiff(names(new$interventions), names(giv))) giv[[cc]] <- ""
iv <- rbind(new$interventions, giv[, names(new$interventions)])

disr <- unique(rbind(gdis[, c("disruption_id", "capability_id", "source_class", "survival", "note")],
                     data.frame(disruption_id = "ADV_CUTOFF", capability_id = "*", source_class = c("partner:KOR"), survival = bc$crisis_survival_partner,
                                note = "share of allied co-funded output delivered in a crisis [J]")))
disr <- disr[!duplicated(disr[, c("disruption_id", "capability_id", "source_class")]), ]
tabs <- list(capabilities = caps, interventions = iv, disruptions = disr,
             institutions = data.frame(institution_id = "DOE_LPO", env = "*", max_new_starts = 4, max_load = NA),
             interactions = pm_empty_table("interactions"), prerequisites = pm_empty_table("prerequisites"), gateways = pm_empty_table("gateways"),
             resources = pm_empty_table("resources"), resource_use = pm_empty_table("resource_use"), compacts = pm_empty_table("compacts"))
probs <- pm_validate(pm_coerce(tabs)); if (nrow(probs)) { print(probs); stop("battery chain dataset fails validation") }
for (n in names(tabs)) utils::write.csv(tabs[[n]], file.path(out_dir, paste0(n, ".csv")), row.names = FALSE, na = "")
utils::write.csv(new$detail, file.path(od, paste0("chain_packages_", name, ".csv")), row.names = FALSE, na = "")
print(caps[, c("capability_id", "demand_target", "baseline_domestic", "baseline_partner", "baseline_adversary")], row.names = FALSE)
print(new$detail[, c("intervention_id", "strike_usd_t", "gross_capacity", "procurement_incremental_annual", "equity_gross", "n_tranches")], row.names = FALSE, digits = 4)
cat(sprintf("2035/2030 demand ratio %.4f. Wrote %s\n", g35 / g30, out_dir))
