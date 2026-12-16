# Portfolio allocation model: US battery supply-chain portfolio dataset, linked chain (v2).
# Stages: lithium chemicals, NMC precursor (pCAM), NMC cathode, LFP cathode, anode graphite, NMC cells, LFP cells.
# Demand: two segments (EV, storage) x chemistry shares x BatPaC intensities. Chain links (chain_links.csv): cells need
# cathode and graphite, NMC cathode needs pCAM and lithium, LFP cathode needs lithium. Domestic output counts in a
# disruption only as far as trusted inputs feed it; partner output loses its China-sourced inputs unless the US backfills.
# Baselines: plant-by-plant pipeline (research/pipeline.md). Policy options: current law (research/current_law.md).
# Graphite options are taken from the graphite pilot dataset. Config: config/portfolio/pilot_us/battery_chain.yml.
#
# Usage: Rscript scripts/61_build_portfolio_battery_chain.R [--demand=low|central|high|net_zero] [--disruption-years=1|3]
#          [--pipeline=central|slip] [--links=on|off] [--programme-scale=1] [--graphite-dataset=pilot_graphite_china_parity_learn-central_allied-central]
# Writes config/portfolio/pilot_battery_chain[_demand-<x>][_dy<n>][_slip][_nolinks]/ (GENERATED),
#        config/portfolio/scenarios_<that name>.yml (GENERATED from pilot_us/battery_chain_scenarios.yml) and
#        outputs/portfolio/pilot_us/battery_chain/chain_packages_<name>.csv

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
case <- opt("demand", "central"); dy <- opt("disruption-years", "1"); pipe <- opt("pipeline", "central"); links_on <- opt("links", "on") == "on"
gds <- opt("graphite-dataset", "pilot_graphite_china_parity_learn-central_allied-central")
psk <- as.numeric(opt("programme-scale", "1"))   # multiplies every option size cap (plants, offtake, stockpile, graphite tranches)
stopifnot(dy %in% c("1", "3"), pipe %in% c("central", "slip"))
cfg_dir <- file.path(repo_root, "config", "portfolio")
bc <- yaml::read_yaml(file.path(cfg_dir, "pilot_us", "battery_chain.yml"))
if (psk != 1) {
  for (id in names(bc$programmes)) bc$programmes[[id]]$max_plants <- ceiling(bc$programmes[[id]]$max_plants * psk)
  for (id in names(bc$allied)) { a <- bc$allied[[id]]
    if (!is.null(a$max_plants)) bc$allied[[id]]$max_plants <- ceiling(a$max_plants * psk)
    if (!is.null(a$cap)) bc$allied[[id]]$cap <- a$cap * psk }
  for (id in names(bc$stockpiles)) bc$stockpiles[[id]]$max_tranches <- ceiling(bc$stockpiles[[id]]$max_tranches * psk)
}
if (!case %in% names(bc$segments$ev$gwh[["2030"]])) stop("--demand must be one of: ", paste(names(bc$segments$ev$gwh[["2030"]]), collapse = ", "))
name <- paste0("pilot_battery_chain", if (case != "central") paste0("_demand-", case) else "", if (dy != "1") paste0("_dy", dy) else "",
               if (pipe != "central") paste0("_", pipe) else "", if (!links_on) "_nolinks" else "", if (psk != 1) paste0("_progx", psk) else "")
out_dir <- file.path(cfg_dir, name); dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
od <- file.path(repo_root, "outputs", "portfolio", "pilot_us", "battery_chain"); dir.create(od, recursive = TRUE, showWarnings = FALSE)

# --- demand by stage, 2030 and 2035 ---------------------------------------------------------------------------------
it <- bc$intensity
stage_demand <- function(yr) {
  seg <- function(s) bc$segments[[s]]$gwh[[yr]][[case]]; lfp <- function(s) { v <- bc$segments[[s]]$lfp_share[[yr]]; if (is.list(v)) v[[if (case %in% names(v)) case else "default"]] else v }
  cn <- seg("ev") * (1 - lfp("ev")) + seg("storage") * (1 - lfp("storage")); cl <- seg("ev") * lfp("ev") + seg("storage") * lfp("storage")
  camn <- cn * it$cam_nmc_t_per_gwh / 1000; caml <- cl * it$cam_lfp_t_per_gwh / 1000
  c(US_CELLS_NMC = cn, US_CELLS_LFP = cl, US_CAM_NMC = camn, US_CAM_LFP = caml,
    US_LI_CHEM = camn * it$lce_t_per_t_cam_nmc + caml * it$lce_t_per_t_cam_lfp,
    US_GRAPHITE = (cn * it$aam_t_per_gwh_nmc + cl * it$aam_t_per_gwh_lfp) / 1000)
}
d30 <- stage_demand("2030"); d35 <- stage_demand("2035")
# baselines: central, overlaid with the slip case where chosen
bl <- bc$baseline$central
if (pipe == "slip") for (s in names(bc$baseline$slip)) bl[[s]] <- utils::modifyList(bl[[s]], bc$baseline$slip[[s]])
dom <- function(s, yr) as.numeric(bl[[s]]$dom[[yr]] %||% 0); par <- function(s, yr) as.numeric(bl[[s]]$par[[yr]] %||% 0)
# pCAM demand = what US NMC cathode plants need (partner cathode embeds its own pCAM)
d30["US_PCAM"] <- dom("cam_nmc", "2030") * it$pcam_t_per_t_cam; d35["US_PCAM"] <- dom("cam_nmc", "2035") * it$pcam_t_per_t_cam

# --- capabilities -----------------------------------------------------------------------------------------------------
# NMC cells: domestic = dom_share x demand, capped at the pipeline's trusted NMC output (pipeline_dom). The cap binds only
# when demand is far above the central case (e.g. --demand=net_zero); then the baseline is absolute plus committed additions.
nmc_dem <- function(yr) (if (yr == "2030") d30 else d35)[["US_CELLS_NMC"]]
nmc_dom <- function(yr) min(bl$cells_nmc$dom_share * nmc_dem(yr), as.numeric(bl$cells_nmc$pipeline_dom[[yr]] %||% Inf))
nmc_capped <- any(vapply(c("2030", "2035"), function(yr) nmc_dom(yr) < bl$cells_nmc$dom_share * nmc_dem(yr) - 1e-9, logical(1)))
cap_row <- function(id, label, unit, stage, posture, src, dm, pm, shares = FALSE) {
  D <- d30[[id]]
  data.frame(capability_id = id, label = label, family = "batteries", tech_id = "Batteries", stage_id = stage, aib_posture = posture,
             strategic_choice = posture, unit = unit, evidence_quality = "low", param_status = "estimated", source_ids = src,
             demand_target = round(D, 2), baseline_domestic = round(dm, 2), baseline_partner = round(pm, 2),
             baseline_adversary = round(max(0, D - dm - pm), 2), demand_sensitive = TRUE, baseline_scales_with_demand = shares)
}
SRC_P <- "EV-BAT-PIPELINE-2026"; SRC_C <- "EV-BAT-CHINA-CONTENT"
caps <- rbind(
  cap_row("US_LI_CHEM", "Battery-grade lithium chemicals (kt LCE)", "kt LCE/yr", "Refining", "partner", paste(SRC_P, "EV-COMTRADE-BAT;EV-LI-OWNERSHIP", sep = ";"), dom("lithium", "2030"), par("lithium", "2030")),
  cap_row("US_PCAM", "NMC precursor (pCAM) for US cathode plants (kt)", "kt/yr", "Refining", "catch_up", paste(SRC_P, "EV-PCAM-LFP", SRC_C, sep = ";"), dom("pcam", "2030"), par("pcam", "2030")),
  cap_row("US_CAM_NMC", "NMC/NCA cathode active material (kt)", "kt/yr", "Components", "catch_up", paste(SRC_P, "EV-PCAM-LFP;EV-BATPAC6", sep = ";"), dom("cam_nmc", "2030"), par("cam_nmc", "2030")),
  cap_row("US_CAM_LFP", "LFP cathode active material (kt)", "kt/yr", "Components", "catch_up", paste(SRC_P, "EV-PCAM-LFP;EV-BATPAC6", sep = ";"), dom("cam_lfp", "2030"), par("cam_lfp", "2030")),
  cap_row("US_GRAPHITE", "Battery-grade graphite (kt AAM)", "kt/yr", "Components", "secure", paste(SRC_P, "EV-BATPAC6;EV-COMTRADE-GRA", sep = ";"), dom("graphite", "2030"), par("graphite", "2030")),
  cap_row("US_CELLS_NMC", "NMC/NCA lithium-ion cells (GWh)", "GWh/yr", "Assembly", "preserve", paste(SRC_P, "EV-IEA-GEVO-US-OUTLOOK", sep = ";"),
          nmc_dom("2030"), bl$cells_nmc$par_share * d30[["US_CELLS_NMC"]], shares = !nmc_capped),
  cap_row("US_CELLS_LFP", "LFP lithium-ion cells (GWh)", "GWh/yr", "Assembly", "catch_up", paste(SRC_P, "EV-PCAM-LFP;EV-IEA-GEVO-US-OUTLOOK", sep = ";"), dom("cells_lfp", "2030"), par("cells_lfp", "2030")))
demand_mult_2035 <- round(d35[caps$capability_id] / d30[caps$capability_id], 4)

# --- chain links ------------------------------------------------------------------------------------------------------
ps <- bc$partner_china_share[[dy]]
links <- data.frame(
  link_id = c("CELLN_CAM", "CELLN_AAM", "CELLL_CAM", "CELLL_AAM", "CAMN_PCAM", "CAMN_LI", "CAML_LI"),
  downstream = c("US_CELLS_NMC", "US_CELLS_NMC", "US_CELLS_LFP", "US_CELLS_LFP", "US_CAM_NMC", "US_CAM_NMC", "US_CAM_LFP"),
  input = c("US_CAM_NMC", "US_GRAPHITE", "US_CAM_LFP", "US_GRAPHITE", "US_PCAM", "US_LI_CHEM", "US_LI_CHEM"),
  intensity = c(it$cam_nmc_t_per_gwh / 1000, it$aam_t_per_gwh_nmc / 1000, it$cam_lfp_t_per_gwh / 1000, it$aam_t_per_gwh_lfp / 1000,
                it$pcam_t_per_t_cam, it$lce_t_per_t_cam_nmc, it$lce_t_per_t_cam_lfp),
  partner_china_share = c(ps$cells_nmc_cam, ps$cells_aam, ps$cells_lfp_cam, ps$cells_aam, ps$cam_nmc_pcam, ps$cam_nmc_li, ps$cam_lfp_li),
  note = sprintf("BatPaC intensity; partner China share for a %s-year cutoff (research/china_content.md) [D/J]", dy))
if (!links_on) links <- links[0, ]

# --- programmes ---------------------------------------------------------------------------------------------------------
rows <- list(); au <- bc$authority
ctx_for <- function(pl, capid, unit_div) list(market = pl$price, social = pl$price, resp = bc$response, learning = bc$learning, credit_rate = bc$credit_rate,
                                              capability_id = capid, unit_div = unit_div, scale = 1e6)
auth <- function(k) list(institution = au[[k]]$institution, authority = au[[k]]$authority, authority_status = au[[k]]$status)
for (id in names(bc$programmes)) {
  pg <- bc$programmes[[id]]; pl <- bc$plants[[pg$plant]]; ctx <- ctx_for(pl, pg$capability, pg$unit_div)
  pol_fun <- function(p) pm_package_policy(bc$packages[[pg$pol]], p); cfp_fun <- function(p) pm_package_policy(bc$packages[[pg$cf]], p)
  rows[[length(rows) + 1]] <- pm_cfd_programme(id, paste(pl$label, "- loan + 15-yr CfD at %s + 45X"), pl, pg$max_plants, pol_fun, cfp_fun, ctx,
                                               extra = c(list(exclusive_group = id, ramp_years = 3, life_years = pl$life, source_ids = "EV-PCAM-LFP;EV-BAT-PLANTS-2026;EV-CURRENT-LAW-2026"), auth(pg$kind)))
}
for (id in names(bc$allied)) {
  a <- bc$allied[[id]]
  if (!is.null(a$plant)) {                         # co-funded allied plant programme
    pl <- bc$plants[[a$plant]]; ctx <- ctx_for(pl, a$capability, 1000)
    p0 <- utils::modifyList(pl, list(capex = pl$capex * a$capex_mult, var_cost = pl$var_cost * a$var_cost_mult, build_years = a$build_years))
    rows[[length(rows) + 1]] <- pm_cfd_programme(id, paste(a$label, "- co-funded CfD at %s"), p0, a$max_plants,
                                                 function(p) pm_package_policy(bc$packages$loan_eam, p), function(p) list(production_incentive = 0), ctx,
                                                 us_share = a$us_funding_share, offtake_share = a$us_offtake_share, us_45x = FALSE, cross = FALSE,
                                                 extra = c(list(delivery = "partner", partner_country = a$partner, exclusive_group = id, param_status = "illustrative"), auth("allied_jv")))
  } else {                                          # offtake of existing allied output
    ctx <- list(capability_id = a$capability)
    ann <- a$tranche * a$premium_per_unit / (if (grepl("^US_CELLS", a$capability)) 1e6 else 1e3)   # $m per year per tranche
    rows[[length(rows) + 1]] <- pm_row(id, a$label, pm_fixed_numbers(a$tranche, annual = ann, res = ann * 8), ctx,
      c(list(delivery = "sourcing", partner_country = a$partner, instruments = "offtake", lead_time_years = 1, ramp_years = 1,
             life_years = 10, support_years = 10, n_tranches = max(1, ceiling(a$cap / a$tranche)), learning = FALSE, param_status = "illustrative"), auth("offtake")))
  }
}
for (id in names(bc$stockpiles)) {
  s <- bc$stockpiles[[id]]; val <- s$tranche * s$value_per_unit / 1e6   # $m per tranche
  rows[[length(rows) + 1]] <- pm_row(id, sprintf("%s; covers a %s-year disruption", s$label, dy),
    pm_fixed_numbers(s$tranche / as.numeric(dy), annual = val * s$carry_rate, res = val * (s$net_cost_share + s$carry_rate * 15)), list(capability_id = s$capability),
    c(list(delivery = "stockpile", instruments = "stockpile", equity_gross = val, equity_recovery_rate = 1 - s$net_cost_share, lead_time_years = 1, ramp_years = 1,
           life_years = 25, support_years = 25, n_tranches = s$max_tranches, learning = FALSE, param_status = "illustrative"), auth("stockpile")))
}
# Committed 2031-35 additions from the pipeline (zero additional cost; online from 2031, so 2030 runs cannot use them).
committed <- function(id, capid, add, delivery, partner = "") if (add > 1e-6)
  rows[[length(rows) + 1]] <<- pm_row(id, sprintf("Pipeline additions %s 2030 -> 2035 (%s) [existing policy, zero additional cost]", capid, delivery),
    pm_fixed_numbers(add), list(capability_id = capid),
    list(instruments = "existing_policy", institution = "existing", authority = "existing", delivery = delivery, partner_country = partner,
         earliest_start = 2031, lead_time_years = 0, ramp_years = 1, admin_annual = 0, institution_load = 0, learning = FALSE,
         param_status = "estimated", source_ids = SRC_P))
for (s in list(c("lithium", "US_LI_CHEM"), c("pcam", "US_PCAM"), c("cam_nmc", "US_CAM_NMC"), c("cam_lfp", "US_CAM_LFP"), c("graphite", "US_GRAPHITE"), c("cells_lfp", "US_CELLS_LFP"))) {
  committed(paste0(toupper(s[1]), "_COMMITTED_DOM"), s[2], dom(s[1], "2035") - dom(s[1], "2030"), "domestic")
  committed(paste0(toupper(s[1]), "_COMMITTED_PAR"), s[2], par(s[1], "2035") - par(s[1], "2030"), "sourcing", "KOR")
}
if (nmc_capped) {
  committed("CELLS_NMC_COMMITTED_DOM", "US_CELLS_NMC", nmc_dom("2035") - nmc_dom("2030"), "domestic")
  committed("CELLS_NMC_COMMITTED_PAR", "US_CELLS_NMC", bl$cells_nmc$par_share * (nmc_dem("2035") - nmc_dem("2030")), "sourcing", "KOR")
}
new <- pm_rows_to_df(rows)

# --- graphite options from the graphite pilot dataset (authorities aligned with current law) ----------------------------
gdir <- file.path(cfg_dir, gds)
giv <- utils::read.csv(file.path(gdir, "interventions.csv"), colClasses = "character", na.strings = "")
gdis <- utils::read.csv(file.path(gdir, "disruptions.csv"), colClasses = "character", na.strings = "")
for (cc in setdiff(names(new$interventions), names(giv))) giv[[cc]] <- ""
dom_g <- giv$delivery == "domestic" & giv$institution == "DOE_LPO"
giv$institution[dom_g] <- au$materials$institution; giv$authority[dom_g] <- au$materials$authority; giv$authority_status[dom_g] <- au$materials$status
if (psk != 1) { nt <- suppressWarnings(as.numeric(giv$n_tranches)); ok <- !is.na(nt); giv$n_tranches[ok] <- as.character(ceiling(nt[ok] * psk)) }
iv <- rbind(new$interventions, giv[, names(new$interventions)])

# --- outcomes: US direct jobs and production-location emissions on domestic plant rows; outcome_params for pm_outcomes() ---
oc <- bc$outcomes
gp <- yaml::read_yaml(file.path(cfg_dir, "pilot_us", "graphite_plants.yml"))$plants
util <- c(stats::setNames(vapply(bc$programmes, function(pg) bc$plants[[pg$plant]]$utilization, numeric(1)),
                          vapply(bc$programmes, function(pg) pg$capability, character(1))),
          GRA_SYN = gp$synthetic_us$utilization, GRA_NAT = gp$natural_us$utilization)
okey <- ifelse(grepl("^GRA_SYN_", iv$intervention_id), "GRA_SYN", ifelse(grepl("^GRA_NAT_", iv$intervention_id), "GRA_NAT", iv$capability_id))
newcap <- iv$delivery == "domestic" & iv$instruments != "existing_policy" & okey %in% names(oc$jobs_per_unit)
num <- function(x) suppressWarnings(as.numeric(x))
g <- num(iv$gross_capacity); a <- num(iv$additionality); a[is.na(a)] <- 1; life <- num(iv$life_years)
iv$jobs <- 0; iv$emissions_mt <- 0
iv$jobs[newcap] <- round(unlist(oc$jobs_per_unit[okey[newcap]]) * g[newcap] / util[okey[newcap]] * a[newcap] * oc$realisation_factor, 1)
iv$emissions_mt[newcap] <- signif(unlist(oc$production_delta_kt_per_unit[okey[newcap]]) * g[newcap] * a[newcap] * life[newcap] / 1000, 4)
fs <- oc$forgone_share[[dy]]
outcome_params <- rbind(
  data.frame(key = "deploy_avoided_mt_per_unit", capability_id = names(oc$deploy_avoided_mt_per_gwh), value = unlist(oc$deploy_avoided_mt_per_gwh),
             note = "lifetime avoided Mt CO2e per GWh of cells deployed (research/deployment_emissions.md) [D/J]"),
  data.frame(key = "forgone_share", capability_id = names(fs), value = unlist(fs),
             note = sprintf("lost + deferred x delay / life, %s-year cutoff [J]", dy)),
  data.frame(key = c("disruption_years", "construction_job_years_per_usd_m"), capability_id = "*",
             value = c(as.numeric(dy), oc$construction_job_years_per_usd_m), note = c("cutoff length of this dataset", "research/jobs.md [D/J]")))
ja <- oc$jobs_accounting
outcome_params <- rbind(outcome_params, data.frame(
  key = c("local_multiplier", "local_multiplier_low", "local_multiplier_high", "national_net_job_share", "national_net_job_share_low",
          "national_net_job_share_high", "wage_usd", paste0("earnings_share_", names(ja$earnings_share)), "benefit_years", "benefit_discount"),
  capability_id = "*",
  value = c(unlist(ja$local_multiplier), unlist(ja$national_net_job_share)[c(1, 2, 3)], ja$wage_usd, unlist(ja$earnings_share), ja$benefit_years, ja$benefit_discount),
  note = "Bartik job accounting (research/bartik_jobs.md) [S/J]"))
rownames(outcome_params) <- NULL

# --- disruptions: ADV_CUTOFF reaches partners' Chinese inputs; ADV_US_ONLY cuts off the US only ---------------------------
pcs <- bc$pcam_partner_survival[[dy]]
disr <- rbind(
  gdis[, c("disruption_id", "capability_id", "source_class", "survival", "note")],
  data.frame(disruption_id = "ADV_CUTOFF", capability_id = c("*", "US_PCAM", "US_PCAM"), source_class = c("partner:KOR", "partner", "sourcing"),
             survival = c(bc$crisis_survival_partner, pcs, pcs),
             note = c("share of US-contracted allied output delivered in a crisis [J]", "partner pCAM: Chinese-owned nickel intermediates [J]", "partner pCAM offtake [J]")),
  data.frame(disruption_id = "ADV_US_ONLY", capability_id = "*", source_class = c("adversary", "embedded", "partner:KOR", "partner:CAN"),
             survival = c(0, 1, bc$crisis_survival_partner, bc$crisis_survival_partner),
             note = c("China cuts off the US only", "partners keep their Chinese inputs (no re-export enforcement)", "allied output delivered [J]", "allied output delivered [J]")))
disr <- disr[!duplicated(disr[, c("disruption_id", "capability_id", "source_class")]), ]
inst <- do.call(rbind, lapply(names(bc$institutions), function(n) data.frame(institution_id = n, env = "*", max_new_starts = bc$institutions[[n]]$max_new_starts, max_load = NA)))
tabs <- list(capabilities = caps, interventions = iv, disruptions = disr, institutions = inst, chain_links = links, outcome_params = outcome_params,
             interactions = pm_empty_table("interactions"), prerequisites = pm_empty_table("prerequisites"), gateways = pm_empty_table("gateways"),
             resources = pm_empty_table("resources"), resource_use = pm_empty_table("resource_use"), compacts = pm_empty_table("compacts"))
probs <- pm_validate(pm_coerce(tabs)); if (nrow(probs)) { print(probs); stop("battery chain dataset fails validation") }
unlink(list.files(out_dir, "\\.csv$", full.names = TRUE))
for (n in names(tabs)) utils::write.csv(tabs[[n]], file.path(out_dir, paste0(n, ".csv")), row.names = FALSE, na = "")
utils::write.csv(new$detail, file.path(od, paste0("chain_packages_", name, ".csv")), row.names = FALSE, na = "")

# --- scenario file from the template: dataset name, per-stage 2035 demand multipliers, existing-authority budget by year ----
tpl <- yaml::read_yaml(file.path(cfg_dir, "pilot_us", "battery_chain_scenarios.yml"))
tpl$dataset <- name
tpl$dimensions$economic$demand_2035$demand_mult <- as.list(demand_mult_2035)
yrs <- seq(tpl$base$horizon$start, tpl$base$horizon$end); eb <- bc$existing_budget_by_year
tpl$dimensions$fiscal$existing_budget$budget <- vapply(yrs, function(y) as.numeric(eb[[as.character(y)]] %||% eb$default), numeric(1))
hdr <- paste0("# GENERATED by scripts/61_build_portfolio_battery_chain.R from config/portfolio/pilot_us/battery_chain_scenarios.yml - do not edit.\n",
              "# Dataset ", name, ". 2035 demand multipliers by stage come from the two-segment driver.\n")
writeLines(c(hdr, yaml::as.yaml(tpl)), file.path(cfg_dir, paste0("scenarios_", name, ".yml")))

print(cbind(caps[, c("capability_id", "demand_target", "baseline_domestic", "baseline_partner", "baseline_adversary")], demand_2035 = round(d35[caps$capability_id], 1)), row.names = FALSE)
print(new$detail[, c("intervention_id", "strike_usd_t", "gross_capacity", "procurement_incremental_annual", "tax_expenditure_annual", "n_tranches")], row.names = FALSE, digits = 4)
cat(sprintf("Wrote %s (%d interventions, %d links)\n", out_dir, nrow(iv), nrow(links)))
