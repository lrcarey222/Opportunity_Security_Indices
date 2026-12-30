# Portfolio allocation model: US battery supply-chain portfolio dataset, linked chain (v2).
# Stages: lithium chemicals, NMC precursor (pCAM), NMC cathode, LFP cathode, anode graphite, NMC cells, LFP cells.
# Demand: two segments (EV, storage) x chemistry shares x BatPaC intensities. Chain links (chain_links.csv): cells need
# cathode and graphite, NMC cathode needs pCAM and lithium, LFP cathode needs lithium. Domestic output counts in a
# disruption only as far as trusted inputs feed it; partner output loses its China-sourced inputs unless the US backfills.
# Baselines: plant-by-plant pipeline (research/pipeline.md). Policy options: current law (research/current_law.md).
# Graphite options are taken from the graphite pilot dataset. Config: config/portfolio/pilot_us/battery_chain.yml.
#
# Usage: Rscript scripts/61_build_portfolio_battery_chain.R [--demand=low|central|high|net_zero] [--disruption-years=1|3]
#          [--pipeline=central|slip] [--links=on|off] [--programme-scale=1] [--trade=<regime>] [--trade-case=<case>]
#          [--case=<settings case>] [--override=<draw.yml>] [--tag=<suffix>] [--graphite-dataset=pilot_graphite_china_parity_learn-central_allied-central]
# AIB Explorer labels (stage, strategic choice) and the last year each legal power can be used come from the integration links
# (outputs/neis_integration/usa_batteries/links/, written by scripts/neis_integration/01_build_links.R): run that first if they change.
# --case=before_2026_12_28 and --case=before_2026_12_23 give PAM as it was until then; the other settings_cases undo one correction each,
# and several can be given with commas (--case=precursor_twice,stockpile_undiscounted).
# Writes config/portfolio/pilot_battery_chain[_demand-<x>][_dy<n>][_slip][_nolinks][_<settings case>]/ (GENERATED),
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
trade <- opt("trade", "")   # trade regime (battery_chain.yml trade$regimes); empty = untariffed Chinese prices, fixed demand
tcase <- opt("trade-case", "")   # sensitivity case (battery_chain.yml trade$sensitivity$cases)
scase <- opt("case", "")         # named settings case (battery_chain.yml settings_cases), such as precursor_twice
ovr <- opt("override", "")       # YAML file of dotted config paths -> values (joint-uncertainty draws, scripts/64)
tag <- opt("tag", "")            # dataset name suffix for override runs
psk <- as.numeric(opt("programme-scale", "1"))   # multiplies every option size cap (plants, offtake, stockpile, graphite tranches)
stopifnot(dy %in% c("1", "3"), pipe %in% c("central", "slip"))
cfg_dir <- file.path(repo_root, "config", "portfolio")
bc <- yaml::read_yaml(file.path(cfg_dir, "pilot_us", "battery_chain.yml"))
for (cs in strsplit(scase, ",", fixed = TRUE)[[1]]) {
  sc_set <- bc$settings_cases[[cs]]$set; if (is.null(sc_set)) stop("unknown --case: ", cs, " (battery_chain.yml settings_cases)")
  for (pth in names(sc_set)) bc <- pm_set_path(bc, pth, sc_set[[pth]])
}
scase <- gsub(",", "_", scase, fixed = TRUE)
bc_ref <- bc   # the configured world (no overrides, no duties): what the plant pipeline already reflects
if (nzchar(ovr)) { ov <- yaml::read_yaml(ovr); for (pth in names(ov)) bc <- pm_set_path(bc, pth, ov[[pth]]) }
if (nzchar(tcase)) {
  cs <- bc$trade$sensitivity$cases[[tcase]]; if (is.null(cs)) stop("unknown --trade-case: ", tcase)
  bc$trade <- pm_trade_case(bc$trade, cs)
}
bc$allied <- Filter(function(a) !identical(a$enabled, FALSE), bc$allied)   # options switched off in the settings
# plants of each programme the market might build unsupported, when duties or credits change or once supported plants have cut costs
market_plants <- vapply(names(bc$programmes), function(id) {
  pg <- bc$programmes[[id]]; n <- suppressWarnings(as.numeric(pg$market_candidate_plants %||% pg$max_plants))
  if (is.na(n)) stop(id, ": max_plants is not a number, so market_candidate_plants must be given"); n
}, numeric(1))
no_limit <- function(pg) identical(pg$max_plants, "demand")
if (nzchar(trade) && !any(grepl("^--graphite-dataset=", commandArgs(trailingOnly = TRUE))) && !is.null(bc$trade$graphite_dataset[[trade]]))
  gds <- bc$trade$graphite_dataset[[trade]]   # graphite options priced at the regime's US AAM price
if (psk != 1) {
  for (id in names(bc$programmes)) if (!no_limit(bc$programmes[[id]])) bc$programmes[[id]]$max_plants <- ceiling(bc$programmes[[id]]$max_plants * psk)
  for (id in names(bc$allied)) { a <- bc$allied[[id]]
    if (!is.null(a$max_plants)) bc$allied[[id]]$max_plants <- ceiling(a$max_plants * psk)
    if (!is.null(a$cap)) bc$allied[[id]]$cap <- a$cap * psk }
  for (id in names(bc$stockpiles)) bc$stockpiles[[id]]$max_tranches <- ceiling(bc$stockpiles[[id]]$max_tranches * psk)
}
if (!case %in% names(bc$segments$ev$gwh[["2030"]])) stop("--demand must be one of: ", paste(names(bc$segments$ev$gwh[["2030"]]), collapse = ", "))
name <- paste0("pilot_battery_chain", if (case != "central") paste0("_demand-", case) else "", if (dy != "1") paste0("_dy", dy) else "",
               if (pipe != "central") paste0("_", pipe) else "", if (!links_on) "_nolinks" else "", if (psk != 1) paste0("_progx", psk) else "", if (nzchar(trade)) paste0("_trade-", trade) else "", if (nzchar(tcase)) paste0("_case-", tcase) else "", if (nzchar(scase)) paste0("_", scase) else "", if (nzchar(tag)) paste0("_", tag) else "")
out_dir <- file.path(cfg_dir, name); dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
od <- file.path(repo_root, "outputs", "portfolio", "pilot_us", "battery_chain"); dir.create(od, recursive = TRUE, showWarnings = FALSE)

# --- demand by stage, 2030 and 2035 ---------------------------------------------------------------------------------
it <- bc$intensity
seg_lfp <- function(s, yr) { v <- bc$segments[[s]]$lfp_share[[yr]]; if (is.list(v)) v[[if (case %in% names(v)) case else "default"]] else v }

# --- trade regime: duties on Chinese supply raise US prices; EV and storage demand respond; US plants earn the higher
# market price (lower CfD cost) and pay more for tariffed inputs; allied offtake premiums shrink by the price rise ---------
trade_tab <- NULL
if (nzchar(trade)) {
  tr <- bc$trade
  dp <- pm_trade_prices(tr, trade, it); up <- attr(dp, "upstream")
  dpa <- pm_trade_prices(tr, tr$demand_anchor %||% "none", it)   # configured demand is projected under this regime
  av <- unlist(tr$avoided_mt_per_gwh)
  trade_tab <- do.call(rbind, lapply(c("2030", "2035"), function(yr) {
    sg <- lapply(c(ev = "ev", storage = "storage"), function(s) list(gwh = bc$segments[[s]]$gwh[[yr]][[case]], lfp_share = seg_lfp(s, yr)))
    pm_trade_deployment(tr, dp, dpa, sg, yr, av)
  }))
  for (q in seq_len(nrow(trade_tab))) {
    s <- trade_tab$segment[q]; yr <- as.character(trade_tab$year[q])
    bc$segments[[s]]$gwh[[yr]][[case]] <- trade_tab$gwh_after[q]
  }
  plant_stage <- c(lithium_us = "lithium", pcam_us = "pcam", cathode_us = "cam_nmc", cathode_lfp_us = "cam_lfp", cells_lfp_us = "cells_lfp", cells_nmc_us = "cells_nmc")
  for (pn in intersect(names(plant_stage), names(bc$plants))) {
    s <- plant_stage[[pn]]; k <- if (grepl("^cells", s)) 1e6 else 1   # $/kWh -> $/GWh
    bc$plants[[pn]]$price_social <- bc$plants[[pn]]$price            # a duty is a transfer: social value stays at the untariffed price
    bc$plants[[pn]]$price <- bc$plants[[pn]]$price + dp[[s]] * k
    bc$plants[[pn]]$var_cost_social <- bc$plants[[pn]]$var_cost      # ... and so is the duty inside input costs
    bc$plants[[pn]]$var_cost <- bc$plants[[pn]]$var_cost + up[[s]] * k
  }
  cap_stage <- c(US_LI_CHEM = "lithium", US_PCAM = "pcam", US_CAM_NMC = "cam_nmc", US_CAM_LFP = "cam_lfp", US_CELLS_NMC = "cells_nmc", US_CELLS_LFP = "cells_lfp")
  for (id in names(bc$allied)) { a <- bc$allied[[id]]
    if (is.null(a$plant) && !is.null(a$premium_per_unit) && a$capability %in% names(cap_stage)) {
      s <- cap_stage[[a$capability]]; k <- if (grepl("^cells", s)) 1e6 else 1
      bc$allied[[id]]$premium_social <- max(a$premium_per_unit, dp[[s]] * k)   # real cost per unit paid abroad: the larger of premium and price rise
      bc$allied[[id]]$premium_per_unit <- max(0, a$premium_per_unit - dp[[s]] * k)
    } }
  message(sprintf("Trade regime %s: cell price +$%.1f/kWh (NMC) +$%.1f/kWh (LFP); 2035 EV GWh x%.3f, storage GWh x%.3f", trade,
                  dp[["cells_nmc"]], dp[["cells_lfp"]], trade_tab$demand_mult[trade_tab$year == 2035 & trade_tab$segment == "ev"],
                  trade_tab$demand_mult[trade_tab$year == 2035 & trade_tab$segment == "storage"]))
}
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
# strategic labels are read from the Explorer, never typed here. They are labels: no floor or weight is derived from them.
link_dir <- file.path(repo_root, "outputs", "neis_integration", "usa_batteries", "links")
read_link <- function(f) { p <- file.path(link_dir, f); if (!file.exists(p)) stop("missing ", p, ": run scripts/neis_integration/01_build_links.R"); utils::read.csv(p, na.strings = "") }
cap_link <- read_link("capability_links.csv"); law_link <- read_link("instrument_links.csv")
cap_row <- function(id, label, unit, src, dm, pm, shares = FALSE) {
  D <- d30[[id]]; lk <- cap_link[cap_link$pam_capability == id, ]; stopifnot(nrow(lk) == 1); stage <- lk$aib_stage; posture <- lk$aib_choice
  data.frame(capability_id = id, label = label, family = "batteries", tech_id = "Batteries", stage_id = stage, aib_posture = posture,
             strategic_choice = posture, unit = unit, evidence_quality = "low", param_status = "estimated", source_ids = src,
             demand_target = round(D, 2), baseline_domestic = round(dm, 2), baseline_partner = round(pm, 2),
             baseline_adversary = round(max(0, D - dm - pm), 2), demand_sensitive = TRUE, baseline_scales_with_demand = shares)
}
SRC_P <- "EV-BAT-PIPELINE-2026"; SRC_C <- "EV-BAT-CHINA-CONTENT"
caps <- rbind(
  cap_row("US_LI_CHEM", "Battery-grade lithium chemicals (kt LCE)", "kt LCE/yr", paste(SRC_P, "EV-COMTRADE-BAT;EV-LI-OWNERSHIP", sep = ";"), dom("lithium", "2030"), par("lithium", "2030")),
  cap_row("US_PCAM", "NMC precursor (pCAM) for US cathode plants (kt)", "kt/yr", paste(SRC_P, "EV-PCAM-LFP", SRC_C, sep = ";"), dom("pcam", "2030"), par("pcam", "2030")),
  cap_row("US_CAM_NMC", "NMC/NCA cathode active material (kt)", "kt/yr", paste(SRC_P, "EV-PCAM-LFP;EV-BATPAC6", sep = ";"), dom("cam_nmc", "2030"), par("cam_nmc", "2030")),
  cap_row("US_CAM_LFP", "LFP cathode active material (kt)", "kt/yr", paste(SRC_P, "EV-PCAM-LFP;EV-BATPAC6", sep = ";"), dom("cam_lfp", "2030"), par("cam_lfp", "2030")),
  cap_row("US_GRAPHITE", "Battery-grade graphite (kt AAM)", "kt/yr", paste(SRC_P, "EV-BATPAC6;EV-COMTRADE-GRA", sep = ";"), dom("graphite", "2030"), par("graphite", "2030")),
  cap_row("US_CELLS_NMC", "NMC/NCA lithium-ion cells (GWh)", "GWh/yr", paste(SRC_P, "EV-IEA-GEVO-US-OUTLOOK", sep = ";"),
          nmc_dom("2030"), bl$cells_nmc$par_share * d30[["US_CELLS_NMC"]], shares = !nmc_capped),
  cap_row("US_CELLS_LFP", "LFP lithium-ion cells (GWh)", "GWh/yr", paste(SRC_P, "EV-PCAM-LFP;EV-IEA-GEVO-US-OUTLOOK", sep = ";"), dom("cells_lfp", "2030"), par("cells_lfp", "2030")))
demand_mult_2035 <- round(d35[caps$capability_id] / d30[caps$capability_id], 4)

# --- chain links ------------------------------------------------------------------------------------------------------
ps <- bc$partner_china_share[[dy]]
# Allied LFP cathode loses the larger of its two Chinese inputs. Iron precursor has no US substitute, so it is taken off that output
# directly (disruptions, below); the lithium link carries only the loss beyond it, which US lithium can restore. Without links
# neither applies.
iron <- if (links_on) as.numeric(ps$cam_lfp_iron) else 0
li_beyond_iron <- if (iron >= 1) 0 else max(0, round(1 - (1 - ps$cam_lfp_li) / (1 - iron), 6))
links <- data.frame(
  link_id = c("CELLN_CAM", "CELLN_AAM", "CELLL_CAM", "CELLL_AAM", "CAMN_PCAM", "CAMN_LI", "CAML_LI"),
  downstream = c("US_CELLS_NMC", "US_CELLS_NMC", "US_CELLS_LFP", "US_CELLS_LFP", "US_CAM_NMC", "US_CAM_NMC", "US_CAM_LFP"),
  input = c("US_CAM_NMC", "US_GRAPHITE", "US_CAM_LFP", "US_GRAPHITE", "US_PCAM", "US_LI_CHEM", "US_LI_CHEM"),
  intensity = c(it$cam_nmc_t_per_gwh / 1000, it$aam_t_per_gwh_nmc / 1000, it$cam_lfp_t_per_gwh / 1000, it$aam_t_per_gwh_lfp / 1000,
                it$pcam_t_per_t_cam, it$lce_t_per_t_cam_nmc, it$lce_t_per_t_cam_lfp),
  partner_china_share = c(ps$cells_nmc_cam, ps$cells_aam, ps$cells_lfp_cam, ps$cells_aam, ps$cam_nmc_pcam, ps$cam_nmc_li, li_beyond_iron),
  note = sprintf("BatPaC intensity; partner China share for a %s-year cutoff (research/china_content.md) [D/J]", dy))
if (iron > 0) links$note[links$link_id == "CAML_LI"] <- sprintf("BatPaC intensity; loss of allied output from Chinese lithium beyond the loss from Chinese iron precursor (shares %g and %g), %s-year cutoff (research/lfp_partner_iron.md) [D/J]", ps$cam_lfp_li, iron, dy)
if (!links_on) links <- links[0, ]

# --- programmes ---------------------------------------------------------------------------------------------------------
rows <- list(); au <- bc$authority
ctx_for <- function(pl, capid, unit_div, bc = get("bc", envir = globalenv())) list(market = pl$price, social = pl$price_social %||% pl$price, competitive_margin = bc$competitiveness$margin, resp = bc$response, learning = pm_learning_for(bc$learning, capid), credit_rate = bc$credit_rate, contract_years = bc$contract$years,
                                              capability_id = capid, unit_div = unit_div, scale = 1e6)
# probability that the market builds a first plant of programme id with 45X only, decided in 2027, under config b
p0_of <- function(b, id) {
  pg <- b$programmes[[id]]; pl <- b$plants[[pg$plant]]; cx <- ctx_for(pl, pg$capability, pg$unit_div, b); p <- pm_ctx_learning(pl, cx, 1)
  pm_unsupported_prob(p, pm_package_policy(b$packages[[pg$cf]], p), cx)
}
# last year each legal power can sign (Atlas, via the links); it binds only where a scenario sets institutional$enforce_end_dates
law_end <- function(k) { x <- law_link$last_signing_year[law_link$pam_kind == k]; stopifnot(length(x) == 1); as.numeric(x) }
auth <- function(k) list(institution = au[[k]]$institution, authority = au[[k]]$authority, authority_status = au[[k]]$status, authority_ends = law_end(k))
# max_plants: demand = no limit on plants. The solver needs a finite whole number, so it gets the plants that would meet all demand for
# the product with no other supply, in the larger of the two modelled years, if every plant were in its first year of production:
# demand / (expected output of one supported plant / ramp years), rounded up. No later year needs more, so the bound cannot matter.
# (Without the ramp it does in 2030: plants opening then make a third of full output.) Precursor demand is taken for all NMC cathode,
# because more US cathode plants need more of it. Not scaled by --programme-scale. Where the market would build nearly every plant anyway,
# support adds almost nothing per plant; the share it adds is then taken as at least 1%, which keeps the number finite.
plants_for_demand <- function(pg, row) {
  need <- pmax(d30, d35); need[["US_PCAM"]] <- need[["US_CAM_NMC"]] * it$pcam_t_per_t_cam
  max(1, ceiling(need[[pg$capability]] * row$ramp_years / (row$gross_capacity * max(0.01, row$additionality))))
}
# Second-wave plants left to the market (_U rows) cost nothing, so they must not follow the bound: with n1 plants finished the market
# may add n_market - n1, as many as when that number was also the limit on supported plants. The shared total leaves room for both.
market_followers <- function(fw, n_market, bound) {
  u <- vapply(fw, function(z) z$instruments == "follow_on_market", logical(1)); n1 <- vapply(fw, function(z) z$follows_min_plants, numeric(1))
  for (k in which(u)) { fw[[k]]$n_tranches <- n_market - n1[k]; fw[[k]]$tranche_cost_mult <- if (fw[[k]]$n_tranches > 1) "1" else "" }
  keep <- !u | n_market > n1; room <- bound + max(0, (n_market - n1)[u & keep])
  lapply(fw[keep], function(z) { z$follows_max_total <- room; z })
}
for (id in names(bc$programmes)) {
  pg <- bc$programmes[[id]]; pl <- bc$plants[[pg$plant]]; ctx <- ctx_for(pl, pg$capability, pg$unit_div)
  pol_fun <- function(p, y) pm_package_policy(bc$packages[[pg$pol]], p, y); cfp_fun <- function(p, y) pm_package_policy(bc$packages[[pg$cf]], p, y)
  # plants the configured world would build anyway are already in the baseline: a case that lowers P0 does not hand them to the programme
  if (nzchar(trade) || nzchar(ovr)) ctx$p0_ref <- p0_of(bc_ref, id)
  ex <- c(list(ramp_years = 3, life_years = pl$life, source_ids = "EV-PCAM-LFP;EV-BAT-PLANTS-2026;EV-CURRENT-LAW-2026"), auth(pg$kind))
  first_wave <- function(n) pm_cfd_programme(id, paste(pl$label, sprintf("- loan + %g-yr CfD at %%s + 45X", bc$contract$years %||% 15)), pl, n, pol_fun, cfp_fun, ctx, extra = c(list(exclusive_group = id), ex))
  if (no_limit(pg)) { pg$max_plants <- plants_for_demand(pg, first_wave(1)); message(sprintf("%s: no plant limit; solver bound %d plants (all demand)", id, pg$max_plants)) }
  b1 <- first_wave(pg$max_plants)
  fw <- pm_follow_on_rows(b1, pl, pg$max_plants, pol_fun, cfp_fun, ctx, extra = ex)   # second wave learns from finished plants
  rows <- c(rows, list(b1), if (no_limit(bc$programmes[[id]])) market_followers(fw, ceiling(market_plants[[id]] * psk), pg$max_plants) else fw)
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
    ann_res <- a$tranche * (a$premium_social %||% a$premium_per_unit) / (if (grepl("^US_CELLS", a$capability)) 1e6 else 1e3)
    rows[[length(rows) + 1]] <- pm_row(id, a$label, pm_fixed_numbers(a$tranche, annual = ann, res = ann_res * 8), ctx,
      c(list(delivery = "sourcing", partner_country = a$partner, instruments = "offtake", lead_time_years = 1, ramp_years = 1,
             life_years = 10, support_years = 10, n_tranches = max(1, ceiling(a$cap / a$tranche)), learning = FALSE, param_status = "illustrative"), auth("offtake")))
  }
}
for (id in names(bc$stockpiles)) {
  s <- bc$stockpiles[[id]]; net <- pm_stockpile_net_share(s$resale_share, s$hold_years, bc$trade$pv$discount); val <- s$tranche * s$value_per_unit / 1e6   # $m per tranche
  rows[[length(rows) + 1]] <- pm_row(id, sprintf("%s; covers a %s-year disruption", s$label, dy),
    pm_fixed_numbers(s$tranche / as.numeric(dy), annual = val * s$carry_rate, res = val * (net + s$carry_rate * 15)), list(capability_id = s$capability),
    c(list(delivery = "stockpile", instruments = "stockpile", equity_gross = val, equity_recovery_rate = 1 - net, lead_time_years = 1, ramp_years = 1,
           life_years = 25, support_years = 25, n_tranches = s$max_tranches, learning = FALSE, param_status = "illustrative"), auth("stockpile")))
}
# Committed 2031-35 additions from the pipeline (zero additional cost; online from 2031, so 2030 runs cannot use them). Allied ones are
# ordinary trade, not US contracts: where the delivery rate covers contracts only they carry no country, so that no contract row fits them.
scope <- bc$allied_delivery_scope; stopifnot(scope %in% c("all", "contracts", "co_funded"))
par_ctry <- if (scope == "contracts") "" else "KOR"
committed <- function(id, capid, add, delivery, partner = "", label = NULL, src = SRC_P, res = 0) if (add > 1e-6)
  rows[[length(rows) + 1]] <<- pm_row(id, label %||% sprintf("Pipeline additions %s 2030 -> 2035 (%s) [existing policy, zero additional cost]", capid, delivery),
    pm_fixed_numbers(add, res = res), list(capability_id = capid),
    list(instruments = "existing_policy", institution = "existing", authority = "existing", delivery = delivery, partner_country = partner,
         earliest_start = 2031, lead_time_years = 0, ramp_years = 1, admin_annual = 0, institution_load = 0, learning = FALSE,
         param_status = "estimated", source_ids = src))
for (s in list(c("lithium", "US_LI_CHEM"), c("pcam", "US_PCAM"), c("cam_nmc", "US_CAM_NMC"), c("cam_lfp", "US_CAM_LFP"), c("graphite", "US_GRAPHITE"), c("cells_lfp", "US_CELLS_LFP"))) {
  committed(paste0(toupper(s[1]), "_COMMITTED_DOM"), s[2], dom(s[1], "2035") - dom(s[1], "2030"), "domestic")
  committed(paste0(toupper(s[1]), "_COMMITTED_PAR"), s[2], par(s[1], "2035") - par(s[1], "2030"), "sourcing", par_ctry)
}
if (nmc_capped) {
  committed("CELLS_NMC_COMMITTED_DOM", "US_CELLS_NMC", nmc_dom("2035") - nmc_dom("2030"), "domestic")
  committed("CELLS_NMC_COMMITTED_PAR", "US_CELLS_NMC", bl$cells_nmc$par_share * (nmc_dem("2035") - nmc_dem("2030")), "sourcing", par_ctry)
}
# Plants the market now builds without new support. The investment response gives each candidate plant a counterfactual
# probability P0, and supported plants count only for P1 - P0. Whatever raises P0 above the configured world (duties, a better
# 45X, cheaper US plants, higher Chinese prices, a different investment response) must therefore also add the plants it brings:
# the increase in P0 x capacity over bc_ref, summed over the programme's candidate plants, is committed capacity at no new
# federal cost from 2031 [D/J]. Any extra 45X paid under changed credit terms is reported as credit_change_pv_usd_m. A fall in
# P0 is not subtracted: the pipeline baseline is judged plant by plant (use --pipeline=slip).
market_tab <- NULL
if (nzchar(trade) || nzchar(ovr)) {
  # expected market-built capacity over the configured candidate plants (market_candidate_plants, not --programme-scale), model units, for plants opening
  # in 2031 (when it is counted), and the social loss per unit of it (resource cost at untariffed prices)
  mk <- function(b, id) {
    pg <- b$programmes[[id]]; pl <- b$plants[[pg$plant]]; cx <- ctx_for(pl, pg$capability, pg$unit_div, b); p <- pm_ctx_learning(pl, cx, 1)
    cfp <- pm_package_policy(b$packages[[pg$cf]], p, 2031); q <- pm_project_cashflows(p, cfp)$output / pg$unit_div
    d <- pm_derive_intervention(p, cfp, list(), resp = b$response, credit = list(observed_rate = b$credit_rate), social_price = cx$social)
    list(cap = q * d$p_invest_policy * market_plants[[id]], res_unit = max(0, -d$social_npv_per_plant) / 1e6 / q)
  }
  cap_key <- c(US_LI_CHEM = "lithium", US_PCAM = "pcam", US_CAM_NMC = "cam_nmc", US_CAM_LFP = "cam_lfp", US_CELLS_LFP = "cells_lfp")
  gap35 <- function(cid) if (cid == "US_CELLS_NMC") max(0, d35[[cid]] * (1 - bl$cells_nmc$par_share) - nmc_dom("2035")) else
    max(0, d35[[cid]] - dom(cap_key[[cid]], "2035") - par(cap_key[[cid]], "2035"))   # untrusted (import) gap the market can displace
  market_tab <- do.call(rbind, lapply(names(bc$programmes), function(id) {
    cid <- bc$programmes[[id]]$capability; k1 <- mk(bc, id); m1 <- k1$cap; m0 <- mk(bc_ref, id)$cap
    mr <- min(max(0, m1 - m0) * (bc$trade$market_response_scale %||% 1), gap35(cid))
    data.frame(programme = id, capability_id = cid, market_base = m0, market_trade = m1, import_gap_2035 = gap35(cid),
               market_response = mr, resource_cost_pv = mr * k1$res_unit)
  }))
  for (q in seq_len(nrow(market_tab))) committed(paste0("MARKET_", market_tab$programme[q]), market_tab$capability_id[q], market_tab$market_response[q], "domestic",
    label = sprintf("Market response to %s: %s built without new support, 2031+ [J, investment response]", if (nzchar(trade)) paste("trade regime", trade) else "changed plant economics or 45X terms", market_tab$capability_id[q]),
    src = "EV-PRICE-DEPLOYMENT-2026", res = market_tab$resource_cost_pv[q])
}
new <- pm_rows_to_df(rows)

# --- graphite options from the graphite pilot dataset (authorities aligned with current law) ----------------------------
gdir <- file.path(cfg_dir, gds)
giv <- utils::read.csv(file.path(gdir, "interventions.csv"), colClasses = "character", na.strings = "")
gdis <- utils::read.csv(file.path(gdir, "disruptions.csv"), colClasses = "character", na.strings = "")
for (cc in setdiff(names(new$interventions), names(giv))) giv[[cc]] <- ""
dom_g <- giv$delivery == "domestic" & giv$institution == "DOE_LPO"
giv$authority_ends[dom_g] <- law_end("materials"); giv$authority_ends[giv$delivery == "sourcing"] <- law_end("offtake"); giv$authority_ends[giv$delivery == "partner"] <- law_end("allied_jv")
giv$institution[dom_g] <- au$materials$institution; giv$authority[dom_g] <- au$materials$authority; giv$authority_status[dom_g] <- au$materials$status
if (psk != 1) { nt <- suppressWarnings(as.numeric(giv$n_tranches)); ok <- !is.na(nt); giv$n_tranches[ok] <- as.character(ceiling(nt[ok] * psk))
  if ("follows_max_total" %in% names(giv)) { ft <- suppressWarnings(as.numeric(giv$follows_max_total)); fo <- !is.na(ft)
    giv$follows_max_total[fo] <- as.character(ceiling(ft[fo] * psk)); giv$n_tranches[fo] <- as.character(ceiling(ft[fo] * psk) - as.numeric(giv$follows_min_plants[fo])) } }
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
iv$jobs[newcap] <- round(vapply(okey[newcap], function(k) as.numeric(oc$jobs_per_unit[[k]]), numeric(1)) * g[newcap] / util[okey[newcap]] * a[newcap] * oc$realisation_factor, 1)
pdk <- vapply(okey[newcap], function(k) as.numeric(oc$production_delta_kt_per_unit[[k]] %||% 0), numeric(1))   # missing stage = 0 (unlist() would misalign)
iv$emissions_mt[newcap] <- signif(pdk * g[newcap] * a[newcap] * life[newcap] / 1000, 4)
fs <- oc$forgone_share[[dy]]
# segment mix of each cell stage (after any trade response): EV vs storage GWh by chemistry, 2030 and 2035
seg_mix <- function(yr) {
  g <- function(s) bc$segments[[s]]$gwh[[yr]][[case]]; l <- function(s) seg_lfp(s, yr)
  list(US_CELLS_NMC = c(ev = g("ev") * (1 - l("ev")), storage = g("storage") * (1 - l("storage"))),
       US_CELLS_LFP = c(ev = g("ev") * l("ev"), storage = g("storage") * l("storage")))
}
# deployment emissions per GWh blended by the 2035 segment mix (the EV share moves with the demand basis)
avs <- bc$trade$avoided_mt_per_gwh
dav_of <- function(yr) { mx <- seg_mix(yr)
  c(US_CELLS_NMC = sum(mx$US_CELLS_NMC * c(avs$ev_nmc, avs$storage)) / sum(mx$US_CELLS_NMC),
    US_CELLS_LFP = sum(mx$US_CELLS_LFP * c(avs$ev_lfp, avs$storage)) / sum(mx$US_CELLS_LFP)) }
dav <- dav_of("2035"); dav30 <- dav_of("2030")
outcome_params <- rbind(
  data.frame(key = "deploy_avoided_mt_per_unit", capability_id = names(dav), value = round(unname(dav), 4),
             note = "lifetime avoided Mt CO2e per GWh of cells deployed, 2035 EV/storage mix x trade.avoided_mt_per_gwh (research/deployment_emissions.md) [D/J]"),
  data.frame(key = "deploy_avoided_mt_per_unit_2030", capability_id = names(dav30), value = round(unname(dav30), 4),
             note = "as above, 2030 EV/storage mix (used for 2030 resilience years) [D/J]"),
  data.frame(key = "forgone_share", capability_id = names(fs), value = unlist(fs),
             note = sprintf("lost + deferred x delay / life, %s-year cutoff [J]", dy)),
  data.frame(key = c("disruption_years", "construction_job_years_per_usd_m"), capability_id = "*",
             value = c(as.numeric(dy), oc$construction_job_years_per_usd_m), note = c("cutoff length of this dataset", "research/jobs.md [D/J]")))
# Extra 45X against the configured law and world: a change in the credit's terms on the trusted domestic pipeline (2030 output,
# plus 2030-35 additions from 2033), and the whole credit of market-built plants added above (opening 2031). PV ($m, 3%, to base
# year). The optimiser cannot avoid this cost, so it is reported beside fiscal_pv, not inside it. Zero in the central case.
# No overlap with fiscal_pv: supported plants are charged only for the 45X beyond what their unsupported probability would claim.
credit_change <- local({
  pvc <- bc$trade$pv
  sum(vapply(names(bc$programmes), function(id) {
    pg <- bc$programmes[[id]]; p <- bc$plants[[pg$plant]]
    k <- if (pg$unit_div == 1) 1e-6 else pg$unit_div / 1e6   # $ per plant unit -> $m per model unit
    pv <- function(b, y0) { n <- pm_package_policy(b$packages[[pg$cf]], b$plants[[pg$plant]], y0); yy <- y0 + seq_len(n$incentive_years) - 1
      k * n$production_incentive * sum((1 + pvc$discount)^-(yy - pvc$base_year)) }
    same <- identical(bc$packages[[pg$cf]], bc_ref$packages[[pg$cf]])
    st <- c(US_LI_CHEM = "lithium", US_PCAM = "pcam", US_CAM_NMC = "cam_nmc", US_CAM_LFP = "cam_lfp", US_CELLS_LFP = "cells_lfp")
    v <- if (pg$capability == "US_CELLS_NMC") c(nmc_dom("2030"), nmc_dom("2035")) else c(dom(st[[pg$capability]], "2030"), dom(st[[pg$capability]], "2035"))
    mr <- if (is.null(market_tab)) 0 else sum(market_tab$market_response[market_tab$programme == id])
    (if (same) 0 else v[1] * (pv(bc, 2030) - pv(bc_ref, 2030)) + max(0, v[2] - v[1]) * (pv(bc, 2033) - pv(bc_ref, 2033))) + mr * pv(bc, 2031)
  }, numeric(1)))
})
outcome_params <- rbind(outcome_params, data.frame(key = "credit_change_pv_usd_m", capability_id = "*", value = round(credit_change, 1),
  note = "extra 45X on pipeline and market-built plants against the configured law; not in fiscal_pv [D/J]"))
ja <- oc$jobs_accounting
outcome_params <- rbind(outcome_params, data.frame(
  key = c("local_multiplier", "local_multiplier_low", "local_multiplier_high", "national_net_job_share", "national_net_job_share_low",
          "national_net_job_share_high", "wage_usd", paste0("earnings_share_", names(ja$earnings_share)), "benefit_years", "benefit_discount"),
  capability_id = "*",
  value = c(unlist(ja$local_multiplier), unlist(ja$national_net_job_share)[c(1, 2, 3)], ja$wage_usd, unlist(ja$earnings_share), ja$benefit_years, ja$benefit_discount),
  note = "Bartik job accounting (research/bartik_jobs.md) [S/J]"))
# EV assembly value at risk (docs/portfolio/EV_ASSEMBLY_DESIGN.md): thousand US-assembled vehicles per GWh of each cell stage's
# trusted supply (EV share of the stage's demand x 1000 / kWh per vehicle), value added per thousand vehicles, lost and social shares
vh <- bc$vehicles
if (!is.null(vh)) {
  vk <- do.call(rbind, lapply(c("2030", "2035"), function(yr) { m <- seg_mix(yr)
    do.call(rbind, lapply(names(m), function(cid) data.frame(key = paste0("vehicles_k_per_unit_", yr), capability_id = cid,
      value = signif(m[[cid]][["ev"]] / sum(m[[cid]]) * 1000 / vh$kwh_per_vehicle[[cid]], 5),
      note = sprintf("EV share %.3f of %s demand x 1000 / %g kWh per vehicle [D]", m[[cid]][["ev"]] / sum(m[[cid]]), yr, vh$kwh_per_vehicle[[cid]])))) }))
  outcome_params <- rbind(outcome_params, vk, data.frame(
    key = c("vehicle_value_usd_m_per_k", "vehicle_lost_share", "vehicle_social_share"), capability_id = "*",
    value = c(vh$value_added_usd / 1000, vh$lost_share[[dy]], vh$social_share[[dy]]),
    note = c("value added per thousand vehicles, assembly + domestic parts (research/ev_cutoff_value.md) [D]",
             sprintf("share of the vehicle-equivalent cell shortfall lost, net of catch-up, %s-year cutoff [J]", dy),
             sprintf("real-loss share of value added (idle labour and plant), %s-year cutoff [J]", dy))))
  if (is.null(trade_tab)) outcome_params <- rbind(outcome_params, data.frame(key = "cutoff_probability_annual", capability_id = "*",
    value = bc$trade$cutoff_probability_annual %||% NA_real_, note = "annual probability of the cutoff [J]"))
}
if (!is.null(trade_tab)) {
  # tariff revenue on Chinese supply still imported (baseline adversary volume, 2035 scaled by demand growth)
  stg <- c(US_LI_CHEM = "lithium", US_PCAM = "pcam", US_CAM_NMC = "cam_nmc", US_CAM_LFP = "cam_lfp", US_GRAPHITE = "aam", US_CELLS_NMC = "cells_nmc", US_CELLS_LFP = "cells_lfp")
  # direct imports only: Chinese cells, plus LFP CAM and AAM net of what is inside imported cells (tariffed as cells). Lithium,
  # pCAM and NMC CAM imports from China are small (Chile/Argentina, Korea/Japan) and are left out [J]. The precursor US cathode
  # plants need has no trusted supply on record, but nothing shows it comes from China either, so no revenue is counted on it.
  direct_imports <- function(v) {
    c(cells_nmc = v[["cells_nmc"]], cells_lfp = v[["cells_lfp"]],
      cam_lfp = max(0, v[["cam_lfp"]] - v[["cells_lfp"]] * it$cam_lfp_t_per_gwh / 1000),
      aam = max(0, v[["aam"]] - (v[["cells_nmc"]] * it$aam_t_per_gwh_nmc + v[["cells_lfp"]] * it$aam_t_per_gwh_lfp) / 1000))
  }
  adv <- function(yr) {   # untrusted (import) volume by stage in the dataset as solved, before any new policy
    D <- if (yr == "2030") d30 else d35
    v <- vapply(names(stg), function(cid) {
      mr <- if (yr == "2035" && !is.null(market_tab)) sum(market_tab$market_response[market_tab$capability_id == cid]) else 0
      # until 2026-12-28 duty was also counted on Chinese NMC cells that market-built US plants replace
      if (cid == "US_CELLS_NMC") return(max(0, D[[cid]] - nmc_dom(yr) - bl$cells_nmc$par_share * D[[cid]] - if (isFALSE(bc$trade$market_cuts_nmc_cell_duty)) 0 else mr))
      s <- c(US_LI_CHEM = "lithium", US_PCAM = "pcam", US_CAM_NMC = "cam_nmc", US_CAM_LFP = "cam_lfp", US_GRAPHITE = "graphite", US_CELLS_LFP = "cells_lfp")[[cid]]
      max(0, D[[cid]] - dom(s, yr) - par(s, yr) - mr)
    }, numeric(1))
    stats::setNames(v, stg)
  }
  vol30 <- adv("2030"); vol35 <- adv("2035")
  rev30 <- pm_trade_revenue(bc$trade, trade, direct_imports(vol30)); rev35 <- pm_trade_revenue(bc$trade, trade, direct_imports(vol35))
  # foreign rent: the price rise US buyers pay on partner (allied) supply, which leaves the US ($m/yr; domestic producer rents
  # and tariff revenue are transfers within the US). Volumes are the dataset's partner baselines by stage.
  dpc <- c(lithium = dp[["lithium"]], pcam = dp[["pcam"]], cam_nmc = dp[["cam_nmc"]], cam_lfp = dp[["cam_lfp"]], aam = dp[["aam"]],
           cells_nmc = dp[["cells_nmc"]], cells_lfp = dp[["cells_lfp"]])
  par_vol <- function(yr) {
    D <- if (yr == "2030") d30 else d35
    c(lithium = par("lithium", yr), pcam = par("pcam", yr), cam_nmc = par("cam_nmc", yr), cam_lfp = par("cam_lfp", yr), aam = par("graphite", yr),
      cells_nmc = bl$cells_nmc$par_share * D[["US_CELLS_NMC"]], cells_lfp = par("cells_lfp", yr))
  }
  rent <- function(yr) { v <- par_vol(yr); sum(dpc * v * ifelse(grepl("^cells", names(v)), 1, 1e-3)) }   # $/kWh x GWh = $m; $/t x kt / 1e3 = $m
  yr_sum <- function(col, y) sum(trade_tab[[col]][trade_tab$year == y])
  pv <- bc$trade$pv
  tv <- c(trade_cell_price_rise_nmc_usd_kwh = dp[["cells_nmc"]], trade_cell_price_rise_lfp_usd_kwh = dp[["cells_lfp"]],
          trade_gwh_lost_2030 = yr_sum("gwh_lost", 2030), trade_gwh_lost_2035 = yr_sum("gwh_lost", 2035),
          trade_buyer_cost_usd_m_2035 = yr_sum("buyer_cost_usd_m", 2035),
          trade_buyer_cost_pv_usd_m = pm_trade_pv(yr_sum("buyer_cost_usd_m", 2030), yr_sum("buyer_cost_usd_m", 2035), pv),
          trade_deadweight_pv_usd_m = pm_trade_pv(yr_sum("deadweight_usd_m", 2030), yr_sum("deadweight_usd_m", 2035), pv),
          trade_revenue_pv_usd_m = pm_trade_pv(rev30, rev35, pv),
          trade_revenue_2035_cells_lfp = pm_trade_revenue(bc$trade, trade, direct_imports(vol35)["cells_lfp"]),
          trade_revenue_2035_cells_nmc = pm_trade_revenue(bc$trade, trade, direct_imports(vol35)["cells_nmc"]),
          trade_revenue_2035_cam_lfp = pm_trade_revenue(bc$trade, trade, direct_imports(vol35)["cam_lfp"]),
          trade_revenue_2035_aam = pm_trade_revenue(bc$trade, trade, direct_imports(vol35)["aam"]),
          trade_foreign_rent_pv_usd_m = pm_trade_pv(rent("2030"), rent("2035"), pv),
          trade_deployment_emissions_mt_2035 = yr_sum("deployment_emissions_mt", 2035),
          trade_deployment_emissions_mt_cum = pm_trade_pv(yr_sum("deployment_emissions_mt", 2030), yr_sum("deployment_emissions_mt", 2035),
                                                          utils::modifyList(pv, list(discount = 0))))
  outcome_params <- rbind(outcome_params,
    data.frame(key = names(tv), capability_id = "*", value = unname(tv), note = sprintf("trade regime %s (research/price_deployment_parameters.csv) [D/J]", trade)),
    data.frame(key = "cutoff_probability_annual", capability_id = "*", value = bc$trade$cutoff_probability_annual %||% NA_real_,
               note = "annual probability of the cutoff, for transition potential per year [J]"))
  trade_tab$regime <- trade
  utils::write.csv(trade_tab, file.path(od, paste0("trade_effects_", name, ".csv")), row.names = FALSE)
  utils::write.csv(market_tab, file.path(od, paste0("trade_market_response_", name, ".csv")), row.names = FALSE)
}
rownames(outcome_params) <- NULL

# --- disruptions: ADV_CUTOFF reaches partners' Chinese inputs; ADV_US_ONLY cuts off the US only ---------------------------
# Allied output is delivered at the rate dlv (political) x what survives the loss of Chinese inputs that the US cannot replace: nickel
# for precursor, iron precursor for LFP cathode. pm_survival() reads a country row before a capability row, so where the rate covers all
# allied supply there are no country rows at all; where it covers contracts only, each contract country gets its own set.
pcs <- bc$pcam_partner_survival[[dy]]; dlv <- bc$crisis_survival_partner
disr <- if (scope == "co_funded") {   # until 2026-12-28: only co-funded plants (class "partner" with a country) were reached
  rbind(
    gdis[, c("disruption_id", "capability_id", "source_class", "survival", "note")],
    data.frame(disruption_id = "ADV_CUTOFF", capability_id = c("*", "US_PCAM", "US_PCAM"), source_class = c("partner:KOR", "partner", "sourcing"),
               survival = c(bc$crisis_survival_partner, pcs, pcs),
               note = c("share of US-contracted allied output delivered in a crisis [J]", "partner pCAM: Chinese-owned nickel intermediates [J]", "partner pCAM offtake [J]")),
    data.frame(disruption_id = "ADV_US_ONLY", capability_id = "*", source_class = c("adversary", "embedded", "partner:KOR", "partner:CAN"),
               survival = c(0, 1, bc$crisis_survival_partner, bc$crisis_survival_partner),
               note = c("China cuts off the US only", "partners keep their Chinese inputs (no re-export enforcement)", "allied output delivered [J]", "allied output delivered [J]")),
    if (iron > 0) data.frame(disruption_id = "ADV_CUTOFF", capability_id = "US_CAM_LFP", source_class = c("partner", "sourcing"), survival = 1 - iron,
                             note = "share left without Chinese iron precursor, which the US cannot replace [J]"))
} else {
  lost <- c(US_PCAM = pcs, if (iron > 0) c(US_CAM_LFP = 1 - iron))
  why <- c(US_PCAM = "Chinese-owned nickel intermediates", US_CAM_LFP = "Chinese iron precursor, which the US cannot replace")
  row <- function(d, cap, cls, s, note) data.frame(disruption_id = d, capability_id = cap, source_class = cls, survival = s, note = note)
  # rows for one set of source classes: everything at rate r; in the main cutoff the two products above at r x what survives
  set <- function(d, cls, r) rbind(
    if (r < 1) row(d, "*", cls, r, "share of allied output delivered in a crisis [J]"),
    if (d == "ADV_CUTOFF") do.call(rbind, lapply(names(lost), function(k) row(d, k, cls, r * lost[[k]],
      paste0(if (r < 1) "share delivered in a crisis x ", "share left without ", why[[k]], " [J]")))))
  cls <- c("partner", "sourcing", "joint")
  signed <- unique(iv[iv$delivery %in% cls & iv$instruments != "existing_policy", c("delivery", "partner_country")])
  keyed <- if (scope == "contracts") paste0(signed$delivery, ":", signed$partner_country)
  both <- function(d) rbind(set(d, cls, if (scope == "all") dlv else 1), if (length(keyed)) set(d, keyed, dlv))
  rbind(gdis[!grepl("^(partner|sourcing|joint)", gdis$source_class), c("disruption_id", "capability_id", "source_class", "survival", "note")],
        both("ADV_CUTOFF"),
        row("ADV_US_ONLY", "*", "adversary", 0, "China cuts off the US only"),
        row("ADV_US_ONLY", "*", "embedded", 1, "partners keep their Chinese inputs (no re-export enforcement)"),
        both("ADV_US_ONLY"))
}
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
# expected-value weight on EV assembly value kept: annual cutoff probability x PV annuity over the fiscal horizon, so $1 of value
# kept in a cutoff is worth p x sum of discount factors of federal PV
uses_veh <- function(z) !is.null(z$objective$weights$vehicle_value) || !is.null(z$objective$epsilon$vehicle_loss_max_share) || !is.null(z$objective$epsilon$vehicle_loss_max)
if (is.null(vh)) tpl$scenarios <- tpl$scenarios[!vapply(tpl$scenarios, uses_veh, logical(1))] else {
  pc <- bc$trade$cutoff_probability_annual
  if (is.null(pc) || is.na(as.numeric(pc))) stop("trade.cutoff_probability_annual is needed for the AUTO vehicle_value weight")
  # by period: value kept is tested in each period's own year (vehicles$value_periods), so lapsed purchases stop earning it
  pvc <- bc$trade$pv; vp <- vh$value_periods
  ann <- vapply(vp, function(z) sum((1 + pvc$discount)^-(seq(z$from, z$to) - pvc$base_year)), numeric(1))
  ew <- as.numeric(pc) * sum(ann)
  periods <- lapply(seq_along(vp), function(q) list(year = as.integer(vp[[q]]$year), share = round(ann[q] / sum(ann), 6)))
  for (s in names(tpl$scenarios)) if (identical(tpl$scenarios[[s]]$objective$weights$vehicle_value, "AUTO")) {
    tpl$scenarios[[s]]$objective$weights$vehicle_value <- round(ew, 4); tpl$scenarios[[s]]$objective$vehicle_periods <- periods }
}
hdr <- paste0("# GENERATED by scripts/61_build_portfolio_battery_chain.R from config/portfolio/pilot_us/battery_chain_scenarios.yml - do not edit.\n",
              "# Dataset ", name, ". 2035 demand multipliers by stage come from the two-segment driver.\n")
writeLines(c(hdr, yaml::as.yaml(tpl)), file.path(cfg_dir, paste0("scenarios_", name, ".yml")))

print(cbind(caps[, c("capability_id", "demand_target", "baseline_domestic", "baseline_partner", "baseline_adversary")], demand_2035 = round(d35[caps$capability_id], 1)), row.names = FALSE)
print(new$detail[, c("intervention_id", "strike_usd_t", "gross_capacity", "procurement_incremental_annual", "tax_expenditure_annual", "n_tranches")], row.names = FALSE, digits = 4)
cat(sprintf("Wrote %s (%d interventions, %d links)\n", out_dir, nrow(iv), nrow(links)))
