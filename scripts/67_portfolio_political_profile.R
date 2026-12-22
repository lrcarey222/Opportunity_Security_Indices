# Political profile, step 2: who gains, who pays and who is exposed, by state and congressional district, for solved
# battery-chain portfolios and trade regimes (docs/portfolio/POLITICAL_PROFILE.md). Reporting only; the model is unchanged.
#
# Inputs: config/portfolio/pilot_us/political/ (scripts/66), outputs/portfolio/<dataset>/portfolio_*.csv and outcomes.csv
#   (scripts/55), outputs/portfolio/pilot_us/battery_chain/trade_effects_*.csv (scripts/61 --trade), battery_chain.yml (trade.pv).
# Writes outputs/portfolio/pilot_us/battery_chain/political/:
#   gains_<dataset>.csv     scenario x siting rule x state x district: jobs, investment, federal PV of the US plants funded
#   breadth_<dataset>.csv   scenario x siting rule: states, districts, concentration, party shares, Senate delegations, EV exposure
#   exposure_<dataset>.csv  scenario x state x district: EV value and vehicles lost in a cutoff, as solved and with no new policy
#   who_pays.csv            trade regime x state: PV buyer cost of the duties (EV and storage buyers)
#
# Usage: Rscript scripts/67_portfolio_political_profile.R [--datasets=pilot_battery_chain,pilot_battery_chain_dy3,...]

repo_root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  starts <- c(if (length(fa)) dirname(sub("^--file=", "", fa[1])), getwd())
  for (start in starts) {
    d <- normalizePath(start, winslash = "/", mustWork = FALSE)
    repeat { if (dir.exists(file.path(d, "R", "portfolio"))) return(d); if (dirname(d) == d) break; d <- dirname(d) }
  }
  stop("Cannot find the repo root.")
})
source(file.path(repo_root, "R", "political", "pm_political.R"))
source(file.path(repo_root, "R", "portfolio", "pm_trade.R"))
opt <- function(name, default) { a <- grep(paste0("^--", name, "="), commandArgs(trailingOnly = TRUE), value = TRUE); if (length(a)) sub(paste0("^--", name, "="), "", a[1]) else default }
`%||%` <- function(a, b) if (is.null(a)) b else a
datasets <- strsplit(opt("datasets", "pilot_battery_chain,pilot_battery_chain_dy3,pilot_battery_chain_demand-export"), ",")[[1]]
pol <- file.path(repo_root, "config", "portfolio", "pilot_us", "political")
bcd <- file.path(repo_root, "outputs", "portfolio", "pilot_us", "battery_chain")
od <- file.path(bcd, "political"); dir.create(od, recursive = TRUE, showWarnings = FALSE)
rd <- function(f) {   # district codes stay text ("02"); a blank district (site known only to its state) is NA
  if (!file.exists(f)) return(NULL)
  x <- utils::read.csv(f, stringsAsFactors = FALSE, colClasses = c(district = "character")); x$district[!nzchar(x$district)] <- NA; x
}
sites <- rd(file.path(pol, "plant_sites.csv")); if (is.null(sites)) stop("run scripts/66 first")
districts <- rd(file.path(pol, "districts.csv")); states <- utils::read.csv(file.path(pol, "states.csv"), stringsAsFactors = FALSE)
alloc <- if (file.exists(file.path(pol, "state_allocation.csv"))) utils::read.csv(file.path(pol, "state_allocation.csv"), stringsAsFactors = FALSE) else NULL
ev_plants <- rd(file.path(pol, "ev_plant_sites.csv"))
if (is.null(alloc)) message("No state_allocation.csv: who-pays and EV exposure are skipped")
party_of <- function(st, d) districts$party[match(paste(st, d), paste(districts$state, districts$district))]
rules <- c("cluster", "spread", "concentrated")
wcsv <- function(x, n) utils::write.csv(x, file.path(od, n), row.names = FALSE, na = "")

for (ds in datasets) {
  dd <- file.path(repo_root, "outputs", "portfolio", ds)
  if (!dir.exists(dd)) { message("skip ", ds, ": no outputs"); next }
  oc <- utils::read.csv(file.path(dd, "outcomes.csv"), stringsAsFactors = FALSE); oc <- oc[!duplicated(oc$scenario), , drop = FALSE]
  scen <- oc$scenario
  gains <- list(); breadth <- list(); expo <- list()
  for (s in scen) {
    pf <- file.path(dd, sprintf("portfolio_%s.csv", s))
    p <- if (file.exists(pf)) utils::read.csv(pf, stringsAsFactors = FALSE) else NULL
    o <- oc[oc$scenario == s, ]
    ex <- NULL
    if (!is.null(alloc) && "ev_value_lost_usd_m" %in% names(o)) {
      ex <- pol_exposure(o$ev_value_lost_usd_m, o$ev_vehicles_lost_k, alloc, ev_plants)
      exb <- pol_exposure(o$ev_value_lost_baseline_usd_m, o$ev_vehicles_lost_baseline_k, alloc, ev_plants)
      ex$value_lost_baseline <- exb$value_lost[match(paste(ex$state, ex$district), paste(exb$state, exb$district))]
      ex$party <- party_of(ex$state, ex$district)
      expo[[s]] <- cbind(scenario = s, ex)
    }
    for (r in rules) {
      g <- pol_allocate_gains(p, sites, r)
      if (nrow(g)) { g$party <- party_of(g$state, g$district); gains[[paste(s, r)]] <- cbind(scenario = s, rule = r, g) }
      b <- pol_breadth(g, districts, states)
      b$fiscal_pv_total <- sum(g$fiscal_pv); b$fiscal_pv_us_sited <- sum(g$fiscal_pv[g$state != "abroad/national"])
      b$jobs_us_sited <- sum(g$jobs[g$state != "abroad/national"]); b$investment_us_sited <- sum(g$investment[g$state != "abroad/national"])
      b$ev_value_lost_usd_m <- o$ev_value_lost_usd_m %||% NA; b$ev_value_protected_usd_m <- o$ev_value_protected_usd_m %||% NA
      b$ev_exposed_states <- if (is.null(ex)) NA else length(unique(ex$state[ex$value_lost > 0]))
      breadth[[paste(s, r)]] <- cbind(scenario = s, rule = r, b)
    }
  }
  if (length(gains)) wcsv(do.call(rbind, gains), sprintf("gains_%s.csv", ds))
  wcsv(do.call(rbind, breadth), sprintf("breadth_%s.csv", ds))
  if (length(expo)) wcsv(do.call(rbind, expo), sprintf("exposure_%s.csv", ds))
  message(sprintf("%s: %d scenarios", ds, length(scen)))
}

# --- who pays: PV buyer cost of each trade regime's duties, by state ----------------------------------------------------
if (!is.null(alloc)) {
  pv <- yaml::read_yaml(file.path(repo_root, "config", "portfolio", "pilot_us", "battery_chain.yml"))$trade$pv
  tf <- list.files(bcd, "^trade_effects_pilot_battery_chain_trade-[a-z_]+\\.csv$", full.names = TRUE)
  wp <- do.call(rbind, lapply(tf, function(f) {
    te <- utils::read.csv(f, stringsAsFactors = FALSE)
    segpv <- function(sg) pm_trade_pv(sum(te$buyer_cost_usd_m[te$segment == sg & te$year == 2030]), sum(te$buyer_cost_usd_m[te$segment == sg & te$year == 2035]), pv)
    w <- pol_who_pays(segpv("ev"), segpv("storage"), alloc)
    cbind(regime = sub("^trade_effects_pilot_battery_chain_trade-(.*)\\.csv$", "\\1", basename(f)), w)
  }))
  wcsv(wp, "who_pays.csv")
}
cat("Wrote", od, "\n")
