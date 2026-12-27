# Economic impact, step 2: GDP (value added) and direct + supplier jobs of the US plants each solved portfolio funds, and the
# battery trade balance with and without it.
# Reporting only; the model is unchanged. Method and caveats: docs/portfolio/ECONOMIC_IMPACT.md.
#
# Inputs: config/portfolio/pilot_us/economy/{io_multipliers.csv (scripts/68), stage_recipes.csv}, plant prices in
#   battery_chain.yml and graphite_plants.yml, config/portfolio/<dataset>/interventions.csv, outputs/portfolio/<dataset>/.
# Writes outputs/portfolio/pilot_us/battery_chain/economy/: stage_impacts.csv (per $ of output and per $ of capex) and
#   gdp_jobs.csv (dataset x scenario x case):
#     central         untariffed import-parity prices, learned costs at maturity, central US content of purchases
#     us_content_low / us_content_high   low or high US-made share of inputs and equipment
#     first_plant     no cost learning
#     current_duties  output and battery inputs valued at US prices under the December 2026 duties (same plants)
#   trade_balance.csv (dataset x scenario x year: totals) and trade_balance_stages.csv (by stage; scenario NO_NEW_POLICY = pipeline only)
#
# Usage: Rscript scripts/69_portfolio_gdp_jobs.R [--datasets=pilot_battery_chain,...]

repo_root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  starts <- c(if (length(fa)) dirname(sub("^--file=", "", fa[1])), getwd())
  for (start in starts) {
    d <- normalizePath(start, winslash = "/", mustWork = FALSE)
    repeat { if (dir.exists(file.path(d, "R", "portfolio"))) return(d); if (dirname(d) == d) break; d <- dirname(d) }
  }
  stop("Cannot find the repo root.")
})
source(file.path(repo_root, "R", "economy", "pm_economy.R")); source(file.path(repo_root, "R", "economy", "pm_trade_balance.R"))
for (f in sort(list.files(file.path(repo_root, "R", "portfolio"), "\\.R$", full.names = TRUE))) source(f)
a <- sub("^--datasets=", "", grep("^--datasets=", commandArgs(trailingOnly = TRUE), value = TRUE))
datasets <- if (length(a)) strsplit(a, ",")[[1]] else c("pilot_battery_chain", "pilot_battery_chain_dy3", "pilot_battery_chain_slip", "pilot_battery_chain_demand-export")
# datasets built before the model corrections of 2026-12-22 have no second-wave rows; their costs and plants are not comparable
for (ds in datasets) if (!"follows" %in% names(utils::read.csv(file.path(repo_root, "config", "portfolio", ds, "interventions.csv"), nrows = 1)))
  stop(ds, " was built before the corrections of 2026-12-22: rebuild it (scripts/61) and solve it again (scripts/55) first")
cfg <- file.path(repo_root, "config", "portfolio"); eco <- file.path(cfg, "pilot_us", "economy")
od <- file.path(repo_root, "outputs", "portfolio", "pilot_us", "battery_chain", "economy"); dir.create(od, recursive = TRUE, showWarnings = FALSE)
mult <- utils::read.csv(file.path(eco, "io_multipliers.csv"), colClasses = c(bea_code = "character"))
rec <- utils::read.csv(file.path(eco, "stage_recipes.csv"), colClasses = c(bea_code = "character")); rec$tracked <- rec$tracked == "TRUE" | rec$tracked == TRUE
bc <- yaml::read_yaml(file.path(cfg, "pilot_us", "battery_chain.yml")); gp <- yaml::read_yaml(file.path(cfg, "pilot_us", "graphite_plants.yml"))
plants <- list(US_CELLS_NMC = bc$plants$cells_nmc_us, US_CELLS_LFP = bc$plants$cells_lfp_us, US_CAM_NMC = bc$plants$cathode_us, US_CAM_LFP = bc$plants$cathode_lfp_us,
               US_PCAM = bc$plants$pcam_us, US_LI_CHEM = bc$plants$lithium_us, GRA_SYN = gp$plants$synthetic_us, GRA_NAT = gp$plants$natural_us)
net <- unlist(bc$outcomes$jobs_accounting$national_net_job_share)[c(2, 1, 3)]     # low, central, high
stopifnot(setequal(names(plants), unique(rec$stage)))

stage_table <- function(case) do.call(rbind, lapply(names(plants), function(s) {
  p <- plants[[s]]; op <- rec[rec$stage == s & rec$kind == "opex", ]; cx <- rec[rec$stage == s & rec$kind == "capex", ]
  unit_cost <- p$var_cost + p$fixed_opex / (p$capacity * p$utilization); cap_cost <- p$capex / p$capacity
  if (abs(sum(op$usd_per_unit) / unit_cost - 1) > 1e-3) stop(s, ": operating recipe does not sum to the plant config; update stage_recipes.csv")
  if (abs(sum(cx$usd_per_unit[cx$bea_code != "SHARE"]) / cap_cost - 1) > 1e-3) stop(s, ": capex recipe does not sum to the plant config")
  sh <- cx[cx$bea_code == "SHARE", ]; share <- suppressWarnings(as.numeric(switch(case, central = sh$usd_per_unit, low = sh$high, high = sh$low)))   # low US content = high import share
  if (!length(share) || is.na(share)) share <- min(0.95, max(0.05, sh$usd_per_unit + c(low = 0.15, central = 0, high = -0.15)[[case]]))
  op$us_share <- suppressWarnings(as.numeric(op[[paste0("us_", case)]]))
  o <- pme_recipe_impact(op, mult[mult$purpose == "intermediate", ], p$price)
  k <- pme_recipe_impact(cx, mult[mult$purpose == "investment", ], import_share = share)
  data.frame(recipe = s, us_content = case, equipment_import_share = share, price = p$price, unit_scale = if (grepl("CELLS", s)) 1 else 1000, o,
             capex_unallocated = k$unallocated / cap_cost, capex_va = k$supplier_va / cap_cost, capex_jobs = k$supplier_jobs / cap_cost)
}))
cases <- lapply(c(central = "central", us_content_low = "low", us_content_high = "high"), stage_table)
cases$first_plant <- cases$central
# US prices under current duties: output price + rise at the stage; battery inputs + the rise passed on from upstream stages
dp <- pm_trade_prices(bc$trade, "current", bc$intensity); up <- attr(dp, "upstream")
sk <- c(US_CELLS_NMC = "cells_nmc", US_CELLS_LFP = "cells_lfp", US_CAM_NMC = "cam_nmc", US_CAM_LFP = "cam_lfp", US_PCAM = "pcam", US_LI_CHEM = "lithium", GRA_SYN = "aam", GRA_NAT = "aam")
cases$current_duties <- within(cases$central, { k <- ifelse(grepl("CELLS", recipe), 1e6, 1); s <- sk[recipe]; u <- vapply(s, function(q) as.numeric(up[[q]] %||% 0), numeric(1))
  price <- price + unlist(dp)[s] * k; purchases <- purchases + u * k; purchases_tracked <- purchases_tracked + u * k; rm(k, s, u) })
lc <- list(b = bc$learning$b, annual = bc$learning$opex_learning_annual, years = bc$learning$opex_learning_years)
st <- cases$central
out <- data.frame(stage = st$recipe, price = st$price, direct_va_share = st$direct_va / st$price, supplier_va_share = st$supplier_va / st$price, tracked_input_share = st$purchases_tracked / st$price,
                  labour_share = st$labour / st$price, supplier_jobs_per_usd_m_output = st$supplier_jobs * 1e6 / st$price, equipment_import_share = st$equipment_import_share,
                  construction_va_per_usd = st$capex_va, construction_job_years_per_usd_m = st$capex_jobs * 1e6)
out[, -1] <- signif(out[, -1], 4); utils::write.csv(out, file.path(od, "stage_impacts.csv"), row.names = FALSE); print(out[, 1:7], row.names = FALSE, digits = 2)
key_of <- function(d) ifelse(grepl("^GRA_SYN_", d$intervention_id), "GRA_SYN", ifelse(d$capability_id == "US_GRAPHITE", "GRA_NAT", d$capability_id))

res <- list()
for (ds in datasets) {
  dd <- file.path(repo_root, "outputs", "portfolio", ds); f <- list.files(dd, "^portfolio_.*\\.csv$")
  if (!length(f)) { message("skip ", ds, ": no solved portfolios"); next }
  iv <- utils::read.csv(file.path(cfg, ds, "interventions.csv"), stringsAsFactors = FALSE)
  sm <- utils::read.csv(file.path(dd, "scenario_summary.csv"))
  for (z in f) { s <- sub("^portfolio_(.*)\\.csv$", "\\1", z); p <- utils::read.csv(file.path(dd, z), stringsAsFactors = FALSE)
    ad <- pme_added_output(p, pme_rows_at(p, iv, pm_row_at))
    for (cs in names(cases)) res[[length(res) + 1]] <- cbind(dataset = ds, scenario = s, case = cs, fiscal_pv = sm$fiscal_pv[sm$scenario == s], pme_portfolio_impact(ad, cases[[cs]], key_of, if (cs == "first_plant") list() else lc, net)) }
}
g <- do.call(rbind, res); g[, -(1:3)] <- lapply(g[, -(1:3)], signif, 5)
utils::write.csv(g, file.path(od, "gdp_jobs.csv"), row.names = FALSE)
w <- g[g$case == "central" & g$scenario %in% c("CELLS50_2035", "CELLS80_2035", "STAGES80_2035", "EVVALUE_EXPECTED_2035", "EVLOSS10_2035", "B1000_2035"), ]
options(width = 230); print(w[, c("dataset", "scenario", "fiscal_pv", "output_value", "direct_va", "supplier_va", "gdp", "direct_jobs", "supplier_jobs", "jobs", "construction_va", "construction_job_years", "investment")], row.names = FALSE, digits = 4)
r <- g[g$dataset == datasets[1] & g$scenario == "CELLS80_2035", c("case", "output_value", "direct_va", "supplier_va", "gdp", "direct_jobs", "supplier_jobs", "jobs", "direct_jobs_net_low", "direct_jobs_net", "direct_jobs_net_high", "construction_va", "construction_job_years")]
print(r, row.names = FALSE, digits = 4)

# --- trade balance, 2030 and 2035, against the pipeline with no new policy ---------------------------------------------
px <- stats::setNames(vapply(plants, function(p) as.numeric(p$price), numeric(1)), names(plants)); px[["US_GRAPHITE"]] <- px[["GRA_NAT"]]
NO_ORIGIN <- "US_PCAM"   # its partner baseline is precursor already inside imported cathode, not a supply for US cathode plants
tot <- list(); stg <- list()
for (ds in datasets) {
  dd <- file.path(repo_root, "outputs", "portfolio", ds); f <- list.files(dd, "^portfolio_.*\\.csv$"); if (!length(f)) next
  rdc <- function(n) utils::read.csv(file.path(cfg, ds, paste0(n, ".csv")), stringsAsFactors = FALSE)
  iv <- rdc("interventions"); cp <- rdc("capabilities"); lk <- rdc("chain_links"); caps <- cp$capability_id; us1 <- stats::setNames(ifelse(grepl("CELLS", caps), 1, 1000), caps)
  dm <- unlist(yaml::read_yaml(file.path(cfg, paste0("scenarios_", ds, ".yml")))$dimensions$economic$demand_2035$demand_mult)[caps]
  com <- iv[iv$instruments %in% "existing_policy" & iv$delivery != "stockpile", ]; com$tranches_used <- 1; com$start_year <- com$earliest_start
  vol <- function(p, y) pmt_volumes(p, if (is.null(p) || !nrow(p)) iv else pme_rows_at(p, iv, pm_row_at), y, caps)
  bal <- function(p, y) {   # p: portfolio rows other than the committed pipeline
    m <- if (y >= 2035) dm else 1 + (dm - 1) * (y - 2030) / 5; sc <- ifelse(cp$baseline_scales_with_demand, m, 1); c0 <- vol(com[!(com$capability_id %in% NO_ORIGIN & com$delivery != "domestic"), ], y); v <- vol(p, y)
    fin <- grepl("CELLS", caps)
    pmt_value(pmt_balance(stats::setNames(cp$baseline_domestic * sc + c0$us + v$us, caps), stats::setNames(ifelse(caps %in% NO_ORIGIN, 0, cp$baseline_partner * sc) + c0$ally + v$ally, caps),
                          stats::setNames((cp$demand_target * m)[fin], caps[fin]), lk, NO_ORIGIN), px, us1) }
  net <- function(b) sum(b$exports_usd_m) - sum(b$imports_usd_m)
  for (y in c(2030, 2035)) {
    b0 <- bal(NULL, y); stg[[length(stg) + 1]] <- cbind(dataset = ds, scenario = "NO_NEW_POLICY", year = y, b0)
    for (z in f) { s <- sub("^portfolio_(.*)\\.csv$", "\\1", z); p <- utils::read.csv(file.path(dd, z), stringsAsFactors = FALSE)
      p <- p[!p$intervention_id %in% com$intervention_id, , drop = FALSE]; b <- bal(p, y); stg[[length(stg) + 1]] <- cbind(dataset = ds, scenario = s, year = y, b)
      # other imported inputs of the funded plants, scaled by the share running in year y; equipment bought abroad (one-off)
      ad <- pme_added_output(p, pme_rows_at(p, iv, pm_row_at)); oi <- 0; eq <- 0
      if (nrow(ad)) {
        run <- vapply(ad$intervention_id, function(q) { r <- p[p$intervention_id == q, ]; a <- sum(vol(r, y)$us); if (a > 0) a / ad$output[ad$intervention_id == q] else 0 }, numeric(1))
        k <- match(key_of(ad), st$recipe); u <- ad$output * run * st$unit_scale[k]; fl <- pme_learning_factor(ad$finished_before, lc$b, lc$annual, lc$years)
        oi <- sum(u * fl * pmt_other_imports(st$purchases[k] - st$purchases_tracked[k], st$unallocated[k], st$supplier_va[k])) / 1e6
        eq <- sum(ad$investment * (1 - st$capex_va[k] - st$capex_unallocated[k]))
      }
      pr <- pmt_allied_premium(p, iv, y)
      tot[[length(tot) + 1]] <- data.frame(dataset = ds, scenario = s, year = y, balance_no_new_policy = net(b0), chain_change = net(b) - net(b0), other_inputs_imported = oi, allied_premium = pr,
        change = net(b) - net(b0) - oi - pr, balance = net(b) - oi - pr, china_imports_no_new_policy = sum(b0$imports_china_usd_m), china_imports = sum(b$imports_china_usd_m),
        ally_imports_no_new_policy = sum(b0$imports_ally_usd_m), ally_imports = sum(b$imports_ally_usd_m), unknown_origin_imports = sum(b$imports_unknown_usd_m), equipment_imports_one_off = eq)
    } } }
tb <- do.call(rbind, tot); sb <- do.call(rbind, stg); nm <- vapply(sb, is.numeric, logical(1)); sb[nm] <- lapply(sb[nm], signif, 5); tb[, -(1:3)] <- lapply(tb[, -(1:3)], signif, 5)
utils::write.csv(tb, file.path(od, "trade_balance.csv"), row.names = FALSE); utils::write.csv(sb, file.path(od, "trade_balance_stages.csv"), row.names = FALSE)
cat("\nTrade balance, $m a year\n"); print(tb[tb$dataset == datasets[1] & tb$scenario %in% c("CELLS50_2035", "CELLS80_2035", "EVVALUE_EXPECTED_2035", "EVLOSS10_2035", "B1000_2035", "B4000_2035"), -1], row.names = FALSE, digits = 4)
cat("\nBy stage, 2035\n"); print(sb[sb$dataset == datasets[1] & sb$year == 2035 & sb$scenario %in% c("NO_NEW_POLICY", "CELLS80_2035"), c("scenario", "capability_id", "use", "us_output", "imports", "exports", "imports_usd_m", "imports_ally_usd_m", "imports_china_usd_m", "imports_unknown_usd_m", "exports_usd_m")], row.names = FALSE, digits = 3)
cat("Wrote", od, "\n")
