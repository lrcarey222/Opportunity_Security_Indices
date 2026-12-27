# Economic outputs under different macro conditions (docs/portfolio/ECONOMIC_IMPACT.md, "Macro conditions"):
#   labour  net jobs by the slack of the commuting zones the plants go to, in tight, average and slack national conditions
#   rates   the portfolio re-solved at low, base and high interest rates, with a federal loan or private lenders only
#
# Inputs: config/portfolio/pilot_us/economy/macro.yml, political/plant_sites.csv (scripts/66), solved portfolios (scripts/55);
#   data/raw/labour/ (git-ignored; USDA ERS, public domain): ers_unemployment_2000_23.csv, 2020-commuting-zones.csv.
# Writes outputs/portfolio/pilot_us/battery_chain/economy/: macro_labour.csv, macro_sites.csv, macro_rates.csv.
#
# Usage: Rscript scripts/82_portfolio_macro_scenarios.R [--only=labour|rates]   # rates: six rebuilds and solves, several minutes

repo_root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  starts <- c(if (length(fa)) dirname(sub("^--file=", "", fa[1])), getwd())
  for (start in starts) {
    d <- normalizePath(start, winslash = "/", mustWork = FALSE)
    repeat { if (dir.exists(file.path(d, "R", "portfolio"))) return(d); if (dirname(d) == d) break; d <- dirname(d) }
  }
  stop("Cannot find the repo root.")
})
args <- commandArgs(trailingOnly = TRUE); only <- sub("^--only=", "", grep("^--only=", args, value = TRUE)); one <- sub("^--one=", "", grep("^--one=", args, value = TRUE))
for (d in c("portfolio", "economy", "political")) for (f in sort(list.files(file.path(repo_root, "R", d), "\\.R$", full.names = TRUE))) source(f)
cfg <- file.path(repo_root, "config", "portfolio"); eco <- file.path(cfg, "pilot_us", "economy"); outp <- file.path(repo_root, "outputs", "portfolio")
od <- file.path(outp, "pilot_us", "battery_chain", "economy"); dir.create(od, recursive = TRUE, showWarnings = FALSE)
mc <- yaml::read_yaml(file.path(eco, "macro.yml")); bc <- yaml::read_yaml(file.path(cfg, "pilot_us", "battery_chain.yml"))

# --- labour ------------------------------------------------------------------------------------------------------------
if (!length(only) || only == "labour") {
  raw <- Sys.getenv("OPSI_LABOUR_RAW", file.path(repo_root, "data", "raw", "labour"))
  un <- data.table::fread(file.path(raw, "ers_unemployment_2000_23.csv"), showProgress = FALSE)
  cz <- data.table::fread(file.path(raw, "2020-commuting-zones.csv"), showProgress = FALSE, colClasses = list(character = "FIPStxt"))
  pick <- function(a) { x <- un[un$Attribute %in% paste0(a, "_", unlist(mc$labour$years)) & un$FIPS_Code %% 1000 != 0, ]; tapply(as.numeric(x$Value), sprintf("%05d", as.integer(x$FIPS_Code)), sum) }
  lf <- pick("Civilian_labor_force"); ue <- pick("Unemployed"); k <- match(cz$FIPStxt, names(lf))
  co <- data.frame(fips = cz$FIPStxt, cz = cz$CZ2020, name = cz$CZName, labour_force = as.numeric(lf[k]), unemployed = as.numeric(ue[match(cz$FIPStxt, names(ue))]))
  message(sprintf("%d of %d counties have labour data", sum(!is.na(co$labour_force)), nrow(co))); co <- co[!is.na(co$labour_force) & !is.na(co$unemployed), ]
  tr <- pmm_cz_tiers(co, mc$labour$tiers)
  st <- utils::read.csv(file.path(cfg, "pilot_us", "political", "plant_sites.csv"), colClasses = c(district = "character", county_fips = "character"))
  j <- match(st$county_fips, co$fips); m <- match(co$cz[j], tr$cz); st$cz_name <- co$name[j]; st$cz_unemployment <- signif(tr$rate[m], 3); st$cz_percentile <- signif(tr$percentile[m], 3); st$tier <- tr$tier[m]
  utils::write.csv(st[, c("plant_id", "stage", "chem", "company", "city", "state", "county_fips", "cz_name", "cz_unemployment", "cz_percentile", "tier", "weight", "status")], file.path(od, "macro_sites.csv"), row.names = FALSE, na = "")
  st$district <- ifelse(is.na(st$tier), "average", st$tier)      # siting functions group by "district"; here that is the slack tier
  # siting rules: today's clusters, or the same stage's sites in the most distressed zones available
  worst <- function(cap) { s <- pol_site_shares(st, cap, "cluster"); o <- match(s$district, names(mc$labour$tiers)); s <- s[o == max(o), ]; s$share <- s$share / sum(s$share); s }
  rules <- list(cluster = function(cap) pol_site_shares(st, cap, "cluster"), most_distressed = worst)
  res <- list()
  for (ds in c("pilot_battery_chain", "pilot_battery_chain_dy3", "pilot_battery_chain_slip", "pilot_battery_chain_demand-export")) {
    iv <- utils::read.csv(file.path(cfg, ds, "interventions.csv"), stringsAsFactors = FALSE)
    for (s in unlist(mc$rates$scenarios)) { f <- file.path(outp, ds, paste0("portfolio_", s, ".csv")); if (!file.exists(f)) next
      pf <- utils::read.csv(f, stringsAsFactors = FALSE); ad <- pme_added_output(pf, pme_rows_at(pf, iv, pm_row_at))
      for (r in names(rules)) for (n in names(mc$labour$national))
        res[[length(res) + 1]] <- cbind(dataset = ds, scenario = s, siting = r, national = n, pmm_net_jobs(ad, rules[[r]], mc$labour$tiers, mc$labour$national[[n]], unlist(mc$labour$bounds))) } }
  lb <- do.call(rbind, res); lb$net_share <- lb$net_direct_jobs / lb$direct_jobs; lb[, 5:8] <- lapply(lb[, 5:8], signif, 4)
  utils::write.csv(lb, file.path(od, "macro_labour.csv"), row.names = FALSE); print(lb[lb$dataset == "pilot_battery_chain", -1], row.names = FALSE)
  for (a in c("US_CELLS_LFP", "US_CAM_LFP")) { z <- pol_site_shares(st, a, "cluster"); cat(a, "sites by tier:", paste(names(tapply(z$share, z$district, sum)), round(tapply(z$share, z$district, sum), 2), collapse = ", "), "\n") }
}

# --- interest rates ----------------------------------------------------------------------------------------------------
solve_case <- function(id) {
  k <- strsplit(id, "-")[[1]]; sh <- mc$rates$shift[[k[1]]]; ps <- mc$rates$private_debt_share[[k[1]]]; tag <- paste0("macro-", id); ds <- paste0("pilot_battery_chain_", tag)
  made <- c(file.path(cfg, ds), file.path(cfg, paste0("scenarios_", ds, ".yml")), file.path(outp, "pilot_us", "battery_chain", paste0("chain_packages_", ds, ".csv")))
  if (any(file.exists(made))) stop("temporary files of an earlier run exist: ", paste(made[file.exists(made)], collapse = ", "))
  on.exit(unlink(made, recursive = TRUE))
  o <- pmm_rate_override(bc$plants, bc$packages, sh, k[2], if (k[2] == "private") ps); y <- tempfile(fileext = ".yml")
  writeLines(sprintf("%s: %s", names(o), vapply(o, function(v) if (is.na(v)) ".na.real" else format(v, nsmall = 4), character(1))), y)
  rs <- file.path(R.home("bin"), "Rscript"); lg <- system2(rs, c(shQuote(file.path(repo_root, "scripts", "61_build_portfolio_battery_chain.R")), shQuote(paste0("--override=", y)), paste0("--tag=", tag)), stdout = TRUE, stderr = TRUE)
  if (!is.null(attr(lg, "status"))) stop("dataset build failed for ", id, ":\n", paste(utils::tail(lg, 8), collapse = "\n"))
  fs <- list.files(made[1], "\\.csv$", full.names = TRUE)
  d <- stats::setNames(lapply(fs, function(f) utils::read.csv(f, colClasses = "character", na.strings = "", check.names = FALSE)), sub("\\.csv$", "", basename(fs)))
  d <- pm_coerce(d[intersect(names(d), names(pm_schema()))]); cf <- yaml::read_yaml(made[2])
  # plants the market builds unaided at these rates and not at base rates (MARKET_ rows of scripts/61): committed capacity with no
  # federal support beyond 45X; the investment behind it is implied from the plant's capex, and its extra 45X is reported apart
  mk <- d$interventions[grepl("^MARKET_", d$interventions$intervention_id), , drop = FALSE]
  mi <- if (nrow(mk)) sum(vapply(seq_len(nrow(mk)), function(j) { g <- bc$programmes[[sub("^MARKET_", "", mk$intervention_id[j])]]; p <- bc$plants[[g$plant]]
    mk$gross_capacity[j] * g$unit_div / (p$capacity * p$utilization) * p$capex / 1e6 }, numeric(1))) else 0
  cr <- d$outcome_params$value[d$outcome_params$key == "credit_change_pv_usd_m"]; cr <- if (length(cr)) sum(as.numeric(cr)) else 0
  mt <- paste(sub("^MARKET_", "", mk$intervention_id), signif(mk$gross_capacity, 3), collapse = "; ")
  do.call(rbind, lapply(unlist(mc$rates$scenarios), function(s) {
    r <- pm_run(d, pm_compose_scenario(cf, s), duals = FALSE); b <- data.frame(rates = k[1], lender = k[2], scenario = s, status = r$status)
    if (r$status != "optimal") return(cbind(b, fiscal_pv = NA, us_plant_fiscal_pv = NA, investment = NA, investment_private = NA, us_plants = "", market_built = mt, market_built_investment = mi, market_built_45x_pv = cr))
    q <- r$results$portfolio; q <- q[q$delivery == "domestic" & !q$instruments %in% "existing_policy", ]
    cbind(b, fiscal_pv = r$results$totals$fiscal_pv, us_plant_fiscal_pv = sum(q$fiscal_pv), investment = sum(q$investment), investment_private = sum(q$investment_private), us_plants = paste(q$intervention_id, round(q$tranches_used, 1), collapse = "; "), market_built = mt, market_built_investment = mi, market_built_45x_pv = cr)
  }))
}
if (length(one)) { saveRDS(solve_case(one), sub("^--out=", "", grep("^--out=", args, value = TRUE))) } else if (!length(only) || only == "rates") {
  ids <- as.vector(outer(names(mc$rates$shift), c("federal", "private"), paste, sep = "-")); tf <- stats::setNames(vapply(ids, function(i) tempfile(fileext = ".rds"), character(1)), ids)
  self <- file.path(repo_root, "scripts", "82_portfolio_macro_scenarios.R"); cl <- parallel::makeCluster(3); on.exit(parallel::stopCluster(cl))
  st_ <- parallel::parLapplyLB(cl, ids, function(i, self, tf, rs) system2(rs, c(shQuote(self), "--only=none", paste0("--one=", i), shQuote(paste0("--out=", tf[[i]]))), stdout = TRUE, stderr = TRUE), self = self, tf = tf, rs = file.path(R.home("bin"), "Rscript"))
  bad <- !file.exists(tf); if (any(bad)) stop("failed: ", paste(ids[bad], collapse = ", "), "\n", paste(utils::tail(st_[[which(bad)[1]]], 8), collapse = "\n"))
  rt <- do.call(rbind, lapply(tf, readRDS)); rt$investment_per_federal_usd <- rt$investment / rt$us_plant_fiscal_pv; rt$private_per_federal_usd <- rt$investment_private / rt$us_plant_fiscal_pv
  rt$private_per_federal_usd_with_market <- (rt$investment_private + rt$market_built_investment) / (rt$us_plant_fiscal_pv + rt$market_built_45x_pv)
  best <- stats::ave(rt$fiscal_pv, rt$rates, rt$scenario, FUN = function(v) min(v, na.rm = TRUE)); rt$cheapest_for_treasury <- !is.na(rt$fiscal_pv) & rt$fiscal_pv <= best + 1e-6
  n <- vapply(rt, is.numeric, logical(1)); rt[n] <- lapply(rt[n], signif, 5); utils::write.csv(rt, file.path(od, "macro_rates.csv"), row.names = FALSE); options(width = 220); print(rt, row.names = FALSE)
}
