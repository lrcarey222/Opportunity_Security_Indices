source(local({
  resolve_bootstrap_path <- function() {
    candidate_starts <- character()
    fa <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
    if (length(fa) > 0) candidate_starts <- c(candidate_starts, dirname(sub("^--file=", "", fa[1])))
    candidate_starts <- unique(c(candidate_starts, getwd()))
    for (start in candidate_starts) {
      d <- normalizePath(start, winslash = "/", mustWork = FALSE)
      while (dirname(d) != d) {
        bootstrap <- file.path(d, "scripts", "utils", "bootstrap.R")
        if (file.exists(bootstrap)) return(bootstrap)
        d <- dirname(d)
      }
    }
    stop("Unable to resolve script path for bootstrap.")
  }
  resolve_bootstrap_path()
}))

# What explains US tariffs on electro-industrial goods? Builds the supplier x cell dataset, estimates the models of the
# analysis plan (outputs/trade_fence_explainer/regression/ANALYSIS_PLAN.md) and writes tables to
# outputs/trade_fence_explainer/regression/. Run after 03 and 06 (needs the audit line table, the posture table, the
# Comtrade partner and bilateral files, and the reviewed partner tables in data/reference/trade_fence_explainer/regression).

for (f in c("R/utils/supply_chain_stages.R", "R/strategic_position/supply_structure.R", "R/strategic_position/trade_restrictiveness.R",
            "R/trade_fence_explainer/trade_overview.R", "R/trade_fence_explainer/tri_regression.R")) source(file.path(repo_root, f))
config <- getOption("opportunity_security.config")
cfg <- yaml::read_yaml(Sys.getenv("OPSI_TRADE_FENCE_EXPLAINER", file.path(repo_root, "config", "trade_fence_explainer.yml")))
rc <- cfg$tri_regression
abs_path <- function(p) if (grepl("^([A-Za-z]:)?[/\\\\]", p)) p else file.path(repo_root, p)
need <- function(p) { if (!file.exists(p)) stop(p, " not found."); p }
proc <- file.path(repo_root, config$processed_dir)
out <- abs_path(rc$output_dir); dir.create(out, recursive = TRUE, showWarnings = FALSE)
models_out <- file.path(proc, rc$models_out); dir.create(dirname(models_out), recursive = TRUE, showWarnings = FALSE)
wcsv <- function(x, f) utils::write.csv(x, file.path(out, f), row.names = FALSE, na = "")
rref <- function(f) utils::read.csv(need(abs_path(file.path(rc$reference_dir, f))), stringsAsFactors = FALSE, na.strings = c("", "NA"))
partners <- unlist(rc$partners_iso3); eu <- unlist(rc$eu_members)
unit_of <- function(iso3) ifelse(iso3 %in% eu, "EU", iso3)
B <- as.integer(rc$bootstrap_draws)

# --- 1. dependent variables: TRI of each partner x cell ----------------------------------------------------------------
master <- utils::read.csv(file.path(repo_root, "data", "reference", "energy_hs6_master.csv"), colClasses = "character")
all_techs <- c("Batteries", "Coal", "Electric Grid", "Electric Vehicles", "Gas", "Geothermal", "Green Hydrogen", "Nuclear", "Oil", "Solar", "Wind")
techs <- unlist(cfg$techs)
cells <- tfe_producing_cells(tri_basket_cells(master, all_techs), techs)
goods <- as.data.frame(readRDS(need(file.path(proc, "outputs", "us_trade_restrictiveness_goods.rds"))))
goods <- goods[goods$w > 0, ]
goods$s232[is.na(goods$s232)] <- "none"
# statutory rates from the Trade War Tracker engine (scripts/trade_fence_explainer/statutory_variants.py): the 2024 line
# rate plus the engine's added duty on a date; EU members take the EU bloc's lines. The main dependent variable is the
# statutory TRI on the explainer's snapshot date (complete line coverage, the law rather than one month's collection);
# August 2026 collected duty (the pre-registered measure) is kept alongside.
eu27 <- unlist(rc$eu27)
stat_dir <- abs_path(cfg$statutory_dir)
eng_key <- paste(ifelse(goods$iso3 %in% eu27, "0003", goods$cty_code), goods$hs10)
read_stat <- function(dd, v) {
  s <- utils::read.csv(need(file.path(stat_dir, sprintf("statutory_%s_%s.csv", dd, v))),
                       colClasses = c(date = "character", variant = "character", cty_code = "character", hs10 = "character"))
  stats::setNames(s$tariff, paste(s$cty_code, s$hs10))
}
# Corrections (R2): Section 232 metals duty not counted twice, the expired Section 201 solar safeguard taken out, and
# China's Section 301 four-year-review steps added (the engine omits them; reviewed table with the rates and dates).
# For steps of 27 September 2024 the part already in the 2024 average (96 of 366 days) is not added again.
goods$unit <- ifelse(goods$iso3 %in% eu27, "EU", goods$iso3)
fyr_file <- abs_path(file.path(rc$reference_dir, "china_301_four_year_review.csv"))
fyr_add <- function(date) {
  if (!file.exists(fyr_file)) { warning("No ", fyr_file, ": China four-year-review steps not added."); return(numeric(nrow(goods))) }
  tfe_china_fyr(goods$hs10, goods$iso3, utils::read.csv(fyr_file, colClasses = "character"), date)
}
STAT <- list(tau_stat = c(cfg$snapshot_date, "full"), tau_stat_aug = c(cfg$statutory_base_date, "full"),
             tau_stat_no232 = c(cfg$snapshot_date, "no232"), tau_stat_no301 = c(cfg$snapshot_date, "no301"))
for (k in names(STAT)) {
  added <- unname(read_stat(STAT[[k]][1], STAT[[k]][2])[eng_key])
  goods[[k]] <- tfe_statutory_fix(goods$tau_base, added, goods$s232, goods$hs6,
                                  fyr = if (k == "tau_stat_no301") 0 else fyr_add(STAT[[k]][1]), metals = k != "tau_stat_no232")
}
goods$tau_stat_adcvd <- pmin(goods$tau_stat + goods$adcvd, 100)
goods$tau_added <- goods$tau_stat - goods$tau_base                    # the 2025-26 added duty alone
# Common rate of each line (median added duty across non-China policy units) for each variant, and collected duty
pg <- goods[goods$iso3 %in% partners, ]
for (k in c("tau_stat", "tau_stat_aug", "tau_stat_no232", "tau_stat_no301", "tau_stat_adcvd", "tau_collected")) {
  ca <- tfe_common_added(pg, k)
  goods[[sub("^tau_(stat|collected)", "tau_comm_\\1", k)]] <- ifelse(is.na(goods[[k]]), NA_real_, goods$tau_base + unname(ca[goods$hs10]))
}
dt <- tfe_dyad_tri(goods, cells, partners, c(tri = "tau_collected", tri_adcvd = "tau_adcvd_100", tri_2024 = "tau_base",
                                             tri_stat = "tau_stat", tri_stat_aug = "tau_stat_aug", tri_stat_no232 = "tau_stat_no232",
                                             tri_stat_no301 = "tau_stat_no301", tri_stat_adcvd = "tau_stat_adcvd", tri_added = "tau_added",
                                             tri_comm = "tau_comm_stat", tri_comm_aug = "tau_comm_stat_aug", tri_comm_no232 = "tau_comm_stat_no232",
                                             tri_comm_no301 = "tau_comm_stat_no301", tri_comm_adcvd = "tau_comm_stat_adcvd", tri_comm_coll = "tau_comm_collected"))
# a TRI difference is not additive in the added duty (the same duty raises the index less where 2024 rates were high or
# dispersed): checks use the TRI of the added duty alone and the change in the mean squared rate (TRI squared)
dt$d_tri_sq <- (dt$tri_stat^2 - dt$tri_2024^2) / 100
dt$d_tri <- dt$tri - dt$tri_2024
dt$d_tri_stat <- dt$tri_stat - dt$tri_2024
for (k in c("tri_stat_aug", "tri_stat_adcvd", "tri_stat_no232", "tri_stat_no301")) dt[[paste0("d_", k)]] <- dt[[k]] - dt$tri_2024
# decomposition of the change: composition (every partner at the common rate) and the partner-specific remainder
dt$d_comp <- dt$tri_comm - dt$tri_2024
dt$d_spec <- dt$tri_stat - dt$tri_comm
for (k in c("aug", "no232", "no301", "adcvd")) dt[[paste0("d_spec_", k)]] <- dt[[paste0("tri_stat_", k)]] - dt[[paste0("tri_comm_", k)]]
dt$d_spec_coll <- dt$tri - dt$tri_comm_coll
dt$d_tri_stat_excl232 <- dt$tri_stat_excl232 - dt$tri_2024_excl232      # Section 232 lines left out of both years
dt <- merge(dt, tfe_dyad_unique_share(goods, cells, partners), by = c("iso3", "tech", "stage"))
ci <- tfe_cell_imports(goods, cells)
d <- merge(dt, ci$cell, by = c("tech", "stage"))
d <- merge(d, ci$dyad, by = c("iso3", "tech", "stage"), all.x = TRUE)

# --- 2. explanatory variables -------------------------------------------------------------------------------------------
pp <- need(file.path(proc, cfg$posture_lenses$posture_table))
hdr <- names(utils::read.csv(pp, nrows = 1, check.names = FALSE))
pcols <- c("iso3", "tech", "supply_chain", "supply_chain_need", "strategic_industrial_value", "competitive_position_score", "deployment_need", "dn_demand",
           "cp_export_position_structural", "cp_production_position", "cp_manufacturing_capacity", "cp_investment_position", "cp_cost_position",
           "cp_resource_endowment", "cp_deployment_scale")
P <- utils::read.csv(pp, colClasses = ifelse(hdr %in% pcols, NA, "NULL"), stringsAsFactors = FALSE)
# competitive position without the 2025 export momentum the engine blends in (post-treatment); the engine score is kept
P$cp_static <- tfe_cp_static(P)
us <- P[P$iso3 == "USA", ]
k <- match(paste(d$tech, d$stage), paste(us$tech, us$supply_chain))
d$need <- us$supply_chain_need[k]; d$siv <- us$strategic_industrial_value[k]; d$cp_us <- us$cp_static[k]
d$cp_us_engine <- us$competitive_position_score[k]
dep <- us[us$supply_chain == "Deployment", ]
d$deploy_need <- dep$deployment_need[match(d$tech, dep$tech)]
d$deploy_demand <- dep$dn_demand[match(d$tech, dep$tech)]
kp <- match(paste(d$iso3, d$tech, d$stage), paste(P$iso3, P$tech, P$supply_chain))
d$cp_partner <- P$cp_static[kp]
d$cp_partner_engine <- P$competitive_position_score[kp]
nu <- utils::read.csv(need(file.path(abs_path(cfg$output_dir), "data", "05c_need_update.csv")), stringsAsFactors = FALSE)
d$need_2026 <- nu$supply_chain_need_2026[match(paste(d$tech, d$stage), paste(nu$tech, nu$stage))]

geo <- readRDS(need(file.path(proc, "geo_alignment_tbl.rds")))
gu <- geo[geo$reporter_iso == "USA", ]
d$geo_distance <- gu$ipd[match(d$iso3, gu$partner_iso)]
pairs <- sp_coercive_pairs(geo)
d$group <- tri_partner_groups(d$iso3, pairs, "USA")
d$coercive <- as.integer(d$group == "Coercive")

# partner totals (Comtrade 2024): the US balance with each policy unit (EU members summed)
pt <- jsonlite::fromJSON(need(abs_path(rc$partner_totals_file)))$data
# imports at FOB (the primary value of US imports in Comtrade is CIF), as in the April 2025 rule
pt <- data.frame(m49 = pt$partnerCode, flow = pt$flowCode, value = ifelse(pt$flowCode == "M", pt$fobvalue, pt$primaryValue))
pt <- pt[pt$m49 != 0, ]
pt$iso3 <- suppressWarnings(countrycode::countrycode(pt$m49, "un", "iso3c", custom_match = c(`490` = "TWN", `251` = "FRA", `757` = "CHE", `699` = "IND", `842` = "USA")))
pt$unit <- ifelse(pt$iso3 %in% eu27, "EU", pt$iso3)
tu <- stats::aggregate(value ~ unit + flow, data = pt[!is.na(pt$unit), ], FUN = sum)
tw <- stats::reshape(tu, idvar = "unit", timevar = "flow", direction = "wide"); names(tw) <- sub("^value[.]", "", names(tw))
tw$unit_deficit_share <- (tw$M - tw$X) / (tw$M + tw$X)
tw$log_unit_trade <- log(tw$M + tw$X)
tw$rule_rate <- tfe_reciprocal_rule(tw$M, tw$X)
d$unit <- unit_of(d$iso3)
d <- merge(d, tw[c("unit", "unit_deficit_share", "log_unit_trade", "rule_rate")], by = "unit", all.x = TRUE)
tcn <- stats::aggregate(value ~ iso3 + flow, data = pt[!is.na(pt$iso3), ], FUN = sum)    # country level, for the robustness check
tcn <- stats::reshape(tcn, idvar = "iso3", timevar = "flow", direction = "wide"); names(tcn) <- sub("^value[.]", "", names(tcn))
d$country_deficit_share <- ((tcn$M - tcn$X) / (tcn$M + tcn$X))[match(d$iso3, tcn$iso3)]
d$log_country_trade <- log(tcn$M + tcn$X)[match(d$iso3, tcn$iso3)]

# bilateral product trade (Comtrade 2024): the US balance with the partner in the cell
bf <- list.files(abs_path(rc$bilateral_dir), pattern = "[.]json$", full.names = TRUE)
ct <- do.call(rbind, lapply(bf, function(p) { x <- jsonlite::fromJSON(p)$data
  data.frame(m49 = x$partnerCode, hs6 = as.character(x$cmdCode), flow = x$flowCode,
             value = ifelse(x$flowCode == "M" & !is.na(x$fobvalue), x$fobvalue, x$primaryValue)) }))
ct$iso3 <- suppressWarnings(countrycode::countrycode(ct$m49, "un", "iso3c", custom_match = c(`490` = "TWN", `251` = "FRA", `757` = "CHE", `699` = "IND")))
d <- merge(d, tfe_dyad_balance(ct, cells)[c("iso3", "tech", "stage", "dyad_deficit_share")], by = c("iso3", "tech", "stage"), all.x = TRUE)

# reviewed partner tables (sources in each file)
ma <- rref("partner_market_access.csv"); pl <- rref("partner_investment_pledges.csv"); fd <- rref("partner_fdi_positions.csv")
d$mkt_tariff <- ma$weighted_applied_tariff[match(d$unit, ma$unit)]
d$fta <- as.integer(d$iso3 %in% unlist(rc$fta_partners))
d$pledge_usd_bn <- pl$pledge_usd_bn[match(d$unit, pl$unit)]
d$log_pledge <- log1p(d$pledge_usd_bn)
d$deal <- as.integer(pl$tariff_link[match(d$unit, pl$unit)] %in% "yes")   # investment pledge tied to a tariff deal
# log(1 + position, USD m) with negative positions (the UBO position of Malaysia, -1,345) at zero; asinh kept for the check
lfdi <- function(x) log1p(pmax(x, 0))
d$log_fdi_unit <- lfdi(fd$fdi_position_usd_m[match(d$unit, fd$unit)])
d$log_fdi_country <- lfdi(fd$fdi_position_usd_m[match(d$iso3, fd$unit)])
d$log_fdi_unit_immediate <- lfdi(fd$fp_2024[match(d$unit, fd$unit)])
d$asinh_fdi_unit <- asinh(fd$fdi_position_usd_m[match(d$unit, fd$unit)])
d$mfn_simple <- ma$mfn_simple_avg[match(d$unit, ma$unit)]
d$pledge_tariff_linked <- ifelse(pl$tariff_link[match(d$unit, pl$unit)] %in% "no", 0, d$pledge_usd_bn)
d$log_pledge_linked <- log1p(d$pledge_tariff_linked)
fdi <- readRDS(need(file.path(proc, "cm_fdi_projects_tbl.rds")))
fdi <- fdi[fdi$destination_iso3 == "USA", ]
d$cmfdi_tech_covered <- as.integer(d$tech %in% unique(fdi$tech))
# projects announced before 2025 (main: before the 2025-26 tariffs, so not tariff-jumping responses to them); all years kept
cm_count <- function(f) { t <- table(paste(f$home_iso3, f$tech)); v <- as.numeric(t[paste(d$iso3, d$tech)]); v[is.na(v)] <- 0
  log1p(ifelse(d$cmfdi_tech_covered == 1, v, 0)) }
d$log_cmfdi_projects <- cm_count(fdi[!is.na(fdi$year_announced) & fdi$year_announced < 2025, ])
d$log_cmfdi_projects_all <- cm_count(fdi)
d$log_dyad_imports <- log(d$imports_2024)

# R1 measures (reviewed tables; sources in each file). Market access: the tariff each partner applies to imports from
# the US (WITS TradeStats-Tariff, effectively applied, weighted by imports from the US, all products, 2022; Russia 2021;
# Taiwan has no weighted average). UN-vote distance: the pre-registered 2019-23 all-votes distance averaged over the
# policy unit's members (the EU sets one tariff policy); the 2024 and 2025 final-passage distances are checks.
wt <- rref("partner_us_export_tariffs.csv")
d$mkt_access <- wt$ahs_weighted_all[match(d$unit, wt$unit)]
d$mkt_access_manuf <- wt$ahs_weighted_manuf[match(d$unit, wt$unit)]
d$mkt_access_simple <- wt$ahs_simple_manuf[match(d$unit, wt$unit)]
ip <- rref("partner_ideal_points.csv")
d$geo_distance_country <- d$geo_distance
d$geo_distance <- ave(d$geo_distance, d$unit, FUN = function(x) mean(unique(x), na.rm = TRUE))
d$geo_distance[is.nan(d$geo_distance)] <- NA
d$geo_distance_fp2024 <- ip$dist_2024[match(d$unit, ip$unit)]
d$geo_distance_fp2025 <- ip$dist_2025[match(d$unit, ip$unit)]
d$china <- as.integer(d$iso3 == "CHN")
# R2 measures. China's tariff on US goods includes its retaliatory tariffs (PIIE, trade-weighted, 2022): the hypothesis
# is about the barriers US goods face; WITS AHS leaves retaliation out (kept as mkt_access_wits).
d$mkt_access_wits <- d$mkt_access
ret_file <- abs_path(file.path(rc$reference_dir, "partner_china_tariff_on_us_goods.csv"))
if (file.exists(ret_file)) {
  rt <- utils::read.csv(ret_file, stringsAsFactors = FALSE)
  d$mkt_access[d$unit == "CHN"] <- rt$value_pct[rt$use_in_regression %in% c("yes", "TRUE", TRUE)][1]
} else warning("No ", ret_file, ": China's market access left at its MFN-only value.")
# FDI: percentile rank of the position by ultimate owner across policy units (each once); logs and asinh are checks
fu <- fd[fd$unit %in% unique(d$unit), c("unit", "fdi_position_usd_m")]
d$fdi_rank <- (rank(fu$fdi_position_usd_m) / nrow(fu))[match(d$unit, fu$unit)]
gp <- rref("partner_gdp_per_capita.csv")
d$log_gdp_pc <- log(gp$gdp_pc[match(d$unit, gp$unit)])
tr <- rref("partner_tariff_regime_2026.csv")
tg <- tr$tier_group[match(d$unit, tr$unit)]
d$tier10 <- as.integer(grepl("^10% tier", tg)); d$capped <- as.integer(grepl("^capped", tg))

# --- 3. estimation sample -------------------------------------------------------------------------------------------------
d$cell <- paste(d$tech, d$stage)
# material dyads with statutory rates on most of their imports. The first run required August 2026 entries to cover half
# the 2024 weight, which selected on the outcome and dropped six of the seven Russian dyads.
d$in_sample <- d$imports_2024 >= as.numeric(rc$min_dyad_imports) & !is.na(d$tri_stat) & d$coverage_tri_stat >= as.numeric(rc$min_rate_coverage)
d$tri[d$coverage_tri < as.numeric(rc$min_rate_coverage)] <- NA          # collected-duty TRI only where August entries cover half
d$d_tri[is.na(d$tri)] <- NA
wcsv(d, "tri_regression_data.csv")

# --- 4. specification (ANALYSIS_PLAN.md, revisions R1 and R2) --------------------------------------------------------------
# Families of tests: the outcome of the supplier explanations (sup) and of the product explanations (prod). Primary: the
# partner-specific part of the 2025-26 change for supplier explanations, the total change for product explanations.
FAM <- list(primary = c(sup = "d_spec", prod = "d_tri_stat"), change_total = c(sup = "d_tri_stat", prod = "d_tri_stat"),
            level = c(sup = "tri_stat", prod = "tri_stat"))
SUPPLIER <- c("geopolitics", "market_access", "balance", "leverage")
Y <- c(spec = "d_spec", change = "d_tri_stat", level = "tri_stat", comp = "d_comp")      # outcomes reported
G <- list(
  geopolitics = "geo_distance",
  vulnerability = c("need", "cell_hhi", "partner_share"),
  competition = c("siv", "cp_us", "cp_partner"),
  market_access = "mkt_access",
  deployment = "deploy_need",
  balance = c("rule_rate", "dyad_deficit_share"),
  leverage = c("log_pledge", "fdi_rank", "log_cmfdi_projects"))
MAIN_VAR <- c(geopolitics = "geo_distance", vulnerability = "need", competition = "siv", market_access = "mkt_access",
              deployment = "deploy_need", balance = "rule_rate", leverage = "log_pledge")
EXPECTED <- c(geo_distance = "+", need = "+/-", cell_hhi = "+/-", partner_share = "+/-", siv = "+", cp_us = "+", cp_partner = "+",
              mkt_access = "+", deploy_need = "-", rule_rate = "+", dyad_deficit_share = "+", log_pledge = "-", fdi_rank = "-",
              log_cmfdi_projects = "-")
LABEL <- c(geopolitics = "1 Geopolitical conflict", vulnerability = "2 Supply-chain vulnerability", competition = "3 Industrial competition",
           market_access = "4a Market access (reciprocity)", deployment = "4b Deployment need", balance = "5 Balance of trade",
           leverage = "6 Investment leverage")
controls <- c("log_unit_trade", "fta", "cmfdi_tech_covered")
W <- "unique_share"
BINARY <- c("fta", "cmfdi_tech_covered", "coercive", "china", "deal", "tier10", "capped")
allv <- c(unlist(G, use.names = FALSE), controls)
s0 <- d[d$in_sample, ]; s0 <- s0[stats::complete.cases(s0[c(Y, allv)]), ]
ZV <- c("geo_distance", "geo_distance_fp2024", "geo_distance_fp2025", "geo_distance_country", "need", "need_2026", "cell_hhi", "cell_coercive_share",
        "partner_share", "siv", "cp_us", "cp_us_engine", "cp_partner", "cp_partner_engine", "mkt_access", "mkt_access_manuf", "mkt_access_simple",
        "mkt_tariff", "mfn_simple", "deploy_need", "deploy_demand", "rule_rate", "unit_deficit_share", "country_deficit_share", "dyad_deficit_share",
        "log_pledge", "log_pledge_linked", "log_fdi_unit", "log_fdi_unit_immediate", "log_fdi_country", "asinh_fdi_unit", "log_cmfdi_projects",
        "log_cmfdi_projects_all", "log_unit_trade", "log_country_trade", "log_dyad_imports", "s232_weight_share", "fdi_rank", "log_gdp_pc",
        "mkt_access_wits")
zp <- tfe_z_params(s0, intersect(ZV, names(s0)))
zs <- tfe_reg_frame(d, c(Y, allv), zp)
wcsv(do.call(rbind, lapply(names(zp), function(v) data.frame(variable = v, level = tfe_level(v), mean = zp[[v]][["mean"]], sd = zp[[v]][["sd"]]))),
     "standardization.csv")

# --- 5. primary tests, each estimand ---------------------------------------------------------------------------------------
BR <- as.integer(rc$bootstrap_draws)                                   # 99,999: Monte Carlo error well below the Holm thresholds
BM <- 9999L                                                            # reported-only tests (M1, the between-unit premia)
units_of <- function(u) unique(zs$iso3[zs$unit %in% u])
yof <- function(e, g) FAM[[e]][[if (g %in% SUPPLIER) "sup" else "prod"]]
prim <- do.call(rbind, lapply(names(FAM), function(e) {
  Be <- if (e == "primary") BR else BM
  t0 <- tfe_family_tests(zs, FAM[[e]], G, controls, MAIN_VAR, W, Be, Be)
  t0$estimand <- e
  t0$p_holm <- stats::p.adjust(t0$p, "holm")
  t0$p_mc_se <- tfe_mc_se(t0$p, Be)
  # stability: without China, and without the most influential unit(s). Supplier variables and a product group carried
  # by its dyad part (supplier share, supplier competitive position) drop policy units, ranked by partial leverage on
  # that variable; a product group carried by its cell part drops technologies (leverage in the cell regression). The
  # reruns track the same variable as the main run.
  for (i in which(!is.na(t0$dyad_var) & t0$main_var == t0$dyad_var)) {
    lev <- tfe_partial_leverage(zs, yof(e, t0$group[i]), allv, t0$main_var[i], "M4", W)
    t0$influential[i] <- paste(sprintf("%s %.2f", names(lev)[1:3], lev[1:3]), collapse = "; ")
    t0$drop1[i] <- names(lev)[1]; t0$drop2[i] <- names(lev)[2]
  }
  st <- do.call(rbind, lapply(t0$group, function(g) {
    r <- t0[t0$group == g, ]
    cell <- !is.na(r$cell_var) && r$main_var == r$cell_var
    frames <- list(no_china = zs[zs$iso3 != "CHN", ],
                   drop1 = if (cell) zs[zs$tech != r$drop1, ] else zs[!zs$iso3 %in% units_of(r$drop1), ],
                   drop2 = if (cell) zs[!zs$tech %in% c(r$drop1, r$drop2), ] else zs[!zs$iso3 %in% units_of(c(r$drop1, r$drop2)), ])
    res <- lapply(names(frames), function(k) {
      tk <- tfe_explanation_tests(frames[[k]], yof(e, g), G, controls, MAIN_VAR, W, 1999, 1999, ri = FALSE, only = g)
      est <- if (identical(r$main_var, tk$dyad_var)) tk$est_dyad else if (identical(r$main_var, tk$cell_var)) tk$est_cell else tk$estimate
      c(p = tk$p, est = est)
    })
    names(res) <- names(frames)
    data.frame(group = g, p_no_china = res$no_china[["p"]], est_no_china = res$no_china[["est"]], p_drop1 = res$drop1[["p"]],
               est_drop1 = res$drop1[["est"]], p_drop2 = res$drop2[["p"]], est_drop2 = res$drop2[["est"]])
  }))
  t0 <- merge(t0, st, by = "group", sort = FALSE)
  ex <- EXPECTED[t0$main_var]
  t0$sign_ok <- ifelse(ex == "+", t0$estimate > 0, ifelse(ex == "-", t0$estimate < 0, NA))
  same <- function(e2) sign(e2) == sign(t0$estimate)
  t0$stable <- t0$p_no_china < 0.10 & same(t0$est_no_china) & t0$p_drop1 < 0.10 & same(t0$est_drop1) & t0$p_drop2 < 0.10 & same(t0$est_drop2)
  t0$verdict <- tfe_reg_verdict(t0$p, t0$p_holm, t0$sign_ok, t0$stable)
  t0$ci_lo <- t0$estimate - stats::qt(0.975, t0$df) * t0$se; t0$ci_hi <- t0$estimate + stats::qt(0.975, t0$df) * t0$se
  t0$mde80 <- tfe_mde(t0$se, t0$df)
  t0$label <- unname(LABEL[t0$group]); t0$expected <- unname(EXPECTED[t0$main_var])
  t0
}))
prim <- prim[order(match(prim$estimand, names(FAM)), match(prim$group, names(G))), ]
# The primary family is adjusted across its seven tests (Holm). The secondary families (the total change for supplier
# explanations, the level) are adjusted across all the tests, and their verdicts use that adjustment.
prim$p_holm_all <- stats::p.adjust(prim$p, "holm")
sec <- prim$estimand != "primary"
prim$verdict[sec] <- tfe_reg_verdict(prim$p[sec], prim$p_holm_all[sec], prim$sign_ok[sec], prim$stable[sec])
prim$family <- ifelse(sec, sprintf("secondary (Holm over %d)", nrow(prim)), "primary (Holm over 7)")
wcsv(prim, "primary_tests.csv")

# --- 6. reported alongside: analytic models, every variable's CV3 estimate, the pre-registered M1 tests -------------------------
fits <- lapply(Y, function(y) tfe_reg_models(zs, y, allv, cluster = ~ unit, weights = stats::as.formula(paste("~", W))))
coefs <- do.call(rbind, lapply(names(fits), function(e) cbind(estimand = e, tfe_model_coefs(fits[[e]], G))))
bad <- tfe_level(coefs$term) %in% c("cell", "tech") | coefs$term %in% c("stage") | grepl("^stage", coefs$term)
coefs$p[bad] <- NA_real_; coefs$t[bad] <- NA_real_
coefs$note <- ifelse(bad, "product-level term: unit-clustered analytic inference not valid (see primary_tests.csv)", "analytic, one-way by policy unit; reported only")
wcsv(coefs, "coefficients_analytic.csv")
idv <- c(geo_distance = "M3", mkt_access = "M3", rule_rate = "M3", dyad_deficit_share = "M3", log_pledge = "M3", fdi_rank = "M3",
         log_cmfdi_projects = "M3", partner_share = "M4", cp_partner = "M4")
cvv <- do.call(rbind, lapply(names(Y), function(e) do.call(rbind, lapply(names(idv), function(v) {
  cbind(estimand = e, model = idv[[v]], tfe_cv3(zs, Y[[e]], allv, v, idv[[v]], weights = W))
}))))
wcsv(cvv, "coefficients_cv3.csv")
m1 <- do.call(rbind, lapply(names(Y), function(e) {
  g1 <- tfe_group_tests(fits[[e]]$M1, c(G, list(market_access_deployment = c("mkt_access", "deploy_need"))))
  g1$p_boot_unit <- vapply(g1$group, function(g) {
    v <- if (g == "market_access_deployment") c("mkt_access", "deploy_need") else G[[g]]
    # groups with product-level variables are not bootstrapped by policy unit (it understates their uncertainty)
    if (any(tfe_level(v) %in% c("cell", "tech"))) NA_real_ else tfe_group_boot(zs, Y[[e]], allv, v, "M1", BM, W)$p_boot }, numeric(1))
  # analytic p-values clustered by policy unit are on the wrong dimension for product variables: blanked
  bad <- vapply(g1$group, function(g) { v <- if (g == "market_access_deployment") c("mkt_access", "deploy_need") else G[[g]]
    any(tfe_level(v) %in% c("cell", "tech")) }, logical(1))
  g1$p[bad] <- NA_real_; g1$note <- ifelse(bad, "product variables: unit-clustered analytic p not valid; see primary_tests.csv", "")
  cbind(estimand = e, model = "M1 (pre-registered gate, now reported only)", g1)
}))
wcsv(m1, "m1_preregistered_tests.csv")

# --- 7. how much each explanation and each dimension accounts for (descriptive) ---------------------------------------------
sh <- do.call(rbind, lapply(names(Y), function(e) cbind(estimand = e, tfe_shapley_r2(zs, Y[[e]], G, c(controls, "stage"), weights = zs[[W]]))))
sh$label <- unname(LABEL[sh$group])
wcsv(sh, "shapley_r2.csv")
r2 <- function(f) unname(fixest::r2(fixest::feols(f, data = zs, weights = zs[[W]], notes = FALSE), "r2"))
vd <- do.call(rbind, lapply(names(Y), function(e) {
  y <- Y[[e]]; f <- function(rhs) stats::as.formula(paste(y, rhs))
  data.frame(estimand = e,
             component = c("supplier", "policy unit", "technology x stage cell", "technology", "stage", "supplier + cell", "China (one dummy)",
                           "six explanations (M1 with controls and stage)"),
             r2 = c(r2(f("~ 1 | iso3")), r2(f("~ 1 | unit")), r2(f("~ 1 | cell")), r2(f("~ 1 | tech")), r2(f("~ 1 | stage")), r2(f("~ 1 | iso3 + cell")),
                    r2(f("~ china")), unname(fixest::r2(fits[[e]]$M1, "r2"))))
}))
wcsv(vd, "variance_decomposition.csv")
# how much of the 2025-26 change is product composition (every partner at the common rate) and how much partner-specific,
# across all pairs and within cells (the comparison the supplier tests make); weighted variances
wv <- function(x, w) { m <- sum(w * x) / sum(w); sum(w * (x - m)^2) / sum(w) }
within <- function(v) stats::residuals(fixest::feols(stats::as.formula(paste(v, "~ 1 | cell")), data = zs, weights = zs[[W]], notes = FALSE))
cd <- data.frame(scope = c("all pairs", "within cells"),
                 var_change = c(wv(zs$d_tri_stat, zs[[W]]), wv(within("d_tri_stat"), zs[[W]])),
                 var_composition = c(wv(zs$d_comp, zs[[W]]), wv(within("d_comp"), zs[[W]])),
                 var_partner_specific = c(wv(zs$d_spec, zs[[W]]), wv(within("d_spec"), zs[[W]])))
cd$share_composition <- cd$var_composition / cd$var_change; cd$share_partner_specific <- cd$var_partner_specific / cd$var_change
wcsv(cd, "change_decomposition.csv")

# supplier premia (net of product mix) on the supplier variables, one row per policy unit: the effective sample of the
# supplier tests (Freedman-Lane permutation, HC3)
pv <- c(G$geopolitics, G$market_access, "rule_rate", "log_pledge", "fdi_rank", "log_unit_trade", "fta")
pu <- do.call(rbind, lapply(names(Y), function(e) {
  pr <- tfe_premia(zs, Y[[e]], weights = stats::as.formula(paste("~", W)))
  u <- merge(pr$partner, zs[!duplicated(zs$iso3), c("iso3", "unit", pv)], by = "iso3")
  u <- stats::aggregate(. ~ unit, data = u[c("unit", "premium", pv)], FUN = mean)
  do.call(rbind, lapply(c("geopolitics", "market_access", "balance", "leverage"), function(g) {
    tv <- intersect(G[[g]], pv); pt <- tfe_perm_test(u, "premium", tv, setdiff(pv, tv), BM)
    cbind(estimand = e, group = g, n_units = nrow(u), F = pt$F, p_perm = pt$p, pt$coefs)
  }))
}))
wcsv(pu, "supplier_premia_tests.csv")

saveRDS(list(data = zs, fits = fits, groups = G, families = FAM, supplier = SUPPLIER, main_var = MAIN_VAR, expected = EXPECTED, label = LABEL, controls = controls, weights = W,
             estimands = Y, zparams = zp, binary = BINARY), models_out)
message(sprintf("TRI regression R1: %d dyads (%d partners in %d policy units, %d cells).", nrow(zs), length(unique(zs$iso3)),
                length(unique(zs$unit)), length(unique(zs$cell))))
options(width = 220)
print(prim[c("estimand", "label", "main_var", "p", "p_holm", "p_holm_all", "estimate", "ci_lo", "ci_hi", "mde80", "p_ri", "influential", "p_no_china", "p_drop1", "p_drop2", "verdict")],
      digits = 3, row.names = FALSE)
