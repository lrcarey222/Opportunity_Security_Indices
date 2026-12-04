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

# Robustness and exploratory analyses of the TRI regression (ANALYSIS_PLAN.md, revisions R1 and R2). Run after
# 10_tri_regression.R (reads its data file and the fitted-model file, config `tri_regression.models_out`). Writes to
# the regression output folder:
#   robustness_specs.csv, robustness_tests.csv      the family tests under other outcomes, samples, measures and controls
#   robustness_loo.csv, robustness_loo_summary.csv  leaving out each policy unit (supplier tests) or technology (product)
#   exploratory_tests.csv                           post hoc geopolitics codings (randomization inference, CV3)
#   exploratory_drop_topk.csv                       market access dropping the 1-5 units with most leverage, in turn
#   bridge_market_access.csv                        the market-access test from the first run's design to R2, step by step
#   exploratory_pair_decomposition.csv              the pair-level product variables on composition and partner-specific parts
#   china_premium.csv                               China's premium within product, by outcome

source(file.path(repo_root, "R", "trade_fence_explainer", "tri_regression.R"))
config <- getOption("opportunity_security.config")
cfg <- yaml::read_yaml(Sys.getenv("OPSI_TRADE_FENCE_EXPLAINER", file.path(repo_root, "config", "trade_fence_explainer.yml")))
rc <- cfg$tri_regression
abs_path <- function(p) if (grepl("^([A-Za-z]:)?[/\\\\]", p)) p else file.path(repo_root, p)
need <- function(p) { if (!file.exists(p)) stop(p, " not found."); p }
out <- abs_path(rc$output_dir)
wcsv <- function(x, f) utils::write.csv(x, file.path(out, f), row.names = FALSE, na = "")
x <- readRDS(need(file.path(repo_root, config$processed_dir, rc$models_out)))
G <- x$groups; MAIN_VAR <- x$main_var; controls <- x$controls; W <- x$weights; FAM <- x$families; SUPPLIER <- x$supplier; zp <- x$zparams
d <- utils::read.csv(need(file.path(out, "tri_regression_data.csv")), stringsAsFactors = FALSE)
d$coercive <- as.integer(d$group == "Coercive")
B <- as.integer(if (is.null(rc$robustness_bootstrap_draws)) 1999 else rc$robustness_bootstrap_draws)

swap <- function(v, sw) { for (k in names(sw)) v[v == k] <- sw[[k]]; v }
same3 <- function(sup, prod = sup) list(primary = c(sup = sup, prod = prod), change_total = c(sup = sup, prod = prod), level = c(sup = sup, prod = prod))
alt <- function(spec_y, chg, lvl) list(primary = c(sup = spec_y, prod = chg), change_total = c(sup = chg, prod = chg), level = c(sup = lvl, prod = lvl))
spec <- function(name, label, kind, fam = NULL, drop = character(), sw = character(), add = character(), weights = W, post_hoc = FALSE)
  list(name = name, label = label, kind = kind, fam = fam, drop = drop, sw = sw, add = add, weights = weights, post_hoc = post_hoc)
SPECS <- list(
  spec("main", "Main specification", "main"),
  spec("collected", "Collected duty, August 2026 (the pre-registered outcome)", "outcome", fam = alt("d_spec_coll", "d_tri", "tri")),
  spec("stat_aug", "Statutory rates on 15 August 2026", "outcome", fam = alt("d_spec_aug", "d_tri_stat_aug", "tri_stat_aug")),
  spec("adcvd", "Statutory rates plus AD/CVD cash deposits", "outcome", fam = alt("d_spec_adcvd", "d_tri_stat_adcvd", "tri_stat_adcvd")),
  spec("no232", "Without the 2025-26 Section 232 actions", "instrument", fam = alt("d_spec_no232", "d_tri_stat_no232", "tri_stat_no232")),
  spec("no301", "Without the 2025-26 Section 301 actions", "instrument", fam = alt("d_spec_no301", "d_tri_stat_no301", "tri_stat_no301")),
  spec("excl232_lines", "Section 232 lines left out (total change and level)", "instrument",
       fam = list(change_total = c(sup = "d_tri_stat_excl232", prod = "d_tri_stat_excl232"), level = c(sup = "tri_stat_excl232", prod = "tri_stat_excl232"))),
  spec("added_tri", "TRI of the added duty alone (total change)", "outcome-form", fam = list(change_total = c(sup = "tri_added", prod = "tri_added"))),
  spec("sq_change", "Change in the mean squared rate (total change)", "outcome-form", fam = list(change_total = c(sup = "d_tri_sq", prod = "d_tri_sq"))),
  spec("pre_2024", "Pre-period: the 2024 index (an explanation of 2025-26 should not explain it)", "pre-period", fam = same3("tri_2024")),
  spec("no_china", "Without China", "sample", drop = "CHN"),
  spec("no_usmca", "Without Canada and Mexico", "sample", drop = c("CAN", "MEX")),
  spec("no_russia", "Without Russia", "sample", drop = "RUS"),
  spec("unweighted", "Shared lines not down-weighted", "sample", weights = NULL),
  spec("geo_fp2024", "UN-vote distance, 2024", "measure", sw = c(geo_distance = "geo_distance_fp2024")),
  spec("geo_fp2025", "UN-vote distance, 2025", "measure", sw = c(geo_distance = "geo_distance_fp2025")),
  spec("geo_country", "UN-vote distance by country, not policy unit", "measure", sw = c(geo_distance = "geo_distance_country")),
  spec("access_china_mfn", "China's tariff on US goods without retaliation (WITS)", "measure", sw = c(mkt_access = "mkt_access_wits")),
  spec("access_manuf", "Tariff on US manufactures (weighted)", "measure", sw = c(mkt_access = "mkt_access_manuf")),
  spec("access_simple", "Tariff on US manufactures (simple average)", "measure", sw = c(mkt_access = "mkt_access_simple")),
  spec("access_wdi", "Partner's own trade-weighted applied tariff (WDI; first run)", "measure", sw = c(mkt_access = "mkt_tariff")),
  spec("access_mfn", "Partner's MFN simple average (WTO)", "measure", sw = c(mkt_access = "mfn_simple")),
  spec("balance_share", "Deficit share (M - X) / (M + X), not the April 2025 rule", "measure", sw = c(rule_rate = "unit_deficit_share")),
  spec("balance_country", "Deficit share by country for EU members", "measure", sw = c(rule_rate = "country_deficit_share")),
  spec("deal", "Deal indicator instead of pledge size", "measure", sw = c(log_pledge = "deal")),
  spec("pledge_linked", "Only pledges tied to tariff deals", "measure", sw = c(log_pledge = "log_pledge_linked")),
  spec("fdi_log", "FDI as log position (negative at zero)", "measure", sw = c(fdi_rank = "log_fdi_unit")),
  spec("fdi_immediate", "FDI by immediate investor (log)", "measure", sw = c(fdi_rank = "log_fdi_unit_immediate")),
  spec("fdi_asinh", "FDI as asinh (first run)", "measure", sw = c(fdi_rank = "asinh_fdi_unit")),
  spec("cmfdi_all", "Clean-tech projects of all years", "measure", sw = c(log_cmfdi_projects = "log_cmfdi_projects_all")),
  spec("cp_engine", "Competitive position with 2025 momentum (engine score)", "measure", sw = c(cp_us = "cp_us_engine", cp_partner = "cp_partner_engine")),
  spec("need_2026", "US supply-chain need on Jan-Aug 2026 trade", "measure", sw = c(need = "need_2026")),
  spec("vuln_china_share", "Vulnerability as the coercive share of US imports", "measure", sw = c(need = "cell_coercive_share")),
  spec("deploy_demand", "Deployment as demand adequacy alone", "measure", sw = c(deploy_need = "deploy_demand")),
  spec("dyad_imports", "With log dyad imports (pre-registered control, post-treatment)", "post-treatment", add = "log_dyad_imports"),
  spec("tier_controls", "With the 2026 Section 301 tier and cap dummies (post hoc)", "control", add = c("tier10", "capped"), post_hoc = TRUE),
  spec("gdp_control", "With log GDP per capita (post hoc)", "control", add = "log_gdp_pc", post_hoc = TRUE))

CELL_VARS <- c("need", "need_2026", "cell_hhi", "cell_coercive_share", "siv", "cp_us", "cp_us_engine", "deploy_need", "deploy_demand")
fam_of <- function(sp, e) if (is.null(sp$fam)) FAM[[e]] else sp$fam[[e]]
frame_for <- function(sp, ys, drop = sp$drop) {
  g <- lapply(G, swap, sp$sw); mv <- stats::setNames(swap(unname(MAIN_VAR), sp$sw), names(MAIN_VAR))
  ctl <- c(controls, sp$add)
  vars <- c(unlist(g, use.names = FALSE), ctl)
  list(s = tfe_reg_frame(d, unique(c(ys, vars, if (!is.null(sp$weights)) sp$weights)), zp, drop), g = g, mv = mv, ctl = ctl)
}
run_family <- function(sp, e, drop = sp$drop, only = NULL, ri = TRUE, keep = NULL, Bd = B) {
  ys <- fam_of(sp, e); if (is.null(ys)) return(NULL)
  fr <- frame_for(sp, ys, drop)
  if (!is.null(keep)) fr$s <- fr$s[keep(fr$s), ]
  cp <- list(vulnerability = intersect(fr$g$vulnerability, CELL_VARS), competition = intersect(fr$g$competition, CELL_VARS), deployment = fr$g$deployment)
  dp <- list(vulnerability = setdiff(fr$g$vulnerability, CELL_VARS), competition = setdiff(fr$g$competition, CELL_VARS))
  groups <- if (is.null(only)) names(G) else only
  r <- do.call(rbind, lapply(c("sup", "prod"), function(k) {
    gg <- if (k == "sup") intersect(groups, SUPPLIER) else setdiff(groups, SUPPLIER)
    if (!length(gg)) return(NULL)
    t0 <- tfe_explanation_tests(fr$s, ys[[k]], fr$g, fr$ctl, fr$mv, sp$weights, Bd, Bd, cell_parts = cp, dyad_parts = dp, ri = ri, only = gg)
    t0$y <- ys[[k]]; t0
  }))
  cbind(spec = sp$name, estimand = e, n = nrow(fr$s), units = length(unique(fr$s$unit)), r)
}

main <- SPECS[[1]]
s0 <- frame_for(main, unique(unlist(FAM)))$s
# Worker pool (PSOCK): every bootstrap and permutation sets its own seed, so results equal a serial run.
NW <- as.integer(Sys.getenv("OPSI_REG_WORKERS", max(1, min(10, parallel::detectCores() - 2))))
cl <- NULL
if (NW > 1) {
  cl <- parallel::makeCluster(NW)
  parallel::clusterExport(cl, "repo_root")
  parallel::clusterEvalQ(cl, source(file.path(repo_root, "R", "trade_fence_explainer", "tri_regression.R")))
  parallel::clusterExport(cl, setdiff(ls(globalenv()), "cl"))
}
pmap <- function(X, FUN) {                                   # objects defined since the last call are sent to the workers first
  if (is.null(cl)) return(lapply(X, FUN))
  parallel::clusterExport(cl, setdiff(ls(globalenv()), "cl"))
  parallel::parLapplyLB(cl, X, FUN)
}
message(sprintf("Workers: %d", max(NW, 1)))

# --- 1. robustness battery ----------------------------------------------------------------------------------------------------
tasks <- do.call(c, lapply(seq_along(SPECS), function(i) lapply(names(FAM), function(e) list(i = i, e = e))))
rob <- do.call(rbind, pmap(tasks, function(t) run_family(SPECS[[t$i]], t$e)))
message(sprintf("battery: %d rows", nrow(rob)))
info <- do.call(rbind, lapply(SPECS, function(sp) data.frame(spec = sp$name, label = sp$label, kind = sp$kind, post_hoc = sp$post_hoc)))
wcsv(info, "robustness_specs.csv")
wcsv(rob, "robustness_tests.csv")

# --- 2. leave one out: policy units for supplier tests, technologies for product tests (primary and total-change families) ----
lt <- c(do.call(c, lapply(c("primary", "change_total"), function(e) lapply(sort(unique(s0$unit)), function(u) list(e = e, dim = "policy unit", x = u)))),
        lapply(sort(unique(s0$tech)), function(tk) list(e = "primary", dim = "technology", x = tk)))
loo <- do.call(rbind, pmap(lt, function(t) {
  if (t$dim == "policy unit") cbind(dropped = t$x, dim = t$dim, run_family(main, t$e, drop = unique(s0$iso3[s0$unit == t$x]), only = SUPPLIER, ri = FALSE))
  else cbind(dropped = t$x, dim = t$dim, run_family(main, t$e, only = setdiff(names(G), SUPPLIER), ri = FALSE, keep = function(s) s$tech != t$x))
}))
wcsv(loo, "robustness_loo.csv")
loo_sum <- do.call(rbind, lapply(unique(loo$estimand), function(e) do.call(rbind, lapply(unique(loo$group[loo$estimand == e]), function(g) {
  z <- loo[loo$estimand == e & loo$group == g, ]
  data.frame(estimand = e, group = g, dim = z$dim[1], runs = nrow(z), p_min = min(z$p), dropped_at_min = z$dropped[which.min(z$p)],
             p_max = max(z$p), dropped_at_max = z$dropped[which.max(z$p)], share_p_below_05 = mean(z$p < 0.05), est_min = min(z$estimate),
             est_max = max(z$estimate), sign_flips = sum(sign(z$estimate) != sign(stats::median(z$estimate))), stringsAsFactors = FALSE)
}))))
wcsv(loo_sum, "robustness_loo_summary.csv")

# --- 3. exploratory (post hoc): geopolitics codings ---------------------------------------------------------------------------
codings <- list(
  distance = list(sw = character(), drop = character(), add = character(), var = "geo_distance"),
  distance_fp2024 = list(sw = c(geo_distance = "geo_distance_fp2024"), drop = character(), add = character(), var = "geo_distance_fp2024"),
  distance_fp2025 = list(sw = c(geo_distance = "geo_distance_fp2025"), drop = character(), add = character(), var = "geo_distance_fp2025"),
  bloc = list(sw = c(geo_distance = "coercive"), drop = character(), add = character(), var = "coercive"),
  bloc_no_china = list(sw = c(geo_distance = "coercive"), drop = "CHN", add = character(), var = "coercive"),
  china = list(sw = c(geo_distance = "china"), drop = character(), add = character(), var = "china"),
  distance_given_bloc = list(sw = character(), drop = character(), add = "coercive", var = "geo_distance"),
  bloc_given_distance = list(sw = character(), drop = character(), add = "coercive", var = "coercive"))
ct <- do.call(c, lapply(names(FAM), function(e) lapply(names(codings), function(k) list(e = e, k = k))))
er <- do.call(rbind, pmap(ct, function(t) {
    e <- t$e; k <- t$k; y <- FAM[[e]][["sup"]]
    cd <- codings[[k]]; sp <- spec(k, k, "exploratory", sw = cd$sw, add = cd$add, drop = cd$drop)
    fr <- frame_for(sp, y); vars <- c(unlist(fr$g, use.names = FALSE), fr$ctl)
    bt <- tfe_group_boot(fr$s, y, vars, cd$var, "M3", B, W)
    cv <- tfe_cv3(fr$s, y, vars, cd$var, "M3", weights = W)
    ri <- tfe_ri_unit(fr$s, y, vars, cd$var, "M3", B, W, exact_max = 50000)
    data.frame(estimand = e, y = y, coding = k, variable = cd$var, n = nrow(fr$s), units = length(unique(fr$s$unit)), estimate = cv$estimate,
               se_cv3 = cv$se_cv3, p_boot = bt$p_boot, p_cv3 = 2 * stats::pt(abs(cv$estimate / cv$se_cv3), cv$clusters - 1, lower.tail = FALSE),
               p_ri = ri$p_t, ri_exact = ri$exact, treated_units = ri$treated, ri_assignments = ri$n_perm, stringsAsFactors = FALSE)
}))
expl <- do.call(rbind, lapply(names(FAM), function(e) {
  r <- er[er$estimand == e, ]
  ok <- r$coding != "china"
  r$p_holm_codings <- NA_real_
  r$p_holm_codings[ok] <- stats::p.adjust(pmax(r$p_boot[ok], r$p_ri[ok], na.rm = TRUE), "holm")
  r
}))
wcsv(expl, "exploratory_tests.csv")

# market access, dropping the 1-5 policy units with the largest partial leverage on it (ranked in the full sample), in turn
topk <- do.call(rbind, lapply(c("primary", "change_total"), function(e) {
  y <- FAM[[e]][["sup"]]; fr <- frame_for(main, y); vars <- c(unlist(fr$g, use.names = FALSE), fr$ctl)
  lev <- names(tfe_partial_leverage(fr$s, y, vars, "mkt_access", "M3", W))
  do.call(rbind, pmap(1:5, function(k) {
    r <- run_family(main, e, drop = unique(s0$iso3[s0$unit %in% lev[1:k]]), only = "market_access", ri = FALSE)
    cbind(k = k, dropped = paste(lev[1:k], collapse = "+"), r[c("estimand", "y", "n", "units", "p", "estimate", "se")])
  }))
}))
wcsv(topk, "exploratory_drop_topk.csv")

# --- 4. bridge: the market-access test from the first run's design to R2, one change at a time (single-variable bootstrap) -----
bridge_steps <- list(
  list(step = "0 First-run design: collected level, WDI own tariff, unweighted, deficit share, asinh FDI, log imports control",
       y = "tri", sw = c(mkt_access = "mkt_tariff", rule_rate = "unit_deficit_share", fdi_rank = "asinh_fdi_unit", geo_distance = "geo_distance_country",
                         cp_us = "cp_us_engine", cp_partner = "cp_partner_engine"), add = "log_dyad_imports", w = NULL, var = "mkt_tariff"),
  list(step = "1 + statutory level, 4 December 2026 (corrected rates)", y = "tri_stat",
       sw = c(mkt_access = "mkt_tariff", rule_rate = "unit_deficit_share", fdi_rank = "asinh_fdi_unit", geo_distance = "geo_distance_country",
              cp_us = "cp_us_engine", cp_partner = "cp_partner_engine"), add = "log_dyad_imports", w = NULL, var = "mkt_tariff"),
  list(step = "2 + WITS tariff on US goods (China without retaliation)", y = "tri_stat",
       sw = c(mkt_access = "mkt_access_wits", rule_rate = "unit_deficit_share", fdi_rank = "asinh_fdi_unit", geo_distance = "geo_distance_country",
              cp_us = "cp_us_engine", cp_partner = "cp_partner_engine"), add = "log_dyad_imports", w = NULL, var = "mkt_access_wits"),
  list(step = "3 + the 2025-26 change instead of the level", y = "d_tri_stat",
       sw = c(mkt_access = "mkt_access_wits", rule_rate = "unit_deficit_share", fdi_rank = "asinh_fdi_unit", geo_distance = "geo_distance_country",
              cp_us = "cp_us_engine", cp_partner = "cp_partner_engine"), add = "log_dyad_imports", w = NULL, var = "mkt_access_wits"),
  list(step = "4 + R1 measures and weights (rule rate, FDI, unit distance, no imports control, shared lines once)", y = "d_tri_stat",
       sw = c(mkt_access = "mkt_access_wits", fdi_rank = "log_fdi_unit"), add = character(), w = W, var = "mkt_access_wits"),
  list(step = "5 + China's retaliatory tariffs, FDI rank (R2 measures)", y = "d_tri_stat", sw = character(), add = character(), w = W, var = "mkt_access"),
  list(step = "6 + partner-specific part of the change (R2 primary)", y = "d_spec", sw = character(), add = character(), w = W, var = "mkt_access"))
bridge <- do.call(rbind, pmap(bridge_steps, function(b) {
  sp <- spec("bridge", b$step, "bridge", sw = b$sw, add = b$add, weights = b$w)
  fr <- frame_for(sp, b$y); vars <- c(unlist(fr$g, use.names = FALSE), fr$ctl)
  bt <- tfe_group_boot(fr$s, b$y, vars, b$var, "M3", 9999, b$w)
  cv <- tfe_cv3(fr$s, b$y, vars, b$var, "M3", weights = b$w)
  data.frame(step = b$step, outcome = b$y, variable = b$var, n = nrow(fr$s), units = length(unique(fr$s$unit)), estimate = cv$estimate,
             se_cv3 = cv$se_cv3, p_boot = bt$p_boot, stringsAsFactors = FALSE)
}))
wcsv(bridge, "bridge_market_access.csv")

# --- 4b. the pair-level product variables split into composition and partner-specific parts (post hoc): the partner's
# competitive position and import share in M4 (both fixed effects) on the total change, its composition part, its
# partner-specific part and the 2024 index
pdc <- do.call(rbind, pmap(do.call(c, lapply(c("d_tri_stat", "d_comp", "d_spec", "tri_2024"), function(y) lapply(c("cp_partner", "partner_share"),
                                              function(v) list(y = y, v = v)))), function(t) {
  fr <- frame_for(main, t$y); vars <- c(unlist(fr$g, use.names = FALSE), fr$ctl)
  bt <- tfe_group_boot(fr$s, t$y, vars, t$v, "M4", B, W); cv <- tfe_cv3(fr$s, t$y, vars, t$v, "M4", weights = W)
  data.frame(outcome = t$y, variable = t$v, estimate = cv$estimate, se_cv3 = cv$se_cv3, p_boot = bt$p_boot, stringsAsFactors = FALSE)
}))
wcsv(pdc, "exploratory_pair_decomposition.csv")

# --- 5. China's premium within product, by outcome (two-way fixed effects; descriptive) ----------------------------------------
cpr <- do.call(rbind, lapply(c(tri_2024 = "tri_2024", change = "d_tri_stat", composition = "d_comp", partner_specific = "d_spec",
                               level_2026 = "tri_stat", collected_aug2026 = "tri"), function(y) {
  s <- tfe_reg_frame(d, c(y, W), list())
  p <- tfe_premia(s, y, weights = stats::as.formula(paste("~", W)))$partner
  data.frame(outcome = y, china_premium = p$premium[p$iso3 == "CHN"], china_rank = rank(-p$premium)[p$iso3 == "CHN"], partners = nrow(p),
             idn_vnm_mean = mean(p$premium[p$iso3 %in% c("IDN", "VNM")]))
}))
wcsv(cpr, "china_premium.csv")
if (!is.null(cl)) parallel::stopCluster(cl)

options(width = 220)
pm <- stats::reshape(rob[c("spec", "estimand", "group", "p")], idvar = c("spec", "estimand"), timevar = "group", direction = "wide")
names(pm) <- sub("^p[.]", "", names(pm))
cat("\nFamily p-values by specification:\n"); print(pm, digits = 2, row.names = FALSE)
cat("\nLeave-one-out:\n"); print(loo_sum, digits = 2, row.names = FALSE)
cat("\nExploratory geopolitics codings:\n"); print(expl[c("estimand", "coding", "estimate", "se_cv3", "p_boot", "p_ri", "treated_units", "p_holm_codings")], digits = 3, row.names = FALSE)
cat("\nDrop top-k:\n"); print(topk, digits = 3, row.names = FALSE)
cat("\nBridge:\n"); print(bridge, digits = 3, row.names = FALSE)
print(cpr)
