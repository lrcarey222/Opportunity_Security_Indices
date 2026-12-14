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

# Verdicts and chart data of the TRI regression (revisions R1 and R2). Reads the tables 10 and 11 write to
# outputs/trade_fence_explainer/regression/; writes regression_verdicts.csv there and the data and titles of charts
# 10a-10c to outputs/trade_fence_explainer/data/ (drawn by 02_draw_charts.R, uploaded by 04_datawrapper.R). Exploratory
# results stay out of the chart titles.

cfg <- yaml::read_yaml(Sys.getenv("OPSI_TRADE_FENCE_EXPLAINER", file.path(repo_root, "config", "trade_fence_explainer.yml")))
config <- getOption("opportunity_security.config")
abs_path <- function(p) if (grepl("^([A-Za-z]:)?[/\\\\]", p)) p else file.path(repo_root, p)
need <- function(p) { if (!file.exists(p)) stop(p, " not found."); p }
reg_dir <- abs_path(cfg$tri_regression$output_dir)
data_dir <- file.path(abs_path(cfg$output_dir), "data")
rr <- function(f) utils::read.csv(need(file.path(reg_dir, f)), stringsAsFactors = FALSE)
wr <- function(x, f, dir = reg_dir) utils::write.csv(x, file.path(dir, f), row.names = FALSE, na = "")
est <- readRDS(need(file.path(repo_root, config$processed_dir, cfg$tri_regression$models_out)))$data   # the estimation sample

pt <- rr("primary_tests.csv"); rob <- rr("robustness_tests.csv"); rs <- rr("robustness_specs.csv"); loo <- rr("robustness_loo_summary.csv")
sh <- rr("shapley_r2.csv"); vd <- rr("variance_decomposition.csv"); cdec <- rr("change_decomposition.csv")
SHORT <- c(geopolitics = "1 Geopolitical conflict", vulnerability = "2 Supply-chain vulnerability", competition = "3 Industrial competition",
           market_access = "4a Market access (reciprocity)", deployment = "4b Deployment need", balance = "5 Balance of trade",
           leverage = "6 Investment leverage")
VAR_LABEL <- c(geo_distance = "UN-vote distance from the US", need = "US supply-chain need (cell)", siv = "Strategic Industrial Value (cell)",
               mkt_access = "Partner's tariff on US goods", deploy_need = "US deployment need (technology)",
               rule_rate = "April 2025 deficit-rule rate", log_pledge = "Pledge to invest in the US (log)",
               partner_share = "Partner's share of US imports (pair)", cp_partner = "Partner's competitive position (pair)")

# --- verdicts ---------------------------------------------------------------------------------------------------------------
# robustness support counts only the pre-registered kinds of check: other outcomes, samples and measures (not instrument
# decompositions, outcome forms, the pre-period falsification, post-treatment or post hoc controls)
pre <- rs$spec[rs$kind %in% c("outcome", "sample", "measure") & !rs$post_hoc & rs$spec != "main"]
v <- pt
v$specs_n <- vapply(seq_len(nrow(v)), function(i) sum(rob$estimand == v$estimand[i] & rob$group == v$group[i] & rob$spec %in% pre), numeric(1))
v$specs_p05_same_sign <- vapply(seq_len(nrow(v)), function(i) {
  z <- rob[rob$estimand == v$estimand[i] & rob$group == v$group[i] & rob$spec %in% pre, ]
  sum(z$p < 0.05 & sign(z$estimate) == sign(v$estimate[i]), na.rm = TRUE) }, numeric(1))
pp <- rob[rob$spec == "pre_2024", ]
k <- match(paste(v$estimand, v$group), paste(pp$estimand, pp$group))
v$p_pre2024 <- pp$p[k]; v$est_pre2024 <- pp$estimate[k]
v$in_2024_too <- !is.na(v$p_pre2024) & v$p_pre2024 < 0.10 & sign(v$est_pre2024) == sign(v$estimate)
v$verdict_note <- ifelse(v$in_2024_too & grepl("^(Supported|Suggestive)", v$verdict), "also present in the 2024 tariffs", "")
lm_ <- match(paste(v$estimand, v$group), paste(loo$estimand, loo$group))
v$loo_dim <- loo$dim[lm_]; v$loo_share_p05 <- loo$share_p_below_05[lm_]; v$loo_p_max <- loo$p_max[lm_]; v$loo_dropped_at_max <- loo$dropped_at_max[lm_]
v$short <- unname(SHORT[v$group])
wr(v, "regression_verdicts.csv")

# --- 10a: what accounts for the variation (R-squared of each model, same base per panel) --------------------------------------
pan <- c(change = "change_total", level = "level")
a <- do.call(rbind, lapply(names(pan), function(e) {
  r2 <- stats::setNames(vd$r2[vd$estimand == e], vd$component[vd$estimand == e])
  s <- sh[sh$estimand == e, ]
  rbind(data.frame(estimand = pan[[e]], label = c("Which product it is (technology x stage)", "Which supplier it is", "Both together"),
                   r2 = c(r2[["technology x stage cell"]], r2[["supplier"]], r2[["supplier + cell"]]), kind = "identity", sub = FALSE),
        data.frame(estimand = pan[[e]], label = c("All six explanations, with controls", "Controls and stage alone"),
                   r2 = c(s$r2_full[1], s$r2_controls_only[1]), kind = c("motive", "control"), sub = FALSE),
        data.frame(estimand = pan[[e]], label = paste0("of which ", sub("^[0-9a-b]+ ", "", unname(SHORT[s$group]))),
                   r2 = s$shapley_r2, kind = "motive", sub = TRUE))
}))
a$n_dyads <- nrow(est); a$n_partners <- length(unique(est$iso3)); a$n_units <- length(unique(est$unit)); a$n_cells <- length(unique(est$cell))
a$share_composition_within_cells <- cdec$share_composition[cdec$scope == "within cells"]
wr(a, "10a_tri_variance_explained.csv", data_dir)

# --- 10b: p-values of the three families; ticks: robustness checks of the primary family ---------------------------------------
b <- data.frame(group = v$group, label = v$short, estimand = v$estimand, p = v$p,
                verdict = ifelse(nzchar(v$verdict_note), paste0(v$verdict, ", also in 2024"), v$verdict), stringsAsFactors = FALSE)
bw <- stats::reshape(b, idvar = c("group", "label"), timevar = "estimand", direction = "wide")
bw <- bw[match(names(SHORT), bw$group), ]
ticks <- rob[rob$spec %in% pre & rob$estimand == "primary", c("group", "spec", "p")]
ticks$label <- unname(SHORT[ticks$group])
wr(bw, "10b_tri_explanation_tests.csv", data_dir)
wr(ticks[c("label", "spec", "p")], "10b_tri_explanation_tests_by_spec.csv", data_dir)

# --- 10c: each explanation's main effect with its 95% interval, primary family and level ---------------------------------------
vv <- v[v$estimand %in% c("primary", "level"), ]
c10 <- data.frame(group = vv$group, label = vv$short, estimand = vv$estimand, var = vv$main_var, var_label = unname(VAR_LABEL[vv$main_var]),
                  expected = vv$expected, estimate = vv$estimate, lo = vv$ci_lo, hi = vv$ci_hi, se_type = vv$se_type, mde80 = vv$mde80, p = vv$p,
                  outcome = vv$y, verdict = vv$verdict, stringsAsFactors = FALSE)
wr(c10, "10c_tri_effects.csv", data_dir)

# --- 10d: the 2025-26 added duty with all measures and without Section 232 or 301 (descriptive; not a test of the plan) ------
source(file.path(repo_root, "R", "trade_fence_explainer", "tri_regression.R"))
STAGE_ORDER <- c("Extraction", "Refining", "Components", "Assembly")
dd <- rbind(cbind(panel = "By supply-chain stage", tfe_instrument_decomposition(est, "stage")),
            cbind(panel = "By technology", tfe_instrument_decomposition(est, "tech")),
            cbind(panel = "By supplier (policy unit)", tfe_instrument_decomposition(est, "unit")))
dd$order <- ifelse(dd$panel == "By supply-chain stage", match(dd$group, STAGE_ORDER), stats::ave(-dd$total, dd$panel, FUN = rank))
dd$label <- dd$group
iu <- dd$panel == "By supplier (policy unit)"
dd$label[iu] <- ifelse(dd$group[iu] == "EU", "European Union",
                       countrycode::countrycode(dd$group[iu], "iso3c", "country.name", custom_match = c(KOR = "South Korea", RUS = "Russia")))
wr(dd, "10d_instrument_decomposition.csv", data_dir)
wr(dd, "instrument_decomposition.csv")
# how much of the spread between products and between suppliers each instrument makes: the variance of the two-way
# fixed-effects premia of the 2025-26 change, with all instruments and without the Section 232 or Section 301 actions
pv <- do.call(rbind, lapply(c(all = "d_tri_stat", without_232 = "d_tri_stat_no232", without_301 = "d_tri_stat_no301"), function(y) {
  p <- tfe_premia(est, y, weights = ~ unique_share)
  pu <- stats::aggregate(premium ~ unit, data = transform(p$partner, unit = est$unit[match(p$partner$iso3, est$iso3)]), FUN = mean)
  data.frame(outcome = y, var_product_premia = stats::var(p$cell$premium), var_supplier_premia = stats::var(pu$premium))
}))
pv$share_of_product_spread <- pv$var_product_premia / pv$var_product_premia[1]
# how much of the product premia the Section 232 weight share (2024 imports on Section 232 lines) and the stage explain
cpm <- tfe_premia(est, "d_tri_stat", weights = ~ unique_share)$cell
cs <- tapply(est$s232_weight_share * est$imports_2024, est$cell, sum) / tapply(est$imports_2024, est$cell, sum)
cpm$s232_share <- unname(cs[cpm$cell]); cpm$stage <- est$stage[match(cpm$cell, est$cell)]
pv$r2_product_premia_s232_share <- summary(stats::lm(premium ~ s232_share, data = cpm))$r.squared
pv$r2_product_premia_stage <- summary(stats::lm(premium ~ stage, data = cpm))$r.squared
pv$r2_product_premia_both <- summary(stats::lm(premium ~ s232_share + stage, data = cpm))$r.squared
pv$share_of_supplier_spread <- pv$var_supplier_premia / pv$var_supplier_premia[1]
wr(pv, "instrument_spread.csv")
# partner-specific premia (net of product mix) with each unit's 2026 Section 301 forced-labour tier or cap
ps <- tfe_premia(est, "d_spec", weights = ~ unique_share)$partner
ps$unit <- est$unit[match(ps$iso3, est$iso3)]
ps <- stats::aggregate(premium ~ unit, data = ps, FUN = mean)
tr <- utils::read.csv(need(abs_path(file.path(cfg$tri_regression$reference_dir, "partner_tariff_regime_2026.csv"))), stringsAsFactors = FALSE)
ps$tier <- sub(" [(].*", "", tr$tier_group[match(ps$unit, tr$unit)])
ps <- ps[order(-ps$premium), ]
wr(ps, "partner_specific_premia.csv")

# --- titles (shared by 02 and 04; they follow the primary-family verdicts) ----------------------------------------------------
SENTENCE <- c(geopolitics = "Partners further from the US in UN votes were singled out for larger US tariff increases in 2025-26",
              vulnerability = "US tariffs rose more in products where US supply chains are most vulnerable",
              competition = "US tariffs rose more in strategically valuable products and against strong competitors",
              market_access = "Partners with higher tariffs on US goods were singled out for larger US tariff increases in 2025-26",
              deployment = "US tariffs rose less on technologies the US most needs to deploy",
              balance = "Partners with larger trade surpluses with the US were singled out for larger US tariff increases in 2025-26",
              leverage = "Partners pledging more investment in the US were spared larger US tariff increases in 2025-26")
vp <- v[v$estimand == "primary", ]
sup <- vp$group[vp$verdict == "Supported"]; sug <- vp$group[vp$verdict == "Suggestive"]
t10b <- if (length(sup) == 1) sprintf("%s; no other candidate explanation is supported", SENTENCE[[sup]]) else
  if (length(sup) > 1) sprintf("%d of seven candidate explanations of the 2025-26 tariff increases are supported", length(sup)) else
  if (length(sug)) sprintf("No candidate explanation of the 2025-26 tariff increases is supported; %s comes closest", tolower(sub("^[0-9a-b]+ ", "", SHORT[[sug[1]]]))) else
  "None of six candidate explanations accounts for which partners faced larger US tariff increases in 2025-26"
nz <- vp$ci_lo > 0 | vp$ci_hi < 0
opp <- nz & ((vp$expected == "+" & vp$estimate < 0) | (vp$expected == "-" & vp$estimate > 0))
t10c <- sprintf("%s of seven main effects on the 2025-26 tariff increases %s distinguishable from zero%s",
                c("None", "One", "Two", "Three", "Four", "Five", "Six", "Seven")[sum(nz) + 1], if (sum(nz) == 1) "is" else "are",
                if (sum(nz) > 0 && all(opp[nz])) if (sum(nz) == 1) ", and it runs against the expected sign" else ", all against the expected sign" else "")
al <- a[a$estimand == "level", ]
t10a <- sprintf("Which product and which supplier account for %.0f%% of the variation in the US tariff level; the six candidate explanations add %.0f points",
                100 * al$r2[al$label == "Both together"], 100 * (al$r2[al$label == "All six explanations, with controls"] - al$r2[al$label == "Controls and stage alone"]))
st <- dd[dd$panel == "By supply-chain stage", ]
sh232 <- 1 - pv$share_of_product_spread[pv$outcome == "d_tri_stat_no232"]
t10d <- sprintf("Section 232 makes most of the difference between products: without it, the spread in 2025-26 increases between products shrinks by %.0f%%",
                100 * sh232)
wr(data.frame(chart = c("10a", "10b", "10c", "10d"), title = c(t10a, t10b, t10c, t10d)), "10_titles.csv", data_dir)

# --- quality checks (regression/qc_checks.csv) -------------------------------------------------------------------------------
source(file.path(repo_root, "R", "trade_fence_explainer", "tri_regression.R"))
qc <- list()
add_qc <- function(id, check, pass, detail) qc[[length(qc) + 1]] <<- data.frame(id = id, check = check, pass = isTRUE(pass), detail = detail)
dec <- max(abs(est$d_comp + est$d_spec - est$d_tri_stat))
add_qc("R1", "Decomposition identity: composition + partner-specific = total change", dec < 1e-8, sprintf("max abs difference %.2e", dec))
add_qc("R2", "Shared-line weights in (0, 1]", all(est$unique_share > 0 & est$unique_share <= 1), sprintf("range %.3f-%.3f", min(est$unique_share), max(est$unique_share)))
pr1 <- v[v$estimand == "primary", ]
add_qc("R3", "Primary p-values: Monte Carlo s.e. below 0.002", all(pr1$p_mc_se < 0.002), sprintf("max %.5f", max(pr1$p_mc_se)))
vchk <- tfe_reg_verdict(v$p, ifelse(v$estimand == "primary", v$p_holm, v$p_holm_all), v$sign_ok, v$stable)
add_qc("R4", "Verdicts reproduce from p, Holm, sign and stability", identical(vchk, v$verdict), sprintf("%d of %d match", sum(vchk == v$verdict), nrow(v)))
add_qc("R5", "Every primary test has a p-value and an interval", all(!is.na(pr1$p) & !is.na(pr1$ci_lo) & !is.na(pr1$ci_hi)), sprintf("%d tests", nrow(pr1)))
add_qc("R6", "Estimation sample as documented (pairs, policy units, cells)", nrow(est) > 500 && length(unique(est$unit)) >= 20,
       sprintf("%d pairs, %d partners, %d policy units, %d cells", nrow(est), length(unique(est$iso3)), length(unique(est$unit)), length(unique(est$cell))))
chn <- rr("china_premium.csv")
add_qc("R7", "China's Section 301 four-year-review steps entered: China's partner-specific 2025-26 premium is positive",
       isTRUE(chn$china_premium[chn$outcome == "d_spec"] > 0), paste(sprintf("%s %.1f", chn$outcome, chn$china_premium), collapse = "; "))
qcd <- do.call(rbind, qc); wr(qcd, "qc_checks.csv")
message(sprintf("Regression QC: %d of %d pass", sum(qcd$pass), nrow(qcd)))

options(width = 220)
print(v[c("estimand", "short", "main_var", "y", "p", "p_holm", "p_holm_all", "estimate", "ci_lo", "ci_hi", "mde80", "specs_p05_same_sign", "specs_n",
          "loo_share_p05", "p_pre2024", "verdict", "verdict_note")], digits = 3, row.names = FALSE)
cat("\n", t10a, "\n", t10b, "\n", t10c, "\n")
