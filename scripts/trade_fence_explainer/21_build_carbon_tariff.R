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

# Carbon intensity of US imports by HS10 line and exporter, and the implicit carbon tariff (duty per tonne of embodied
# CO2e) of US tariffs in 2024, August 2026 (observed), 4 December 2026 (statutory) and under the 25 November 2026 USTR
# Section 301 proposal. Method: outputs/trade_fence_explainer/carbon_tariff/README.md. Inputs: 20_fetch_carbon_inputs.R
# and the explainer's line table (01_build_data.R writes goods_ustr_scenarios.rds). Writes CSVs to config
# carbon_tariff.output_dir and the line table to the processed directory.

for (f in c("R/strategic_position/trade_restrictiveness.R", "R/trade_fence_explainer/trade_overview.R",
            "R/trade_fence_explainer/tri_regression.R", "R/trade_fence_explainer/carbon_tariff.R")) source(file.path(repo_root, f))
config <- getOption("opportunity_security.config")
cfg <- yaml::read_yaml(Sys.getenv("OPSI_TRADE_FENCE_EXPLAINER", file.path(repo_root, "config", "trade_fence_explainer.yml")))
cc <- cfg$carbon_tariff
abs_path <- function(p) if (grepl("^([A-Za-z]:)?[/\\\\]", p)) p else file.path(repo_root, p)
need <- function(p) { if (!file.exists(p)) stop(p, " not found (run 20_fetch_carbon_inputs.R / 01_build_data.R)."); p }
raw <- abs_path(cc$raw_dir)
out <- abs_path(cc$output_dir); dir.create(out, recursive = TRUE, showWarnings = FALSE)
proc <- file.path(repo_root, config$processed_dir)
wcsv <- function(x, f) utils::write.csv(x, file.path(out, f), row.names = FALSE, na = "")
rnd <- function(d, k = 4) { for (n in names(d)) if (is.numeric(d[[n]])) d[[n]] <- signif(d[[n]], k); d }
qc <- data.frame(check = character(), value = character(), stringsAsFactors = FALSE)
add_qc <- function(check, value) qc[nrow(qc) + 1, ] <<- list(check, as.character(value))

# --- 1. Tariff lines --------------------------------------------------------------------------------------------------
goods <- readRDS(need(file.path(proc, "trade_fence_explainer", "goods_ustr_scenarios.rds")))
goods <- goods[!is.na(goods$w) & goods$w > 0, ]
# August 2026 observed (Census calculated duty / imports for consumption); lines with no August imports take the 2024
# rate less the Section 201 safeguard, as the explainer's Dec 4 layer does (tfe_scenario_tau()).
goods$tau_base_snap <- tfe_statutory_fix(goods$tau_base, 0, goods$s232, goods$hs6, metals = FALSE)
goods$tau_aug <- ifelse(is.na(goods$tau_collected), goods$tau_base_snap, goods$tau_collected)
# Dec 4 and the proposal without AD/CVD (2024 and August 2026 carry none). Lines at the 100% cap with AD/CVD use the
# duty-only rate.
capped <- goods$tau_dec4 >= 100 & goods$adcvd_dec4 > 0
goods$tau_dec4_ex <- ifelse(capped, pmin(100, ifelse(is.na(goods$tau_dec4_duty_only), 100, goods$tau_dec4_duty_only)),
                            pmax(0, goods$tau_dec4 - goods$adcvd_dec4))
goods$tau_pb_ex <- pmin(goods$tau_dec4_ex + goods$ustr_added_base, 100)
add_qc("AD/CVD lines at the 100% cap ($bn of 2024 imports)", round(sum(goods$w[capped]) / 1e9, 2))
# A pre-2018 proxy for the Shapiro comparison: the 2024 rate without the Section 232 metals duty and the Section 201
# safeguards (mfn_proxy of 01b_ustr_proposal.R). China's lines keep their 2018-19 Section 301 duty, so read it on the
# lines excluding China.
TAUS <- c(y2024_mfn = "mfn_proxy", y2024 = "tau_base", aug2026 = "tau_aug", dec4 = "tau_dec4_ex", proposal = "tau_pb_ex",
          dec4_adcvd = "tau_dec4", proposal_adcvd = "tau_pb")
SCEN_LABEL <- c(y2024_mfn = "2024 without Section 232 metals and 201 (China keeps Section 301)",
                y2024 = "2024 applied", aug2026 = "August 2026 observed", dec4 = "4 Dec 2026 statutory (excl. AD/CVD)",
                proposal = "25 Nov 2026 USTR proposal, base (excl. AD/CVD)", dec4_adcvd = "4 Dec 2026 statutory incl. AD/CVD",
                proposal_adcvd = "USTR proposal, base, incl. AD/CVD")

# --- 2. HS10 -> NAICS -> ICIO activity; EPA supply-chain factors ------------------------------------------------------
conc <- as.data.frame(readxl::read_excel(need(file.path(raw, "census_impconcord22.xlsx")), col_types = "text"))
hn <- ct_hs10_naics(goods$hs10, conc)
goods$naics <- hn$naics; goods$naics_match <- hn$naics_match
goods$activity <- ct_naics_to_icio(goods$naics)
epa <- as.data.frame(readxl::read_excel(need(file.path(raw, "supply_chain_ghg_factors_v1.4.0.xlsx")), sheet = "CO2e"))
epa <- data.frame(naics = sprintf("%06d", as.integer(epa[["2017 NAICS Code"]])), title = epa[["2017 NAICS Title"]],
                  sef = as.numeric(epa[["Supply Chain Emission Factors without Margins"]]), stringsAsFactors = FALSE)
ef <- ct_epa_factor(goods$naics, epa)
goods$sef <- ef$sef; goods$sef_match <- ef$sef_match

# --- 3. OECD exporter x activity intensities -------------------------------------------------------------------------
scope <- utils::read.csv(need(file.path(raw, "oecd_ghgfp2025_scope_csv", "DF_SCOPE.csv")), colClasses = "character")
prod <- utils::read.csv(need(file.path(raw, "oecd_tiva2025_prod", "PROD.csv")), colClasses = "character")
scopes <- unlist(cc$scopes)
oi <- ct_oecd_intensity(scope, prod, cc$oecd_year, scopes)
oi_s <- ct_oecd_intensity(scope, prod, cc$oecd_sensitivity_year, scopes)
rm(scope, prod)
goods$area <- ct_partner_area(goods$iso3, unique(oi$area))
look <- function(tab, area, act) tab$kg_per_usd_used[match(paste(area, act), paste(tab$area, tab$activity))]
goods$I <- look(oi, goods$area, goods$activity)
goods$I_usa <- look(oi, "USA", goods$activity)
goods$I_s <- look(oi_s, goods$area, goods$activity)

# --- 4. Line intensities (kg CO2e per $), main and variants ----------------------------------------------------------
goods$shape <- ct_product_shape(goods$sef, goods$activity, goods$w)
goods$e_main <- goods$I * goods$shape                                            # OECD exporter level x EPA product shape
goods$e_sector <- goods$I                                                        # OECD exporter x activity only
goods$e_epa_ratio <- ifelse(is.na(goods$sef), goods$I, goods$sef * goods$I / goods$I_usa)  # EPA level x OECD exporter/US ratio
goods$e_us_tech <- ifelse(is.na(goods$sef), goods$I_usa, goods$sef)                # US technology for every supplier
goods$e_main_sens <- goods$I_s * goods$shape                                     # main on the sensitivity year

# --- 5. CBAM default values for the covered goods ---------------------------------------------------------------------
fcb <- need(file.path(raw, "cbam_default_values_2026_1740.xlsx"))
sheets <- lapply(stats::setNames(nm = readxl::excel_sheets(fcb)), function(s)
  suppressMessages(readxl::read_excel(fcb, sheet = s, col_names = FALSE, col_types = "text")))
cb <- ct_cbam_parse(sheets)
cm <- c("_Other Countries and Territorie" = "OTHER", "Korea, Republic of (South Korea" = "KOR", "Türkiye" = "TUR",
        "Ivory Coast" = "CIV", "Curaçao" = "CUW", "New Caledonia and dependencies" = "NCL")
cb$iso3 <- suppressWarnings(countrycode::countrycode(cb$sheet, "country.name", "iso3c", custom_match = cm))
add_qc("CBAM sheets without an ISO3 code", paste(unique(cb$sheet[is.na(cb$iso3)]), collapse = "; "))
cbh <- ct_cbam_hs6(cb[!is.na(cb$iso3), ], unique(goods$hs6))
goods$cbam_iso3 <- ifelse(goods$iso3 == "ROW", "OTHER", goods$iso3)
k_cb <- paste(goods$cbam_iso3, goods$hs6)
goods$cbam_scope <- goods$hs6 %in% cbh$hs6[cbh$iso3 == "OTHER"]
goods$cbam_sector <- cbh$sector[cbh$iso3 == "OTHER"][match(goods$hs6, cbh$hs6[cbh$iso3 == "OTHER"])]
goods$cbam_t_per_t <- cbh$total[match(k_cb, paste(cbh$iso3, cbh$hs6))]
goods$cbam_direct_t_per_t <- cbh$direct[match(k_cb, paste(cbh$iso3, cbh$hs6))]
q <- utils::read.csv(need(file.path(raw, sprintf("census_imports_qty_cbam_%s.csv", gsub("-", "", cc$census_month)))),
                     colClasses = c(cty_code = "character", hs10 = "character"))
cmap <- unique(goods[goods$iso3 != "ROW", c("cty_code", "iso3")])
uv <- ct_unit_values(q, stats::setNames(cmap$iso3, cmap$cty_code))
uv_line <- uv$usd_per_t[match(paste(goods$iso3, goods$hs6), paste(uv$iso3, uv$hs6))]
uv_all <- uv$usd_per_t[match(paste("ALL", goods$hs6), paste(uv$iso3, uv$hs6))]
goods$usd_per_t <- ifelse(is.na(uv_line), uv_all, uv_line)
goods$e_cbam_only <- goods$cbam_t_per_t * 1000 / goods$usd_per_t
goods$e_cbam <- ifelse(goods$cbam_scope & !is.na(goods$e_cbam_only), goods$e_cbam_only, goods$e_main)

# --- 6. The estimation set --------------------------------------------------------------------------------------------
goods$ch <- substr(goods$hs10, 1, 2)
goods$in_est <- !goods$ch %in% c("98", "99") & !is.na(goods$activity) & !is.na(goods$e_main)
tw <- sum(goods$w)
add_qc("2024 imports in the line table ($bn)", round(tw / 1e9, 1))
add_qc("Share left out: HS chapters 98-99 (special provisions)", round(sum(goods$w[goods$ch %in% c("98", "99")]) / tw, 4))
add_qc("Share left out: no ICIO activity (outside 98-99)", round(sum(goods$w[!goods$ch %in% c("98", "99") & is.na(goods$activity)]) / tw, 4))
add_qc("Share left out: no OECD intensity", round(sum(goods$w[!goods$ch %in% c("98", "99") & !is.na(goods$activity) & is.na(goods$e_main)]) / tw, 4))
for (lv in c("hs10", "hs8", "hs6", "hs4")) add_qc(paste0("NAICS matched at ", lv, " (share of estimated imports)"),
                                               round(sum(goods$w[goods$in_est & goods$naics_match %in% lv]) / sum(goods$w[goods$in_est]), 4))
for (lv in c("naics6", "naics5", "naics4", "naics3")) add_qc(paste0("EPA factor matched at ", lv, " (share)"),
                                                          round(sum(goods$w[goods$in_est & goods$sef_match %in% lv]) / sum(goods$w[goods$in_est]), 4))
add_qc("EPA factor missing, shape = 1 (share)", round(sum(goods$w[goods$in_est & is.na(goods$sef)]) / sum(goods$w[goods$in_est]), 4))
add_qc("Imports from partners mapped to OECD rest of world WXD (share)", round(sum(goods$w[goods$in_est & goods$area == "WXD"]) / sum(goods$w[goods$in_est]), 4))
ln <- goods[goods$in_est, ]
lines_out <- file.path(proc, cc$lines_out); dir.create(dirname(lines_out), recursive = TRUE, showWarnings = FALSE)
saveRDS(ln[c("hs10", "hs6", "iso3", "group", "w", "s232", "naics", "naics_match", "activity", "area", "sef", "sef_match",
             "shape", "I", "I_usa", "e_main", "e_sector", "e_epa_ratio", "e_us_tech", "e_main_sens", "e_cbam", "cbam_scope",
             "cbam_sector", "cbam_t_per_t", "usd_per_t", unname(TAUS))], lines_out)

# --- 7. Implicit carbon tariff: headline groups ----------------------------------------------------------------------
master <- utils::read.csv(need(file.path(repo_root, "data", "reference", "energy_hs6_master.csv")), colClasses = "character")
pc <- tfe_producing_cells(tri_basket_cells(master, unlist(cfg$techs)), unlist(cfg$techs))
clean_techs <- setdiff(unlist(cfg$techs), c("Gas", "Oil", "Coal"))
basket <- unique(pc$hs6); basket_clean <- unique(pc$hs6[pc$tech %in% clean_techs])
grp_sets <- list(
  "All suppliers" = rep(TRUE, nrow(ln)), "Trusted" = ln$group == "Trusted", "Nonaligned" = ln$group == "Nonaligned",
  "Coercive" = ln$group == "Coercive", "China" = ln$iso3 == "CHN", "Coercive excl. China" = ln$group == "Coercive" & ln$iso3 != "CHN",
  "Unassigned (rest of world)" = ln$group == "Unassigned (rest of world)", "All suppliers excl. China" = ln$iso3 != "CHN",
  "Electro-industrial basket" = ln$hs6 %in% basket, "Basket: clean technologies" = ln$hs6 %in% basket_clean,
  "Basket: clean technologies, China" = ln$hs6 %in% basket_clean & ln$iso3 == "CHN",
  "Basket: clean technologies, trusted" = ln$hs6 %in% basket_clean & ln$group == "Trusted",
  "Basket: fossil technologies (gas, oil, coal)" = ln$hs6 %in% unique(pc$hs6[!pc$tech %in% clean_techs]),
  "CBAM goods (EU scope)" = ln$cbam_scope, "Outside CBAM scope" = !ln$cbam_scope)
VARIANTS <- c(main = "e_main", sector_only = "e_sector", epa_level = "e_epa_ratio", us_technology = "e_us_tech",
              main_sens_year = "e_main_sens", cbam_override = "e_cbam")
VAR_LABEL <- c(main = "Main: OECD exporter x activity intensity, EPA product shape within activity",
               sector_only = "OECD exporter x activity intensity, no product detail",
               epa_level = "EPA product factor x OECD exporter/US ratio",
               us_technology = "EPA US factors for every supplier (domestic technology assumption)",
               main_sens_year = paste0("Main on OECD ", cc$oecd_sensitivity_year, " intensities"),
               cbam_override = "Main with CBAM country default values for CBAM goods")
grp_tab <- function(e_col) do.call(rbind, lapply(names(grp_sets), function(g) {
  i <- which(grp_sets[[g]])
  cbind(group = g, ct_totals(ln$w[i], ln[[e_col]][i], lapply(TAUS, function(tc) ln[[tc]][i])))
}))
headline <- grp_tab("e_main")
wcsv(rnd(headline), "ct_headline.csv")
variants <- do.call(rbind, lapply(names(VARIANTS), function(v) cbind(variant = v, variant_label = VAR_LABEL[[v]], grp_tab(VARIANTS[[v]]))))
wcsv(rnd(variants[variants$group %in% c("All suppliers", "Trusted", "Nonaligned", "Coercive", "China", "Electro-industrial basket",
                                        "Basket: clean technologies", "CBAM goods (EU scope)"), ]), "ct_variants.csv")
# long form of the headline for charts: scenario x group
hl_long <- do.call(rbind, lapply(names(TAUS), function(s) data.frame(
  scenario = s, scenario_label = SCEN_LABEL[[s]], group = headline$group, imports_bn = headline$imports_bn,
  emissions_mt = headline$emissions_mt, kg_per_usd = headline$kg_per_usd, duty_bn = headline[[paste0("duty_bn_", s)]],
  mean_rate_pct = headline[[paste0("rate_", s)]], ict_usd_per_t = headline[[paste0("ict_", s)]])))
wcsv(rnd(hl_long), "ct_headline_long.csv")

# --- 8. By country, activity, HS section and chapter, basket technology and stage, Section 232 status --------------
cty <- ct_by(ln, ln$iso3, "e_main", TAUS, "iso3")
cty$group <- ln$group[match(cty$iso3, ln$iso3)]; cty$oecd_area <- ln$area[match(cty$iso3, ln$iso3)]
wcsv(rnd(cty[c("iso3", "group", "oecd_area", setdiff(names(cty), c("iso3", "group", "oecd_area")))]), "ct_by_country.csv")
act <- ct_by(ln, ln$activity, "e_main", TAUS, "activity")
act$activity_label <- unname(CT_ICIO_LABELS[act$activity])
wcsv(rnd(act[c("activity", "activity_label", setdiff(names(act), c("activity", "activity_label")))]), "ct_by_activity.csv")
sec <- ct_by(ln, ct_hs_section(ln$ch), "e_main", TAUS, "hs_section")
wcsv(rnd(sec), "ct_by_hs_section.csv")
chp <- ct_by(ln, ln$ch, "e_main", TAUS, "hs_chapter")
chp$hs_section <- ct_hs_section(chp$hs_chapter)
top_act <- stats::aggregate(w ~ ch + activity, data = ln, FUN = sum); top_act <- top_act[order(top_act$ch, -top_act$w), ]
chp$main_activity <- top_act$activity[match(chp$hs_chapter, top_act$ch)]
wcsv(rnd(chp[order(chp$hs_chapter), ]), "ct_by_hs_chapter.csv")
bt <- do.call(rbind, c(
  lapply(unlist(cfg$techs), function(t) { i <- which(ln$hs6 %in% pc$hs6[pc$tech == t])
    if (!length(i)) return(NULL); cbind(cut = "technology", value = t, ct_totals(ln$w[i], ln$e_main[i], lapply(TAUS, function(tc) ln[[tc]][i]))) }),
  lapply(unique(pc$stage), function(s) { i <- which(ln$hs6 %in% pc$hs6[pc$stage == s])
    cbind(cut = "stage", value = s, ct_totals(ln$w[i], ln$e_main[i], lapply(TAUS, function(tc) ln[[tc]][i]))) }),
  lapply(c("Trusted", "Nonaligned", "Coercive", "China"), function(g) { i <- which(ln$hs6 %in% basket & (ln$group == g | (g == "China" & ln$iso3 == "CHN")))
    cbind(cut = "basket supplier group", value = g, ct_totals(ln$w[i], ln$e_main[i], lapply(TAUS, function(tc) ln[[tc]][i]))) })))
wcsv(rnd(bt), "ct_basket.csv")
drv <- ct_by(ln, ifelse(ln$s232 != "none", paste0("Section ", ln$s232), ifelse(ln$iso3 == "CHN", "China, not 232", "Other lines")),
             "e_main", TAUS, "segment")
wcsv(rnd(drv), "ct_drivers.csv")

# --- 9. Carbon bias of tariffs (Shapiro 2021) --------------------------------------------------------------------------
naics6 <- ifelse(is.na(ln$naics), NA, ln$naics)
bias <- do.call(rbind, lapply(names(TAUS), function(s) {
  t <- ln[[TAUS[[s]]]]
  specs <- list(
    "Lines: pooled" = ct_bias(t, ln$e_main, ln$w),
    "Lines: within partner (across products)" = ct_bias(t, ln$e_main, ln$w, fe = ln$iso3),
    "Lines: within HS6 (across suppliers)" = ct_bias(t, ln$e_main, ln$w, fe = ln$hs6),
    "Lines excl. China: pooled" = { k <- ln$iso3 != "CHN"; ct_bias(t[k], ln$e_main[k], ln$w[k]) },
    "Lines excl. China: within partner" = { k <- ln$iso3 != "CHN"; ct_bias(t[k], ln$e_main[k], ln$w[k], fe = ln$iso3[k]) },
    "Lines, US-technology intensity: pooled" = ct_bias(t, ln$e_us_tech, ln$w),
    "Lines, US-technology intensity: within partner" = ct_bias(t, ln$e_us_tech, ln$w, fe = ln$iso3))
  ind <- list("Industries (NAICS-6, all suppliers pooled)" = ct_bias_industry(t, ln$e_main, ln$w, naics6),
              "Industries (ICIO activity, all suppliers pooled)" = ct_bias_industry(t, ln$e_main, ln$w, ln$activity))
  rbind(do.call(rbind, lapply(names(specs), function(k) cbind(scenario = s, spec = k, specs[[k]], n_industries = NA, spearman_unweighted = NA))),
        do.call(rbind, lapply(names(ind), function(k) cbind(scenario = s, spec = k, n_lines = NA, ind[[k]][c("slope_usd_per_t", "slope_pp_per_log", "wcor_rate_intensity", "wcor_rate_log_intensity")],
                                                             n_industries = ind[[k]]$n_industries, spearman_unweighted = ind[[k]]$spearman_unweighted))))
}))
bias$scenario_label <- SCEN_LABEL[bias$scenario]
wcsv(rnd(bias), "ct_bias.csv")

# --- 10. CBAM goods: per tonne -------------------------------------------------------------------------------------
cbl <- ln[ln$cbam_scope & !is.na(ln$usd_per_t), ]
cbl$tonnes <- cbl$w / cbl$usd_per_t
cbl$t_main <- cbl$e_main * cbl$w / 1000
cbl$t_cbam <- cbl$cbam_t_per_t * cbl$tonnes
top_cb <- names(sort(tapply(cbl$w, cbl$iso3, sum), decreasing = TRUE))[1:12]
cbl$partner <- ifelse(cbl$iso3 %in% top_cb, cbl$iso3, "Other")
cbs <- function(d) {
  ok <- !is.na(d$t_cbam)
  r <- data.frame(imports_bn = sum(d$w) / 1e9, kt_product = sum(d$tonnes) / 1e3, usd_per_t_product = sum(d$w) / sum(d$tonnes),
                  main_t_co2e_per_t = sum(d$t_main) / sum(d$tonnes),
                  cbam_t_co2e_per_t = if (any(ok)) sum(d$t_cbam[ok]) / sum(d$tonnes[ok]) else NA_real_,
                  cbam_value_share = sum(d$w[ok]) / sum(d$w))
  for (s in names(TAUS)) {
    duty <- sum(d[[TAUS[[s]]]] / 100 * d$w)
    r[[paste0("duty_usd_per_t_", s)]] <- duty / sum(d$tonnes)
    r[[paste0("ict_main_", s)]] <- duty / sum(d$t_main)
    r[[paste0("ict_cbam_", s)]] <- if (any(ok)) sum(d[[TAUS[[s]]]][ok] / 100 * d$w[ok]) / sum(d$t_cbam[ok]) else NA_real_
  }
  r
}
cbt <- do.call(rbind, lapply(split(cbl, list(cbl$cbam_sector, cbl$partner), drop = TRUE), function(d)
  cbind(cbam_sector = d$cbam_sector[1], partner = d$partner[1], cbs(d))))
cbt <- rbind(cbt, do.call(rbind, lapply(split(cbl, cbl$cbam_sector), function(d) cbind(cbam_sector = d$cbam_sector[1], partner = "All", cbs(d)))))
cbt <- cbt[order(cbt$cbam_sector, cbt$partner != "All", -cbt$imports_bn), ]
wcsv(rnd(cbt), "ct_cbam_goods.csv")
add_qc("CBAM-scope imports ($bn) / with a unit value", paste(round(sum(ln$w[ln$cbam_scope]) / 1e9, 1), round(sum(cbl$w) / 1e9, 1), sep = " / "))
add_qc("CBAM-scope imports with a CBAM default value (share)", round(sum(cbl$w[!is.na(cbl$t_cbam)]) / sum(ln$w[ln$cbam_scope]), 3))

# --- 11. Reference tables: exporter x activity intensities, HS6 intensities --------------------------------------
areas <- unique(c("USA", ln$area))
ci <- merge(oi[oi$area %in% areas, ], oi_s[oi_s$area %in% areas, c("area", "activity", "kg_per_usd_used", "ratio_to_usa")],
            by = c("area", "activity"), suffixes = c("", "_sens"), all.x = TRUE)
names(ci) <- sub("_sens$", paste0("_", cc$oecd_sensitivity_year), names(ci))
ci$activity_label <- unname(CT_ICIO_LABELS[ci$activity])
wcsv(rnd(ci), "ct_exporter_activity_intensity.csv")
h6 <- stats::aggregate(data.frame(w = ln$w, ew = ln$e_main * ln$w, sw = ifelse(is.na(ln$sef), 0, ln$sef * ln$w),
                                  sw_n = ifelse(is.na(ln$sef), 0, ln$w)), list(hs6 = ln$hs6), sum)
h6$kg_per_usd <- h6$ew / h6$w; h6$epa_sef <- ifelse(h6$sw_n > 0, h6$sw / h6$sw_n, NA)
dom <- stats::aggregate(w ~ hs6 + naics + activity, data = ln, FUN = sum); dom <- dom[order(dom$hs6, -dom$w), ]; dom <- dom[!duplicated(dom$hs6), ]
h6 <- merge(h6, dom[c("hs6", "naics", "activity")], by = "hs6")
h6$epa_title <- epa$title[match(h6$naics, epa$naics)]
h6$in_basket <- h6$hs6 %in% basket
h6 <- data.frame(hs6 = h6$hs6, naics = h6$naics, epa_title = h6$epa_title, activity = h6$activity, imports_bn = h6$w / 1e9,
                 emissions_mt = h6$ew / 1e9, kg_per_usd = h6$kg_per_usd, epa_us_kg_per_usd = h6$epa_sef, in_basket = h6$in_basket)
wcsv(rnd(h6[order(-h6$emissions_mt), ]), "ct_hs6_intensity.csv")

# --- 12. Checks against the OECD's own figure for US imports ---------------------------------------------------------
ot <- utils::read.csv(need(file.path(raw, "oecd_ghgfp2025_trade_usa_imports.csv")), check.names = FALSE, colClasses = "character")
ot <- ot[ot$TIME_PERIOD == as.character(cc$oecd_year), ]
add_qc(paste0("OECD: GHG embodied in US gross imports of goods and services, ", cc$oecd_year, " (Mt CO2e, all scopes)"), ot$OBS_VALUE[ot$EXPORTER == "W"])
add_qc("This estimate: GHG embodied in 2024 US goods imports (Mt CO2e, main, cradle to gate)", round(headline$emissions_mt[headline$group == "All suppliers"], 0))
oc <- data.frame(iso3 = ot$EXPORTER, oecd_mt = as.numeric(ot$OBS_VALUE))
oc <- merge(oc, cty[c("iso3", "imports_bn", "emissions_mt")], by = "iso3")
oc$ratio_this_to_oecd <- oc$emissions_mt / oc$oecd_mt
wcsv(rnd(oc[order(-oc$oecd_mt), ]), "ct_check_oecd_bilateral.csv")
add_qc("Main / sector-only intensity, all suppliers", round(headline$kg_per_usd[1] / variants$kg_per_usd[variants$variant == "sector_only" & variants$group == "All suppliers"], 3))
wcsv(qc, "ct_qc.csv")
message("Carbon tariff tables written to ", out)
