# Figure 8: the affordability cost of protection (EXPLORATORY). Run from the worktree root:
#   YF_SKIP_PDF=1 Rscript charts/yards_fences/scripts/08_deployment_sensitivity.R
# Writes fig08a (line sensitivity) and fig08b (sensitivity heatmap) on both grounds, their data and meta,
# data/processed/fig08_measured_inputs.csv, data/processed/fig08_qc.txt (notes/fig08.md is maintained by hand from these outputs).
#
# The repository has no measured US module price, module/equipment share of US installed cost, sourcing-scenario price
# premium, tariff pass-through or deployment elasticity, so the three stylised scenarios are NOT built. The charts are
# the transparent capex sensitivity the spec asks for in that case; the one measured anchor is a reference module share
# (BNEF global module spot price / BNEF US utility PV capex, 2024).

fa <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]), winslash = "/")) else "charts/yards_fences/scripts"
source(file.path(here, "lib_render.R"))
source(yf_path("R", "fig08_affordability.R"))
yf_figure("fig08")

# ---- inputs ----------------------------------------------------------------------------------------------------------
# BNEF LCOE Data Viewer, 2026-08-11 release. The .xlsb is flattened once to CSV by scripts/utils/bnef_lcoe.R
# (Excel automation) into the stages worktree's data/raw_cache, which sits beside the configured raw root.
lcoe_file <- c("..", "raw_cache", "bnef_lcoe", "2026-08-11 - LCOE Data__Raw LCOE data.csv")
lcoe_raw <- utils::read.csv(do.call(yf_in, c(list("raw"), as.list(lcoe_file))), skip = 8, stringsAsFactors = FALSE,
                            check.names = FALSE, colClasses = "character")
lcoe_raw <- lcoe_raw[, nzchar(names(lcoe_raw)), drop = FALSE]
ref_line <- readLines(do.call(yf_in, c(list("raw"), as.list(lcoe_file))), n = 8)[8]
bnef_real_year <- sub(".*\\(([0-9]{4}) real\\).*", "\\1", ref_line)
stopifnot(grepl("^[0-9]{4}$", bnef_real_year))

capex <- fig08_bnef_long(lcoe_raw, "Capex", "US", c("PV fixed-axis", "PV tracking"))
lcoe <- fig08_bnef_long(lcoe_raw, "LCOE", "US", c("PV fixed-axis", "PV tracking"))

etsc <- readxl::read_excel(yf_in("raw", "BNEF_Energy Transition Supply Chains 2025.xlsx"), "Figure 17", col_names = FALSE, .name_repair = "minimal")
mod <- fig08_module_price(etsc)

iea <- yf_csv("raw", "Relative_Costs_IEA.csv")

# ---- measured anchor -------------------------------------------------------------------------------------------------
ref_year <- 2024L                                   # newest year with BOTH a module spot price and a BNEF historical capex
stopifnot(ref_year %in% mod$year)
mod_px <- mod$module_usd_w[mod$year == ref_year]
cx <- capex[capex$year == ref_year, ]
# historical years carry one value across the Low/Mid/High scenarios: check, then collapse
cx_u <- stats::aggregate(value ~ Technology, data = cx, FUN = function(v) { stopifnot(diff(range(v)) < 1e-6); v[1] })
cap_fixed <- cx_u$value[cx_u$Technology == "PV fixed-axis"]
cap_track <- cx_u$value[cx_u$Technology == "PV tracking"]
sh_fixed <- fig08_reference_share(mod_px, cap_fixed)
sh_track <- fig08_reference_share(mod_px, cap_track)
ref <- list(lo = min(sh_fixed, sh_track), hi = max(sh_fixed, sh_track),
            label = sprintf("Reference: %s-%s\n(world module spot price\n/ US utility PV capex, %d)",
                            formatC(100 * min(sh_fixed, sh_track), format = "f", digits = 1),
                            paste0(formatC(100 * max(sh_fixed, sh_track), format = "f", digits = 1), "%"), ref_year))

iea_pv <- iea[iea$Product == "Solar PV", ]
iea_gap <- data.frame(region = iea_pv$Region, year = iea_pv$Year, index_china100 = iea_pv$Value,
                      gap = iea_pv$Value / 100 - 1, stringsAsFactors = FALSE)
iea_mark <- iea_gap[iea_gap$region %in% c("United States", "European Union"), ]
iea_mark$label <- ifelse(iea_mark$region == "United States",
                         sprintf("IEA production-cost\ngap vs China: US %s", yf_signed_pct(iea_mark$gap)),
                         sprintf("EU %s", yf_signed_pct(iea_mark$gap)))

measured <- rbind(
  data.frame(input = "Global c-Si module spot price", unit = "US$/W (nominal)", year = mod$year, value = mod$module_usd_w,
             source = "BNEF Energy Transition Supply Chains 2025, Figure 17 (BNEF, PV Infolink)", stringsAsFactors = FALSE),
  data.frame(input = paste("US utility PV capex,", cx_u$Technology), unit = sprintf("US$/kW (%s real)", bnef_real_year), year = ref_year,
             value = cx_u$value, source = "BNEF LCOE Data Viewer, 2026-08-11 release", stringsAsFactors = FALSE),
  data.frame(input = paste("Reference module share of capex,", c("PV fixed-axis", "PV tracking")), unit = "share", year = ref_year,
             value = c(sh_fixed, sh_track), source = "Derived: module price x 1000 / capex", stringsAsFactors = FALSE),
  data.frame(input = paste("IEA relative PV production cost,", iea_gap$region), unit = "China = 100", year = iea_gap$year,
             value = iea_gap$index_china100, source = "Relative_Costs_IEA.csv (OSI 'IEA relative equipment cost' input)", stringsAsFactors = FALSE))
utils::write.csv(measured, yf_processed("fig08_measured_inputs.csv"), row.names = FALSE, na = "")

# ---- QC --------------------------------------------------------------------------------------------------------------
qc <- character()
qc <- c(qc, sprintf("BNEF LCOE release header reads 'Key cost metrics (%s real)'; US PV capex %d identical across Low/Mid/High scenarios (checked): fixed-axis $%.1f/kW, tracking $%.1f/kW.",
                    bnef_real_year, ref_year, cap_fixed, cap_track))
qc <- c(qc, sprintf("Module spot price %d = $%.4f/W from ETSC 2025 Figure 17 (cross-check: the sheet's own index column gives %.1f vs 2019 = 100; recomputed %.1f).",
                    ref_year, mod_px, as.numeric(as.data.frame(etsc)[[4]][which(as.data.frame(etsc)[[2]] %in% as.character(ref_year))]),
                    100 * mod_px / mod$module_usd_w[mod$year == 2019]))
qc <- c(qc, sprintf("Reference share = %.4f*1000/%.1f = %.4f (fixed-axis), %.4f*1000/%.1f = %.4f (tracking).", mod_px, cap_fixed, sh_fixed, mod_px, cap_track, sh_track))
qc <- c(qc, sprintf("IEA relative PV production cost (%s): %s.", paste(unique(iea_gap$year), collapse = ","),
                    paste(sprintf("%s %.1f", iea_gap$region, iea_gap$index_china100), collapse = "; ")))
qc <- c(qc, sprintf("US LCOE (BNEF, %s real, Mid) %d: fixed-axis $%.1f/MWh, tracking $%.1f/MWh - context only, not modelled (no capacity factor / WACC in the extract to split capex from O&M in LCOE).",
                    bnef_real_year, ref_year, lcoe$value[lcoe$year == ref_year & lcoe$Scenario == "Mid" & lcoe$Technology == "PV fixed-axis"],
                    lcoe$value[lcoe$year == ref_year & lcoe$Scenario == "Mid" & lcoe$Technology == "PV tracking"]))

# ---- 8a: line sensitivity ----------------------------------------------------------------------------------------------
grid <- fig08_grid()
ref_grid <- data.frame(premium = FIG08_PREMIA, share = NA, capex_change = NA)
d_a <- rbind(data.frame(series = paste0("assumed share ", fig08_pct_lab(grid$share)), kind = "assumption", grid, stringsAsFactors = FALSE),
             data.frame(series = "reference share low (tracking)", kind = "measured reference",
                        premium = FIG08_PREMIA, share = ref$lo, capex_change = ref$lo * FIG08_PREMIA),
             data.frame(series = "reference share high (fixed-axis)", kind = "measured reference",
                        premium = FIG08_PREMIA, share = ref$hi, capex_change = ref$hi * FIG08_PREMIA))
# keep 5-point steps for the export (integer test: a floating %in% against seq(0, 1, 0.05) silently dropped 15/30/60/85%)
d_a <- d_a[round(100 * d_a$premium) %% 5 == 0, ]
stopifnot(all(table(d_a$series) == 21))
# label check: line end labels equal share x 100% premium
stopifnot(all(abs(grid$capex_change[grid$premium == 1] - grid$share[grid$premium == 1]) < 1e-12))
qc <- c(qc, "8a: every plotted point is share x premium (exact arithmetic); line-end values at +100% premium equal the share (checked).")

vintage <- sprintf("BNEF LCOE Data Viewer 2026-08-11 release (%s real $; US utility PV capex %d); BNEF Energy Transition Supply Chains 2025 (Apr 2025; module spot price %d, nominal); IEA relative production costs (2023) via Relative_Costs_IEA.csv", bnef_real_year, ref_year, ref_year)
src_b <- "Source: NEIS Center analysis. Measured reference: BloombergNEF LCOE Data Viewer (Aug 2026) and Energy Transition Supply Chains 2025 (BNEF, PV Infolink). All other values are assumptions."
src <- "Source: NEIS Center analysis. Measured reference: BloombergNEF LCOE Data Viewer (Aug 2026) and Energy Transition Supply Chains 2025 (BNEF, PV Infolink); IEA relative production costs (2023). All other values are assumptions."
caveat_core <- c(
  "Sensitivity, not an estimate: shares and premia are assumptions; only the reference share is derived from measured data.",
  "Reference share mixes a world module spot price with US capex; the US delivered module price and the US module share of capex are not in the repository.",
  "Assumes the premium applies to modules only and is fully paid by the project; no change to balance of system, soft costs, financing or tax credits.",
  "IEA gaps are manufacturing production costs relative to China (2023), not prices, and not a forecast of any policy's price effect.",
  "No tariff pass-through is inferred and no deployment effect is estimated (no elasticity in the repository).",
  "Capex only: financing scales with capex, so the LCOE effect is the capex change times the capital-recovery share of LCOE (smaller only by the O&M share); the extract has no capacity factor or WACC to compute it.",
  "Reference share divides a nominal 2024 module price by capex in 2025 real dollars; the deflator gap (a few percent of the share) is not corrected.",
  "The module price is per watt DC; the BNEF capex unit is '$ per kilowatt' with no stated DC/AC basis. If capex is per kW AC, the reference share is understated by the DC/AC ratio (typically about 1.2-1.35 for US utility PV, i.e. roughly 12-14% rather than 10-11%).",
  "The reference share is a hybrid: a world spot price over a US capex that already embeds US (above-world) module prices, so it is a lower bound on the module share at open-market prices.")

h_a <- "Priced at the world spot price, modules are about a tenth of US solar capex, so each 10% module premium would add about 1%"
stopifnot(round(100 * 0.1 * sh_fixed) == 1, round(100 * 0.1 * sh_track) == 1)
yf_render("fig08a_capex_sensitivity", "fig08",
  build = function() fig08a_plot(grid, ref, iea_mark, family = FAM),
  body_h = 3.2,
  title = h_a,
  subtitle = sprintf("Change in total installed capital cost of a US utility-scale solar project for an assumed module price premium. Dashed lines: assumed module shares of capex. Orange: reference share from measured %d prices", ref_year),
  notes = c(sprintf("Note: Arithmetic sensitivity: capex change = module share x module premium, with balance of system, soft costs and financing unchanged. Reference share = world crystalline-silicon module spot price ($%.3f/W, %d) / BNEF US utility PV capex (fixed-axis $%s/kW, tracking $%s/kW, %d; %s real $); the US delivered module price and the US module share are not measured here. Dotted: IEA 2023 PV production-cost gap vs China (a cost, not a price). Not an estimate of any policy's price effect, of tariff pass-through or of deployment losses.",
                    mod_px, ref_year, formatC(cap_fixed, format = "f", digits = 0), formatC(cap_track, format = "f", digits = 0), ref_year, bnef_real_year)),
  source = src, data = d_a,
  meta = list(headline = h_a,
              caption = "Arithmetic sensitivity of US utility-scale solar capex to an assumed module price premium, for assumed module cost shares, with a reference share derived from 2024 measured prices.",
              finding = sprintf("At open-market module prices modules are about %s-%s of US utility PV capex, so a module price premium moves total capex by roughly a tenth of the premium (+100%% premium -> about +%s). The capex cost of protection scales one-for-one with the module share, which the repository cannot measure for the US.",
                                yf_pct(ref$lo, 1), yf_pct(ref$hi, 1), yf_pct(ref$hi, 0)),
              caveats = caveat_core, vintage = vintage, status = "Exploratory or follow-up research",
              placement = "Large yard section, as a boxed methodological illustration (not a finding); or appendix.", version = "A"))

# ---- 8b: heatmap ----------------------------------------------------------------------------------------------------
heat <- expand.grid(premium = c(0.10, 0.25, 0.50, 1.00), share = c(sh_fixed, 0.20, 0.30, 0.40))
heat$capex_change <- heat$premium * heat$share
heat$ref <- abs(heat$share - sh_fixed) < 1e-12
d_b <- heat; d_b$kind <- ifelse(d_b$ref, "measured reference share (fixed-axis) x assumed premium", "assumed share x assumed premium")
qc <- c(qc, sprintf("8b: cell labels = premium x share; reference row uses the fixed-axis share %.4f (e.g. +100%% -> %.4f).", sh_fixed, sh_fixed))
h_b <- "At the world module spot price, doubling the module price would add about a tenth to US solar capex; at higher module shares, two to four times that"
yf_render("fig08b_capex_sensitivity_heatmap", "fig08",
  build = function() fig08b_plot(heat, family = FAM),
  body_h = 2.3,
  title = h_b,
  subtitle = sprintf("Change in total installed capital cost of a US utility-scale solar project, by assumed module price premium and module share of capex. Orange outline: reference share from measured %d prices (fixed-axis)", ref_year),
  notes = c(sprintf("Note: capex change = module share x module premium (balance of system, soft costs and financing unchanged). Reference share = world module spot price ($%.3f/W) / BNEF US fixed-axis utility PV capex ($%s/kW, %s real $), %d; other rows and all premia are assumptions. Not an estimate of any policy's price effect, tariff pass-through or deployment losses.",
                    mod_px, formatC(cap_fixed, format = "f", digits = 0), bnef_real_year, ref_year)),
  source = src_b, data = d_b,
  meta = list(headline = h_b,
              caption = "Two-way sensitivity of US utility-scale solar capex to assumed module price premium and module share of capex.",
              finding = "Same arithmetic as 8a in tabular form: the capex effect is the product of the premium and the module share; at the measured open-market reference share a +100% premium adds about a tenth to capex.",
              caveats = caveat_core, vintage = vintage, status = "Exploratory or follow-up research",
              placement = "Appendix (methods) if 8a is used; otherwise omit.", version = "B"))

writeLines(qc, yf_processed("fig08_qc.txt"))
message(paste(qc, collapse = "\n"))
