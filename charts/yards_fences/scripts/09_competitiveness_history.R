# Figure 9 (exploratory): industrial capabilities evolve over time.
# Atlas HS92 1995-2024 shares of world exports for four products with a consistent HS92 definition.
# Run from the worktree root: YF_SKIP_PDF=1 Rscript charts/yards_fences/scripts/09_competitiveness_history.R
source(file.path(Sys.getenv("YF_DIR", "charts/yards_fences"), "scripts", "lib_render.R"))
yf_figure("fig09")
source(yf_path("R", "fig09_capabilities_history.R"))

products <- fig09_products()

# ---- Inputs ----------------------------------------------------------------------------------------------------------
# Atlas HS92 6-digit country x product x year file (Dataverse V18, 1995-2024; ~1 GB). The rows for the four codes and
# each country's total exports are cached under data/processed, keyed on the source file's size and mtime.
atlas_f <- yf_in("raw", "hs92_country_product_year_6.csv")
key <- paste(file.info(atlas_f)$size, format(file.info(atlas_f)$mtime, "%Y-%m-%d %H:%M:%S"))
cache_f <- yf_processed("fig09_atlas_extract.rds")
ext <- if (file.exists(cache_f)) readRDS(cache_f) else NULL
if (is.null(ext) || !identical(ext$key, key)) {
  message("Reading the Atlas HS92 6-digit file (one pass, ~20 s)")
  a <- data.table::fread(atlas_f, select = c("country_iso3_code", "product_hs92_code", "year", "export_value", "global_market_share"),
                         colClasses = list(character = "product_hs92_code"), showProgress = FALSE)
  rows <- as.data.frame(a[a$product_hs92_code %in% products$hs6, ])
  ext <- list(key = key,
              rows = data.frame(iso3 = rows$country_iso3_code, hs6 = rows$product_hs92_code, year = as.integer(rows$year),
                                usd = as.numeric(rows$export_value), atlas_share = as.numeric(rows$global_market_share),
                                stringsAsFactors = FALSE))
  rm(a); invisible(gc())
  saveRDS(ext, cache_f)
}
atlas <- ext$rows
world_file <- yf_csv("raw", "hs92_product_year_6.csv", na = c("", "NA"))
world_file$hs6 <- formatC(suppressWarnings(as.integer(world_file$product_hs92_code)), width = 6, flag = "0")
coalition <- yf_rds("processed", "coalition_tbl.rds")
master <- yf_csv("repo", "data", "reference", "energy_hs6_master.csv")
ct <- data.table::fread(yf_in("raw", "comtrade_energy_trade.csv"), select = c("ref_year", "reporter_iso", "flow_code", "partner_code", "cmd_code", "primary_value"),
                        colClasses = list(character = "cmd_code"), showProgress = FALSE)

# ---- Data ------------------------------------------------------------------------------------------------------------
sh <- fig09_shares(atlas[c("iso3", "hs6", "year", "usd")])
d_lines <- fig09_lines(sh, products)
lead <- fig09_leaders(sh, products, coalition)

# ---- QC --------------------------------------------------------------------------------------------------------------
qc <- list()
# 1. World totals: sum over Atlas country rows vs the Atlas product-year file.
w <- unique(sh[c("hs6", "year", "world_usd")])
w$file_usd <- world_file$export_value[match(paste(w$hs6, w$year), paste(world_file$hs6, world_file$year))]
w$rel_diff <- w$world_usd / w$file_usd - 1
qc$world_max_abs_rel_diff <- max(abs(w$rel_diff), na.rm = TRUE)
# 2. Our share vs the Atlas's own global_market_share column (expected in percent or fraction).
m <- merge(sh, atlas[c("iso3", "hs6", "year", "atlas_share")], by = c("iso3", "hs6", "year"))
sc <- if (max(m$atlas_share, na.rm = TRUE) > 1.5) 100 else 1
qc$share_vs_atlas_max_abs_pp <- 100 * max(abs(m$share - m$atlas_share / sc), na.rm = TRUE)
# 3. Every focus economy has Atlas rows for every product-year (zero is a real zero, not missing).
qc$focus_rows_missing <- sum(!paste(d_lines$iso3, d_lines$hs6, d_lines$year) %in% paste(atlas$iso3, atlas$hs6, atlas$year))
# 4. Coverage of the HS92 codes in 2024: Comtrade reporters' 2024 exports of the narrow HS2022 codes vs Atlas world.
ctx <- ct[ct$flow_code == "X" & ct$partner_code == 0 & ct$ref_year == 2024 & !ct$reporter_iso %in% c("HKG"), ]
narrow <- function(codes) sum(ctx$primary_value[ctx$cmd_code %in% codes], na.rm = TRUE)
aw24 <- function(h) w$world_usd[w$hs6 == h & w$year == 2024]
qc$pv_2024_comtrade_854142_43_usd <- narrow(c("854142", "854143"))
qc$pv_share_of_atlas_854140_2024 <- qc$pv_2024_comtrade_854142_43_usd / aw24("854140")
qc$liion_2024_comtrade_850760_usd <- narrow("850760")
qc$liion_share_of_atlas_850780_2024 <- qc$liion_2024_comtrade_850760_usd / aw24("850780")
qc$master_854140_note <- master$note[master$hs6 %in% c(854140, "854140")][1]
qc$groups_in_table <- paste(sort(unique(paste(lead$iso3, lead$group))), collapse = "; ")
print(str(qc))
qc_df <- data.frame(check = names(qc), value = vapply(qc, function(v) as.character(v)[1], ""), stringsAsFactors = FALSE)
utils::write.csv(qc_df, yf_processed("fig09_qc.csv"), row.names = FALSE)
utils::write.csv(w, yf_processed("fig09_world_totals_check.csv"), row.names = FALSE)
stopifnot(qc$world_max_abs_rel_diff < 0.01, qc$share_vs_atlas_max_abs_pp < 0.1, qc$focus_rows_missing == 0)

pk <- function(iso, h) { z <- d_lines[d_lines$iso3 == iso & d_lines$hs6 == h, ]; z[which.max(z$share), c("year", "share")] }
v <- function(iso, h, y) d_lines$share[d_lines$iso3 == iso & d_lines$hs6 == h & d_lines$year == y]
message(sprintf("JPN solar peak %s %.1f%%; JPN batteries peak %s %.1f%%; CHN solar 2024 %.1f%%; CHN batt 2024 %.1f%%",
                pk("JPN", "854140")$year, 100 * pk("JPN", "854140")$share, pk("JPN", "850780")$year, 100 * pk("JPN", "850780")$share,
                100 * v("CHN", "854140", 2024), 100 * v("CHN", "850780", 2024)))

# ---- Charts ----------------------------------------------------------------------------------------------------------
vintage <- "Atlas of Economic Complexity HS92 6-digit (Harvard Dataverse doi:10.7910/DVN/T4CHWJ V18, released 2026-04-22), 1995-2024; trusted network = canonical coalition table (posture run c1bbb369, 2026-12-05)"
src <- "Source: Harvard Growth Lab, Atlas of Economic Complexity (HS92, 1995-2024); NEIS analysis."
caveats <- c(
  "Exports measure where goods are shipped from, not engineering capability, firm ownership or learning. Production by foreign-owned plants counts for the host economy (for example Korean-owned battery plants in Hungary and Poland, Chinese-owned solar plants in Southeast Asia); this is context, not something these data measure.",
  "HS92 codes are broader than the technologies: 8541.40 also holds LEDs and photodiodes (PV cells and modules were 76% of its HS2022 successors' world exports in 2023, per the OSI basket note); 8507.80 holds NiMH and other non-lead, non-nickel-cadmium accumulators as well as Li-ion; 8504.40 is general-purpose power electronics.",
  "Shares are ratios of current-dollar values in the same year, so general inflation cancels, but relative price differences between exporters and large price falls in some products (notably PV modules after 2010) mean a value share is not a volume or capacity share.",
  "Atlas values reconcile exporter and importer reports; re-exports through hubs (Hong Kong, Singapore, Netherlands) are not removed and stay in the world total.",
  "Wind is not shown: HS92 has no wind-turbine code (8502.31 exists only from HS1996 and maps back into 8502.30, other generating sets).",
  "Trusted-partner and coercive labels are today's OSI classification applied to every year. Taiwan is outside the OSI 64-economy network in the canonical coalition table (tier none, bloc Nonaligned) and is shown as non-aligned.",
  "Coverage check: 2024 Comtrade reporter exports of the narrow HS2022 PV codes 8541.42-43 equal 67% of Atlas world 8541.40 (the rest is LEDs/photodiodes plus reporter gaps); 2024 Comtrade reporter exports of Li-ion 8507.60 equal 104% of Atlas world 8507.80, so the Atlas reconciled values and raw reporter values differ by a few percent and Li-ion dominates the broad code.",
  "Production shares (as opposed to export shares) are not shown: no consistent 1995-2024 production series is in the repository.")

title_a <- "Export leadership in clean-energy equipment changed hands within two decades"
sub_a <- "Share of world exports, by exporting economy, 1995-2024 (%, current-dollar values)"
notes_a <- c("Note: * HS92 codes broader than the technology: 8541.40 includes LEDs and photodiodes; 8507.80 includes NiMH and other non-lead-acid accumulators; 8504.40 covers all static converters. Same five economies in every panel; panels have their own scales. Export shares show where goods ship from, not engineering capability or firm ownership.")
yf_render("fig09a_export_share_history", "fig09", function() fig09_plot_lines(d_lines, family = FAM),
  body_h = 4.0, title = title_a, subtitle = sub_a, notes = notes_a, source = src,
  data = d_lines[c("hs6", "panel", "year", "iso3", "country", "usd", "world_usd", "share")],
  meta = list(headline = title_a,
              caption = "Japan supplied about a third of world exports of solar cells and modules and over half of rechargeable-battery exports around 2000; by 2024 China held roughly half of both and Japan about 4%. The US share fell sharply in solar (13% in 1995 to 3%) and fell in transformers and static converters; in batteries it was roughly flat (6% to 5%).",
              finding = sprintf("Japan's export share peaked at %.0f%% in solar cells/modules (%s) and %.0f%% in Li-ion/other rechargeable batteries (%s) and fell to %.0f%% and %.0f%% by 2024; China rose from %.0f%% and %.0f%% (1995) to %.0f%% and %.0f%% (2024).",
                                100 * pk("JPN", "854140")$share, pk("JPN", "854140")$year, 100 * pk("JPN", "850780")$share, pk("JPN", "850780")$year,
                                100 * v("JPN", "854140", 2024), 100 * v("JPN", "850780", 2024), 100 * v("CHN", "854140", 1995), 100 * v("CHN", "850780", 1995),
                                100 * v("CHN", "854140", 2024), 100 * v("CHN", "850780", 2024)),
              caveats = caveats, vintage = vintage, status = "Exploratory or follow-up research",
              placement = "Section on reassessing yards over time (main text candidate, exploratory)", version = "A"))

title_b <- "Japan topped all four products in 1995, two of them narrowly; China tops all four in 2024"
sub_b <- "Three largest exporters of each product and their share of world exports, selected years (%)"
notes_b <- c("Note: * HS92 code broader than the technology (see Figure 9A). Square colour = today's OSI supplier group, applied to every year. One decimal shown where whole percentages would tie. Snapshot years hide intermediate leaders: the US led static converters in 1996-2001 and Korea led large transformers in 2007-12 and 2014 (Figure 9A). Export location is not firm nationality: Vietnam, Malaysia and Hungary host large foreign-owned (Chinese, Korean) plants.")
yf_render("fig09b_top_exporters", "fig09", function() {
  yf_panels(list(list(plot = fig09_group_key(unique(lead$group), family = FAM), h = 0.22),
                 list(plot = fig09_plot_leaders(lead, family = FAM), h = 3.05)))
}, body_h = 3.3, title = title_b, subtitle = sub_b, notes = notes_b, source = src,
  data = lead,
  meta = list(headline = title_b,
              caption = "Top three exporters of four clean-energy products in 1995, 2005, 2015 and 2024 (Atlas HS92).",
              finding = "Japan was the top exporter of all four products in 1995, narrowly in large transformers (13.6% vs Germany 13.2%) and static converters (12.2% vs Germany 12.1%); it still led solar cells/modules in 2005 but China had overtaken it in batteries by then. China is the top exporter of all four in 2024, with Vietnam and Malaysia (solar), Hungary and Germany (batteries), Korea and Türkiye (transformers) and Germany and the US (static converters) behind it.",
              caveats = caveats, vintage = vintage, status = "Exploratory or follow-up research",
              placement = "Appendix or companion to Figure 9A", version = "B"))
