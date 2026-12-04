# Chart family 1: analysis tables and sensitivity checks (reads data/processed/01_hormuz, writes tables there).
#
#   Rscript charts/2026_year_in_review/scripts/11_hormuz_analysis.R
#
# Runs before 12_hormuz_charts.R. Writes compare_windows.csv, trend_deviation.csv, scatter_1c.csv,
# crisis_alignment.csv and sensitivity_summary.csv.
source(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])), "lib_render.R"))
source(yir_path("R", "hormuz_data.R"))
FAMILY <- "01_hormuz"
rd <- function(n) { x <- utils::read.csv(yir_processed(FAMILY, n), stringsAsFactors = FALSE, check.names = FALSE)
  if ("date" %in% names(x)) x$date <- as.Date(x$date); x }
out <- function(df, name) { utils::write.csv(df, yir_processed(FAMILY, name), row.names = FALSE, na = ""); invisible(df) }

ev <- rd("ev_monthly.csv"); expo <- rd("exposure.csv"); prices <- rd("prices_monthly.csv")

# Areas: EU as an aggregate (members excluded to avoid double counting), non-EU countries, plus summary aggregates.
# Excluded: Mexico (INEGI series omits BYD, Tesla, Chirey, Omoda - EV sales understated and coverage shifts in 2025),
# quarterly-only Canada / South Africa (dropped upstream), and areas without monthly data through Aug 2026.
eu_members <- unique(ev$iso[ev$eu_member])
latest <- tapply(ev$date, ev$iso, max)
# Ukraine excluded: a wartime market whose -25 pp swing is unrelated to Hormuz and dominates any scatter.
countries <- setdiff(unique(ev$iso), c(eu_members, "World", "WXC", "SEA5", "EU4", "MEX", "UKR"))
countries <- countries[as.Date(latest[countries]) >= as.Date("2026-08-01")]
aggs <- c("World", "WXC", "SEA5")
windows <- list(
  m3 = c("2025-12-01", "2026-02-01", "2026-03-01", "2026-05-01"),
  m6 = c("2025-09-01", "2026-02-01", "2026-03-01", "2026-08-01"),
  m8 = c("2025-07-01", "2026-02-01", "2026-03-01", "2026-10-01"))
cmp <- hz_compare_table(ev, c(countries, aggs), windows)
cmp$car_sales_2025 <- expo$car_sales_2025[match(cmp$iso, expo$iso)]
out(cmp, "compare_windows.csv")

# Trend deviation: seasonal linear trend fitted Jan 2023 - Feb 2026, evaluated Mar - Aug 2026 (and Mar - Oct).
tr6 <- hz_trend_table(ev, c(countries, aggs), "2023-01-01", "2026-02-01", "2026-03-01", "2026-08-01")
tr8 <- hz_trend_table(ev, c(countries, aggs), "2023-01-01", "2026-02-01", "2026-03-01", "2026-10-01")
trns <- hz_trend_table(ev, c(countries, aggs), "2023-01-01", "2026-02-01", "2026-03-01", "2026-08-01", seasonal = FALSE)
tr <- merge(tr6, tr8[, c("iso", "deviation_pp")], by = "iso", suffixes = c("_m6", "_m8"))
tr <- merge(tr, setNames(trns[, c("iso", "deviation_pp")], c("iso", "deviation_pp_m6_noseason")), by = "iso", all.x = TRUE)
out(tr, "trend_deviation.csv")

# 1C scatter table.
m6 <- cmp[cmp$window == "m6", ]
sc <- merge(m6, expo[, c("iso", "oil_net_import_raw", "og_net_import", "hormuz_exposure", "hormuz_exposure_ex_are", "region", "oil_gulf_share")], by = "iso")
sc$oil_net_import <- pmin(pmax(sc$oil_net_import_raw, 0), 1)
sc$trend_dev_pp <- tr$deviation_pp_m6[match(sc$iso, tr$iso)]
sc$acc_m3 <- cmp$acceleration_pp[cmp$window == "m3"][match(sc$iso, cmp$iso[cmp$window == "m3"])]
sc$acc_m8 <- cmp$acceleration_pp[cmp$window == "m8"][match(sc$iso, cmp$iso[cmp$window == "m8"])]
sc <- sc[!is.na(sc$acceleration_pp) & !is.na(sc$oil_net_import), ]
out(sc, "scatter_1c.csv")

# Correlations across specifications (n, Spearman, Pearson, car-market-weighted Pearson).
xs <- c(oil_net_import = "Net oil import dependence", og_net_import = "Net oil+gas import dependence",
        hormuz_exposure = "Hormuz-route exposure", hormuz_exposure_ex_are = "Hormuz-route exposure excl. UAE")
ys <- c(acceleration_pp = "Acceleration, 6-month windows (pp)", acc_m3 = "Acceleration, 3-month windows (pp)",
        acc_m8 = "Acceleration, 8-month windows (pp)", trend_dev_pp = "Deviation from seasonal trend, Mar-Aug 2026 (pp)",
        post_yoy_pp = "Post-shock YoY share change only (pp)")
cors <- do.call(rbind, lapply(names(xs), function(xn) do.call(rbind, lapply(names(ys), function(yn) {
  r <- hz_cor(sc[[xn]], sc[[yn]], sc$car_sales_2025)
  r2 <- hz_cor(sc[[xn]][sc$iso != "CHN"], sc[[yn]][sc$iso != "CHN"])
  data.frame(x = xs[[xn]], y = ys[[yn]], n = r[["n"]], spearman = r[["spearman"]], pearson = r[["pearson"]],
             pearson_weighted = r[["pearson_w"]], spearman_excl_china = r2[["spearman"]])
}))))
out(cors, "sensitivity_correlations.csv")

# Robustness of the country ranking across windows / trend method: share of the 10 largest markets whose sign of
# acceleration agrees across specifications.
big <- head(m6$iso[order(-m6$car_sales_2025)], 15)
rob <- do.call(rbind, lapply(c(big, "World", "WXC"), function(i) {
  g <- function(w) cmp$acceleration_pp[cmp$iso == i & cmp$window == w]
  data.frame(iso = i, acc_m3 = g("m3"), acc_m6 = g("m6"), acc_m8 = g("m8"),
             trend_dev_m6 = tr$deviation_pp_m6[match(i, tr$iso)], trend_dev_m8 = tr$deviation_pp_m8[match(i, tr$iso)],
             post_sales_yoy_m6 = cmp$post_sales_yoy_pct[cmp$iso == i & cmp$window == "m6"],
             pre_sales_yoy_m6 = cmp$pre_sales_yoy_pct[cmp$iso == i & cmp$window == "m6"])
}))
rob$sign_agree <- apply(rob[, c("acc_m3", "acc_m6", "acc_m8", "trend_dev_m6", "trend_dev_m8")], 1, function(v) {
  v <- v[!is.na(v)]; if (!length(v)) NA else all(v > 0) || all(v < 0) })
out(rob, "sensitivity_ranking.csv")

# 1D crisis alignment: onset month = Feb 2022 (invasion 24 Feb) and Feb 2026 (war 28 Feb); months -6..+9.
onsets <- c("2022" = "2022-02-01", "2026" = "2026-02-01")
al_p <- do.call(rbind, lapply(names(onsets), function(cn) {
  p <- prices[prices$series %in% c("DCOILBRENTEU", "PNGASEUUSDM", "GASREGW", "PNGASJPUSDM"), ]
  a <- hz_align(p, onsets[[cn]], cn)
  do.call(rbind, lapply(split(a, a$series), function(s) { s$index <- yir_index(s$value, s$rel_month %in% -3:-1); s }))
}))
al_p$kind <- "price"
al_e <- do.call(rbind, lapply(names(onsets), function(cn) hz_align(ev[ev$iso %in% c("World", "WXC", "CHN", "EU4", "USA", "JPN", "KOR", "IND", "GBR"),
                                                                     c("iso", "area", "date", "share_ev", "share_ev_yoy_pp", "share_ev_r3", "ev_yoy_pct")], onsets[[cn]], cn)))
out(al_p, "crisis_alignment_prices.csv"); out(al_e, "crisis_alignment_ev.csv")
# Summary: mean YoY pp change in EV share for rel months -6..-1 vs 1..8, by crisis and market.
sm <- do.call(rbind, lapply(split(al_e, list(al_e$iso, al_e$crisis), drop = TRUE), function(x)
  data.frame(iso = x$iso[1], crisis = x$crisis[1], pre_yoy_pp = mean(x$share_ev_yoy_pp[x$rel_month %in% -6:-1]),
             post_yoy_pp = mean(x$share_ev_yoy_pp[x$rel_month %in% 1:8]), n_post = sum(!is.na(x$share_ev_yoy_pp[x$rel_month %in% 1:8])),
             share_at_onset_m1 = x$share_ev[x$rel_month == -1][1])))
sm$acceleration_pp <- sm$post_yoy_pp - sm$pre_yoy_pp
pk <- do.call(rbind, lapply(split(al_p, list(al_p$series, al_p$crisis), drop = TRUE), function(x)
  data.frame(series = x$series[1], crisis = x$crisis[1], peak_index = max(x$index[x$rel_month >= 0], na.rm = TRUE),
             mean_index_post = mean(x$index[x$rel_month %in% 1:8], na.rm = TRUE), base_level = mean(x$value[x$rel_month %in% -3:-1]))))
out(sm, "crisis_comparison_ev.csv"); out(pk, "crisis_comparison_prices.csv")
print(sm[order(sm$iso, sm$crisis), ], row.names = FALSE, digits = 3)
print(pk, row.names = FALSE, digits = 3)
print(rob, row.names = FALSE, digits = 2)
print(cors, row.names = FALSE, digits = 2)
