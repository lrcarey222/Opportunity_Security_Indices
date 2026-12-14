# Chart family 1 (Hormuz and the electrification response): draw every chart from data/processed/01_hormuz.
#
#   Rscript charts/2026_year_in_review/scripts/12_hormuz_charts.R [chart ids ...]   (default: all)
#
# Needs 10_hormuz_data.R and 11_hormuz_analysis.R to have run.
source(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])), "lib_render.R"))
source(yir_path("R", "hormuz_data.R")); source(yir_path("R", "hormuz_charts.R"))
FAMILY <- "01_hormuz"
only <- commandArgs(trailingOnly = TRUE)
want <- function(id) !length(only) || id %in% only
rd <- function(n) { x <- utils::read.csv(yir_processed(FAMILY, n), stringsAsFactors = FALSE, check.names = FALSE)
  if ("date" %in% names(x)) x$date <- as.Date(x$date); x }

prices <- rd("prices_monthly.csv"); ev <- rd("ev_monthly.csv"); cx <- rd("cn_exports_monthly_region.csv")
events <- rd("events.csv"); cmp <- rd("compare_windows.csv"); tr <- rd("trend_deviation.csv"); sc <- rd("scatter_1c.csv")
cors <- rd("sensitivity_correlations.csv"); alp <- rd("crisis_alignment_prices.csv"); ale <- rd("crisis_alignment_ev.csv")
sm <- rd("crisis_comparison_ev.csv"); pk <- rd("crisis_comparison_prices.csv"); rob <- rd("sensitivity_ranking.csv")

crisis_ev <- events[events$type == "crisis" & events$label %in% c("War begins", "Ceasefire", "Truce collapses", "Tanker war"), ]
crisis_ev$label <- c("War begins" = "War begins", "Ceasefire" = "Ceasefire", "Truce collapses" = "Truce ends",
                     "Tanker war" = "Tanker war")[crisis_ev$label]
ev_last <- max(ev$date[ev$iso == "CHN"]); cx_last <- max(cx$date); p_last <- max(prices$date)
mfmt <- function(d) format(d, "%b %Y")
xlim <- as.Date(c("2024-01-01", format(p_last)))
pidx <- hz_index_prices(prices[prices$date >= as.Date("2023-06-01"), ], "2025-12-01", "2026-02-01")
src_events <- "Event dates: Wikipedia timeline corroborated by Bloomberg Law, Al Jazeera, IEA (see source register)."
f2 <- function(x, d = 1) formatC(x, format = "f", digits = d)
gv <- function(tab, iso, col, w = "m6") tab[[col]][tab$iso == iso & tab$window == w]

# Headline numbers used in titles/meta (computed, never typed).
bpk <- pk[pk$series == "DCOILBRENTEU", ]
brent_pre <- mean(prices$value[prices$series == "DCOILBRENTEU" & prices$date >= as.Date("2025-12-01") & prices$date <= as.Date("2026-02-01")])
brent_peak_m <- max(prices$value[prices$series == "DCOILBRENTEU" & prices$date >= as.Date("2026-03-01")])
ttf_pre <- mean(prices$value[prices$series == "PNGASEUUSDM" & prices$date >= as.Date("2025-12-01") & prices$date <= as.Date("2026-02-01")])
ttf_peak <- max(prices$value[prices$series == "PNGASEUUSDM" & prices$date >= as.Date("2026-03-01")])
cxt <- stats::aggregate(usd ~ date + group, cx, sum)
win_sum <- function(g, a, b) sum(cxt$usd[cxt$group == g & cxt$date >= as.Date(a) & cxt$date <= as.Date(b)])
cx_post_end <- cx_last; cx_post_ly_end <- hz_add_months(cx_last, -12)
cx_g <- sapply(c("ev_cars", "li_batteries", "solar"), function(g) 100 * (win_sum(g, "2026-03-01", cx_post_end) / win_sum(g, "2025-03-01", cx_post_ly_end) - 1))
wsh <- function(iso, d) ev$share_ev[ev$iso == iso & ev$date == as.Date(d)]

# ---- 1A primary -------------------------------------------------------------------------------------------------------
markets_1a <- c("CHN", "EU", "USA", "JPN", "KOR", "IND", "SEA5", "AUS")
if (want("01A_hormuz_electrification_response")) {
  d1a <- rbind(
    data.frame(panel = "A_prices", key = pidx$series, date = pidx$date, value = pidx$value, index = pidx$index, unit = pidx$unit),
    data.frame(panel = "B_ev_share", key = paste(ev$iso, "share_ev"), date = ev$date, value = ev$share_ev, index = NA, unit = "% of new car sales")[ev$iso %in% markets_1a & ev$date >= xlim[1], ],
    data.frame(panel = "B_bev_share", key = paste(ev$iso, "share_bev"), date = ev$date, value = ev$share_bev, index = NA, unit = "% of new car sales")[ev$iso %in% markets_1a & ev$date >= xlim[1], ],
    data.frame(panel = "C_cn_exports", key = cxt$group, date = cxt$date, value = cxt$usd, index = NA, unit = "USD (nominal)")[cxt$group %in% c("ev_cars", "li_batteries", "solar") & cxt$date >= xlim[1], ])
  yir_render("01A_hormuz_electrification_response", FAMILY,
    build = function() yir_panels(list(
      list(plot = hz_panel_prices(pidx, crisis_ev, FAM, xlim), h = 1.95, title = "A. Fossil fuel prices, monthly average (index, Dec 2025-Feb 2026 = 100)"),
      list(plot = hz_panel_ev_share(ev, markets_1a, crisis_ev[1, ], FAM, c(xlim[1], ev_last)), h = 2.75,
           title = "B. Electric share of new car sales, monthly (%)"),
      list(plot = hz_panel_cn_exports(cx, crisis_ev[1, ], FAM, c(xlim[1], cx_last)), h = 1.7,
           title = "C. China's clean-tech exports: shipments, not installations (USD bn per month)"))),
    body_h = NA,
    title = "Fuel prices spiked after Hormuz; EV shares kept climbing in most markets and China's EV and battery exports hit records",
    subtitle = sprintf("Energy prices, plug-in car sales shares and Chinese clean-tech exports, January 2024 to %s", mfmt(p_last)),
    notes = c(sprintf("Note: Panel A uses monthly averages (Brent daily, US gasoline weekly; European gas and Japan LNG are IMF monthly prices; Japan LNG is a largely oil-indexed import price, not spot JKM). Panel B: battery-electric plus plug-in hybrid share of new car registrations; EV data to %s; US covers all light-duty vehicles; Southeast Asia (5) = Thailand, Indonesia, Malaysia, Vietnam, Singapore (Malaysia and Vietnam report plug-in hybrids within hybrids). Panel C: export values in nominal US dollars from Chinese customs; China ended VAT export rebates on solar products on 1 Apr 2026, pulling shipments into March. Dashed line: 28 Feb 2026.", mfmt(ev_last))),
    source = paste("Sources: U.S. EIA and IMF via FRED; Ember Monthly EV Sales (CC BY 4.0); Ember China Cleantech Exports (Chinese customs).", src_events),
    data = d1a,
    meta = list(
      measures = "Energy price shock (indexed), BEV/PHEV share of new car sales in eight markets, and the value of China's exports of EVs, lithium-ion batteries and solar PV, monthly, 2024-2026.",
      finding = sprintf("Brent averaged $%s/bbl in Dec 2025-Feb 2026 and peaked at a monthly average of $%s; European gas rose from $%s to $%s/MMBtu. EV shares in %s: China %s%% (Feb 2026) -> %s%%, EU %s%% -> %s%%, Japan %s%% -> %s%%, Korea %s%% -> %s%%, India %s%% -> %s%%, US %s%% -> %s%%. China's exports Mar-%s 2026 vs a year earlier: EVs %+.0f%%, Li-ion batteries %+.0f%%, solar %+.0f%%.",
        f2(brent_pre, 0), f2(brent_peak_m, 0), f2(ttf_pre), f2(ttf_peak), mfmt(ev_last), f2(wsh("CHN", "2026-02-01")), f2(wsh("CHN", ev_last)),
        f2(wsh("EU", "2026-02-01")), f2(wsh("EU", ev_last)), f2(wsh("JPN", "2026-02-01")), f2(wsh("JPN", ev_last)), f2(wsh("KOR", "2026-02-01")),
        f2(wsh("KOR", ev_last)), f2(wsh("IND", "2026-02-01")), f2(wsh("IND", ev_last)), f2(wsh("USA", "2026-02-01")), f2(wsh("USA", ev_last)),
        format(cx_last, "%b"), cx_g[["ev_cars"]], cx_g[["li_batteries"]], cx_g[["solar"]]),
      coverage = sprintf("Prices to %s; EV sales to %s (8 markets shown, 59 in dataset); China exports to %s.", mfmt(p_last), mfmt(ev_last), mfmt(cx_last)),
      vintage = sprintf("FRED, Ember EV (methodology Oct 2026) and Ember exports (updated 20 Nov 2026) retrieved %s.", Sys.Date()),
      caveats = c("February is the onset month in every comparison; January-February shares are depressed by Lunar New Year in China and by China's 2026 purchase-tax change (effective 5% rate from 1 Jan 2026).",
                  "US share is falling for a policy reason unrelated to Hormuz: federal EV credits ended for vehicles acquired after 30 Sep 2025.",
                  "China's EV share rose mainly because combustion-car sales fell faster than EV sales (EV sales were below 2025 levels in most months after March).",
                  "Export values are shipments by value, not deployment; solar values fall with module prices and were pulled into March by the 1 Apr 2026 rebate removal.",
                  "Japan LNG is a contract import price that lags spot LNG; spot JKM/TTF daily data are not free."),
      publication = TRUE, recommended = FALSE, variant_of = NULL,
      why_it_matters = "Shows the price shock and the electrification indicators on one time axis, so readers can see what moved and what was already moving.",
      event_link = "The 28 Feb 2026 war and Hormuz closure is the onset; ceasefire (8 Apr) and truce collapse (8 Jul) explain the double-peaked price path.",
      question_2027 = "Will EV shares in import-dependent Asian markets hold their 2026 gains if oil falls back below $80?",
      data_quality = "High for prices and EV registrations (official/industry sources compiled by Ember); medium for panel C (export value proxy).",
      originality = "Medium-high: combines a shock timeline with BEV/PHEV split by market and Chinese supply response.",
      suitability = "Medium-high: tall three-panel card; legible at 800 px but dense for mobile.",
      headline = "Fuel prices spiked after Hormuz; EV shares kept climbing in most markets and China's EV and battery exports hit records",
      subhead = "Energy prices, plug-in shares of new car sales and China's clean-tech exports, Jan 2024 to latest month"))
}

# ---- 1A analytical: prices in physical units + 16 markets ------------------------------------------------------------
markets_1a_an <- c("World", "WXC", "CHN", "EU", "USA", "JPN", "KOR", "IND", "SEA5", "AUS", "GBR", "BRA", "TUR", "VNM", "THA", "IDN")
if (want("01A_hormuz_electrification_response_analytical")) {
  pl <- prices[prices$date >= as.Date("2022-01-01"), ]
  lv <- unique(paste0(pl$label, " (", pl$unit, ")"))
  pl$s <- factor(paste0(pl$label, " (", pl$unit, ")"), levels = lv)
  ev_all <- events[events$type == "crisis", ]
  p_units <- function() ggplot2::ggplot(pl, ggplot2::aes(date, value)) + hz_vlines(ev_all) +
    ggplot2::geom_vline(xintercept = as.Date("2022-02-24"), colour = YIR_INK[["muted"]], linewidth = 0.3, linetype = "22") +
    ggplot2::geom_line(colour = YIR_COL[["oil"]], linewidth = 0.55) + ggplot2::facet_wrap(~s, scales = "free_y", ncol = 2) +
    hz_date_axis(c(as.Date("2022-01-01"), p_last), breaks = "1 year", fmt = "%Y") + yir_theme(family = FAM, base = 8.5) +
    ggplot2::labs(x = NULL, y = NULL)
  dd <- ev[ev$iso %in% markets_1a_an & ev$date >= as.Date("2022-01-01"), c("iso", "area", "date", "bev", "phev", "ev", "all", "share_ev", "share_bev", "share_ev_yoy_pp", "ev_yoy_pct", "all_yoy_pct")]
  chn_post <- ev$ev_yoy_pct[ev$iso == "CHN" & ev$date >= as.Date("2026-03-01")]
  yir_render("01A_hormuz_electrification_response_analytical", FAMILY,
    build = function() yir_panels(list(
      list(plot = p_units(), h = 2.6, title = "A. Prices in their own units, monthly average (grey dashed: 24 Feb 2022; red: 2026 events)"),
      list(plot = hz_panel_ev_share(ev, markets_1a_an, crisis_ev[1, ], FAM, c(as.Date("2022-01-01"), ev_last), xbreaks = "2 years"), h = 4.6,
           title = "B. Battery-electric and plug-in hybrid share of new car sales, monthly (%)"),
      list(plot = hz_panel_ev_vs_ice(ev, c("CHN", "WXC", "EU", "USA"), crisis_ev[1, ], FAM, c(as.Date("2023-01-01"), ev_last)), h = 2.1,
           title = "C. Growth of electric vs other car sales, rolling 3 months vs a year earlier (%)"))),
    body_h = NA,
    title = "Analytical view: the 2026 shock in physical units and EV shares in 16 markets since 2022",
    subtitle = sprintf("Monthly, January 2022 to %s", mfmt(p_last)),
    notes = "Note: free y-axes in panels A and B. Mexico excluded (its official series omits BYD and Tesla). World is Ember's estimate scaled to IEA annual totals. Panel C uses 3-month sums to smooth Lunar New Year and one-off months.",
    source = "Sources: U.S. EIA and IMF via FRED; Ember Monthly EV Sales (CC BY 4.0).", data = dd,
    meta = list(measures = "Same indicators as 1A in physical units for 2022-2026, 16 EV markets, plus EV vs non-EV sales growth.",
                finding = sprintf("China's EV share rose from %s%% in Feb 2026 to %s%% in %s while its EV sales fell year on year in %d of the %d months after February: combustion sales fell faster. World excl. China EV share: %s%% -> %s%%.",
                                  f2(wsh("CHN", "2026-02-01")), f2(wsh("CHN", ev_last)), mfmt(ev_last), sum(chn_post < 0, na.rm = TRUE), sum(!is.na(chn_post)),
                                  f2(wsh("WXC", "2026-02-01")), f2(wsh("WXC", ev_last))),
                coverage = "2022-01 to latest month", vintage = paste("Retrieved", Sys.Date()), caveats = c("Free y scales: compare shapes, not levels, across facets."),
                publication = FALSE, recommended = FALSE, variant_of = "01A_hormuz_electrification_response",
                data_quality = "High", originality = "Medium", suitability = "Low for publication (dense); for analysts"))
}

# ---- 1A EV-focused alternative ---------------------------------------------------------------------------------------
if (want("01A_hormuz_electrification_response_ev")) {
  yir_render("01A_hormuz_electrification_response_ev", FAMILY,
    build = function() yir_panels(list(
      list(plot = hz_panel_prices(pidx[pidx$series %in% c("DCOILBRENTEU", "GASREGW"), ], crisis_ev, FAM, xlim), h = 1.8,
           title = "A. Oil and gasoline prices, monthly average (index, Dec 2025-Feb 2026 = 100)"),
      list(plot = hz_panel_ev_share(ev, markets_1a, crisis_ev[1, ], FAM, c(xlim[1], ev_last)), h = 2.75,
           title = "B. Electric share of new car sales, monthly (%)"),
      list(plot = hz_panel_ev_vs_ice(ev, c("CHN", "WXC"), crisis_ev[1, ], FAM, c(xlim[1], ev_last)), h = 1.9,
           title = "C. Car sales growth, rolling 3 months vs a year earlier (%)"))),
    body_h = NA,
    title = "Outside China, EV sales grew faster after Hormuz; in China, combustion sales collapsed",
    subtitle = sprintf("Oil prices, plug-in share of new car sales and growth of electric vs other car sales, Jan 2024 to %s", mfmt(ev_last)),
    notes = "Note: EV = battery electric + plug-in hybrid. Panel C compares 3-month sums with the same months a year earlier. China's NEV purchase-tax exemption was halved from 1 Jan 2026 and US federal EV credits ended for vehicles acquired after 30 Sep 2025. Dashed line: 28 Feb 2026.",
    source = paste("Sources: U.S. EIA via FRED; Ember Monthly EV Sales (CC BY 4.0).", src_events),
    data = ev[ev$iso %in% c(markets_1a, "WXC") & ev$date >= xlim[1], c("iso", "date", "ev", "all", "share_ev", "share_bev", "ev_yoy_pct", "all_yoy_pct")],
    meta = list(measures = "EV-only version of 1A: price shock, EV shares and EV vs non-EV sales growth.",
                finding = sprintf("EV sales Mar-Aug 2026 vs a year earlier: World excl. China %+.0f%% (Sep 2025-Feb 2026: %+.0f%%); China %+.0f%% (before: %+.0f%%).",
                                  gv(cmp, "WXC", "post_sales_yoy_pct"), gv(cmp, "WXC", "pre_sales_yoy_pct"), gv(cmp, "CHN", "post_sales_yoy_pct"), gv(cmp, "CHN", "pre_sales_yoy_pct")),
                coverage = "Jan 2024 to latest month", vintage = paste("Retrieved", Sys.Date()),
                caveats = c("Fallback design in case panel C of 1A (export proxy) is judged too indirect."),
                publication = TRUE, recommended = FALSE, variant_of = "01A_hormuz_electrification_response",
                data_quality = "High", originality = "Medium-high (separates EV growth from combustion collapse)", suitability = "High"))
}

# ---- 1B: before/after dumbbell ----------------------------------------------------------------------------------------
rows_1b <- c("World", "WXC", "CHN", "EU", "USA", "JPN", "KOR", "IND", "GBR", "AUS", "BRA", "VNM", "THA", "IDN", "TUR", "MYS")
mk1b <- function(id, w, pre_lab, post_lab, pub, rec = FALSE, variant_of = NULL) {
  d <- cmp[cmp$window == w & cmp$iso %in% rows_1b, ]
  top <- d[!d$iso %in% c("World", "WXC"), ]; top <- top[order(-top$acceleration_pp), ]
  bot <- top[order(top$acceleration_pp), ]
  yir_render(id, FAMILY,
    build = function() hz_chart_1b(d, FAM, flags = c("USA", "CHN"), pre_lab = pre_lab, post_lab = post_lab),
    body_h = 4.6,
    title = if (w == "m6") "EV adoption sped up in Australia, Vietnam, Brazil and Korea after Hormuz, but barely moved globally" else
      sprintf("EV acceleration after Hormuz, %s comparison windows", c(m3 = "three-month", m8 = "eight-month")[[w]]),
    subtitle = sprintf("Change in EV share of new car sales vs the same months a year earlier (pp): %s (circle) and %s (arrow head)", pre_lab, post_lab),
    notes = c("Note: comparing each window with the same months a year earlier removes seasonality; both windows contain whole Lunar New Year periods. The right-hand number is after minus before (pp). World excl. China derived from Ember's World estimate. Malaysia and Vietnam count plug-in hybrids within hybrids.",
              "* Policy confounders: US federal EV credits ended for vehicles acquired after 30 Sep 2025; China's NEV purchase-tax exemption was halved from 1 Jan 2026 (pull-forward into late 2025)."),
    source = "Source: NEIS analysis of Ember Monthly EV Sales (CC BY 4.0).",
    data = d,
    meta = list(measures = "Year-on-year change in EV share of new car sales before vs after 28 Feb 2026, and the difference (acceleration).",
                finding = sprintf("World: %+.1f pp YoY before vs %+.1f pp after (acceleration %+.1f pp); World excl. China %+.1f pp. Largest accelerations: %s. Reversals: %s.",
                                  d$pre_yoy_pp[d$iso == "World"], d$post_yoy_pp[d$iso == "World"], d$acceleration_pp[d$iso == "World"], d$acceleration_pp[d$iso == "WXC"],
                                  paste(sprintf("%s %+.1f", hz_name(top$iso[1:4]), top$acceleration_pp[1:4]), collapse = ", "),
                                  paste(sprintf("%s %+.1f", hz_name(bot$iso[1:4]), bot$acceleration_pp[1:4]), collapse = ", ")),
                coverage = sprintf("16 markets/aggregates; %s vs %s", pre_lab, post_lab), vintage = paste("Ember EV sales retrieved", Sys.Date()),
                caveats = c("A positive value is consistent with, not proof of, a Hormuz effect: model launches, subsidies and price cuts (e.g. Chinese brands expanding in Australia and Brazil) coincide.",
                            "Türkiye, Thailand and Indonesia had large EV-share gains in late 2025 that the post window is compared against; domestic incentive changes there were not reviewed.",
                            "China's share rose while its EV sales fell (combustion sales fell faster)."),
                publication = pub, recommended = rec, variant_of = variant_of,
                why_it_matters = "Tests the core hypothesis country by country with a seasonality-robust measure.",
                event_link = "Before/after split at the 28 Feb 2026 onset.",
                question_2027 = "Do the markets that accelerated (Australia, Korea, Vietnam, Japan) keep gaining share once oil prices normalise?",
                data_quality = "High (registrations); definitions differ by country but each country is compared with itself.",
                originality = "High: difference-in-differences over time with YoY windows, not a raw before/after.",
                suitability = "High: one row per market, direct labels.",
                headline = "EV adoption sped up in some oil importers after Hormuz, but barely moved globally",
                subhead = "Change in EV share of new car sales vs a year earlier, six months before and after 28 Feb 2026"))
}
if (want("01B_hormuz_country_acceleration")) mk1b("01B_hormuz_country_acceleration", "m6", "Sep 2025-Feb 2026", "Mar-Aug 2026", TRUE, rec = TRUE)
if (want("01B_hormuz_country_acceleration_3m")) mk1b("01B_hormuz_country_acceleration_3m", "m3", "Dec 2025-Feb 2026", "Mar-May 2026", FALSE, variant_of = "01B_hormuz_country_acceleration")
if (want("01B_hormuz_country_acceleration_8m")) mk1b("01B_hormuz_country_acceleration_8m", "m8", "Jul 2025-Feb 2026", "Mar-Oct 2026", FALSE, variant_of = "01B_hormuz_country_acceleration")

if (want("01B_hormuz_country_acceleration_analytical")) {
  isos <- unique(cmp$iso)
  key <- cmp$acceleration_pp[cmp$window == "m6"][match(isos, cmp$iso[cmp$window == "m6"])]
  long <- rbind(
    data.frame(iso = cmp$iso, spec = c(m3 = "3-month windows", m6 = "6-month windows", m8 = "8-month windows")[cmp$window], value = cmp$acceleration_pp),
    data.frame(iso = tr$iso, spec = "Deviation from\nseasonal trend, Mar-Aug", value = tr$deviation_pp_m6))
  long$spec <- factor(long$spec, levels = c("3-month windows", "6-month windows", "8-month windows", "Deviation from\nseasonal trend, Mar-Aug"))
  long$order_key <- key[match(long$iso, isos)]
  long <- long[!is.na(long$value) & !is.na(long$order_key), ]
  yir_render("01B_hormuz_country_acceleration_analytical", FAMILY,
    build = function() hz_chart_1b_analytical(long, FAM), body_h = 6.2,
    title = "The sign of the EV response is stable across windows for most markets; a linear trend flatters Europe",
    subtitle = "Acceleration in EV share of new car sales after 28 Feb 2026 under four specifications (pp)",
    notes = "Note: columns 1-3: change in EV share vs a year earlier after the onset minus the same before it, for 3, 6 and 8-month windows. Column 4: mean gap between the observed share and a linear trend with calendar-month effects fitted Jan 2023-Feb 2026. The linear trend understates growth where adoption was already curving upward (EU, UK), so it overstates their response. EU members are covered by the EU aggregate; Mexico and Ukraine (wartime market) excluded.",
    source = "Source: NEIS analysis of Ember Monthly EV Sales (CC BY 4.0).", data = long,
    meta = list(measures = "Robustness of the acceleration measure across windows and methods.",
                finding = sprintf("Signs agree across all five specifications (3/6/8-month windows, trend Mar-Aug and Mar-Oct) for %d of %d large markets (sensitivity_ranking.csv). EU: %+.1f pp (6-month YoY) vs %+.1f pp (trend).",
                                  sum(rob$sign_agree, na.rm = TRUE), sum(!is.na(rob$sign_agree)), gv(cmp, "EU", "acceleration_pp"), tr$deviation_pp_m6[tr$iso == "EU"]),
                coverage = "All non-EU countries with monthly data to Aug 2026 + EU + aggregates", vintage = paste("Retrieved", Sys.Date()),
                caveats = c("Trend fits use 38 months; Korea's and Thailand's series have subsidy-driven spikes that add noise."),
                publication = FALSE, recommended = FALSE, variant_of = "01B_hormuz_country_acceleration",
                data_quality = "High", originality = "High", suitability = "Analytical"))
}

# ---- 1C: exposure vs response -----------------------------------------------------------------------------------------
mk1c <- function(id, x, xlab, title, pub, variant_of = NULL, rec = FALSE) {
  cr <- cors[cors$x == c(oil_net_import = "Net oil import dependence", hormuz_exposure = "Hormuz-route exposure")[[x]] & cors$y == "Acceleration, 6-month windows (pp)", ]
  d <- sc[!is.na(sc[[x]]), ]
  yir_render(id, FAMILY,
    build = function() hz_chart_1c(d, x = x, family = FAM, xlab = xlab, ylab = "EV share acceleration after Hormuz (pp)"),
    body_h = 4.4, title = title,
    subtitle = sprintf("%s (2024) vs acceleration in EV share of new car sales (Mar-Aug 2026 vs Sep 2025-Feb 2026, each vs a year earlier). Bubble = 2025 car sales. Rank correlation %.2f (n = %d)",
                       sub(" \\(.*", "", xlab), cr$spearman, cr$n),
    notes = c(if (x == "oil_net_import") "Note: net oil import dependence = (consumption - production) / consumption in energy terms, floored at 0 for exporters (EI Statistical Review via OWID). Acceleration as in Chart 1B. EU shown as one aggregate (members not plotted). Mexico (official series omits BYD and Tesla) and Ukraine (wartime market) excluded."
              else "Note: Hormuz-route exposure = share of oil and gas consumption met by net imports, times the share of crude, oil-product and LNG imports (by value, UN Comtrade 2024) declared as from Saudi Arabia, Iraq, Kuwait, Qatar, UAE, Iran and Bahrain. Misses indirect exposure via products refined in Asia from Gulf crude (e.g. Australia) and relabelled Iranian crude (China).",
              "Correlation is not causation: model launches, subsidies, income and Chinese brand entry differ across markets."),
    source = "Sources: NEIS analysis of Ember Monthly EV Sales; Energy Institute Statistical Review via Our World in Data; UN Comtrade.",
    data = d[, c("iso", "area", "region", "oil_net_import", "og_net_import", "hormuz_exposure", "hormuz_exposure_ex_are", "pre_yoy_pp", "post_yoy_pp", "acceleration_pp", "trend_dev_pp", "car_sales_2025")],
    meta = list(measures = "Whether more energy-import-exposed economies saw a stronger EV response.",
                finding = sprintf("No meaningful relationship: Spearman %.2f, Pearson %.2f (n = %d). Across 4 exposure definitions x 5 response measures, unweighted Spearman correlations range %.2f to %.2f (sensitivity_correlations.csv). Brazil and Colombia (net oil exporters) accelerated as much as Japan and Korea.",
                                  cr$spearman, cr$pearson, cr$n, min(cors$spearman), max(cors$spearman)),
                coverage = sprintf("%d economies", nrow(d)), vintage = paste("Retrieved", Sys.Date()),
                caveats = c("Small n; one cross-section; acceleration measured over six months only.", "Exposure is pre-crisis structural exposure, not realised retail price pass-through (fuel subsidies and price caps in several Asian markets blunted retail changes)."),
                publication = pub, recommended = rec, variant_of = variant_of,
                why_it_matters = "The article hypothesis predicts a positive slope; the data do not show one.",
                event_link = "Exposure to Gulf oil and gas is the transmission channel of the Hormuz shock.",
                question_2027 = "Does retail fuel price pass-through (not import exposure) explain which markets switched?",
                data_quality = "Medium: exposure measures are approximations; EV data high.", originality = "High",
                suitability = "Medium: a null result, best as supporting chart.",
                headline = title, subhead = "Pre-crisis import exposure vs post-crisis EV acceleration"))
}
if (want("01C_hormuz_exposure_response")) mk1c("01C_hormuz_exposure_response", "oil_net_import", "Net oil import dependence (% of oil consumption)",
  "More oil-import-dependent economies did not electrify faster after Hormuz", TRUE)
if (want("01C_hormuz_exposure_response_hormuz_route")) mk1c("01C_hormuz_exposure_response_hormuz_route", "hormuz_exposure", "Hormuz-route exposure (% of oil and gas consumption)",
  "Direct exposure to Gulf supply does not predict the EV response either", FALSE, variant_of = "01C_hormuz_exposure_response")

# ---- 1C variant: did Chinese suppliers capture the demand? -------------------------------------------------------------
if (want("01C_hormuz_china_ev_exports_vs_sales")) {
  cc <- rd("cn_exports_monthly_country.csv")
  eu_names <- unique(ev$area[ev$eu_member])
  cc$area[cc$area %in% eu_names] <- "EU"
  cc <- stats::aggregate(usd ~ area + date + group, cc, sum)
  end <- min(cx_last, ev_last)
  ws <- function(df, v, a, b) { k <- df$date >= as.Date(a) & df$date <= as.Date(b); stats::aggregate(df[[v]][k], list(area = df$area[k]), sum) }
  ce_post <- ws(cc[cc$group == "ev_cars", ], "usd", "2026-03-01", end); ce_ly <- ws(cc[cc$group == "ev_cars", ], "usd", "2025-03-01", hz_add_months(end, -12))
  evn <- ev[!ev$eu_member & !ev$iso %in% c("World", "WXC", "SEA5", "EU4", "MEX", "CHN"), ]
  e_post <- ws(evn, "ev", "2026-03-01", end); e_ly <- ws(evn, "ev", "2025-03-01", hz_add_months(end, -12))
  z <- Reduce(function(a, b) merge(a, b, by = "area"), list(setNames(ce_post, c("area", "cn_post")), setNames(ce_ly, c("area", "cn_ly")),
                                                         setNames(e_post, c("area", "ev_post")), setNames(e_ly, c("area", "ev_ly"))))
  z$cn_growth <- 100 * (z$cn_post / z$cn_ly - 1); z$ev_growth <- 100 * (z$ev_post / z$ev_ly - 1)
  z$iso <- evn$iso[match(z$area, evn$area)]; z$region <- evn$region[match(z$area, evn$area)]; z$region[z$iso == "EU"] <- "Europe"
  ex <- rd("exposure.csv"); z$car_sales_2025 <- ex$car_sales_2025[match(z$iso, ex$iso)]
  z <- z[z$cn_ly >= 50e6 & z$ev_ly >= 2000 & !is.na(z$car_sales_2025), ]   # drop tiny bases (growth rates meaningless)
  rho <- stats::cor(z$cn_growth, z$ev_growth, method = "spearman")
  z$cn_growth_c <- pmin(z$cn_growth, 400); z$ev_growth_c <- pmin(z$ev_growth, 400)
  utils::write.csv(z, yir_processed(FAMILY, "china_ev_exports_vs_sales.csv"), row.names = FALSE)
  yir_render("01C_hormuz_china_ev_exports_vs_sales", FAMILY,
    build = function() {
      zz <- z; zz$xx <- zz$ev_growth_c / 100
      hz_chart_1c(zz, x = "xx", y = "cn_growth_c", family = FAM, xlab = "Growth of EV sales in the market (units)",
                  ylab = "Growth of China's EV exports to it (USD, %)") +
        ggplot2::geom_abline(slope = 1, intercept = 0, colour = YIR_INK[["muted"]], linewidth = 0.3, linetype = "22")
    },
    body_h = 4.3,
    title = if (rho > 0.3) "Where EV sales grew fastest after Hormuz, Chinese EV exports grew fastest too" else "Chinese EV exports did not track where EV demand grew after Hormuz",
    subtitle = sprintf("Mar-%s 2026 vs the same months of 2025: growth in EV sales (units) vs growth in China's electric-car exports to that market (USD). Rank correlation %.2f (n = %d)",
                       format(end, "%b"), rho, nrow(z)),
    notes = "Note: exports are Chinese customs values (BEV and PHEV cars), not units; growth capped at 400% for display. Markets with tiny 2025 bases (< $50m exports or < 2,000 EV sales) dropped. Dotted line: equal growth. EU members summed to the EU. Exports include vehicles shipped to dealer stocks, so they lead sales.",
    source = "Sources: NEIS analysis of Ember China Cleantech Exports (Chinese customs) and Ember Monthly EV Sales.",
    data = z,
    meta = list(measures = "Whether markets whose EV demand grew fastest after the shock were supplied from China.",
                finding = sprintf("Spearman correlation %.2f across %d markets between EV-sales growth and growth in Chinese EV-car exports. China's EV car exports to all destinations rose %+.0f%% in Mar-%s 2026 YoY.",
                                  rho, nrow(z), cx_g[["ev_cars"]], format(cx_last, "%b")),
                coverage = "Markets in both Ember datasets", vintage = paste("Retrieved", Sys.Date()),
                caveats = c("Value vs units; export timing leads registrations; no brand-level data, so Chinese-brand share of sales is not observed directly."),
                publication = TRUE, recommended = FALSE, variant_of = "01C_hormuz_exposure_response",
                why_it_matters = "Addresses whether new EV demand disproportionately benefited Chinese manufacturers.",
                data_quality = "Medium (value proxy)", originality = "High", suitability = "Medium"))
}

# ---- 1D: 2022 vs 2026 -------------------------------------------------------------------------------------------------
forcats_rev <- function(f) factor(f, levels = rev(levels(f)))
if (want("01D_hormuz_crisis_comparison")) {
  isos_d <- c("WXC", "CHN", "EU4", "USA")
  pkv <- function(s, c) pk$peak_index[pk$series == s & pk$crisis == c]
  s <- function(i, c, v) sm[[v]][sm$iso == i & sm$crisis == c]
  yir_render("01D_hormuz_crisis_comparison", FAMILY,
    build = function() yir_panels(list(
      list(plot = hz_chart_1d_prices(alp, FAM), h = 2.0, title = "A. Price shock, monthly average indexed to the 3 months before onset"),
      list(plot = hz_chart_1d_ev(ale, isos_d, FAM), h = 2.0, title = "B. EV share of new car sales vs the same month a year earlier (pp)"))),
    body_h = NA,
    title = "The 2026 oil shock was bigger than 2022's, and EV-share gains sped up after it rather than slowing",
    subtitle = "2022 energy crisis vs 2026 Hormuz crisis, aligned on the onset month (February); 6 months before to 9 months after",
    notes = sprintf("Note: month 0 = February 2022 (invasion 24 Feb) and February 2026 (war 28 Feb). Gas prices had already risen through late 2021, so the 2022 base is elevated. 2026 prices run to month %d and EV data to month %d. EU big four = Germany, France, Italy, Spain (the EU aggregate starts in 2023). 2022 EV sales were also constrained by chip and supply shortages.",
                    max(alp$rel_month[alp$crisis == 2026 & !is.na(alp$index)]), max(ale$rel_month[ale$crisis == 2026 & ale$iso %in% isos_d & !is.na(ale$share_ev_yoy_pp)])),
    source = "Sources: NEIS analysis of EIA and IMF prices via FRED and Ember Monthly EV Sales.",
    data = rbind(data.frame(kind = "price_index", key = alp$series, crisis = alp$crisis, rel_month = alp$rel_month, value = alp$index),
                 data.frame(kind = "ev_share_yoy_pp", key = ale$iso, crisis = ale$crisis, rel_month = ale$rel_month, value = ale$share_ev_yoy_pp)),
    meta = list(measures = "Price shock size and EV-share response relative to onset, 2022 vs 2026.",
                finding = sprintf("Brent peak index %s (2026) vs %s (2022); European gas %s vs %s. Mean YoY EV-share gain, months -6..-1 -> 1..8: World excl. China 2022 %+.1f -> %+.1f pp, 2026 %+.1f -> %+.1f pp; EU big four 2022 %+.1f -> %+.1f, 2026 %+.1f -> %+.1f; China 2022 %+.1f -> %+.1f, 2026 %+.1f -> %+.1f.",
                                  f2(pkv("DCOILBRENTEU", 2026), 0), f2(pkv("DCOILBRENTEU", 2022), 0), f2(pkv("PNGASEUUSDM", 2026), 0), f2(pkv("PNGASEUUSDM", 2022), 0),
                                  s("WXC", 2022, "pre_yoy_pp"), s("WXC", 2022, "post_yoy_pp"), s("WXC", 2026, "pre_yoy_pp"), s("WXC", 2026, "post_yoy_pp"),
                                  s("EU4", 2022, "pre_yoy_pp"), s("EU4", 2022, "post_yoy_pp"), s("EU4", 2026, "pre_yoy_pp"), s("EU4", 2026, "post_yoy_pp"),
                                  s("CHN", 2022, "pre_yoy_pp"), s("CHN", 2022, "post_yoy_pp"), s("CHN", 2026, "pre_yoy_pp"), s("CHN", 2026, "post_yoy_pp")),
                coverage = "2021-08 to 2022-11 and 2025-08 to latest", vintage = paste("Retrieved", Sys.Date()),
                caveats = c("Two episodes only; 2022 coincided with chip shortages and followed 2021's subsidy-driven EV boom in Europe; the EV share base differs (World excl. China ~7% vs ~13%).",
                            "2022 was primarily a gas/electricity shock in Europe, which raised EV running costs too; 2026 is primarily an oil shock, which widens EVs' running-cost advantage."),
                publication = TRUE, recommended = FALSE, variant_of = NULL,
                why_it_matters = "Tests the 'different response in the age of electricity' hypothesis against the last comparable shock.",
                event_link = "Aligns 28 Feb 2026 with 24 Feb 2022.", question_2027 = "Does the 2026 gain persist, unlike 2022 when EV-share growth slowed in Europe after the shock?",
                data_quality = "High", originality = "High", suitability = "Medium-high"))
}
if (want("01D_hormuz_crisis_comparison_analytical")) {
  ids <- c("World", "WXC", "CHN", "EU4", "GBR", "USA", "JPN", "KOR", "IND")
  d <- sm[sm$iso %in% ids, ]
  d$name <- factor(hz_name(d$iso), levels = hz_name(ids)); d$crisis <- as.character(d$crisis)
  yir_render("01D_hormuz_crisis_comparison_analytical", FAMILY,
    build = function() ggplot2::ggplot(d, ggplot2::aes(acceleration_pp, forcats_rev(name), colour = crisis)) +
      ggplot2::geom_vline(xintercept = 0, colour = YIR_INK[["hairline"]]) +
      ggplot2::geom_point(size = 2.6) +
      ggplot2::scale_colour_manual(values = c(`2022` = YIR_INK[["placeholder"]], `2026` = YIR_COL[["accent"]]),
                                   labels = c(`2022` = "2022 crisis", `2026` = "2026 crisis")) +
      ggplot2::scale_x_continuous("Mean YoY change in EV share, months 1-8 minus months -6..-1 (pp)") +
      yir_theme(family = FAM, grid = "x") + ggplot2::labs(y = NULL),
    body_h = 3.2,
    title = "In most markets EV-share growth slowed after the 2022 shock but sped up after 2026's",
    subtitle = "Acceleration in EV share of new car sales after the onset month, 2022 vs 2026 (pp)",
    notes = "Note: same alignment as Chart 1D. EU big four = Germany, France, Italy, Spain.",
    source = "Source: NEIS analysis of Ember Monthly EV Sales.", data = d,
    meta = list(measures = "Summary of 1D for nine markets.",
                finding = paste(sprintf("%s: 2022 %+.1f, 2026 %+.1f", hz_name(ids), sapply(ids, function(i) d$acceleration_pp[d$iso == i & d$crisis == "2022"]),
                                        sapply(ids, function(i) d$acceleration_pp[d$iso == i & d$crisis == "2026"])), collapse = "; "),
                coverage = "Nine markets", vintage = paste("Retrieved", Sys.Date()), caveats = c("Different pre-existing trends; see 1D."),
                publication = FALSE, recommended = FALSE, variant_of = "01D_hormuz_crisis_comparison",
                data_quality = "High", originality = "High", suitability = "Analytical"))
}

# ---- 1A supplementary: China exports by destination region -----------------------------------------------------------
if (want("01A_hormuz_china_exports_by_region_analytical")) {
  end <- cx_last
  ws <- function(a, b) stats::aggregate(usd ~ group + region, cx[cx$date >= as.Date(a) & cx$date <= as.Date(b), ], sum)
  m <- Reduce(function(a, b) merge(a, b, by = c("group", "region")),
              list(setNames(ws("2026-03-01", end), c("group", "region", "post")), setNames(ws("2025-03-01", hz_add_months(end, -12)), c("group", "region", "post_ly")),
                   setNames(ws("2025-09-01", "2026-02-01"), c("group", "region", "pre")), setNames(ws("2024-09-01", "2025-02-01"), c("group", "region", "pre_ly"))))
  m$post_yoy <- 100 * (m$post / m$post_ly - 1); m$pre_yoy <- 100 * (m$pre / m$pre_ly - 1)
  m <- m[m$region != "Other", ]
  m$g <- factor(c(ev_cars = "Electric cars", li_batteries = "Li-ion batteries", solar = "Solar PV", heat_pumps = "Heat pumps")[m$group],
                levels = c("Electric cars", "Li-ion batteries", "Solar PV", "Heat pumps"))
  m$region <- sub("Latin America and Caribbean", "Latin America", m$region)
  utils::write.csv(m, yir_processed(FAMILY, "cn_exports_region_windows.csv"), row.names = FALSE)
  yir_render("01A_hormuz_china_exports_by_region_analytical", FAMILY,
    build = function() ggplot2::ggplot(m, ggplot2::aes(y = region)) +
      ggplot2::geom_vline(xintercept = 0, colour = YIR_INK[["hairline"]]) +
      ggplot2::geom_segment(ggplot2::aes(x = pre_yoy, xend = post_yoy, yend = region), colour = YIR_INK[["muted"]], linewidth = 0.5,
                            arrow = ggplot2::arrow(length = ggplot2::unit(0.05, "in"), type = "closed")) +
      ggplot2::geom_point(ggplot2::aes(x = pre_yoy), shape = 21, fill = YIR_INK[["surface"]], colour = YIR_INK[["muted"]], size = 1.6) +
      ggplot2::geom_point(ggplot2::aes(x = post_yoy), colour = YIR_COL[["accent"]], size = 1.9) +
      ggplot2::facet_wrap(~g, nrow = 1, scales = "free_x") +
      ggplot2::scale_x_continuous("Export value growth vs same months a year earlier (%)") +
      yir_theme(family = FAM, grid = "x", base = 8.5) + ggplot2::labs(y = NULL),
    body_h = 3.0,
    title = "China's clean-tech export growth after Hormuz, by destination region",
    subtitle = sprintf("Growth in China's export value: Sep 2025-Feb 2026 (circle) vs Mar-%s 2026 (dot), each vs the same months a year earlier", format(end, "%b")),
    notes = "Note: nominal USD export values from Chinese customs (shipments, not installations). Solar includes cells, modules and wafers; the 1 Apr 2026 end of the PV export VAT rebate pulled shipments into March. North American values are small for EVs and batteries because of US tariffs.",
    source = "Source: NEIS analysis of Ember China Cleantech Exports (Chinese customs).", data = m,
    meta = list(measures = "Destination pattern of China's clean-tech export growth before vs after the shock.",
                finding = paste(sprintf("%s to %s: %+.0f%% -> %+.0f%%", m$g, m$region, m$pre_yoy, m$post_yoy)[m$group %in% c("ev_cars", "solar")], collapse = "; "),
                coverage = "Regions as defined by Ember", vintage = paste("Retrieved", Sys.Date()),
                caveats = c("Value not volume; solar module prices changed over the period."),
                publication = FALSE, recommended = FALSE, variant_of = "01A_hormuz_electrification_response",
                data_quality = "Medium", originality = "Medium", suitability = "Analytical"))
}
