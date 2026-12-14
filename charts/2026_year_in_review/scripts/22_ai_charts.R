# Chart family 2 (The financial and physical economies of AI): draw charts 2A-2D from data/processed/02_ai.
#
#   Rscript charts/2026_year_in_review/scripts/22_ai_charts.R [2A,2B,2C,2D]    (default: all)
source(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])), "lib_render.R"))
source(yir_path("R", "ai_data.R")); source(yir_path("R", "ai_charts.R"))
FAMILY <- "02_ai"
args <- commandArgs(trailingOnly = TRUE)
todo <- if (length(args)) strsplit(args[1], ",")[[1]] else c("2A", "2B", "2C", "2D")
rd <- function(f, ...) utils::read.csv(yir_processed(FAMILY, f), stringsAsFactors = FALSE, check.names = FALSE, na.strings = c("", "NA"), ...)
raw <- rd("quarterly_series_raw.csv")
f0 <- function(x) formatC(x, format = "f", digits = 0, big.mark = ",")
f1 <- function(x) formatC(x, format = "f", digits = 1, big.mark = ",")
EVENTS <- data.frame(date = as.Date(c("2022-11-30", "2026-01-21")),
                     label = c("ChatGPT\nlaunch", "Huang: AI is a\n'five-layer cake'"), hjust = c(0, 1))
VINTAGE <- paste0("Retrieved ", format(Sys.Date(), "%d %b %Y"), "; equities to ", max(as.Date(rd("equity_daily.csv")$date)),
                  "; SEC 10-Q filings to Sep 2026 quarter; Census VIP to Oct 2026 (p); SEMI to 2026Q2; EIA-861M to Sep 2026; EIA-860M Oct 2026.")
SRC_2A <- paste("Sources: Nasdaq Global Indexes (SOX); S&P Dow Jones Indices via FRED; SEC EDGAR 10-Q/10-K (cash capex);",
                "US Census Bureau (construction put in place); SEMI/SEAJ (equipment billings); EIA-861M, EIA-860M.")

d_pub <- ai_build_index(raw, AI_SERIES[AI_SERIES$publication, ])
d_all <- ai_build_index(raw, AI_SERIES)
utils::write.csv(d_all, yir_processed(FAMILY, "index_2022_100.csv"), row.names = FALSE, na = "")
L <- ai_last(d_all); Lv <- stats::setNames(L$index, L$series_id); Lq <- stats::setNames(L$quarter, L$series_id)
caveats_index <- c("Index levels are not comparable as magnitudes: they measure growth of very different things (prices, spending flows, physical stocks).",
                   "Equity indices are price returns (no dividends). Capex is company-wide cash capex (not AI-specific), worldwide.",
                   "2022 was an equity bear market: indexing to 2022 average flatters later equity gains less than a Q1-2022 base does (see sensitivity).",
                   "Construction and capex are nominal USD; electricity and capacity are physical units.")

# ---- 2A -------------------------------------------------------------------------------------------------------------------
if ("2A" %in% todo) {
  fin <- sprintf("Since 2022, US data-centre construction spending rose to %s (2022 = 100; %s), hyperscaler capex to %s and semiconductor stocks to %s, while US electricity sales reached %s and generating capacity %s.",
                 f0(Lv[["vip_data_center"]]), Lq[["vip_data_center"]], f0(Lv[["capex_big4"]]), f0(Lv[["eq_SOX"]]),
                 f0(Lv[["elec_us_sales"]]), f0(Lv[["cap_us_total"]]))
  yir_render("02A_ai_common_index", FAMILY,
    build = function() yir_panels(list(list(plot = ai_category_key(FAM), h = 0.28),
                                       list(plot = ai_chart_2a(d_pub, FAM, events = EVENTS), h = 4.3))),
    title = "AI spending and valuations have grown many times faster than US electricity use",
    subtitle = "Eight indicators of the AI economy, quarterly, index 2022 = 100 (financial: quarterly average price; investment: trailing four quarters or annual rate; electricity: trailing 12 months or quarter-end stock)",
    notes = c("Note: Different units indexed to a common base; levels show relative growth only and do not imply an electricity shortage. Capex = company-wide cash purchases of property and equipment (not AI-only). Equity indices are price returns. Chip-equipment sales to 2026Q2."),
    source = SRC_2A, data = d_pub[, c("series_id", "label", "category", "quarter", "value", "index")],
    meta = list(measures = "Growth since 2022 of financial, investment and electricity indicators linked to AI, on a common 2022 = 100 index.",
                finding = fin, coverage = sprintf("United States (except world chip-equipment sales); 2022Q1-%s", max(d_pub$quarter[!is.na(d_pub$index)])),
                vintage = VINTAGE, caveats = caveats_index, publication = TRUE, recommended = TRUE, variant_of = NULL,
                why_it_matters = "Shows the order-of-magnitude gap between the growth of AI finance and investment and the growth of the electricity system that must serve it.",
                event_link = "Jensen Huang's 'five-layer cake' (Davos, 21 Jan 2026; NVIDIA blog 10 Mar 2026) put energy at the base of the AI stack.",
                question_2027 = "Does US electricity demand growth accelerate into 2027 as the data-centre construction wave of 2025-26 is energised?",
                data_quality = "high: official statistics and SEC filings; SEMI hand-entered from SEAJ tables",
                originality = "medium-high: combines financial, investment and physical series on one base",
                suitability = "high: legible with 8 series, direct labels",
                headline = "AI spending and valuations have grown many times faster than US electricity use",
                subhead = "Index 2022 = 100"))
  # Analytical: all series, three stacked panels on a common log axis
  rng <- range(d_all$index, na.rm = TRUE); ylim <- c(min(70, rng[1] * 0.95), rng[2] * 1.1)
  yir_render("02A_ai_common_index_analytical", FAMILY,
    build = function() yir_panels(lapply(AI_CATS, function(cc) list(plot = ai_chart_category_panel(d_all, cc, FAM, ylim = ylim, log = TRUE, label_size = 6.6, pad = 700),
                                                                         h = 2.35, title = AI_CAT_TITLE[[cc]]))),
    title = "The full set: every AI-economy indicator we tracked, 2022 = 100",
    subtitle = "Quarterly, index 2022 = 100, common logarithmic scale (equal vertical distances = equal growth rates)",
    notes = c("Note: Electricity sales and construction series are trailing-12-month or seasonally adjusted annual rates; capacity is quarter-end net summer MW from the EIA-860M inventory (uprates/derates not tracked). Dispatchable = gas, coal, nuclear, hydro, geothermal, oil/other (not accredited capacity). Data-centre states: VA, TX, GA, OH, AZ, IL, OR, IA, NV, NE."),
    source = paste(SRC_2A, "Nasdaq (CTA AI index); Ember; EIA-930."),
    data = d_all[, c("series_id", "label", "category", "quarter", "value", "index")],
    meta = list(measures = "All tracked AI-economy indicators, 2022 = 100, by category on a common log scale.",
                finding = sprintf("Largest gains: data-centre construction %s, hyperscaler capex %s, chip stocks %s; smallest: US dispatchable capacity %s, US generation %s, peak demand %s.",
                                  f0(Lv[["vip_data_center"]]), f0(Lv[["capex_big4"]]), f0(Lv[["eq_SOX"]]), f0(Lv[["cap_us_firm"]]),
                                  f0(Lv[["ember_usa_gen"]]), f0(Lv[["peak_us48"]])),
                coverage = "United States except world chip-equipment sales; 2022Q1-2026Q3", vintage = VINTAGE, caveats = caveats_index,
                publication = FALSE, recommended = FALSE, variant_of = "02A_ai_common_index",
                data_quality = "high (official / filings)", originality = "medium", suitability = "analytical only (dense)"))
}

# ---- 2B -------------------------------------------------------------------------------------------------------------------
if ("2B" %in% todo) {
  rng <- range(d_pub$index, na.rm = TRUE)
  mk2b <- function(mode) {
    ylim <- switch(mode, shared = c(min(80, rng[1]), rng[2] * 1.04), free = NULL, log = c(min(80, rng[1]), rng[2] * 1.1))
    lapply(AI_CATS, function(cc) list(plot = ai_chart_category_panel(d_pub, cc, FAM, ylim = ylim, log = mode == "log", label_size = 7.2, pad = 640),
                                       h = 1.75, title = paste0(c(Financial = "A. ", Investment = "B. ", Electricity = "C. ")[[cc]], AI_CAT_TITLE[[cc]],
                                                                 if (mode == "free") " (own scale)" else "")))
  }
  specs <- list(
    shared = list(id = "02B_ai_small_multiples", title = "Three economies of AI: markets and investment have outrun electricity",
                  sub = "Index 2022 = 100, quarterly; the same linear scale in every panel"),
    free = list(id = "02B_ai_small_multiples_free", title = "On its own scale, US electricity demand is growing again",
                sub = "Index 2022 = 100, quarterly; each panel has its own linear scale (compare shapes, not heights)"),
    log = list(id = "02B_ai_small_multiples_log", title = "Growth rates compared: electricity grows a few percent a year, AI investment tens of percent",
               sub = "Index 2022 = 100, quarterly; shared logarithmic scale (equal distances = equal growth rates)"))
  for (m in names(specs)) {
    s <- specs[[m]]
    yir_render(s$id, FAMILY, build = function() yir_panels(mk2b(m)), title = s$title, subtitle = s$sub,
      notes = c("Note: Same eight series as Chart 2A. Investment and electricity series are trailing four quarters / 12 months (construction: quarterly average of seasonally adjusted annual rates). Equity indices are price returns."),
      source = SRC_2A, data = d_pub[, c("series_id", "label", "category", "quarter", "value", "index")],
      meta = list(measures = "Chart 2A split into financial, investment and electricity panels.",
                  finding = sprintf("Electricity indicators rose %s-%s%% since 2022 vs %s-%s%% for investment and %s-%s%% for equities (latest quarter).",
                                    f0(min(L$index[L$category == "Electricity" & L$publication]) - 100), f0(max(L$index[L$category == "Electricity" & L$publication]) - 100),
                                    f0(min(L$index[L$category == "Investment" & L$publication]) - 100), f0(max(L$index[L$category == "Investment" & L$publication]) - 100),
                                    f0(min(L$index[L$category == "Financial" & L$publication]) - 100), f0(max(L$index[L$category == "Financial" & L$publication]) - 100)),
                  coverage = "United States except world chip-equipment sales; 2022Q1-2026Q3", vintage = VINTAGE, caveats = caveats_index,
                  publication = m != "free", recommended = FALSE, variant_of = if (m == "shared") "02A_ai_common_index" else "02B_ai_small_multiples",
                  data_quality = "high", originality = "medium", suitability = if (m == "free") "medium: independent axes risk misreading" else "high"))
  }
}

# ---- 2C -------------------------------------------------------------------------------------------------------------------
if ("2C" %in% todo) {
  d2c <- ai_build_2c(raw)
  utils::write.csv(d2c, yir_processed(FAMILY, "index_2c_countries.csv"), row.names = FALSE, na = "")
  l2 <- d2c[!is.na(d2c$index), ]; l2 <- l2[order(l2$iso, l2$indicator, l2$quarter), ]; l2 <- l2[!duplicated(l2[, c("iso", "indicator")], fromLast = TRUE), ]
  g <- function(iso, ind) f0(l2$index[l2$iso == iso & l2$indicator == ind])
  fin2c <- sprintf("Latest vs 2022 = 100. Tech stocks: Korea %s, Japan %s, US %s, China %s, Europe %s. Chip equipment installed: Korea %s, North America %s, Japan %s, China %s, Europe %s. Electricity demand: China %s, US %s, Korea %s, EU %s, Japan %s.",
                   g("KOR", "equity"), g("JPN", "equity"), g("USA", "equity"), g("CHN", "equity"), g("EU", "equity"),
                   g("KOR", "semi"), g("USA", "semi"), g("JPN", "semi"), g("CHN", "semi"), g("EU", "semi"),
                   g("CHN", "demand"), g("USA", "demand"), g("KOR", "demand"), g("EU", "demand"), g("JPN", "demand"))
  cav2c <- c("Tech stocks: Nasdaq Global ICB Technology indices in USD (price return); same methodology in every country, so currency moves are included.",
             "Chip equipment: SEMI billings by location of installation (where fabs are built), not by company nationality; 'US' = North America; 'EU' = SEMI Europe region.",
             "Electricity demand: Ember (generation + net imports), trailing 12 months; EU-27.",
             "No comparable cross-country data on AI/data-centre investment or data-centre electricity for Japan and Korea; not forced.")
  SRC_2C <- "Sources: Nasdaq Global Indexes (ICB Technology indices, USD); SEMI WWSEMS via SEAJ (equipment billings by region); Ember monthly electricity data."
  meta2c <- function(variant_of, pub, rec = FALSE) list(measures = "Comparable country indicators of the AI build-out: technology equities, chip-equipment installed in-country, electricity demand.",
    finding = fin2c, coverage = "US, China, Japan, South Korea, EU/Europe; 2022Q1-2026Q3 (chip equipment to 2026Q2)", vintage = VINTAGE, caveats = cav2c,
    publication = pub, recommended = rec, variant_of = variant_of, data_quality = "medium-high: comparable definitions, but regions differ slightly (North America, Europe)",
    originality = "high: location-based chip-equipment billings distinguish where fabs are built from who owns them", suitability = "medium-high",
    question_2027 = "Does Korea's and Taiwan's equipment surge translate into electricity demand growth in 2027, and does China's equipment spending fall under export controls?")
  yir_render("02C_ai_country_race", FAMILY, build = function() ai_chart_2c_facets(d2c, FAM), body_h = 6.4,
    title = "Korea's chip boom, China's power growth: the AI build-out differs by economy",
    subtitle = "Three comparable indicators by economy, quarterly, index 2022 = 100 (log scale)",
    notes = c("Note: Tech stocks = Nasdaq ICB Technology index in USD, price return. Chip-equipment sales = SEMI billings for equipment installed in the economy (US = North America; EU = Europe region), trailing four quarters, to 2026Q2. Electricity demand = Ember, trailing 12 months."),
    source = SRC_2C, data = d2c, meta = meta2c(NULL, TRUE))
  yir_render("02C_ai_country_race_by_indicator", FAMILY,
    build = function() yir_panels(lapply(seq_len(3), function(i) list(plot = ai_chart_2c_indicator(d2c, AI_2C_IND$indicator[i], FAM, label_size = 7),
                                                                     h = 1.9, title = paste0(LETTERS[i], ". ", AI_2C_IND$label[i])))),
    title = "The AI build-out across economies, indicator by indicator",
    subtitle = "Index 2022 = 100, quarterly, logarithmic scale",
    notes = c("Note: Definitions as in Chart 2C. EU/Europe uses the closest available aggregate: SEMI 'Europe' region and the Nasdaq Europe Technology index (includes UK and Switzerland); Ember EU-27 demand."),
    source = SRC_2C, data = d2c, meta = meta2c("02C_ai_country_race", TRUE))
  iea <- utils::read.csv(yir_path("data", "raw", FAMILY, "manual", "iea_datacentre_projections.csv"), stringsAsFactors = FALSE)
  yir_render("02C_ai_datacentre_electricity_regions", FAMILY, build = function() ai_chart_dc_regions(iea, FAM), body_h = 2.8,
    title = "US data centres use about twice China's electricity and three times Europe's",
    subtitle = "Data-centre electricity consumption, TWh per year: IEA estimates 2023-2025 (filled) and 2030 Base Case (hollow)",
    notes = c("Note: IEA 'Europe' region (not EU-27). Japan and Korea are not reported separately by the IEA, so they are omitted rather than estimated."),
    source = "Source: IEA, Key Questions on Energy and AI (Apr 2026), Annex A Table A.4 (CC BY-NC-SA 4.0).",
    data = iea[iea$metric == "data-centre electricity consumption", ],
    meta = list(measures = "Data-centre electricity consumption by region, IEA estimates and 2030 Base Case.",
                finding = "US 154 -> 224 TWh (2023-25), China 84 -> 117, Europe 66 -> 72; IEA Base Case 2030: US 426, China 277, Europe 114.",
                coverage = "US, China, Europe; 2023-2025 and 2030", vintage = "IEA Key Questions on Energy and AI, 16 Apr 2026",
                caveats = c("Modelled estimates, not metered data.", "Annex licence CC BY-NC-SA 4.0 (non-commercial)."),
                publication = FALSE, recommended = FALSE, variant_of = "02C_ai_country_race", data_quality = "medium: modelled estimates",
                originality = "low", suitability = "medium"))
}
