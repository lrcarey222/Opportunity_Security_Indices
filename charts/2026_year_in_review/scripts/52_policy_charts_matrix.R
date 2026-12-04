# Chart family 5: 5B country x technology bubble matrix (strength colour, fiscal AREA) in three fiscal measures, plus the
# analytical version with every technology. Reads data/processed/05_industrial_policy/country_tech.csv (scripts/50).
# Usage: Rscript scripts/52_policy_charts_matrix.R
source(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])), "lib_render.R"))
source(yir_path("R", "policy_data.R")); source(yir_path("R", "policy_charts.R"))
FAMD <- "05_industrial_policy"
rend <- function(id, ...) if (!nzchar(Sys.getenv("POL_ONLY")) || grepl(Sys.getenv("POL_ONLY"), id)) yir_render(id, ...)   # POL_ONLY=<regex> renders a subset
ct <- utils::read.csv(yir_processed(FAMD, "country_tech.csv"), stringsAsFactors = FALSE)
TECH8 <- c("Batteries", "Solar", "Electric Grid", "Nuclear", "Critical minerals", "Wind", "Electric Vehicles", "Green Hydrogen")
SRC <- paste("Sources: NEIS Industrial Policy Strength module (methodology 0.9.0, records to Nov 30 2026, GTA NIPO Dec 2026 extract,",
             "IEA PAMS, statute); NEIS subsidy-value ledgers and US federal spending tracker (CEEPR subsidy-value method);",
             "IEA RD&D; IMF WEO; BEA; AIB Explorer.")
NOTE_S <- paste("Note: Strength = need-weighted coverage of each cell's binding constraints (IPS 0.9.0), mean of the six supply-chain",
                "stages; spending does not enter it. Spending = central-government subsidy value, 2021-25 annual average, all stages and RD&D.",
                "China is central government only (provincial support excluded). Critical minerals re-cuts battery, EV and wind mineral",
                "stages (not additive). Germany, France and Italy scores include EU-wide instruments; the EU row is EU-level spending only.",
                "Record depth differs: US 123 records, others 10-55. Italy's Superbonus is counted as buildings efficiency, not solar.")
body <- function(sizecol, lab, brks, fmt, techs = TECH8, max_size = 9, h = 6.1) function() {
  yir_panels(list(list(plot = pol_matrix(ct, sizecol, lab, brks, fmt, techs, POL_ROWS, family = FAM, max_size = max_size), h = h),
                  list(plot = pol_glyph_key(family = FAM), h = 0.42)))
}
f <- function(x) x[!is.na(x)]
top <- function(col, n = 5, techs = TECH8) { x <- ct[ct$tech %in% techs & !is.na(ct[[col]]) & ct[[col]] > 0, ]; x <- x[order(-x[[col]]), ][1:n, ]
  paste(sprintf("%s %s", pol_country_label(x$country), pol_tech_label(x$tech)), collapse = ", ") }
sz <- ct[ct$tech %in% setdiff(TECH8, "Critical minerals") & ct$glyph %in% c("bubble", "strong_zero", "zero_spend"), ]
r_usd <- pol_cor(log10(pmax(sz$fiscal_usd2024, 1e5)), sz$strength)
strong_zero <- ct[ct$tech %in% TECH8 & ct$glyph == "strong_zero", ]
us_share <- with(ct[ct$tech %in% setdiff(TECH8, "Critical minerals") & ct$country != "EU", ], sum(fiscal_usd2024[country == "USA"], na.rm = TRUE) / sum(fiscal_usd2024, na.rm = TRUE))
fmt_bn <- function(b) ifelse(b >= 1e9, sprintf("$%gbn", b / 1e9), sprintf("$%gm", b / 1e6))
common_meta <- list(
  coverage = "19 IPS country sets (G20 ex-EU, all 11 IPS technologies x 6 stages) + EU-level fiscal row; spending 2021-25",
  vintage = "IPS methodology 0.9.0 (ipstrength 38bc8312, outputs 2026-11-30); ledgers ausub 7f9aeca6; US tracker fedspend; IMF WEO NGDPD as cached 2026-11",
  caveats = c("Strength is need-coverage, not support volume: China scores low by design (leader/mature cells need little).",
              "Record depth differs by country (US 123 records vs 10-55 elsewhere): cross-country strength is not like-for-like.",
              "Spending is central government only; China's provincial and local support (the bulk of its manufacturing support) is excluded.",
              "Spending window (2021-25) predates the strength snapshot (Dec 2026); US 2025 includes credits since curtailed by OBBBA.",
              "Critical minerals is a derived column (battery, EV and wind Extraction/Refining) and overlaps those technologies."),
  event_link = "Moment 5: Japan's Growth Strategy, the EU Industrial Accelerator Act and national strategies - most 2026 announcements are strategies or proposals that the index caps or has not yet scored.",
  question_2027 = "Will 2026 strategies (Japan Growth Strategy, K-GX, EU IAA) acquire operational, funded instruments that move strength in 2027?",
  data_quality = "medium: validated NEIS datasets, but draft unreviewed IPS judgements outside the US pilot and uneven record depth",
  originality = "high: first joint view of NEIS policy-design strength and CEEPR-basis subsidy value at technology level",
  suitability = "medium-high: dense but legible; the glyph key is needed")

rend("05B_policy_strength_spending_matrix", FAMD, body("fiscal_usd2024", "Spending, 2024 USD a year (area)", c(1e8, 1e9, 1e10), fmt_bn),
  body_h = 6.6, title = "The US pairs big budgets with strong design; China spends where the index sees little need",
  subtitle = "Industrial policy strength (colour) and central-government spending (bubble area), by country and technology",
  notes = NOTE_S, source = SRC, data = ct[ct$tech %in% TECH8, ],
  meta = c(common_meta, list(measures = "Policy-design strength (IPS, colour) against annual central-government subsidy value (area) for each country-technology pair.",
    finding = sprintf("Spending is concentrated: the US alone is %.0f%% of measured spending in these technologies, and the largest bubbles (%s) are mostly deployment subsidies. Strength and log spending are positively related (Spearman r = %.2f, n = %d), led by the US; China (central budget, mostly EV deployment) is the big-spend, low-strength exception. %d pairs score %d+ with no measurable spending (mostly trade, regulatory or mandate-based support).",
                      100 * us_share, top("fiscal_usd2024"), r_usd[["r"]], r_usd[["n"]], nrow(strong_zero), POL_STRONG),
    publication = TRUE, recommended = TRUE, variant_of = NULL, why_it_matters = "Separates how well a country's instruments fit its industries' binding constraints from how much money it spends.",
    headline = "The US pairs big budgets with strong design; China spends where the index sees little need", subhead = "Industrial policy strength (colour) and central-government spending (area)")))

rend("05B_policy_strength_spending_matrix_pctgdp", FAMD, body("fiscal_pct_gdp", "Spending, % of GDP a year (area)", c(0.005, 0.02, 0.1), function(b) paste0(b, "%")),
  body_h = 6.6, title = "Relative to GDP, smaller economies' budgets come into view",
  subtitle = "Industrial policy strength (colour) and central-government spending as a share of GDP (area), 2021-25",
  notes = NOTE_S, source = SRC, data = ct[ct$tech %in% TECH8, ],
  meta = c(common_meta, list(measures = "As 05B with spending divided by the country's average 2021-25 GDP (2024 USD).",
    finding = sprintf("Largest shares of GDP: %s.", top("fiscal_pct_gdp")), publication = FALSE, recommended = FALSE,
    variant_of = "05B_policy_strength_spending_matrix", headline = "Relative to GDP, smaller economies' budgets come into view")))

ptr <- ct[ct$tech %in% TECH8 & !is.na(ct$fiscal_manuf_per_100_trade), ]
rend("05B_policy_strength_spending_matrix_per_trade", FAMD, body("fiscal_manuf_per_100_trade", "Manufacturing support per $100 of the sector's goods trade (area)", c(0.1, 1, 5), function(b) paste0("$", b)),
  body_h = 6.6, title = "Per dollar of trade, manufacturing support is thin almost everywhere",
  subtitle = "Strength (colour) and producing-stage subsidy value per $100 of the country's exports + imports in those stages (area)",
  notes = c(NOTE_S, "Sectoral-activity proxy: AIB trade benchmark (exports + imports, 2022-24 average) of the technology's producing stages; deployment and RD&D spending excluded. Trade is a proxy for sector size, not output."),
  source = SRC, data = ptr,
  meta = c(common_meta, list(measures = "Producing-stage (extraction to recovery) subsidy value per $100 of the country's goods trade in those stages.",
    finding = sprintf("Highest ratios: %s.", top("fiscal_manuf_per_100_trade")), publication = FALSE, recommended = FALSE,
    variant_of = "05B_policy_strength_spending_matrix", caveats = c(common_meta$caveats, "Trade is a size proxy; countries that produce for home markets (China, US) look large in trade but small relative to output; defensibility medium-low."),
    headline = "Per dollar of trade, manufacturing support is thin almost everywhere")))

ALL <- c(TECH8, "Geothermal", "Gas", "Oil", "Coal")
rend("05B_policy_strength_spending_matrix_analytical", FAMD, body("fiscal_usd2024", "Spending, 2024 USD a year (area)", c(1e8, 1e9, 1e10), fmt_bn, techs = ALL, max_size = 8),
  body_h = 6.6, title = "All 11 technologies, including fossil fuels",
  subtitle = "Strength (colour) and central-government spending (area), 2021-25; fossil columns show producer support",
  notes = NOTE_S, source = SRC, data = ct,
  meta = c(common_meta, list(measures = "As 05B for all 11 IPS technologies plus the derived critical-minerals column.",
    finding = sprintf("Fossil producer support is large where strength is low (Mexico oil %s a year).", yir_usd(ct$fiscal_usd2024[ct$country == "MEX" & ct$tech == "Oil"], 1)),
    publication = FALSE, recommended = FALSE, variant_of = "05B_policy_strength_spending_matrix", headline = "All 11 technologies, including fossil fuels")))
