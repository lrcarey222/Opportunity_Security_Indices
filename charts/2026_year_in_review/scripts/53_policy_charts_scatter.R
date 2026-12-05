# Chart family 5: 5C spending versus strength (country x technology pairs), with correlations and sensitivity variants.
# Reads country_tech.csv (scripts/50) and ips_variants/variant_cell_scores.csv (scripts/51).
# Usage: Rscript scripts/53_policy_charts_scatter.R   (POL_ONLY=<regex> renders a subset)
source(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])), "lib_render.R"))
source(yir_path("R", "policy_data.R")); source(yir_path("R", "policy_charts.R"))
FAMD <- "05_industrial_policy"
rend <- function(id, ...) if (!nzchar(Sys.getenv("POL_ONLY")) || grepl(Sys.getenv("POL_ONLY"), id)) yir_render(id, ...)
ct <- utils::read.csv(yir_processed(FAMD, "country_tech.csv"), stringsAsFactors = FALSE)
vv <- utils::read.csv(yir_processed(FAMD, "ips_variants", "variant_cell_scores.csv"), stringsAsFactors = FALSE)
TECH7 <- c("Batteries", "Solar", "Electric Grid", "Nuclear", "Wind", "Electric Vehicles", "Green Hydrogen")   # no derived minerals column (overlap)
d <- ct[ct$tech %in% TECH7 & ct$country != "EU" & ct$fiscal_status != "unknown", ]
mf <- pol_tech_strength(vv[vv$variant == "money_free", ])
d$strength_money_free <- mf$strength[match(paste(d$country, d$tech), paste(mf$country, mf$tech))]
d$fiscal_nonrdd_usd2024 <- d$fiscal_usd2024 - d$fiscal_rdd_usd2024

# ---- Correlations (Spearman; zero spending kept as the lowest rank) -----------------------------------------------------
xs <- c(fiscal_usd2024 = "Spending, 2024 USD", fiscal_pct_gdp = "Spending, % GDP", fiscal_manuf_per_100_trade = "Manufacturing support per $100 trade",
        fiscal_deploy_usd2024 = "Deployment spending only", fiscal_manuf_usd2024 = "Producing-stage spending only", fiscal_nonrdd_usd2024 = "Spending excl. RD&D")
ys <- c(strength = "Strength (IPS, mean of stages)", strength_needw = "Strength, need-weighted mean", strength_max = "Strength, best stage",
        strength_money_free = "Strength, expenditure-independent variant", intensity = "Support intensity (IPS 0.9.0)")
cors <- list()
for (x in names(xs)) for (y in names(ys)) {
  cors[[length(cors) + 1]] <- data.frame(group = "All pairs", x = x, y = y, t(pol_cor(d[[x]], d[[y]])))
  for (t in TECH7) { s <- d[d$tech == t, ]; cors[[length(cors) + 1]] <- data.frame(group = t, x = x, y = y, t(pol_cor(s[[x]], s[[y]]))) }
  for (c in unique(d$country)) { s <- d[d$country == c, ]; cors[[length(cors) + 1]] <- data.frame(group = c, x = x, y = y, t(pol_cor(s[[x]], s[[y]]))) }
}
cors <- do.call(rbind, cors)
utils::write.csv(cors, yir_processed(FAMD, "correlations_spending_strength.csv"), row.names = FALSE, na = "")
cr <- function(x, y = "strength", g = "All pairs") cors$r[cors$x == x & cors$y == y & cors$group == g]
message(sprintf("Spearman r, all pairs: USD %.2f | %%GDP %.2f | per trade %.2f | money-free y %.2f | intensity %.2f",
                cr("fiscal_usd2024"), cr("fiscal_pct_gdp"), cr("fiscal_manuf_per_100_trade"), cr("fiscal_usd2024", "strength_money_free"), cr("fiscal_usd2024", "intensity")))

# Divergence lists for the notes: strong design with little money; big money with weak design (within-sample terciles).
q <- stats::quantile(d$fiscal_usd2024, c(1/3, 2/3))
d1 <- d[d$strength >= 35 & d$fiscal_usd2024 <= q[1], ]; d1$class <- rep("strong design, little spending", nrow(d1))
d2 <- d[d$strength < 20 & d$fiscal_usd2024 >= q[2], ]; d2$class <- rep("large spending, weak design", nrow(d2))
div <- rbind(d1, d2)
utils::write.csv(div[, c("class", "country", "tech", "strength", "fiscal_usd2024", "fiscal_pct_gdp")], yir_processed(FAMD, "divergence_pairs.csv"), row.names = FALSE)

lab_rows <- function(dd, col, n_top = 6) {
  a <- dd[order(-dd[[col]]), ][seq_len(min(n_top, nrow(dd))), c("country", "tech")]
  b <- dd[dd$strength >= 42, c("country", "tech")]
  l <- unique(rbind(a, b)); l$lab <- paste(pol_country_label(l$country), pol_tech_label(l$tech)); l$lab <- trimws(l$lab); l
}
SRC <- "Sources: NEIS Industrial Policy Strength module (0.9.0); NEIS subsidy-value ledgers and US federal spending tracker; IEA RD&D; IMF WEO; BEA."
NOTE <- paste("Note: Each point is a country-technology pair (18 countries x 7 technologies; EU-level and Russia excluded). Spending = central-government",
              "subsidy value, 2021-25 annual average; pairs with no measurable spending sit in the grey strip at 0. Strength excludes spending by",
              "construction. Neither axis measures outcomes, so the ratio is not cost-effectiveness.")
cm <- list(coverage = "18 countries x 7 technologies (Batteries, Solar, Grid, Nuclear, Wind, EVs, Hydrogen); spending 2021-25",
  vintage = "IPS 0.9.0 (2026-11-30); ledgers ausub 7f9aeca6; fedspend tracker",
  caveats = c("Correlation is descriptive; neither variable is an outcome, and the strength:spending ratio is not cost-effectiveness.",
              "Spending timing (2021-25) precedes the strength snapshot (Dec 2026).", "China central government only.",
              "Strength depends on record depth, which is greatest for the US."),
  event_link = "Moment 5: large 2026 announcements (K-GX KRW 1,000tn, Japan's JPY 370tn+ roadmap) are targets, not appropriations; they are not in this spending.",
  question_2027 = "Do the countries with high design scores but small budgets (trade and regulatory tools) deliver investment without fiscal firepower?",
  data_quality = "medium", originality = "high: design-quality vs money on a common CEEPR basis")
leg <- function(p) p + ggplot2::theme(legend.position = "none")
key_text <- "Colours: US blue, China orange, EU members green, Japan rose, Korea teal, India purple, Australia gold; other countries grey."
usd_lab <- function(b) ifelse(b < 1e6, sprintf("$%gm", b / 1e6), yir_usd(b))

rend("05C_spending_vs_strength", FAMD, function() leg(pol_scatter(d, "fiscal_usd2024", "Central-government spending, 2024 USD a year (log scale)", usd_lab,
       family = FAM, label_rows = lab_rows(d, "fiscal_usd2024"))), body_h = 4.6,
  title = "Where governments spend more, policy design also tends to score higher",
  subtitle = sprintf("Industrial policy strength vs annual spending, country-technology pairs (Spearman r = %.2f)", cr("fiscal_usd2024")),
  notes = c(NOTE, key_text), source = SRC, data = d,
  meta = c(cm, list(measures = "Strength (y) against annual subsidy value (x, log) for each country-technology pair.",
    finding = sprintf("Spending and strength are positively related (Spearman r = %.2f, n = %d), and the sign survives every variant (r 0.43-0.69). %d pairs combine strength >= 35 with bottom-third spending; %d pairs have top-third spending but strength < 20 (China solar, wind, EVs; hydrogen in the US, Germany and France; Italian grid and wind).",
                      cr("fiscal_usd2024"), nrow(d), sum(div$class == "strong design, little spending"), sum(div$class == "large spending, weak design")),
    publication = TRUE, recommended = FALSE, variant_of = NULL, headline = "Where governments spend more, policy design also tends to score higher",
    subhead = "Policy strength vs annual spending, country-technology pairs")))

rend("05C_spending_vs_strength_pctgdp", FAMD, function() leg(pol_scatter(d, "fiscal_pct_gdp", "Spending, % of GDP a year (log scale)", function(b) paste0(signif(b, 2), "%"),
       family = FAM, label_rows = lab_rows(d, "fiscal_pct_gdp"))), body_h = 4.6,
  title = "Scaled to GDP, the relationship is no tighter",
  subtitle = sprintf("Strength vs spending as a share of GDP, 2021-25 (Spearman r = %.2f)", cr("fiscal_pct_gdp")),
  notes = c(NOTE, key_text), source = SRC, data = d,
  meta = c(cm, list(measures = "As 05C with spending over average GDP.", finding = sprintf("Spearman r = %.2f.", cr("fiscal_pct_gdp")),
    publication = FALSE, variant_of = "05C_spending_vs_strength", headline = "Scaled to GDP, the relationship is no tighter")))

dt <- d[!is.na(d$fiscal_manuf_per_100_trade), ]
rend("05C_spending_vs_strength_per_trade", FAMD, function() leg(pol_scatter(dt, "fiscal_manuf_per_100_trade", "Producing-stage support per $100 of the sector's goods trade (log scale)",
       function(b) paste0("$", signif(b, 2)), family = FAM, label_rows = lab_rows(dt, "fiscal_manuf_per_100_trade"))), body_h = 4.6,
  title = "Relative to the sector's trade, manufacturing support is scattered",
  subtitle = sprintf("Strength vs producing-stage subsidy value per $100 of exports + imports (Spearman r = %.2f)", cr("fiscal_manuf_per_100_trade")),
  notes = c(NOTE, "Sectoral-activity proxy: AIB trade benchmark (2022-24) of the producing stages; deployment and RD&D spending excluded."), source = SRC, data = dt,
  meta = c(cm, list(measures = "Strength against manufacturing-side support relative to the sector's goods trade.", finding = sprintf("Spearman r = %.2f.", cr("fiscal_manuf_per_100_trade")),
    publication = FALSE, variant_of = "05C_spending_vs_strength", headline = "Relative to the sector's trade, manufacturing support is scattered")))

d$tech_lab <- factor(pol_tech_label(d$tech), levels = pol_tech_label(TECH7))
tr <- vapply(TECH7, function(t) cr("fiscal_usd2024", g = t), numeric(1))
d$tech_lab_r <- factor(sprintf("%s (r = %.2f)", pol_tech_label(d$tech), tr[d$tech]), levels = sprintf("%s (r = %.2f)", pol_tech_label(TECH7), tr))
rend("05C_spending_vs_strength_by_tech", FAMD, function() leg(pol_scatter(d, "fiscal_usd2024", "Spending, 2024 USD a year (log scale)", usd_lab,
       family = FAM, facet = "tech_lab_r") + ggplot2::theme(axis.text.x = ggplot2::element_text(size = ggplot2::rel(0.7), angle = 90, vjust = 0.5))), body_h = 4.8,
  title = "The spending-strength link differs by technology",
  subtitle = "Strength vs annual spending by technology, with Spearman r per panel",
  notes = c(NOTE, key_text), source = SRC, data = d,
  meta = c(cm, list(measures = "05C split by technology.", finding = paste(sprintf("%s r = %.2f", pol_tech_label(TECH7), tr), collapse = "; "),
    publication = FALSE, variant_of = "05C_spending_vs_strength", headline = "The spending-strength link differs by technology")))

d$country_lab <- pol_country_label(d$country)
crs <- vapply(unique(d$country), function(c) cr("fiscal_usd2024", g = c), numeric(1))
d$country_lab_r <- factor(sprintf("%s\nr = %s", trimws(d$country_lab), ifelse(is.na(crs[d$country]), "n/a", sprintf("%.2f", crs[d$country]))),
                          levels = unique(sprintf("%s\nr = %s", trimws(pol_country_label(POL_ROWS)), ifelse(is.na(crs[POL_ROWS]), "n/a", sprintf("%.2f", crs[POL_ROWS])))))
d$country_lab_r <- droplevels(d$country_lab_r)
rend("05C_spending_vs_strength_by_country", FAMD, function() {
  dd <- d; dd$country2 <- dd$country
  p <- pol_scatter(dd, "fiscal_usd2024", "Spending, 2024 USD a year (log scale)", usd_lab, family = FAM, colour_by = "tech", facet = "country_lab_r") +
    ggplot2::theme(axis.text.x = ggplot2::element_text(size = ggplot2::rel(0.65), angle = 90, vjust = 0.5)) + ggplot2::facet_wrap(~country_lab_r, ncol = 5)
  p }, body_h = 6.4,
  title = "Within countries, money and design often point at different technologies",
  subtitle = "Strength vs annual spending across 7 technologies, one panel per country (Spearman r over 7 pairs)",
  notes = c(NOTE, "Colours: technologies (batteries rose, solar yellow, grid dark blue, nuclear purple, wind teal, EVs navy, hydrogen green). r on 7 points is fragile."),
  source = SRC, data = d,
  meta = c(cm, list(measures = "05C split by country (7 technology points each).", finding = paste(sprintf("%s %.2f", names(crs), crs), collapse = "; "),
    publication = FALSE, variant_of = "05C_spending_vs_strength", headline = "Within countries, money and design often point at different technologies")))

dm <- d; dm$strength <- dm$strength_money_free
rend("05C_spending_vs_strength_money_free", FAMD, function() leg(pol_scatter(dm, "fiscal_usd2024", "Spending, 2024 USD a year (log scale)", usd_lab,
       family = FAM, label_rows = lab_rows(dm, "fiscal_usd2024"))), body_h = 4.6,
  title = "Removing every money-based input leaves the picture unchanged",
  subtitle = sprintf("Expenditure-independent strength variant vs spending (Spearman r = %.2f; original %.2f)", cr("fiscal_usd2024", "strength_money_free"), cr("fiscal_usd2024")),
  notes = c(NOTE, "Variant: the engine rerun with money-ratio materiality evidence (share of gap covered, fiscal intensity) removed (unknown, not zero). Project-level sensitivity; the published index is the reference."),
  source = SRC, data = dm,
  meta = c(cm, list(measures = "Sensitivity: strength recomputed without any spending-derived evidence.",
    finding = sprintf("Mean absolute change in pair strength %.2f points; Spearman r with spending %.2f vs %.2f.", mean(abs(d$strength_money_free - d$strength)), cr("fiscal_usd2024", "strength_money_free"), cr("fiscal_usd2024")),
    publication = FALSE, variant_of = "05C_spending_vs_strength", headline = "Removing every money-based input leaves the picture unchanged")))
