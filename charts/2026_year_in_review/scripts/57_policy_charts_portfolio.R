# Chart family 5: 5G are countries prioritising or all pursuing the same industries? Portfolio similarity (cosine of
# centred strength profiles = Pearson correlation across technologies), concentration (HHI) vs mean strength, and
# normalised stacked bars of strength and spending shares. Reads country_tech.csv and ips_cells.csv.
# Usage: Rscript scripts/57_policy_charts_portfolio.R   (POL_ONLY=<regex> renders a subset)
source(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])), "lib_render.R"))
source(yir_path("R", "policy_data.R")); source(yir_path("R", "policy_charts.R"))
FAMD <- "05_industrial_policy"
rend <- function(id, ...) if (!nzchar(Sys.getenv("POL_ONLY")) || grepl(Sys.getenv("POL_ONLY"), id)) yir_render(id, ...)
ct <- utils::read.csv(yir_processed(FAMD, "country_tech.csv"), stringsAsFactors = FALSE)
ips <- utils::read.csv(yir_processed(FAMD, "ips_cells.csv"), stringsAsFactors = FALSE)
TECH7 <- c("Batteries", "Solar", "Electric Grid", "Nuclear", "Wind", "Electric Vehicles", "Green Hydrogen")
ROWS <- setdiff(POL_ROWS, "EU")
KEY11 <- c("USA", "CHN", "DEU", "FRA", "ITA", "JPN", "KOR", "IND", "AUS", "CAN", "GBR")
s <- ct[ct$tech %in% TECH7 & ct$country %in% ROWS, ]
wide <- function(df, val, rows) { m <- matrix(NA_real_, length(rows), length(TECH7), dimnames = list(rows, TECH7))
  for (i in seq_len(nrow(df))) if (df$country[i] %in% rows) m[df$country[i], df$tech[i]] <- df[[val]][i]; m }
W <- wide(s, "strength", ROWS)
Wc <- W - rowMeans(W)                               # centred profile: relative prioritisation
sim_c <- pol_similarity(Wc, yir_cosine)             # = Pearson correlation across the 7 technologies
sim_raw <- pol_similarity(W, yir_cosine)            # uncentred cosine (inflated by every country scoring > 0 everywhere)
# Stage-level profiles (7 technologies x 6 stages = 42 cells) as a finer sensitivity.
S <- do.call(rbind, lapply(ROWS, function(c) { z <- ips[ips$country == c & ips$tech %in% TECH7, ]; z <- z[order(z$tech, match(z$stage, POL_STAGES)), ]; z$strength }))
rownames(S) <- ROWS; Sc <- S - rowMeans(S)
sim_stage <- pol_similarity(Sc, yir_cosine)
off <- function(m) m[upper.tri(m)]
simtab <- data.frame(measure = c("centred cosine, 7 technologies (primary)", "uncentred cosine, 7 technologies", "centred cosine, 42 technology-stage cells"),
                     mean_offdiag = c(mean(off(sim_c), na.rm = TRUE), mean(off(sim_raw), na.rm = TRUE), mean(off(sim_stage), na.rm = TRUE)),
                     median_offdiag = c(stats::median(off(sim_c), na.rm = TRUE), stats::median(off(sim_raw), na.rm = TRUE), stats::median(off(sim_stage), na.rm = TRUE)))
utils::write.csv(simtab, yir_processed(FAMD, "portfolio_similarity_summary.csv"), row.names = FALSE)
for (nm in c("sim_c", "sim_raw", "sim_stage")) utils::write.csv(get(nm), yir_processed(FAMD, paste0("similarity_", nm, ".csv")))
print(simtab)

simplot <- function(m, rows) {
  m <- m[rows, rows]; hc <- stats::hclust(stats::as.dist(1 - m), method = "average"); o <- rows[hc$order]
  d <- expand.grid(a = o, b = o, stringsAsFactors = FALSE); d$v <- m[cbind(d$a, d$b)]
  d$al <- trimws(pol_country_label(d$a)); d$bl <- trimws(pol_country_label(d$b))
  d$v[d$a == d$b] <- NA
  list(d = d, order = trimws(pol_country_label(o)))
}
div_fill <- ggplot2::scale_fill_gradientn(colours = YIR_DIV, limits = c(-1, 1), na.value = YIR_COL[["missing"]], name = "Similarity of priorities (centred cosine)",
  guide = ggplot2::guide_colourbar(barwidth = grid::unit(1.8, "in"), barheight = grid::unit(0.12, "in"), title.position = "top"))
sp <- simplot(sim_c, KEY11)
pairs <- sp$d[!is.na(sp$d$v) & sp$d$a < sp$d$b, ]; pairs <- pairs[order(-pairs$v), ]
rend("05G_portfolio_similarity", FAMD, function() pol_heatmap(sp$d, "bl", "al", "v", sp$order, sp$order, div_fill, family = FAM,
       label_fmt = function(v) sprintf("%.1f", v), label_dark_above = 0.55, text_size = 6.5, xlab_angle = 45), body_h = 4.9,
  title = "Most major economies rank their technologies alike; Japan and Italy are the outliers",
  subtitle = "Similarity of countries' relative policy priorities across seven clean technologies (1 = same ranking of technologies, -1 = opposite)",
  notes = c(paste("Note: Each country's strength profile across batteries, solar, grid, nuclear, wind, EVs and hydrogen is centred on its own mean, so",
                  "similarity compares relative priorities, not overall strength (centred cosine = Pearson correlation). Ordered by average-linkage clustering.",
                  sprintf("Mean pairwise similarity %.2f; uncentred cosine %.2f (inflated because every country scores above zero almost everywhere); stage-level (42 cells) %.2f.",
                          simtab$mean_offdiag[1], simtab$mean_offdiag[2], simtab$mean_offdiag[3])),
            "Descriptive similarity is not evidence of wasteful duplication: countries can rationally pursue the same technology for security, jobs or climate reasons."),
  source = "Source: NEIS Industrial Policy Strength module (methodology 0.9.0); NEIS analysis.", data = sp$d,
  meta = list(measures = "Pairwise similarity of centred technology strength profiles (11 major economies).",
    finding = sprintf("Most similar pairs: %s. Least similar: %s. Lowest average similarity to the other ten: %s. Mean off-diagonal %.2f (all 19 countries).",
                      paste(sprintf("%s-%s %.2f", pairs$al[1:3], pairs$bl[1:3], pairs$v[1:3]), collapse = ", "),
                      paste(sprintf("%s-%s %.2f", tail(pairs$al, 3), tail(pairs$bl, 3), tail(pairs$v, 3)), collapse = ", "),
                      { mm <- sim_c[KEY11, KEY11]; diag(mm) <- NA; am <- sort(rowMeans(mm, na.rm = TRUE))[1:2]
                        paste(sprintf("%s %.2f", trimws(pol_country_label(names(am))), am), collapse = ", ") },
                      simtab$mean_offdiag[1]),
    coverage = "11 economies (analytical: 19) x 7 clean technologies", vintage = "IPS 0.9.0 (2026-11-30)",
    caveats = c("Seven-element profiles: similarity values are noisy.", "Record depth differs by country.", "Similarity is descriptive, not duplication."),
    publication = TRUE, recommended = FALSE, variant_of = NULL, event_link = "Moment 5: do the 2026 strategies chase the same sectors?",
    question_2027 = "Will 2027 strategies converge further on batteries and EVs, or differentiate (nuclear, grid)?",
    data_quality = "medium", originality = "high", headline = "Most major economies rank their technologies alike; Japan and Italy are the outliers"))
sp2 <- simplot(sim_c, ROWS)
rend("05G_portfolio_similarity_analytical", FAMD, function() pol_heatmap(sp2$d, "bl", "al", "v", sp2$order, sp2$order, div_fill, family = FAM,
       label_fmt = function(v) sprintf("%.1f", v), label_dark_above = 0.55, text_size = 4.8, xlab_angle = 45), body_h = 6,
  title = "Portfolio similarity, all 19 countries", subtitle = "Centred cosine similarity of technology strength profiles, clustered",
  notes = "Note: as 05G_portfolio_similarity, all IPS country sets.", source = "Source: NEIS Industrial Policy Strength module (0.9.0).", data = sp2$d,
  meta = list(measures = "As 05G for all 19 sets.", finding = sprintf("Mean similarity %.2f.", simtab$mean_offdiag[1]), publication = FALSE, variant_of = "05G_portfolio_similarity"))

# ---- Concentration vs mean strength ------------------------------------------------------------------------------------
conc <- pol_concentration(s, "strength", yir_hhi)
conc$hhi_spend <- pol_concentration(s, "fiscal_usd2024", yir_hhi)$hhi
conc$mean_strength <- tapply(s$strength, s$country, mean)[conc$country]
conc$total_spend <- tapply(pmax(s$fiscal_usd2024, 0), s$country, function(v) sum(v, na.rm = TRUE))[conc$country]
conc$eff_n <- 1 / conc$hhi; conc$eff_n_spend <- 1 / conc$hhi_spend
conc$col <- pol_key_col(conc$country); conc$lab <- trimws(pol_country_label(conc$country))
utils::write.csv(conc[, setdiff(names(conc), "col")], yir_processed(FAMD, "portfolio_concentration.csv"), row.names = FALSE)
r_c <- pol_cor(conc$hhi, conc$mean_strength)
rend("05G_concentration_vs_strength", FAMD, function() {
  p1 <- pol_bubbles(conc, "hhi", "mean_strength", "Concentration of strength across 7 technologies (HHI; 1/7 = even)", "Mean policy strength", family = FAM,
                    label_col = "lab", vline = 1 / 7) + ggplot2::scale_x_continuous(limits = c(1 / 7 - 0.005, NA))
  p2 <- pol_bubbles(conc[!is.na(conc$hhi_spend), ], "hhi_spend", "mean_strength", "Concentration of spending across 7 technologies (HHI)", "Mean policy strength",
                    family = FAM, label_col = "lab", vline = 1 / 7) + ggplot2::scale_x_continuous(limits = c(0, 1))
  yir_panels(list(list(plot = p1, h = 2.9, title = "A. Policy strength is spread evenly; stronger countries are no more selective"),
                  list(plot = p2, h = 2.9, title = "B. Spending is far more concentrated than policy design")))
}, body_h = 6.4,
  title = "Countries spread policy design widely but concentrate their money",
  subtitle = "Herfindahl concentration of each country's policy strength (A) and spending (B) across seven clean technologies, vs mean strength",
  notes = c("Note: HHI of shares across batteries, solar, grid, nuclear, wind, EVs and hydrogen; 1/7 = 0.14 is perfectly even, 1 = one technology. Strength = IPS 0.9.0 mean over six stages; spending = central-government subsidy value 2021-25 (Russia: no ledger).",
            "Strength shares are compressed because every technology has some recorded policy; HHI of spending reflects a few large deployment programmes."),
  source = "Sources: NEIS Industrial Policy Strength module (0.9.0); NEIS subsidy-value ledgers and US federal spending tracker.", data = conc[, setdiff(names(conc), "col")],
  meta = list(measures = "Portfolio concentration (HHI) of strength and of spending vs mean strength.",
    finding = sprintf("Strength HHI ranges %.2f-%.2f (effective number of technologies %.1f-%.1f); spending HHI ranges %.2f-%.2f. Spearman r between strength HHI and mean strength = %.2f.",
                      min(conc$hhi), max(conc$hhi), min(conc$eff_n), max(conc$eff_n), min(conc$hhi_spend, na.rm = TRUE), max(conc$hhi_spend, na.rm = TRUE), r_c[["r"]]),
    coverage = "19 countries x 7 technologies", vintage = "IPS 0.9.0; ledgers 2021-25",
    caveats = c("HHI on 7 categories; a zero in a category lowers concentration only through the other shares.", "Spending window precedes strength snapshot."),
    publication = FALSE, recommended = FALSE, variant_of = "05G_portfolio_similarity", headline = "Countries spread policy design widely but concentrate their money"))

# ---- Normalised stacked bars: strength shares vs spending shares (key economies) ---------------------------------------
sh <- pol_shares(s[s$country %in% KEY11, ], "strength"); sh$what <- "strength"
fs <- pol_shares(s[s$country %in% KEY11, ], "fiscal_usd2024"); fs$what <- "spending"
tc <- POL_TECH_COL()[TECH7]; names(tc) <- TECH7
bars <- function(df) { df$country_lab <- trimws(pol_country_label(df$country)); pol_stack(df[!is.na(df$share), ], "tech", TECH7, tc, family = FAM,
  ylevels = trimws(pol_country_label(KEY11))) + ggplot2::scale_fill_manual(values = tc, breaks = TECH7, labels = pol_tech_label(TECH7), name = NULL) }
rend("05G_portfolio_shares", FAMD, function() yir_panels(list(
    list(plot = bars(sh), h = 2.9, title = "A. Share of policy strength"),
    list(plot = bars(fs) + ggplot2::theme(legend.position = "none"), h = 2.6, title = "B. Share of central-government spending, 2021-25"))), body_h = 6.2,
  title = "Policy design is spread evenly; money goes to deployment-heavy technologies",
  subtitle = "Each country's distribution of policy strength (A) and spending (B) across seven clean technologies",
  notes = "Note: Strength = IPS 0.9.0 mean over six stages; spending = central-government subsidy value (CEEPR basis), annual average 2021-25, all stages and RD&D. China central government only. Italy's Superbonus counted as buildings efficiency (outside these technologies).",
  source = "Sources: NEIS Industrial Policy Strength module (0.9.0); NEIS subsidy-value ledgers and US federal spending tracker.", data = rbind(sh, fs),
  meta = list(measures = "Within-country shares of strength and of spending across technologies.",
    finding = sprintf("EVs take the largest spending share in %d of 11 economies; solar in %d.", sum(tapply(seq_len(nrow(fs)), fs$country, function(i) fs$tech[i][which.max(fs$share[i])]) == "Electric Vehicles"),
                      sum(tapply(seq_len(nrow(fs)), fs$country, function(i) fs$tech[i][which.max(fs$share[i])]) == "Solar")),
    coverage = "11 major economies x 7 technologies", vintage = "IPS 0.9.0; ledgers 2021-25", publication = FALSE, variant_of = "05G_portfolio_similarity",
    caveats = c("Spending shares depend heavily on deployment subsidies (EV purchase, solar tax credits)."),
    headline = "Policy design is spread evenly; money goes to deployment-heavy technologies"))
