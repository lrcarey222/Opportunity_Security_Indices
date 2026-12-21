# Chart family 5: sensitivity summary (no charts). Writes data/processed/05_industrial_policy/sensitivity_summary.csv:
# does a reasonable alternative definition change the findings? Reads the processed tables of scripts/50-57.
# Usage: Rscript scripts/58_policy_sensitivity.R
source(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])), "lib_render.R"))
source(yir_path("R", "policy_data.R"))
FAMD <- "05_industrial_policy"
rp <- function(...) utils::read.csv(yir_processed(FAMD, ...), stringsAsFactors = FALSE)
ct <- rp("country_tech.csv"); vv <- rp("ips_variants", "variant_cell_scores.csv"); cors <- rp("correlations_spending_strength.csv")
TECH7 <- c("Batteries", "Solar", "Electric Grid", "Nuclear", "Wind", "Electric Vehicles", "Green Hydrogen")
c7 <- ct[ct$tech %in% TECH7 & ct$country != "EU", ]
cm <- function(col) tapply(c7[[col]], c7$country, mean)
rk <- function(a, b) suppressWarnings(stats::cor(a, b[names(a)], method = "spearman", use = "complete.obs"))
vmean <- function(v) { x <- vv[vv$variant == v & vv$tech %in% TECH7, ]; tapply(x$strength, x$country, mean) }
base <- cm("strength")
top3 <- function(m) paste(names(sort(m, decreasing = TRUE))[1:3], collapse = ", ")
cr <- function(x, y = "strength") cors$r[cors$group == "All pairs" & cors$x == x & cors$y == y]
row <- function(check, alternative, metric, value, changes) data.frame(check = check, alternative = alternative, metric = metric, value = value, changes_finding = changes)
it <- ct[ct$country == "ITA" & ct$tech == "Solar", ]
out <- rbind(
  row("Tech aggregation of strength", "need-weighted mean of stages", "Spearman of country means vs plain mean", rk(base, cm("strength_needw")), "no"),
  row("Tech aggregation of strength", "best stage (max)", "Spearman of country means vs plain mean", rk(base, cm("strength_max")), "no"),
  row("Tech aggregation of strength", "need-weighted / max", "Top 3 countries (mean | need-weighted | max)", NA, paste(top3(base), "|", top3(cm("strength_needw")), "|", top3(cm("strength_max")))),
  row("Expenditure-independent strength", "money-ratio materiality evidence removed", "Spearman of country means vs published", rk(base, vmean("money_free")), "no"),
  row("Expenditure-independent strength", "money-ratio materiality evidence removed", "Mean |change| in cell strength", mean(abs(vv$strength[vv$variant == "money_free"] - vv$strength[vv$variant == "baseline"])), "no"),
  row("Enacted only", "announced / signed / proposed records dropped", "Spearman of country means vs published", rk(base, vmean("enacted_only")), "no"),
  row("Enacted only", "announced / signed / proposed records dropped", "Mean change in country mean strength", mean(vmean("enacted_only") - vmean("baseline")), "no"),
  row("Spending measure", "% of GDP instead of 2024 USD", "Spearman spending-strength, all pairs (USD)", cr("fiscal_usd2024"), "no"),
  row("Spending measure", "% of GDP", "Spearman spending-strength, all pairs", cr("fiscal_pct_gdp"), "weaker, same sign"),
  row("Spending measure", "manufacturing support per $100 trade", "Spearman spending-strength", cr("fiscal_manuf_per_100_trade"), "weaker, same sign"),
  row("Spending measure", "deployment spending only", "Spearman spending-strength", cr("fiscal_deploy_usd2024"), "see value"),
  row("Spending measure", "producing-stage spending only", "Spearman spending-strength", cr("fiscal_manuf_usd2024"), "see value"),
  row("Spending measure", "excluding RD&D", "Spearman spending-strength", cr("fiscal_nonrdd_usd2024"), "see value"),
  row("Strength measure", "need-weighted strength", "Spearman spending-strength", cr("fiscal_usd2024", "strength_needw"), "see value"),
  row("Strength measure", "expenditure-independent strength", "Spearman spending-strength", cr("fiscal_usd2024", "strength_money_free"), "no"),
  row("Strength measure", "IPS support intensity (0.9.0) instead of strength", "Spearman spending-intensity", cr("fiscal_usd2024", "intensity"), "stronger"),
  row("Italy Superbonus", "ledger as filed (Superbonus in Solar | Deployment)", "Italy solar spending, USD bn a year (adjusted -> as filed)", NA,
      sprintf("%.1f -> %.1f: as filed Italy solar would be the largest bubble in the matrix", it$fiscal_usd2024 / 1e9, it$fiscal_usd2024_as_filed / 1e9)))
pf <- yir_processed(FAMD, "portfolio_similarity_summary.csv"); if (file.exists(pf)) { s <- utils::read.csv(pf)
  out <- rbind(out, row("Portfolio similarity", s$measure, "Mean pairwise similarity", s$mean_offdiag, c("primary", "inflated by common baseline", "lower at stage level"))) }
cf <- yir_processed(FAMD, "capability_vs_strength_country_tech.csv"); if (file.exists(cf)) {
  a <- utils::read.csv(cf); out <- rbind(out, row("Capability measure", "within-sample rank (primary)", "Spearman capability-strength (pairs)", pol_cor(a$cp_pct, a$strength)[["r"]], "primary")) }
utils::write.csv(out, yir_processed(FAMD, "sensitivity_summary.csv"), row.names = FALSE)
print(out, right = FALSE)
