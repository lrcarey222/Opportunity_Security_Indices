# Chart: energy and minerals industrial support relative to GDP, United States, Australia, Japan and Korea, 2021-2025
# (subsidy value; R/aus_subsidies/as_compare.R sets the common basis).
#
# Inputs: the US federal spending tracker outputs (file_b_lines.csv, tax_expenditures.csv; scripts/48), the Australian,
# Japanese and Korean ledger records (scripts/51, scripts/52), the FRED exchange rates those builds saved, and IMF WEO
# nominal GDP in USD (NGDPD, DataMapper API; downloaded to <out>/imf_ngdpd.json when missing).
# Outputs to <out>/: subsidy_gdp_comparison.csv (the chart's data) and subsidy_gdp_comparison.png.
#
# US notes: obligations exclude Treasury accounts (020-; elective-pay credits are in the tax-expenditure outlays) and
# count loan programme accounts at their obligated subsidy cost; tax expenditures are each Treasury edition's first-year
# estimate (revenue loss + outlays) by fiscal year, without consumer purchase credits (25D residential energy property;
# 30D / 25E / 45W clean vehicles). US years are fiscal years.
#
# Usage:   Rscript scripts/53_chart_subsidy_gdp.R
# Environment: OPSI_FS_OUT_DIR (default data/processed/federal_spending), OPSI_SUBSIDY_CHART_DIR (default data/processed/subsidy_comparison)

repo_root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  starts <- c(if (length(fa)) dirname(sub("^--file=", "", fa[1])), getwd())
  for (start in starts) {
    d <- normalizePath(start, winslash = "/", mustWork = FALSE)
    repeat {
      if (dir.exists(file.path(d, "config", "aus_subsidies"))) return(d)
      if (dirname(d) == d) break
      d <- dirname(d)
    }
  }
  stop("Cannot find the repo root (a folder holding config/aus_subsidies).")
})
source(file.path(repo_root, "R", "aus_subsidies", "as_compare.R"))
library(ggplot2)
p <- function(...) file.path(repo_root, ...)
fs_dir <- Sys.getenv("OPSI_FS_OUT_DIR", p("data", "processed", "federal_spending"))
out_dir <- Sys.getenv("OPSI_SUBSIDY_CHART_DIR", p("data", "processed", "subsidy_comparison"))
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
rd <- function(f) utils::read.csv(f, colClasses = "character", check.names = FALSE, na.strings = character(0))
num <- function(x) { v <- suppressWarnings(as.numeric(x)); v[is.na(v)] <- 0; v }
years <- 2021:2025
fred <- function(f) { d <- rd(f); data.frame(year = as.integer(substr(d[[1]], 1, 4)), v = suppressWarnings(as.numeric(d[[2]]))) }
rate <- function(tab, y) { tab <- tab[!is.na(tab$v), ]; vapply(y, function(yy) tab$v[which.max(ifelse(tab$year <= yy, tab$year, -Inf))], numeric(1)) }

# United States.
b <- rd(file.path(fs_dir, "file_b_lines.csv"))
b <- b[as.logical(b$counts_as_support) & !startsWith(b$federal_account_symbol, "020-"), , drop = FALSE]
us_b <- data.frame(year = as.integer(b$fiscal_year), scope = b$scope, archetype = b$archetype, stage = b$stage,
                   type = as_support_type("", b$archetype), usd = num(b$obligations))
te <- rd(file.path(fs_dir, "tax_expenditures.csv"))
te <- te[te$first_year == "TRUE" & !grepl("^25D$|30D", te$provision), , drop = FALSE]
us_t <- data.frame(year = as.integer(te$fiscal_year), scope = te$scope, archetype = te$archetype, stage = te$stage, type = "Tax credits", usd = num(te$amount))
tot <- as_country_totals(rbind(us_b, us_t), "United States", years)

# Australia, Japan, Korea (ledger records, local currency -> nominal USD at the annual rate).
ledger <- function(country, records, lcu_col, fx, invert) {
  r <- rd(records)
  if (!is.null(r$foreign_asset)) r <- r[r$foreign_asset != "TRUE", , drop = FALSE]
  y <- as.integer(r$year); usd_per <- rate(fx, y); if (invert) usd_per <- 1 / usd_per
  data.frame(year = y, scope = r$scope, archetype = r$archetype, stage = r$stage, type = as_support_type(r$instrument, r$archetype),
             usd = num(r[[lcu_col]]) * usd_per)
}
tot <- rbind(tot,
  as_country_totals(ledger("Australia", p("data", "processed", "aus_subsidies", "aus_subsidy_records.csv"), "subsidy_aud",
                           fred(p("data", "raw", "aus_subsidies", "fred_AEXUSAL.csv")), FALSE), "Australia", years),
  as_country_totals(ledger("Japan", p("data", "processed", "jpn_subsidies", "jpn_subsidy_records.csv"), "subsidy_jpy",
                           fred(p("data", "raw", "jpn_subsidies", "fred_AEXJPUS.csv")), TRUE), "Japan", years),
  as_country_totals(ledger("Korea", p("data", "processed", "kor_subsidies", "kor_subsidy_records.csv"), "subsidy_krw",
                           fred(p("data", "raw", "kor_subsidies", "fred_AEXKOUS.csv")), TRUE), "Korea", years))

# GDP (IMF WEO, USD bn).
gf <- file.path(out_dir, "imf_ngdpd.json")
if (!file.exists(gf)) curl::curl_download("https://www.imf.org/external/datamapper/api/v1/NGDPD/USA/AUS/JPN/KOR", gf, handle = curl::new_handle(useragent = "curl/8.0"))
gj <- jsonlite::fromJSON(gf)$values$NGDPD
iso <- c("United States" = "USA", Australia = "AUS", Japan = "JPN", Korea = "KOR")
gdp <- do.call(rbind, lapply(names(iso), function(cn) { v <- gj[[iso[[cn]]]]; data.frame(country = cn, year = as.integer(names(v)), gdp_usd = 1e9 * unlist(v)) }))
res <- as_share_of_gdp(tot, gdp, years)
utils::write.csv(res, file.path(out_dir, "subsidy_gdp_comparison.csv"), row.names = FALSE)

# Chart: horizontal stacked bars, one panel per measure (each panel its own axis), countries ordered by total support.
types <- c("Grants", "Tax credits", "Loans and equity (subsidy value)")
pal <- c("Grants" = "#2a78d6", "Tax credits" = "#eb6834", "Loans and equity (subsidy value)" = "#1baf7a")   # categorical slots 1-3 (validated)
res$type <- factor(res$type, levels = rev(types))
ord <- names(sort(tapply(res$pct_gdp[res$measure == unique(res$measure)[1]], res$country[res$measure == unique(res$measure)[1]], sum)))
res$country <- factor(res$country, levels = ord)
res$measure <- factor(res$measure, levels = c("All energy and minerals industrial support", "Manufacturing (refining, components, assembly)"))
lab <- stats::aggregate(pct_gdp ~ country + measure, data = res, FUN = sum)
lab$text <- sprintf("%.3f%%", lab$pct_gdp)
g <- ggplot(res, aes(x = pct_gdp, y = country, fill = type)) +
  geom_col(width = 0.62, colour = "#fcfcfb", linewidth = 0.6) +
  geom_text(data = lab, aes(x = pct_gdp, y = country, label = text), inherit.aes = FALSE, hjust = -0.15, size = 3.4, colour = "#0b0b0b") +
  facet_wrap(~measure, ncol = 2, scales = "free_x") +
  scale_x_continuous(labels = function(x) paste0(format(x, drop0trailing = TRUE, trim = TRUE), "%"), expand = expansion(mult = c(0, 0.22))) +
  scale_fill_manual(values = pal, breaks = types, name = NULL) +
  labs(title = "Energy and minerals industrial support relative to GDP, 2021-2025",
       subtitle = "Annual average subsidy value as a share of GDP: grants and tax credits in full, loans and equity at their below-market value",
       x = NULL, y = NULL,
       caption = paste("Domestic national support only; R&D, consumer purchase incentives and assets abroad excluded.",
                       "US: federal obligations and Treasury tax-expenditure estimates by fiscal year (revenue estimates lag production, so US manufacturing credits are likely understated).",
                       "Japan: METI certified maximums, mostly not yet paid. Australia: includes CEFC's expected concessional charge on Marinus Link (2025). Korea: battery share of the tax credit is estimated.",
                       "Sources: USAspending, Treasury OTA, GrantConnect, ARENA, EFA/NAIF/NRFC/CEFC, METI/NEDO/SII, NABO/KEXIM, IMF WEO; method after MIT CEEPR RC-2026-10.", sep = "\n")) +
  theme_minimal(base_size = 11) +
  theme(plot.background = element_rect(fill = "#fcfcfb", colour = NA), panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
        panel.grid.major.x = element_line(colour = "#e4e3df", linewidth = 0.3), legend.position = "top", legend.justification = "left",
        strip.text = element_text(face = "bold", hjust = 0, colour = "#0b0b0b"), axis.text = element_text(colour = "#52514e"),
        plot.title = element_text(face = "bold", colour = "#0b0b0b"), plot.subtitle = element_text(colour = "#52514e", size = 9.5),
        plot.caption = element_text(colour = "#52514e", hjust = 0, size = 7.5), plot.title.position = "plot", plot.caption.position = "plot",
        panel.spacing.x = unit(1.4, "lines"))
ragg::agg_png(file.path(out_dir, "subsidy_gdp_comparison.png"), width = 11.5, height = 5.7, units = "in", res = 200)
print(g); grDevices::dev.off()
print(lab[order(lab$measure, -lab$pct_gdp), c("measure", "country", "pct_gdp")], row.names = FALSE)
message("Chart and data in ", out_dir)
