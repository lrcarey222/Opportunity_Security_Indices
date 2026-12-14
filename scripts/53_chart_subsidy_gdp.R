# Chart and QC tables: energy and minerals industrial policy support relative to GDP, United States, Australia, Japan
# and Korea, 2021-2025, on the NEIS policy-framework coverage (R/aus_subsidies/as_compare.R).
#
# Inputs
#   US federal spending tracker outputs (file_b_lines.csv, tax_expenditures.csv; scripts/48)
#   Australian, Japanese and Korean ledger records (scripts/51, scripts/52) and the FRED rates those builds saved
#   IEA public energy RD&D in national currency (<out>/iea_rdd_lcu.csv; scripts/54)
#   demand-side purchase and deployment incentives for AUS, JPN, KOR (data/reference/demand_side/demand_side.csv; optional)
#   IMF WEO nominal GDP in USD (NGDPD) and OECD GBARD energy R&D budgets (downloaded to <out>/ when missing)
# RD&D: IEA public RD&D for Australia, Japan and Korea (the ledgers' own R&D and demonstration rows are then left out
# of the totals, to avoid counting them twice), plus Japan's Green Innovation Fund (not in the IEA series: its theme
# ceilings spread evenly over FY2021-FY2030); for the US, which the IEA has not covered since 2015, the tracker's R&D
# and demonstration obligations.
# US: obligations exclude Treasury accounts (020-; elective-pay credits sit in the tax-expenditure outlays); tax
# expenditures are each Treasury edition's first-year estimate by fiscal year; consumer credits (25D, 30D / 25E / 45W)
# count as purchase and deployment incentives.
# Outputs to <out>/: subsidy_gdp_comparison.csv/.png, qc_ceepr_overlap.csv, qc_rdd_vs_gbard.csv.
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
rate_fn <- function(tab, invert) { force(tab); force(invert); function(y) {   # force(): closures made in a loop must not share the last value
  tab <- tab[!is.na(tab$v), ]
  r <- vapply(y, function(yy) tab$v[which.max(ifelse(tab$year <= yy, tab$year, -Inf))], numeric(1))
  if (invert) 1 / r else r
} }
# Countries: the US tracker plus every country ledger built so far (Australia's own build, then scripts/52 countries).
names_all <- c(USA = "United States", AUS = "Australia", JPN = "Japan", KOR = "Korea", CAN = "Canada", DEU = "Germany", FRA = "France",
               ITA = "Italy", GBR = "United Kingdom", IND = "India", BRA = "Brazil", ARG = "Argentina", MEX = "Mexico", IDN = "Indonesia",
               SAU = "Saudi Arabia", ZAF = "South Africa", TUR = "Turkiye", EU = "European Union", CHN = "China")
cur <- rd(p("config", "subsidy_currencies.csv")); fxs <- rd(p("config", "fx_series.csv"))
cur <- rbind(data.frame(iso = "aus", currency = "AUD"), cur)
built <- cur[file.exists(p("data", "processed", paste0(cur$iso, "_subsidies"), paste0(cur$iso, "_subsidy_records.csv"))), ]
usd_per <- list()
for (k in seq_len(nrow(built))) {   # USD per local currency unit, from the FRED file that country's build saved
  if (built$currency[k] == "USD") { usd_per[[toupper(built$iso[k])]] <- function(y) rep(1, length(y)); next }   # US subnational ledger
  x <- fxs[fxs$currency == built$currency[k], ]
  usd_per[[toupper(built$iso[k])]] <- rate_fn(fred(p("data", "raw", paste0(built$iso[k], "_subsidies"), paste0("fred_", x$fred_series, ".csv"))), x$quote == "lcu_per_usd")
}
# Subnational ledgers (iso "<parent>_sub", e.g. chn_sub) are not bars of their own: each adds a "<country> incl.
# subnational" bar (national plus provincial and local support) next to the national one.
is_sub <- grepl("_sub$", built$iso)
countries <- names_all[c("USA", toupper(built$iso[!is_sub]))]
partial_sub <- c("BRA_SUB", "IND_SUB", "DEU_SUB")   # subnational ledgers missing most states' data: labelled partial on the chart
for (s in toupper(built$iso[is_sub])) countries[[s]] <- paste0(names_all[[sub("_SUB$", "", s)]], " incl. subnational", if (s %in% partial_sub) " (partial)" else "")

# United States.
b <- rd(file.path(fs_dir, "file_b_lines.csv"))
b <- b[as.logical(b$counts_as_support) & !startsWith(b$federal_account_symbol, "020-"), , drop = FALSE]
us <- data.frame(year = as.integer(b$fiscal_year), scope = b$scope, archetype = b$archetype, stage = b$stage,
                 type = as_segment_type(as_support_type("", b$archetype), b$tech), usd = num(b$obligations))
te <- rd(file.path(fs_dir, "tax_expenditures.csv")); te <- te[te$first_year == "TRUE", , drop = FALSE]
us <- rbind(us, data.frame(year = as.integer(te$fiscal_year), scope = te$scope, archetype = te$archetype, stage = te$stage,
                           type = as_segment_type(ifelse(grepl("^25D$|30D", te$provision), "Purchase and deployment incentives", "Tax credits"), te$tech),
                           usd = num(te$amount)))
rows <- list(USA = us)

# Country ledgers (assets abroad kept: export finance and overseas equity are NEIS instruments, at subsidy value).
# RD&D: where the IEA reports the country, its public RD&D replaces the ledger's own R&D and demonstration rows;
# otherwise the ledger rows stay. Rows flagged demand_side count as purchase and deployment incentives. Support to oil,
# gas and coal (other than RD&D) is its own segment, fossil fuel producer support.
iea <- rd(file.path(out_dir, "iea_rdd_lcu.csv"))
ledger <- function(iso) {
  lc <- tolower(built$currency[toupper(built$iso) == iso])
  r <- rd(p("data", "processed", paste0(tolower(iso), "_subsidies"), paste0(tolower(iso), "_subsidy_records.csv"))); y <- as.integer(r$year)
  dem <- if (is.null(r$demand_side)) rep(FALSE, nrow(r)) else r$demand_side == "TRUE"
  d <- data.frame(year = y, scope = r$scope, archetype = r$archetype, stage = r$stage,
                  type = as_segment_type(ifelse(dem, "Purchase and deployment incentives", as_support_type(r$instrument, r$archetype)), r$tech),
                  usd = num(r[[paste0("subsidy_", lc)]]) * usd_per[[iso]](y), program = r$program)
  # The EU keeps its own Horizon rows: the IEA European Commission series more than doubles after 2020 and appears to
  # include demonstration programmes (Innovation Fund) that the EU ledger counts as grants (qc_rdd_vs_gbard-style check in docs).
  has_iea <- any(iea$iso3 == iso & iea$tech == "TOTAL") && iso != "EU"
  if (!has_iea) return(d[, 1:6])
  gi <- d[grepl("グリーンイノベーション", d$program), , drop = FALSE]
  d <- d[d$type != "RD&D", , drop = FALSE]
  out <- rbind(d[, 1:6], as_iea_rdd_rows(iea, iso, usd_per[[iso]]))
  if (nrow(gi)) {   # Japan's Green Innovation Fund: theme ceilings (JPY) spread over FY2021-FY2030, converted each year
    jpy <- sum(num(r[[paste0("subsidy_", lc)]])[grepl("グリーンイノベーション", r$program)]); spread <- as_spread_fund(jpy, 2021:2030)
    out <- rbind(out, data.frame(year = spread$year, scope = "in", archetype = "rd_grant_mission", stage = "All", type = "RD&D",
                                 usd = spread$usd * usd_per[[iso]](spread$year)))
  }
  out
}
for (iso in toupper(built$iso[!is_sub])) rows[[iso]] <- ledger(iso)

# Demand-side purchase and deployment incentives (curated national budget lines; loans are left out: no subsidy value).
ds_f <- p("data", "reference", "demand_side", "demand_side.csv")
if (file.exists(ds_f)) {
  ds <- rd(ds_f); ds <- ds[ds$instrument %in% c("grant", "tax_expenditure") & ds$country %in% names(usd_per), , drop = FALSE]
  # Overlaps with the ledgers: Japan's grid-battery grants are in its ledger (SII grant decisions); Korea's legacy
  # feed-in tariff is in its ledger for 2019-2023 (OECD QuIS).
  ds <- ds[!(ds$country == "JPN" & ds$technology == "grid batteries") &
             !(ds$country == "KOR" & grepl("feed-in", ds$program, ignore.case = TRUE) & as.integer(ds$calendar_year_assigned) <= 2023), , drop = FALSE]
  for (iso in unique(ds$country)) {
    x <- ds[ds$country == iso, , drop = FALSE]; y <- as.integer(x$calendar_year_assigned)
    rows[[iso]] <- rbind(rows[[iso]], data.frame(year = y, scope = "in", archetype = "capital_grant", stage = "Deployment",
                                                 type = "Purchase and deployment incentives", usd = num(x$amount_lcu) * usd_per[[iso]](y)))
  }
} else message("No demand-side file (", ds_f, "): purchase incentives counted for the US only.")
for (iso in toupper(built$iso[is_sub])) rows[[iso]] <- rbind(rows[[sub("_SUB$", "", iso)]], ledger(iso))   # national (incl. demand side) + subnational
tot <- do.call(rbind, lapply(names(rows), function(iso) as_country_totals(rows[[iso]], countries[[iso]], years)))

# GDP (IMF WEO, USD bn).
gf <- file.path(out_dir, "imf_ngdpd.json")
if (!file.exists(gf)) curl::curl_download("https://www.imf.org/external/datamapper/api/v1/NGDPD", gf, handle = curl::new_handle(useragent = "curl/8.0"))
gj <- jsonlite::fromJSON(gf)$values$NGDPD
gdp_iso <- sub("_SUB$", "", names(countries))
if (any(!gdp_iso %in% names(gj))) stop("IMF GDP missing for ", paste(setdiff(gdp_iso, names(gj)), collapse = ", "), "; delete ", gf, " to refetch")
gdp <- do.call(rbind, lapply(names(countries), function(iso) { v <- gj[[sub("_SUB$", "", iso)]]; data.frame(country = countries[[iso]], year = as.integer(names(v)), gdp_usd = 1e9 * unlist(v)) }))
res <- as_share_of_gdp(tot, gdp, years)
utils::write.csv(res, file.path(out_dir, "subsidy_gdp_comparison.csv"), row.names = FALSE)
# The same totals year by year (2016-2025), each over that year's GDP: the time-series view (scripts/58). Early years are
# thinner in most ledgers (research centred on 2018 onward), so read levels before 2018 with care.
ts_years <- 2016:2025
by_year <- do.call(rbind, lapply(ts_years, function(y) {
  t1 <- do.call(rbind, lapply(names(rows), function(iso) as_country_totals(rows[[iso]], countries[[iso]], y)))
  if (is.null(t1) || !nrow(t1)) return(NULL)
  t1$year <- y; t1$pct_gdp <- 100 * t1$usd / gdp$gdp_usd[match(paste(t1$country, y), paste(gdp$country, gdp$year))]
  t1
}))
utils::write.csv(by_year, file.path(out_dir, "subsidy_gdp_by_year.csv"), row.names = FALSE)

# QC 1: RD&D against OECD GBARD energy R&D budgets (national currency; GBARD has no demonstration and a wider energy scope).
gb_f <- file.path(out_dir, "oecd_gbard_energy.csv")
if (!file.exists(gb_f)) curl::curl_download("https://sdmx.oecd.org/public/rest/data/OECD.STI.STP,DSD_RDS_GOV@DF_GBARD_NABS07,/all?format=csvfilewithlabels&startPeriod=2018",
                                            gb_f, handle = curl::new_handle(useragent = "curl/8.0"))
gb <- rd(gb_f)
gb <- gb[gb$REF_AREA %in% names(countries) & grepl("^Energy$", gb[["Socio-economic objectives"]]) & grepl("^National", gb[["Unit of measure"]]) &
           grepl("^Current", gb[["Price base"]]) & gb[["Funding mode"]] == "Total" & nzchar(gb$OBS_VALUE), , drop = FALSE]
qc_rdd <- data.frame(iso3 = gb$REF_AREA, year = as.integer(gb$TIME_PERIOD), gbard_lcu_bn = num(gb$OBS_VALUE) * 10^(num(gb$UNIT_MULT) - 9))
ie <- iea[iea$tech == "TOTAL", ]; qc_rdd$iea_rdd_lcu_bn <- num(ie$lcu_m)[match(paste(qc_rdd$iso3, qc_rdd$year), paste(ie$iso3, ie$year))] / 1e3
qc_rdd <- qc_rdd[qc_rdd$year %in% years, ]
utils::write.csv(qc_rdd[order(qc_rdd$iso3, qc_rdd$year), ], file.path(out_dir, "qc_rdd_vs_gbard.csv"), row.names = FALSE)

# QC 2: CEEPR RC-2026-10 on the overlap (battery, EV, rare-earth and wind manufacturing, 2018-2025, 2024 USD).
cim_aus <- rd(p("data", "processed", "aus_subsidies", "aus_subsidy_cim.csv"))
core <- c("battery", "ev", "rare_earth", "wind")
qc_ceepr <- data.frame(
  country = c("Australia", "Australia", "United States"),
  item = c("Rare earths", "All four groups", "All four groups (US: Treasury estimates by fiscal year, nominal)"),
  ledger_usd_m = c(sum(num(cim_aus$subsidy_usd2024)[cim_aus$cim_group == "rare_earth"]) / 1e6, sum(num(cim_aus$subsidy_usd2024)[cim_aus$cim_group %in% core]) / 1e6,
                   NA_real_),   # filled below from the US tracker
  ceepr_usd_m = c(91, 135, 26700),
  note = c("CEEPR: USD 91m", "CEEPR: about USD 0.1bn; with grants at 78% and financing of about USD 30m this implies about USD 135m",
           "Computed below from the US tracker"))
us_mfg <- rbind(data.frame(year = as.integer(b$fiscal_year), tech = b$tech, stage = b$stage, archetype = b$archetype, usd = num(b$obligations)),
                data.frame(year = as.integer(te$fiscal_year), tech = te$tech, stage = te$stage, archetype = te$archetype, usd = num(te$amount)))
us_mfg <- us_mfg[us_mfg$year %in% 2018:2025 & us_mfg$stage %in% AS_MANUFACTURING_STAGES & us_mfg$tech %in% c("Batteries", "Electric Vehicles", "Wind") &
                   !(us_mfg$archetype %in% c(AS_RDD_ARCHETYPES, AS_DROP_ARCHETYPES)), ]
qc_ceepr$ledger_usd_m[3] <- sum(us_mfg$usd) / 1e6
qc_ceepr$note[3] <- "US tracker: battery, EV and wind manufacturing cells (rare earths sit in other cells); CEEPR estimates credits from production, Treasury from claims"
cim_can_f <- p("data", "processed", "can_subsidies", "can_subsidy_cim.csv")
if (file.exists(cim_can_f)) {
  cc <- rd(cim_can_f)
  qc_ceepr <- rbind(qc_ceepr, data.frame(country = "Canada", item = "All four groups", ledger_usd_m = sum(num(cc$subsidy_usd2024)[cc$cim_group %in% core]) / 1e6,
                                         ceepr_usd_m = 2600, note = "CEEPR: USD 2.6bn, grants 87%, production contracts paid about USD 30m"))
}
cim_chn_f <- p("data", "processed", "chn_subsidies", "chn_subsidy_cim.csv")
if (file.exists(cim_chn_f)) {   # CEEPR's China total rests on below-market equity and firm-level (largely local) grants
  cc <- if (file.size(cim_chn_f) > 20) rd(cim_chn_f) else data.frame(subsidy_usd2024 = character(), cim_group = character())   # no rows in scope
  qc_ceepr <- rbind(qc_ceepr, data.frame(country = "China", item = "All four groups (central government only)",
                                         ledger_usd_m = sum(num(cc$subsidy_usd2024)[cc$cim_group %in% core]) / 1e6, ceepr_usd_m = 119700,
                                         note = "CEEPR: USD 119.7bn 2018-2025 (EV about 70, batteries about 32, wind 14, rare earths 3.9), mostly below-market equity and local grants outside central scope"))
}
cim_sub_f <- p("data", "processed", "chn_sub_subsidies", "chn_sub_subsidy_cim.csv")
if (file.exists(cim_chn_f) && file.exists(cim_sub_f)) {   # central + provincial/local, firm-reported grants as the backbone
  cs <- rd(cim_sub_f)
  for (g in c(core, "all")) {
    k <- if (g == "all") core else g
    v <- (sum(num(cc$subsidy_usd2024)[cc$cim_group %in% k]) + sum(num(cs$subsidy_usd2024)[cs$cim_group %in% k])) / 1e6
    qc_ceepr <- rbind(qc_ceepr, data.frame(country = "China incl. subnational", item = if (g == "all") "All four groups" else g, ledger_usd_m = v,
                                           ceepr_usd_m = c(battery = 31600, ev = 70300, rare_earth = 3850, wind = 14000, all = 119700)[[g]],
                                           note = "Ledger: firm-reported grants of 42 listed firms, local equity at a below-market element, local programmes; CEEPR adds SOE-carmaker equity shortfalls, tax and loan benefits, and extrapolates to unlisted firms"))
  }
}
utils::write.csv(qc_ceepr, file.path(out_dir, "qc_ceepr_overlap.csv"), row.names = FALSE)

# Chart: horizontal stacked bars, one panel per supply-chain stage group (each panel its own axis; the four add up to the
# total), countries ordered by net support (total excluding the set-aside segments). Country labels carry the net total.
pal <- c("RD&D" = "#2a78d6", "Grants" = "#eb6834", "Tax credits" = "#1baf7a", "Purchase and deployment incentives" = "#eda100",
         "Loans and equity (subsidy value)" = "#e87ba4", "Non-EV vehicles and transport" = "#aab4be",
         "Fossil fuel producer support" = "#5f5a54")   # slots 1-5 + two neutrals for the set-aside segments
res$type <- factor(res$type, levels = rev(AS_SUPPORT_TYPES))
k1 <- !(res$type %in% AS_SET_ASIDE_TYPES)   # sort by net support across all panels (set-aside segments excluded)
net_tot <- tapply(res$pct_gdp[k1], res$country[k1], sum)
ord <- names(sort(net_tot))
res$country <- factor(res$country, levels = ord, labels = sprintf("%s (%.2f%% net)", ord, net_tot[ord]))
res$measure <- factor(res$measure, levels = AS_STAGE_PANELS)
lab <- stats::aggregate(pct_gdp ~ country + measure, data = res, FUN = sum)
lab$text <- sprintf("%.3f%%", lab$pct_gdp)
# Bars that are at least a quarter set-aside support also show the net value (Mexico: Pemex; South Africa: APDP and Eskom).
fos <- stats::aggregate(pct_gdp ~ country + measure, data = res[res$type %in% AS_SET_ASIDE_TYPES, , drop = FALSE], FUN = sum)
fk <- match(paste(lab$country, lab$measure), paste(fos$country, fos$measure)); fv <- ifelse(is.na(fk), 0, fos$pct_gdp[fk])
big <- fv >= 0.25 * lab$pct_gdp & fv > 0 & lab$pct_gdp >= 0.0005   # skip bars that round to 0.000%
ex <- lab$pct_gdp - fv
fo <- stats::aggregate(pct_gdp ~ country + measure, data = res[res$type == "Fossil fuel producer support", , drop = FALSE], FUN = sum)
fo_v <- fo$pct_gdp[match(paste(lab$country, lab$measure), paste(fo$country, fo$measure))]; fo_v[is.na(fo_v)] <- 0
lab$text[big] <- ifelse(ex[big] < 0.0005, paste0(lab$text[big], ifelse(fo_v[big] >= fv[big] - 0.0005, ", all fossil", ", all set aside")),
                        sprintf("%s (%.3f%% net)", lab$text[big], ex[big]))
# Outliers (Italy's Superbonus): a bar above 2x the second-highest total in its panel is drawn to 1.5x that total with its
# segments scaled in proportion; the label keeps the full value and says the bar is truncated.
res$draw <- res$pct_gdp
for (m in levels(res$measure)) {
  tl <- lab[lab$measure == m, ]; srt <- sort(tl$pct_gdp, decreasing = TRUE)
  if (length(srt) < 2) next
  if (srt[1] <= 2 * srt[2]) next
  cap <- 1.5 * srt[2]
  for (cn in as.character(tl$country[tl$pct_gdp > cap])) {
    k <- res$measure == m & res$country == cn; res$draw[k] <- res$pct_gdp[k] * cap / sum(res$pct_gdp[k])
    j <- lab$measure == m & lab$country == cn; lab$text[j] <- paste0(lab$text[j], " ▸ axis cut"); lab$pct_gdp[j] <- cap
  }
}
g <- ggplot(res, aes(x = draw, y = country, fill = type)) +
  geom_col(width = 0.62, colour = "#fcfcfb", linewidth = 0.6) +
  geom_text(data = lab, aes(x = pct_gdp, y = country, label = paste0("  ", text)), inherit.aes = FALSE, hjust = 0, size = 3.4, colour = "#0b0b0b") +
  facet_wrap(~measure, ncol = 2, scales = "free_x", drop = FALSE) +
  scale_x_continuous(labels = function(x) paste0(format(x, drop0trailing = TRUE, trim = TRUE), "%"), expand = expansion(mult = c(0, 0.5))) +
  scale_fill_manual(values = pal, breaks = AS_SUPPORT_TYPES, name = NULL) +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
  labs(title = "Energy and minerals industrial policy support relative to GDP, by supply-chain stage, 2021-2025",
       subtitle = "Annual average as a share of GDP, at subsidy value: RD&D, grants (incl. production payments), tax credits and purchase incentives in full; loans and equity at their below-market value",
       x = NULL, y = NULL,
       caption = paste("National government (European Union: EU budget, EU funds and the EIB Group, as a share of EU-27 GDP; RRF energy spending in Germany, France and Italy sits in their bars, not twice).",
                       "\"incl. subnational\" bars add provincial, state and local support. China: grants reported by 42 listed firms, local tax shares, local SOE equity, local programmes. US: state and local megadeal packages, state tax expenditures,",
                       "Texas Chapter 313 abatements, state EV rebates. Canada: provincial battery-deal shares, Investissement Quebec, Alberta TIER and fossil support, provincial EV rebates.",
                       "Brazil (partial): Rio Grande do Sul ICMS breaks, state-bank loans, Sao Paulo and Federal District EV vehicle-tax relief; other states' data unpublished. India (partial): modelled state EV road-tax waivers, Delhi and Odisha EV incentives.",
                       "Germany (partial): Laender 30% IPCEI shares, steel co-funding, Northvolt bond half-loss, Laender awards of EUR 10m+ and main storage and charging programmes; smaller Laender schemes incomplete. Australia: state energy-company capital at below-market ratios, Victoria Solar Homes, state hydrogen and minerals funds, Whyalla state share.",
                       "NEIS policy-framework coverage (all fiscal instruments, technologies and stages; consumer energy-price relief excluded). The four panels add up to the total.",
                       "RD&D (IEA budgets carry no stage) and support filed to a technology as a whole (cross-cutting energy, bioenergy, industrial decarbonisation) sit in the fourth panel.",
                       "Set aside as their own segments (any instrument except RD&D): fossil fuel producer support (oil, gas and coal: Pemex, REPETRO, Trans Mountain, Eskom's coal share)",
                       "and non-EV vehicles and transport (South Africa's APDP, Brazil's automotive regimes). Net = total excluding both; countries are sorted by net support (shown with each name).",
                       "RD&D: IEA public energy RD&D where the IEA reports the country (plus Japan's Green Innovation Fund), else the ledger's R&D; US federal R&D and demonstration obligations. GDP: IMF WEO.",
                       "Country notes (certified maximums, forward estimates, Trans Mountain, Germany's EEG budget transfers) and sources: docs/subsidy-comparison-methodology.md and each country's ledger doc.", sep = "\n")) +
  theme_minimal(base_size = 11) +
  theme(plot.background = element_rect(fill = "#fcfcfb", colour = NA), panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
        panel.grid.major.x = element_line(colour = "#e4e3df", linewidth = 0.3), legend.position = "top", legend.justification = "left",
        strip.text = element_text(face = "bold", hjust = 0, colour = "#0b0b0b"), axis.text = element_text(colour = "#52514e"),
        plot.title = element_text(face = "bold", colour = "#0b0b0b"), plot.subtitle = element_text(colour = "#52514e", size = 9.5),
        plot.caption = element_text(colour = "#52514e", hjust = 0, size = 7.3), plot.title.position = "plot", plot.caption.position = "plot",
        panel.spacing.x = unit(1.4, "lines"))
ragg::agg_png(file.path(out_dir, "subsidy_gdp_comparison.png"), width = 15, height = 4 + 0.72 * length(countries), units = "in", res = 200)
print(g); grDevices::dev.off()
print(lab[order(lab$measure, -lab$pct_gdp), c("measure", "country", "pct_gdp")], row.names = FALSE)
print(qc_ceepr[, c("country", "item", "ledger_usd_m", "ceepr_usd_m")], row.names = FALSE)
message("Chart, data and QC tables in ", out_dir)
