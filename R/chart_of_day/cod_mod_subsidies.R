# Chart of the Day module "subsidies": country subsidy-value ledgers built on MIT CEEPR's "Apples-to-Apples" method
# (RC-2026-10, Clean Investment Monitor) and the cross-country support-to-GDP comparison built on them (pure).
#
# Inputs
#   more$subsidy_cells  one data frame for every ledger: ledger ("aus", "jpn", ..., "eu", "chn", "chn_sub"), year,
#                       scope ("in" clean-tech supply chains; "adjacent" related areas, set apart), tech, stage,
#                       archetype, instrument, face_value_usd2024, subsidy_usd2024. Subsidy value: grants and tax credits
#                       in full, loans, guarantees and equity only their below-market part, contracts at amounts paid;
#                       national programmes only ("chn_sub" is China's provincial and local add-on; "eu" EU-level spending).
#   more$subsidy_gdp    country x measure (supply-chain panel) x type: usd (nominal) and pct_gdp (percent of GDP, the
#                       2021-2025 annual average = support / GDP summed over the window). Includes the US federal
#                       ledger, demand-side purchase incentives and public RD&D; oil, gas and coal producer support and
#                       non-EV transport are set apart as their own types.
#   more$us_federal     not used: its ledgers (obligations, outlays, tax-expenditure revenue loss by fiscal year, with
#                       projections) are not the subsidy-value measure; the US enters through more$subsidy_gdp, where
#                       scripts/53 of the subsidy build has already reconciled them.
#
# Templates
#   subsidy_mix      one country's national clean-tech subsidy value by year, split by technology or by supply-chain
#                    step (stacked_bar, 2018-2025, 2024 dollars)
#   subsidy_leaders  G20 countries ranked by clean-energy support as a share of GDP, or by support to clean-tech
#                    manufacturing or to mining and refining in dollars (bar, 2021-2025)

COD_MODULE_SUBSIDIES <- list(templates = c("subsidy_mix", "subsidy_leaders"),
                             label = "Subsidy-value ledgers (MIT CEEPR Apples-to-Apples method)")

# Ledger years used: 2026 is a partial year (budgets still being spent) in every ledger.
COD_SUB_YEARS <- 2018:2025
# The comparison table carries no years: scripts/53_chart_subsidy_gdp.R in the subsidy build sums 2021-2025.
COD_SUB_GDP_PERIOD <- "2021-2025"
COD_SUB_FOSSIL <- c("Oil", "Gas", "Coal")
COD_SUB_SET_ASIDE <- c("Non-EV vehicles and transport", "Fossil fuel producer support")
COD_SUB_LEDGER_ISO <- c(arg = "ARG", aus = "AUS", bra = "BRA", can = "CAN", chn = "CHN", chn_sub = "CHN", deu = "DEU", eu = "EUU",
                        fra = "FRA", gbr = "GBR", idn = "IDN", ind = "IND", ita = "ITA", jpn = "JPN", kor = "KOR", mex = "MEX",
                        sau = "SAU", tur = "TUR", zaf = "ZAF", usa = "USA")
COD_SUB_COUNTRY_ISO <- c(`United States` = "USA", Australia = "AUS", Japan = "JPN", Korea = "KOR", Canada = "CAN", Germany = "DEU",
                         France = "FRA", Italy = "ITA", `United Kingdom` = "GBR", India = "IND", Brazil = "BRA", Argentina = "ARG",
                         Mexico = "MEX", Indonesia = "IDN", `Saudi Arabia` = "SAU", `South Africa` = "ZAF", Turkiye = "TUR",
                         `European Union` = "EUU", China = "CHN_NAT", `China incl. subnational` = "CHN")
# Ledgers whose consumer purchase incentives (EV and similar rebates) sit in a separate curated file, not in the ledger.
COD_SUB_NO_DEMAND <- c("AUS", "JPN", "KOR")
COD_SUB_TECH_COL <- c(Batteries = "#f58229", `Electric Vehicles` = "#1889b0", Solar = "#f5b829", Wind = "#55c4c5",
                      `Electric Grid` = "#6b7280", Nuclear = "#c084fc", `Green Hydrogen` = "#8b9d17", Geothermal = "#b45309")
COD_SUB_TECH_WORD <- c(Batteries = "batteries", `Electric Vehicles` = "electric vehicles", Solar = "solar", Wind = "wind",
                       `Electric Grid` = "the grid", Nuclear = "nuclear", `Green Hydrogen` = "hydrogen", Geothermal = "geothermal")
COD_SUB_STEP <- c(Extraction = "Mining and refining", Refining = "Mining and refining", Components = "Manufacturing",
                  Assembly = "Manufacturing", Recovery = "Recycling", Deployment = "Deployment")
COD_SUB_STEP_COL <- c(`Mining and refining` = "#6b4f3a", Manufacturing = "#f58229", Recycling = "#8b9d17", Deployment = "#1889b0")
COD_SUB_STEP_PHRASE <- c(`Mining and refining` = "mining and refining", Manufacturing = "manufacturing (components and final assembly)",
                         Recycling = "recycling", Deployment = "deployment")
COD_SUB_SOURCE <- "NEIS subsidy-value ledgers on the MIT CEEPR \"Apples-to-Apples\" method (RC-2026-10), from national budget and programme records"
COD_SUB_METHOD <- "Grants and tax credits at full value; loans, guarantees and equity only at their below-market part; contracts at amounts paid."
COD_SUB_LEADER_VARS <- list(
  share_of_gdp = list(measure = "per_gdp", stage = "All", panel = NULL),
  manufacturing_usd = list(measure = "level", stage = "Manufacturing", panel = "Midstream (components, assembly and recovery)"),
  upstream_usd = list(measure = "level", stage = "Mining and refining", panel = "Upstream (extraction and refining)"))

#' Tidy ledgers and comparison: list(cells = iso3 x year x tech x stage subsidy value (clean-tech, in scope, national;
#' China national and subnational kept apart in `ledger`), gdp = country x measure x type with iso3 and pct as a fraction).
cod_prep_subsidies <- function(more, d) {
  out <- list()
  x <- more$subsidy_cells
  if (!is.null(x) && nrow(x)) {
    x <- as.data.frame(x, stringsAsFactors = FALSE)
    x$year <- suppressWarnings(as.integer(x$year)); x$subsidy_usd2024 <- suppressWarnings(as.numeric(x$subsidy_usd2024))
    x <- x[x$scope == "in" & !x$tech %in% COD_SUB_FOSSIL & x$year %in% COD_SUB_YEARS & !is.na(x$subsidy_usd2024) &
             x$ledger %in% names(COD_SUB_LEDGER_ISO), ]
    if (nrow(x)) {
      a <- stats::aggregate(subsidy_usd2024 ~ ledger + year + tech + stage, x, sum)
      out$cells <- data.frame(ledger = a$ledger, iso3 = unname(COD_SUB_LEDGER_ISO[a$ledger]), year = a$year, tech = a$tech,
                              stage = a$stage, usd = a$subsidy_usd2024, stringsAsFactors = FALSE)
    }
  }
  g <- more$subsidy_gdp
  if (!is.null(g) && nrow(g)) {
    g <- as.data.frame(g, stringsAsFactors = FALSE)
    g$iso3 <- unname(COD_SUB_COUNTRY_ISO[g$country])
    g <- g[!is.na(g$iso3), ]
    if (nrow(g)) out$gdp <- data.frame(iso3 = g$iso3, country = g$country, measure = g$measure, type = g$type,
                                       usd = as.numeric(g$usd), pct = as.numeric(g$pct_gdp) / 100,
                                       set_aside = g$type %in% COD_SUB_SET_ASIDE, stringsAsFactors = FALSE)
  }
  if (!length(out)) NULL else out
}

# ---- subsidy_mix ---------------------------------------------------------------------------------------------

#' One country's national ledger rows (China: national only; the EU is not a country).
cod_sub_country_cells <- function(m, iso3) {
  if (is.null(m$cells)) return(NULL)
  x <- m$cells[m$cells$iso3 == iso3 & m$cells$ledger != "chn_sub", ]
  if (!nrow(x)) NULL else x
}

cod_sub_mix_stats <- function(x) {
  tot <- sum(x$usd)
  tech <- sort(tapply(x$usd, x$tech, sum), decreasing = TRUE)
  step <- tapply(x$usd, unname(COD_SUB_STEP[x$stage]), sum)
  yrs <- sort(unique(x$year[x$usd != 0]))
  list(total = tot, tech = tech, step = step, years = yrs)
}

#' Ledger total for 2021-2025 over the comparison total (support types, set-aside types excluded); 1 when the
#' comparison does not have the country.
cod_sub_coverage <- function(m, iso3) {
  if (is.null(m$gdp)) return(1)
  yrs <- as.integer(strsplit(COD_SUB_GDP_PERIOD, "-")[[1]])
  x <- cod_sub_country_cells(m, iso3)
  led <- sum(x$usd[x$year >= yrs[1] & x$year <= yrs[2]])
  g <- m$gdp[m$gdp$iso3 == (if (iso3 == "CHN") "CHN_NAT" else iso3) & !m$gdp$set_aside, ]
  if (!nrow(g) || sum(g$usd) <= 0) return(1)
  led / sum(g$usd)
}

cod_cand_subsidy_mix <- function(d, cfg) {
  m <- d$mod_subsidies
  if (is.null(m$cells)) return(NULL)
  isos <- setdiff(unique(m$cells$iso3), c("CHN", "EUU"))
  out <- lapply(isos, function(iso) {
    x <- cod_sub_country_cells(m, iso)
    if (is.null(x)) return(NULL)
    s <- cod_sub_mix_stats(x)
    # a thin ledger (under $1bn over the period, or fewer than five years of data) makes no chart
    if (s$total < 1e9 || length(s$years) < 5) return(NULL)
    # a ledger that holds under 30% of the support the comparison counts for 2021-2025 (Korea: no consumer rebates and
    # no RD&D of its own) would understate the country: no chart
    if (cod_sub_coverage(m, iso) < 0.3) return(NULL)
    tsh <- s$tech / s$total
    pos <- s$step[!is.na(s$step) & s$step > 0] / s$total
    rows <- NULL
    if (sum(tsh >= 0.05) >= 2)
      rows <- rbind(rows, cod_cand("subsidy_mix", "by_technology", "level", "All", "All", iso,
                                   if (tsh[1] >= 0.5) 1.6 else if (tsh[1] >= 0.35) 1.3 else 1.0, TRUE))
    mfg <- if ("Manufacturing" %in% names(pos)) pos[["Manufacturing"]] else 0
    up <- if ("Mining and refining" %in% names(pos)) pos[["Mining and refining"]] else 0
    # the split by step is a story when factories or mines take a real share; all-deployment ledgers have nothing to split
    if (mfg >= 0.1 || up >= 0.1)
      rows <- rbind(rows, cod_cand("subsidy_mix", "by_step", "level", "All", "All", iso,
                                   if (mfg >= 0.3 || up >= 0.2) 1.8 else 1.1, TRUE))
    rows
  })
  do.call(rbind, out)
}

cod_build_subsidy_mix <- function(c, d, cfg) {
  m <- d$mod_subsidies
  x <- cod_sub_country_cells(m, c$iso3)
  s <- cod_sub_mix_stats(x)
  who <- cod_country_name(c$iso3, d$countries); Who <- cod_cap1(who)
  y0 <- min(s$years); y1 <- max(s$years); per <- sprintf("%d-%d", y0, y1)
  x <- x[x$year >= y0 & x$year <= y1, ]
  if (c$variable == "by_technology") {
    a <- stats::aggregate(usd ~ year + tech, x, sum)
    ser <- names(s$tech)[s$tech / s$total >= 0.005]
    a <- a[a$tech %in% ser, ]
    lead <- names(s$tech)[1]
    title <- sprintf("%s national clean-tech subsidies%s came to %s in %s; %s took %s", cod_poss(Who),
                     if (c$iso3 %in% COD_SUB_NO_DEMAND) ", excluding consumer rebates," else "", cod_usd(s$total), per,
                     COD_SUB_TECH_WORD[[lead]], cod_pct(s$tech[[1]] / s$total))
    sub <- sprintf("Subsidy value of %s national clean-tech programmes by technology, %s, 2024 dollars", cod_poss(who), per)
    cols <- COD_SUB_TECH_COL[ser]; cols[is.na(cols)] <- "#9ca3af"; names(cols) <- ser
    rows <- cod_series_rows(a$year, a$tech, a$usd)
  } else {
    x$step <- unname(COD_SUB_STEP[x$stage])
    a <- stats::aggregate(usd ~ year + step, x, sum)
    ser <- intersect(names(COD_SUB_STEP_COL), unique(a$step[a$usd != 0]))
    a <- a[a$step %in% ser, ]
    st <- s$step[ser]; sh <- st / s$total
    lead <- if (isTRUE(sh["Manufacturing"] >= 0.3)) "Manufacturing" else if (isTRUE(sh["Mining and refining"] >= 0.2)) "Mining and refining"
            else names(which.max(sh))
    title <- sprintf("%s of %s %s in national clean-tech subsidies%s in %s went to %s", cod_pct(sh[[lead]]), cod_poss(who),
                     cod_usd(s$total), if (c$iso3 %in% COD_SUB_NO_DEMAND) " (excluding consumer rebates)" else "", per,
                     COD_SUB_STEP_PHRASE[[lead]])
    sub <- sprintf("Subsidy value of %s national clean-tech programmes by supply-chain step, %s, 2024 dollars", cod_poss(who), per)
    cols <- COD_SUB_STEP_COL[ser]
    rows <- cod_series_rows(a$year, a$step, a$usd)
  }
  rows <- rows[order(rows$x, match(rows$series, ser)), ]
  notes <- paste(COD_SUB_METHOD, "National programmes for batteries, EVs, solar, wind, the grid, nuclear, hydrogen and geothermal; fossil fuels and related areas (buildings efficiency, bioenergy, hydropower) are left out.")
  if (c$iso3 %in% COD_SUB_NO_DEMAND) notes <- paste(notes, "Consumer purchase rebates (such as EV subsidies) are not in this ledger.")
  if (any(rows$value < 0)) notes <- paste(notes, "A negative value is a year in which repayments to the state exceeded support (contracts for difference when power prices were high).")
  s2 <- cod_spec(c, title, sub, list(type = "stacked_bar", format = "usd", y_label = "Subsidy value, 2024 dollars",
                                     colors = as.list(cols), series = I(ser)), rows, notes, COD_SUB_SOURCE, d)
  s2$period <- per
  s2
}

# ---- subsidy_leaders -----------------------------------------------------------------------------------------

#' Ranking for one variable: iso3, value (share of GDP as a fraction, or USD), usd, rank, n. China is its national plus
#' provincial support; the EU (EU-level spending) is not ranked.
cod_sub_leader_table <- function(m, var) {
  g <- m$gdp
  if (is.null(g)) return(NULL)
  v <- COD_SUB_LEADER_VARS[[var]]
  g <- g[!g$set_aside & !g$iso3 %in% c("EUU", "CHN_NAT"), ]
  if (!is.null(v$panel)) g <- g[g$measure == v$panel, ]
  if (!nrow(g)) return(NULL)
  a <- stats::aggregate(cbind(usd, pct) ~ iso3, g, sum)
  a$value <- if (var == "share_of_gdp") a$pct else a$usd
  a <- a[a$value > 0, ]
  a <- a[order(-a$value), ]
  a$rank <- seq_len(nrow(a)); a$n <- nrow(a)
  a
}

cod_cand_subsidy_leaders <- function(d, cfg) {
  m <- d$mod_subsidies
  if (is.null(m$gdp)) return(NULL)
  out <- lapply(names(COD_SUB_LEADER_VARS), function(var) {
    a <- cod_sub_leader_table(m, var)
    if (is.null(a) || nrow(a) < 8) return(NULL)
    if (var == "share_of_gdp") {
      a <- a[a$iso3 != "CHN", ]
      int <- ifelse(a$rank <= 3, 2, ifelse(a$rank > a$n - 3, 1.2, ifelse(a$rank <= 8, 1.1, 0.7)))
    } else {
      # dollar rankings: only real money near the top (under $100m is noise at G20 scale)
      a <- a[a$iso3 != "CHN" & a$rank <= 10 & a$value >= 1e8, ]
      int <- cod_rank_interest(a$rank)
    }
    v <- COD_SUB_LEADER_VARS[[var]]
    cod_cand("subsidy_leaders", var, v$measure, "All", v$stage, a$iso3, int, TRUE)
  })
  do.call(rbind, out)
}

cod_sub_pct_text <- function(p) {
  # share of GDP as a fraction -> "0.64%", "0.048%"
  paste0(formatC(100 * p, format = "fg", digits = 2, flag = "#"), "%")
}

cod_build_subsidy_leaders <- function(c, d, cfg) {
  m <- d$mod_subsidies
  a <- cod_sub_leader_table(m, c$variable)
  f <- a[a$iso3 == c$iso3, ]
  if (!nrow(f)) stop("focus country not ranked")
  lab <- ifelse(a$iso3 == "CHN", "China (incl. provincial)", cod_country_label(a$iso3, d$countries))
  rows <- data.frame(label = paste0(a$rank, ". ", lab), iso3 = a$iso3, value = a$value, highlight = a$iso3 == c$iso3,
                     stringsAsFactors = FALSE)
  who <- cod_country_name(c$iso3, d$countries); Who <- cod_cap1(who)
  ord <- cod_ordinal(f$rank)
  # every country in the comparison except the EU (Russia is not covered)
  n <- length(setdiff(unique(m$gdp$iso3), c("EUU", "CHN_NAT")))
  place <- function(top, bottom, from_bottom) {
    if (f$rank == 1) sprintf("the %s among %d G20 countries", top, n)
    else if (f$rank == n) sprintf("the %s among %d G20 countries", bottom, n)
    else if (from_bottom && f$rank > n - 3) sprintf("the %s-%s among %d G20 countries", cod_ordinal(n - f$rank + 1), bottom, n)
    else sprintf("the %s-%s among %d G20 countries", ord, top, n)
  }
  notes_china <- "China's bar adds provincial and local support, where most of its factory subsidies sit; every other country is national only."
  if (c$variable == "share_of_gdp") {
    fmt <- "pct2"
    title <- sprintf("%s clean-energy support averaged %s of GDP a year in %s, %s", cod_poss(Who), cod_sub_pct_text(f$value),
                     COD_SUB_GDP_PERIOD, place("highest", "lowest", TRUE))
    sub <- sprintf("Government support for clean energy and its supply chains as a share of GDP, annual average %s", COD_SUB_GDP_PERIOD)
    notes <- paste(COD_SUB_METHOD, sprintf("%s total: %s over %s (current dollars).", Who, cod_usd(f$usd), COD_SUB_GDP_PERIOD),
                   "Includes public RD&D and consumer purchase incentives; support for oil, gas, coal and combustion vehicles is left out.",
                   notes_china, "Russia is not covered.")
  } else {
    fmt <- "usd"
    what <- if (c$variable == "manufacturing_usd") "clean-tech manufacturing" else "mining and refining for clean technology"
    what_sub <- if (c$variable == "manufacturing_usd") "clean-tech factories (components, final assembly and recycling)"
                else "mines and processing plants that supply clean technology"
    title <- sprintf("%s gave %s in subsidies to %s in %s, %s", Who, cod_usd(f$value), what, COD_SUB_GDP_PERIOD, place("most", "least", FALSE))
    sub <- sprintf("Government support for %s, %s total, current dollars", what_sub, COD_SUB_GDP_PERIOD)
    notes <- paste(COD_SUB_METHOD, "National programmes (the US: federal); RD&D not tied to a supply-chain step is left out.", notes_china,
                   "Russia is not covered.")
    if (f$rank > 11) notes <- paste(notes, sprintf("Countries ranked 11th to %s are not shown.", cod_ordinal(f$rank - 1)))
  }
  if (nrow(rows) > 11) rows <- rows[rows$highlight | seq_len(nrow(rows)) <= 10 | (c$variable == "share_of_gdp"), ]
  s <- cod_spec(c, title, sub, list(type = "bar", format = fmt), rows, notes,
                paste0(COD_SUB_SOURCE, "; US federal spending tracker (USAspending, Treasury tax expenditures); IMF World Economic Outlook (GDP)"), d)
  s$period <- COD_SUB_GDP_PERIOD
  s
}
