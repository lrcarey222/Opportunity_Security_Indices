# Chart of the Day module "ev": the IEA Global EV Outlook 2025 data explorer (pure).
#
# Input (more$ev): the sheet GEVO_EV_2025 of IEA_EVDataExplorer2025.xlsx, one row per region_country x category x
# parameter x mode x powertrain x year (unit, value). Only the historical car series are used:
#   "EV sales share" (Cars, powertrain EV, percent of new cars sold that are battery-electric or plug-in hybrid)
#   "EV sales" (Cars, powertrain BEV and PHEV, vehicles)
# Regional aggregates (World, Europe, EU27, Rest of the world, ...) are dropped; World is kept as the reference
# under iso3 "WLD".
#
# Templates:
#   ev_trend      a country's EV share of new car sales, 2015 on, with neighbours and comparable car markets (lines)
#   ev_leaders    car markets ranked by EV share of new car sales in the latest year (bar)
#   ev_sales_mix  a country's electric-car sales by type (battery-electric vs plug-in hybrid) by year (stacked_bar)

COD_MODULE_EV <- list(templates = c("ev_trend", "ev_leaders", "ev_sales_mix"),
                      label = "IEA Global EV Outlook 2025")

COD_EV_AGGREGATES <- c("World", "Europe", "EU27", "Rest of the world", "Asia Pacific", "North America",
                       "Central and South America", "Middle East and Caspian", "Africa")
COD_EV_ISO_FIX <- c(Korea = "KOR", Turkiye = "TUR", `Viet Nam` = "VNM", USA = "USA", World = "WLD")
# car markets smaller than this (new cars sold a year, implied from EV sales / EV share) are left out of rankings and
# peers: small markets swing on a few thousand cars
COD_EV_MIN_MARKET <- 1e5
COD_EV_SOURCE <- "IEA, Global EV Outlook 2025 (Global EV Data Explorer)"
COD_EV_COL <- c(`Battery-electric` = "#55c4c5", `Plug-in hybrid` = "#f5b829")

#' Tidy car series: iso3, name, year, share (fraction of new cars sold), bev, phev, sales (BEV + PHEV), market
#' (implied new cars sold = sales / share). World is iso3 "WLD".
cod_prep_ev <- function(more, d) {
  x <- more$ev
  if (is.null(x) || !nrow(x)) return(NULL)
  x <- as.data.frame(x, stringsAsFactors = FALSE)
  x <- x[x$category == "Historical" & x$mode == "Cars" & !is.na(x$value), ]
  x <- x[!(x$region_country %in% setdiff(COD_EV_AGGREGATES, "World")), ]
  x$iso3 <- suppressWarnings(countrycode::countrycode(x$region_country, "country.name", "iso3c", custom_match = COD_EV_ISO_FIX))
  x <- x[!is.na(x$iso3), ]
  if (!nrow(x)) return(NULL)
  sh <- x[x$parameter == "EV sales share" & x$powertrain == "EV", ]
  sl <- x[x$parameter == "EV sales" & x$powertrain %in% c("BEV", "PHEV"), ]
  keys <- unique(rbind(sh[c("iso3", "region_country", "year")], sl[c("iso3", "region_country", "year")]))
  k <- paste(keys$iso3, keys$year)
  get <- function(t) { v <- t$value[match(k, paste(t$iso3, t$year))]; v }
  out <- data.frame(iso3 = keys$iso3, name = keys$region_country, year = as.integer(keys$year),
                    share = get(sh) / 100, bev = get(sl[sl$powertrain == "BEV", ]), phev = get(sl[sl$powertrain == "PHEV", ]),
                    stringsAsFactors = FALSE)
  out$sales <- ifelse(is.na(out$bev) & is.na(out$phev), NA, ifelse(is.na(out$bev), 0, out$bev) + ifelse(is.na(out$phev), 0, out$phev))
  out$market <- ifelse(!is.na(out$share) & out$share > 0, out$sales / out$share, NA)
  out <- out[order(out$iso3, out$year), ]
  rownames(out) <- NULL
  out
}

# ---- helpers -------------------------------------------------------------------------------------------------

#' Share with one decimal under 10% ("2.8%", "48%").
cod_ev_pct <- function(x) ifelse(is.na(x), "n/a", ifelse(x < 0.1, cod_pct(x, 1), cod_pct(x)))

#' A starting share: "almost nothing" below 0.5%.
cod_ev_from <- function(x) ifelse(x < 0.005, "almost nothing", cod_ev_pct(x))

#' Vehicle counts: "1.5 million", "570,000", "9,700".
cod_ev_num <- function(x) {
  vapply(x, function(v) {
    if (is.na(v)) return("n/a")
    if (v >= 1e6) return(sprintf("%s million", format(round(v / 1e6, if (v >= 1e7) 0 else 1), nsmall = 0)))
    if (v >= 1e4) return(format(signif(v, 3), big.mark = ",", scientific = FALSE))
    format(round(v), big.mark = ",", scientific = FALSE)
  }, character(1))
}

#' Country labels: the coalition table's names, else the IEA's.
cod_ev_label <- function(iso3, e, d) {
  lab <- cod_country_label(iso3, d$countries)
  miss <- lab == iso3
  lab[miss] <- e$name[match(iso3[miss], e$iso3)]
  lab
}
cod_ev_who <- function(iso3, e, d) {
  who <- cod_country_name(iso3, d$countries)
  miss <- who == iso3
  who[miss] <- e$name[match(iso3[miss], e$iso3)]
  who
}

#' Latest year's market sizes (implied new cars sold), named by iso3, countries only.
cod_ev_market <- function(e) {
  last <- max(e$year[!is.na(e$share)])
  m <- e[e$year == last & e$iso3 != "WLD" & !is.na(e$market), ]
  stats::setNames(m$market, m$iso3)
}

#' Countries that may be the focus: never China (it appears only as a comparator) or the excluded hubs.
cod_ev_focus_ok <- function(iso3, cfg) !iso3 %in% unique(c("CHN", "HKG", "MAC", "WLD", unlist(cfg$countries$exclude)))

# ---- ev_trend --------------------------------------------------------------------------------------------------

COD_EV_TREND_FROM <- 2015L

cod_ev_trend_facts <- function(e, iso3) {
  f <- e[e$iso3 == iso3 & !is.na(e$share), ]
  last <- max(f$year)
  then_y <- last - 5L
  now <- f$share[f$year == last]; then <- f$share[f$year == then_y]
  pk <- f[f$year >= COD_EV_TREND_FROM, ]; pk <- pk[which.max(pk$share), ]
  list(last = last, then_y = then_y, now = now, then = if (length(then)) then else NA, peak = pk$share, peak_y = pk$year)
}

cod_cand_ev_trend <- function(d, cfg) {
  e <- d$mod_ev
  if (is.null(e)) return(NULL)
  mk <- cod_ev_market(e)
  isos <- names(mk)[mk >= COD_EV_MIN_MARKET & cod_ev_focus_ok(names(mk), cfg)]
  out <- lapply(isos, function(i) {
    f <- cod_ev_trend_facts(e, i)
    if (is.na(f$then) || !length(f$now) || f$last < max(e$year[!is.na(e$share)])) return(NULL)
    rise <- f$now - f$then
    fell <- f$peak_y < f$last && f$now <= 0.85 * f$peak && f$peak - f$now >= 0.02
    int <- if (fell) 1.8 else if (rise >= 0.10) 2 else if (rise >= 0.04) 1.3 else 0.9
    cod_cand("ev_trend", "ev_car_sales_share", "share_of_total", "Electric Vehicles", "Deployment", i, int, TRUE)
  })
  do.call(rbind, out)
}

cod_build_ev_trend <- function(c, d, cfg) {
  e <- d$mod_ev
  mk <- cod_ev_market(e)
  sz <- mk[mk >= COD_EV_MIN_MARKET | names(mk) == c$iso3]
  s <- e[e$iso3 %in% names(sz) & !is.na(e$share) & e$year >= COD_EV_TREND_FROM, ]
  s <- data.frame(iso3 = s$iso3, x = s$year, value = s$share, stringsAsFactors = FALSE)
  # EV uptake is a neighbourhood story: a large market is compared with its neighbours, not first with the other
  # largest car markets
  cfg_p <- cfg; cfg_p$peers$leader_bonus_if_leader <- if (is.null(cfg$peers$leader_bonus)) 0.6 else cfg$peers$leader_bonus
  peers <- cod_pick_peers(c$iso3, sz, cfg_p, n = (if (is.null(cfg$peers$n)) 3 else cfg$peers$n) + 2)
  # shares are already comparable across countries: never indexed
  cfg_n <- cfg; cfg_n$peers$index_ratio <- Inf
  tr <- cod_trend_rows(s, c$iso3, peers, COD_EV_TREND_FROM, d, cfg_n)
  tr$rows$series <- cod_ev_label(tr$rows$iso3, e, d)
  f <- cod_ev_trend_facts(e, c$iso3)
  who <- cod_ev_who(c$iso3, e, d)
  subj <- sprintf("%s EV share of new car sales", cod_cap1(cod_poss(who)))
  fell <- f$peak_y < f$last && f$now <= 0.85 * f$peak && f$peak - f$now >= 0.02
  head <- if (fell) sprintf("%s peaked at %s in %s and fell to %s in %s", subj, cod_ev_pct(f$peak), f$peak_y, cod_ev_pct(f$now), f$last)
          else if (f$now - f$then >= 0.03) sprintf("%s rose from %s in %s to %s in %s", subj, cod_ev_from(f$then), f$then_y, cod_ev_pct(f$now), f$last)
          else sprintf("%s was %s in %s, %s %s in %s", subj, cod_ev_pct(f$now), f$last,
                       if (f$now >= f$then) "up from" else "down from", cod_ev_from(f$then), f$then_y)
  shown <- setdiff(tr$shown, c$iso3)
  pv <- tr$final[shown]; pv <- pv[order(-pv)]
  # compare with the highest and the lowest peer shown
  pick <- unique(c(names(pv)[1], names(pv)[length(pv)]))
  pick <- pick[!is.na(pick)]
  cmp <- if (length(pick)) sprintf(", against %s", cod_and(sprintf("%s in %s", cod_ev_pct(pv[pick]), cod_ev_who(pick, e, d)))) else ""
  title <- paste0(head, cmp)
  sub <- sprintf("Share of new cars sold that are battery-electric or plug-in hybrid, %s-%s: %s, neighbours and comparable car markets",
                 min(tr$rows$x), f$last, who)
  notes <- paste(sprintf("Compared with %s: neighbours and car markets of similar size.", cod_and(cod_ev_label(shown, e, d))),
                 "Electric cars include battery-electric and plug-in hybrid cars; shares as the IEA rounds them.")
  s <- cod_spec(c, title, sub, list(type = "lines", format = "pct", y_label = "EV share of new car sales"), tr$rows, notes, COD_EV_SOURCE, d)
  s$focus$name <- cod_ev_label(c$iso3, e, d)
  s$period <- paste0(min(tr$rows$x), "-", f$last)
  s
}

# ---- ev_leaders ------------------------------------------------------------------------------------------------

cod_ev_leader_table <- function(e) {
  last <- max(e$year[!is.na(e$share)])
  a <- e[e$year == last & e$iso3 != "WLD" & !is.na(e$share) & !is.na(e$market) & e$market >= COD_EV_MIN_MARKET, ]
  a <- a[order(-a$share), ]
  a$rank <- rank(-a$share, ties.method = "min")
  a
}

cod_cand_ev_leaders <- function(d, cfg) {
  e <- d$mod_ev
  if (is.null(e)) return(NULL)
  a <- cod_ev_leader_table(e)
  if (nrow(a) < 10) return(NULL)
  # a top rank is the story; so is a big car market far down the table
  a <- a[cod_ev_focus_ok(a$iso3, cfg), ]
  int <- ifelse(a$rank <= 3, 2, ifelse(a$rank <= 10, 1.3, ifelse(a$market >= 1e6, 1.1, 0.6)))
  cod_cand("ev_leaders", "ev_car_sales_share_rank", "share_of_total", "Electric Vehicles", "Deployment", a$iso3, int, TRUE)
}

cod_build_ev_leaders <- function(c, d, cfg) {
  e <- d$mod_ev
  a <- cod_ev_leader_table(e)
  last <- a$year[1]
  f <- a[a$iso3 == c$iso3, ]
  top <- utils::head(a, 12)
  rows <- if (!c$iso3 %in% top$iso3) rbind(top, f) else top
  out <- data.frame(label = paste0(rows$rank, ". ", cod_ev_label(rows$iso3, e, d)), iso3 = rows$iso3, value = rows$share,
                    highlight = rows$iso3 == c$iso3, stringsAsFactors = FALSE)
  who <- cod_ev_who(c$iso3, e, d)
  w <- e$share[e$iso3 == "WLD" & e$year == last]
  pos <- if (f$rank == 1) "the highest share of any major car market"
         else sprintf("the %s-highest of %d major car markets", cod_ordinal(f$rank), nrow(a))
  title <- sprintf("%s of new cars sold in %s in %s were electric, %s%s", cod_ev_pct(f$share), who, last, pos,
                   if (length(w) && !is.na(w)) sprintf(" (world: %s)", cod_ev_pct(w)) else "")
  sub <- sprintf("Share of new cars sold that are battery-electric or plug-in hybrid, %s: the top 12 car markets by EV share%s",
                 last, if (f$rank > 12) sprintf(" and %s", who) else "")
  notes <- sprintf("Markets selling at least %s new cars a year (implied from IEA EV sales and shares). Electric cars include battery-electric and plug-in hybrid cars.",
                   format(COD_EV_MIN_MARKET, big.mark = ",", scientific = FALSE))
  s <- cod_spec(c, title, sub, list(type = "bar", format = "pct", value_label = "EV share of new car sales"), out, notes, COD_EV_SOURCE, d)
  s$focus$name <- cod_ev_label(c$iso3, e, d)
  s$period <- as.character(last)
  s
}

# ---- ev_sales_mix ----------------------------------------------------------------------------------------------

COD_EV_MIX_FROM <- 2015L

cod_ev_mix_facts <- function(e, iso3) {
  f <- e[e$iso3 == iso3 & !is.na(e$sales) & e$year >= COD_EV_MIX_FROM, ]
  last <- f[nrow(f), ]
  pk <- f[which.max(f$sales), ]
  then <- f[f$year == last$year - 5L, ]
  list(f = f, last = last, peak = pk, then = if (nrow(then)) then else NULL,
       phev = ifelse(is.na(last$phev), 0, last$phev) / last$sales)
}

cod_cand_ev_sales_mix <- function(d, cfg) {
  e <- d$mod_ev
  if (is.null(e)) return(NULL)
  ly <- max(e$year[!is.na(e$sales)])
  isos <- unique(e$iso3[e$year == ly & !is.na(e$sales) & e$sales >= 2e4 & cod_ev_focus_ok(e$iso3, cfg)])
  out <- lapply(isos, function(i) {
    m <- cod_ev_mix_facts(e, i)
    if (nrow(m$f) < 6) return(NULL)
    fell <- m$peak$year < m$last$year && m$last$sales <= 0.85 * m$peak$sales
    grew <- !is.null(m$then) && m$then$sales >= 0.05 * m$last$sales && m$last$sales >= 3 * m$then$sales
    int <- if (fell || m$phev >= 0.5) 1.6 else if (grew) 1.4 else 1
    cod_cand("ev_sales_mix", "ev_car_sales", "level", "Electric Vehicles", "Deployment", i, int, TRUE)
  })
  do.call(rbind, out)
}

cod_build_ev_sales_mix <- function(c, d, cfg) {
  e <- d$mod_ev
  m <- cod_ev_mix_facts(e, c$iso3)
  f <- m$f
  rows <- rbind(cod_series_rows(f$year, "Battery-electric", ifelse(is.na(f$bev), 0, f$bev)),
                cod_series_rows(f$year, "Plug-in hybrid", ifelse(is.na(f$phev), 0, f$phev)))
  ser <- names(COD_EV_COL)
  who <- cod_ev_who(c$iso3, e, d)
  l <- m$last; pk <- m$peak
  fell <- pk$year < l$year && l$sales <= 0.85 * pk$sales
  bev_part <- if (is.na(l$phev)) "" else if (m$phev < 0.005) "; almost all were battery-electric"
              else sprintf("; %s were battery-electric", cod_pct(1 - m$phev))
  growth <- if (is.null(m$then) || l$sales < 1.1 * m$then$sales) ""
            else if (m$then$sales < 0.05 * l$sales) sprintf(", up from %s in %s", cod_ev_num(m$then$sales), m$then$year)
            else {
              r <- l$sales / m$then$sales
              sprintf(", %s %s", if (r >= 2) sprintf("%s times as many as in", if (r >= 10) round(r) else format(round(r, 1)))
                                 else sprintf("%s%% more than in", round(100 * (r - 1))), m$then$year)
            }
  title <- if (fell) {
    sprintf("Electric-car sales in %s fell from a peak of %s in %s to %s in %s", who, cod_ev_num(pk$sales), pk$year, cod_ev_num(l$sales), l$year)
  } else if (m$phev >= 0.5) {
    sprintf("Plug-in hybrids made up %s of the %s electric cars sold in %s in %s", cod_pct(m$phev), cod_ev_num(l$sales), who, l$year)
  } else {
    sprintf("%s sold %s electric cars in %s%s%s", cod_cap1(who), cod_ev_num(l$sales), l$year, growth, bev_part)
  }
  sub <- sprintf("New electric cars sold in %s each year by type, %s-%s", who, min(f$year), l$year)
  notes <- sprintf("Battery-electric and plug-in hybrid passenger cars; fuel-cell cars left out. In %s electric cars were %s of new cars sold in %s.",
                   l$year, cod_ev_pct(l$share), who)
  if (is.na(l$share)) notes <- "Battery-electric and plug-in hybrid passenger cars; fuel-cell cars left out."
  s <- cod_spec(c, title, sub, list(type = "stacked_bar", format = "num", y_label = "Electric cars sold", colors = as.list(COD_EV_COL[ser]),
                                    series = I(ser)), rows, notes, COD_EV_SOURCE, d)
  s$focus$name <- cod_ev_label(c$iso3, e, d)
  s$period <- sprintf("%s-%s", min(f$year), l$year)
  s
}
