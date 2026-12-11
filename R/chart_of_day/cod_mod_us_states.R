# Chart of the Day module: US states (pure). Clean investment relative to each state's economy, and federal clean-energy
# support per resident, from the US Clean Investment Monitor (Rhodium Group and MIT CEEPR, CC BY 4.0).
# Input: more$cim_us = list(invest, socio, federal), each the lines of one CSV of the CIM download
# (quarterly_actual_investment.csv, socioeconomics.csv, federal_actual_investment_by_state.csv). Each file opens with a
# title line and a version block before its header row.
#
# Every candidate is a state: iso3 USA, `variable` the state's postal code. News mode points a story that names a
# state at that state's charts (config news.hooks).

COD_MODULE_US_STATES <- list(templates = c("state_clean_investment", "state_federal_support"),
                             label = "Clean Investment Monitor (US states)")

COD_STATE_SOURCE <- "Rhodium Group and MIT CEEPR, Clean Investment Monitor (CC BY 4.0)"

#' The 50 states and DC: postal code -> name.
cod_us_states <- function() {
  stats::setNames(c(datasets::state.name, "District of Columbia"), c(datasets::state.abb, "DC"))
}

#' Read one CIM CSV from its lines: the table starts at the first line that begins with `first_col,`.
cod_cim_table <- function(lines, first_col) {
  if (is.null(lines) || !length(lines)) return(NULL)
  h <- grep(paste0("^\"?", first_col, "\"?,"), lines)[1]
  if (is.na(h)) return(NULL)
  utils::read.csv(text = lines[h:length(lines)], stringsAsFactors = FALSE, check.names = FALSE)
}

#' "2026-Q2" -> 2026.25 (for ordering and windows).
cod_cim_q <- function(q) as.integer(substr(q, 1, 4)) + (as.integer(substr(q, 7, 7)) - 1) / 4

#' "the year to mid-2026" style label for the four quarters ending `q`.
cod_cim_window <- function(q) {
  y <- substr(q, 1, 4); n <- as.integer(substr(q, 7, 7))
  sprintf("the four quarters to %s %s", c("March", "June", "September", "December")[n], y)
}

#' Per state over the latest four quarters: clean investment ($, 2024 dollars), GDP (annual, $), population, federal
#' support ($), and the two ratios charted. NULL without the inputs.
cod_prep_us_states <- function(more, d) {
  x <- more$cim_us
  if (is.null(x)) return(NULL)
  inv <- cod_cim_table(x$invest, "Segment"); soc <- cod_cim_table(x$socio, "State"); fed <- cod_cim_table(x$federal, "State")
  if (is.null(inv) || is.null(soc)) return(NULL)
  st <- cod_us_states()
  inv <- inv[inv$State %in% names(st), ]; soc <- soc[soc$State %in% names(st), ]
  last <- max(inv$quarter)
  win <- function(q) { v <- cod_cim_q(q); v > cod_cim_q(last) - 1 & v <= cod_cim_q(last) }
  i4 <- inv[win(inv$quarter), ]
  s4 <- soc[win(soc$quarter), ]
  invest <- tapply(i4$Estimated_Actual_Quarterly_Expenditure, i4$State, sum) * 1e6
  gdp <- tapply(s4$real_gdp, s4$State, mean) * 1e6           # quarterly values are annualized
  pop <- tapply(s4$population, s4$State, mean)
  manuf <- tapply(i4$Estimated_Actual_Quarterly_Expenditure * (i4$Segment == "Manufacturing"), i4$State, sum) * 1e6
  out <- data.frame(state = names(st), name = unname(st), stringsAsFactors = FALSE)
  out$invest <- as.numeric(invest[out$state]); out$manufacturing <- as.numeric(manuf[out$state])
  out$gdp <- as.numeric(gdp[out$state]); out$population <- as.numeric(pop[out$state])
  out$invest_gdp <- out$invest / out$gdp
  out$federal <- NA_real_; out$federal_pc <- NA_real_
  if (!is.null(fed)) {
    f4 <- fed[fed$State %in% names(st) & win(fed$quarter), ]
    if (nrow(f4)) {
      out$federal <- as.numeric(tapply(f4$`Total Federal Investment`, f4$State, sum)[out$state]) * 1e6
      out$federal_pc <- out$federal / out$population
    }
  }
  out <- out[!is.na(out$invest_gdp) & out$gdp > 0, ]
  attr(out, "quarter") <- last
  attr(out, "first_quarter") <- sort(unique(inv$quarter))[1]
  out
}

COD_STATE_MEASURES <- list(
  state_clean_investment = list(col = "invest_gdp", format = "pct1", label = "Clean investment, share of state GDP"),
  state_federal_support = list(col = "federal_pc", format = "usd_whole", label = "Federal clean-energy support per resident"))

#' Ranked table for one measure: state, name, value, rank (1 = highest), n.
cod_state_rank <- function(s, template) {
  m <- COD_STATE_MEASURES[[template]]
  t <- s[!is.na(s[[m$col]]), ]
  t$value <- t[[m$col]]
  t <- t[order(-t$value), ]
  t$rank <- seq_len(nrow(t)); t$n <- nrow(t)
  t
}

cod_state_cands <- function(d, template) {
  s <- d$mod_us_states
  if (is.null(s)) return(NULL)
  t <- cod_state_rank(s, template)
  if (nrow(t) < 40) return(NULL)
  # the top and the bottom of the table are the stories; large states in the middle still matter
  int <- ifelse(t$rank <= 5, 1.6, ifelse(t$rank <= 12, 1.1, ifelse(t$rank > t$n - 5, 1.0, 0.5)))
  cod_cand(template, t$state, "per_gdp", "All", "All", rep("USA", nrow(t)), int, TRUE)
}

cod_cand_state_clean_investment <- function(d, cfg) cod_state_cands(d, "state_clean_investment")
cod_cand_state_federal_support <- function(d, cfg) {
  c <- cod_state_cands(d, "state_federal_support")
  if (!is.null(c)) c$measure <- "per_capita"
  c
}

#' Bar chart of the top 12 states plus the focus state.
cod_state_bars <- function(t, state) {
  top <- utils::head(t, 12)
  rows <- if (!state %in% top$state) rbind(top, t[t$state == state, ]) else top
  data.frame(label = paste0(rows$rank, ". ", rows$name), iso3 = rows$state, value = rows$value, highlight = rows$state == state,
             stringsAsFactors = FALSE)
}

cod_state_pos <- function(f) {
  if (f$rank == 1) return("the highest of the 50 states and DC")
  if (f$rank == f$n) return("the lowest of the 50 states and DC")
  sprintf("%s of the 50 states and DC", cod_ordinal(f$rank))
}

cod_build_state_clean_investment <- function(c, d, cfg) {
  s <- d$mod_us_states
  t <- cod_state_rank(s, "state_clean_investment")
  f <- t[t$state == c$variable, ]
  q <- attr(s, "quarter")
  us <- sum(s$invest) / sum(s$gdp)
  pct <- function(v) cod_pct(v, if (v < 0.1) 1 else 0)
  title <- sprintf("Clean investment in %s came to %s of its economy in %s, %s (US: %s)", f$name, pct(f$value), cod_cim_window(q),
                   cod_state_pos(f), pct(us))
  sub <- sprintf("Clean-technology investment as a share of state GDP, %s: the top 12 states%s", cod_cim_window(q),
                 if (f$rank > 12) sprintf(" and %s", f$name) else "")
  mshare <- if (f$invest > 0) f$manufacturing / f$invest else 0
  notes <- sprintf("Actual spending on clean power, storage, grid-connected generation, clean manufacturing, industrial decarbonization and consumer purchases (EVs, heat pumps, rooftop solar), in 2024 dollars. %s: %s invested%s.",
                   f$name, cod_usd(f$invest), if (mshare >= 0.01) sprintf(", %s of it in manufacturing", cod_pct(mshare)) else "")
  sp <- cod_spec(c, title, sub, list(type = "bar", format = "pct1", value_label = COD_STATE_MEASURES$state_clean_investment$label),
                 cod_state_bars(t, c$variable), notes, COD_STATE_SOURCE, d)
  sp$focus$name <- f$name
  sp$period <- cod_cim_window(q)
  sp
}

cod_build_state_federal_support <- function(c, d, cfg) {
  s <- d$mod_us_states
  t <- cod_state_rank(s, "state_federal_support")
  f <- t[t$state == c$variable, ]
  q <- attr(s, "quarter")
  us <- sum(s$federal, na.rm = TRUE) / sum(s$population[!is.na(s$federal)])
  usd <- function(v) paste0("$", format(round(v), big.mark = ","))
  title <- sprintf("Federal clean-energy support came to %s per person in %s in %s, %s (US: %s)", usd(f$value), f$name,
                   cod_cim_window(q), cod_state_pos(f), usd(us))
  sub <- sprintf("Federal tax credits, grants and the cost of federal loans and guarantees for clean technology, per resident, %s: the top 12 states%s",
                 cod_cim_window(q), if (f$rank > 12) sprintf(" and %s", f$name) else "")
  notes <- sprintf("Loans and loan guarantees count at their cost to the government (the expected subsidy), not the amount lent. 2024 dollars. %s: %s in total.",
                   f$name, cod_usd(f$federal))
  sp <- cod_spec(c, title, sub, list(type = "bar", format = "usd_whole", value_label = COD_STATE_MEASURES$state_federal_support$label),
                 cod_state_bars(t, c$variable), notes, COD_STATE_SOURCE, d)
  sp$focus$name <- f$name
  sp$period <- cod_cim_window(q)
  sp
}
