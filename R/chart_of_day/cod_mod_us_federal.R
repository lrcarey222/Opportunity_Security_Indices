# Chart of the Day module: US federal clean-energy spending by instrument (pure), from the NEIS federal spending
# tracker (USAspending.gov accounts and awards, Treasury tax-expenditure estimates; ledger_cells.csv).
# Input: more$us_federal, the ledger: fiscal_year, legislation, scope, tech, stage, archetype, ledger, amount.
#
# Two kinds of dollars must never be added together: a loan's face value (the amount lent or guaranteed) and its
# subsidy cost (what the loan is expected to cost the government). Loans by technology use face value and say so;
# the instrument mix uses cost for every instrument (grant obligations, loan subsidy cost, tax expenditures).

COD_MODULE_US_FEDERAL <- list(templates = c("fed_loans", "fed_instruments"), label = "NEIS federal spending tracker")

COD_FED_SOURCE <- "NEIS federal spending tracker (USAspending.gov; US Treasury tax expenditure estimates)"
COD_FED_LOANS <- c("concessional_loan", "loan_guarantee")
# grant-type spending (obligations): everything that is not a loan, export finance or out of scope
COD_FED_NOT_GRANT <- c(COD_FED_LOANS, "export_finance_promotion", "out_of_scope", "unclassified")

cod_prep_us_federal <- function(more, d) {
  x <- more$us_federal
  if (is.null(x) || !nrow(x)) return(NULL)
  x <- x[x$scope == "in" & !is.na(x$amount), c("fiscal_year", "tech", "stage", "archetype", "ledger", "amount")]
  x
}

#' The last complete fiscal year (config us_federal.last_complete_fy, else the last year with grant obligations
#' before the newest one, which is usually partial).
cod_fed_last_fy <- function(f, cfg) {
  v <- cfg$us_federal$last_complete_fy
  if (!is.null(v)) return(as.integer(v))
  ys <- sort(unique(f$fiscal_year[f$ledger == "obligated"]))
  ys[length(ys) - 1]
}

#' Loans and guarantees (face value) by technology over fiscal years `from`..`to`.
cod_fed_loan_table <- function(f, from, to) {
  l <- f[f$ledger == "loan_face_value" & f$archetype %in% COD_FED_LOANS & f$fiscal_year >= from & f$fiscal_year <= to, ]
  if (!nrow(l)) return(NULL)
  t <- stats::aggregate(amount ~ tech, l, sum)
  t <- t[t$amount > 0, ]
  t <- t[order(-t$amount), ]
  t$share <- t$amount / sum(t$amount)
  t$rank <- seq_len(nrow(t))
  t
}

cod_cand_fed_loans <- function(d, cfg) {
  f <- d$mod_us_federal
  if (is.null(f)) return(NULL)
  to <- cod_fed_last_fy(f, cfg); from <- to - 4L
  t <- cod_fed_loan_table(f, from, to)
  if (is.null(t) || nrow(t) < 4) return(NULL)
  t <- t[t$share >= 0.02, ]
  int <- ifelse(t$rank <= 2, 1.6, ifelse(t$rank <= 4, 1.1, 0.7))
  cod_cand("fed_loans", "loan_face_value", "level", t$tech, "All", rep("USA", nrow(t)), int, TRUE)
}

cod_build_fed_loans <- function(c, d, cfg) {
  f <- d$mod_us_federal
  to <- cod_fed_last_fy(f, cfg); from <- to - 4L
  t <- cod_fed_loan_table(f, from, to)
  x <- t[t$tech == c$tech, ]
  rows <- data.frame(label = t$tech, iso3 = "USA", value = t$amount, highlight = t$tech == c$tech, stringsAsFactors = FALSE)
  nouns <- c(`Electric Grid` = "Grid", Batteries = "Battery", `Electric Vehicles` = "Electric-vehicle", `Green Hydrogen` = "Hydrogen")
  noun <- if (c$tech %in% names(nouns)) nouns[[c$tech]] else c$tech
  pos <- if (x$rank == 1) "the most of any technology" else sprintf("the %s-largest share", cod_ordinal(x$rank))
  title <- sprintf("%s projects got %s in federal loans and loan guarantees in FY%d-%d, %s of the total, %s",
                   noun, cod_usd(x$amount), from, to %% 100, cod_pct(x$share), pos)
  yr <- stats::aggregate(amount ~ fiscal_year, f[f$ledger == "loan_face_value" & f$archetype %in% COD_FED_LOANS &
                                                  f$fiscal_year >= from & f$fiscal_year <= to, ], sum)
  peak <- yr[which.max(yr$amount), ]
  sub <- sprintf("Federal loans and loan guarantees for clean technology by technology, fiscal years %d-%d, amount lent or guaranteed", from, to)
  notes <- sprintf("Face value: the amount lent or guaranteed, not what the loans cost the government (their expected subsidy cost is far smaller). Mostly the Department of Energy's Loan Programs Office. %s in all; FY%d was the largest year (%s). Fiscal years end in September.",
                   cod_usd(sum(t$amount)), peak$fiscal_year, cod_usd(peak$amount))
  s <- cod_spec(c, title, sub, list(type = "bar", format = "usd", value_label = "Loans and guarantees, face value"), rows, notes,
                COD_FED_SOURCE, d)
  s$focus$name <- "United States"
  s$period <- sprintf("FY%d-FY%d", from, to)
  s
}

#' Federal support by instrument and fiscal year, all at cost to the government.
cod_fed_instrument_table <- function(f, from, to) {
  f <- f[f$fiscal_year >= from & f$fiscal_year <= to, ]
  g <- f[f$ledger == "obligated" & !f$archetype %in% COD_FED_NOT_GRANT, ]
  l <- f[f$ledger == "loan_subsidy_cost" & f$archetype %in% COD_FED_LOANS, ]
  tx <- f[f$ledger %in% c("tax_expenditure_revenue_loss", "tax_expenditure_outlays"), ]
  one <- function(x, s) if (nrow(x)) data.frame(x = x$fiscal_year, series = s, value = x$amount) else NULL
  t <- rbind(one(g, "Grants and direct spending"), one(tx, "Tax credits"), one(l, "Loans and guarantees (cost)"))
  if (is.null(t)) return(NULL)
  t <- stats::aggregate(value ~ x + series, t, sum)
  t$value[t$value < 0] <- 0
  t[order(t$x, t$series), ]
}

cod_cand_fed_instruments <- function(d, cfg) {
  f <- d$mod_us_federal
  if (is.null(f)) return(NULL)
  to <- cod_fed_last_fy(f, cfg)
  t <- cod_fed_instrument_table(f, 2018L, to)
  if (is.null(t) || length(unique(t$x)) < 5) return(NULL)
  cod_cand("fed_instruments", "support_by_instrument", "level", "All", "All", "USA", 1.2, TRUE)
}

cod_build_fed_instruments <- function(c, d, cfg) {
  f <- d$mod_us_federal
  to <- cod_fed_last_fy(f, cfg)
  t <- cod_fed_instrument_table(f, 2018L, to)
  last <- t[t$x == to, ]; tot <- sum(last$value)
  first <- t[t$x == min(t$x), ]
  sh <- function(s) sum(last$value[last$series == s]) / tot
  title <- sprintf("Federal support for clean technology reached %s in FY%d, %s more than in FY%d; tax credits were %s of it",
                   cod_usd(tot), to, cod_usd(tot - sum(first$value)), min(t$x), cod_pct(sh("Tax credits")))
  if (tot < sum(first$value)) title <- sprintf("Federal support for clean technology was %s in FY%d, down from %s in FY%d; tax credits were %s of it",
                                               cod_usd(tot), to, cod_usd(sum(first$value)), min(t$x), cod_pct(sh("Tax credits")))
  sub <- sprintf("US federal support for clean technology by instrument, fiscal years %d-%d, cost to the government", min(t$x), to)
  notes <- sprintf("Grants and direct spending: obligations. Tax credits: Treasury estimates of revenue forgone plus refundable or direct-pay outlays. Loans and guarantees: their expected subsidy cost, not the amount lent (%s in FY%d at face value). Nominal dollars; fiscal years end in September.",
                   cod_usd(sum(f$amount[f$ledger == "loan_face_value" & f$archetype %in% COD_FED_LOANS & f$fiscal_year == to])), to)
  series <- c("Tax credits", "Grants and direct spending", "Loans and guarantees (cost)")
  s <- cod_spec(c, title, sub, list(type = "stacked_bar", format = "usd", y_label = "Federal support, cost to the government",
                                    series = I(series),
                                    colors = list(`Tax credits` = "#f58229", `Grants and direct spending` = "#1a8bb5",
                                                  `Loans and guarantees (cost)` = "#5bc5c4")),
                t[, c("x", "series", "value")], notes, COD_FED_SOURCE, d)
  s$focus$name <- "United States"
  s$period <- sprintf("FY%d-FY%d", min(t$x), to)
  s
}
