# Chart of the Day module: US grid reliability by state (pure), from Form EIA-861 (US Energy Information Administration,
# public domain). Input: more$eia861, a named list year -> sheet "Reliability_States" of Reliability_<year>.xlsx read
# with col_names = FALSE (two header rows, then one row per utility x state).
#
# The measure is SAIDI with major event days: the average minutes a customer went without power in the year, storms
# included (what customers lived through). Each utility reports under the IEEE 1366 standard or another standard; the
# IEEE figure is used when present, else the other one (EIA's "any standard" state totals do the same), and a state's
# figure is the customer-weighted mean of its utilities.

COD_MODULE_GRID_RELIABILITY <- list(templates = c("grid_reliability"), label = "Form EIA-861 reliability")

COD_REL_SOURCE <- "US Energy Information Administration, Form EIA-861"

#' One sheet -> utility rows: state, customers, saidi (minutes, with major events).
cod_rel_utilities <- function(x) {
  x <- as.data.frame(x, stringsAsFactors = FALSE)
  if (nrow(x) < 3 || ncol(x) < 24) return(NULL)
  # the header row names the columns ("State", "Number of Customers"); a row above it marks where the "Other
  # Standard" block starts. 2020 has two header rows ("SAIDI With MED"); 2025 three ("SAIDI (minutes per year)" under
  # "All Events (With Major Event Days)"). In both, a block's first SAIDI column is the one with major events.
  top <- min(6, nrow(x))
  hr <- which(vapply(seq_len(top), function(i) { r <- as.character(unlist(x[i, ])); "State" %in% r && "Number of Customers" %in% r }, logical(1)))[1]
  if (is.na(hr)) return(NULL)
  h <- as.character(unlist(x[hr, ]))
  other <- which(apply(x[seq_len(hr - 1), , drop = FALSE], 2, function(v) any(grepl("Other Standard", v))))[1]
  if (is.na(other)) return(NULL)
  col <- function(pat, from, to) { j <- which(grepl(pat, h)); j <- j[j >= from & j < to]; if (length(j)) j[1] else NA }
  num <- function(v) suppressWarnings(as.numeric(v))
  js <- col("^State$", 1, other)
  ji <- c(saidi = col("^SAIDI", 1, other), cust = col("^Number of Customers$", 1, other))
  jo <- c(saidi = col("^SAIDI", other, ncol(x) + 1), cust = col("^Number of Customers$", other, ncol(x) + 1))
  if (anyNA(c(js, ji, jo))) return(NULL)
  b <- x[-seq_len(hr), ]
  si <- num(b[[ji["saidi"]]]); ci <- num(b[[ji["cust"]]])
  so <- num(b[[jo["saidi"]]]); co <- num(b[[jo["cust"]]])
  ieee <- !is.na(si) & !is.na(ci) & ci > 0
  out <- data.frame(state = as.character(b[[js]]), saidi = ifelse(ieee, si, so), customers = ifelse(ieee, ci, co),
                    stringsAsFactors = FALSE)
  out[!is.na(out$saidi) & !is.na(out$customers) & out$customers > 0 & out$saidi >= 0, ]
}

#' Customer-weighted SAIDI by state for one year.
cod_rel_states <- function(x) {
  u <- cod_rel_utilities(x)
  if (is.null(u) || !nrow(u)) return(NULL)
  st <- cod_us_states()
  u <- u[u$state %in% names(st), ]
  w <- tapply(u$saidi * u$customers, u$state, sum) / tapply(u$customers, u$state, sum)
  data.frame(state = names(w), name = unname(st[names(w)]), saidi = as.numeric(w),
             customers = as.numeric(tapply(u$customers, u$state, sum)[names(w)]), stringsAsFactors = FALSE)
}

cod_prep_grid_reliability <- function(more, d) {
  e <- more$eia861
  if (is.null(e) || !length(e)) return(NULL)
  out <- do.call(rbind, lapply(names(e), function(y) {
    s <- cod_rel_states(e[[y]])
    if (is.null(s)) return(NULL)
    s$year <- as.integer(y)
    s
  }))
  if (is.null(out) || !nrow(out)) return(NULL)
  out
}

#' The latest year, ranked from the longest outages down.
cod_rel_rank <- function(r) {
  last <- max(r$year)
  t <- r[r$year == last, ]
  t <- t[order(-t$saidi), ]
  t$rank <- seq_len(nrow(t)); t$n <- nrow(t)
  us <- sum(t$saidi * t$customers) / sum(t$customers)
  attr(t, "us") <- us
  t
}

cod_cand_grid_reliability <- function(d, cfg) {
  r <- d$mod_grid_reliability
  if (is.null(r)) return(NULL)
  t <- cod_rel_rank(r)
  if (nrow(t) < 40) return(NULL)
  int <- ifelse(t$rank <= 5, 1.6, ifelse(t$rank <= 12, 1.1, ifelse(t$rank > t$n - 5, 1.0, 0.5)))
  cod_cand("grid_reliability", t$state, "level", "Electric Grid", "Deployment", rep("USA", nrow(t)), int, TRUE)
}

#' 754 minutes -> "12.6 hours"; under two hours in minutes. `hours = TRUE` forces hours (so two figures compared in one
#' sentence share a unit).
cod_rel_time <- function(m, hours = m >= 120) {
  if (hours) sprintf("%s hours", formatC(m / 60, format = "f", digits = 1)) else sprintf("%d minutes", round(m))
}

cod_build_grid_reliability <- function(c, d, cfg) {
  r <- d$mod_grid_reliability
  t <- cod_rel_rank(r)
  f <- t[t$state == c$variable, ]
  last <- max(r$year); us <- attr(t, "us")
  prev <- r[r$state == c$variable & r$year < last, ]
  prev <- prev[order(-prev$year), ][1, ]
  pos <- if (f$rank == 1) "the longest of the 50 states and DC" else if (f$rank == f$n) "the shortest of the 50 states and DC"
         else sprintf("the %s-longest of the 50 states and DC", cod_ordinal(f$rank))
  hrs <- max(f$saidi, prev$saidi, na.rm = TRUE) >= 120
  then <- if (is.na(prev$saidi)) "" else {
    ch <- f$saidi / prev$saidi - 1
    if (abs(ch) < 0.1) sprintf(", about the same as in %d", prev$year)
    else sprintf(", %s from %s in %d", if (ch > 0) "up" else "down", cod_rel_time(prev$saidi, hrs), prev$year)
  }
  title <- sprintf("Electricity customers in %s went without power for %s on average in %d%s, %s (US average: %s)",
                   f$name, cod_rel_time(f$saidi, hrs), last, then, pos, cod_rel_time(us, us >= 120))
  top <- utils::head(t, 12)
  rows <- if (!c$variable %in% top$state) rbind(top, f) else top
  out <- data.frame(label = paste0(rows$rank, ". ", rows$name), iso3 = rows$state, value = rows$saidi,
                    highlight = rows$state == c$variable, stringsAsFactors = FALSE)
  sub <- sprintf("Average minutes without power per customer in %d, storms and other major events included: the 12 states with the longest outages%s",
                 last, if (f$rank > 12) sprintf(" and %s", f$name) else "")
  notes <- sprintf("SAIDI (system average interruption duration index), including major event days, customer-weighted across each state's utilities (IEEE 1366 standard where reported), so a state's figure can differ a little from EIA's own state totals. %s customers in %s. US average: customer-weighted across all states.",
                   format(round(f$customers), big.mark = ","), f$name)
  s <- cod_spec(c, title, sub, list(type = "bar", format = "num", value_label = "Minutes without power per customer"), out, notes,
                sprintf("%s, %s", COD_REL_SOURCE, paste(sort(unique(r$year)), collapse = " and ")), d)
  s$focus$name <- f$name
  s$period <- as.character(last)
  s
}
