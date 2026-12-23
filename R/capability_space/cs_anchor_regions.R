# Anchor role, regional dependence: bounds on county auto employment where CBP withholds it.
#
# County employment in NAICS 3361-3363 is withheld for most counties that host an assembly plant (one employer
# dominates the cell), in CBP and QCEW alike. CBP still publishes establishment counts by employment-size class,
# so a county's auto employment can be bracketed: lower = sum(estab x class lower bound), upper = sum(estab x
# class upper bound), with the open top class (1,000+ or 5,000+) unbounded and the upper bound then capped by
# the county's manufacturing (or total) employment. Where CBP reports the employment cell itself, it is used
# exactly. Nothing is imputed: every result is an interval, and statements are made only where the whole interval
# supports them (e.g. "auto is at least 25% of manufacturing employment").

# Size-class label -> employment range. Returns data.frame(lower, upper); NA for the all-establishments total.
cs_anchor_size_range <- function(label) {
  x <- tolower(gsub(",", "", as.character(label)))
  n <- regmatches(x, gregexpr("[0-9]+", x))
  lower <- rep(NA_real_, length(x)); upper <- rep(NA_real_, length(x))
  for (i in seq_along(x)) {
    v <- as.numeric(n[[i]])
    if (grepl("^all ", x[i]) || !length(v)) next
    if (grepl("less than", x[i])) { lower[i] <- 0; upper[i] <- v[1] - 1 }
    # The pre-2017 "1 to 4" class also holds establishments with no paid employees in the mid-March pay period
    # (CBP counts any establishment with payroll during the year), so its floor is 0, as for "less than 5".
    else if (identical(v[1:2], c(1, 4))) { lower[i] <- 0; upper[i] <- 4 }
    else if (grepl("or more", x[i])) { lower[i] <- v[1]; upper[i] <- Inf }
    else if (length(v) >= 2) { lower[i] <- v[1]; upper[i] <- v[2] }
    else { lower[i] <- v[1]; upper[i] <- v[1] }
  }
  data.frame(lower = lower, upper = upper)
}

# Drop aggregate classes that would double-count: within one county x code x year, a class whose range contains
# another published class's range (e.g. "1,000 or more" alongside "1,000 to 1,499") is removed.
cs_anchor_leaf_classes <- function(sz) {
  sz <- sz[!is.na(sz$lower), ]
  if (!nrow(sz)) return(sz)
  # The class structure is the same for every county in a year, so containment is decided once per year on the
  # distinct (lower, upper) pairs, then applied to all rows.
  drop <- logical(nrow(sz))
  for (y in unique(sz$year)) {
    iy <- which(sz$year == y)
    cls <- unique(sz[iy, c("lower", "upper")])
    agg <- vapply(seq_len(nrow(cls)), function(a) {
      o <- cls[-a, , drop = FALSE]
      any(o$lower >= cls$lower[a] & o$upper <= cls$upper[a] & (o$lower > cls$lower[a] | o$upper < cls$upper[a]))
    }, logical(1))
    bad <- cls[agg, , drop = FALSE]
    if (nrow(bad)) drop[iy] <- paste(sz$lower[iy], sz$upper[iy]) %in% paste(bad$lower, bad$upper)
  }
  sz[!drop, ]
}

# County x year bounds on auto employment (sum over the codes in sz).
#   sz: year, naics, state, county, size_label, estab (one row per size class; the all-establishments row allowed)
#   reported: year, naics, state, county, emp  (CBP employment cells with status reported; may be empty)
#   totals: year, state, county, mfg_emp, total_emp (CBP county totals; NA when withheld)
# Returns year, state, county, auto_estab, lower, upper, exact (TRUE when every code's employment was reported),
# cap_source ("manufacturing", "all industries" or "none"), mfg_emp, total_emp, share_mfg_lower/upper,
# share_total_lower/upper.
cs_anchor_auto_bounds <- function(sz, reported, totals) {
  r <- cs_anchor_size_range(sz$size_label)
  sz$lower <- r$lower; sz$upper <- r$upper
  leaf <- cs_anchor_leaf_classes(sz)
  # A missing establishment count is not read as zero: the county x code x year becomes unbounded above.
  leaf$est <- ifelse(is.na(leaf$estab), 0, leaf$estab)
  leaf$hi_part <- ifelse(is.na(leaf$estab), Inf, ifelse(leaf$est > 0, leaf$est * leaf$upper, 0))
  per <- stats::aggregate(cbind(lo = est * lower, hi = hi_part, n = est) ~
                            year + naics + state + county, data = leaf, FUN = sum)
  rk <- paste(reported$year, reported$naics, reported$state, reported$county)
  pk <- paste(per$year, per$naics, per$state, per$county)
  m <- match(pk, rk)
  per$exact <- !is.na(m) & !is.na(reported$emp[m])
  per$lo[per$exact] <- reported$emp[m[per$exact]]; per$hi[per$exact] <- reported$emp[m[per$exact]]
  agg <- stats::aggregate(cbind(lower = lo, upper = hi, auto_estab = n, n_exact = exact, n_codes = 1) ~
                            year + state + county, data = per, FUN = sum)
  agg$exact <- agg$n_exact == agg$n_codes
  tk <- match(paste(agg$year, agg$state, agg$county), paste(totals$year, totals$state, totals$county))
  agg$mfg_emp <- totals$mfg_emp[tk]; agg$total_emp <- totals$total_emp[tk]
  cap <- ifelse(!is.na(agg$mfg_emp), agg$mfg_emp, agg$total_emp)
  agg$cap_source <- ifelse(!is.na(agg$mfg_emp), "manufacturing", ifelse(!is.na(agg$total_emp), "all industries", "none"))
  agg$upper <- ifelse(!is.na(cap), pmin(agg$upper, cap), agg$upper)
  agg$lower <- pmin(agg$lower, agg$upper)
  agg$share_mfg_lower <- ifelse(!is.na(agg$mfg_emp) & agg$mfg_emp > 0, agg$lower / agg$mfg_emp, NA_real_)
  agg$share_mfg_upper <- ifelse(!is.na(agg$mfg_emp) & agg$mfg_emp > 0, pmin(1, agg$upper / agg$mfg_emp), NA_real_)
  agg$share_total_lower <- ifelse(!is.na(agg$total_emp) & agg$total_emp > 0, agg$lower / agg$total_emp, NA_real_)
  agg$share_total_upper <- ifelse(!is.na(agg$total_emp) & agg$total_emp > 0, pmin(1, agg$upper / agg$total_emp), NA_real_)
  agg$n_exact <- NULL; agg$n_codes <- NULL
  agg[order(agg$year, agg$state, agg$county), ]
}

# Counties by dependence threshold, per year: "certain" when the lower bound meets the threshold, "possible" when
# only the upper bound does. Employment in certain counties is summed from lower bounds (a floor).
# CBP employment (the exact cells and the manufacturing denominators) is noise-infused from reference year 2007, so a
# lower bound just above a threshold is not strictly certain; counties_certain_margin counts only those whose lower
# bound clears the threshold by `margin` (relative), beyond typical noise ranges (CBP flags J at 5% or more).
cs_anchor_dependence_summary <- function(b, thresholds = c(0.10, 0.25, 0.50), share = c("mfg", "total"), margin = 0.05) {
  share <- match.arg(share)
  lo <- b[[paste0("share_", share, "_lower")]]; hi <- b[[paste0("share_", share, "_upper")]]
  out <- do.call(rbind, lapply(sort(unique(b$year)), function(y) do.call(rbind, lapply(thresholds, function(t) {
    i <- b$year == y
    data.frame(year = y, share_of = share, threshold = t,
               counties_certain = sum(i & !is.na(lo) & lo >= t),
               counties_certain_margin = sum(i & !is.na(lo) & lo >= t * (1 + margin)),
               counties_possible = sum(i & !is.na(hi) & hi >= t & !(!is.na(lo) & lo >= t)),
               counties_unknown_denominator = sum(i & is.na(lo)),
               auto_emp_floor_in_certain = sum(b$lower[i & !is.na(lo) & lo >= t]))
  }))))
  out
}
