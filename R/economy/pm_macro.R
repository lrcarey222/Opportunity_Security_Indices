# Macro conditions for the economic outputs (pure; no IO). Method: docs/portfolio/ECONOMIC_IMPACT.md, "Macro conditions".

# Commuting-zone unemployment and slack tier. counties: fips, cz, labour_force, unemployed (summed over the chosen years).
# Tiers are cut on the percentile of the zone's unemployment rate, weighted by labour force (mid-point rank).
pmm_cz_tiers <- function(counties, tiers) {
  z <- stats::aggregate(counties[, c("labour_force", "unemployed")], list(cz = counties$cz), sum)
  z$rate <- z$unemployed / z$labour_force; z <- z[order(z$rate), ]
  z$percentile <- (cumsum(z$labour_force) - z$labour_force / 2) / sum(z$labour_force)
  up <- vapply(tiers, function(t) t$upto, numeric(1))
  z$tier <- names(tiers)[vapply(z$percentile, function(p) which(p <= up + 1e-12)[1], integer(1))]
  z
}

# Net share of a direct job by tier under a national condition, kept inside bounds.
pmm_net_share <- function(tier, tiers, multiplier = 1, bounds = c(0, 1)) {
  s <- vapply(tiers, function(t) t$net_share, numeric(1))[tier]; s[is.na(tier)] <- tiers$average$net_share
  unname(pmin(bounds[2], pmax(bounds[1], s * multiplier)))
}

# Direct and net direct jobs of a portfolio by siting rule. site_shares(capability) returns state, district (here the tier) and
# share, as pol_site_shares; sites with an unknown county count as average.
pmm_net_jobs <- function(added, site_shares, tiers, multiplier, bounds) {
  z <- list(direct_jobs = sum(added$jobs), net_direct_jobs = 0, jobs_in_distressed = 0)
  for (i in seq_len(nrow(added))) {
    s <- site_shares(added$capability_id[i]); j <- added$jobs[i] * s$share
    z$net_direct_jobs <- z$net_direct_jobs + sum(j * pmm_net_share(s$district, tiers, multiplier, bounds))
    z$jobs_in_distressed <- z$jobs_in_distressed + sum(j[s$district %in% c("distressed", "severe")])
  }
  as.data.frame(z)
}

# Overrides (dotted config paths) for one interest-rate case: private debt and equity costs, the federal loan rate, and who
# lends. lender "private" removes the federal loan and uses the plant's own debt at private_share.
pmm_rate_override <- function(plants, packages, shift, lender = c("federal", "private"), private_share = NULL) {
  lender <- match.arg(lender); o <- list()
  for (n in names(plants)) for (k in c("cost_of_debt", "cost_of_equity")) o[[paste("plants", n, k, sep = ".")]] <- plants[[n]][[k]] + shift
  if (!is.null(private_share)) for (n in names(plants)) o[[paste("plants", n, "debt_share", sep = ".")]] <- private_share
  for (n in names(packages)) if (!is.null(packages[[n]]$public_loan_rate)) {
    o[[paste("packages", n, "public_loan_rate", sep = ".")]] <- if (lender == "federal") packages[[n]]$public_loan_rate + shift else NA_real_
    if (lender == "private") o[[paste("packages", n, "debt_share", sep = ".")]] <- private_share
  }
  o
}
