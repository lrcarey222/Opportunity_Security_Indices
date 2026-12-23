# Anchor role at labour-market level: county -> 2020 commuting zone (USDA ERS) crosswalk and aggregation (pure).
#
# The ERS 2020 commuting zones are defined on 2020-vintage counties (with Connecticut's planning regions). CBP
# 1998-2023 also carries older county codes, mapped here through documented Census FIPS changes. A legacy code whose
# successors all fall in one CZ maps exactly; one split across CZs is assigned to the CZ of its larger successor and
# marked partial. US territories outside the ERS CZ system stay unmapped.

CS_CZ_LEGACY <- data.frame(
  county_fips = c("12025", "46113", "51515", "51560", "02270", "02261", "02201", "02232", "02280",
                  "09001", "09003", "09005", "09007", "09009", "09011", "09013", "09015"),
  successor_fips = c("12086", "46102", "51019", "51005", "02158", "02063", "02198", "02105", "02195",
                     rep("09110", 8)),
  mapping_quality = c("exact", "exact", "exact", "exact", "exact", "exact", "partial", "partial", "partial",
                      rep("exact", 8)),
  note = c("Dade County renamed Miami-Dade (1997)", "Shannon County renamed Oglala Lakota (2015)",
           "Bedford city merged into Bedford County (2013)", "Clifton Forge city merged into Alleghany County (2001)",
           "Wade Hampton renamed Kusilvak (2015)", "Valdez-Cordova split into Chugach and Copper River (2019), both in one CZ",
           "Prince of Wales-Outer Ketchikan split (2008) across CZs; assigned to Prince of Wales-Hyder",
           "Skagway-Hoonah-Angoon split (2007) across CZs; assigned to Hoonah-Angoon",
           "Wrangell-Petersburg split (2008) across CZs; assigned to Petersburg",
           rep("Connecticut county replaced by planning regions (2022); every CT planning region is in one CZ", 8)),
  stringsAsFactors = FALSE)

# ERS file (FIPStxt, CountyName, StateName, CZ2020, CZName, ...) -> concordance with legacy codes appended.
cs_cz_crosswalk <- function(ers) {
  cw <- data.frame(county_fips = sprintf("%05s", ers$FIPStxt), county_name = ers$CountyName, state_name = ers$StateName,
                   cz2020 = as.character(ers$CZ2020), cz_name = ers$CZName, mapping_quality = "exact",
                   note = "ERS 2020 commuting zones", stringsAsFactors = FALSE)
  cw$county_fips <- gsub(" ", "0", cw$county_fips)
  lg <- CS_CZ_LEGACY[!CS_CZ_LEGACY$county_fips %in% cw$county_fips, ]
  m <- match(lg$successor_fips, cw$county_fips)
  if (anyNA(m)) stop("Legacy successor not in the ERS file: ", paste(lg$successor_fips[is.na(m)], collapse = ", "))
  add <- data.frame(county_fips = lg$county_fips, county_name = NA_character_, state_name = cw$state_name[m],
                    cz2020 = cw$cz2020[m], cz_name = cw$cz_name[m], mapping_quality = lg$mapping_quality,
                    note = lg$note, stringsAsFactors = FALSE)
  out <- rbind(cw, add)
  out[order(out$county_fips), ]
}

# County panel (county_fips, year, value) -> CZ panel. A CZ-year value is the sum over its member counties and is NA
# when it cannot be known:
#   - a member county's value is NA (withheld) in that year; or
#   - from `strict_from` (2017, when CBP stops publishing small county cells) a member county that appears in the panel
#     in some year is absent in that year, so its absence cannot be read as zero.
# Before strict_from an absent member county contributes zero (CBP then publishes every cell with an establishment).
# n_members_missing counts the absent members. Counties absent from the crosswalk are dropped and counted.
cs_cz_aggregate_panel <- function(panel, cw, strict_from = 2017) {
  m <- match(panel$county_fips, cw$county_fips)
  p <- panel[!is.na(m), ]
  p$cz2020 <- cw$cz2020[m[!is.na(m)]]
  members <- tapply(p$county_fips, p$cz2020, function(z) length(unique(z)))
  agg <- stats::aggregate(value ~ cz2020 + year, data = transform(p, value = ifelse(is.na(value), Inf, value)), FUN = sum,
                          na.action = stats::na.pass)
  present <- stats::aggregate(county_fips ~ cz2020 + year, data = p, FUN = function(z) length(unique(z)))
  agg$n_members_missing <- as.integer(members[agg$cz2020]) - present$county_fips[match(paste(agg$cz2020, agg$year),
                                                                                        paste(present$cz2020, present$year))]
  agg$value[!is.finite(agg$value)] <- NA_real_
  agg$value[agg$year >= strict_from & agg$n_members_missing > 0] <- NA_real_
  attr(agg, "n_unmapped_rows") <- sum(is.na(m))
  agg
}

# County bounds (cs_anchor_auto_bounds output with county_fips) -> CZ bounds. lower and upper are summed over the
# counties with auto establishments; the manufacturing and total denominators come from `totals` (county_fips, year,
# mfg_emp, total_emp) over EVERY member county of the CZ (via cs_cz_aggregate_panel: withheld -> NA; before 2017 an
# absent county row is zero), not only from the auto counties.
cs_cz_aggregate_bounds <- function(b, cw, totals) {
  m <- match(b$county_fips, cw$county_fips)
  b <- b[!is.na(m), ]; b$cz2020 <- cw$cz2020[m[!is.na(m)]]
  key <- paste(b$cz2020, b$year)
  out <- do.call(rbind, lapply(split(b, key), function(d) data.frame(
    cz2020 = d$cz2020[1], year = d$year[1], n_auto_counties = nrow(d), lower = sum(d$lower), upper = sum(d$upper),
    exact = all(d$exact), stringsAsFactors = FALSE)))
  den <- function(col) {
    a <- cs_cz_aggregate_panel(data.frame(county_fips = totals$county_fips, year = totals$year, value = totals[[col]]), cw)
    setNames(a$value, paste(a$cz2020, a$year))
  }
  mf <- den("mfg_emp"); tt <- den("total_emp")
  k <- paste(out$cz2020, out$year)
  out$mfg_emp <- unname(mf[k]); out$total_emp <- unname(tt[k])
  out$upper <- ifelse(!is.na(out$mfg_emp), pmin(out$upper, out$mfg_emp), out$upper)
  out$lower <- pmin(out$lower, out$upper)
  out$share_mfg_lower <- ifelse(!is.na(out$mfg_emp) & out$mfg_emp > 0, out$lower / out$mfg_emp, NA_real_)
  out$share_mfg_upper <- ifelse(!is.na(out$mfg_emp) & out$mfg_emp > 0, pmin(1, out$upper / out$mfg_emp), NA_real_)
  out$share_total_lower <- ifelse(!is.na(out$total_emp) & out$total_emp > 0, out$lower / out$total_emp, NA_real_)
  out$share_total_upper <- ifelse(!is.na(out$total_emp) & out$total_emp > 0, pmin(1, out$upper / out$total_emp), NA_real_)
  rownames(out) <- NULL
  out[order(out$year, out$cz2020), ]
}
