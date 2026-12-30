# Industrial Capability Space: extensibility helpers (brief Phase 6). Pure functions; no IO.
# Used by scripts/68_capability_space_extensibility_demo.R to show that a new technology (a mapping file) and a
# new country (a geo_id filter on existing observations) need no code or schema change.

# Base capability of a manifestation id (CAP-DES-003-grid-inverter -> CAP-DES-003); capabilities pass through.
cs_base_capability <- function(id) sub("^(CAP-[A-Z]{3}-[0-9]{3}).*$", "\\1", id)

# For every requirement of the activities whose id starts with `prefix`, list the other activities that
# require the same capability or the same base capability. Shows how much of a new technology the registry
# already describes.
cs_capability_reuse <- function(apps, prefix = "GRD-") {
  apps$base <- cs_base_capability(apps$capability_id)
  new <- apps[startsWith(apps$activity_id, prefix), ]
  old <- apps[!startsWith(apps$activity_id, prefix), ]
  rows <- lapply(seq_len(nrow(new)), function(i) {
    same <- old[old$capability_id == new$capability_id[i], ]
    base <- old[old$base == new$base[i] & old$capability_id != new$capability_id[i], ]
    data.frame(activity_id = new$activity_id[i], capability_id = new$capability_id[i], base_capability = new$base[i],
               essentiality = new$essentiality[i],
               n_pilot_same = length(unique(same$activity_id)),
               pilot_same = paste(sort(unique(same$activity_id)), collapse = ";"),
               n_pilot_base_only = length(setdiff(unique(base$activity_id), unique(same$activity_id))),
               pilot_base_only = paste(sort(setdiff(unique(base$activity_id), unique(same$activity_id))), collapse = ";"),
               reuse = if (nrow(same)) "same_capability" else if (nrow(base)) "same_base_capability" else "new_to_registry")
  })
  do.call(rbind, rows)
}

# Revealed comparative advantage of a product group, from HS6 export observations of a subset of countries.
#   exports: data.frame(geo_id, period, code, value, world_share) for the reporters held in the observation
#            store (Atlas keeps product rows for the core countries only); world_share is the country's share
#            of world exports of the code, computed by the source over all countries.
#   totals:  data.frame(geo_id, period, value) total merchandise exports for ALL countries (the world total).
#   groups:  data.frame(code, group)
# World exports of a code are backed out as value / world_share (identical across reporters up to
# rounding; the median is used), so the world denominator covers every country, not only the reporters.
# RCA = (group exports_c / total_c) / (world group exports / world total exports). Countries without product
# rows are not in the result (NA, not 0). n_codes_present counts the group's codes with any world trade.
cs_group_rca <- function(exports, totals, groups) {
  ex <- exports[!is.na(exports$value), ]
  wv <- ex[!is.na(ex$world_share) & ex$world_share > 0 & ex$value > 0, ]
  wv$w <- wv$value / wv$world_share
  wcode <- stats::aggregate(w ~ period + code, data = wv, FUN = stats::median)
  wcode <- merge(wcode, groups, by = "code")
  wg <- stats::aggregate(w ~ period + group, data = wcode, FUN = sum)
  names(wg)[names(wg) == "w"] <- "world_group"
  npres <- stats::aggregate(code ~ period + group, data = wcode, FUN = function(x) length(unique(x)))
  names(npres)[names(npres) == "code"] <- "n_codes_present"
  nmap <- stats::aggregate(code ~ group, data = unique(groups), FUN = function(x) length(unique(x)))
  names(nmap)[names(nmap) == "code"] <- "n_codes_mapped"
  tw <- stats::aggregate(value ~ period, data = totals[!is.na(totals$value), ], FUN = sum)
  names(tw)[names(tw) == "value"] <- "world_total"
  ce <- merge(ex, groups, by = "code")
  g <- stats::aggregate(value ~ geo_id + period + group, data = ce, FUN = sum)
  tt <- totals[!is.na(totals$value) & totals$geo_id %in% unique(ex$geo_id), ]
  names(tt)[names(tt) == "value"] <- "total"
  grid <- merge(tt[, c("geo_id", "period", "total")], unique(groups["group"]), by = NULL)
  grid <- grid[paste(grid$geo_id, grid$period) %in% paste(ex$geo_id, ex$period), ]
  out <- merge(grid, g, by = c("geo_id", "period", "group"), all.x = TRUE)
  out$value[is.na(out$value)] <- 0          # the reporter has product rows that year, none in this group
  out <- merge(merge(merge(out, wg, by = c("period", "group")), tw, by = "period"), npres, by = c("period", "group"))
  out <- merge(out, nmap, by = "group")
  out$rca <- (out$value / out$total) / (out$world_group / out$world_total)
  out$world_share <- out$value / out$world_group
  out[order(out$group, out$geo_id, out$period), c("geo_id", "period", "group", "value", "total", "world_group",
                                                  "world_share", "rca", "n_codes_present", "n_codes_mapped")]
}

# A country's share of patent grants in each CPC scope, relative to its share of all grants (a patent RCA).
#   counts: data.frame(geo_id, period, scope, value) fractional counts; totals: data.frame(geo_id, period, value)
cs_patent_specialization <- function(counts, totals) {
  wt <- stats::aggregate(value ~ period + scope, data = counts, FUN = sum)
  names(wt)[3] <- "world_scope"
  wa <- stats::aggregate(value ~ period, data = totals, FUN = sum)
  names(wa)[2] <- "world_all"
  names(totals)[names(totals) == "value"] <- "total"
  out <- merge(merge(merge(counts, totals, by = c("geo_id", "period")), wt, by = c("period", "scope")), wa, by = "period")
  out$share_of_scope <- out$value / out$world_scope
  out$specialization <- out$share_of_scope / (out$total / out$world_all)
  out[order(out$scope, out$geo_id, out$period), c("geo_id", "period", "scope", "value", "share_of_scope", "specialization")]
}
