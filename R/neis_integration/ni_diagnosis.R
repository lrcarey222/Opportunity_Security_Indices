# NEIS integration: strategic diagnosis read from the AIB Explorer (pure; no IO).
# The Explorer's choices are labels. Nothing here, or downstream, turns one into a security target.

ni_fact <- function(x, field = "v") if (is.list(x) && !is.null(names(x)) && field %in% names(x)) x[[field]] else x

# How to read the Explorer's allied-supply status. The engine labels a blank capacity number "covered"
# (R/strategic_position/partner_recs.R), so the status counts as evidence only when the number is there.
ni_supply_reading <- function(status, capacity) {
  if (is.na(ni_or(status, NA))) return("not assessed")
  if (status == "gap") return(if (is.na(capacity)) "gap, no capacity number" else "gap")
  if (is.na(capacity)) "not measured" else "covered"
}

# One row per PAM capability: the Explorer's current reading of the matching cell and layer.
ni_capability_links <- function(chain, brief, partner_recs) {
  do.call(rbind, lapply(names(chain$capabilities), function(id) {
    x <- chain$capabilities[[id]]; cell <- brief$cells[[x$aib_cell]]; f <- function(k) ni_fact(cell[[k]])
    ly <- cell$layers[[x$aib_layer]]; stage <- f("stage_id")
    pr <- partner_recs[which(partner_recs$iso3 == chain$iso3 & partner_recs$tech == chain$technology & partner_recs$supply_chain == stage), , drop = FALSE]
    cap <- if (nrow(pr)) ni_num(pr$partner_trusted_capacity[1]) else NA_real_
    data.frame(pam_capability = id, label = x$label, aib_cell = x$aib_cell, aib_layer = x$aib_layer, aib_nodes = ni_chr(x$aib_nodes), aib_stage = stage,
               aib_choice = ni_fact(ly$choice), aib_fence = ni_fact(ly$fence), aib_cell_choice = f("choice"),
               need = ni_num(f("need")), strategic_value = ni_num(f("siv")), contender_percentile = ni_num(f("cp")),
               us_supply_share = ni_num(f("share")), trusted_supply_share = ni_num(f("trusted_share")),
               top_coercive_supplier = ni_chr(f("coercive_top")), top_coercive_share = ni_num(f("coercive_top_share")),
               partners = ni_chr(f("partners")), allied_supply_status = ni_chr(f("aib_status")), allied_capacity_world_share = cap,
               allied_supply_reading = ni_supply_reading(ni_or(f("aib_status"), NA), cap),
               activities = ni_chr(x$activities), chemistry = x$chemistry, unit = x$unit, unit_long = x$unit_long,
               aib_basis = x$aib_basis, capability_basis = x$capability_basis, atlas_basis = x$atlas_basis, mapping_review = x$mapping_review, note = ni_or(x$note, ""),
               explorer_release = brief$meta$posture_created, stringsAsFactors = FALSE)
  }))
}

# US-assembled cell demand by chemistry in one year (GWh), from PAM's demand segments
ni_cell_demand <- function(bc, year = "2035", case = "central") {
  s <- lapply(bc$segments, function(x) { l <- x$lfp_share[[year]]; if (is.list(l)) l <- ni_or(l[[case]], l$default); c(nmc = x$gwh[[year]][[case]] * (1 - l), lfp = x$gwh[[year]][[case]] * l) }); Reduce(`+`, s)
}

# Supply ladder: from gross allied capacity to supply shown to be qualified and contracted. Computed rungs are filled here;
# a rung nobody has measured stays blank and says so. PAM's own rung is read from PAM's baseline, never typed.
ni_supply_ladder <- function(ladder, graphite_trade, graphite_world, pam_baseline, demand_nmc_cells, price_floor = 4000, makers = c("KOR", "JPN"), year = 2035) {
  # graphite_trade: one row per origin and HS code (iso3, cmd_code, tonnes, usd, partner)
  p <- graphite_trade[graphite_trade$partner, ]; uv <- p$usd / p$tonnes
  w <- graphite_world[graphite_world$year == year, ]; gross <- sum(w$supply_kt[!w$country %in% c("China", "United States", "Total")])
  set <- function(rung, v, id = "US_GRAPHITE") { i <- which(ladder$pam_capability == id & ladder$rung == rung); stopifnot(length(i) == 1); ladder$value_2035[i] <<- round(v, 1) }
  set("Gross capacity outside China", gross)
  key <- c(US_LI_CHEM = "lithium", US_PCAM = "pcam", US_CAM_NMC = "cam_nmc", US_CAM_LFP = "cam_lfp", US_GRAPHITE = "graphite", US_CELLS_NMC = "cells_nmc", US_CELLS_LFP = "cells_lfp")
  for (id in names(key)) { b <- pam_baseline[[key[[id]]]]; set("Counted by PAM as partner supply", if (is.null(b[["par"]])) b[["par_share"]] * demand_nmc_cells else b[["par"]][[as.character(year)]], id) }
  set("Reaching the United States", sum(p$tonnes) / 1000)
  set("Priced like anode material", sum(p$tonnes[uv >= price_floor]) / 1000)
  set("From known anode makers", sum(p$tonnes[p$iso3 %in% makers]) / 1000)
  ladder
}
# the partner graphite figure each evidence case uses
ni_partner_graphite <- function(ladder, case) {
  if (is.null(case)) return(NULL)
  r <- c(recorded = "Reaching the United States", screen_high = "Priced like anode material", screen_low = "From known anode makers")[[case]]
  ladder$value_2035[ladder$pam_capability == "US_GRAPHITE" & ladder$rung == r]
}
