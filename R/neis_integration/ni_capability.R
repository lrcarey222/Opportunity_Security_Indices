# NEIS integration: industrial capability evidence for PAM (pure; no IO). Needs R/portfolio (pm_econ.R, pm_build.R) loaded:
# every economic test below is PAM's own plant calculation, asked a different question.
#   existing capability   plants the United States already runs, from PAM's register, with owner and technology source
#   potential capability  what a supported plant would leave behind: does it keep running, and would it be rebuilt, once the
#                         price contract, loan and tax credit are gone?

# Requirements of one step, from the module's own file or the pinned copy. No score, no weight.
ni_requirement_links <- function(chain, activities) {
  do.call(rbind, lapply(names(chain$capabilities), function(id) do.call(rbind, lapply(unlist(chain$capabilities[[id]]$activities), function(a) {
    act <- activities[[a]]; if (is.null(act)) return(NULL)
    do.call(rbind, lapply(act$requires, function(r) data.frame(pam_capability = id, activity = a, activity_name = act$name, capability = r$cap, capability_name = ni_or(r$name, r$cap),
      need = r$need, nature = r$nature, confidence = r$confidence, basis = r$basis, evidence = r$evidence, source = act$source, stringsAsFactors = FALSE)))
  }))))
}

# The US base today, step by step, from PAM's plant register. Technology source comes from the Capability module (cells only).
ni_us_base <- function(chain, plants, cells) {
  chem <- c(lfp = "lfp", nmc = "nmc", nmc_nca = "nmc", na = "both")
  d <- plants; d$chem <- unname(chem[d$chem_group]); d$nameplate_model <- as.numeric(d$nameplate_model)
  tech <- cells$technology_source[match(d$plant_id, cells$pipeline_plant_id)]; link <- cells$chinese_link[match(d$plant_id, cells$pipeline_plant_id)]
  org <- ifelse(d$stage != "cells", NA, ifelse(!is.na(link) & link != "none", "Chinese link", ifelse(grepl("LG|SK On|Samsung|Panasonic|Toyota", tech), "Korean or Japanese", "US or other")))
  do.call(rbind, lapply(names(chain$capabilities), function(id) {
    x <- chain$capabilities[[id]]; k <- d[d$stage == x$register_stage & (x$chemistry == "both" | is.na(d$chem) | d$chem == x$chemistry), ]
    live <- k$status %in% c("operating", "ramping"); s <- function(i) if (sum(i, na.rm = TRUE) == 1) NA_real_ else sum(k$nameplate_model[i], na.rm = TRUE)   # one plant's size is left blank: some sources allow totals only
    o <- org[match(k$plant_id, d$plant_id)]
    data.frame(pam_capability = id, unit = x$unit, plants_running = sum(live), capacity_running = s(live), plants_building = sum(k$status == "under_construction"), capacity_building = s(k$status == "under_construction"),
               plants_announced = sum(k$status %in% c("announced", "pre_fid")), capacity_announced = s(k$status %in% c("announced", "pre_fid")),
               plants_stopped = sum(k$status %in% c("paused", "cancelled")), capacity_stopped = s(k$status %in% c("paused", "cancelled")),
               running_korean_japanese = if (x$register_stage == "cells") s(live & o == "Korean or Japanese") else NA, running_chinese_link = if (x$register_stage == "cells") s(live & o == "Chinese link") else NA,
               running_us_other = if (x$register_stage == "cells") s(live & o == "US or other") else NA,
               reading = if (!any(live)) "no commercial plant running" else if (sum(live) < 3) "one or two plants running" else "several plants running", stringsAsFactors = FALSE)
  }))
}

# One row per battery plant: its id in each module and the shared step it belongs to, so a project can be followed from one module to
# the next. Ids and joins only. Names, capacity and status stay in PAM's plant register, which carries the sources' terms.
ni_project_links <- function(chain, plants, cells) {
  chem <- c(lfp = "lfp", nmc = "nmc", nmc_nca = "nmc", na = "both"); cp <- chain$capabilities; k <- match(plants$plant_id, cells$pipeline_plant_id)
  id <- vapply(seq_len(nrow(plants)), function(i) { ch <- ni_or(unname(chem[plants$chem_group[i]]), "both"); hit <- names(cp)[vapply(cp, function(x) x$register_stage == plants$stage[i] && (x$chemistry == "both" || ch == "both" || x$chemistry == ch), logical(1))]; if (length(hit)) paste(hit, collapse = ";") else NA_character_ }, character(1))
  first <- sub(";.*", "", id); cell <- function(f) vapply(first, function(x) if (is.na(x)) NA_character_ else ni_chr(cp[[x]][[f]]), character(1))
  data.frame(pam_plant_id = plants$plant_id, pam_capability = id, capability_plant_id = cells$plant_id[k], aib_cell = unname(cell("aib_cell")), aib_nodes = unname(cell("aib_nodes")), activities = unname(cell("activities")), stringsAsFactors = FALSE)
}

# PAM learning parameters for one capability under one learning case
ni_learning <- function(case, capability_id, follow_on = c(1, 2, 4, 8)) list(b = if (grepl("^US_CELLS", capability_id)) case$cells_b else case$materials_b,
  opex_learning_annual = case$opex, opex_learning_years = if (case$opex > 0) 5 else 0, follow_on_sizes = follow_on)
# the same case as dotted-path overrides for scripts/61
ni_learning_override <- function(case, capability_ids) {
  o <- list("learning.b" = case$cells_b, "learning.opex_learning_annual" = case$opex, "learning.opex_learning_years" = if (case$opex > 0) 5 else 0)
  for (id in capability_ids) if (!grepl("^US_CELLS", id)) o[[paste0("learning.by_capability.", id, ".b")]] <- case$materials_b
  o
}

# US supply PAM already counts in 2035, by step: its own baseline, before any new policy
ni_us_supply_2035 <- function(baseline, demand_2035, year = "2035") {
  key <- c(US_LI_CHEM = "lithium", US_PCAM = "pcam", US_CAM_NMC = "cam_nmc", US_CAM_LFP = "cam_lfp", US_GRAPHITE = "graphite", US_CELLS_NMC = "cells_nmc", US_CELLS_LFP = "cells_lfp")
  lapply(key, function(k) { b <- baseline[[k]]; if (is.null(b[["dom"]])) min(b[["dom_share"]] * demand_2035[[names(key)[key == k]]], b[["pipeline_dom"]][[year]]) else b[["dom"]][[year]] })
}

# After support ends. k = finished US plants including this one (cost falls by k^b).
#   keeps_running  running cost (materials, labour, energy, fixed) at or below the market price: worth operating
#   rebuildable    full cost including capital at or below the market price: worth building again unaided
#   base = US plants already running, if learning is counted from them: plant k is then the (base + k)th, not the kth
ni_after_support <- function(plant, market, learning, k = 1, contract_years = 15, margin = 0.10, base = 0) {
  p <- pm_ctx_learning(plant, list(learning = learning, market = market), (base + k) / (base + 1))
  q <- p$capacity * p$utilization; lf <- (1 - p$opex_learning_annual)^min(contract_years, p$opex_learning_years)
  run <- p$var_cost * lf + p$fixed_opex / q; full <- pm_breakeven_price(p, list())
  data.frame(k = k, market = market, running_cost = run, full_cost = full, keeps_running = run <= market, rebuildable = isTRUE(full <= market), near_market = isTRUE(full <= (1 + margin) * market),
             chance_running = if (p$price_cv > 0) mean(pm_price_grid(market, p$price_cv) >= run) else as.numeric(run <= market))
}
ni_durability <- function(keeps_running, rebuildable) ifelse(rebuildable, "stands alone", ifelse(keeps_running, "keeps running", "stops"))

# Finished plants needed before a new one costs no more than the market price (Inf if learning cannot get there).
ni_plants_to_parity <- function(plant, market, learning, margin = 0, k_max = 4096, base = 0) {
  f <- function(k) ni_after_support(plant, market, learning, k, base = base)$full_cost
  if (isTRUE(f(1) <= (1 + margin) * market)) return(1)
  if (learning$b == 0 || !isTRUE(f(k_max) <= (1 + margin) * market)) return(Inf)
  lo <- 1; hi <- k_max; while (hi - lo > 1) { m <- floor((lo + hi) / 2); if (isTRUE(f(m) <= (1 + margin) * market)) hi <- m else lo <- m }
  hi
}

# Competitiveness and taper table: one row per plant, price basis and learning case.
#   room = how many more plants of this size US demand in 2035 could absorb, after the US supply PAM already counts (plants running,
#   being built, and the share of announced ones PAM expects). Parity after k new plants means something only if k plants fit.
ni_competitiveness <- function(plants, learning_cases, bases, demand_2035, us_supply_2035, running = list(), ks = c(1, 2, 4, 8, 16, 32), contract_years = 15, margin = 0.10) {
  out <- list()
  for (pl in plants) for (b in names(bases)) for (cs in names(learning_cases)) {
    p <- pl$plant; u <- pl$unit_scale; dp <- bases[[b]][[pl$price_key]]; p$price <- p$price + ni_or(dp$price, 0) * u; p$var_cost <- p$var_cost + ni_or(dp$input, 0) * u
    lc <- ni_learning(learning_cases[[cs]], pl$capability); q <- p$capacity * p$utilization; n0 <- if (isTRUE(learning_cases[[cs]]$count_existing)) ni_or(running[[pl$capability]], 0) else 0
    room <- max(0, floor((demand_2035[[pl$capability]] - us_supply_2035[[pl$capability]]) * pl$model_div / q))
    a <- do.call(rbind, lapply(ks, function(k) ni_after_support(p, p$price, lc, k, contract_years, margin, n0)))
    par <- ni_plants_to_parity(p, p$price, lc, base = n0); near <- ni_plants_to_parity(p, p$price, lc, margin, base = n0)
    dur <- ni_durability(a$keeps_running, a$rebuildable); at <- function(k) which(a$k == k)
    out[[length(out) + 1]] <- data.frame(pam_capability = pl$capability, plant = pl$id, plant_label = pl$label, price_basis = b, learning_case = cs, unit = pl$unit, market = p$price / u,
      full_cost_first = a$full_cost[1] / u, running_cost_first = a$running_cost[1] / u, chance_running_first = a$chance_running[1], after_support_first = dur[1], after_support_8th = dur[at(8)],
      full_cost_4th = a$full_cost[at(4)] / u, full_cost_8th = a$full_cost[at(8)] / u, running_cost_8th = a$running_cost[at(8)] / u, plants_to_near_market = near, plants_to_parity = par, us_room_new_plants = room,
      verdict = ni_verdict(a, par, near, room), stringsAsFactors = FALSE)
  }
  do.call(rbind, out)
}
# Can the step become competitive without support?
ni_verdict <- function(a, parity, near, room) {
  if (isTRUE(a$rebuildable[1])) "competitive now" else if (near == 1) "near the market price now" else if (is.finite(parity) && parity <= room) "competitive after more US plants" else
    if (is.finite(near) && near <= room) "near the market price after more US plants" else "not within reach on this evidence"
}

# Can support shrink? Gap between full cost and market price for the 1st, 4th and 8th US plant: what a buyer or taxpayer still
# has to cover per unit. "ends" = no gap; "shrinks" = smaller than at the first plant; "stays" = no fall.
ni_taper <- function(comp) {
  g <- function(x) pmax(0, x - comp$market)
  data.frame(comp[c("pam_capability", "plant", "plant_label", "price_basis", "learning_case", "unit")], gap_1st = g(comp$full_cost_first), gap_4th = g(comp$full_cost_4th), gap_8th = g(comp$full_cost_8th),
             support = ifelse(g(comp$full_cost_8th) <= 0, "ends", ifelse(g(comp$full_cost_8th) < 0.98 * g(comp$full_cost_first), "shrinks", "stays")), after_contract = comp$after_support_first, stringsAsFactors = FALSE)
}

# Reading across learning cases: a verdict is firm only if every case gives it.
ni_across_cases <- function(tab) {
  rank <- c("not within reach on this evidence" = 1, "near the market price after more US plants" = 2, "competitive after more US plants" = 3, "near the market price now" = 4, "competitive now" = 5)
  do.call(rbind, by(tab, list(tab$plant, tab$price_basis), function(d) data.frame(pam_capability = d$pam_capability[1], plant = d$plant[1], plant_label = d$plant_label[1], price_basis = d$price_basis[1],
    worst = names(rank)[min(rank[d$verdict])], best = names(rank)[max(rank[d$verdict])], firm = length(unique(d$verdict)) == 1, stringsAsFactors = FALSE), simplify = FALSE))
}
