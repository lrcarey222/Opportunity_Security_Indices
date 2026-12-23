# Transition additionality lens (prototype): an open-data reading of the idea behind Rhodium Group's Transition
# Acceleration Framework. Pure functions, no IO; scripts/63_build_transition_additionality.R reads and writes.
# Method and caveats: docs/transition_additionality/README.md. Config: config/transition_additionality.yml.
#
# Three measures per technology, all World:
#   additionality share   the share of the change a deep-decarbonisation path (WEO NZE) needs that current policy
#                         (WEO CPS) does not deliver, in config share_year
#   transition potential  abatement beyond the baseline, Mt CO2 in each report year and cumulative
#   transition efficiency NPV of abatement beyond the baseline / NPV of ALL capital spent on the potential path,
#                         Mt CO2 per $bn (TAF's "delta over absolute" design), where an installed cost is staged
# None of them sums across technologies: power rows all claim the same displaced baseline generation, and the
# sector rows count every lever of a sector.

TA_METHODS <- c("power", "sector", "removal", "enabling", "deployment_only", "phase_down", "none")
TA_CLASSES <- c("mostly_additional", "partly_additional", "mostly_on_track", "phase_down", "enabling", "not_assessed")

# `%||%` is base R (>= 4.4), null-only: no local definition, so sourcing this file never masks another one.

# ---- config ---------------------------------------------------------------------------------------------------------

ta_config_validate <- function(cfg, aib_techs = NULL) {
  need <- c("scenarios", "base_year", "first_year", "last_year", "report_years", "discount_rate", "share_year",
            "classes", "class_labels", "grid_intensity", "technologies")
  miss <- setdiff(need, names(cfg))
  if (length(miss)) stop("transition_additionality config: missing ", paste(miss, collapse = ", "))
  if (!(cfg$base_year < cfg$first_year && cfg$first_year <= cfg$last_year)) stop("transition_additionality config: need base_year < first_year <= last_year")
  if (!all(cfg$report_years >= cfg$first_year & cfg$report_years <= cfg$last_year)) stop("transition_additionality config: report_years outside first_year..last_year")
  if (!(cfg$classes$mostly_additional > cfg$classes$partly_additional)) stop("transition_additionality config: classes must fall")
  if (length(setdiff(TA_CLASSES, names(cfg$class_labels)))) stop("transition_additionality config: class_labels must name ", paste(TA_CLASSES, collapse = ", "))
  ids <- vapply(cfg$technologies, function(t) t$id %||% NA_character_, character(1))
  if (anyNA(ids) || anyDuplicated(ids)) stop("transition_additionality config: technology ids must be present and unique")
  for (t in cfg$technologies) {
    if (!(t$method %in% TA_METHODS)) stop("transition_additionality config: ", t$id, " has unknown method ", t$method)
    if (t$method %in% c("power", "enabling", "deployment_only", "phase_down") && is.null(t$activity)) stop("transition_additionality config: ", t$id, " needs an activity series")
    if (t$method %in% c("sector", "removal") && is.null(t$emissions)) stop("transition_additionality config: ", t$id, " needs an emissions series")
    if (!is.null(t$cost) && (is.null(t$capacity) || is.null(t$life_years))) stop("transition_additionality config: ", t$id, " has a cost but no capacity or life_years")
    if (!is.null(aib_techs) && !is.null(t$aib_tech) && !(t$aib_tech %in% aib_techs)) stop("transition_additionality config: ", t$id, " maps to unknown AIB sector ", t$aib_tech)
  }
  invisible(TRUE)
}

# ---- series -------------------------------------------------------------------------------------------------------

# Annual path of one WEO series from base_year to last_year in the baseline and the potential: the historical base
# year, then each scenario's points, linearly interpolated (WEO gives 2035, 2040 and 2050).
ta_series_path <- function(weo, spec, cfg) {
  key <- weo$CATEGORY == spec$category & weo$PRODUCT == spec$product & weo$FLOW == spec$flow & weo$REGION == "World"
  r <- weo[key, , drop = FALSE]
  if (!nrow(r)) stop("WEO: no rows for ", spec$category, " / ", spec$product, " / ", spec$flow)
  if (length(unique(r$UNIT)) != 1L) stop("WEO: several units for ", spec$product, " / ", spec$flow)
  yr <- as.integer(r$YEAR); v <- as.numeric(r$VALUE)
  base <- v[r$SCENARIO == cfg$scenarios$historical & yr == cfg$base_year]
  if (length(base) != 1L || is.na(base)) stop("WEO: no ", cfg$base_year, " historical value for ", spec$product, " / ", spec$flow)
  years <- cfg$base_year:cfg$last_year
  one <- function(sc) {
    k <- r$SCENARIO == sc & yr > cfg$base_year
    if (!any(k)) stop("WEO: no ", sc, " values for ", spec$product, " / ", spec$flow)
    x <- c(cfg$base_year, yr[k]); y <- c(base, v[k])
    if (max(x) < cfg$last_year) stop("WEO: ", sc, " ends before ", cfg$last_year, " for ", spec$product)
    stats::approx(x, y, xout = years)$y
  }
  data.frame(year = years, baseline = one(cfg$scenarios$baseline), potential = one(cfg$scenarios$potential), unit = r$UNIT[1])
}

ta_hist_value <- function(weo, spec, year, cfg) {
  k <- weo$CATEGORY == spec$category & weo$PRODUCT == spec$product & weo$FLOW == spec$flow &
    weo$REGION == "World" & weo$SCENARIO == cfg$scenarios$historical & as.integer(weo$YEAR) == year
  if (sum(k) != 1L) return(NA_real_)
  as.numeric(weo$VALUE[k])
}

# ---- measures -----------------------------------------------------------------------------------------------------

# Share of the needed change that the baseline does not deliver, in year y. direction "up" for deployment (the
# potential path needs more), "down" for emissions (the potential path needs less). NA when the potential path
# needs no change from the base year in that direction. Capped to [0, 1]: a baseline moving the wrong way (sector
# emissions rising) delivers none of the change, so the share is 1.
ta_additionality_share <- function(base, baseline, potential, direction = c("up", "down")) {
  direction <- match.arg(direction)
  need <- if (direction == "up") potential - base else base - potential
  gap <- if (direction == "up") potential - baseline else baseline - potential
  if (is.na(need) || need <= 0) return(NA_real_)
  min(1, max(0, gap / need))
}

# The share over a path (vectors over first_year..last_year): sum of the gap / sum of the needed change, the same
# orientation and cap as ta_additionality_share(). NA when the potential path needs no change in total.
ta_additionality_share_path <- function(base, baseline, potential, direction = c("up", "down")) {
  direction <- match.arg(direction)
  need <- sum(if (direction == "up") potential - base else base - potential)
  gap <- sum(if (direction == "up") potential - baseline else baseline - potential)
  if (is.na(need) || need <= 0) return(NA_real_)
  min(1, max(0, gap / need))
}

# Share by the configured basis: cumulative over the horizon, or the point in share_year. `p` holds year, baseline,
# potential for base_year..last_year.
ta_share_by_basis <- function(p, cfg, direction) {
  base <- p$potential[p$year == cfg$base_year]
  if (identical(cfg$share_basis, "point")) {
    at <- p[p$year == cfg$share_year, ]
    return(ta_additionality_share(base, at$baseline, at$potential, direction))
  }
  h <- p$year >= cfg$first_year & p$year <= cfg$last_year
  ta_additionality_share_path(base, p$baseline[h], p$potential[h], direction)
}

ta_discount <- function(years, first_year, rate) (1 + rate)^-(years - first_year)

# Capital spent on the potential path, $bn per year: gross additions (net growth plus replacement of the previous
# year's stock over its life) x installed cost ($/kW). GW x $/kW / 1000 = $bn.
ta_capex_path <- function(capacity_gw, life_years, cost_usd_kw) {
  n <- length(capacity_gw)
  prev <- c(NA, capacity_gw[-n])
  gross <- pmax(0, capacity_gw - prev) + prev / life_years
  gross[1] <- NA   # the base year is history, not part of the path's spending
  gross * cost_usd_kw / 1000
}

# One technology's lens row (World).
ta_tech_row <- function(t, weo, grid, cfg, costs) {
  out <- list(id = t$id, label = t$label, aib_tech = t$aib_tech %||% NA_character_, method = t$method,
              share = NA_real_, share_basis = NA_character_, tp_cum_mt = NA_real_, efficiency = NA_real_,
              efficiency_low = NA_real_, efficiency_high = NA_real_, cost_usd_kw = NA_real_, cost_source = NA_character_,
              capex_pv_bn = NA_real_, abatement_pv_mt = NA_real_, note = t$note %||% NA_character_)
  for (y in cfg$report_years) out[[paste0("tp_", y, "_mt")]] <- NA_real_
  sy <- cfg$share_year
  if (t$method == "none") return(out)
  in_horizon <- function(p) p$year >= cfg$first_year
  if (!is.null(t$activity)) {
    a <- ta_series_path(weo, t$activity, cfg)
    at <- a[a$year == sy, ]
    out$share <- ta_share_by_basis(a, cfg, "up")
    out$share_basis <- sprintf("%s (%s)", t$activity$product, a$unit[1])
    out$activity_base <- a$potential[1]; out$activity_baseline <- at$baseline; out$activity_potential <- at$potential
    out$activity_unit <- a$unit[1]
    if (t$method == "phase_down" || at$potential < at$baseline) {
      out$share <- NA_real_
      out$method <- if (t$method %in% c("power", "deployment_only", "enabling")) t$method else "phase_down"
    }
  }
  if (t$method == "power") {
    gap <- a$potential - a$baseline                      # TWh
    ab <- gap * grid$baseline / 1000                     # TWh x gCO2/kWh / 1000 = Mt CO2
    for (y in cfg$report_years) out[[paste0("tp_", y, "_mt")]] <- ab[a$year == y]
    h <- in_horizon(a)
    out$tp_cum_mt <- sum(ab[h])
    disc <- ta_discount(a$year, cfg$first_year, cfg$discount_rate)
    out$abatement_pv_mt <- sum((ab * disc)[h])
    if (!is.null(t$cost)) {
      cap <- ta_series_path(weo, t$capacity, cfg)
      eff_at <- function(cost) {
        if (is.na(cost)) return(c(NA_real_, NA_real_))
        capex <- ta_capex_path(cap$potential, t$life_years, cost)
        pv <- sum((capex * disc)[h])
        c(out$abatement_pv_mt / pv, pv)
      }
      c1 <- costs$cost_usd_kw[match(t$cost$irena, costs$item)]
      e1 <- eff_at(c1)
      out$cost_usd_kw <- c1; out$cost_source <- sprintf("IRENA 2023 installed cost: %s", t$cost$irena)
      out$efficiency <- e1[1]; out$capex_pv_bn <- e1[2]
      if (!is.null(t$cost$irena_high)) {
        c2 <- costs$cost_usd_kw[match(t$cost$irena_high, costs$item)]
        e2 <- eff_at(c2)
        out$efficiency_low <- min(e1[1], e2[1]); out$efficiency_high <- max(e1[1], e2[1])
      }
    }
  }
  if (t$method %in% c("sector", "removal")) {
    e <- ta_series_path(weo, t$emissions, cfg)
    gap <- if (t$method == "sector") e$baseline - e$potential else e$potential - e$baseline
    for (y in cfg$report_years) out[[paste0("tp_", y, "_mt")]] <- gap[e$year == y]
    h <- in_horizon(e)
    out$tp_cum_mt <- sum(gap[h])
    disc <- ta_discount(e$year, cfg$first_year, cfg$discount_rate)
    out$abatement_pv_mt <- sum((gap * disc)[h])
    et <- e[e$year == sy, ]
    if (t$method == "sector") {
      s <- ta_share_by_basis(e, cfg, "down")
      basis <- sprintf("%s CO2 (%s)", t$emissions$flow, e$unit[1])
    } else {
      s <- ta_share_by_basis(e, cfg, "up")
      basis <- sprintf("%s (%s)", t$emissions$category, e$unit[1])
    }
    # A sector row with its own activity series (EVs) keeps the activity share; emissions share otherwise.
    if (is.na(out$share)) { out$share <- s; out$share_basis <- basis } else out$share_emissions <- s
  }
  out
}

ta_classify <- function(method, share, cfg) {
  ifelse(method == "phase_down", "phase_down",
  ifelse(method == "enabling", "enabling",
  ifelse(method == "none" | is.na(share), "not_assessed",
  ifelse(share >= cfg$classes$mostly_additional, "mostly_additional",
  ifelse(share >= cfg$classes$partly_additional, "partly_additional", "mostly_on_track")))))
}

# The lens table: one row per configured technology.
ta_lens <- function(weo, costs, cfg) {
  ta_config_validate(cfg)
  grid <- ta_series_path(weo, cfg$grid_intensity, cfg)
  rows <- lapply(cfg$technologies, ta_tech_row, weo = weo, grid = grid, cfg = cfg, costs = costs)
  cols <- unique(unlist(lapply(rows, names)))
  tbl <- do.call(rbind, lapply(rows, function(r) {
    r[setdiff(cols, names(r))] <- NA
    as.data.frame(r[cols], stringsAsFactors = FALSE)
  }))
  tbl$class <- ta_classify(tbl$method, tbl$share, cfg)
  tbl$class_label <- unname(unlist(cfg$class_labels)[tbl$class])
  tbl
}

# Annual paths of every series the lens reads (for charts and checks).
ta_paths <- function(weo, cfg) {
  out <- list(cbind(id = "grid_intensity", series = "grid_intensity", ta_series_path(weo, cfg$grid_intensity, cfg)))
  for (t in cfg$technologies) for (s in c("activity", "emissions", "capacity")) {
    if (!is.null(t[[s]])) out[[length(out) + 1]] <- cbind(id = t$id, series = s, ta_series_path(weo, t[[s]], cfg))
  }
  do.call(rbind, out)
}

# ---- unit costs ---------------------------------------------------------------------------------------------------

# IRENA Table H.1 (sheet read with no column names): rows whose first non-empty cell names a technology, then the
# installed cost in 2010 and 2023 (USD/kW, strings with a thousands space), the capacity factors and LCOEs.
ta_parse_irena_h1 <- function(raw) {
  num <- function(x) suppressWarnings(as.numeric(gsub("[^0-9.\\-]", "", as.character(x))))
  out <- list()
  for (i in seq_len(nrow(raw))) {
    v <- unlist(lapply(raw[i, ], as.character), use.names = FALSE)
    v <- v[!is.na(v) & nzchar(trimws(v))]
    if (length(v) < 3) next
    n <- num(v[-1])
    if (is.na(suppressWarnings(as.numeric(gsub("[^0-9.\\-]", "", v[1])))) && sum(!is.na(n)) >= 3 && !is.na(n[2]) && n[2] > 100) {
      out[[length(out) + 1]] <- data.frame(item = trimws(v[1]), cost_usd_kw = n[2], cost_2010_usd_kw = n[1], source = "IRENA (2024), Renewable Power Generation Costs in 2023, Table H.1 (2023 USD/kW)")
    }
  }
  if (!length(out)) stop("IRENA Table H.1: no technology rows found")
  do.call(rbind, out)
}

# WEI data file, one region sheet read with no column names: the header row holds the years; each later row a label
# and values. Returns label, year, value ($bn, 2025 MER); the first row of a repeated label wins.
ta_parse_wei_sheet <- function(raw) {
  m <- unname(as.matrix(raw))
  hdr <- which(apply(m, 1, function(r) sum(grepl("^20[0-9]{2}$", trimws(r))) >= 5))[1]
  if (is.na(hdr)) stop("WEI sheet: no header row of years")
  ycol <- which(grepl("^20[0-9]{2}$", trimws(m[hdr, ])))
  lcol <- min(which(!is.na(m[hdr, ]))) # the region name sits in the label column
  out <- list(); seen <- character(0)
  for (i in seq(hdr + 1, nrow(m))) {
    lab <- trimws(m[i, lcol])
    if (is.na(lab) || !nzchar(lab) || lab %in% seen) next
    seen <- c(seen, lab)
    v <- suppressWarnings(as.numeric(m[i, ycol]))
    if (all(is.na(v))) next
    out[[length(out) + 1]] <- data.frame(label = lab, year = as.integer(trimws(m[hdr, ycol])), value = v)
  }
  do.call(rbind, out)
}

# Cross-check: 2024 investment / net capacity added 2023-24 ($/kW). Net additions understate gross for stocks with
# retirements, and investment counts plants still under construction, so this is a sense check only.
ta_wei_implied_costs <- function(wei, weo, cfg) {
  out <- list()
  for (t in cfg$technologies) {
    if (is.null(t$wei_check) || is.null(t$capacity %||% if (t$method == "enabling") t$activity)) next
    capspec <- t$capacity %||% t$activity
    inv <- wei$value[wei$label == t$wei_check$label & wei$year == cfg$base_year]
    c1 <- ta_hist_value(weo, capspec, cfg$base_year, cfg); c0 <- ta_hist_value(weo, capspec, cfg$base_year - 1L, cfg)
    add <- c1 - c0
    out[[length(out) + 1]] <- data.frame(id = t$id, wei_label = t$wei_check$label, investment_bn = if (length(inv)) inv[1] else NA_real_,
                                         net_additions_gw = add,
                                         implied_usd_kw = if (length(inv) && !is.na(add) && add > 0) inv[1] / add * 1000 else NA_real_)
  }
  do.call(rbind, out)
}

# ---- AIB and portfolio views --------------------------------------------------------------------------------------

# One row per AIB sector (config/sector_dictionary.yml slug), the lens row mapped to it; sectors without a row are
# "not_assessed".
ta_aib_view <- function(lens, aib_techs, cfg) {
  m <- lens[!is.na(lens$aib_tech), , drop = FALSE]
  out <- data.frame(aib_tech = aib_techs, stringsAsFactors = FALSE)
  i <- match(out$aib_tech, m$aib_tech)
  keep <- c("id", "label", "class", "class_label", "share", "share_basis", paste0("tp_", cfg$report_years, "_mt"), "tp_cum_mt", "efficiency")
  for (k in keep) out[[k]] <- m[[k]][i]
  out$class[is.na(out$class)] <- "not_assessed"
  out$class_label[is.na(out$class_label)] <- cfg$class_labels$not_assessed
  out
}

# Portfolio overlay (R/portfolio, docs/transition_additionality/PORTFOLIO.md): each intervention gets its
# capability's AIB sector (from the cell slug "<tech>-<stage>"), that sector's lens class and share, and
# transition_mt = emissions_mt x share: the part of its abatement a deep-decarbonisation path needs and current
# policy would not deliver. Upstream cells inherit the class of the technology they serve (upstream_serves: battery
# materials and cells take the electric-vehicle reading). No share -> NA, never 0.
ta_portfolio_overlay <- function(interventions, capability_cells, aib_view, upstream_serves = list()) {
  stopifnot(all(c("intervention_id", "capability_id") %in% names(interventions)),
            all(c("capability_id", "cell") %in% names(capability_cells)))
  stages <- "-(extraction|refining|components|assembly|deployment|recovery)$"
  cc <- capability_cells
  has <- !is.na(cc$cell) & nzchar(cc$cell)
  cc$aib_tech <- ifelse(has, sub(stages, "", cc$cell), NA_character_)
  up <- has & !grepl("-deployment$", cc$cell) & cc$aib_tech %in% names(upstream_serves)
  cc$aib_tech[up] <- unlist(upstream_serves[cc$aib_tech[up]], use.names = FALSE)
  iv <- interventions
  iv$aib_tech <- cc$aib_tech[match(iv$capability_id, cc$capability_id)]
  j <- match(iv$aib_tech, aib_view$aib_tech)
  iv$ta_class <- ifelse(is.na(j), "not_assessed", aib_view$class[j])
  iv$ta_share <- aib_view$share[j]
  em <- if ("emissions_mt" %in% names(iv)) suppressWarnings(as.numeric(iv$emissions_mt)) else rep(NA_real_, nrow(iv))
  iv$transition_mt <- em * iv$ta_share
  iv
}

# Share of a portfolio's budget-scored cost by lens class: how much public money goes where current policy already
# delivers most of what a deep-decarbonisation path needs (TAF's "runaway spending" warning for policymakers).
ta_fiscal_by_class <- function(selected, fiscal_col = "fiscal_pv") {
  if (!nrow(selected)) return(data.frame(ta_class = character(0), fiscal = numeric(0), share = numeric(0)))
  f <- tapply(selected[[fiscal_col]], selected$ta_class, sum, na.rm = TRUE)
  data.frame(ta_class = names(f), fiscal = as.numeric(f), share = as.numeric(f) / sum(f), row.names = NULL)
}
