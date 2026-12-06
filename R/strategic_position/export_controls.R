# Layered export controls (docs/strategic_position.md, "Export controls in use"). Concentration says a
# supplier COULD withhold a node; an export control in force says it has built the instrument to do so.
# Following the CTPI UK battery assessment (Nov 2026), each node has three layers a controlling economy
# can restrict: the product itself, the technology to make it, and the production equipment. A measure in
# force counts 1 on its layer, a suspended one 0.5 (the law exists and can be switched back on), a quota
# 1; a lifted measure 0. The ledger (data/reference/export_controls/export_controls_ledger.csv) is coded
# from primary legal texts (MOFCOM/GAC announcements, government gazettes), one row per measure x layer x
# node; Global Trade Alert is a cross-check only (its terms forbid a derivative database).
#
# Two readings per controlling economy x technology x stage:
#   ec_layers_now      layers under control on the as-of date (0-3)
#   ec_layers_horizon  layers under control at the horizon if what is legislated takes effect and every
#                      suspension whose stated end falls before the horizon lapses (the "three years
#                      ahead, committed change only" reading)
# Use in the engine (posture_engine.R Test 2, physical route): where the largest coercive supplier of a
# node already has ec_layers_now >= min_layers on it, leverage has been demonstrated, and the world-share
# leg passes at the coercion marginal line instead of the threshold (config
# strategic_posture$export_controls$demonstrated_world_threshold). Layers are reported on every cell.
#
# Pure: no IO.

SP_EC_COLUMNS <- c("measure_id", "controlling_iso3", "instrument", "title", "layer", "tech", "supply_chain", "mineral_or_product",
                   "hs_codes", "announced_date", "effective_date", "status", "suspended_from", "suspended_until", "ended_date",
                   "source_title", "source_url", "status_source_url", "evidence_confidence", "notes")
SP_EC_LAYERS <- c("product", "technology", "equipment")
SP_EC_STATUS <- c("in_force", "suspended", "legislated_not_in_force", "lifted", "quota")

sp_ec_date <- function(v) suppressWarnings(as.Date(ifelse(is.na(v) | !nzchar(as.character(v)), NA, as.character(v))))

# Check and normalise the ledger; rows below min_confidence are dropped.
sp_export_controls_read_check <- function(ledger, min_confidence = "low") {
  miss <- setdiff(SP_EC_COLUMNS, names(ledger))
  if (length(miss)) stop("export_controls_ledger: missing column(s) ", paste(miss, collapse = ", "), call. = FALSE)
  l <- as.data.frame(lapply(ledger[, SP_EC_COLUMNS], function(v) { v <- trimws(as.character(v)); v[is.na(v)] <- ""; v }), stringsAsFactors = FALSE)
  l$controlling_iso3 <- toupper(l$controlling_iso3)
  bad <- character()
  if (!all(l$layer %in% SP_EC_LAYERS)) bad <- c(bad, paste("layer must be one of", paste(SP_EC_LAYERS, collapse = ", ")))
  if (!all(l$status %in% SP_EC_STATUS)) bad <- c(bad, paste("status must be one of", paste(SP_EC_STATUS, collapse = ", ")))
  if (!all(is_supply_chain_stage(l$supply_chain))) bad <- c(bad, "supply_chain has values that are not six-stage names")
  if (any(!grepl("^[A-Z]{3}$", l$controlling_iso3))) bad <- c(bad, "controlling_iso3 must be ISO3")
  for (d in c("announced_date", "effective_date", "suspended_from", "suspended_until", "ended_date")) {
    v <- l[[d]]
    if (any(nzchar(v) & is.na(sp_ec_date(v)))) bad <- c(bad, paste(d, "must be YYYY-MM-DD"))
  }
  if (any(l$status == "suspended" & !nzchar(l$suspended_from))) bad <- c(bad, "a suspended row needs suspended_from")
  if (any(!nzchar(l$source_url))) bad <- c(bad, "every row needs a source_url")
  conf <- c("low", "moderate", "high")
  if (!all(l$evidence_confidence %in% conf)) bad <- c(bad, "evidence_confidence must be low, moderate or high")
  # optional applies_to_node (yes / no): a row whose controlled item is not a product of the node's basket
  # (a peripheral input) is kept in the ledger for reference and not applied
  applies <- if ("applies_to_node" %in% names(ledger)) tolower(trimws(as.character(ledger$applies_to_node))) else rep("yes", nrow(l))
  if (!all(applies %in% c("yes", "no"))) bad <- c(bad, "applies_to_node must be yes or no")
  if (length(bad)) stop("export_controls_ledger:\n  ", paste(bad, collapse = "\n  "), call. = FALSE)
  l[applies == "yes" & match(l$evidence_confidence, conf) >= match(min_confidence, conf), , drop = FALSE]
}

# Weight of each row on a date: 1 in force or quota, 0.5 suspended, 0 lifted / not yet in force.
# Status fields describe the as-of state; the dates let the same ledger be read at another date:
# effective after the date -> 0; ended on or before it -> 0; suspended over it -> 0.5.
sp_ec_weight <- function(l, date) {
  eff <- sp_ec_date(l$effective_date)
  # an in-force row without an effective date took effect when announced
  ann <- sp_ec_date(l$announced_date)
  eff[is.na(eff) & l$status %in% c("in_force", "quota", "suspended")] <- ann[is.na(eff) & l$status %in% c("in_force", "quota", "suspended")]
  end <- sp_ec_date(l$ended_date)
  s_from <- sp_ec_date(l$suspended_from)
  s_to <- sp_ec_date(l$suspended_until)
  active <- !is.na(eff) & eff <= date & (is.na(end) | end > date) & l$status != "lifted"
  suspended <- !is.na(s_from) & s_from <= date & (is.na(s_to) | s_to > date)
  w <- ifelse(active, ifelse(suspended, 0.5, 1), 0)
  # a lifted measure still counts before its end date
  w[l$status == "lifted" & !is.na(eff) & eff <= date & !is.na(end) & end > date] <- 1
  w
}

# Layers per controlling economy x tech x stage on as_of and at horizon. The horizon reading counts a
# legislated measure whose effective date falls by the horizon and treats a suspension whose stated end
# falls by the horizon as lapsed (an open-ended suspension stays 0.5). Within a layer the strongest
# measure counts (no stacking): each node scores 0-3.
sp_export_control_layers <- function(ledger, as_of, horizon) {
  as_of <- as.Date(as_of)
  horizon <- as.Date(horizon)
  if (!nrow(ledger)) {
    return(data.frame(controlling_iso3 = character(), tech = character(), supply_chain = character(),
                      ec_layers_now = numeric(), ec_layers_horizon = numeric(), ec_measures_now = character()))
  }
  l <- ledger
  l$w_now <- sp_ec_weight(l, as_of)
  l$w_hor <- sp_ec_weight(l, horizon)
  by_layer <- l %>%
    dplyr::group_by(.data$controlling_iso3, .data$tech, .data$supply_chain, .data$layer) %>%
    dplyr::summarise(now = max(.data$w_now), hor = max(.data$w_hor),
                     ids = paste(sort(unique(.data$measure_id[.data$w_now > 0])), collapse = ";"), .groups = "drop")
  by_layer %>%
    dplyr::group_by(.data$controlling_iso3, .data$tech, .data$supply_chain) %>%
    dplyr::summarise(
      ec_layers_now = sum(.data$now), ec_layers_horizon = sum(.data$hor),
      ec_layers_now_detail = paste0(.data$layer, ":", .data$now, collapse = ";"),
      ec_measures_now = paste(sort(unique(unlist(strsplit(.data$ids[nzchar(.data$ids)], ";")))), collapse = ";"),
      .groups = "drop"
    )
}

# Attach to the engine frame (iso3, tech, supply_chain, coercive_top_iso3, world_top_iso3): the layers the
# node's largest coercive supplier has under control (ec_*), and the most any controller of the node has
# (ec_layers_any_now, ec_any_controller: resource economies' ore bans count here, for every importer).
sp_attach_export_controls <- function(x, layers) {
  drop <- intersect(names(x), c("ec_layers_now", "ec_layers_horizon", "ec_measures_now", "ec_layers_any_now", "ec_any_controller"))
  x <- x[, setdiff(names(x), drop), drop = FALSE]
  if (is.null(layers) || !nrow(layers)) {
    x$ec_layers_now <- 0; x$ec_layers_horizon <- 0; x$ec_measures_now <- NA_character_
    x$ec_layers_any_now <- 0; x$ec_any_controller <- NA_character_
    return(x)
  }
  k <- match(paste(x$coercive_top_iso3, x$tech, x$supply_chain), paste(layers$controlling_iso3, layers$tech, layers$supply_chain))
  x$ec_layers_now <- ifelse(is.na(k), 0, layers$ec_layers_now[k])
  x$ec_layers_horizon <- ifelse(is.na(k), 0, layers$ec_layers_horizon[k])
  x$ec_measures_now <- ifelse(is.na(k), NA_character_, layers$ec_measures_now[k])
  any_tbl <- layers %>%
    dplyr::arrange(dplyr::desc(.data$ec_layers_now), .data$controlling_iso3) %>%
    dplyr::group_by(.data$tech, .data$supply_chain) %>%
    dplyr::summarise(ec_layers_any_now = max(.data$ec_layers_now),
                     ec_any_controller = paste(.data$controlling_iso3[.data$ec_layers_now > 0], collapse = ";"), .groups = "drop")
  j <- match(paste(x$tech, x$supply_chain), paste(any_tbl$tech, any_tbl$supply_chain))
  x$ec_layers_any_now <- ifelse(is.na(j), 0, any_tbl$ec_layers_any_now[j])
  x$ec_any_controller <- ifelse(is.na(j) | !nzchar(dplyr::coalesce(any_tbl$ec_any_controller[j], "")), NA_character_, any_tbl$ec_any_controller[j])
  x
}
