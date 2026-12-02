# Value at risk (docs/strategic_position.md, "Value at risk"). Test 1 of the Secure engine asks whether
# disrupting a node has an acute consequence. Until 2026-12-01 that was a curated, country-blind node
# attribute (consequence: low / moderate / high / severe), so battery materials and cells, rated moderate,
# could never be Secure anywhere, however much downstream industry a country runs on them. The CTPI UK
# battery assessment (Nov 2026) measures the consequence instead: the direct value added of the industry
# that would stop, over the months a stop lasts beyond stock cover, against a threshold (GBP 250 million
# at six months). This file is that measure for every country x node.
#
# For a node N whose disruption stops dependent nodes D1..Dk (config strategic_posture$value_at_risk$
# dependents, e.g. Batteries Assembly -> Electric Vehicles Assembly):
#   var_output_usd     the country's annual output of the dependents, read as its 2022-24 mean exports of
#                      their baskets (sp_trade_benchmark() bench_exports): a lower bound on output, as
#                      domestic sales are left out (CTPI's reading is a lower bound too).
#                      Re-export hubs (exclude_output_iso3: Hong Kong from the trade themes' hub list plus
#                      economies with no cell or EV production in GCIM) are not measured (NA).
#   var_value_added    var_output_usd x value_added_share: gross output to value added (config; default
#                      0.18, UK vehicle manufacturing value added over output from the CTPI deck's ONS
#                      and SMMT figures; replace with OECD TiVA ratios by country when staged).
#   var_stop_share     the share of the country's supply of N that a coercive cut stops: the larger of
#                      coercive_import_share and, where downstream use is material, the embedded
#                      coercive share (embedded_need.R). A full stop is not assumed.
#   var_cover_months   stock cover, from the node's stockpile class (strategic_posture$months$stockpile);
#                      default_cover_months where it is unknown.
#   var_va_<m>m_usd    value added lost in an m-month stop: var_value_added x var_stop_share x
#                      max(0, m - cover) / 12, for m in horizons_months (3 and 6).
#   var_threshold_usd  gdp_share x GDP (default 0.01% of GDP, which is about GBP 250 million for the UK);
#                      min_usd and max_usd bound it where set.
#   var_months_to_threshold  months of stop after which the threshold is passed (cover included).
#   var_strategic      var_va_6m_usd >= var_threshold_usd: a strategic consequence for this country.
# Where in_test1 is on, Test 1 reads a strategic value at risk as an acute consequence (posture_engine.R
# sp_test_consequence()); the curated attribute still decides where value at risk is not strategic.
#
# Pure: no IO.

SP_VAR_COLUMNS <- c("var_dependents", "var_output_usd", "var_value_added_usd", "var_stop_share", "var_cover_months",
                    "var_va_3m_usd", "var_va_6m_usd", "var_threshold_usd", "var_months_to_threshold", "var_strategic")

# dependents config -> data.frame(tech, supply_chain, dep_tech, dep_stage). cfg: named list
# "Tech/Stage" = list of "Tech/Stage".
sp_var_dependents <- function(cfg) {
  if (is.null(cfg) || !length(cfg)) {
    return(data.frame(tech = character(), supply_chain = character(), dep_tech = character(), dep_stage = character()))
  }
  out <- do.call(rbind, lapply(names(cfg), function(nm) {
    up <- strsplit(nm, "/", fixed = TRUE)[[1]]
    deps <- strsplit(as.character(unlist(cfg[[nm]])), "/", fixed = TRUE)
    if (length(up) != 2 || any(lengths(deps) != 2)) stop("value_at_risk dependents: write each as \"Tech/Stage\": [\"Tech/Stage\", ...].", call. = FALSE)
    data.frame(tech = up[1], supply_chain = up[2], dep_tech = vapply(deps, `[`, "", 1), dep_stage = vapply(deps, `[`, "", 2),
               stringsAsFactors = FALSE)
  }))
  if (!all(is_supply_chain_stage(c(out$supply_chain, out$dep_stage)))) stop("value_at_risk dependents: unknown stage name.", call. = FALSE)
  if (any(out$supply_chain == "Deployment")) stop("value_at_risk dependents: a Deployment node has no supply to stop.", call. = FALSE)
  out
}

# x: the engine frame (iso3, tech, supply_chain, coercive_import_share; optional coercive_embedded_share,
# embedded_material, stockpile). output: reporter iso3, tech, supply_chain, output_usd (annual).
# gdp: iso3, gdp_usd. dependents: sp_var_dependents(). cfg: strategic_posture$value_at_risk (with
# months: strategic_posture$months). Returns x with SP_VAR_COLUMNS added (NA where the node has no
# dependents).
sp_value_at_risk <- function(x, output, gdp, dependents, cfg = list(), months = list()) {
  x <- x[, setdiff(names(x), SP_VAR_COLUMNS), drop = FALSE]
  for (cl in SP_VAR_COLUMNS) x[[cl]] <- if (cl %in% c("var_dependents")) NA_character_ else if (cl == "var_strategic") NA else NA_real_
  if (!nrow(dependents) || !nrow(x)) return(x)
  va_share <- cfg$value_added_share %||% 0.18
  gdp_share <- cfg$gdp_share %||% 1e-4
  default_cover <- cfg$default_cover_months %||% 1
  horizons <- c(3, 6)
  dep <- dependents %>%
    dplyr::left_join(dplyr::transmute(output, dep_iso3 = .data$iso3, dep_tech = .data$tech, dep_stage = .data$supply_chain, .data$output_usd),
                     by = c("dep_tech", "dep_stage"), relationship = "many-to-many")
  per_node <- dep %>%
    dplyr::filter(!is.na(.data$dep_iso3)) %>%
    dplyr::group_by(iso3 = .data$dep_iso3, .data$tech, .data$supply_chain) %>%
    dplyr::summarise(var_output_usd = sum(.data$output_usd, na.rm = TRUE), .groups = "drop")
  labels <- dependents %>%
    dplyr::group_by(.data$tech, .data$supply_chain) %>%
    dplyr::summarise(var_dependents = paste(paste(.data$dep_tech, .data$dep_stage), collapse = "; "), .groups = "drop")
  has_dep <- paste(x$tech, x$supply_chain) %in% paste(labels$tech, labels$supply_chain)
  k_lab <- match(paste(x$tech, x$supply_chain), paste(labels$tech, labels$supply_chain))
  k_out <- match(paste(x$iso3, x$tech, x$supply_chain), paste(per_node$iso3, per_node$tech, per_node$supply_chain))
  x$var_dependents[has_dep] <- labels$var_dependents[k_lab[has_dep]]
  # a country with no recorded exports of the dependents has an observed zero output
  x$var_output_usd[has_dep] <- ifelse(is.na(k_out[has_dep]), 0, per_node$var_output_usd[k_out[has_dep]])
  # Re-export hubs (cfg$exclude_output_iso3): their exports of the dependents are goods made elsewhere, so
  # their output is not measured (NA, and Test 1 keeps the curated rating), never a false positive.
  hubs <- toupper(as.character(unlist(cfg$exclude_output_iso3 %||% character())))
  x$var_output_usd[has_dep & toupper(x$iso3) %in% hubs] <- NA_real_
  x$var_value_added_usd <- x$var_output_usd * va_share
  imp <- if ("coercive_import_share" %in% names(x)) x$coercive_import_share else rep(NA_real_, nrow(x))
  emb <- if ("coercive_embedded_share" %in% names(x)) ifelse(x$embedded_material %in% TRUE, x$coercive_embedded_share, NA_real_) else rep(NA_real_, nrow(x))
  stop_share <- pmax(imp, emb, na.rm = TRUE)
  stop_share[is.infinite(stop_share)] <- NA_real_
  x$var_stop_share <- ifelse(has_dep, stop_share, NA_real_)
  stock_months <- unlist(months$stockpile %||% list())
  cover <- if ("stockpile" %in% names(x)) unname(stock_months[as.character(x$stockpile)]) else rep(NA_real_, nrow(x))
  x$var_cover_months <- ifelse(has_dep, dplyr::coalesce(as.numeric(cover), default_cover), NA_real_)
  loss_rate <- x$var_value_added_usd * x$var_stop_share / 12       # value added lost per month of stop beyond cover
  for (m in horizons) x[[paste0("var_va_", m, "m_usd")]] <- loss_rate * pmax(0, m - x$var_cover_months)
  g <- gdp$gdp_usd[match(x$iso3, gdp$iso3)]
  th <- g * gdp_share
  if (!is.null(cfg$min_usd)) th <- pmax(th, cfg$min_usd)
  if (!is.null(cfg$max_usd)) th <- pmin(th, cfg$max_usd)
  x$var_threshold_usd <- ifelse(has_dep, th, NA_real_)
  x$var_months_to_threshold <- ifelse(has_dep & !is.na(loss_rate) & loss_rate > 0 & !is.na(th), x$var_cover_months + th / loss_rate, NA_real_)
  x$var_strategic <- ifelse(has_dep & !is.na(x$var_va_6m_usd) & !is.na(th), x$var_va_6m_usd >= th, NA)
  x
}
