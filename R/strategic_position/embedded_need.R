# Consumption-based (embedded) need (docs/strategic_position.md, "Embedded need"). Strategic Need reads a
# country's DIRECT imports of a node. A country that makes battery cells but no cathode, anode or lithium
# chemicals depends on those materials whether its cell plants import them itself, buy them through a
# trader, or receive them inside a supplier's kit; and when it builds another cell plant its direct
# imports of cells fall while its need for materials rises. The CTPI UK battery assessment (Nov 2026)
# puts it as "a cell plant moves the dependence upstream without removing it". This file measures that
# dependence from the country's downstream production.
#
# For an upstream node U consumed by a downstream node D of the same chain (config
# strategic_posture$embedded_need$consumers, e.g. Batteries Refining <- Batteries Assembly):
#   consumer_share   the country's share of world D production: GCIM operating capacity share where the
#                    monitor covers D (investment_capacity_shares()), else its located share of world D
#                    supply (home_share_lo of the supply structure).
#   supply_share     its located share of world U supply (home_share_lo).
#   embedded_gap     1 - min(1, supply_share / consumer_share): the part of the U its D production uses
#                    that it does not make itself. Because world U supply roughly meets world D use, the
#                    ratio of world shares stands in for tonnes of material per unit of output (no
#                    material-intensity table is needed; mixed-use materials such as nickel make it an
#                    approximation, documented in the method).
#   embedded_material  consumer_share >= min_consumer_share: below it the downstream use is too small to
#                    describe a dependence (gap 0, not NA).
#   coercive_embedded_share  embedded_gap x coercive_world_share of U (control basis when ownership is
#                    on): the share of the country's U use that would come from coercive-controlled supply
#                    if bought on the world market. It is the embedded counterpart of
#                    coercive_import_share and enters Test 2's own-exposure leg (posture_engine.R).
#   embedded_trusted_cover  (trusted_world_share - supply_share) / (embedded_gap x consumer_share): trusted
#                    foreign supply over the country's shortfall, both in world-share units (CTPI's
#                    "capacity balance"); descriptive, because trusted supply is shared by every buyer.
# sn_embedded_exposure (sp_embedded_need_family()) is the need family: the within-cell mid-rank percentile
# of coercive_embedded_share among countries whose downstream use is material (NA elsewhere).
#
# Pure: no IO. Needs sp_helpers.R.

SP_EMBEDDED_COLUMNS <- c("embedded_consumer", "embedded_consumer_share", "embedded_consumer_basis", "embedded_supply_share",
                         "embedded_gap", "embedded_material", "coercive_embedded_share", "embedded_trusted_cover")

# consumers config -> data.frame(tech, supply_chain, consumer_tech, consumer_stage). cfg: a named list
# "Tech/Stage" = "Tech/Stage" (upstream = downstream consumer).
sp_embedded_consumers <- function(cfg) {
  if (is.null(cfg) || !length(cfg)) {
    return(data.frame(tech = character(), supply_chain = character(), consumer_tech = character(), consumer_stage = character()))
  }
  up <- strsplit(names(cfg), "/", fixed = TRUE)
  dn <- strsplit(as.character(unlist(cfg)), "/", fixed = TRUE)
  if (any(lengths(up) != 2) || any(lengths(dn) != 2)) stop("embedded_need consumers: write each as \"Tech/Stage\": \"Tech/Stage\".", call. = FALSE)
  out <- data.frame(tech = vapply(up, `[`, "", 1), supply_chain = vapply(up, `[`, "", 2),
                    consumer_tech = vapply(dn, `[`, "", 1), consumer_stage = vapply(dn, `[`, "", 2), stringsAsFactors = FALSE)
  if (!all(is_supply_chain_stage(c(out$supply_chain, out$consumer_stage)))) stop("embedded_need consumers: unknown stage name.", call. = FALSE)
  if (any(out$supply_chain == "Deployment")) stop("embedded_need consumers: Deployment has no supply to need.", call. = FALSE)
  out
}

# cells: the supply structure's cell table (iso3, tech, supply_chain, home_share_lo, coercive_world_share,
# trusted_world_share). capacity: iso3, tech, supply_chain, operating_share (or NULL). consumers:
# sp_embedded_consumers(). capacity_alias: a named list "Tech/Stage" = "Tech/Stage" saying which capacity
# node holds a consumer's product in the monitor's own mapping (GCIM files battery cells under Batteries
# Components, so the cell-making consumer Batteries Assembly reads its capacity from there). An alias applies
# only while its target node has capacity rows, so it lapses by itself once the monitor's mapping files cells
# at Assembly. Returns one row per country x upstream cell with SP_EMBEDDED_COLUMNS.
sp_embedded_exposure <- function(cells, capacity, consumers, min_consumer_share = 0.005, capacity_alias = NULL) {
  if (!nrow(consumers)) return(NULL)
  cap_tech <- consumers$consumer_tech
  cap_stage <- consumers$consumer_stage
  if (length(capacity_alias) && !is.null(capacity) && nrow(capacity)) {
    from <- names(capacity_alias)
    to <- strsplit(as.character(unlist(capacity_alias)), "/", fixed = TRUE)
    cap_nodes <- unique(paste(capacity$tech, capacity$supply_chain, sep = "/"))
    for (i in seq_along(from)) {
      if (!paste(to[[i]], collapse = "/") %in% cap_nodes) next
      hit <- paste(cap_tech, cap_stage, sep = "/") == from[i]
      cap_tech[hit] <- to[[i]][1]
      cap_stage[hit] <- to[[i]][2]
    }
  }
  consumers$cap_tech <- cap_tech
  consumers$cap_stage <- cap_stage
  cells <- as.data.frame(cells, stringsAsFactors = FALSE)
  up <- dplyr::inner_join(cells[, c("iso3", "tech", "supply_chain", "home_share_lo", "coercive_world_share", "trusted_world_share")],
                          consumers, by = c("tech", "supply_chain"))
  dn_loc <- cells[, c("iso3", "tech", "supply_chain", "home_share_lo")]
  names(dn_loc) <- c("iso3", "consumer_tech", "consumer_stage", "consumer_located")
  up <- dplyr::left_join(up, dn_loc, by = c("iso3", "consumer_tech", "consumer_stage"))
  cap_share <- rep(NA_real_, nrow(up))
  if (!is.null(capacity) && nrow(capacity)) {
    covered <- paste(up$cap_tech, up$cap_stage) %in% paste(capacity$tech, capacity$supply_chain)
    k <- match(paste(up$iso3, up$cap_tech, up$cap_stage), paste(capacity$iso3, capacity$tech, capacity$supply_chain))
    cap_share[covered] <- 0
    cap_share[covered & !is.na(k)] <- capacity$operating_share[k[covered & !is.na(k)]]
  }
  up$embedded_consumer <- paste(up$consumer_tech, up$consumer_stage, sep = " ")
  up$embedded_consumer_basis <- ifelse(!is.na(cap_share), "operating_capacity", ifelse(!is.na(up$consumer_located), "located_supply", NA_character_))
  up$embedded_consumer_share <- dplyr::coalesce(cap_share, up$consumer_located)
  up$embedded_supply_share <- up$home_share_lo
  d <- up$embedded_consumer_share
  s <- dplyr::coalesce(up$embedded_supply_share, 0)
  up$embedded_material <- !is.na(d) & d >= min_consumer_share
  up$embedded_gap <- ifelse(is.na(d), NA_real_, ifelse(up$embedded_material, 1 - pmin(1, s / d), 0))
  up$coercive_embedded_share <- up$embedded_gap * up$coercive_world_share
  short <- up$embedded_gap * d
  up$embedded_trusted_cover <- ifelse(up$embedded_material & short > 0 & !is.na(up$trusted_world_share),
                                      pmax(up$trusted_world_share - s, 0) / short, NA_real_)
  up[, c("iso3", "tech", "supply_chain", SP_EMBEDDED_COLUMNS)]
}

# The need family on the cell table (iso3, tech, supply_chain, coercive_embedded_share,
# embedded_material): within-cell mid-rank percentile of coercive_embedded_share over the countries where
# it is observed and the downstream use is material; NA elsewhere and in cells without a consumer.
sp_embedded_need_family <- function(tbl) {
  if (!"coercive_embedded_share" %in% names(tbl)) {
    tbl$sn_embedded_exposure <- NA_real_
    return(tbl)
  }
  v <- tbl$coercive_embedded_share
  cell <- paste(tbl$tech, tbl$supply_chain, sep = "|")
  # Ranked among the countries whose downstream use is material; NA elsewhere, so the family adds
  # information only where a country produces downstream (a 0 would dilute the direct-import families of
  # every importer that makes nothing downstream).
  v[tbl$embedded_material %in% FALSE] <- NA_real_
  pct <- stats::ave(v, cell, FUN = sp_midrank_pct)
  tbl$sn_embedded_exposure <- pct
  tbl
}
