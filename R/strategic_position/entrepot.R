# Transit hubs in import exposure (NEIS 2026-12-10, GC_011). A country's recorded supplier of a raw material is
# sometimes a hub that produces none of it: Belgium's crude oil arrives from the Netherlands (98.4% of imports),
# which is Rotterdam transit, not Dutch production. Read as supply, the hub makes the importer look dependent on
# one trusted neighbour and hides where the material comes from.
#
# The entrepot signature: in a raw-material cell (stages, default Extraction) with a production listing that covers
# most of the world (a top-producer listing of at least min_coverage of world output on one of production_measures),
# the importer's largest supplier, holding at least min_share of its imports, has no measured production of the
# cell's material. Later stages are left alone: their baskets are processed goods a mineral-refining list does not
# describe. Its share is
# re-attributed to the hub's own import origins (mirror data: the hub's imports of the same cell, the importer
# and the hub excluded), one step. A hub without recorded imports of the cell is left as it is
# (entrepot_status "unresolved").
#
# Pure: no IO.

SP_ENTREPOT_PRODUCTION_MEASURES <- c("ei_production", "iea_mineral_mining", "ei_mineral_mining", "uranium_mine_production")

# The measured producers of each covered cell: one row per (tech, supply_chain, iso3) with a positive share on a
# production listing that covers at least min_coverage of the world. mss: major_supplier_shares.
sp_entrepot_producers <- function(mss, production_measures = SP_ENTREPOT_PRODUCTION_MEASURES, min_coverage = 0.9,
                                  stages = "Extraction") {
  x <- mss[mss$measure %in% production_measures & mss$supply_chain %in% stages & !(mss$is_aggregate %in% TRUE) & !is.na(mss$world_share) &
             grepl("^[A-Z]{3}$", toupper(as.character(mss$iso3))), , drop = FALSE]
  if (nrow(x) == 0) return(tibble::tibble(tech = character(), supply_chain = character(), iso3 = character()))
  x$iso3 <- toupper(as.character(x$iso3))
  # a cell is tested where one of its listings covers min_coverage of the world; a supplier on ANY production
  # listing of the cell (whatever that listing covers) is a producer: manganese miners are not hubs of a battery
  # basket because the manganese list is short
  cov <- x %>%
    dplyr::group_by(tech, supply_chain, measure, mineral) %>%
    dplyr::summarise(listed = sum(world_share), .groups = "drop") %>%
    dplyr::filter(listed >= min_coverage - 1e-9) %>%
    dplyr::distinct(tech, supply_chain)
  x %>%
    dplyr::semi_join(cov, by = c("tech", "supply_chain")) %>%
    dplyr::filter(world_share > 0) %>%
    dplyr::distinct(tech, supply_chain, iso3) %>%
    dplyr::bind_rows(
      # a covered cell with no positive producer row still counts as covered (marker row, iso3 NA)
      dplyr::mutate(cov, iso3 = NA_character_)
    ) %>%
    dplyr::distinct()
}

# Re-attribute entrepot suppliers. import_exposure: sp_import_exposure() rows (importer_iso, tech, supply_chain,
# imports_usd, gdp_usd, ...). partner_cells: (reporter_iso, partner_iso, tech, supply_chain, imports_usd), the
# reconciled importer x supplier flows. producers: sp_entrepot_producers(). alignment / coercive_pairs: as
# sp_import_exposure() takes them. Returns list(exposure = import_exposure with the supplier columns recomputed
# on the re-attributed flows for affected rows and entrepot_hubs / entrepot_share / entrepot_status added,
# hubs = one row per (importer, cell, hub)).
sp_entrepot_reattribute <- function(import_exposure, partner_cells, producers, alignment, coercive_pairs = NULL,
                                    min_share = 0.25, china_iso3 = SP_CHINA_ISO3) {
  keys <- c("importer_iso", "tech", "supply_chain")
  ie <- import_exposure
  ie$entrepot_hubs <- NA_character_
  ie$entrepot_share <- NA_real_
  ie$entrepot_status <- NA_character_
  empty_hubs <- tibble::tibble(importer_iso = character(), tech = character(), supply_chain = character(),
                               hub_iso3 = character(), hub_share = numeric(), status = character())
  covered <- dplyr::distinct(producers, tech, supply_chain)
  prod <- dplyr::filter(producers, !is.na(iso3))
  flows <- tibble::tibble(
    importer_iso = toupper(as.character(partner_cells$reporter_iso)),
    exporter_iso = toupper(as.character(partner_cells$partner_iso)),
    tech = as.character(partner_cells$tech),
    supply_chain = as.character(partner_cells$supply_chain),
    value = as.numeric(partner_cells$imports_usd)
  ) %>%
    dplyr::filter(!is.na(value), value > 0, importer_iso != exporter_iso) %>%
    dplyr::semi_join(covered, by = c("tech", "supply_chain"))
  if (nrow(flows) == 0) return(list(exposure = ie, hubs = empty_hubs))
  shares <- flows %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(keys))) %>%
    dplyr::mutate(share = value / sum(value)) %>%
    dplyr::ungroup()
  hubs <- shares %>%
    dplyr::arrange(dplyr::desc(value), exporter_iso) %>%
    dplyr::distinct(dplyr::across(dplyr::all_of(keys)), .keep_all = TRUE) %>%
    dplyr::filter(share >= min_share) %>%
    dplyr::anti_join(prod, by = c("tech", "supply_chain", "exporter_iso" = "iso3")) %>%
    dplyr::semi_join(dplyr::filter(ie, !is.na(imports_usd), imports_usd > 0), by = keys)
  if (nrow(hubs) == 0) return(list(exposure = ie, hubs = empty_hubs))
  # the hub's own origins for the cell (the importer and the hub excluded)
  origins <- flows %>%
    dplyr::rename(hub_iso3 = importer_iso, origin_iso = exporter_iso, origin_value = value)
  re <- hubs %>%
    dplyr::select(dplyr::all_of(keys), hub_iso3 = exporter_iso, hub_value = value) %>%
    dplyr::inner_join(origins, by = c("hub_iso3", "tech", "supply_chain"), relationship = "many-to-many") %>%
    dplyr::filter(origin_iso != importer_iso) %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(keys)), hub_iso3) %>%
    dplyr::mutate(value = hub_value * origin_value / sum(origin_value)) %>%
    dplyr::ungroup()
  resolved <- dplyr::distinct(re, dplyr::across(dplyr::all_of(keys)), hub_iso3)
  hub_tbl <- hubs %>%
    dplyr::transmute(dplyr::across(dplyr::all_of(keys)), hub_iso3 = exporter_iso, hub_share = share) %>%
    dplyr::left_join(dplyr::mutate(resolved, ok = TRUE), by = c(keys, "hub_iso3")) %>%
    dplyr::mutate(status = dplyr::if_else(ok %in% TRUE, "reattributed", "unresolved")) %>%
    dplyr::select(-ok)
  # the re-attributed flows of each affected importer-cell: its non-hub suppliers plus the hubs' origins
  aff <- dplyr::distinct(dplyr::filter(hub_tbl, status == "reattributed"), dplyr::across(dplyr::all_of(keys)))
  if (nrow(aff) > 0) {
    kept <- shares %>%
      dplyr::semi_join(aff, by = keys) %>%
      dplyr::anti_join(dplyr::filter(hub_tbl, status == "reattributed"), by = c(keys, "exporter_iso" = "hub_iso3")) %>%
      dplyr::select(dplyr::all_of(keys), exporter_iso, value)
    moved <- re %>% dplyr::select(dplyr::all_of(keys), exporter_iso = origin_iso, value)
    new_flows <- dplyr::bind_rows(kept, moved) %>%
      dplyr::group_by(dplyr::across(dplyr::all_of(keys)), exporter_iso) %>%
      dplyr::summarise(value_last = sum(value), .groups = "drop")
    gdp <- dplyr::distinct(dplyr::filter(ie, !is.na(gdp_usd)), iso3 = importer_iso, gdp_usd)
    gdp <- gdp[!duplicated(gdp$iso3), , drop = FALSE]
    rec <- sp_import_exposure(new_flows, alignment, gdp, china_iso3 = china_iso3, coercive_pairs = coercive_pairs)
    rec <- dplyr::semi_join(rec, aff, by = keys)
    cols <- intersect(c("n_suppliers", "top_supplier_iso3", "top_supplier_share", "import_hhi", "china_share", "opposite_bloc_share",
                        "coercive_import_share", "trusted_import_share", "alignment_coverage_share"), intersect(names(rec), names(ie)))
    idx <- match(paste(rec$importer_iso, rec$tech, rec$supply_chain), paste(ie$importer_iso, ie$tech, ie$supply_chain))
    ok <- !is.na(idx)
    for (cl in cols) ie[[cl]][idx[ok]] <- rec[[cl]][ok]
  }
  summ <- hub_tbl %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(keys))) %>%
    dplyr::summarise(entrepot_hubs = paste(hub_iso3, collapse = ";"), entrepot_share = sum(hub_share),
                     entrepot_status = if (all(status == "reattributed")) "reattributed" else if (any(status == "reattributed")) "partial" else "unresolved",
                     .groups = "drop")
  j <- match(paste(summ$importer_iso, summ$tech, summ$supply_chain), paste(ie$importer_iso, ie$tech, ie$supply_chain))
  ok <- !is.na(j)
  ie$entrepot_hubs[j[ok]] <- summ$entrepot_hubs[ok]
  ie$entrepot_share[j[ok]] <- summ$entrepot_share[ok]
  ie$entrepot_status[j[ok]] <- summ$entrepot_status[ok]
  list(exposure = ie, hubs = hub_tbl)
}
