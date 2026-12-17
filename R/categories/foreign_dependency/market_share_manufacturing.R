# Market Share theme builder functions. Needs R/utils/country.R, R/utils/scurve.R and
# R/categories/investment/investment_momentum.R (investment_product_to_stage()); foreign_dependency.R
# is not needed. The capacity helpers here (gcim_product_capacity_shares(),
# electrolyser_capacity_shares()) are shared with the Foreign Dependency theme and the coalition's
# supplier test (R/indices/coalition.R).

# ---- Manufacturing capacity by economy (GCIM) ----
# Clean Investment Monitor (Rhodium Group and MIT CEEPR) products the capacity measures read:
# GCIM Technology x Product -> pipeline technology. Each product is staged by
# investment_product_to_stage(product, technology) (the #383 remap): solar cells and wind blades are
# Components; solar modules, nacelles and ZEVs are Assembly; battery cells are Batteries Assembly
# (HS 8507.60, cells and packs), not Components. One product per (tech, stage), so nothing is copied
# onto the other manufacturing stage: Batteries Components (HS 8507.90 parts) has no GCIM product.
GCIM_CAPACITY_PRODUCTS <- data.frame(
  technology = c("Solar", "Solar", "Wind", "Wind", "Batteries", "Zero Emission Vehicles"),
  product = c("Modules", "Cells", "Nacelles", "Blades", "Cells", "ZEVs"),
  tech = c("Solar", "Solar", "Wind", "Wind", "Batteries", "Electric Vehicles"),
  stringsAsFactors = FALSE
)
GCIM_CURRENT_CAPACITY <- "Current operational capacity"
GCIM_CAPACITY_SOURCE <- "Rhodium Group and MIT CEEPR, Clean Investment Monitor Global 2026 (Q4 2025 data)"
# GCIM country labels that are not an economy: capacity GCIM could not place. It stays in the world
# total and never becomes a supplier row.
GCIM_RESIDUAL_LABELS <- c("Not specified")

# Each economy's share of world capacity of each product in `products` (technology, product, tech),
# from the GCIM mfg_ind_capacity sheet (Country, Technology, Product, Category, Value; as
# investment_read_gcim_sheet() reads it). value is the economy's capacity in `category` (by default
# the current operational capacity, the Q4 2025 snapshot) in the product's own unit; world_total sums
# every row GCIM lists for the product, "Not specified" included. Every economy GCIM lists for the
# product (in any category) gets a row, 0 if it has no capacity in `category`.
# Returns country, technology, product, tech, supply_chain, value, world_total, world_share,
# is_residual. Stops on a product the sheet does not carry or that has no stage.
gcim_product_capacity_shares <- function(capacity_tbl,
                                         products = GCIM_CAPACITY_PRODUCTS,
                                         category = GCIM_CURRENT_CAPACITY) {
  need <- c("Country", "Technology", "Product", "Category", "Value")
  missing_cols <- setdiff(need, names(capacity_tbl))
  if (!inherits(capacity_tbl, "data.frame") || length(missing_cols) > 0) {
    stop("capacity_tbl must be the GCIM capacity sheet with columns ", paste(need, collapse = ", "),
         if (length(missing_cols) > 0) paste0("; missing ", paste(missing_cols, collapse = ", ")), ".")
  }
  products <- as.data.frame(products, stringsAsFactors = FALSE)
  if (!all(c("technology", "product", "tech") %in% names(products)) || nrow(products) == 0) {
    stop("products must list technology, product and tech.")
  }
  products$supply_chain <- investment_product_to_stage(products$product, products$technology)
  if (anyNA(products$supply_chain)) {
    stop("No supply-chain stage for GCIM product(s): ",
         paste(products$technology[is.na(products$supply_chain)], products$product[is.na(products$supply_chain)], collapse = ", "), ".")
  }
  cell <- paste(products$tech, products$supply_chain)
  if (anyDuplicated(cell)) {
    stop("Two GCIM products fall in one (tech, stage): ", paste(unique(cell[duplicated(cell)]), collapse = ", "), ".")
  }

  country <- stringr::str_squish(as.character(capacity_tbl$Country))
  technology <- tolower(stringr::str_squish(as.character(capacity_tbl$Technology)))
  product <- tolower(stringr::str_squish(as.character(capacity_tbl$Product)))
  status <- stringr::str_squish(as.character(capacity_tbl$Category))
  value <- suppressWarnings(as.numeric(capacity_tbl$Value))
  value[is.na(value)] <- 0
  if (!category %in% status) {
    stop("The GCIM capacity sheet has no '", category, "' rows.")
  }

  out <- lapply(seq_len(nrow(products)), function(i) {
    hit <- technology == tolower(products$technology[[i]]) & product == tolower(products$product[[i]]) & !is.na(country)
    if (!any(hit)) {
      stop("The GCIM capacity sheet has no ", products$technology[[i]], " / ", products$product[[i]], " rows.")
    }
    listed <- unique(country[hit])
    in_cat <- hit & status == category
    by_country <- tapply(value[in_cat], factor(country[in_cat], levels = listed), sum)
    by_country[is.na(by_country)] <- 0
    world <- sum(by_country)
    tibble::tibble(
      country = listed,
      technology = products$technology[[i]],
      product = products$product[[i]],
      tech = products$tech[[i]],
      supply_chain = products$supply_chain[[i]],
      value = as.numeric(by_country[listed]),
      world_total = world,
      world_share = if (world > 0) as.numeric(by_country[listed]) / world else NA_real_,
      is_residual = listed %in% GCIM_RESIDUAL_LABELS | is_aggregate_or_residual(listed)
    )
  })
  dplyr::bind_rows(out)
}

# ---- Electrolyser manufacturing capacity (IEA ETP 2026) ----
# data/reference/iea_etp2026_electrolyser_shares.csv: iso3, entity, share, year, is_aggregate, note,
# source, licence, verification_status. One row per entity ETP 2026 names (China, Europe, the United
# States) plus a residual row with no iso3 ("Rest of world", 1 minus the listed shares). ETP says
# "Europe", filed as the EU code with is_aggregate = TRUE. Checks that the rows add to 1 and returns
# the listed rows only (the residual is nobody's share): iso3, entity, share, year, is_aggregate,
# source, note.
electrolyser_capacity_shares <- function(shares, tolerance = 0.005) {
  need <- c("iso3", "entity", "share", "year", "is_aggregate", "source")
  missing_cols <- setdiff(need, names(shares))
  if (!inherits(shares, "data.frame") || length(missing_cols) > 0) {
    stop("Electrolyser shares lack column(s): ", paste(missing_cols, collapse = ", "), ".")
  }
  share <- suppressWarnings(as.numeric(shares$share))
  if (anyNA(share) || any(share < 0 | share > 1)) {
    stop("Electrolyser shares must be numbers in [0, 1].")
  }
  if (abs(sum(share) - 1) > tolerance) {
    stop("Electrolyser shares add to ", round(sum(share), 4), ", not 1; list the residual as a row without iso3.")
  }
  iso3 <- toupper(trimws(as.character(shares$iso3)))
  iso3[iso3 %in% c("", "NA")] <- NA_character_
  listed <- !is.na(iso3)
  if (anyDuplicated(iso3[listed])) {
    stop("Electrolyser shares list one iso3 twice.")
  }
  tibble::tibble(
    iso3 = iso3[listed],
    entity = as.character(shares$entity[listed]),
    share = share[listed],
    year = as.integer(shares$year[listed]),
    is_aggregate = as.logical(toupper(as.character(shares$is_aggregate[listed])) %in% c("TRUE", "T", "1")),
    source = as.character(shares$source[listed]),
    note = if ("note" %in% names(shares)) as.character(shares$note[listed]) else NA_character_
  )
}

# ---- Market Share rows ----
# Each economy of the EI roster `ei` (Country, EU) with its share of world manufacturing capacity
# per (tech, stage): the GCIM current operational capacity of each product in `products` (year
# `year`, 2025), and, when `electrolyser_shares` is given, Green Hydrogen Assembly from IEA ETP 2026
# (its own year). GCIM is a census of tracked plants, so a roster economy it does not list holds an
# observed zero; ETP names three entities, so only they (and, for Europe, each EU member, which
# carries the bloc share) get an electrolyser row. Returns Country, tech, supply_chain, product,
# market_share, market_share_index (median_scurve within each tech x stage, over the entities the
# source names: an EU bloc counts once), Year, source, basis.
market_share_manufacturing_capacity_shares <- function(ei,
                                                       gcim_capacity,
                                                       electrolyser_shares = NULL,
                                                       products = GCIM_CAPACITY_PRODUCTS,
                                                       category = GCIM_CURRENT_CAPACITY,
                                                       year = 2025L,
                                                       eu_code = "EUU",
                                                       gamma = 0.5) {
  require_columns(ei, c("Country", "EU"), label = "ei")
  roster <- dplyr::distinct(ei, Country, EU)
  roster$iso3 <- country_name_to_iso3(roster$Country)
  roster <- roster[!is.na(roster$iso3), , drop = FALSE]

  shares <- gcim_product_capacity_shares(gcim_capacity, products = products, category = category)
  shares <- shares[!shares$is_residual, , drop = FALSE]
  shares$iso3 <- country_name_to_iso3(shares$country)
  if (anyNA(shares$iso3)) {
    stop("GCIM capacity rows with no ISO3 code: ", paste(unique(shares$country[is.na(shares$iso3)]), collapse = ", "))
  }
  cells <- unique(shares[c("tech", "supply_chain", "technology", "product")])
  gcim_rows <- tidyr::crossing(roster[c("Country", "iso3")], cells) %>%
    dplyr::left_join(shares[c("iso3", "tech", "supply_chain", "world_share")], by = c("iso3", "tech", "supply_chain")) %>%
    dplyr::transmute(
      Country, tech, supply_chain,
      product = paste(technology, product),
      market_share = dplyr::coalesce(world_share, 0),
      Year = as.integer(year),
      source = GCIM_CAPACITY_SOURCE,
      basis = "economy"
    )

  h2_rows <- NULL
  if (!is.null(electrolyser_shares)) {
    e <- electrolyser_capacity_shares(electrolyser_shares)
    own <- e[!e$is_aggregate, , drop = FALSE]
    bloc <- e[e$is_aggregate & e$iso3 == eu_code, , drop = FALSE]
    h2 <- roster
    h2$share <- own$share[match(h2$iso3, own$iso3)]
    h2$basis <- ifelse(is.na(h2$share), NA_character_, "economy")
    if (nrow(bloc) == 1) {
      eu <- is.na(h2$share) & h2$EU %in% 1
      h2$share[eu] <- bloc$share
      h2$basis[eu] <- "eu_bloc"
    }
    h2 <- h2[!is.na(h2$share), , drop = FALSE]
    h2_rows <- tibble::tibble(
      Country = h2$Country, tech = "Green Hydrogen", supply_chain = "Assembly",
      product = "Electrolysers", market_share = h2$share,
      Year = as.integer(e$year[[1]]), source = e$source[[1]], basis = h2$basis
    )
  }

  # The index ranks each entity the source names once: the EU members that carry ETP's Europe
  # share are one bloc entity in the rank pool (as the ETP 2024 path's country2 list did), and
  # every member then takes the bloc's index. Ranking the 26 copies would weigh the bloc 26 times
  # and move every other entity's index with the size of the roster's EU membership.
  rows <- dplyr::bind_rows(gcim_rows, h2_rows)
  rows$rank_key <- ifelse(rows$basis %in% "eu_bloc", paste0("bloc:", eu_code), rows$Country)
  idx <- rows %>%
    dplyr::distinct(tech, supply_chain, rank_key, market_share) %>%
    dplyr::group_by(tech, supply_chain) %>%
    dplyr::mutate(market_share_index = median_scurve(market_share, gamma = gamma)) %>%
    dplyr::ungroup()
  if (anyDuplicated(idx[c("tech", "supply_chain", "rank_key")])) {
    stop("A bloc's member rows carry different shares; they must all carry the bloc share.")
  }
  rows %>%
    dplyr::left_join(idx[c("tech", "supply_chain", "rank_key", "market_share_index")],
                     by = c("tech", "supply_chain", "rank_key")) %>%
    dplyr::select(-rank_key)
}

# Canonical "Market Share" rows (raw share and index) per economy, tech and stage, plus the
# one-value "Clean Tech Midstream" composite (mean of the per-product indexes other than ZEVs, filed
# at Assembly; not an index technology, so it scores no cell). Shared by the Market Share (EO) and
# Foreign Dependency (ES) themes. No manufacturing-pair copy: each stage has its own product.
market_share_manufacturing_build_capacity <- function(ei,
                                                      gcim_capacity,
                                                      electrolyser_shares = NULL,
                                                      year = 2025L,
                                                      gamma = 0.5,
                                                      products = GCIM_CAPACITY_PRODUCTS) {
  ms <- market_share_manufacturing_capacity_shares(
    ei, gcim_capacity, electrolyser_shares = electrolyser_shares, products = products,
    year = year, gamma = gamma
  )
  explain_raw <- ifelse(
    ms$product == "Electrolysers",
    paste0(
      "Share of world electrolyser manufacturing capacity in ", ms$Year, " (IEA ETP 2026)",
      ifelse(ms$basis == "eu_bloc", "; ETP reports Europe as one bloc, and each EU member carries its share", "")
    ),
    paste0(
      "Share of world current operational ", ms$product, " manufacturing capacity, ", ms$Year,
      " (GCIM; world = every economy GCIM lists, capacity it could not place included)"
    )
  )
  rows <- dplyr::bind_rows(
    dplyr::mutate(ms, data_type = "raw", value = market_share, explanation = explain_raw),
    dplyr::mutate(ms, data_type = "index", value = market_share_index,
                  explanation = paste0("Percent-rank of the ", product, " capacity share across economies"))
  ) %>%
    dplyr::mutate(category = "Foreign Dependency", variable = "Market Share") %>%
    dplyr::select(Country, tech, supply_chain, category, variable, data_type, value, Year, source, explanation)

  comp <- ms %>%
    dplyr::filter(tech != "Electric Vehicles") %>%
    dplyr::group_by(Country) %>%
    dplyr::summarize(mean_idx = mean(market_share_index, na.rm = TRUE), .groups = "drop") %>%
    dplyr::mutate(
      tech = "Clean Tech Midstream",
      supply_chain = "Assembly",
      category = "Foreign Dependency",
      variable = "Market Share",
      data_type = "index",
      value = median_scurve(mean_idx, gamma = gamma),
      Year = as.integer(year),
      source = GCIM_CAPACITY_SOURCE,
      explanation = paste(
        "Percent-rank of the mean of the per-product manufacturing-capacity indexes (GCIM solar cells",
        "and modules, blades, nacelles and battery cells; IEA ETP 2026 electrolysers), filed under Assembly"
      )
    ) %>%
    dplyr::select(Country, tech, supply_chain, category, variable, data_type, value, Year, source, explanation)

  dplyr::bind_rows(rows, comp)
}

market_share_manufacturing_build_ev_midstream <- function(ei,
                                                          ev_midstream,
                                                          year = 2024L,
                                                          gamma = 0.5) {
  require_columns(ei, c("Country", "EU", "SubRegion"), label = "ei")
  require_columns(
    ev_midstream,
    c("Year", "Region", "Domestic.Production", "Domestic.sales", "import_share", "market_share"),
    label = "ev_midstream"
  )

  # Same expansion as foreign_dependency_build_ev_midstream() (see the comments there), kept
  # inline so this file does not need foreign_dependency.R. The five IEA regions partition the world;
  # Rest of World is the remainder, so it holds non-EU Europe. The legacy joins sent the EI
  # "Europe" sub-region to a placeholder ("boop") that matched nothing, which dropped the
  # United Kingdom, Norway, Turkiye, Ukraine, Switzerland, Iceland, Serbia and North
  # Macedonia from the EV rows.
  ev_regions <- c("China", "European Union", "North America", "Other Asia Pacific", "Rest of World")
  countries <- ei %>%
    dplyr::distinct(Country, EU, SubRegion) %>%
    dplyr::mutate(
      Region = dplyr::case_when(
        Country == "China" ~ "China",
        EU %in% 1 ~ "European Union",
        SubRegion %in% "North America" ~ "North America",
        SubRegion %in% "Asia Pacific" ~ "Other Asia Pacific",
        TRUE ~ "Rest of World"
      )
    )
  assert_unique_keys(countries, "Country", label = "ei")

  # The extract's `import_share` is (production - sales) / sales, a net export ratio (positive
  # = net exporter), and is ranked that way round; it is renamed for what it holds and checked
  # against that definition so a true import share cannot enter with the wrong sign.
  regional <- ev_midstream %>%
    dplyr::filter(as.character(Year) == as.character(year)) %>%
    dplyr::transmute(
      Region,
      Domestic.sales,
      Domestic.Production,
      net_export_ratio = import_share,
      market_share
    )
  if (!setequal(regional$Region, ev_regions) || anyDuplicated(regional$Region) > 0) {
    stop(
      "ev_midstream must have one row per IEA region for ", year, " (",
      paste(ev_regions, collapse = ", "), "); found: ", paste(regional$Region, collapse = ", ")
    )
  }
  implied <- (regional$Domestic.Production - regional$Domestic.sales) / regional$Domestic.sales
  off <- abs(regional$net_export_ratio - implied) > 1e-6
  if (any(off | is.na(off))) {
    stop(
      "ev_midstream import_share is not (production - sales) / sales for ",
      paste(regional$Region[off | is.na(off)], collapse = ", "),
      "; the EV Assembly net export term assumes that definition."
    )
  }

  explanations <- c(
    Domestic.sales = "EV sales in the region (million vehicles)",
    Domestic.Production = "EV production in the region (million vehicles)",
    net_export_ratio = paste(
      "Net export ratio of the region = (production - sales) / sales; positive means net",
      "exporter, negative net importer (the IEA extract labels it import_share)"
    ),
    market_share = "The region's share of world EV production",
    production_index = "Percent-ranked EV production of the region",
    sales_index = "Percent-ranked EV sales of the region",
    net_export_index = "Percent-ranked net export ratio of the region (higher = less dependent on imported EVs)",
    market_share_index = "Percent-ranked share of world EV production",
    ev_Midstream_index = "Mean of the percent-ranked production, net export ratio and market share"
  )

  countries %>%
    dplyr::inner_join(regional, by = "Region", relationship = "many-to-one") %>%
    dplyr::mutate(
      production_index = median_scurve(Domestic.Production, gamma = gamma),
      sales_index = median_scurve(Domestic.sales, gamma = gamma),
      net_export_index = median_scurve(net_export_ratio, gamma = gamma),
      market_share_index = median_scurve(market_share, gamma = gamma)
    ) %>%
    dplyr::rowwise() %>%
    # Sales are demand, not manufacturing: they stay out of the composite and are emitted as
    # Deployment rows (user decision 2026-10-26, docs/supply_chain_stages.md).
    dplyr::mutate(ev_Midstream_index = mean(c(production_index, net_export_index, market_share_index))) %>%
    dplyr::ungroup() %>%
    dplyr::select(
      Country, Region,
      Domestic.sales, Domestic.Production, net_export_ratio, market_share,
      production_index, sales_index, net_export_index, market_share_index, ev_Midstream_index
    ) %>%
    tidyr::pivot_longer(
      cols = -c(Country, Region),
      names_to = "variable",
      values_to = "value"
    ) %>%
    # Production, market share, the net export ratio (a production surplus) and the composite
    # are Assembly, the vehicle-manufacturing step; sales are Deployment.
    dplyr::mutate(
      tech = "Electric Vehicles",
      supply_chain = dplyr::if_else(variable %in% c("Domestic.sales", "sales_index"), "Deployment", "Assembly"),
      category = "Foreign Dependency",
      data_type = dplyr::if_else(stringr::str_detect(variable, "_index$"), "index", "raw"),
      explanation = paste0(
        unname(explanations[variable]), ". Region-level context, IEA region: ", Region,
        " (the regional value is copied to each economy in it; the economy's own ZEV capacity is",
        " the GCIM Market Share row)"
      ),
      variable = stringr::str_remove(variable, "_index$"),
      Year = as.integer(year),
      source = "IEA EV Outlook"
    ) %>%
    dplyr::select(
      Country,
      tech,
      supply_chain,
      category,
      variable,
      data_type,
      value,
      Year,
      source,
      explanation
    ) %>%
    dplyr::distinct()
}

market_share_manufacturing <- function(ei,
                                       gcim_capacity,
                                       ev_midstream,
                                       electrolyser_shares = NULL,
                                       year = list(capacity = 2025L, ev = 2024L),
                                       gamma = 0.5) {
  # One standardized row per EI country for the regional expansions, as in
  # foreign_dependency_ei_countries(): the expansions rank every row they produce, so EI
  # aggregates ("Total Asia Pacific", "USSR") and raw spellings ("US", "Vietnam") are removed
  # before ranking. Kept inline so this file does not need foreign_dependency.R.
  ei_year <- max(suppressWarnings(as.integer(ei$Year)), na.rm = TRUE)
  ei <- ei %>%
    dplyr::filter(
      as.character(Year) == as.character(ei_year),
      !grepl("World|Other|Total|OECD|OPEC|USSR", Country)
    ) %>%
    dplyr::mutate(Country = standardize_country_names(Country)) %>%
    dplyr::group_by(Country) %>%
    dplyr::summarize(
      EU = max(as.integer(EU), na.rm = TRUE),
      SubRegion = dplyr::first(SubRegion[!is.na(SubRegion) & nzchar(SubRegion)]),
      .groups = "drop"
    )

  # Current operational capacity per economy (GCIM 2025, IEA ETP 2026 for electrolysers); the IEA
  # ETP 2024 pipeline-to-2035 shares this theme used to read are retired.
  capacity_tbl <- market_share_manufacturing_build_capacity(
    ei = ei,
    gcim_capacity = gcim_capacity,
    electrolyser_shares = electrolyser_shares,
    year = year[["capacity"]],
    gamma = gamma
  ) %>%
    dplyr::mutate(
      variable = dplyr::if_else(variable == "Market Share", "Overall Market Share", variable)
    )

  ev_tbl <- market_share_manufacturing_build_ev_midstream(
    ei = ei,
    ev_midstream = ev_midstream,
    year = year[["ev"]],
    gamma = gamma
  ) %>%
    dplyr::mutate(
      variable = dplyr::if_else(variable == "ev_Midstream", "Overall Production", variable)
    )

  standardized <- lapply(list(capacity_tbl, ev_tbl), standardize_bind_rows_inputs)

  output <- dplyr::bind_rows(standardized)
  output <- standardize_theme_table(output)
  validate_schema(output)
  output
}
