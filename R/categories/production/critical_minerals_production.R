# Critical minerals production theme builder functions.

# === Critical minerals production (EI data) ===
# These builders translate the EI Statistical Review mineral production tables
# into the canonical schema with demand-weighted rollups.

# ---- Production sheet specifications ----
# Each spec says where a mineral's production series lives in the EI Excel workbook so the
# IO layer can load the correct sheet.
#
# Sheets are addressed by name, not by position: the EI workbook adds and drops sheets
# between releases (the 2026 edition inserted "Data Centre Demand" and "SAF prices" ahead of
# the mineral block, shifting every mineral sheet four places), so positional indices
# silently read the wrong sheet. The value column is resolved from the sheet for the same
# reason — see critical_minerals_production_resolve_val_col().
#
# These are the EI "P-R" (production and reserves) sheets; only their production columns are
# read since the Reserves theme took mineral reserves from USGS MCS (2026-10-09).
critical_minerals_production_specs <- function() {
  list(
    list(sheet = "Cobalt P-R", skip = 2, nm_col = "Thousand tonnes", tech_name = "Cobalt", unit_desc = "Thousand tonnes"),
    list(sheet = "Lithium P-R", skip = 2, nm_col = "Thousand tonnes of Lithium content", tech_name = "Lithium", unit_desc = "Thousand tonnes"),
    list(sheet = "Natural Graphite P-R", skip = 2, nm_col = "Thousand tonnes", tech_name = "Graphite", unit_desc = "Thousand tonnes"),
    list(sheet = "Rare Earth metals P-R", skip = 2, nm_col = "Thousand tonnes1", tech_name = "Rare Earths", unit_desc = "Thousand tonnes"),
    list(sheet = "Copper P-R", skip = 2, nm_col = "Thousand tonnes", tech_name = "Copper", unit_desc = "Thousand tonnes"),
    list(sheet = "Manganese P-R", skip = 2, nm_col = "Thousand tonnes", tech_name = "Manganese", unit_desc = "Thousand tonnes"),
    list(sheet = "Nickel P-R", skip = 2, nm_col = "Thousand tonnes", tech_name = "Nickel", unit_desc = "Thousand tonnes"),
    list(sheet = "Zinc P-R", skip = 2, nm_col = "Thousand tonnes", tech_name = "Zinc", unit_desc = "Thousand tonnes"),
    list(
      # Renamed from "Platinum Group Metals P-R" and restated in kilograms in the 2026
      # edition. Units differ across minerals, which is harmless: each mineral's series is
      # percent-ranked within itself before the techs are rolled up.
      sheet = "PGM", skip = 2, nm_col = "Kilogram", tech_name = "PGMs", unit_desc = "Kilograms"
    )
  )
}

# ---- Resolve the production column on a P-R sheet ----
# Year columns on a mineral P-R sheet, as sheet name / year / position.
#
# The latest year appears three times — production level, growth rate, share — so readxl
# disambiguates the duplicates by column position ("2025...12", "2025...13", "2025...15").
# The leftmost column for a year is the production level; the others are derived from it.
critical_minerals_production_year_columns <- function(sheet_data) {
  matched <- stringr::str_match(names(sheet_data), "^((?:19|20)\\d{2})(?:\\.\\.\\.\\d+)?$")
  keep <- which(!is.na(matched[, 1]))

  tibble::tibble(
    column = names(sheet_data)[keep],
    year = as.integer(matched[keep, 2]),
    position = keep
  )
}

# Production column for `year`, falling back to the sheet's own latest year.
#
# Pinning the readxl position suffix is what went stale before: it moves whenever the
# workbook gains a year or a column, so the name is derived from the sheet every run.
critical_minerals_production_resolve_val_col <- function(sheet_data, year = NULL, sheet_id = NULL) {
  year_cols <- critical_minerals_production_year_columns(sheet_data)
  if (nrow(year_cols) == 0) {
    stop(
      "Production sheet ", sheet_id %||% "<unnamed>",
      " has no year columns; the sheet layout or `skip` has changed."
    )
  }

  target <- if (is.null(year)) max(year_cols$year) else as.integer(year)
  hits <- year_cols[year_cols$year == target, ]

  if (nrow(hits) == 0) {
    target <- max(year_cols$year)
    hits <- year_cols[year_cols$year == target, ]
    message(
      "Production sheet ", sheet_id %||% "<unnamed>", ": no ", year,
      " column; using ", target, "."
    )
  }

  hits$column[which.min(hits$position)]
}

# Latest production year published across the mineral sheets, so every mineral in the
# theme is stamped with one year rather than drifting apart sheet by sheet.
critical_minerals_production_latest_year <- function(production_inputs) {
  years <- vapply(production_inputs, function(spec) {
    year_cols <- critical_minerals_production_year_columns(spec$data)
    if (nrow(year_cols) == 0) NA_integer_ else max(year_cols$year)
  }, integer(1))

  years <- years[!is.na(years)]
  if (length(years) == 0) {
    stop("No year columns found on any EI mineral production sheet.")
  }
  max(years)
}

# ---- USGS mine-production fill ----
# EI lists the main producers of each mineral and puts the rest in "Other": an economy it leaves out
# (or prints as 0) became a 0 in the theme, although USGS reports real mine output for some of them
# (U.S. nickel and cobalt). `fill_spec` (data/reference/usgs_mine_production_fill.csv: mineral,
# usgs_commodity, usgs_unit, scale, ei_unit) names the minerals to fill and the factor from the USGS
# unit to the EI sheet's unit; an optional `countries` column (semicolon-separated) limits the fill to those
# economies (the United States in the shipped spec). Natural graphite and manganese are not listed: USGS prints a dash (no
# U.S. mine output) for them, so their zeros are true zeros. Reads the "World Mine Production" rows of
# the MCS commodity table (MCS2026_World_Data.csv, read as text), "Mine production" for each country
# (not the rounded World total or "Other countries"), in `year` when USGS has it, else its latest year.
# Values are parsed by usgs_mcs_parse_value() (R/categories/reserves/usgs_mcs.R): withheld ("W") and
# not-available codes stay NA, a dash is 0 (and fills nothing). A figure USGS notes as "Estimated."
# has status "estimated", not "reported". `edition` is the MCS edition the table comes from; by
# default the latest data year the table's mine-production rows carry plus one (MCS 2026 carries
# 2024 and 2025), so the label names the file's edition even when the fill reads an earlier year.
# Returns mineral, Country, value (EI unit), status, usgs_year, edition, unit.
critical_minerals_production_usgs_mine_fill <- function(mcs, fill_spec, year = NULL, edition = NULL) {
  need <- c("Section", "Commodity", "Country", "Statistics", "Statistics_detail", "Unit", "Year", "Value")
  missing_cols <- setdiff(need, names(mcs))
  if (length(missing_cols) > 0) {
    stop("The MCS table lacks column(s): ", paste(missing_cols, collapse = ", "), ".")
  }
  if (is.null(edition)) {
    mine_years <- suppressWarnings(as.integer(mcs$Year[grepl("^World Mine Production", mcs$Section) &
                                                         mcs$Statistics == "Production"]))
    if (!any(!is.na(mine_years))) stop("The MCS table has no dated mine-production rows to set its edition from.")
    edition <- max(mine_years, na.rm = TRUE) + 1L
  }
  edition <- as.integer(edition)
  spec_cols <- c("mineral", "usgs_commodity", "usgs_unit", "scale", "ei_unit")
  if (length(setdiff(spec_cols, names(fill_spec))) > 0) {
    stop("fill_spec needs columns ", paste(spec_cols, collapse = ", "), ".")
  }
  out <- lapply(seq_len(nrow(fill_spec)), function(i) {
    s <- fill_spec[i, , drop = FALSE]
    rows <- mcs[
      mcs$Commodity == s$usgs_commodity & grepl("^World Mine Production", mcs$Section) &
        mcs$Statistics == "Production" & stringr::str_squish(mcs$Statistics_detail) == "Mine production",
      , drop = FALSE
    ]
    if (nrow(rows) == 0) {
      stop("The MCS table has no 'Mine production' rows for ", s$usgs_commodity, ".")
    }
    units <- unique(rows$Unit)
    if (!identical(units, as.character(s$usgs_unit))) {
      stop("MCS ", s$usgs_commodity, " mine production is in '", paste(units, collapse = "', '"),
           "', not '", s$usgs_unit, "'; update the fill spec before scaling it.")
    }
    years <- suppressWarnings(as.integer(rows$Year))
    use_year <- if (!is.null(year) && as.integer(year) %in% years) as.integer(year) else max(years, na.rm = TRUE)
    rows <- rows[years %in% use_year, , drop = FALSE]
    label <- stringr::str_squish(rows$Country)
    rows <- rows[!is_aggregate_or_residual(label) & !grepl("^world total", label, ignore.case = TRUE), , drop = FALSE]
    scope <- if ("countries" %in% names(s)) stringr::str_squish(unlist(strsplit(as.character(s$countries), ";"))) else character()
    scope <- scope[!is.na(scope) & nzchar(scope)]
    if (length(scope) > 0) {
      rows <- rows[standardize_country_names(stringr::str_squish(rows$Country)) %in% standardize_country_names(scope), , drop = FALSE]
    }
    parsed <- usgs_mcs_parse_value(rows$Value, rows$Notes)
    if (anyNA(parsed$status)) {
      stop("MCS ", s$usgs_commodity, " mine production: unrecognised value code(s) ",
           paste0("'", unique(rows$Value[is.na(parsed$status)]), "'", collapse = ", "), ".")
    }
    notes <- if ("Notes" %in% names(rows)) stringr::str_squish(as.character(rows$Notes)) else rep(NA_character_, nrow(rows))
    status <- ifelse(parsed$status == "reported" & grepl("^Estimated", notes, ignore.case = TRUE), "estimated", parsed$status)
    tibble::tibble(
      mineral = as.character(s$mineral),
      Country = standardize_country_names(stringr::str_squish(rows$Country)),
      value = parsed$value * as.numeric(s$scale),
      status = status,
      usgs_year = use_year,
      edition = edition,
      unit = as.character(s$ei_unit)
    )
  })
  dplyr::bind_rows(out)
}

# ---- Build a single mineral production table ----
# Convert a raw EI sheet into raw + index values for one mineral.
critical_minerals_production_build_table <- function(sheet_data,
                                                     nm_col,
                                                     tech_name,
                                                     unit_desc,
                                                     sheet_id,
                                                     country_reference,
                                                     year = NULL,
                                                     val_col = NULL,
                                                     mine_fill = NULL,
                                                     gamma = 0.5) {
  country_names <- country_reference$Country

  val_col <- val_col %||% critical_minerals_production_resolve_val_col(
    sheet_data,
    year = year,
    sheet_id = sheet_id
  )
  # A sheet that lags the rest of the workbook resolves to its own latest year. The theme
  # keeps one `Year` so the demand-weighted rollup does not fragment, and the raw row's
  # explanation records the year the value actually came from.
  value_year <- as.integer(stringr::str_extract(val_col, "^(19|20)\\d{2}"))
  year <- year %||% value_year

  raw <- sheet_data %>%
    dplyr::rename(
      Country = dplyr::all_of(nm_col),
      raw_value = dplyr::all_of(val_col)
    ) %>%
    # Sub-rows and footnotes go before the names are standardized, which would otherwise
    # read a component row or a sentence naming a country as that country (see
    # reserves_build_reserve_table()). Blank values on a listed country stay: they are zeros.
    dplyr::filter(
      !grepl("Orinoco|of which", Country, ignore.case = TRUE),
      !(is.na(suppressWarnings(as.numeric(raw_value))) & nchar(Country) > 40)
    ) %>%
    dplyr::mutate(
      Country = standardize_country_names(Country),
      Country = dplyr::case_when(
        Country %in% c("Rest of World", "Rest of world", "Rest of World^") ~ "Rest of World",
        Country == "US" ~ "United States",
        Country == "DR Congo" ~ "Democratic Republic of Congo",
        Country == "Russia Federation" ~ "Russia",
        TRUE ~ Country
      )
    ) %>%
    dplyr::filter(
      Country %in% country_names,
      !is.na(Country),
      !grepl("Total World|Other|OECD|OPEC|Orinoco", Country)
    ) %>%
    dplyr::mutate(raw_value = as.numeric(raw_value) %>% tidyr::replace_na(0), filled_from = NA_character_)

  # USGS mine output for an economy EI omits or prints as 0 (critical_minerals_production_usgs_mine_fill(),
  # rows of this mineral). A withheld USGS figure stays NA; a USGS zero changes nothing.
  if (!is.null(mine_fill) && nrow(mine_fill) > 0) {
    fill <- mine_fill[mine_fill$mineral == tech_name & mine_fill$Country %in% country_names &
                        mine_fill$status != "zero", , drop = FALSE]
    ei_zero <- raw$Country[raw$raw_value == 0]
    fill <- fill[!fill$Country %in% raw$Country | fill$Country %in% ei_zero, , drop = FALSE]
    if (nrow(fill) > 0) {
      raw <- raw[!raw$Country %in% fill$Country, , drop = FALSE]
      raw <- dplyr::bind_rows(raw, tibble::tibble(
        Country = fill$Country,
        raw_value = fill$value,
        filled_from = paste0("USGS MCS ", if ("edition" %in% names(fill)) fill$edition else fill$usgs_year + 1L,
                             " mine production in ", fill$usgs_year,
                             " (", fill$status, "), as EI lists none")
      ))
    }
  }

  dummy_zero <- tibble::tibble(Country = "_ZERO_", raw_value = 0)

  dplyr::bind_rows(
    lapply(list(raw, dummy_zero), standardize_bind_rows_inputs)
  ) %>%
    dplyr::mutate(index_value = median_scurve(raw_value, gamma = gamma)) %>%
    dplyr::filter(Country != "_ZERO_") %>%
    tidyr::complete(
      Country = country_names,
      fill = list(raw_value = 0, index_value = 0),
      # Only economies absent from the sheet become 0; a withheld USGS fill stays NA.
      explicit = FALSE
    ) %>%
    tidyr::pivot_longer(
      c(raw_value, index_value),
      names_to = "data_type",
      values_to = "value"
    ) %>%
    dplyr::mutate(
      tech = tech_name,
      # The P-R sheets report mine production only.
      supply_chain = "Extraction",
      category = "Production",
      variable = stringr::str_glue("{tech_name} Production"),
      data_type = dplyr::if_else(data_type == "raw_value", "raw", "index"),
      Year = year,
      source = ei_stat_review_source(year),
      explanation = dplyr::case_when(
        data_type == "raw" & !is.na(filled_from) ~ stringr::str_glue(
          "{tech_name} production ({unit_desc}): {filled_from}"
        ),
        data_type == "raw" ~ stringr::str_glue(
          "{tech_name} production in {value_year} ({unit_desc}) from sheet '{sheet_id}'"
        ),
        data_type == "index" ~ "Percent-rank of production across reporting countries (plus a zero anchor)"
      )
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
    )
}

# ---- Demand-weighted rollup ----
# The most frequent non-missing value of `x` (first in order of appearance on a tie); NA when
# every value is missing.
critical_minerals_production_modal <- function(x) {
  x <- as.character(x[!is.na(x)])
  if (length(x) == 0) {
    return(NA_character_)
  }
  counts <- table(factor(x, levels = unique(x)))
  names(counts)[which.max(counts)]
}

# Combine mineral-level indices into technology-level production scores.
critical_minerals_production_build_weighted <- function(critical_min_production,
                                                        mineral_demand_clean,
                                                        country_reference,
                                                        gamma = 0.5) {
  # Both sides on the canonical mineral names: the old recode looked for "rare" on the IEA
  # side, which says "Neodymium", so rare-earth production never reached Wind or EV.
  weighted_inputs <- critical_min_production %>%
    dplyr::rename(Mineral = tech) %>%
    dplyr::mutate(join_mineral = harmonize_mineral_names(Mineral)) %>%
    dplyr::inner_join(
      mineral_demand_clean %>%
        dplyr::ungroup() %>%
        dplyr::transmute(join_mineral = harmonize_mineral_names(Mineral), tech, share_24),
      by = "join_mineral",
      relationship = "many-to-many"
    ) %>%
    dplyr::select(-join_mineral) %>%
    dplyr::filter(!is.na(tech)) %>%
    dplyr::group_by(Country, tech, data_type) %>%
    dplyr::mutate(share_24 = share_24 / sum(share_24)) %>%
    dplyr::ungroup()

  critical_min_prod <- weighted_inputs %>%
    dplyr::filter(data_type == "index") %>%
    dplyr::group_by(Country, tech, supply_chain, category, data_type, source, explanation, Year) %>%
    dplyr::summarize(value = stats::weighted.mean(value, w = share_24, na.rm = TRUE), .groups = "drop") %>%
    dplyr::mutate(variable = stringr::str_glue("{tech} Production")) %>%
    dplyr::filter(value > 0) %>%
    dplyr::group_by(tech) %>%
    # Re-ranked among producers with the same zero anchor as the per-mineral step, so the
    # smallest producer stays above the 0 that non-producers are completed with below.
    dplyr::mutate(value = median_scurve(c(0, value), gamma = gamma)[-1]) %>%
    {
      dplyr::bind_rows(
        standardize_bind_rows_inputs(.),
        standardize_bind_rows_inputs(
          weighted_inputs %>%
            dplyr::select(-tech) %>%
            dplyr::rename(tech = Mineral) %>%
            dplyr::distinct(
              Country,
              tech,
              supply_chain,
              category,
              data_type,
              variable,
              value,
              Year,
              source,
              explanation
            )
        )
      )
    } %>%
    # Completed per series, not per explanation: a USGS-filled row (critical_minerals_production_
    # build_table()) carries its own explanation, and grouping by it gave every economy a second
    # raw row of 0 for the filled mineral (and the filled economy a 0 beside its USGS value).
    # Economies the completion adds take the series' prevailing explanation; a filled row keeps
    # its USGS one. explicit = FALSE keeps a withheld USGS figure NA, as in build_table().
    dplyr::group_by(tech, supply_chain, category, data_type, source, variable, Year) %>%
    tidyr::complete(
      Country = country_reference$Country,
      fill = list(value = 0),
      explicit = FALSE
    ) %>%
    dplyr::mutate(explanation = dplyr::coalesce(
      explanation,
      critical_minerals_production_modal(explanation)
    ))

  critical_min_prod
}

# === Public theme entrypoint ===
# `year` defaults to the newest production year the workbook publishes, so a new EI release
# flows through without a code edit. A sheet that lags behind falls back to its own latest
# year and says so.
critical_minerals_production <- function(production_inputs,
                                         mineral_demand_clean,
                                         country_reference,
                                         year = critical_minerals_production_latest_year(production_inputs),
                                         mine_fill = NULL,
                                         gamma = 0.5) {
  production_tables <- lapply(production_inputs, function(spec) {
    critical_minerals_production_build_table(
      sheet_data = spec$data,
      nm_col = spec$nm_col,
      tech_name = spec$tech_name,
      unit_desc = spec$unit_desc,
      sheet_id = spec$sheet,
      country_reference = country_reference,
      year = year,
      mine_fill = mine_fill,
      gamma = gamma
    )
  })

  critical_min_production <- dplyr::bind_rows(
    lapply(production_tables, standardize_bind_rows_inputs)
  )

  critical_minerals_production_build_weighted(
    critical_min_production = critical_min_production,
    mineral_demand_clean = mineral_demand_clean,
    country_reference = country_reference,
    gamma = gamma
  ) %>%
    energy_security_add_overall_index()
}
