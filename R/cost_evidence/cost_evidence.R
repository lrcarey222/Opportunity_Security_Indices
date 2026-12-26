# Cost evidence: published production costs by economy, read as a gap to China within each source.
# Pure functions (no IO). Data: data/reference/cost_evidence/cost_evidence.csv; rules: config/cost_evidence.yml;
# caller: scripts/cost_evidence/02_export_cost_evidence.R. Nothing here feeds a score or a published choice.

CE_COLUMNS <- c("row_id", "product", "source", "economy", "group", "role", "case", "value", "unit", "gap_stated",
                "compare_to", "compare_basis", "year", "locator", "extraction", "note")
# china: the source's own cost in China; china_reference: another Chinese value a row is compared with (a price, or the
# same plant placed in China); estimate: counts towards the reading; home: the same economy with tax credits or
# improvements; context: shown, never counted (its note says why).
CE_ROLES <- c("china", "china_reference", "estimate", "home", "context")
CE_CASES <- c("baseline", "tax_credit", "improved")
# fitted_to_price: the source tuned its cost for China until it matched a reported selling price.
CE_BASES <- c("cost_vs_cost", "cost_vs_price", "fitted_to_price", "location_only")
CE_EXTRACTIONS <- c("text", "chart_label", "chart_measured", "workbook", "data_file", "recalculated", "derived")

ce_blank <- function(x) is.na(x) | !nzchar(trimws(as.character(x)))

#' Problems in the evidence table, as a character vector (empty when it is sound).
#' @param rows data.frame of cost_evidence.csv
#' @param cfg list read from config/cost_evidence.yml
ce_problems <- function(rows, cfg) {
  out <- character()
  say <- function(bad, text) {
    bad <- bad %in% TRUE   # a blank cell must name its row, not stop the check
    if (any(bad)) out <<- c(out, sprintf("%s: %s", text, paste(rows$row_id[bad], collapse = ", ")))
  }
  missing_cols <- setdiff(CE_COLUMNS, names(rows))
  if (length(missing_cols)) return(paste("missing columns:", paste(missing_cols, collapse = ", ")))
  ids <- function(x) vapply(x, `[[`, character(1), "id")
  say(duplicated(rows$row_id), "duplicate row_id")
  say(!rows$product %in% ids(cfg$products), "unknown product")
  say(!rows$source %in% ids(cfg$sources), "unknown source")
  say(!rows$group %in% c("CHN", ids(cfg$groups)), "unknown group")
  say(!rows$role %in% CE_ROLES, "unknown role")
  say(!rows$case %in% CE_CASES, "unknown case")
  say(!rows$extraction %in% CE_EXTRACTIONS, "unknown extraction")
  say(ce_blank(rows$locator), "no locator")
  is_china <- rows$role %in% c("china", "china_reference")
  say(is_china != (rows$group == "CHN"), "role and group disagree about China")
  say(is_china & is.na(rows$value), "China row without a value")
  say(!is.na(rows$value) & (rows$value <= 0 | ce_blank(rows$unit)), "value not positive, or without a unit")
  say(!is_china & is.na(rows$value) == is.na(rows$gap_stated), "needs either a value or a stated gap, not both or neither")
  say(!is_china & !rows$compare_basis %in% CE_BASES, "unknown compare_basis")
  say(rows$role == "estimate" & (rows$compare_basis != "cost_vs_cost" | rows$case != "baseline"),
      "an estimate must compare cost with cost, before credits or improvements")
  has_value <- !is_china & !is.na(rows$value)
  ref <- match(rows$compare_to, rows$row_id)
  say(has_value & is.na(ref), "compare_to does not exist")
  ok <- has_value & !is.na(ref)
  say(ok & !(is_china[ref] %in% TRUE), "compare_to is not a China row")
  say(ok & !(rows$product == rows$product[ref] & rows$source == rows$source[ref] & rows$unit == rows$unit[ref]),
      "compare_to must share the product, source and unit")
  say(ok & rows$role == "estimate" & rows$role[ref] != "china", "an estimate must be compared with the source's own cost in China")
  say(rows$role == "context" & rows$compare_basis == "cost_vs_cost" & ce_blank(rows$note), "a row shown but not counted needs a note saying why")
  publisher <- setNames(vapply(cfg$sources, `[[`, character(1), "publisher"), ids(cfg$sources))
  key <- paste(rows$product, rows$group, publisher[rows$source])   # the page's group: sources name regions differently
  say(rows$role == "estimate" & key %in% key[rows$role == "estimate"][duplicated(key[rows$role == "estimate"])],
      "one publisher may count once per product and economy: keep the newer edition as the estimate")
  out
}

#' Adds gap_pct: how much more the row costs than China, in percent, always within one source.
ce_add_gaps <- function(rows) {
  ref <- rows$value[match(rows$compare_to, rows$row_id)]
  # rounded only to clear floating-point noise: 115 against 100 must read as 15, not 14.999999999999991
  rows$gap_pct <- round(ifelse(!is.na(rows$gap_stated), rows$gap_stated, 100 * (rows$value / ref - 1)), 9)
  rows$gap_pct[rows$role %in% c("china", "china_reference")] <- NA_real_
  rows
}

ce_band <- function(gap, bands) {
  ifelse(gap < bands$small_max, "small", ifelse(gap > bands$large_min, "large", "material"))
}

#' One reading of a set of like-for-like gaps.
#' Sources in one band give that band. Sources in different bands give a span of bands, unless they are further apart
#' than bands$dispute_spread, when they disagree. One publisher alone is flagged, and cannot disagree with itself.
#' @param gaps numeric, percent above China; @param publishers character, one per gap; @param bands cfg$bands
#' @return list(status, low, high, n_publishers, n_estimates)
ce_reading <- function(gaps, publishers, bands) {
  if (!length(gaps)) return(list(status = "not_measured", low = NA_real_, high = NA_real_, n_publishers = 0L, n_estimates = 0L))
  low <- min(gaps); high <- max(gaps)
  b <- unique(ce_band(c(low, high), bands))
  status <- if (length(b) == 1L) b else if (high - low > bands$dispute_spread && length(unique(publishers)) > 1L) "disputed" else paste(b, collapse = "_to_")
  list(status = status, low = low, high = high, n_publishers = length(unique(publishers)), n_estimates = length(gaps))
}

#' China's share of world capacity or production for a product, from the IEA ETP 2026 extract already in the repository.
#' @param spec product$capacity (etp ids, and covers: what the share is a share of); @param etp data.frame of iea_etp_2026_extract.csv
ce_capacity <- function(spec, etp) {
  if (is.null(spec$share)) return(NULL)
  if (is.null(spec$covers)) stop("capacity needs `covers`: ", spec$share)
  s <- etp[etp$etp_id == spec$share, , drop = FALSE]
  if (nrow(s) != 1L || !identical(s$geography, "China")) stop("capacity share is not one China row: ", spec$share)
  out <- list(kind = if (grepl("^capacity", s$topic)) "capacity" else "production", covers = spec$covers, china_share = s$value,
              year = as.integer(substr(s$year, 1, 4)), locator = sprintf("p. %s (%s)", s$page, s$etp_id), world = NULL)
  if (!is.null(spec$world)) {
    w <- etp[etp$etp_id == spec$world, , drop = FALSE]
    if (nrow(w) != 1L || !identical(w$geography, "World")) stop("world capacity is not one World row: ", spec$world)
    out$world <- list(value = w$value, unit = w$unit, year = as.integer(substr(w$year, 1, 4)),
                      outside_china = w$value * (100 - s$value) / 100, locator = sprintf("p. %s (%s)", w$page, w$etp_id))
  }
  out
}

#' The page's bundle, ready for jsonlite::write_json(auto_unbox = TRUE). Arrays are wrapped in I() so that a list of one
#' stays a list.
ce_bundle <- function(rows, cfg, etp) {
  problems <- ce_problems(rows, cfg)
  if (length(problems)) stop("cost evidence: ", paste(problems, collapse = "; "))
  rows <- ce_add_gaps(rows)
  publisher <- setNames(vapply(cfg$sources, `[[`, character(1), "publisher"), vapply(cfg$sources, `[[`, character(1), "id"))
  r4 <- function(x) if (is.na(x)) NA_real_ else round(x, 4)   # the page rounds once, to whole percent
  opt <- function(x) if (ce_blank(x)) NULL else x
  one_row <- function(r) {
    out <- list(id = r$row_id, source = r$source, economy = r$economy, group = r$group, role = r$role, case = r$case)
    if (!is.na(r$value)) { out$value <- r$value; out$unit <- r$unit }
    if (!is.na(r$gap_pct)) { out$gap <- r4(r$gap_pct); out$basis <- r$compare_basis }
    out$year <- as.integer(r$year); out$locator <- r$locator; out$extraction <- r$extraction
    out$note <- opt(r$note)
    out
  }
  products <- lapply(cfg$products, function(p) {
    pr <- rows[rows$product == p$id, , drop = FALSE]
    readings <- lapply(cfg$groups, function(g) {
      e <- pr[pr$group == g$id & pr$role == "estimate", , drop = FALSE]
      x <- ce_reading(e$gap_pct, unname(publisher[e$source]), cfg$bands)
      x$low <- r4(x$low); x$high <- r4(x$high)
      x
    })
    names(readings) <- vapply(cfg$groups, `[[`, character(1), "id")
    out <- list(id = p$id, label = p$label, tech = p$tech, stage = p$stage, node = p$node, hs6 = I(unlist(p$hs6)))
    out$note <- p$note
    out$capacity <- ce_capacity(p$capacity, etp)
    out$readings <- readings
    out$rows <- I(lapply(seq_len(nrow(pr)), function(i) one_row(pr[i, , drop = FALSE])))
    out
  })
  list(schema = "osi-cost-evidence", version = 1L, as_of = cfg$as_of, bands = cfg$bands, groups = I(cfg$groups),
       sources = I(cfg$sources), products = I(products), not_found = I(cfg$not_found), left_out = I(cfg$left_out))
}
