# Ownership-adjusted supply (docs/strategic_position.md, "Ownership"). Where a plant sits and who controls
# it are different questions. The supply structure (supply_structure.R) reads world supply by LOCATION:
# a Chinese-owned refinery in Indonesia or a Chinese-owned cell plant in Hungary counts as Indonesian or
# Hungarian supply. For the questions of coercion and trusted alternatives the CONTROLLER matters: an
# owner can be directed by its home government whatever the plant's host. This file re-attributes each
# host's share of world supply to the economies whose companies own it, using a curated register of
# majority-owned capacity (data/reference/ownership/capacity_owner_shares.csv).
#
# Rule (the CTPI UK battery assessment's ownership test, adopted 2026-12-01): an asset counts as owned by
# the headquarters economy of its majority owner; minority stakes do not move it. The register lists, per
# host x technology x stage [x mineral], the share of the host's supply held by companies headquartered
# in each owner economy. Only owners that are coercive to some reporter matter, so the register is
# curated for the potentially coercive powers (China incl. Hong Kong, Russia); a host it does not list is
# taken as controlled where it sits.
#
# Use in the engine (scripts/26, config strategic_posture$ownership):
#   - the CONTROL listing (sp_owner_control_shares()) feeds a second sp_supply_structure() run, and
#     sp_supply_merge_control() takes from it the columns that ask who controls supply
#     (coercive_top_iso3/share, coercive_world_share, trusted_world_share, world_top_*), keeping the
#     location run's home_share (capability, Test 3, the Catch Up anchors stay about where plants are);
#   - partner capability is discounted by the share a candidate's capacity is owned by a coercive power
#     (sp_owner_discount_capability()), so a host of Chinese-owned plants is not recommended as a trusted
#     alternative for what those plants make.
#
# Pure: no IO.

SP_OWNER_COLUMNS <- c("host_iso3", "tech", "supply_chain", "mineral", "owner_iso3", "owned_share",
                      "basis", "as_of_year", "source_title", "source_url", "evidence_confidence", "notes")

# Check and normalise the register. Returns host_iso3, tech, supply_chain, mineral (NA when the row is
# the whole cell), owner_iso3, owned_share and the provenance columns. min_confidence: rows below it are
# dropped (low < moderate < high).
sp_owner_read_check <- function(owner, min_confidence = "low") {
  miss <- setdiff(SP_OWNER_COLUMNS, names(owner))
  if (length(miss)) stop("capacity_owner_shares: missing column(s) ", paste(miss, collapse = ", "), call. = FALSE)
  o <- as.data.frame(lapply(owner[, SP_OWNER_COLUMNS], function(v) if (is.character(v)) trimws(v) else v), stringsAsFactors = FALSE)
  o$host_iso3 <- toupper(as.character(o$host_iso3))
  o$owner_iso3 <- toupper(as.character(o$owner_iso3))
  o$mineral <- ifelse(is.na(o$mineral) | !nzchar(as.character(o$mineral)), NA_character_, as.character(o$mineral))
  o$owned_share <- suppressWarnings(as.numeric(o$owned_share))
  bad <- character()
  if (any(is.na(o$owned_share) | o$owned_share < 0 | o$owned_share > 1)) bad <- c(bad, "owned_share must be a number in [0, 1]")
  if (!all(is_supply_chain_stage(o$supply_chain))) bad <- c(bad, "supply_chain has values that are not six-stage names")
  if (any(o$supply_chain == "Deployment")) bad <- c(bad, "Deployment has no supply to own")
  if (any(!grepl("^[A-Z]{3}$", o$host_iso3) | !grepl("^[A-Z]{3}$", o$owner_iso3))) bad <- c(bad, "host_iso3 and owner_iso3 must be ISO3 codes")
  if (any(o$host_iso3 == o$owner_iso3)) bad <- c(bad, "an owner row must name a foreign owner (host_iso3 == owner_iso3)")
  conf <- c("low", "moderate", "high")
  if (!all(o$evidence_confidence %in% conf)) bad <- c(bad, "evidence_confidence must be low, moderate or high")
  if (any(!nzchar(dplyr::coalesce(as.character(o$source_url), "")))) bad <- c(bad, "every row needs a source_url")
  key <- paste(o$host_iso3, o$tech, o$supply_chain, dplyr::coalesce(o$mineral, "*"), o$owner_iso3)
  if (anyDuplicated(key)) bad <- c(bad, paste("duplicate rows:", paste(unique(key[duplicated(key)]), collapse = ", ")))
  tot <- stats::aggregate(owned_share ~ host_iso3 + tech + supply_chain + m, data = transform(o, m = dplyr::coalesce(mineral, "*")), FUN = sum)
  if (any(tot$owned_share > 1 + 1e-9)) bad <- c(bad, "a host's owned shares add up to more than 1")
  if (length(bad)) stop("capacity_owner_shares:\n  ", paste(bad, collapse = "\n  "), call. = FALSE)
  o[match(o$evidence_confidence, conf) >= match(min_confidence, conf), , drop = FALSE]
}

# The owner rows matching each (iso3 = host, tech, supply_chain, mineral) of a share table: a row with a
# mineral matches that mineral only; a row without one matches the whole cell (every mineral, and the
# cell's non-mineral measures). A mineral-specific row wins over a whole-cell row for the same owner.
sp_owner_match <- function(keys, owner) {
  if (!nrow(owner) || !nrow(keys)) return(data.frame(.row = integer(), owner_iso3 = character(), owned_share = numeric()))
  keys$.row <- seq_len(nrow(keys))
  spec <- owner[!is.na(owner$mineral), , drop = FALSE]
  gen <- owner[is.na(owner$mineral), , drop = FALSE]
  a <- dplyr::inner_join(keys, spec[, c("host_iso3", "tech", "supply_chain", "mineral", "owner_iso3", "owned_share")],
                         by = c(iso3 = "host_iso3", "tech", "supply_chain", "mineral"))
  b <- dplyr::inner_join(keys, gen[, c("host_iso3", "tech", "supply_chain", "owner_iso3", "owned_share")],
                         by = c(iso3 = "host_iso3", "tech", "supply_chain"), relationship = "many-to-many")
  b <- b[!paste(b$.row, b$owner_iso3) %in% paste(a$.row, a$owner_iso3), , drop = FALSE]
  rbind(a[, c(".row", "owner_iso3", "owned_share")], b[, c(".row", "owner_iso3", "owned_share")])
}

# The control listing: major_supplier_shares (iso3, tech, supply_chain, measure, mineral, world_share,
# ...) with each host's share split between the host (what it still controls) and its foreign owners.
# Same columns, world_share = the share CONTROLLED; owners that the listing did not name are added as
# rows. A scope whose owners take share from its hosts keeps its world total. Rows of a host the
# register does not list are unchanged.
sp_owner_control_shares <- function(major_supplier_shares, owner) {
  m <- as.data.frame(major_supplier_shares, stringsAsFactors = FALSE)
  if (is.null(owner) || !nrow(owner)) return(m)
  m$iso3 <- toupper(as.character(m$iso3))
  hit <- sp_owner_match(m[, c("iso3", "tech", "supply_chain", "mineral")], owner)
  if (!nrow(hit)) return(m)
  hit$moved <- m$world_share[hit$.row] * hit$owned_share
  out_share <- tapply(hit$owned_share, hit$.row, sum)
  idx <- as.integer(names(out_share))
  m$world_share[idx] <- m$world_share[idx] * (1 - pmin(out_share, 1))
  # credit each owner within the same scope (tech, stage, measure, mineral)
  add <- m[hit$.row, , drop = FALSE]
  add$iso3 <- hit$owner_iso3
  add$world_share <- hit$moved
  if ("country" %in% names(add)) add$country <- NA_character_
  scope <- c("tech", "supply_chain", "measure", "mineral")
  all_rows <- rbind(m, add)
  key_cols <- c("iso3", scope)
  agg <- all_rows %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(key_cols))) %>%
    dplyr::summarise(.share = sum(.data$world_share), .groups = "drop")
  keep <- all_rows[!duplicated(all_rows[, key_cols]), , drop = FALSE]
  keep$world_share <- agg$.share[match(do.call(paste, keep[, key_cols]), do.call(paste, agg[, key_cols]))]
  rownames(keep) <- NULL
  keep
}

# Merge the control run into the location run of sp_supply_structure(): the coercion and trusted-supply
# columns come from control; home_share and its bounds stay as located. Adds owner_adjusted (TRUE where a
# control column moved) and home_controlled_share (the share of world supply the country itself
# controls, which can differ from home_share in both directions).
SP_OWNER_CONTROL_COLS <- c("coercive_top_iso3", "coercive_top_share", "coercive_world_share", "trusted_world_share",
                           "world_top_iso3", "world_top_share", "world_hhi")
sp_supply_merge_control <- function(location, control, tol = 1e-9) {
  merge_tbl <- function(loc, ctl, keys) {
    if (is.null(loc) || is.null(ctl)) return(loc)
    k_loc <- do.call(paste, c(loc[keys], sep = "|"))
    k_ctl <- do.call(paste, c(ctl[keys], sep = "|"))
    j <- match(k_loc, k_ctl)
    moved <- rep(FALSE, nrow(loc))
    for (cl in intersect(SP_OWNER_CONTROL_COLS, intersect(names(loc), names(ctl)))) {
      new <- ctl[[cl]][j]
      old <- loc[[cl]]
      changed <- if (is.numeric(old)) !is.na(new) & (is.na(old) | abs(new - old) > tol) else !is.na(new) & (is.na(old) | new != old)
      moved <- moved | changed
      loc[[paste0(cl, "_located")]] <- old
      loc[[cl]] <- ifelse(is.na(j), old, new)
    }
    loc$home_controlled_share <- if ("home_share_lo" %in% names(ctl)) ctl$home_share_lo[j] else NA_real_
    loc$owner_adjusted <- moved
    loc
  }
  location$cells <- merge_tbl(location$cells, control$cells, c("iso3", "tech", "supply_chain"))
  location$measures <- merge_tbl(location$measures, control$measures, c("iso3", "tech", "supply_chain", "measure"))
  location$minerals <- merge_tbl(location$minerals, control$minerals, c("iso3", "tech", "supply_chain", "measure", "mineral"))
  location
}

# Partner capability net of coercive ownership. capability: tech, supply_chain, iso3 and a share column
# (capability_col). owners: the coercive powers whose ownership is netted out. A cell-level register row
# applies directly; mineral rows are averaged over the host's listed minerals of the cell (the capability
# measure has no mineral). Adds owner_coercive_share and scales capability_col by (1 - it).
sp_owner_discount_capability <- function(capability, owner, owners = c("CHN", "HKG", "MAC", "RUS"), capability_col = "capability") {
  if (is.null(owner) || !nrow(owner) || !nrow(capability)) {
    capability$owner_coercive_share <- 0
    return(capability)
  }
  o <- owner[owner$owner_iso3 %in% owners, , drop = FALSE]
  by_min <- o %>%
    dplyr::group_by(.data$host_iso3, .data$tech, .data$supply_chain, m = dplyr::coalesce(.data$mineral, "*")) %>%
    dplyr::summarise(s = sum(.data$owned_share), .groups = "drop")
  cell <- by_min %>%
    dplyr::group_by(.data$host_iso3, .data$tech, .data$supply_chain) %>%
    dplyr::summarise(owner_coercive_share = if (any(.data$m == "*")) max(.data$s[.data$m == "*"]) else mean(.data$s), .groups = "drop")
  out <- dplyr::left_join(capability, cell, by = c(iso3 = "host_iso3", "tech", "supply_chain"))
  out$owner_coercive_share <- pmin(dplyr::coalesce(out$owner_coercive_share, 0), 1)
  out[[capability_col]] <- out[[capability_col]] * (1 - out$owner_coercive_share)
  out
}

# Owner rows derived from CM-FDI (Net Zero Industrial Policy Lab, CC BY 4.0), for hosts whose industry at a
# node is built almost wholly by foreign investors (config ownership$cm_fdi$hosts): there the parent-HQ split
# of foreign-invested capex stands in for the split of the host's capacity. Elsewhere (Korea, Japan, China,
# the US, Germany, France...) domestic makers hold capacity CM-FDI does not record, so no row is derived.
# fdi: one row per project with host_iso3, owner_iso3, technology, activity, status, capex_usd_m.
# tech_map: named list CM-FDI Technology -> OSI tech. Counts manufacturing projects in `statuses` with a
# disclosed capex; a host needs at least min_host_capex_usd_m of them. Returns register rows (SP_OWNER_COLUMNS)
# for each owner in `owners`, owned_share = its share of the host's counted capex.
sp_owner_from_cm_fdi <- function(fdi, hosts, tech_map, stage = "Assembly", statuses = c("Completed", "Operational"),
                                 owners = c("CHN", "HKG", "MAC", "RUS"), min_host_capex_usd_m = 500,
                                 evidence_confidence = "moderate", as_of_year = NA_character_,
                                 source_title = "CM-FDI (Net Zero Industrial Policy Lab, Johns Hopkins University)",
                                 source_url = "https://cmfdi.netzeropolicylab.com/") {
  empty <- as.data.frame(stats::setNames(replicate(length(SP_OWNER_COLUMNS), character(), simplify = FALSE), SP_OWNER_COLUMNS))
  if (is.null(fdi) || !nrow(fdi) || !length(hosts) || !length(tech_map)) return(empty)
  f <- data.frame(host_iso3 = toupper(fdi$host_iso3), owner_iso3 = toupper(fdi$owner_iso3),
                  tech = unname(unlist(tech_map)[as.character(fdi$technology)]),
                  manufacturing = grepl("Manufacturing", as.character(fdi$activity), fixed = TRUE),
                  status = as.character(fdi$status), capex = suppressWarnings(as.numeric(fdi$capex_usd_m)), stringsAsFactors = FALSE)
  f <- f[f$host_iso3 %in% toupper(hosts) & !is.na(f$tech) & f$manufacturing & f$status %in% statuses & !is.na(f$capex) & f$capex > 0 &
           !is.na(f$owner_iso3) & f$owner_iso3 != f$host_iso3, , drop = FALSE]
  if (!nrow(f)) return(empty)
  tot <- stats::aggregate(capex ~ host_iso3 + tech, data = f, FUN = sum)
  tot <- tot[tot$capex >= min_host_capex_usd_m, , drop = FALSE]
  by <- stats::aggregate(capex ~ host_iso3 + tech + owner_iso3, data = f[f$owner_iso3 %in% owners, , drop = FALSE], FUN = sum)
  if (!nrow(by) || !nrow(tot)) return(empty)
  names(by)[names(by) == "capex"] <- "owned"
  out <- merge(by, tot, by = c("host_iso3", "tech"))
  if (!nrow(out)) return(empty)
  data.frame(
    host_iso3 = out$host_iso3, tech = out$tech, supply_chain = stage, mineral = NA_character_, owner_iso3 = out$owner_iso3,
    owned_share = round(out$owned / out$capex, 4), basis = "capex", as_of_year = as.character(as_of_year),
    source_title = source_title, source_url = source_url, evidence_confidence = evidence_confidence,
    notes = sprintf("Derived: %s-HQ parents hold USD %.0fm of USD %.0fm foreign-invested %s manufacturing capex (%s projects) in %s.",
                    out$owner_iso3, out$owned, out$capex, out$tech, paste(statuses, collapse = "/"), out$host_iso3),
    stringsAsFactors = FALSE
  )
}

# Curated rows win: a derived row is dropped wherever the curated register already covers the same host x
# technology x stage x mineral (for any owner).
sp_owner_combine <- function(curated, derived) {
  if (is.null(derived) || !nrow(derived)) return(curated)
  key <- function(d) paste(toupper(d$host_iso3), d$tech, d$supply_chain, ifelse(is.na(d$mineral) | !nzchar(as.character(d$mineral)), "*", d$mineral))
  derived <- derived[!key(derived) %in% key(curated), , drop = FALSE]
  rbind(curated[, SP_OWNER_COLUMNS], derived[, SP_OWNER_COLUMNS])
}
