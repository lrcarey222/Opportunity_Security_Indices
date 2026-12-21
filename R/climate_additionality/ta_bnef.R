# Transition additionality lens, BloombergNEF layer (prototype). Pure functions, no IO; scripts/63 reads and writes.
#
# SUBSCRIPTION DATA. BNEF New Energy Outlook values are used in the calculation only. They are written to the
# gitignored private output folder and never to a committed file, an export, a chart for publication or a test
# fixture (tests use synthetic numbers). Same rule as the deployment case tag (config/deployment_need.yml).
#
# Two readings:
#   levers     World. NEO splits CO2 abatement against a "No transition" pathway by lever (clean power,
#              electrification, hydrogen, CCS, ...) in both the Economic Transition Scenario (ETS, baseline) and
#              the Net Zero Scenario (NZS, potential). NZS - ETS by lever is additive: the levers sum to the total
#              extra abatement, unlike the IEA rows. Investment by technology in both scenarios gives the capital.
#   countries  The NEO Data Viewer database (one row per scenario x region x sector x fuel x statistic) gives the
#              additionality share by AIB sector for the economies NEO models nationally.

# ---- chart-workbook blocks ----------------------------------------------------------------------------------------

# One block of a NEO chart sheet (read with no column names, all text): the row whose label cell equals `title`,
# then the first row within `look` rows holding at least 20 four-digit years (the header), then labelled rows until
# a blank label or a "Note" row. Rows whose label is not text (the FALSE spacer rows) are skipped. Long format:
# label, year, value.
ta_bnef_block <- function(raw, title, look = 3) {
  m <- unname(as.matrix(raw))
  lab_col <- which(apply(m, 2, function(col) any(trimws(col) %in% title)))[1]
  if (is.na(lab_col)) stop("NEO chart sheet: no block titled '", title, "'")
  t_row <- which(trimws(m[, lab_col]) == title)[1]
  is_year <- function(x) grepl("^(19|20)[0-9]{2}(\\.0)?$", trimws(x))
  h_row <- NA
  for (r in seq(t_row + 1, min(nrow(m), t_row + look))) if (sum(is_year(m[r, ]), na.rm = TRUE) >= 20) { h_row <- r; break }
  if (is.na(h_row)) stop("NEO chart sheet: no year header under '", title, "'")
  ycols <- which(is_year(m[h_row, ]))
  years <- as.integer(as.numeric(m[h_row, ycols]))
  out <- list()
  for (r in seq(h_row + 1, nrow(m))) {
    lab <- trimws(m[r, lab_col])
    if (is.na(lab) || !nzchar(lab)) {
      if (all(is.na(m[r, ycols]))) break
      next
    }
    if (grepl("^Note", lab)) break
    if (toupper(lab) %in% c("TRUE", "FALSE")) next
    v <- suppressWarnings(as.numeric(m[r, ycols]))
    v[toupper(trimws(m[r, ycols])) %in% c("TRUE", "FALSE")] <- NA
    out[[length(out) + 1]] <- data.frame(label = lab, year = years, value = v, stringsAsFactors = FALSE)
  }
  if (!length(out)) stop("NEO chart sheet: block '", title, "' has no rows")
  do.call(rbind, out)
}

ta_bnef_get <- function(block, labels, years) {
  miss <- setdiff(labels, block$label)
  if (length(miss)) stop("NEO block: missing row(s) ", paste(miss, collapse = ", "))
  v <- vapply(years, function(y) sum(block$value[block$label %in% labels & block$year == y], na.rm = TRUE), numeric(1))
  v
}

# ---- levers (World) -----------------------------------------------------------------------------------------------

# One row per lever: additionality share (NZS - ETS) / NZS in share_year (abatement is measured against the
# no-transition pathway, so the base is zero), extra abatement in report years and cumulative, and where the lever
# has investment categories: transition efficiency = NPV(extra abatement) / NPV(ALL NZS investment in the lever),
# Mt CO2 per $bn, and the capital share = 1 - ETS investment / NZS investment (cumulative): the part of the capital
# the potential path needs that the baseline does not spend.
ta_bnef_levers <- function(abate_ets, abate_nzs, inv_ets, inv_nzs, bcfg, cfg) {
  years <- bcfg$first_year:cfg$last_year
  disc <- ta_discount(years, bcfg$first_year, cfg$discount_rate)
  rows <- lapply(bcfg$levers, function(l) {
    e <- ta_bnef_get(abate_ets, l$abatement, years)
    z <- ta_bnef_get(abate_nzs, l$abatement, years)
    gap <- z - e
    zs <- z[years == cfg$share_year]; es <- e[years == cfg$share_year]
    # abatement is measured against the no-transition pathway, so the base is zero
    sh <- if (identical(cfg$share_basis, "point")) { if (zs > 0) min(1, max(0, (zs - es) / zs)) else NA_real_ }
          else ta_additionality_share_path(0, e, z, "up")
    r <- list(lever = l$id, label = l$label, aib_techs = paste(unlist(l$aib_techs), collapse = ";"),
              share = sh,
              abatement_nzs_share_year_mt = zs, abatement_ets_share_year_mt = es,
              tp_cum_mt = sum(gap), abatement_pv_mt = sum(gap * disc),
              invest_nzs_bn = NA_real_, invest_ets_bn = NA_real_, capital_share = NA_real_, efficiency = NA_real_)
    for (y in cfg$report_years) r[[paste0("tp_", y, "_mt")]] <- gap[years == y]
    if (length(l$investment)) {
      iz <- ta_bnef_get(inv_nzs, l$investment, years) * bcfg$investment_to_bn
      ie <- ta_bnef_get(inv_ets, l$investment, years) * bcfg$investment_to_bn
      r$invest_nzs_bn <- sum(iz); r$invest_ets_bn <- sum(ie)
      r$capital_share <- if (sum(iz) > 0) 1 - sum(ie) / sum(iz) else NA_real_
      pv <- sum(iz * disc)
      r$efficiency <- if (pv > 0) r$abatement_pv_mt / pv else NA_real_
    }
    r
  })
  cols <- unique(unlist(lapply(rows, names)))
  tbl <- do.call(rbind, lapply(rows, function(r) { r[setdiff(cols, names(r))] <- NA; as.data.frame(r[cols], stringsAsFactors = FALSE) }))
  tbl$class <- ta_classify(rep("sector", nrow(tbl)), tbl$share, cfg)
  tbl$class_label <- unname(unlist(cfg$class_labels)[tbl$class])
  tbl
}

# Check: the levers configured should account for the NEO "Total" row (they are additive by construction).
ta_bnef_lever_coverage <- function(abate_ets, abate_nzs, bcfg, cfg) {
  y <- cfg$share_year
  used <- unique(unlist(lapply(bcfg$levers, function(l) l$abatement)))
  tot <- ta_bnef_get(abate_nzs, bcfg$total_row, y) - ta_bnef_get(abate_ets, bcfg$total_row, y)
  part <- ta_bnef_get(abate_nzs, used, y) - ta_bnef_get(abate_ets, used, y)
  data.frame(year = y, total_gap_mt = tot, levers_gap_mt = part, covered = if (tot != 0) part / tot else NA_real_)
}

# ---- countries (NEO Data Viewer database) -------------------------------------------------------------------------

# The DB sheet exported to CSV (scripts/utils/convert_xlsb_sheet.ps1): banner rows, then a header row holding
# Scenario, Region, Sector, Fuel, Statistic, Unit and the years. Returns the rows with those columns, years numeric.
ta_bnef_db_prepare <- function(raw) {
  m <- unname(as.matrix(raw))
  h <- which(apply(m, 1, function(r) all(c("Scenario", "Region", "Sector", "Fuel", "Statistic") %in% trimws(r))))[1]
  if (is.na(h)) stop("NEO database: no header row with Scenario, Region, Sector, Fuel, Statistic")
  hdr <- trimws(m[h, ])
  keep <- c("Scenario", "Region", "Sector", "Segment", "Fuel", "Statistic", "Unit")
  ycols <- which(grepl("^20[0-9]{2}$", hdr))
  body <- m[(h + 1):nrow(m), , drop = FALSE]
  out <- data.frame(lapply(keep, function(k) if (k %in% hdr) trimws(body[, match(k, hdr)]) else NA_character_), stringsAsFactors = FALSE)
  names(out) <- tolower(keep)
  for (j in ycols) out[[paste0("y", hdr[j])]] <- suppressWarnings(as.numeric(body[, j]))
  out[!is.na(out$scenario) & nzchar(out$scenario), , drop = FALSE]
}

# Annual series (first_year..last_year, or the base year when `years` says so) of one statistic summed over fuels,
# for a scenario and region. NA vector when no row matches.
ta_bnef_db_series <- function(db, scenario, region, sector, statistic, fuels = NULL, segment = NULL, years) {
  d <- db[db$scenario == scenario & db$region == region & db$sector == sector & db$statistic == statistic, , drop = FALSE]
  if (!is.null(fuels)) d <- d[d$fuel %in% unlist(fuels), , drop = FALSE]
  if (!is.null(segment)) d <- d[d$segment %in% unlist(segment), , drop = FALSE]
  cols <- paste0("y", years)
  if (!nrow(d) || !all(cols %in% names(d))) return(rep(NA_real_, length(years)))
  colSums(as.matrix(d[, cols, drop = FALSE]), na.rm = TRUE)
}

# By AIB sector and economy (the regions NEO models; config bnef.national):
#   share       (NZS - ETS) / (NZS - base year) in share_year on the configured stock (capacity), "up"
#   phase_down  NZS below ETS in share_year
#   power rows (config power: true) also get
#     tp_<y>_mt, tp_cum_mt  extra generation (TWh, NZS - ETS) x the economy's ETS power-sector CO2 intensity that
#                           year (power EMI / power PROD): what the extra clean generation displaces
#     efficiency           NPV(extra abatement) / NPV(ALL NZS power-plant investment in those fuels), Mt per $bn
#     capital_share        1 - ETS / NZS cumulative investment in those fuels
ta_bnef_countries <- function(db, bcfg, cfg) {
  years <- bcfg$first_year:cfg$last_year
  base <- bcfg$country_base_year
  disc <- ta_discount(years, bcfg$first_year, cfg$discount_rate)
  sc <- bcfg$scenarios; pw <- bcfg$power_sector
  out <- list()
  for (iso in names(bcfg$national)) {
    reg <- bcfg$national[[iso]]
    ser <- function(scn, s, stat = s$statistic, fuels = s$fuels, segment = s$segment, yrs = years)
      ta_bnef_db_series(db, scn, reg, s$sector, stat, fuels, segment, yrs)
    # ETS power-sector intensity (Mt per TWh) by year
    emi <- ta_bnef_db_series(db, sc$baseline, reg, pw$sector, pw$emissions, NULL, NULL, years)
    # generation fuels exclude storage discharge (batteries, pumped hydro), which would count twice
    gen <- ta_bnef_db_series(db, sc$baseline, reg, pw$sector, pw$generation, pw$generation_fuels, pw$segment, years)
    inten <- ifelse(gen > 0, emi / gen, NA_real_)
    for (tech in names(bcfg$country_series)) {
      s <- bcfg$country_series[[tech]]
      e <- ser(sc$baseline, s); z <- ser(sc$potential, s)
      z0 <- ser(sc$potential, s, yrs = base)
      r <- list(iso3 = iso, region = reg, aib_tech = tech, statistic = s$statistic, share = NA_real_, phase_down = FALSE,
                assessed = !anyNA(c(e, z, z0)), tp_cum_mt = NA_real_, efficiency = NA_real_, capital_share = NA_real_)
      for (y in cfg$report_years) r[[paste0("tp_", y, "_mt")]] <- NA_real_
      if (r$assessed) {
        es <- e[years == cfg$share_year]; zs <- z[years == cfg$share_year]
        # fossil sectors: phase-down when the potential path runs at or below the baseline; clean sectors whose
        # potential path builds less than the baseline are simply on track (share 0), never "phase-down"
        if (isTRUE(s$fossil)) r$phase_down <- zs <= es
        else r$share <- if (identical(cfg$share_basis, "point")) { if (zs < es) 0 else ta_additionality_share(z0, es, zs, "up") }
                        else if (sum(z - e) < 0) 0 else ta_additionality_share_path(z0, unname(e), unname(z), "up")
        if (isTRUE(s$power) && !isTRUE(s$fossil)) {
          ge <- ser(sc$baseline, s, stat = pw$generation, segment = pw$segment)
          gz <- ser(sc$potential, s, stat = pw$generation, segment = pw$segment)
          ab <- (gz - ge) * inten
          if (!anyNA(ab)) {
            for (y in cfg$report_years) r[[paste0("tp_", y, "_mt")]] <- ab[years == y]
            r$tp_cum_mt <- sum(ab)
            iz <- ser(sc$potential, s, stat = pw$investment, segment = pw$investment_segment) * bcfg$db_investment_to_bn
            ie <- ser(sc$baseline, s, stat = pw$investment, segment = pw$investment_segment) * bcfg$db_investment_to_bn
            if (anyNA(ie)) ie <- rep(0, length(years))   # no baseline investment rows: the baseline spends nothing
            if (!anyNA(iz) && sum(iz * disc) > 0) {
              r$efficiency <- sum(ab * disc) / sum(iz * disc)
              r$capital_share <- 1 - sum(ie) / sum(iz)
            }
          }
        }
      }
      out[[length(out) + 1]] <- as.data.frame(r, stringsAsFactors = FALSE)
    }
  }
  tbl <- do.call(rbind, out)
  meth <- ifelse(tbl$phase_down, "phase_down", ifelse(tbl$assessed, "sector", "none"))
  enabling <- names(Filter(function(s) isTRUE(s$enabling), bcfg$country_series))
  meth[tbl$aib_tech %in% enabling & meth == "sector"] <- "enabling"
  tbl$class <- ta_classify(meth, tbl$share, cfg)
  tbl
}
