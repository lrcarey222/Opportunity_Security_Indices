# Tariff faced by each supplier in each import market, and its margin over rival suppliers
# (docs/tariffs_faced.md). Two bases, never mixed in one figure:
#   baseline      MFN rate, or the supplier's preference when lower (UNCTAD TRAINS via WITS). Preferences are those of
#                 the latest year TRAINS has them (2021 for most importers); no 2025-26 tariff action is in it.
#   us_collected  United States only: duty collected over customs value, which includes the 2025-26 actions.
#
# The importers are tariff jurisdictions: the EU is one importer (EUN) and trade inside it is not an import. Suppliers
# stay countries, so an EU member is a supplier to everyone but EUN.
#
# Pure: no IO. scripts/69_build_tariffs_faced.R reads the inputs and writes the tables.

TF_EU27 <- c("AUT", "BEL", "BGR", "HRV", "CYP", "CZE", "DNK", "EST", "FIN", "FRA", "DEU", "GRC", "HUN", "IRL", "ITA",
             "LVA", "LTU", "LUX", "MLT", "NLD", "POL", "PRT", "ROU", "SVK", "SVN", "ESP", "SWE")
TF_EU_IMPORTER <- "EUN"

# WITS partner codes that its own list leaves without a current ISO3.
TF_WITS_CODES <- c("842" = "USA", "757" = "CHE", "579" = "NOR", "688" = "SRB", "918" = "EU27")

# "EU27;NOR" -> ISO3 codes.
tf_members <- function(x) {
  m <- trimws(unlist(strsplit(as.character(x), ";", fixed = TRUE)))
  m <- m[!is.na(m) & nzchar(m)]
  unique(unlist(lapply(m, function(k) if (identical(k, "EU27")) TF_EU27 else k)))
}

# One row per element of a list column's members: `df` repeated, with the member in `into`.
tf_unnest <- function(df, members, into) {
  out <- df[rep(seq_len(nrow(df)), lengths(members)), , drop = FALSE]
  out[[into]] <- as.character(unlist(members))
  rownames(out) <- NULL
  out
}

# MFN rate per importer x hs6: the latest MFN year, else the preference year; ad valorem equivalents of specific duties
# ("aveestimated") before rates as reported. A code the schedules do not list takes the rate of its parent
# (`code_parents`, new code -> old code). Returns importer, hs6, mfn, mfn_year, mfn_from_parent.
tf_mfn <- function(bilateral, mfn_latest, code_parents = character()) {
  x <- rbind(bilateral, mfn_latest)
  x <- x[x$partner_code == "000" & x$tariff_type == "MFN" & !is.na(x$simple_avg), , drop = FALSE]
  x <- x[order(x$reporter_iso, x$hs6, -x$year, x$datatype != "aveestimated", method = "radix"), , drop = FALSE]
  x <- x[!duplicated(x[c("reporter_iso", "hs6")]), , drop = FALSE]
  out <- data.frame(importer = x$reporter_iso, hs6 = x$hs6, mfn = x$simple_avg, mfn_year = x$year,
                    mfn_from_parent = rep(FALSE, nrow(x)), stringsAsFactors = FALSE)
  if (length(code_parents)) {
    add <- merge(out, data.frame(new = names(code_parents), hs6 = unname(code_parents), stringsAsFactors = FALSE), by = "hs6")
    add$hs6 <- add$new
    add$mfn_from_parent <- rep(TRUE, nrow(add))
    out <- rbind(out, add[!paste(add$importer, add$hs6) %in% paste(out$importer, out$hs6), names(out), drop = FALSE])
  }
  out
}

# Preferences per importer x exporter x hs6: the lowest of the supplier's own row and those of the groups it belongs to.
# groups: code, importers ("" = every importer, else ISO3s separated by ;), members, status ("member" is applied;
# "possible" is not, see tf_possible()). `code_parents` (new code -> old code) carries an old code's preference to codes
# the schedule of that year could not list. Returns importer, exporter, hs6, pref, pref_basis ("direct" | "group"),
# pref_year, pref_from_parent.
tf_preferences <- function(bilateral, partner_iso, groups, code_parents = character()) {
  p <- bilateral[bilateral$tariff_type == "PREF" & !is.na(bilateral$simple_avg), , drop = FALSE]
  p <- data.frame(importer = p$reporter_iso, code = p$partner_code, hs6 = p$hs6, pref = p$simple_avg, pref_year = p$year,
                  stringsAsFactors = FALSE)
  iso <- unname(partner_iso[p$code])
  who <- data.frame(code = names(partner_iso), stringsAsFactors = FALSE)
  who <- tf_unnest(who, lapply(unname(partner_iso), tf_members), "exporter")
  direct <- merge(p[!is.na(iso), , drop = FALSE], who, by = "code")
  direct$pref_basis <- rep("direct", nrow(direct))
  g <- tf_group_members(groups, "member")
  grp <- merge(p[is.na(iso), , drop = FALSE], g, by = "code")
  grp <- grp[grp$only == "" | grp$only == grp$importer, , drop = FALSE]
  grp$pref_basis <- rep("group", nrow(grp))
  cols <- c("importer", "exporter", "hs6", "pref", "pref_basis", "pref_year")
  out <- rbind(direct[cols], grp[cols])
  out$pref_from_parent <- rep(FALSE, nrow(out))
  if (length(code_parents)) {
    child <- data.frame(new = names(code_parents), hs6 = unname(code_parents), stringsAsFactors = FALSE)
    add <- merge(out, child, by = "hs6")
    add$hs6 <- add$new
    add$pref_from_parent <- rep(TRUE, nrow(add))
    add <- add[!paste(add$importer, add$exporter, add$hs6) %in% paste(out$importer, out$exporter, out$hs6), names(out), drop = FALSE]
    out <- rbind(out, add)
  }
  out <- out[order(out$importer, out$exporter, out$hs6, out$pref, out$pref_basis, method = "radix"), , drop = FALSE]
  out <- out[!duplicated(out[c("importer", "exporter", "hs6")]), , drop = FALSE]
  rownames(out) <- NULL
  out
}

# code, only (importer or ""), exporter for the groups with `status`.
tf_group_members <- function(groups, status) {
  g <- groups[groups$status == status, , drop = FALSE]
  if (!nrow(g)) return(data.frame(code = character(), only = character(), exporter = character(), stringsAsFactors = FALSE))
  g <- tf_unnest(g[c("code", "importers", "members")], lapply(g$members, tf_members), "exporter")
  only <- lapply(g$importers, function(x) if (is.na(x) || !nzchar(x)) "" else trimws(strsplit(x, ";", fixed = TRUE)[[1]]))
  tf_unnest(g[c("code", "exporter")], only, "only")
}

# Importer x exporter pairs whose baseline may overstate the tariff: an agreement in force in or after the importer's
# preference year (`newer`: agreement, side_a, side_b, effective_date), or a preference group the data give rates for
# but whose membership is only presumed (status "possible"). Returns importer, exporter, reason.
tf_possible <- function(newer, groups, bilateral) {
  pref_year <- tapply(bilateral$year[bilateral$tariff_type == "PREF"], bilateral$reporter_iso[bilateral$tariff_type == "PREF"], max)
  rows <- lapply(seq_len(nrow(newer)), function(i) {
    a <- tf_members(newer$side_a[i])
    b <- tf_members(newer$side_b[i])
    d <- rbind(expand.grid(importer = a, exporter = b, stringsAsFactors = FALSE),
               expand.grid(importer = b, exporter = a, stringsAsFactors = FALSE))
    d$importer[d$importer %in% TF_EU27] <- TF_EU_IMPORTER
    d$reason <- newer$agreement[i]
    d$since <- as.integer(substr(newer$effective_date[i], 1, 4))
    unique(d)
  })
  d <- do.call(rbind, rows)
  y <- as.integer(pref_year[d$importer])
  d <- d[is.na(y) | d$since >= y, c("importer", "exporter", "reason"), drop = FALSE]
  g <- tf_group_members(groups, "possible")
  seen <- unique(data.frame(importer = bilateral$reporter_iso, code = bilateral$partner_code, stringsAsFactors = FALSE))
  g <- merge(seen, g, by = "code")
  g <- g[g$only == "" | g$only == g$importer, , drop = FALSE]
  g$reason <- rep("developing-country scheme, membership unconfirmed", nrow(g))
  d <- unique(rbind(d, g[c("importer", "exporter", "reason")]))
  d <- d[d$importer != d$exporter, , drop = FALSE]
  if (!nrow(d)) return(d)
  out <- stats::aggregate(reason ~ importer + exporter, data = d, FUN = function(x) paste(sort(unique(x)), collapse = "; "))
  out
}

# Imports of each tariff jurisdiction by supplier and code, from one year of Comtrade dyads (reporter_iso, partner_iso,
# flow_direction, cmd_code, primary_value). An economy that reports imports is read from its own declarations; one that
# does not, from its suppliers' (x cif_fob_factor). EU members are summed into EUN, without trade among them.
# Returns importer, exporter, hs6, value, source ("importer" | "mirror"; the EU's is "importer").
tf_imports <- function(dyads, importers, cif_fob_factor = 1.06) {
  d <- dyads[!is.na(dyads$primary_value) & dyads$primary_value > 0 & dyads$reporter_iso != dyads$partner_iso, , drop = FALSE]
  want <- unique(c(setdiff(importers, TF_EU_IMPORTER), if (TF_EU_IMPORTER %in% importers) TF_EU27))
  m <- d[d$flow_direction == "import" & d$reporter_iso %in% want, , drop = FALSE]
  own <- data.frame(importer = m$reporter_iso, exporter = m$partner_iso, hs6 = m$cmd_code, value = m$primary_value,
                    source = rep("importer", nrow(m)), stringsAsFactors = FALSE)
  x <- d[d$flow_direction == "export" & d$partner_iso %in% setdiff(want, own$importer), , drop = FALSE]
  mir <- data.frame(importer = x$partner_iso, exporter = x$reporter_iso, hs6 = x$cmd_code,
                    value = x$primary_value * cif_fob_factor, source = rep("mirror", nrow(x)), stringsAsFactors = FALSE)
  f <- rbind(own, mir)
  f$importer[f$importer %in% TF_EU27] <- TF_EU_IMPORTER
  f <- f[!(f$importer == TF_EU_IMPORTER & f$exporter %in% TF_EU27), , drop = FALSE]
  out <- as.data.frame(dplyr::summarise(dplyr::group_by(f, .data$importer, .data$exporter, .data$hs6),
                                        value = sum(.data$value), .groups = "drop"))
  out$source <- ifelse(out$importer %in% f$importer[f$source == "importer"], "importer", "mirror")
  out
}

# Baseline rate of each of `suppliers` in every importer x hs6 with an MFN rate, and of any other economy that sells
# there (`imports`, tf_imports(): it counts among the rivals).
# `mfn_then` (tf_mfn() of the preference year alone) marks rates that cannot be trusted for a preferred supplier: where
# the MFN rate has since risen by more than a point and the supplier has preferences in this market but none recorded for
# the code (a code that was duty-free then lists none, e.g. solar modules in India before the 2022 duty).
# Returns importer, exporter, hs6, rate, mfn, basis ("mfn" | "direct" | "group" | "mfn_raised").
tf_baseline_rates <- function(mfn, prefs, suppliers, imports = NULL, mfn_then = NULL) {
  mfn <- mfn[c("importer", "hs6", "mfn")]
  g <- merge(mfn, data.frame(exporter = suppliers, stringsAsFactors = FALSE), by = NULL)
  if (!is.null(imports)) {
    other <- imports[!imports$exporter %in% suppliers, c("importer", "hs6", "exporter"), drop = FALSE]
    g <- rbind(g, dplyr::inner_join(mfn, other, by = c("importer", "hs6"), relationship = "many-to-many"))
  }
  g <- g[g$importer != g$exporter & !(g$importer == TF_EU_IMPORTER & g$exporter %in% TF_EU27), , drop = FALSE]
  g <- dplyr::left_join(g, prefs[c("importer", "exporter", "hs6", "pref", "pref_basis")], by = c("importer", "exporter", "hs6"))
  use <- !is.na(g$pref) & g$pref < g$mfn
  g$rate <- ifelse(use, g$pref, g$mfn)
  g$basis <- ifelse(use, g$pref_basis, "mfn")
  if (!is.null(mfn_then)) {
    then <- mfn_then$mfn[match(paste(g$importer, g$hs6), paste(mfn_then$importer, mfn_then$hs6))]
    partner <- paste(g$importer, g$exporter) %in% unique(paste(prefs$importer, prefs$exporter))
    g$basis[is.na(g$pref) & partner & !is.na(then) & g$mfn > then + 1] <- "mfn_raised"
  }
  g[c("importer", "exporter", "hs6", "rate", "mfn", "basis")]
}

# Collected US duty rate per supplier x hs6 (percent), from Census rows (exporter, hs6, time "YYYY-MM", value, duty): the
# data month, or the pooled `fallback_months` ending there when nothing was shipped in it.
# Returns importer (USA), exporter, hs6, rate, basis ("month" | "pooled").
tf_us_collected_rates <- function(rows, month, fallback_months = 3) {
  months <- rev(format(seq(as.Date(paste0(month, "-01")), by = "-1 month", length.out = fallback_months), "%Y-%m"))
  rate <- function(x) {
    s <- dplyr::summarise(dplyr::group_by(x, .data$exporter, .data$hs6), v = sum(.data$value), d = sum(.data$duty), .groups = "drop")
    s <- s[s$v > 0, , drop = FALSE]
    data.frame(importer = rep("USA", nrow(s)), exporter = s$exporter, hs6 = s$hs6, rate = 100 * s$d / s$v, stringsAsFactors = FALSE)
  }
  now <- rate(rows[rows$time == month, , drop = FALSE])
  now$basis <- rep("month", nrow(now))
  pooled <- rate(rows[rows$time %in% months, , drop = FALSE])
  pooled$basis <- rep("pooled", nrow(pooled))
  pooled <- pooled[!paste(pooled$exporter, pooled$hs6) %in% paste(now$exporter, now$hs6), , drop = FALSE]
  rbind(now, pooled)
}

# The table: one row per importer x exporter x technology x stage.
#   tariff            average of the supplier's rates over the cell's codes, weighted by the importer's imports of each
#                     code from everyone. The weights are the same for every supplier, so two suppliers' tariffs differ
#                     only by their rates, and a tariff that stops trade does not weigh itself out.
#   tariff_rivals     the same average of what the other suppliers of each code pay, each weighted by its sales.
#   margin            tariff_rivals - tariff over the codes where both are known (positive: the supplier enters at a
#                     lower tariff than its rivals).
#   tariff_china, margin_china   the same against China alone.
#   raised            share of that weight at a raised MFN rate the supplier may be exempt from (basis "mfn_raised").
#   coverage          share of the importer's cell imports in codes with a rate for this supplier.
#   coverage_rivals, coverage_china   the same for the codes each comparison rests on.
#   imports, share    the supplier's sales in the cell and its share of the importer's cell imports.
# Measures under `min_coverage` are NA. rates: importer, exporter, hs6, rate, basis. basket: tech, stage, hs6 (unique).
# A code filed under two technologies counts in both. `keep` (tech, stage, exporter) limits the suppliers returned; rivals
# are always all of them.
tf_cells <- function(rates, imports, basket, min_coverage = 0.5, keep = NULL, china = "CHN") {
  basket <- unique(basket[c("tech", "stage", "hs6")])
  w <- dplyr::summarise(dplyr::group_by(imports, .data$importer, .data$hs6), w = sum(.data$value), .groups = "drop")
  r <- dplyr::left_join(rates, imports[c("importer", "exporter", "hs6", "value")], by = c("importer", "exporter", "hs6"))
  r$value[is.na(r$value)] <- 0
  r <- dplyr::mutate(dplyr::group_by(r, .data$importer, .data$hs6), v_all = sum(.data$value), vt_all = sum(.data$value * .data$rate))
  r <- dplyr::ungroup(r)
  rest <- r$v_all - r$value
  # A remainder that is rounding noise is no rival.
  r$rival <- ifelse(rest > 1e-9 * pmax(r$v_all, 1), (r$vt_all - r$value * r$rate) / rest, NA_real_)
  cn <- rates[rates$exporter == china, c("importer", "hs6", "rate"), drop = FALSE]
  r$cn <- cn$rate[match(paste(r$importer, r$hs6), paste(cn$importer, cn$hs6))]
  r$cn[r$exporter == china] <- NA_real_
  total <- dplyr::summarise(dplyr::group_by(dplyr::inner_join(w, basket, by = "hs6", relationship = "many-to-many"),
                                            .data$importer, .data$tech, .data$stage), cell_imports = sum(.data$w), .groups = "drop")
  r <- dplyr::inner_join(r, w, by = c("importer", "hs6"))
  r <- dplyr::inner_join(r, basket, by = "hs6", relationship = "many-to-many")
  if (!is.null(keep)) r <- dplyr::semi_join(r, keep, by = c("tech", "stage", "exporter"))
  # Sums of plain columns: dplyr groups them quickly where a function per group would take minutes.
  has <- !is.na(r$rival)
  hcn <- !is.na(r$cn)
  zero_na <- function(x, ok) ifelse(ok, x, 0)
  r$pw <- r$w * (r$basis %in% c("direct", "group"))
  r$hw <- r$w * (r$basis %in% "mfn_raised")
  r$tw <- r$rate * r$w
  r$w_r <- zero_na(r$w, has)
  r$rw <- zero_na(r$rival * r$w, has)
  r$mw <- zero_na((r$rival - r$rate) * r$w, has)
  r$w_c <- zero_na(r$w, hcn)
  r$cw <- zero_na(r$cn * r$w, hcn)
  r$mc <- zero_na((r$cn - r$rate) * r$w, hcn)
  out <- dplyr::summarise(dplyr::group_by(r, .data$importer, .data$exporter, .data$tech, .data$stage),
                          dplyr::across(dplyr::all_of(c("tw", "w", "pw", "hw", "rw", "mw", "w_r", "cw", "mc", "w_c", "value")), sum), .groups = "drop")
  ratio <- function(a, b) ifelse(b > 0, a / b, NA_real_)
  out <- dplyr::transmute(out, .data$importer, .data$exporter, .data$tech, .data$stage, tariff = ratio(.data$tw, .data$w),
                          tariff_rivals = ratio(.data$rw, .data$w_r), margin = ratio(.data$mw, .data$w_r),
                          tariff_china = ratio(.data$cw, .data$w_c), margin_china = ratio(.data$mc, .data$w_c),
                          preferred = ratio(.data$pw, .data$w), raised = ratio(.data$hw, .data$w), w_rate = .data$w, w_rival = .data$w_r, w_cn = .data$w_c,
                          imports = .data$value)
  out <- as.data.frame(dplyr::inner_join(out, total, by = c("importer", "tech", "stage")))
  out$coverage <- out$w_rate / out$cell_imports
  out$coverage_rivals <- out$w_rival / out$cell_imports
  out$coverage_china <- out$w_cn / out$cell_imports
  out$share <- out$imports / out$cell_imports
  out[out$coverage < min_coverage, c("tariff", "preferred", "raised")] <- NA_real_
  out[out$coverage_rivals < min_coverage, c("tariff_rivals", "margin")] <- NA_real_
  out[out$coverage_china < min_coverage, c("tariff_china", "margin_china")] <- NA_real_
  out[c("importer", "exporter", "tech", "stage", "tariff", "tariff_rivals", "margin", "tariff_china", "margin_china",
        "preferred", "raised", "imports", "share", "cell_imports", "coverage", "coverage_rivals", "coverage_china")]
}

# Suppliers worth a row in each cell: at least `min_share` of the cell's exports to all the importers together.
tf_cell_suppliers <- function(imports, basket, min_share = 0.005) {
  x <- dplyr::inner_join(imports, unique(basket[c("tech", "stage", "hs6")]), by = "hs6", relationship = "many-to-many")
  s <- dplyr::summarise(dplyr::group_by(x, .data$tech, .data$stage, .data$exporter), v = sum(.data$value), .groups = "drop")
  s <- dplyr::ungroup(dplyr::mutate(dplyr::group_by(s, .data$tech, .data$stage), supplier_share = .data$v / sum(.data$v)))
  as.data.frame(s[s$supplier_share >= min_share, c("tech", "stage", "exporter", "supplier_share")])
}
