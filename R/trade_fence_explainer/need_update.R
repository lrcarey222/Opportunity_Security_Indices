# US supply-chain need recomputed on the latest US trade (chart 05c of the trade-fence explainer). Pure functions: the
# posture engine's inputs and the latest US trade in, the same inputs with the US rows replaced out. The engine's own
# functions (sp_strategic_need(), sp_supply_chain_need()) then re-rank the US against every other economy, whose inputs
# stay as in the engine run (2024 trade). Only the three trade-based families move: import dependence (net imports of
# the stage basket / GDP), supplier concentration (HHI of the US's own import suppliers) and risky-supplier exposure
# (China and opposite-bloc import shares). Trusted alternatives (world supply) and fuel self-sufficiency do not.

# Import measures for the US by producing cell from Census imports by partner over one period. `pm`: hs6, iso3 ("ROW"
# for the Census remainder outside the named partners), value. `cells`: tech, stage, hs6. `opposite_iso3`: partners
# with geo_alignment 0 against the US; `china_iso3`: China with Hong Kong and Macao, as the engine counts it.
# `annualise`: factor that turns the period sum into a yearly value (12/8 for January-August). The remainder is
# unknown in composition: the HHI treats it as many small suppliers (a lower bound; import_hhi_row_as_one is the upper
# bound) and the China and opposite-bloc shares count it as neither.
tfe_us_import_measures <- function(pm, cells, opposite_iso3, china_iso3 = c("CHN", "HKG", "MAC"), annualise = 1) {
  out <- lapply(split(cells, paste(cells$tech, cells$stage, sep = "|")), function(cl) {
    x <- pm[pm$hs6 %in% cl$hs6, , drop = FALSE]
    by_p <- tapply(x$value, x$iso3, sum)
    tot <- sum(by_p)
    named <- by_p[names(by_p) != "ROW"]
    row <- if ("ROW" %in% names(by_p)) by_p[["ROW"]] else 0
    sh <- if (tot > 0) named / tot else named * NA
    data.frame(tech = cl$tech[1], stage = cl$stage[1], imports_usd = tot * annualise,
               import_hhi = if (tot > 0) sum(sh^2) else NA_real_,
               import_hhi_row_as_one = if (tot > 0) sum(sh^2) + (row / tot)^2 else NA_real_,
               china_share = if (tot > 0) sum(named[names(named) %in% china_iso3]) / tot else NA_real_,
               opposite_bloc_share = if (tot > 0) sum(named[names(named) %in% opposite_iso3]) / tot else NA_real_,
               rest_of_world_share = if (tot > 0) row / tot else NA_real_,
               stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}

# Net imports of each producing cell relative to GDP: (imports - exports) * annualise / gdp, as the engine's
# deficit_gdp. `imp`, `exp`: hs6, value (period sums); a code counts in every cell whose basket holds it.
tfe_us_deficit_gdp <- function(imp, exp, cells, gdp, annualise = 1) {
  out <- lapply(split(cells, paste(cells$tech, cells$stage, sep = "|")), function(cl) {
    m <- sum(imp$value[imp$hs6 %in% cl$hs6]); x <- sum(exp$value[exp$hs6 %in% cl$hs6])
    data.frame(tech = cl$tech[1], stage = cl$stage[1], imports = m * annualise, exports = x * annualise,
               deficit_gdp = (m - x) * annualise / gdp, stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}

# The engine's import-exposure table with the US rows of the given cells replaced. `new`: tech, stage, imports_usd,
# import_hhi, china_share, opposite_bloc_share.
tfe_replace_import_exposure <- function(ie, new, iso3 = "USA") {
  ie <- as.data.frame(ie)
  k <- match(paste(ie$tech, ie$supply_chain), paste(new$tech, new$stage))
  hit <- ie$importer_iso == iso3 & !is.na(k)
  for (v in c("imports_usd", "import_hhi", "china_share", "opposite_bloc_share")) ie[[v]][hit] <- new[[v]][k[hit]]
  if ("imports_to_gdp" %in% names(ie) && "gdp_usd" %in% names(ie)) ie$imports_to_gdp[hit] <- ie$imports_usd[hit] / ie$gdp_usd[hit]
  ie$observed[hit] <- TRUE
  ie
}

# The import-dependence index (median_scurve of minus deficit/GDP, ranked within each cell across economies, as
# trade_core.R builds it) from raw values. `raw`: Country, tech, supply_chain, deficit_gdp.
tfe_deficit_index <- function(raw) {
  raw$index <- stats::ave(raw$deficit_gdp, raw$tech, raw$supply_chain, FUN = function(v) median_scurve(-v))
  raw
}

# The engine's ES contributions with the deficit/GDP index of every economy re-ranked after the US raw values of the
# given cells are replaced. `es`: the engine's variable contributions; `raw`: Country, tech, supply_chain, deficit_gdp
# (all economies, the engine's year); `new`: tech, stage, deficit_gdp for `country`.
tfe_replace_deficit_index <- function(es, raw, new, country = "United States") {
  k <- match(paste(raw$tech, raw$supply_chain), paste(new$tech, new$stage))
  hit <- raw$Country == country & !is.na(k)
  raw$deficit_gdp[hit] <- new$deficit_gdp[k[hit]]
  ix <- tfe_deficit_index(raw)
  es <- as.data.frame(es)
  rows <- es$variable == "deficit_gdp"
  key_es <- paste(es$Country, es$tech, es$supply_chain)
  key_ix <- paste(ix$Country, ix$tech, ix$supply_chain)
  m <- match(key_es, key_ix)
  upd <- rows & !is.na(m)
  es$component_value[upd] <- ix$index[m[upd]]
  es
}
