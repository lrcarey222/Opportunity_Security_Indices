# 2026 Year in Review, chart family 5 (industrial policy): pure data helpers. No IO (AGENTS.md): scripts/50-59 read
# and write; these functions take data frames and return data frames.
#
# Sources (read-only copies in data/raw/05_industrial_policy/):
#   - Industrial Policy Strength (IPS) module, methodology 0.9.0 (osi-worktrees/ipstrength): cell_scores per country set.
#   - Subsidy-value ledgers (osi-worktrees/ausub) + the US federal spending tracker (osi-worktrees/fedspend), following
#     the cross-country comparison rules of ausub scripts/53 (docs/subsidy-comparison-methodology.md), but kept at
#     technology x stage detail.
#   - AIB strategic position table (osi-worktrees/stages scripts/26 output): competitive position, need, opportunity.

POL_STAGES <- c("Extraction", "Refining", "Components", "Assembly", "Deployment", "Recovery")  # SUPPLY_CHAIN_STAGES in the repo
POL_PRODUCING <- c("Extraction", "Refining", "Components", "Assembly", "Recovery")
POL_TECHS <- c("Batteries", "Solar", "Electric Grid", "Nuclear", "Wind", "Electric Vehicles", "Green Hydrogen", "Geothermal",
               "Gas", "Oil", "Coal")
POL_CLEAN_TECHS <- POL_TECHS[1:8]
POL_FOSSIL_TECHS <- c("Gas", "Oil", "Coal")
POL_TECH_SHORT <- c(Batteries = "Batteries", Solar = "Solar", "Electric Grid" = "Grid", Nuclear = "Nuclear", Wind = "Wind",
                    "Electric Vehicles" = "EVs", "Green Hydrogen" = "Hydrogen", Geothermal = "Geothermal", Gas = "Gas", Oil = "Oil",
                    Coal = "Coal", "Critical minerals" = "Critical\nminerals")
# "Critical minerals" is not an IPS/AIB technology: mineral policies map to the Extraction / Refining cells of the
# technologies that use the mineral. The derived column re-cuts these cells (battery minerals: lithium, nickel, cobalt,
# graphite, manganese ores and chemicals; rare-earth ores and separation, which the module files under both EVs and Wind).
# It overlaps the Batteries, EV and Wind columns and is not additive with them.
POL_CRITMIN_CELLS <- data.frame(tech = c("Batteries", "Batteries", "Electric Vehicles", "Electric Vehicles", "Wind", "Wind"),
                                stage = c("Extraction", "Refining", "Extraction", "Refining", "Extraction", "Refining"),
                                stringsAsFactors = FALSE)
POL_PRIORITY5 <- c("Batteries", "Solar", "Electric Grid", "Nuclear", "Critical minerals")
# IPS country sets (folder -> ISO3). The US set keeps its pilot folder name.
POL_SETS <- c(us_pilot = "USA", chn = "CHN", deu = "DEU", fra = "FRA", ita = "ITA", jpn = "JPN", kor = "KOR", ind = "IND",
              aus = "AUS", can = "CAN", gbr = "GBR", bra = "BRA", mex = "MEX", idn = "IDN", tur = "TUR", zaf = "ZAF",
              arg = "ARG", sau = "SAU", rus = "RUS")
# Row order for country charts: the spec's order, the EU as an aggregate (fiscal only; no IPS set) followed by its three
# IPS member sets, then the others.
POL_ROWS <- c("USA", "CHN", "EU", "DEU", "FRA", "ITA", "JPN", "KOR", "IND", "AUS", "CAN", "GBR", "BRA", "MEX", "IDN", "TUR",
              "ZAF", "ARG", "SAU", "RUS")
POL_LEDGER_ISO <- c("arg", "aus", "bra", "can", "chn", "deu", "eu", "fra", "gbr", "idn", "ind", "ita", "jpn", "kor", "mex",
                    "sau", "tur", "zaf")
POL_FISCAL_YEARS <- 2021:2025
POL_STRONG <- 40   # "strong policy" threshold for the glyph legend (descriptive; IPS quadrants use 60 for "high")

# ---- IPS -----------------------------------------------------------------------------------------------------------

# Tech-level strength: unweighted mean over the six stage cells (the module's own set summary, mean_strength, is the
# plain mean over cells). `x`: cell_scores rows (country, tech, stage, strength, n_records, need). Adds the derived
# "Critical minerals" column. weight = "need" gives the AIB-need-weighted mean (sensitivity).
pol_tech_strength <- function(x, weight = c("mean", "need", "max")) {
  weight <- match.arg(weight)
  cm <- merge(x, POL_CRITMIN_CELLS, by = c("tech", "stage"))
  cm$tech <- "Critical minerals"
  y <- rbind(x[, c("country", "tech", "stage", "strength", "n_records", "need")], cm[, c("country", "tech", "stage", "strength", "n_records", "need")])
  sp <- split(y, paste(y$country, y$tech, sep = "|"))
  out <- do.call(rbind, lapply(sp, function(d) {
    w <- if (weight == "need") ifelse(is.na(d$need), 0, d$need) else rep(1, nrow(d))
    s <- if (weight == "max") max(d$strength) else if (sum(w) > 0) sum(w * d$strength) / sum(w) else mean(d$strength)
    data.frame(country = d$country[1], tech = d$tech[1], strength = s, n_cells = nrow(d),
               n_cells_with_records = sum(d$n_records > 0), n_records_cells = sum(d$n_records), stringsAsFactors = FALSE)
  }))
  rownames(out) <- NULL
  out
}

# Records "dated" for the cutoff variants: the latest of the announcement and implementation dates a record carries
# (NA when it carries neither).
pol_record_date <- function(announcement_date, implementation_date) {
  a <- suppressWarnings(as.Date(substr(as.character(announcement_date), 1, 10)))
  i <- suppressWarnings(as.Date(substr(as.character(implementation_date), 1, 10)))
  out <- pmax(a, i, na.rm = TRUE)
  out
}

# Keep the records a snapshot at `cutoff` would contain: drop those dated after it. Undated records are kept (they are
# assumed to predate the cutoff; the share of undated records is reported). `recs` is the raw YAML list.
pol_filter_records_cutoff <- function(recs, cutoff) {
  cutoff <- as.Date(cutoff)
  keep <- vapply(recs, function(r) {
    d <- pol_record_date(if (is.null(r$announcement_date)) NA else r$announcement_date,
                         if (is.null(r$implementation_date)) NA else r$implementation_date)
    is.na(d) || d <= cutoff
  }, logical(1))
  recs[keep]
}

# Keep only operational, enacted records (status in force, awarded, allocated, authorised, revised): drops announced,
# signed and proposed records. A sensitivity on the proposed / enacted distinction.
POL_ENACTED_STATUS <- c("in_force", "awarded", "allocated", "authorised", "revised")
pol_filter_records_enacted <- function(recs) Filter(function(r) !is.null(r$status) && r$status %in% POL_ENACTED_STATUS, recs)

# Expenditure-independent variant: the only places money can reach the IPS score are the materiality bases that are
# ratios of a policy's value (share of the economic gap covered; annual public value over the cell's market). Remove
# that evidence so materiality falls back to a non-monetary basis (price wedge, stringency band) or becomes unknown
# (unknown != 0: it leaves the denominator).
POL_MONEY_EVIDENCE <- c("materiality_gap_coverage", "materiality_fiscal_intensity")
pol_strip_money_evidence <- function(recs) lapply(recs, function(r) { if (!is.null(r$evidence)) r$evidence[POL_MONEY_EVIDENCE] <- NULL; r })

# ---- Fiscal ledgers --------------------------------------------------------------------------------------------------

POL_DROP_ARCHETYPES <- c("out_of_scope", "program_administration")
POL_RDD_ARCHETYPES <- c("rd_grant_mission", "demonstration_funding")
pol_support_type <- function(instrument, archetype) {   # = as_support_type() in ausub R/aus_subsidies/as_compare.R
  ifelse(archetype %in% POL_RDD_ARCHETYPES, "RD&D",
    ifelse(instrument %in% "tax_credit" | archetype %in% "investment_tax_credit", "Tax credits",
      ifelse(instrument %in% c("loan", "guarantee", "equity", "convertible_note") |
               archetype %in% c("concessional_loan", "loan_guarantee", "public_equity"), "Loans and equity (subsidy value)", "Grants")))
}

# Deflator index (2024 = 1) from an annual series data frame (year, value).
pol_deflator <- function(defl, years) {
  b <- defl$value[defl$year == 2024]
  defl$value[match(years, defl$year)] / b
}

# Demand-side curated lines (ausub data/reference/demand_side/demand_side.csv) -> IPS technology x Deployment.
# Lines without a technology among the 11 (buildings efficiency, heat pumps, industrial efficiency, renewables general)
# keep tech NA (counted in country totals only, never in a technology bubble).
POL_DEMAND_TECH <- c("EV" = "Electric Vehicles", "EV (commercial)" = "Electric Vehicles", "EV + charging" = "Electric Vehicles",
                     "charging" = "Electric Vehicles", "solar" = "Solar", "residential batteries" = "Batteries",
                     "grid batteries" = "Batteries", "hydrogen vehicles" = "Green Hydrogen", "hydrogen refuelling" = "Green Hydrogen")
pol_demand_tech <- function(technology) unname(POL_DEMAND_TECH[technology])

# Aggregate ledger rows (country, year, tech, stage, type, usd2024) to the window's annual average per country x tech x
# stage x type. Rows must already be in scope.
pol_window_avg <- function(rows, years = POL_FISCAL_YEARS) {
  x <- rows[rows$year %in% years, , drop = FALSE]
  if (!nrow(x)) return(data.frame(country = character(), tech = character(), stage = character(), type = character(), usd2024 = numeric()))
  x$tech[is.na(x$tech)] <- "(none)"; x$stage[is.na(x$stage)] <- "All"
  a <- stats::aggregate(usd2024 ~ country + tech + stage + type, data = x, FUN = sum)
  a$usd2024 <- a$usd2024 / length(years)
  a
}

# Country x tech fiscal totals (annual average, 2024 USD) for the bubble matrix: every stage and RD&D, plus the derived
# critical-minerals column (the POL_CRITMIN_CELLS cells plus the ledgers' "Critical minerals (other)" technology).
pol_tech_fiscal <- function(cells) {
  cm <- merge(cells, POL_CRITMIN_CELLS, by = c("tech", "stage"))
  cm2 <- cells[cells$tech == "Critical minerals (other)", , drop = FALSE]
  cmx <- rbind(cm[, names(cells)], cm2)
  if (nrow(cmx)) cmx$tech <- "Critical minerals"
  y <- rbind(cells[cells$tech %in% POL_TECHS, , drop = FALSE], cmx)
  a <- stats::aggregate(usd2024 ~ country + tech, data = y, FUN = sum)
  a
}

# Fiscal status of a country x tech pair, kept apart from the amount: unknown (no ledger for the country), zero (ledger
# exists, nothing measured in this technology over the window), positive. Negative net amounts (tax-expenditure
# revisions) are reported as zero spending with a flag.
pol_fiscal_status <- function(usd, has_ledger) {
  ifelse(!has_ledger, "unknown", ifelse(is.na(usd) | usd <= 0, "zero", "positive"))
}

# Glyph class for the 5B matrix (four categories the spec requires, never conflated):
#   no_strength   no IPS score for the row (the EU aggregate has no strength set)
#   unknown_spend strength scored, spending unknown (no ledger)
#   strong_zero   strength >= POL_STRONG and no measurable spending
#   zero_spend    strength < POL_STRONG and no measurable spending
#   bubble        strength scored and spending > 0
#   spend_only    spending measured but no strength score (EU row)
pol_glyph <- function(strength, fiscal_status, strong = POL_STRONG) {
  ifelse(is.na(strength), ifelse(fiscal_status == "positive", "spend_only", "no_strength"),
    ifelse(fiscal_status == "unknown", "unknown_spend",
      ifelse(fiscal_status == "zero", ifelse(strength >= strong, "strong_zero", "zero_spend"), "bubble")))
}

# Bubble size scale: AREA proportional to value. ggplot's scale_size_area() maps value to area with zero at zero;
# this helper gives the radius in mm for a hand-drawn legend (area ~ value).
pol_radius <- function(v, vmax, rmax) rmax * sqrt(pmax(v, 0) / vmax)

# ---- Portfolio measures (5G) -----------------------------------------------------------------------------------------

# Within-country share of strength (or spending) across technologies; NA-safe; rows sum to 1 where the total > 0.
pol_shares <- function(df, value = "strength", by = "country") {
  tot <- tapply(df[[value]], df[[by]], function(v) sum(pmax(v, 0), na.rm = TRUE))
  df$share <- pmax(df[[value]], 0) / as.numeric(tot[df[[by]]])
  df$share[!is.finite(df$share)] <- NA
  df
}

# Relative prioritisation: a cell's strength over the country's mean strength across the same cells (1 = average
# priority). Separates relative focus from absolute strength.
pol_relative <- function(df, value = "strength", by = "country") {
  m <- tapply(df[[value]], df[[by]], mean, na.rm = TRUE)
  df$relative <- df[[value]] / as.numeric(m[df[[by]]])
  df$relative[!is.finite(df$relative)] <- NA
  df
}

# Cosine similarity matrix between countries' portfolio vectors (wide: rows countries, columns technologies). `cosine`
# is the shared yir_cosine (passed in so this file stays self-contained for tests).
pol_similarity <- function(wide, cosine) {
  n <- nrow(wide); m <- matrix(NA_real_, n, n, dimnames = list(rownames(wide), rownames(wide)))
  for (i in seq_len(n)) for (j in seq_len(n)) m[i, j] <- cosine(wide[i, ], wide[j, ])
  m
}

# Concentration: HHI of shares, plus the "effective number" of technologies (1 / HHI).
pol_concentration <- function(df, value, hhi) {
  sp <- split(df[[value]], df$country)
  data.frame(country = names(sp), hhi = vapply(sp, hhi, numeric(1)), stringsAsFactors = FALSE)
}

# Spearman correlation with n, NA when fewer than 5 pairs.
pol_cor <- function(x, y, method = "spearman") {
  k <- is.finite(x) & is.finite(y)
  if (sum(k) < 5) return(c(r = NA_real_, n = sum(k)))
  c(r = suppressWarnings(stats::cor(x[k], y[k], method = method)), n = sum(k))
}
