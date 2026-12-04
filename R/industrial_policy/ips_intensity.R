# Industrial Policy Strength: support intensity (methodology support_intensity, since 0.9.0). Pure; depends on
# ips_ontology.R and ips_records.R.
#
#   ips_support_intensity(recs, ctx, onto)   -> list(intensity, contributions, n_mechanisms, known_value_usd)
#   ips_support_pattern(intensity, strength, onto) -> list(pattern, label)
#
# Strength asks how well the instruments in force cover what the cell still needs; a subsidy to a world-leading
# industry scores low there because it addresses little the cell needs. Intensity asks only how much active
# support reaches the cell, whatever its fit:
#
#   i(p)      = unit x reach factor x mapping confidence x coverage band x legal form x status       (0-1)
#   Intensity = 100 x (1 - prod over mechanisms m of (1 - max_{p in m} i(p)))
#
# Fit to needs, maturity, position, additionality and materiality are deliberately not used. Restrictions recorded
# as spillovers never count. Dollar values are reported (known_value_usd) but not scored: they exist for few
# records, are not split across the cells a record reaches, and are not comparable across countries.

ips_support_intensity <- function(recs, ctx, onto) {
  si <- onto$methodology$support_intensity
  sc <- onto$methodology$scales
  empty <- data.frame(policy_id = character(), mechanism = character(), reach = character(), mapping_confidence = character(),
                      coverage_factor = numeric(), legal_factor = numeric(), status_factor = numeric(), i = numeric(),
                      stringsAsFactors = FALSE)
  if (is.null(si) || !length(recs)) return(list(intensity = 0, contributions = empty, n_mechanisms = 0L, known_value_usd = NA_real_))
  num <- function(x, default) if (is.null(x)) default else as.numeric(x)
  look <- function(tab, key, default) { v <- if (is.null(key) || is.na(key)) NULL else tab[[as.character(key)]]; num(v, default) }
  rows <- lapply(recs, function(r) {
    mp <- r$mappings[r$mappings$tech == ctx$tech & r$mappings$stage == ctx$stage, , drop = FALSE]
    if (!nrow(mp)) return(NULL)
    reach_f <- ifelse(mp$reach == "indirect", num(onto$methodology$indirect_reach_factor, 0.5), 1)
    conf_f <- vapply(mp$confidence, function(k) look(si$mapping_confidence, k, num(si$unknown_factor, 0.5)), numeric(1))
    k <- which.max(reach_f * conf_f)
    inst <- ips_instrument(onto, r$instrument_archetype)
    cb <- ips_evidence(r, "coverage_band"); lf <- ips_evidence(r, "legal_form")
    cov_f <- if (is.null(cb)) num(si$unknown_factor, 0.5) else look(sc$coverage_band, cb$value, num(si$unknown_factor, 0.5))
    leg_f <- if (is.null(lf)) num(si$unknown_factor, 0.5) else look(sc$legal_form, lf$value, num(si$unknown_factor, 0.5))
    st_f <- look(si$status, r$status %||% NA_character_, num(si$unknown_factor, 0.5))
    data.frame(policy_id = r$policy_id, mechanism = if (is.null(inst)) "unknown" else inst$primary_mechanism,
               reach = mp$reach[k], mapping_confidence = mp$confidence[k], coverage_factor = cov_f, legal_factor = leg_f,
               status_factor = st_f, i = num(si$unit, 0.6) * reach_f[k] * conf_f[k] * cov_f * leg_f * st_f, stringsAsFactors = FALSE)
  })
  d <- do.call(rbind, c(list(empty), rows))
  d <- d[order(-d$i), , drop = FALSE]
  vals <- vapply(recs, function(r) { v <- r$financial_value_usd; if (is.null(v) || is.na(v)) NA_real_ else as.numeric(v) }, numeric(1))
  list(intensity = 100 * ips_noisy_or(d$i, d$mechanism), contributions = d, n_mechanisms = length(unique(d$mechanism[d$i > 0])),
       known_value_usd = if (all(is.na(vals))) NA_real_ else sum(vals, na.rm = TRUE))
}

# Read intensity against strength: heavy support that covers the remaining needs, heavy support that does not, light
# support, or none.
ips_support_pattern <- function(intensity, strength, onto) {
  si <- onto$methodology$support_intensity
  if (is.null(si) || is.null(intensity) || is.na(intensity)) return(list(pattern = NA_character_, label = NA_character_))
  s <- if (is.null(strength) || is.na(strength)) 0 else as.numeric(strength)
  th <- si$patterns$thresholds
  p <- if (intensity <= 0) "none" else if (intensity < as.numeric(th$heavy_min)) "light" else
    if (s >= as.numeric(th$matched_strength_min)) "heavy_matched" else "heavy_unmatched"
  list(pattern = p, label = si$patterns$labels[[p]])
}
