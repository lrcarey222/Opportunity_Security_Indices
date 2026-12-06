# Industrial Policy Strength: competitive position, the second maturity axis (methodology 0.6.0;
# docs/industrial-policy-strength-methodology.md section 4). Pure functions; the context files carry the result
# (scripts/utils/ips_assign_positions.R writes it from the AIB strategic position table).

IPS_POSITION_IDS <- c("leader", "contender", "lagging", "absent", "declining")

# Position from the share of the cell leader's competitive-position score (`ratio`, 0-1), trade momentum and the
# context's technology maturity, using methodology `competitive_position$derivation`. NA ratio -> NA (not set).
ips_derive_position <- function(ratio, momentum, maturity, params) {
  d <- params$derivation
  if (!is.na(maturity) && identical(maturity, d$declining_maturity)) return("declining")
  if (is.na(ratio)) return(NA_character_)
  pos <- NA_character_
  for (b in d$bands) if (ratio >= as.numeric(b$min)) { pos <- b$position; break }
  if (identical(pos, "contender") && !is.na(momentum) && momentum < as.numeric(d$losing_momentum_below)) pos <- "lagging"
  pos
}

# The position that applies to a cell: NA when not set or when the stage is outside the axis (Deployment).
ips_cell_position <- function(ctx, onto) {
  p <- ctx$competitive_position
  na_st <- unlist(onto$methodology$competitive_position$not_applicable_stages)
  if (is.null(p) || length(p) == 0 || is.na(p) || !nzchar(p) || ctx$stage %in% na_st) return(NA_character_)
  p
}

# Basis of an instrument's maturity fit: technology, position or both (technology when not recorded).
ips_maturity_basis <- function(onto, instrument_id) {
  tb <- onto$fit_position
  if (is.null(tb)) return("technology")
  b <- tb$maturity_basis[tb$instrument_id == instrument_id]
  if (length(b) == 0 || is.na(b[1])) "technology" else b[1]
}

ips_fit_position <- function(onto, instrument_id, position) ips_fit_wide(onto$fit_position, instrument_id, position)
