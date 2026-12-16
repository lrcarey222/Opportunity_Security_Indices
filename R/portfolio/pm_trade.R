# Portfolio allocation model: trade regimes (US duties on Chinese battery supply) -> US prices -> EV and storage deployment.
# Pure functions (no IO). Used by scripts/61_build_portfolio_battery_chain.R --trade=<regime>.
# Design and parameters: docs/portfolio/PRICE_DEPLOYMENT_DESIGN.md; research/price_deployment_parameters.csv.
#
# Price at each stage s (normal times, no cutoff), relative to the untariffed base:
#   direct_s = border pass-through x duty_s x China price_s
#   dp_s     = m_s x direct_s + (1 - m_s) x (input cost change of US/allied makers of s)
# where m_s is the share of the US market price set by Chinese supply. Inputs cascade through the BatPaC intensities:
#   pCAM and lithium -> NMC CAM; lithium -> LFP CAM; CAM and graphite (AAM) -> cells.

# Price change by stage: $/t for materials, $/kWh for cells.
pm_trade_prices <- function(tr, regime, it) {
  du <- tr$regimes[[regime]]
  if (is.null(du)) stop("unknown trade regime: ", regime, " (one of ", paste(names(tr$regimes), collapse = ", "), ")")
  pt <- tr$border_pass_through %||% 1
  cp <- tr$china_price; m <- tr$price_setting_share
  direct <- function(s) pt * as.numeric(du[[s]] %||% 0) * as.numeric(cp[[s]])
  mix <- function(s, upstream) m[[s]] * direct(s) + (1 - m[[s]]) * upstream
  li <- mix("lithium", 0)
  pcam <- mix("pcam", 0)
  camn <- mix("cam_nmc", it$pcam_t_per_t_cam * pcam + it$lce_t_per_t_cam_nmc * li)
  caml <- mix("cam_lfp", it$lce_t_per_t_cam_lfp * li)
  aam <- mix("aam", 0)
  # cells: t per GWh x $/t = $/GWh; / 1e6 = $/kWh
  celln <- mix("cells_nmc", (it$cam_nmc_t_per_gwh * camn + it$aam_t_per_gwh_nmc * aam) / 1e6)
  celll <- mix("cells_lfp", (it$cam_lfp_t_per_gwh * caml + it$aam_t_per_gwh_lfp * aam) / 1e6)
  out <- c(lithium = li, pcam = pcam, cam_nmc = camn, cam_lfp = caml, aam = aam, cells_nmc = celln, cells_lfp = celll)
  # input-cost rise of a US/allied maker of each stage (same units as the price change): moves the variable cost of US plants
  attr(out, "upstream") <- c(lithium = 0, pcam = 0, cam_nmc = it$pcam_t_per_t_cam * pcam + it$lce_t_per_t_cam_nmc * li,
                             cam_lfp = it$lce_t_per_t_cam_lfp * li, aam = 0,
                             cells_nmc = (it$cam_nmc_t_per_gwh * camn + it$aam_t_per_gwh_nmc * aam) / 1e6,
                             cells_lfp = (it$cam_lfp_t_per_gwh * caml + it$aam_t_per_gwh_lfp * aam) / 1e6)
  out
}

# Demand multiplier on EV and storage GWh for a cell price change dcell = c(ev =, storage =) in $/kWh (vs untariffed).
pm_trade_mult <- function(tr, dcell, yr) {
  e <- tr$ev; s <- tr$storage
  est <- as.numeric(s$elasticity[[yr]] %||% s$elasticity[[length(s$elasticity)]])
  c(ev = max(0.05, 1 + e$elasticity * e$pass_through * dcell[["ev"]] * e$pack_kwh / e$vehicle_price),
    storage = max(0.05, 1 + est * dcell[["storage"]] / s$turnkey_price))
}

# Deployment response and buyer cost for one year.
# The configured segment GWh are observed or projected under the anchor regime (tr$demand_anchor, e.g. today's duties), so
# demand under regime r = configured x mult(r) / mult(anchor), and the untariffed counterfactual = configured / mult(anchor).
# seg: list(ev = list(gwh, lfp_share), storage = list(gwh, lfp_share)); dp, dp_anchor: pm_trade_prices(); yr: "2030" or "2035".
# avoided: lifetime avoided Mt CO2e per GWh deployed by segment and chemistry, c(ev_nmc =, ev_lfp =, storage =).
pm_trade_deployment <- function(tr, dp, dp_anchor, seg, yr, avoided) {
  cell_dp <- function(d, lfp) (1 - lfp) * d[["cells_nmc"]] + lfp * d[["cells_lfp"]]   # $/kWh at the cell = at the pack
  lfp <- c(ev = seg$ev$lfp_share, storage = seg$storage$lfp_share)
  dcell <- c(ev = cell_dp(dp, lfp[["ev"]]), storage = cell_dp(dp, lfp[["storage"]]))
  dcell_a <- c(ev = cell_dp(dp_anchor, lfp[["ev"]]), storage = cell_dp(dp_anchor, lfp[["storage"]]))
  m <- pm_trade_mult(tr, dcell, yr); ma <- pm_trade_mult(tr, dcell_a, yr)
  cfg <- c(ev = seg$ev$gwh, storage = seg$storage$gwh)
  untariffed <- cfg / ma; after <- untariffed * m; lost <- untariffed - after
  av <- c(ev = (1 - lfp[["ev"]]) * avoided[["ev_nmc"]] + lfp[["ev"]] * avoided[["ev_lfp"]], storage = avoided[["storage"]])
  # buyer cost: price rise over untariffed on the units still bought ($/kWh x GWh = $m/yr), a Harberger triangle on the
  # forgone units, and lifetime emissions of the deployment lost (Mt per year of deployment), all against the untariffed world
  data.frame(year = as.integer(yr), segment = names(cfg), price_rise_usd_kwh = dcell, gwh_configured = cfg, gwh_untariffed = untariffed,
             gwh_after = after, demand_mult = after / cfg, gwh_lost = lost, buyer_cost_usd_m = dcell * after,
             deadweight_usd_m = (tr$harberger %||% 0.5) * dcell * lost, deployment_emissions_mt = lost * av,
             row.names = NULL, stringsAsFactors = FALSE)
}

# Annual tariff revenue ($m) on Chinese supply still imported: duty x untariffed price x volume (model units: kt or GWh).
pm_trade_revenue <- function(tr, regime, volume) {
  du <- tr$regimes[[regime]]; cp <- tr$china_price
  sum(vapply(names(volume), function(s) {
    unit <- if (grepl("^cells", s)) 1e6 else 1e3   # GWh -> kWh, kt -> t
    as.numeric(du[[s]] %||% 0) * as.numeric(cp[[s]]) * volume[[s]] * unit / 1e6
  }, numeric(1)))
}

# PV of an annual stream known in 2030 and 2035: flat before 2030, linear between, flat after, over pv$first_year..last_year, discounted to base_year.
pm_trade_pv <- function(a30, a35, pv) {
  yrs <- seq(pv$first_year, pv$last_year)
  v <- ifelse(yrs <= 2030, a30, ifelse(yrs <= 2035, a30 + (a35 - a30) * (yrs - 2030) / 5, a35))
  sum(v * (1 + pv$discount)^-(yrs - pv$base_year))
}
