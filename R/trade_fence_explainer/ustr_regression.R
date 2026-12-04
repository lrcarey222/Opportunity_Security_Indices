# Is the 25 November 2026 USTR proposal (R/trade_fence_explainer/ustr_proposal.R) a structural change in what explains
# US tariffs? Pure helpers for scripts/trade_fence_explainer/17_ustr_regression.R: the variance of the supplier x cell
# tariff index split between products and suppliers under the Dec 4 statutory regime, the proposal and the increment
# between them, and the inputs of a small model of the increment. Tables in, tables out; no IO. Builds on
# R/trade_fence_explainer/tri_regression.R (tfe_dyad_tri(), tfe_cv3(), tfe_group_boot()).

# Supplier-level USTR variables of each policy unit (EU members as "EU"). econ: ustr_301_excess_capacity_2026-11-25.csv;
# rationale: ustr_third_country_china_rationale.csv. ustr_target: an affirmative determination with a proposed action;
# ustr_rate: the notice's base ("up to") rate in percent, 0 for units not targeted; ustr_framework: the base rate is "net
# of MFN rates and existing Section 301 tariffs" (total = max(rate, MFN + 301), the framework-agreement treatment);
# ustr_nme_fdi: the notice cites imports of inputs or FDI from non-market economies (China).
tfe_ustr_unit_vars <- function(units, econ, rationale) {
  econ <- econ[!is.na(suppressWarnings(as.numeric(econ$rate_base_pct))), , drop = FALSE]   # rows with a proposed action
  k <- match(units, econ$economy_code)
  rate <- suppressWarnings(as.numeric(econ$rate_base_pct[k]))
  rk <- match(units, rationale$economy_code)
  tf <- function(x) toupper(as.character(x)) %in% c("TRUE", "T", "1")
  data.frame(unit = units,
             ustr_target = as.integer(!is.na(k)),
             ustr_rate = ifelse(is.na(k), 0, rate),
             ustr_framework = as.integer(!is.na(k) & econ$rule_base[k] %in% "mfn_301"),
             ustr_nme_fdi = as.integer(!is.na(rk) & (tf(rationale$nme_fdi_cited[rk]) | tf(rationale$nme_inputs_cited[rk]))),
             stringsAsFactors = FALSE)
}

# Weighted R-squared of `rhs` (fixest syntax, fixed effects after "|") for outcome `y`.
tfe_wr2 <- function(s, y, rhs, weights = "unique_share") {
  f <- stats::as.formula(paste(y, "~", rhs))
  unname(fixest::r2(fixest::feols(f, data = s, weights = s[[weights]], notes = FALSE, warn = FALSE), "r2"))
}

# Weighted variance.
tfe_wvar <- function(x, w) { m <- sum(w * x) / sum(w); sum(w * (x - m)^2) / sum(w) }

# Variance decomposition of one outcome, long format (outcome, component, measure, value):
# - r2: weighted R-squared of product (technology x stage cell) fixed effects alone, supplier (policy unit) fixed
#   effects alone, country (iso3) fixed effects alone, both (unit + cell), and each alternative supplier-level block
#   alone and with cell fixed effects;
# - shapley_r2 / shapley_share: the two-player Shapley split of the both-fixed-effects R-squared between product and
#   supplier, and each player's share of it (the "product-driven" and "country-driven" shares);
# - partial_r2_within_cells: the share of the within-cell variance that the supplier term accounts for;
# - share_of_supplier_gain: the part of what supplier fixed effects add over cells that the block captures (1 = the
#   block is as good as a dummy per policy unit).
# blocks: named list of supplier-level right-hand sides (e.g. list(`supplier grouping` = "group")).
tfe_ustr_variance_decomp <- function(s, y, blocks = list(), weights = "unique_share", supplier = "unit") {
  r_cell <- tfe_wr2(s, y, "1 | cell", weights)
  r_sup <- tfe_wr2(s, y, paste("1 |", supplier), weights)
  r_iso <- tfe_wr2(s, y, "1 | iso3", weights)
  r_both <- tfe_wr2(s, y, paste("1 |", supplier, "+ cell"), weights)
  sh_cell <- 0.5 * r_cell + 0.5 * (r_both - r_sup)
  sh_sup <- 0.5 * r_sup + 0.5 * (r_both - r_cell)
  row <- function(component, measure, value) data.frame(outcome = y, component = component, measure = measure, value = value, stringsAsFactors = FALSE)
  out <- list(row("product (technology x stage cell) fixed effects", "r2", r_cell),
              row("supplier (policy unit) fixed effects", "r2", r_sup),
              row("supplier (country, iso3) fixed effects", "r2", r_iso),
              row("product + supplier fixed effects", "r2", r_both),
              row("product", "shapley_r2", sh_cell), row("supplier", "shapley_r2", sh_sup),
              row("product", "shapley_share", if (r_both > 0) sh_cell / r_both else NA_real_),
              row("supplier", "shapley_share", if (r_both > 0) sh_sup / r_both else NA_real_),
              row("supplier (policy unit) fixed effects", "partial_r2_within_cells", if (r_cell < 1) (r_both - r_cell) / (1 - r_cell) else NA_real_),
              row("weighted variance", "variance", tfe_wvar(s[[y]], s[[weights]])),
              row("weighted mean", "mean", sum(s[[weights]] * s[[y]]) / sum(s[[weights]])))
  for (b in names(blocks)) {
    r_b <- tfe_wr2(s, y, blocks[[b]], weights)
    r_bc <- tfe_wr2(s, y, paste(blocks[[b]], "| cell"), weights)
    out <- c(out, list(row(b, "r2", r_b), row(paste(b, "+ product fixed effects"), "r2", r_bc),
                       row(b, "partial_r2_within_cells", if (r_cell < 1) (r_bc - r_cell) / (1 - r_cell) else NA_real_),
                       row(b, "share_of_supplier_gain", if (r_both > r_cell) (r_bc - r_cell) / (r_both - r_cell) else NA_real_)))
  }
  do.call(rbind, out)
}

# Covariance split of the proposal level B = A + C: shares of var(B) from var(A), var(C) and 2 cov(A, C) (weighted).
tfe_ustr_level_split <- function(a, c, w) {
  vb <- tfe_wvar(a + c, w)
  ma <- sum(w * a) / sum(w); mc <- sum(w * c) / sum(w)
  cv <- sum(w * (a - ma) * (c - mc)) / sum(w)
  data.frame(component = c("var(A)", "var(C)", "2 cov(A, C)"), value = c(tfe_wvar(a, w), tfe_wvar(c, w), 2 * cv),
             share_of_var_B = c(tfe_wvar(a, w), tfe_wvar(c, w), 2 * cv) / vb, stringsAsFactors = FALSE)
}

# One model of the increment: cell fixed effects (M3) plus supplier-level and dyad regressors `vars`; every term's
# estimate with its cluster-jackknife (CV3) standard error by policy unit, a t test with G - 1 degrees of freedom and
# the wild cluster restricted bootstrap p-value (Webb weights, B draws). Also the model's R-squared and within R-squared.
tfe_ustr_increment_model <- function(s, y, vars, model_id, weights = "unique_share", B = 9999, note = "") {
  cv <- tfe_cv3(s, y, vars, vars, "M3", weights = weights)
  df <- cv$clusters - 1
  pb <- vapply(cv$term, function(v) tfe_group_boot(s, y, vars, v, "M3", B, weights)$p_boot, numeric(1))
  m <- fixest::feols(stats::as.formula(paste(y, "~", paste(vars, collapse = " + "), "| cell")), data = s, weights = s[[weights]],
                     notes = FALSE, warn = FALSE)
  data.frame(model = model_id, outcome = y, term = cv$term, estimate = cv$estimate, se_cv3 = cv$se_cv3, df = df,
             p_cv3 = 2 * stats::pt(-abs(cv$estimate / cv$se_cv3), df), p_wcr_boot = unname(pb), n = nrow(s), clusters = cv$clusters,
             r2 = unname(fixest::r2(m, "r2")), within_r2 = unname(fixest::r2(m, "wr2")), note = note, stringsAsFactors = FALSE)
}
