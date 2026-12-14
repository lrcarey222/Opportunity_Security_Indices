# What explains US tariffs on electro-industrial goods? Regression of the Trade Restrictiveness Index of each
# supplier x cell (dyad) on six groups of candidate explanations (outputs/trade_fence_explainer/regression/
# ANALYSIS_PLAN.md). Pure functions: tables in, tables and fitted models out; scripts/trade_fence_explainer/
# 10_tri_regression.R does the IO.

TFE_REG_GROUPS <- c(geopolitics = "1 Geopolitical conflict", vulnerability = "2 Supply-chain vulnerability",
                    competition = "3 Industrial competition", access_deploy = "4 Market access and deployment",
                    balance = "5 Balance of trade", leverage = "6 Political leverage (investment)")

# TRI of each partner x cell for several tariff columns (percent), with 2024 import weights. A line with no rate
# (`absent`) is left out, as in tri_by_cell(). `goods`: hs6, iso3, w, s232 and the tau columns; `cells`: tech, stage,
# hs6. Also the import-weighted mean rate, the TRI without Section 232 lines, weight coverage and the 232 share.
tfe_dyad_tri <- function(goods, cells, partners, taus = c(tri = "tau_collected")) {
  g <- merge(goods[goods$iso3 %in% partners, , drop = FALSE], unique(cells[c("tech", "stage", "hs6")]), by = "hs6")
  key <- paste(g$iso3, g$tech, g$stage, sep = "|")
  out <- lapply(split(seq_len(nrow(g)), key), function(i) {
    d <- g[i, , drop = FALSE]
    r <- data.frame(iso3 = d$iso3[1], tech = d$tech[1], stage = d$stage[1], imports_2024 = sum(d$w), n_lines = nrow(d),
                    s232_weight_share = sum(d$w[d$s232 != "none"]) / sum(d$w), stringsAsFactors = FALSE)
    for (nm in names(taus)) {
      t <- d[[taus[[nm]]]]
      ok <- !is.na(t)
      r[[nm]] <- if (any(ok)) sqrt(sum(d$w[ok] * t[ok]^2) / sum(d$w[ok])) else NA_real_
      r[[paste0("mean_", nm)]] <- if (any(ok)) sum(d$w[ok] * t[ok]) / sum(d$w[ok]) else NA_real_
      r[[paste0("coverage_", nm)]] <- sum(d$w[ok]) / sum(d$w)
      ok2 <- ok & d$s232 == "none"
      r[[paste0(nm, "_excl232")]] <- if (any(ok2)) sqrt(sum(d$w[ok2] * t[ok2]^2) / sum(d$w[ok2])) else NA_real_
    }
    r
  })
  out <- do.call(rbind, out)
  rownames(out) <- NULL
  out
}

# Statutory rate of each line (percent): the line's 2024 rate (`tau_base`) plus the Trade War Tracker engine's added
# duty for the line's engine partner and HS10 code on a date (`added`: named vector keyed "<engine code> <hs10>"; EU
# members take the EU bloc's code). Lines the engine does not price are NA.
tfe_statutory_tau <- function(tau_base, key, added) {
  a <- unname(added[key])
  tau_base + a
}

# Share of each dyad's 2024 imports that is its own: a line whose HS6 code sits in k cells counts 1/k in each, so the
# dyads that share lines carry them once between them. Used as regression weights. `goods`: hs6, iso3, w.
tfe_dyad_unique_share <- function(goods, cells, partners) {
  cc <- unique(cells[c("tech", "stage", "hs6")])
  k <- table(cc$hs6)
  g <- merge(goods[goods$iso3 %in% partners, c("hs6", "iso3", "w")], cc, by = "hs6")
  g$wk <- g$w / as.numeric(k[g$hs6])
  a <- stats::aggregate(cbind(w, wk) ~ iso3 + tech + stage, data = g, FUN = sum)
  data.frame(iso3 = a$iso3, tech = a$tech, stage = a$stage, unique_share = a$wk / a$w, stringsAsFactors = FALSE)
}

# The April 2025 reciprocal-tariff rule as announced: max(10, 50 * (M - X) / M), percent, from US goods imports M (FOB)
# and exports X with the partner.
tfe_reciprocal_rule <- function(m, x) pmax(10, 50 * (m - x) / m)

# Competitive position without the 2025 export momentum: the mean of the engine's family scores with the structural
# export family in place of the blended one (sp_cp_blend_momentum() in R/strategic_position/trade_momentum.R).
tfe_cp_static <- function(P, families = c("cp_export_position_structural", "cp_production_position", "cp_manufacturing_capacity",
                                          "cp_investment_position", "cp_cost_position", "cp_resource_endowment", "cp_deployment_scale")) {
  m <- as.matrix(P[intersect(families, names(P))])
  out <- rowMeans(m, na.rm = TRUE)
  out[rowSums(!is.na(m)) == 0 | is.na(P$competitive_position_score)] <- NA_real_
  out
}

# Structure of US imports in each cell (all suppliers, the residual counted as one): imports, supplier HHI and the
# coercive-supplier share; and each partner's share of the cell. `goods`: hs6, iso3, w, group.
tfe_cell_imports <- function(goods, cells) {
  g <- merge(goods, unique(cells[c("tech", "stage", "hs6")]), by = "hs6")
  a <- stats::aggregate(w ~ tech + stage + iso3 + group, data = g, FUN = sum)
  tot <- stats::aggregate(w ~ tech + stage, data = a, FUN = sum)
  a$share <- a$w / tot$w[match(paste(a$tech, a$stage), paste(tot$tech, tot$stage))]
  cell <- do.call(rbind, lapply(split(a, paste(a$tech, a$stage)), function(x) data.frame(
    tech = x$tech[1], stage = x$stage[1], cell_imports_2024 = sum(x$w), cell_hhi = sum(x$share^2),
    cell_coercive_share = sum(x$share[x$group %in% "Coercive"]), stringsAsFactors = FALSE)))
  list(cell = cell, dyad = data.frame(iso3 = a$iso3, tech = a$tech, stage = a$stage, partner_share = a$share, stringsAsFactors = FALSE))
}

# US balance with each partner in each cell from Comtrade rows (partner iso3, hs6, flow X/M, value): imports, exports
# and the deficit share (M - X) / (M + X), in [-1, 1], positive for a US deficit.
tfe_dyad_balance <- function(ct, cells) {
  g <- merge(ct, unique(cells[c("tech", "stage", "hs6")]), by = "hs6")
  m <- stats::aggregate(value ~ iso3 + tech + stage + flow, data = g, FUN = sum)
  w <- stats::reshape(m, idvar = c("iso3", "tech", "stage"), timevar = "flow", direction = "wide")
  names(w) <- sub("^value[.]", "", names(w))
  for (f in c("M", "X")) if (!f %in% names(w)) w[[f]] <- 0
  w$M[is.na(w$M)] <- 0; w$X[is.na(w$X)] <- 0
  data.frame(iso3 = w$iso3, tech = w$tech, stage = w$stage, ct_imports = w$M, ct_exports = w$X,
             dyad_deficit_share = ifelse(w$M + w$X > 0, (w$M - w$X) / (w$M + w$X), NA_real_), stringsAsFactors = FALSE)
}

tfe_z <- function(x) { s <- stats::sd(x, na.rm = TRUE); if (is.na(s) || s == 0) x * 0 else (x - mean(x, na.rm = TRUE)) / s }

# One-way cluster-robust (CR1) covariance of OLS coefficients from a model matrix.
tfe_vcov_cl <- function(X, e, cl) {
  XtX_inv <- solve(crossprod(X))
  G <- length(unique(cl)); n <- nrow(X); k <- ncol(X)
  S <- rowsum(X * e, cl)
  adj <- G / (G - 1) * (n - 1) / (n - k)
  adj * XtX_inv %*% crossprod(S) %*% XtX_inv
}

# Wild cluster restricted bootstrap of the joint Wald test that the coefficients on `test` are zero (Roodman et al.
# 2019): the restricted model (without `test`) generates the bootstrap samples, residuals are multiplied by Webb
# six-point weights drawn per cluster, and the Wald statistic uses the CR1 covariance. `X`: full model matrix with
# named columns (intercept included); `y`; `cl`: cluster ids. Returns the statistic, the bootstrap p-value
# (1 + #{W* >= W}) / (B + 1), B and the draws. The projections are computed once; the caller's random-number state is
# restored on exit.
tfe_wcr_boot <- function(y, X, test, cl, B = 1999, seed = 20261112, weights = NULL) {
  if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
    old <- get(".Random.seed", envir = globalenv()); on.exit(assign(".Random.seed", old, envir = globalenv()))
  }
  set.seed(seed)
  if (!is.null(weights)) { sw <- sqrt(weights); y <- y * sw; X <- X * sw }   # WLS as OLS on the rescaled data
  R <- X[, setdiff(colnames(X), test), drop = FALSE]
  fit_r <- stats::lm.fit(R, y)
  yhat_r <- y - fit_r$residuals; u_r <- fit_r$residuals
  XtX_inv <- solve(crossprod(X)); A <- XtX_inv %*% t(X)
  it <- match(test, colnames(X)); Pt <- XtX_inv[, it, drop = FALSE]
  G <- length(unique(cl)); n <- nrow(X); k <- ncol(X); adj <- G / (G - 1) * (n - 1) / (n - k)
  wald <- function(yy) {
    b <- A %*% yy; e <- as.numeric(yy - X %*% b)
    M <- rowsum(X * e, cl) %*% Pt
    V <- adj * crossprod(M); bt <- b[it]
    as.numeric(t(bt) %*% solve(V, bt))
  }
  w0 <- wald(y)
  cls <- unique(cl); idx <- match(cl, cls)
  webb <- c(-sqrt(1.5), -1, -sqrt(0.5), sqrt(0.5), 1, sqrt(1.5))
  ws <- vapply(seq_len(B), function(b) {
    v <- sample(webb, length(cls), replace = TRUE)
    wald(yhat_r + u_r * v[idx])
  }, numeric(1))
  list(stat = w0, p_boot = mean(c(ws, w0) >= w0), B = B, clusters = length(cls), draws = ws)
}

# Shapley decomposition of R-squared across groups of regressors, with `controls` in every model. `groups`: named
# list of variable-name vectors. Returns each group's Shapley value and its share of the explained part.
tfe_shapley_r2 <- function(df, y, groups, controls = character(), weights = NULL) {
  gn <- names(groups); G <- length(gn)
  r2 <- function(S) {
    v <- c(controls, unlist(groups[S], use.names = FALSE))
    f <- if (length(v)) stats::reformulate(v, y) else stats::as.formula(paste(y, "~ 1"))
    summary(stats::lm(f, data = df, weights = weights))$r.squared
  }
  subsets <- lapply(0:(2^G - 1), function(m) gn[bitwAnd(m, 2^(0:(G - 1))) > 0])
  vals <- vapply(subsets, r2, numeric(1))
  kf <- function(s) paste0("S|", paste(sort(s), collapse = "+"))   # "S|" so the empty subset has a usable name
  names(vals) <- vapply(subsets, kf, character(1))
  sh <- vapply(gn, function(g) {
    tot <- 0
    for (s in subsets[!vapply(subsets, function(s) g %in% s, logical(1))]) {
      k <- length(s)
      wgt <- factorial(k) * factorial(G - k - 1) / factorial(G)
      tot <- tot + wgt * (vals[[kf(c(s, g))]] - vals[[kf(s)]])
    }
    tot
  }, numeric(1))
  base <- vals[[kf(character())]]
  full <- vals[[kf(gn)]]
  data.frame(group = gn, shapley_r2 = sh, share_of_explained = sh / (full - base), r2_controls_only = base, r2_full = full,
             stringsAsFactors = FALSE)
}

# The level at which each candidate variable varies: partner (policy unit), country (varies within the EU unit), cell
# (tech x stage), tech, partner_tech (supplier x technology) or dyad (partner x cell). Decides which fixed-effects model identifies it, the
# level at which it is standardized and the cluster dimension of its tests.
TFE_REG_LEVEL <- c(geo_distance = "partner", geo_distance_fp2024 = "partner", geo_distance_fp2025 = "partner", geo_distance_country = "country",
                   coercive = "partner", china = "partner", need = "cell", need_2026 = "cell", cell_hhi = "cell", cell_coercive_share = "cell",
                   partner_share = "dyad", siv = "cell", cp_us = "cell", cp_us_engine = "cell", cp_partner = "dyad", cp_partner_engine = "dyad",
                   mkt_access = "partner", mkt_access_manuf = "partner", mkt_access_simple = "partner", mkt_tariff = "partner",
                   mfn_simple = "partner", deploy_need = "tech", deploy_demand = "tech", rule_rate = "partner", unit_deficit_share = "partner",
                   dyad_deficit_share = "dyad", log_pledge = "partner", log_pledge_linked = "partner", deal = "partner",
                   log_fdi_unit = "partner", log_fdi_unit_immediate = "partner", log_fdi_country = "country", asinh_fdi_unit = "partner",
                   log_cmfdi_projects = "partner_tech", log_cmfdi_projects_all = "partner_tech", log_unit_trade = "partner", fta = "partner",
                   log_dyad_imports = "dyad", cmfdi_tech_covered = "tech", s232_weight_share = "dyad", stage = "cell",
                   country_deficit_share = "country", log_country_trade = "country",
                   fdi_rank = "partner", log_gdp_pc = "partner", tier10 = "partner", capped = "partner", mkt_access_wits = "partner")
tfe_level <- function(v, level = TFE_REG_LEVEL) { l <- unname(level[v]); l[is.na(l)] <- "dyad"; l }

# Standardization fixed once, at each variable's own level: a supplier variable's mean and s.d. over policy units (each
# counted once, not once per dyad), a cell variable's over cells, a technology variable's over technologies.
tfe_z_params <- function(s, vars, level = TFE_REG_LEVEL) {
  lapply(stats::setNames(vars, vars), function(v) {
    key <- switch(tfe_level(v, level), partner = s$unit, country = s$iso3, cell = s$cell, tech = s$tech, partner_tech = paste(s$iso3, s$tech),
                  seq_len(nrow(s)))
    x <- s[[v]][!duplicated(key)]
    c(mean = mean(x, na.rm = TRUE), sd = stats::sd(x, na.rm = TRUE))
  })
}
tfe_apply_z <- function(s, params) {
  for (v in intersect(names(params), names(s))) {
    p <- params[[v]]
    s[[v]] <- if (is.na(p[["sd"]]) || p[["sd"]] == 0) s[[v]] * 0 else (s[[v]] - p[["mean"]]) / p[["sd"]]
  }
  s
}

# Estimation frame: the in-sample dyads with `vars` present, minus the partners in `drop`, standardized with fixed
# `zparams` (tfe_z_params() on the main frame); stage as a factor.
tfe_reg_frame <- function(d, vars, zparams = list(), drop = character()) {
  s <- d[d$in_sample & !d$iso3 %in% drop, , drop = FALSE]
  s <- s[stats::complete.cases(s[intersect(vars, names(s))]), , drop = FALSE]
  s <- tfe_apply_z(s, zparams)
  s$stage <- factor(s$stage)
  s
}

# Regressors each model identifies. M1 none dropped (with stage); M2 supplier fixed effects: cell, technology and dyad
# variables (with stage); M3 cell fixed effects: supplier, supplier x technology and dyad variables; M4 both: dyad.
tfe_model_vars <- function(vars, model, level = TFE_REG_LEVEL) {
  lv <- tfe_level(vars, level)
  switch(model, M1 = c(vars, "stage"), M2 = c(vars[lv %in% c("cell", "tech", "dyad")], "stage"),
         M3 = vars[lv %in% c("partner", "country", "partner_tech", "dyad")], M4 = vars[lv %in% "dyad"])
}
TFE_MODEL_FE <- c(M1 = "", M2 = "iso3", M3 = "cell", M4 = "iso3 + cell")

# The four models of one specification (fixest; analytic standard errors one-way by policy unit, reported only).
tfe_reg_models <- function(s, y, vars, cluster = ~ unit, weights = NULL, level = TFE_REG_LEVEL) {
  lapply(stats::setNames(names(TFE_MODEL_FE), names(TFE_MODEL_FE)), function(m) {
    v <- tfe_model_vars(vars, m, level)
    f <- stats::as.formula(paste(y, "~", paste(v, collapse = " + "), if (nzchar(TFE_MODEL_FE[[m]])) paste("|", TFE_MODEL_FE[[m]]) else ""))
    fixest::feols(f, data = s, cluster = cluster, weights = weights, notes = FALSE, warn = FALSE)
  })
}

# Model matrix of a model with its fixed effects as dummies, collinear columns dropped (for the bootstrap, the
# jackknife, randomization inference and leverage).
tfe_model_matrix <- function(s, y, vars, model, level = TFE_REG_LEVEL) {
  fe <- switch(model, M1 = NULL, M2 = "factor(iso3)", M3 = "factor(cell)", M4 = c("factor(iso3)", "factor(cell)"))
  X <- stats::model.matrix(stats::reformulate(c(tfe_model_vars(vars, model, level), fe), y), data = s)
  X <- X[, colSums(abs(X)) > 0, drop = FALSE]
  q <- qr(X)
  X[, sort(q$pivot[seq_len(q$rank)]), drop = FALSE]
}
tfe_sqrt_w <- function(s, weights) if (is.null(weights)) rep(1, nrow(s)) else sqrt(s[[weights]])

# Joint Wald test of each group in a fixest model, over the group's variables the model identifies: F(df1, G - 1),
# G the cluster count. Analytic; reported, not used for verdicts (it over-rejects in this design).
tfe_group_tests <- function(m, groups) {
  dft <- fixest::degrees_freedom(m, "t")
  do.call(rbind, lapply(names(groups), function(g) {
    v <- intersect(groups[[g]], names(stats::coef(m)))
    if (!length(v)) return(data.frame(group = g, vars = "", wald_f = NA_real_, df1 = 0L, df2 = dft, p = NA_real_, stringsAsFactors = FALSE))
    b <- stats::coef(m)[v]; V <- stats::vcov(m)[v, v, drop = FALSE]
    f <- as.numeric(t(b) %*% solve(V, b)) / length(v)
    data.frame(group = g, vars = paste(v, collapse = "+"), wald_f = f, df1 = length(v), df2 = dft,
               p = stats::pf(f, length(v), dft, lower.tail = FALSE), stringsAsFactors = FALSE)
  }))
}

# Coefficient table of a list of fixest models, with each term's group (`groups`, else "control").
tfe_model_coefs <- function(models, groups) {
  do.call(rbind, lapply(names(models), function(mn) {
    ct <- fixest::coeftable(models[[mn]])
    data.frame(model = mn, term = rownames(ct), estimate = ct[, 1], se = ct[, 2], t = ct[, 3], p = ct[, 4],
               group = vapply(rownames(ct), function(v) { g <- names(groups)[vapply(groups, function(x) v %in% x, logical(1))]
                 if (length(g)) g[1] else "control" }, character(1)),
               n = stats::nobs(models[[mn]]), r2 = unname(fixest::r2(models[[mn]], "r2")), row.names = NULL, stringsAsFactors = FALSE)
  }))
}

# Wild cluster restricted bootstrap of a group in the model that identifies it, clustered by `cl_var` (policy unit by
# default). Returns the p-value, the observed statistic and the bootstrap statistics (common draws across tests with
# the same clusters and seed).
tfe_group_boot <- function(s, y, vars, test, model, B = 9999, weights = NULL, cl_var = "unit", level = TFE_REG_LEVEL) {
  X <- tfe_model_matrix(s, y, vars, model, level)
  test <- intersect(test, colnames(X))
  if (!length(test)) return(list(p_boot = NA_real_, clusters = NA_integer_, test = "", stat = NA_real_))
  w <- if (is.null(weights)) NULL else s[[weights]]
  b <- tfe_wcr_boot(s[[y]], X, test, s[[cl_var]], B, weights = w)
  list(p_boot = b$p_boot, clusters = b$clusters, test = paste(test, collapse = "+"), stat = b$stat, draws = b$draws)
}

# Cluster jackknife (CV3) standard errors of `test` coefficients (MacKinnon, Nielsen and Webb 2023): the model is
# re-estimated leaving out each cluster in turn; V = (G - 1) / G * sum (b_g - b)(b_g - b)'.
tfe_cv3 <- function(s, y, vars, test, model, cl_var = "unit", weights = NULL, level = TFE_REG_LEVEL) {
  X <- tfe_model_matrix(s, y, vars, model, level)
  test <- intersect(test, colnames(X))
  sw <- tfe_sqrt_w(s, weights); Xw <- X * sw; yw <- s[[y]] * sw
  b <- stats::lm.fit(Xw, yw)$coefficients[test]
  cl <- s[[cl_var]]; g <- unique(cl)
  bg <- t(vapply(g, function(k) { i <- cl != k; stats::lm.fit(Xw[i, , drop = FALSE], yw[i])$coefficients[test] }, numeric(length(test))))
  if (length(test) == 1) bg <- matrix(bg, ncol = 1)
  dev <- sweep(bg, 2, b)
  V <- (length(g) - 1) / length(g) * crossprod(dev[stats::complete.cases(dev), , drop = FALSE])
  data.frame(term = test, estimate = unname(b), se_cv3 = sqrt(diag(V)), clusters = length(g), stringsAsFactors = FALSE)
}

# Randomization inference for a supplier-level variable: its policy-unit values are reassigned across units (all
# assignments of the treated units when the variable is binary and they number at most `exact_max`, else R random
# permutations); the statistic is the CR1 t (by unit) and the coefficient, computed by Frisch-Waugh-Lovell.
tfe_ri_unit <- function(s, y, vars, test, model = "M3", R = 9999, weights = NULL, exact_max = 20000, seed = 20261112, level = TFE_REG_LEVEL) {
  X <- tfe_model_matrix(s, y, vars, model, level)
  if (!test %in% colnames(X)) return(list(p_t = NA_real_, p_b = NA_real_, n_perm = 0L, exact = NA, treated = NA_integer_))
  sw <- tfe_sqrt_w(s, weights)
  Z <- X[, setdiff(colnames(X), test), drop = FALSE] * sw
  qz <- qr(Z); ey <- qr.resid(qz, s[[y]] * sw)
  units <- unique(s$unit); idx <- match(s$unit, units)
  within <- tapply(s[[test]], s$unit, function(x) diff(range(x)))
  if (any(within > 1e-9)) return(list(b = NA_real_, t = NA_real_, p_t = NA_real_, p_b = NA_real_, n_perm = 0L, exact = NA,
                                      treated = NA_integer_, note = "varies within a policy unit: not permuted"))
  uv <- vapply(units, function(u) s[[test]][s$unit == u][1], numeric(1))
  G <- length(units)
  stat <- function(xu) {
    ex <- qr.resid(qz, xu[idx] * sw)
    sxx <- sum(ex^2); b <- sum(ex * ey) / sxx; e <- ey - b * ex
    se <- sqrt(G / (G - 1) * sum(rowsum(ex * e, s$unit)^2)) / sxx
    c(b = b, t = b / se)
  }
  obs <- stat(uv)
  vals <- sort(unique(uv)); binary <- length(vals) == 2; k <- if (binary) sum(uv == vals[2]) else NA_integer_
  exact <- binary && choose(G, k) <= exact_max
  if (exact) {
    cmb <- utils::combn(G, k)
    perm <- apply(cmb, 2, function(j) { x <- rep(vals[1], G); x[j] <- vals[2]; stat(x) })
  } else {
    if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) { old <- get(".Random.seed", envir = globalenv())
      on.exit(assign(".Random.seed", old, envir = globalenv())) }
    set.seed(seed)
    perm <- cbind(obs, vapply(seq_len(R), function(r) stat(sample(uv)), numeric(2)))
  }
  list(b = obs[["b"]], t = obs[["t"]], p_t = mean(abs(perm["t", ]) >= abs(obs[["t"]]) - 1e-12),
       p_b = mean(abs(perm["b", ]) >= abs(obs[["b"]]) - 1e-12), n_perm = ncol(perm), exact = exact, treated = k)
}

# Partial leverage of each policy unit on a coefficient: the unit's share of the sum of squares of the variable after
# partialling out the other regressors and fixed effects (Frisch-Waugh-Lovell). Sorted, largest first.
tfe_partial_leverage <- function(s, y, vars, test, model = "M3", weights = NULL, by = "unit", level = TFE_REG_LEVEL) {
  X <- tfe_model_matrix(s, y, vars, model, level)
  if (!test %in% colnames(X)) return(stats::setNames(numeric(0), character(0)))
  sw <- tfe_sqrt_w(s, weights)
  ex <- qr.resid(qr(X[, setdiff(colnames(X), test), drop = FALSE] * sw), X[, test] * sw)
  sort(tapply(ex^2, s[[by]], sum) / sum(ex^2), decreasing = TRUE)
}

# Permutation test of a group of cell-level variables in a regression across cells. The statistic is the HC3 Wald
# statistic of the test variables (studentized, so the test stays valid when cells differ in precision and their
# residuals are not exchangeable; DiCiccio and Romano 2017), in a regression weighted by `weights` (each cell's
# precision). Freedman-Lane: the reduced model's residuals are permuted across cells. With `block` (a variable constant
# within blocks, e.g. technology), the test variables' block values are permuted across blocks instead. Returns the
# statistic, the p-value and the coefficients with HC3 standard errors.
tfe_perm_test <- function(df, y, test, others = character(), R = 9999, block = NULL, seed = 20261112, weights = NULL) {
  if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) { old <- get(".Random.seed", envir = globalenv())
    on.exit(assign(".Random.seed", old, envir = globalenv())) }
  set.seed(seed)
  yv <- df[[y]]; sw <- if (is.null(weights)) rep(1, nrow(df)) else sqrt(df[[weights]])
  mm <- function(d, v) stats::model.matrix(if (length(v)) stats::reformulate(v, y) else stats::as.formula(paste(y, "~ 1")), data = d)
  Xr <- mm(df, others) * sw
  wald <- function(yy, XF) {
    XF <- XF * sw; yw <- yy * sw
    XtXi <- solve(crossprod(XF)); b <- XtXi %*% crossprod(XF, yw); e <- as.numeric(yw - XF %*% b)
    h <- rowSums((XF %*% XtXi) * XF)
    V <- XtXi %*% crossprod(XF * (e / (1 - h))) %*% XtXi
    it <- match(test, colnames(XF)); bt <- b[it]
    as.numeric(t(bt) %*% solve(V[it, it, drop = FALSE], bt))
  }
  Xf <- mm(df, c(others, test))
  W0 <- wald(yv, Xf)
  if (is.null(block)) {
    fr <- stats::lm.fit(Xr, yv * sw); fit <- (yv * sw - fr$residuals) / sw; res <- fr$residuals / sw
    Ws <- vapply(seq_len(R), function(r) wald(fit + res[sample(length(yv))], Xf), numeric(1))
  } else {
    bl <- df[[block]]; ub <- unique(bl)
    Ws <- vapply(seq_len(R), function(r) {
      pb <- stats::setNames(sample(ub), ub); d2 <- df
      for (v in test) { bv <- stats::setNames(df[[v]][match(ub, bl)], ub); d2[[v]] <- unname(bv[pb[bl]]) }
      wald(yv, mm(d2, c(others, test)))
    }, numeric(1))
  }
  m <- stats::lm(stats::reformulate(c(others, test), y), data = df, weights = if (is.null(weights)) NULL else df[[weights]])
  V <- sandwich::vcovHC(m, "HC3"); b <- stats::coef(m)[test]; se <- sqrt(diag(V))[test]
  list(F = W0, p = (1 + sum(Ws >= W0)) / (R + 1), R = R, n = nrow(df),
       coefs = data.frame(term = test, estimate = unname(b), se_hc3 = unname(se), stringsAsFactors = FALSE))
}

# Monte Carlo standard error of a bootstrap or permutation p-value from B draws.
tfe_mc_se <- function(p, B) sqrt(p * (1 - p) / B)

# Minimum detectable effect at 5% two-sided and 80% power, from a standard error and degrees of freedom.
tfe_mde <- function(se, df) (stats::qt(0.975, df) + stats::qt(0.8, df)) * se

# Verdict under the R1 rule (ANALYSIS_PLAN.md, "Revision R1"). `p`: the primary p-value; `p_holm`: Holm-adjusted across
# the seven explanations; `sign_ok`: TRUE, FALSE or NA (NA where either sign was hypothesised counts as consistent);
# `stable`: TRUE when the sign holds with p < 0.10 without China and without the most influential unit(s).
tfe_reg_verdict <- function(p, p_holm, sign_ok, stable) {
  ok <- is.na(sign_ok) | sign_ok
  supported <- !is.na(p_holm) & p_holm < 0.05 & ok & stable %in% TRUE
  suggestive <- !supported & !is.na(p) & p < 0.05
  v <- ifelse(supported, "Supported", ifelse(suggestive, "Suggestive", "Not detected"))
  opp <- sign_ok %in% FALSE & !is.na(p) & p < 0.10
  v[opp] <- paste0(v[opp], " (opposite sign)")
  v
}

# Two-step decomposition: the supplier and cell premia of a two-way fixed-effects model of the dyad TRI (the supplier's
# tariff level net of its product mix, and the cell's net of its supplier mix), each relative to its mean.
tfe_premia <- function(df, y = "tri", weights = NULL) {
  m <- fixest::feols(stats::as.formula(paste(y, "~ 1 | iso3 + cell")), data = df, weights = weights, notes = FALSE, warn = FALSE)
  fe <- fixest::fixef(m)
  list(partner = data.frame(iso3 = names(fe$iso3), premium = unname(fe$iso3) - mean(fe$iso3), stringsAsFactors = FALSE),
       cell = data.frame(cell = names(fe$cell), premium = unname(fe$cell) - mean(fe$cell), stringsAsFactors = FALSE),
       r2 = fixest::r2(m, "r2"))
}

# The primary tests of the R1 plan for one estimand `y` on frame `s`.
# - Supplier explanations (`supplier_groups`): joint wild cluster restricted bootstrap by policy unit in M3 (cell fixed
#   effects); the main variable's CV3 estimate and standard error, randomization-inference p (t statistic) and the three
#   policy units with the largest partial leverage.
# - Product explanations (`cell_parts`): the cell premia of a two-way fixed-effects model regressed on the cell
#   variables, Freedman-Lane permutation p (technology-level variables permuted across technologies); where the group
#   also has dyad variables (`dyad_parts`), their bootstrap test in M4 is combined with the cell test by Bonferroni.
# `main_var`: the variable whose sign and size each explanation reports. `only`: run these groups only.
tfe_explanation_tests <- function(s, y, G, controls, main_var, weights = "unique_share", B = 9999, R = 9999,
                                  supplier_groups = c("geopolitics", "market_access", "balance", "leverage"),
                                  cell_parts = list(vulnerability = c("need", "cell_hhi"), competition = c("siv", "cp_us"), deployment = "deploy_need"),
                                  dyad_parts = list(vulnerability = "partner_share", competition = "cp_partner"),
                                  cell_controls = "stage", ri = TRUE, only = NULL, level = TFE_REG_LEVEL) {
  vars <- c(unlist(G, use.names = FALSE), controls)
  run <- if (is.null(only)) names(G) else intersect(names(G), only)
  out <- list()
  for (g in intersect(run, supplier_groups)) {
    b <- tfe_group_boot(s, y, vars, G[[g]], "M3", B, weights, level = level)
    mv <- main_var[[g]]
    cv <- tfe_cv3(s, y, vars, mv, "M3", weights = weights, level = level)
    rr <- if (ri) tfe_ri_unit(s, y, vars, mv, "M3", R, weights, level = level) else list(p_t = NA_real_, treated = NA_integer_)
    lev <- tfe_partial_leverage(s, y, vars, mv, "M3", weights, level = level)
    out[[g]] <- data.frame(group = g, test = "M3 bootstrap by policy unit", vars = b$test, p = b$p_boot, p_boot = b$p_boot, p_perm = NA_real_,
                           p_dyad = NA_real_, main_var = mv, estimate = cv$estimate, se = cv$se_cv3, df = cv$clusters - 1, se_type = "CV3",
                           p_ri = rr$p_t, ri_treated = rr$treated, n_clusters = b$clusters,
                           influential = paste(sprintf("%s %.2f", names(lev)[1:3], lev[1:3]), collapse = "; "),
                           drop1 = names(lev)[1], drop2 = names(lev)[2], cell_var = NA_character_, est_cell = NA_real_, se_cell = NA_real_,
                           dyad_var = NA_character_, est_dyad = NA_real_, se_dyad = NA_real_, stringsAsFactors = FALSE)
  }
  cg <- intersect(run, names(cell_parts))
  if (length(cg)) {
    pr <- tfe_premia(s, y, weights = if (is.null(weights)) NULL else stats::as.formula(paste("~", weights)))
    allcell <- unique(unlist(cell_parts, use.names = FALSE))
    cu <- s[!duplicated(s$cell), c("cell", "tech", setdiff(c(allcell, cell_controls), "stage"), "stage")]
    cu <- merge(pr$cell, cu, by = "cell")
    cu$n_dyads <- as.numeric(table(s$cell)[cu$cell])                     # precision weight of each cell premium
    cu <- cu[stats::complete.cases(cu[c(allcell, cell_controls)]), ]
    for (g in cg) {
      tv <- cell_parts[[g]]; others <- c(setdiff(allcell, tv), cell_controls)
      blk <- if (all(tfe_level(tv, level) == "tech")) "tech" else NULL
      pt <- tfe_perm_test(cu, "premium", tv, others, R, block = blk, weights = "n_dyads")
      mv <- main_var[[g]]; co <- pt$coefs[pt$coefs$term == mv, ]
      Xc <- stats::model.matrix(stats::reformulate(c(others, tv), "premium"), data = cu) * sqrt(cu$n_dyads)
      ex <- qr.resid(qr(Xc[, colnames(Xc) != mv, drop = FALSE]), Xc[, mv])
      lev <- sort(tapply(ex^2, cu$tech, sum) / sum(ex^2), decreasing = TRUE)
      p_dy <- NA_real_; cvd <- data.frame(term = NA_character_, estimate = NA_real_, se_cv3 = NA_real_, clusters = NA_integer_)
      if (length(dyad_parts[[g]])) {
        p_dy <- tfe_group_boot(s, y, vars, dyad_parts[[g]], "M4", B, weights, level = level)$p_boot
        cvd <- tfe_cv3(s, y, vars, dyad_parts[[g]][1], "M4", weights = weights, level = level)
      }
      p <- if (is.na(p_dy)) pt$p else min(1, 2 * min(pt$p, p_dy))
      # the component that carries the test (smaller p) supplies the reported variable, estimate and interval
      dy <- !is.na(p_dy) && p_dy < pt$p
      out[[g]] <- data.frame(group = g, test = if (is.null(blk)) "cell premia, permutation" else "cell premia, permutation across technologies",
                             vars = paste(c(tv, dyad_parts[[g]]), collapse = "+"), p = p, p_boot = p_dy, p_perm = pt$p, p_dyad = p_dy,
                             main_var = if (dy) cvd$term else mv, estimate = if (dy) cvd$estimate else co$estimate,
                             se = if (dy) cvd$se_cv3 else co$se_hc3, df = if (dy) cvd$clusters - 1 else pt$n - ncol(Xc), se_type = if (dy) "CV3" else "HC3",
                             p_ri = NA_real_, ri_treated = NA_integer_, n_clusters = pt$n,
                             influential = paste(sprintf("%s %.2f", names(lev)[1:3], lev[1:3]), collapse = "; "),
                             drop1 = names(lev)[1], drop2 = names(lev)[2], cell_var = mv, est_cell = co$estimate, se_cell = co$se_hc3,
                             dyad_var = cvd$term, est_dyad = cvd$estimate, se_dyad = cvd$se_cv3, stringsAsFactors = FALSE)
    }
  }
  res <- do.call(rbind, out)
  res[match(intersect(names(G), res$group), res$group), ]
}

# Statutory rate of each line with three corrections to "2024 rate + engine added duty" (ANALYSIS_PLAN.md, R2):
# - Section 232 metals lines (`s232 == "232 metals"`): the 2024 rate already holds the 2018-24 Section 232 duty where the
#   line paid it, and the engine adds the full current rate, so that 2024 duty is taken out first: 25 points on steel
#   (HS chapters 72-73) and 10 on aluminium (chapter 76) where the 2024 rate is at least that high (lines exempt or
#   in quota in 2024 paid none; derivatives in other chapters were first covered in 2025) (`metals`);
# - HS 8541.42/8541.43 (cells and modules, MFN free): the Section 201 safeguard in the 2024 rate is taken out, up to its
#   14% (`drop201`; it ended on 6 February 2026). Lines that paid it for part of 2024 (bifacial modules were excluded until
#   May 2024) carry part of it, so the whole 2024 duty up to 14 points is removed (China keeps its Section 301 duty);
# - `fyr`: an addition for China's Section 301 four-year-review steps the engine omits (0 elsewhere).
tfe_statutory_fix <- function(tau_base, added, s232, hs6, fyr = 0, metals = TRUE, drop201 = TRUE) {
  base <- tau_base
  if (metals) {
    m <- !is.na(s232) & s232 == "232 metals" & !is.na(base)
    ch <- substr(hs6, 1, 2)
    old <- ifelse(ch %in% c("72", "73"), 25, ifelse(ch == "76", 10, 0))
    paid <- m & old > 0 & base >= old
    base[paid] <- base[paid] - old[paid]
  }
  r <- base + added
  if (drop201) { k <- hs6 %in% c("854142", "854143") & !is.na(tau_base); r[k] <- r[k] - pmin(tau_base[k], 14) }
  r + fyr
}

# China's Section 301 four-year-review steps the engine omits (FR 2024-21217, FR 2024-29462), the `fyr` of
# tfe_statutory_fix(): for each Chinese line, the increase over the old Section 301 rate of the most specific listed code
# in force on `date`. `fy`: data/reference/trade_fence_explainer/regression/china_301_four_year_review.csv (hts, old_301_rate,
# new_rate, effective_date). For the steps of 27 September 2024 the part already in the 2024 average (96 of 366 days) is
# not added again. 0 for other partners and unlisted lines.
tfe_china_fyr <- function(hs10, iso3, fy, date) {
  out <- numeric(length(hs10))
  fy <- fy[as.Date(fy$effective_date) <= as.Date(date), ]
  fy$hts <- gsub("[^0-9]", "", fy$hts)
  fy$step <- (as.numeric(fy$new_rate) - as.numeric(fy$old_301_rate)) * ifelse(as.Date(fy$effective_date) < as.Date("2025-01-01"), 1 - 96 / 366, 1)
  fy <- fy[order(-nchar(fy$hts)), ]                                    # most specific code first
  for (i in which(iso3 == "CHN")) { j <- which(startsWith(hs10[i], fy$hts))[1]; if (!is.na(j)) out[i] <- fy$step[j] }
  out
}

# Common rate of each HS10 line: the median, across policy units other than `exclude`, of the duty added since 2024
# (`rate` - `base`), each unit counted once. A line's partner-specific duty is its added duty minus the common rate.
# `g`: hs10, unit and the rate columns. Returns a named vector keyed by hs10.
tfe_common_added <- function(g, rate, base = "tau_base", exclude = "CHN") {
  a <- g[!g$unit %in% exclude & !is.na(g[[rate]]), c("hs10", "unit")]
  a$add <- (g[[rate]] - g[[base]])[!g$unit %in% exclude & !is.na(g[[rate]])]
  a <- a[!duplicated(paste(a$hs10, a$unit)), ]
  stats::setNames(tapply(a$add, a$hs10, stats::median), names(tapply(a$add, a$hs10, stats::median)))
}

# The tests of one family where the supplier and the product explanations use different outcomes (`ys`: sup, prod).
tfe_family_tests <- function(s, ys, G, controls, main_var, weights = "unique_share", B = 9999, R = 9999,
                             supplier_groups = c("geopolitics", "market_access", "balance", "leverage"), ...) {
  sup <- intersect(names(G), supplier_groups); prod <- setdiff(names(G), supplier_groups)
  a <- tfe_explanation_tests(s, ys[["sup"]], G, controls, main_var, weights, B, R, supplier_groups = supplier_groups, only = sup, ...)
  b <- tfe_explanation_tests(s, ys[["prod"]], G, controls, main_var, weights, B, R, supplier_groups = supplier_groups, only = prod, ...)
  a$y <- ys[["sup"]]; b$y <- ys[["prod"]]
  r <- rbind(a, b)
  r[match(intersect(names(G), r$group), r$group), ]
}

# The 2025-26 added duty with all measures and in two counterfactuals, as the import-weighted mean added rate
# (percentage points) of each group `by` (stage, technology, policy unit); each pair's 2024 imports count once across the
# cells that share its lines (`unique_share`). without_232: no 2025-26 Section 232 actions (the forced-labour duty then
# applies to goods it now exempts as Section 232 goods); without_301: no 2025-26 Section 301 actions (the forced-labour
# tiers, Brazil, China's four-year-review steps). The marginal contributions (total minus each counterfactual) are not
# additive, because the instruments do not stack.
tfe_instrument_decomposition <- function(s, by) {
  v <- s$imports_2024 * s$unique_share
  wm <- function(x) tapply(v * x, s[[by]], sum) / tapply(v, s[[by]], sum)
  total <- wm(s$mean_tri_stat - s$mean_tri_2024)
  no232 <- wm(s$mean_tri_stat_no232 - s$mean_tri_2024)
  no301 <- wm(s$mean_tri_stat_no301 - s$mean_tri_2024)
  data.frame(group = names(total), total = unname(total), without_232 = unname(no232), without_301 = unname(no301),
             contribution_232 = unname(total - no232), contribution_301 = unname(total - no301),
             imports_2024 = unname(tapply(v, s[[by]], sum)[names(total)]), stringsAsFactors = FALSE)
}
