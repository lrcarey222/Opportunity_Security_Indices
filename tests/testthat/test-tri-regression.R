source(file.path(testthat::test_path("..", ".."), "R", "trade_fence_explainer", "tri_regression.R"))

test_that("tfe_dyad_tri computes the Waugh index, mean rate and 232 share per partner x cell", {
  goods <- data.frame(hs6 = c("850760", "850760", "850760"), iso3 = c("CHN", "CHN", "KOR"), w = c(1, 3, 2),
                      s232 = c("none", "232 autos & parts", "none"), tau = c(10, 20, NA))
  cells <- data.frame(tech = "Batteries", stage = "Components", hs6 = "850760")
  out <- tfe_dyad_tri(goods, cells, c("CHN", "KOR"), c(tri = "tau"))
  chn <- out[out$iso3 == "CHN", ]
  expect_equal(chn$tri, sqrt((1 * 100 + 3 * 400) / 4))
  expect_equal(chn$mean_tri, (10 + 60) / 4)
  expect_equal(chn$s232_weight_share, 0.75)
  expect_equal(chn$tri_excl232, 10)
  kor <- out[out$iso3 == "KOR", ]
  expect_true(is.na(kor$tri))
  expect_equal(kor$coverage_tri, 0)
})

test_that("tfe_dyad_balance gives the deficit share in [-1, 1]", {
  ct <- data.frame(iso3 = c("JPN", "JPN", "MEX"), hs6 = "850760", flow = c("M", "X", "M"), value = c(30, 10, 5))
  cells <- data.frame(tech = "Batteries", stage = "Components", hs6 = "850760")
  b <- tfe_dyad_balance(ct, cells)
  expect_equal(b$dyad_deficit_share[b$iso3 == "JPN"], 0.5)
  expect_equal(b$dyad_deficit_share[b$iso3 == "MEX"], 1)
})

test_that("tfe_shapley_r2 shares add up to the R-squared the groups add over the controls", {
  set.seed(1)
  n <- 200
  df <- data.frame(a = stats::rnorm(n), b = stats::rnorm(n), c = stats::rnorm(n), z = stats::rnorm(n))
  df$y <- df$a + 0.5 * df$b + 0.3 * df$z + stats::rnorm(n)
  sh <- tfe_shapley_r2(df, "y", list(A = "a", B = c("b", "c")), controls = "z")
  expect_false(anyNA(sh$shapley_r2))
  expect_equal(sum(sh$shapley_r2), sh$r2_full[1] - sh$r2_controls_only[1], tolerance = 1e-10)
  expect_gt(sh$shapley_r2[sh$group == "A"], sh$shapley_r2[sh$group == "B"])
})

test_that("tfe_wcr_boot rejects a strong effect and not a null one", {
  set.seed(2)
  G <- 20; n <- 400
  cl <- rep(seq_len(G), each = n / G)
  xg <- stats::rnorm(G)[cl]
  y_null <- stats::rnorm(G)[cl] + stats::rnorm(n)
  y_eff <- 2 * xg + stats::rnorm(G)[cl] * 0.3 + stats::rnorm(n)
  X <- cbind(`(Intercept)` = 1, x = xg)
  p_eff <- tfe_wcr_boot(y_eff, X, "x", cl, B = 199)$p_boot
  p_null <- tfe_wcr_boot(y_null, X, "x", cl, B = 199)$p_boot
  expect_lt(p_eff, 0.05)
  expect_gt(p_null, 0.05)
  expect_true(p_null >= 0 && p_null <= 1)
})

test_that("tfe_vcov_cl matches a hand-computed CR1 for one regressor", {
  X <- cbind(1, c(1, 2, 3, 4)); e <- c(0.5, -0.5, 1, -1); cl <- c(1, 1, 2, 2)
  V <- tfe_vcov_cl(X, e, cl)
  XtX_inv <- solve(crossprod(X)); S <- rowsum(X * e, cl)
  expect_equal(V, 2 / 1 * 3 / 2 * XtX_inv %*% crossprod(S) %*% XtX_inv)
})

test_that("tfe_reg_verdict applies the R1 rule", {
  v <- tfe_reg_verdict(p = c(0.001, 0.01, 0.03, 0.06, 0.04), p_holm = c(0.007, 0.07, 0.2, 0.4, 0.3),
                       sign_ok = c(TRUE, TRUE, NA, FALSE, FALSE), stable = c(TRUE, TRUE, TRUE, TRUE, TRUE))
  expect_equal(v, c("Supported", "Suggestive", "Suggestive", "Not detected (opposite sign)", "Suggestive (opposite sign)"))
  expect_equal(tfe_reg_verdict(0.001, 0.007, NA, TRUE), "Supported")              # two-sided hypothesis
  expect_equal(tfe_reg_verdict(0.001, 0.007, TRUE, FALSE), "Suggestive")           # not stable
})

reg_toy <- function(seed = 3) {
  set.seed(seed)
  d <- expand.grid(iso3 = sprintf("P%02d", 1:12), cell = paste("T", 1:8), stringsAsFactors = FALSE)
  d$unit <- d$iso3; d$tech <- substr(d$cell, 1, 3); d$stage <- factor(rep(c("A", "B"), length.out = nrow(d)))
  d$geo_distance <- stats::rnorm(12)[match(d$iso3, unique(d$iso3))]
  d$need <- stats::rnorm(8)[match(d$cell, unique(d$cell))]
  d$partner_share <- stats::runif(nrow(d))
  d$tri <- 10 + 2 * d$geo_distance + d$need + stats::rnorm(12)[match(d$iso3, unique(d$iso3))] * 0.3 + stats::rnorm(nrow(d))
  d
}

test_that("tfe_reg_models puts each variable in the models that identify it", {
  skip_if_not_installed("fixest")  # not in CI's package set
  skip_if_not_installed("sandwich")
  d <- reg_toy()
  m <- tfe_reg_models(d, "tri", c("geo_distance", "need", "partner_share"), cluster = ~ unit)
  expect_true(all(c("geo_distance", "need", "partner_share") %in% names(stats::coef(m$M1))))
  expect_false("geo_distance" %in% names(stats::coef(m$M2)))
  expect_false("need" %in% names(stats::coef(m$M3)))
  expect_equal(names(stats::coef(m$M4)), "partner_share")
  gt <- tfe_group_tests(m$M1, list(geopolitics = "geo_distance", vulnerability = c("need", "partner_share")))
  expect_equal(gt$df1, c(1, 2))
  expect_equal(gt$p[1], fixest::coeftable(m$M1)["geo_distance", 4], tolerance = 1e-8)
})

test_that("standardization counts each policy unit or cell once", {
  d <- data.frame(unit = c("EU", "EU", "EU", "JPN"), cell = c("a", "b", "c", "a"), x = c(1, 1, 1, 3), y = c(1, 2, 3, 5))
  zp <- tfe_z_params(d, c("x", "y"), level = c(x = "partner", y = "dyad"))
  expect_equal(zp$x[["mean"]], 2)                       # EU once, not three times
  expect_equal(zp$y[["mean"]], 2.75)
  z <- tfe_apply_z(d, zp)
  expect_equal(z$x[4], (3 - 2) / stats::sd(c(1, 3)))
})

test_that("the bootstrap restores the random-number state and returns its draws", {
  d <- reg_toy()
  X <- tfe_model_matrix(d, "tri", c("geo_distance", "partner_share"), "M3")
  set.seed(42); before <- stats::runif(1); set.seed(42)
  b <- tfe_wcr_boot(d$tri, X, "geo_distance", d$unit, B = 99)
  expect_equal(stats::runif(1), before)
  expect_length(b$draws, 99)
  expect_equal(b$p_boot, (1 + sum(b$draws >= b$stat)) / 100)
})

test_that("CV3 matches a hand-written cluster jackknife", {
  d <- reg_toy()
  cv <- tfe_cv3(d, "tri", c("geo_distance", "partner_share"), "geo_distance", "M1")
  f <- function(s) stats::coef(stats::lm(tri ~ geo_distance + partner_share + stage, data = s))[["geo_distance"]]
  b <- f(d); bg <- vapply(unique(d$unit), function(u) f(d[d$unit != u, ]), numeric(1))
  expect_equal(cv$se_cv3, sqrt((12 - 1) / 12 * sum((bg - b)^2)), tolerance = 1e-8)
  expect_equal(cv$estimate, b, tolerance = 1e-8)
})

test_that("randomization inference enumerates every assignment of a binary supplier variable", {
  skip_if_not_installed("fixest")  # not in CI's package set
  skip_if_not_installed("sandwich")
  d <- reg_toy()
  d$bloc <- as.integer(d$iso3 %in% c("P01", "P02", "P03"))
  ri <- tfe_ri_unit(d, "tri", c("bloc", "partner_share"), "bloc", "M3")
  expect_true(ri$exact)
  expect_equal(ri$n_perm, choose(12, 3))
  expect_equal(ri$treated, 3L)
  m <- fixest::feols(tri ~ bloc + partner_share | cell, data = d, cluster = ~ unit)
  expect_equal(ri$b, unname(stats::coef(m)[["bloc"]]), tolerance = 1e-8)
  expect_true(ri$p_t > 0 && ri$p_t <= 1)
})

test_that("partial leverage shares sum to one", {
  d <- reg_toy()
  lev <- tfe_partial_leverage(d, "tri", c("geo_distance", "partner_share"), "geo_distance", "M3")
  expect_equal(sum(lev), 1)
  expect_equal(length(lev), 12)
})

test_that("the permutation test finds a strong effect and not a null one", {
  skip_if_not_installed("fixest")  # not in CI's package set
  skip_if_not_installed("sandwich")
  set.seed(5)
  df <- data.frame(x = stats::rnorm(40), z = stats::rnorm(40)); df$y <- 2 * df$x + df$z + stats::rnorm(40, sd = 0.5)
  df$noise <- stats::rnorm(40); df$block <- rep(1:8, each = 5)
  expect_lt(tfe_perm_test(df, "y", "x", "z", R = 499)$p, 0.01)
  expect_gt(tfe_perm_test(df, "y", "noise", c("x", "z"), R = 499)$p, 0.05)
  df$xb <- stats::rnorm(8)[df$block]; df$y2 <- 3 * df$xb + stats::rnorm(40)
  pb <- tfe_perm_test(df, "y2", "xb", character(), R = 499, block = "block")
  expect_lt(pb$p, 0.05)
  expect_equal(pb$coefs$term, "xb")
})

test_that("statutory rates, shared-line weights and the April 2025 rule", {
  expect_equal(tfe_statutory_tau(c(2, 3, 1), c("a 1", "b 2", "c 3"), c(`a 1` = 10, `b 2` = 0)), c(12, 3, NA))
  goods <- data.frame(hs6 = c("1", "2", "1"), iso3 = c("AAA", "AAA", "BBB"), w = c(10, 30, 5))
  cells <- data.frame(tech = c("T1", "T1", "T2"), stage = "S", hs6 = c("1", "2", "1"))
  u <- tfe_dyad_unique_share(goods, cells, c("AAA", "BBB"))
  expect_equal(u$unique_share[u$iso3 == "AAA" & u$tech == "T1"], (10 / 2 + 30) / 40)
  expect_equal(u$unique_share[u$iso3 == "BBB" & u$tech == "T2"], 0.5)
  expect_equal(tfe_reciprocal_rule(c(100, 100, 100), c(90, 20, 150)), c(10, 40, 10))
  P <- data.frame(competitive_position_score = c(0.5, NA), cp_export_position_structural = c(0.2, 0.3), cp_production_position = c(0.6, 0.1))
  expect_equal(tfe_cp_static(P, c("cp_export_position_structural", "cp_production_position")), c(0.4, NA))
})

test_that("R2 statutory corrections: Section 232 metals not counted twice, the 201 safeguard out, China steps added", {
  r <- tfe_statutory_fix(tau_base = c(25, 0, 14, 39, 2.5, 32.5, 3, 12, 8),
                         added = c(50, 50, 12.5, 12.5, 25, 50, 50, 50, 12.5),
                         s232 = c("232 metals", "232 metals", "none", "none", "232 autos & parts", "232 metals", "232 metals", "232 metals", "none"),
                         hs6 = c("730429", "730429", "854143", "854143", "870380", "722511", "854449", "760410", "854143"),
                         fyr = c(0, 0, 0, 25, 0, 12.95, 0, 0, 0))
  expect_equal(r, c(50, 50, 12.5, 39 + 12.5 - 14 + 25, 27.5, 32.5 - 25 + 50 + 12.95, 53, 12 - 10 + 50, 12.5))
})

test_that("the common rate is the median added duty across non-China units, each unit once", {
  g <- data.frame(hs10 = rep("1", 5), unit = c("EU", "EU", "JPN", "KOR", "CHN"), tau_base = c(2, 2, 0, 0, 25), r = c(12, 12, 10, 20, 60))
  expect_equal(unname(tfe_common_added(g, "r")["1"]), 10)          # EU 10, JPN 10, KOR 20 -> median 10; CHN out
})

test_that("randomization inference refuses a variable that varies within a policy unit", {
  d <- reg_toy(); d$unit[d$iso3 %in% c("P01", "P02")] <- "EU"
  d$x <- stats::rnorm(12)[match(d$iso3, unique(d$iso3))]
  ri <- tfe_ri_unit(d, "tri", c("x", "partner_share"), "x", "M3")
  expect_true(is.na(ri$p_t))
  expect_match(ri$note, "varies within")
})

test_that("weighted studentized permutation test and the Monte Carlo error", {
  skip_if_not_installed("fixest")  # not in CI's package set
  skip_if_not_installed("sandwich")
  set.seed(6)
  df <- data.frame(x = stats::rnorm(40), z = stats::rnorm(40), w = stats::runif(40, 1, 20))
  df$y <- 2 * df$x + df$z + stats::rnorm(40) / sqrt(df$w)
  expect_lt(tfe_perm_test(df, "y", "x", "z", R = 499, weights = "w")$p, 0.01)
  expect_equal(tfe_mc_se(0.05, 10000), sqrt(0.05 * 0.95 / 10000))
})

test_that("country-level variables are standardized over countries", {
  d <- data.frame(unit = c("EU", "EU", "JPN"), iso3 = c("DEU", "FRA", "JPN"), cell = "a", tech = "t", v = c(1, 3, 5))
  zp <- tfe_z_params(d, "v", level = c(v = "country"))
  expect_equal(zp$v[["mean"]], 3)
  expect_equal(tfe_model_vars("v", "M3", level = c(v = "country")), "v")
})

test_that("the instrument counterfactuals are import-weighted means of the added duty, shared lines counted once", {
  s <- data.frame(stage = c("A", "A", "B"), imports_2024 = c(100, 300, 50), unique_share = c(1, 0.5, 1),
                  mean_tri_2024 = c(0, 2, 1), mean_tri_stat = c(50, 14.5, 1), mean_tri_stat_no232 = c(12.5, 14.5, 1), mean_tri_stat_no301 = c(50, 2, 1))
  r <- tfe_instrument_decomposition(s, "stage")
  a <- r[r$group == "A", ]
  expect_equal(a$total, (100 * 50 + 150 * 12.5) / 250)
  expect_equal(a$without_232, (100 * 12.5 + 150 * 12.5) / 250)
  expect_equal(a$without_301, (100 * 50 + 150 * 0) / 250)
  expect_equal(a$contribution_232, a$total - a$without_232)
  expect_equal(r$total[r$group == "B"], 0)
})

test_that("the regression table puts stars on the right thresholds and spans repeated outcome headers", {
  source(file.path(testthat::test_path("..", ".."), "R", "trade_fence_explainer", "regression_table.R"))
  expect_equal(tfe_stars(c(0.005, 0.01, 0.03, 0.07, 0.2, NA)), c("***", "**", "**", "*", "", ""))
  cols <- list(`(1)` = list(coefs = data.frame(term = "a", estimate = -2.5, se_cv3 = 0.7, p = 0.004)),
               `(2)` = list(coefs = data.frame(term = "a", estimate = 1.3, se_cv3 = 1.1, p = 0.3)),
               `(3)` = list(coefs = data.frame(term = "b", estimate = 0.5, se_cv3 = 0.2, p = 0.04)))
  tab <- tfe_table_frame(cols, data.frame(term = c("a", "b"), label = c("A", "B"), group = c("G", "G")), list(Obs = c("1", "2", "3")))
  expect_equal(unname(unlist(tab[tab$label == "A", -(1:2)])), c("-2.50***", "1.30", ""))
  expect_equal(unname(unlist(tab[which(tab$label == "A") + 1, -(1:2)])), c("(0.70)", "(1.10)", ""))
  tex <- tfe_table_latex(tab, list(outcome = c("Level", "Level", "Change"), fe = c("No", "Yes", "Yes")), "Cap", "p < 0.10")
  expect_true(any(grepl("\\multicolumn{2}{c}{Level} & Change", tex, fixed = TRUE)))
  expect_true(any(grepl("\\cmidrule(lr){2-3}\\cmidrule(lr){4-4}", tex, fixed = TRUE)))
  expect_true(any(grepl("-2.50$^{***}$ & 1.30 & ", tex, fixed = TRUE)))
  expect_true(any(grepl("p $<$ 0.10", tex, fixed = TRUE)))
})
