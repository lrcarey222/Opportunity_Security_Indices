root <- normalizePath(file.path(testthat::test_path(), "..", ".."), winslash = "/", mustWork = FALSE)
source(file.path(root, "R", "capability_space", "cs_worker_moves.R"), local = TRUE)

test_that("industry codes map to the analysis groups in both code lists", {
  expect_equal(cs_wm_group(c(3570, 3490, 3580, 3590, 2970, 3095, 3990, 4670, 0, NA), 2015),
               c("motor_vehicles", "electrical_equipment", "aerospace", "aerospace", "ordnance", "machinery",
                 "other_manufacturing", "non_manufacturing", NA, NA))
  expect_equal(cs_wm_group(c(351, 352, 362, 292, 331, 342, 641), 1995),
               c("motor_vehicles", "aerospace", "aerospace", "ordnance", "machinery", "electronics", "non_manufacturing"))
  expect_equal(cs_wm_is_mfg(c(1070, 3990, 4070, 0), 2010), c(TRUE, TRUE, FALSE, NA))
})

test_that("the crosswalk is unique, machinery survives the renumbering, and old codes have no electrical group", {
  x <- cs_wm_crosswalk()
  expect_false(any(duplicated(x[, c("family", "code")])))
  expect_true(all(c(3090, 3095, 3190, 3290, 3291) %in% x$code[x$group == "machinery"]))
  expect_false("electrical_equipment" %in% x$group[x$family == "sic"])
  expect_equal(cs_wm_scheme(c(2002, 2003, 2009, 2014, 2020)), c("1990", "2002", "2007", "2012", "2017"))
})

test_that("tidy flags allocated values and falls back to the class-of-worker flag", {
  m <- rbind(c("INDUSTRY", "PEIOIND", "FL_665", "I_INDUS", "AXCLSWKR", "A_LFSR", "A_LFSR"),
             c("3570", "3490", "1", "0", "0", "1", "1"), c("3570", "3570", "2", "9", "0", "1", "1"),
             c("3570", "4670", "1", "0", "4", "1", "1"), c("3570", "4670", "1", "1", "0", "1", "1"))
  a <- cs_wm_api_frame(m)
  expect_equal(sum(names(a) == "A_LFSR"), 1)
  v <- list(ind_last = "INDUSTRY", ind_now = "PEIOIND", fl_665 = "FL_665", flag_ind_last = "I_INDUS",
            flag_ind_now = NA_character_, flag_cow_now = "AXCLSWKR")
  d <- cs_wm_tidy(a, 2010, v)
  expect_equal(d$alloc_supplement, c(FALSE, TRUE, FALSE, FALSE))
  expect_equal(d$alloc_ind_last, c(FALSE, TRUE, FALSE, TRUE))
  expect_equal(d$alloc_ind_now, c(FALSE, FALSE, TRUE, FALSE))
  expect_equal(d$dest, c("electrical_equipment", "motor_vehicles", "non_manufacturing", "non_manufacturing"))
})

sim <- function(n = 40000, rr = 2, seed = 1) {
  set.seed(seed)
  d <- data.frame(auto = rbinom(n, 1, 0.2), g = sample(c("a", "b", "c"), n, TRUE), state = sample(1:40, n, TRUE), weight = runif(n, 1, 3))
  p <- c(a = 0.01, b = 0.02, c = 0.04)[d$g] * ifelse(d$auto == 1, rr, 1)
  d$y <- rbinom(n, 1, p); d
}

test_that("a known ratio is recovered by all three models and matches the raw ratio without controls", {
  s <- sim()
  for (m in c("logit", "poisson", "lpm")) {
    r <- cs_wm_ratio(s, "g", m, cluster = "state")
    expect_true(r$lo < 2 && r$hi > 2, info = m); expect_equal(r$ratio, 2, tolerance = 0.2)
  }
  s$weight <- 1; r <- cs_wm_ratio(s)
  expect_equal(r$ratio, mean(s$y[s$auto == 1]) / mean(s$y[s$auto == 0]), tolerance = 1e-6)
  # robust standard error of a raw log risk ratio: sqrt(sum((1 - p) / (n p)))
  se <- sqrt(sum(vapply(0:1, function(a) { q <- s$y[s$auto == a]; (1 - mean(q)) / sum(q) }, 0)))
  expect_equal(r$se_log, se, tolerance = 1e-3)
})

test_that("the fit equals stats::glm and drops collinear columns", {
  s <- sim(8000); w <- s$weight / mean(s$weight)
  X <- cbind(`(Intercept)` = 1, auto = s$auto, stats::model.matrix(~g, s)[, -1], dup = s$auto)
  for (m in c("logit", "poisson", "lpm")) {
    fam <- switch(m, logit = quasibinomial(), poisson = quasipoisson(), lpm = gaussian())
    g <- glm(y ~ auto + g, data = s, weights = w, family = fam, control = glm.control(epsilon = 1e-12))
    f <- cs_wm_fit(X, s$y, w, m)
    expect_equal(ncol(f$X), 4); expect_equal(unname(f$mu), unname(fitted(g)), tolerance = 1e-6, info = m)
  }
})

test_that("cells without movers are not estimated and empty control categories are dropped, not imputed", {
  s <- sim(4000); s$y[s$auto == 1] <- 0
  expect_true(is.na(cs_wm_ratio(s, "g")$ratio))
  s <- sim(20000); s$y[s$g == "a"] <- 0
  r <- cs_wm_ratio(s, "g")
  expect_equal(r$n_dropped, sum(s$g == "a")); expect_false(is.na(r$ratio))
})

test_that("workers whose origin is the destination are excluded from that destination's sample", {
  d <- data.frame(origin = c("motor_vehicles", "machinery", "metals", "food"), origin_mfg = TRUE,
                  dest = c("machinery", "food", "machinery", NA), weight = 1)
  s <- cs_wm_sample(d, "machinery")
  expect_equal(s$origin, c("motor_vehicles", "metals")); expect_equal(s$y, c(1L, 1L))
})

test_that("the reading follows the plan's interval rule", {
  expect_equal(cs_wm_reading(c(1.5, 0.6, 1, 1.3, NA), c(1.1, 0.4, 0.85, 0.7, NA), c(2, 0.9, 1.2, 2.2, NA)),
               c("interval above 1 and ratio at least 1.25", "interval entirely below 1",
                 "no difference: interval includes 1 and rules out 1.25", "cannot tell", "cannot tell: not estimable"))
  expect_equal(cs_wm_mde(0), 1)
})

test_that("move counts keep true zeros and actual record counts", {
  d <- data.frame(year = 2010, origin = c("a", "a", "b"), dest = c("x", "a", "y"), leaver = c(TRUE, FALSE, TRUE), weight = c(10, 20, 30))
  m <- cs_wm_moves(d, "t")
  expect_equal(m$movers_n[m$origin == "a" & m$destination == "y"], 0)
  expect_equal(unique(m$origin_workers_n[m$origin == "a"]), 2)
  expect_equal(m$share_of_leavers_weighted[m$origin == "b" & m$destination == "y"], 1)
})
