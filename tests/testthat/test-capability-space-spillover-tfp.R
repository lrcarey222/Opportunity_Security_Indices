root <- normalizePath(file.path(testthat::test_path(), "..", ".."), winslash = "/", mustWork = FALSE)
source(file.path(root, "R", "capability_space", "cs_spillover_tfp.R"), local = TRUE)

test_that("BLS ids are padded and titles are checked against the intended industry", {
  expect_equal(cs_tfp_bls_id(c("3361", "33611")), c("IPUEN3361__M000000000", "IPUEN33611_M000000000"))
  expect_error(cs_tfp_bls_id("33A"))
  ttl <- "Annual total factor productivity (index, 2017=100) for NAICS 3361, motor vehicle manufacturing, U.S. total"
  expect_equal(cs_tfp_title_ok(c(ttl, ttl), c("3361", "336")), c(TRUE, FALSE))
  r <- list(Results = list(series = list(list(seriesID = "IPUEN3361__M000000000", catalog = list(series_title = ttl,
    measure_data_type = "m", commerce_industry = "i"), data = list(list(year = "2023", period = "A01", value = "109.5"),
    list(year = "2022", period = "Q01", value = "1"))), list(seriesID = "IPUEN9999__M000000000", data = list()))))
  p <- cs_tfp_parse_api(r)
  expect_equal(p$data$value, 109.5); expect_equal(p$data$naics, "3361"); expect_equal(nrow(p$catalog), 1)
})

test_that("perpetual inventory follows its recursion and refuses gaps", {
  k <- cs_tfp_stock(2000:2020, rep(10, 21), 0.15)
  expect_equal(k$stock, rep(10 / 0.15, 21))
  k <- cs_tfp_stock(2000:2011, 1.1^(0:11), 0.15)
  expect_equal(k$stock[2], 0.85 * k$stock[1] + 1.1)
  expect_equal(diff(log(k$stock)), rep(log(1.1), 11))
  expect_error(cs_tfp_stock(c(2000, 2002), c(1, 1), .15)); expect_error(cs_tfp_stock(2000:2010, c(NA, rep(1, 10)), .15))
})

test_that("stocks are deflated line by line and summed by source", {
  s <- cs_tfp_sources(); y <- 1959:1980
  rd <- expand.grid(line_description = s$line_description, year = y, stringsAsFactors = FALSE); rd$value <- 100
  pr <- rd; pr$price_index <- 50
  k <- cs_tfp_rd_stocks(rd, pr, "broad")
  expect_equal(unique(round(k$stock[k$source == "autos"], 6)), round(200 / 0.15, 6))
  expect_equal(k$stock[k$source == "electronics"][1], 2 * k$stock[k$source == "autos"][1])
  expect_equal(unique(k$price), 50)
})

test_that("recipients map to I-O groups and own R&D lines", {
  r <- cs_tfp_recipients(c("3111", "3141", "3161", "3254", "3251", "3344", "3341", "3363", "3364", "3366", "3335"))
  expect_equal(r$io_group, c("311FT", "313TT", "315AL", "325", "325", "334", "334", "3361MV", "3364OT", "3364OT", "333"))
  expect_equal(r$own_fine[4:11], c("pharma", "chemicals", "semiconductors", "computers_electronics", "autos", "aerospace", "other_mfg", "other_mfg"))
  expect_equal(cs_tfp_detail_naics(c("315000", "3363A0", "33131B")), c("315", "3363", "3313"))
  x <- cs_tfp_cpc_naics(); expect_false(any(duplicated(x$subclass)))
})

test_that("summary links leave out the own group and count cells that are not shown", {
  g <- .cs_tfp_mfg_groups
  u <- expand.grid(row_code = c(g, "111CA"), col_code = g, stringsAsFactors = FALSE); u$value <- 1; u$year <- 1997
  u <- rbind(u, data.frame(row_code = "T008", col_code = g, value = 100, year = 1997), data.frame(row_code = g, col_code = "T007", value = 50, year = 1997))
  u$value[u$row_code == "3361MV" & u$col_code == "333"] <- 6
  u$value[u$row_code == "3364OT" & u$col_code == "333"] <- NA
  rec <- cs_tfp_recipients(c("3331", "3254"))
  w <- cs_tfp_weights_summary(u, rec)
  expect_equal(unname(w["3331", c("autos", "aerospace", "other_mfg", "nonmfg")]), c(.06, 0, .14, .01))
  expect_equal(unname(w["3254", "chemicals_pharma"]), 0)
  expect_equal(attr(w, "not_shown"), 1L)
  expect_equal(unname(cs_tfp_weights_summary(u, rec, link = "customer")["3331", "autos"]), 1 / 50)
})

sim <- function(beta, seed = 1, sd = 0.5) {
  set.seed(seed)
  rec <- cs_tfp_recipients(c("3111", "3131", "3211", "3221", "3231", "3241", "3261", "3271", "3311", "3321", "3331", "3351", "3371", "3391", "3254", "3344"))
  src <- c("autos", "chemicals_pharma", "electronics", "aerospace")
  yrs <- 1996:2023
  st <- do.call(rbind, lapply(c(src, "other_mfg", "pharma", "semiconductors", "chemicals"), function(s)
    data.frame(source = s, year = yrs, stock = exp(cumsum(stats::rnorm(length(yrs), .03, .02))))))
  w <- matrix(stats::runif(nrow(rec) * 4), ncol = 4, dimnames = list(rec$naics, src))
  tfp <- expand.grid(naics = rec$naics, year = 1997:2023, stringsAsFactors = FALSE); tfp$value <- 100
  d <- cs_tfp_panel(tfp, st, w, rec, c(1998, 2023))
  d$y <- d$own * .1 + d$p_autos * beta + as.integer(factor(d$naics)) + (d$year %% 7) + stats::rnorm(nrow(d), 0, sd)
  list(d = d, src = src, rec = rec, w = w, tfp = tfp, st = st)
}

test_that("the estimator recovers a planted effect and matches fixest", {
  s <- sim(0.5); f <- cs_tfp_fit(s$d, s$src, contrast = setdiff(s$src, "autos")); z <- f$coef
  a <- z[z$term == "autos", ]
  expect_lt(abs(a$estimate - 0.5), 0.1); expect_gt(a$lo, 0); expect_equal(a$df, 15)   # 16 I-O groups, 26 years
  expect_true("autos_minus_mean_of_others" %in% z$term)
  skip_if_not_installed("fixest")
  m <- fixest::feols(y ~ own + p_autos + p_chemicals_pharma + p_electronics + p_aerospace | naics + year, s$d, notes = FALSE)
  expect_equal(unname(stats::coef(m)["p_autos"]), a$estimate, tolerance = 1e-6)
  v <- suppressWarnings(fixest::se(m, cluster = ~ naics + year, ssc = fixest::ssc(adj = FALSE, cluster.adj = TRUE, cluster.df = "min")))
  expect_equal(unname(v["p_autos"]), a$se_ind_year, tolerance = 1e-3)
})

test_that("non-overlapping blocks do not share years and growth uses the lagged stock", {
  s <- sim(0)
  d <- cs_tfp_panel(s$tfp, s$st, s$w, s$rec, c(1998, 2023), h = 5L, overlap = FALSE)
  expect_equal(sort(unique(d$year)), seq(2003, 2023, 5))
  d <- cs_tfp_panel(s$tfp, s$st, s$w, s$rec, c(1998, 2023), h = 1L)
  a <- s$st[s$st$source == "autos", ]
  expect_equal(d$g_autos[d$year == 2010][1], 100 * log(a$stock[a$year == 2009] / a$stock[a$year == 2008]))
})

test_that("permutations include the actual assignment; shocks and power behave", {
  s <- sim(0.5); f <- cs_tfp_fit(s$d, s$src)
  b <- cs_tfp_permute(s$d, s$src)
  expect_length(b, 24)
  expect_true(any(abs(b - f$coef$estimate[f$coef$term == "autos"]) < 1e-6))
  k <- cs_tfp_shocks(s$d, f, "autos", s$w, s$rec)
  expect_equal(k$national_series, 1L); expect_lte(k$years_effective, k$years); expect_lte(k$groups_effective, k$recipient_groups)
  expect_equal(cs_tfp_mde(1, 1e6), 2.80, tolerance = 0.01)
})

test_that("reading rule", {
  expect_equal(cs_tfp_reading(-1, 2, NA, 1), "cannot tell")
  expect_equal(cs_tfp_reading(-1, .5, NA, 1), "no sizeable effect")
  expect_equal(cs_tfp_reading(-2, -1, NA, 1), "counts against")
  expect_match(cs_tfp_reading(.1, 1, .1, 1), "^supports"); expect_match(cs_tfp_reading(.1, 1, -.1, 1), "not above")
})
