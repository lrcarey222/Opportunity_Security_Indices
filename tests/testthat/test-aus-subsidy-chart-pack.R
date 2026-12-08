test_that("chart-pack summary splits net, set-aside, midstream and subnational", {
  root <- testthat::test_path("..", "..")
  source(file.path(root, "R", "aus_subsidies", "as_compare.R"), local = TRUE)
  source(file.path(root, "R", "aus_subsidies", "as_chart_pack.R"), local = TRUE)
  res <- data.frame(
    country = c("Turkiye", "Turkiye", "X", "X", "X incl. subnational (partial)", "X incl. subnational (partial)"),
    measure = AS_STAGE_PANELS[c(3, 1, 2, 3, 2, 3)],
    type = c("Grants", "Fossil fuel producer support", "Grants", "RD&D", "Grants", "RD&D"),
    usd = c(5e9, 15e9, 10e9, 5e9, 20e9, 5e9), pct_gdp = c(0.1, 0.3, 0.2, 0.1, 0.4, 0.1))
  cs <- acp_country_summary(acp_prepare(res))
  tr <- cs[cs$country == "Türkiye", ]
  expect_equal(tr$net_pct, 0.1); expect_equal(tr$gross_pct, 0.4); expect_equal(tr$set_aside_share, 0.75)
  expect_equal(cs$mid_usd_bn[cs$country == "X"], 2)
  mf <- acp_midstream_frame(cs)
  expect_equal(mf$sub_add[mf$country == "X"], 2); expect_true(mf$partial[mf$country == "X"])
  sf <- acp_subnational_frame(cs)
  expect_equal(sf$national, 0.3); expect_equal(sf$with_sub, 0.5)
})
