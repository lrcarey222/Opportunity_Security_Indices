repo_root <- normalizePath(test_path("..", ".."), winslash = "/", mustWork = TRUE)
source(file.path(repo_root, "R", "trade_fence_explainer", "carbon_tariff.R"))

test_that("NAICS codes map to ICIO activities, most specific prefix first", {
  a <- ct_naics_to_icio(c("331110", "331313", "331511", "331524", "325412", "325199", "336411", "336611", "211120",
                          "11211X", "910000", "980000", "334413", "335911", "221100"))
  expect_equal(a, c("C241_2431", "C242_2432", "C241_2431", "C242_2432", "C21", "C20", "C30X301", "C301", "B06",
                    "A01", "E", NA, "C26", "C27", "D"))
})

test_that("HS10 lines missing from the concordance take the modal NAICS of their HS8", {
  conc <- data.frame(commodity = c("7207110000", "7207120010", "7207120050", "8541430010"),
                     naics = c("331110", "331110", "331221", "334413"))
  r <- ct_hs10_naics(c("7207110000", "7207120099", "8541430080", "9999999999"), conc)
  expect_equal(r$naics, c("331110", "331110", "334413", NA))
  expect_equal(r$naics_match, c("hs10", "hs8", "hs8", NA))
})

test_that("EPA factors fall back to the mean of the longest shared prefix", {
  epa <- data.frame(naics = c("331110", "331313", "331318", "562920"), sef = c(1, 2, 4, 0.2))
  r <- ct_epa_factor(c("331110", "331314", "31131X", "910000", "980000"), epa)
  expect_equal(r$sef, c(1, 3, NA, 0.2, NA))
  expect_equal(r$sef_match, c("naics6", "naics5", NA, "naics6", NA))
})

test_that("OECD intensities are cradle-to-gate scopes over gross output, thin cells take the world average", {
  scope <- data.frame(TIME_PERIOD = "2022", EMISSIONS_ORIGIN_AREA = rep(c("USA", "CHN", "AGO"), each = 4),
                      ACTIVITY = "C241_2431", EMISSIONS_SCOPE = rep(c("S1", "S2", "S3U", "S3D"), 3),
                      OBS_VALUE = c(50, 10, 40, 99, 150, 50, 100, 99, 1, 1, 1, 9))
  prod <- data.frame(TIME_PERIOD = "2022", REF_AREA = c("USA", "CHN", "AGO"), ACTIVITY = "C241_2431",
                     COUNTERPART_AREA = "W", OBS_VALUE = c(100000, 100000, 50))
  o <- ct_oecd_intensity(scope, prod, "2022")
  expect_equal(o$kg_per_usd[o$area == "USA"], 1000 * 100 / 100000)    # 1 kg per $; S3D left out
  expect_equal(o$kg_per_usd[o$area == "CHN"], 3)
  expect_true(o$thin[o$area == "AGO"])
  expect_equal(o$kg_per_usd_used[o$area == "AGO"], 1000 * 403 / 200050)
  expect_equal(o$ratio_to_usa[o$area == "CHN"], 3)
  expect_equal(ct_partner_area(c("CHN", "DOM", "ROW"), o$area), c("CHN", "WXD", "WXD"))
})

test_that("product shape averages to one within an activity on import weights", {
  s <- ct_product_shape(c(1, 3, NA, 2), c("A", "A", "A", "B"), c(1, 1, 5, 4))
  expect_equal(s, c(0.5, 1.5, 1, 1))
  expect_equal(sum(s[1:2] * c(1, 1)) / 2, 1)
})

test_that("the implicit carbon tariff is duty per tonne of embodied CO2e", {
  # $1,000 of imports at 10% and 1 kg/$ (1 t): $100 duty per t; plus $1,000 at 0% and 3 kg/$.
  t <- ct_totals(c(1000, 1000), c(1, 3), list(a = c(10, 0)))
  expect_equal(t$emissions_mt, 4 / 1e6)
  expect_equal(t$ict_a, 100 / 4)
  expect_equal(t$rate_a, 5)
  expect_equal(t$kg_per_usd, 2)
})

test_that("the bias slope is in $ per tonne and removes fixed effects", {
  # tariff rises 1 point per 0.1 kg/$: slope = 0.01 / 0.0001 t = $100 per t
  e <- c(0.1, 0.2, 0.3, 0.1, 0.2, 0.3); tau <- c(1, 2, 3, 11, 12, 13); w <- rep(1, 6); g <- rep(c("X", "Y"), each = 3)
  expect_equal(ct_bias(tau, e, w, fe = g)$slope_usd_per_t, 100)
  expect_equal(ct_bias(tau, e, w, fe = g)$wcor_rate_intensity, 1)
  expect_equal(ct_bias(rev(tau[1:3]), e[1:3], w[1:3])$slope_usd_per_t, -100)
})

test_that("CBAM sheets parse with decimal commas and sections, and expand headings to HS6", {
  sh <- list(Overview = data.frame(x = "Disclaimer"),
             Testland = data.frame(c1 = c("Testland", "Product CN Code / TARIC Code", "Aluminium", "7601", "Iron and steel", "7207", "7207 11 14", "7207 12 10"),
                                   c2 = c(NA, "Description", NA, "Unwrought", NA, "Semis", "a", "b"),
                                   c3 = c(NA, "Direct", NA, "3,000", NA, "see below", "2,000", "4,000"),
                                   c4 = c(NA, "Indirect", NA, "N/A", NA, "see below", "N/A", "N/A"),
                                   c5 = c(NA, "Total", NA, "3,000", NA, "see below", "2,000", "4,000"),
                                   c6 = c(NA, "Route", NA, "(K)", NA, NA, "(C)", "(C)")))
  p <- ct_cbam_parse(sh)
  expect_equal(p$sector, c("Aluminium", "Iron and steel", "Iron and steel", "Iron and steel"))
  expect_equal(p$total, c(3, NA, 2, 4))
  p$iso3 <- "TST"
  p2 <- p; p2$iso3 <- "OTHER"; p2$total <- p2$total + 1
  h <- ct_cbam_hs6(rbind(p, p2), c("760110", "760120", "720711", "720712"))
  expect_equal(h$total[h$iso3 == "TST" & h$hs6 == "760120"], 3)
  expect_equal(h$total[h$iso3 == "TST" & h$hs6 == "720712"], 4)
  expect_equal(h$total[h$iso3 == "OTHER" & h$hs6 == "720711"], 3)
})

test_that("unit values use weight units only and pool unnamed Census countries as ROW", {
  q <- data.frame(cty_code = c("-", "5700", "5700", "9999", "5700"), hs10 = c("7601100000", "7601100000", "7601200000", "7601100000", "7601100000"),
                  value = c(100, 3000, 2000, 500, 10), qty = c(1, 1000, 1, 250, 5), unit = c("KG", "KG", "T", "KG", "NO"))
  u <- ct_unit_values(q, c("5700" = "CHN"))
  expect_equal(u$usd_per_t[u$iso3 == "CHN" & u$hs6 == "760110"], 3000)
  expect_equal(u$usd_per_t[u$iso3 == "ROW" & u$hs6 == "760110"], 2000)
  expect_equal(u$usd_per_t[u$iso3 == "ALL" & u$hs6 == "760110"], 3500 / 1.25)
})
