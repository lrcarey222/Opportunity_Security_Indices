source(file.path(testthat::test_path("..", ".."), "R", "trade_fence_explainer", "ustr_proposal.R"))

econ <- data.frame(economy_code = c("EU", "VNM", "CHN", "IND"), rate_base_pct = c("15", "35", "20", "25"), rule_base = c("mfn_301", "s301", "fl301", "s301"),
                   rate_high_pct = c("20", "35", "40", "25"), rule_high = c("mfn_301", "s301", "fl301", "s301"), rate_if_agreement_pct = c("", "20", "", "17"),
                   stringsAsFactors = FALSE)
hts <- data.frame(economy_code = c("EU", "VNM", "CHN", "CHN"), annex = c("annex", "annex", "annex_a", "annex_b"),
                  hts = c("2603.00.00", "2603.00.00", "2603.00.00", "8501.10.20"), stringsAsFactors = FALSE)
eu27 <- c("DEU", "FRA")

test_that("netting follows each notice: all-in for framework partners, on top of MFN for others, forced-labour only for China", {
  a <- tfe_ustr_added(hs10 = c("8504400000", "8504400000", "8504400000", "8504400000", "8504400000"), iso3 = c("DEU", "VNM", "CHN", "MEX", "IND"),
                      s232 = "none", mfn = c(2, 2, 2, 2, 2), ex301 = c(8, 12.5, 30, 10, 10), fl301 = c(0, 0, 12.5, 0, 0), econ = econ, hts = hts,
                      scenario = "base", eu27 = eu27)
  expect_equal(a$added, c(15 - 2 - 8, 35 - 12.5, 20 - 12.5, 0, 25 - 10))
  expect_equal(a$economy, c("EU", "VNM", "CHN", NA, "IND"))
  expect_equal(a$exempt_reason[4], "not a USTR target")
  # an all-in rate already reached gives nothing
  b <- tfe_ustr_added("8504400000", "FRA", "none", mfn = 6, ex301 = 10, fl301 = 0, econ = econ, hts = hts, scenario = "base", eu27 = eu27)
  expect_equal(b$added, 0)
})

test_that("annex and Section 232 goods are exempt except for China, whose annexes are a 10% rate and an exemption", {
  a <- tfe_ustr_added(hs10 = c("2603000010", "7208100000", "2603000010", "7208100000", "8501102000", "8541430010"),
                      iso3 = c("VNM", "VNM", "CHN", "CHN", "CHN", "VNM"), s232 = c("none", "232 metals", "none", "232 metals", "none", "none"),
                      mfn = 0, ex301 = 0, fl301 = 0, econ = econ, hts = hts, scenario = "base", eu27 = eu27)
  expect_equal(a$exempt_reason, c("annex", "Section 232 category", "", "", "China Annex B", ""))
  expect_equal(a$added, c(0, 0, 10, 20, 0, 35))     # China Annex A 10%; China metals not carved out; PV modules not exempt
  h <- tfe_ustr_added(c("2603000010", "8501102000"), c("CHN", "CHN"), "none", 0, 0, 0, econ, hts, "high", eu27)
  expect_equal(h$added, c(40, 40))                   # the high case is 40% on all goods of China
  d <- tfe_ustr_added("8504400000", c("VNM", "IND"), "none", 0, c(12.5, 10), 0, econ, hts, "deal", eu27)
  expect_equal(d$added, c(20 - 12.5, 17 - 10))
})

test_that("semiconductors, heavy vehicles and pharmaceuticals count as listed Section 232 categories; polysilicon derivatives do not", {
  expect_equal(tfe_ustr_232_exempt(c("8542310000", "8541100000", "8541420010", "8704210000", "3004900000", "8504400000"), "none"),
               c(TRUE, TRUE, FALSE, TRUE, TRUE, FALSE))
  expect_equal(tfe_hts8("8541430010"), "8541.43.00")
})
