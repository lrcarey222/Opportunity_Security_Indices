# Tariff faced by each supplier (R/strategic_position/tariffs_faced.R) on hand-worked examples.

tf_root <- normalizePath(test_path("..", ".."), winslash = "/", mustWork = TRUE)
source(file.path(tf_root, "R", "strategic_position", "tariffs_faced.R"), local = FALSE)

wits <- function(...) {
  x <- data.frame(..., stringsAsFactors = FALSE)
  for (k in c("year", "simple_avg")) x[[k]] <- as.numeric(x[[k]])
  x
}
tf_bilateral <- wits(
  reporter_iso = "KOR",
  partner_code = c("000", "000", "840", "A84", "N52", "000", "840"),
  hs6 = c("850760", "850760", "850760", "850760", "850760", "854140", "854140"),
  year = 2021,
  datatype = c("reported", "aveestimated", "reported", "reported", "reported", "reported", "reported"),
  tariff_type = c("MFN", "MFN", "PREF", "PREF", "PREF", "MFN", "PREF"),
  simple_avg = c(7, 8, 0, 2, 5, 6, 1)
)
tf_latest <- wits(reporter_iso = "KOR", partner_code = "000", hs6 = c("850760", "854143"), year = 2023,
                  datatype = "aveestimated", tariff_type = "MFN", simple_avg = c(8, 4))
tf_groups <- data.frame(code = c("A84", "N52", "C15"), importers = c("", "", "KOR"), members = c("EU27", "VNM;USA", "IND"),
                        status = c("member", "member", "possible"), stringsAsFactors = FALSE)

test_that("MFN takes the latest year, and ad valorem equivalents before reported rates", {
  m <- tf_mfn(tf_bilateral, tf_latest)
  expect_equal(m$mfn[m$hs6 == "850760"], 8)
  expect_equal(m$mfn_year[m$hs6 == "850760"], 2023)
  expect_equal(m$mfn[m$hs6 == "854140"], 6)
  expect_equal(tf_mfn(tf_bilateral, tf_latest[0, ])$mfn[1], 8)
  # A new code takes its parent's rate only where no schedule lists it.
  k <- c("854143" = "854140", "854142" = "854140")
  p <- tf_mfn(tf_bilateral, tf_latest, k)
  expect_equal(p$mfn[p$hs6 == "854143"], 4)
  expect_equal(p$mfn[p$hs6 == "854142"], 6)
  expect_true(p$mfn_from_parent[p$hs6 == "854142"])
})

test_that("preferences expand groups, keep the lowest rate and carry to new codes", {
  p <- tf_preferences(tf_bilateral, c("840" = "USA"), tf_groups, c("854143" = "854140"))
  one <- function(e, h) p[p$exporter == e & p$hs6 == h, ]
  expect_equal(one("USA", "850760")$pref, 0)
  expect_equal(one("USA", "850760")$pref_basis, "direct")
  expect_equal(one("DEU", "850760")$pref, 2)
  expect_equal(sum(p$exporter %in% TF_EU27 & p$hs6 == "850760"), 27)
  expect_equal(one("VNM", "850760")$pref, 5)
  expect_equal(one("USA", "854143")$pref, 1)
  expect_true(one("USA", "854143")$pref_from_parent)
  expect_false("IND" %in% p$exporter)  # a presumed member gets no preference
  expect_equal(anyDuplicated(p[c("importer", "exporter", "hs6")]), 0)
})

test_that("a group limited to one importer applies only there", {
  g <- data.frame(code = "A84", importers = "JPN", members = "EU27", status = "member", stringsAsFactors = FALSE)
  expect_false(any(tf_preferences(tf_bilateral, c("840" = "USA"), g)$exporter %in% TF_EU27))
})

test_that("a preference never raises the rate above MFN", {
  mfn <- data.frame(importer = "KOR", hs6 = "850760", mfn = 3, mfn_year = 2023)
  p <- tf_preferences(tf_bilateral, c("840" = "USA"), tf_groups)
  b <- tf_baseline_rates(mfn, p, c("USA", "VNM", "CHN", "KOR"))
  expect_equal(b$rate[match(c("USA", "VNM", "CHN"), b$exporter)], c(0, 3, 3))
  expect_equal(b$basis[match(c("USA", "VNM"), b$exporter)], c("direct", "mfn"))
  expect_false("KOR" %in% b$exporter)
  # A seller outside the supplier list still counts among the rivals; one that sells nothing does not appear.
  sold <- data.frame(importer = "KOR", exporter = c("MYS", "CHN"), hs6 = "850760", value = 1)
  more <- tf_baseline_rates(mfn, p, c("USA", "CHN"), sold)
  expect_setequal(more$exporter, c("USA", "CHN", "MYS"))
  expect_equal(nrow(more), 3)
})

test_that("an MFN rise after the preference year is marked for partners without a recorded preference", {
  now <- data.frame(importer = "IND", hs6 = c("854143", "850760"), mfn = c(40, 10))
  then <- data.frame(importer = "IND", hs6 = c("854143", "850760"), mfn = c(0, 10))
  p <- data.frame(importer = "IND", exporter = "VNM", hs6 = "850760", pref = 0, pref_basis = "group")
  b <- tf_baseline_rates(now, p, c("VNM", "CHN"), mfn_then = then)
  at <- function(e, h) b$basis[b$exporter == e & b$hs6 == h]
  expect_equal(at("VNM", "854143"), "mfn_raised")
  expect_equal(at("VNM", "850760"), "group")
  expect_equal(at("CHN", "854143"), "mfn")  # no preferences here at all: the raised rate applies
  z <- tf_cells(b, data.frame(importer = "IND", exporter = "CHN", hs6 = c("854143", "850760"), value = c(30, 70)),
                data.frame(tech = "T", stage = "S", hs6 = c("854143", "850760")))
  expect_equal(z$raised[z$exporter == "VNM"], 0.3)
})

test_that("pairs with a newer agreement or a presumed scheme are flagged both ways, once", {
  newer <- data.frame(agreement = c("A", "Old"), side_a = c("KOR", "KOR"), side_b = c("IDN", "AUS"),
                      effective_date = c("2023-01-01", "2020-01-01"), stringsAsFactors = FALSE)
  bil <- rbind(tf_bilateral, transform(tf_bilateral[5, ], partner_code = "C15"))
  p <- tf_possible(newer, tf_groups, bil)
  expect_true(any(p$importer == "KOR" & p$exporter == "IDN" & p$reason == "A"))
  expect_true(any(p$importer == "IDN" & p$exporter == "KOR"))
  expect_false(any(p$importer == "KOR" & p$exporter == "AUS"))
  expect_true(any(p$importer == "KOR" & p$exporter == "IND" & grepl("unconfirmed", p$reason)))
})

test_that("imports use own declarations, else mirrors, and drop trade inside the EU", {
  d <- data.frame(reporter_iso = c("KOR", "CHN", "CHN", "DEU", "DEU", "FRA"), partner_iso = c("CHN", "KOR", "VNM", "FRA", "CHN", "CHN"),
                  flow_direction = c("import", "export", "export", "import", "import", "import"), cmd_code = "850760",
                  primary_value = c(100, 90, 50, 30, 20, 5), stringsAsFactors = FALSE)
  m <- tf_imports(d, c("KOR", "VNM", "EUN"), 1.1)
  expect_equal(m$value[m$importer == "KOR"], 100)
  expect_equal(m$value[m$importer == "VNM"], 55)
  expect_equal(m$source[m$importer == "VNM"], "mirror")
  expect_equal(m$value[m$importer == "EUN"], 25)
  expect_false("FRA" %in% m$exporter)
})

test_that("cell tariff uses common weights; margin compares with what rivals pay", {
  basket <- data.frame(tech = "Batteries", stage = "Assembly", hs6 = c("850760", "850790"))
  imp <- data.frame(importer = "USA", exporter = c("CHN", "KOR", "CHN"), hs6 = c("850760", "850760", "850790"), value = c(60, 20, 20))
  r <- expand.grid(exporter = c("CHN", "KOR", "JPN"), hs6 = c("850760", "850790"), stringsAsFactors = FALSE)
  r$importer <- "USA"
  r$rate <- c(30, 10, 0, 50, 20, 5)
  r$basis <- "month"
  z <- tf_cells(r, imp, basket)
  at <- function(e, k) z[[k]][z$exporter == e]
  expect_equal(at("KOR", "tariff"), 0.8 * 10 + 0.2 * 20)
  expect_equal(at("JPN", "tariff"), 0.8 * 0 + 0.2 * 5)       # a supplier with no sales still has a tariff
  expect_equal(at("JPN", "margin"), 0.8 * 25 + 0.2 * 45)     # rivals of 850760 pay (60*30 + 20*10)/80 = 25
  expect_equal(at("KOR", "margin"), 0.8 * 20 + 0.2 * 30)
  expect_equal(at("KOR", "margin_china"), 0.8 * 20 + 0.2 * 30)
  expect_true(is.na(at("CHN", "margin_china")))
  expect_equal(at("CHN", "margin"), 10 - 30)                 # nobody else sells 850790: compared on 850760 only
  expect_equal(at("CHN", "coverage_rivals"), 0.8)
  expect_equal(at("CHN", "share"), 0.8)
  # Below the coverage floor nothing is reported.
  low <- tf_cells(r[r$hs6 == "850790", ], imp, basket)
  expect_true(all(is.na(low$tariff)))
})

test_that("collected US rates pool earlier months only where the data month is empty", {
  rows <- data.frame(exporter = c("KOR", "KOR", "JPN"), hs6 = "850760", time = c("2026-08", "2026-07", "2026-06"),
                     value = c(100, 100, 50), duty = c(20, 5, 5))
  u <- tf_us_collected_rates(rows, "2026-08", 3)
  expect_equal(u$rate[u$exporter == "KOR"], 20)
  expect_equal(u$rate[u$exporter == "JPN"], 10)
  expect_equal(u$basis[u$exporter == "JPN"], "pooled")
  expect_equal(nrow(tf_us_collected_rates(rows, "2026-08", 1)), 1)
})

test_that("reference files are well formed", {
  rd <- function(f) utils::read.csv(file.path(tf_root, "data", "reference", f), colClasses = "character", na.strings = character())
  imp <- rd("tariff_importers.csv")
  expect_equal(anyDuplicated(imp$iso3), 0)
  g <- rd("tariff_preference_groups.csv")
  expect_true(all(g$status %in% c("member", "possible", "unresolved")))
  expect_equal(anyDuplicated(g[c("code", "importers")]), 0)
  expect_true(all(nzchar(g$basis)))
  expect_true(all(grepl("^[A-Z]{3}$", tf_members(g$members))))
  a <- rd("tariff_newer_agreements.csv")
  expect_true(all(grepl("^\\d{4}-\\d{2}-\\d{2}$", a$effective_date)))
  expect_true(all(grepl("^[A-Z]{3}$", tf_members(c(a$side_a, a$side_b)))))
})
