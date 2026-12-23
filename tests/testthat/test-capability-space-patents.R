root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
# CI does not install data.table; the tests that need it skip there.
if (requireNamespace("data.table", quietly = TRUE)) suppressPackageStartupMessages(library(data.table))
source(file.path(root, "R", "capability_space", "cs_schema.R"))
source(file.path(root, "R", "capability_space", "cs_patents.R"))

test_that("numeric ids keep utility patents only and years are sanitised", {
  expect_identical(cs_patents_numeric_id(c("10000000", "D1006496", "RE49000", "PP123", NA)),
                   c(10000000L, NA, NA, NA, NA))
  expect_identical(cs_patents_year(c("2023-01-03", "1074-08-14", NA, "")), c(2023L, NA, NA, NA))
  expect_identical(cs_patents_period5(c(1976, 1980, 1981, 2025, 1970)),
                   c("1976-1980", "1976-1980", "1981-1985", "2021-2025", NA))
  expect_identical(cs_patents_main_group("H01M10/052"), "H01M10")
  expect_identical(cs_patents_subclass("H01M10/052"), "H01M")
})

test_that("scope matching takes the longest prefix", {
  scope <- data.frame(scope_id = c("BAT", "BAT10", "EV6", "Y10", "AER"),
                      cpc_prefix = c("H01M", "H01M10/", "Y02T10/6", "Y02T10/", "B64"))
  got <- cs_patents_scope_match(c("H01M10/052", "H01M4/36", "Y02T10/64", "Y02T10/40", "B64C27/00", "H01L29/66", "H01M100/1"), scope)
  expect_identical(got, c("BAT10", "BAT", "EV6", "Y10", "AER", NA, "BAT"))
})

test_that("ISO2 -> ISO3 maps unknowns to XXX and keeps Namibia", {
  conc <- data.frame(iso2 = c("US", "NA", "SU"), iso3 = c("USA", "NAM", "SUN"))
  expect_identical(cs_patents_iso3(c("US", "NA", "SU", "ZZ", NA), conc), c("USA", "NAM", "SUN", "XXX", "XXX"))
})

test_that("inventor shares sum to one per patent; whole counts once per country", {
  skip_if_not_installed("data.table")
  inv <- data.frame(patent_id = c(1L, 1L, 1L, 2L), country = c("USA", "USA", "JPN", "DEU"))
  sh <- cs_patents_inventor_shares(inv)
  expect_equal(sh[patent_id == 1 & country == "USA", frac], 2 / 3)
  expect_equal(sh[, sum(frac), by = patent_id]$V1, c(1, 1))
  expect_equal(sh[patent_id == 1, sum(whole)], 2)
})

test_that("counts by code x year x country use fractional shares and unknown country", {
  skip_if_not_installed("data.table")
  codes <- data.frame(patent_id = c(1L, 1L, 2L, 3L), code = c("H01M", "B60L", "H01M", "H01M"))
  yrs <- data.frame(patent_id = 1:3, year = c(2023L, 2023L, 2024L))
  sh <- cs_patents_inventor_shares(data.frame(patent_id = c(1L, 1L, 2L), country = c("USA", "JPN", "USA")))
  cnt <- cs_patents_count_by(codes, yrs, sh)
  expect_equal(cnt[code == "H01M" & year == 2023 & country == "USA", frac], 1.5)
  expect_equal(cnt[code == "H01M" & year == 2023 & country == "USA", whole], 2)
  expect_equal(cnt[code == "H01M" & year == 2024 & country == "XXX", frac], 1)
  expect_equal(cnt[code == "H01M", sum(frac)], 3)
})

test_that("co-occurrence counts pairs and diagonal, fractional weights sum to patents", {
  skip_if_not_installed("data.table")
  codes <- data.frame(patent_id = c(1L, 1L, 1L, 2L), code = c("A", "B", "C", "A"))
  per <- data.frame(patent_id = 1:2, period = "2021-2025")
  co <- cs_patents_cooccurrence(codes, per)
  expect_equal(co[code_a == "A" & code_b == "A", n_patents], 2)
  expect_equal(co[code_a == "A" & code_b == "B", n_patents], 1)
  expect_equal(sum(co$frac_patents), 2)
  expect_false(any(co$code_a > co$code_b))
})

test_that("citation flows split each citation over code combinations", {
  skip_if_not_installed("data.table")
  cites <- data.frame(citing = c(1L, 1L), cited = c(10L, 11L), period = "2021-2025")
  a <- data.frame(patent_id = 1L, code = c("B60L", "H01M"))
  b <- data.frame(patent_id = 10L, code = "H01M")
  f <- cs_patents_citation_flows(cites, a, b, by = "period")
  expect_equal(sum(f$frac), 2)
  expect_equal(f[code_citing == "B60L" & code_cited == "UNCLASSIFIED", frac], 0.5)
  expect_equal(f[code_cited == "H01M", sum(whole)], 2)
  expect_true(all(f$period == "2021-2025"))
})

test_that("firm groups and assignee types", {
  g <- data.frame(firm_group = c("Toyota group", "CATL", "Tesla"), pattern = c("^TOYOTA", "CONTEMPORARY AMPEREX", "^TESLA(,? INC| MOTORS)?\\b"))
  expect_identical(cs_patents_firm_group(c("Toyota Jidosha Kabushiki Kaisha", "Contemporary Amperex Technology Co., Limited",
                                           "Tesla, Inc.", "Nikola Tesla Foundation", NA), g),
                   c("Toyota group", "CATL", "Tesla", NA, NA))
  expect_identical(cs_patents_assignee_type(c(2, 3, 13, NA)), c("us_company", "foreign_company", "foreign_company", "unknown"))
})

test_that("counts convert to schema-valid observations", {
  skip_if_not_installed("data.table")
  cnt <- data.frame(code = c("ALL", "H01M"), year = 2023L, country = c("USA", "XXX"), whole = c(5, 1), frac = c(4.5, 1))
  o <- cs_patents_counts_to_obs(cnt, "frac", "uspto_pv.grants_frac", "test")
  o <- cs_make_observations(o, defaults = list(source_id = "uspto_patentsview", vintage = "2026-12-15",
                                               extraction_date = "2026-12-15", evidence_type = "derived"))
  expect_identical(o$classification_system, c("NONE", "CPC_PATENT"))
  expect_identical(o$quality_flag, c("good", "caution"))
  expect_identical(o$status, c("reported", "reported"))
  expect_equal(nrow(cs_check_observations(o, data.frame(indicator_id = "uspto_pv.grants_frac"))), 0)
})

test_that("modal country ignores blanks and geocoding outliers", {
  skip_if_not_installed("data.table")
  m <- cs_patents_modal_country(c("a", "a", "a", "b", "c"), c("JPN", "PRK", "", NA, "USA"), c(10, 1, 50, 3, 2))
  expect_equal(m, c("JPN", "JPN", "JPN", NA, "USA"))
})

test_that("scope layers keep separate longest-prefix hierarchies (grid rows never steal auto codes)", {
  scope <- data.frame(scope_id = c("ADJ-H02J3", "MAT-C22C", "GRD-H02J3", "GRD-H02J3-36", "GRD-C22C38", "GRD-C21D8-12", "GRD-H01T4"),
                      cpc_prefix = c("H02J3/", "C22C", "H02J3/", "H02J3/36", "C22C38/", "C21D8/12", "H01T4/"))
  expect_identical(cs_patents_scope_layer(scope$scope_id), c("auto", "auto", "grid", "grid", "grid", "grid", "grid"))
  codes <- c("H02J3/381", "H02J3/36", "C22C38/02", "C22C21/00", "C21D8/1233", "C21D8/02", "H01T4/08", "H01T13/20", "H02J7/00")
  m <- cs_patents_scope_match_layered(codes, scope)
  m <- m[order(m$row, m$layer), ]
  expect_identical(m$row, c(1L, 1L, 2L, 2L, 3L, 3L, 4L, 5L, 7L))
  expect_identical(m$scope_id, c("ADJ-H02J3", "GRD-H02J3", "ADJ-H02J3", "GRD-H02J3-36", "MAT-C22C", "GRD-C22C38",
                                 "MAT-C22C", "GRD-C21D8-12", "GRD-H01T4"))
  # Auto-layer result is identical to matching against the auto rows alone
  auto <- m[m$layer == "auto", ]
  ref <- cs_patents_scope_match(codes, scope[1:2, ])
  expect_identical(auto$scope_id, ref[!is.na(ref)])
  expect_equal(nrow(cs_patents_scope_match_layered(c("A01B1/00", NA), scope)), 0L)
})

test_that("scope check flags duplicate ids, dead duplicate prefixes and domains spanning layers", {
  ok <- data.frame(scope_id = c("ADJ-H02J3", "GRD-H02J3"), cpc_prefix = c("H02J3/", "H02J3/"), domain = c("adjacent_grid", "smart_grid"))
  expect_equal(nrow(cs_patents_scope_check(ok)), 0L)
  bad <- data.frame(scope_id = c("GRD-A", "GRD-A", "GRD-B", "PWR-X"), cpc_prefix = c("H02B", "H02H", "H02B", "H02M"),
                    domain = c("grid_switchgear_protection", "grid_switchgear_protection", "grid_switchgear_protection", "grid_switchgear_protection"))
  iss <- cs_patents_scope_check(bad)
  expect_setequal(iss$check, c("duplicate_scope_id", "duplicate_prefix_in_layer", "domain_in_several_layers"))
})

test_that("the shipped scope list passes the integrity check", {
  sc <- utils::read.csv(file.path(root, "data", "capability_space", "concordances", "patents_cpc_scope.csv"), stringsAsFactors = FALSE)
  expect_equal(nrow(cs_patents_scope_check(sc)), 0L)
  expect_true(all(c("grid_transformers", "grid_switchgear_protection", "grid_cables_insulation", "grid_power_electronics",
                    "smart_grid", "electrical_steel") %in% sc$domain[startsWith(sc$scope_id, "GRD-")]))
})

test_that("scope sets: the unsuffixed set is the auto layer, others are named by suffix", {
  auto <- list(layers = "auto", table_suffix = ""); grid <- list(layers = c("grid", "auto"), table_suffix = "_auto_grid")
  st <- cs_patents_scope_sets(list(grid, NULL, auto, auto), c("auto", "grid"))
  expect_equal(vapply(st, function(s) s$suffix, ""), c("", "_auto_grid"))
  expect_equal(st[[1]]$layers, "auto"); expect_equal(st[[2]]$layers, c("auto", "grid"))
  expect_error(cs_patents_scope_sets(list(grid), c("auto", "grid")), "table_suffix ''")
  expect_error(cs_patents_scope_sets(list(auto, list(layers = "wind", table_suffix = "_w")), c("auto", "grid")), "unknown")
  expect_error(cs_patents_scope_sets(list(auto, list(layers = "grid", table_suffix = "")), c("auto", "grid")), "two different")
  expect_equal(cs_patents_scope_table("patents_in_scope", auto), "patents_in_scope")
  expect_equal(cs_patents_scope_table("patents_in_scope", grid), "patents_in_scope_auto_grid")
  expect_equal(cs_patents_scope_table("patents_in_scope", NULL), "patents_in_scope")
})

test_that("shipped technology specs: auto uses the auto layer only and excludes every grid domain", {
  skip_if_not_installed("yaml")
  sc <- utils::read.csv(file.path(root, "data", "capability_space", "concordances", "patents_cpc_scope.csv"), stringsAsFactors = FALSE)
  spec <- lapply(c(auto = "auto", grid = "grid"), function(t)
    yaml::read_yaml(file.path(root, "config", "capability_space", "technologies", t, "networks.yml"))$D)
  st <- cs_patents_scope_sets(lapply(spec, function(d) d$patent_scope), unique(cs_patents_scope_layer(sc$scope_id)))
  expect_identical(st[[1]], list(suffix = "", layers = "auto"))
  expect_equal(unlist(spec$auto$csv_domain_layers), "auto")
  dom <- cs_patents_layer_domains(sc, "auto")
  expect_true(all(unlist(spec$auto$main_domains) %in% dom))
  expect_length(intersect(dom, cs_patents_layer_domains(sc, "grid")), 0)
})
