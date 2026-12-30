root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
source(file.path(root, "R", "capability_space", "cs_analysis.R"))
source(file.path(root, "R", "capability_space", "cs_diag_networks.R"))

test_that("country groups and truncation flags", {
  expect_equal(cs_diag_networks_country_group(c("USA", "TWN", "XXX", NA, "CHN")), c("USA", "other", "unknown", "unknown", "CHN"))
  expect_equal(cs_diag_networks_truncation_flag(c(2020, 2023, NA), 2021), c("complete", "incomplete_recent", NA))
  expect_equal(cs_diag_networks_period_end(c("2016-2020", "all")), c(2020L, NA))
})

test_that("has_any matches code prefixes only at list boundaries", {
  x <- c("B60L;H01M", "XB60L", "H10D;Y02T", NA)
  expect_equal(cs_diag_networks_has_any(x, c("B60L")), c(TRUE, FALSE, FALSE, FALSE))
  expect_equal(cs_diag_networks_has_any(x, c("H01L", "H10")), c(FALSE, FALSE, TRUE, FALSE))
})

test_that("co-occurrence matrix is symmetric and links use association strength", {
  cooc <- data.frame(code_a = c("A", "A", "B", "A"), code_b = c("A", "B", "B", "C"), n_patents = c(10, 4, 8, 2))
  m <- cs_diag_networks_cooc_matrix(cooc)
  expect_equal(m["B", "A"], 4); expect_equal(m["A", "B"], 4); expect_equal(m["A", "A"], 10); expect_equal(m["C", "C"], 0)
  l <- cs_diag_networks_links(m)
  expect_equal(nrow(l), 2)
  expect_equal(l$association[l$code_b == "B"], 4 / sqrt(80))
  expect_true(is.na(cs_diag_networks_association(1, 0, 5)))
})

test_that("CPC grouping uses the map then section fallbacks", {
  g <- cs_diag_networks_cpc_group(c("H01M", "G06F", "Y02T", "B60Q", "UNCLASSIFIED", "F16B"), c(H01M = "battery"))
  expect_equal(g[1], "battery"); expect_equal(g[2], "computing (G06)"); expect_equal(g[3], "Y tagging schemes")
  expect_equal(g[4], "other vehicle subclasses (B60/B62)"); expect_match(g[5], "unclassified"); expect_match(g[6], "^other: F")
})

test_that("sector aggregation of rows and output-weighted columns", {
  m <- matrix(1:6, 3, 2, dimnames = list(c("a", "b", "c"), c("x", "y")))
  mp <- data.frame(sector_id = c("s1", "s1", "s2", "s3"), native_code = c("a", "b", "c", "zz"))
  r <- cs_diag_networks_sector_rows(m, mp)
  expect_equal(rownames(r), c("s1", "s2")); expect_equal(unname(r["s1", ]), c(3, 9))
  A <- matrix(c(0.1, 0.2, 0.3, 0.4), 2, 2, dimnames = list(c("c1", "c2"), c("i1", "i2")))
  w <- cs_diag_networks_sector_columns(A, c(i1 = 1, i2 = 3), data.frame(sector_id = c("s", "s"), native_code = c("i1", "i2")))
  expect_equal(unname(w[, "s"]), c((0.1 + 0.9) / 4, (0.2 + 1.2) / 4))
})

test_that("co-location keeps withheld cells missing and enforces min common counties", {
  cty <- data.frame(geo_id = rep(paste0("g", 1:6), 2), sector_id = rep(c("s1", "s2"), each = 6),
                    employment = c(10, 0, 5, 0, 20, 1, 8, 0, NA, 1, 15, 0))
  r <- cs_diag_networks_colocation(cty, min_n = 3)
  expect_equal(r$n_common["s1", "s2"], 5)
  expect_true(r$similarity["s1", "s2"] > 0.8)
  r2 <- cs_diag_networks_colocation(cty, min_n = 6)
  expect_true(is.na(r2$similarity["s1", "s2"]))
})

test_that("relatedness long format round-trips and focal ranks", {
  s <- matrix(c(1, 0.5, 0.2, 0.5, 1, 0.9, 0.2, 0.9, 1), 3, 3, dimnames = list(c("a", "b", "c"), c("a", "b", "c")))
  l <- cs_diag_networks_relatedness_long(s, "m", 7, "n")
  expect_equal(names(l), c("sector_a", "sector_b", "similarity", "method", "n_basis", "note"))
  expect_equal(nrow(l), 3)
  s2 <- cs_diag_networks_long_to_sim(l)
  expect_equal(s2, s)
  rk <- cs_diag_networks_focal_ranks(list(m = s), "a")
  expect_equal(rk$rank[rk$sector == "b"], 1); expect_equal(rk$n_ranked[1], 2)
})

test_that("technology argument, caption coverage and rename helpers", {
  expect_equal(cs_diag_networks_parse_technology(character()), "auto")
  expect_equal(cs_diag_networks_parse_technology(c("--agreement-only", "--technology=grid")), "grid")
  expect_equal(cs_diag_networks_parse_technology("--technology="), "auto")
  expect_equal(cs_diag_networks_caption("Source: x", NULL), "Source: x")
  cap <- cs_diag_networks_caption("Source: x", paste(rep("word", 60), collapse = " "), width = 80)
  expect_match(cap, "^Source: x\nword")
  expect_true(all(nchar(strsplit(cap, "\n")[[1]]) <= 80))
  expect_equal(cs_diag_networks_rename(c("a", "b", "c"), list(a = "A", c = "C")), c("A", "b", "C"))
  expect_equal(cs_diag_networks_rename(c("a", "b"), NULL), c("a", "b"))
})

test_that("final-demand labels and user groups follow spec order (codes, regexes, fallbacks)", {
  fdl <- list(F01000 = "PCE", F02E00 = "PFI equipment", "^F02" = "PFI other", "^F(06|07|10)[ESN]00$" = "Gov investment")
  expect_equal(cs_diag_networks_fd_label(c("F01000", "F02E00", "F02S00", "F10E00", "F10C00"), fdl),
               c("PCE", "PFI equipment", "PFI other", "Gov investment", "F10C00"))
  groups <- list("Utilities" = c("221100"), "Power structures" = c("233240"), "Construction" = list(pattern = "^23"),
                 "Manufacturing" = list(pattern = "^3[1-3]"))
  codes <- c("221100", "233240", "233210", "335311", "541100", "F02E00")
  expect_equal(cs_diag_networks_user_group(codes, groups, fd_codes = "F02E00", fd_labels = fdl),
               c("Utilities", "Power structures", "Construction", "Manufacturing", "Other industries", "PFI equipment"))
  expect_true(cs_diag_networks_code_match("2332A0", list(pattern = "^23")))
  expect_false(cs_diag_networks_code_match("2332A0", c("233240")))
})

test_that("channel sums add use-table columns and divide by the total", {
  U <- matrix(c(1, 2, 3, 4, 10, 20), nrow = 2, dimnames = list(c("335", "331"), c("22", "23", "F02E")))
  ch <- cs_diag_networks_channel_sums(U, "335", list(util = "22", inv = c("F02E", "F02S"), both = c("22", "23")), total = 20)
  expect_equal(ch$value, c(1, 10, 4)); expect_equal(ch$share, c(0.05, 0.5, 0.2))
  expect_true(all(is.na(cs_diag_networks_channel_sums(U, "335", list(a = "22"), total = 0)$share)))
})

test_that("CSV domains follow the scope layers and the optional explicit list", {
  sc <- data.frame(domain = c("battery", "battery", "adjacent_grid", "smart_grid"))
  ly <- c("auto", "auto", "auto", "grid")
  expect_equal(cs_diag_networks_csv_domains(sc, NULL, list("auto"), ly), c("adjacent_grid", "battery"))
  expect_equal(cs_diag_networks_csv_domains(sc, list("smart_grid", "battery"), NULL, ly), c("battery", "smart_grid"))
  expect_equal(cs_diag_networks_csv_domains(sc, NULL, NULL, ly), c("adjacent_grid", "battery", "smart_grid"))
})

test_that("co-location universes are explicit lists holding every mapped code; auto has no grid-only code", {
  skip_if_not_installed("yaml")
  conc <- file.path(root, "data", "capability_space", "concordances")
  rd <- function(f) utils::read.csv(file.path(conc, f), colClasses = "character")
  univ <- lapply(c(auto = "auto", grid = "grid"), function(t) unlist(yaml::read_yaml(
    file.path(root, "config", "capability_space", "technologies", t, "networks.yml"))$E$colocation_universe_naics))
  shared <- rd("relatedness_sectors_colocation.csv")$native_code
  extra <- rd("relatedness_sectors_grid_extension.csv")
  expect_true(all(shared %in% univ$auto))
  expect_true(all(c(shared, extra$native_code[extra$method == "colocation"]) %in% univ$grid))
  expect_false(any(c("335311", "335313", "335314", "335999", "33592", "33593", "331110") %in% univ$auto))
  expect_true(all(univ$auto %in% univ$grid))
})
