# Cost evidence (R/cost_evidence/cost_evidence.R): published production costs read as a gap to China within one source.

ce_root <- function() normalizePath(test_path("..", ".."), winslash = "/", mustWork = TRUE)
source(file.path(ce_root(), "R", "cost_evidence", "cost_evidence.R"))
ce_read <- function(...) utils::read.csv(file.path(ce_root(), ...), stringsAsFactors = FALSE, na.strings = c("", "NA"), encoding = "UTF-8")
ce_rows <- ce_read("data", "reference", "cost_evidence", "cost_evidence.csv")
ce_cfg <- yaml::read_yaml(file.path(ce_root(), "config", "cost_evidence.yml"))
ce_etp <- ce_read("data", "reference", "handbook", "iea_etp_2026_extract.csv")

test_that("the shipped table is sound", {
  expect_identical(ce_problems(ce_rows, ce_cfg), character())
})

test_that("each kind of mistake in the table is caught", {
  broken <- function(edit) { d <- ce_rows; d <- edit(d); paste(ce_problems(d, ce_cfg), collapse = " | ") }
  at <- function(id) which(ce_rows$row_id == id)
  expect_match(broken(function(d) { d$row_id[2] <- d$row_id[1]; d }), "duplicate row_id")
  expect_match(broken(function(d) { d$source[1] <- "nobody"; d }), "unknown source")
  expect_match(broken(function(d) { d$locator[1] <- NA; d }), "no locator")
  expect_match(broken(function(d) { d$compare_to[at("CELL-STF-USA")] <- "CELL-TUM-CHN"; d }), "must share the product, source and unit")
  expect_match(broken(function(d) { d$compare_to[at("CELL-STF-USA")] <- "CELL-STF-DEU"; d }), "not a China row")
  expect_match(broken(function(d) { d$gap_stated[at("CELL-STF-USA")] <- 16; d }), "either a value or a stated gap")
  # a cost set against a price, or a figure after tax credits, may be shown but never counted as an estimate
  expect_match(broken(function(d) { d$role[at("MODC-IEA26-USA")] <- "estimate"; d }), "must compare cost with cost")
  expect_match(broken(function(d) { d$role[at("CELL-TUM-USA45X")] <- "estimate"; d }), "before credits or improvements")
  expect_match(broken(function(d) { d$compare_basis[at("CELL-STF-USA")] <- NA; d }), "unknown compare_basis: CELL-STF-USA")   # named, not an R error
  expect_match(broken(function(d) { d$unit[at("CELL-STF-USA")] <- NA; d }), "without a unit: CELL-STF-USA")
  expect_match(broken(function(d) { i <- at("MODC-IEA26-USA"); d$role[i] <- "estimate"; d$compare_basis[i] <- "cost_vs_cost"; d }),
               "own cost in China: MODC-IEA26-USA")
  expect_match(broken(function(d) { d$role[at("CELL-IEA24-USA")] <- "estimate"; d }), "keep the newer edition as the estimate: CELL-IEA24-USA, CELL-IEA26-USA")
  # two editions that name one region differently ("Other Southeast Asia", "Southeast Asia") are still one publisher
  expect_match(broken(function(d) { d$role[at("CELL-IEA24-SEA")] <- "estimate"; n <- d[at("CELL-IEA26-KOR"), ]; n$row_id <- "NEW"
                                    n$economy <- "Southeast Asia"; n$group <- "SEA"; rbind(d, n) }), "keep the newer edition as the estimate: CELL-IEA24-SEA, NEW")
  expect_match(broken(function(d) { d$note[at("MODC-IEA24-USA")] <- NA; d }), "needs a note saying why: MODC-IEA24-USA")
  expect_match(ce_problems(ce_rows[setdiff(names(ce_rows), "unit")], ce_cfg), "missing columns: unit")
})

test_that("a gap is computed within one source, or taken as stated", {
  d <- ce_add_gaps(ce_rows)
  g <- setNames(d$gap_pct, d$row_id)
  expect_equal(unname(g["CELL-STF-USA"]), 100 * (92.03 / 79.04 - 1))
  expect_equal(unname(g["POLY-NLR-USA"]), 140)
  expect_equal(unname(g["POLY-IEA26-USA"]), 15)   # as the source states it
  expect_true(all(is.na(g[d$group == "CHN"])))
  expect_false(anyNA(g[d$group != "CHN"]))
  # a gap that is exactly on a limit must not fall under it through floating-point noise
  e <- ce_rows[match(c("CELL-IEA24-CHN", "CELL-IEA24-IND"), ce_rows$row_id), ]
  for (base in c(100, 20, 10, 40)) {
    e$value <- c(base, base * 1.15)
    expect_equal(ce_band(ce_add_gaps(e)$gap_pct[2], ce_cfg$bands), "material")
  }
})

test_that("readings name one band, a span of neighbours, or a disagreement", {
  b <- list(small_max = 15, large_min = 50, dispute_spread = 50)
  st <- function(...) ce_reading(c(...), letters[seq_along(c(...))], b)$status
  expect_equal(st(-3, 6), "small")
  expect_equal(st(15), "material"); expect_equal(st(50), "material")   # both limits belong to the middle band
  expect_equal(st(33, 52), "material_to_large")
  expect_equal(st(8, 27), "small_to_material")
  expect_equal(st(14, 60), "small_to_large")
  expect_equal(st(15, 140), "disputed")
  expect_equal(st(64, 181), "large")                                   # far apart, but every source says large
  expect_equal(st(), "not_measured")
  r <- ce_reading(c(41, 50), c("IEA", "IEA"), b)
  expect_equal(r$n_publishers, 1L); expect_equal(r$n_estimates, 2L)
  expect_equal(ce_reading(c(14, 88), c("IEA", "IEA"), b)$status, "small_to_large")   # one publisher cannot disagree with itself
})

test_that("the IRENA and IEA rows still match the files they were taken from", {
  ir <- ce_read("data", "reference", "cost_evidence", "irena_solar_recalculated.csv")
  mine <- ce_rows[ce_rows$source == "irena_solar", ]
  m <- match(paste(mine$product, mine$economy), paste(ir$product, ir$economy))
  expect_false(anyNA(m)); expect_equal(nrow(mine), nrow(ir))
  expect_equal(mine$value, ir$value[m]); expect_equal(mine$unit, ir$unit[m])
  pub <- ir[!is.na(ir$published_total), ]
  expect_equal(nrow(pub), 4L); expect_equal(round(pub$value, 3), pub$published_total)

  # the IEA 2026 text figures sit in the shared extract; the others are measured from bars and checked against the text
  measured <- ce_rows$source == "iea_etp_2026" & ce_rows$extraction == "chart_measured"
  iea <- ce_rows[ce_rows$source == "iea_etp_2026" & !measured, ]
  id <- sub(".*(ETP26-\\d+).*", "\\1", iea$locator)
  e <- match(id, ce_etp$etp_id)
  expect_false(anyNA(e))
  expect_equal(ifelse(is.na(iea$value), iea$gap_stated, iea$value), ce_etp$value[e])
  v <- setNames(ce_rows$value, ce_rows$row_id)
  expect_equal(unname(v["MODC-IEA26-CHN"] / v["MODC-IEA26-EU"]), 0.5, tolerance = 0.06)        # "about half those in the European Union"
  expect_equal(unname(1 - v["MODC-IEA26-CHN"] / v["MODC-IEA26-IND"]), 0.2, tolerance = 0.06)   # "almost one-fifth less than in India"
  expect_equal(unname(v["CELL-IEA26-USA"] / v["CELL-IEA26-CHN"]), 1.5, tolerance = 0.03)       # "about 50% higher"
  expect_equal(unname(v["CELL-IEA26-EU"] / v["CELL-IEA26-CHN"]), 1.5, tolerance = 0.03)
  expect_equal(unname(v["CELL-IEA26-KOR"] / v["CELL-IEA26-CHN"]), 1.2, tolerance = 0.03)       # "around one-fifth higher"
  expect_equal(unname(v["CELL-IEA26-USA"] - v["CELL-IEA26-USACR24"]), 35, tolerance = 0.01)    # the credit, "up to USD 35/kWh"
  expect_equal(sum(measured), 9L)
})

test_that("capacity outside China comes from the IEA extract", {
  cap <- ce_capacity(list(share = "ETP26-016", world = "ETP26-005", covers = "cells"), ce_etp)
  expect_equal(cap$china_share, 85); expect_equal(cap$world$outside_china, 3.4 * 0.15)
  expect_equal(ce_capacity(list(share = "ETP26-019", covers = "cathode"), ce_etp)$kind, "production")
  expect_null(ce_capacity(NULL, ce_etp))
  expect_error(ce_capacity(list(share = "ETP26-005", covers = "cells"), ce_etp), "not one China row")
  expect_error(ce_capacity(list(share = "ETP26-016"), ce_etp), "needs `covers`")
})

test_that("the shipped page data is the table, and stays outside every published bundle", {
  shipped <- file.path(ce_root(), "dashboard", "public", "data", "cost-evidence", "cost-evidence.json")
  fresh <- jsonlite::toJSON(ce_bundle(ce_rows, ce_cfg, ce_etp), auto_unbox = TRUE, na = "null", null = "null", digits = NA, pretty = TRUE)
  expect_equal(jsonlite::fromJSON(shipped, simplifyVector = FALSE), jsonlite::fromJSON(fresh, simplifyVector = FALSE))
  manifests <- list.files(file.path(ce_root(), "dashboard", "public", "data"), "^manifest\\.json$", recursive = TRUE, full.names = TRUE)
  expect_gt(length(manifests), 3)
  expect_false(any(vapply(manifests, function(f) any(grepl("cost-evidence", readLines(f, warn = FALSE), fixed = TRUE)), logical(1))))
})
