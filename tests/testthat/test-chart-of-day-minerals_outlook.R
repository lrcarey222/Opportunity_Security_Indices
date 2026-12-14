# Chart of the Day module minerals_outlook (R/chart_of_day/cod_mod_minerals_outlook.R): parse the IEA Critical
# Minerals Dataset supply sheet and build "share of world supply, 2025 vs 2035" dumbbells, on a synthetic sheet.

cod_root <- function() normalizePath(test_path("..", ".."), winslash = "/", mustWork = TRUE)
for (f in list.files(file.path(cod_root(), "R", "chart_of_day"), pattern = "[.]R$", full.names = TRUE)) source(f, local = FALSE)
cod_cfg <- function() yaml::read_yaml(file.path(cod_root(), "config", "chart_of_day.yml"))

#' A sheet laid out like "2 Total supply for key minerals": title, year row, then side-by-side blocks.
mo_fixture_sheet <- function() {
  blank <- rep(NA_character_, 11)
  row <- function(...) { v <- blank; a <- list(...); for (k in names(a)) v[as.integer(k)] <- as.character(a[[k]]); v }
  block <- function(left, right) {
    # left/right: list(header, data.frame(country, y25, y30, y35, y40))
    n <- max(nrow(left[[2]]), nrow(right[[2]]))
    out <- list(row(`1` = left[[1]], `7` = right[[1]]))
    for (i in seq_len(n)) {
      l <- left[[2]][i, ]; r <- right[[2]][i, ]
      v <- blank
      if (i <= nrow(left[[2]])) v[1:5] <- c(l$country, l$y25, l$y30, l$y35, l$y40)
      if (i <= nrow(right[[2]])) v[7:11] <- c(r$country, r$y25, r$y30, r$y35, r$y40)
      out[[length(out) + 1]] <- v
    }
    out[[length(out) + 1]] <- row(`1` = "Top 3 share", `2` = 0.9, `7` = "Top 3 share", `8` = 0.9)
    out[[length(out) + 1]] <- blank
    out
  }
  df <- function(country, y25, y35) data.frame(country = country, y25 = y25, y30 = (y25 + y35) / 2, y35 = y35, y40 = y35,
                                               stringsAsFactors = FALSE)
  ni_m <- df(c("Indonesia", "Philippines", "Canada", "China", "Rest of world", "Total"), c(60, 10, 3, 2, 25, 100), c(70, 5, 3, 2, 20, 100))
  ni_r <- df(c("Indonesia", "China", "Japan", "Rest of world", "Total"), c(45, 30, 5, 20, 100), c(55, 30, 4.8, 10.2, 100))
  li_m <- df(c("Australia", "Chile", "United States", "Rest of world", "Total"), c(40, 20, 1, 39, 100), c(30, 20, 6, 44, 100))
  li_r <- df(c("China", "Chile", "United States", "Korea", "Rest of world", "Total clean technologies"),
             c(70, 15, 0.5, 2, 12.5, 100), c(60, 12, 5, 2.5, 20.5, 100))
  rows <- c(list(row(`1` = "Total supply for key energy transition minerals, base case (kt)"), blank,
                 row(`2` = 2025, `3` = 2030, `4` = 2035, `5` = 2040, `8` = 2025, `9` = 2030, `10` = 2035, `11` = 2040), blank),
            block(list("Nickel - Mining", ni_m), list("Nickel - Refining", ni_r)),
            block(list("Lithium - Mining", li_m), list("Lithium - Refining", li_r)),
            list(row(`1` = "Notes: Supply projections ...")))
  m <- do.call(rbind, rows)
  x <- as.data.frame(m, stringsAsFactors = FALSE)
  names(x) <- paste0("...", seq_len(ncol(x)))
  # readxl returns numeric columns where a column is all numbers; keep year/value columns mixed (character) as a sheet with text would
  x
}

mo_d <- function() {
  iso <- c("USA", "JPN", "KOR", "AUS", "CAN", "IDN", "PHL", "CHL", "CHN")
  d <- list(countries = data.frame(iso3 = iso, country = c("United States", "Japan", "South Korea", "Australia", "Canada", "Indonesia",
                                                           "Philippines", "Chile", "China"),
                                   tier = "core", bloc = "U.S.-leaning", gdp_usd = 1e12, stringsAsFactors = FALSE))
  d$mod_minerals_outlook <- cod_prep_minerals_outlook(list(cm_supply = mo_fixture_sheet()), d)
  d
}

test_that("the module registers its template", {
  expect_true("minerals_outlook" %in% cod_module_names())
  expect_true("mineral_outlook" %in% cod_module_templates())
})

test_that("the supply sheet parses into blocks with shares of the block total", {
  d <- mo_d()
  m <- d$mod_minerals_outlook
  expect_null(cod_prep_minerals_outlook(list(), d))
  expect_setequal(unique(paste(m$tech, m$stage)), c("Nickel Extraction", "Nickel Refining", "Lithium Extraction", "Lithium Refining"))
  expect_setequal(unique(m$year), c(2025L, 2030L, 2035L, 2040L))
  r <- m[m$iso3 == "IDN" & m$stage == "Refining" & m$year == 2035, ]
  expect_equal(r$kt, 55); expect_equal(r$share, 0.55)
  # "Total clean technologies" is the block total; "Rest of world" is kept as ROW; "Korea" maps to KOR
  expect_true(all(m$share[m$iso3 == "WLD"] == 1))
  expect_true("ROW" %in% m$iso3); expect_true("KOR" %in% m$iso3)
  expect_false(any(grepl("share", m$country, ignore.case = TRUE)))
})

test_that("candidates skip China and small producers and favour big moves", {
  d <- mo_d(); cfg <- cod_cfg()
  cand <- cod_cand_mineral_outlook(d, cfg)
  expect_false("CHN" %in% cand$iso3)
  # Korea refines 2-2.5% of lithium: under the 3% floor
  expect_false(any(cand$iso3 == "KOR"))
  expect_true(all(cand$current))
  expect_true(all(cand$interest >= 0.6 & cand$interest <= 2))
  i_idn <- cand$interest[cand$iso3 == "IDN" & cand$stage == "Extraction"]
  i_can <- cand$interest[cand$iso3 == "CAN" & cand$stage == "Extraction"]
  expect_gt(i_idn, i_can)
})

test_that("the dumbbell spec states the finding and matches the Explorer schema", {
  d <- mo_d(); cfg <- cod_cfg()
  cand <- cod_cand_mineral_outlook(d, cfg)
  c <- cand[cand$iso3 == "IDN" & cand$tech == "Nickel" & cand$stage == "Refining", ]
  s <- cod_build_mineral_outlook(c, d, cfg)
  expect_equal(s$title, "The IEA expects Indonesia to refine 55% of the world's nickel in 2035, up from 45% in 2025")
  expect_equal(s$chart$type, "dumbbell")
  expect_equal(s$chart$from_label, "2025"); expect_equal(s$chart$to_label, "2035 (IEA base case)")
  expect_true(nzchar(s$chart$key_from) && nzchar(s$chart$key_to))
  expect_identical(names(s$rows), c("label", "from", "to", "tech", "stage", "imports"))
  expect_true(is.numeric(s$rows$from) && is.numeric(s$rows$to) && is.numeric(s$rows$imports))
  expect_true("China" %in% s$rows$label)
  expect_equal(utils::tail(s$rows$label, 1), "Rest of world")
  expect_equal(s$period, "2025-2035")
  expect_no_error(jsonlite::toJSON(s, auto_unbox = TRUE))
  # small shares keep a decimal; flat shares say so
  u <- cod_build_mineral_outlook(cand[cand$iso3 == "USA" & cand$stage == "Refining", ], d, cfg)
  expect_match(u$title, "refine 5.0% of the world's lithium in 2035, up from 0.5% in 2025")
  ca <- cod_build_mineral_outlook(cand[cand$iso3 == "CAN" & cand$stage == "Extraction", ], d, cfg)
  expect_match(ca$title, "about the same share as in 2025 \\(3.0%\\)")
  expect_match(cod_build_mineral_outlook(cand[cand$iso3 == "USA" & cand$stage == "Extraction", ], d, cfg)$title,
               "^The IEA expects the US to mine 6.0% of the world's lithium")
})
