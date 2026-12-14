# Chart of the Day module "ev" (R/chart_of_day/cod_mod_ev.R): IEA Global EV Outlook car series, on a small
# synthetic sheet shaped like GEVO_EV_2025.

cod_root <- function() normalizePath(test_path("..", ".."), winslash = "/", mustWork = TRUE)
for (f in list.files(file.path(cod_root(), "R", "chart_of_day"), pattern = "[.]R$", full.names = TRUE)) source(f, local = FALSE)
cod_cfg <- function() yaml::read_yaml(file.path(cod_root(), "config", "chart_of_day.yml"))

ev_fixture <- function() {
  years <- 2015:2024
  # share of new car sales in 2024 (percent) and car market size; shares ramp linearly from 2015
  mk <- data.frame(name = c("USA", "Canada", "Mexico", "Germany", "France", "Netherlands", "Poland", "Japan", "Korea", "China",
                            "Norway", "Thailand", "Viet Nam", "India", "Iceland"),
                   s24 = c(10, 17, 2.2, 19, 24, 48, 5.7, 2.8, 9.2, 48, 92, 13, 17, 2.1, 42),
                   mkt = c(15e6, 1.5e6, 1.2e6, 3e6, 1.9e6, 4e5, 5.6e5, 3.7e6, 1.4e6, 2.3e7, 1.2e5, 6e5, 4e5, 4.4e6, 1e4),
                   stringsAsFactors = FALSE)
  rows <- list()
  for (i in seq_len(nrow(mk))) {
    sh <- mk$s24[i] * ((years - 2014) / 10)^2
    if (mk$name[i] == "Germany") sh[years == 2022] <- 31
    sales <- mk$mkt[i] * sh / 100
    phev <- if (mk$name[i] == "Japan") 0.6 else 0.25
    rows[[length(rows) + 1]] <- data.frame(region_country = mk$name[i], category = "Historical", parameter = "EV sales share", mode = "Cars",
                                           powertrain = "EV", year = years, unit = "percent", value = sh)
    rows[[length(rows) + 1]] <- data.frame(region_country = mk$name[i], category = "Historical", parameter = "EV sales", mode = "Cars",
                                           powertrain = "BEV", year = years, unit = "Vehicles", value = sales * (1 - phev))
    rows[[length(rows) + 1]] <- data.frame(region_country = mk$name[i], category = "Historical", parameter = "EV sales", mode = "Cars",
                                           powertrain = "PHEV", year = years, unit = "Vehicles", value = sales * phev)
  }
  agg <- data.frame(region_country = c("World", "Europe", "Rest of the world"), category = "Historical", parameter = "EV sales share",
                    mode = "Cars", powertrain = "EV", year = 2024, unit = "percent", value = c(22, 20, 4))
  proj <- data.frame(region_country = "USA", category = "Projection-STEPS", parameter = "EV sales share", mode = "Cars",
                     powertrain = "EV", year = 2030, unit = "percent", value = 30)
  bus <- data.frame(region_country = "USA", category = "Historical", parameter = "EV sales share", mode = "Buses",
                    powertrain = "EV", year = 2024, unit = "percent", value = 5)
  x <- do.call(rbind, c(rows, list(agg, proj, bus)))
  x$`Aggregate group` <- "Other"
  x
}

ev_d <- function() {
  iso <- c("USA", "CAN", "MEX", "DEU", "FRA", "NLD", "POL", "JPN", "KOR", "CHN", "NOR", "THA", "VNM", "IND")
  d <- list(countries = data.frame(iso3 = iso, country = iso, tier = "core", bloc = "U.S.-leaning", gdp_usd = 1e12, stringsAsFactors = FALSE))
  d$mod_ev <- cod_prep_ev(list(ev = ev_fixture()), d)
  d
}

test_that("cod_prep_ev keeps historical car series, maps countries and drops aggregates", {
  d <- ev_d()
  e <- d$mod_ev
  expect_null(cod_prep_ev(list(), d))
  expect_true(all(c("iso3", "name", "year", "share", "bev", "phev", "sales", "market") %in% names(e)))
  expect_true(all(c("USA", "KOR", "VNM", "WLD") %in% e$iso3))
  expect_false(any(is.na(e$iso3)))
  expect_false(any(e$year > 2024))                         # projections dropped
  expect_equal(e$share[e$iso3 == "USA" & e$year == 2024], 0.10)   # percent -> fraction, cars only
  expect_equal(e$share[e$iso3 == "WLD"], 0.22)
  expect_equal(nrow(e[e$name %in% c("Europe", "Rest of the world"), ]), 0)
})

test_that("ev templates give candidates and specs that match the Explorer schema", {
  d <- ev_d(); cfg <- cod_cfg()
  cand <- rbind(cod_cand_ev_trend(d, cfg), cod_cand_ev_leaders(d, cfg), cod_cand_ev_sales_mix(d, cfg))
  expect_setequal(unique(cand$template), COD_MODULE_EV$templates)
  expect_false(any(cand$iso3 %in% c("WLD", "ISL", "CHN")))    # world and tiny markets are never a focus here
  expect_true(all(cand$tech == "Electric Vehicles" & cand$stage == "Deployment"))
  need <- list(lines = c("series", "iso3", "x", "value", "highlight"), bar = c("label", "iso3", "value", "highlight"),
               stacked_bar = c("x", "series", "value"))
  for (tp in COD_MODULE_EV$templates) {
    c1 <- cand[cand$template == tp, ][1, ]
    s <- get(paste0("cod_build_", tp))(c1, d, cfg)
    expect_true(all(need[[s$chart$type]] %in% names(s$rows)), info = tp)
    expect_false(any(is.na(s$rows$value)), info = tp)
    expect_false(grepl("NA|n/a|Inf", s$title), info = s$title)
    expect_true(nzchar(s$period))
    expect_silent(jsonlite::toJSON(s, auto_unbox = TRUE))
  }
})

test_that("ev titles state the finding", {
  d <- ev_d(); cfg <- cod_cfg()
  cand <- rbind(cod_cand_ev_trend(d, cfg), cod_cand_ev_leaders(d, cfg), cod_cand_ev_sales_mix(d, cfg))
  b <- function(tp, iso) get(paste0("cod_build_", tp))(cand[cand$template == tp & cand$iso3 == iso, ][1, ], d, cfg)
  s <- b("ev_trend", "USA")
  expect_match(s$title, "^The US's EV share of new car sales rose from .* to 10% in 2024")
  expect_equal(s$chart$format, "pct")
  expect_true(all(s$rows$value <= 1))                       # fractions, never indexed
  expect_match(b("ev_trend", "DEU")$title, "peaked at 31% in 2022 and fell to 19% in 2024")
  l <- b("ev_leaders", "NOR")
  expect_match(l$title, "^92% of new cars sold in Norway in 2024 were electric, the highest share")
  expect_match(b("ev_leaders", "USA")$title, "10% of new cars sold in the US in 2024 were electric, the [0-9]+(st|nd|rd|th)-highest of 14 major car markets \\(world: 22%\\)")
  expect_true(any(b("ev_leaders", "USA")$rows$highlight))
  expect_match(b("ev_sales_mix", "JPN")$title, "^Plug-in hybrids made up 60% of the")
  expect_match(b("ev_sales_mix", "USA")$title, "^The US sold 1.5 million electric cars in 2024, .*; 75% were battery-electric")
})
