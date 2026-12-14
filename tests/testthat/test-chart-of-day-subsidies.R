# Chart of the Day module "subsidies" (R/chart_of_day/cod_mod_subsidies.R) on a small synthetic ledger set.

cod_root <- function() normalizePath(test_path("..", ".."), winslash = "/", mustWork = TRUE)
for (f in list.files(file.path(cod_root(), "R", "chart_of_day"), pattern = "[.]R$", full.names = TRUE)) source(f, local = FALSE)
cod_cfg <- function() yaml::read_yaml(file.path(cod_root(), "config", "chart_of_day.yml"))

sub_fixture <- function() {
  grid <- expand.grid(ledger = c("jpn", "deu", "kor", "chn", "chn_sub"), year = 2018:2026,
                      tech = c("Batteries", "Solar", "Oil"), stage = c("Assembly", "Deployment"), stringsAsFactors = FALSE)
  base <- c(jpn = 1e9, deu = 3e9, kor = 1e7, chn = 5e9, chn_sub = 2e9)[grid$ledger]
  mult <- ifelse(grid$tech == "Batteries", 2, 1) * ifelse(grid$stage == "Assembly", 1.5, 1)
  cells <- data.frame(grid, scope = "in", archetype = "capital_grant", instrument = "grant",
                      face_value_usd2024 = base * mult, subsidy_usd2024 = base * mult, stringsAsFactors = FALSE)
  cells <- rbind(cells, transform(cells[1:3, ], scope = "adjacent", tech = "Buildings efficiency"))
  ctry <- c("United States", "Japan", "Germany", "Korea", "China", "China incl. subnational", "European Union", "France",
            "Italy", "Canada")
  gdp <- expand.grid(country = ctry, measure = c("Deployment", "Midstream (components, assembly and recovery)"),
                     type = c("Grants", "Fossil fuel producer support"), stringsAsFactors = FALSE)
  k <- match(gdp$country, ctry)
  gdp$usd <- 1e9 * (11 - k) * ifelse(gdp$type == "Grants", 1, 5)
  gdp$pct_gdp <- 0.01 * k * ifelse(gdp$type == "Grants", 1, 5)
  list(subsidy_cells = cells, subsidy_gdp = gdp)
}

sub_d <- function() {
  iso <- c("USA", "JPN", "DEU", "KOR", "CHN", "FRA", "ITA", "CAN")
  d <- list(countries = data.frame(iso3 = iso, country = c("United States", "Japan", "Germany", "Korea", "China", "France", "Italy", "Canada"),
                                   tier = "core", bloc = "U.S.-leaning", gdp_usd = 1e12, stringsAsFactors = FALSE))
  d$mod_subsidies <- cod_prep_subsidies(sub_fixture(), d)
  d
}

test_that("prep keeps clean-tech in-scope rows for full years and maps countries", {
  m <- sub_d()$mod_subsidies
  expect_false(any(m$cells$tech == "Oil"))
  expect_false(any(m$cells$year == 2026))
  expect_setequal(unique(m$cells$iso3), c("JPN", "DEU", "KOR", "CHN"))
  expect_true(all(c("CHN", "CHN_NAT", "EUU") %in% m$gdp$iso3))
  expect_equal(max(m$gdp$pct), 0.005)  # 0.5 percent -> fraction
  expect_null(cod_prep_subsidies(list(), list()))
})

test_that("mix candidates skip China, thin ledgers and low-coverage ledgers", {
  cand <- cod_cand_subsidy_mix(sub_d(), cod_cfg())
  expect_false(any(cand$iso3 %in% c("CHN", "KOR")))
  expect_true(all(c("JPN", "DEU") %in% cand$iso3))
  expect_setequal(unique(cand$variable), c("by_technology", "by_step"))
})

test_that("mix charts are stacked bars by year with a headline share", {
  d <- sub_d(); cfg <- cod_cfg()
  cand <- cod_cand_subsidy_mix(d, cfg)
  c1 <- cand[cand$iso3 == "JPN" & cand$variable == "by_technology", ]
  s <- cod_build_subsidy_mix(c1, d, cfg)
  expect_equal(s$chart$type, "stacked_bar")
  expect_named(s$rows, c("x", "series", "value"))
  expect_type(s$rows$x, "integer")
  expect_true(all(s$chart$series %in% names(s$chart$colors)))
  expect_equal(s$period, "2018-2025")
  expect_match(s$title, "^Japan's national clean-tech subsidies, excluding consumer rebates, came to \\$60\\.0bn in 2018-2025; batteries took 67%$")
  c2 <- cand[cand$iso3 == "DEU" & cand$variable == "by_step", ]
  s2 <- cod_build_subsidy_mix(c2, d, cfg)
  expect_match(s2$title, "^60% of Germany's \\$180\\.0bn in national clean-tech subsidies in 2018-2025 went to manufacturing")
  expect_true(is.character(jsonlite::toJSON(s2, auto_unbox = TRUE)))
})

test_that("leader charts rank G20 countries, China as comparator only, EU left out", {
  d <- sub_d(); cfg <- cod_cfg()
  cand <- cod_cand_subsidy_leaders(d, cfg)
  expect_false(any(cand$iso3 %in% c("CHN", "CHN_NAT", "EUU")))
  c1 <- cand[cand$iso3 == "CAN" & cand$variable == "share_of_gdp", ]
  s <- cod_build_subsidy_leaders(c1, d, cfg)
  expect_equal(s$chart$type, "bar")
  expect_named(s$rows, c("label", "iso3", "value", "highlight"))
  expect_equal(s$rows$iso3[1], "CAN")
  expect_true(s$rows$highlight[1])
  expect_true("China (incl. provincial)" %in% sub("^[0-9]+\\. ", "", s$rows$label))
  expect_false(any(s$rows$iso3 %in% c("EUU", "CHN_NAT")))
  expect_match(s$title, "^Canada's clean-energy support averaged 0\\.20% of GDP a year in 2021-2025, the highest among 8 G20 countries$")
  c2 <- cand[cand$iso3 == "USA" & cand$variable == "manufacturing_usd", ]
  s2 <- cod_build_subsidy_leaders(c2, d, cfg)
  expect_match(s2$title, "^The US gave \\$10\\.0bn in subsidies to clean-tech manufacturing in 2021-2025, the most among 8 G20 countries$")
  expect_true(is.character(jsonlite::toJSON(s2, auto_unbox = TRUE)))
})
