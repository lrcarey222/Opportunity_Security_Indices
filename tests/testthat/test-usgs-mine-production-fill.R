# USGS mine-production fill of the critical minerals production theme (S13).
#
# EI lists the main producers of each mineral and puts the rest in "Other", so U.S. nickel and
# cobalt mine output read 0 in the theme. critical_minerals_production_usgs_mine_fill() takes the
# USGS MCS figure for the economies of data/reference/usgs_mine_production_fill.csv where EI
# omits the economy or prints 0. Withheld ("W") figures stay NA; graphite and manganese are not
# listed (USGS shows a dash for U.S. mine output: a true zero).

repo_root <- normalizePath(test_path("..", ".."), winslash = "/", mustWork = TRUE)

source(file.path(repo_root, "R", "utils", "scurve.R"))
source(file.path(repo_root, "R", "utils", "country.R"))
source(file.path(repo_root, "R", "utils", "schema.R"))
source(file.path(repo_root, "R", "utils", "supply_chain_stages.R"))
source(file.path(repo_root, "R", "categories", "reserves", "usgs_mcs.R"))
source(file.path(repo_root, "R", "categories", "production", "critical_minerals_production.R"))

# The MCS commodity table as scripts/10 reads it (every column text).
umf_mcs <- function() {
  row <- function(commodity, country, detail, year, value, unit = "metric tons") {
    data.frame(Section = "World Mine Production and Reserves", Commodity = commodity, Country = country,
               Statistics = "Production", Statistics_detail = detail, Unit = unit, Year = as.character(year),
               Value = value, Notes = "", stringsAsFactors = FALSE)
  }
  rbind(
    row("Nickel", "United States", "Mine production", 2024, "7,490"),
    row("Nickel", "United States", "Mine production", 2025, "10,000"),
    row("Nickel", "Brazil", "Mine production", 2025, "70,000"),
    row("Nickel", "Canada", "Mine production", 2025, "W"),
    row("Nickel", "World total", "Mine production: rounded", 2025, "3,800,000"),
    row("Nickel", "Other countries", "Mine production", 2025, "100,000"),
    row("Cobalt", "United States", "Mine production", 2025, "300"),
    row("Cobalt", "Canada", "Mine production", 2025, "W"),
    row("Graphite (Natural)", "United States", "Mine production", 2025, "—"),
    data.frame(Section = "Salient Statistics", Commodity = "Nickel", Country = "United States", Statistics = "Production",
               Statistics_detail = "Production: Mine", Unit = "metric tons", Year = "2025", Value = "99,999", Notes = "",
               stringsAsFactors = FALSE)
  )
}

umf_spec <- function() {
  utils::read.csv(file.path(repo_root, "data", "reference", "usgs_mine_production_fill.csv"), stringsAsFactors = FALSE)
}

# An EI P-R sheet as readxl reads it with skip = 2 (nm_col "Thousand tonnes", one year column).
umf_sheet <- function(countries, values) {
  d <- tibble::tibble(`Thousand tonnes` = countries, `2025` = values)
  d
}

test_that("the shipped spec fills U.S. nickel and cobalt only, in EI units", {
  spec <- umf_spec()
  expect_setequal(spec$mineral, c("Nickel", "Cobalt"))
  expect_false(any(spec$mineral %in% c("Graphite", "Manganese")))
  fill <- critical_minerals_production_usgs_mine_fill(umf_mcs(), spec, year = 2025)
  expect_equal(fill$value[fill$mineral == "Nickel" & fill$Country == "United States"], 10)
  expect_equal(fill$value[fill$mineral == "Cobalt" & fill$Country == "United States"], 0.3)
  expect_setequal(unique(fill$Country), "United States")
  expect_equal(unique(fill$usgs_year), 2025L)
  # The year falls back to USGS's latest when it lacks the EI year.
  expect_equal(unique(critical_minerals_production_usgs_mine_fill(umf_mcs(), spec, year = 2030)$usgs_year), 2025L)
})

test_that("without a country scope every listed economy is read; W stays NA and totals are dropped", {
  spec <- umf_spec()
  spec$countries <- ""
  fill <- critical_minerals_production_usgs_mine_fill(umf_mcs(), spec, year = 2025)
  ni <- fill[fill$mineral == "Nickel", ]
  expect_setequal(ni$Country, c("United States", "Brazil", "Canada"))
  expect_true(is.na(ni$value[ni$Country == "Canada"]))
  expect_equal(ni$status[ni$Country == "Canada"], "withheld")
  bad <- spec
  bad$usgs_unit[1] <- "thousand metric tons"
  expect_error(critical_minerals_production_usgs_mine_fill(umf_mcs(), bad), "not 'thousand metric tons'")
})

test_that("the fill replaces an EI zero or omission, never an EI figure, and lifts the U.S. index", {
  cr <- data.frame(Country = c("Indonesia", "Philippines", "United States", "Canada", "Japan"))
  sheet <- umf_sheet(c("Indonesia", "Philippines", "Canada", "Total World"), c(2200, 330, 0, 2600))
  spec <- umf_spec()
  spec$countries <- ""
  fill <- critical_minerals_production_usgs_mine_fill(umf_mcs(), spec, year = 2025)
  before <- critical_minerals_production_build_table(sheet, "Thousand tonnes", "Nickel", "Thousand tonnes", "Nickel P-R", cr, year = 2025)
  after <- critical_minerals_production_build_table(sheet, "Thousand tonnes", "Nickel", "Thousand tonnes", "Nickel P-R", cr, year = 2025,
                                                    mine_fill = fill)
  raw <- function(tbl, c) tbl$value[tbl$Country == c & tbl$data_type == "raw"]
  idx <- function(tbl, c) tbl$value[tbl$Country == c & tbl$data_type == "index"]
  expect_equal(raw(before, "United States"), 0)
  expect_equal(raw(after, "United States"), 10)
  expect_gt(idx(after, "United States"), 0)
  expect_match(after$explanation[after$Country == "United States" & after$data_type == "raw"], "USGS MCS 2026 mine production in 2025")
  # EI prints Canada as 0 and USGS withholds it: missing, not zero.
  expect_true(is.na(raw(after, "Canada")))
  # EI figures stay; an economy neither source lists stays 0.
  expect_equal(raw(after, "Indonesia"), 2200)
  expect_equal(raw(after, "Japan"), 0)
})
