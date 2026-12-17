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

test_that("the demand-weighted theme keeps one raw row per economy, mineral, year and variable", {
  # Regression: build_weighted() completed economies per explanation, so the USGS-filled U.S. row
  # (its own explanation) gave every economy a second 2025 raw row of 0, the U.S. included.
  source(file.path(repo_root, "R", "utils", "iea_critical_minerals.R"))
  cr <- data.frame(Country = c("Indonesia", "Philippines", "United States", "Canada", "Japan"))
  spec <- umf_spec()
  fill <- critical_minerals_production_usgs_mine_fill(umf_mcs(), spec, year = 2025)
  ni <- critical_minerals_production_build_table(
    umf_sheet(c("Indonesia", "Philippines", "Canada"), c(2200, 330, 40)),
    "Thousand tonnes", "Nickel", "Thousand tonnes", "Nickel P-R", cr, year = 2025, mine_fill = fill
  )
  co <- critical_minerals_production_build_table(
    umf_sheet(c("Indonesia", "Philippines", "Canada"), c(30, 4, 3)),
    "Thousand tonnes", "Cobalt", "Thousand tonnes", "Cobalt P-R", cr, year = 2025, mine_fill = fill
  )
  demand <- tibble::tibble(
    Mineral = c("Nickel", "Cobalt"),
    tech = "Batteries",
    share_24 = c(0.6, 0.4)
  )
  out <- dplyr::ungroup(critical_minerals_production_build_weighted(
    dplyr::bind_rows(ni, co), demand, cr
  ))
  keys <- out[, c("Country", "tech", "variable", "data_type", "Year")]
  expect_equal(nrow(keys), nrow(dplyr::distinct(keys)))
  raw <- out[out$data_type == "raw", ]
  expect_equal(nrow(raw), 2L * nrow(cr))
  us <- raw[raw$Country == "United States", ]
  expect_equal(us$value[us$tech == "Nickel"], 10)
  expect_equal(us$value[us$tech == "Cobalt"], 0.3)
  expect_true(all(grepl("USGS MCS", us$explanation)))
  # Every other economy keeps the EI sheet's explanation, and none is missing.
  expect_false(anyNA(out$explanation))
  expect_false(any(grepl("USGS", raw$explanation[raw$Country != "United States"])))
  expect_equal(raw$value[raw$Country == "Japan"], c(0, 0))
})

test_that("an estimated USGS figure is labelled estimated, and the edition comes from the table", {
  # MCS 2026 notes the 2025 U.S. nickel and cobalt mine output as "Estimated."; the label must say so,
  # and name the file's edition (MCS 2026) even when the fill reads its 2024 column.
  mcs <- umf_mcs()
  est <- mcs$Commodity %in% c("Nickel", "Cobalt") & mcs$Country == "United States" & mcs$Year == "2025" &
    mcs$Statistics_detail == "Mine production"
  mcs$Notes[est] <- "Estimated."
  spec <- umf_spec()
  fill <- critical_minerals_production_usgs_mine_fill(mcs, spec, year = 2025)
  expect_equal(unique(fill$status), "estimated")
  expect_equal(unique(fill$edition), 2026L)
  fill24 <- critical_minerals_production_usgs_mine_fill(mcs, spec, year = 2024)
  expect_equal(fill24$value[fill24$mineral == "Nickel"], 7.49)
  expect_equal(fill24$status[fill24$mineral == "Nickel"], "reported")
  expect_equal(unique(fill24$edition), 2026L)
  expect_equal(unique(critical_minerals_production_usgs_mine_fill(mcs, spec, year = 2025, edition = 2027)$edition), 2027L)

  cr <- data.frame(Country = c("Indonesia", "United States"))
  lab <- function(f, yr) {
    t <- critical_minerals_production_build_table(umf_sheet("Indonesia", 2200), "Thousand tonnes", "Nickel", "Thousand tonnes",
                                                  "Nickel P-R", cr, year = yr, mine_fill = f)
    t$explanation[t$Country == "United States" & t$data_type == "raw"]
  }
  expect_match(lab(fill, 2025), "USGS MCS 2026 mine production in 2025 (estimated)", fixed = TRUE)
  expect_match(lab(fill24, 2024), "USGS MCS 2026 mine production in 2024 (reported)", fixed = TRUE)
})
