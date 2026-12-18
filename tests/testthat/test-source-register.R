# Source register (R/sources/source_register.R, scripts/utils/source_register_io.R,
# scripts/03_build_source_register.R).

sr_repo_root <- function() {
  normalizePath(test_path("..", ".."), winslash = "/", mustWork = TRUE)
}

sr_load <- function() {
  root <- sr_repo_root()
  source(file.path(root, "scripts", "utils", "raw_inputs.R"), local = FALSE)
  source(file.path(root, "R", "sources", "source_register.R"), local = FALSE)
  source(file.path(root, "scripts", "utils", "source_register_io.R"), local = FALSE)
}

sr_project_fixture <- function() {
  data.frame(
    source_id = c("hz_fred_brent", "ab_wdi"),
    name = c("Brent crude oil price", "World Development Indicators"),
    publisher = c("U.S. EIA via FRED", "World Bank"),
    url = c("https://fred.stlouisfed.org/series/DCOILBRENTEU", "https://data.worldbank.org/"),
    family = c("01_hormuz", NA),
    retrieved = c("2026-12-02", "2026-12-03"),
    published = NA,
    units = c("USD/bbl", NA),
    coverage = c("Global benchmark", "Countries"),
    frequency = c("daily", "annual"),
    status = c("observed", "observed"),
    licence = c("Public domain (EIA)", "CC BY 4.0"),
    limitations = NA,
    local_file = c("data/raw/01_hormuz/fred_DCOILBRENTEU.csv", ""),
    stringsAsFactors = FALSE
  )
}

test_that("a Year in Review-format project register maps onto the register columns", {
  sr_load()
  out <- source_register_from_project(sr_project_fixture(), "charts/2026_year_in_review", "charts/2026_year_in_review/data/sources.csv")

  expect_identical(names(out), SOURCE_REGISTER_COLUMNS)
  expect_equal(nrow(out), 2)
  expect_identical(out$location[1], "charts/2026_year_in_review/data/raw/01_hormuz/fred_DCOILBRENTEU.csv")
  expect_true(is.na(out$location[2]))
  expect_identical(out$consumers, c("project:2026_year_in_review/01_hormuz", "project:2026_year_in_review"))
  # The project's own status column describes the data, not the framework status.
  expect_identical(unique(out$status), "chart_only")
  expect_identical(out$licence[2], "CC BY 4.0")
})

test_that("a project register without source_id or name is rejected", {
  sr_load()
  bad <- sr_project_fixture()[, setdiff(names(sr_project_fixture()), "name")]
  expect_error(source_register_from_project(bad, "charts/x", "charts/x/data/sources.csv"), "name")
})

test_that("curated entries join list fields and keep the origin", {
  sr_load()
  out <- source_register_from_entries(list(list(
    source_id = "demo_source", name = "Demo", consumers = list("a", "b"),
    location = list("data/raw/demo", "data/raw/demo2"), status = "branch_only", branch = "feat/demo",
    unknown_field = "ignored"
  )))
  expect_identical(out$consumers, "a; b")
  expect_identical(out$location, "data/raw/demo; data/raw/demo2")
  expect_identical(out$origin, "config/source_register.yml")
  expect_false("unknown_field" %in% names(out))
  expect_error(source_register_from_entries(list(list(name = "no id"))), "source_id")
})

test_that("duplicate source ids across parts are an error that names both origins", {
  sr_load()
  a <- source_register_from_entries(list(list(source_id = "dup", name = "A", location = "data/raw/a")), origin = "one.yml")
  b <- source_register_from_entries(list(list(source_id = "dup", name = "B", location = "data/raw/b")), origin = "two.csv")
  expect_error(combine_source_registers(list(a, b)), "dup \\(one.yml \\+ two.csv\\)")
})

test_that("validation separates errors from curation gaps", {
  sr_load()
  reg <- source_register_from_entries(list(
    list(source_id = "Bad-Id", name = "x", location = "data/raw/x"),
    list(source_id = "bad_redistribution", name = "x", location = "data/raw/x", redistribution = "public"),
    list(source_id = "no_branch", name = "x", location = "data/raw/x", status = "branch_only"),
    list(source_id = "no_location", name = "x"),
    list(source_id = "complete", name = "x", location = "data/raw/x", url = "https://x", licence = "CC BY 4.0", redistribution = "open")
  ))
  issues <- validate_source_register(reg)
  errors <- issues[issues$severity == "error", ]

  expect_setequal(errors$source_id, c("Bad-Id", "bad_redistribution", "no_branch", "no_location"))
  expect_false("complete" %in% issues$source_id)
  expect_true(all(c("url is missing", "licence is missing", "redistribution is not set") %in% issues$issue))
})

test_that("the unregistered-data check honours locations, manifest patterns and the ignore list", {
  sr_load()
  reg <- source_register_from_entries(list(
    list(source_id = "folder", name = "x", location = list("data/raw/trade_war_tracker/how-restrictive-us-trade")),
    list(source_id = "file", name = "x", location = "data/raw/wb_wdi.csv"),
    list(source_id = "project_file", name = "x", location = "charts/p/data/raw/other.csv")
  ))
  raw <- c("trade_war_tracker", "wb_wdi.csv", "GTA NIPO - December 2026.xlsx", "README.md", "stray.csv", "other.csv")

  out <- unregistered_raw_entries(raw, reg, patterns = "^GTA NIPO - .*\\.xlsx$", ignore = "README.md")
  # other.csv sits in a project's raw folder, not in data/raw, so it does not count.
  expect_identical(out, c("other.csv", "stray.csv"))
  # A broken pattern must not crash the check.
  expect_identical(unregistered_raw_entries("a.csv", reg, patterns = "("), "a.csv")
})

test_that("manifest entries accept the register fields and reject an unknown redistribution value", {
  sr_load()
  e <- normalize_raw_input_entry(list(
    path = "x.csv", source_type = "manual", redistribution = "cite_only",
    retrieved = "2026-12-04", consumers = list("script:a.R", "chart:b.R")
  ))
  expect_identical(e$redistribution, "cite_only")
  expect_identical(e$consumers, c("script:a.R", "chart:b.R"))
  expect_true(is.na(e$coverage))

  expect_error(
    normalize_raw_input_entry(list(path = "x.csv", source_type = "manual", redistribution = "public")),
    "Unknown redistribution"
  )

  row <- source_register_from_manifest(list(e))
  expect_identical(row$consumers, "script:a.R; chart:b.R")
  expect_identical(row$location, "data/raw/x.csv")
  expect_identical(row$status, "integrated")

  # A manifest entry may override its register status (a superseded input still read by the pipeline).
  a <- normalize_raw_input_entry(list(path = "old.csv", source_type = "manual", status = "archived"))
  expect_identical(source_register_from_manifest(list(a))$status, "archived")
})

test_that("the register carries the ETP 2026, module and QC-only BNEF rows and the filled IEA licences", {
  sr_load()
  reg <- build_source_register(sr_repo_root())
  row <- function(id) reg[reg$source_id == id, , drop = FALSE]
  expect_identical(row("iea_etp_2026")$licence, "CC BY 4.0 (stated on every report page); cite IEA (2026), Energy Technology Perspectives 2026")
  expect_identical(row("iea_cleantech_midstream")$status, "archived")
  for (id in c("institutional_atlas", "evidence_base")) expect_identical(row(id)$status, "integrated")
  for (id in c("bnef_nacelle_db", "bnef_battery_outlook", "bnef_us_solar_capacity")) {
    expect_identical(row(id)$licence, "BloombergNEF subscription; QC only, not shipped")
    expect_identical(row(id)$redistribution, "internal")
  }
  for (id in c("iea_clean_tech_guide", "iea_cleantech_midstream", "iea_ev_outlook", "iea_pams", "iea_relative_costs")) {
    expect_false(is.na(row(id)$licence), info = id)
  }
  expect_match(row("gcim_investment_capacity")$published, "2026 Global CIM, Q4 2025 data", fixed = TRUE)
})

test_that("the committed register builds without errors and docs/source_register.csv is current", {
  sr_load()
  root <- sr_repo_root()
  register <- build_source_register(root)

  issues <- validate_source_register(register)
  errors <- issues[issues$severity == "error", , drop = FALSE]
  expect_equal(
    nrow(errors), 0,
    info = paste0(errors$source_id, ": ", errors$issue, collapse = "\n")
  )

  committed_path <- source_register_output_path(root)
  expect_true(file.exists(committed_path))
  committed <- utils::read.csv(committed_path, colClasses = "character", na.strings = "", check.names = FALSE, encoding = "UTF-8")
  rebuilt <- register
  rebuilt[] <- lapply(rebuilt, function(x) ifelse(is.na(x) | !nzchar(x), NA_character_, x))

  expect_identical(names(committed), SOURCE_REGISTER_COLUMNS)
  expect_identical(
    committed, rebuilt,
    info = "docs/source_register.csv is stale. Run: Rscript scripts/03_build_source_register.R"
  )
})
