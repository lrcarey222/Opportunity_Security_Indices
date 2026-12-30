root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
source(file.path(root, "R", "capability_space", "cs_patent_fields.R"))

# Symbol -> field, as the plan's table reads. Boundary cases sit next to the code they must not be confused with.
expected <- c(
  "H01M10/0525" = "batteries", "H01M50/20" = "batteries", "H01M8/04" = "other",
  "H02J3/28" = "grid_storage", "H02J3/322" = "grid_storage", "H02J3/34" = "other", "H02J3/38" = "other", "H02J3/2" = "other",
  "H02J7/342" = "grid_storage", "H02J7/35" = "grid_storage", "H02J7/0013" = "other", "H02J7/36" = "other",
  "H02J15/00" = "grid_storage", "H02J15/30" = "grid_storage", "H02J1/10" = "electrical_equipment", "H02J50/10" = "electrical_equipment",
  "H02K1/27" = "electrical_equipment", "H01R13/02" = "electrical_equipment",
  "B25J9/16" = "robotics", "B25B1/00" = "other", "F41H7/02" = "defense", "F42B12/00" = "defense", "B63G8/00" = "defense", "B63B1/00" = "other",
  "B60K1/04" = "other", "B60K6/20" = "other", "B60K11/04" = "autos", "B60K17/04" = "autos", "B60K15/03" = "autos", "B60K35/00" = "autos",
  "B60L50/60" = "other", "B62D21/00" = "autos", "B62K1/00" = "other", "F01N3/20" = "autos", "F01D5/18" = "other", "F02C7/00" = "other",
  "F02M35/10" = "autos", "F16H61/02" = "autos", "F16D1/00" = "other",
  "B64C27/00" = "aerospace", "B65G1/04" = "metalworking_machinery", "B65D1/00" = "other", "B29C64/10" = "metalworking_machinery",
  "H01L21/02" = "semiconductors", "H10D30/60" = "semiconductors", "G06F17/00" = "computing", "G05B19/00" = "other",
  "C08L23/00" = "chemicals_polymers", "C09K5/00" = "chemicals_polymers", "C01B32/00" = "other",
  "A61B5/00" = "medical_devices", "A61K31/00" = "pharmaceuticals", "A61P35/00" = "pharmaceuticals", "A61N1/00" = "other", "A23L2/00" = "food")

test_that("each symbol gets the plan's field and missing stays apart from other", {
  expect_identical(cs_pf_assign(names(expected)), unname(expected))
  expect_identical(cs_pf_assign(c(NA, "")), c("no_primary_cpc", "other"))
})

test_that("the field table has the plan's roles and at most one field claims a symbol, except H02J15/", {
  f <- cs_pf_fields()
  expect_identical(as.integer(table(f$role)[c("tested_origin", "comparison_origin", "target", "unrelated_check")]), c(1L, 7L, 4L, 2L))
  expect_false(anyDuplicated(f$field) > 0)
  claims <- rowSums(vapply(seq_len(nrow(f)), function(i)
    .cs_pf_starts(names(expected), f$include[[i]]) & !.cs_pf_starts(names(expected), f$exclude[[i]]), logical(length(expected))))
  expect_true(all(claims[!startsWith(names(expected), "H02J15/")] <= 1))
  expect_true(all(claims[startsWith(names(expected), "H02J15/")] == 2))
})

test_that("vehicle codes cover the auto codes, EV propulsion and the two Y02T groups only", {
  yes <- c("B60K1/04", "B60K6/20", "B60K11/04", "B60L50/60", "Y02T10/70", "Y02T90/16", "F16H61/02", "B62D21/00")
  no <- c("Y02T50/10", "Y02T70/10", "Y02T30/00", "Y02E60/10", "H01M10/0525", "B64C27/00", "B60C1/00", "B60P1/00", NA)
  expect_true(all(cs_pf_is_vehicle(yes)))
  expect_false(any(cs_pf_is_vehicle(no)))
  autos <- names(expected)[expected == "autos"]
  expect_true(all(cs_pf_is_vehicle(autos)))
})

test_that("every prefix is listed once per use for the title check", {
  s <- cs_pf_symbols()
  expect_false(anyDuplicated(s) > 0)
  expect_true(all(c("H02J3/28", "B60K1/", "Y02T90/", "B60L") %in% s$prefix))
})

skip_db <- function() { skip_if_not_installed("DBI"); skip_if_not_installed("duckdb"); skip_if_not_installed("data.table") }
with_db <- function(code) { con <- DBI::dbConnect(duckdb::duckdb()); on.exit(DBI::dbDisconnect(con, shutdown = TRUE)); code(con) }

test_that("the SQL field and vehicle rules agree with the R rules", {
  skip_db()
  with_db(function(con) {
    x <- c(names(expected), NA, "Y02T10/70", "Y02T90/16", "Y02E60/10", "B60C1/00")
    DBI::dbWriteTable(con, "x", data.table::data.table(i = seq_along(x), primary_cpc = x))
    got <- DBI::dbGetQuery(con, paste0("SELECT ", cs_pf_sql_field(), " AS field, ", cs_pf_sql_vehicle("primary_cpc"), " AS v FROM x ORDER BY i"))
    expect_identical(got$field, cs_pf_assign(x))
    expect_identical(got$v %in% TRUE, cs_pf_is_vehicle(x))
  })
})

test_that("the patents query takes the lowest inventional code and keeps missing distinct", {
  skip_db()
  with_db(function(con) {
    DBI::dbWriteTable(con, "pat", data.table::data.table(patent_id = 1:6, n_claims = 10L,
      grant_date = c("2010-01-05", "2011-01-04", "2012-01-03", "2013-01-01", "1975-12-30", "2014-01-07")))
    DBI::dbWriteTable(con, "app", data.table::data.table(patent_id = c(1:3, 5:6),
      filing_date = c("2008-03-01", "1074-08-14", "2013-05-01", "1973-01-01", "2014-01-02")))
    DBI::dbWriteTable(con, "cpc", data.table::data.table(
      patent_id = c(1L, 1L, 1L, 2L, 3L, 5L, 6L, 6L), cpc_sequence = c(0L, 1L, 2L, 0L, 0L, 0L, 1L, 0L),
      cpc_group = c("Y02T10/70", "H01M10/05", "B25J9/16", "H01M10/05", "B25J9/16", "B25J9/16", "G06F1/00", "B60R1/00"),
      cpc_type = c("additional", "inventional", "inventional", "additional", "inventional", "inventional", "inventional", "inventional")))
    DBI::dbExecute(con, paste("CREATE TABLE cpc1 AS", cs_pf_sql_cpc_by_patent("cpc")))
    p <- DBI::dbGetQuery(con, paste(cs_pf_sql_patents("pat", "app", "cpc1"), "ORDER BY patent_id"))
    expect_equal(p$patent_id, c(1, 2, 3, 4, 6))                                   # the 1975 grant is out
    expect_identical(p$primary_cpc, c("H01M10/05", NA, "B25J9/16", NA, "B60R1/00"))
    expect_identical(p$primary_subclass, c("H01M", NA, "B25J", NA, "B60R"))
    expect_identical(p$field, c("batteries", "no_primary_cpc", "robotics", "no_primary_cpc", "autos"))
    expect_identical(p$cpc_status, c("primary", "additional_only", "primary", "no_cpc", "primary"))
    expect_identical(p$any_vehicle, c(TRUE, FALSE, FALSE, NA, TRUE))              # additional codes count; no CPC = unknown
    expect_equal(p$filing_year, c(2008, NA, NA, NA, 2014))                        # typo year and filing after grant -> missing
  })
})

test_that("firm weights sum to one per patent over distinct organizations", {
  skip_db()
  with_db(function(con) {
    DBI::dbWriteTable(con, "asg", data.table::data.table(patent_id = c(1L, 1L, 1L, 2L, 3L, 3L),
      assignee_id = c("a", "b", "b", "a", "p", "a"), organization = c("A", "B", "B", "A", NA, "A"), assignee_type = c(2L, 3L, 3L, 2L, 4L, 2L)))
    f <- DBI::dbGetQuery(con, paste(cs_pf_sql_firms("asg"), "ORDER BY patent_id, assignee_id"))
    expect_identical(f$assignee_id, c("a", "b", "a", "a"))
    expect_equal(f$weight, c(0.5, 0.5, 1, 1))
    ex <- DBI::dbGetQuery(con, paste0("SELECT ", cs_pf_sql_examiner("c"), " AS e FROM (VALUES (1, 'cited by examiner'), (2, 'cited by applicant'), (3, NULL)) t(i, c) ORDER BY i"))
    expect_identical(ex$e, c(TRUE, FALSE, NA))
  })
})

test_that("a repeated citation pair becomes one row and is the examiner's if any row is", {
  skip_db()
  with_db(function(con) {
    DBI::dbWriteTable(con, "cit", data.table::data.table(citing_id = c(9L, 9L, 9L, 9L, 8L), cited_id = c(1L, 1L, 2L, 2L, 1L),
      citation_category = c("cited by applicant", "cited by examiner", NA, "cited by applicant", NA)))
    x <- DBI::dbGetQuery(con, paste(cs_pf_sql_citations("cit"), "ORDER BY citing_id, cited_id"))
    expect_equal(x$cited_id, c(1, 1, 2))
    expect_identical(x$by_examiner, c(NA, TRUE, FALSE))
    expect_identical(x$citation_category, c(NA, "cited by examiner", "cited by applicant"))
  })
})
