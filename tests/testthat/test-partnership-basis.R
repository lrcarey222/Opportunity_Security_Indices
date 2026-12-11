repo_root <- normalizePath(test_path("..", ".."), winslash = "/", mustWork = TRUE)
source(file.path(repo_root, "R", "partnerships", "pm_basis.R"))

core <- list(
  countries = list(iso3 = c("AAA", "BBB")),
  meta = list(techs = c("Solar", "Wind"), stages = c("Refining", "Deployment")),
  cells = list(c = c(0L, 0L, 1L), t = c(0L, 1L, 0L), s = c(0L, 1L, 0L),
               p = c("S", "D", "C"), m = c(NA, NA, "preserve"), dm = c(NA, "accelerate", NA))
)
tbl <- data.frame(iso3 = c("AAA", "AAA", "BBB"), tech = c("Solar", "Wind", "Solar"), supply_chain = c("Refining", "Deployment", "Refining"),
                  strategic_posture = c("secure", "deploy", "compete"), compete_mode = c(NA, NA, "preserve"),
                  deploy_mode = c(NA, "accelerate", NA), stringsAsFactors = FALSE)

test_that("a table from the bundle's run matches it cell by cell", {
  b <- pm_posture_basis(tbl, core)
  expect_equal(b$n_cells, 3L)
  expect_equal(b$n_missing, 0L)
  expect_equal(b$n_mismatch, 0L)
})

test_that("another choice or a missing cell is caught", {
  t2 <- tbl
  t2$compete_mode[3] <- "catch_up"
  b <- pm_posture_basis(t2, core)
  expect_equal(b$n_mismatch, 1L)
  expect_equal(b$examples, "BBB|Solar|Refining")
  b <- pm_posture_basis(tbl[-2, ], core)
  expect_equal(b$n_missing, 1L)
  expect_equal(b$n_mismatch, 1L)
})

test_that("AIB roles must equal the bundle's, and allied extras are caught", {
  roles <- data.frame(strategic_compact_id = c("SC-X", "SC-X", "SC-X"), iso3 = c("AAA", "BBB", "CHN"),
                      allied = c("TRUE", "TRUE", "FALSE"), compact_role = c("Demand anchor", "Scale manufacturer", "Supplier"),
                      stringsAsFactors = FALSE)
  bundle <- data.frame(compact = c("SC-X", "SC-X"), iso3 = c("AAA", "BBB"), role = c("Demand anchor", "Scale manufacturer"),
                       stringsAsFactors = FALSE)
  b <- pm_aib_basis(roles, bundle)
  expect_equal(c(b$n_roles, b$n_mismatch, b$n_extra), c(2L, 0L, 0L))
  bundle$role[2] <- "Bridge / coordination partner"
  expect_equal(pm_aib_basis(roles, bundle)$n_mismatch, 1L)
  roles$allied[3] <- "TRUE"
  expect_equal(pm_aib_basis(roles, bundle)$n_extra, 1L)
})
