# Policy-module and spending helpers of the country strategy briefs (R/dashboard/country/country_brief_policy.R):
# the gap classes must match the Explorer's gapReading, and record years and programme names follow their rules.

repo_root <- normalizePath(test_path("..", ".."), winslash = "/", mustWork = TRUE)
for (f in c("R/dashboard/country/country_util.R", "R/dashboard/country/country_brief.R",
            "R/dashboard/country/country_brief_policy.R")) source(file.path(repo_root, f))

th <- list(beyond_excess_min = 20, little_required_max = 25, large_gap_min = 30, partial_gap_min = 10)

test_that("gap classes follow the Explorer's thresholds in order", {
  expect_equal(country_brief_gap_class(15, 78, th), "beyond_goal")      # excess 63 wins over little_required
  expect_equal(country_brief_gap_class(15, 20, th), "little_required")
  expect_equal(country_brief_gap_class(70, 34, th), "large_gap")        # gap 36
  expect_equal(country_brief_gap_class(70, 50, th), "partial_gap")      # gap 20
  expect_equal(country_brief_gap_class(70, 68, th), "on_track")         # gap 2
  expect_equal(country_brief_gap_class(70, 40, th), "large_gap")        # gap exactly 30
  expect_equal(country_brief_gap_class(NA, 40, th), "not_assessed")
})

test_that("a record's year is its latest dated action", {
  expect_equal(country_brief_record_year(list(announcement_date = "2022-08-16", implementation_date = "2025-01-01")), 2025L)
  expect_equal(country_brief_record_year(list(announcement_date = "2024-03-01")), 2024L)
  expect_true(is.na(country_brief_record_year(list())))
})

test_that("programme names prefer the configured short name, else the title before its colon", {
  r <- list(policy_name = "Advanced Manufacturing Production Credit: Section 45X of the Internal Revenue Code")
  expect_equal(country_brief_programme_name("US-45X-CELLS", r, list(`US-45X-CELLS` = "the 45X credit")), "the 45X credit")
  expect_equal(country_brief_programme_name("US-OTHER", r, list()), "Advanced Manufacturing Production Credit")
})
