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

# 2026-12-15 handbook review (P02/I03, P03, I05): dated caveats and terminated spending lines
brief_cfg <- yaml::read_yaml(file.path(repo_root, "config", "country_brief.yml"))

test_that("EXIM and DPA programmes carry their dated caveat in step lists, and the brief can cite it", {
  pc <- brief_cfg[["policy_module"]][["programme_caveats"]]
  for (id in c("US-EXIM-NUCLEAR", "US-EXIM-DFC-LNG", "US-EXIM-SCRI", "US-EXIM-VAULT")) expect_identical(country_brief_programme_caveat(id, pc), pc[["exim_charter"]])
  # US-DOD-REE-MAGNETS is a DPA Title III awards record (Atlas program_authority dpa_title_iii; 2026-12-16 review)
  for (id in c("US-DPA-T3-MATERIALS", "US-DPA-DETERMINATIONS", "US-DPA-FOSSIL-2026", "US-DOD-REE-MAGNETS")) expect_identical(country_brief_programme_caveat(id, pc), pc[["dpa_title3"]])
  # the EXIM note names EXIM: US-EXIM-DFC-LNG is joint with DFC, whose authority runs to 2031
  expect_match(pc[["exim_charter"]][["short"]], "^EXIM's ")
  expect_null(country_brief_programme_caveat("US-45X-BATT", pc))
  expect_identical(country_brief_programme_label("US-45X-BATT", "the 45X credit", pc), "the 45X credit")
  expect_match(country_brief_programme_label("US-EXIM-NUCLEAR", "EXIM nuclear finance", pc), "^EXIM nuclear finance \\(.*31 December 2026.*\\)$")
  f <- country_brief_programme_caveat_facts(pc, c("US-EXIM-NUCLEAR", "US-45X-BATT"))
  expect_identical(names(f), "exim_charter")
  expect_identical(f$exim_charter$v, "2026-12-15")
  expect_match(f$exim_charter$d, "635f")
  expect_true("us_statutes" %in% f$exim_charter$src)
  expect_true(all(c("us_statutes", "epa_ggrf") %in% names(brief_cfg[["sources"]])))
  expect_null(country_brief_programme_caveat_facts(pc, "US-45X-BATT"))
  expect_match(country_brief_programme_caveat_facts(pc, "US-DPA-T3-MATERIALS")$dpa_title3$d, "H.R. 1520", fixed = TRUE)
})

test_that("a step's world-supply shares cite the engine's measure: IEA ETP 2026 at Green Hydrogen Assembly", {
  ss <- brief_cfg[["share_sources"]]
  expect_identical(country_brief_share_src(ss, "Green Hydrogen", "Assembly"), "iea_etp2026")
  expect_identical(country_brief_share_src(ss, "Batteries", "Assembly"), "comtrade_matrix")
  expect_identical(country_brief_share_src(list(), "Green Hydrogen", "Assembly"), "comtrade_matrix")
  expect_true("iea_etp2026" %in% names(brief_cfg[["sources"]]))
  expect_match(brief_cfg[["sources"]][["iea_etp2026"]][["licence"]], "CC BY 4.0", fixed = TRUE)
  # the battery-basket caveat's cell-capacity figure is GCIM Global 2026: the cim source names that edition and capacity
  expect_true("cim" %in% unlist(brief_cfg[["data_caveats"]][["USA"]][["batteries_components_basket"]][["src"]]))
  expect_match(brief_cfg[["sources"]][["cim"]][["edition"]], "Global 2026", fixed = TRUE)
  expect_match(brief_cfg[["sources"]][["cim"]][["label"]], "capacity by economy", fixed = TRUE)
})

test_that("terminated spending lines are cited without changing the totals", {
  W <- list(early = c(2018L, 2021L), late = c(2022L, 2025L))
  sp <- data.frame(year = c(2019L, 2023L, 2024L, 2024L, 2024L, 2025L), tech = "Solar", stage = "Deployment",
                   kind = c("spend", "spend", "spend", "spend", "tax", "spend"), usd = c(5e9, 1e3, 20e9, 30e9, 10e9, 2e3),
                   account = c("089-0001", "068-0103", "068-0103", "089-0001", NA, "068-0103"),
                   activity = c("X", "GREENHOUSE GAS REDUCTION FUND", "Greenhouse Gas Reduction Fund", "X", NA, "GREENHOUSE GAS REDUCTION FUND"),
                   stringsAsFactors = FALSE)
  z <- brief_cfg[["policy_module"]][["terminated_lines"]][["ggrf"]]
  t <- country_brief_terminated_facts(sp, z, W, peak = 2024L, peak_usd = 60e9)
  expect_equal(t$total$v, 20e9 + 3e3)
  expect_equal(t$peak$v, 20e9)
  expect_equal(t$peak_share$v, 1 / 3)
  expect_identical(t$years$d, "FY2024")          # stray adjustments (under 1%) are not years of the line
  # dated court facts, not "terminated" as a conclusion (2026-12-16 review)
  expect_match(t$status$d, "EPA moved to terminate in 2025", fixed = TRUE)
  expect_match(t$status$d, "enjoined or held unlawful", fixed = TRUE)
  expect_match(brief_cfg[["sources"]][["epa_ggrf"]][["edition"]], "^checked 2026-")
  expect_true(all(c("us_fed_spending", "epa_ggrf") %in% t$label$src))
  expect_null(country_brief_terminated_facts(sp[sp$account != "068-0103" | is.na(sp$account), ], z, W, 2024L, 60e9))
  tb <- list(cells = data.frame(key = "solar-deployment", name = "solar power", stringsAsFactors = FALSE))
  cfg <- list(policy_module = list(spend_windows = W, terminated_lines = list(ggrf = z)))
  with_lines <- country_brief_spend_facts(sp, NULL, tb, cfg)
  without <- country_brief_spend_facts(sp[, c("year", "tech", "stage", "kind", "usd")], NULL, tb, cfg)
  expect_equal(with_lines$terminated$ggrf$peak$v, 20e9)
  expect_null(without$terminated)
  with_lines$terminated <- NULL
  expect_identical(with_lines, without)
})

test_that("the USA brief's data caveats are dated and sourced facts", {
  dc <- country_brief_data_caveats(brief_cfg[["data_caveats"]][["USA"]])
  expect_true("batteries_components_basket" %in% names(dc))
  expect_match(dc$batteries_components_basket$d, "850790")
  expect_identical(dc$batteries_components_basket$v, "2026-12-15")
  expect_true(all(dc$batteries_components_basket$src %in% names(brief_cfg[["sources"]])))
  expect_null(country_brief_data_caveats(brief_cfg[["data_caveats"]][["JPN"]]))
})
