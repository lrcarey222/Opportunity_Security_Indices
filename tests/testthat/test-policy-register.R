# Policy register (R/policy_register/; docs/policy_register.md): NIPO entry grouping, naming and novelty, the links
# between NIPO policies and IPS records, and funding attribution. Synthetic inputs; the real reference CSVs are only
# checked for shape.

prt_root <- function() normalizePath(test_path("..", ".."), winslash = "/", mustWork = TRUE)
source(file.path(prt_root(), "R", "policy_register", "pr_nipo.R"))
source(file.path(prt_root(), "R", "policy_register", "pr_register.R"))

prt_nipo <- function(titles, jur = "Australia", type = "Financial grant", level = "Policy or regulation",
                     ann = "2025-06-01", imp = NA, rem = NA, sector_energy = "True", entry = seq_along(titles), act = entry) {
  n <- length(titles)
  d <- data.frame(`Entry ID` = as.character(entry), `State Act ID` = as.character(act), Title = titles,
                  `Implementing Jurisdiction` = rep(jur, length.out = n), `Level of Government Implementation` = "National",
                  `Announcement Date` = rep(ann, length.out = n), `Implementation Date` = rep(imp, length.out = n),
                  `Removal Date` = rep(rem, length.out = n), `GTA Intervention Type` = rep(type, length.out = n),
                  `Initial Assessment (Change Relative to 1 Jan 2009)` = "Distortive",
                  `Levels of Policy Intervention` = rep(level, length.out = n), check.names = FALSE, stringsAsFactors = FALSE)
  for (c in c("Is Localisation Policy", "Is Procurement Policy", "Is FDI Policy", "Is FDI Screening Mechanism",
              "Is Import Policy", "Is Sanction")) d[[c]] <- "False"
  d[["Sector: Low Carbon Technology"]] <- "False"; d[["Sector: Minerals"]] <- "False"; d[["Sector: Energy"]] <- sector_energy
  d
}
prt_families <- data.frame(implementer_regex = "Australia", title_regex = "Tariff Concession Order",
                           policy_name = "Tariff Concession Order system", shared = "N", note = "", stringsAsFactors = FALSE)

test_that("title prefixes name the implementer and titles lose dates", {
  expect_equal(pr_title_implementer(c("Canada (Ontario): X", "EIB: Y", "Germany and Austria: Z", "No prefix"), rep("F", 4)),
               c("Canada", "EU", "Germany and Austria", "F"))
  expect_equal(pr_strip_title("Australia: Minimum income threshold increased (July 2025)"), "Minimum income threshold increased")
  expect_equal(pr_strip_title("Australia: Customs tariff amendments under Tariff Concession Order published on 2 April 2025"),
               "Customs tariff amendments under Tariff Concession Order")
})

test_that("NIPO entries group by family rule, trade-defence case, Section 232 product and state act", {
  u <- pr_prep_nipo(prt_nipo(c(
    "Australia: Customs tariff amendments under Tariff Concession Order published on 2 April 2025",
    "Australia: Customs tariff amendments under Tariff Concession Order published on 12 November 2025",
    "Australia: Provisional antidumping duty on imports of aluminium windows and doors from China",
    "Australia: Provisional anti-subsidy duty on imports of aluminium windows and doors from China",
    "Australia: Government announces USD 3 billion Defence Industry Growth Facility")), as_of = as.Date("2026-12-08"))
  g <- pr_group_nipo(u, prt_families)
  expect_equal(g$group_raw[1], "Tariff Concession Order system"); expect_equal(g$group_raw[1], g$group_raw[2])
  expect_equal(g$group_raw[3], "Trade defence case - aluminium windows and doors"); expect_equal(g$group_raw[3], g$group_raw[4])
  expect_equal(g$group_basis, c("family rule", "family rule", "trade-defence case", "trade-defence case", "state act title"))
  s <- pr_group_nipo(pr_prep_nipo(prt_nipo("United States of America: Commerce Department initiates a Section 232 investigation into the national security implications of importing anthracite coal",
                                           jur = "United States of America"), as_of = as.Date("2026-12-08")), prt_families)
  expect_equal(s$group_raw, "Section 232 - anthracite coal"); expect_equal(s$impl, "United States")
})

test_that("Policy Names come from the names table, merge on equal names, and fall back without one", {
  u <- pr_prep_nipo(prt_nipo(c("Australia: Government announces AUD 1 billion Alpha Fund", "Australia: Launch of AUD 2 billion Beta scheme",
                               "Australia: Government announces AUD 5 million Gamma programme to support farms")), as_of = as.Date("2026-12-08"))
  g <- pr_group_nipo(u, prt_families)
  nm <- data.frame(implementer = "Australia", grouping_name = g$group_raw[1:2], policy_name = c("Alpha Fund", "Alpha Fund"),
                   scope = "", stringsAsFactors = FALSE)
  n <- pr_name_nipo(g, nm)
  expect_equal(n$policy_name[1:2], c("Alpha Fund", "Alpha Fund")); expect_equal(n$policy_key[1], n$policy_key[2])
  expect_equal(n$name_reviewed, c("Yes", "Yes", "No (automatic)"))
  expect_equal(n$policy_name[3], "Gamma programme")
})

test_that("status: a future removal date stays in force; a past one is removed", {
  u <- pr_prep_nipo(prt_nipo(c("Australia: A", "Australia: B", "Australia: C"), imp = "2025-07-01",
                             rem = c(NA, "2030-12-31", "2025-12-31")), as_of = as.Date("2026-12-08"))
  expect_equal(u$status, c("In force", "In force (end date set)", PR_REMOVED))
})

test_that("statement scope drops non-energy, firm-specific, sanction and liberalising entries", {
  d <- prt_nipo(c("Australia: A", "Australia: B", "Australia: C"), level = c("Policy or regulation", "Firm-specific", "Policy or regulation"),
                sector_energy = c("True", "True", "False"))
  u <- pr_prep_nipo(d, as_of = as.Date("2026-12-08"))
  expect_equal(pr_statement_scope(u), c(TRUE, FALSE, FALSE))
})

test_that("NIPO-IPS links are classed same, part_of and contains", {
  ep <- data.frame(entry_id = as.character(1:6), policy_id = c("P1", "P1", "P2", "P3", "P4", "P4"), stringsAsFactors = FALSE)
  sc <- data.frame(entry_id = as.character(1:6), decision = c("programme", "programme", "programme", "programme", "programme", "excluded"),
                   record_id = c("R1", "R1", "R2", "R2", "R3", ""), stringsAsFactors = FALSE)
  sc <- rbind(sc, data.frame(entry_id = "5", decision = "programme", record_id = "R4"))
  l <- pr_link_nipo_ips(ep, sc)
  rel <- setNames(l$relation, paste(l$policy_id, l$ips_id))
  expect_equal(unname(rel[c("P1 R1", "P2 R2", "P3 R2", "P4 R3", "P4 R4")]), c("same", "part_of", "part_of", "contains", "contains"))
})

test_that("funding attribution keeps every dollar and labels where it came from", {
  f <- data.frame(country = c("JPN", "JPN", "USA", "USA", "JPN"), year = 2025L, scope = "in",
                  tech = c("Batteries", "Solar", "Solar", "Solar", "All"), usd2024 = c(10, 5, 7, 3, 2),
                  program = c("Battery plan", "Other plan", "48 / 48E", "US-GRIP", "IEA public energy RD&D"),
                  source = c("jpn ledger", "jpn ledger", "US tax expenditures", "US tracker obligations", "IEA RD&D"), stringsAsFactors = FALSE)
  lm <- data.frame(country = "JPN", program = "Battery plan", policy_id = "JPN-ECONSEC-BATTERY", stringsAsFactors = FALSE)
  te <- data.frame(provision = "48 / 48E", tech_regex = "^Solar$", policy_id = "US-48E45Y-SOLAR", stringsAsFactors = FALSE)
  a <- pr_attribute_funding(f, lm, te, c("JPN-ECONSEC-BATTERY", "US-48E45Y-SOLAR", "US-GRIP"))
  expect_equal(a$policy_id, c("JPN-ECONSEC-BATTERY", "FUND-JPN-OTHER-PLAN", "US-48E45Y-SOLAR", "US-GRIP", "AGG-JPN-IEA-RDD"))
  fb <- pr_funding_by_policy(a, years = 2025)
  expect_equal(sum(fb$usd2024_window_all), sum(f$usd2024))
})

test_that("the programme map links only unlinked rows, in technologies the record covers, and keeps predecessors apart", {
  f <- data.frame(country = c("DEU", "DEU", "DEU", "FRA", "DEU"), year = 2024L, scope = "in",
                  tech = c("Solar", "Gas", "Electric Vehicles", "Solar", "Batteries"), usd2024 = c(10, 4, 6, 3, 8),
                  program = c("EEG account", "EEG account", "Umweltbonus", "EEG account", "Cell plan"),
                  source = "ledger", stringsAsFactors = FALSE)
  lm <- data.frame(country = "DEU", program = "Cell plan", policy_id = "DEU-CELLS", stringsAsFactors = FALSE)
  te <- data.frame(provision = character(), tech_regex = character(), policy_id = character())
  pm <- data.frame(country = "DEU", program_regex = c("^EEG", "^Umweltbonus", "."), tech_regex = ".*",
                   policy_id = c("DEU-EEG", "DEU-EV-2026", "DEU-EEG"), basis = c("named", "predecessor", "component"), stringsAsFactors = FALSE)
  techs <- data.frame(policy_id = c("DEU-EEG", "DEU-EEG", "DEU-EV-2026"), tech = c("Solar", "Batteries", "Electric Vehicles"), stringsAsFactors = FALSE)
  a <- pr_attribute_funding(f, lm, te, c("DEU-EEG", "DEU-EV-2026", "DEU-CELLS"), pm, techs)
  # linked; wrong technology; replaced scheme; other country; already linked by the ledger
  expect_equal(a$policy_id, c("DEU-EEG", "FUND-DEU-EEG-ACCOUNT", "FUND-DEU-UMWELTBONUS", "FUND-FRA-EEG-ACCOUNT", "DEU-CELLS"))
  expect_equal(a$attribution[1:3], c("ledger programme map", "funding programme (no IPS record)",
                                     "funding programme (replaced by an IPS record's scheme)"))
  expect_equal(sum(a$usd2024), sum(f$usd2024))
  expect_equal(pr_match_programmes(f, pm), c(1L, 1L, 2L, NA, 3L))
})

test_that("roll-up sums dollars over a policy and its linked units", {
  nipo <- data.frame(policy_id = c("N1", "N2"), policy_name = c("A", "B"), stringsAsFactors = FALSE)
  links <- data.frame(policy_id = c("N1", "N1"), target_id = c("R1", "FUND-X"), relation = c("same", "same"), stringsAsFactors = FALSE)
  ips <- data.frame(policy_id = "R1", ips_max_score = 60, ips_mean_score = 40, ips_cells = 3L, stringsAsFactors = FALSE)
  fund <- data.frame(policy_id = c("R1", "FUND-X"), usd2024_window_exfossil = c(5, 2), usd2024_window_all = c(5, 2),
                     usd2024_all_years = c(9, 2), stringsAsFactors = FALSE)
  r <- pr_rollup(nipo, links, ips, fund)
  expect_equal(r$usd2024_window_exfossil, c(7, 0)); expect_equal(r$ips_max_score, c(60, NA))
})

test_that("reference tables have the columns the build reads", {
  ref <- file.path(prt_root(), "data", "reference", "policy_register")
  cols <- list(nipo_policy_families.csv = c("implementer_regex", "title_regex", "policy_name", "shared"),
               nipo_policy_names.csv = c("implementer", "grouping_name", "policy_name", "scope"),
               nipo_policy_novelty.csv = c("implementer", "policy_name", "novelty", "note"),
               us_tax_expenditure_map.csv = c("provision", "tech_regex", "policy_id"),
               ledger_programme_map.csv = c("country", "program_regex", "tech_regex", "policy_id", "basis", "note"),
               policy_links_manual.csv = c("policy_id", "target_id", "relation", "note"))
  for (f in names(cols)) {
    x <- utils::read.csv(file.path(ref, f), colClasses = "character", fileEncoding = "UTF-8-BOM")
    expect_true(all(cols[[f]] %in% names(x)), info = f)
  }
  nov <- utils::read.csv(file.path(ref, "nipo_policy_novelty.csv"), colClasses = "character", fileEncoding = "UTF-8-BOM")
  expect_true(all(nov$novelty %in% c("Change to existing policy", "Routine activity of existing programme")))
  ml <- utils::read.csv(file.path(ref, "policy_links_manual.csv"), colClasses = "character", fileEncoding = "UTF-8-BOM")
  expect_true(all(ml$relation %in% c("same", "part_of", "contains")))
  pm <- utils::read.csv(file.path(ref, "ledger_programme_map.csv"), colClasses = "character", fileEncoding = "UTF-8")
  expect_true(all(pm$basis %in% c("named", "component", "predecessor")))
  sets <- list.files(file.path(prt_root(), "data", "reference", "industrial_policy"), "^records[.]yml$", recursive = TRUE, full.names = TRUE)
  ids <- unlist(lapply(sets, function(s) sub("^ *- policy_id: *", "", grep("^ *- policy_id:", readLines(s, warn = FALSE), value = TRUE))))
  expect_equal(setdiff(pm$policy_id, trimws(ids)), character())
})
