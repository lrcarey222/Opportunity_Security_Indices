# Chart family 4 tests: pure functions and validation of the 2026 agreements database.
#   Rscript -e "testthat::test_file('tests/test_04_trade.R')"   (from the project dir)
library(testthat)
proj <- if (file.exists("R/trade_coop.R")) "." else if (file.exists("../R/trade_coop.R")) ".." else Sys.getenv("YIR_DIR")
source(file.path(proj, "R", "trade_coop.R"))
pr <- function(f) file.path(proj, "data", "processed", "04_trade", f)
rd <- function(f) utils::read.csv(pr(f), stringsAsFactors = FALSE, na.strings = "", encoding = "UTF-8")
have_db <- file.exists(pr("agreements_2026.csv"))

mini <- data.frame(agreement_id = c("A", "B", "C", "D"), participants = c("USA|JPN", "JPN|USA", "USA|JPN|AUS", "USA"),
                   form = c("bilateral", "bilateral", "plurilateral", "national_programme"),
                   primary_instrument = c("strategic_investment", "trade_market_access", "public_finance", "stockpiling"),
                   status = c("signed", "operational", "announced", "implementation"), short_label = c("a", "b", "c", "d"),
                   instruments = c("strategic_investment", "trade_market_access", "public_finance", "stockpiling"),
                   technologies = c("nuclear", "trade", "critical_minerals", "critical_minerals"), stringsAsFactors = FALSE)
mini$n_participants <- lengths(coop_split(mini$participants))

test_that("NEIS instrument crosswalk covers every code and lands in the spec categories", {
  expect_true(all(COOP_NEIS_INSTRUMENT_XWALK %in% names(COOP_INSTRUMENTS)))
  expect_true(all(names(COOP_INSTRUMENTS) %in% names(COOP_INSTR_GROUP)))
  expect_equal(coop_map_neis_instruments(c("export_credit", "offtake", "unknown_code")), c("public_finance", "offtake_demand", "dialogue_coordination"))
})

test_that("pair edges are undirected, aggregate by pair and keep the highest status", {
  pe <- coop_pair_edges(mini)
  expect_equal(nrow(pe), 2)                     # one pair, two instrument groups
  expect_true(all(pe$from == "JPN" & pe$to == "USA"))
  expect_equal(sum(pe$n), 2); expect_equal(unique(pe$n_pair), 2)
  he <- coop_hyper_edges(mini)
  expect_equal(nrow(he), 3); expect_true(all(he$from == "AG:C"))   # plurilateral -> agreement node, not a clique
  nd <- coop_nodes(mini)
  expect_false("D" %in% nd$id); expect_equal(sum(nd$type == "agreement"), 1)  # national programme has no edge
})

test_that("matrix keeps plurilateral memberships out of bilateral cells", {
  m <- coop_matrix(mini)
  expect_equal(m$cells$n[m$cells$a == "USA" & m$cells$z == "JPN"], 2)
  expect_false(any(m$cells$a == "AUS"))
  expect_equal(m$plurilateral$n_plurilateral[m$plurilateral$a == "AUS"], 1)
  # A subset with no plurilateral agreements must not fail (regression: zero-length split).
  expect_equal(sum(coop_matrix(mini[mini$form == "bilateral", ])$cells$n), 4)
  expect_equal(coop_split(character(0)), list())
})

test_that("validator catches duplicates, bad codes and vocabulary errors", {
  r <- data.frame(agreement_id = c("X", "X"), participants = c("USA|ZZZ", "USA|JPN"), status = c("signed", "pending"),
                  arrangement_class = "critical_minerals", form = "bilateral", instruments = "economic_security",
                  primary_instrument = "economic_security", stages = "Extraction", technologies = "critical_minerals",
                  announce_date = "2026-01-01", sign_date = "", effective_date = "", source_url = "u", year_2026 = TRUE, stringsAsFactors = FALSE)
  r$n_participants <- 2
  p <- coop_validate(r, c("USA", "JPN"))
  expect_true(any(grepl("duplicate ids", p))); expect_true(any(grepl("ZZZ", p))); expect_true(any(grepl("status", p)))
})

test_that("finance totals sum one stage at a time and drop nested earmarks", {
  f <- data.frame(agreement_id = c("K", "K", "P"), stage = c("headline", "allocated", "allocated"), kind = "investment_finance",
                  amount_usd = c(350, 22, 120), nested_in = c("", "", "K"), stringsAsFactors = FALSE)
  t <- coop_finance_totals(f)
  expect_equal(t$amount_usd[t$stage == "allocated"], 22)
  expect_equal(t$amount_usd[t$stage == "headline"], 350)
})

test_that("2026 database: ids unique, vocabularies respected, valid codes, sources present", {
  skip_if_not(have_db)
  db <- rd("agreements_2026.csv")
  expect_false(anyDuplicated(db$agreement_id) > 0)
  expect_true(all(db$status %in% names(COOP_STATUS)))
  expect_true(all(db$arrangement_class %in% names(COOP_CLASS)))
  expect_true(all(unlist(coop_split(db$instruments)) %in% names(COOP_INSTRUMENTS)))
  expect_true(all(unlist(coop_split(db$stages)) %in% COOP_STAGES))
  iso <- if (requireNamespace("countrycode", quietly = TRUE)) countrycode::codelist$iso3c else NULL
  codes <- unique(unlist(coop_split(db$participants)))
  if (!is.null(iso)) expect_true(all(codes %in% c(iso, names(COOP_BLOCS), "TWN", "COK")), info = paste(setdiff(codes, iso), collapse = ","))
  expect_false("EUU" %in% codes)                      # EU recoded to the shared aggregate code
  expect_true(all(!is.na(db$source_url) & nzchar(db$source_url)))
  expect_true(all(db$year_2026))
  expect_true(all(mapply(function(p, i) p %in% i, db$primary_instrument, coop_split(db$instruments))))
  # The EU-US minerals MoU appears twice in the NEIS layer and once here.
  expect_equal(sum(grepl("US-CRM-EUU-2026|EU-CRM-USA-2026", db$neis_ref)), 1)
})

test_that("long tables reconcile with the agreement table", {
  skip_if_not(have_db)
  db <- rd("agreements_2026.csv"); pl <- rd("agreements_2026_participants.csv"); il <- rd("agreements_2026_instruments.csv")
  pc <- pl[pl$participant_type != "institution", ]
  expect_equal(nrow(pc), sum(lengths(coop_split(db$participants))))
  expect_equal(nrow(il), sum(lengths(coop_split(db$instruments))))
  expect_equal(sum(il$is_primary), nrow(db))
})

test_that("finance ladder: no double counting, stages ordered, USD conversion consistent", {
  skip_if_not(have_db)
  f <- rd("finance_ladder.csv"); f$nested_in[is.na(f$nested_in)] <- ""
  t <- rd("finance_totals_investment.csv")
  manual <- sum(f$amount_usd[f$kind == "investment_finance" & f$stage == "headline" & f$nested_in == ""])
  expect_equal(t$amount_usd[t$stage == "headline"], manual)
  expect_lt(t$amount_usd[t$stage == "headline"], sum(f$amount_usd[f$kind == "investment_finance" & f$stage == "headline"]))
  expect_true(all(abs(f$amount * f$fx_usd_per_unit - f$amount_usd) < 1e6))
  for (a in unique(f$agreement_id)) {
    v <- stats::setNames(f$amount_usd[f$agreement_id == a & f$kind == "investment_finance"], f$stage[f$agreement_id == a & f$kind == "investment_finance"])
    v <- v[intersect(c("headline", "allocated", "committed"), names(v))]
    expect_true(all(diff(v) <= 0), info = a)        # headline >= projects selected >= finance signed
  }
  expect_false(any(f$kind == "purchase_commitment" & f$agreement_id %in% t$agreement_id))
})

test_that("historical series: missing is not zero, no double-counted records", {
  skip_if_not(have_db)
  fta <- rd("history_fta_series.csv")
  expect_true(is.na(fta$n[fta$series == "DESTA trade agreements signed" & fta$year == 2026]))
  h <- rd("history_records.csv")
  expect_false(anyDuplicated(h$id) > 0)
  expect_false("EU-CRM-USA-2026" %in% h$id)
  cls <- rd("history_by_class.csv")
  expect_equal(sum(cls$n), sum(h$arrangement_class != "conventional_fta" & h$year %in% 2015:2026))
})
