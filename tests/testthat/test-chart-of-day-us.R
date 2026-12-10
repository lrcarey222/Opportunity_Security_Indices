# Chart of the Day US modules (cod_mod_us_states.R, cod_mod_us_federal.R, cod_mod_grid_reliability.R) and the news
# hooks that reach them (cod_news.R), on small synthetic inputs shaped like the real files.

cod_root <- function() normalizePath(test_path("..", ".."), winslash = "/", mustWork = TRUE)
for (f in list.files(file.path(cod_root(), "R", "chart_of_day"), pattern = "[.]R$", full.names = TRUE)) source(f, local = FALSE)
cod_cfg <- function() yaml::read_yaml(file.path(cod_root(), "config", "chart_of_day.yml"))
us_d <- function() list(countries = data.frame(iso3 = "USA", country = "United States", tier = "core", gdp_usd = 3e13))

test_that("headlines name states without false hits", {
  expect_equal(cod_news_states("Energy Department Announces $3 Billion Loan to Strengthen Grid Reliability in Hawaii"), "HI")
  expect_equal(cod_news_states("West Virginia utility plans grid upgrade"), "WV")
  expect_equal(cod_news_states("Washington says tariffs will rise"), character())
  expect_setequal(cod_news_states("Washington State and New Mexico sign a transmission pact"), c("WA", "NM"))
})

state_fixture <- function() {
  st <- c("NM", "WY", "HI", "TX", datasets::state.abb[!datasets::state.abb %in% c("NM", "WY", "HI", "TX")], "DC")
  qs <- c("2025-Q2", "2025-Q3", "2025-Q4", "2026-Q1", "2026-Q2")
  inv <- expand.grid(State = st, quarter = qs, stringsAsFactors = FALSE)
  inv$Segment <- "Energy and Industry"; inv$Technology <- "Solar"; inv$Subcategory <- "x"; inv$Decarb_Sector <- "Power"
  inv$Estimated_Actual_Quarterly_Expenditure <- 100 * (match(inv$State, st) <= 2) + 10
  soc <- expand.grid(State = st, quarter = qs, stringsAsFactors = FALSE)
  soc$StateName <- soc$State; soc$population <- 1e6; soc$real_gdp <- 1e5
  fed <- expand.grid(State = st, quarter = qs, stringsAsFactors = FALSE)
  fed$`Total Federal Investment` <- ifelse(fed$State == "HI", 1, 5)
  lines <- function(df, title) c(title, "", "version:,x", "created:,y", "", utils::capture.output(utils::write.csv(df, row.names = FALSE, quote = FALSE)))
  list(invest = lines(inv[c("Segment", "State", "Technology", "Subcategory", "quarter", "Estimated_Actual_Quarterly_Expenditure", "Decarb_Sector")], "\"Actual investments\""),
       socio = lines(soc[c("State", "StateName", "quarter", "population", "real_gdp")], "Real GDP"),
       federal = lines(fed[c("State", "quarter", "Total Federal Investment")], "\"Federal investment\""))
}

test_that("state investment uses the latest four quarters against annualized GDP", {
  s <- cod_prep_us_states(list(cim_us = state_fixture()), us_d())
  expect_equal(nrow(s), 51)
  expect_equal(attr(s, "quarter"), "2026-Q2")
  # NM: 4 quarters x $110m against $100bn GDP
  expect_equal(s$invest_gdp[s$state == "NM"], 4 * 110e6 / 1e11)
  expect_equal(s$federal_pc[s$state == "HI"], 4 * 1e6 / 1e6)
  cfg <- cod_cfg(); d <- us_d(); d$mod_us_states <- s
  c <- cod_cand_state_clean_investment(d, cfg)
  sp <- cod_build_state_clean_investment(c[c$variable == "HI", ], d, cfg)
  expect_match(sp$title, "^Clean investment in Hawaii came to 0\\.0%|^Clean investment in Hawaii came to")
  expect_true(any(sp$rows$highlight & sp$rows$iso3 == "HI"))
  expect_equal(sp$chart$format, "pct1")
})

rel_sheet <- function(layout) {
  hdr_i <- c("Data Year", "Utility Number", "Utility Name", "State", "Ownership", rep("x", 9), "Number of Customers", "v", "a")
  hdr_o <- c(rep("y", 6), "Number of Customers", rep("z", 4))
  saidi <- if (layout == 2020) "SAIDI With MED" else "SAIDI (minutes per year)"
  hdr_i[6] <- saidi; hdr_o[1] <- saidi
  top <- c("Utility Characteristics", rep(NA, 4), "IEEE Standard", rep(NA, 11), "Other Standard", rep(NA, 10))
  hdr <- c(hdr_i, hdr_o)
  data <- rbind(c(2025, 1, "A", "HI", "IOU", 300, rep(".", 8), 400000, ".", "Y", rep(".", 6), ".", rep(".", 4)),
                c(2025, 2, "B", "HI", "Coop", ".", rep(".", 8), ".", ".", "Y", 60, rep(".", 5), 100000, rep(".", 4)),
                c(2025, 3, "C", "TX", "IOU", 100, rep(".", 8), 1000, ".", "Y", rep(".", 6), ".", rep(".", 4)))
  rows <- if (layout == 2020) rbind(top, hdr, data) else rbind(top, c(rep(NA, 5), "All Events (With Major Event Days)", rep(NA, 22)), hdr, data)
  as.data.frame(rows, stringsAsFactors = FALSE)
}

test_that("EIA-861 reliability parses both header layouts, IEEE first, customer-weighted", {
  for (lay in c(2020, 2025)) {
    s <- cod_rel_states(rel_sheet(lay))
    # HI: IEEE 300 min x 400k customers, other-standard 60 min x 100k -> (300*4 + 60*1) / 5
    expect_equal(s$saidi[s$state == "HI"], (300 * 4e5 + 60 * 1e5) / 5e5, info = lay)
    expect_equal(s$customers[s$state == "HI"], 5e5, info = lay)
  }
  expect_equal(cod_rel_time(754), "12.6 hours")
  expect_equal(cod_rel_time(95), "95 minutes")
  expect_equal(cod_rel_time(95, TRUE), "1.6 hours")
})

fed_fixture <- function() {
  rbind(
    data.frame(fiscal_year = 2021:2025, tech = "Electric Grid", stage = "All", archetype = "loan_guarantee", ledger = "loan_face_value", amount = 10e9),
    data.frame(fiscal_year = 2021:2025, tech = "Electric Grid", stage = "All", archetype = "loan_guarantee", ledger = "loan_subsidy_cost", amount = 0.5e9),
    data.frame(fiscal_year = 2021:2025, tech = "Solar", stage = "All", archetype = "concessional_loan", ledger = "loan_face_value", amount = 5e9),
    data.frame(fiscal_year = 2021:2025, tech = "Solar", stage = "All", archetype = "capital_grant", ledger = "obligated", amount = 2e9),
    data.frame(fiscal_year = 2021:2025, tech = "Solar", stage = "All", archetype = "investment_tax_credit", ledger = "tax_expenditure_revenue_loss", amount = 8e9),
    data.frame(fiscal_year = 2018:2020, tech = "Solar", stage = "All", archetype = "capital_grant", ledger = "obligated", amount = 1e9),
    data.frame(fiscal_year = 2026, tech = "Solar", stage = "All", archetype = "capital_grant", ledger = "obligated", amount = 1e9))
}

test_that("federal loans use face value and say so; the instrument mix uses cost only", {
  cfg <- cod_cfg(); d <- us_d()
  d$mod_us_federal <- cod_prep_us_federal(list(us_federal = cbind(scope = "in", legislation = "x", fed_fixture())), d)
  lt <- cod_fed_loan_table(d$mod_us_federal, 2021, 2025)
  expect_equal(lt$amount[lt$tech == "Electric Grid"], 50e9)
  expect_null(cod_cand_fed_loans(d, cfg))   # two technologies is too few for a ranking
  c <- data.frame(template = "fed_loans", variable = "loan_face_value", measure = "level", tech = "Electric Grid", stage = "All",
                  iso3 = "USA", interest = 1, current = TRUE, stringsAsFactors = FALSE)
  sp <- cod_build_fed_loans(c, d, cfg)
  expect_match(sp$title, "^Grid projects got \\$50\\.0bn")
  expect_match(sp$notes, "Face value")
  it <- cod_fed_instrument_table(d$mod_us_federal, 2018, 2025)
  expect_equal(sum(it$value[it$x == 2025]), 2e9 + 8e9 + 0.5e9)   # never the $15bn face value
  expect_false(2026 %in% it$x)                                    # the partial year stays out
})

test_that("a Hawaii grid-loan story hooks the Hawaii charts and grid loans, not other states or technologies", {
  nc <- cod_cfg()$news
  b <- list(edition_date = "2026-12-09", items = list(list(
    section = "brief", rank = 2, event_id = "e2", headline = "Energy Department Announces $3 Billion Loan to Strengthen Grid Reliability and Energy Security in Hawaii",
    link = list(url = "https://example.gov/x", publisher = "DOE"),
    tags = list(geography = list("united-states"), sector = list("batteries", "grid", "power"), value_chain_node = list(),
                signal_type = list("policy_announcement"), policy_instrument = list("loan")))))
  it <- cod_news_items(b, nc)[[1]]
  expect_equal(it$states, "HI")
  expect_true(all(c("fed_loans", "grid_reliability", "state_federal_support") %in% it$hooks))
  cand <- data.frame(template = c("grid_reliability", "grid_reliability", "state_clean_investment", "fed_loans", "fed_loans", "investment_trend"),
                     variable = c("HI", "TX", "HI", "loan_face_value", "loan_face_value", "v"), measure = "m",
                     tech = c("Electric Grid", "Electric Grid", "All", "Electric Grid", "Wind", "Batteries"),
                     stage = c("Deployment", "Deployment", "All", "All", "All", "Manufacturing"),
                     iso3 = "USA", stringsAsFactors = FALSE)
  m <- cod_news_match(cand, it, nc)
  expect_equal(m[2], 0)                     # Texas, for a Hawaii story
  expect_equal(m[5], 0)                     # loans to wind, for a grid and battery story
  expect_true(all(m[c(1, 3, 4)] > m[6]))    # the hooked charts beat the generic battery-investment chart
  expect_true(all(attr(m, "hooked")[c(1, 3, 4)]))
  # hooked charts skip the usual-weight factor (state charts carry tiny usual weights)
  w <- c(1e-4, 1e-4, 1e-4, 0.01, 0.01, 1)
  wn <- cod_news_weights(w, m, nc, attr(m, "hooked"))
  expect_gt(wn[1], wn[6])
})

test_that("a state government's tax credit hooks that state's investment chart, not the federal charts", {
  nc <- cod_cfg()$news
  b <- list(edition_date = "2026-12-10", items = list(list(
    section = "brief", rank = 8, event_id = "e8",
    headline = "Governor Newsom announces tax credits supporting more than $1.4 billion in private investment and more than 8,500 new jobs",
    link = list(url = "https://example.gov/y", publisher = "Governor of California"),
    tags = list(geography = list("united-states"), sector = list("advanced-manufacturing"), value_chain_node = list(),
                signal_type = list("policy_announcement"), policy_instrument = list("tax_credit")))))
  it <- cod_news_items(b, nc)[[1]]
  expect_equal(it$states, "CA")
  expect_false(any(c("fed_instruments", "fed_loans", "state_federal_support") %in% it$hooks))
  cand <- data.frame(template = c("state_clean_investment", "grid_reliability", "fed_instruments", "state_clean_investment"),
                     variable = c("CA", "CA", "support_by_instrument", "TX"), measure = "m", tech = c("All", "Electric Grid", "All", "All"),
                     stage = "All", iso3 = "USA", stringsAsFactors = FALSE)
  m <- cod_news_match(cand, it, nc)
  expect_equal(attr(m, "hooked"), c(TRUE, FALSE, FALSE, FALSE))
  expect_gt(m[1], m[3])
  expect_equal(m[4], 0)
  expect_equal(cod_news_states("Blueprint to protect Californians at the pump"), "CA")
})
