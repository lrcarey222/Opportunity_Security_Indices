# Chart of the Day news mode (R/chart_of_day/cod_news.R): a NEIS Brief export steers the pick, on a synthetic pool.

cod_root <- function() normalizePath(test_path("..", ".."), winslash = "/", mustWork = TRUE)
for (f in list.files(file.path(cod_root(), "R", "chart_of_day"), pattern = "[.]R$", full.names = TRUE)) source(f, local = FALSE)
cod_cfg <- function() yaml::read_yaml(file.path(cod_root(), "config", "chart_of_day.yml"))

news_pool <- function() {
  data.frame(
    template = c("suppliers", "suppliers", "policy_mix", "ei_power_mix", "leaderboard", "suppliers", "fdi_projects", "subsidy_mix"),
    variable = "v", measure = "m",
    tech = c("Rare Earths", "Batteries", "Rare Earths", "All", "Rare Earths", "Rare Earths", "Rare Earths", "Wind"),
    stage = c("Refining", "Components", "Refining", "All", "Refining", "Extraction", "Refining", "Manufacturing"),
    iso3 = c("JPN", "JPN", "JPN", "JPN", "AUS", "KOR", "USA", "DEU"),
    stringsAsFactors = FALSE)
}

brief_item <- function(rank, headline, geo, sector, vcn = character(), signal = character(), policy = character(),
                       section = "brief", url = "https://example.com/x") {
  list(section = section, rank = rank, event_id = paste0("ev-", rank, "-", section), headline = headline,
       link = list(url = url, publisher = "Example Wire", published_at = "2026-12-08T10:00:00Z"),
       occurred_on = "2026-12-08",
       tags = list(geography = as.list(geo), sector = as.list(sector), value_chain_node = as.list(vcn),
                   signal_type = as.list(signal), policy_instrument = as.list(policy)))
}

japan_brief <- function() list(
  schema = "neis-brief-export", version = 1, edition_date = "2026-12-09", generated_at = "2026-12-09T07:00:00Z",
  items = list(
    brief_item(1, "Japan announces support package for domestic rare-earth processing", "japan", c("rare-earths", "critical-minerals"),
               c("refining", "processing"), "funding", c("grant", "offtake")),
    brief_item(2, "Iran says Strait of Hormuz will not reopen", "global", c("lng", "oil-gas"), "extraction", "supply_disruption"),
    brief_item(3, "A paywalled story with no link", "japan", "batteries", url = NULL)))

test_that("Brief items map to Explorer countries, technologies, stages and kinds of chart (old and new vocabulary)", {
  nc <- cod_cfg()$news
  it <- cod_news_items(japan_brief(), nc)
  expect_length(it, 2)  # the item with no link is dropped
  expect_equal(it[[1]]$countries, "JPN")
  expect_true(all(c("Rare Earths", "Wind", "Electric Vehicles", "Lithium") %in% it[[1]]$techs))
  expect_equal(it[[1]]$stages, "Refining")  # refining and the legacy "processing" both map to Refining
  expect_true(all(c("investment_trend", "subsidy_mix", "gcim_power", "mineral_outlook") %in% it[[1]]$kinds))
  expect_false(it[[1]]$global)
  expect_true(it[[2]]$global)
  expect_gt(it[[1]]$weight, it[[2]]$weight)
})

test_that("the lead story's country, technology and step score highest; other countries' stories score nothing", {
  nc <- cod_cfg()$news
  cand <- news_pool()
  sc <- cod_news_scores(cand, cod_news_items(japan_brief(), nc), nc)
  # Japan rare-earth refining suppliers: country, tech, stage match; suppliers is off the "money" kinds -> off_kind
  expect_equal(sc$score[1], nc$off_kind, tolerance = 1e-9)
  expect_equal(sc$lead[1], 1L)
  # same country, other technology with no kind link: nothing
  expect_equal(sc$score[2], 0)
  # Korea rare earths, a Japan story: country factor 0 (the global Hormuz story does not name rare earths either)
  expect_equal(sc$score[6], 0)
  # Germany's wind "Manufacturing" subsidies: not Japan -> 0
  expect_equal(sc$score[8], 0)
  # the US FDI chart on rare-earth refining matches the tech, step and kind but not the country -> 0
  expect_equal(sc$score[7], 0)
})

test_that("news weights keep only matching candidates the usual weights allow, and a used story cools down", {
  nc <- cod_cfg()$news
  cand <- news_pool()
  items <- cod_news_items(japan_brief(), nc)
  sc <- cod_news_scores(cand, items, nc)
  w <- rep(1, nrow(cand))
  wn <- cod_news_weights(w, sc, nc)
  expect_true(wn[1] > 0)
  expect_true(all(wn[sc$score < nc$min_score] == 0))
  w0 <- w; w0[1] <- 0  # e.g. the chart was used before
  expect_equal(cod_news_weights(w0, sc, nc)[1], 0)
  hist <- data.frame(date = "2026-12-08", key = "k", template = "suppliers", iso3 = "JPN", tech = "Rare Earths",
                     news_event = items[[1]]$event_id, stringsAsFactors = FALSE)
  cooled <- cod_news_scores(cand, items, nc, hist, "2026-12-09")
  expect_equal(cooled$score[1], sc$score[1] * nc$story_cooldown_factor, tolerance = 1e-9)
})

test_that("a chart spanning several steps matches any of them", {
  nc <- cod_cfg()$news
  cand <- data.frame(template = "subsidy_mix", variable = "v", measure = "m", tech = "Wind", stage = "Manufacturing", iso3 = "DEU",
                     stringsAsFactors = FALSE)
  b <- list(edition_date = "2026-12-09", items = list(
    brief_item(1, "Germany funds wind turbine component plants", "european-union", "wind", "manufacturing", "funding", "grant")))
  sc <- cod_news_scores(cand, cod_news_items(b, nc), nc)
  expect_equal(sc$score, 1)
})

test_that("the edition for a date is the newest on or just before it", {
  eds <- list(list(edition_date = "2026-12-07", generated_at = "a"), list(edition_date = "2026-12-09", generated_at = "a"),
              list(edition_date = "2026-12-09", generated_at = "b"), list(edition_date = "2026-12-11", generated_at = "a"))
  expect_equal(cod_news_edition(eds, "2026-12-09", 1)$generated_at, "b")
  expect_equal(cod_news_edition(eds, "2026-12-10", 1)$edition_date, "2026-12-09")
  expect_null(cod_news_edition(eds, "2026-12-06", 1))
  expect_null(cod_news_edition(eds, "2026-12-13", 1))
  expect_null(cod_news_edition(list(), "2026-12-09"))
})

test_that("the card carries headline, publisher, date and link only, with every key present", {
  nc <- cod_cfg()$news
  it <- cod_news_items(japan_brief(), nc)[[1]]
  card <- cod_news_card(it, japan_brief(), 0.5)
  expect_setequal(names(card), c("headline", "publisher", "url", "date", "rank", "section", "event_id", "edition_date", "score"))
  expect_equal(card$date, "2026-12-08")
  it$link$publisher <- NULL; it$link$published_at <- NULL; it$occurred_on <- NULL
  card <- cod_news_card(it, japan_brief(), 0.5)
  expect_true(is.na(card$publisher) && is.na(card$date))
  expect_false(grepl("editorial_reason|summary", paste(names(unlist(card)), collapse = " ")))
})

test_that("the story is drawn first, so a low-ranked story matching many charts cannot outvote the lead story", {
  nc <- cod_cfg()$news
  # 20 EU EV charts match a rank-10 report; one Japan chart matches the rank-1 story
  cand <- data.frame(template = c("suppliers", rep("ev_leaders", 20)), variable = "v", measure = "m",
                     tech = c("Rare Earths", rep("Electric Vehicles", 20)), stage = c("Refining", rep("Deployment", 20)),
                     iso3 = c("JPN", rep(c("DEU", "FRA", "ITA", "ESP", "NLD"), 4)), stringsAsFactors = FALSE)
  b <- list(edition_date = "2026-12-09", items = list(
    brief_item(1, "Japan curbs rare-earth exports to China", "japan", "rare-earths", "refining", "export_control"),
    brief_item(10, "EV progress report", "european-union", "electric-vehicles", "deployment", "market_signal")))
  m <- cod_news_matrix(cand, cod_news_items(b, nc), nc)
  sw <- cod_news_story_weights(m, rep(1, nrow(cand)), nc)
  expect_gt(sw[1] / sum(sw), 0.6)
  # pooled, the 20 report charts would take most of the odds
  pooled <- cod_news_weights(rep(1, nrow(cand)), cod_news_scores(cand, cod_news_items(b, nc), nc), nc)
  expect_lt(pooled[1] / sum(pooled), sw[1] / sum(sw) - 0.3)
})

test_that("countries named in a headline beat a broad tag; names are matched whole and case-sensitively", {
  nc <- cod_cfg()$news
  nm <- cod_news_country_names(nc$country_aliases)
  expect_setequal(cod_news_countries("RENEWFM: 8 solar projects selected for EUR 38.2 million in Finland and Bulgaria", nm), c("FIN", "BGR"))
  expect_equal(cod_news_countries("Nigeria approves a lithium refinery", nm), "NGA")
  expect_equal(cod_news_countries("Papua New Guinea signs a nickel deal", nm), "PNG")
  expect_setequal(cod_news_countries("Talks with the UK and South Korea", nm), c("GBR", "KOR"))
  expect_length(cod_news_countries("Wild turkey and chad populations", nm), 0)
  b <- list(edition_date = "2026-12-11", items = list(
    brief_item(1, "RENEWFM: 8 solar projects selected for EUR 38.2 million in Finland and Bulgaria", "european-union", "solar", "deployment", "funding"),
    brief_item(2, "China curbs graphite exports", "global", "graphite", "refining", "export_control"),
    brief_item(3, "Georgia Power adds 2 GW of batteries", "united-states", "batteries", "deployment", "investment")))
  it <- cod_news_items(b, nc)
  expect_setequal(it[[1]]$countries, c("FIN", "BGR"))
  expect_false(it[[1]]$global)
  expect_true(it[[2]]$china)
  expect_length(it[[2]]$countries, 0)
  expect_equal(it[[3]]$states, "GA")
  expect_equal(it[[3]]$countries, "USA")                    # Georgia the state, not the country
  cand <- data.frame(template = "gcim_mix", variable = "v", measure = "m", tech = "Solar", stage = "Deployment",
                     iso3 = c("FIN", "BGR", "IRL"), stringsAsFactors = FALSE)
  m <- cod_news_match(cand, it[[1]], nc)
  expect_true(m[1] > 0 && m[2] > 0)
  expect_equal(m[3], 0)                                     # Ireland is not in a story about Finland and Bulgaria
})

test_that("an economy-wide series (CO2) never stands in for a story's technology", {
  nc <- cod_cfg()$news
  b <- list(edition_date = "2026-12-11", items = list(
    brief_item(4, "Canada invests in Ontario's electricity grid to enhance reliability and efficiency", "canada", c("grid", "electricity"),
               character(), "market_signal", "grant")))
  it <- cod_news_items(b, nc)[[1]]
  cand <- data.frame(template = c("ei_trend", "ei_power_mix"), variable = c("co2_mtco2", "mix"), measure = "m", tech = "All",
                     stage = "All", iso3 = "CAN", stringsAsFactors = FALSE)
  m <- cod_news_match(cand, it, nc)
  expect_equal(m[1], 0)
  expect_gt(m[2], 0)
})
