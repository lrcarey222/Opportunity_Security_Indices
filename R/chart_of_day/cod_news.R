# Chart of the Day, news mode (pure): pick the day's chart from what the NEIS Brief ranks as news.
#
# Input: a Brief export from neis-intelligence (`npm run brief:export`, schema "neis-brief-export"), parsed with
# jsonlite::read_json(simplifyVector = FALSE). Config: the `news` block of config/chart_of_day.yml.

if (!exists("%||%", mode = "function")) `%||%` <- function(a, b) if (is.null(a)) b else a

#' The Brief edition for `date`: the newest whose edition_date is on `date` or up to `max_age_days` before it, or NULL.
cod_news_edition <- function(editions, date, max_age_days = 1) {
  if (!length(editions)) return(NULL)
  ed <- as.Date(vapply(editions, function(e) as.character(e$edition_date %||% NA), ""))
  gen <- vapply(editions, function(e) as.character(e$generated_at %||% ""), "")
  age <- as.numeric(as.Date(date) - ed)
  ok <- !is.na(age) & age >= 0 & age <= max_age_days
  if (!any(ok)) return(NULL)
  # newest edition date first; within a date, the latest generated
  i <- which(ok)[order(ed[ok], gen[ok], decreasing = TRUE)][1]
  editions[[i]]
}

#' Map a slug vector through a slug -> values table (a YAML map); unknown slugs map to nothing.
cod_news_map <- function(slugs, table) unique(unlist(lapply(as.character(slugs), function(s) table[[s]]), use.names = FALSE))

#' Brief items as Explorer terms: one list per item with its weight (from rank and section), countries, China and
#' global flags, technologies, stages and the kinds of chart its signals point to.
cod_news_items <- function(brief, nc) {
  items <- brief$items %||% list()
  cnames <- cod_news_country_names(nc$country_aliases)
  out <- lapply(items, function(it) {
    tg <- it$tags %||% list()
    geo <- unlist(tg$geography %||% list())
    sec <- unlist(tg$sector %||% list())
    vcn <- unlist(tg$value_chain_node %||% list())
    sig <- unlist(tg$signal_type %||% list())
    pol <- unlist(tg$policy_instrument %||% list())
    kinds <- unique(c(cod_news_map(c(cod_news_map(sig, nc$signal_type), cod_news_map(pol, nc$policy_instrument)), nc$kinds),
                      cod_news_map(sec, nc$sector_kinds)))
    rank <- as.numeric(it$rank %||% 99)
    w <- rank^(-nc$rank_decay) * if (identical(it$section, "worth_reading")) nc$worth_reading else 1
    countries <- cod_news_map(geo, nc$geography)
    headline <- as.character(it$headline %||% "")
    publisher <- as.character(it$link$publisher %||% "")
    # the state can be in the publisher ("Governor of California") as well as the headline
    states <- unique(c(cod_news_states(headline), cod_news_states(publisher)))
    # countries the headline names beat NEIS's broad tags (2026-12-11: "solar projects in Finland and Bulgaria" was tagged
    # european-union, which spread the story over every EU member and drew an Ireland chart). Headline only: a publisher
    # (Nikkei Asia) says nothing about which country a story is about.
    named <- cod_news_countries(headline, cnames)
    if ("GA" %in% states) named <- setdiff(named, "GEO")
    china_named <- "CHN" %in% named
    named <- setdiff(named, c("CHN", "HKG", "MAC"))
    if (length(named)) countries <- named
    if (length(states)) countries <- unique(c(countries, "USA"))
    china <- any(geo %in% unlist(nc$china_slugs)) || china_named
    list(event_id = as.character(it$event_id %||% ""), rank = rank, section = as.character(it$section %||% "brief"),
         headline = as.character(it$headline %||% ""), weight = w,
         countries = countries, named_countries = named,
         china = china,
         # a story tagged global stays global even when it names countries (Hormuz, Iran); a regional tag gives way
         global = any(geo %in% unlist(nc$global_slugs)) ||
           (!length(named) && !length(states) && (!length(geo) || (!length(countries) && !china))),
         techs = cod_news_map(sec, nc$sector), stages = cod_news_map(vcn, nc$value_chain_node), kinds = kinds,
         link = it$link, occurred_on = it$occurred_on,
         states = states, hooks = cod_news_hooks(headline, pol, nc$hooks, publisher))
  })
  Filter(function(x) nzchar(x$headline) && length(x$link$url %||% NULL), out)
}

#' Country name -> ISO3 for headline matching: countrycode's English names ("South Korea", "United Kingdom") plus
#' config news.country_aliases ("UK", "Türkiye").
cod_news_country_names <- function(aliases = NULL) {
  cl <- countrycode::codelist
  ok <- !is.na(cl$iso3c) & !is.na(cl$country.name.en)
  n <- stats::setNames(as.character(cl$iso3c[ok]), as.character(cl$country.name.en[ok]))
  a <- unlist(aliases)
  if (length(a)) n <- c(n, stats::setNames(as.character(a), names(a)))
  n[order(-nchar(names(n)))]
}

#' Countries named in a text (ISO3), case-sensitive (so "turkey" and "chad" in lower case do not count), longer names
#' first so "Papua New Guinea" is not also "Guinea" and "Niger" never matches inside "Nigeria".
cod_news_countries <- function(text, names) {
  if (!length(text) || !nzchar(text)) return(character())
  h <- text; out <- character()
  for (nm in names(names)) {
    pat <- paste0("(?<![[:alnum:]])", gsub("[.]", "\\\\.", nm), "(?![[:alnum:]])")
    if (grepl(pat, h, perl = TRUE)) { out <- c(out, names[[nm]]); h <- gsub(pat, " ", h, perl = TRUE) }
  }
  unique(out)
}

#' US states named in a headline (postal codes), also as "Californians". Longer names first, so "West Virginia" is not
#' also "Virginia"; "Washington" alone usually means the federal government, so only "Washington State" counts.
cod_news_states <- function(headline) {
  if (!length(headline) || !nzchar(headline)) return(character())
  st <- cod_us_states()
  st <- st[order(-nchar(st))]
  h <- headline; out <- character()
  for (k in names(st)) {
    nm <- if (k == "WA") "Washington State" else st[[k]]
    pat <- paste0("\\b", nm, "(n|ns)?\\b")
    if (grepl(pat, h, ignore.case = TRUE)) { out <- c(out, k); h <- gsub(pat, " ", h, ignore.case = TRUE) }
  }
  out
}

#' Charts a story points at directly: by its policy instruments and by words in its headline (config news.hooks).
#' Federal-money charts only for a federal story (headline or publisher matches hooks$federal_pattern).
cod_news_hooks <- function(headline, instruments, hk, publisher = "") {
  if (is.null(hk)) return(character())
  a <- cod_news_map(instruments, hk$instruments)
  b <- unlist(lapply(hk$keywords, function(k) if (grepl(k$pattern, headline, ignore.case = TRUE, perl = TRUE)) unlist(k$templates)))
  out <- unique(c(a, b))
  fed <- !is.null(hk$federal_pattern) && grepl(hk$federal_pattern, paste(headline, publisher), ignore.case = TRUE, perl = TRUE)
  if (!fed) out <- setdiff(out, unlist(hk$federal_templates))
  out
}

#' How well one Brief item matches each candidate (the item's weight times 0-1, times hooks$factor for a hooked chart).
#' A hooked chart (the story's instrument, a headline keyword, or the state it names) counts as the right kind,
#' technology and step; a state chart for a state the story does not name scores 0.
cod_news_match <- function(cand, it, nc) {
  geo <- ifelse(cand$iso3 %in% it$countries, 1,
         ifelse(it$china & cand$template %in% unlist(nc$china_templates), nc$china,
         ifelse(it$global, nc$global, 0)))
  tech <- if (!length(it$techs)) {
    rep(nc$tech_untagged, nrow(cand))
  } else ifelse(cand$tech %in% it$techs, 1,
                ifelse(cand$tech == "All" & cand$template %in% it$kinds & !cand$template %in% unlist(nc$no_tech_all), nc$tech_all, 0))
  # stage: a chart label spanning steps ("Manufacturing") matches any of them
  cstages <- lapply(cand$stage, function(s) nc$stage_aliases[[s]] %||% s)
  stage <- if (!length(it$stages)) rep(1, nrow(cand)) else
    vapply(cstages, function(s) if (any(s %in% c("All", it$stages)) || all(is.na(s))) 1 else nc$other_stage, 0)
  kind <- ifelse(cand$template %in% it$kinds, 1, nc$off_kind)
  hk <- nc$hooks
  st_t <- cand$template %in% unlist(hk$state_templates)
  named <- length(it$states %||% character()) > 0
  # a named state hooks its default chart (investment) and any other state chart the story's words or instrument hook
  st_hook <- cand$template %in% c(it$hooks, unlist(hk$state_default))
  hooked <- if (named) (st_t & cand$variable %in% it$states & st_hook) | (!st_t & cand$template %in% it$hooks) else
    (!st_t & cand$template %in% it$hooks)
  # a hooked chart fits the story's technology by construction, except a chart drawn per technology (loans to the
  # grid, config hooks.per_technology), which still has to be about one of the story's technologies
  if (any(hooked)) {
    fit <- hooked & !(cand$template %in% unlist(hk$per_technology) & cand$tech != "All")
    tech[fit] <- 1
    stage[hooked] <- 1; kind[hooked] <- hk$factor %||% 1
  }
  out <- it$weight * geo * tech * stage * kind
  if (named) out[st_t & !cand$variable %in% it$states] <- 0
  attr(out, "hooked") <- hooked & out > 0
  out
}

#' Each candidate's news score (its best match over the Brief) and which item gave it (index into `items`, NA if
#' none). Items that led a chart within `story_cooldown_days` (history$news_event) count story_cooldown_factor.
cod_news_scores <- function(cand, items, nc, history = NULL, date = NULL) {
  m <- cod_news_matrix(cand, items, nc, history, date)
  if (!ncol(m)) return(data.frame(score = rep(0, nrow(cand)), lead = rep(NA_integer_, nrow(cand))))
  lead <- max.col(m, ties.method = "first")
  score <- m[cbind(seq_len(nrow(m)), lead)]
  lead[score <= 0] <- NA_integer_
  data.frame(score = score, lead = lead)
}

#' Candidates x Brief items: how well each item matches each candidate, with the story cooldown applied.
cod_news_matrix <- function(cand, items, nc, history = NULL, date = NULL) {
  recent <- character()
  if (!is.null(history) && nrow(history) && !is.null(history$news_event) && !is.null(date)) {
    age <- as.numeric(as.Date(date) - as.Date(history$date))
    recent <- history$news_event[age > 0 & age <= nc$story_cooldown_days]
    recent <- recent[!is.na(recent) & nzchar(recent)]
  }
  cols <- lapply(items, function(it) {
    if (it$event_id %in% recent) it$weight <- it$weight * nc$story_cooldown_factor
    cod_news_match(cand, it, nc)
  })
  m <- matrix(unlist(cols), nrow = nrow(cand), ncol = length(cols))
  # which candidates each story hooks (its state, instrument or headline words): cod_news_weights
  attr(m, "hooked") <- matrix(unlist(lapply(cols, function(v) attr(v, "hooked") %||% rep(FALSE, length(v)))),
                              nrow = nrow(cand), ncol = length(cols))
  m
}

#' News-mode draw weights within one story (a column of the match matrix): candidates scoring min_score or more,
#' weighted score^score_power x (usual weight, relative to its largest)^base_power. A candidate the usual weights rule
#' out (weight 0: an excluded country, a chart already used) stays out. A chart the story hooks (`hooked`) skips the
#' usual-weight factor: the US state charts split the US's share 51 ways, so their usual weights are tiny, and the
#' story, not the long-run mix, is why they are in the pool.
cod_news_weights <- function(w, sc, nc, hooked = NULL) {
  score <- if (is.data.frame(sc)) sc$score else sc
  rel <- if (any(w > 0)) w / max(w) else w
  if (!is.null(hooked)) rel[hooked & w > 0] <- 1
  ifelse(score >= nc$min_score & w > 0, score^nc$score_power * rel^nc$base_power, 0)
}

#' Odds of each story leading the day: its best eligible match, to the score_power. Ranking the stories first (rather
#' than pooling every candidate) keeps a low-ranked story that happens to match many charts (an EV report touching
#' every EU market) from outvoting the lead story.
cod_news_story_weights <- function(m, w, nc) {
  if (!ncol(m)) return(numeric())
  apply(m, 2, function(s) {
    ok <- s >= nc$min_score & w > 0
    if (any(ok)) max(s[ok])^nc$score_power else 0
  })
}

#' The card's "In the news" block for the item that led the pick: headline, publisher, date and link only.
cod_news_card <- function(it, brief, score) {
  l <- it$link %||% list()
  pub <- l$published_at %||% it$occurred_on
  # NA (JSON null), not NULL, so every key is always present
  list(headline = it$headline, publisher = l$publisher %||% NA_character_, url = l$url,
       date = if (is.null(pub)) NA_character_ else substr(as.character(pub), 1, 10),
       rank = it$rank, section = it$section, event_id = it$event_id,
       edition_date = as.character(brief$edition_date), score = signif(score, 3))
}
