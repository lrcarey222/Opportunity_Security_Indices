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
    list(event_id = as.character(it$event_id %||% ""), rank = rank, section = as.character(it$section %||% "brief"),
         headline = as.character(it$headline %||% ""), weight = w,
         countries = countries,
         china = any(geo %in% unlist(nc$china_slugs)),
         global = !length(geo) || any(geo %in% unlist(nc$global_slugs)) || (!length(countries) && !any(geo %in% unlist(nc$china_slugs))),
         techs = cod_news_map(sec, nc$sector), stages = cod_news_map(vcn, nc$value_chain_node), kinds = kinds,
         link = it$link, occurred_on = it$occurred_on)
  })
  Filter(function(x) nzchar(x$headline) && length(x$link$url %||% NULL), out)
}

#' How well one Brief item matches each candidate (0-1 times the item's weight).
cod_news_match <- function(cand, it, nc) {
  geo <- ifelse(cand$iso3 %in% it$countries, 1,
         ifelse(it$china & cand$template %in% unlist(nc$china_templates), nc$china,
         ifelse(it$global, nc$global, 0)))
  tech <- if (!length(it$techs)) {
    rep(nc$tech_untagged, nrow(cand))
  } else ifelse(cand$tech %in% it$techs, 1, ifelse(cand$tech == "All" & cand$template %in% it$kinds, nc$tech_all, 0))
  # stage: a chart label spanning steps ("Manufacturing") matches any of them
  cstages <- lapply(cand$stage, function(s) nc$stage_aliases[[s]] %||% s)
  stage <- if (!length(it$stages)) rep(1, nrow(cand)) else
    vapply(cstages, function(s) if (any(s %in% c("All", it$stages)) || all(is.na(s))) 1 else nc$other_stage, 0)
  kind <- ifelse(cand$template %in% it$kinds, 1, nc$off_kind)
  it$weight * geo * tech * stage * kind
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
  m <- vapply(items, function(it) {
    if (it$event_id %in% recent) it$weight <- it$weight * nc$story_cooldown_factor
    cod_news_match(cand, it, nc)
  }, numeric(nrow(cand)))
  if (is.null(dim(m))) m <- matrix(m, nrow = nrow(cand))
  m
}

#' News-mode draw weights within one story (a column of the match matrix): candidates scoring min_score or more,
#' weighted score^score_power x (usual weight, relative to its largest)^base_power. A candidate the usual weights rule
#' out (weight 0: an excluded country, a chart already used) stays out.
cod_news_weights <- function(w, sc, nc) {
  score <- if (is.data.frame(sc)) sc$score else sc
  rel <- if (any(w > 0)) w / max(w) else w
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
