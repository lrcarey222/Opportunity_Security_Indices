# NEIS Industrial Policy Evidence Base: literature discovery helpers. Pure (no network): build query URLs, parse API
# responses already read into R lists, normalise, deduplicate and screen candidates. scripts/51 does the IO.

eb_openalex_url <- function(query, from_year = NULL, to_year = NULL, per_page = 25, page = 1) {
  filt <- character(0)
  if (!is.null(from_year)) filt <- c(filt, paste0("from_publication_date:", from_year, "-01-01"))
  if (!is.null(to_year)) filt <- c(filt, paste0("to_publication_date:", to_year, "-12-31"))
  q <- paste0("https://api.openalex.org/works?search=", utils::URLencode(query, reserved = TRUE),
              "&per-page=", per_page, "&page=", page, "&sort=relevance_score:desc")
  if (length(filt)) q <- paste0(q, "&filter=", paste(filt, collapse = ","))
  q
}

eb_crossref_url <- function(bibliographic, rows = 3) {
  paste0("https://api.crossref.org/works?query.bibliographic=", utils::URLencode(bibliographic, reserved = TRUE),
         "&rows=", rows)
}

# Rebuild an OpenAlex inverted-index abstract.
eb_openalex_abstract <- function(inv) {
  if (is.null(inv) || !length(inv)) return(NA_character_)
  pos <- unlist(lapply(names(inv), function(w) setNames(rep(w, length(inv[[w]])), unlist(inv[[w]]))))
  paste(pos[order(as.integer(names(pos)))], collapse = " ")
}

# Drop the query string of pre-signed download links (AWS X-Amz-*, Google signatures): they embed credential ids,
# expire quickly and trip the repository secret scan. Other URLs are returned unchanged.
eb_strip_signed_url <- function(u) {
  if (is.na(u)) return(u)
  if (grepl("[?&](X-Amz-|X-Goog-|Signature=|AWSAccessKeyId=)", u)) sub("[?].*$", "", u) else u
}

eb_parse_openalex <- function(res, query_id) {
  items <- res$results %||% list()
  if (!length(items)) return(data.frame())
  rows <- lapply(items, function(w) {
    auth <- vapply(w$authorships %||% list(), function(a) eb_scalar(a$author$display_name), character(1))
    data.frame(
      query_id = query_id, source_db = "openalex", openalex_id = eb_scalar(w$id),
      doi = sub("^https?://doi.org/", "", tolower(eb_scalar(w$doi))), title = eb_scalar(w$title),
      authors = paste(utils::head(auth, 6), collapse = "; "), year = eb_scalar(w$publication_year),
      venue = eb_scalar(w$primary_location$source$display_name), type = eb_scalar(w$type),
      cited_by_count = eb_scalar(w$cited_by_count), is_oa = eb_scalar(w$open_access$is_oa),
      oa_url = eb_strip_signed_url(eb_scalar(w$open_access$oa_url)),
      abstract = substr(eb_openalex_abstract(w$abstract_inverted_index), 1, 1500),
      stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

eb_parse_crossref <- function(res, query_id) {
  items <- res$message$items %||% list()
  if (!length(items)) return(data.frame())
  rows <- lapply(items, function(w) {
    auth <- vapply(w$author %||% list(), function(a) paste(eb_scalar(a$family), eb_scalar(a$given), sep = ", "),
                   character(1))
    yr <- tryCatch(w$issued$`date-parts`[[1]][[1]], error = function(e) NA)
    data.frame(query_id = query_id, source_db = "crossref", openalex_id = NA_character_, doi = tolower(eb_scalar(w$DOI)),
               title = eb_scalar(w$title), authors = paste(utils::head(auth, 6), collapse = "; "),
               year = as.character(yr %||% NA), venue = eb_scalar(w$`container-title`), type = eb_scalar(w$type),
               cited_by_count = eb_scalar(w$`is-referenced-by-count`), is_oa = NA_character_, oa_url = NA_character_,
               abstract = NA_character_, stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

# Deduplicate candidates against each other and against the corpus (DOI first, then normalised title + year).
# Working papers and published versions: same normalised title within 4 years => possible_version.
eb_dedupe_candidates <- function(cand, studies) {
  if (!nrow(cand)) return(cand)
  cand$norm_title <- eb_norm_title(cand$title)
  cand <- cand[!duplicated(ifelse(is.na(cand$doi) | !nzchar(cand$doi), cand$norm_title, cand$doi)), , drop = FALSE]
  cand <- cand[!duplicated(paste(cand$norm_title, cand$year)), , drop = FALSE]
  st_doi <- tolower(studies$doi %||% character(0))
  st_title <- eb_norm_title(studies$title %||% character(0))
  st_year <- suppressWarnings(as.integer(studies$year %||% integer(0)))
  cy <- suppressWarnings(as.integer(cand$year))
  cand$corpus_match <- vapply(seq_len(nrow(cand)), function(i) {
    if (!is.na(cand$doi[i]) && nzchar(cand$doi[i]) && cand$doi[i] %in% st_doi) {
      return(studies$study_id[match(cand$doi[i], st_doi)])
    }
    j <- which(st_title == cand$norm_title[i])
    if (length(j)) return(studies$study_id[j[1]])
    NA_character_
  }, character(1))
  cand$possible_version_of <- vapply(seq_len(nrow(cand)), function(i) {
    if (!is.na(cand$corpus_match[i])) return(NA_character_)
    sim <- eb_title_similarity(cand$norm_title[i], st_title)
    j <- which(sim >= 0.85 & abs(st_year - cy[i]) <= 4)
    if (length(j)) studies$study_id[j[1]] else NA_character_
  }, character(1))
  cand
}

# Jaccard similarity of word sets.
eb_title_similarity <- function(a, b) {
  wa <- unique(strsplit(a, " ", fixed = TRUE)[[1]])
  vapply(b, function(x) {
    wb <- unique(strsplit(x, " ", fixed = TRUE)[[1]])
    if (!length(wa) || !length(wb)) return(0)
    length(intersect(wa, wb)) / length(union(wa, wb))
  }, numeric(1), USE.NAMES = FALSE)
}

# Rule-based first screen (title/abstract). Returns screened_in / screened_out with a reason. Human or agent review
# follows for screened_in records; this only removes clear non-matches.
eb_screen_candidates <- function(cand, protocol) {
  if (!nrow(cand)) return(cand)
  txt <- tolower(paste(cand$title, cand$abstract))
  inc <- protocol$screening$include_any %||% character(0)
  exc <- protocol$screening$exclude_any %||% character(0)
  yr <- suppressWarnings(as.integer(cand$year))
  cand$screen_decision <- "screened_in"
  cand$screen_reason <- "matches inclusion terms"
  no_inc <- !Reduce(`|`, lapply(inc, function(k) grepl(k, txt, fixed = TRUE)), init = FALSE)
  cand$screen_decision[no_inc] <- "screened_out"; cand$screen_reason[no_inc] <- "no inclusion term in title/abstract"
  hit_exc <- Reduce(`|`, lapply(exc, function(k) grepl(k, txt, fixed = TRUE)), init = FALSE)
  cand$screen_decision[hit_exc] <- "screened_out"; cand$screen_reason[hit_exc] <- "exclusion term in title/abstract"
  old <- !is.na(yr) & yr < (protocol$screening$min_year %||% 1900)
  cand$screen_decision[old] <- "screened_out"; cand$screen_reason[old] <- "before minimum year"
  dup <- !is.na(cand$corpus_match)
  cand$screen_decision[dup] <- "already_in_corpus"; cand$screen_reason[dup] <- paste("matches", cand$corpus_match[dup])
  cand
}
