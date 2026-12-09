# USAspending request helpers shared by the federal spending pull scripts (IO; not part of the pure engine).
#
# api.usaspending.gov intermittently drops TLS connections on one IP family ("server closed abruptly"; IPv6 and IPv4
# alternated on 2026-11-28), and parallel request streams got throttled, so: one stream, retries that rotate the
# address family (default, IPv4, IPv6), and spaced-out polling.

fs_api <- "https://api.usaspending.gov/api/v2/"

fs_fetch <- function(url, body = NULL, timeout = 300, attempts = 9) {
  r <- NULL
  for (attempt in seq_len(attempts)) {
    h <- curl::new_handle(timeout = timeout, ipresolve = c(0L, 1L, 2L)[(attempt - 1) %% 3 + 1])
    if (!is.null(body)) {
      curl::handle_setheaders(h, "Content-Type" = "application/json")
      curl::handle_setopt(h, postfields = jsonlite::toJSON(body, auto_unbox = TRUE, null = "null"))
    }
    r <- tryCatch(curl::curl_fetch_memory(url, handle = h), error = function(e) NULL)
    if (!is.null(r) && r$status_code == 200) return(r$content)
    if (attempt %% 3 == 0) Sys.sleep(60 * attempt / 3)
  }
  stop("Request failed: ", url, if (!is.null(r)) paste0(" (HTTP ", r$status_code, ": ", substr(rawToChar(r$content), 1, 200), ")"))
}

# Submit a download request (account or award endpoint), wait for it, and return the paths of the extracted CSVs.
fs_download <- function(endpoint, body, poll_seconds = 30, max_polls = 120) {
  req <- jsonlite::fromJSON(rawToChar(fs_fetch(paste0(fs_api, endpoint), body)))
  if (is.null(req$status_url)) stop("No download started: ", substr(jsonlite::toJSON(req, auto_unbox = TRUE), 1, 300))
  for (i in seq_len(max_polls)) {
    st <- jsonlite::fromJSON(rawToChar(fs_fetch(req$status_url)))
    if (st$status %in% c("finished", "failed")) break
    Sys.sleep(poll_seconds)
  }
  if (st$status != "finished") stop("Download did not finish: ", req$file_name, " (", st$status, ")")
  zf <- tempfile(fileext = ".zip"); writeBin(fs_fetch(req$file_url, timeout = 1800), zf)
  ex <- tempfile(); utils::unzip(zf, exdir = ex); unlink(zf)
  list(files = list.files(ex, pattern = "\\.csv$", full.names = TRUE, recursive = TRUE), dir = ex, request = req$download_request)
}

# Row-bind data frames whose columns differ (download parts can carry different column sets); missing columns are NA.
fs_rbind_union <- function(dfs) {
  dfs <- Filter(function(d) !is.null(d) && nrow(d) > 0, dfs)
  if (!length(dfs)) return(NULL)
  cols <- Reduce(union, lapply(dfs, names))
  do.call(rbind, lapply(dfs, function(d) { for (m in setdiff(cols, names(d))) d[[m]] <- NA_character_; d[, cols, drop = FALSE] }))
}
