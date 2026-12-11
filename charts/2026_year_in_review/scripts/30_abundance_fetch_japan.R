# Chart family 3: polite, resumable download of Japan's EGC electricity trading report workbooks (電力取引報 集計結果).
#
#   Rscript charts/2026_year_in_review/scripts/30_abundance_fetch_japan.R
#
# The EGC site (CloudFront) serves its public xlsx files to a browser user agent with the listing page as referer, and
# answers bursts with an HTTP 202 challenge page. We do NOT try to solve that challenge: we space requests, back off once,
# and stop for this run if the site keeps refusing. Re-run later to resume; 31_abundance_data.R uses whatever is cached
# and only forms calendar-year averages from complete years.
source(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])), "lib_render.R"))
FAMILY <- "03_abundance"
ua <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64)"
pages <- c(results = "https://www.egc.meti.go.jp/info/business/report/results.html",
           results_log = "https://www.egc.meti.go.jp/info/business/report/results_log.html")
gap <- as.numeric(Sys.getenv("YIR_EGC_GAP", "8"))

get <- function(url, dest, referer) {
  h <- curl::new_handle(useragent = ua, referer = referer, followlocation = TRUE, timeout = 120)
  r <- tryCatch(curl::curl_fetch_memory(url, handle = h), error = function(e) NULL)
  if (is.null(r) || r$status_code != 200 || length(r$content) < 2000) return(if (is.null(r)) NA_integer_ else r$status_code)
  writeBin(r$content, dest); 200L
}

links <- list()
for (nm in names(pages)) {
  dest <- yir_raw(FAMILY, "egc", paste0(nm, ".html"))
  if (!file.exists(dest) || file.info(dest)$size < 2000 || identical(Sys.getenv("YIR_REFRESH"), "1")) {
    st <- get(pages[[nm]], dest, pages[["results"]]); Sys.sleep(gap)
    if (!identical(st, 200L)) message("Listing ", nm, " refused (", st, "); using cached copy if any")
  }
  if (!file.exists(dest)) next
  h <- paste(readLines(dest, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  l <- unique(regmatches(h, gregexpr('/info/public/excel/[0-9a-z_]+\\.xlsx', h))[[1]])
  links[[nm]] <- data.frame(link = l, referer = pages[[nm]], stringsAsFactors = FALSE)
}
links <- do.call(rbind, links)
egc_dir <- dirname(yir_raw(FAMILY, "egc", "x"))
todo <- links[!file.exists(file.path(egc_dir, basename(links$link))), ]
message(nrow(links), " workbooks listed; ", nrow(todo), " to fetch")
fails <- 0
for (i in seq_len(nrow(todo))) {
  dest <- yir_raw(FAMILY, "egc", basename(todo$link[i]))
  st <- get(paste0("https://www.egc.meti.go.jp", todo$link[i]), dest, todo$referer[i])
  if (!identical(st, 200L)) {
    message("Refused (", st, ") ", basename(dest), "; backing off 60 s")
    Sys.sleep(60)
    st <- get(paste0("https://www.egc.meti.go.jp", todo$link[i]), dest, todo$referer[i])
    if (!identical(st, 200L)) { fails <- fails + 1; message("Still refused; stopping this run (re-run later to resume)"); break }
  }
  Sys.sleep(gap)
}
n_have <- sum(file.exists(file.path(egc_dir, basename(links$link))))
message(sprintf("EGC cache: %d of %d workbooks", n_have, nrow(links)))
