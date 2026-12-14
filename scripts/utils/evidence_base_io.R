# NEIS Industrial Policy Evidence Base: IO helpers (the R/evidence_base/ engine is pure).
# Used by scripts/50-53 and tests/testthat/test-evidence-base.R.

eb_source_engine <- function(repo_root) {
  for (f in c("eb_compile.R", "eb_validate.R", "eb_synthesis.R", "eb_discovery.R", "eb_export.R", "eb_review.R")) {
    p <- file.path(repo_root, "R", "evidence_base", f)
    if (file.exists(p)) source(p, local = FALSE)
  }
  invisible(TRUE)
}

eb_read_csv <- function(path) {
  utils::read.csv(path, stringsAsFactors = FALSE, na.strings = c("", "NA"), check.names = FALSE, encoding = "UTF-8")
}

eb_paths <- function(repo_root) {
  list(
    config = file.path(repo_root, "config", "evidence_base"),
    ips_config = file.path(repo_root, "config", "industrial_policy"),
    studies = Sys.getenv("OPSI_EB_STUDIES", file.path(repo_root, "data", "evidence_base", "studies")),
    curated = file.path(repo_root, "data", "evidence_base", "curated"),
    discovery = file.path(repo_root, "data", "evidence_base", "discovery"),
    out = Sys.getenv("OPSI_EB_OUT", file.path(repo_root, "outputs", "evidence_base"))
  )
}

eb_read_vocab <- function(repo_root) {
  p <- eb_paths(repo_root)
  v <- yaml::read_yaml(file.path(p$config, "vocab.yml"))
  v$instruments <- eb_read_csv(file.path(p$config, "instrument_crosswalk.csv"))
  v$families <- eb_read_csv(file.path(p$config, "instrument_families.csv"))
  v$barriers <- eb_read_csv(file.path(p$config, "barrier_crosswalk.csv"))
  v$rationales <- eb_read_csv(file.path(p$config, "rationales.csv"))
  v$designs <- eb_read_csv(file.path(p$config, "research_designs.csv"))
  v$outcomes <- eb_read_csv(file.path(p$config, "outcomes.csv"))
  v$technologies <- eb_read_csv(file.path(p$config, "technologies.csv"))
  v$maturity_phases <- eb_read_csv(file.path(p$config, "maturity_phases.csv"))
  v$outcomes$activity_measure <- as.logical(v$outcomes$activity_measure)
  v
}

eb_read_ips_ids <- function(repo_root) {
  p <- eb_paths(repo_root)
  list(instruments = eb_read_csv(file.path(p$ips_config, "instruments.csv"))$instrument_id,
       constraints = eb_read_csv(file.path(p$ips_config, "constraints.csv"))$constraint_id)
}

eb_read_studies <- function(repo_root, files = NULL) {
  p <- eb_paths(repo_root)
  if (is.null(files)) files <- sort(list.files(p$studies, pattern = "\\.ya?ml$", full.names = TRUE))
  recs <- lapply(files, function(f) {
    tryCatch(yaml::read_yaml(f), error = function(e) {
      stop("YAML parse error in ", basename(f), ": ", conditionMessage(e), call. = FALSE)
    })
  })
  list(records = recs, files = files)
}

# Curated tables: YAML lists of records in data/evidence_base/curated/<table>.yml (top-level key = table name).
eb_read_curated <- function(repo_root) {
  p <- eb_paths(repo_root)
  out <- list()
  for (f in list.files(p$curated, pattern = "\\.ya?ml$", full.names = TRUE)) {
    y <- yaml::read_yaml(f)
    for (nm in names(y)) out[[nm]] <- y[[nm]]
  }
  out
}

# Review ledgers written by scripts/60 --import (data/evidence_base/reviews/*.csv), stacked.
eb_read_ledgers <- function(repo_root) {
  d <- file.path(repo_root, "data", "evidence_base", "reviews")
  fs <- sort(list.files(d, pattern = "\\.csv$", full.names = TRUE))
  if (!length(fs)) return(data.frame())
  out <- do.call(rbind, lapply(fs, function(f) {
    x <- utils::read.csv(f, stringsAsFactors = FALSE, colClasses = "character", na.strings = c("", "NA"),
                         encoding = "UTF-8")
    x$ledger_file <- basename(f)
    x
  }))
  out
}

eb_write_csv <- function(df, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(df, path, row.names = FALSE, na = "", fileEncoding = "UTF-8")
}

eb_write_json <- function(x, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  jsonlite::write_json(x, path, auto_unbox = TRUE, na = "null", null = "null", digits = NA, pretty = FALSE)
}

eb_find_root <- function(marker = file.path("config", "evidence_base")) {
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  starts <- c(if (length(fa)) dirname(sub("^--file=", "", fa[1])), getwd())
  for (start in starts) {
    d <- normalizePath(start, winslash = "/", mustWork = FALSE)
    repeat {
      if (dir.exists(file.path(d, marker))) return(d)
      if (dirname(d) == d) break
      d <- dirname(d)
    }
  }
  stop("Unable to find the repo root (a parent directory holding ", marker, ").")
}
