# Source register: one catalogue of every external dataset the repository uses.
#
# Three kinds of record feed it, all mapped to the columns in SOURCE_REGISTER_COLUMNS:
#   1. config/raw_inputs_manifest.yml   - files the pipeline reads (wiring owned by scripts/01).
#   2. config/source_register.yml       - sources the manifest cannot hold: folder inputs, chart-only
#                                         sources, and sources staged so far only on a branch.
#   3. <project>/data/sources.csv       - a chart or memo project's own register, in the Year in
#                                         Review format (source_id, name, publisher, url, family,
#                                         retrieved, published, units, coverage, frequency, status,
#                                         licence, limitations, local_file).
#
# Pure functions only: lists and data frames in, data frames out. File IO is in
# scripts/utils/source_register_io.R and scripts/03_build_source_register.R.

SOURCE_REGISTER_COLUMNS <- c(
  "source_id", "name", "publisher", "url", "licence", "redistribution",
  "retrieved", "published", "coverage", "units", "frequency", "limitations",
  "consumers", "location", "status", "branch", "origin"
)

# open      - the data may be republished (in the Explorer bundle, on Pages, in a CSV download).
# cite_only - values may be quoted or charted with a citation, but the data are not redistributed.
# internal  - analysis only; nothing derived from it ships without a licence check.
SOURCE_REDISTRIBUTION <- c("open", "cite_only", "internal")

# Where a source stands relative to the framework.
#   integrated  - read by the pipeline on main (manifest entries, or folder inputs of a main script).
#   chart_only  - read on main, but only by a chart or memo module.
#   branch_only - staged only on an unmerged branch (named in `branch`).
#   archived    - kept in the raw-data folder but read by no live code on main: a previous vintage
#                 kept for comparison, or an input of Legacy Scripts/ only.
SOURCE_STATUS <- c("integrated", "chart_only", "branch_only", "archived")

source_register_chr <- function(x) {
  if (is.null(x) || length(x) == 0) return(NA_character_)
  x <- unlist(x, use.names = FALSE)
  x <- as.character(x)
  x <- x[!is.na(x) & nzchar(trimws(x))]
  if (length(x) == 0) NA_character_ else paste(trimws(x), collapse = "; ")
}

source_register_empty <- function() {
  df <- as.data.frame(
    stats::setNames(replicate(length(SOURCE_REGISTER_COLUMNS), character(), simplify = FALSE), SOURCE_REGISTER_COLUMNS),
    stringsAsFactors = FALSE
  )
  df
}

source_register_row <- function(fields) {
  values <- lapply(SOURCE_REGISTER_COLUMNS, function(col) source_register_chr(fields[[col]]))
  as.data.frame(stats::setNames(values, SOURCE_REGISTER_COLUMNS), stringsAsFactors = FALSE)
}

source_register_bind <- function(rows) {
  rows <- Filter(function(r) !is.null(r) && nrow(r) > 0, rows)
  if (length(rows) == 0) return(source_register_empty())
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

# Manifest entries (already normalised by normalize_raw_input_entry()) to register rows.
# The manifest describes pipeline files, so a row is `integrated` (unless the entry sets `status`, e.g.
# archived for a superseded input) and consumed by the engine scripts listed in required_by.
source_register_from_manifest <- function(manifest) {
  rows <- lapply(manifest, function(e) {
    location <- if (!is.na(e$path)) {
      paste0("data/raw/", e$path)
    } else {
      paste0("data/raw/", if (!is.na(e$subdir)) paste0(e$subdir, "/") else "", "<newest match: ", e$pattern, ">")
    }
    consumers <- e$consumers
    if (is.null(consumers) || length(consumers) == 0) {
      consumers <- if (length(e$required_by) > 0) paste0("script:", basename(e$required_by)) else "engine"
    }
    source_register_row(list(
      source_id = e$id,
      name = e$source_name,
      publisher = e$publisher,
      url = e$url,
      licence = e$licence,
      redistribution = e$redistribution,
      retrieved = e$retrieved,
      published = e$published,
      coverage = e$coverage,
      units = e$units,
      frequency = e$cadence,
      limitations = e$limitations,
      consumers = consumers,
      location = location,
      status = if (is.null(e$status) || is.na(e$status)) "integrated" else e$status,
      branch = NA_character_,
      origin = "config/raw_inputs_manifest.yml"
    ))
  })
  source_register_bind(rows)
}

# Hand-curated entries from config/source_register.yml (a list of mappings).
source_register_from_entries <- function(entries, origin = "config/source_register.yml") {
  rows <- lapply(entries, function(e) {
    if (!is.list(e) || is.null(e$source_id)) {
      stop("Every entry in ", origin, " needs a source_id.")
    }
    location <- e$location
    if (!is.null(location)) location <- as.character(unlist(location))
    source_register_row(c(
      e[setdiff(names(e), c("consumers", "location"))],
      list(
        consumers = e$consumers,
        location = location,
        origin = origin
      )
    ))
  })
  source_register_bind(rows)
}

# A project register (data frame read from <project>/data/sources.csv) to register rows.
# `project_dir` is the repo-relative directory holding the project (the parent of data/), used to
# make local_file repo-relative and to label the consumer.
source_register_from_project <- function(df, project_dir, origin) {
  if (nrow(df) == 0) return(source_register_empty())
  required <- c("source_id", "name")
  missing <- setdiff(required, names(df))
  if (length(missing) > 0) {
    stop(origin, " is missing required column(s): ", paste(missing, collapse = ", "))
  }
  col <- function(name) if (name %in% names(df)) as.character(df[[name]]) else rep(NA_character_, nrow(df))

  project <- basename(project_dir)
  local_file <- col("local_file")
  location <- ifelse(
    is.na(local_file) | !nzchar(trimws(local_file)),
    NA_character_,
    paste0(project_dir, "/", sub("^\\./", "", gsub("\\\\", "/", local_file)))
  )
  family <- col("family")
  consumers <- ifelse(
    is.na(family) | !nzchar(family),
    paste0("project:", project),
    paste0("project:", project, "/", family)
  )

  rows <- lapply(seq_len(nrow(df)), function(i) {
    source_register_row(list(
      source_id = col("source_id")[i],
      name = col("name")[i],
      publisher = col("publisher")[i],
      url = col("url")[i],
      licence = col("licence")[i],
      redistribution = col("redistribution")[i],
      retrieved = col("retrieved")[i],
      published = col("published")[i],
      coverage = col("coverage")[i],
      units = col("units")[i],
      frequency = col("frequency")[i],
      limitations = col("limitations")[i],
      consumers = consumers[i],
      location = location[i],
      # A project register's own `status` column describes the data (e.g. "observed"), not the
      # source's place in the framework, so the project's status comes from the caller.
      status = "chart_only",
      branch = NA_character_,
      origin = origin
    ))
  })
  source_register_bind(rows)
}

# Bind register parts; a source_id may appear once. Rows are ordered by status then id.
combine_source_registers <- function(parts) {
  out <- source_register_bind(parts)
  dup <- unique(out$source_id[duplicated(out$source_id)])
  if (length(dup) > 0) {
    where <- vapply(dup, function(id) paste(unique(out$origin[out$source_id == id]), collapse = " + "), character(1))
    stop(
      "Duplicate source_id(s) in the source register:\n",
      paste0("  - ", dup, " (", where, ")", collapse = "\n"),
      "\nGive each source one id, or drop the copy from config/source_register.yml."
    )
  }
  status_rank <- match(out$status, SOURCE_STATUS)
  status_rank[is.na(status_rank)] <- length(SOURCE_STATUS) + 1L
  # radix: byte order, so the committed CSV sorts the same on Windows and on CI's Linux.
  out <- out[order(status_rank, out$source_id, method = "radix"), , drop = FALSE]
  rownames(out) <- NULL
  out
}

# Problems with a combined register, as a data frame of (source_id, severity, issue).
# `error` rows break the build; `warning` rows are curation gaps to close over time.
validate_source_register <- function(register) {
  issues <- list()
  add <- function(id, severity, issue) {
    issues[[length(issues) + 1L]] <<- data.frame(source_id = id, severity = severity, issue = issue, stringsAsFactors = FALSE)
  }
  for (i in seq_len(nrow(register))) {
    r <- register[i, , drop = FALSE]
    id <- r$source_id
    if (is.na(id) || !grepl("^[a-z0-9][a-z0-9_]*$", id)) add(id, "error", "source_id must be lower snake_case")
    if (is.na(r$name)) add(id, "error", "name is missing")
    if (!is.na(r$redistribution) && !r$redistribution %in% SOURCE_REDISTRIBUTION) {
      add(id, "error", paste0("redistribution '", r$redistribution, "' is not one of ", paste(SOURCE_REDISTRIBUTION, collapse = ", ")))
    }
    if (!is.na(r$status) && !r$status %in% SOURCE_STATUS) {
      add(id, "error", paste0("status '", r$status, "' is not one of ", paste(SOURCE_STATUS, collapse = ", ")))
    }
    if (identical(r$status, "branch_only") && is.na(r$branch)) add(id, "error", "branch_only sources must name their branch")
    if (is.na(r$location)) add(id, "error", "location is missing")
    if (is.na(r$url)) add(id, "warning", "url is missing")
    if (is.na(r$licence)) add(id, "warning", "licence is missing")
    if (is.na(r$redistribution)) add(id, "warning", "redistribution is not set")
  }
  if (length(issues) == 0) {
    return(data.frame(source_id = character(), severity = character(), issue = character(), stringsAsFactors = FALSE))
  }
  do.call(rbind, issues)
}

# Top-level entries of data/raw (file or folder names) that no register row accounts for.
# A row covers an entry when its location starts with data/raw/<entry>, or when a manifest
# pattern matches the entry's name. `ignore` holds names that are not sources (logs, caches).
unregistered_raw_entries <- function(raw_entries, register, patterns = character(), ignore = character()) {
  raw_entries <- setdiff(raw_entries, ignore)
  if (length(raw_entries) == 0) return(character())

  locations <- unlist(strsplit(register$location[!is.na(register$location)], ";\\s*"))
  raw_locations <- sub("^data/raw/", "", locations[startsWith(locations, "data/raw/")])
  covered_tops <- unique(sub("/.*$", "", raw_locations))

  covered <- raw_entries %in% covered_tops
  if (length(patterns) > 0) {
    by_pattern <- vapply(raw_entries, function(entry) {
      any(vapply(patterns, function(p) isTRUE(tryCatch(suppressWarnings(grepl(p, entry)), error = function(e) FALSE)), logical(1)))
    }, logical(1))
    covered <- covered | by_pattern
  }
  sort(raw_entries[!covered])
}
