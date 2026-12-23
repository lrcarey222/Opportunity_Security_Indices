# Industrial Capability Space: IO helpers shared by scripts/capability_space/*.R and scripts/65-68.
# All file and network access of the module goes through these functions; R/capability_space/ stays pure.
#
# Conventions
#   - Raw downloads: <paths$raw>/<source_id>/<vintage>/<file>, vintage = retrieval date (YYYY-MM-DD).
#     A vintage folder is never overwritten: re-running on the same day reuses cached files unless
#     force = TRUE. Every download is appended to <vintage>/MANIFEST.csv (url with keys redacted,
#     sha256, bytes, retrieved_at) and to the module acquisition log.
#   - API keys come from environment variables named in config/capability_space/module.yml. If unset,
#     the .Renviron named by OPSI_RENVIRON (or ~/.Renviron, or the user's Documents/.Renviron) is read.
#     Keys are never written to disk or logs (cs_redact()).

suppressPackageStartupMessages({
  for (p in c("yaml", "jsonlite", "digest", "curl", "readr", "dplyr")) {
    if (!requireNamespace(p, quietly = TRUE)) stop("Package '", p, "' is required.")
  }
})

cs_find_root <- function(start = NULL) {
  starts <- c(start, getOption("opportunity_security.repo_root"),
              {fa <- grep("^--file=", commandArgs(FALSE), value = TRUE); if (length(fa)) dirname(sub("^--file=", "", fa[1]))},
              getwd())
  for (s in starts[nzchar(starts)]) {
    d <- normalizePath(s, winslash = "/", mustWork = FALSE)
    while (dirname(d) != d) {
      if (file.exists(file.path(d, "config", "capability_space", "module.yml"))) return(d)
      d <- dirname(d)
    }
  }
  stop("Cannot find the repo root (config/capability_space/module.yml).")
}

cs_source_engine <- function(root = cs_find_root()) {
  for (f in sort(list.files(file.path(root, "R", "capability_space"), pattern = "\\.R$", full.names = TRUE))) {
    source(f, local = FALSE)
  }
  invisible(TRUE)
}

cs_config <- function(root = cs_find_root()) {
  f <- Sys.getenv("OPSI_CAPABILITY_SPACE", file.path(root, "config", "capability_space", "module.yml"))
  cfg <- yaml::read_yaml(f)
  cfg$root <- root
  cfg$schema <- yaml::read_yaml(file.path(root, "config", "capability_space", "schema.yml"))
  cfg$vocab <- yaml::read_yaml(file.path(root, "config", "capability_space", "vocab.yml"))
  cfg
}

cs_path <- function(cfg, key, ...) {
  base <- cfg$paths[[key]]
  if (is.null(base)) stop("Unknown path key: ", key)
  p <- file.path(cfg$root, base, ...)
  p
}

# Per-technology diagnostic spec: config/capability_space/technologies/<tech>/<part>.yml (part = industry,
# occupations, networks, registry). Each diag script reads its own part; the auto spec holds the auto pilot's
# code lists so its outputs are unchanged. NULL if the file does not exist.
cs_tech_spec <- function(cfg, tech, part) {
  f <- file.path(cfg$root, "config", "capability_space", "technologies", tech, paste0(part, ".yml"))
  if (file.exists(f)) yaml::read_yaml(f) else NULL
}

cs_vintage <- function() Sys.getenv("OPSI_CS_VINTAGE", format(Sys.Date(), "%Y-%m-%d"))

cs_log <- function(cfg, source_id, message) {
  dir.create(cs_path(cfg, "qa"), recursive = TRUE, showWarnings = FALSE)
  line <- sprintf("%s\t%s\t%s\n", format(Sys.time(), "%Y-%m-%dT%H:%M:%S"), source_id, cs_redact(message))
  cat(line, file = cs_path(cfg, "qa", "acquisition_log.tsv"), append = TRUE)
  message(source_id, ": ", message)
}

# --- keys ------------------------------------------------------------------------------------------
cs_read_renviron_value <- function(name) {
  # OPSI_RENVIRON names the file explicitly; otherwise R's own user-environ locations, then a Documents folder
  # under the user profile (including a synced one, e.g. "OneDrive*/Documents"). No organisation path is coded.
  up <- Sys.getenv("USERPROFILE")
  cands <- c(Sys.getenv("OPSI_RENVIRON"), Sys.getenv("R_ENVIRON_USER"), file.path(Sys.getenv("HOME"), ".Renviron"),
             file.path(up, "Documents", ".Renviron"),
             if (nzchar(up)) Sys.glob(file.path(up, "OneDrive*", "Documents", ".Renviron")) else character())
  for (f in cands[nzchar(cands) & file.exists(cands)]) {
    ln <- readLines(f, warn = FALSE)
    hit <- grep(paste0("^\\s*", name, "\\s*="), ln, value = TRUE)
    if (length(hit)) return(gsub("^['\"]|['\"]$", "", trimws(sub("^[^=]*=", "", hit[1]))))
  }
  ""
}

cs_key <- function(cfg, which, required = TRUE) {
  var <- cfg$api_keys[[which]]
  val <- Sys.getenv(var, "")
  if (!nzchar(val)) val <- cs_read_renviron_value(var)
  if (!nzchar(val) && required) stop("API key ", var, " is not set (see config/capability_space/module.yml).")
  if (nzchar(val)) assign(paste0(".cs_secret_", which), val, envir = .cs_secrets)
  val
}
.cs_secrets <- new.env(parent = emptyenv())
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

cs_redact <- function(x) {
  x <- gsub("((api_key|key|UserID|registrationkey|registrationKey|X-API-KEY)=)[^&\"' ]+", "\\1<redacted>", x, ignore.case = TRUE)
  for (nm in ls(.cs_secrets)) x <- gsub(get(nm, envir = .cs_secrets), "<redacted>", x, fixed = TRUE)
  x
}

# --- downloads ----------------------------------------------------------------------------------------
cs_raw_dir <- function(cfg, source_id, vintage = cs_vintage()) {
  d <- cs_path(cfg, "raw", source_id, vintage)
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  d
}

cs_manifest_append <- function(dir, file, url, status) {
  f <- file.path(dir, "MANIFEST.csv")
  row <- data.frame(file = basename(file), url = cs_redact(url),
                    sha256 = if (file.exists(file)) digest::digest(file = file, algo = "sha256") else NA_character_,
                    bytes = if (file.exists(file)) file.size(file) else NA_real_,
                    retrieved_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S"), status = status)
  readr::write_csv(row, f, append = file.exists(f))
}

# Download `url` to <raw>/<source_id>/<vintage>/<file>. Cached unless force. Returns the local path.
# `headers` is a named character vector. POST bodies via `body` (character JSON).
cs_download <- function(cfg, source_id, url, file, vintage = cs_vintage(), force = FALSE,
                        headers = NULL, body = NULL, quiet = TRUE, timeout = NULL, connecttimeout = 60) {
  dir <- cs_raw_dir(cfg, source_id, vintage)
  dest <- file.path(dir, file)
  if (file.exists(dest) && file.size(dest) > 0 && !force) return(dest)
  # `timeout` (seconds, whole transfer) defaults to module.yml http.timeout_seconds; raise it for bulk files.
  h <- curl::new_handle(useragent = cfg$http$user_agent, timeout = timeout %||% cfg$http$timeout_seconds,
                        connecttimeout = connecttimeout, followlocation = TRUE)
  if (!is.null(headers)) curl::handle_setheaders(h, .list = as.list(headers))
  if (!is.null(body)) curl::handle_setopt(h, postfields = body, post = TRUE)
  tries <- cfg$http$retries
  for (i in seq_len(tries)) {
    Sys.sleep(cfg$http$pause_seconds)
    tmp <- paste0(dest, ".part")
    res <- tryCatch(curl::curl_fetch_disk(url, tmp, handle = h), error = function(e) e)
    if (!inherits(res, "error") && res$status_code < 400) {
      file.rename(tmp, dest)
      cs_manifest_append(dir, dest, url, res$status_code)
      return(dest)
    }
    if (file.exists(tmp)) unlink(tmp)
    msg <- if (inherits(res, "error")) conditionMessage(res) else paste("HTTP", res$status_code)
    if (!inherits(res, "error") && res$status_code %in% c(400, 401, 403, 404)) break
    Sys.sleep(2^i)
  }
  cs_manifest_append(dir, dest, url, paste("failed:", cs_redact(msg)))
  cs_log(cfg, source_id, paste("download failed:", file, "-", msg))
  NA_character_
}

cs_read_json <- function(path) jsonlite::fromJSON(path, simplifyVector = TRUE)

# --- writes ---------------------------------------------------------------------------------------------
cs_write_observations <- function(cfg, obs, source_id) {
  d <- cs_path(cfg, "observations"); dir.create(d, recursive = TRUE, showWarnings = FALSE)
  f <- file.path(d, paste0(source_id, ".csv.gz"))
  readr::write_csv(obs, f, na = "")
  cs_log(cfg, source_id, sprintf("wrote %d observations to %s", nrow(obs), basename(f)))
  invisible(f)
}

cs_write_normalized <- function(cfg, df, source_id, name) {
  d <- cs_path(cfg, "normalized", source_id); dir.create(d, recursive = TRUE, showWarnings = FALSE)
  f <- file.path(d, paste0(name, ".csv.gz"))
  readr::write_csv(df, f, na = "")
  invisible(f)
}

cs_write_table <- function(cfg, df, key, name) {
  d <- cs_path(cfg, key); dir.create(d, recursive = TRUE, showWarnings = FALSE)
  f <- file.path(d, name)
  if (grepl("\\.csv(\\.gz)?$", name)) readr::write_csv(df, f, na = "") else stop("Unsupported table format: ", name)
  invisible(f)
}

cs_read_observations <- function(cfg, source_ids = NULL) {
  fs <- list.files(cs_path(cfg, "observations"), pattern = "\\.csv\\.gz$", full.names = TRUE)
  if (!is.null(source_ids)) fs <- fs[sub("\\.csv\\.gz$", "", basename(fs)) %in% source_ids]
  ct <- readr::cols(.default = readr::col_character(), value = readr::col_double(), uncertainty = readr::col_double())
  dplyr::bind_rows(lapply(fs, readr::read_csv, col_types = ct, progress = FALSE))
}

# Source/indicator registry fragments: config/capability_space/sources/<source_id>.yml, each with a
# `source:` map and an `indicators:` list (fields as in schema.yml tables sources / indicators).
cs_read_source_fragments <- function(cfg) {
  fs <- sort(list.files(cs_path(cfg, "sources"), pattern = "\\.ya?ml$", full.names = TRUE))
  lapply(stats::setNames(fs, basename(fs)), yaml::read_yaml)
}
