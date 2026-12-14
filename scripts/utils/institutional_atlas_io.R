# US Industrial Policy Institutional Atlas: IO helpers (the R/institutional_atlas/ engine is pure).
# Used by scripts/70-74 and tests/testthat/test-institutional-atlas.R.
#
# Environment overrides:
#   OPSI_IA_DATA   alternative data/institutional_atlas directory (tests)
#   OPSI_IA_OUT    alternative outputs/institutional_atlas directory
#   OPSI_IA_CACHE  where raw downloads are cached (default data/institutional_atlas/sources/cache, git-ignored)

ia_find_root <- function(marker = file.path("config", "institutional_atlas")) {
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

ia_source_engine <- function(repo_root) {
  fs <- sort(list.files(file.path(repo_root, "R", "institutional_atlas"), pattern = "^ia_.*\\.R$", full.names = TRUE))
  for (f in fs) {
    if (basename(f) == "ia_congress_parse.R" && !requireNamespace("xml2", quietly = TRUE)) next
    source(f, local = FALSE)
  }
  if (file.exists(file.path(repo_root, "R", "utils", "supply_chain_stages.R")))
    source(file.path(repo_root, "R", "utils", "supply_chain_stages.R"), local = FALSE)
  invisible(TRUE)
}

ia_paths <- function(repo_root) {
  data <- Sys.getenv("OPSI_IA_DATA", file.path(repo_root, "data", "institutional_atlas"))
  list(
    root = repo_root,
    config = file.path(repo_root, "config", "institutional_atlas"),
    data = data,
    crosswalks = file.path(data, "crosswalks"),
    sources = file.path(data, "sources"),
    review = file.path(data, "review_queue"),
    cache = Sys.getenv("OPSI_IA_CACHE", file.path(data, "sources", "cache")),
    out = Sys.getenv("OPSI_IA_OUT", file.path(repo_root, "outputs", "institutional_atlas")),
    ips_config = file.path(repo_root, "config", "industrial_policy"),
    ips_us = file.path(repo_root, "data", "reference", "industrial_policy", "us_pilot"),
    fs_config = file.path(repo_root, "config", "federal_spending"),
    fs_out = Sys.getenv("OPSI_FS_OUT_DIR", file.path(repo_root, "outputs", "federal_spending")),
    eb_studies = file.path(repo_root, "data", "evidence_base", "studies"),
    eb_curated = file.path(repo_root, "data", "evidence_base", "curated"),
    eb_config = file.path(repo_root, "config", "evidence_base")
  )
}

ia_read_csv <- function(path) {
  if (!file.exists(path)) stop("Missing file: ", path, call. = FALSE)
  con <- if (grepl("\\.gz$", path)) gzfile(path, encoding = "UTF-8") else path
  utils::read.csv(con, stringsAsFactors = FALSE, na.strings = c("", "NA"), check.names = FALSE,
                  encoding = "UTF-8", colClasses = "character")
}

ia_write_csv <- function(df, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(df, path, row.names = FALSE, na = "", fileEncoding = "UTF-8")
  invisible(path)
}

# R yaml turns integers beyond 2^31 into NA (dollar amounts!): read every integer as double.
ia_yaml <- function(path) yaml::read_yaml(path, handlers = list(int = function(x) as.numeric(x)))

ia_read_yaml_list <- function(path, key) {
  if (!file.exists(path)) stop("Missing file: ", path, call. = FALSE)
  y <- tryCatch(ia_yaml(path), error = function(e)
    stop("YAML parse error in ", basename(path), ": ", conditionMessage(e), call. = FALSE))
  if (!is.null(key)) y <- y[[key]]
  if (is.null(y)) list() else y
}

# Everything the compiler needs, read from disk. The compiler (ia_compile) is pure.
ia_read_inputs <- function(repo_root) {
  p <- ia_paths(repo_root)
  cw <- function(n) ia_read_csv(file.path(p$crosswalks, paste0(n, ".csv")))
  opt <- function(path) if (file.exists(path)) ia_read_csv(path) else NULL
  ips_records <- yaml::read_yaml(file.path(p$ips_us, "records.yml"))
  if (!is.null(ips_records$records)) ips_records <- ips_records$records
  list(
    vocab = yaml::read_yaml(file.path(p$config, "vocab.yml")),
    sectors = ia_read_csv(file.path(p$config, "sectors.csv")),
    technologies = ia_read_csv(file.path(p$config, "technologies.csv")),
    instruments = ia_read_csv(file.path(p$ips_config, "instruments.csv")),
    ips_contexts = ia_read_csv(file.path(p$ips_us, "contexts.csv")),
    ips_records = ips_records,
    compacts = yaml::read_yaml(file.path(repo_root, "config", "aib_strategic_compacts.yml")),
    institutions = ia_read_yaml_list(file.path(p$data, "institutions.yml"), "institutions"),
    authorities = ia_read_yaml_list(file.path(p$data, "authorities.yml"), "authorities"),
    programs = ia_read_yaml_list(file.path(p$data, "programs.yml"), "programs"),
    committees = ia_read_yaml_list(file.path(p$data, "committees.yml"), "committees"),
    legislation = ia_read_yaml_list(file.path(p$data, "legislation.yml"), "legislation"),
    provisions = ia_read_yaml_list(file.path(p$data, "legislation.yml"), "provisions"),
    accounts = ia_read_yaml_list(file.path(p$data, "appropriations_accounts.yml"), "accounts"),
    arrangements = ia_read_yaml_list(file.path(p$data, "international_arrangements.yml"), "arrangements"),
    sources = ia_read_csv(file.path(p$sources, "sources.csv")),
    xw = list(
      institution_authority = cw("institution_authority"),
      institution_program_role = cw("institution_program_role"),
      program_authority = cw("program_authority"),
      program_instrument = cw("program_instrument"),
      program_sector_node = cw("program_sector_node"),
      program_budget_account = cw("program_budget_account"),
      authority_committee = cw("authority_committee"),
      committee_institution = cw("committee_institution"),
      legislation_committee = cw("legislation_committee"),
      provision_authority = cw("provision_authority"),
      program_appropriations = cw("program_appropriations"),
      program_evidence = cw("program_evidence"),
      institution_evidence = cw("institution_evidence"),
      arrangement_institution = cw("arrangement_institution"),
      ips_mapping_review = opt(file.path(p$crosswalks, "ips_mapping_review.csv"))
    ),
    baseline_v01 = opt(file.path(p$data, "baselines", "v0.1_program_sector_node_all.csv")),
    baseline_v01_programs = opt(file.path(p$data, "baselines", "v0.1_programs.csv")),
    congress = list(
      bills = opt(file.path(p$sources, "congress", "bill_status.csv")),
      bill_committees = opt(file.path(p$sources, "congress", "bill_committees.csv")),
      committees_api = opt(file.path(p$sources, "congress", "committees_api.csv"))
    ),
    fedspend = list(
      program_map = ia_read_csv(file.path(p$fs_config, "program_map.csv")),
      provisions = ia_read_csv(file.path(p$fs_config, "legislation_provisions.csv")),
      te_map = opt(file.path(repo_root, "data", "reference", "policy_register", "us_tax_expenditure_map.csv")),
      file_b = ia_read_file_b(file.path(p$fs_out, "file_b_lines.csv.gz")),
      awards = opt(file.path(p$fs_out, "awards_classified.csv.gz")),
      tax = opt(file.path(p$fs_out, "tax_expenditures.csv.gz")),
      budget_authority = opt(file.path(p$fs_out, "budget_authority.csv.gz")),
      ips_links = opt(file.path(p$fs_out, "ips_record_links.csv.gz"))
    )
  )
}

# Evidence Base: compact finding / study / case index (ids, principal result, design, verification).
ia_read_evidence_index <- function(repo_root) {
  p <- ia_paths(repo_root)
  files <- sort(list.files(p$eb_studies, pattern = "\\.ya?ml$", full.names = TRUE))
  g <- function(x) if (is.null(x) || !length(x)) NA_character_ else paste(as.character(unlist(x)), collapse = "; ")
  f_rows <- list(); s_rows <- list(); c_rows <- list()
  for (f in files) {
    y <- tryCatch(yaml::read_yaml(f), error = function(e) NULL)
    if (is.null(y) || is.null(y$study)) next
    s <- y$study
    lab <- sprintf("%s (%s)", g(s$journal_or_publisher %||% s$authors), g(s$year))
    s_rows[[length(s_rows) + 1]] <- data.frame(study_id = g(s$study_id), title = g(s$title), year = g(s$year),
      publisher = g(s$journal_or_publisher), primary_design = g(s$primary_design), countries = g(s$countries),
      url = g(s$url), file = basename(f), stringsAsFactors = FALSE)
    for (pc in y$policy_cases %||% list()) c_rows[[length(c_rows) + 1]] <- data.frame(
      policy_case_id = g(pc$policy_case_id), study_id = g(s$study_id), program = g(pc$program),
      legislation = g(pc$legislation), country = g(pc$country), institutional_arrangements = g(pc$institutional_arrangements),
      stringsAsFactors = FALSE)
    for (fd in y$findings %||% list()) f_rows[[length(f_rows) + 1]] <- data.frame(
      finding_id = g(fd$finding_id), study_id = g(s$study_id), policy_case_id = g(fd$policy_case_id),
      principal_result = g(fd$principal_result), assessment = g(fd$assessment), causal_designation = g(fd$causal_designation),
      primary_design = g(s$primary_design), verification_status = g(fd$verification_status),
      source_location = g(fd$source_location), study_label = paste0(g(s$study_id), ": ", lab), stringsAsFactors = FALSE)
  }
  cases <- yaml::read_yaml(file.path(p$eb_curated, "institutional_cases.yml"))$institutional_cases %||% list()
  inst_cases <- do.call(rbind, lapply(cases, function(x) data.frame(case_id = g(x$case_id), arrangement = g(x$arrangement),
    country = g(x$country), implementing_agencies = g(x$implementing_agencies), evidence_type = g(x$evidence_type),
    source_finding_ids = g(x$source_finding_ids), stringsAsFactors = FALSE)))
  list(findings = do.call(rbind, f_rows), studies = do.call(rbind, s_rows), cases = do.call(rbind, c_rows),
       institutional_cases = inst_cases)
}

# AIB chain node ids (config/aib_strategic_compacts.yml value_chain nodes + extended nodes).
ia_compact_node_ids <- function(compacts) {
  cs <- compacts$strategic_compacts %||% compacts$compacts %||% compacts
  ids <- character()
  for (c in cs) for (s in c$value_chain %||% list()) ids <- c(ids, unlist(s$nodes), unlist(s$extended_nodes))
  sort(unique(as.character(ids)))
}

# File B lines, restricted to rows the Atlas can attribute (in/adjacent scope or an IPS link); the full file is 367k rows.
ia_read_file_b <- function(path) {
  if (!file.exists(path)) return(NULL)
  d <- ia_read_csv(path)
  d[d$scope %in% c("in", "adjacent") | (!is.na(d$ips_records) & nzchar(d$ips_records)), ]
}
