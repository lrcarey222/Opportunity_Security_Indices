# Industrial Policy Institutional Atlas: IO helpers (the R/institutional_atlas/ engine is pure).
# Used by scripts/70-74 and tests/testthat/test-institutional-atlas.R.
#
# Country (v0.3): the US Atlas is the default. `--country aus` on scripts 71-74 (or OPSI_IA_COUNTRY=aus) reads
# config/institutional_atlas/aus, data/institutional_atlas/aus and the IPS set data/reference/industrial_policy/aus,
# writes outputs/institutional_atlas/aus, and takes fiscal data from the country's NEIS subsidy-value ledger
# (OPSI_IA_LEDGER, default data/processed/<iso>_subsidies/<iso>_subsidy_records.csv; OPSI_AUS_OUT_DIR also honoured).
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

ia_country_code <- function() tolower(Sys.getenv("OPSI_IA_COUNTRY", "usa"))

# Scripts call this with commandArgs(trailingOnly = TRUE) before ia_paths(): `--country aus` sets OPSI_IA_COUNTRY.
ia_apply_country_arg <- function(args) {
  i <- match("--country", args)
  if (!is.na(i) && length(args) > i) Sys.setenv(OPSI_IA_COUNTRY = tolower(args[i + 1]))
  invisible(ia_country_code())
}

# Global display options for the engine's text helpers (currency symbol, country wording).
ia_set_country_options <- function(vocab) {
  cty <- ia_country(vocab)
  options(ia.currency_symbol = cty$currency_symbol, ia.l10n = cty$l10n, ia.atlas_title = cty$atlas_title, ia.evidence_notes = cty$evidence_note_pattern)
  invisible(cty)
}

ia_paths <- function(repo_root, country = ia_country_code()) {
  us <- country %in% c("usa", "us", "")
  sub <- function(...) if (us) file.path(...) else file.path(..., country)
  data <- Sys.getenv("OPSI_IA_DATA", sub(repo_root, "data", "institutional_atlas"))
  ledger_dir <- Sys.getenv("OPSI_AUS_OUT_DIR", file.path(repo_root, "data", "processed", "aus_subsidies"))
  if (!identical(country, "aus")) ledger_dir <- file.path(repo_root, "data", "processed", paste0(country, "_subsidies"))
  list(
    root = repo_root, country = if (us) "usa" else country, is_us = us,
    config = sub(repo_root, "config", "institutional_atlas"),
    data = data,
    crosswalks = file.path(data, "crosswalks"),
    sources = file.path(data, "sources"),
    review = file.path(data, "review_queue"),
    cache = Sys.getenv("OPSI_IA_CACHE", file.path(data, "sources", "cache")),
    out = Sys.getenv("OPSI_IA_OUT", sub(repo_root, "outputs", "institutional_atlas")),
    ips_config = file.path(repo_root, "config", "industrial_policy"),
    ips_us = file.path(repo_root, "data", "reference", "industrial_policy", if (us) "us_pilot" else country),
    ledger = Sys.getenv("OPSI_IA_LEDGER", file.path(ledger_dir, paste0(country, "_subsidy_records.csv"))),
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

# IPS records and contexts. A country normally has its own IPS set. The EU has none: EU-level records sit inside the member
# state sets, so vocab country$ips_member_sets lists those sets and country$ips_id_prefix keeps the EU-level records, merged
# by policy_id with the union of their technology x stage mappings. A member state Atlas (deu, fra) uses the same two settings to
# read its own set without the EU-level records, which belong to the EU Atlas.
ia_read_ips <- function(repo_root, p, vocab) {
  rd <- function(dir) { y <- yaml::read_yaml(file.path(dir, "records.yml")); if (!is.null(y$records)) y$records else y }
  sets <- unlist(vocab$country$ips_member_sets)
  if (is.null(sets)) return(list(records = rd(p$ips_us), contexts = ia_read_csv(file.path(p$ips_us, "contexts.csv"))))
  dirs <- file.path(repo_root, "data", "reference", "industrial_policy", sets)
  ctx <- do.call(rbind, lapply(dirs, function(d) ia_read_csv(file.path(d, "contexts.csv"))))
  list(records = ia_merge_member_ips(lapply(dirs, rd), vocab$country$ips_id_prefix, vocab$country$iso3), contexts = ctx)
}

# Links from member state programs to programs of the EU Atlas, with the EU program name read from the EU registry.
ia_read_eu_links <- function(repo_root, path) {
  if (!file.exists(path)) return(NULL)
  d <- ia_read_csv(path)
  eu <- ia_read_yaml_list(file.path(repo_root, "data", "institutional_atlas", "eu", "programs.yml"), "programs")
  nm <- stats::setNames(vapply(eu, function(r) as.character(r$name), ""), vapply(eu, function(r) as.character(r$program_id), ""))
  d$eu_program_name <- unname(nm[d$eu_program_id])
  d
}

# Everything the compiler needs, read from disk. The compiler (ia_compile) is pure.
ia_read_inputs <- function(repo_root) {
  p <- ia_paths(repo_root)
  cw <- function(n) ia_read_csv(file.path(p$crosswalks, paste0(n, ".csv")))
  opt <- function(path) if (file.exists(path)) ia_read_csv(path) else NULL
  vocab <- yaml::read_yaml(file.path(p$config, "vocab.yml"))
  ips_in <- ia_read_ips(repo_root, p, vocab)
  ips_records <- ips_in$records
  list(
    vocab = vocab,
    sectors = ia_read_csv(file.path(p$config, "sectors.csv")),
    technologies = ia_read_csv(file.path(p$config, "technologies.csv")),
    instruments = ia_read_csv(file.path(p$ips_config, "instruments.csv")),
    ips_contexts = ips_in$contexts,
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
      ips_mapping_review = opt(file.path(p$crosswalks, "ips_mapping_review.csv")),
      eu_program_link = ia_read_eu_links(repo_root, file.path(p$crosswalks, "eu_program_link.csv"))
    ),
    baseline_v01 = opt(file.path(p$data, "baselines", "v0.1_program_sector_node_all.csv")),
    baseline_v01_programs = opt(file.path(p$data, "baselines", "v0.1_programs.csv")),
    congress = list(
      bills = opt(file.path(p$sources, "congress", "bill_status.csv")),
      bill_committees = opt(file.path(p$sources, "congress", "bill_committees.csv")),
      committees_api = opt(file.path(p$sources, "congress", "committees_api.csv"))
    ),
    ledger = if (!p$is_us && file.exists(p$ledger)) {
      lg <- ia_read_csv(p$ledger)
      attr(lg, "overrides") <- opt(file.path(p$data, "ledger_overrides.csv"))
      lg
    } else NULL,
    fedspend = if (!p$is_us) list() else list(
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
