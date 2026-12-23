# Industrial Policy Strength: IO helpers (the R/industrial_policy/ engine is pure). Used by
# scripts/44_build_industrial_policy_strength.R and tests/testthat/test-industrial-policy-strength.R.

ips_source_engine <- function(repo_root) {
  for (f in c("R/utils/supply_chain_stages.R", "R/industrial_policy/ips_ontology.R", "R/industrial_policy/ips_position.R", "R/industrial_policy/ips_records.R",
              "R/industrial_policy/ips_score.R", "R/industrial_policy/ips_aggregate.R", "R/industrial_policy/ips_intensity.R",
              "R/industrial_policy/ips_revision.R", "R/industrial_policy/ips_evidence.R",
              "R/industrial_policy/ips_pilot.R",
              "R/industrial_policy/ips_export.R")) {
    source(file.path(repo_root, f), local = FALSE)
  }
  invisible(TRUE)
}

ips_config_dir <- function(repo_root) file.path(repo_root, "config", "industrial_policy")

ips_read_csv <- function(path) {
  utils::read.csv(path, stringsAsFactors = FALSE, na.strings = c("", "NA"), check.names = FALSE, encoding = "UTF-8")
}

# The ontology as one list. Matrix fit columns are numeric with NA for open judgements.
ips_read_config <- function(repo_root) {
  d <- ips_config_dir(repo_root)
  onto <- list(
    methodology = yaml::read_yaml(file.path(d, "methodology.yml")),
    families = ips_read_csv(file.path(d, "constraint_families.csv")),
    constraints = ips_read_csv(file.path(d, "constraints.csv")),
    subconstraints = ips_read_csv(file.path(d, "subconstraints.csv")),
    instruments = ips_read_csv(file.path(d, "instruments.csv")),
    maturity = ips_read_csv(file.path(d, "maturity_stages.csv")),
    fit_constraint = ips_read_csv(file.path(d, "fit_instrument_constraint.csv")),
    fit_maturity = ips_read_csv(file.path(d, "fit_instrument_maturity.csv")),
    fit_stage = ips_read_csv(file.path(d, "fit_instrument_stage.csv")),
    positions = ips_read_csv(file.path(d, "competitive_positions.csv")),
    fit_position = ips_read_csv(file.path(d, "fit_instrument_position.csv")),
    need_profiles = ips_read_csv(file.path(d, "need_profiles.csv")),
    sequencing = ips_read_csv(file.path(d, "sequencing_rules.csv")),
    # since 0.10.0 (absent in earlier versions' configs)
    diagnostic = if (file.exists(file.path(d, "diagnostic_conditions.csv"))) ips_read_csv(file.path(d, "diagnostic_conditions.csv")) else NULL,
    gateways = if (file.exists(file.path(d, "gateway_requirements.csv"))) ips_read_csv(file.path(d, "gateway_requirements.csv")) else NULL,
    interactions = if (file.exists(file.path(d, "interaction_rules.csv"))) ips_read_csv(file.path(d, "interaction_rules.csv")) else NULL,
    interop = if (file.exists(file.path(d, "interop_rules.csv"))) ips_read_csv(file.path(d, "interop_rules.csv")) else NULL,
    nipo_map = ips_read_csv(file.path(d, "nipo_instrument_map.csv")),
    effectiveness = ips_read_csv(file.path(d, "effectiveness_metrics.csv")),
    # as text: an MD5 such as "1234e5..." would otherwise be read as a number
    versions = utils::read.csv(file.path(d, "versions.csv"), colClasses = "character", check.names = FALSE)
  )
  onto$fit_constraint$fit <- suppressWarnings(as.numeric(onto$fit_constraint$fit))
  for (cl in IPS_MATURITY_IDS) onto$fit_maturity[[cl]] <- suppressWarnings(as.numeric(onto$fit_maturity[[cl]]))
  for (cl in SUPPLY_CHAIN_STAGES) onto$fit_stage[[cl]] <- suppressWarnings(as.numeric(onto$fit_stage[[cl]]))
  for (cl in IPS_POSITION_IDS) onto$fit_position[[cl]] <- suppressWarnings(as.numeric(onto$fit_position[[cl]]))
  if (is.null(onto$constraints$coverage_mode)) onto$constraints$coverage_mode <- "instrument"
  onto$constraints$coverage_mode[is.na(onto$constraints$coverage_mode)] <- "instrument"
  onto$need_profiles$country <- as.character(onto$need_profiles$country)
  onto$need_profiles$weight <- as.numeric(onto$need_profiles$weight)
  onto$need_profiles$gateway <- as.logical(onto$need_profiles$gateway)
  for (cl in c("primary_constraints", "secondary_constraints", "typical_maturity_fit", "typical_supply_chain_fit")) {
    onto$instruments[[cl]] <- ifelse(is.na(onto$instruments[[cl]]), "", onto$instruments[[cl]])
  }
  onto$instruments$conditionality_relevant <- as.logical(onto$instruments$conditionality_relevant)
  onto$instruments$operational <- as.logical(onto$instruments$operational)
  onto$nipo_map$instrument_id <- as.character(onto$nipo_map$instrument_id)
  # Evidence layer snapshot (0.10.0): data, not methodology, so outside the version lock; reported, never scored.
  snap <- onto$methodology$evidence_layer$snapshot
  onto$evidence <- if (!is.null(snap) && file.exists(file.path(repo_root, snap))) ips_read_csv(file.path(repo_root, snap)) else NULL
  if (!is.null(onto$evidence)) onto$evidence$ips_constraint_id[is.na(onto$evidence$ips_constraint_id)] <- "_any"
  onto
}

# Cross-set context for 0.10.0, read from every set's contexts.csv under `ref_dir`: for each context, (a) the competitive
# positions of the other assessed economies in the trusted network (methodology interoperability$partner_set) for the
# same technology, for the interoperability assessment, and (b) the technology's frontier maturity for the cell (the most
# advanced maturity among all assessed economies), for the diagnosis.
ips_attach_partners <- function(contexts, ref_dir, onto) {
  ps <- unlist(onto$methodology$interoperability$partner_set)
  files <- list.files(ref_dir, pattern = "^contexts\\.csv$", recursive = TRUE, full.names = TRUE)
  files <- files[!grepl("illustrative|/pilot/", files)]
  all_cx <- do.call(rbind, lapply(files, function(f) {
    x <- ips_read_csv(f)
    if (is.null(x$competitive_position)) x$competitive_position <- NA_character_
    x[, c("country", "tech", "stage", "maturity", "competitive_position")]
  }))
  pos <- unique(all_cx[all_cx$country %in% ps & !is.na(all_cx$competitive_position), c("country", "tech", "stage", "competitive_position")])
  fr <- tapply(all_cx$maturity, paste(all_cx$tech, all_cx$stage, sep = "|"), ips_frontier_maturity)
  lapply(contexts, function(cx) {
    cx$partners <- pos[pos$tech == cx$tech & pos$country != cx$country, , drop = FALSE]
    k <- paste(cx$tech, cx$stage, sep = "|")
    cx$frontier_maturity <- if (k %in% names(fr)) unname(fr[[k]]) else cx$maturity
    cx
  })
}

# MD5 of every methodology file (not versions.csv), line endings normalised, file names included.
ips_config_fingerprint <- function(repo_root) {
  d <- ips_config_dir(repo_root)
  files <- sort(setdiff(list.files(d), "versions.csv"))
  txt <- unlist(lapply(files, function(f) {
    l <- readLines(file.path(d, f), warn = FALSE, encoding = "UTF-8")
    c(paste0("== ", f), sub("\r$", "", l))
  }))
  tmp <- tempfile(fileext = ".txt")
  on.exit(unlink(tmp))
  con <- file(tmp, open = "wb"); writeBin(charToRaw(enc2utf8(paste(txt, collapse = "\n"))), con); close(con)
  unname(tools::md5sum(tmp))
}

# Stops unless versions.csv records the current fingerprint under the current methodology_version.
ips_check_version <- function(onto, fingerprint) {
  v <- onto$methodology$methodology_version
  ok <- any(onto$versions$methodology_version == v & onto$versions$config_fingerprint == fingerprint)
  if (!ok) {
    stop(sprintf(paste0(
      "config/industrial_policy/ changed without a version record (methodology_version %s, fingerprint %s).\n",
      "If the change alters scores, bump methodology_version in methodology.yml; then add a row to versions.csv:\n",
      "  %s,%s,<date>,<what changed>"), v, fingerprint, v, fingerprint), call. = FALSE)
  }
  invisible(TRUE)
}

ips_read_records <- function(path, onto) {
  y <- yaml::read_yaml(path)
  ips_normalize_records(y$records, onto)
}

# Cell contexts from a CSV (country, tech, stage, maturity, maturity_confidence, objectives, ...), each with
# its need vector. `need_table` (optional): country, tech, stage, strategic_need (the AIB need, 0-1).
ips_read_contexts <- function(path, onto, need_table = NULL) {
  cx <- ips_read_csv(path)
  bad <- setdiff(cx$stage, SUPPLY_CHAIN_STAGES)
  if (length(bad)) stop("contexts use non-canonical stages: ", paste(bad, collapse = ", "), call. = FALSE)
  bad <- setdiff(cx$maturity[!is.na(cx$maturity)], IPS_MATURITY_IDS)
  if (length(bad)) stop("contexts use unknown maturity ids: ", paste(bad, collapse = ", "), call. = FALSE)
  if (is.null(cx$competitive_position)) cx$competitive_position <- NA_character_
  bad <- setdiff(cx$competitive_position[!is.na(cx$competitive_position)], IPS_POSITION_IDS)
  if (length(bad)) stop("contexts use unknown competitive positions: ", paste(bad, collapse = ", "), call. = FALSE)
  for (cl in c("position_source", "position_ratio", "position_momentum", "demand_base")) if (is.null(cx[[cl]])) cx[[cl]] <- NA
  bad <- setdiff(cx$demand_base[!is.na(cx$demand_base)], c("established", "partial", "none"))
  if (length(bad)) stop("contexts use unknown demand_base values: ", paste(bad, collapse = ", "), call. = FALSE)
  lapply(seq_len(nrow(cx)), function(i) {
    r <- cx[i, ]
    sn <- NA_real_; sn_src <- NA_character_
    if (!is.null(need_table)) {
      h <- need_table[need_table$country == r$country & need_table$tech == r$tech & need_table$stage == r$stage, , drop = FALSE]
      if (nrow(h)) { sn <- as.numeric(h$strategic_need[1]); sn_src <- as.character(h$need_source[1]) }
    }
    list(country = r$country, tech = r$tech, stage = r$stage, maturity = r$maturity,
         maturity_confidence = r$maturity_confidence, maturity_rationale = r$maturity_rationale,
         competitive_position = as.character(r$competitive_position), position_source = as.character(r$position_source),
         position_ratio = suppressWarnings(as.numeric(r$position_ratio)),
         demand_base = as.character(r$demand_base), aib_choice = if (is.null(r$aib_choice)) NA_character_ else as.character(r$aib_choice),
         objectives = ips_split(r$objectives),
         need = ips_adjust_need_for_demand(ips_need_vector(onto, r$tech, r$stage, r$country), as.character(r$demand_base), r$stage,
                                           onto$methodology$demand_base,
                                           position = as.character(r$competitive_position)),
         strategic_need = sn, strategic_need_source = sn_src,
         geography = if (is.null(r$geography)) NA_character_ else as.character(r$geography))
  })
}

# AIB strategic need per cell from the strategic position table (scripts/26 output): supply_chain_need for
# producing stages, deployment_need for Deployment & Use. Returns NULL when the file is absent.
ips_read_aib_need <- function(path) {
  if (is.null(path) || !nzchar(path) || !file.exists(path)) return(NULL)
  sp <- utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
  iso <- intersect(c("iso3", "iso3c", "country_iso3"), names(sp))[1]
  st <- intersect(c("supply_chain", "stage"), names(sp))[1]
  if (is.na(iso) || is.na(st) || !"tech" %in% names(sp)) return(NULL)
  pick <- function(col) if (col %in% names(sp)) suppressWarnings(as.numeric(sp[[col]])) else rep(NA_real_, nrow(sp))
  scn <- pick("supply_chain_need"); dn <- pick("deployment_need")
  data.frame(country = sp[[iso]], tech = sp$tech, stage = sp[[st]],
             strategic_need = ifelse(sp[[st]] == "Deployment", dn, scn),
             need_source = ifelse(sp[[st]] == "Deployment", "deployment_need", "supply_chain_need"), stringsAsFactors = FALSE)
}
