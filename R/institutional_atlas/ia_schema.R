# Institutional Atlas: schema constants (pure). See docs/institutional_atlas/DATA_DICTIONARY.md.

IA_SCHEMA_VERSION <- "0.1.0"

IA_PROV_COLS <- c("source_id", "source_location", "effective_date", "date_accessed", "geography",
                  "verification_status", "limitations")

IA_XW_COLS <- list(
  institution_authority = c("institution_id", "authority_id", "relation", "delegation_citation"),
  institution_program_role = c("actor_id", "actor_type", "program_id", "role", "role_detail"),
  program_authority = c("program_id", "authority_id", "relation"),
  program_instrument = c("program_id", "instrument_id", "primacy", "financial_form"),
  program_sector_node = c("program_id", "tech", "stage", "sector_id", "node_id", "coverage_type", "basis", "reach",
                          "conditions", "valid_from", "valid_to"),
  program_budget_account = c("program_id", "account_id", "map_id", "relation", "note"),
  authority_committee = c("authority_id", "committee_id", "congress", "jurisdiction_basis", "rule_citation"),
  committee_institution = c("committee_id", "congress", "institution_id", "relationship", "rule_citation"),
  legislation_committee = c("legislation_id", "committee_id", "activity", "activity_date"),
  provision_authority = c("provision_id", "authority_id", "effect"),
  program_appropriations = c("program_id", "account_id", "fiscal_year", "legislation_id", "fiscal_measure",
                             "amount", "funding_type", "house_subcommittee_id", "senate_subcommittee_id",
                             "availability", "note"),
  program_evidence = c("program_id", "evidence_ref_type", "evidence_ref", "evidence_class", "theme", "note"),
  institution_evidence = c("institution_id", "evidence_ref_type", "evidence_ref", "evidence_class", "theme", "note"),
  arrangement_institution = c("arrangement_id", "institution_id", "role"),
  ips_mapping_review = c("program_id", "ips_policy_id", "tech", "stage", "ips_reach", "verdict", "atlas_basis", "note")
)

# Crosswalks that only some countries have. They are compiled, validated and written only where the file exists.
# eu_program_link: a member state program and the EU Atlas program it implements, is approved under, or is paid from.
IA_XW_OPTIONAL <- list(
  eu_program_link = c("program_id", "eu_program_id", "relation", "note", "eu_program_name")
)
IA_EU_LINK_RELATIONS <- c("implements", "state_aid_approval", "co_financed_by_eu", "participates_in", "affected_by")

IA_REQUIRED <- list(
  institutions = c("institution_id", "name", "institution_type", "functional_group", "statutory_mandate",
                   "operational_status", "provenance"),
  authorities = c("authority_id", "title", "authority_type", "permitted_instruments", "legal_status", "provenance"),
  programs = c("program_id", "name", "program_origin", "jurisdiction_level", "financial_forms",
               "implementation_status", "provenance"),
  committees = c("committee_id", "congress", "chamber", "name", "committee_kind", "formal_jurisdiction",
                 "rule_citation", "provenance"),
  legislation = c("legislation_id", "congress", "title", "legislative_status", "provenance"),
  provisions = c("provision_id", "legislation_id", "section", "effect", "provenance"),
  accounts = c("account_id", "title", "provenance"),
  arrangements = c("arrangement_id", "name", "arrangement_type", "status", "provenance")
)

IA_ID_FIELD <- c(institutions = "institution_id", authorities = "authority_id", programs = "program_id",
                 committees = "committee_id", legislation = "legislation_id", provisions = "provision_id",
                 accounts = "account_id", arrangements = "arrangement_id")

# The ten benchmark records the brief asks to be manually checkable (section 16).
IA_BENCHMARKS <- data.frame(
  benchmark = c("Section 45X", "Section 48C", "DOE Title XVII financing", "DPA Title III", "Section 232",
                "Section 301", "CHIPS manufacturing incentives", "National Defense Stockpile", "EXIM financing",
                "DFC financing"),
  authority_id = c("irc_45x", "irc_48c", "epact05_t17_1706", "dpa_title_iii", "tea1962_232", "ta1974_301",
                   "chips_incentives_15usc4652", "stockpiling_act", "exim_act_1945", "build_act_2018"),
  program_id = c("US-IRC-45X", "US-48C-ALLOCATIONS", "US-DOE-LPO-1706", "US-DPA-T3-MATERIALS", "US-232-PROGRAM",
                 "US-301-CHINA-BATT", "US-CHIPS-MFG-INCENTIVES", "US-NDS-ACQUISITIONS", "US-EXIM-GENERAL",
                 "US-DFC-FINANCE"),
  stringsAsFactors = FALSE
)

# Fiscal measures that are exposure, not spending (never summed with spending).
IA_EXPOSURE_MEASURES <- c("loan_authority", "loan_principal", "guarantee_exposure", "equity_exposure")
IA_SPENDING_MEASURES <- c("appropriated", "obligated", "outlaid", "loan_subsidy_cost", "rescinded")
IA_TAX_MEASURES <- c("tax_expenditure_revenue_loss", "tax_expenditure_outlays")

IA_ENACTED_STATUSES <- c("enacted", "signed_awaiting_public_law", "budget_approved")  # budget_approved: a Diet-approved budget (Japan), in force without being an Act

# v0.2 coverage bases: only these count as Atlas sector coverage (IPS mappings are kept for comparison only).
IA_COVERAGE_BASES <- c("formal_eligibility", "explicit_targeting", "observed_use", "indirect_enabling", "potential_applicability")
IA_BASIS_GROUPS <- list(
  formal_targeting = c("formal_eligibility", "explicit_targeting"),
  observed = c("observed_use"),
  indirect_potential = c("indirect_enabling", "potential_applicability"))
IA_BASIS_GROUP_LABEL <- c(formal_targeting = "Formal eligibility and explicit targeting",
                          observed = "Observed program activity and investment",
                          indirect_potential = "Indirect enabling support and potential applicability")

# ---------------------------------------------------------------------------------------------
# Country layer (v0.3): one engine, one data folder per country. The US Atlas is the default; another country
# supplies config/institutional_atlas/<iso>/vocab.yml with a `country:` block (labels, currency, benchmarks, l10n).
# ---------------------------------------------------------------------------------------------
IA_COUNTRY_DEFAULTS <- list(
  iso3 = "USA", name = "United States", atlas_title = "US Industrial Policy Institutional Atlas",
  government_label = "federal", government_adjective = "Federal", geography_default = "United States (federal)",
  currency = "USD", currency_symbol = "$", legislature = "Congress", session_label = "Congress",
  ips_source_id = "neis_ips_us_pilot", fiscal_source_id = "neis_federal_spending_tracker",
  fiscal_label = "NEIS federal spending tracker", l10n = list())

ia_country <- function(vocab) {
  c <- vocab[["country"]] %||% list()
  out <- IA_COUNTRY_DEFAULTS
  for (k in names(c)) out[[k]] <- c[[k]]
  out
}

ia_ordinal <- function(n) {
  n <- as.integer(n); k <- n %% 100; s <- ifelse(k %in% 11:13, "th", c("th", "st", "nd", "rd", rep("th", 6))[n %% 10 + 1]); paste0(n, s)
}

ia_is_us <- function(vocab) identical(ia_country(vocab)$iso3, "USA")

# Benchmark records (brief section 16): the US ten, or the country's list in vocab country$benchmarks.
ia_benchmarks <- function(vocab = NULL) {
  b <- if (is.null(vocab)) NULL else vocab[["country"]][["benchmarks"]]
  if (is.null(b) || !length(b)) return(IA_BENCHMARKS)
  data.frame(benchmark = vapply(b, function(x) as.character(x$benchmark), ""),
             authority_id = vapply(b, function(x) as.character(x$authority_id), ""),
             program_id = vapply(b, function(x) as.character(x$program_id), ""), stringsAsFactors = FALSE)
}

# Record-level amount: amount, amount_usd or amount_aud (exact names; `$` would partially match).
ia_amt <- function(rec, default = NA_real_) {
  for (k in c("amount", "amount_aud", "amount_jpy", "amount_krw", "amount_eur", "amount_gbp", "amount_cad", "amount_usd")) {   # local currency first; US dollars only when nothing else is given
    v <- rec[[k]]
    if (!is.null(v) && length(v)) return(suppressWarnings(as.numeric(v[[1]])))
  }
  default
}

# Money label in the country's currency (scripts set options(ia.currency_symbol = ...)).
ia_fmt_money <- function(x, sym = getOption("ia.currency_symbol", "$")) {
  big <- sym %in% c("\u00a5", "\u20a9")   # yen and won amounts reach trillions
  ifelse(is.na(x), "", ifelse(big & abs(x) >= 1e12, sprintf("%s%.2ftn", sym, x / 1e12), ifelse(abs(x) >= 1e9, sprintf("%s%.2fbn", sym, x / 1e9),
         ifelse(abs(x) >= 1e6, sprintf("%s%.1fm", sym, x / 1e6), sprintf("%s%s", sym, format(round(x), big.mark = ",", trim = TRUE, scientific = FALSE))))))
}

# Financial-position amounts: staffing is a head count, and some sources state US dollars only.
ia_fmt_position <- function(fp) {
  out <- ia_fmt_money(fp$amount)
  if (!is.null(fp$unit)) {
    usd <- fp$unit %in% "USD"; ppl <- fp$unit %in% "staff"
    out[usd] <- ia_fmt_money(fp$amount[usd], sym = "US$")
    out[ppl] <- paste(format(round(fp$amount[ppl]), big.mark = ",", trim = TRUE, scientific = FALSE), "staff")
  }
  out
}

# Country wording for generated text (charts, profiles, Handbook): ordered literal replacements from
# vocab country$l10n (list of {from, to}). The US has none, so US output is unchanged.
ia_l10n <- function(text, vocab = NULL) {
  rep <- if (is.null(vocab)) getOption("ia.l10n", list()) else ia_country(vocab)$l10n
  if (is.null(text) || !length(rep)) return(text)
  # names of US bodies cited as sources keep their own name ("Congressional Research Service" is not a National Assembly body)
  keep <- c("Congressional Research Service", "Congressional Budget Office", "Congressional Record", "Library of Congress")
  mark <- sprintf("\u0001%d\u0001", seq_along(keep))
  for (i in seq_along(keep)) text <- gsub(keep[i], mark[i], text, fixed = TRUE)
  for (r in rep) text <- gsub(r$from, r$to, text, fixed = TRUE)
  for (i in seq_along(keep)) text <- gsub(mark[i], keep[i], text, fixed = TRUE)
  text
}
