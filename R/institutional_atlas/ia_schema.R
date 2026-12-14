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
                             "amount_usd", "funding_type", "house_subcommittee_id", "senate_subcommittee_id",
                             "availability", "note"),
  program_evidence = c("program_id", "evidence_ref_type", "evidence_ref", "evidence_class", "theme", "note"),
  institution_evidence = c("institution_id", "evidence_ref_type", "evidence_ref", "evidence_class", "theme", "note"),
  arrangement_institution = c("arrangement_id", "institution_id", "role"),
  ips_mapping_review = c("program_id", "ips_policy_id", "tech", "stage", "ips_reach", "verdict", "atlas_basis", "note")
)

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

IA_ENACTED_STATUSES <- c("enacted", "signed_awaiting_public_law")

# v0.2 coverage bases: only these count as Atlas sector coverage (IPS mappings are kept for comparison only).
IA_COVERAGE_BASES <- c("formal_eligibility", "explicit_targeting", "observed_use", "indirect_enabling", "potential_applicability")
IA_BASIS_GROUPS <- list(
  formal_targeting = c("formal_eligibility", "explicit_targeting"),
  observed = c("observed_use"),
  indirect_potential = c("indirect_enabling", "potential_applicability"))
IA_BASIS_GROUP_LABEL <- c(formal_targeting = "Formal eligibility and explicit targeting",
                          observed = "Observed program activity and investment",
                          indirect_potential = "Indirect enabling support and potential applicability")
