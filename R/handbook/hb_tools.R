# Handbook research pack, producer "tools" (chapters 5, 7, 8): pure helpers (no IO).
# Used by scripts/76_handbook_tool_exhibits.R together with R/handbook/hb_style.R.

# Federal spending tracker ledgers (docs/federal-spending-tracker-methodology.md, section 2). Never added together.
HB_TOOLS_LEDGER_LABEL <- c(
  authorized = "Authorized / enacted amount in law (statute)",
  appropriated = "Budget authority, appropriated (USAspending File A)",
  obligated = "Obligations (USAspending File B)",
  outlaid = "Gross outlays (USAspending File B)",
  tax_expenditure_revenue_loss = "Tax expenditure, revenue loss (Treasury OTA Table 1)",
  tax_expenditure_outlays = "Tax expenditure, outlays (Treasury OTA Table 5)",
  loan_face_value = "Loan face value (credit volume; award data)",
  loan_subsidy_cost = "Loan subsidy cost (award data)")
HB_TOOLS_LEDGER_SHORT <- c(
  authorized = "Authorized (statute)", appropriated = "Budget authority (appropriated)", obligated = "Obligations",
  outlaid = "Gross outlays", tax_expenditure_revenue_loss = "Tax expenditure: revenue loss",
  tax_expenditure_outlays = "Tax expenditure: outlays", loan_face_value = "Loan face value",
  loan_subsidy_cost = "Loan subsidy cost")

# Stage groups for the manufacturing-versus-deployment view. "All" = the tracker could not assign a stage.
HB_TOOLS_STAGE_GROUP <- c(Extraction = "Upstream materials", Refining = "Upstream materials",
                          Components = "Manufacturing", Assembly = "Manufacturing", Deployment = "Deployment & use",
                          Recovery = "Recovery", All = "Not stage-specific")
HB_TOOLS_STAGE_GROUP_ORDER <- c("Upstream materials", "Manufacturing", "Deployment & use", "Recovery", "Not stage-specific")
HB_TOOLS_STAGE_GROUP_COL <- c(`Upstream materials` = "#016787", Manufacturing = "#1889b0", `Deployment & use` = "#f58229",
                              Recovery = "#7f9a1f", `Not stage-specific` = "#d1d5db")
hb_tools_stage_group <- function(stage) unname(ifelse(stage %in% names(HB_TOOLS_STAGE_GROUP), HB_TOOLS_STAGE_GROUP[stage], "Not stage-specific"))

# Atlas v0.2 coverage bases (kept separate everywhere).
HB_TOOLS_BASIS_ORDER <- c("formal_eligibility", "explicit_targeting", "observed_use", "indirect_enabling", "potential_applicability")
HB_TOOLS_BASIS_LABEL <- c(formal_eligibility = "Formal eligibility", explicit_targeting = "Explicit targeting",
                          observed_use = "Observed use", indirect_enabling = "Indirect enabling",
                          potential_applicability = "Potential applicability")
HB_TOOLS_BASIS_COL <- c(formal_eligibility = "#016787", explicit_targeting = "#1889b0", observed_use = "#f58229",
                        indirect_enabling = "#7cc0db", potential_applicability = "#9ca3af")

# Instrument families (Evidence Base config/evidence_base/instrument_families.csv). Fallbacks for the IPS archetypes the
# Evidence Base crosswalk does not map; these are producer assignments and are listed as such in the chapter brief.
HB_TOOLS_FAMILY_FALLBACK <- c(circularity_mandate = "demand_creation", interconnection_access_rules = "infrastructure_ecosystems",
                              public_data_information = "infrastructure_ecosystems", strategy_or_announcement = "cross_cutting",
                              program_administration = "other", out_of_scope = "other", unclassified = "other")
HB_TOOLS_FAMILY_COL <- c(innovation = "#7b5aa6", capital_finance = "#016787", production_support = "#1889b0",
                         demand_creation = "#f58229", trade_security = "#b8505e", infrastructure_ecosystems = "#7f9a1f",
                         international_coordination = "#2a9d9e", cross_cutting = "#c08a00", other = "#9ca3af")

# One family per IPS instrument: the family of an exact Evidence Base mapping, else the most frequent mapped family,
# else the fallback above.
hb_tools_family_map <- function(xw, ids) {
  xw <- xw[nzchar(xw$ips_instrument_id) & !is.na(xw$ips_instrument_id), , drop = FALSE]
  out <- vapply(ids, function(i) {
    r <- xw[xw$ips_instrument_id == i, , drop = FALSE]
    if (any(r$mapping_quality == "exact")) return(r$family_id[r$mapping_quality == "exact"][1])
    if (nrow(r)) return(names(sort(table(r$family_id), decreasing = TRUE))[1])
    if (i %in% names(HB_TOOLS_FAMILY_FALLBACK)) return(HB_TOOLS_FAMILY_FALLBACK[[i]])
    "other"
  }, "")
  stats::setNames(out, ids)
}
hb_tools_family_source <- function(xw, ids) stats::setNames(ifelse(ids %in% xw$ips_instrument_id, "evidence_base_crosswalk", "producer_fallback"), ids)

# Evidence Base designation -> handbook evidence type; Evidence Base verification -> handbook verification vocabulary.
hb_tools_eb_type <- function(d) unname(c(causal_experimental = "causal", causal_quasi_experimental = "causal",
                                         causal_structural = "structural_model", modelled = "structural_model",
                                         descriptive = "descriptive", associational = "descriptive",
                                         qualitative_mechanism = "historical_case", synthesis = "review",
                                         theoretical_mechanism = "other")[d])
hb_tools_eb_status <- function(v) ifelse(v %in% "source_checked", "ai_source_checked", "ai_extracted")

# Atlas record verification -> handbook vocabulary (Atlas source checks were AI passes unless a researcher is named).
hb_tools_atlas_status <- function(v, verified_by = "") ifelse(nzchar(verified_by) & !is.na(verified_by) & !grepl("ai|agent|claude", verified_by, ignore.case = TRUE) & v %in% "source_checked",
                                                              "researcher_verified", ifelse(v %in% "source_checked", "ai_source_checked", "ai_extracted"))

hb_tools_bn <- function(x, digits = 3) ifelse(is.na(x), HB_MISSING_LABEL, paste0("USD ", hb_fmt(x, digits)))

# Flatten one Evidence Base study (yaml list) to one row per finding, with the policy case's instruments and the
# finding's first estimate. Pure: takes the parsed list.
hb_tools_flatten_study <- function(s) {
  st <- s[["study"]]; if (is.null(st)) return(NULL)
  pcs <- s[["policy_cases"]]; fs <- s[["findings"]]; es <- s[["effect_estimates"]]
  if (!length(fs)) return(NULL)
  g <- function(x, k) { v <- x[[k]]; if (is.null(v) || !length(v)) "" else paste(unlist(v), collapse = ";") }
  pc_id <- vapply(pcs, g, "", k = "policy_case_id")
  est_id <- vapply(es, g, "", k = "finding_id")
  rows <- lapply(fs, function(f) {
    pc <- if (length(pcs)) pcs[[match(g(f, "policy_case_id"), pc_id)]] else NULL
    if (is.null(pc)) pc <- list()
    e <- if (length(es)) es[which(est_id == g(f, "finding_id"))] else list()
    est <- if (length(e)) {
      e1 <- e[[1]]
      trimws(paste0(g(e1, "estimate"), " ", g(e1, "unit"), if (nzchar(g(e1, "estimate_type"))) paste0(" (", g(e1, "estimate_type"), ")") else ""))
    } else ""
    data.frame(study_id = g(st, "study_id"), title = g(st, "title"), authors = g(st, "authors"), year = g(st, "year"),
               journal = g(st, "journal_or_publisher"), doi = g(st, "doi"), url = g(st, "url"),
               study_period = g(st, "study_period"), primary_design = g(st, "primary_design"),
               finding_id = g(f, "finding_id"), policy_case_id = g(f, "policy_case_id"),
               program = g(pc, "program"), instrument_ids = g(pc, "instrument_ids"), primary_instrument = g(pc, "primary_instrument"),
               country = g(pc, "country"), technologies = g(pc, "technologies"), nodes = g(pc, "supply_chain_nodes"),
               research_question = g(f, "research_question"), outcome_id = g(f, "outcome_id"),
               causal_designation = g(f, "causal_designation"), principal_result = g(f, "principal_result"),
               limitations = g(f, "limitations"), source_location = g(f, "source_location"),
               relevance = g(f, "relevance"), verification_status = g(f, "verification_status"),
               instrument_attribution = g(f, "instrument_attribution"), estimate = est, stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

# Short author-year citation from the Evidence Base author vector string ("A, B.;C, D.").
hb_tools_cite <- function(authors, year, title, journal, doi) {
  a <- strsplit(authors, ";", fixed = TRUE)
  lead <- vapply(a, function(x) if (!length(x)) "" else sub(",.*$", "", trimws(x[1])), "")
  n <- lengths(a)
  au <- ifelse(n > 2, paste0(lead, " et al."), ifelse(n == 2, paste0(lead, " and ", vapply(a, function(x) if (length(x) > 1) sub(",.*$", "", trimws(x[2])) else "", "")), lead))
  paste0(au, " (", year, "). ", title, ". ", journal, ifelse(nzchar(doi), paste0(". doi:", doi), ""), ".")
}

# Markdown table (pipes escaped, newlines flattened).
hb_tools_md_table <- function(df, cols = names(df), header = cols) {
  if (!nrow(df)) return("_(none)_")
  esc <- function(x) { x <- as.character(x); x[is.na(x)] <- ""; gsub("\\|", "/", gsub("[\r\n]+", " ", x)) }
  c(paste0("| ", paste(header, collapse = " | "), " |"), paste0("|", paste(rep("---", length(cols)), collapse = "|"), "|"),
    apply(as.data.frame(lapply(df[, cols, drop = FALSE], esc), stringsAsFactors = FALSE), 1, function(r) paste0("| ", paste(r, collapse = " | "), " |")))
}

# Key-facts table block for a chapter brief (template columns of brief section 5).
hb_tools_fact_block <- function(facts) {
  f <- facts
  f$src <- f$primary_source_id
  hb_tools_md_table(f, c("fact_id", "statement", "value", "unit", "geography", "period", "src", "source_location", "dataset",
                         "verification_status", "caveats"),
                    c("Fact ID", "Statement", "Value", "Unit", "Geography", "Period", "Source (SRC id)", "Location",
                      "Dataset / record", "Status", "Caveats"))
}

# Truncate long text for tables.
hb_tools_trunc <- function(x, n = 220) ifelse(nchar(x) > n, paste0(substr(x, 1, n - 3), "..."), x)
