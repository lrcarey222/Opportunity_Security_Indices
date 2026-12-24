# Handbook research pack, producer "evidence" (chapters 2, 6, 9; exhibits T09-T12, T14). Pure helpers, no IO.
# scripts/78_handbook_evidence_exhibits.R reads the Industrial Policy Evidence Base and calls these.
#
# Rules carried over from the brief: no pooled effects, no counts of favourable versus adverse findings, evidence
# types kept apart, Evidence Base verification status kept per finding (AI source-checked at best), package findings
# never credited to a single instrument.

# ---- theme vocabularies (labels are the brief's wording) -----------------------------------------------------------
HB_EV_CH2_THEMES <- c(
  learning = "Industrial learning and knowledge spillovers",
  dca = "Dynamic comparative advantage",
  mfg_innovation = "Manufacturing and innovation linkages",
  scale = "Economies of scale and scope",
  resilience = "Supply chain resilience and disruption propagation",
  security = "Economic security and the costs of self-sufficiency",
  specialization = "International specialization and productive redundancy",
  environment = "Environmental externalities and technology deployment")
HB_EV_CH6_THEMES <- c(
  additionality = "Investment additionality",
  productivity = "Productivity and long-run competitiveness",
  innovation = "Innovation and commercialization",
  demand_scale = "Demand creation and economies of scale",
  public_finance = "Public finance and risk allocation",
  trade = "Trade protection and downstream costs",
  maturity = "Technology maturity and policy effectiveness",
  complementarity = "Policy complementarities, substitutions and conflicts",
  sequencing = "Sequencing and necessary preconditions",
  conditionality = "Conditionality and performance requirements",
  place_based = "Place-based industrial policy",
  durability = "Political durability and policy reversals",
  international = "International policy spillovers and coordination")
HB_EV_CH9_THEMES <- c(
  state_capacity = "State capacity and administrative expertise",
  centralization = "Centralized versus decentralized governance",
  public_private = "Public-private coordination and information exchange",
  public_finance_inst = "Public finance institutions",
  interagency = "Interagency coordination",
  implementation = "Program implementation and delivery",
  conditionality = "Performance conditionality and enforcement",
  monitoring = "Monitoring, evaluation and adaptation",
  capture = "Institutional capture",
  durability = "Political durability",
  international = "International institutional cooperation")

HB_EV_PUBFIN_INSTR <- c("loan_guarantee", "concessional_loan", "public_equity", "public_venture_capital",
                        "first_loss_capital", "blended_finance", "export_credit", "development_finance",
                        "political_risk_insurance")
HB_EV_PLACE_INSTR <- c("place_based_incentive", "regional_development_program", "industrial_park_sez",
                       "firm_specific_incentive_deal")
HB_EV_TRADE_INSTR <- c("tariff", "tariff_rate_quota", "import_quota", "safeguard", "antidumping_cvd",
                       "trade_liberalization", "rules_of_origin")
HB_EV_COND_INSTR <- c("local_content_requirement", "conditional_operating_support", "trusted_supplier_requirement")

HB_EV_OUTCOME_CAT_LABEL <- c(investment = "Investment", industrial = "Industrial", security = "Security",
                             energy_environment = "Energy & environment", fiscal = "Fiscal",
                             distributional = "Distributional", international = "International",
                             institutional = "Institutional")

# ---- small utilities -----------------------------------------------------------------------------------------------
hb_ev_has <- function(pipe, set) vapply(strsplit(ifelse(is.na(pipe), "", pipe), "|", fixed = TRUE),
                                        function(x) any(x %in% set), logical(1))
hb_ev_rx <- function(text, rx) grepl(rx, ifelse(is.na(text), "", tolower(text)), perl = TRUE)
hb_ev_clean <- function(x) { x <- gsub("[\r\n\t]+", " ", ifelse(is.na(x), "", as.character(x))); trimws(gsub(" {2,}", " ", x)) }
hb_ev_trunc <- function(x, n = 260) { x <- hb_ev_clean(x); ifelse(nchar(x) > n, paste0(substr(x, 1, n - 1), "…"), x) }
hb_ev_label_ids <- function(pipe, lookup) {
  vapply(strsplit(ifelse(is.na(pipe), "", pipe), "|", fixed = TRUE), function(x) {
    x <- x[nzchar(x)]; if (!length(x)) return("")
    l <- unname(lookup[x]); l[is.na(l)] <- gsub("_", " ", x[is.na(l)]); paste(l, collapse = "; ")
  }, character(1))
}

# Evidence type in the handbook vocabulary (HB_EVIDENCE_TYPES) from the finding's causal designation and the study's
# design / publication type. Audits and programme evaluations by public bodies are audit findings unless the finding
# itself is causally identified.
hb_ev_type <- function(causal_designation, primary_design, publication_status) {
  audit <- primary_design %in% "government_audit_evaluation" | publication_status %in% c("audit", "government_evaluation")
  out <- unname(c(causal_experimental = "causal", causal_quasi_experimental = "causal",
                  causal_structural = "structural_model", modelled = "structural_model",
                  associational = "descriptive", descriptive = "descriptive",
                  qualitative_mechanism = "historical_case", synthesis = "review",
                  theoretical_mechanism = "other")[causal_designation])
  out[is.na(out)] <- "other"
  out[audit & out %in% c("descriptive", "historical_case")] <- "audit_finding"
  out
}
hb_ev_method_label <- function(causal_designation) {
  unname(c(causal_experimental = "Randomised experiment", causal_quasi_experimental = "Quasi-experimental (causal)",
           causal_structural = "Structural econometric model", modelled = "Calibrated / simulation model",
           associational = "Observational association", descriptive = "Descriptive statistics",
           qualitative_mechanism = "Case study / qualitative", synthesis = "Literature review",
           theoretical_mechanism = "Theory")[causal_designation])
}
# Evidence Base status -> handbook verification vocabulary. abstract_reviewed findings were read from the abstract only.
hb_ev_status <- function(vs) {
  out <- ifelse(vs %in% c("researcher_verified", "approved_for_model_calibration"), "researcher_verified",
                ifelse(vs == "source_checked", "ai_source_checked", "ai_extracted"))
  out[is.na(vs)] <- "ai_extracted"
  out
}

# "Surname, G., Surname, G. and Surname, G. (2019). Title. Journal. https://doi.org/..."
hb_ev_authors <- function(authors_pipe, max_n = 6) {
  vapply(strsplit(ifelse(is.na(authors_pipe), "", authors_pipe), "|", fixed = TRUE), function(a) {
    a <- trimws(a[nzchar(a)]); if (!length(a)) return("Anonymous")
    if (length(a) > max_n) return(paste0(paste(a[1:max_n], collapse = ", "), " et al."))
    if (length(a) == 1) a else paste0(paste(a[-length(a)], collapse = "; "), " and ", a[length(a)])
  }, character(1))
}
hb_ev_link <- function(doi, url) ifelse(!is.na(doi) & nzchar(doi), paste0("https://doi.org/", doi), ifelse(is.na(url), "", url))
hb_ev_citation <- function(st) {
  wp <- ifelse(!is.na(st$working_paper_id) & nzchar(st$working_paper_id), paste0(" (", st$working_paper_id, ")"), "")
  paste0(hb_ev_authors(st$authors), " (", st$year, "). ", hb_ev_clean(st$title), ". ",
         hb_ev_clean(st$journal_or_publisher), wp, ". ", hb_ev_link(st$doi, st$url))
}
hb_ev_short <- function(st) {
  first <- sub(",.*$", "", sub("\\|.*$", "", st$authors))
  n <- lengths(strsplit(st$authors, "|", fixed = TRUE))
  paste0(first, ifelse(n == 2, paste0(" and ", sub(",.*$", "", sub("^[^|]*\\|", "", st$authors))),
                       ifelse(n > 2, " et al.", "")), " (", st$year, ")")
}

# ---- theme classification (ordered rules; first match wins; NA = outside the chapter's themes) -------------------
# x: one row per finding with research_question, principal_result, outcome_id, outcome_category, instruments (pipe),
# families (pipe), design_features_tested, in_interaction, in_sequencing, rationales (pipe).
hb_ev_apply_rules <- function(n, rules) {
  th <- rep(NA_character_, n)
  for (r in rules) th[is.na(th) & r$cond] <- r$theme
  th
}
hb_ev_classify_ch2 <- function(x) {
  q <- x$research_question; o <- x$outcome_id
  hb_ev_apply_rules(nrow(x), list(
    list(theme = "specialization", cond = hb_ev_rx(q, "speciali|diversif|openness|redundan|multiple suppliers|dual sourc|across allied|co-locat|offshor|interdependen|global value chain|geographic concentration|trade integration")),
    list(theme = "security", cond = o %in% c("dependency_reduction", "supplier_diversification", "qualified_alternative_capacity") |
           hb_ev_rx(q, "self-suffic|onshor|reshor|export restrict|export ban|coerc|dominant (producer|supplier)|strategic|securit|stockpil|vulnerab|concentrat|import[- ]dependen|dependen")),
    list(theme = "resilience", cond = o %in% c("shock_propagation", "downstream_output_in_disruption", "disruption_exposure",
                                                 "recovery_time", "inventory_coverage", "reliability") |
           hb_ev_rx(q, "disrupt|shock|propagat|lead time|shortage|bottleneck")),
    list(theme = "mfg_innovation", cond = o %in% c("innovation", "commercialization", "patenting") |
           hb_ev_rx(q, "innovat|patent|r&d|research|technolog(y|ical) (change|progress)|commerciali|design|frontier")),
    list(theme = "environment", cond = o %in% c("emissions", "deployment", "system_costs", "cost_per_emissions") |
           hb_ev_rx(q, "emission|climate|carbon|environment|pollut|deploy")),
    list(theme = "learning", cond = o %in% c("learning", "cross_border_spillovers", "supplier_capability") |
           hb_ev_rx(q, "learn|spillover|spill over|experience|knowledge|upstream|downstream user|linkage")),
    list(theme = "dca", cond = hb_ev_rx(q, "infant|protection|target|comparative advantage|promot|new activit|champion")),
    list(theme = "scale", cond = o %in% c("unit_cost", "cost_per_unit_capacity", "production_capacity", "capacity_utilization", "construction") |
           hb_ev_rx(q, "scale|scope|overrun|first-of-a-kind|foak|standardi|cost")),
    list(theme = "dca", cond = rep(TRUE, nrow(x)))))
}
hb_ev_classify_ch6 <- function(x) {
  q <- x$research_question; o <- x$outcome_id; oc <- x$outcome_category; ins <- x$instruments
  inv <- oc %in% "investment" & !o %in% "private_finance_mobilized"
  hb_ev_apply_rules(nrow(x), list(
    list(theme = "complementarity", cond = (x$in_interaction | x$complementarity_theme) &
           hb_ev_rx(q, "combin|together|interact|complement|substitut|conflict|overlap|package|stack|bundl|alongside|offset|both|single-instrument|several|multiple|mix|joint|paired|plus|layer|on top|in addition|other (polic|instrument|support|subsid)|existing")),
    list(theme = "sequencing", cond = x$in_sequencing | hb_ev_rx(q, "sequenc|precondition|prerequisite|gateway")),
    list(theme = "international", cond = oc %in% "international" | hb_ev_has(x$families, "international_coordination") |
           hb_ev_rx(q, "allied|allies|foreign countr|other countries|cross-border|retaliat|wto|multilateral|plurilateral|abroad|trading partner|leak")),
    list(theme = "durability", cond = o %in% "policy_durability" | hb_ev_rx(q, "durab|reversal|repeal|rollback|politic|elector|vote|lapse|uncertain|stop-start|stop-go|expir|sunset|renewal|predictab|stability|stable")),
    list(theme = "conditionality", cond = hb_ev_rx(x$design_features_tested, "performance_conditionality|clawbacks|milestone_disbursement|domestic_content") |
           hb_ev_has(ins, HB_EV_COND_INSTR) |
           hb_ev_rx(q, "conditional|conditionality|conditioned|clawback|performance requirement|performance target|local[- ]content|domestic[- ]content|milestone|export (target|requirement)|discipline")),
    list(theme = "place_based", cond = hb_ev_has(ins, HB_EV_PLACE_INSTR) | o %in% c("regional_impact", "land_housing_costs") |
           hb_ev_rx(q, "place-based|region|county|counties|local labo|enterprise zone|special economic zone|\\bsez|cluster|energy communit|lagging")),
    list(theme = "trade", cond = hb_ev_has(ins, HB_EV_TRADE_INSTR) |
           hb_ev_rx(q, "tariff|dut(y|ies)|anti-?dumping|countervailing|safeguard|protection|import")),
    list(theme = "maturity", cond = hb_ev_rx(q, "matur|early-stage|early stage|first-of-a-kind|foak|demonstrat|nascent|emerging|immature|valley of death|frontier|commercial scale")),
    list(theme = "additionality", cond = inv | hb_ev_rx(q, "additional|inframarginal|windfall|deadweight|crowd(ing|s)? out|would have")),
    list(theme = "public_finance", cond = hb_ev_has(ins, HB_EV_PUBFIN_INSTR) | oc %in% "fiscal" | o %in% "private_finance_mobilized" |
           hb_ev_rx(q, "loan|guarantee|\\brisk|default|fiscal|budget|cost per|equity|credit")),
    list(theme = "innovation", cond = o %in% c("innovation", "patenting", "commercialization") | hb_ev_has(x$families, "innovation")),
    list(theme = "demand_scale", cond = hb_ev_has(x$families, c("demand_creation", "production_support")) |
           o %in% c("deployment", "unit_cost", "learning", "production_capacity", "production", "capacity_utilization",
                    "system_costs", "consumer_prices", "emissions", "input_prices")),
    list(theme = "productivity", cond = oc %in% c("industrial", "distributional"))))
}
hb_ev_classify_ch9 <- function(x) {
  q <- x$research_question; o <- x$outcome_id; oc <- x$outcome_category
  hb_ev_apply_rules(nrow(x), list(
    list(theme = "capture", cond = o %in% "capture_rent_seeking" |
           hb_ev_rx(q, "captur|rent-seek|rent seek|lobby|politically connected|connected firms|connected borrowers|political connection|politically influenced|corrupt|favourit|crony|revolving")),
    list(theme = "conditionality", cond = hb_ev_rx(q, "conditional|conditionality|conditioned|grant conditions|conditions attached|ex-ante conditions|sourcing conditions|do conditions|clawback|enforc|milestone|performance (requirement|target|condition|management|review)|reviewed for performance|compliance|recaptur|verify eligibility")),
    list(theme = "durability", cond = o %in% "policy_durability" |
           hb_ev_rx(q, "durab|reversal|repeal|rollback|elector|vote|credible commitment|persist|lapse|political support|backlash|survived|stable over")),
    list(theme = "interagency", cond = hb_ev_rx(q, "interagency|inter-agency|across agencies|multiple agencies|coordinat.*agenc|agenc.*coordinat|whole-of-government|duplicat|coordinating body")),
    list(theme = "centralization", cond = hb_ev_rx(q, "centrali|decentral|subnational|member states|federal transfers|state and local|local government|mandatory|delegat|devol|federal system|provinc|municipal|state government")),
    list(theme = "international", cond = oc %in% "international" |
           hb_ev_rx(q, "international|multilateral|plurilateral|allied|allies|wto|treaty|joint procurement|eu-level|across countries|partner countr|cross-border|bloc")),
    list(theme = "public_finance_inst", cond = hb_ev_has(x$instruments, HB_EV_PUBFIN_INSTR) |
           hb_ev_rx(q, "\\bbank|loan programs office|\\blpo\\b|development financ|export credit|exim|ex-im|kfw|bndes|guarantee|green bank|public financ|investment fund|equity|\\bloan|credit|vc fund")),
    list(theme = "monitoring", cond = hb_ev_rx(q, "evaluat|monitor|measur|\\bdata\\b|track|lessons|review|adapt|metric|report|account for|feedback")),
    list(theme = "public_private", cond = hb_ev_rx(q, "private sector|industry|firms|business|deliberat|consult|council|information|partnership|roundtable|public-private|stakeholder")),
    list(theme = "state_capacity", cond = hb_ev_rx(q, "capacity|staff|expert|skill|bureaucra|personnel|competenc|autonom|meritocra|workforce|capabilit|governance")),
    list(theme = "implementation", cond = rep(TRUE, nrow(x)))))
}
# Chapter 9: documented implementation problem vs evidence on the effectiveness of alternative arrangements.
hb_ev_ch9_role <- function(x) {
  comp <- hb_ev_rx(x$research_question, "compar|versus|\\bvs\\b|than|alternative|relative to|instead|which (arrangement|model|design)") |
    x$evidence_type %in% c("causal", "structural_model")
  ifelse(comp, "evidence_on_alternative_arrangements",
         ifelse(x$evidence_type %in% c("audit_finding", "descriptive", "historical_case") & x$assessment %in% c("adverse", "mixed"),
                "documented_implementation_problem", "documented_experience"))
}

# ---- representative selection --------------------------------------------------------------------------------------
# Not a quality ranking for readers: an ordering used to pick citable findings. Causal and structural evidence first,
# then audits and descriptive work; source-checked before draft; abstract-only last. Every recorded direction present
# in the theme is represented (competing results), and no study contributes more than `per_study` findings per theme.
hb_ev_priority <- function(x) {
  tr <- c(causal = 6, structural_model = 5, audit_finding = 4, descriptive = 3, historical_case = 3, review = 1, other = 1)
  s <- unname(tr[x$evidence_type]); s[is.na(s)] <- 1
  s[x$causal_designation %in% "modelled"] <- 2.5
  s + ifelse(x$eb_verification_status == "source_checked", 3, ifelse(x$eb_verification_status == "draft_extraction", 1, 0)) +
    ifelse(x$relevance %in% "high", 2, 0) + ifelse(x$n_estimates > 0, 1, 0)
}
hb_ev_select <- function(x, theme_col, cap, per_study = 2) {
  keep <- rep(FALSE, nrow(x)); pr <- hb_ev_priority(x)
  for (th in unique(stats::na.omit(x[[theme_col]]))) {
    idx <- which(x[[theme_col]] %in% th); idx <- idx[order(-pr[idx], x$finding_id[idx])]
    chosen <- integer(); per <- list()
    take <- function(i) { s <- x$study_id[i]; if ((per[[s]] %||% 0) >= per_study) return(FALSE)
      per[[s]] <<- (per[[s]] %||% 0) + 1; chosen <<- c(chosen, i); TRUE }
    for (a in c("favourable", "adverse", "null", "mixed", "mechanism_only")) {
      cand <- idx[x$assessment[idx] %in% a & !idx %in% chosen]
      for (i in cand) if (take(i)) break
    }
    for (i in idx) { if (length(chosen) >= cap) break; if (!i %in% chosen) take(i) }
    keep[chosen[seq_len(min(cap, length(chosen)))]] <- TRUE
  }
  keep
}
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

# Qualifying or contrary findings in the same theme and outcome category (different recorded direction).
hb_ev_contrary <- function(x, theme_col, short) {
  opp <- list(favourable = c("adverse", "null", "mixed"), adverse = c("favourable", "mixed"), null = c("favourable", "mixed"),
              mixed = c("favourable", "adverse", "null"), mechanism_only = character())
  vapply(seq_len(nrow(x)), function(i) {
    th <- x[[theme_col]][i]; if (is.na(th)) return("")
    j <- which(x[[theme_col]] %in% th & x$outcome_category %in% x$outcome_category[i] &
                 x$assessment %in% opp[[x$assessment[i]]] & x$study_id != x$study_id[i])
    if (!length(j)) return("")
    j <- j[order(-hb_ev_priority(x[j, , drop = FALSE]))][seq_len(min(3, length(j)))]
    paste0("Different direction recorded (same theme and outcome category): ",
           paste(sprintf("%s [%s, %s]", short[j], x$finding_id[j], x$assessment[j]), collapse = "; "))
  }, character(1))
}

# Effect estimates of one finding as text (authors' units, no conversion).
hb_ev_estimate_text <- function(e) {
  if (!nrow(e)) return("")
  ci <- ifelse(!is.na(e$ci_lower) & !is.na(e$ci_upper),
               sprintf("; %s%% CI %s to %s", ifelse(is.na(e$ci_level), "", round(100 * as.numeric(e$ci_level))), e$ci_lower, e$ci_upper),
               ifelse(!is.na(e$standard_error), paste0("; SE ", e$standard_error), ""))
  paste(sprintf("%s %s (%s%s; %s; %s; %s) [%s]", format(e$estimate, trim = TRUE, scientific = FALSE), hb_ev_clean(e$unit),
                hb_ev_trunc(e$outcome_measure, 120), ci, gsub("_", " ", e$significance), gsub("_", " ", e$estimate_type),
                hb_ev_clean(e$source_location), e$estimate_id), collapse = " | ")
}

# ---- coverage and gaps (T09, T14) ----------------------------------------------------------------------------------
# links: eb_finding_links() output. Attributed = single or primary (credited to one instrument); package = package or
# package_context (shown separately, never credited). Returns family x outcome-category coverage.
hb_ev_coverage <- function(links, families, categories) {
  links <- links[!is.na(links$family_id) & !is.na(links$outcome_category), , drop = FALSE]
  g <- expand.grid(family_id = families, outcome_category = categories, stringsAsFactors = FALSE)
  att <- links[links$attribution %in% c("single", "primary"), , drop = FALSE]
  pkg <- links[links$attribution %in% c("package", "package_context"), , drop = FALSE]
  cnt <- function(d, f, cat, causal = FALSE) {
    d <- d[d$family_id == f & d$outcome_category == cat, , drop = FALSE]
    if (causal) d <- d[d$evidence_class %in% c("causal", "structural"), , drop = FALSE]
    c(length(unique(d$study_id)), length(unique(d$finding_id)))
  }
  m <- t(mapply(function(f, cat) c(cnt(att, f, cat), cnt(att, f, cat, TRUE), cnt(pkg, f, cat)), g$family_id, g$outcome_category))
  out <- cbind(g, as.data.frame(m)); names(out)[3:8] <- c("attributed_studies", "attributed_findings", "attributed_causal_studies",
                                                          "attributed_causal_findings", "package_studies", "package_findings")
  out$gap_status <- ifelse(out$attributed_findings == 0 & out$package_findings == 0, "No findings",
                    ifelse(out$attributed_findings == 0, "Package-attributed findings only",
                    ifelse(out$attributed_causal_studies == 0, "No causal or structural finding",
                    ifelse(out$attributed_causal_studies == 1, "One causal or structural study",
                           "Two or more causal or structural studies"))))
  rownames(out) <- NULL
  out
}
HB_EV_GAP_LEVELS <- c("No findings", "Package-attributed findings only", "No causal or structural finding",
                      "One causal or structural study", "Two or more causal or structural studies")
