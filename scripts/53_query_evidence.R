# NEIS Industrial Policy Evidence Base: command-line evidence query (section 23 of the brief).
#
# Usage examples:
#   Rscript scripts/53_query_evidence.R --barrier demand_uncertainty --maturity first_commercial
#   Rscript scripts/53_query_evidence.R --instrument production_tax_credit --outcome-category industrial
#   Rscript scripts/53_query_evidence.R --instrument tariff --outcome-category distributional
#   Rscript scripts/53_query_evidence.R --preset all   (runs the nine example questions in queries below)
# Filters: --instrument --family --barrier --outcome --outcome-category --technology --country --maturity
#          --strategic-choice --min-status (comma-separated values allowed)
# Output: the corpus category (supported / conditional / mixed / null / adverse / theoretical_only / evidence_gap)
# and the findings grouped by direction and evidence type, with study citations and source locations.

for (p in c("yaml", "jsonlite")) if (!requireNamespace(p, quietly = TRUE)) stop("Package '", p, "' is required.")
local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]), winslash = "/")) else "scripts"
  source(file.path(here, "utils", "evidence_base_io.R"), local = FALSE)
})
repo_root <- eb_find_root()
eb_source_engine(repo_root)
vocab <- eb_read_vocab(repo_root)
tables <- eb_compile(eb_read_studies(repo_root)$records)

args <- commandArgs(trailingOnly = TRUE)
get_arg <- function(flag) if (flag %in% args) strsplit(args[which(args == flag) + 1], ",")[[1]] else NULL

PRESETS <- list(
  "Demand uncertainty in early commercial manufacturing" = list(barrier = "demand_uncertainty",
                                                                maturity = c("first_commercial", "early_replication")),
  "Price floors and offtake for critical minerals" = list(instrument = c("price_floor", "long_term_offtake",
                                                                          "strategic_stockpile")),
  "Production subsidies and lasting competitiveness" = list(instrument = c("production_tax_credit", "output_subsidy"),
                                                            outcome = c("competitiveness", "productivity", "unit_cost",
                                                                        "learning")),
  "Policy combinations for EV manufacturing" = list(technology = c("electric_vehicles", "batteries")),
  "Downstream effects of upstream tariffs" = list(instrument = c("tariff", "antidumping_cvd", "safeguard"),
                                                  outcome_category = c("industrial", "distributional")),
  "Local-content requirements and capabilities" = list(instrument = c("local_content_requirement",
                                                                      "trusted_supplier_requirement")),
  "Clusters around shared infrastructure" = list(instrument = c("industrial_park_sez", "regional_development_program",
                                                                "shared_industrial_infrastructure",
                                                                "cluster_coordination")),
  "Public financing and investment additionality" = list(family = "capital_finance",
                                                         outcome = c("investment_additionality", "capital_expenditure",
                                                                     "private_finance_mobilized")),
  "Allied sourcing versus domestic production" = list(outcome = c("disruption_exposure", "supplier_diversification",
                                                                  "shock_propagation", "collective_resilience"))
)

print_result <- function(title, filters) {
  r <- eb_query(tables, vocab, filters)
  cat("\n==== ", title, " ====\n", sep = "")
  cat("Corpus category: ", r$category, " (", r$n_studies %||% 0, " studies, ", nrow(r$findings), " findings)\n", sep = "")
  for (k in names(r$by_category)) {
    cat("-- ", k, "\n", sep = "")
    for (fid in r$by_category[[k]]) {
      f <- r$findings[r$findings$finding_id == fid, ]
      cat(sprintf("   [%s | %s | %s] %s (%s)\n", f$finding_id, f$causal_designation, f$verification_status,
                  substr(f$principal_result, 1, 220), f$source_location))
    }
  }
}

if (identical(get_arg("--preset"), "all")) {
  for (nm in names(PRESETS)) print_result(nm, PRESETS[[nm]])
} else {
  filters <- list(instrument = get_arg("--instrument"), family = get_arg("--family"), barrier = get_arg("--barrier"),
                  outcome = get_arg("--outcome"), outcome_category = get_arg("--outcome-category"),
                  technology = get_arg("--technology"), country = get_arg("--country"),
                  maturity = get_arg("--maturity"), strategic_choice = get_arg("--strategic-choice"),
                  min_status = get_arg("--min-status"))
  print_result("Query", Filter(Negate(is.null), filters))
}
