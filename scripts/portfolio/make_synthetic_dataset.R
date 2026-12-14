# Writes the SYNTHETIC demonstration dataset for the portfolio allocation model to config/portfolio/synthetic/.
#
# Every number here is invented to exercise the model's logic (competing priorities, binding budgets, security floors,
# domestic vs partner options, prerequisites, substitutes, shared infrastructure, sequencing, institutional limits,
# infeasibility, positive / zero / negative interoperability dividends). None of it is an empirical estimate and no
# output computed from it may be read as a finding about real technologies. Capability ids carry the SYN_ prefix,
# partner countries are PARTNER_A/B/C, and every row has param_status = "synthetic".
#
# Usage: Rscript scripts/portfolio/make_synthetic_dataset.R
# Environment: OPSI_PM_SYNTH_DIR (default config/portfolio/synthetic)

repo_root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  starts <- c(if (length(fa)) dirname(sub("^--file=", "", fa[1])), getwd())
  for (start in starts) {
    d <- normalizePath(start, winslash = "/", mustWork = FALSE)
    repeat { if (dir.exists(file.path(d, "R", "portfolio"))) return(d); if (dirname(d) == d) break; d <- dirname(d) }
  }
  stop("Cannot find the repo root (a folder holding R/portfolio).")
})
source(file.path(repo_root, "R", "portfolio", "pm_data.R"))
out_dir <- Sys.getenv("OPSI_PM_SYNTH_DIR", file.path(repo_root, "config", "portfolio", "synthetic"))
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

S <- "synthetic"; SRC <- "SYN-DEMO"

capabilities <- data.frame(
  capability_id = c("SYN_MAG", "SYN_GRA", "SYN_GOES", "SYN_XFMR", "SYN_CELL", "SYN_STOR", "SYN_TX", "SYN_NUC", "SYN_RD"),
  label = c("Synthetic magnets", "Synthetic graphite", "Synthetic electrical steel", "Synthetic transformers", "Synthetic cells",
            "Synthetic storage deployment", "Synthetic transmission", "Synthetic nuclear forgings", "Synthetic shared R&D"),
  family = c("minerals", "battery_materials", "grid_steel", "grid_steel", "battery_materials", "deployment", "enabler", "nuclear", "enabler"),
  tech_id = "SYNTHETIC", stage_id = "SYNTHETIC",
  aib_posture = c("Secure", "Secure", "Secure", "Preserve", "Preserve", "Accelerate", "Enabler", "Preserve", "Enabler"),
  strategic_choice = c("secure", "secure", "secure", "preserve", "preserve", "accelerate", "enable", "preserve", "enable"),
  unit = "synthetic units/yr",
  demand_target = c(100, 100, 100, 100, 100, 0, 0, 10, 0),
  baseline_domestic = c(5, 0, 55, 40, 70, 0, 0, 2, 0),
  baseline_partner = c(15, 10, 25, 40, 20, 0, 0, 3, 0),
  baseline_adversary = c(80, 90, 0, 20, 10, 0, 0, 5, 0),
  demand_sensitive = c(FALSE, FALSE, FALSE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE),
  evidence_quality = "none", param_status = S, source_ids = SRC
)

iv_defaults <- list(
  project_id = "", action = "add", partner_country = "", geography = "synthetic region", exclusive_group = "",
  authority = "synthetic authority", authority_status = "existing", evidence_quality = "none", param_status = S, source_ids = SRC,
  review_exit = "synthetic: review at commissioning; exit when unsupported cost gap closes", earliest_start = 2027,
  lead_time_years = 2, ramp_years = 2, life_years = 20, support_years = 0, gross_capacity = 0, additionality = 0.8,
  additionality_low = NA, additionality_high = NA,
  grant = 0, equity_gross = 0, equity_recovery_rate = 0, loan_face = 0, credit_subsidy_rate = 0, guarantee_exposure = 0,
  expected_loss_rate = 0, production_incentive_annual = 0, price_floor_expected_annual = 0, price_floor_tail_annual = 0,
  tax_expenditure_annual = 0, procurement_incremental_annual = 0, admin_annual = 2, tariff_revenue_annual = 0,
  econ_benefit_pv = 0, resource_cost_pv = 0, emissions_mt = 0, jobs = 0, afford_pv = 0, competitive_share = 0.5,
  partner_benefit_pv = NA, partner_fiscal_pv = NA, partner_outside_pv = NA, partner_credibility = NA,
  n_tranches = 1, tranche_decay = NA, institution_load = 1, learning = FALSE,
  strategic_objective = "", market_failure = "", barrier = ""
)
iv_rows <- list()
I <- function(intervention_id, label, capability_id, instruments, delivery, institution, ...) {
  r <- utils::modifyList(iv_defaults, list(intervention_id = intervention_id, label = label, capability_id = capability_id,
                                           instruments = instruments, delivery = delivery, institution = institution, ...))
  iv_rows[[length(iv_rows) + 1]] <<- as.data.frame(r, stringsAsFactors = FALSE)
}
# --- magnets: domestic substitutes on one project, stockpile, joint partner option (positive dividend), sourcing
I("MAG_DOM_PF", "Magnet plant: loan + offtake + price floor", "SYN_MAG", "loan;offtake;price_floor", "domestic", "DOE_LPO",
  project_id = "MAGPLANT", lead_time_years = 3, gross_capacity = 35, additionality = 0.8, additionality_low = 0.5, additionality_high = 0.9,
  loan_face = 600, credit_subsidy_rate = 0.12, price_floor_expected_annual = 25, price_floor_tail_annual = 90, support_years = 8,
  econ_benefit_pv = 420, resource_cost_pv = 300, emissions_mt = 1, jobs = 800, strategic_objective = "resilience",
  market_failure = "coordination failure; concentrated adversary supply", barrier = "price volatility; financing")
I("MAG_DOM_GRANT", "Magnet plant: capital grant", "SYN_MAG", "grant", "domestic", "DOE_MESC",
  project_id = "MAGPLANT", lead_time_years = 3, gross_capacity = 35, additionality = 0.7, additionality_low = 0.4, additionality_high = 0.85,
  grant = 500, econ_benefit_pv = 370, resource_cost_pv = 265, emissions_mt = 1, jobs = 700, strategic_objective = "resilience",
  market_failure = "coordination failure", barrier = "upfront capital")
I("MAG_DOM_NIB", "Magnet plant: national investment authority equity", "SYN_MAG", "equity", "domestic", "NEW_NIA",
  project_id = "MAGPLANT", authority_status = "comprehensive", lead_time_years = 3, gross_capacity = 35, additionality = 0.8,
  additionality_low = 0.5, additionality_high = 0.9, equity_gross = 400, equity_recovery_rate = 0.7,
  econ_benefit_pv = 420, resource_cost_pv = 300, jobs = 800, market_failure = "missing long-horizon capital", barrier = "financing")
I("MAG_STOCK", "Magnet strategic stockpile", "SYN_MAG", "stockpile", "stockpile", "DLA",
  lead_time_years = 1, ramp_years = 1, life_years = 10, gross_capacity = 20, additionality = 1, additionality_low = 1, additionality_high = 1,
  grant = 160, admin_annual = 4, econ_benefit_pv = 30, resource_cost_pv = 70, competitive_share = 0,
  market_failure = "insurance externality", barrier = "private storage cost")
I("MAG_JOINT_A", "Joint magnet plant with PARTNER_A (compact)", "SYN_MAG", "grant;demand_aggregation", "joint", "DOS_DFC",
  partner_country = "PARTNER_A", lead_time_years = 2, gross_capacity = 45, additionality = 0.9, additionality_low = 0.6, additionality_high = 0.95,
  grant = 150, econ_benefit_pv = 380, resource_cost_pv = 210, jobs = 200, partner_benefit_pv = 520, partner_fiscal_pv = 200,
  partner_outside_pv = 150, partner_credibility = 0.8, market_failure = "scale economies; coordination", barrier = "demand risk")
I("MAG_SOURCE_A", "Long-term sourcing contract with PARTNER_A", "SYN_MAG", "offtake", "sourcing", "DOD_DPA",
  partner_country = "PARTNER_A", lead_time_years = 1, gross_capacity = 15, additionality = 0.6, additionality_low = 0.3, additionality_high = 0.8,
  procurement_incremental_annual = 12, support_years = 10, econ_benefit_pv = 60, resource_cost_pv = 40, competitive_share = 0,
  partner_benefit_pv = 80, partner_fiscal_pv = 0, partner_outside_pv = 40, partner_credibility = 0.9)
# --- graphite: prerequisites (feedstock + transmission), partner option exposed to correlated upstream risk, compact with
#     reciprocal purchase commitment (negative dividend), tariff with gateway and downstream conflict
I("GRA_FEED", "Graphite feedstock qualification program", "SYN_GRA", "rd;qualification", "domestic", "DOE_MESC",
  lead_time_years = 1, gross_capacity = 0, additionality = 1, grant = 40, econ_benefit_pv = 10, resource_cost_pv = 10)
I("GRA_DOM_LG", "Graphite plant: loan guarantee + conditional production incentive", "SYN_GRA", "loan_guarantee;production_incentive", "domestic", "DOE_LPO",
  lead_time_years = 3, gross_capacity = 45, additionality = 0.7, additionality_low = 0.4, additionality_high = 0.85,
  guarantee_exposure = 700, expected_loss_rate = 0.08, production_incentive_annual = 20, support_years = 7,
  econ_benefit_pv = 330, resource_cost_pv = 250, emissions_mt = 2, jobs = 600, learning = TRUE,
  market_failure = "coordination failure; learning spillovers", barrier = "qualification; financing; power")
I("GRA_PARTNER_B", "Graphite plant in PARTNER_B (DFC loan)", "SYN_GRA", "loan", "partner", "DOS_DFC",
  partner_country = "PARTNER_B", lead_time_years = 2, gross_capacity = 40, additionality = 0.8, additionality_low = 0.5, additionality_high = 0.9,
  loan_face = 300, credit_subsidy_rate = 0.1, econ_benefit_pv = 150, resource_cost_pv = 90, partner_benefit_pv = 260,
  partner_fiscal_pv = 0, partner_outside_pv = 100, partner_credibility = 0.7)
I("GRA_JOINT_B", "Joint graphite venture with PARTNER_B (compact)", "SYN_GRA", "grant;equity", "joint", "DOS_DFC",
  partner_country = "PARTNER_B", lead_time_years = 2, gross_capacity = 50, additionality = 0.8, additionality_low = 0.5, additionality_high = 0.9,
  grant = 150, econ_benefit_pv = 170, resource_cost_pv = 110, partner_benefit_pv = 240, partner_fiscal_pv = 60,
  partner_outside_pv = 50, partner_credibility = 0.6)
I("GRA_OFFTAKE_B", "Reciprocal US purchase commitment to PARTNER_B (compact)", "SYN_GRA", "procurement", "joint", "DOD_DPA",
  partner_country = "PARTNER_B", lead_time_years = 0, gross_capacity = 0, additionality = 1, procurement_incremental_annual = 70,
  support_years = 10, econ_benefit_pv = 0, resource_cost_pv = 200, partner_benefit_pv = 220, partner_fiscal_pv = 0,
  partner_outside_pv = 0, partner_credibility = 0.6, competitive_share = 0)
I("GRA_TARIFF", "Tariff on adversary graphite (gated on trusted capacity)", "SYN_GRA", "tariff", "domestic", "USTR",
  lead_time_years = 0, gross_capacity = 0, additionality = 1, tariff_revenue_annual = 30, admin_annual = 1,
  econ_benefit_pv = 40, resource_cost_pv = 60, afford_pv = 120, institution_load = 0)
# --- electrical steel: domestic line, capacity reservation, partner sourcing (zero dividend: no coordination option)
I("GOES_DOM", "Electrical steel line expansion: capital grant", "SYN_GOES", "grant", "domestic", "DOE_MESC",
  lead_time_years = 3, gross_capacity = 30, additionality = 0.85, additionality_low = 0.6, additionality_high = 0.95, grant = 300,
  econ_benefit_pv = 260, resource_cost_pv = 200, jobs = 500, learning = TRUE)
I("GOES_RESERVE", "Electrical steel capacity reservation contract", "SYN_GOES", "procurement", "domestic", "DOD_DPA",
  lead_time_years = 1, gross_capacity = 10, additionality = 0.9, additionality_low = 0.7, additionality_high = 1,
  procurement_incremental_annual = 8, support_years = 10, econ_benefit_pv = 50, resource_cost_pv = 45, competitive_share = 0)
I("GOES_SOURCE_C", "Electrical steel sourcing from PARTNER_C", "SYN_GOES", "offtake", "sourcing", "DOD_DPA",
  partner_country = "PARTNER_C", lead_time_years = 1, gross_capacity = 15, additionality = 0.7, additionality_low = 0.4, additionality_high = 0.9,
  procurement_incremental_annual = 9, support_years = 10, econ_benefit_pv = 55, resource_cost_pv = 50, competitive_share = 0,
  partner_benefit_pv = 60, partner_fiscal_pv = 0, partner_outside_pv = 30, partner_credibility = 0.9)
# --- transformers: demand aggregation complements domestic steel; upstream tariff conflict; workforce resource
I("XFMR_PROC", "Transformer demand aggregation (long-term procurement)", "SYN_XFMR", "procurement;demand_aggregation", "domestic", "DOE_GDO",
  lead_time_years = 2, gross_capacity = 20, additionality = 0.7, additionality_low = 0.4, additionality_high = 0.85,
  procurement_incremental_annual = 15, support_years = 8, econ_benefit_pv = 220, resource_cost_pv = 120, jobs = 400)
I("XFMR_GRANT", "Transformer plant expansion grant", "SYN_XFMR", "grant", "domestic", "DOE_MESC",
  lead_time_years = 2, gross_capacity = 25, additionality = 0.5, additionality_low = 0.3, additionality_high = 0.8, grant = 250,
  econ_benefit_pv = 200, resource_cost_pv = 150, jobs = 450)
I("XFMR_WORKFORCE", "Shared transformer and steel workforce program", "SYN_XFMR", "workforce", "domestic", "DOL",
  lead_time_years = 1, gross_capacity = 0, additionality = 1, grant = 60, admin_annual = 3, econ_benefit_pv = 70, resource_cost_pv = 40, jobs = 300)
I("STEEL_TARIFF", "Tariff on upstream electrical steel", "SYN_GOES", "tariff", "domestic", "USTR",
  lead_time_years = 0, gross_capacity = 5, additionality = 1, tariff_revenue_annual = 20, admin_annual = 1, econ_benefit_pv = 30,
  resource_cost_pv = 50, afford_pv = 90, institution_load = 0, competitive_share = 0)
# --- cells: low additionality with diminishing returns; reformable baseline program (reallocation scenario)
I("CELL_PTC_ADD", "Additional cell production incentive (scalable)", "SYN_CELL", "production_incentive", "domestic", "TREASURY",
  lead_time_years = 1, gross_capacity = 30, additionality = 0.15, additionality_low = 0.05, additionality_high = 0.35,
  tax_expenditure_annual = 60, support_years = 6, econ_benefit_pv = 90, resource_cost_pv = 50, n_tranches = 3, tranche_decay = 0.5,
  institution_load = 0)
I("CELL_BASE_CUT", "Discontinue reformable baseline cell grant program", "SYN_CELL", "grant", "baseline", "DOE_MESC",
  action = "discontinue", lead_time_years = 0, ramp_years = 1, gross_capacity = 8, additionality = 1, production_incentive_annual = 80,
  support_years = 8, admin_annual = 0, econ_benefit_pv = 120, resource_cost_pv = 80, institution_load = 0)
# --- storage deployment + transmission (shared infrastructure)
I("STOR_INTERCONNECT", "Interconnection process reform", "SYN_STOR", "regulatory_reform", "domestic", "FERC",
  authority_status = "incremental", lead_time_years = 2, gross_capacity = 0, additionality = 1, admin_annual = 3,
  econ_benefit_pv = 500, resource_cost_pv = 50, emissions_mt = 20, afford_pv = -150, institution_load = 1)
I("STOR_DEPLOY", "Storage deployment incentive", "SYN_STOR", "tax_credit", "domestic", "TREASURY",
  lead_time_years = 1, gross_capacity = 0, additionality = 0.6, additionality_low = 0.3, additionality_high = 0.8,
  tax_expenditure_annual = 70, support_years = 8, econ_benefit_pv = 400, resource_cost_pv = 250, emissions_mt = 30, afford_pv = -100,
  institution_load = 0)
I("TX_REGION", "Regional transmission line (public financing)", "SYN_TX", "loan;infrastructure", "domestic", "DOE_GDO",
  lead_time_years = 4, ramp_years = 1, gross_capacity = 0, additionality = 0.9, loan_face = 1200, credit_subsidy_rate = 0.05,
  grant = 150, econ_benefit_pv = 450, resource_cost_pv = 300, emissions_mt = 15, afford_pv = -200, jobs = 1500)
# --- nuclear forgings: sequencing (order book first), long lead
I("NUC_ORDERBOOK", "Advanced reactor order book (federal offtake)", "SYN_NUC", "procurement;offtake", "domestic", "DOE_NE",
  lead_time_years = 1, gross_capacity = 0, additionality = 1, procurement_incremental_annual = 20, support_years = 5,
  econ_benefit_pv = 60, resource_cost_pv = 50)
I("NUC_FORGINGS", "Heavy forging line for advanced reactors", "SYN_NUC", "grant;loan", "domestic", "DOE_LPO",
  lead_time_years = 5, gross_capacity = 4, additionality = 0.8, additionality_low = 0.4, additionality_high = 0.9, grant = 200,
  loan_face = 400, credit_subsidy_rate = 0.1, econ_benefit_pv = 260, resource_cost_pv = 180, jobs = 400, learning = TRUE)
# --- shared testing facility
I("RD_TESTBED", "Shared advanced-manufacturing test facility", "SYN_RD", "rd;infrastructure", "domestic", "DOC_NIST",
  lead_time_years = 2, gross_capacity = 0, additionality = 1, grant = 120, econ_benefit_pv = 110, resource_cost_pv = 100, learning = TRUE)
interventions <- do.call(rbind, iv_rows)

interactions <- data.frame(
  interaction_id = c("IX_GOES_XFMR", "IX_STEELTARIFF_XFMR", "IX_TARIFF_CELL", "IX_TX_GRA", "IX_RD_MAG", "IX_RD_GRA", "IX_STOR_CELL", "IX_STOR_TX"),
  a = c("XFMR_PROC", "STEEL_TARIFF", "GRA_TARIFF", "TX_REGION", "RD_TESTBED", "RD_TESTBED", "STOR_DEPLOY", "STOR_DEPLOY"),
  b = c("GOES_DOM", "XFMR_PROC", "CELL_PTC_ADD", "GRA_DOM_LG", "MAG_DOM_PF", "GRA_DOM_LG", "CELL_PTC_ADD", "TX_REGION"),
  type = c("complement", "conflict", "conflict", "shared_infrastructure", "learning", "learning", "complement", "complement"),
  capability_id = c("SYN_XFMR", "SYN_XFMR", "SYN_CELL", "SYN_GRA", "SYN_MAG", "SYN_GRA", "SYN_CELL", "SYN_STOR"),
  d_capacity = c(8, -4, 0, 0, 0, 0, 3, 0),
  d_econ_pv = c(60, -70, -40, 40, 30, 30, 25, 80),
  d_emissions = c(0, 0, 0, 0, 0, 0, 0, 10), d_afford_pv = c(0, 40, 30, 0, 0, 0, 0, -50),
  evidence_quality = "none", param_status = S,
  note = c("domestic steel lets aggregated transformer demand convert into capacity",
           "upstream steel tariff raises transformer input costs",
           "graphite tariff raises domestic cell costs",
           "transmission makes the graphite plant's power cheaper",
           "test facility shortens magnet qualification", "test facility shortens graphite qualification",
           "deployment demand raises cell learning", "storage raises transmission utilisation")
)

prerequisites <- data.frame(
  intervention_id = c("GRA_DOM_LG", "GRA_DOM_LG", "NUC_FORGINGS", "STOR_DEPLOY"),
  requires_any = c("GRA_FEED", "TX_REGION", "NUC_ORDERBOOK", "STOR_INTERCONNECT"),
  min_lag_years = c(1, 0, 1, 0), type = "necessary", baseline_satisfied = FALSE,
  note = c("qualified feedstock before construction", "adequate power supply committed before construction",
           "credible order book before forging investment", "interconnection queue reform before deployment push")
)
gateways <- data.frame(intervention_id = "GRA_TARIFF", capability_id = "SYN_GRA", min_trusted_share = 0.4,
                       note = "restrict adversary graphite only once trusted supply covers 40% of demand")
resources <- data.frame(
  resource_id = c("interconnect_gw", "skilled_trades"), label = c("Spare interconnection capacity", "Skilled trades pool"),
  unit = c("GW", "thousand workers"), year = 2027, available = c(3, 10)
)
resource_use <- data.frame(
  intervention_id = c("STOR_DEPLOY", "GRA_DOM_LG", "XFMR_GRANT", "TX_REGION", "STOR_INTERCONNECT",
                      "GOES_DOM", "XFMR_GRANT", "NUC_FORGINGS", "GRA_DOM_LG", "XFMR_WORKFORCE", "MAG_DOM_PF", "MAG_DOM_GRANT", "MAG_DOM_NIB"),
  resource_id = c("interconnect_gw", "interconnect_gw", "interconnect_gw", "interconnect_gw", "interconnect_gw",
                  "skilled_trades", "skilled_trades", "skilled_trades", "skilled_trades", "skilled_trades", "skilled_trades", "skilled_trades", "skilled_trades"),
  use = c(4, 2, 1, 0, 0, 4, 4, 3, 3, 0, 2, 2, 2), supply = c(0, 0, 0, 6, 2, 0, 0, 0, 0, 6, 0, 0, 0)
)
institutions <- data.frame(
  institution_id = c("DOE_LPO", "DOE_MESC", "DOS_DFC", "DOD_DPA", "NEW_NIA"),
  env = "*", max_new_starts = c(1, 2, 1, 2, 2), max_load = c(NA, 3, NA, 3, NA)
)
disruptions <- data.frame(
  disruption_id = c("ADV_CUTOFF", "PARTNER_A_OUT", "PARTNER_A_OUT", "PARTNER_A_OUT", "PARTNER_A_OUT", "CORRELATED", "CORRELATED", "CORRELATED", "TRUSTED_GOES_OUT"),
  capability_id = c("*", "*", "*", "SYN_MAG", "*", "*", "*", "*", "SYN_GOES"),
  source_class = c("adversary", "partner", "sourcing:PARTNER_A", "joint:PARTNER_A", "adversary", "adversary", "partner:PARTNER_B", "joint:PARTNER_B", "partner"),
  survival = c(0, 0.5, 0, 0.5, 0, 0, 0.2, 0.2, 0),
  note = c("adversary-controlled supply cut off", "major trusted supplier disrupted (with adversary cutoff)", "", "", "",
           "adversary cutoff that also hits partner B's adversary-sourced precursors", "", "", "trusted electrical steel supplier offline")
)
compacts <- data.frame(
  compact_id = c("C_MAG_A", "C_GRA_B"), partner_country = c("PARTNER_A", "PARTNER_B"),
  members = c("MAG_JOINT_A", "GRA_JOINT_B;GRA_OFFTAKE_B"),
  coordination_cost_pv = c(20, 60), coordination_fiscal_annual = c(2, 5), partner_outside_pv = c(150, 250),
  note = c("demand aggregation + co-financing; reciprocal: none beyond co-investment",
           "joint venture + reciprocal US purchase commitment at a premium")
)

tabs <- list(capabilities = capabilities, interventions = interventions, interactions = interactions, prerequisites = prerequisites,
             gateways = gateways, resources = resources, resource_use = resource_use, institutions = institutions,
             disruptions = disruptions, compacts = compacts)
probs <- pm_validate(pm_coerce(tabs))
if (nrow(probs)) { print(probs); stop("synthetic dataset fails validation") }
for (n in names(tabs)) utils::write.csv(tabs[[n]], file.path(out_dir, paste0(n, ".csv")), row.names = FALSE, na = "")
cat("Wrote", length(tabs), "synthetic tables to", out_dir, "\n")
