# NEIS integration, step 3: the US battery assessment. Reads the links (step 1) and the solved portfolios (step 2), and answers
# with tables; it runs no optimisation and changes no input.
# Writes outputs/neis_integration/usa_batteries/assessment/:
#   chain_assessment      one row per step: need, US base, coverage without policy, cost gap, durability, legal route, what gets built
#   competitiveness       plant tests by price basis and learning case; competitiveness_range = best and worst reading
#   taper                 support still needed for the 1st, 4th and 8th plant
#   built_plants          US plants each portfolio pays for, and what they do after support ends
#   objectives            five objectives per run; home_vs_allied = the same coverage with and without allied purchases
#   baseline_vs_induced   supply by step: without new policy, added by policy
#   matching, matching_supply   policy-to-investment matrix; reforms = what each instrument still needs
#   evidence_gaps         register, with the tested effect where a case tests it
#   vs_11afa2d9           what changed since PAM commit 11afa2d9 and why
#   facts.json            the numbers quoted in the write-up
# Usage: Rscript scripts/neis_integration/03_assess.R
fa <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]); source(file.path(dirname(fa), "_common.R")); ni_source_all()
A <- function(f) ni_out("assessment", f); L <- function(f) ni_csv(ni_out("links", f)); R <- function(f) ni_csv(ni_out("portfolios", f)); M <- function(f) ni_csv(ni_path("docs/portfolio/pam_battery_memo/data", f)); FT <- function(f) ni_csv(ni_out("pam_faults", f))
chain <- ni_yaml(ni_cfg(ni_case_dir, "chain.yml")); prm <- ni_yaml(ni_cfg(ni_case_dir, "parameters.yml")); ins <- ni_yaml(ni_cfg(ni_case_dir, "instruments.yml")); pc <- ni_yaml(ni_cfg(ni_case_dir, "portfolios.yml")); gaps <- ni_yaml(ni_cfg(ni_case_dir, "evidence_gaps.yml"))$gaps
bc <- ni_yaml(ni_path("config/portfolio/pilot_us/battery_chain.yml")); gp <- ni_yaml(ni_path("config/portfolio/pilot_us/graphite_plants.yml")); iv <- ni_csv(ni_path("config/portfolio/pilot_battery_chain/interventions.csv"))
man <- ni_json(ni_out("links", "manifest.json")); rm <- ni_json(ni_out("portfolios", "run_manifest.json"))
if (!identical(man$inputs_id, rm$inputs_id)) stop("the solved portfolios used other inputs (", rm$inputs_id, ") than the current links (", man$inputs_id, "): run 02_run_portfolios.R")
cl <- L("capability_links.csv"); ub <- L("us_base.csv"); il <- L("instrument_links.csv"); rq <- L("requirement_links.csv"); sl <- L("supply_ladder.csv")
pt <- ni_csv(ni_path("data/neis_integration/snapshots/us_patent_share_by_step.csv")); runs <- R("runs.csv"); st <- R("stages.csv"); pj <- R("projects.csv"); if (any(runs$status != "optimal")) stop("unsolved runs: ", paste(runs$case, runs$portfolio)[runs$status != "optimal"])
ids <- names(chain$capabilities); lab <- vapply(chain$capabilities, function(x) x$label, character(1)); plants <- ni_plants(chain, bc, gp)
c0 <- st[st$case == "central" & st$portfolio == "no_new_money", ]; dem <- stats::setNames(as.list(c0$demand), c0$pam_capability); running <- stats::setNames(as.list(ub$plants_running), ub$pam_capability)

# competitiveness: untariffed prices, and prices under today's duties (inputs dearer too)
dp <- pm_trade_prices(bc$trade, "current", bc$intensity); up <- attr(dp, "upstream"); k <- names(dp)
bases <- list(untariffed = list(), duties = stats::setNames(lapply(k, function(s) list(price = dp[[s]], input = up[[s]])), k))
comp <- ni_competitiveness(plants, prm$learning_cases, bases, dem, running); rng <- ni_across_cases(comp); tap <- ni_taper(comp)
ni_write(comp, A("competitiveness.csv")); ni_write(rng, A("competitiveness_range.csv")); ni_write(tap, A("taper.csv"))

# what each portfolio builds, tested with the learning case the run itself used
prog <- unlist(lapply(chain$capabilities, function(x) stats::setNames(unlist(x$plants), sub("_CFD$", "", unlist(x$programmes)))), use.names = FALSE); names(prog) <- unlist(lapply(chain$capabilities, function(x) sub("_CFD$", "", unlist(x$programmes))))
built <- do.call(rbind, lapply(unique(pj$case), function(cs) ni_built_plants(pj[pj$case == cs, ], plants, prog, prm$learning_cases[[pc$cases[[cs]]$learning]]))); ni_write(built, A("built_plants.csv"))
new_steps <- ub$pam_capability[ub$plants_running == 0]
seg <- bc$segments; y <- 2028:2042; g <- function(yr) seg$ev$gwh[[yr]]$central + seg$storage$gwh[[yr]]$central
kwh <- sum(stats::approx(c(2030, 2035), c(g("2030"), g("2035")), y, rule = 2)$y * 1.03^-(y - 2027))   # $m per GWh = $ per kWh
vt <- pc$value_test; obj <- ni_objectives(runs, built, new_steps, kwh, vt$protection_years, vt$discount, vt$base_year); obj$label <- vapply(obj$portfolio, function(p) pc$portfolios[[p]]$label, character(1)); obj$case_label <- vapply(obj$case, function(p) pc$cases[[p]]$label, character(1))
i <- obj$case == "central" & !grepl("existing", obj$portfolio); obj$not_beaten_on_all <- NA
obj$not_beaten_on_all[i] <- ni_not_dominated(obj[i, ], c("security_cells_kept", "security_ev_output_protected", "capability_us_plants", "capability_new_step_plants"), c("fiscal_pv", "resource_pv")); ni_write(obj, A("objectives.csv"))
hva <- ni_home_vs_allied(obj); ni_write(hva, A("home_vs_allied.csv"))

bi <- do.call(rbind, lapply(split(st, list(st$case, st$portfolio), drop = TRUE), function(d) data.frame(case = d$case, portfolio = d$portfolio, pam_capability = d$pam_capability, demand = d$demand, supply_without_policy = d$supply_no_policy,
  supply_with_policy = d$trusted_supply, coverage = d$coverage))); b1 <- stats::aggregate(cbind(capacity, capacity_additional) ~ case + portfolio + pam_capability, pj[pj$us_offers > 0, ], sum)
m <- match(paste(bi$case, bi$portfolio, bi$pam_capability), paste(b1$case, b1$portfolio, b1$pam_capability)); bi$us_capacity_built <- ifelse(is.na(m), 0, b1$capacity[m]); bi$us_capacity_induced <- ifelse(is.na(m), 0, b1$capacity_additional[m]); ni_write(bi, A("baseline_vs_induced.csv"))

# policy-to-investment matching
ms <- M("economics_minimum_support.csv"); la <- M("economics_layers.csv"); pn <- list("Lithium chemicals" = "US_LI_CHEM", "NMC precursor (pCAM)" = "US_PCAM", "NMC cathode" = "US_CAM_NMC", "LFP cathode" = "US_CAM_LFP", "Anode graphite, natural" = "US_GRAPHITE", "Anode graphite, synthetic" = "US_GRAPHITE", "NMC cells" = "US_CELLS_NMC", "LFP cells" = "US_CELLS_LFP")
law <- pc$existing_law; lx <- ni_existing_law_inputs(law)$chain; terms <- list(years = law$contract_years, credit_rate = lx$credit_rate, loan = list(debt_share = lx[["packages.loan_eam.debt_share"]], public_loan_rate = lx[["packages.loan_eam.public_loan_rate"]]))
pid <- c("Lithium chemicals" = "lithium_us", "NMC precursor (pCAM)" = "pcam_us", "NMC cathode" = "cathode_us", "LFP cathode" = "cathode_lfp_us", "Anode graphite, natural" = "natural_us", "Anode graphite, synthetic" = "synthetic_us", "NMC cells" = "cells_nmc_us", "LFP cells" = "cells_lfp_us")
ot <- do.call(rbind, lapply(names(pid), function(n) cbind(plant = n, ni_support_on_terms(plants[[pid[[n]]]]$plant, ni_plant_packages(pn[[n]], bc, gp), bc$response, bc$learning, terms)))); ot$setting <- ot$setting / ifelse(grepl("cells", ot$plant), 1e6, 1)
mt <- ni_matching(ms, la, ins, il, pn, ot); ni_write(mt, A("matching.csv")); mts <- ni_matching_supply(iv, il, cl); ni_write(mts, A("matching_supply.csv"))
ref <- il[, c("pam_kind", "label", "pam_status", "legal_finding", "last_signing_year", "contract_years_max", "loan_share_max", "change_needed", "legal_review")]
used <- function(kind) paste(unique(pj$portfolio[pj$case == "central" & (pj$family == kind)]), collapse = ";"); ref$used_by_portfolios <- vapply(ref$pam_kind, used, character(1)); ni_write(ref, A("reforms.csv"))
gr <- ni_gap_register(gaps, runs); ni_write(gr, A("evidence_gaps.csv"))

# since 11afa2d9: the four faults one by one, the timing rule, the strict market test; then this integration's own additions
at <- FT("attribution.csv"); lb <- c(learning = "Cost learning counted once", contract = "Contracts of 15 years, not longer", credit45x = "45X falls on its legal schedule", scoring = "45X scored for the years it is paid")
name <- c(CELLS80_2035 = "Cost of keeping 80% of cells ($m)", CELLS50_2035 = "Cost of keeping half of cells ($m)", B500_2035 = "Cells kept at $500m a year (share)")
v <- do.call(rbind, lapply(names(name), function(s) { d <- at[at$scenario == s, ]; now <- runs[runs$case == "central" & runs$portfolio == c(CELLS80_2035 = "high_cover", CELLS50_2035 = "half_cover", B500_2035 = "mixed")[[s]], ]
  data.frame(result = name[[s]], step = c("Commit 11afa2d9", unname(lb[d$correction]), "Corrected model", "This integration, central case"), value = c(d$all_faults[1], d$effect_average, d$corrected[1], if (s == "B500_2035") now$coverage_cells_min else now$fiscal_pv),
             kind = c("level", rep("change", nrow(d)), "level", "level")) })); ni_write(v, A("vs_11afa2d9.csv"))

# chain assessment
cv <- function(cs, pf, id) st$coverage[st$case == cs & st$portfolio == pf & st$pam_capability == id]; main <- c(US_LI_CHEM = "lithium_us", US_PCAM = "pcam_us", US_CAM_NMC = "cathode_us", US_CAM_LFP = "cathode_lfp_us", US_GRAPHITE = "natural_us", US_CELLS_NMC = "cells_nmc_us", US_CELLS_LFP = "cells_lfp_us")
ca <- do.call(rbind, lapply(ids, function(id) { u <- ub[ub$pam_capability == id, ]; e <- cl[cl$pam_capability == id, ]; x <- function(cs, b = "untariffed") comp[comp$plant == main[[id]] & comp$price_basis == b & comp$learning_case == cs, ]
  w <- rng[rng$plant == main[[id]] & rng$price_basis == "untariffed", ]; f <- il[il$pam_kind == if (grepl("^US_CELLS", id)) "cells" else "materials", ]; q <- rq[rq$pam_capability == id, ]
  bt <- built[built$case == "central" & built$pam_capability == id & built$chance_built > 0.5, ]; pf <- unique(bt$portfolio)
  data.frame(pam_capability = id, label = lab[[id]], choice = e$aib_choice, choice_basis = e$aib_basis, unit = u$unit, demand_2035 = dem[[id]], us_plants_running = u$plants_running, us_capacity_running = u$capacity_running, us_capacity_building = u$capacity_building,
    covered_no_policy = cv("central", "no_new_money", id), covered_no_policy_low_graphite = cv("graphite_low", "no_new_money", id), covered_half = cv("central", "half_cover", id), covered_high = cv("central", "high_cover", id),
    market = x("model_central")$market, full_cost = x("evidence_only")$full_cost_first, running_cost = x("evidence_only")$running_cost_first, gap_share = x("evidence_only")$full_cost_first / x("evidence_only")$market - 1, gap_share_model = x("model_central")$full_cost_first / x("model_central")$market - 1, gap_share_duties = x("evidence_only", "duties")$full_cost_first / x("evidence_only", "duties")$market - 1,
    after_support_evidence = x("evidence_only")$after_support_first, after_support_model = x("model_central")$after_support_first, reading_worst = w$worst, reading_best = w$best,
    us_patent_share = ni_or(pt$us_share_of_inventors_2021_25[pt$pam_capability == id], NA_real_), requirements_essential = sum(q$need == "essential"), requirements = length(unique(q$capability)), legal_finding = f$legal_finding, last_signing_year = f$last_signing_year, built_in = paste(pf, collapse = ";"), stringsAsFactors = FALSE) })); ni_write(ca, A("chain_assessment.csv"))

tc <- ni_csv(ni_path("outputs/portfolio/pilot_us/battery_chain/trade_choice.csv")); tg <- function(r, s, col) tc[[col]][tc$regime == r & tc$scenario == s]
o <- function(p, c = "central") as.list(obj[obj$case == c & obj$portfolio == p, ]); r1 <- function(p, c = "central") as.list(runs[runs$case == c & runs$portfolio == p, ])
facts <- list(inputs_id = man$inputs_id, explorer_release = cl$explorer_release[1], runs = nrow(runs), portfolios = length(pc$portfolios), cases = length(pc$cases), demand_kwh_pv = kwh,
  tariff = list(buyer_cost_pv = tg("current", "CELLS50_2035", "trade_buyer_cost_pv_usd_m"), federal_saving_50 = tg("none", "CELLS50_2035", "fiscal_pv") - tg("current", "CELLS50_2035", "fiscal_pv"), federal_saving_80 = tg("none", "CELLS80_2035", "fiscal_pv") - tg("current", "CELLS80_2035", "fiscal_pv"),
                price_rise_nmc = dp[["cells_nmc"]], price_rise_lfp = dp[["cells_lfp"]]),
  objectives = lapply(split(obj, obj$case), function(d) lapply(split(d, d$portfolio), as.list)))
writeLines(jsonlite::toJSON(facts, auto_unbox = TRUE, pretty = TRUE, digits = 10, na = "null"), A("facts.json"), useBytes = TRUE)
writeLines(jsonlite::toJSON(list(schema = "neis-integration-assessment/0.1.0", inputs_id = man$inputs_id, tables = lapply(list.files(dirname(A("x.csv")), "\\.csv$"), function(f) list(file = f, md5 = ni_md5(A(f))))), auto_unbox = TRUE, pretty = TRUE), A("manifest.json"), useBytes = TRUE)
options(width = 230); print(ca[, c("label", "choice", "us_plants_running", "covered_no_policy", "covered_no_policy_low_graphite", "gap_share", "gap_share_model", "after_support_evidence", "after_support_model", "reading_worst", "reading_best")], digits = 3, row.names = FALSE)
print(obj[obj$case == "central", c("portfolio", "security_cells_kept", "security_ev_output_protected", "capability_us_plants", "capability_new_step_plants", "capability_stand_alone", "capability_keep_running", "capability_stop", "competitive_gap", "affordability_usd_per_kwh", "fiscal_pv", "resource_pv", "investment_induced", "investment_anyway", "odds_fiscal_low", "odds_fiscal_high", "odds_resource_low", "odds_resource_high", "not_beaten_on_all")], digits = 3, row.names = FALSE)
print(hva, digits = 3, row.names = FALSE); print(table(mt$tool, mt$reading)); print(gr[!is.na(gr$tested_case), c("id", "topic", "tested_case", "central_value", "case_value")], row.names = FALSE); print(v, digits = 4, row.names = FALSE)
