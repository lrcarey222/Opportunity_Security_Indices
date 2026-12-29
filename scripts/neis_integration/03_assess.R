# NEIS integration, step 3: the US battery assessment. Reads the links (step 1) and the solved portfolios (step 2), and answers
# with tables; it runs no optimisation and changes no input.
# Writes outputs/neis_integration/usa_batteries/assessment/:
#   chain_assessment      one row per step: need, US base, coverage without policy, cost gap, durability, legal route, what gets built
#   competitiveness       plant tests by price basis and learning case; competitiveness_range = best and worst reading
#   taper                 support still needed for the 1st, 4th and 8th plant
#   built_plants          US plants each portfolio pays for, and what they do after support ends
#   objectives            five objectives per run; home_vs_allied = the same coverage with and without allied purchases
#   baseline_vs_induced   supply by step: without new policy (the same case's no-new-money run), and what each policy tool adds
#   matching, matching_supply   policy-to-investment matrix; reforms = what each instrument still needs
#   law_readings          what existing powers deliver under each reading of what they reach, and with one limit changed at a time
#   stockpile_no_resale   what each portfolio costs if nothing comes back when its stockpile is sold
#   evidence_gaps         register, with the tested effect where a case tests it
#   vs_11afa2d9           what changed since PAM commit 11afa2d9 and why; faults_alone = the faults tested one at a time
#   uncertainty           PAM's 100-draw ranges on the corrected model
#   facts.json            the numbers quoted in the write-up
# Usage: Rscript scripts/neis_integration/03_assess.R
fa <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]); source(file.path(dirname(fa), "_common.R")); ni_source_all()
A <- function(f) ni_out("assessment", f); L <- function(f) ni_csv(ni_out("links", f)); R <- function(f) ni_csv(ni_out("portfolios", f)); M <- function(f) ni_csv(ni_path("docs/portfolio/pam_battery_memo/data", f)); FT <- function(f) ni_csv(ni_out("pam_faults", f))
chain <- ni_yaml(ni_cfg(ni_case_dir, "chain.yml")); prm <- ni_yaml(ni_cfg(ni_case_dir, "parameters.yml")); ins <- ni_yaml(ni_cfg(ni_case_dir, "instruments.yml")); pc <- ni_yaml(ni_cfg(ni_case_dir, "portfolios.yml")); gaps <- ni_yaml(ni_cfg(ni_case_dir, "evidence_gaps.yml"))$gaps
bc <- ni_yaml(ni_path("config/portfolio/pilot_us/battery_chain.yml")); gp <- ni_yaml(ni_path("config/portfolio/pilot_us/graphite_plants.yml")); iv <- ni_csv(ni_path("config/portfolio/pilot_battery_chain/interventions.csv"))
man <- ni_require_inputs(); rm <- ni_json(ni_out("portfolios", "run_manifest.json"))
if (!identical(man$inputs_id, rm$inputs_id)) stop("the solved portfolios used other inputs (", rm$inputs_id, ") than the current links (", man$inputs_id, "): run 02_run_portfolios.R")
ni_require_fresh(rm, ni_out("portfolios"), "02_run_portfolios.R"); ni_require_fresh(ni_json(FP <- ni_out("pam_faults", "manifest.json")), dirname(FP), "05_pam_fault_decomposition.R")
cl <- L("capability_links.csv"); ub <- L("us_base.csv"); il <- L("instrument_links.csv"); rq <- L("requirement_links.csv"); sl <- L("supply_ladder.csv")
pt <- ni_csv(ni_path("data/neis_integration/snapshots/us_patent_share_by_step.csv")); runs <- R("runs.csv"); st <- R("stages.csv"); pj <- R("projects.csv")
law_case <- vapply(runs$case, function(k) !is.null(pc$cases[[k]]$law), logical(1)); bad <- runs$status != "optimal" & !(law_case & runs$status == "infeasible")   # a reading of the law may put a target out of reach; nothing else may fail
if (any(bad)) stop("unsolved runs: ", paste(paste(runs$case, runs$portfolio)[bad], collapse = ", "))
ids <- names(chain$capabilities); lab <- vapply(chain$capabilities, function(x) x$label, character(1)); plants <- ni_plants(chain, bc, gp)
c0 <- st[st$case == "central" & st$portfolio == "no_new_money", ]; dem <- stats::setNames(as.list(c0$demand), c0$pam_capability); running <- stats::setNames(as.list(ub$plants_running), ub$pam_capability); us35 <- ni_us_supply_2035(bc$baseline$central, dem)

# competitiveness: untariffed prices, and prices under today's duties (inputs dearer too)
dp <- pm_trade_prices(bc$trade, "current", bc$intensity); up <- attr(dp, "upstream"); k <- names(dp)
bases <- list(untariffed = list(), duties = stats::setNames(lapply(k, function(s) list(price = dp[[s]], input = up[[s]])), k))
comp <- ni_competitiveness(plants, prm$learning_cases, bases, dem, us35, running); rng <- ni_across_cases(comp); tap <- ni_taper(comp)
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
hva <- ni_home_vs_allied(obj); ni_write(hva, A("home_vs_allied.csv")); ni_write(ni_stockpile_no_resale(pj, iv, obj, vt$discount, vt$base_year), A("stockpile_no_resale.csv"))

bi <- ni_baseline_vs_induced(st, pj); ni_write(bi, A("baseline_vs_induced.csv"))

# policy-to-investment matching
ms <- M("economics_minimum_support.csv"); la <- M("economics_layers.csv"); pn <- list("Lithium chemicals" = "US_LI_CHEM", "NMC precursor (pCAM)" = "US_PCAM", "NMC cathode" = "US_CAM_NMC", "LFP cathode" = "US_CAM_LFP", "Anode graphite, natural" = "US_GRAPHITE", "Anode graphite, synthetic" = "US_GRAPHITE", "NMC cells" = "US_CELLS_NMC", "LFP cells" = "US_CELLS_LFP")
law <- pc$existing_law; lx <- ni_existing_law_inputs(utils::modifyList(law, list(federal_loan_share = law$matching_loan_share)))$chain; terms <- list(years = law$contract_years, credit_rate = lx$credit_rate, loan = list(debt_share = lx[["packages.loan_eam.debt_share"]], public_loan_rate = lx[["packages.loan_eam.public_loan_rate"]]))
pid <- c("Lithium chemicals" = "lithium_us", "NMC precursor (pCAM)" = "pcam_us", "NMC cathode" = "cathode_us", "LFP cathode" = "cathode_lfp_us", "Anode graphite, natural" = "natural_us", "Anode graphite, synthetic" = "synthetic_us", "NMC cells" = "cells_nmc_us", "LFP cells" = "cells_lfp_us")
on <- function(tm) { d <- do.call(rbind, lapply(names(pid), function(n) { p <- plants[[pid[[n]]]]$plant; cbind(plant = n, ni_support_on_terms(p, ni_plant_packages(pn[[n]], bc, gp), bc$response, bc$learning, tm(p))) })); d$setting <- d$setting / ifelse(grepl("cells", d$plant), 1e6, 1); d }
ot <- on(function(p) terms); os <- on(function(p) utils::modifyList(terms, list(years = law$contract_years - p$build_years)))   # os: the ten years counted from signing, so building time uses some of them up
pt_terms <- on(function(p) list(years = 15, credit_rate = bc$credit_rate)); z <- ni_check_support(ms, pt_terms); if (nrow(z)) { print(z); stop("stored PAM results are stale") }; lc <- pt_terms[pt_terms$tool == "loan_only", ]; loan_cost <- stats::setNames(as.list(lc$cost_new_m), lc$plant)
mt <- ni_matching(ms, la, ins, il, pn, ot, loan_cost = loan_cost, plant_ids = pid)
k <- match(paste(mt$plant, mt$tool), paste(os$plant, os$tool)); mt$setting_clock_from_signing <- os$setting[k]; mt$federal_cost_clock_from_signing_m <- os$cost_new_m[k]
ni_write(mt, A("matching.csv")); mts <- ni_matching_supply(iv, il, cl); ni_write(mts, A("matching_supply.csv"))
ref <- il[, c("pam_kind", "label", "pam_status", "legal_finding", "power_end", "money_end", "last_signing_year", "contract_years_max", "loan_share_max", "change_needed", "legal_review")]
lr <- ni_law_table(runs, obj, pc); ni_write(lr, A("law_readings.csv"))
used <- function(kind) paste(unique(pj$portfolio[pj$case == "central" & (pj$family == kind)]), collapse = ";"); ref$used_by_portfolios <- vapply(ref$pam_kind, used, character(1)); ni_write(ref, A("reforms.csv"))
gr <- ni_gap_register(gaps, runs); ni_write(gr, A("evidence_gaps.csv"))

# since 11afa2d9: the four faults one by one, the timing rule, the strict market test; then this integration's own additions
at <- FT("attribution.csv"); lb <- c(learning = "Learning in large programs counted once", contract = "Contracts of 15 years, not longer", credit45x = "45X falls on its legal schedule", scoring = "45X scored for the years it is paid", precursor = "Partner precursor counted once", stockpile = "Stockpile resale counted when it comes", allied = "Allied iron phosphate and crisis delivery counted, cathode plant limit removed")
name <- c(CELLS80_2035 = "Cost of keeping 80% of cells ($m)", CELLS50_2035 = "Cost of keeping half of cells ($m)", B500_2035 = "Cells kept at $500m a year (share)")
v <- do.call(rbind, lapply(names(name), function(s) { d <- at[at$scenario == s, ]; now <- runs[runs$case == "central" & runs$portfolio == c(CELLS80_2035 = "high_cover", CELLS50_2035 = "half_cover", B500_2035 = "mixed")[[s]], ]
  data.frame(result = name[[s]], step = c("Commit 11afa2d9", unname(lb[d$correction]), "Corrected model", "This integration, central case"), value = c(d$all_faults[1], d$effect_average, d$corrected[1], if (s == "B500_2035") now$coverage_cells_min else now$fiscal_pv),
             kind = c("level", rep("change", nrow(d)), "level", "level")) })); ni_write(v, A("vs_11afa2d9.csv"))
fm <- FT("market.csv"); ft <- FT("timing.csv"); fa2 <- rbind(   # each changed on the corrected model with everything else left as it is
  data.frame(fault = "Plants a better tax credit builds on its own", scenario = "80% of cells, ten-year 45X", metric = "direct federal bill ($m)", as_at_11afa2d9 = fm$fiscal_pv[fm$old_rule & fm$scenario == "CELLS80_2035"], corrected = fm$fiscal_pv[!fm$old_rule & fm$scenario == "CELLS80_2035"]),
  data.frame(fault = "Year in which protection starts", scenario = "worth its cost at 5% odds", metric = "federal cost ($m)", as_at_11afa2d9 = ft$fiscal_pv[ft$old_rule & ft$state == "corrected"], corrected = ft$fiscal_pv[!ft$old_rule & ft$state == "corrected"]),
  data.frame(fault = "Year in which protection starts", scenario = "worth its cost at 5% odds", metric = "cells kept (share)", as_at_11afa2d9 = ft$coverage_min[ft$old_rule & ft$state == "corrected"], corrected = ft$coverage_min[!ft$old_rule & ft$state == "corrected"])); ni_write(fa2, A("faults_alone.csv"))
un <- ni_csv(ni_path("outputs/portfolio/pilot_us/battery_chain/uncertainty_summary.csv")); un <- un[un$regime == "none" & un$metric == "fiscal_pv" & un$scenario %in% c("CELLS50_2035", "CELLS80_2035"), ]; ni_write(un, A("uncertainty.csv"))

# chain assessment
cv <- function(cs, pf, id) st$coverage[st$case == cs & st$portfolio == pf & st$pam_capability == id]; main <- c(US_LI_CHEM = "lithium_us", US_PCAM = "pcam_us", US_CAM_NMC = "cathode_us", US_CAM_LFP = "cathode_lfp_us", US_GRAPHITE = "natural_us", US_CELLS_NMC = "cells_nmc_us", US_CELLS_LFP = "cells_lfp_us")
ca <- do.call(rbind, lapply(ids, function(id) { u <- ub[ub$pam_capability == id, ]; e <- cl[cl$pam_capability == id, ]; x <- function(cs, b = "untariffed") comp[comp$plant == main[[id]] & comp$price_basis == b & comp$learning_case == cs, ]
  w <- rng[rng$plant == main[[id]] & rng$price_basis == "untariffed", ]; f <- il[il$pam_kind == if (grepl("^US_CELLS", id)) "cells" else "materials", ]; q <- rq[rq$pam_capability == id, ]
  bt <- built[built$case == "central" & built$pam_capability == id & built$chance_built > 0.5, ]; pf <- unique(bt$portfolio)
  data.frame(pam_capability = id, label = lab[[id]], choice = e$aib_choice, choice_basis = e$aib_basis, unit = u$unit, demand_2035 = dem[[id]], us_plants_running = u$plants_running, us_capacity_running = u$capacity_running, us_capacity_building = u$capacity_building,
    covered_no_policy = cv("central", "no_new_money", id), covered_no_policy_low_graphite = cv("graphite_low", "no_new_money", id), covered_half = cv("central", "half_cover", id), covered_high = cv("central", "high_cover", id),
    us_supply_counted_2035 = us35[[id]], room_new_us_plants = x("evidence_only")$us_room_new_plants, chance_running_cost_covered = x("evidence_only")$chance_running_first,
    market = x("model_central")$market, full_cost = x("evidence_only")$full_cost_first, running_cost = x("evidence_only")$running_cost_first, gap_share = x("evidence_only")$full_cost_first / x("evidence_only")$market - 1, gap_share_model = x("model_central")$full_cost_first / x("model_central")$market - 1, gap_share_duties = x("evidence_only", "duties")$full_cost_first / x("evidence_only", "duties")$market - 1,
    after_support_evidence = x("evidence_only")$after_support_first, after_support_model = x("model_central")$after_support_first, reading_worst = w$worst, reading_best = w$best,
    us_patent_share = ni_or(pt$us_share_of_inventors_2021_25[pt$pam_capability == id], NA_real_), requirements_essential = sum(q$need == "essential"), requirements = length(unique(q$capability)), legal_finding = f$legal_finding, last_signing_year = f$last_signing_year, built_in = paste(pf, collapse = ";"), stringsAsFactors = FALSE) })); ni_write(ca, A("chain_assessment.csv"))

tc <- ni_csv(ni_path("outputs/portfolio/pilot_us/battery_chain/trade_choice.csv")); tg <- function(r, s, col) tc[[col]][tc$regime == r & tc$scenario == s]
o <- function(p, c = "central") as.list(obj[obj$case == c & obj$portfolio == p, ]); r1 <- function(p, c = "central") as.list(runs[runs$case == c & runs$portfolio == p, ])
facts <- list(inputs_id = man$inputs_id, explorer_release = cl$explorer_release[1], runs = nrow(runs), portfolios = length(pc$portfolios), cases = length(pc$cases), demand_kwh_pv = kwh,
  tariff = list(buyer_cost_pv = tg("current", "CELLS50_2035", "trade_buyer_cost_pv_usd_m"), federal_cost_50 = tg("current", "CELLS50_2035", "fiscal_pv"), federal_cost_80 = tg("current", "CELLS80_2035", "fiscal_pv"), federal_saving_50 = r1("half_cover")$fiscal_pv - tg("current", "CELLS50_2035", "fiscal_pv"), federal_saving_80 = r1("high_cover")$fiscal_pv - tg("current", "CELLS80_2035", "fiscal_pv"),   # both sides at demand under today's duties
                gwh_lost_2035 = tg("current", "CELLS50_2035", "trade_gwh_lost_2035"),
                price_rise_nmc = dp[["cells_nmc"]], price_rise_lfp = dp[["cells_lfp"]]),
  car_output = list(total_usd_m = r1("car_output")$ev_value_lost / ni_yaml(ni_path("config/portfolio/scenarios_pilot_battery_chain.yml"))$scenarios$EVLOSS30_2035$objective$epsilon$vehicle_loss_max_share, lost_no_policy_usd_m = r1("no_new_money")$ev_value_lost),   # the cap binds, so the total follows from it
  law = list(contract_years = law$contract_years, matching_loan_share = law$matching_loan_share), value = list(cutoff_odds = pc$value_test$pam_cutoff_odds, car_value_used = pc$value_test$car_value_usd$used, car_value_low = pc$value_test$car_value_usd$low),
  objectives = lapply(split(obj, obj$case), function(d) lapply(split(d, d$portfolio), as.list)))
writeLines(jsonlite::toJSON(facts, auto_unbox = TRUE, pretty = TRUE, digits = 10, na = "null"), A("facts.json"), useBytes = TRUE)
O <- file.path("outputs/neis_integration", ni_case_dir); used_here <- c(file.path(O, c("links/manifest.json", "portfolios/run_manifest.json", "pam_faults/manifest.json")), file.path("config/neis_integration", ni_case_dir, "evidence_gaps.yml"),
  "config/portfolio/pilot_battery_chain/interventions.csv", "config/portfolio/scenarios_pilot_battery_chain.yml", file.path("R/neis_integration", setdiff(sort(list.files(ni_path("R/neis_integration"), "\\.R$"), method = "radix"), "ni_feedback.R")), "scripts/neis_integration/03_assess.R")
writeLines(jsonlite::toJSON(list(schema = "neis-integration-assessment/0.2.0", inputs_id = man$inputs_id, made_from = ni_hash_made_from(used_here),
  tables = ni_table_hashes(dirname(A("x.csv")), setdiff(list.files(dirname(A("x.csv")), "\\.(csv|json)$"), "manifest.json"))), auto_unbox = TRUE, pretty = TRUE), A("manifest.json"), useBytes = TRUE)
options(width = 230); print(ca[, c("label", "choice", "us_plants_running", "covered_no_policy", "covered_no_policy_low_graphite", "gap_share", "gap_share_model", "after_support_evidence", "after_support_model", "reading_worst", "reading_best")], digits = 3, row.names = FALSE)
print(obj[obj$case == "central", c("portfolio", "security_cells_kept", "security_ev_output_protected", "capability_us_plants", "capability_new_step_plants", "capability_stand_alone", "capability_keep_running", "capability_stop", "competitive_gap", "affordability_usd_per_kwh", "fiscal_pv", "resource_pv", "investment_induced", "investment_anyway", "odds_fiscal_low", "odds_fiscal_high", "odds_resource_low", "odds_resource_high", "not_beaten_on_all")], digits = 3, row.names = FALSE)
print(hva, digits = 3, row.names = FALSE); print(lr[, c("case", "portfolio", "status", "cells_kept", "fiscal_pv")], digits = 4, row.names = FALSE); print(fa2, digits = 4, row.names = FALSE)
print(table(mt$tool, mt$reading)); print(gr[!is.na(gr$tested_case), c("id", "topic", "tested_from", "tested_case", "from_value", "case_value")], row.names = FALSE); print(v, digits = 4, row.names = FALSE)
