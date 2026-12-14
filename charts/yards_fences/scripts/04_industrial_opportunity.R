# Figure 4: Strategic Industrial Value versus US Competitive Position (IO). Run from the worktree root:
#   YF_SKIP_PDF=1 Rscript charts/yards_fences/scripts/04_industrial_opportunity.R
# Writes fig04a (comprehensive), fig04b (curated), fig04c (SIV decomposition) on both grounds, their data, meta,
# data/processed/fig04_usa_nodes.csv (every US producing-stage node with its role in the figure) and notes/fig04.md.

fa <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]), winslash = "/")) else "charts/yards_fences/scripts"
source(file.path(here, "lib_render.R"))
source(yf_path("R", "fig04_industrial_opportunity.R"))
yf_figure("fig04")

# ---- inputs ----------------------------------------------------------------------------------------------------------
tbl <- yf_rds("posture_outputs", "strategic_position_tbl.rds")
cfg <- yaml::read_yaml(yf_in("repo", "config", "strategic_position.yml"))
th <- fig04_thresholds(cfg$decision_framework)
pos_first <- isTRUE(cfg$decision_framework$large_yard$position_first %||% TRUE)

d <- fig04_prep(tbl, "USA")
stopifnot(nrow(d) == 55, !anyDuplicated(d$node))

# ---- QC --------------------------------------------------------------------------------------------------------------
qc <- character()
bad <- fig04_rule_check(d, pos_first)
if (nrow(bad)) stop("Stored choice disagrees with the canonical rule for: ", paste(bad$node, collapse = ", "))
qc <- c(qc, sprintf("Stored strategic_choice reproduced by the canonical rule (decision_engine.R sp_choice_rule) from the stored need_high, prize_high, cp_high, pathway_credible and large_yard_case on all %d assessed non-Secure US producing nodes.",
                    sum(!d$strategic_choice %in% c("secure", "not_assessed"))))
# thresholds in config agree with the run: prize_high == SIV >= prize and not capped; capped rows sit at the cap
ph <- !is.na(d$strategic_industrial_value) & d$strategic_industrial_value >= th$prize & !d$capped
chk <- d$strategic_choice != "not_assessed"
stopifnot(all(ph[chk] == (d$prize_high[chk] %in% TRUE)))
stopifnot(all(abs(d$strategic_industrial_value[d$capped & d$siv_score >= th$score] - th$cap) < 1e-9))
qc <- c(qc, sprintf("Config thresholds (prize %.2f, Competitive Position %.2f among contenders, score bar %.4f, cap %.2f) reproduce the stored prize_high on every assessed node and the capped value on every capped node above the score bar.",
                    th$prize, th$cp, th$score, th$cap))
# SIV score = equal-weight mean of the three families on every row
w <- th$weights[c("market", "commons", "option")] / sum(th$weights[c("market", "commons", "option")])
recon <- w[["market"]] * d$siv_market + w[["commons"]] * d$siv_commons + w[["option"]] * d$siv_option
stopifnot(max(abs(recon - d$siv_score), na.rm = TRUE) < 1e-9)
qc <- c(qc, "siv_score equals the weighted mean of siv_market, siv_commons and siv_option (weights from config) on every US producing node to 1e-9, so the fig04c segments sum exactly to the plotted score.")
# world exports: the implied benchmark denominator matches the sum over reporters of the same node
wsum <- stats::aggregate(trade_benchmark_exports ~ tech + supply_chain, data = as.data.frame(tbl[tbl$supply_chain %in% FIG04_PRODUCING, c("tech", "supply_chain", "trade_benchmark_exports")]),
                         FUN = function(x) sum(x, na.rm = TRUE))
wsum$node <- paste(wsum$tech, wsum$supply_chain, sep = " | ")
rat <- d$world_exports_usd / wsum$trade_benchmark_exports[match(d$node, wsum$node)]
qc <- c(qc, sprintf("Bubble size (US benchmark exports / US benchmark world share) checked against the sum of trade_benchmark_exports over every economy in the node: median ratio %.3f, range %.2f-%.2f over the plotted clean-technology nodes (the benchmark excludes re-export hubs from the denominator; the table keeps them, hence small gaps).",
                    stats::median(rat[d$role %in% c("plotted", "no_position")], na.rm = TRUE),
                    min(rat[d$role %in% c("plotted", "no_position")], na.rm = TRUE), max(rat[d$role %in% c("plotted", "no_position")], na.rm = TRUE)))

utils::write.csv(d[, setdiff(names(d), "yard_children")], yf_processed("fig04_usa_nodes.csv"), row.names = FALSE, na = "")

vintage <- "OSI canonical posture run (supply-depth rebuild, main c1bbb369, 2026-12-05): 2024 trade, 2022-24 trade benchmark, IEA WEO 2025 STEPS demand growth, curated node attributes (data/reference/posture_node_attributes.csv)"
src <- "Source: NEIS Center analysis of the Opportunity & Security Indices strategic position run (Dec 2026): Competitive Position, Strategic Industrial Value (IEA WEO 2025, Clean Investment Monitor, curated node attributes) and UN Comtrade 2022-24 benchmark exports."

# ---- the observations --------------------------------------------------------------------------------------------------
main <- d[d$role %in% c("plotted", "no_position", "not_assessed_cp"), , drop = FALSE]
n_pl <- sum(main$role %in% c("plotted", "no_position"))
n_na <- sum(main$role == "not_assessed_cp")
cnt <- table(factor(main$strategic_choice[main$role %in% c("plotted", "no_position")], levels = FIG04_CHOICE_ORDER))
man <- main[main$role %in% c("plotted", "no_position") & main$supply_chain %in% c("Components", "Assembly"), ]
message(sprintf("Version A: %d assessed nodes (+%d not assessed); choices: %s", n_pl, n_na, paste(names(cnt), cnt, collapse = ", ")))

common_notes <- c(
  sprintf("Note: Each bubble is a US technology x supply-chain-stage node (clean-energy technologies; Deployment & Use and coal, oil and gas excluded, see methodology). Dashed lines are two of the rule's thresholds, not quadrant boundaries: the choice also reads supply-chain need (%.2f), a credible-pathway test, the large-yard case, a market-only cap on the value (%.2f), contender status and a capability floor. Secure is a security override decided before value and position.", th$need, th$cap),
  "Bubble area: world exports of the node's HS6 basket, 2022-24 average (a trade proxy for market size; baskets are broad and overlap across technologies). Orange ring: the stage itself is not Secure but contains a Secure component layer (small yard inside a larger one).")

# ---- fig04a: comprehensive ------------------------------------------------------------------------------------------------
lab_a <- main$node[main$role %in% c("plotted", "no_position") & (main$strategic_choice != "preserve" | main$node %in% "Batteries | Assembly")]
# hand-placed labels (data units: x = contender percentile, y = value; hj = hjust)
lpos <- function(...) { a <- list(...); data.frame(node = names(a), lx = vapply(a, `[`, 0, 1), ly = vapply(a, `[`, 0, 2),
                                                   hj = vapply(a, `[`, 0, 3), stringsAsFactors = FALSE) }
pos_a <- lpos(`Batteries | Assembly` = c(0.89, 0.871, 1), `Electric Vehicles | Refining` = c(0.68, 0.725, 0.5),
              `Batteries | Refining` = c(0.31, 0.722, 0.5), `Nuclear | Refining` = c(0.5, 0.665, 0.5),
              `Batteries | Recovery` = c(-0.195, 0.70, 0), `Batteries | Extraction` = c(0.06, 0.62, 0),
              `Wind | Refining` = c(0.5, 0.57, 0.5), `Electric Vehicles | Extraction` = c(0.62, 0.618, 0.5),
              `Electric Grid | Refining` = c(0.02, 0.515, 0), `Solar | Refining` = c(0.655, 0.532, 1),
              `Solar | Components` = c(1.05, 0.55, 1), `Electric Grid | Extraction` = c(0.28, 0.465, 0),
              `Nuclear | Extraction` = c(0.33, 0.42, 0), `Solar | Extraction` = c(0.11, 0.38, 0))
n_cluster <- sum(main$role == "plotted" & main$strategic_choice == "preserve")
call_a <- list(x = 0.36, y = 0.80, hjust = 0, seg = c(0.84, 0.79, 0.89, 0.757),
               label = sprintf("%d Preserve nodes: components and assembly in
batteries, EVs, wind, grid and nuclear, and
solar assembly", n_cluster))
hl_a <- sprintf("%s of %s US clean-tech manufacturing nodes are Preserve; Catch Up, Partner and Secure sit in minerals, refining and recycling",
                tools::toTitleCase(c("zero","one","two","three","four","five","six","seven","eight","nine","ten","eleven","twelve")[sum(man$strategic_choice == "preserve") + 1]),
                c("zero","one","two","three","four","five","six","seven","eight","nine","ten","eleven","twelve","thirteen","fourteen","fifteen","sixteen")[nrow(man) + 1])
yf_render("fig04a_value_vs_position", "fig04", function() {
  fig04_scatter(main, lab_a, th, YF_INK, YF_GROUND, family = FAM, label_pt = 6.8, max_size = 11, pos = pos_a, callout = call_a, size_breaks = c(1e10, 1e11, 5e11))
}, body_h = 4.5,
title = hl_a,
subtitle = sprintf("US Strategic Industrial Value (the prize) against Competitive Position among each node's contenders; %d assessed clean-energy producing-stage nodes, %d not assessed (hollow)", n_pl, n_na),
notes = c(common_notes[1], paste(common_notes[2], "Hollow grey: not assessed (supply-chain need not measured: geothermal, green hydrogen, wind extraction). Recovery & recycling nodes other than batteries have no position measure and no need score and are not shown.")),
source = src, data = main[, c("node", "tech", "supply_chain", "role", "strategic_choice", "cp_contender_pct", "cp_is_contender", "cp_high",
                              "strategic_industrial_value", "siv_cap", "prize_high", "supply_chain_need", "need_high", "pathway_credible",
                              "large_yard_case", "world_exports_usd", "secure_layers", "label")],
meta = list(headline = hl_a, version = "A (comprehensive)",
            caption = "Every assessed US clean-energy producing-stage node by Competitive Position among contenders and Strategic Industrial Value; colour and shape give the stored strategic choice.",
            finding = sprintf("%d of %d assessed US clean-energy component and assembly nodes are Preserve, each in the top quarter of contenders and above the prize bar; the exception (solar components) is also top quarter but its value is capped as market-only. Catch Up, Partner and Secure sit in minerals, refining and recycling, where position is weaker and need is mostly high.",
                              sum(man$strategic_choice == "preserve"), nrow(man)),
            caveats = c("Thresholds drawn as reference lines; choices also depend on need, pathway, large-yard case, cap, contender status and capability floor.",
                        "Competitive Position is a cross-country percentile among contenders of broad HS6-based and capacity evidence; it does not isolate the strategically sensitive product inside a node (e.g. PV modules within Solar Assembly).",
                        "Industrial-commons and future-option families are curated ordinal attributes, not measured spillovers.",
                        "Bubble size is world exports of an overlapping HS6 basket, not a market-size estimate."),
            vintage = vintage, status = "Requires targeted validation", placement = "Medium yard (appendix or online companion to Version B)"))

# ---- fig04b: curated ---------------------------------------------------------------------------------------------------
cur <- c("Batteries | Assembly", "Electric Vehicles | Components", "Wind | Components", "Electric Grid | Components",
         "Nuclear | Assembly", "Solar | Assembly",
         "Nuclear | Refining", "Batteries | Recovery",
         "Batteries | Extraction", "Electric Vehicles | Extraction", "Wind | Refining",
         "Batteries | Refining", "Electric Vehicles | Refining",
         "Solar | Components", "Electric Grid | Refining", "Solar | Refining", "Nuclear | Extraction")
stopifnot(all(cur %in% main$node), length(cur) >= 12, length(cur) <= 18)
cb <- main[main$node %in% cur & main$role != "not_assessed_cp", , drop = FALSE]
notes_b <- c("Solar | Components" = "top quarter, value capped: Watch",
             "Batteries | Extraction" = "high need, value capped: Partner",
             "Wind | Refining" = "high need (rare earths): Partner",
             "Nuclear | Refining" = "credible base: Catch Up",
             "Electric Grid | Refining" = "large-yard case: Watch;\nSecure layer: electrical steel",
             "Batteries | Refining" = "coercive chokepoint: Secure",
             "Batteries | Recovery" = "credible base: Catch Up",
             "Electric Vehicles | Components" = "Secure layer: NdFeB magnets",
             "Batteries | Assembly" = "Secure layer: battery software")
cb$note <- unname(notes_b[cb$node])
pos_b <- lpos(`Batteries | Assembly` = c(0.89, 0.871, 1), `Nuclear | Assembly` = c(0.875, 0.768, 1),
              `Electric Vehicles | Components` = c(1.05, 0.818, 1), `Wind | Components` = c(0.875, 0.703, 1),
              `Solar | Assembly` = c(0.875, 0.666, 1), `Electric Grid | Components` = c(0.875, 0.629, 1),
              `Solar | Components` = c(1.05, 0.53, 1), `Solar | Refining` = c(0.655, 0.50, 1),
              `Electric Vehicles | Refining` = c(0.68, 0.727, 0.5), `Batteries | Refining` = c(0.31, 0.738, 0.5),
              `Nuclear | Refining` = c(0.52, 0.676, 0.5), `Batteries | Recovery` = c(-0.195, 0.705, 0),
              `Batteries | Extraction` = c(0.06, 0.627, 0), `Wind | Refining` = c(0.5, 0.558, 0.5),
              `Electric Vehicles | Extraction` = c(0.62, 0.618, 0.5), `Electric Grid | Refining` = c(0.02, 0.495, 0),
              `Nuclear | Extraction` = c(0.33, 0.425, 0))
hl_b <- "Value and position do not settle the choice alone: need, a credible base and security also decide"
yf_render("fig04b_value_vs_position_curated", "fig04", function() {
  fig04_scatter(cb, cb$node, th, YF_INK, YF_GROUND, family = FAM, label_pt = 7.2, max_size = 12, show_na = FALSE, pos = pos_b, size_breaks = c(1e10, 1e11, 4e11))
}, body_h = 4.5,
title = hl_b,
subtitle = sprintf("Selected US clean-energy nodes: Strategic Industrial Value (the prize) against Competitive Position among each node's contenders (%d of %d assessed nodes)", nrow(cb), n_pl),
notes = c(sub("^Note: Each bubble is a US technology x supply-chain-stage node \\(clean-energy technologies; Deployment & Use and coal, oil and gas excluded, see methodology\\)\\.",
              "Note: Selected US technology x supply-chain-stage nodes; the full set is in the comprehensive version.", common_notes[1]), common_notes[2]),
source = src, data = cb[, c("node", "tech", "supply_chain", "role", "strategic_choice", "cp_contender_pct", "cp_high", "strategic_industrial_value",
                            "siv_cap", "prize_high", "supply_chain_need", "need_high", "pathway_credible", "large_yard_case",
                            "world_exports_usd", "label", "note")],
meta = list(headline = hl_b, version = "B (curated, 17 observations)",
            caption = "Seventeen US nodes chosen to show each choice and the conditions behind it: Preserve where value and position are both high; Catch Up, Partner and Secure upstream; Watch where the value is capped or the node is a commodity.",
            finding = "High value with a strong position gives Preserve; high value with a weaker position gives Catch Up only where a credible industrial base exists (enrichment, battery recycling). High need with a capped value gives Partner (battery and EV minerals, rare earths). A top-quarter position does not make solar components a priority because its value is capped as market-only; commodity refining is a large yard. Secure overrides both axes.",
            caveats = c("Curated for illustration: the comprehensive version shows every node; most US manufacturing nodes are Preserve.",
                        "Thresholds shown as reference lines only.",
                        "Solar Components is capped because its stage-row learning attributes are Unknown (counted 0), not because they were assessed low.",
                        "Bubble size is world exports of an overlapping HS6 basket."),
            vintage = vintage, status = "Requires targeted validation", placement = "Medium yard (main text)"))

# ---- fig04c: SIV decomposition --------------------------------------------------------------------------------------------
dc <- main[main$node %in% cur, , drop = FALSE]
hl_c <- "Market growth lifts every node; the curated industrial-commons score decides which can clear the prize bar"
yf_render("fig04c_siv_decomposition", "fig04", function() {
  fig04_decomp_plot(dc, th, YF_INK, YF_GROUND, family = FAM)
}, body_h = 4.9,
title = hl_c,
subtitle = "Strategic Industrial Value score of the selected US nodes, split into its three equal-weight families; label = strategic choice",
notes = c("Note: Market = IEA WEO 2025 world demand growth to 2035 (with Clean Investment Monitor capex momentum and US home-market growth). Industrial commons (process knowledge, workforce and suppliers, adjacent innovation) and future option (four leap-ahead tests, only for curated leap candidates) are curated node attributes scored yes 1 / partly 0.5 / no 0, Unknown 0: proxies for learning and spillover potential, not measured knowledge spillovers.",
          sprintf("A node clears the prize bar at a score of %.3f unless neither commons nor option reaches %.1f, when the value is capped at %.2f (market only). Commons and option describe the node, not the US: they are the same for every country.", th$score, th$gate, th$cap)),
source = src, data = merge(fig04_decomp(dc, th$weights), dc[, c("node", "strategic_choice", "siv_score", "strategic_industrial_value", "siv_cap", "siv_commons_n", "siv_option_n")], by = "node"),
meta = list(headline = hl_c, version = "Companion (decomposition)",
            caption = "The three families of Strategic Industrial Value for the curated nodes: the market family is material everywhere; the commons family (with the 0.5 gate) separates the nodes that clear the bar.",
            finding = "The market family is 0.44-0.94 across the selected nodes and cannot clear the bar alone (the market-only cap). Every selected node that clears the bar has commons >= 0.5; the future option is non-zero only for battery assembly (0.50), nuclear assembly (0.375) and solar components (0.375), and in no selected node does it change the outcome. Enrichment and grid components clear the bar on commons despite small market scores; solar components and battery/EV minerals score above the bar but are capped because commons is below 0.5 (Unknown counted 0 for solar components).",
            caveats = c("Commons and option are curated ordinal attributes averaged as numbers; equal weights are a calibration choice, not an estimate.",
                        "Unknown attributes count 0, so thinly documented nodes (solar components) score low for lack of evidence, not for assessed low value.",
                        "Never read commons or option as measured knowledge spillovers."),
            vintage = vintage, status = "Requires targeted validation", placement = "Medium yard (companion to Figure 4B)"))

writeLines(qc, yf_processed("fig04_qc.txt"))
message("fig04 done")
