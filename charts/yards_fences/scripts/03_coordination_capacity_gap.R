# Figure 3: allied cooperation versus new productive capacity (AIB disruption scenarios).
# Run from the worktree root:  YF_SKIP_PDF=1 Rscript charts/yards_fences/scripts/03_coordination_capacity_gap.R
source(file.path(Sys.getenv("YF_DIR", "charts/yards_fences"), "scripts", "lib_render.R"))
source(yf_path("R", "fig03_coordination_capacity.R"))
yf_figure("fig03")

# ---- Inputs -------------------------------------------------------------------------------------------------------
stress <- yf_csv("posture_outputs", "aib", "allied_trade_stress_test.csv")
classif <- yf_csv("posture_outputs", "aib", "aib_node_classification.csv")
explorer <- yf_csv("aib_current", "allied_trade_stress_test.csv")
aib_cfg <- yaml::read_yaml(yf_in("repo", "config", "aib.yml"))
low_exposure <- aib_cfg$classification$low_exposure      # 0.15
build_gap <- aib_cfg$classification$build_gap            # 0.10
growth <- aib_cfg$optimization$existing_relationship_growth
if (is.null(growth)) growth <- 1
stopifnot(aib_cfg$headline_shock == "china_100", aib_cfg$headline_scenario == "reallocation",
          aib_cfg$shocked_demand[[1]] == "hold", aib_cfg$supply_constraint$modes[[1]] == "production_constrained")

# Headline cell of the posture run (2024 trade, 64-economy demand scope, global candidate partners).
pc <- fig03_scenario(stress)
to <- fig03_scenario(stress, constraint = "trade_only")
ex <- fig03_scenario(explorer)
stopifnot(all(pc$demand_scope == "coalition"), all(pc$candidate_universe == "global"))

# ---- Chart A: ten nodes spanning the three outcomes -----------------------------------------------------------------
# Selection: the SPEC's candidate nodes that the AIB models (rare-earth separation -> oxides & compounds, magnets, anode
# graphite, Li-ion cells, PV modules, grid equipment -> transformers, nuclear fuel cycle -> conversion & enrichment), plus
# GOES (the transformer input) and the two largest-recovery grid/wind components so each outcome group has members.
# Cathode materials and wafers are shown in chart B, where the trade-only vs production-constrained contrast matters.
nodes_a <- c("uranium-conversion-and-enrichment", "transformers", "overhead-conductors", "wind-towers",
             "grain-oriented-electrical-steel-goes", "rare-earth-oxides-and-compounds", "rare-earth-permanent-magnets",
             "synthetic-graphite-anode-grade", "li-ion-cells-and-packs", "pv-modules-and-generators")
node_a <- fig03a_data(pc, nodes_a, low_exposure, build_gap, explorer = ex)
cls <- classif[match(node_a$node_id, classif$node_id), ]
node_a$aib_class <- cls$node_classification
node_a$aib_policy_needs <- cls$policy_needs
node_a$trade_only_optimized_coverage <- to$optimized_coverage[match(node_a$node_id, to$node_id)]
stopifnot(!anyNA(node_a$group))

# Whole-node context for the finding: how many of the 74 optimized nodes fall in each outcome group.
opt <- pc[!is.na(pc$optimized_coverage), ]
opt$group <- fig03_group(opt$shock_exposure, opt$residual_gap, low_exposure, build_gap)
grp_n <- table(factor(opt$group, levels = names(FIG03_GROUPS)))
n_div5 <- sum(opt$coordination_dividend >= 0.05 & opt$shock_exposure >= low_exposure)

vintage <- "AIB stress test of the canonical posture run (supply-depth rebuild, main c1bbb369, 2026-12-05): 2024 Comtrade trade, 64-economy trusted network"
src <- "Source: NEIS Center Allied Industrial Base model (OSI), UN Comtrade 2024 bilateral trade, IEA and GCIM production and capacity shares."
scen_note <- paste0(
  "Note: Scenario: all exports from China (with Hong Kong and Macao re-exports) to the 64-economy trusted network stop; China keeps buying. ",
  "Bars are shares of the network's observed 2024 imports of each product (domestic production used at home is outside the model). ",
  "Suppliers anywhere except China may redirect observed exports to the network; existing relationships may at most double; ",
  "where production data exist (marked *), only listed producers may expand. Recovered supply is drawn from buyers outside the network, ",
  "not new production. A single-year snapshot with no time path: gaps are model results, not shortage forecasts.")

# Release sensitivity (China also stops buying): residual gap per chart-A node, for the caveat.
rel <- fig03_scenario(stress, semantics = "release")
node_a$residual_gap_release <- rel$residual_gap[match(node_a$node_id, rel$node_id)]
cath_rel <- rel[rel$node_id == "cathode-materials-and-precursors", ]
cath_pc <- pc[pc$node_id == "cathode-materials-and-precursors", ]
g_rel <- function(id) yf_pct(node_a$residual_gap_release[node_a$node_id == id])
g_hold <- function(id) yf_pct(node_a$residual_gap[node_a$node_id == id])
rel_caveat <- sprintf(paste0("Under the release sensitivity (China also stops buying, freeing third-country supply) the rare-earth oxides gap falls from %s to %s ",
  "and cathode materials (Figure 3B) from %s to %s; magnets, anode graphite, Li-ion cells and PV modules keep gaps of %s or more."),
  g_hold("rare-earth-oxides-and-compounds"), g_rel("rare-earth-oxides-and-compounds"), yf_pct(cath_pc$residual_gap), yf_pct(cath_rel$residual_gap),
  yf_pct(floor(100 * min(node_a$residual_gap_release[node_a$node_id %in% c("rare-earth-permanent-magnets", "synthetic-graphite-anode-grade",
    "li-ion-cells-and-packs", "pv-modules-and-generators")])) / 100))
message(rel_caveat)

hl_a <- "Coordinating trade closes some supply gaps; magnets, batteries and solar need new capacity"
sub_a <- "Share of the trusted network's 2024 imports still supplied if China's exports stop, and how the rest is or is not replaced"
yf_render("fig03a_coordination_vs_capacity", "fig03",
  build = function() fig03a_plot(transform(node_a, label = ifelse(isTRUE_vec(physically_constrained), paste0(label, " *"), label)), family = FAM),
  body_h = 4.3, title = hl_a, subtitle = sub_a, notes = scen_note, source = src,
  data = node_a,
  meta = list(headline = hl_a,
    caption = paste0("Coverage of the 64-economy trusted network's traded demand after a full stop of Chinese exports (AIB headline scenario: hold, reallocation, production-constrained). ",
                     "Grey: supply from other countries that continues unchanged; blues: supply recovered by redirecting other suppliers' observed exports (existing relationships up to 2x, then new relationships); orange: residual gap. Groups use the AIB classification thresholds (exposure < 15%; residual gap >= 10%)."),
    finding = sprintf("Of %d nodes the AIB optimizes, %d have little exposure to China, %d close the gap by reallocating trade and %d keep a residual gap of 10%% or more. For magnets, anode graphite, Li-ion cells and PV modules reallocation recovers 1 point or less: the binding constraint is capacity, not coordination. For transformers, overhead conductors and wind towers it closes the gap, but only by pulling supply from buyers outside the network.",
                      nrow(opt), grp_n[["low"]], grp_n[["trade"]], grp_n[["capacity"]]),
    caveats = c("Recovery is reallocation of observed exports, not spare capacity; under the hold scenario all of it is diversion from buyers outside the 64 economies.",
                "Trade-based demand omits domestic production consumed at home; coverage is of traded demand only.",
                "No time horizon: a static reallocation of one year's (2024) flows; gaps are not shortage forecasts.",
                "Candidate suppliers are global (any economy but China), not only trusted partners.",
                "Rare-earth oxides & compounds mix concentrates and separated oxides; China's 84% share of refining is far above its 16% export share, so trade exposure understates dependence.",
                rel_caveat,
                "The split between 'existing partners ship more' and 'new relationships' depends on the assumed 2x growth bound on existing relationships (allied_trade_growth_sensitivity.csv); their sum does not.",
                "The shock tests China only: it says nothing about Russian enrichment supply; HS codes do not separate LEU from HALEU.",
                "Under the Explorer's current-trade run (Nov 2026), overhead conductors, wind towers and transformers keep 15-19% gaps (see notes/fig03.md Discrepancies)."),
    vintage = vintage, status = "Requires targeted validation", placement = "Small yard, after vulnerability remediation", version = "A"))

# ---- Chart B: trade-only vs production-constrained, every node with physical data -------------------------------------
node_b <- fig03b_data(pc, to, low_exposure)
hl_b <- "Trade data alone overstate what partners can supply in wafers, cobalt and lithium ores"
sub_b <- "Share of the trusted network's 2024 imports supplied after China's exports stop and trade is reallocated, by whether production data limit who can expand"
note_b <- paste0("Note: Same scenario as Figure 3A, for the ", nrow(node_b), " nodes with credible production or capacity data (IEA, GCIM; at least 80% of world output). ",
  "'Trade data only' lets any exporter redirect its observed exports; 'production data applied' freezes exporters that the production data do not list as producers at their current shipments ",
  "(e.g. semiconductor wafers from Japan, Taiwan and Korea filed under the same HS code as solar wafers). Labels give the difference in points where it is 3 or more.")
yf_render("fig03b_trade_vs_production_constrained", "fig03",
  build = function() fig03b_plot(node_b, family = FAM),
  body_h = 4.4, title = hl_b, subtitle = sub_b, notes = note_b, source = src, data = node_b,
  meta = list(headline = hl_b,
    caption = "Coverage of the trusted network's traded demand after a full stop of Chinese exports: before adaptation (grey), after reallocation using trade data only (hollow) and after reallocation where production data decide who can supply (filled).",
    finding = "Applying production data changes the result materially only where an HS code mixes products or re-exports: wafers (19 points: semiconductor wafers share HS 3818.00), cobalt intermediates (13), lithium minerals (9), rare-earth oxides and polysilicon (4 each). For Li-ion cells, PV modules, solar cells, anode graphite and lithium chemicals both methods agree that reallocation recovers almost nothing, so the capacity verdict in Figure 3A does not depend on the physical rule.",
    caveats = c("The physical rule decides who can supply, not how much; listed producers keep their full trade response.",
                "Exposure is still measured on trade, so dependence embodied in downstream goods (polysilicon in wafers and cells) is not captured.",
                "Several nodes are 'Usable with caution' in the AIB data-quality screen."),
    vintage = vintage, status = "Requires targeted validation", placement = "Small yard (technical box or appendix)", version = "B"))

# ---- Numbers for the notes ---------------------------------------------------------------------------------------------
message(sprintf("groups: low %d, trade %d, capacity %d of %d optimized nodes; dividend>=5pts among exposed: %d",
                grp_n[["low"]], grp_n[["trade"]], grp_n[["capacity"]], nrow(opt), n_div5))
print(node_a[, c("label", "group", "shock_exposure", "static_coverage", "existing_expand", "coordination_dividend",
                 "residual_gap", "optimized_diversion", "explorer_optimized_coverage", "explorer_group", "aib_class")], digits = 3)
print(node_b[, c("label", "shock_exposure", "static_coverage", "optimized_trade_only", "optimized_production_constrained", "difference")], digits = 3)
