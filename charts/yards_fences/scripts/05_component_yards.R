# Figure 5: One technology, multiple yards (IO). Run from the worktree root:
#   YF_SKIP_PDF=1 Rscript charts/yards_fences/scripts/05_component_yards.R
# Inputs: the curated component table (paper placements), the engine's layer units and stage rows for the United States
# (canonical posture run), the paper-reproduction diagnostic (for the cross-country check in the notes).
source(file.path(Sys.getenv("YF_DIR", "charts/yards_fences"), "scripts", "lib_render.R"))
source(yf_path("R", "fig05_component_yards.R"))
yf_figure("fig05")

yf <- yf_csv("repo", "data", "reference", "yards_fences_assessments.csv")
layers <- yf_rds("posture_outputs", "strategic_posture_layers_tbl.rds")
cells <- yf_rds("posture_outputs", "strategic_position_tbl.rds")
cells <- as.data.frame(cells[, intersect(c("iso3", "tech", "supply_chain", "strategic_choice", "choice_possible", "choice_reason",
                                           "large_yard_case", "yard", "yard_rollup"), names(cells))])
repro <- yf_csv("repo", "diagnostics", "strategic_position", "yf_paper_reproduction.csv")

u <- f5_units(yf, layers, cells, "USA")
# Engine yards of the same layer units in the paper-reproduction review countries (context columns in the CSV).
for (c3 in c("JPN", "DEU", "IND", "AUS")) {
  o <- as.data.frame(layers[layers$iso3 == c3, c("tech", "supply_chain", "layer_id", "yard")])
  k <- match(paste(u$tech, u$stage, u$unit_id), paste(o$tech, o$supply_chain, o$layer_id))
  u[[paste0("osi_yard_", c3)]] <- ifelse(u$unit_kind == "layer", o$yard[k], NA_character_)
}
d_a <- f5_concept_data(yf, u)
cnt <- f5_counts(u)
cnt_a <- table(d_a$compare)

# ---- QC: every engine yard and paper placement plotted equals its source row -----------------------------------------
L_us <- as.data.frame(layers[layers$iso3 == "USA", ])
chk <- u[u$unit_kind == "layer", ]
k <- match(paste(chk$tech, chk$stage, chk$unit_id), paste(L_us$tech, L_us$supply_chain, L_us$layer_id))
stopifnot(!anyNA(k), identical(chk$osi_yard, L_us$yard[k]))
kk <- match(chk$unit_id[chk$in_paper_table], yf$component_id)
stopifnot(identical(dplyr::coalesce(chk$paper_yard[chk$in_paper_table], ""), dplyr::coalesce(trimws(yf$paper_placement[kk]), "")))
# The engine's choice -> yard mapping is the documented one (yard_rollup.R).
map <- c(secure = "small", preserve = "medium", catch_up = "medium", partner = "medium", watch = "large")
lv <- chk[chk$osi_choice %in% names(map), ]
stopifnot(all(lv$osi_yard == map[lv$osi_choice]))
# USA engine yards agree with the reproduction diagnostic (main f300635d) for every linked component.
rk <- repro[repro$unit_kind == "linked_layer", ]
m <- match(paste(rk$tech, rk$supply_chain, rk$component_id), paste(chk$tech, chk$stage, chk$unit_id))
repro_mismatch <- rk$component_id[!is.na(m) & rk$yard_USA != chk$osi_yard[m]]
message("Reproduction diagnostic vs canonical USA layers, mismatches: ", if (length(repro_mismatch)) paste(repro_mismatch, collapse = ", ") else "none")
message(sprintf("Version B: %d paper-vs-engine comparisons, %d agree, %d differ; control layers %d compared, %d differ",
                cnt$n_compared, cnt$n_agree, cnt$n_differ, cnt$ctrl_compared, cnt$ctrl_differ))
message("Engine yards per technology (US): ", paste(names(cnt$osi_span), cnt$osi_span, collapse = "; "))
message("Paper yards per technology: ", paste(names(cnt$paper_span), cnt$paper_span, collapse = "; "))
message("Version A compare: ", paste(names(cnt_a), cnt_a, collapse = "; "))
print(u[u$unit_kind == "layer", c("tech", "band", "unit_id", "paper_yard", "osi_yard", "osi_choice", "osi_borderline", "compare", "coercive_import_share")])

n_a_cmp <- sum(d_a$compare %in% c("agree", "differ")); n_a_diff <- sum(d_a$compare == "differ")
stopifnot(all(cnt$osi_span[F5_TECHS] >= 2))

vintage <- "Paper placements: NEIS discussion draft (Oct 2026) via data/reference/yards_fences_assessments.csv (main f300635d). Engine: canonical posture run c1bbb369 (PR #385, 2026-12-05; 2024 trade, 64-economy trusted network)."
src <- "Source: NEIS Center, Three Yards for Three Different Problems (discussion draft, Oct 2026), as curated in OSI yards_fences_assessments.csv; OSI strategic-position engine (layer units and stage rows), canonical run of Dec 5 2026."

# ---- Version A ------------------------------------------------------------------------------------------------------
title_a <- "Strategic priorities differ within technologies, not just between them"
sub_a <- sprintf("The paper's placement of components of four technologies. The OSI engine's yard for the United States is shown where it differs: on %d of %d placed components.", n_a_diff, n_a_cmp)
yf_render("fig05a_component_yards_concept", "fig05",
  build = function() f5_concept_plot(d_a, W = 6.1), body_h = 4,
  title = title_a, subtitle = sub_a,
  notes = c("Note: The paper places battery storage components in all three yards and nuclear components only in the small yard. The OSI engine's yards come from its own tests (an acute vulnerability, strategic industrial value, competitive position, need) for the United States; a component with no square gets the same yard from both. Cells, wafers and large power transformers were not placed in the paper (transformers: a capacity problem rather than coercive leverage). An outlined square marks a borderline engine choice."),
  source = src,
  data = within(d_a[, c("group", "component_id", "label", "component", "paper_yard", "paper_confidence", "osi_tech", "osi_stage", "osi_yard",
                        "osi_choice", "osi_borderline", "compare")], label <- gsub("|", " ", label, fixed = TRUE)),
  meta = list(version = "A", headline = title_a,
              caption = "Components of battery storage, grid equipment, solar PV and nuclear placed in the three yards by the paper, with the OSI engine's US yard where it differs.",
              finding = sprintf("Within each technology the paper's components fall in more than one yard (battery storage spans all three), except nuclear, which it places wholly in the small yard. The OSI engine reproduces the within-technology spread but disagrees with the paper on %d of %d placed components, most visibly on grid and nuclear control software (engine: large yard for the US) and on enrichment (engine: medium).", n_a_diff, n_a_cmp),
              caveats = c("Paper placements are expert judgement curated from a discussion draft; several carry low confidence in the curated table (cathode, anode, HALEU, LEU, next-gen PV).",
                          "The engine's large yard for US control layers is its Watch residual (low need and value, no positive large-yard case), not a finding that the layers are commodities; it rests on the stage basket's coercive import share (US grid equipment 17%, below the 25% line).",
                          "The engine yard is for the United States only; Japan and India get the small yard for all three of these control layers, Australia for the two grid layers (reactor I&C large) and Germany for none."),
              vintage = vintage, status = "Requires targeted validation", placement = "Technology scope section (battery storage and solar examples)"))

# ---- Version B ------------------------------------------------------------------------------------------------------
title_b <- sprintf("The OSI engine finds at least two yards in every technology, but it agrees with the paper on only %d of %d component placements", cnt$n_agree, cnt$n_compared)
sub_b <- "Capability layers and stage remainders of six technologies on the supply chain, with digitally active control layers in their own band. Each unit: the paper's yard (left square) and the OSI engine's yard for the United States (right)."
yf_render("fig05b_component_yards_matrix", "fig05",
  build = function() f5_matrix_plot(u, W = 8.6), body_h = 5, width = 9,
  title = title_b, subtitle = sub_b,
  notes = c("Note: 'Rest of stage' is the technology-stage cell after its listed layers (the paper does not place it). Hatched: not placed by the paper (or not assessed by the engine); outlined: the engine's choice is borderline. Engine yards map its choices: Secure = small; Preserve, Catch Up, Partner, Accelerate at deployment = medium; Watch = large. NdFeB magnets appear twice because the engine assesses them per technology. Recovery is omitted. Wind extraction is not assessed by the engine."),
  source = src,
  data = u[, c("tech", "band", "stage", "unit_kind", "unit_id", "layer_type", "component", "label", "in_paper_table", "paper_yard",
               "paper_confidence", "osi_yard", "osi_choice", "osi_choice_possible", "osi_borderline", "osi_large_yard_case",
               "osi_security_route", "coercive_import_share", "osi_rollup", "compare", "osi_yard_JPN", "osi_yard_DEU", "osi_yard_IND",
               "osi_yard_AUS", "osi_reason")],
  meta = list(version = "B", headline = title_b,
              caption = "Component-level yards for six technologies across five supply-chain stages and a cross-cutting band of digitally active control layers: the paper's placement beside the OSI engine's US yard.",
              finding = sprintf("Assessed component by component, every technology spans at least two yards in the engine's US results. The paper and the engine agree on %d of %d placements; they differ on %d of %d control layers (grid inverter firmware, grid control software, reactor control), on enrichment and rare-earth separation (paper small, engine medium) and on conventional modules and battery enclosures (paper large, engine medium).", cnt$n_agree, cnt$n_compared, cnt$ctrl_differ, cnt$ctrl_compared),
              caveats = c("The engine's control-layer Secure test reads the coercive share of the country's imports of the carrying stage basket, not the installed base of inverters or controllers.",
                          sprintf("The engine's large yard is its Watch residual; a positive large-yard (commodity) case holds for only %d of the %d US layers shown.",
                                  sum(u$osi_large_yard_case[u$unit_kind == "layer"] %in% TRUE), sum(u$unit_kind == "layer")),
                          "Paper placements are judgement; engine yards are for the United States and change by country."),
              vintage = vintage, status = "Requires targeted validation", placement = "Appendix (component method), or technology scope section as a full-page exhibit"))

saveRDS(list(units = u, concept = d_a, counts = cnt), yf_processed("fig05_units.rds"))

# ---- notes/fig05.md ---------------------------------------------------------------------------------------------------
lay_us <- u[u$unit_kind == "layer", ]
n_lyc <- sum(lay_us$osi_large_yard_case %in% TRUE)
ctrl <- lay_us[lay_us$layer_type == "control", ]
ctrl_small_other <- sapply(c("JPN", "DEU", "IND", "AUS"), function(c3) sum(ctrl[[paste0("osi_yard_", c3)]] %in% "small"))
diff_rows <- lay_us[lay_us$compare == "differ", ]
diff_txt <- sprintf("  - %s (%s, %s): paper %s, engine %s (%s%s%s; coercive share of US imports of the stage basket %s).",
                    diff_rows$label, diff_rows$tech, diff_rows$stage, diff_rows$paper_yard, diff_rows$osi_yard, diff_rows$osi_choice,
                    ifelse(diff_rows$osi_borderline, ", borderline", ""),
                    ifelse(diff_rows$osi_choice %in% "secure" & !is.na(diff_rows$osi_security_route),
                           paste0(" via the ", gsub("_", " ", diff_rows$osi_security_route), " route, which does not rest on the import share"), ""),
                    sprintf("%.1f%%", 100 * diff_rows$coercive_import_share))
diff_txt <- gsub("\n", " ", diff_txt)
span_txt <- paste(sprintf("%s %d (paper %d)", F5_TECH_LABEL[names(cnt$osi_span)], cnt$osi_span, cnt$paper_span[names(cnt$osi_span)]), collapse = "; ")
ctrl_other_txt <- paste(sprintf("%s %d", names(ctrl_small_other), ctrl_small_other), collapse = ", ")

notes <- c(
"# Figure 5: One technology, multiple yards", "",
"## Charts", "",
sprintf("- `fig05a_component_yards_concept` (version A, 6.5 in). Headline: *%s* Components of battery storage, grid equipment, solar PV and nuclear laid out in the paper's three yards (plus a hatched 'not placed in the paper' column); a small lettered square gives the OSI engine's US yard wherever it differs from the paper or the paper is silent.", title_a),
"  Caption: Components of battery storage, grid equipment, solar PV and nuclear placed in the three yards by the paper, with the OSI engine's US yard where it differs.",
paste0("  ", src),
sprintf("- `fig05b_component_yards_matrix` (version B, appendix width 9 in). Headline: *%s* Six technologies x five stages (Extraction, Refining & processing, Components, Assembly & equipment, Deployment) with a separate shaded band for digitally active control layers. Each capability layer carries two squares: the paper's placement (left) and the engine's US yard (right); the 'Rest of stage' unit is the technology-stage cell after its listed layers (engine only).", title_b),
"  Caption: Component-level yards for six technologies across five supply-chain stages and a cross-cutting band of digitally active control layers: the paper's placement beside the OSI engine's US yard.",
paste0("  ", src), "",
"## Finding", "",
sprintf("- Within-technology spread holds in the engine for all six technologies, and in the paper for battery storage, grid equipment and solar only (the paper places nuclear components in one yard and places a single EV/wind component). Engine yards per technology for the United States (layers + stage remainders): %s. The paper places components of battery storage in all three yards and of grid equipment in all three (counting battery power conversion, filed under Electric Grid); it places nuclear components only in the small yard, and places just one EV/wind component (NdFeB magnets, filed under Wind).", span_txt),
sprintf("- But the two sources do not put the same components in the same yards. Of %d paper-vs-engine comparisons (18 distinct components; NdFeB magnets compared twice because the engine assesses them for EVs and for wind) they agree on %d and differ on %d:", cnt$n_compared, cnt$n_agree, cnt$n_differ),
diff_txt,
sprintf("- Control layers are where the disagreement is sharpest: %d of %d placed control layers differ, all in the same direction (paper small, engine large for the US). The engine gives the small yard to the US's battery BMS firmware and fleet gateway (agreeing with the paper) but the large yard (its Watch residual) to grid inverter firmware, grid control software and reactor I&C, because the US coercive import share of the carrying stage basket is below the engine's 25%% vendor-share threshold (grid 17.4%%, inside the 15-25%% marginal band; nuclear 2.8%%), so its digital Secure test fails, and need and strategic industrial value are low. The same engine gives all three of these layers the small yard in Japan and India, the two grid layers (not reactor I&C) in Australia, and none in Germany. All control layers in the small yard, of %d shown: %s.", cnt$ctrl_differ, cnt$ctrl_compared, nrow(ctrl), ctrl_other_txt),
"- Why it matters: the claim that policy must distinguish components within a technology is supported by both sources. Which components are security-critical, however, is not settled by the data: for the United States the engine's import-based Secure test does not reproduce the paper's judgement that grid and reactor control software is a small-yard (security) problem, and it lifts conventional modules and battery enclosures out of the large yard on competitiveness grounds (US position and prize) rather than security.",
"- Effect on the framework: **qualifies**. The 'multiple yards within one technology' point is robust; the specific placements are judgement-dependent and country-dependent, and the engine's large yard for US control layers is a residual (it records 'Not a large yard: digitally active' as its own large-yard test), not a positive commodity finding.",
"- Strongest example: battery storage. Paper: BMS firmware and fleet gateway small, cells/cathode/anode/power conversion medium, enclosures large. Engine (US): firmware and gateway small, anode graphite and lithium chemicals small (coercive chokepoint), cells and cathode medium, enclosures medium.", "",
"## Method", "",
"- Inputs (vintage register data/inputs_used/fig05.csv): `repo/data/reference/yards_fences_assessments.csv` (21 curated components; `paper_placement`, `confidence`; main f300635d); `posture_outputs/strategic_posture_layers_tbl.rds` (engine layer units: `yard`, `strategic_choice`, `choice_possible`, `large_yard_case`, `security_rationale`, `coercive_import_share`, `choice_reason`); `posture_outputs/strategic_position_tbl.rds` (stage rows: `yard` = the remainder's own yard, `yard_rollup` = the cell roll-up); `repo/diagnostics/strategic_position/yf_paper_reproduction.csv` (cross-check). Canonical posture run c1bbb369 (PR #385, 2026-12-05; 2024 trade, 64-economy trusted network).",
"- No yard is re-derived. Paper yard = `paper_placement` (blank = not placed). Engine yard = the engine's `yard` column written by R/strategic_position/yard_rollup.R: Secure = small; Preserve, Catch Up, Partner, Accelerate at Deployment = medium; Watch = large (checked in the script). Borderline = `choice_possible` lists more than one choice.",
"- Matching: engine layer `layer_id` = curated `component_id`; units of the six technologies (Batteries, Electric Vehicles, Solar, Wind, Electric Grid, Nuclear) at five stages; Recovery omitted. Control band = engine `layer_type == control`. Comparison classes: agree, differ, paper_not_placed (in table, blank placement), not_in_paper_table (engine layer the paper does not list), stage_row (engine only).",
"- Version A groups follow the paper's examples; `bess-pcs` is shown under battery storage (the paper's BESS power-electronics example) although the curated table files it under Electric Grid. EVs and wind are not in version A because the paper places only one of their components (magnets).",
"- Country context columns (JPN, DEU, IND, AUS engine yards) travel in the plotted-data CSV of version B; they are not drawn.", "",
"## Caveats", "",
"- Paper placements are expert judgement curated from a discussion draft; cathode, anode, HALEU, LEU and next-gen PV carry low confidence in the curated table; transformers, cells/wafers and electric drive units are not placed.",
sprintf("- The engine's large yard is its Watch residual; a positive large-yard (commodity) case holds for only %d of the %d US layers shown (enclosures, conventional modules, racking, cables).", n_lyc, nrow(lay_us)),
"- The engine's control-layer Secure test reads the coercive share of the country's imports of the carrying stage basket (trade concentration, 2024), not the installed base of foreign inverters, controllers or vendor remote access; it is a proxy, and it is the main reason the US result differs from the paper.",
"- Engine yards are for the United States and change by country (see Finding). Engine yards are observed-data-driven classifications with curated node attributes (docs/yf_node_attributes.md); paper placements are judgement. Neither is ground truth.",
"- NdFeB magnets: the paper places them once (filed under Wind); the comparison is made against both the EV and the wind engine unit (agree for EVs, differ for wind).", "",
"## Discrepancies", "",
"- Recorded, not resolved, in the charts (bold labels in B, squares in A) and listed under Finding. Main themes: (1) grid/reactor control layers small (paper) vs large (engine, US); (2) enrichment (HALEU, LEU) and rare-earth separation small (paper) vs medium (engine: Catch Up on a credible pathway; LEU borderline); (3) conventional modules and battery enclosures large (paper) vs medium (engine: Preserve on US position and prize, with a positive large-yard case the engine overrides); (4) anode graphite medium (paper, low confidence) vs small (engine, coercive chokepoint).",
"- Large power transformers: the paper treats them as a capacity constraint and does not place them; the engine gives them the medium yard for the US (Preserve, borderline). Consistent with SPEC section 7: a capacity problem rather than a coercive vulnerability.",
sprintf("- Reproduction diagnostic (main f300635d) vs canonical run for US layer yards: %s.", if (length(repro_mismatch)) paste("mismatches", paste(repro_mismatch, collapse = ", ")) else "no mismatches"),
sprintf("- The reproduction diagnostic's modal engine yard across all assessed economies is large for %d of its %d rows (vs %d of %d for the United States); the cross-country mode is not used here.", sum(repro$modal_yard %in% "large"), nrow(repro), sum(repro$yard_USA %in% "large"), nrow(repro)), "",
"## QC", "",
"- Script stopifnot checks: every plotted engine yard equals its row in strategic_posture_layers_tbl (USA); every plotted paper yard equals the curated `paper_placement`; every engine yard follows the documented choice -> yard map; every technology spans >= 2 engine yards (headline of B).",
sprintf("- Headline counts recomputed in the script from the plotted data: B %d agree / %d compared; A %d differ / %d placed. Control layers: %d differ / %d compared.", cnt$n_agree, cnt$n_compared, n_a_diff, n_a_cmp, cnt$ctrl_differ, cnt$ctrl_compared),
"- US layer yards cross-checked against diagnostics/strategic_position/yf_paper_reproduction.csv `yard_USA`.",
"- Both grounds of both versions inspected at publication size for clipping, overlap and the 7 pt minimum; letters (S/M/L) give redundant encoding of yard colour.", "",
"## Status", "",
"Requires targeted validation (both versions): NEIS should confirm the paper placements (several low confidence) and decide how the report presents the US control-layer disagreement before either version is used. Layout and rendering are publication quality.", "",
"## Placement", "",
"Version A: technology scope section (or the large-yard solar discussion). Version B: appendix (component method) as a full-page exhibit.", "",
"## QC review", "",
"Independent reviewer, 2026-12-09. Checked and changed:",
"- Re-derived independently (own R one-off reading the curated CSV and the layers / position .rds directly, not the builder functions): 32 US layer units at the five stages; 19 paper-vs-engine comparisons over 18 distinct components, 9 agree / 10 differ; control layers 5 compared / 3 differ; version A 16 placed / 8 differ; engine yards per technology (layers + stage rows) Batteries 2, Grid 3, EVs 3, Nuclear 2, Solar 2, Wind 2; paper spans as stated; coercive import shares 17.4% (grid assembly), 2.8% (nuclear assembly), 15.2% (battery refining), 58.8% (battery assembly); large_yard_case TRUE for 4 of 32 layers (enclosures, cables, modules, racking); control layers in the small yard JPN 9, DEU 2, IND 9, AUS 8 of 11; reproduction diagnostic modal large 19 of 22 vs US 5 of 22. All match figures/data CSVs and the notes.",
"- Definitions spot-checked in source: choice -> yard map in R/strategic_position/yard_rollup.R (sp_yard_of_choice; matches the chart note); the control-layer Secure test in R/strategic_position/posture_engine.R (sp_test_digital: vendor share threshold 0.25, marginal 0.15 from config/strategic_position.yml, with self-supply and immaterial-imports overrides). Engine decision traces for grid firmware, SCADA and reactor I&C confirm secure_override = no, then low need and low SIV -> Watch.",
"- Changed: headline of B overclaimed ('Every technology spans at least two yards' read as true of both sources; the paper places nuclear components in one yard only). Rewritten to attribute the span to the engine.",
"- Changed: Finding bullet 1 said within-technology spread 'holds in both sources'; now says the paper shows it for battery storage, grid and solar only.",
"- Changed: version A caveat and the control-layer bullet said Australia gives the small yard to the same control layers; Australia gives reactor I&C the large yard. Now stated per country (JPN/IND all three; AUS the two grid layers; DEU none). 'Below the Secure line' made precise (25% threshold; grid's 17.4% is in the marginal band).",
"- Changed: the anode-graphite discrepancy line cited the 15.2% import share as if it drove the small yard; the engine reaches Secure there via the coercive-chokepoint route, now stated.",
"- Methodology: yards are ordinal and drawn as categories with letters (S/M/L) for colourblind redundancy; unplaced/unassessed are hatched, not zero; borderline engine choices outlined; disagreements bolded/marked, not resolved; trade concentration (import share) is labelled as such and the notes say it is not an installed-base measure; one vintage (canonical run c1bbb369) throughout; no cross-country mixing in the plotted yards.",
"- Selection: version A drops EVs and wind (the paper places only magnets) and keeps every placed component of the four technologies shown, including the 8 disagreements; not cherry-picked. Version B shows every engine layer of the six technologies.",
"- Visual: all four PNGs read. Clean, no clipping or overlap; text >= 7 pt; colours from YF_YARD; navy-ground contrast adequate. Version A headline still breaks with a single-word second line (SPEC wording kept; an editor may shorten to 'Priorities differ within technologies, not just between them'). B is 9 in appendix width; at 6.5 in its labels would fall below 7 pt, so it should not be shrunk to text width.")
writeLines(notes, yf_path("notes", "fig05.md"), useBytes = TRUE)
message("Wrote notes/fig05.md")
