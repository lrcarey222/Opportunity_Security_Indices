# Policy-strength chart pack (part 2 of the deck): nine NEIS cards from the Industrial Policy Strength outputs (one
# folder per country set written by scripts/44) and slides_ips.json (headlines and takeaways filled from the data) for
# scripts/57_subsidy_chart_pack_pptx.py. The last card joins strength to the subsidy-value comparison (scripts/53).
#
#   Rscript scripts/58_policy_strength_chart_pack.R
#
# Environment: OPSI_IPS_OUT_DIR (default data/processed/industrial_policy: folders <set>/cell_scores.csv,
# policy_scores.csv, cell_coverage.csv), OPSI_SUBSIDY_CHART_DIR (default data/processed/subsidy_comparison; cards go in
# its chart_pack/ folder), OPSI_FONT_DIR (Roboto; Arial without it).

repo_root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  starts <- c(if (length(fa)) dirname(sub("^--file=", "", fa[1])), getwd())
  for (start in starts) {
    d <- normalizePath(start, winslash = "/", mustWork = FALSE)
    repeat {
      if (dir.exists(file.path(d, "config", "industrial_policy"))) return(d)
      if (dirname(d) == d) break
      d <- dirname(d)
    }
  }
  stop("Cannot find the repo root (a folder holding config/industrial_policy).")
})
source(file.path(repo_root, "R", "aus_subsidies", "as_compare.R"))
source(file.path(repo_root, "R", "aus_subsidies", "as_chart_pack.R"))
source(file.path(repo_root, "R", "industrial_policy", "ips_chart_pack.R"))
source(file.path(repo_root, "R", "chart_of_day", "cod_card.R"))
source(file.path(repo_root, "scripts", "utils", "chart_pack_render.R"))
suppressPackageStartupMessages(library(ggplot2))

ips_dir <- Sys.getenv("OPSI_IPS_OUT_DIR", file.path(repo_root, "data", "processed", "industrial_policy"))
sub_dir <- Sys.getenv("OPSI_SUBSIDY_CHART_DIR", file.path(repo_root, "data", "processed", "subsidy_comparison"))
out_dir <- file.path(sub_dir, "chart_pack")
cfg <- file.path(repo_root, "config", "industrial_policy")
sets <- list.dirs(ips_dir, recursive = FALSE, full.names = FALSE)
sets <- sets[file.exists(file.path(ips_dir, sets, "cell_scores.csv"))]
if (!length(sets)) stop("No policy-strength outputs in ", ips_dir, " (run scripts/44 or set OPSI_IPS_OUT_DIR)")
rd_set <- function(f) do.call(rbind, lapply(sets, function(s) utils::read.csv(file.path(ips_dir, s, f), stringsAsFactors = FALSE)))
cells <- rd_set("cell_scores.csv"); pol <- rd_set("policy_scores.csv"); cov <- rd_set("cell_coverage.csv")
constraints <- utils::read.csv(file.path(cfg, "constraints.csv"), stringsAsFactors = FALSE)
families <- utils::read.csv(file.path(cfg, "constraint_families.csv"), stringsAsFactors = FALSE)
version <- unique(cells$methodology_version)

cp <- chart_pack_renderer(out_dir, eyebrow = "Industrial policy strength")
INK <- cp$ink; FAM <- cp$family

# ---- Summaries ---------------------------------------------------------------------------------------------------------
recs <- ipp_records(pol)
sm <- ipp_country_summary(cells, recs)
ord <- sm$name   # strongest first
types <- ipp_share(recs, "type", names(IPP_TYPES))
breadth <- ipp_share(recs, "breadth", IPP_BREADTH)
fc <- ipp_family_coverage(cov, constraints, families)
stg <- ipp_stage_frame(cells)
pat <- ipp_pattern_frame(cells)
ng <- ipp_needgap_frame(cells)
clean <- cells[cells$tech %in% IPP_CLEAN, ]
fossil <- cells[cells$tech %in% IPP_FOSSIL, ]
n_c <- nrow(sm)

g <- function(iso, col, d = sm) d[[col]][d$country == iso]
pc <- function(x) sprintf("%.0f%%", 100 * x)
med_s <- stats::median(sm$strength)
tech_mean <- sort(tapply(clean$strength, clean$tech, mean), decreasing = TRUE)
fos_mean <- mean(fossil$strength); fos_ctry <- sort(tapply(fossil$strength, fossil$country, mean), decreasing = TRUE)
ty_all <- prop.table(table(factor(recs$type, levels = names(IPP_TYPES))))
ty <- function(iso, t) types$share[types$country == iso & types$level == t]
top_list <- function(t, with_share = FALSE, n = 3) {   # the n economies with the highest share of programmes of type t
  x <- types[types$level == t, ]; x <- head(x[order(-x$share), ], n)
  lab <- if (with_share) sprintf("%s (%s)", x$name, pc(x$share)) else x$name
  paste(c(paste(head(lab, -1), collapse = ", "), tail(lab, 1)), collapse = " and ")
}
br_all <- prop.table(table(factor(recs$breadth, levels = IPP_BREADTH)))
fam_ov <- fc$overall
pat_all <- prop.table(table(factor(IPP_PATTERN[clean$support_pattern[clean$support_pattern %in% names(IPP_PATTERN)]], levels = IPP_PATTERN)))
pu <- pat[pat$level == IPP_PATTERN[["heavy_unmatched"]], ]; pu <- pu[order(-pu$share), ]
ngb <- stats::aggregate(Freq ~ band, data = ng, FUN = sum); ngv <- function(b) ngb$Freq[ngb$band == b]
n_high <- sum(ngb$Freq)

# Strength against net subsidy value (economies in both: no subsidy ledger for Russia; no strength set for the EU).
sub_f <- file.path(sub_dir, "subsidy_gdp_comparison.csv")
sc <- if (file.exists(sub_f)) {
  s <- acp_country_summary(acp_prepare(utils::read.csv(sub_f, check.names = FALSE, stringsAsFactors = FALSE)))
  s <- s[!s$sub, c("country", "net_pct")]
  m <- merge(sm[, c("name", "strength")], s, by.x = "name", by.y = "country"); m
} else NULL
rho <- if (!is.null(sc)) stats::cor(sc$strength, sc$net_pct, method = "spearman") else NA_real_

note_ips <- paste(sprintf("Note: NEIS Industrial Policy Strength, methodology %s, records to 30 November 2026.", paste(version, collapse = "/")),
                  "Strength (0-100) scores how well recorded policies cover the binding constraints of each technology x stage cell given its maturity and competitive position;",
                  "it measures design fit, not money. Clean technologies: batteries, EVs, solar, wind, grid, nuclear, hydrogen, geothermal.")
note_depth <- sprintf("Record depth is uneven (United States %d programmes, Argentina %d), and judgements are draft outside the US pilot and the nine reviewed sets (Japan, Korea, Germany, France, Italy, India, Canada, UK, Australia: facts source-checked, calls signed off by NEIS, December 2026).",
                      g("USA", "records"), g("ARG", "records"))
note_china <- "China scores low by design: its mature, export-leading cells need little, so large deployment subsidies earn little fit."
src <- "Source: NEIS Industrial Policy Strength records (GTA NIPO, IEA Policies and Measures, national sources); AIB Explorer need. Method: docs/industrial-policy-strength-methodology.md."

slides <- list()
add <- function(id, plot, body_h, title, subtitle, notes, data, kicker, bullets, implication) {
  img <- cp$render(id, plot, body_h, title, subtitle, c(notes, src), data, label = sprintf("Chart 2.%d", length(slides) + 1))
  slides[[length(slides) + 1]] <<- c(list(kind = "chart", id = id, kicker = kicker, bullets = I(bullets), implication = implication), img)
}

# ---- Cards -------------------------------------------------------------------------------------------------------------
add("ips_01_ranking", ipp_plot_ranking(sm, INK, FAM), 4.35,
    sprintf("The United States scores %.0f; the median G20 economy %.0f", g("USA", "strength"), med_s),
    sprintf("Mean policy strength and support intensity across clean-technology cells, %d G20 economies", n_c),
    c(note_ips, "Intensity (0-100) scores how much active support reaches a cell, whatever its fit.", note_depth, note_china),
    data = sm, kicker = "How strong",
    bullets = c(sprintf("United States %.0f, then France %.0f, India %.0f, Germany %.0f, Japan %.0f and Korea %.0f.", g("USA", "strength"), g("FRA", "strength"),
                        g("IND", "strength"), g("DEU", "strength"), g("JPN", "strength"), g("KOR", "strength")),
                sprintf("Intensity runs well above strength everywhere (US %.0f, Germany %.0f, China %.0f): plenty of support, less of it aimed at what binds.",
                        g("USA", "intensity"), g("DEU", "intensity"), g("CHN", "intensity")),
                sprintf("%d economies score under 10: %s.", sum(sm$strength < 10), paste(sm$name[sm$strength < 10], collapse = ", "))),
    implication = "Most G20 economies have programmes in many cells but few aimed at the specific constraint holding each industry back; thin records also pull scores down outside the US.")

add("ips_02_technologies", ipp_plot_heatmap(cells, INK, FAM, order = ord), 4.5,
    sprintf("Batteries and EVs get the strongest policy; geothermal and hydrogen the weakest"),
    "Policy strength by technology, mean across the six supply-chain stages",
    c(note_ips, note_depth, note_china), data = stats::aggregate(strength ~ country + tech, data = cells, FUN = mean), kicker = "Which technologies",
    bullets = c(sprintf("Across economies: batteries %.0f, EVs %.0f, wind %.0f, solar %.0f, grid %.0f; hydrogen %.0f and geothermal %.0f.",
                        tech_mean[["Batteries"]], tech_mean[["Electric Vehicles"]], tech_mean[["Wind"]], tech_mean[["Solar"]], tech_mean[["Electric Grid"]],
                        tech_mean[["Green Hydrogen"]], tech_mean[["Geothermal"]]),
                sprintf("Fossil fuels average %.0f; the United States (%.0f) and Canada (%.0f) are highest, mostly through oil and gas programmes.",
                        fos_mean, fos_ctry[["USA"]], fos_ctry[["CAN"]]),
                "Priorities are broadly shared: the battery and EV chain is above each economy's own average almost everywhere."),
    implication = "Governments crowd into the same battery and EV supply chain; hydrogen strategies have not yet turned into instruments that cover its binding constraints.")

add("ips_03_stages", ipp_plot_stage(stg, INK, FAM), 3.2,
    sprintf("Policy is strongest at deployment (%.0f) and weakest where need is highest: mining (%.0f) and recycling (%.0f)",
            stg$strength[stg$stage == "Deployment"], stg$strength[stg$stage == "Extraction"], stg$strength[stg$stage == "Recovery"]),
    "Mean policy strength and AIB need by supply-chain stage, clean technologies, all economies",
    c(note_ips, "Need: the AIB Explorer's need score for each country x technology x stage (0-1), shown x 100.", note_depth),
    data = stg, kicker = "Where in the supply chain",
    bullets = c(sprintf("Deployment %.0f, assembly %.0f, components %.0f, refining %.0f, extraction %.0f, recovery %.0f.",
                        stg$strength[stg$stage == "Deployment"], stg$strength[stg$stage == "Assembly"], stg$strength[stg$stage == "Components"],
                        stg$strength[stg$stage == "Refining"], stg$strength[stg$stage == "Extraction"], stg$strength[stg$stage == "Recovery"]),
                sprintf("Need runs the other way: extraction %.0f and recovery %.0f, deployment %.0f.", stg$need[stg$stage == "Extraction"],
                        stg$need[stg$stage == "Recovery"], stg$need[stg$stage == "Deployment"]),
                "The same pattern as the money: 77% of net subsidy value goes to deployment (chart 1.3)."),
    implication = "Design effort follows the familiar demand-side playbook; the upstream and recycling stages that most economies say they need to secure get the least well-aimed policy.")

add("ips_04_types", ipp_plot_share(types, names(IPP_TYPES), IPP_TYPE_COL, INK, FAM, sort_level = "Capital and production subsidies"), 4.35,
    sprintf("%s lean on subsidies; %s on trade and security measures", top_list("Capital and production subsidies"), top_list("Trade and security measures")),
    "Recorded programmes by targeting type, share of each economy's programmes",
    c(note_ips, paste("Types group the 30 instrument archetypes; a programme counts once, under its main instrument.",
                      "EU-level measures (anti-dumping duties, CBAM, Net-Zero Industry Act criteria) appear in the French, German and Italian sets, which lifts their trade share."), note_depth),
    data = types, kicker = "How governments target",
    bullets = c(sprintf("All economies: capital and production subsidies %s, public finance and equity %s, trade and security measures %s, demand creation %s, enabling rules %s, R&D %s.",
                        pc(ty_all[["Capital and production subsidies"]]), pc(ty_all[["Public finance and equity"]]), pc(ty_all[["Trade and security measures"]]),
                        pc(ty_all[["Demand creation"]]), pc(ty_all[["Enabling rules and infrastructure"]]), pc(ty_all[["R&D and demonstration"]])),
                sprintf("Subsidy-heavy: %s. Trade-heavy: %s.", top_list("Capital and production subsidies", TRUE), top_list("Trade and security measures", TRUE)),
                sprintf("Demand creation is largest in %s (%s).", types$name[types$level == "Demand creation"][which.max(types$share[types$level == "Demand creation"])],
                        pc(max(types$share[types$level == "Demand creation"])))),
    implication = "No single tool dominates across the G20, but national toolkits differ sharply; where an economy leans on one type, the constraints that type cannot reach tend to stay uncovered (chart 2.6).")

add("ips_05_breadth", ipp_plot_share(breadth, IPP_BREADTH, IPP_BREADTH_COL, INK, FAM, sort_level = IPP_BREADTH[1]), 4.35,
    sprintf("%s of programmes target one technology at one or two stages", pc(br_all[[IPP_BREADTH[1]]])),
    "Recorded programmes by how many technologies and supply-chain stages they reach",
    c(note_ips, "Breadth counts the technology x stage cells a programme is mapped to.", note_depth),
    data = breadth, kicker = "How narrowly",
    bullets = c(sprintf("Narrow (one technology, one or two stages): %s; one technology across three or more stages: %s.", pc(br_all[[IPP_BREADTH[1]]]), pc(br_all[[IPP_BREADTH[2]]])),
                sprintf("Two to four technologies: %s; five or more: %s.", pc(br_all[[IPP_BREADTH[3]]]), pc(br_all[[IPP_BREADTH[4]]])),
                sprintf("%s of programmes name four or fewer technologies: vertical targeting is the norm across the G20, not the exception.", pc(1 - br_all[[IPP_BREADTH[4]]]))),
    implication = "The debate over picking winners is settled in practice: almost every G20 government targets named technologies and stages, so the question is how well, not whether.")

add("ips_06_constraints", ipp_plot_family(fc, INK, FAM, order = ord), 4.5,
    sprintf("Policy covers finance and infrastructure constraints best; information and state capacity almost never"),
    "Need-weighted coverage of binding constraints by family, clean-technology cells (0-100)",
    c(note_ips, "Coverage: the share of each constraint addressed by the best-fitting recorded policy, weighted by how binding the constraint is in each cell.", note_depth),
    data = fc$by_country, kicker = "Which barriers",
    bullets = c(sprintf("Coverage across all economies: %s.", paste(sprintf("%s %.0f", tolower(families$label[match(fam_ov$family, families$family_id)]), 100 * fam_ov$coverage), collapse = ", ")),
                sprintf("Gateway constraints (the ones that must clear first) go uncovered in %s of demand and revenue cases and %s of supply chain and trade cases.",
                        pc(fam_ov$gate_uncovered_share[fam_ov$family == "demand_revenue"]), pc(fam_ov$gate_uncovered_share[fam_ov$family == "supply_chain_trade"])),
                "Finance constraints are the most often met, because subsidies and loans are the most common tools."),
    implication = "The binding problem in many cells is a buyer, a bankable price or a supply-chain gap, not the cost of capital; money-heavy toolkits leave those gateways open.")

add("ips_07_pattern", ipp_plot_share(pat, IPP_PATTERN, IPP_PATTERN_COL, INK, FAM, sort_level = IPP_PATTERN[["heavy_matched"]],
                                     x_lab = "Share of the economy's supported cells (grey figure: number of supported cells)"), 4.35,
    sprintf("One in %.0f supported cells gets heavy support with a weak fit", 1 / pat_all[[IPP_PATTERN[["heavy_unmatched"]]]]),
    "Clean-technology cells with recorded policy, by support pattern (share of each economy's supported cells)",
    c(note_ips, "Heavy: intensity 40 or more; matched: strength 25 or more. The grey figure counts supported cells.", note_depth, note_china),
    data = pat, kicker = "Money versus fit",
    bullets = c(sprintf("All economies: heavy and matched %s, heavy with weak fit %s, light %s.", pc(pat_all[[1]]), pc(pat_all[[2]]), pc(pat_all[[3]])),
                sprintf("Heavy but weakly fitted support is most common in %s.", paste(sprintf("%s (%s)", head(pu$name, 4), pc(head(pu$share, 4))), collapse = ", ")),
                sprintf("United States %s and Korea %s of supported cells are heavy and matched.", pc(pat$share[pat$country == "USA" & pat$level == IPP_PATTERN[[1]]]),
                        pc(pat$share[pat$country == "KOR" & pat$level == IPP_PATTERN[[1]]]))),
    implication = "Weak fit is not a lack of money: in Germany, Canada, Italy and China a quarter of supported cells get heavy support that misses the constraint that binds.")

add("ips_08_needgap", ipp_plot_needgap(ng, INK, FAM), 4.35,
    sprintf("Of %d high-need clean-technology cells, %d have strong policy and %d have none", n_high, ngv(IPP_BAND[4]), ngv(IPP_BAND[1])),
    "High-need cells (AIB need 0.67 or more) by policy strength band, by economy",
    c(note_ips, "Need: AIB Explorer need score per country x technology x stage (0-1).", note_depth),
    data = ng, kicker = "Gaps",
    bullets = c(sprintf("Strong (60+): %d; moderate (25-60): %d; weak (under 25): %d; no recorded policy: %d.", ngv(IPP_BAND[4]), ngv(IPP_BAND[3]), ngv(IPP_BAND[2]), ngv(IPP_BAND[1])),
                "High need is concentrated upstream and in recycling, where policy is thinnest (chart 2.3).",
                sprintf("Even the United States has %d high-need cells without strong policy.", sum(ng$Freq[ng$country == "USA" & ng$band != IPP_BAND[4]]))),
    implication = "The largest gains available are not new money for deployment but well-aimed instruments for the upstream and recovery cells each economy says it needs.")

if (!is.null(sc)) add("ips_09_strength_vs_spending", ipp_plot_scatter(sc, INK, FAM), 3.9,
    sprintf("Strength and spending move together (rank correlation %.2f), with exceptions both ways", rho),
    sprintf("Policy strength (clean technologies) against net subsidy value as a share of GDP, %d economies", nrow(sc)),
    c(note_ips, "Subsidy value: chart 1.1 (2021-2025 average, national governments). Russia (no ledger) and the EU (no strength set) are not shown.", note_china),
    data = sc, kicker = "Design and money",
    bullets = c(sprintf("Spearman rank correlation %.2f across %d economies: a moderate link, with wide scatter.", rho, nrow(sc)),
                sprintf("Italy spends the most relative to GDP (%.2f%%) but scores %.0f: the Superbonus is one large, broad deployment credit.",
                        sc$net_pct[sc$name == "Italy"], sc$strength[sc$name == "Italy"]),
                sprintf("India scores %.0f on modest spending (%.2f%% of GDP): production-linked incentives, local-content rules and tariffs cover many constraints cheaply.",
                        sc$strength[sc$name == "India"], sc$net_pct[sc$name == "India"])),
    implication = "Money is neither necessary nor sufficient for strong policy: rules, procurement and trade tools can cover constraints cheaply, and large budgets can miss them.")

deck <- list(
  part_title = "Part 2: How well is policy aimed?",
  part_subtitle = sprintf("Policy strength: how well recorded programmes cover the binding constraints of each technology and supply-chain stage, %d G20 economies", n_c),
  slides = I(slides),
  implications = I(c(
    sprintf("Money helps but does not decide: strength and subsidy value are only moderately related (rank correlation %.2f); what separates strong policy is whether instruments reach the constraint that binds.", rho),
    sprintf("Policy clusters at deployment and in batteries and EVs; upstream (%.0f), recycling (%.0f), hydrogen and geothermal get the least well-aimed policy.",
            stg$strength[stg$stage == "Extraction"], stg$strength[stg$stage == "Recovery"]),
    sprintf("Demand and supply-chain gateways stay open: demand and revenue constraints are %s covered and supply-chain constraints %s, against %s for finance.",
            pc(fam_ov$coverage[fam_ov$family == "demand_revenue"]), pc(fam_ov$coverage[fam_ov$family == "supply_chain_trade"]), pc(fam_ov$coverage[fam_ov$family == "economics_finance"])),
    "Targeting by technology and stage is the norm; heavy but poorly fitted support is common in big spenders.",
    sprintf("Of %d high-need cells, only %d have strong policy: the biggest gains are well-aimed instruments where need is highest.", n_high, ngv(IPP_BAND[4])))),
  caveats = I(c(
    sprintf("Strength is a design-fit score (methodology %s), proposed and not yet externally reviewed; beyond the US pilot, nine sets are reviewed (Japan, Korea, Germany, France, Italy, India, Canada, UK, Australia: facts source-checked, calls signed off by NEIS); China and the other eight sets are draft.", paste(version, collapse = "/")),
    sprintf("Record depth is uneven: %d programmes for the United States, %d to %d elsewhere; a thin record lowers the score.", g("USA", "records"),
            min(sm$records[sm$country != "USA"]), max(sm$records[sm$country != "USA"])),
    "China scores low by design (mature leaders need little); it is not a measure of how much China supports its industries.",
    "Unknown is not zero: cells without records score 0 here, which can understate economies whose policies are not in NIPO or IEA PAMS.",
    "2026 strategies (Japan's Growth Strategy, Korea's K-GX, China's 15th Five-Year Plan, the EU Industrial Accelerator Act) are mostly not yet in the records."))
)
jsonlite::write_json(deck, file.path(out_dir, "slides_ips.json"), auto_unbox = TRUE, pretty = TRUE)
message("Policy-strength cards and slides_ips.json in ", out_dir)
