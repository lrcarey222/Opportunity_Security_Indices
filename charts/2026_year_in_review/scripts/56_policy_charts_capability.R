# Chart family 5: 5F industrial ambition (IPS strength) versus industrial capability (AIB competitive position), plus the
# strategic-need variant (the IPS policy-gap quadrants) and an opportunity variant. Reads cells.csv (scripts/50).
# Usage: Rscript scripts/56_policy_charts_capability.R   (POL_ONLY=<regex> renders a subset)
source(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])), "lib_render.R"))
source(yir_path("R", "policy_data.R")); source(yir_path("R", "policy_charts.R"))
FAMD <- "05_industrial_policy"
rend <- function(id, ...) if (!nzchar(Sys.getenv("POL_ONLY")) || grepl(Sys.getenv("POL_ONLY"), id)) yir_render(id, ...)
cl <- utils::read.csv(yir_processed(FAMD, "cells.csv"), stringsAsFactors = FALSE)
TECH7 <- c("Batteries", "Solar", "Electric Grid", "Nuclear", "Wind", "Electric Vehicles", "Green Hydrogen")
PROD4 <- c("Extraction", "Refining", "Components", "Assembly")   # stages where the AIB competitive position applies
x <- cl[cl$tech %in% TECH7 & cl$stage %in% PROD4 & !is.na(cl$competitive_position_score), ]
# Capability = the country's rank on the AIB competitive-position score among the 19 IPS countries in the same cell
# (0 = weakest, 1 = strongest). The AIB's own percentile is over ~220 countries, where almost every G20 economy sits in
# the top quartile, so it cannot separate these countries.
x$competitive_position_percentile <- stats::ave(x$competitive_position_score, x$tech, x$stage, FUN = function(v) (rank(v) - 1) / (length(v) - 1))
agg <- do.call(rbind, lapply(split(x, paste(x$country, x$tech)), function(d) data.frame(country = d$country[1], tech = d$tech[1],
  cp_pct = mean(d$competitive_position_percentile), strength = mean(d$strength), fiscal = if (all(is.na(d$fiscal_usd2024))) NA else sum(d$fiscal_usd2024, na.rm = TRUE),
  n_stages = nrow(d))))
agg$col <- pol_key_col(agg$country)
key <- agg$country %in% POL_KEY
agg$lab <- ifelse(key & (agg$strength >= 35 | (!is.na(agg$fiscal) & agg$fiscal >= 1e9) | (agg$cp_pct >= 0.9 & agg$country %in% c("CHN", "KOR", "JPN"))),
                  paste(trimws(pol_country_label(agg$country)), pol_tech_label(agg$tech)), "")
r_all <- pol_cor(agg$cp_pct, agg$strength); r_cell <- pol_cor(x$competitive_position_percentile, x$strength)
gp <- stats::aggregate(cbind(g = competitive_position_percentile, strength) ~ country + tech, data = cl[cl$tech %in% TECH7 & cl$stage %in% PROD4 & !is.na(cl$competitive_position_percentile), ], FUN = mean)
r_global <- pol_cor(gp$g, gp$strength)
message(sprintf("5F: Spearman within-sample rank %.2f (n %d); AIB global percentile %.2f; cell level %.2f", r_all[["r"]], r_all[["n"]], r_global[["r"]], r_cell[["r"]]))
hs <- mean(agg$strength)
quad <- with(agg, table(cp = ifelse(cp_pct >= 0.5, "high capability", "low capability"), st = ifelse(strength >= hs, "above-average strength", "below-average strength")))
utils::write.csv(agg, yir_processed(FAMD, "capability_vs_strength_country_tech.csv"), row.names = FALSE)
SRC <- "Sources: NEIS Industrial Policy Strength module (0.9.0); AIB Explorer strategic position table (competitive position, strategic need, industrial opportunity); NEIS subsidy-value ledgers."
NOTE <- paste("Note: Country-technology pairs, 7 technologies, means over Extraction, Refining, Components and Assembly (the stages where the AIB",
              "competitive position applies). Capability = rank on the AIB competitive-position score among the 19 countries in each cell (0 weakest, 100 strongest). Bubble area = producing-stage",
              "subsidy value 2021-25 (diamonds: none measured; Russia unknown). Weak capability does not imply poor policy: catching up or",
              "securing supply can justify support exactly where capability is thin. Strength is need-coverage, so leaders (China) need less.")
cm <- list(coverage = "19 countries x 7 technologies x 4 producing stages", vintage = "IPS 0.9.0 (2026-11-30); AIB strategic_position_tbl (stages worktree, the table IPS used)",
  caveats = c("Strength is need-coverage: by construction leaders with few uncovered constraints score lower.", "Record depth differs by country.",
              "Capability is a within-sample rank (19 countries) of the AIB competitive-position score; with the AIB percentile over ~220 countries instead the correlation is similar or stronger (see finding)."),
  event_link = "Moment 5: whether 2026 strategies reinforce strengths (Korea batteries, Japan materials) or try to build new capability (US, EU, India).",
  question_2027 = "Will countries with strong policy but weak capability (US and EU in batteries and solar midstream) show capacity additions in 2027?",
  data_quality = "medium", originality = "high: joins two NEIS frameworks that are built to be independent (need never enters strength)")
xfmt <- function(v) paste0(round(100 * v), "th")
rend("05F_capability_vs_strength", FAMD, function() pol_bubbles(agg, "cp_pct", "strength", "Existing capability: rank among the 19 countries on the AIB competitive-position score",
       "Policy strength (0-100)", family = FAM, size_col = "fiscal", size_lab = "Producing-stage spending, 2024 USD a year", size_breaks = c(1e8, 1e9, 5e9),
       size_fmt = function(b) yir_usd(b), vline = 0.5, hline = hs, label_col = "lab", xlim = c(0, 1), ylim = c(0, 75),
       quad_labels = data.frame(x = c(0.02, 0.98, 0.02, 0.98), y = c(74, 74, hs - 2, hs - 2), hj = c(0, 1, 0, 1),
                                lab = c("Building new capability", "Reinforcing strength", "Little capability, little policy", ""))) +
       ggplot2::scale_x_continuous(limits = c(0, 1), labels = function(v) paste0(round(100 * v))), body_h = 4.9,
  title = "Policy strength mostly reinforces capability that already exists",
  subtitle = sprintf("Policy strength vs existing capability by country and technology (Spearman r = %.2f; dashed lines: 50th percentile, mean strength)", r_all[["r"]]),
  notes = NOTE, source = SRC, data = agg,
  meta = c(cm, list(measures = "IPS strength (y) against the AIB competitive-position percentile (x) per country-technology pair, producing stages.",
    finding = sprintf("Capability and strength are %s related (Spearman r = %.2f, n = %d pairs; cell level r = %.2f, n = %d; with the AIB global percentile r = %.2f). Pairs above mean strength with below-median capability: %d; above both: %d. China is the exception: top capability, low strength by design.",
                      ifelse(abs(r_all[["r"]]) < 0.2, "barely", ifelse(r_all[["r"]] > 0, "positively", "negatively")), r_all[["r"]], r_all[["n"]], r_cell[["r"]], r_cell[["n"]], r_global[["r"]],
                      quad["low capability", "above-average strength"], quad["high capability", "above-average strength"]),
    publication = TRUE, recommended = FALSE, variant_of = NULL, headline = "Policy strength mostly reinforces capability that already exists")))

# Cell-level analytical view coloured by the AIB strategic choice.
choice_col <- c(catch_up = YIR_COL[["accent"]], preserve = YIR_COL[["blue"]], accelerate = YIR_COL[["green"]], secure = YIR_COL[["rose"]],
                partner = YIR_COL[["nuclear"]], watch = YIR_COL[["other"]], not_assessed = YIR_COL[["missing_line"]])
x$col <- unname(choice_col[x$aib_choice]); x$facet <- factor(x$stage, levels = PROD4)
bych <- stats::aggregate(strength ~ aib_choice, data = x, FUN = mean)
rend("05F_capability_vs_strength_analytical", FAMD, function() pol_bubbles(x, "competitive_position_percentile", "strength", "Capability rank among the 19 countries",
       "Policy strength (0-100)", family = FAM, xlim = c(0, 1), ylim = c(0, 90), facet = "facet") +
       ggplot2::scale_x_continuous(limits = c(0, 1), breaks = c(0, .5, 1), labels = c("0", "50", "100")), body_h = 3.6,
  title = "Cell by cell: preserve, secure and catch-up cells carry the strongest policy",
  subtitle = "Strength vs capability for every country x technology x producing stage, coloured by the AIB strategic choice",
  notes = c(NOTE, sprintf("Colours: catch up orange, preserve blue, accelerate green, secure rose, partner purple, watch grey. Mean strength by choice: %s.",
                          paste(sprintf("%s %.0f", bych$aib_choice, bych$strength), collapse = ", "))),
  source = SRC, data = x[, setdiff(names(x), "col")],
  meta = c(cm, list(measures = "Cell-level strength vs capability, by stage, coloured by AIB choice.",
    finding = paste("Mean strength by AIB choice:", paste(sprintf("%s %.1f", bych$aib_choice, bych$strength), collapse = ", ")),
    publication = FALSE, variant_of = "05F_capability_vs_strength", headline = "Cell by cell: preserve, secure and catch-up cells carry the strongest policy")))

# Security / need variant: the IPS policy-gap quadrants (need high at 0.67, strength high at 60), all six stages.
n <- cl[cl$tech %in% TECH7 & !is.na(cl$need), ]
n$col <- pol_key_col(n$country)
qn <- table(factor(n$quadrant, levels = c("major_policy_gap", "supported_priority", "limited_need", "possible_over_support")))
n$lab <- ifelse(n$quadrant == "supported_priority", paste(trimws(pol_country_label(n$country)), pol_tech_label(n$tech), n$stage), "")
rend("05F_need_vs_strength", FAMD, function() pol_bubbles(n, "need", "strength", "AIB strategic need (supply-chain need; deployment need at Deployment)",
       "Policy strength (0-100)", family = FAM, vline = 0.67, hline = 60, xlim = c(0, 1), ylim = c(-8, 90), label_col = "lab",
       quad_labels = data.frame(x = c(0.98, 0.98, 0.02, 0.02), y = c(89, -2.5, -2.5, 89), hj = c(1, 1, 0, 0),
         lab = c(sprintf("Supported priority (%d)", qn[["supported_priority"]]), sprintf("Major policy gap (%d)", qn[["major_policy_gap"]]),
                 sprintf("Limited need (%d)", qn[["limited_need"]]), sprintf("Possible over-support (%d)", qn[["possible_over_support"]])))), body_h = 4.6,
  title = "Almost every high-need cell falls short of strong policy",
  subtitle = "Policy strength vs AIB strategic need, every country x technology x stage (the index's own policy-gap quadrants)",
  notes = c("Note: Quadrant thresholds are the index's own (need 0.67 = the AIB decision threshold; strength 60 = high). Need comes from the AIB analysis and never enters strength. Cells without an AIB need score are omitted. 7 clean technologies, 19 countries.",
            "Strength is need-coverage by draft, unreviewed judgements; record depth differs by country (US deepest)."),
  source = SRC, data = n[, setdiff(names(n), "col")],
  meta = c(cm, list(measures = "IPS policy-gap quadrants: strength vs AIB strategic need per cell.",
    finding = sprintf("Of %d scored high-need cells, %d are major policy gaps and %d supported priorities; %d cells are possible over-support.",
                      qn[["major_policy_gap"]] + qn[["supported_priority"]], qn[["major_policy_gap"]], qn[["supported_priority"]], qn[["possible_over_support"]]),
    publication = FALSE, variant_of = "05F_capability_vs_strength", headline = "Almost every high-need cell falls short of strong policy")))

o <- x[!is.na(x$industrial_opportunity), ]; o$col <- pol_key_col(o$country)
r_o <- pol_cor(o$industrial_opportunity, o$strength)
rend("05F_opportunity_vs_strength", FAMD, function() pol_bubbles(o, "industrial_opportunity", "strength", "AIB industrial opportunity (0-1)", "Policy strength (0-100)",
       family = FAM, xlim = c(0, 1), ylim = c(0, 90)), body_h = 4,
  title = "Policy strength tracks industrial opportunity only weakly",
  subtitle = sprintf("Strength vs AIB industrial opportunity, country x technology x producing stage (Spearman r = %.2f)", r_o[["r"]]),
  notes = c(NOTE), source = SRC, data = o[, setdiff(names(o), "col")],
  meta = c(cm, list(measures = "Cell-level strength vs AIB industrial opportunity.", finding = sprintf("Spearman r = %.2f (n = %d).", r_o[["r"]], r_o[["n"]]),
    publication = FALSE, variant_of = "05F_capability_vs_strength", headline = "Policy strength tracks industrial opportunity only weakly")))
