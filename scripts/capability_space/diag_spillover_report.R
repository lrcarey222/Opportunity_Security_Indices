# Industrial Capability Space diagnostics, Output L (auto spillovers): verdict table, charts and README for the tests of
# the frozen plan docs/capability_space/AUTO_SPILLOVER_TEST_PLAN.md. No model is run here. The plan's reading rules are
# applied again to the ratio files with the rule functions fixed before any result, compared with the labels written by
# the test scripts, and every number in the README is computed from the L*.csv files. Statements in words are guarded by
# must(): if a rerun changes a fact they rest on, the script stops instead of printing a stale sentence. Checks chosen after
# the results were seen (L7) are quoted beside the labels and never change them.
#
# Usage (from the repo root):  Rscript scripts/capability_space/diag_spillover_report.R
# Inputs:  outputs/capability_space/diagnostics/L_auto_spillovers/L1_*.csv ... L7_*.csv; config/capability_space/sources/*.yml (licences)
# Outputs: same folder: L0_verdicts.csv, L_carryover_ratios.png, L_knowledge_use.png, L_first_stage.png, README_L.md

suppressPackageStartupMessages({ library(ggplot2); library(data.table) })
setDTthreads(1)
root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  start <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]), mustWork = FALSE)) else getwd()
  d <- normalizePath(start, winslash = "/", mustWork = FALSE)
  while (dirname(d) != d && !file.exists(file.path(d, "scripts", "utils", "capability_space_io.R"))) d <- dirname(d)
  d
})
source(file.path(root, "scripts", "utils", "capability_space_io.R"))
cfg <- cs_config(cs_find_root(root))
for (f in c("cs_patent_fields.R", "cs_spillover_carryover.R", "cs_spillover_knowledge.R")) source(file.path(cfg$root, "R", "capability_space", f))
say <- function(...) message("[diag_spillover_report] ", ...)
L_DIR <- cs_path(cfg, "diagnostics", "L_auto_spillovers")
rd <- function(name) {
  f <- file.path(L_DIR, name)
  if (!file.exists(f)) stop("Missing ", name, "; run the diag_spillover_* scripts first.")
  d <- utils::read.csv(f, stringsAsFactors = FALSE, na.strings = "", check.names = FALSE)
  as.data.table(d[!duplicated(names(d))])
}
must <- function(ok, what) if (!isTRUE(all(ok))) stop("The README text no longer matches the results: ", what)
one <- function(d) { if (nrow(d) != 1) stop("Expected one row, found ", nrow(d)); d }

# The plan must be the frozen one. Line endings are ignored, so a checkout with CRLF gives the same hash.
PLAN <- file.path("docs", "capability_space", "AUTO_SPILLOVER_TEST_PLAN.md")
FROZEN <- paste0("58d97f06ad9b952a", "4420c4e7dda77faa", "9c4b1a0ca93bfb1e", "f4c0d97da46bd064")
plan_raw <- readBin(file.path(cfg$root, PLAN), "raw", file.size(file.path(cfg$root, PLAN)))
plan_sha <- digest::digest(plan_raw[plan_raw != as.raw(13)], algo = "sha256", serialize = FALSE)
if (plan_sha != FROZEN) stop("The plan file has changed: ", plan_sha)

inv <- rd("L1_inventor_ratios.csv"); irate <- rd("L1_inventor_transition_rates.csv"); same <- rd("L1_movers_same_or_new_firm.csv")
firm <- rd("L2_firm_entry_models.csv"); frate <- rd("L2_firm_entry_rates.csv"); read12 <- rd("L12_carryover_reading.csv")
wk <- rd("L3_worker_ratios.csv")
cit <- rd("L4_citation_ratios.csv"); out <- rd("L4_outside_citations.csv"); who <- rd("L4_who_uses_auto_patents.csv")
fs <- rd("L5_first_stage.csv"); post <- rd("L5_post_effects.csv"); expo <- rd("L5_exposure.csv"); read45 <- rd("L45_knowledge_reading.csv")
tfp <- rd("L6_tfp_spillover_models.csv"); pow <- rd("L6_power.csv")
L7 <- rd("L7_postreview_checks.csv")
must(L7$timing == "chosen after seeing results", "the timing of the checks in L7")

TARGETS <- c("batteries", "grid_storage", "robotics", "defense")
T_LAB <- c(batteries = "Batteries", grid_storage = "Grid storage", robotics = "Robotics", defense = "Defense")
O_LAB <- c(autos = "Autos", aerospace = "Aerospace", metalworking_machinery = "Metalworking and machinery", electrical_equipment = "Electrical equipment",
           semiconductors = "Semiconductors", computing = "Computing", chemicals_polymers = "Chemicals and polymers", medical_devices = "Medical devices")
WIN <- c("2001-2005", "2006-2010", "2011-2015", "2016-2020")
Z <- stats::qnorm(0.975)
f2 <- function(x) ifelse(is.na(x), "not estimable", sprintf("%.2f", x))
ci <- function(r, lo, hi) ifelse(is.na(r), "not estimable", sprintf("%.2f (%.2f to %.2f)", r, lo, hi))
pc <- function(x, k = 1) sprintf(paste0("%+.", k, "f%%"), x)
big <- function(x) format(round(x), big.mark = ",", trim = TRUE)
ord <- function(k) paste0(k, c("st", "nd", "rd", rep("th", 5))[k])
lst <- function(x) if (length(x) < 2) paste(x) else paste(paste(x[-length(x)], collapse = ", "), "and", x[length(x)])

# ---- 1. Rules, applied from the ratio files ----------------------------------------------------------------------------
# Why a label is what it is: every condition of "Supports" that fails, in the plan's order.
why <- function(r, lo, hi, held, need, of, rank, ph, fo, label) {
  if (label == "Supports") return(sprintf("Meets every condition: ratio at least 1.25, interval above 1, holds in %d of %d, %s of 8, unrelated fields clearly smaller", held, of, ord(rank)))
  if (label == "Counts against") return("The whole interval is below 1")
  x <- c(if (r < 1.25) "ratio under 1.25", if (lo <= 1) "interval includes 1",
         if (!is.na(held) && held < need) sprintf("reaches 1.25 in %d of %d windows (%d needed)", held, of, need),
         if (is.na(rank)) "no rank" else if (rank > 3) sprintf("autos rank %s of 8", ord(rank)),
         if (!isTRUE(ph)) if (is.na(ph)) "pharmaceuticals check not estimable" else "pharmaceuticals not clearly smaller",
         if (!isTRUE(fo)) if (is.na(fo)) "food check not estimable" else "food not clearly smaller")
  x <- paste(x, collapse = "; "); paste0(toupper(substr(x, 1, 1)), substr(x, 2, nchar(x)))
}
V <- list()
MEASURE <- c(A1 = "rate ratio, autos over seven comparison origins (1 = no difference)",
             A2 = "1 + change in entry probability over the mean entry rate (1 = no difference; can be negative)",
             A3 = "ratio of move probabilities, auto leavers over other manufacturing leavers (1 = no difference)",
             B1 = "ratio of outside citations, US auto over US comparison patents (1 = no difference)",
             B2 = "percent change in US over foreign patents per standard deviation of exposure (0 = no change)",
             B3 = "elasticity, high against low auto link (0 = no effect)")
row <- function(claim, test, role, target, version, est, lo, hi, label, reason, cases, of, note, holm = c(NA, NA), held = NA, rank = NA, ph = NA, fo = NA, sets = FALSE)
  V[[length(V) + 1]] <<- data.table(claim, test, test_role = role, target, version, estimate = est, ci_low = lo, ci_high = hi, holm_ci_low = holm[1], holm_ci_high = holm[2],
    measure = MEASURE[[test]], windows_or_cohorts_at_1_25 = held, autos_rank_of_8 = rank, pharmaceuticals_clearly_smaller = ph, food_clearly_smaller = fo,
    rule_label = label, main_reason = reason, auto_cases = cases, all_cases = of, cases_note = note, sets_the_verdict = sets)

for (v in c("outside_autos", "all_patents")) {
  # A1 on the log scale, A2 on the ratio scale, as in the test script
  pool1 <- inv[version == v & specification == "main" & contrast == "autos / pooled other seven"]
  pool2 <- firm[version == v & specification == "main" & contrast == "autos / mean of other seven"]
  small <- function(d, tg, u, scale) {
    a <- one(d[target == tg & window == "pooled"]); b <- one(d[target == u & window == "pooled"])
    if (scale == "log") cs_sc_clearly_smaller(a$log_ratio, a$se, b$log_ratio, b$se)
    else cs_sc_clearly_smaller(a$ratio, a$se_change / a$mean_rate, b$ratio, b$se_change / b$mean_rate)
  }
  for (tt in c("A1", "A2")) {
    d <- if (tt == "A1") pool1 else pool2; sc <- if (tt == "A1") "log" else "ratio"
    p <- d[window == "pooled"][match(TARGETS, target)]
    h <- if (tt == "A1") cs_sc_holm(p$log_ratio, p$se) else cs_sc_holm(p$ratio - 1, p$se_change / p$mean_rate)
    h <- if (tt == "A1") exp(h[c("lo", "hi")]) else 1 + h[c("lo", "hi")]
    for (i in seq_along(TARGETS)) {
      m <- p[i]; w <- d[target == m$target][match(WIN, window)]$ratio
      ph <- small(d, m$target, "pharmaceuticals", sc); fo <- small(d, m$target, "food", sc); held <- sum(w >= CS_SC_MIN_RATIO, na.rm = TRUE)
      lab <- cs_sc_read(m$ratio, m$ci_low, m$ci_high, w, m$rank_among_eight, ph && fo)
      if (tt == "A1") { n <- m$movers_tested; of <- n + m$movers_comparison; nt <- "auto inventors who moved; of all movers from the eight origins (ties split)" }
      else { q <- frate[version == v & target == m$target & window == "pooled"]; n <- q[firm_group == "autos"]$entries; of <- m$entries; nt <- "entries by firms with over half of their patents in autos; of all entries by US firms" }
      row("Carry-over", tt, "primary", m$target, v, m$ratio, m$ci_low, m$ci_high, lab, why(m$ratio, m$ci_low, m$ci_high, held, 3, 4, m$rank_among_eight, ph, fo, lab), n, of, nt,
          unlist(h[i, ]), held, m$rank_among_eight, ph, fo, v == "outside_autos")
      a <- one(read12[version == v & target == m$target & startsWith(test, tt)])
      if (a$label != lab || abs(a$ratio - m$ratio) > 1e-9 || max(abs(c(a$holm_ci_low, a$holm_ci_high) - unlist(h[i, ]))) > 1e-6) stop("Label or interval differs from L12: ", tt, " ", v, " ", m$target)
    }
  }
}
# A3 (supporting). The plan's table is applied as it stands; its window count is written for A1, A2 and B1 only.
W_T <- c(electrical_equipment = "Electrical equipment (includes batteries)", aerospace_defense = "Aerospace and ordnance", machinery = "Machinery (includes robots)")
for (sp in c("main", "main_state")) for (dn in names(W_T)) {
  g <- function(x) one(wk[spec == sp & destination == x & origin == "motor_vehicles"])
  m <- g(dn); u <- lapply(c("pharmaceuticals", "food"), g)
  sm <- vapply(u, function(b) if (is.na(b$ratio)) NA else cs_sc_clearly_smaller(log(m$ratio), m$se_log, log(b$ratio), b$se_log), NA)
  k <- wk[spec == "origin_in_turn" & destination == dn]; rk <- frank(-k$ratio)[k$origin == "motor_vehicles"]
  must(nrow(k) == 8, "eight origins in A3")
  lab <- cs_sc_read(m$ratio, m$lo, m$hi, numeric(), rk, all(sm), need = 0L)
  row("Carry-over", "A3", "supporting", dn, if (sp == "main") "education, age, sex, year" else "the same and state", m$ratio, m$lo, m$hi, lab,
      why(m$ratio, m$lo, m$hi, NA, NA, NA, rk, sm[1], sm[2], lab), m$movers_origin, m$movers, "people who moved from motor vehicles; of all manufacturing leavers who moved there (survey records)", rank = rk, ph = sm[1], fo = sm[2])
}
# B1
MOD <- "controls, US and foreign cited patents"; POOL <- "seven comparison fields, pooled"; COH <- c("1995-2000", "2001-2006", "2007-2012")
b1p <- cit[model == MOD & comparison == POOL]
b1_versions <- setdiff(unique(b1p$version), c("from_pharmaceuticals", "from_food"))
for (v in b1_versions) {
  m <- one(b1p[version == v & cohort == "1995-2012"]); co <- b1p[version == v][match(COH, cohort)]$ratio
  sm <- vapply(c("from_pharmaceuticals", "from_food"), function(u) { b <- one(b1p[version == u & cohort == "1995-2012"]); cs_sc_clearly_smaller(m$log_ratio, m$se_log, b$log_ratio, b$se_log) }, NA)
  rk <- cit[version == v & cohort == "1995-2012" & model == MOD & comparison == "aerospace"]$autos_rank_among_eight
  held <- sum(co >= CS_SC_MIN_RATIO); lab <- cs_sc_read(m$ratio, m$ci_low, m$ci_high, co, rk, all(sm), need = 2L)
  o <- out[version == v & cohort == "1995-2012" & side == "US"]
  row("R&D spillover", "B1", "primary", "all US fields outside the cited patent's own", v, m$ratio, m$ci_low, m$ci_high, lab, why(m$ratio, m$ci_low, m$ci_high, held, 2, 3, rk, sm[1], sm[2], lab),
      o[field == "autos"]$patents, sum(o$patents), "US-invented auto patents; of those of the eight origins", held = held, rank = rk, ph = sm[1], fo = sm[2], sets = v == "main")
  if (one(read45[startsWith(test, "B1") & version == v])$label != lab) stop("Label differs from L45: B1 ", v)
}
# B2: first stage from its two rows, then the rule
rule <- fs[measure == "patent applications" & version == "main" & role == "sets the rule"]
must(nrow(rule) == 2, "two first-stage comparisons")
passes <- all(rule$us_autos_relative_to_series <= 0.9)
if (passes != isTRUE(as.logical(fs$first_stage_passes[1]))) stop("First stage differs from L5_first_stage.csv")
b2 <- one(post[specification == "main" & exposure_to == "autos" & period == "2009-2017"])
b2c <- post[role == "comparison exposure" & specification == "main" & period == "2009-2017"]
flat <- b2$pretrend_p_value >= 0.05 && b2$pretrend_joint_p_value >= 0.05
sim <- cs_sk_similar_break(b2c$log_effect_per_sd, b2c$se_log_effect_per_sd, b2$log_effect_per_sd)
b2_lab <- cs_sk_read_b2(passes, b2$estimate, b2$se, flat, any(sim))
if (one(read45[startsWith(test, "B2") & version == "main"])$label != b2_lab) stop("Label differs from L45: B2")
r_us <- rule[grepl("comparison", series)]$us_autos_relative_to_series; r_for <- rule[series == "foreign autos"]$us_autos_relative_to_series
must(!passes && r_us <= 0.9 && r_for > 0.9, "the first stage passes against US fields and fails against foreign autos")
fall <- function(x) sprintf("%.1f%%", 100 * (1 - x))
row("R&D spillover", "B2", "primary", "US fields outside autos", "main", b2$effect_per_sd_pct, b2$ci_low_pct, b2$ci_high_pct, b2_lab,
    sprintf("First stage failed: US auto applications fell %s against US comparison fields but only %s against foreign autos (10%% needed on both)", fall(r_us), fall(r_for)),
    NA, b2$subclasses, "CPC subclasses", sets = TRUE)
# B3 (supporting): no rule in the plan; the reading is the one its script fixed before estimation
aut <- tfp[term == "autos"]; pa <- pow[source == "autos"]
B3 <- c(main = "1-year changes", main_3y = "3-year changes", main_5y = "5-year changes")
for (s in names(B3)) {
  m <- one(aut[spec == s]); q <- one(pa[spec == s])
  row("R&D spillover", "B3", "supporting", "83 other US manufacturing industries", B3[[s]], m$elasticity_high_vs_low_link, m$elasticity_lo, m$elasticity_hi, paste0("(own rule) ", m$reading),
      sprintf("Too weak: smallest detectable elasticity %.2f, against %.1f set as a generous plausible effect", q$smallest_detectable_elasticity, 0.1), NA, m$industries, "industries; one national auto R&D series")
}
must(aut$industries[aut$spec == "main"] == 83, "83 recipient industries")
V <- rbindlist(V)
lab_of <- function(tt, tg = NULL) V[test == tt & sets_the_verdict & (is.null(tg) | target %in% tg)]$rule_label
verdict <- vapply(TARGETS, function(g) cs_sc_verdict(lab_of("A1", g), lab_of("A2", g)), "")
verdict_rd <- cs_sk_verdict(lab_of("B1"), lab_of("B2"))
V[, claim_verdict := ifelse(claim == "R&D spillover", verdict_rd, verdict[target])]
V[test == "A3", claim_verdict := NA]
# How the README words a B3 label. The label itself (rule_label) stays as the script's own rule gives it.
V[test == "B3", label_note := sprintf("Cannot tell: too weak (script's rule: \"%s\")", sub("^\\(own rule\\) ", "", rule_label))]
write.csv(V, file.path(L_DIR, "L0_verdicts.csv"), row.names = FALSE, na = "")
say("wrote L0_verdicts.csv (", nrow(V), " rows)")

# ---- 2. Charts -----------------------------------------------------------------------------------------------------------
PAL <- c("#257de0", "#f47230"); GREY <- "#9c9c9c"; INK <- "#191919"; INK2 <- "#666666"      # as in diag_anchor_rd.R
theme_l <- theme_minimal(base_size = 10) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = "#e6e6e6", linewidth = 0.3),
        axis.text = element_text(colour = INK2), axis.title = element_text(colour = INK2), strip.text = element_text(colour = INK, face = "bold", hjust = 0),
        legend.position = "none", plot.title = element_text(colour = INK, face = "bold"), plot.subtitle = element_text(colour = INK2),
        plot.title.position = "plot", plot.caption.position = "plot", plot.caption = element_text(colour = INK2, hjust = 0, size = 7.5))
save_png <- function(name, p, h) ggsave(file.path(L_DIR, name), p, width = 9, height = h, dpi = 150, bg = "white")

g <- inv[version == "outside_autos" & window == "pooled" & specification == "main" & target_role == "target" & grepl("/ pooled other seven$", contrast)]
g[, origin := sub(" / .*", "", contrast)]; must(nrow(g) == 32 && !anyNA(g$ratio), "32 ratios in the main chart")
g[, `:=`(panel = factor(sprintf("%s (this test: %s)", T_LAB[target], V[test == "A1" & version == "outside_autos"]$rule_label[match(target, TARGETS)]),
                        sprintf("%s (this test: %s)", T_LAB, V[test == "A1" & version == "outside_autos"]$rule_label)), key = paste(target, origin))]
setorder(g, target, ratio); g[, key := factor(key, unique(key))]
p1 <- ggplot(g, aes(ratio, key, colour = origin == "autos")) +
  geom_vline(xintercept = 1, colour = INK2, linewidth = 0.4) + geom_vline(xintercept = 1.25, colour = "#cfcfcf", linewidth = 0.4) +
  geom_linerange(aes(xmin = ci_low, xmax = ci_high), linewidth = 0.9) + geom_point(size = 2.6) +
  geom_text(data = g[origin == "autos"], aes(x = ci_high, label = sprintf("%.2f", ratio)), hjust = -0.3, size = 3, colour = INK, fontface = "bold") +
  facet_wrap(~panel, scales = "free_y") + scale_y_discrete(labels = function(k) O_LAB[sub("^\\S+ ", "", k)], expand = expansion(add = c(0.6, 0.9))) +
  scale_x_log10(breaks = c(0.1, 0.25, 0.5, 1, 2, 4, 8, 16), labels = function(x) format(x, drop0trailing = TRUE, trim = TRUE)) +
  scale_colour_manual(values = c("TRUE" = PAL[1], "FALSE" = GREY)) +
  labs(title = "How often US inventors from each industry move into four fields", x = "Rate of moving, relative to the other seven industries pooled (log scale; 1 = the same)", y = NULL,
       subtitle = "Autos in blue; dots are ratios, lines 95% intervals. Panel titles give the plan's label for autos in this test only",
       caption = paste0("Test A1, main version: first patent in the field within the next five years, vehicle patents left out; origin windows 2001-05 to 2016-20 pooled.\n",
                        "Dark line = 1; light line = 1.25, the smallest ratio the plan reads as support. Intervals are clustered by firm. Movers from autos: ",
                        paste(sprintf("%s %.0f", tolower(T_LAB), V[test == "A1" & version == "outside_autos"]$auto_cases), collapse = ", "), ".\n",
                        "Overall verdict for all four fields, with the firm test: mixed or unsettled. Checks run after the results: against the four hardware industries alone\n(metalworking, aerospace, electrical equipment, semiconductors), autos show no excess in batteries (",
                        paste(sprintf("%.2f", L7[test == "A1" & check == "against the four hardware origins" & window == "pooled"][match(c("batteries", "defense"), target)]$ratio), collapse = ") or defense ("), ").\nSource: USPTO PatentsView (CC BY 4.0); L1_inventor_ratios.csv, L7_postreview_checks.csv.")) + theme_l
save_png("L_carryover_ratios.png", p1, 7.4)

VL <- c(main = "Main version", no_vehicle_code = "No citing patents with a vehicle code", no_vehicle_code_autos_only = "The same, for autos only", named_fields_only = "Citing patents in named fields only",
        category_known_only = "Citations with a known category only", examiner_included = "Examiner citations kept", firm_groups = "Firm names merged",
        any_holder = "Same-firm citations kept", no_own_field_code = "Citing patent has no code of the cited field")
must(setequal(names(VL), b1_versions), "the list of B1 versions")
k1 <- cit[version == "main" & cohort == "1995-2012" & model == MOD & comparison %in% names(O_LAB)][, .(panel = "A. Main version, against each industry", lab = O_LAB[comparison], ratio, ci_low, ci_high)]
k2 <- b1p[version == "main"][match(COH, cohort)][, .(panel = "B. Main version, by grant years of the cited patents", lab = cohort, ratio, ci_low, ci_high)]
k3 <- b1p[cohort == "1995-2012" & version %in% names(VL)][, .(panel = "C. All grant years, by version", lab = VL[version], ratio, ci_low, ci_high)]
setorder(k1, ratio); setorder(k2, -lab); setorder(k3, ratio)
k <- rbind(k1, k2, k3); k[, lab := factor(lab, unique(lab))]
p2 <- ggplot(k, aes(ratio, lab)) + geom_vline(xintercept = 1, colour = INK2, linewidth = 0.4) +
  geom_linerange(aes(xmin = ci_low, xmax = ci_high), colour = PAL[1], linewidth = 0.9) + geom_point(colour = PAL[1], size = 2.6) +
  geom_text(aes(x = ci_high, label = sprintf("%.2f", ratio)), hjust = -0.35, size = 3, colour = INK) +
  facet_grid(panel ~ ., scales = "free_y", space = "free_y", labeller = label_wrap_gen(24)) + scale_x_continuous(limits = c(0, 1.2), breaks = seq(0, 1.2, 0.25)) +
  labs(title = "How often other fields cite US auto patents, relative to US patents from other industries", y = NULL,
       subtitle = "Dots are ratios, lines 95% intervals; panels B and C compare with the seven industries pooled", x = "Ratio of outside citations within ten years (1 = the same)",
       caption = "Test B1: citations from US-invented patents of a different field and firm to patents granted 1995-2012, controlling for grant year, claims and backward citations.\nThe plan's label for this test: Counts against. The plan makes this test necessary for the R&D claim, so the claim is not supported.\nIts overall label stays mixed or unsettled because the second main test could not be run.\nSource: USPTO PatentsView (CC BY 4.0); L4_citation_ratios.csv.") +
  theme_l + theme(strip.text.y = element_text(angle = 0))
save_png("L_knowledge_use.png", p2, 6.6)

yc <- paste0("y", 2000:2017)
ix <- fs[measure == "patent applications" & version == "main" & series %in% c("US autos", rule$series)]
must(nrow(ix) == 3, "three first-stage series")
ix[, (yc) := lapply(.SD, as.numeric), .SDcols = yc]
ix <- melt(ix, id.vars = c("series", "mean_2005_07"), measure.vars = yc, variable.name = "yy", variable.factor = FALSE)
ix[, `:=`(year = as.integer(sub("y", "", yy)), index = 100 * value / mean_2005_07)]
COLS <- stats::setNames(c(PAL, GREY), c("US autos", "foreign autos", setdiff(rule$series, "foreign autos")))
ends <- ix[year == 2017][, lab := c("US autos" = "US autos", "foreign autos" = "Foreign autos")[series]][is.na(lab), lab := "US comparison fields"][, at := index + c("US autos" = 2, "foreign autos" = -3)[series]][is.na(at), at := index + 1]
p3 <- ggplot(ix, aes(year, index, colour = series)) +
  annotate("rect", xmin = c(2004.5, 2008.5), xmax = c(2007.5, 2011.5), ymin = -Inf, ymax = Inf, fill = "#f2f2f2") +
  annotate("text", x = c(2006, 2010), y = 172, label = c("Before", "After"), colour = INK2, size = 3) +
  geom_line(linewidth = 0.9) + geom_point(size = 1.6) + geom_text(data = ends, aes(y = at, label = lab), hjust = 0, nudge_x = 0.25, size = 3, colour = INK, lineheight = 0.9) +
  scale_colour_manual(values = COLS) + scale_x_continuous(breaks = seq(2000, 2016, 4), expand = expansion(add = c(0.4, 3.4))) + coord_cartesian(ylim = c(60, 175)) +
  labs(title = "US auto patenting fell about as much as foreign auto patenting after 2008", x = "Application year", y = "Patents, 2005-07 average = 100",
       subtitle = sprintf("US autos, 2009-11 against 2005-07: down %s relative to US comparison fields, %s relative to foreign autos", fall(r_us), fall(r_for)),
       caption = paste0("Test B2, first stage. The plan needed a fall of 10% on both comparisons, so the test cannot say anything about the claim. Most of the ", fall(r_us), " is growth in computing\n",
         "and medical patents: without them the fall is ", fall(L7[check == "first stage without computing and medical devices"]$ratio), " (checked after the results). Granted US patents by application year, granted within eight years of filing.\nSource: USPTO PatentsView (CC BY 4.0); L5_first_stage.csv, L7_postreview_checks.csv.")) +
  theme_l + theme(panel.grid.major.y = element_line(colour = "#e6e6e6", linewidth = 0.3), panel.grid.major.x = element_blank())
save_png("L_first_stage.png", p3, 4.8)
say("wrote 3 charts")

# ---- 3. README ---------------------------------------------------------------------------------------------------------------
# Accessors
i1 <- function(tg, con = "autos / pooled other seven", spec = "main", v = "outside_autos", w = "pooled") one(inv[target == tg & contrast == con & specification == spec & version == v & window == w])
c1 <- function(...) { m <- i1(...); ci(m$ratio, m$ci_low, m$ci_high) }
vr <- function(tt, tg, v = "outside_autos") one(V[test == tt & target == tg & version == v])
cv <- function(m) ci(m$estimate, m$ci_low, m$ci_high)
w3 <- function(dn, sp = "main", o = "motor_vehicles") { m <- one(wk[spec == sp & destination == dn & origin == o]); ci(m$ratio, m$lo, m$hi) }
bb <- function(v, co = "1995-2012") { m <- one(b1p[version == v & cohort == co]); ci(m$ratio, m$ci_low, m$ci_high) }
fb <- function(m) sprintf("%s (%s to %s)", pc(m$effect_per_sd_pct), pc(m$ci_low_pct), pc(m$ci_high_pct))
p7 <- function(tt, chk, tg, w = "pooled") one(L7[test == tt & check == chk & target == tg & window == w])
c7 <- function(...) { m <- p7(...); ci(m$ratio, m$lo, m$hi) }
s7 <- function(...) sprintf("%.0f%%", 100 * p7(...)$ratio)
k7 <- function(chk, tg) sum(vapply(WIN, function(w) p7("A1", chk, tg, w)$ratio, 0) >= CS_SC_MIN_RATIO)
md <- function(d) c(paste0("| ", paste(names(d), collapse = " | "), " |"), paste0("|", strrep("---|", ncol(d))), apply(d, 1, function(x) paste0("| ", paste(x, collapse = " | "), " |")))
word <- function(n) c("none", "one", "two", "three", "four")[n + 1]
A1 <- V[test == "A1" & version == "outside_autos"]; A2 <- V[test == "A2" & version == "outside_autos"]; B1 <- one(V[test == "B1" & version == "main"])
SF <- "check: moves to the same firm only"; DF <- "check: moves to the different firm only"; EQ <- "autos / equal-weight mean of other seven"
HW <- "against the four hardware origins"; NC <- "target patent not held by a carmaker"; NC4 <- paste0(NC, ", ", HW); NS <- "target patent not held by a carmaker or large supplier"
CM <- "without chemicals and medical devices"; NOC <- "without computing"; GF <- "without inventors whose main firm is GM or Ford"
HELD <- "movers whose target patents are all held by carmakers or large suppliers"; TOP3 <- "chance that autos rank in the top three of eight"
AS <- "(after seeing results)"

# Numbers used below
ar <- irate[version == "outside_autos" & window == "pooled" & origin == "autos"][match(TARGETS, target)]
pool <- irate[version == "outside_autos" & window == "pooled" & origin != "autos" & target == "batteries"][, share := at_risk / sum(at_risk)]
mv <- same[version == "outside_autos" & window == "pooled" & origin == "autos"][match(TARGETS, target)]
orank <- function(tg) { d <- g[target == tg][order(-ratio)]; paste(sprintf("%s %.2f", O_LAB[d$origin], d$ratio), collapse = ", ") }
fauto <- frate[version == "outside_autos" & window == "pooled" & firm_group == "autos" & target == "batteries"]$firms
fall_us <- frate[version == "outside_autos" & window == "pooled" & target == "batteries"]
strict <- read12[version == "outside_autos" & target_role == "target" & startsWith(test, "A1")]
eqw <- vapply(WIN, function(w) i1("defense", EQ, w = w)$ratio, 0)
us_a <- one(fs[measure == "patent applications" & version == "main" & series == "US autos"])
rel <- function(o) fall(one(fs[measure == "patent applications" & version == "main" & series == paste("US", o)])$us_autos_relative_to_series)
r4 <- vapply(c("metalworking_machinery", "electrical_equipment", "semiconductors", "chemicals_polymers"), function(o) one(fs[measure == "patent applications" & version == "main" & series == paste("US", o)])$us_autos_relative_to_series, 0)
f5 <- p7("B2", "first stage without computing and medical devices", "US auto applications", "2009-11 over 2005-07")$ratio
bea <- function(vv) one(fs[measure == "BEA R&D investment" & startsWith(version, vv) & grepl("^Motor vehicles", series)])$ratio
whf <- who[level == "field of the citing patent"]
useall <- expo[excluded_as_auto == FALSE & citations_classifiable > 0]
main_out <- out[version == "main" & cohort == "1995-2012" & side == "US"]
mo <- function(f) main_out[match(f, field)]$mean_outside_citations
b1eq <- p7("B1", "seven origins given equal weight", "all US fields"); b1hw <- p7("B1", HW, "all US fields")
tr <- function(s) { m <- one(aut[spec == s]); ci(m$elasticity_high_vs_low_link, m$elasticity_lo, m$elasticity_hi) }
con3 <- function(s) { m <- one(tfp[spec == s & term == "autos_minus_mean_of_others"]); sprintf("%.0f (%.0f to %.0f)", m$estimate, m$lo, m$hi) }
nread <- table(aut$reading); see <- pa[design_can_see_ceiling == TRUE]
raw2 <- firm[version == "outside_autos" & window == "pooled" & specification == "main" & contrast == "autos / mean of other seven"][match(TARGETS, target)]
b1fld <- cit[version == "main" & cohort == "1995-2012" & model == MOD & comparison %in% names(O_LAB)]
wall <- wk[origin == "motor_vehicles" & destination %in% names(W_T) & spec != "origin_in_turn"]; wper <- wall[startsWith(spec, "period_") & destination != "electrical_equipment"]
prng <- function(dn) sprintf("%.2f to %.2f", min(wper[destination == dn]$ratio), max(wper[destination == dn]$ratio))
lit <- post[startsWith(specification, "without side-year") & period == "2009-2017"]

# Facts the sentences below rest on
must(verdict == "Mixed or unsettled" & verdict_rd == "Mixed or unsettled", "all verdicts mixed or unsettled")
must(A1$rule_label == c("Supports", "Can't tell", "Can't tell", "Supports") & A2$rule_label == "Can't tell", "carry-over labels")
must(A1$autos_rank_of_8 == c(3, 3, 7, 3), "A1 ranks")
must(V[test == "B1"]$rule_label == "Counts against" & B1$autos_rank_of_8 == 8, "B1 labels")
must(V[test == "A3"]$rule_label == "Can't tell" & !anyNA(V[test == "A3"]$auto_cases) & V[test == "A3"]$auto_cases < 30, "A3 labels")
must(aut$estimate < 0, "every auto productivity coefficient is negative")
must(nrow(see) == 1 && see$spec == "detail_2007_3y" && aut[spec == "detail_2007_3y"]$reading == "no sizeable effect", "one productivity model can see the ceiling")
must(pa[spec %in% names(B3)]$design_can_see_ceiling == FALSE, "the three main productivity designs are too weak")
must(wk[destination == "ordnance_only" & spec == "main" & origin == "motor_vehicles"]$movers_origin == 0, "no movers to ordnance")
for (tg in c("batteries", "defense")) {
  must(vapply(c("computing", "chemicals_polymers", "medical_devices"), function(o) i1(tg, paste("autos /", o))$ci_low > 1, NA), paste("autos above computing, chemicals and medical:", tg))
  h <- p7("A1", HW, tg); must(h$ratio < 1.05 && h$hi >= 1 && h$lo <= 1 && k7(HW, tg) == 0, paste("no excess against hardware:", tg))
  must(vapply(c("main", "check: window only, no other controls", "check: controls fully interacted", "check: every origin of the inventor counts", "check: no earlier target patent of either kind"),
    function(s) i1(tg, spec = s)$ratio > 1.25, NA) & i1(tg, EQ)$ratio > 1.25, paste("above 1.25 in the checks fixed beforehand:", tg))
}
must(p7("A1", HELD, "batteries")$ratio > 0.45 && p7("A1", HELD, "batteries")$ratio < 0.55, "about half of the battery movers on carmaker- or supplier-held patents only")
h <- p7("A1", NC, "batteries"); must(h$lo < 1 && h$hi > 1 && h$ratio < 1.1, "the battery excess disappears without carmaker-held patents")
must(p7("A1", HW, "grid_storage")$hi < 1 && p7("A1", HW, "robotics")$hi < 1, "grid storage and robotics below the hardware origins")
must(k7(NOC, "batteries") == 2 && k7(CM, "defense") == 2 && sum(eqw >= 1.25) == 1, "windows at 1.25 in the narrower comparisons")
must(mv$to_same_firm[1] > mv$movers[1] / 2, "most battery movers stayed in the same firm")
must(b1fld[ci_high >= 1]$comparison == "aerospace", "only the aerospace interval includes 1 in B1")
must(vapply(names(VL), function(v) one(b1p[version == v & cohort == "1995-2012"])$ci_high < 1, NA), "B1 below 1 in every version")
must(L7[test == "B1" & window == "pooled"]$hi < 1, "B1 below 1 in every pooled check run after the results")
h <- p7("B1", HW, "all US fields", "2007-2012"); must(h$ratio < 1 && h$hi > 1, "the last cohort against hardware includes 1")
must(order(-main_out$mean_outside_citations)[1:2] %in% which(main_out$field %in% c("computing", "medical_devices")), "computing and medical devices receive the most outside citations")
must(b1eq$ratio > 0.6 && b1eq$ratio < 0.7 && b1hw$ratio > 0.6 && b1hw$ratio < 0.7 && B1$estimate > 0.45 && B1$estimate < 0.55, "about half, and about two-thirds")
must(r4 > 0.9 & r4 < 1, "a fall of under 10% against four of the seven fields")
must(1 - f5 < 0.1, "the first stage fails against US fields too without computing and medical devices")
must(one(read45[startsWith(test, "B2") & version == "main"])$label_if_the_first_stage_had_passed == "Counts against", "the B2 label had the first stage passed")
must(b2c$exposure_to[sim] == c("electrical_equipment", "semiconductors") & b2c$pretrend_p_value[sim] < 0.001, "two comparison declines, both with trends before 2008")
must(nrow(lit) == 8 && all(lit$ci_high_pct < 0), "all exposures negative without side-year effects")
must(firm[target_role == "target" & window == "pooled" & contrast == "autos / mean of other seven", ci_low <= 1 & ci_high >= 1], "every pooled A2 interval includes 1")
must(raw2[raw_and_model_disagree == TRUE]$target == "robotics", "raw and modelled A2 ratios disagree for robotics only")
must(read12[version == "outside_autos" & target == "batteries" & startsWith(test, "A2"), ratio_2001_2005 < 1 & ratio_2006_2010 < 1 & ratio_2011_2015 > 1.25 & ratio_2016_2020 > 1.25], "A2 battery windows")
must(length(unique(wall$spec)) == 19, "19 worker versions")

# Tables
TN <- c(A1 = "A1 inventors", A2 = "A2 firms", A3 = "A3 workers", B1 = "B1 use of auto knowledge", B2 = "B2 the 2008-09 collapse", B3 = "B3 productivity")
label_table <- function(VT) {
  cases <- ifelse(is.na(VT$auto_cases), sprintf("%s %s", big(VT$all_cases), VT$cases_note), sprintf("%s of %s", big(VT$auto_cases), big(VT$all_cases)))
  o <- data.frame(`Claim or target` = ifelse(VT$test %in% c("A1", "A2"), T_LAB[VT$target], ifelse(VT$test == "A3", W_T[VT$target], "R&D spillover")),
    Test = paste0(TN[VT$test], ifelse(VT$test %in% c("A3", "B3"), paste0(", ", VT$version), "")),
    `Ratio (95% interval)` = ifelse(VT$test == "B2", fb(b2), ci(VT$estimate, VT$ci_low, VT$ci_high)),
    `Interval adjusted for four targets` = ifelse(is.na(VT$holm_ci_low), "", sprintf("%.2f to %.2f", VT$holm_ci_low, VT$holm_ci_high)),
    `Auto cases` = cases, Label = ifelse(is.na(VT$label_note), paste0("**", VT$rule_label, "**"), sub("^(Cannot tell: too weak)", "**\\1**", VT$label_note)), `Main reason` = VT$main_reason, check.names = FALSE)
  if (all(is.na(VT$holm_ci_low))) o[["Interval adjusted for four targets"]] <- NULL
  o
}
ORD <- V[order(match(claim, c("Carry-over", "R&D spillover")), match(target, TARGETS, nomatch = 9), test)]
vt <- label_table(ORD[sets_the_verdict == TRUE]); vs <- label_table(ORD[test %in% c("A3", "B3")])
vd <- data.frame(Claim = c(paste("Carry-over to", tolower(T_LAB)), "R&D spillover"), `First main test` = c(A1$rule_label, B1$rule_label), `Second main test` = c(A2$rule_label, b2_lab),
                 Verdict = paste0("**", c(verdict, verdict_rd), "**"), check.names = FALSE)
wt <- function(tt) {
  d <- read12[version == "outside_autos" & target_role == "target" & startsWith(test, tt)][match(TARGETS, target)]
  o <- data.frame(Window = c("2001-05", "2006-10", "2011-15", "2016-20"), t(as.matrix(d[, paste0("ratio_", sub("-", "_", WIN)), with = FALSE])), row.names = NULL)
  o[-1] <- lapply(o[-1], f2); names(o)[-1] <- T_LAB; o
}
trow <- function(name, chosen, f) { o <- data.frame(Check = name, `Chosen` = chosen, t(vapply(TARGETS, f, "")), check.names = FALSE); names(o)[-(1:2)] <- T_LAB; o }
bef <- function(s, name) trow(name, "before", function(x) c1(x, spec = s)); aft <- function(chk, name) trow(name, "after", function(x) c7("A1", chk, x))
a1chk <- rbind(bef("main", "Main version"), bef("check: window only, no other controls", "No controls except the window"), bef("check: controls fully interacted", "Controls fully interacted"),
  bef("check: every origin of the inventor counts", "Inventor counted in every origin field"), bef("check: no earlier target patent of either kind", "Earlier vehicle patents in the target also exclude"),
  trow("Seven origins given equal weight", "before", function(x) c1(x, con = EQ)), trow("Vehicle patents included", "before", function(x) c1(x, v = "all_patents")),
  bef(SF, "Moves within the same firm"), bef(DF, "Moves to a different firm"), aft(HW, "Against the four hardware industries"),
  aft(NOC, "Without computing"), aft(CM, "Without chemicals and medical devices"), aft(NC, "Target patent not held by a carmaker"), aft(NC4, "The same, against the four hardware industries"),
  aft(NS, "Target patent not held by a carmaker or large supplier"), aft(paste0(NS, ", ", HW), "The same, against the four hardware industries"), aft(GF, "Without inventors at GM or Ford"))
a1top <- a1chk[a1chk$Check %in% c("Main version", "Against the four hardware industries", "Target patent not held by a carmaker"), ]
a1top$Chosen <- c("fixed beforehand", "after seeing results", "after seeing results")
a7w <- do.call(rbind, lapply(list(c(HW, "Four hardware industries only"), c(NOC, "Without computing"), c(CM, "Without chemicals and medical devices"), c(NC, "Not held by a carmaker")), function(k)
  do.call(rbind, lapply(c("batteries", "defense"), function(tg) data.frame(Check = k[2], Target = T_LAB[[tg]], t(vapply(WIN, function(w) f2(p7("A1", k[1], tg, w)$ratio), "")), check.names = FALSE)))))
names(a7w)[-(1:2)] <- c("2001-05", "2006-10", "2011-15", "2016-20")
a2v <- function(s, v = "outside_autos") vapply(TARGETS, function(x) { m <- one(firm[target == x & version == v & window == "pooled" & specification == s & contrast == "autos / mean of other seven"]); ci(m$ratio, m$ci_low, m$ci_high) }, "")
a2chk <- data.frame(Check = c("Main version", "Linear probability model", "Only firms still patenting", "Earlier vehicle patents in the target also exclude", "Vehicle patents included"),
  rbind(a2v("main"), a2v("check: linear probability model"), a2v("check: only firms with a patent in the next window"), a2v("check: no earlier target patent of either kind"), a2v("main", "all_patents")), check.names = FALSE)
names(a2chk)[-1] <- T_LAB
b1chk <- data.frame(Version = VL, Chosen = "before", Ratio = vapply(names(VL), bb, ""), `Autos' rank of 8` = V[test == "B1"][match(names(VL), version)]$autos_rank_of_8, check.names = FALSE)
b1a <- function(name, chk, chosen = "after") data.frame(Version = name, Chosen = chosen, Ratio = c7("B1", chk, "all US fields"), `Autos' rank of 8` = "", check.names = FALSE)
b1chk <- rbind(b1chk, b1a("Seven industries given equal weight", "seven origins given equal weight", "before"), b1a("Against the four hardware industries", HW), b1a("Without computing and medical devices", "without computing and medical devices"),
  b1a("All citations, own field and firm included", "all citations, own field and firm included"), b1a("Any outside citation at all", "any outside citation at all"))
b2chk <- post[exposure_to == "autos" & period == "2009-2017" & role == "check"]
b2chk <- data.frame(Check = sub(" \\(the task's literal list\\)", "", b2chk$specification), `Change per standard deviation of exposure` = vapply(seq_len(nrow(b2chk)), function(i) fb(b2chk[i]), ""), check.names = FALSE)
wchk <- data.frame(Check = c("Main controls", "And state", "Unclustered errors (with state)", "No survey weights (with state)", "Stayers in the denominator (with state)", "Imputed values kept (with state)"),
  t(vapply(c("main", "main_state", "robust_se", "unweighted", "all_workers", "keep_all_allocated"), function(s) vapply(c(names(W_T), "food"), w3, "", sp = s), rep("", 4))), check.names = FALSE)
names(wchk)[-1] <- c(W_T, "Food (unrelated)")
sources <- vapply(c("uspto_patentsview", "census_cps_asec", "bls_tfp_detail", "bls_ip_via_fred", "bea_nipa_rd_investment", "bea_io_summary", "bea_io_detail"), function(id) {
  s <- yaml::read_yaml(file.path(cfg$root, "config", "capability_space", "sources", paste0(id, ".yml")))[["source"]]
  if (s[["source_id"]] != id || is.null(s[["licence"]])) stop("No licence recorded for ", id)
  sprintf("- **%s** (`%s`). Licence: %s. %s", s[["name"]], id, s[["licence"]], gsub("<([a-z]+)>", "[\\1]", s[["citation"]]))
}, "")

# Deviations: numbered in order; an unnamed block title starts each group.
DEV <- list(
"Patent data (A1, A2, B1, B2)" = c(
"*Change.* H02J 15/ fits two rows of the plan's field table. It is counted as grid storage, not electrical equipment.",
sprintf("*Open.* Code ranges follow CPC order, so H02J 3/28 to 3/32 includes 3/322 (batteries on board vehicles). Of those patents, %.0f of %.0f carry a vehicle code and drop out of the main version.",
        p7("fields", "H02J 3/322 patents that carry a vehicle code", "grid_storage", "grants 2001-2025")$auto_cases, p7("fields", "H02J 3/322 patents that carry a vehicle code", "grid_storage", "grants 2001-2025")$auto_total),
"*Open.* Patents without a primary code are kept apart as \"no primary code\", not counted as \"other\". Withdrawn patents are left out.",
"*Open, after seeing data-quality counts but no test result.* Citation pairs repeated in the source are counted once, and marked as the examiner's if any copy is.",
"*Limit.* The source's firm ids were not corrected. It splits GM, Ford, Toyota, Delphi and Tesla over several ids and appears to merge Samsung Electronics into Samsung Display. B1 has a check with merged names; A1 and A2 do not."),
"A1 and A2" = c(
"*Change.* Each inventor belongs to one origin per window: the one of the eight origin fields with most of the inventor's US patents, ties split. Patents in all other fields are ignored in that choice. The plan's text would count the inventor in every origin; that version is in the checks table.",
"*Open.* \"Holds in a window\" means the window's ratio is at least 1.25. The stricter reading would change the defense label in A1 but no verdict.",
"*Open.* \"Clearly smaller\" means the 95% interval of the gap excludes zero, for both pharmaceuticals and food, treating the estimates as independent.",
"*Open.* \"None ever before\" runs to the end of the origin window. In the main version only earlier target patents without a vehicle code exclude an inventor or firm. An inventor counts in an origin through patents made in the US; later patents count wherever they were made.",
"*Change.* The plan's A2 statistic is centred on 0, but its rules are written for ratios centred on 1. The rules are applied to 1 plus the statistic. The model is a logit; a linear model is the check.",
"*Open.* A2 includes every type of organization, universities and government bodies too, and does not require a firm to patent in the next window. Its control for the number of fields counts the plan's fields plus \"other\".",
"*Open.* A2 windows with fewer than 10 entries are not estimated and count as not holding. This affects grid storage in 2001-05 and 2006-10, and robotics and defense in 2001-05.",
"***After** the first run had started, before any result was seen.* The software crashed; models were refitted on one processor thread with saved steps. No model or rule changed.",
sprintf("***After** seeing results.* Auto movers were counted by firm, to look for concentration. GM and Ford account for %s of the battery movers and %s of the defense movers. Without inventors at the two firms the ratios are %.2f and %.2f.",
        s7("A1", "movers whose main firm is GM or Ford", "batteries"), s7("A1", "movers whose main firm is GM or Ford", "defense"), p7("A1", GF, "batteries")$ratio, p7("A1", GF, "defense")$ratio),
"***After** seeing results, following two reviews.* The comparisons with fewer industries, the carmaker filter, the shares of movers and the ranking chance were added, as were the extra B1 and B2 checks marked \"after\". All are in `L7_postreview_checks.csv`. Carmakers and large suppliers are found by a list of names in the code. The only suppliers listed are Bosch, Denso and Delphi, so the share of battery movers inside the car industry is, if anything, understated. The list includes Tesla, Rivian, Lucid, Fisker and Faraday & Future but leaves out other small electric-vehicle firms, and it misses two misspelled GM and Ford names (three battery inventors in one window). No label or verdict changed."),
"A3" = c(
"*Open.* The main years are 2003-2026. Older codes put batteries and semiconductors together, so 1992-2002 is a check only. People under 18 are left out.",
"*Change.* 1994 is left out, because the file does not show who was employed.",
"*Limit.* From 2003 the file does not mark imputed values of the current industry. A flag for the same block of questions is used instead and misses some, so some false moves probably remain.",
"*Open.* Records with imputed job information are dropped in the main version. The model is a logit; linear and Poisson models are checks.",
"*Limit.* Standard errors are clustered by state, because the survey's replicate weights are not in the dataset. For aerospace and machinery with state controls, clustering gave narrower intervals, so both are shown.",
"*Open.* Unrelated destinations, a ranking of origins and four periods were added, following the plan's general rules.",
"*Limit.* The logit drops years or states with no mover to a destination, so samples differ by destination. The 2014 file holds a smaller sample and is kept.",
"***After** the first run had started, before any ratio was seen.* A slow fitting routine was replaced by an equivalent faster one.",
"***After** seeing results.* The movers' occupations, states, households and weights were looked at. No specification was added.",
"***After** seeing results, in this report.* The plan does not say how its rule table applies to A3. It is applied as written, without the window count, which the plan sets only for A1, A2 and B1. The missing pharmaceuticals check then gives \"Can't tell\" for aerospace and machinery. A3 sets no verdict."),
"B1 and the R&D verdict" = c(
"*Open.* \"Outside the field\" uses the primary code, as the plan says, so vehicle work filed elsewhere counts as outside. Leaving it out lowers autos' ratio further.",
"*Open.* \"A different firm\" needs an organization on both patents. A version without any firm condition is in the table.",
"*Limit.* Examiner citations cannot be left out for citing patents granted before 2002, because the source does not mark them. The version with known categories only gives the same answer.",
"*Open.* The industries that use auto patents are shown as patent classes and citing organizations, because no patent-to-industry table is available.",
"*Open.* The three cohorts are 1995-2000, 2001-2006 and 2007-2012. The unrelated check counts citations that come from pharmaceuticals and from food.",
"*Open.* For the R&D claim the plan only says when it is supported. The \"contradicted\" and \"mixed or unsettled\" wording is taken over from the carry-over claim. The plan has always called B1 necessary for the claim; an earlier draft of this file did not say so."),
"B2" = c(
"*Open.* The plan does not list the fixed effects. Year effects for US against foreign patents were added to those in the instructions for this test. Without them, any general decline in US patenting would be blamed on exposure to autos. The version without them has the opposite sign and is in the table.",
"*Change.* Exposure is a share of citations to patents whose field and location are known (1976 on), not of all citations. The all-citations version is in the table.",
"*Limit.* \"Applications\" are granted patents by application year, because applications never granted are not in the data. Only patents granted within eight calendar years count, so that years are comparable.",
"*Open.* Electric propulsion classes (B60L and the rest of B60K) are left out along with the auto classes.",
"*Open.* A patent is US-invented if more than half of its located inventors are in the US. \"Flat before 2008\" needs both a linear and a joint test. A \"similar break\" is a negative effect, with an interval below zero, at least half the size of the auto effect; checks without their own comparison runs use those of the main model.",
"*Open.* The period after the collapse is 2009-2017.",
"*Open.* The year 2008 has its own term and counts as neither before nor after.",
"*Open.* The plan defines only \"supports\" for B2. The script also reads \"counts against\" when the interval is entirely above zero.",
"***After** B1 results existed, before any B2 estimate was viewed.* Three code errors were fixed. No rule or specification changed."),
"B3" = c(
"*Change.* The plan's text describes levels of productivity and R&D stocks. The models use 1-, 3- and 5-year changes, with industry and year effects. No levels model was run.",
"*Open.* R&D stocks lose 15% a year and enter with a one-year lag. Checks use 10% and 20%, and lags of zero and two years.",
"*Limit.* Own R&D is that of a broad industry group, because BEA publishes none for detailed industries. The main model has five R&D sources, because the 1997 tables cannot separate more.",
"*Change.* Supplying industries and technologically close industries are tested in separate models, not one. Technological closeness uses a hand-made table that covers only part of the industries, and same-firm citations are not removed from it.",
"*Open.* Links come from the 1997 input-output table, so they predate the growth years 1998-2023. Purchases the table does not show count as zero. The productivity data end in 2023.",
"*Open.* The plan sets no reading rule for B3. One was set before estimation, with an elasticity of 0.1 as the largest plausible effect. That size is a judgement, not a sourced figure.",
"***After** seeing the first full run.* The check that swaps R&D series was extended to more models, two models without the most linked industry group were added, and a column on the strength of the design was added. No earlier model changed."))
must(all(c("depr_10", "depr_20", "lag_0", "lag_2") %in% aut$spec), "the depreciation and lag checks")
n <- 0; dev <- character()
for (h in names(DEV)) { dev <- c(dev, paste0("**", h, "**"), "", sprintf("%d. %s", n + seq_along(DEV[[h]]), DEV[[h]]), ""); n <- n + length(DEV[[h]]) }

readme <- c(
"# Output L: do US auto capabilities reach other industries?", "",
sprintf("Results of the tests fixed in `%s` before any result was computed. Written by `scripts/capability_space/diag_spillover_report.R`; every test result comes from the `L*.csv` files in this folder. The tests describe patterns. They do not show what caused them.", gsub("\\\\", "/", PLAN)), "",
"Labels and verdicts follow the plan's rules and have not changed. Points marked \"after seeing results\" come from checks chosen once the results were known, most of them suggested by two reviews. They qualify the labels but cannot reset them.", "",
"## 1. The answers", "",
"**Do auto capabilities carry over to batteries, storage, robotics or defense? Mixed or unsettled for all four.**", "",
sprintf("- One of the two main tests supports the claim for batteries and defense. US auto inventors were %.1f and %.1f times as likely as inventors from seven comparison industries to start patenting there. The other test, on firms, can't tell for any target. For grid storage and robotics, both tests can't tell.", A1$estimate[1], A1$estimate[4]),
sprintf("- **The excess depends on who autos are compared with** %s. Auto inventors move to batteries and defense more often than computing, chemicals and medical inventors. They move no more often than other hardware inventors (metalworking, aerospace, electrical equipment and semiconductors): the ratios are %.2f and %.2f.", AS, p7("A1", HW, "batteries")$ratio, p7("A1", HW, "defense")$ratio),
sprintf("- **The battery result is not evidence of carry-over to another industry** %s. About half of the battery movers (%s) appear only on battery patents held by carmakers or large auto suppliers. Without carmaker-held patents the excess disappears: %s.", AS, s7("A1", HELD, "batteries"), c7("A1", NC, "batteries")),
sprintf("- Moves are rare. In five years, %.1f of every 100 auto inventors started patenting in batteries and %.1f in defense, counting those who kept patenting and had no earlier patent in the field.", ar$rate_per_100[1], ar$rate_per_100[4]),
"- \"Defense\" here means patents on weapons, ammunition, armour and naval vessels. It includes civilian firearms and sporting weapons, and leaves out defense electronics and aircraft.", "",
"**Does auto R&D keep other US industries competitive? The claim is not supported. Its label under the plan is mixed or unsettled.**", "",
sprintf("- The plan made use of auto knowledge by other fields a necessary condition for this claim. It was not met. Other US fields cite US auto patents about half as often as patents from the comparison industries (ratio %.2f), or about two-thirds as often when the seven industries count equally (%.2f).", B1$estimate, b1eq$ratio),
sprintf("- The label stays \"mixed or unsettled\" only because the second main test, on the 2008-09 collapse, could not be run as a test. US auto patenting barely fell relative to foreign auto patenting (%s).", fall(r_for)),
"- The supporting productivity test is too weak to add anything.", "",
"## 2. Verdict table", "",
"How the plan reads a result:", "",
"- **Supports**: ratio at least 1.25; 95% interval above 1; reaches 1.25 in three of four windows (A1, A2) or two of three cohorts (B1); autos in the top three of eight; clearly smaller ratios for pharmaceuticals and food.",
"- **Counts against**: the whole interval is below 1.",
"- **No difference from other industries**: the interval includes 1 and rules out 1.25.",
"- **Can't tell**: anything else, including failed checks.", "",
"Carry-over to a target is supported only if both main tests support it, and contradicted only if both count against it. The R&D claim is supported only if both of its main tests support it.", "", md(vd), "",
"A ratio of 1 means no difference from the comparison industries, except in B2 (percent change; 0 = none). The adjusted intervals allow for testing four targets at once (Holm). A2 ratios can be negative because they are 1 plus a change divided by a small average rate.", "", md(vt), "",
"\"Auto cases\" are auto inventors who moved (A1), entries by firms with more than half of their patents in autos (A2), or US auto patents (B1), out of all such cases in the eight industries. Every condition, and the versions with vehicle patents included, is in `L0_verdicts.csv`. The two supporting tests (A3, B3) are in the appendix.", "",
sprintf("**Small counts:** all of A2 (%s entries by auto firms), A1 for grid storage (%.0f auto movers), and all of A3 (%s).", lst(sprintf("%d %s", A2$auto_cases, tolower(T_LAB))), A1$auto_cases[2], lst(sprintf("%d to %s", V[test == "A3" & version == "the same and state"]$auto_cases, c("electrical equipment", "aerospace", "machinery")))), "",
"## 3. The tests", "",
"### A1. Inventors (main test)", "",
"**Compared:** US inventors with more patents in autos than in any of the seven comparison industries, against inventors placed in those industries the same way. The question is how many get a first patent in the target field in the next five years, among inventors who keep patenting.", "",
sprintf("- **\"Auto inventor\" is a loose term.** Patents outside the eight industries are ignored when inventors are placed. Of the auto inventors at risk of a first battery patent, %s had under half of their patents in autos and %s had a single auto patent. Among the battery movers %s had under half, among the defense movers %s %s.",
        s7("A1", "inventors at risk with under half of their patents in autos", "batteries"), s7("A1", "inventors at risk with a single auto patent", "batteries"), s7("A1", "movers with under half of their patents in autos", "batteries"), s7("A1", "movers with under half of their patents in autos", "defense"), AS),
"- **Patents with a vehicle code do not count.** This does not remove all car-battery work: many carmaker battery patents carry no vehicle code and still count as moves.", "",
"![Rate of moving into each field, by industry](L_carryover_ratios.png)", "",
"**Result:**", "",
sprintf("- **%s: %s.** Ratio %s, on %.0f auto movers.", T_LAB, A1$rule_label, vapply(TARGETS, function(x) cv(vr("A1", x)), ""), A1$auto_cases), "",
"**What the two \"Supports\" labels rest on:**", "", md(a1top), "",
sprintf("- **The comparison group.** Computing (%.0f%%), chemicals (%.0f%%) and medical inventors (%.0f%%) make up %.0f%% of the comparison, and they rarely move to these fields. Without computing, batteries still gives %.2f but reaches 1.25 in only %s of four windows. Without chemicals and medical, defense gives %.2f, also in %s of four %s.",
        100 * pool[origin == "computing"]$share, 100 * pool[origin == "chemicals_polymers"]$share, 100 * pool[origin == "medical_devices"]$share, 100 * sum(pool[origin %in% c("computing", "chemicals_polymers", "medical_devices")]$share),
        p7("A1", NOC, "batteries")$ratio, word(k7(NOC, "batteries")), p7("A1", CM, "defense")$ratio, word(k7(CM, "defense")), AS),
sprintf("- **Checks fixed beforehand.** Both ratios stay above 1.25 under the changes of controls and sample chosen before the results. With the seven industries given equal weight, defense is %.2f and reaches 1.25 in only %s of four windows.", i1("defense", EQ)$ratio, word(sum(eqw >= 1.25))),
sprintf("- **Batteries is mainly a within-firm result.** Moves to a different firm alone give %s, which includes 1. Of %.0f auto movers, at least %.0f stayed in the same firm; the true number is higher, because the source splits GM, Ford, Toyota and others over several ids. GM and Ford alone account for %s of the battery movers %s. Leaving out carmaker-held patents is harder on autos than on other industries; the different-firm check treats all industries alike and points the same way.",
        c1("batteries", spec = DF), mv$movers[1], mv$to_same_firm[1], s7("A1", "movers whose main firm is GM or Ford", "batteries"), AS),
sprintf("- **Defense is the reverse:** different firm %s, same firm %s. For %.0f of %.0f movers the defense patents name no organization.", c1("defense", spec = DF), c1("defense", spec = SF), mv$unknown_no_organization_on_target_patents[4], mv$movers[4]),
sprintf("- **The defense label is fragile on two conditions.** If each window's interval also had to be above 1, defense would hold in %s of four windows and read \"Can't tell\"; batteries would still hold in %s. Third place is uncertain too: autos and fourth-placed electrical equipment cannot be told apart (%s). The chance that autos are truly in the top three is about %s for defense and %s for batteries %s.",
        word(strict$windows_also_with_interval_above_1[strict$target == "defense"]), word(strict$windows_also_with_interval_above_1[strict$target == "batteries"]), c1("defense", "autos / electrical_equipment"), s7("A1", TOP3, "defense"), s7("A1", TOP3, "batteries"), AS),
sprintf("- **The unrelated fields are clearly lower, as the rule requires:** pharmaceuticals %.2f, food %.2f. Much of that gap comes from chemicals and medical inventors in the comparison. Without them the ratios are %.2f and %.2f %s.", i1("pharmaceuticals")$ratio, i1("food")$ratio, p7("A1", CM, "pharmaceuticals")$ratio, p7("A1", CM, "food")$ratio, AS),
sprintf("- **Grid storage and robotics** are below the four hardware industries (%.2f and %.2f). For grid storage that is due to electrical equipment; without it the ratio is %.2f %s. With vehicle patents included, grid storage reads \"%s\" (%s), which reflects vehicle-related storage work and sets no verdict. Robotics' rank is fragile (%s of 8, or %s when inventors count in every field), but its ratio is near 1 either way.",
        p7("A1", HW, "grid_storage")$ratio, p7("A1", HW, "robotics")$ratio, p7("A1", "against the hardware origins without electrical_equipment", "grid_storage")$ratio, AS, vr("A1", "grid_storage", "all_patents")$rule_label, c1("grid_storage", v = "all_patents"),
        ord(A1$autos_rank_of_8[3]), ord(i1("robotics", spec = "check: every origin of the inventor counts")$rank_among_eight)), "",
"### A2. Firms (main test)", "",
"**Compared:** US firms with at least 10 patents in a window and none in the target. The question is whether firms with a larger share of auto patents are more likely to get two or more target patents in the next five years than firms with a larger share in the comparison industries.", "",
sprintf("**Result: Can't tell for all four targets.** This is an absence of evidence, not evidence of no carry-over. Only %d of %s US firm-windows have more than half of their patents in autos, and these produced %s entries. For %.0f%% of firm-windows no single origin industry reaches half, so \"a firm fully in autos\" is largely extrapolation.",
        fauto, big(fall_us[firm_group == "all US firms"]$firms), lst(sprintf("%d %s", A2$auto_cases, tolower(T_LAB))), 100 * fall_us[firm_group == "no origin above half"]$firms / fall_us[firm_group == "all US firms"]$firms), "",
sprintf("Any battery difference appears only in the two later windows, and is imprecise. For robotics, the raw rate of firms mostly in autos is %.2f times that of the comparison but the model gives %.2f; the raw figure rests on %d auto entries.", raw2$raw_ratio_majority_firms[3], raw2$ratio[3], A2$auto_cases[3]), "",
"### A3. Workers (supporting, sets no verdict)", "",
sprintf("**Compared:** people in the Census annual survey who worked in motor vehicles last year and in another industry now, against people who left other manufacturing industries, 2003-2026. Only %d auto leavers have clean records.", one(wk[spec == "main" & destination == "machinery" & origin == "motor_vehicles"])$n_origin), "",
sprintf("**Result: Can't tell under the plan's full rule.** Auto leavers moved more often to aerospace (%s, %d movers) and machinery (%s, %d movers). Both meet the ratio, interval and rank conditions. The check on pharmaceuticals cannot be done, because no auto leaver in the sample went there. Electrical equipment shows no clear difference (%s, %d movers).",
        w3("aerospace_defense"), V[test == "A3" & target == "aerospace_defense"]$auto_cases[1], w3("machinery"), V[test == "A3" & target == "machinery"]$auto_cases[1], w3("electrical_equipment"), V[test == "A3" & target == "electrical_equipment"]$auto_cases[1]), "",
"- Batteries, storage and robotics cannot be separated in these data. All the aerospace movers went to aerospace and none to ordnance.",
"- Machinery is not robust: its interval includes 1 without clustering, without survey weights, or with stayers in the denominator. Aerospace stays above 1 in all of these.",
sprintf("- Autos do not stand apart: electronics leavers move to aerospace about as often (%s), and metals leavers to machinery (%s).", w3("aerospace_defense", "origin_in_turn", "electronics"), w3("machinery", "origin_in_turn", "metals")), "",
"### B1. Use of auto knowledge (main test)", "",
sprintf("**Compared:** citations received within ten years by %s US-invented auto patents granted 1995-2012, against patents from the seven comparison industries. Only citations from US-invented patents in a different field and held by a different firm count. The plan treats this test as necessary for the R&D claim but not enough for it.", big(B1$auto_cases)), "",
"![Outside citations to US auto patents, relative to other industries](L_knowledge_use.png)", "",
sprintf("**Result: Counts against.** Ratio %s; autos rank %s of 8. The ratio is below 1 in every cohort (%s) and in every version.", cv(B1), ord(B1$autos_rank_of_8), paste(sprintf("%s: %s", COH, vapply(COH, function(x) bb("main", x), "")), collapse = "; ")), "",
sprintf("- **The size depends on the comparison.** Computing and medical device patents receive the most outside citations (%.1f and %.1f per patent, against %.1f for autos), which lowers autos' ratio against the pooled group. With equal weights it is %s. Against the four hardware industries it is %s; for patents granted 2007-2012 alone it is %s, which includes 1 %s.",
        mo("computing"), mo("medical_devices"), mo("autos"), ci(b1eq$ratio, b1eq$lo, b1eq$hi), ci(b1hw$ratio, b1hw$lo, b1hw$hi), c7("B1", HW, "all US fields", "2007-2012"), AS),
sprintf("- **Auto patents are cited less in general, not only by outsiders** %s. With all citations counted, their own field and firm included, the ratio is %s.", AS, c7("B1", "all citations, own field and firm included", "all US fields")),
sprintf("- They are used less by other fields, not unused: %.0f%% receive at least one outside citation, against %.0f%% to %.0f%% in the other industries.", 100 * main_out[field == "autos"]$share_with_any, 100 * min(main_out[field != "autos"]$share_with_any), 100 * max(main_out[field != "autos"]$share_with_any)),
sprintf("- Against single industries the ratio runs from %.2f (%s) to %.2f (%s). Only the aerospace interval includes 1 (%s).", min(b1fld$ratio), tolower(O_LAB[b1fld[which.min(ratio)]$comparison]), max(b1fld$ratio), tolower(O_LAB[b1fld[which.max(ratio)]$comparison]), ci(b1fld[comparison == "aerospace"]$ratio, b1fld[comparison == "aerospace"]$ci_low, b1fld[comparison == "aerospace"]$ci_high)),
sprintf("- The four carry-over targets make %.1f%% of the outside citations to US auto patents. %.0f%% of the outside citations come from patents with no vehicle code; the rest are partly vehicle work filed under another field.", 100 * sum(whf[code %in% TARGETS]$share_of_autos_total),
        100 * sum(whf$of_which_citing_patent_has_no_vehicle_code) / sum(whf$citations_to_us_autos)), "",
"### B2. The 2008-09 auto collapse (main test)", "",
"**Compared:** the idea was to see whether US fields that cited US auto patents most lost ground to foreign inventors after US auto R&D fell. The plan required one thing first: US auto patent applications must have fallen at least 10% relative to both US comparison fields and foreign autos.", "",
"![US auto patent applications against US comparison fields and foreign autos](L_first_stage.png)", "",
sprintf("**Result: Uninformative.** The first condition failed. US auto applications went from %s to %s a year, a fall of %s. That is %s down against US comparison fields, but only %s against foreign autos, which fell almost as much.", big(us_a$mean_2005_07), big(us_a$mean_2009_11), fall(us_a$ratio), fall(r_us), fall(r_for)), "",
sprintf("- **Even the %s is mostly growth elsewhere.** Taken one industry at a time, US autos fell %s against medical devices, %s against computing and %s against aerospace, a small field. Against the other four the fall is %s to %s. Without computing and medical devices the fall is %s, so the condition would fail on both comparisons %s.", fall(r_us), rel("medical_devices"), rel("computing"), rel("aerospace"), fall(max(r4)), fall(min(r4)), fall(f5), AS),
sprintf("- US motor-vehicle R&D spending did fall over the same years, by %.0f%% in current dollars and %.0f%% after inflation (BEA). The drop was real but did not show up as a drop specific to US auto patents.", 100 * (1 - bea("current")), 100 * (1 - bea("real"))),
sprintf("- **For the record only, not evidence on the claim:** fields one standard deviation more exposed to US auto patents changed by %s against foreign inventors in 2009-17. Had the first condition been met, the script's rule would have read this as counting against the claim. The trend before 2008 is flat (p = %.2f). %s show a decline of their own when used as the exposure, but those declines began before 2008. Exposure is tiny: on average %.1f%% of a field's citations go to US auto patents.",
        fb(b2), b2$pretrend_p_value, lst(c("Electrical equipment", "semiconductors")), 100 * mean(useall$exposure_autos)), "",
"### B3. Industry productivity (supporting, sets no verdict)", "",
sprintf("**Compared:** productivity growth in %d US manufacturing industries that buy more or less from the auto industry, as auto R&D grew faster or slower, 1998-2023.", aut$industries[aut$spec == "main"]), "",
sprintf("**Result: too weak to say anything.** The elasticity is %s with 1-year, %s with 3-year and %s with 5-year changes. The smallest effects these three designs could detect are %.2f, %.2f and %.2f, against 0.1 chosen as a generous plausible size. There is one national auto R&D series, and the link to autos differs across only about %.1f industry groups in effective terms.",
        tr("main"), tr("main_3y"), tr("main_5y"), pa[spec == "main"]$smallest_detectable_elasticity, pa[spec == "main_3y"]$smallest_detectable_elasticity, pa[spec == "main_5y"]$smallest_detectable_elasticity, pa[spec == "main"]$groups_effective), "",
sprintf("- **Against the other R&D industries**, the plan's comparison, autos' coefficient less the others' average is %s, %s and %s for 1-, 3- and 5-year changes (in the model's own units, not elasticities). All three intervals include zero.", con3("main"), con3("main_3y"), con3("main_5y")),
sprintf("- **One check could have detected 0.1** (links from 2007, overlapping 3-year changes; smallest detectable %.2f). It gives %s. It still rests on one national R&D series and about two effective industry groups.", see$smallest_detectable_elasticity, tr("detail_2007_3y")), "",
"## 4. What this does not show", "",
"- **Not cause.** None of the tests shows that auto experience caused a move, or what would happen if US auto manufacturing disappeared.",
"- **Not know-how outside patents.** Production skills and defense work are often never patented. A1, A2, B1 and B2 miss them.",
"- **Not benefit.** A1 to A3 show movement, and B1 shows use of knowledge. Neither shows that the receiving industry was better off.",
"- **Not evidence of no effect.** A2 and B3 had very little power, and B2 did not work as a test. Their silence should not be read as a finding.",
"- **Not only independent industries.** A move into batteries can still be car makers preparing for electric vehicles, even with vehicle patents left out.",
sprintf("- **Not only military work.** The plan's defense field is weapons, ammunition, armour and naval vessels by patent class. It includes civilian firearms and sporting weapons: firearms, bows and air guns are %s of its patents, naval vessels %s. It misses defense electronics and aircraft.",
        s7("fields", "defense field: firearms, bows and air guns (F41A, F41B, F41C)", "defense", "grants 2001-2025"), s7("fields", "defense field: primary code B63G", "defense", "grants 2001-2025")),
sprintf("- **Not much about the electricity grid.** The plan's grid storage field is small, and %s of its patents cover general battery and solar charging circuits.", s7("fields", "grid storage field: battery and solar charging circuits (H02J 7/34, 7/35)", "grid_storage", "grants 2001-2025")),
"- **Not exact identities.** Inventor ids are assigned by an algorithm. Some different people with the same name are probably merged, which creates false moves for every industry.", "",
"## 5. Deviations from the plan", "",
"The plan file was not edited. Items marked *open* are choices the plan leaves open; items marked *change* depart from its text. All were decided **before** results were seen unless marked **after**. The timing is as recorded by the people and scripts that ran each test.", "",
dev,
"## 6. Sources and licences", "",
"Patent fields, inventor groups, counts and ratios are this module's own calculations from the PatentsView tables; PatentsView does not endorse them.", "",
unname(sources), "",
"## 7. The plan file and the output files", "",
sprintf("sha256 of `%s`, recomputed when this file was written: %s. It matches the frozen version, so the plan is unchanged. The file was not yet under version control when the tests ran, so its date rests on its time stamp.", gsub("\\\\", "/", PLAN), plan_sha), "",
"| File | Content |", "|---|---|", "| `L0_verdicts.csv` | Every rule applied, condition by condition |", "| `L1_*.csv`, `L2_*.csv`, `L12_carryover_reading.csv` | A1 and A2: rates, every model run, readings |",
"| `L3_*.csv` | A3: moves and every model run |", "| `L4_*.csv`, `L5_*.csv`, `L45_knowledge_reading.csv` | B1 and B2: citations, first stage, exposure, every model run, readings |", "| `L6_*.csv` | B3: every model run and the strength of the design |",
"| `L7_postreview_checks.csv` | Checks chosen after seeing results, and what the defense and grid storage fields hold |", "",
"## Appendix: check tables", "",
"\"Chosen\" says whether a check was fixed before the results or added after seeing them.", "",
"### A1. Inventors", "",
"By origin window (ratio; the plan needs 1.25 in three of four):", "", md(wt("A1")), "",
"The eight industries, each against the other seven:", "", sprintf("- %s: %s.", T_LAB, vapply(TARGETS, orank, "")), "",
sprintf("For batteries, autos cannot be told apart from metalworking (%s) or semiconductors (%s), and are below electrical equipment (%s). For defense, they are far below aerospace (%s) and level with metalworking (%s).",
        c1("batteries", "autos / metalworking_machinery"), c1("batteries", "autos / semiconductors"), c1("batteries", "autos / electrical_equipment"), c1("defense", "autos / aerospace"), c1("defense", "autos / metalworking_machinery")), "",
"Checks, four windows pooled:", "", md(a1chk), "",
"The checks chosen after seeing results, by window (ratio):", "", md(a7w), "",
"### A2. Firms", "",
"By origin window (ratio; \"not estimable\" means fewer than 10 entries):", "", md(wt("A2")), "",
"Checks, all fixed beforehand; every interval includes 1:", "", md(a2chk), "",
"### Supporting tests: labels", "",
"In B3 the figure is an elasticity (0 = no effect), and the plan sets no rule. The label in quotation marks is the one the script's own rule gives.", "", md(vs), "",
"### A3. Workers", "",
sprintf("Checks (6 of %d; the rest are in `L3_worker_ratios.csv`):", length(unique(wall$spec))), "", md(wchk), "",
sprintf("- By six-year period the ratios swing widely on %d to %d movers: aerospace %s, machinery %s.", min(wper$movers_origin), max(wper$movers_origin), prng("aerospace_defense"), prng("machinery")),
"- The narrower intervals with imputed values kept are not real precision: many of those \"moves\" are created by the imputation.", "",
"### B1. Use of auto knowledge", "",
"Every version reads \"Counts against\" where the plan's rule is applied, and every interval is below 1.", "", md(b1chk), "",
"### B2. The 2008-09 collapse", "",
"For the record only; the first condition failed, so none of these tests the claim.", "", md(b2chk), "",
"The one clearly negative figure, without US-against-foreign year effects, is negative for all seven comparison industries too. That points to a general decline of the US share of patents, not to autos.", "",
"### B3. Industry productivity", "",
sprintf("The auto coefficient is negative in all %d models that include it. By the script's own rule, %d read \"cannot tell\", %d \"no sizeable effect\" and %d \"counts against\". The last group should not be taken at face value: they reuse overlapping years, and swapping the R&D series between industries gives results as large in %.0f%% to %.0f%% of cases.",
        nrow(aut), nread[["cannot tell"]], nread[["no sizeable effect"]], nread[["counts against"]], 100 * min(aut[reading == "counts against"]$p_source_permutation), 100 * max(aut[reading == "counts against"]$p_source_permutation)))
if (any(grepl("\\bNA\\b|NaN|not estimable\\)", readme))) stop("A missing number reached the README: ", paste(grep("\\bNA\\b|NaN", readme, value = TRUE), collapse = " / "))
writeLines(readme, file.path(L_DIR, "README_L.md"), useBytes = TRUE)
say("wrote README_L.md; plan sha256 ", plan_sha)
