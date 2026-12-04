# Part of 02_draw_charts.R (sourced after chart 7): charts of the 25 November 2026 USTR Section 301 structural-excess-
# capacity proposals. PROPOSED, NOT IN FORCE: every value is a scenario on top of the 4 December statutory regime.
# Titles quote the numbers in the CSVs (01_build_data.R / 01b_ustr_proposal.R), so the wording follows the data.

source(file.path(repo_root, "R", "trade_fence_explainer", "ustr_charts.R"))
if (has("16_ustr_proposal_cells.csv")) {
  src_ustr <- "Sources: NEIS analysis of the USTR determinations and proposed actions of 25 November 2026 in the 14 Section 301 structural-excess-capacity investigations (pre-publication Federal Register notices and annexes, ustr.gov); Trade War Tracker engine statutory rates on 4 December 2026; US Census 2024 imports; Commerce AD/CVD deposits."
  prop_note <- "Proposed actions, not in force (comments due 5 January 2027, hearings from 25 January 2027). Each notice's 'up to' rate is added to the 4 December statutory regime, net of MFN and existing Section 301 tariffs (EU, Japan, Korea, Switzerland, Taiwan) or of existing Section 301 tariffs (the others), and net of only the forced-labour Section 301 duty for China; each notice's annex and the listed Section 232 goods are exempt, except for China. Assumptions: DATA_GAPS.md rows 28-35."
  uc <- rd("16_ustr_proposal_cells.csv")
  up <- rd("16_ustr_proposal_partners.csv")
  uv <- rd("05_ustr_proposal_verdict_counts.csv")
  ub <- rd("16_ustr_proposal_benchmarks.csv")
  bk <- function(s, g) ub$tri[ub$scenario == s & ub$supplier_group == g]
  inb <- uc[!is.na(uc$delta_all_base) & uc$stage != "Deployment", ]

  # --- 2b: the change in the tariff wall -----------------------------------------------------------------------------
  top <- inb[order(-inb$delta_all_base), ][1:4, ]
  nm2 <- function(d) paste(sub("Electric vehicles", "EV", TFE_TECH_LABEL[d$tech]), tolower(d$stage))
  n_up2 <- sum(inb$delta_all_base >= 2); n_up05 <- sum(inb$delta_all_base >= 0.5)
  p2b <- tfe_chart_02_delta(uc, techs, fam) + tfe_labs(
    sprintf("USTR's proposals would raise the wall most at %s and %s", nm2(top[1, ]), nm2(top[2, ])),
    sprintf("Change in the Trade Restrictiveness Index (all suppliers, statutory rates incl. AD/CVD) if the 25 November proposals took effect on top of the 4 December regime, points. %d of %d producing-stage cells would rise by 2 points or more and %d by half a point or more; the largest rises: %s.",
            n_up2, nrow(inb), n_up05, paste(sprintf("%s +%s", nm2(top), pc(top$delta_all_base)), collapse = ", ")),
    c(prop_note, "Deployment repeats the Assembly basket. Cells without traded basket goods are blank.", note_tri, src_ustr))
  save_chart(p2b, "02b_ustr_proposal_delta", 5.9)
  reg("02b_ustr_proposal_delta", "4b. How much USTR's 25 November proposals would change the tariff wall (proposed)", 5.9, order = 5.5)

  # appendix: the level map under the proposal (option A), for comparison with chart 2
  d2c <- rd("02_tariff_map.csv")
  kc <- paste(uc$tech, uc$stage)
  d2c$tri_all <- uc$tri_all_proposal_base[match(paste(d2c$tech, d2c$stage), kc)]
  p2c <- tfe_chart_02(d2c, techs, fam) + tfe_labs(
    "Tariff restrictiveness if USTR's 25 November proposals took effect",
    "Trade Restrictiveness Index by technology and supply-chain stage, all suppliers, 4 December statutory regime plus the proposed Section 301 actions (incl. AD/CVD). Compare chart 2 (observed August 2026).",
    c(prop_note, note_tri, src_ustr))
  save_chart(p2c, "02c_ustr_proposal_tariff_map", 5.9)
  reg("02c_ustr_proposal_tariff_map", "Analysis: tariff map under the 25 November proposals (proposed)", 5.9, section = "appendix", order = 31)

  # --- 3b: the partner gate under the proposal ---------------------------------------------------------------------------
  nm <- rd("03_who_gets_through_gate.csv")
  up$name <- nm$name[match(up$iso3, nm$iso3)]
  up <- up[!is.na(up$name), ]
  tr_t <- up[up$group == "Trusted" & up$ustr_status == "USTR target", ]
  tr_n <- up[up$group == "Trusted" & up$ustr_status == "Not targeted", ]
  wavg <- function(d, v) sum(d[[v]] * d$imports_2024_usd) / sum(d$imports_2024_usd)
  unit_name <- c(EU = "the EU", JPN = "Japan", KOR = "Korea", CAN = "Canada", GBR = "the UK", ISR = "Israel", AUS = "Australia", CHE = "Switzerland", TWN = "Taiwan")
  lst_units <- function(x, conj = "and") { x <- ifelse(x %in% names(unit_name), unit_name[x], x); if (length(x) > 1) paste(paste(x[-length(x)], collapse = ", "), conj, x[length(x)]) else x }
  p3b <- tfe_chart_03b(up, fam) + tfe_labs(
    sprintf("USTR's proposals would tax %s, but not %s", lst_units(unique(tr_t$ustr_economy)), lst_units(c(head(tr_n$iso3[order(-tr_n$imports_2024_usd)], 3), "Mexico"), "or")),
    sprintf("Average tariff on 2024 US imports from each partner (statutory, incl. AD/CVD) on 4 December (dot) and if the 25 November proposals took effect (ring). Targeted trusted partners would rise by %s points on average (import-weighted), China by %s; partners without a determination (incl. Mexico, Canada, the UK) would not change.",
            pc(wavg(tr_t, "increment_mean")), pc(up$increment_mean[up$iso3 == "CHN"])),
    c(prop_note, "Labels: added points and the proposed rate ('all-in' = the rate includes MFN and existing Section 301 duties). EU members are shown separately but share the EU proposal.", blocs, src_ustr))
  save_chart(p3b, "03b_ustr_partner_gate", 6.6)
  reg("03b_ustr_partner_gate", "Sidebar: who USTR's 25 November proposals would tax (proposed)", 6.6, order = 20.5)

  # --- 5f: the audit before and after -----------------------------------------------------------------------------------------
  cnt <- function(s, v) uv$cells[uv$scenario == s & uv$open_threshold == 5 & uv$verdict == v]
  al_d <- cnt("dec4", "Aligned"); al_p <- cnt("proposal_base", "Aligned")
  tt_d <- cnt("dec4", "Taxes trusted partners"); tt_p <- cnt("proposal_base", "Taxes trusted partners")
  p5f <- tfe_chart_05_shift(uv, fam) + tfe_labs(
    if (al_p == al_d && tt_p == tt_d) "USTR's proposals would not change a single Yards & Fences verdict"
    else sprintf("The proposals would leave %d of 46 cells aligned with the Yards & Fences posture, against %d today", al_p, al_d),
    sprintf("Verdicts of the 46 assessed technology x stage cells (open gate 5%%, high fence 15%%) under the observed August 2026 rates, the 4 December statutory regime and the 25 November proposals. Cells that tax trusted partners: %d on 4 December, %d under the proposals (%d with the higher alternative rates).",
            tt_d, tt_p, cnt("proposal_high", "Taxes trusted partners")),
    c(prop_note, "Verdict rule unchanged from chart 5. Threshold sensitivity (open gate 10% and 15%): 05_ustr_proposal_verdict_counts.csv; cells that change: 05_ustr_proposal_verdict_changes.csv.", src_ustr))
  save_chart(p5f, "05f_ustr_verdict_shift", 5.2)
  reg("05f_ustr_verdict_shift", "6e. The audit under USTR's 25 November proposals (proposed)", 5.2, order = 6.9)

  # --- 6b: dollar-weighted, Dec 4 against the proposal ------------------------------------------------------------------------
  if (has("06_ustr_proposal_dollar_weighted.csv")) {
    dw <- rd("06_ustr_proposal_dollar_weighted.csv")
    dws <- function(s, b, v) { x <- dw[dw$basis == "dedup_equal_split" & dw$suppliers == s & grepl(b, dw$verdict_basis) & dw$verdict == v, ]; if (nrow(x)) x$share else 0 }
    tc <- "Trusted partners (excl. oil, gas, coal)"
    s_d <- dws(tc, "^statutory", "Taxes trusted partners"); s_p <- dws(tc, "USTR.*base", "Taxes trusted partners")
    material6 <- abs(s_p - s_d) >= 0.01
    p6b <- tfe_chart_06_compare(dw, fam) + tfe_labs(
      if (material6) sprintf("Under the proposals, %s%% of clean-energy and grid imports from trusted partners would sit behind fences that tax them, against %s%%", pc(100 * s_p, 0), pc(100 * s_d, 0))
      else sprintf("The proposals would not move the dollars: %s%% of clean-energy and grid imports from trusted partners already sit behind fences that tax them", pc(100 * s_d, 0)),
      "2024 US imports in the assessed basket by the verdict of the cells they sit in (each HS6 product counted once), under the 4 December statutory regime and the 25 November proposals.",
      c(prop_note, "Dedup basis: a product in several technology baskets is split equally across its producing-stage cells; Deployment is left out of the dollar totals.", src_ustr))
    save_chart(p6b, "06b_ustr_dollar_weighted", 6.8)
    reg("06b_ustr_dollar_weighted", "6f. Dollars behind misaligned fences under the proposals (proposed)", 6.8, section = if (material6) "publication" else "appendix", order = if (material6) 8.5 else 32)
  }
}
