# Figure 7: tariff alignment audit. US strategic posture (yard + choice) vs observed tariff restrictiveness (TRI) and the
# audit's provisional verdict, on identical technology rows x stage columns. 7a publication (two panels), 7b appendix
# (four panels, 9 in), 7c compact verdict heatmap with counts, 7d descriptive alternative (TRI by yard, no verdict).
# IO only; builders in R/fig07_tariff_alignment.R (+ shared prep in R/fig06_tariff_exposure.R via scripts/lib_fig67.R).
source(file.path(Sys.getenv("YF_DIR", "charts/yards_fences"), "scripts", "lib_render.R"))
yf_figure("fig07")
source(file.path(YF_DIR, "scripts", "lib_fig67.R"))
source(file.path(YF_DIR, "R", "fig07_tariff_alignment.R"))

g <- f07_grid(cur)
DAGGER <- "Batteries|Refining"   # Secure with a high coercive fence but taxed trusted partners: the function files it "Partial fence"

# ---- summary statistics ----------------------------------------------------------------------------------------------
cnt_cur <- f67_verdict_counts(cur, "verdict4")
cnt_aud <- f67_verdict_counts(cur, "verdict4_audit")
cnt_dec4 <- f67_verdict_counts(cur, "verdict4_dec4_current")
sens <- do.call(rbind, lapply(c(OPEN, cfg_tri$thresholds$open_sensitivity), function(o) {
  v <- tri_posture_verdict(cur$strategic_choice, cur$tri_all, cur$tri_trusted, cur$tri_coercive, o, HIGH)
  v4 <- ifelse(cur$in_basket, tfe_verdict4(v$verdict), NA)
  data.frame(open_threshold = o, t(as.integer(table(factor(v4, F67_VERDICTS)))), check.names = FALSE)
}))
names(sens)[-1] <- F67_VERDICTS

# Trade-weighted shares with the explainer's own function: each HS6 code counted once (equal split across the assessed
# producing-stage cells it sits in; Deployment excluded because it repeats Assembly).
goods <- yf_rds("tri_outputs", "us_trade_restrictiveness_goods.rds")
master <- utils::read.csv(yf_in("repo", "data", "reference", "energy_hs6_master.csv"), colClasses = "character", check.names = FALSE,
                          na.strings = character())
cells <- tri_basket_cells(master, c("Batteries", "Coal", "Electric Grid", "Electric Vehicles", "Gas", "Geothermal", "Green Hydrogen",
                                    "Nuclear", "Oil", "Solar", "Wind"))
vv_cur <- cur[c("tech", "stage", "verdict4")]
vv_aud <- cur[c("tech", "stage", "verdict4_audit")]; names(vv_aud)[3] <- "verdict4"
dw_cur <- tfe_dollar_weighted(goods, cells, vv_cur); dw_cur$posture <- "current (2026-12-05)"
dw_aud <- tfe_dollar_weighted(goods, cells, vv_aud); dw_aud$posture <- "audit build (Nov 2026)"
ref6 <- yf_csv("repo", "outputs", "trade_fence_explainer", "data", "06_dollar_weighted_misalignment.csv")
ref6 <- ref6[grepl("^observed", ref6$verdict_basis), ]
chk <- merge(dw_aud, ref6, by = c("basis", "suppliers", "verdict"))
qc_dw <- max(abs(chk$imports_usd.x - chk$imports_usd.y))
stopifnot(qc_dw < 1)   # reproduces the explainer's 06 table to the dollar with the audit verdicts
dw <- rbind(dw_cur, dw_aud)
dd <- dw_cur[dw_cur$basis == "dedup_equal_split", ]
dsh <- function(set, v) dd$share[dd$suppliers == set & dd$verdict == v]
rm(goods); invisible(gc())

summ <- data.frame(verdict = F67_VERDICTS, label = unname(F67_VERDICT_LABEL[F67_VERDICTS]),
                   cells_current = cnt_cur$cells, share_current = cnt_cur$share,
                   cells_audit_posture = cnt_aud$cells, cells_dec4_current = cnt_dec4$cells,
                   imports_share_dedup_all = vapply(F67_VERDICTS, function(v) dsh("All suppliers", v), 0),
                   imports_share_dedup_trusted = vapply(F67_VERDICTS, function(v) dsh("Trusted partners", v), 0),
                   stringsAsFactors = FALSE)
utils::write.csv(summ, yf_processed("fig07_alignment_summary.csv"), row.names = FALSE)
utils::write.csv(dw, yf_processed("fig07_dollar_weighted.csv"), row.names = FALSE)
utils::write.csv(sens, yf_processed("fig07_threshold_sensitivity.csv"), row.names = FALSE)
utils::write.csv(pdiff, yf_processed("fig07_posture_diff_usa.csv"), row.names = FALSE)
print(summ); print(sens); print(pdiff)

N <- cnt_cur$assessed[1]
nA <- cnt_cur$cells[1]; nT <- cnt_cur$cells[2]; nU <- cnt_cur$cells[3]; nB <- cnt_cur$cells[4]
gate <- cur$in_basket & cur$strategic_choice %in% c("preserve", "catch_up", "partner", "accelerate")
watch <- cur$in_basket & cur$strategic_choice %in% "watch"

# ---- shared text -----------------------------------------------------------------------------------------------------
SUB_TRI <- "TRI = Trade Restrictiveness Index, %, August 2026 observed duties + AD/CVD, 2024 import weights."
NOTE_PROV <- paste0("Note: verdicts are PROVISIONAL. The audit tests each cell's TRI against the fence the posture implies, and that ",
                    "fence follows the yard (OSI design rule): Secure = high tariff on potentially coercive suppliers (>=15%) and low on trusted ",
                    "(<5%); Preserve, Catch Up, Partner, Accelerate = trusted partners <5%; Watch = all suppliers <5%. Tariffs are one fence ",
                    "type: a 'missing' tariff fence may be fine where export controls, investment screening, procurement or cyber rules act.")
dag <- cur[cur$tech == "Batteries" & cur$stage == "Refining", ]
NOTE_DAG <- sprintf(paste0("† Batteries refining is Secure in the 2026-12-05 posture (Catch Up in the audit build): coercive suppliers pay %.0f%% ",
                           "but trusted partners %.0f%%, so the audit's Secure test files it 'partial fence' (below); it also taxes trusted partners."),
                    dag$tri_coercive, dag$tri_trusted)
NOTE_GRID <- paste0("Rows: technologies with a traded-goods basket (geothermal and green hydrogen have none). Deployment is scored on the ",
                    "Assembly basket (the same goods). Hatched: n/a = no posture, – = no traded goods (missing, not zero).")
meta7 <- list(vintage = VINTAGE_67, placement = "Section 4: How far is this from what the United States already does? (7a/7c main text; 7b appendix; 7d alternative)")
cav7 <- c("Verdicts are provisional: the recommended tariff fence is derived from the yard/choice (fence follows the yard, OSI design rule of 2026-10-30), not from an independent judgement of the minimum effective intervention.",
          "Thresholds 5% (open) and 15% (high) are the audit's config values; at a 10% open line Taxes-trusted cells fall and Aligned cells rise (see notes).",
          "Tariffs are one fence type: export controls, investment screening, procurement, cybersecurity rules or bans can fence where the TRI is low.",
          "TRI is not a statutory rate, collected duty, consumer price, effective protection or pass-through measure.",
          "Posture re-joined to the 2026-12-05 canonical table with the audit's own classification function; two verdicts differ from the published audit (Batteries refining, Grid components).",
          "Deployment cells repeat the Assembly basket; trade-weighted totals count each HS6 code once.")

# ---- 7a: two-panel publication version --------------------------------------------------------------------------------
title_a <- sprintf("On a provisional test, US tariffs match the posture's tariff fence in only %d of %d assessed steps; %d tax trusted partners and %d exceed the low fence of the large yard",
                   nA, N, nT, nU)
stopifnot(all(cur$yard[watch] %in% "large"))  # QC: 'large yard' wording in the title assumes every Watch cell is large-yard
d7 <- g[c("tech", "stage", "strategic_posture", "strategic_choice", "choice_label", "yard", "yard_rollup", "mixed", "in_basket", "thin",
          "imports_usd", "tri_all", "tri_trusted", "tri_coercive", "tri_china", "tri_nonaligned", "tested_group", "tested_tri", "verdict",
          "verdict4", "alignment", "verdict_reason", "strategic_choice_audit", "yard_audit", "verdict4_audit", "verdict_changed",
          "verdict4_dec4_current")]
d7$tri_vintage <- "Aug 2026 observed + AD/CVD"
yf_render("fig07a_tariff_alignment", "fig07", function() {
  yf_panels(list(
    list(plot = f07_yard_key(FAM), h = 0.2),
    list(plot = f07_panel_posture(g, FAM), h = 2.2, title = "A. US strategic posture: yard and choice (OSI, 2026-12-05)"),
    list(plot = f07_verdict_key(FAM, ncol = 2), h = 0.4),
    list(plot = f07_panel_align(g, FAM, dagger = DAGGER), h = 2.2,
         title = "B. Tariff alignment verdict (provisional), with the TRI the test reads")))
}, body_h = 7, title = title_a,
  subtitle = paste0("A tariff alignment audit (not an overall industrial-policy assessment): does observed tariff restrictiveness match ",
                    "the tariff fence each US posture implies? ", SUB_TRI),
  notes = c(NOTE_PROV, NOTE_DAG, paste0(NOTE_GRID, " Corner mark: a sensitive layer inside the step sits in another yard. Value in B: ",
                                         "TRI on trusted partners (gate choices), coercive suppliers (Secure) or all suppliers (Watch).")),
  source = SOURCE_67, data = d7,
  meta = c(meta7, list(headline = title_a, version = "A (publication, two panels)",
    caption = sprintf("Tariff alignment audit: US strategic posture and the provisional verdict on observed tariff restrictiveness, %d assessed technology x stage steps.", N),
    finding = sprintf(paste0("%d of %d assessed steps are aligned; %d tax trusted partners where the posture keeps the gate open to them; %d put a ",
                             "tariff fence above the low one the Watch (large-yard) posture implies; %d fall below (EV refining: coercive suppliers pay %.0f%%; ",
                             "batteries refining: Secure test fails on the trusted side). Weighted by 2024 imports with each HS6 code counted once (equal split), %.0f%% of ",
                             "assessed basket imports sit in aligned steps and %.0f%% in steps that tax trusted partners; attributing shared Assembly/Deployment codes ",
                             "to Deployment instead moves the taxes-trusted share to %.0f%%, so the trade-weighted split is attribution-sensitive."),
                      nA, N, nT, nU, nB, cur$tri_coercive[cur$tech == "Electric Vehicles" & cur$stage == "Refining"],
                      100 * dsh("All suppliers", "Aligned"), 100 * dsh("All suppliers", "Taxes trusted partners"),
                      100 * dw_cur$share[dw_cur$basis == "dedup_deployment" & dw_cur$suppliers == "All suppliers" & dw_cur$verdict == "Taxes trusted partners"]),
    caveats = cav7, status = "Requires targeted validation")))

# ---- 7b: appendix, four panels ----------------------------------------------------------------------------------------
title_b <- "Tariff alignment audit, full detail: posture, tariff restrictiveness on trusted and potentially coercive suppliers, and the provisional verdict"
yf_render("fig07b_tariff_alignment_appendix", "fig07", function() {
  sp9 <- utils::modifyList(COD_CARD, list(width = 9))
  body <- function(p, h) cod_card_body(p, h, spec = sp9)
  ttl <- function(t) grid::textGrob(t, x = grid::unit(0.12, "in"), hjust = 0, gp = grid::gpar(fontfamily = FAM_MEDIUM, fontsize = 9.5, col = YF_INK[["primary"]]))
  ph <- 2.75
  pA <- body(f07_panel_posture(g, FAM, label_size = 6.8, tick = F07_STAGE_TICK), ph)
  pB <- body(f07_panel_tri(g, FAM, "tri_trusted", ylab = FALSE, label_size = 7, tick = F07_STAGE_TICK), ph)
  pC <- body(f07_panel_tri(g, FAM, "tri_coercive", label_size = 7, tick = F07_STAGE_TICK), ph)
  pD <- body(f07_panel_align(g, FAM, ylab = FALSE, label_size = 6.8, dagger = DAGGER, tick = F07_STAGE_TICK), ph)
  kY <- body(f07_yard_key(FAM, size = 6.8), 0.3)
  kV <- body(f07_verdict_key(FAM, size = 6.8, ncol = 4), 0.3)
  row <- function(a, b, wa = 0.53) gridExtra::arrangeGrob(a, b, ncol = 2, widths = grid::unit(c(wa, 1 - wa), "npc"))
  hs <- c(0.28, ph, 0.28, ph, 0.3, 0.3)
  grob <- gridExtra::arrangeGrob(
    row(ttl("A. Posture: yard and choice"), ttl("B. TRI on trusted partners (%)")), row(pA$grob, pB$grob),
    row(ttl("C. TRI on potentially coercive suppliers (%)"), ttl("D. Tariff alignment verdict (provisional)")), row(pC$grob, pD$grob),
    kY$grob, kV$grob, ncol = 1, heights = grid::unit(hs, "in"))
  list(grob = grob, height = sum(hs))
}, body_h = 6.5, width = 9, title = title_b,
  subtitle = paste0("United States, every technology x supply-chain step with a traded-goods basket. ", SUB_TRI,
                    " B and C: darker = more restrictive (scale capped at 50%); 'none' = no imports from that group."),
  notes = c(NOTE_PROV, NOTE_DAG, paste0(NOTE_GRID, " Corner mark in A: a sensitive layer inside the step sits in another yard. ",
                                         "Value in D: the TRI the verdict test reads (trusted for gate choices, coercive for Secure, all for Watch).")),
  source = SOURCE_67, data = d7,
  meta = c(meta7, list(headline = title_b, version = "B (appendix, four panels, 9 in)",
    caption = "Appendix: US strategic posture, tariff restrictiveness on trusted and potentially coercive suppliers, and the provisional tariff alignment verdict, by technology and stage.",
    finding = sprintf("Potentially coercive suppliers face a higher TRI than trusted partners in %d of the %d cells where both are measured; trusted partners pay 5%% or more in %d of %d gate-choice cells and all suppliers pay 5%% or more in %d of %d Watch cells.",
                      sum(cur$in_basket & !is.na(cur$tri_coercive) & !is.na(cur$tri_trusted) & cur$tri_coercive > cur$tri_trusted),
                      sum(cur$in_basket & !is.na(cur$tri_coercive) & !is.na(cur$tri_trusted)),
                      sum(gate & cur$verdict4 %in% "Taxes trusted partners"), sum(gate),
                      sum(watch & cur$verdict4 %in% "Fence above recommendation"), sum(watch)),
    caveats = cav7, status = "Requires targeted validation")))

# ---- 7c: compact standalone verdict heatmap ----------------------------------------------------------------------------
title_c <- sprintf("Tariff alignment audit: %d of %d assessed US supply-chain steps are aligned with the posture's tariff fence", nA, N)
bar <- data.frame(verdict = F67_VERDICTS, n = cnt_cur$cells, share = cnt_cur$share)
yf_render("fig07c_tariff_alignment_compact", "fig07", function() {
  vc <- f67_verdict_col(YF_GROUND)
  b <- bar; b$xmax <- cumsum(b$n); b$xmin <- b$xmax - b$n; b$fill <- unname(vc[b$verdict])
  b$lab <- sprintf("%s %d (%.0f%%)", F67_VERDICT_GLYPH[b$verdict], b$n, 100 * b$share); b$txt <- f67_text_on(b$fill)
  b$name <- c("Aligned", "Taxes trusted\npartners", "Above\nrecommendation", "Below /\nmissing")
  pbar <- ggplot2::ggplot(b) +
    ggplot2::geom_rect(ggplot2::aes(xmin = xmin, xmax = xmax, ymin = 0, ymax = 1, fill = fill), colour = YF_INK[["surface"]], linewidth = 0.8) +
    ggplot2::geom_text(ggplot2::aes(x = (xmin + xmax) / 2, y = 0.5, label = ifelse(n >= 3, lab, ""), colour = txt), family = FAM, size = yf_pt(8), fontface = "bold") +
    ggplot2::geom_text(ggplot2::aes(x = ifelse(n >= 3, (xmin + xmax) / 2, xmax + 0.3), y = ifelse(n >= 3, -0.12, 0.5),
                                    label = ifelse(n >= 3, name, paste0(lab, " below / missing")), hjust = ifelse(n >= 3, 0.5, 0)),
                       vjust = ifelse(b$n >= 3, 1, 0.5), family = FAM, size = yf_pt(7), colour = YF_INK[["secondary"]], lineheight = 0.85) +
    ggplot2::scale_fill_identity() + ggplot2::scale_colour_identity() +
    ggplot2::scale_x_continuous(limits = c(0, N + 11), expand = c(0, 0)) + ggplot2::scale_y_continuous(limits = c(-0.75, 1.05), expand = c(0, 0)) +
    ggplot2::coord_cartesian(clip = "off") + ggplot2::theme_void(base_family = FAM) + ggplot2::theme(plot.margin = ggplot2::margin(0, 10, 0, 10))
  yf_panels(list(
    list(plot = f07_panel_align(g, FAM, dagger = DAGGER, tick = F07_STAGE_TICK1, base = 8), h = 2.6),
    list(plot = pbar, h = 0.75, title = sprintf("Assessed steps by verdict (n = %d)", N))))
}, body_h = 3.6, title = title_c,
  subtitle = paste0("Provisional verdict for each US technology x stage step; value = the TRI the test reads. ", SUB_TRI),
  notes = c(NOTE_PROV, NOTE_DAG, NOTE_GRID), source = SOURCE_67,
  data = merge(d7[c("tech", "stage", "choice_label", "yard", "alignment", "tested_group", "tested_tri", "verdict_reason")],
               data.frame(alignment = F67_VERDICTS, category_cells = cnt_cur$cells, category_share = cnt_cur$share), all.x = TRUE),
  meta = c(meta7, list(headline = title_c, version = "C (compact standalone)",
    caption = sprintf("Tariff alignment audit (provisional): %d aligned, %d taxing trusted partners, %d above and %d below the posture's tariff fence, of %d assessed US steps.",
                      nA, nT, nU, nB, N),
    finding = sprintf("Aligned %d (%.0f%%), taxes trusted partners %d (%.0f%%), above recommendation %d (%.0f%%), below or missing %d (%.0f%%) of %d assessed steps.",
                      nA, 100 * nA / N, nT, 100 * nT / N, nU, 100 * nU / N, nB, 100 * nB / N, N),
    caveats = cav7, status = "Requires targeted validation")))

# ---- 7d: descriptive alternative (no verdict) ---------------------------------------------------------------------------
l7d <- f07d_data(cur)
md <- stats::aggregate(tri ~ yard + group, data = l7d[!l7d$repeat_of_assembly, ], FUN = stats::median)
mget <- function(y, gp) md$tri[md$yard == y & md$group == gp]
lp <- l7d[!l7d$repeat_of_assembly & l7d$yard == "large" & l7d$group == "trusted", ]
lg_n <- nrow(lp); lg_hi <- sum(lp$tri >= OPEN)
lg_mfg <- lp[lp$stage %in% c("Components", "Assembly"), ]
mp <- l7d[!l7d$repeat_of_assembly & l7d$yard == "medium" & l7d$group == "trusted", ]
# QC: the old title read the large/medium gap as a yard effect; it is mostly stage composition (11 of 15 large-yard steps are
# extraction/refining). The title now says so.
title_d <- sprintf(paste0("Without a verdict: trusted partners pay a median TRI of %.0f%% in the medium yard and %.0f%% in the large yard, ",
                          "but large-yard components and assembly pay %.0f%%"),
                   mget("medium", "trusted"), mget("large", "trusted"), stats::median(lg_mfg$tri))
yf_render("fig07d_tariff_exposure_by_yard", "fig07", function() f07d_plot(l7d, FAM), body_h = 3.0, title = title_d,
  subtitle = paste0("Tariff restrictiveness on each US technology x stage step, grouped by the step's yard; one dot per step. Descriptive: no ",
                    "recommended fence is assumed. ", SUB_TRI),
  notes = c(paste0("Note: shapes mark the yard (triangle small, circle medium, square large); hollow = Deployment step (same goods as Assembly, ",
                   "left out of the medians). Shaded band: under 5%. Medium yard includes Accelerate at Deployment (OSI mapping); the small ",
                   "yard has two steps, labelled. Large-yard steps at 0-1% are mostly fossil and mineral extraction and refining. ",
                   "Tariffs are one fence type among several."),
            "Steps: every technology x stage with a traded-goods basket and an assessed yard (geothermal and green hydrogen have no basket)."),
  source = SOURCE_67, data = l7d,
  meta = c(meta7, list(headline = title_d, version = "D (descriptive alternative, no verdict)",
    caption = "Tariff restrictiveness on trusted partners and potentially coercive suppliers by the step's yard (descriptive; no verdict).",
    finding = sprintf(paste0("Median TRI by yard (producing steps, unweighted): medium %.0f%% trusted / %.0f%% coercive (n = %d); large %.0f%% / %.0f%% (n = %d). ",
                             "Small yard: %s. Large-yard trusted TRI is low on average because %d of %d large-yard steps are extraction/refining, ",
                             "the large-yard component and assembly steps carry a median %.0f%% on trusted partners (n = %d), close to the medium yard."),
                      mget("medium", "trusted"), mget("medium", "coercive"), nrow(mp), mget("large", "trusted"), mget("large", "coercive"), lg_n,
                      paste(sprintf("%s %s trusted %.0f%% / coercive %.0f%%", cur$tech[cur$yard == "small" & cur$in_basket],
                                    tolower(cur$stage[cur$yard == "small" & cur$in_basket]), cur$tri_trusted[cur$yard == "small" & cur$in_basket],
                                    cur$tri_coercive[cur$yard == "small" & cur$in_basket]), collapse = "; "),
                      sum(lp$stage %in% c("Extraction", "Refining")), lg_n, stats::median(lg_mfg$tri), nrow(lg_mfg)),
    caveats = c("Medians over unweighted steps (each step one observation, not trade-weighted).", "Small yard has only two steps; no median shown.",
                "Yard mixes stages: large-yard extraction (raw commodities, near-zero MFN) pulls the large-yard median down.",
                "Same TRI definition and vintage as 7a-7c."),
    status = "Requires targeted validation")))

wa <- cur[cur$in_basket & cur$verdict4 %in% "Fence above recommendation", c("tech", "stage", "tri_all", "tri_trusted", "tri_coercive", "tri_china", "tri_nonaligned")]
message(sprintf("Watch 'above' cells: %d; of which trusted TRI < %g%%: %d", nrow(wa), OPEN, sum(wa$tri_trusted < OPEN, na.rm = TRUE)))
print(wa); print(lp[order(lp$tri), c("tech", "stage", "tri")]); print(stats::median(mp$tri))
saveRDS(list(g = g, summ = summ, sens = sens, dw = dw, pdiff = pdiff, md = md, qc_dw = qc_dw), yf_processed("fig07_stats.rds"))
message("fig07 done")
