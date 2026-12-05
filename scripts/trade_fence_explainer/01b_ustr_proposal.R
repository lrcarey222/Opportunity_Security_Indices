# Part of 01_build_data.R, sourced inside its statutory block (needs goods with tau_dec4, line_delta(), stat_file(), snap,
# fyr_tbl, eu27, cells, cmp, techs, open, high, read_ref(), add_qc(), wcsv(), cfg). The 25 November 2026 USTR proposed
# actions in the 14 Section 301 structural-excess-capacity investigations, as scenarios on the Dec 4 regime: PROPOSED,
# NOT IN FORCE. The Dec 4 regime, observed tariffs, blocs, baskets, the TRI and the audit thresholds are unchanged.
# Rules and assumptions: R/trade_fence_explainer/ustr_proposal.R and DATA_GAPS.md.

source(file.path(repo_root, "R", "trade_fence_explainer", "ustr_proposal.R"))
uref <- cfg$ustr_proposal$reference_dir
ustr_econ <- read_ref(file.path(uref, "ustr_301_excess_capacity_2026-11-25.csv"))
ustr_hts <- read_ref(file.path(uref, "ustr_301_excess_capacity_hts.csv"))
if (!file.exists(stat_file(snap, "no301"))) stop("The statutory no-301 variant is needed for the USTR proposal scenarios.")
goods$mfn_proxy <- tfe_statutory_fix(goods$tau_base, 0, goods$s232, goods$hs6, metals = TRUE)
# Existing 2025-26 Section 301 duty on Dec 4. Lines in the engine's no-301 variant (the electro-industrial basket): its
# full minus no-301 variant (China's four-year-review steps included). Other lines (the no-301 variant is run on the
# basket only): the forced-labour Section 301 rule of
# the partner (partner_tariff_regime_2026.csv: flat 10% or 12.5%, or an all-in cap net of MFN: EU and Taiwan 10%,
# Japan, Korea and Switzerland 12.5%), zero on its exempt products, proxied by the notices' common annex (the
# forced-labour Annex II Part A has 856 + 16 + 541 + 700 = 2,113 provisions; the common annex 2,122) and on Section 232
# goods (the forced-labour duty does not stack on Section 232).
d301 <- line_delta("no301")
goods$ex301_dec4 <- pmax(0, goods$delta_dec4 - d301)
reg26 <- read_ref(file.path(cfg$tri_regression$reference_dir, "partner_tariff_regime_2026.csv"))
fl_txt <- reg26$s301_fl_rate[match(ifelse(goods$iso3 %in% eu27, "EU", goods$iso3), reg26$unit)]
fl_cap <- suppressWarnings(as.numeric(sub("^cap rule: MFN \\+ 301 = ([0-9.]+)%.*$", "\\1", fl_txt)))
fl_flat <- ifelse(is.na(fl_cap), suppressWarnings(as.numeric(sub("^([0-9.]+).*$", "\\1", fl_txt))), NA_real_)
common_annex <- Reduce(intersect, lapply(setdiff(TFE_USTR_TARGETS, "CHN"), function(e) ustr_hts$hts[ustr_hts$economy_code == e]))
fl_exempt <- tfe_hts8(goods$hs10) %in% common_annex | tfe_ustr_232_exempt(goods$hs10, goods$s232)
fl_rule <- ifelse(fl_exempt | is.na(fl_txt), 0, ifelse(!is.na(fl_cap), pmax(0, fl_cap - goods$mfn_proxy), ifelse(is.na(fl_flat), 0, fl_flat)))
e301 <- read_stat(snap, "no301")                      # the no-301 variant is run on the basket only (the full one on all lines)
off_engine <- !(eng_key %in% k(e301))
rm(e301)
goods$ex301_dec4[off_engine] <- fl_rule[off_engine]
goods$ex301_source <- ifelse(off_engine, "forced-labour rule (off engine)", "engine full - no301")
fyr_snap <- tfe_china_fyr(goods$hs10, goods$iso3, fyr_tbl, snap)
goods$fl301_dec4 <- ifelse(goods$iso3 %in% "CHN", ifelse(off_engine, fl_rule, pmax(0, goods$ex301_dec4 - fyr_snap)), 0)  # China: forced-labour only
USTR_SC <- c(base = "proposal_base", high = "proposal_high", deal = "proposal_deal")
for (sc in names(USTR_SC)) {
  a <- tfe_ustr_added(goods$hs10, goods$iso3, goods$s232, goods$mfn_proxy, goods$ex301_dec4, goods$fl301_dec4, ustr_econ, ustr_hts, sc, eu27)
  goods[[paste0("ustr_added_", sc)]] <- a$added
  if (sc == "base") { goods$ustr_economy <- a$economy; goods$ustr_exempt <- a$exempt_reason; goods$ustr_china_annex_a <- a$china_annex_a }
  goods[[paste0("tau_p", substr(sc, 1, 1))]] <- pmin(goods$tau_dec4 + a$added, 100)
  goods[[paste0("tau_p", substr(sc, 1, 1), "_duty_only")]] <- goods$tau_dec4_duty_only + a$added
}
goods$ustr_status <- ifelse(goods$iso3 %in% "CHN", "China", ifelse(is.na(goods$ustr_economy), "Not targeted", "USTR target"))
UTAU <- c(dec4 = "tau_dec4", proposal_base = "tau_pb", proposal_high = "tau_ph", proposal_deal = "tau_pd")
UGRP <- c("All suppliers", "Trusted", "Nonaligned", "Coercive", "China")

# --- economy-wide TRI by bloc (chart 1: duty only, as the chart's Dec 4 marker) and by USTR status ------------------
gdo <- goods[!is.na(goods$tau_dec4_duty_only), ]
u_bench <- do.call(rbind, lapply(names(UTAU), function(s) {
  tcol <- if (s == "dec4") "tau_dec4_duty_only" else paste0(UTAU[[s]], "_duty_only")
  r <- tri_benchmarks(gdo, tcol, s)
  st <- do.call(rbind, lapply(c("USTR target", "Not targeted", "China"), function(k) {
    x <- gdo[gdo$ustr_status == k, ]; i <- tri_index(x$w, x[[tcol]])
    data.frame(supplier_group = paste0("USTR status: ", k), tri = unname(i["tri"]), mean = unname(i["mean"]))
  }))
  rbind(r[c("supplier_group", "tri", "mean")], st) |> transform(scenario = s)
}))
pk <- function(s, g, v = "tri") u_bench[[v]][u_bench$scenario == s & u_bench$supplier_group == g]
c1$tri_proposal_base <- vapply(c1$supplier_group, function(g) pk("proposal_base", g), numeric(1))
c1$tri_proposal_high <- vapply(c1$supplier_group, function(g) pk("proposal_high", g), numeric(1))
c1$tri_proposal_deal <- vapply(c1$supplier_group, function(g) pk("proposal_deal", g), numeric(1))
c1$proposal_increment <- c1$tri_proposal_base - c1$tri_dec4_modeled
u_exp_bloc <- rbind(tfe_ustr_exposure(goods$w, goods$ustr_added_base, goods$group), tfe_ustr_exposure(goods$w, goods$ustr_added_base, rep("All suppliers", nrow(goods))))

# --- technology x stage (and technology) ----------------------------------------------------------------------------
g4 <- goods
g4$covered <- g4$adcvd_dec4 > 0
u_cell_all <- do.call(rbind, lapply(names(UTAU), function(s) tri_by_cell(g4, cells, UTAU[[s]], s, keep = "matched_dec4", cap = 100)))
tcells <- unique(cells[c("tech", "hs6")]); tcells$stage <- "All stages"
u_tech <- do.call(rbind, lapply(names(UTAU), function(s) tri_by_cell(g4, tcells, UTAU[[s]], s, keep = "matched_dec4", cap = 100)))
rm(g4)
wide <- function(d) {
  d <- d[d$supplier_group %in% UGRP, ]
  d$col <- paste0("tri_", tolower(gsub(" ", "_", gsub(" suppliers", "", d$supplier_group))), "_", d$measure)
  d$colm <- paste0("mean_", tolower(gsub(" ", "_", gsub(" suppliers", "", d$supplier_group))), "_", d$measure)
  a <- stats::reshape(d[c("tech", "stage", "col", "tri")], idvar = c("tech", "stage"), timevar = "col", direction = "wide")
  b <- stats::reshape(d[c("tech", "stage", "colm", "mean")], idvar = c("tech", "stage"), timevar = "colm", direction = "wide")
  names(a) <- sub("^tri\\.", "", names(a)); names(b) <- sub("^mean\\.", "", names(b))
  merge(a, b, by = c("tech", "stage"))
}
u_cells <- wide(u_cell_all)
for (g in c("all", "trusted", "nonaligned", "coercive", "china")) {
  u_cells[[paste0("delta_", g, "_base")]] <- u_cells[[paste0("tri_", g, "_proposal_base")]] - u_cells[[paste0("tri_", g, "_dec4")]]
  u_cells[[paste0("delta_", g, "_high")]] <- u_cells[[paste0("tri_", g, "_proposal_high")]] - u_cells[[paste0("tri_", g, "_dec4")]]
}
# import exposure: share of the cell's 2024 imports facing a positive proposed duty (all suppliers; trusted)
ge <- merge(unique(cells[c("tech", "stage", "hs6")]), goods[c("hs6", "w", "group", "ustr_added_base")], by = "hs6")
ex <- do.call(rbind, lapply(split(ge, list(ge$tech, ge$stage), drop = TRUE), function(d) data.frame(
  tech = d$tech[1], stage = d$stage[1], imports_2024_usd = sum(d$w),
  exposed_share_all = sum(d$w[d$ustr_added_base > 0]) / sum(d$w),
  exposed_share_trusted = if (any(d$group %in% "Trusted")) sum(d$w[d$group %in% "Trusted" & d$ustr_added_base > 0]) / sum(d$w[d$group %in% "Trusted"]) else NA_real_,
  trusted_imports_newly_taxed_usd = sum(d$w[d$group %in% "Trusted" & d$ustr_added_base > 0]))))
u_cells <- merge(u_cells, ex, by = c("tech", "stage"), all.x = TRUE)
u_cells <- u_cells[order(match(u_cells$tech, techs), match(u_cells$stage, stages)), ]
u_tech <- wide(u_tech)
u_tech$delta_all_base <- u_tech$tri_all_proposal_base - u_tech$tri_all_dec4
u_tech$delta_trusted_base <- u_tech$tri_trusted_proposal_base - u_tech$tri_trusted_dec4

# --- Yards & Fences audit under the scenarios, with the open-gate threshold at 5, 10 and 15% ----------------------
pickc <- function(s, g) { col <- paste0("tri_", g, "_", s); u_cells[[col]][match(cmp$key, paste(u_cells$tech, u_cells$stage, sep = "|"))] }
cmp$tri_all_pb <- pickc("proposal_base", "all"); cmp$tri_trusted_pb <- pickc("proposal_base", "trusted"); cmp$tri_coercive_pb <- pickc("proposal_base", "coercive")
cmp$tri_china_pb <- pickc("proposal_base", "china")
cmp$tri_all_ph <- pickc("proposal_high", "all"); cmp$tri_trusted_ph <- pickc("proposal_high", "trusted"); cmp$tri_coercive_ph <- pickc("proposal_high", "coercive")
USCEN <- list(observed = c("tri_all", "tri_trusted", "tri_coercive"), dec4 = c("tri_all_dec4", "tri_trusted_dec4", "tri_coercive_dec4"),
              proposal_base = c("tri_all_pb", "tri_trusted_pb", "tri_coercive_pb"), proposal_high = c("tri_all_ph", "tri_trusted_ph", "tri_coercive_ph"))
u_verdicts <- do.call(rbind, lapply(names(USCEN), function(s) do.call(rbind, lapply(c(5, 10, 15), function(o) {
  v <- tri_posture_verdict(cmp$strategic_choice, cmp[[USCEN[[s]][1]]], cmp[[USCEN[[s]][2]]], cmp[[USCEN[[s]][3]]], o, high)
  v4 <- tfe_verdict4(v$verdict)
  data.frame(scenario = s, open_threshold = o, verdict = TFE_VERDICTS, cells = as.integer(table(factor(v4, TFE_VERDICTS))),
             imports_usd = vapply(TFE_VERDICTS, function(k) sum(cmp$imports_usd[v4 %in% k], na.rm = TRUE), numeric(1)))
}))))
vpb <- tri_posture_verdict(cmp$strategic_choice, cmp$tri_all_pb, cmp$tri_trusted_pb, cmp$tri_coercive_pb, open, high)
vph <- tri_posture_verdict(cmp$strategic_choice, cmp$tri_all_ph, cmp$tri_trusted_ph, cmp$tri_coercive_ph, open, high)
cmp$verdict4_pb <- tfe_verdict4(vpb$verdict); cmp$verdict_reason_pb <- vpb$verdict_reason
cmp$verdict4_ph <- tfe_verdict4(vph$verdict)
# trusted suppliers newly taxed in each cell (largest first, by 2024 imports facing a positive proposed duty)
gt <- merge(unique(cells[c("tech", "stage", "hs6")]), goods[goods$group %in% "Trusted" & goods$ustr_added_base > 0, c("hs6", "iso3", "w")], by = "hs6")
aff <- vapply(split(gt, paste(gt$tech, gt$stage, sep = "|")), function(d) {
  s <- sort(tapply(d$w, ifelse(d$iso3 %in% eu27, "EU", d$iso3), sum), decreasing = TRUE)
  paste(sprintf("%s $%.1fbn", names(s), s / 1e9)[seq_len(min(4, length(s)))], collapse = "; ")
}, character(1))
u_changes <- cmp[!is.na(cmp$verdict4_dec4) & cmp$verdict4_dec4 != cmp$verdict4_pb, ]
u_changes <- data.frame(tech = u_changes$tech, stage = u_changes$stage, existing_posture = u_changes$choice_label,
                        dec4_verdict = u_changes$verdict4_dec4, proposal_verdict = u_changes$verdict4_pb, reason_for_change = u_changes$verdict_reason_pb,
                        tri_trusted_dec4 = u_changes$tri_trusted_dec4, tri_trusted_proposal = u_changes$tri_trusted_pb,
                        tri_all_dec4 = u_changes$tri_all_dec4, tri_all_proposal = u_changes$tri_all_pb,
                        affected_trusted_suppliers = unname(aff[u_changes$key]), import_value_usd = u_changes$imports_usd, stringsAsFactors = FALSE)
u_changes_high <- cmp[!is.na(cmp$verdict4_dec4) & cmp$verdict4_dec4 != cmp$verdict4_ph, c("tech", "stage", "choice_label", "verdict4_dec4", "verdict4_ph", "imports_usd")]

# --- partners (the partner gate) -----------------------------------------------------------------------------------------
pg <- unique(goods[c("iso3", "group")])
basket6 <- unique(cells$hs6[cells$stage != "Deployment" & cells$tech %in% techs])
u_partners <- do.call(rbind, lapply(split(goods, goods$iso3), function(d) {
  i <- function(x, t) tri_index(x$w, x[[t]])
  e <- d[d$hs6 %in% basket6, ]
  data.frame(iso3 = d$iso3[1], group = d$group[1], ustr_status = d$ustr_status[1], ustr_economy = d$ustr_economy[1],
             imports_2024_usd = sum(d$w), electro_imports_2024_usd = sum(e$w),
             tri_dec4 = unname(i(d, "tau_dec4")["tri"]), mean_dec4 = unname(i(d, "tau_dec4")["mean"]),
             tri_proposal_base = unname(i(d, "tau_pb")["tri"]), mean_proposal_base = unname(i(d, "tau_pb")["mean"]),
             tri_proposal_high = unname(i(d, "tau_ph")["tri"]), mean_proposal_high = unname(i(d, "tau_ph")["mean"]),
             electro_tri_dec4 = unname(i(e, "tau_dec4")["tri"]), electro_tri_proposal_base = unname(i(e, "tau_pb")["tri"]),
             electro_mean_dec4 = unname(i(e, "tau_dec4")["mean"]), electro_mean_proposal_base = unname(i(e, "tau_pb")["mean"]),
             exposed_share = sum(d$w[d$ustr_added_base > 0]) / sum(d$w),
             exempt_share_annex = sum(d$w[d$ustr_exempt %in% c("annex", "China Annex B")]) / sum(d$w),
             exempt_share_232 = sum(d$w[d$ustr_exempt %in% "Section 232 category"]) / sum(d$w),
             mean_added_base = sum(d$w * d$ustr_added_base) / sum(d$w), stringsAsFactors = FALSE)
}))
u_partners$increment_mean <- u_partners$mean_proposal_base - u_partners$mean_dec4
u_partners$increment_tri <- u_partners$tri_proposal_base - u_partners$tri_dec4
er <- ustr_econ[match(u_partners$ustr_economy, ustr_econ$economy_code), ]
u_partners$proposed_rate_base <- suppressWarnings(as.numeric(er$rate_base_pct))
u_partners$proposed_rate_high <- suppressWarnings(as.numeric(er$rate_high_pct))
u_partners$rule_base <- er$rule_base
u_partners <- u_partners[order(-u_partners$imports_2024_usd), ]

# --- HS6 increments (electro-industrial basket) -----------------------------------------------------------------------------
gh <- goods[goods$hs6 %in% basket6, ]
u_hs6 <- do.call(rbind, lapply(split(gh, gh$hs6), function(d) {
  tr <- d$group %in% "Trusted"
  data.frame(hs6 = d$hs6[1], imports_2024_usd = sum(d$w), trusted_imports_2024_usd = sum(d$w[tr]),
             mean_dec4 = sum(d$w * d$tau_dec4) / sum(d$w), mean_added_base = sum(d$w * d$ustr_added_base) / sum(d$w),
             mean_added_trusted = if (any(tr)) sum(d$w[tr] * d$ustr_added_base[tr]) / sum(d$w[tr]) else NA_real_,
             tri_dec4 = unname(tri_index(d$w, d$tau_dec4)["tri"]), tri_proposal_base = unname(tri_index(d$w, d$tau_pb)["tri"]),
             exposed_share = sum(d$w[d$ustr_added_base > 0]) / sum(d$w),
             main_exemption = names(sort(-tapply(d$w, d$ustr_exempt, sum)))[1], stringsAsFactors = FALSE)
}))
u_hs6$delta_tri <- u_hs6$tri_proposal_base - u_hs6$tri_dec4
cm <- unique(cells[cells$hs6 %in% u_hs6$hs6, c("hs6", "tech", "stage")])
u_hs6$cells <- vapply(u_hs6$hs6, function(h) paste(unique(paste(cm$tech[cm$hs6 == h], cm$stage[cm$hs6 == h])), collapse = "; "), character(1))
u_hs6 <- u_hs6[order(-u_hs6$imports_2024_usd * u_hs6$mean_added_base), ]

# --- QC (proposal) ------------------------------------------------------------------------------------------------------------
tg <- ustr_econ[ustr_econ$economy_code %in% TFE_USTR_TARGETS, ]
add_qc("U1. All 14 USTR cases", nrow(tg) == 14 && all(TFE_USTR_TARGETS %in% tg$economy_code),
       sprintf("%d determinations (%s); no determination: %s", nrow(tg), paste(tg$economy_code, collapse = ", "),
               paste(ustr_econ$economy[!ustr_econ$economy_code %in% TFE_USTR_TARGETS], collapse = ", ")))
add_qc("U2. Proposals never in force", all(ustr_econ$in_force == "FALSE"), "in_force = FALSE for every economy; Dec 4 regime (tau_dec4) unchanged by the proposal columns")
want <- c(BGD = 18, KHM = 18, CHN = 20, EU = 15, IND = 25, IDN = 18, JPN = 15, KOR = 15, MYS = 18, SGP = 20, CHE = 15, TWN = 15, THA = 18, VNM = 35)
add_qc("U3. Base rates match the notices", all(as.numeric(tg$rate_base_pct[match(names(want), tg$economy_code)]) == want),
       paste(names(want), want, sep = " ", collapse = "; "))
wh <- c(BGD = 20, KHM = 25, CHN = 40, EU = 20, IDN = 25, JPN = 20, KOR = 25, MYS = 25, CHE = 20, TWN = 25, THA = 25)
add_qc("U4. High-case rates kept separate", all(as.numeric(tg$rate_high_pct[match(names(wh), tg$economy_code)]) == wh) &&
         all(goods$ustr_added_high >= goods$ustr_added_base - 1e-9),
       "Alternative rates in their own scenario (proposal_high); India, Singapore and Vietnam propose no higher rate (their lower deal rates are proposal_deal); high >= base on every line")
cn_common <- Reduce(intersect, lapply(setdiff(TFE_USTR_TARGETS, "CHN"), function(e) ustr_hts$hts[ustr_hts$economy_code == e]))
add_qc("U5. HTS annexes parsed", length(cn_common) >= 2100 && all(table(ustr_hts$economy_code) >= 2100),
       sprintf("%d provisions across 14 notices (parsed codes = codes at line start in each annex text); common list %d; China Annex A %d, Annex B %d",
               nrow(ustr_hts), length(cn_common), sum(ustr_hts$economy_code == "CHN" & ustr_hts$annex == "annex_a"),
               sum(ustr_hts$economy_code == "CHN" & ustr_hts$annex == "annex_b")))
x232 <- goods$ustr_status %in% "USTR target" & tfe_ustr_232_exempt(goods$hs10, goods$s232)
add_qc("U6. Section 232 goods not double-taxed", all(goods$ustr_added_base[x232] == 0) && all(goods$ustr_added_high[x232] == 0),
       sprintf("%d target-economy lines in the listed Section 232 categories (%.1f%% of target 2024 imports) carry no proposed duty; China's notice has no Section 232 exemption",
               sum(x232), 100 * sum(goods$w[x232]) / sum(goods$w[goods$ustr_status %in% "USTR target"])))
add_qc("U7. Increments reconcile", max(abs((goods$tau_pb - goods$tau_dec4) - pmin(goods$ustr_added_base, 100 - goods$tau_dec4)), na.rm = TRUE) < 1e-9,
       "tau_proposal_base = tau_dec4 + added duty (capped at 100%) on every line")
bw <- tapply(goods$w, goods$group, sum); pw <- tapply(u_partners$imports_2024_usd, u_partners$group, sum)
add_qc("U8. Bloc aggregates reconcile to partners", isTRUE(all.equal(as.numeric(bw[names(pw)]), as.numeric(pw))), "2024 import weights by bloc = sum of partner weights")
add_qc("U9. Verdict counts reconcile", all(tapply(u_verdicts$cells, paste(u_verdicts$scenario, u_verdicts$open_threshold), sum) == sum(!is.na(cmp$verdict4))),
       paste(sprintf("%s: %s", "proposal_base (open 5%)", paste(u_verdicts$verdict[u_verdicts$scenario == "proposal_base" & u_verdicts$open_threshold == 5],
                                                              u_verdicts$cells[u_verdicts$scenario == "proposal_base" & u_verdicts$open_threshold == 5], collapse = ", "))))
add_qc("U12. Every action has a primary source", all(nzchar(tg$frn_url)) && all(nzchar(tg$report_url)), "FRN and report URL for each of the 14 economies (ustr.gov pre-publication PDFs)")

# reference tables the package reports alongside the scenarios
wcsv(read_ref(file.path(uref, "ustr_third_country_china_rationale.csv")), "ustr_third_country_china_rationale.csv")
wcsv(read_ref(file.path(uref, "ustr_vs_yards_fences_design.csv")), "ustr_vs_yards_fences_design.csv")
wcsv(ustr_econ, "ustr_301_excess_capacity_2026-11-25.csv")
