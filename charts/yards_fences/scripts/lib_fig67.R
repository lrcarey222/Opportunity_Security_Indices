# Shared inputs of Figures 6 and 7 (IO). Sourced by scripts/06_partner_tariff_exposure.R and scripts/07_tariff_alignment.R
# after lib_render.R and yf_figure(). Not a figure script (run_all.R only runs NN_*.R).
#
# Reuses the audit's own classification code from the repo (pure functions, sourced, not copied):
#   R/strategic_position/trade_restrictiveness.R  tri_posture_verdict(), tri_basket_cells()
#   R/trade_fence_explainer/explainer_data.R      tfe_verdict4(), tfe_dollar_weighted(), tfe_dedup_coverage()
for (f in c("R/strategic_position/trade_restrictiveness.R", "R/trade_fence_explainer/explainer_data.R"))
  source(file.path(REPO_ROOT, f))
source(file.path(YF_DIR, "R", "fig06_tariff_exposure.R"))

AUDIT_FILE <- c("outputs", "trade_fence_explainer", "data", "05_yards_fences_audit.csv")
audit <- do.call(yf_csv, c(list("repo"), as.list(AUDIT_FILE)))
build_info <- yf_csv("repo", "outputs", "trade_fence_explainer", "data", "build_info.csv")
BI <- stats::setNames(build_info$value, build_info$item)
cfg_tri <- yaml::read_yaml(yf_in("repo", "config", "us_trade_restrictiveness.yml"))
OPEN <- cfg_tri$thresholds$open; HIGH <- cfg_tri$thresholds$high
stopifnot(identical(as.numeric(BI[["open_threshold"]]), as.numeric(OPEN)), identical(as.numeric(BI[["high_threshold"]]), as.numeric(HIGH)))

# YF_FIG67_CACHE=1 reuses the USA slice from the last full run while iterating on layout (final runs read the table).
cache_f <- yf_processed("fig67_posture_usa.rds")
if (identical(Sys.getenv("YF_FIG67_CACHE"), "1") && file.exists(cache_f)) {
  posture_usa <- readRDS(cache_f)
} else {
  sp <- yf_rds("posture_outputs", "strategic_position_tbl.rds")
  posture_usa <- as.data.frame(sp[sp$iso3 == "USA", c("tech", "supply_chain", "strategic_posture", "strategic_choice", "fence_level",
                                                      "yard", "yard_rollup", "posture_variant")])
  rm(sp); invisible(gc())
  saveRDS(posture_usa, cache_f)
}
names(posture_usa)[names(posture_usa) == "supply_chain"] <- "stage"

cur <- f67_current_audit(audit, posture_usa, tri_posture_verdict, tfe_verdict4, OPEN, HIGH)
pdiff <- f67_posture_diff(audit, posture_usa)

# TRI cells (scripts/28): the headline measure the audit's tri_* columns carry, for QC and the trusted import share.
tri_cells <- yf_rds("tri_outputs", "us_trade_restrictiveness_cells.rds")
TRI_MEASURE <- "collected_2026-08_adcvd"
tc <- tri_cells[tri_cells$measure == TRI_MEASURE, ]
w_all <- stats::setNames(tc$w_total[tc$supplier_group == "All suppliers"], paste(tc$tech, tc$stage, sep = "|")[tc$supplier_group == "All suppliers"])
w_tr <- stats::setNames(tc$w_total[tc$supplier_group == "Trusted"], paste(tc$tech, tc$stage, sep = "|")[tc$supplier_group == "Trusted"])
trusted_share <- w_tr[names(w_all)] / w_all
trusted_share[is.na(trusted_share)] <- 0

# QC: the audit's TRI columns equal the scripts/28 cells for the headline measure (Aug 2026 observed + AD/CVD).
qc67 <- list()
local({
  key <- paste(cur$tech, cur$stage, sep = "|")
  map <- c(tri_trusted = "Trusted", tri_coercive = "Coercive", tri_china = "China", tri_nonaligned = "Nonaligned", tri_all = "All suppliers")
  for (g in names(map)) {
    grp <- map[[g]]
    ref <- stats::setNames(tc$tri[tc$supplier_group == grp], paste(tc$tech, tc$stage, sep = "|")[tc$supplier_group == grp])
    dd <- abs(cur[[g]] - unname(ref[key]))
    qc67[[g]] <<- data.frame(check = paste0("audit ", g, " = TRI cells (", TRI_MEASURE, ", ", grp, ")"),
                             max_abs_diff = suppressWarnings(max(dd, na.rm = TRUE)),
                             na_mismatch = sum(xor(is.na(cur[[g]]), is.na(unname(ref[key])))))
  }
})
qc67 <- do.call(rbind, qc67)
print(qc67)
stopifnot(all(qc67$max_abs_diff < 1e-6), all(qc67$na_mismatch == 0))

VINTAGE_67 <- sprintf(paste0("TRI: Census calculated duty, %s (latest monthly Census in the tracker) + AD/CVD deposits in force ",
                             "3 Nov 2026, 2024 import weights (Trade War Tracker method; scripts/28). US posture: canonical ",
                             "strategic_position_tbl.rds (2026-12-05 rebuild, main c1bbb369). Audit file: trade-fence explainer ",
                             "build (snapshot %s; tri commit %s)."),
                      format(as.Date(paste0(BI[["data_month"]], "-01")), "%B %Y"), BI[["snapshot_date"]], substr(BI[["tri_repo_commit"]], 1, 8))
SOURCE_67 <- paste0("Source: NEIS Center analysis of US Census imports and calculated duties (via Trade War Tracker, M. Waugh), ",
                    "Federal Register AD/CVD orders, and the OSI strategic position table (USA, 2026-12-05).")
