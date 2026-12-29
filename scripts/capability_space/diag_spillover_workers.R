# Industrial Capability Space diagnostics, Output L3: do people who leave motor vehicles go to electrical equipment,
# aerospace and ordnance, or machinery more often than people who leave other manufacturing industries?
# Test A3 (supporting) of docs/capability_space/AUTO_SPILLOVER_TEST_PLAN.md. Descriptive: no causal reading.
# Pure helpers: R/capability_space/cs_worker_moves.R. Input from scripts/capability_space/fetch_cps_asec.R.
#
# Usage (from the repo root):  Rscript scripts/capability_space/diag_spillover_workers.R
# Input:   outputs/capability_space/normalized/census_cps_asec/asec_moves_persons.csv.gz (git-ignored)
# Outputs: outputs/capability_space/diagnostics/L_auto_spillovers/L3_worker_moves.csv, L3_worker_ratios.csv
#
# Choices fixed before any mover was counted (28 December 2026):
#   - survey years 2003-2026 (one family of industry codes; 1992-2002 codes lump batteries with semiconductors, so
#     those years serve only as a check for the other destinations; 1994 has no labor force status);
#   - adults 18+, employed now, longest job last year in manufacturing; leaver = different detailed industry code now;
#   - allocated values dropped: imputed supplement, allocated last-year industry, allocated current-job block;
#   - main = weighted logit, controls education, age, sex, year ('base'), then also state ('base+state'), standard
#     errors clustered by state. Every other row is a check and is labelled so.
#   - fewer than 30 actual auto movers in a cell = 'thin'.

local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]))) else getwd()
  f <- file.path(here, "..", "utils", "capability_space_io.R")
  if (!file.exists(f)) f <- file.path(getwd(), "scripts", "utils", "capability_space_io.R")
  source(f)
})
cfg <- cs_config(cs_find_root())
source(file.path(cfg$root, "R", "capability_space", "cs_worker_moves.R"))
say <- function(...) message("[diag_spillover_workers] ", ...)
L_DIR <- "L_auto_spillovers"
dir.create(cs_path(cfg, "diagnostics", L_DIR), recursive = TRUE, showWarnings = FALSE)
THIN <- 30L

f <- cs_path(cfg, "normalized", "census_cps_asec", "asec_moves_persons.csv.gz")
if (!file.exists(f)) stop("Run scripts/capability_space/fetch_cps_asec.R first.")
d <- cs_wm_prepare(as.data.frame(data.table::fread(f, showProgress = FALSE)))
d$leaver_sub <- cs_wm_subsector_leaver(d)
d$occ_group <- ifelse(d$occ_major_last %in% 1:10, "management_professional", ifelse(d$occ_major_last %in% 21, "production", "other"))
main <- d$year >= 2003
clean <- !d$alloc_supplement & !d$alloc_ind_last & !d$alloc_ind_now
BASE <- c("educ", "age_band", "female", "year"); STATE <- c(BASE, "state")

# ---- 1. Counts ----------------------------------------------------------------------------------------------------
PERIODS <- list(c(2003, 2008), c(2009, 2014), c(2015, 2020), c(2021, 2026))
moves <- c(list(cs_wm_moves(d[main & clean, ], "allocated values dropped"),
                cs_wm_moves(d[main, ], "all records, allocated values kept"),
                cs_wm_moves(d[!main & clean, ], "check: 1990 code list, allocated values dropped")),
           lapply(PERIODS, function(p) cs_wm_moves(d[clean & d$year >= p[1] & d$year <= p[2], ], "allocated values dropped, by period")))
moves <- do.call(rbind, moves)
moves$unit_note <- "movers_n, origin_leavers_n, origin_workers_n: actual survey records; *_weighted_per_year: persons, average per survey year (March supplement weight); share_of_leavers_weighted: 0-1"
cs_write_table(cfg, moves, "diagnostics", file.path(L_DIR, "L3_worker_moves.csv"))

# ---- 2. Ratios ------------------------------------------------------------------------------------------------------
DEST <- cs_wm_destinations()
lv <- d$leaver %in% TRUE
spec <- function(id, role, rows, controls = BASE, model = "logit", weighted = TRUE, cluster = "state", note = "")
  list(id = id, role = role, rows = rows, controls = controls, model = model, weighted = weighted, cluster = cluster, note = note)
S <- list(
  spec("main", "main", main & clean & lv, note = "base controls"),
  spec("main_state", "main", main & clean & lv, STATE, note = "base controls and state"),
  spec("no_controls", "check", main & clean & lv, character(), note = "raw ratio"),
  spec("occupation", "check", main & clean & lv, c(STATE, "occ_group"), note = "adds last year's occupation group (management and professional; production; other)"),
  spec("robust_se", "check", main & clean & lv, STATE, cluster = NULL, note = "standard errors not clustered"),
  spec("poisson", "check", main & clean & lv, STATE, model = "poisson", note = "Poisson model"),
  spec("linear", "check", main & clean & lv, STATE, model = "lpm", note = "linear probability model"),
  spec("unweighted", "check", main & clean & lv, STATE, weighted = FALSE, note = "no survey weights"),
  spec("keep_current_job_allocated", "check", main & lv & !d$alloc_supplement & !d$alloc_ind_last, STATE, note = "keeps records whose current-job block is allocated"),
  spec("keep_all_allocated", "check", main & lv, STATE, note = "keeps every allocated value, including fully imputed supplements"),
  spec("subsector_leavers", "check", main & clean & d$leaver_sub %in% TRUE, STATE, note = "leaver = subsector changed, not only the detailed code"),
  spec("stayed_in_manufacturing", "check", main & clean & lv & d$dest_mfg %in% TRUE, STATE, note = "only leavers who now work in another manufacturing industry"),
  spec("all_workers", "check", main & clean, STATE, note = "all origin workers incl. stayers in the denominator"))
for (p in PERIODS) S[[length(S) + 1]] <- spec(sprintf("period_%d_%d", p[1], p[2]), "check", clean & lv & d$year >= p[1] & d$year <= p[2], note = "base controls, one six-year period")
S[[length(S) + 1]] <- spec("old_codes_1992_2002", "check", !main & clean & lv, cluster = NULL, note = "1990 code list; electrical equipment not separable; no state field before 2001")
S[[length(S) + 1]] <- spec("all_years_1992_2026", "check", clean & lv, cluster = NULL, note = "both code lists pooled; electrical equipment not available before 2003; no state control")

run <- function(sp, dn, origin = "motor_vehicles") {
  z <- d[sp$rows, ]
  z$auto <- as.integer(z$origin %in% origin)
  if (dn %in% c("electrical_equipment", "electrical_and_appliances", "any_tested") && any(z$year < 2003)) return(NULL)
  r <- cs_wm_ratio(cs_wm_sample(z, DEST[[dn]]$groups), sp$controls, sp$model, sp$weighted, sp$cluster)
  cbind(data.frame(destination = dn, destination_label = DEST[[dn]]$label, destination_role = DEST[[dn]]$role,
                   origin = paste(origin, collapse = "+"), spec = sp$id, spec_role = sp$role, years = paste(range(z$year), collapse = "-"),
                   controls = if (length(sp$controls)) paste(sp$controls, collapse = "+") else "none", model = sp$model,
                   weighted = sp$weighted, se = if (is.null(sp$cluster)) "heteroskedasticity-robust" else paste("clustered by", sp$cluster),
                   stringsAsFactors = FALSE), r, note = sp$note)
}
res <- list()
for (sp in S) { for (dn in names(DEST)) res[[length(res) + 1]] <- run(sp, dn); say(sp$id) }

# Each manufacturing origin in turn against all other manufacturing leavers (rank of autos among origins).
ORIG <- list("motor_vehicles", c("aerospace", "ordnance"), "electrical_equipment", "machinery", "metals", "electronics",
             c("chemicals_plastics", "pharmaceuticals"), "food", c("other_manufacturing", "appliances"))
sp <- spec("origin_in_turn", "check", main & clean & lv, note = "each origin against all other manufacturing leavers, base controls")
for (dn in names(DEST)[vapply(DEST, function(x) x$role != "split", NA)]) for (o in ORIG) {
  if (any(o %in% DEST[[dn]]$groups)) next
  res[[length(res) + 1]] <- run(sp, dn, o)
}
res <- do.call(rbind, res)
names(res)[names(res) %in% c("n_auto", "movers_auto", "rate_auto")] <- c("n_origin", "movers_origin", "rate_origin")
res$p_holm <- NA_real_
for (m in c("main", "main_state")) { i <- res$spec == m & res$destination_role == "tested"; res$p_holm[i] <- stats::p.adjust(res$p[i], "holm") }
res$ratio_detectable_80pct <- cs_wm_mde(res$se_log)
res$thin <- res$movers_origin < THIN
res$reading <- cs_wm_reading(res$ratio, res$lo, res$hi)
res$unit_note <- "ratio: leavers' probability of moving to the destination, origin's leavers over the same people had they left other manufacturing (model-based); lo, hi: 95% interval; rates 0-1; n and movers: actual survey records"
cs_write_table(cfg, res, "diagnostics", file.path(L_DIR, "L3_worker_ratios.csv"))

show <- c("destination", "spec", "n_origin", "movers", "movers_origin", "rate_origin", "rate_counterfactual", "ratio", "lo", "hi", "p_holm", "ratio_detectable_80pct", "thin", "reading")
pr <- res[res$destination_role != "split" & res$spec != "origin_in_turn", show]
num <- vapply(pr, is.double, NA); pr[num] <- lapply(pr[num], signif, 3)
options(width = 250); print(pr, row.names = FALSE)
