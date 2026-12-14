source(local({
  resolve_bootstrap_path <- function() {
    candidate_starts <- character()
    fa <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
    if (length(fa) > 0) candidate_starts <- c(candidate_starts, dirname(sub("^--file=", "", fa[1])))
    candidate_starts <- unique(c(candidate_starts, getwd()))
    for (start in candidate_starts) {
      d <- normalizePath(start, winslash = "/", mustWork = FALSE)
      while (dirname(d) != d) {
        bootstrap <- file.path(d, "scripts", "utils", "bootstrap.R")
        if (file.exists(bootstrap)) return(bootstrap)
        d <- dirname(d)
      }
    }
    stop("Unable to resolve script path for bootstrap.")
  }
  resolve_bootstrap_path()
}))

# Is the 25 November 2026 USTR proposal (14 Section 301 structural-excess-capacity notices; PROPOSED, not in force) a
# structural change in what explains US tariffs? Rebuilds the tariff index of the 622 supplier x technology-stage pairs
# of the TRI regression (10_tri_regression.R) under the Dec 4 statutory regime (A), the proposal (B) and the increment
# (C = B - A) from the line-level scenarios of 01_build_data.R / 01b_ustr_proposal.R, splits each outcome's variance
# between products and suppliers, and fits a small model of the increment. Reads the fitted frame of 10 (not re-run);
# writes ustr_variance_decomposition.csv, ustr_increment_models.csv and ustr_dyads.csv to the regression output folder.

for (f in c("R/strategic_position/trade_restrictiveness.R", "R/trade_fence_explainer/trade_overview.R",
            "R/trade_fence_explainer/tri_regression.R", "R/trade_fence_explainer/ustr_regression.R")) source(file.path(repo_root, f))
config <- getOption("opportunity_security.config")
cfg <- yaml::read_yaml(Sys.getenv("OPSI_TRADE_FENCE_EXPLAINER", file.path(repo_root, "config", "trade_fence_explainer.yml")))
rc <- cfg$tri_regression
abs_path <- function(p) if (grepl("^([A-Za-z]:)?[/\\\\]", p)) p else file.path(repo_root, p)
need <- function(p) { if (!file.exists(p)) stop(p, " not found."); p }
proc <- file.path(repo_root, config$processed_dir)
out <- abs_path(rc$output_dir); dir.create(out, recursive = TRUE, showWarnings = FALSE)
wcsv <- function(x, f) utils::write.csv(x, file.path(out, f), row.names = FALSE, na = "")
uref <- function(f) utils::read.csv(need(abs_path(file.path(cfg$ustr_proposal$reference_dir, f))), colClasses = "character",
                                    check.names = FALSE, na.strings = character())
B <- as.integer(Sys.getenv("OPSI_USTR_REG_BOOT", "9999"))         # wild cluster bootstrap draws (reported tests)

# --- 1. the estimation frame of 10 and the line-level scenarios --------------------------------------------------------
x <- readRDS(need(file.path(proc, rc$models_out)))
s <- x$data
goods <- as.data.frame(readRDS(need(file.path(proc, "trade_fence_explainer", "goods_ustr_scenarios.rds"))))
goods <- goods[goods$w > 0, ]
goods$s232[is.na(goods$s232)] <- "none"
# Every line of the pair counts (tau_dec4 and the proposal rates are defined on all lines: lines with no August 2026
# entry fall back on their 2024 rate plus the statutory change), so the 622 pairs of 10 keep their full baskets. The
# explainer's cell indices (01_build_data.R, tri_by_cell(keep = "matched_dec4")) use only lines matched to an August
# 2026 rate or under AD/CVD; that index is kept as a check (35 pairs have no matched line).
TAUS <- c(tri_dec4 = "tau_dec4", tri_pb = "tau_pb", tri_ph = "tau_ph", tri_pd = "tau_pd")
gm <- goods
gm$tau_dec4[!gm$matched_dec4 %in% TRUE] <- NA_real_
# same cells as 10_tri_regression.R: the producing stages of the explainer's technologies
master <- utils::read.csv(need(file.path(repo_root, "data", "reference", "energy_hs6_master.csv")), colClasses = "character")
all_techs <- c("Batteries", "Coal", "Electric Grid", "Electric Vehicles", "Gas", "Geothermal", "Green Hydrogen", "Nuclear", "Oil", "Solar", "Wind")
cells <- tfe_producing_cells(tri_basket_cells(master, all_techs), unlist(cfg$techs))
partners <- unique(s$iso3)
dt <- tfe_dyad_tri(goods, cells, partners, TAUS)
dt_m <- tfe_dyad_tri(gm, cells, partners, c(tri_dec4_matched = "tau_dec4"))
key <- function(z) paste(z$iso3, z$tech, z$stage)
keep <- c("iso3", "unit", "tech", "stage", "cell", "group", "china", "unique_share", "imports_2024", "tri_stat", "tri_stat_adcvd", "tri_2024",
          "fta", "log_unit_trade", "geo_distance", "dyad_deficit_share", "mkt_access", "fdi_rank")
d <- s[keep]
k <- match(key(d), key(dt))
if (anyNA(k)) stop(sum(is.na(k)), " of the 622 pairs have no line in goods_ustr_scenarios.rds.")
for (v in names(TAUS)) d[[v]] <- dt[[v]][k]
if (anyNA(d[names(TAUS)])) stop("Missing index values among the 622 pairs.")
km <- match(key(d), key(dt_m))
d$tri_dec4_matched <- dt_m$tri_dec4_matched[km]
d$matched_share <- dt_m$coverage_tri_dec4_matched[km]
d$inc_pb <- d$tri_pb - d$tri_dec4                                     # C: the proposal increment (base case)
d$inc_ph <- d$tri_ph - d$tri_dec4                                     # the high case, a sensitivity
d$inc_pd <- d$tri_pd - d$tri_dec4                                     # the deal case, a sensitivity
d$stage <- factor(d$stage)

# --- 2. supplier-level USTR variables -----------------------------------------------------------------------------------
econ <- uref("ustr_301_excess_capacity_2026-11-25.csv")
rat <- uref("ustr_third_country_china_rationale.csv")
uv <- tfe_ustr_unit_vars(sort(unique(d$unit)), econ, rat)
d <- merge(d, uv, by = "unit", sort = FALSE)
d <- d[order(d$unit, d$tech, d$stage), ]
# the designation must agree with the line-level scenario (lines of a policy unit carry its USTR economy)
eu27 <- unlist(rc$eu27)
lu <- unique(data.frame(unit = ifelse(goods$iso3 %in% eu27, "EU", goods$iso3), tgt = !is.na(goods$ustr_economy))[goods$iso3 %in% partners, ])
lu <- stats::aggregate(tgt ~ unit, data = lu, FUN = any)
chk <- all(as.logical(uv$ustr_target) == lu$tgt[match(uv$unit, lu$unit)])
if (!chk) stop("USTR designation of the policy units disagrees with goods_ustr_scenarios.rds.")
if (any(abs(d$inc_pb[d$ustr_target == 0]) > 1e-9)) stop("Pairs of units not targeted have a non-zero increment.")
nme_identical <- identical(uv$ustr_nme_fdi, uv$ustr_target)

# --- 3. variance decomposition: A, B, C (and A' = the regression's statutory level; the high and deal cases) ------------
OUT <- c(A_dec4_statutory = "tri_dec4", B_proposal_base = "tri_pb", C_increment_base = "inc_pb", A_prime_tri_stat = "tri_stat",
         B_proposal_high = "tri_ph", C_increment_high = "inc_ph", C_increment_deal = "inc_pd")
BLOCKS <- list(`supplier grouping (trusted / nonaligned / coercive)` = "group",
               `USTR designation (target, base rate, framework rule)` = "ustr_target + ustr_rate + ustr_framework",
               `USTR target (one dummy)` = "ustr_target",
               `China (one dummy)` = "china")
vd <- do.call(rbind, lapply(names(OUT), function(o) cbind(estimand = o, tfe_ustr_variance_decomp(d, OUT[[o]], BLOCKS))))
ls <- tfe_ustr_level_split(d$tri_dec4, d$inc_pb, d$unique_share)
vd <- rbind(vd, data.frame(estimand = "B_proposal_base", outcome = "tri_pb", component = ls$component, measure = "share_of_var_B", value = ls$share_of_var_B))
vd$sample <- "all pairs"
# China carries most of the increment: the same split without China, and of the increment among the targets only (is the
# proposal's own variation product- or country-driven beyond the target / not-target split?)
nc <- d[d$iso3 != "CHN", ]
vd_nc <- do.call(rbind, lapply(names(OUT)[1:3], function(o) cbind(estimand = o, tfe_ustr_variance_decomp(nc, OUT[[o]], BLOCKS[1:3]))))
lsn <- tfe_ustr_level_split(nc$tri_dec4, nc$inc_pb, nc$unique_share)
vd_nc <- rbind(vd_nc, data.frame(estimand = "B_proposal_base", outcome = "tri_pb", component = lsn$component, measure = "share_of_var_B", value = lsn$share_of_var_B))
vd_nc$sample <- "without China"
tg <- d[d$ustr_target == 1, ]
vd_tg <- do.call(rbind, lapply(names(OUT)[1:3], function(o) cbind(estimand = o, tfe_ustr_variance_decomp(tg, OUT[[o]],
  list(`supplier grouping (trusted / nonaligned / coercive)` = "group", `USTR notice terms (base rate, framework rule)` = "ustr_rate + ustr_framework")))))
vd_tg$sample <- "USTR targets only"
vd <- rbind(vd, vd_nc, vd_tg)
nn <- function(z) c(n_dyads = nrow(z), n_units = length(unique(z$unit)), n_cells = length(unique(z$cell)))
ns <- rbind(`all pairs` = nn(d), `without China` = nn(nc), `USTR targets only` = nn(tg))
vd$n_dyads <- ns[vd$sample, "n_dyads"]; vd$n_units <- ns[vd$sample, "n_units"]; vd$n_cells <- ns[vd$sample, "n_cells"]
vd$note <- ifelse(vd$estimand == "A_prime_tri_stat", "reproduces the level rows of variance_decomposition.csv (engine statutory rates, no AD/CVD)", "")
wcsv(vd, "ustr_variance_decomposition.csv")

# QC: A' reproduces 10's level decomposition (same frame, weights and fixed effects)
old <- utils::read.csv(need(file.path(out, "variance_decomposition.csv")), stringsAsFactors = FALSE)
pick <- function(e, comp, meas = "r2") vd$value[vd$estimand == e & vd$component == comp & vd$measure == meas]
qc_cell <- abs(pick("A_prime_tri_stat", "product (technology x stage cell) fixed effects") - old$r2[old$estimand == "level" & old$component == "technology x stage cell"])
qc_unit <- abs(pick("A_prime_tri_stat", "supplier (policy unit) fixed effects") - old$r2[old$estimand == "level" & old$component == "policy unit"])
if (max(qc_cell, qc_unit) > 1e-6) warning(sprintf("A' does not reproduce variance_decomposition.csv (cell %.2e, unit %.2e).", qc_cell, qc_unit))

# --- 4. the increment: cell fixed effects plus a few supplier-level variables, CV3 and wild cluster bootstrap by unit -----
# Supplier and pair variables as in 10 (standardized at their own level: index points per s.d.); ustr_target,
# ustr_framework and fta 0/1; ustr_rate in percentage points (0 where not targeted, so with ustr_target in the model it
# is the slope across the targets' notices). At most five supplier-level regressors per model (21 policy units).
# China is one cluster, so a China dummy has no cluster-robust standard error: China is dropped in a check instead.
# The NME / Chinese-FDI flag of the notices is identical to the target dummy for these 21 units (every notice cites it).
MOD <- list(
  I1_designation = list(vars = "ustr_target", note = "designation alone"),
  I2_notice_terms = list(vars = c("ustr_target", "ustr_rate", "ustr_framework"), note = "the notices' terms"),
  I3_notice_terms_controls = list(vars = c("ustr_target", "ustr_rate", "ustr_framework", "fta", "log_unit_trade"), note = "notice terms with the regression's supplier controls"),
  I4_existing_explanations = list(vars = c("fta", "log_unit_trade", "geo_distance", "mkt_access", "fdi_rank", "dyad_deficit_share"),
                                  note = "no designation variables: do the existing explanations predict the increment?"),
  I5_designation_explanations = list(vars = c("ustr_target", "geo_distance", "mkt_access", "fdi_rank", "dyad_deficit_share"),
                                     note = "designation with the existing supplier explanations"))
im <- do.call(rbind, lapply(names(MOD), function(m) tfe_ustr_increment_model(d, "inc_pb", MOD[[m]]$vars, m, B = B, note = MOD[[m]]$note)))
im <- rbind(im,
            tfe_ustr_increment_model(d[d$iso3 != "CHN", ], "inc_pb", MOD$I2_notice_terms$vars, "I2_notice_terms_no_china", B = B, note = "China left out"),
            tfe_ustr_increment_model(d, "inc_ph", MOD$I2_notice_terms$vars, "I2_notice_terms_high_case", B = B, note = "high case (alternative rates)"),
            data.frame(model = "NME_flag", outcome = "inc_pb", term = "ustr_nme_fdi", estimate = NA_real_, se_cv3 = NA_real_, df = NA_real_, p_cv3 = NA_real_,
                       p_wcr_boot = NA_real_, n = nrow(d), clusters = length(unique(d$unit)), r2 = NA_real_, within_r2 = NA_real_,
                       note = if (nme_identical) "not identified: equals ustr_target for all 21 policy units (every notice cites NME inputs or FDI)" else "see ustr_dyads.csv"))
wcsv(im, "ustr_increment_models.csv")

# --- 5. the pairs ----------------------------------------------------------------------------------------------------------
dd <- d[c("iso3", "unit", "tech", "stage", "cell", "group", "unique_share", "imports_2024", "tri_2024", "tri_stat", "tri_stat_adcvd", "tri_dec4",
          "tri_dec4_matched", "matched_share", "tri_pb", "inc_pb", "tri_ph", "inc_ph", "tri_pd", "inc_pd", "ustr_target", "ustr_rate", "ustr_framework",
          "ustr_nme_fdi", "fta", "log_unit_trade", "geo_distance", "mkt_access", "fdi_rank", "dyad_deficit_share")]
dd$stage <- as.character(dd$stage)
wcsv(dd, "ustr_dyads.csv")

# --- console summary ---------------------------------------------------------------------------------------------------------
options(width = 200)
cat(sprintf("\nUSTR regression: %d pairs, %d policy units (%d targeted), %d cells. Dec 4 index, all lines vs matched lines only (%d pairs with a matched line): r = %.4f.\n",
            nrow(d), length(unique(d$unit)), sum(uv$ustr_target), length(unique(d$cell)), sum(!is.na(d$tri_dec4_matched)),
            stats::cor(d$tri_dec4, d$tri_dec4_matched, use = "complete.obs")))
cat(sprintf("Weighted mean share of pair imports on matched lines: %.3f.\n", stats::weighted.mean(d$matched_share, d$unique_share)))
cat(sprintf("QC: A' reproduces variance_decomposition.csv level rows (|diff| cell %.1e, unit %.1e); NME flag identical to target: %s.\n\n", qc_cell, qc_unit, nme_identical))
hd <- vd[vd$measure %in% c("r2", "shapley_share", "partial_r2_within_cells", "share_of_supplier_gain", "variance", "mean") &
           vd$estimand %in% names(OUT)[1:4] & vd$sample == "all pairs", c("estimand", "component", "measure", "value")]
hw <- stats::reshape(hd, idvar = c("component", "measure"), timevar = "estimand", direction = "wide")
names(hw) <- sub("^value[.]", "", names(hw))
print(hw, digits = 3, row.names = FALSE)
cat("\n"); print(ls, digits = 3, row.names = FALSE)
cat("\nWithout China / USTR targets only:\n")
hs <- vd[vd$sample != "all pairs" & vd$measure %in% c("r2", "shapley_share", "share_of_var_B", "share_of_supplier_gain", "variance"), c("sample", "estimand", "component", "measure", "value")]
print(hs, digits = 3, row.names = FALSE)
cat("\n"); print(im[c("model", "term", "estimate", "se_cv3", "p_cv3", "p_wcr_boot", "within_r2")], digits = 3, row.names = FALSE)
um <- do.call(rbind, lapply(split(d, d$unit), function(z) data.frame(unit = z$unit[1], target = z$ustr_target[1], rate = z$ustr_rate[1],
  framework = z$ustr_framework[1], pairs = nrow(z), A = stats::weighted.mean(z$tri_dec4, z$unique_share), B = stats::weighted.mean(z$tri_pb, z$unique_share),
  C = stats::weighted.mean(z$inc_pb, z$unique_share))))
cat("\n"); print(um[order(-um$C), ], digits = 3, row.names = FALSE)
