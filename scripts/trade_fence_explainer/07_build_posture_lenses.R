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


# Charts 05c-05e of the trade-fence explainer: the strategic-posture question in three lenses (Secure, Compete,
# Deploy), each comparing a posture-engine measure for the United States with the US Trade Restrictiveness Index on the
# 4 December 2026 regime. Run after 01_build_data.R (reads data/05_yards_fences_audit.csv; appends checks P1-P4 to
# data/qc_checks.csv) and before 02_draw_charts.R. Functions: R/trade_fence_explainer/posture_lenses.R.

source(file.path(repo_root, "R", "trade_fence_explainer", "posture_lenses.R"))
config <- getOption("opportunity_security.config")
cfg <- yaml::read_yaml(Sys.getenv("OPSI_TRADE_FENCE_EXPLAINER", file.path(repo_root, "config", "trade_fence_explainer.yml")))
lc <- cfg$posture_lenses
abs_path <- function(p) if (grepl("^([A-Za-z]:)?[/\\\\]", p)) p else file.path(repo_root, p)
data_out <- file.path(abs_path(cfg$output_dir), "data")
wcsv <- function(x, f) utils::write.csv(x, file.path(data_out, f), row.names = FALSE, na = "")
qc <- list()
add_qc <- function(check, pass, detail) qc[[length(qc) + 1]] <<- data.frame(check = check, pass = pass, detail = detail)

pp <- file.path(repo_root, config$processed_dir, lc$posture_table)
if (!file.exists(pp)) stop(pp, " not found.")
cols <- c("iso3", "tech", "supply_chain", "strategic_choice", "supply_chain_need", "supply_chain_need_score", "need_high", "security_rationale",
          "coercive_import_share", "strategic_industrial_value", "prize_high", "siv_market", "siv_commons", "siv_option",
          "competitive_position_score", "cp_high", "deployment_need", "dn_demand", "dn_policy_gap", "dn_system", "dn_demand_score",
          "dn_policy_gap_score", "dn_system_score", "dn_demand_note", "dn_confidence")
hdr <- names(utils::read.csv(pp, nrows = 1, check.names = FALSE))
miss <- setdiff(cols, hdr)
if (length(miss)) stop("Posture table lacks: ", paste(miss, collapse = ", "))
posture <- utils::read.csv(pp, colClasses = ifelse(hdr %in% cols, NA, "NULL"), check.names = FALSE, stringsAsFactors = FALSE)
us <- tfe_posture_usa(posture)
names(us)[names(us) == "strategic_choice"] <- "strategic_choice_posture"
audit <- utils::read.csv(file.path(data_out, "05_yards_fences_audit.csv"), stringsAsFactors = FALSE, na.strings = c("", "NA"))
# Supply-chain need on the latest US trade (06_update_us_need.R), when need_basis is "latest": the engine's values stay
# in the CSV as *_engine; the Yards & Fences choice (the colour) is the engine's.
nu_path <- file.path(data_out, "05c_need_update.csv")
need_basis <- if (identical(lc$need_basis, "latest") && file.exists(nu_path)) "latest" else "engine"
if (need_basis == "latest") {
  nu <- utils::read.csv(nu_path, stringsAsFactors = FALSE)
  k <- match(paste(us$tech, us$stage), paste(nu$tech, nu$stage))
  hit <- !is.na(k)
  us$supply_chain_need_engine <- us$supply_chain_need; us$need_high_engine <- us$need_high
  us$supply_chain_need[hit] <- nu$supply_chain_need_2026[k[hit]]
  us$supply_chain_need_score[hit] <- nu$need_score_2026[k[hit]]
  us$need_high[hit] <- nu$need_high_2026[k[hit]]
}
L <- tfe_posture_lenses(audit, us, as.numeric(lc$high_fence), as.numeric(lc$high_deploy),
                        if (is.null(lc$deploy_x)) "deployment_need" else lc$deploy_x)
L$secure$need_basis <- need_basis
if (need_basis == "latest") {
  k2 <- match(paste(L$secure$tech, L$secure$stage), paste(us$tech, us$stage))
  L$secure$supply_chain_need_engine <- us$supply_chain_need_engine[k2]
  L$secure$need_high_engine <- toupper(as.character(us$need_high_engine[k2])) %in% c("TRUE", "T", "1")
}
wcsv(L$secure[order(-L$secure$supply_chain_need), ], "05c_secure_lens.csv")
wcsv(L$compete[order(-L$compete$strategic_industrial_value), ], "05d_compete_lens.csv")
wcsv(L$deploy[order(-L$deploy$lens_x), ], "05e_deploy_lens.csv")

# --- quality checks ---------------------------------------------------------------------------------------------------
chk <- merge(audit[c("tech", "stage", "strategic_choice")], us[c("tech", "stage", "strategic_choice_posture")], by = c("tech", "stage"))
chk <- chk[!is.na(chk$strategic_choice) & nzchar(chk$strategic_choice), ]
add_qc("P1. Lens charts read the same posture as chart 5", all(chk$strategic_choice == chk$strategic_choice_posture),
       sprintf("%d of %d cells: the choice in the posture table equals chart 5's", sum(chk$strategic_choice == chk$strategic_choice_posture), nrow(chk)))
n_s <- nrow(L$secure); n_d <- nrow(L$deploy)
no_coer <- is.na(L$secure$tri_coercive)
add_qc("P2. Every assessed cell has its lens measure", !anyNA(L$secure$supply_chain_need) && !anyNA(L$compete$strategic_industrial_value) &&
         !anyNA(L$deploy$deployment_need) && !anyNA(c(L$compete$tri_all, L$deploy$tri_all)) && all(L$secure$tri_all[no_coer] < 0.1 | is.na(L$secure$tri_all[no_coer])),
       sprintf("%d producing cells (need, value, fence) and %d deployment cells (deployment need, fence); no coercive-supplier index for %d cells with no 2024 imports from coercive suppliers (%s)",
               n_s, n_d, sum(no_coer), paste(L$secure$tech[no_coer], tolower(L$secure$stage[no_coer]), collapse = ", ")))
nh <- L$secure$need_high
add_qc("P3. High need follows the engine (percentile >= 0.67 and score >= 0.10)",
       all(nh == (L$secure$supply_chain_need >= as.numeric(lc$high_need) & L$secure$need_score >= 0.10)),
       sprintf("%d of %d producing cells have high supply-chain need", sum(nh), n_s))
ph <- L$compete$prize_high
add_qc("P4. High prize follows the engine (value >= 0.6, not market-only)",
       all(!ph | L$compete$strategic_industrial_value >= as.numeric(lc$high_prize)),
       sprintf("%d of %d producing cells have a high Strategic Industrial Value; %d below 0.6 or capped", sum(ph), n_s, sum(!ph)))
q_old <- utils::read.csv(file.path(data_out, "qc_checks.csv"), stringsAsFactors = FALSE)
q_old <- q_old[!grepl("^P[0-9]+\\.", q_old$check), ]
wcsv(rbind(q_old, do.call(rbind, qc)), "qc_checks.csv")
tab <- function(d) paste(sprintf("%s %d", names(table(d$quadrant)), as.integer(table(d$quadrant))), collapse = "; ")
message("Secure lens: ", tab(L$secure), "\nCompete lens: ", tab(L$compete), "\nDeploy lens: ", tab(L$deploy),
        sprintf("\nQC %d/%d pass.", sum(vapply(qc, function(x) isTRUE(x$pass), logical(1))), length(qc)))
