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

# US supply-chain need (the vulnerability measure of chart 05c) recomputed on January-August 2026 US trade. The posture
# engine's inputs are read as they were for the engine run (scripts/26 in the stages worktree): the ES variable
# contributions (index_outputs.rds), the import-exposure table and the raw trade balance (trade_concentration_tbl.rds).
# The US rows of the three trade-based measures are replaced with values from Census imports by partner and UN Comtrade
# exports and imports for January-August 2026, and the engine's own functions re-rank the US against every other
# economy (still on 2024 trade). The script first checks that the same functions on the unmodified inputs reproduce
# the engine's published values. Writes data/05c_need_update.csv and checks U1-U5 in data/qc_checks.csv; run after
# 03_build_trade_overview.R and before 07_build_posture_lenses.R.

for (f in c("R/utils/supply_chain_stages.R", "R/utils/scurve.R", "R/utils/country.R", "R/strategic_position/sp_helpers.R",
            "R/strategic_position/strategic_need.R", "R/strategic_position/supply_chain_need.R", "R/strategic_position/trade_restrictiveness.R",
            "R/trade_fence_explainer/trade_overview.R", "R/trade_fence_explainer/need_update.R")) source(file.path(repo_root, f))
config <- getOption("opportunity_security.config")
cfg <- yaml::read_yaml(Sys.getenv("OPSI_TRADE_FENCE_EXPLAINER", file.path(repo_root, "config", "trade_fence_explainer.yml")))
sp_cfg <- yaml::read_yaml(Sys.getenv("OPSI_STRATEGIC_POSITION", file.path(repo_root, "config", "strategic_position.yml")))
nu <- cfg$need_update
abs_path <- function(p) if (grepl("^([A-Za-z]:)?[/\\\\]", p)) p else file.path(repo_root, p)
processed_dir <- file.path(repo_root, config$processed_dir)
raw_dir <- file.path(repo_root, config$raw_data_dir)
data_out <- file.path(abs_path(cfg$output_dir), "data")
need <- function(p) { if (!file.exists(p)) stop(p, " not found."); p }
wcsv <- function(x, f) utils::write.csv(x, file.path(data_out, f), row.names = FALSE, na = "")
qc <- list()
add_qc <- function(check, pass, detail) qc[[length(qc) + 1]] <<- data.frame(check = check, pass = isTRUE(pass), detail = detail)

# --- engine inputs ------------------------------------------------------------------------------------------------------
es <- readRDS(need(file.path(processed_dir, nu$index_outputs)))$energy_security_variable_contributions
ie <- readRDS(need(file.path(processed_dir, nu$import_exposure)))
tc <- readRDS(need(file.path(processed_dir, nu$trade_balance)))
raw_def <- as.data.frame(tc[tc$variable == "deficit_gdp" & tc$data_type == "raw" & tc$sub_sector == "All", c("Country", "tech", "supply_chain", "value")])
names(raw_def)[4] <- "deficit_gdp"
us_gdp <- unique(tc$value[tc$Country == "United States" & tc$variable == "gdp" & tc$data_type == "raw"])
if (length(us_gdp) != 1) stop("US GDP is not unique in the trade-balance table.")
geo <- readRDS(need(file.path(processed_dir, "geo_alignment_tbl.rds")))
opposite <- unique(geo$partner_iso[geo$reporter_iso == "USA" & !is.na(geo$geo_alignment) & geo$geo_alignment == 0])
pp <- need(file.path(processed_dir, cfg$posture_lenses$posture_table))
pcols <- c("Country", "iso3", "tech", "supply_chain", "strategic_need_score", "strategic_need_percentile", "sn_import_dependence",
           "sn_supplier_concentration", "sn_risky_supplier_exposure", "sn_import_material", "trusted_world_share", "home_share",
           "supply_chain_need", "supply_chain_need_score", "need_high", "import_hhi", "china_share", "opposite_bloc_share", "imports_usd")
hdr <- names(utils::read.csv(pp, nrows = 1, check.names = FALSE))
P <- utils::read.csv(pp, colClasses = ifelse(hdr %in% pcols, NA, "NULL"), check.names = FALSE, stringsAsFactors = FALSE)
techs <- unlist(sp_cfg$headline_techs)
dec <- sp_cfg$decision_framework
fams <- c("sn_import_dependence", "sn_supplier_concentration", "sn_risky_supplier_exposure")

rescore <- function(es_in, ie_in) {
  sn <- as.data.frame(sp_strategic_need(es_in, ie_in, sp_cfg$strategic_need, techs = techs, geo_alignment = geo)$cells)
  q <- P
  k <- match(paste(q$iso3, q$tech, q$supply_chain), paste(sn$iso3, sn$tech, sn$supply_chain))
  for (v in c("strategic_need_score", "strategic_need_percentile", fams, "sn_import_material")) q[[v]] <- sn[[v]][k]
  out <- sp_supply_chain_need(q, dec)
  list(sn = sn, tbl = out)
}

# --- 1. the engine's functions reproduce the engine's values -----------------------------------------------------------
ix0 <- tfe_deficit_index(raw_def)
e0 <- es[es$variable == "deficit_gdp", ]
m0 <- match(paste(e0$Country, e0$tech, e0$supply_chain), paste(ix0$Country, ix0$tech, ix0$supply_chain))
d_ix <- max(abs(e0$component_value - ix0$index[m0]), na.rm = TRUE)
r0 <- rescore(es, ie)
prod <- P$supply_chain != "Deployment"
cmp <- function(a, b) { ok <- !is.na(a) | !is.na(b); max(abs(dplyr::coalesce(a[ok], -9) - dplyr::coalesce(b[ok], -9))) }
d_sn <- max(vapply(c("strategic_need_percentile", fams), function(v) cmp(r0$tbl[[v]][prod], P[[v]][prod]), numeric(1)))
d_scn <- cmp(r0$tbl$supply_chain_need[prod], P$supply_chain_need[prod])
add_qc("U1. The engine's functions reproduce its published need values", d_ix < 1e-9 && d_sn < 1e-9 && d_scn < 1e-9,
       sprintf("Max absolute difference on the unmodified inputs: deficit/GDP index %.1e, Strategic Need families and percentile %.1e, supply-chain need %.1e (%d producing rows)",
               d_ix, d_sn, d_scn, sum(prod)))

# --- 2. US trade, January-August of the latest year and of the engine's year ----------------------------------------
yrs <- c(base = as.integer(nu$baseline_year), latest = as.integer(nu$latest_year))
months <- sprintf("%02d", as.integer(unlist(cfg$trade_overview$months)))
periods <- lapply(yrs, function(y) paste0(y, "-", months))
ann <- 12 / length(months)
master <- utils::read.csv(file.path(repo_root, "data", "reference", "energy_hs6_master.csv"), colClasses = "character")
all_techs <- c("Batteries", "Coal", "Electric Grid", "Electric Vehicles", "Gas", "Geothermal", "Green Hydrogen", "Nuclear", "Oil", "Solar", "Wind")
cells <- tfe_producing_cells(tri_basket_cells(master, all_techs), unlist(cfg$techs))
basket <- unique(cells$hs6)
cfg_tri <- yaml::read_yaml(file.path(repo_root, "config", "us_trade_restrictiveness.yml"))
tri_dir <- Sys.getenv("OPSI_TWT_TRI_DIR", file.path(raw_dir, "trade_war_tracker", "how-restrictive-us-trade"))
named <- utils::read.csv(need(file.path(tri_dir, "data", "country-list.csv")), header = FALSE, colClasses = "character")[[1]]
pcodes <- utils::read.csv(file.path(repo_root, cfg_tri$partner_codes), colClasses = "character")
first_t <- min(unlist(periods))
mon <- do.call(rbind, lapply(c(named, "TOTAL"), function(code) {
  t <- as.data.frame(arrow::read_parquet(need(file.path(tri_dir, "data", "imports-hs10", paste0(code, "data-current.parquet"))),
                                         col_select = c("CON_VAL_MO", "I_COMMODITY", "time")))
  t <- t[t$time >= first_t & substr(t$I_COMMODITY, 1, 6) %in% basket, , drop = FALSE]
  if (!nrow(t)) return(NULL)
  t$value <- suppressWarnings(as.numeric(t$CON_VAL_MO)); t$value[is.na(t$value)] <- 0
  stats::aggregate(value ~ hs6 + time, data = data.frame(hs6 = substr(t$I_COMMODITY, 1, 6), time = t$time, value = t$value), FUN = sum) |>
    transform(partner = code)
}))
tot_m <- mon[mon$partner == "TOTAL", ]; nam_m <- mon[mon$partner != "TOTAL", ]
nsum <- stats::aggregate(value ~ hs6 + time, data = nam_m, FUN = sum)
row_m <- merge(tot_m[c("hs6", "time", "value")], nsum, by = c("hs6", "time"), all.x = TRUE, suffixes = c("", "_named"))
row_m$value_named[is.na(row_m$value_named)] <- 0
pm <- rbind(data.frame(hs6 = nam_m$hs6, time = nam_m$time, value = nam_m$value, iso3 = pcodes$iso3[match(nam_m$partner, pcodes$census_code)]),
            data.frame(hs6 = row_m$hs6, time = row_m$time, value = pmax(0, row_m$value - row_m$value_named), iso3 = "ROW"))
if (anyNA(pm$iso3)) stop("Census partner codes without ISO3: ", paste(unique(nam_m$partner[is.na(pm$iso3[seq_len(nrow(nam_m))])]), collapse = ", "))
ct_dir <- abs_path(cfg$comtrade_monthly_dir)
ctb <- do.call(rbind, lapply(list.files(ct_dir, pattern = "^basket[0-9]+_[0-9]{6}[.]json$", full.names = TRUE), function(f) {
  d <- jsonlite::fromJSON(f)$data
  if (!NROW(d)) return(NULL)
  data.frame(hs6 = as.character(d$cmdCode), time = paste0(substr(d$period, 1, 4), "-", substr(d$period, 5, 6)), flow = d$flowCode, value = d$primaryValue)
}))
miss <- setdiff(unlist(periods), unique(ctb$time))
if (length(miss)) stop("Comtrade basket months missing: ", paste(miss, collapse = ", "))
psum <- function(d, p) stats::aggregate(value ~ ., data = d[d$time %in% p, setdiff(names(d), "time"), drop = FALSE], FUN = sum)
meas <- lapply(names(yrs), function(k) {
  im <- tfe_us_import_measures(psum(pm, periods[[k]]), cells, opposite, annualise = ann)
  dg <- tfe_us_deficit_gdp(psum(ctb[ctb$flow == "M", c("hs6", "time", "value")], periods[[k]]),
                           psum(ctb[ctb$flow == "X", c("hs6", "time", "value")], periods[[k]]), cells, us_gdp, ann)
  merge(im, dg[c("tech", "stage", "deficit_gdp")], by = c("tech", "stage"))
})
names(meas) <- names(yrs)

# calibration: the Census January-August measures for the engine's year against the engine's own (full-year) values
eng <- as.data.frame(ie[ie$importer_iso == "USA", c("tech", "supply_chain", "import_hhi", "china_share", "opposite_bloc_share")])
eng <- merge(eng, raw_def[raw_def$Country == "United States", c("tech", "supply_chain", "deficit_gdp")], by = c("tech", "supply_chain"))
names(eng)[2] <- "stage"
cal <- merge(eng, meas$base, by = c("tech", "stage"), suffixes = c("_engine", "_census_base"))
cor_of <- function(v) suppressWarnings(stats::cor(cal[[paste0(v, "_engine")]], cal[[paste0(v, "_census_base")]], use = "complete.obs"))
mad_of <- function(v) stats::median(abs(cal[[paste0(v, "_engine")]] - cal[[paste0(v, "_census_base")]]), na.rm = TRUE)

# --- 3. US values for the latest year: the engine's value moved by the change measured on one basis ---------------------
# The Census remainder and the general- vs consumption-imports gap make the level of a Census measure differ from the
# engine's Comtrade value; the change between two January-August periods measured the same way does not carry that gap.
mv <- c("import_hhi", "china_share", "opposite_bloc_share", "deficit_gdp")
upd <- merge(eng, merge(meas$base, meas$latest, by = c("tech", "stage"), suffixes = c("_base", "_latest")), by = c("tech", "stage"))
for (v in mv) {
  upd[[paste0(v, "_change")]] <- upd[[paste0(v, "_latest")]] - upd[[paste0(v, "_base")]]
  val <- upd[[v]] + upd[[paste0(v, "_change")]]
  upd[[paste0(v, "_new")]] <- if (v == "deficit_gdp") val else pmin(pmax(val, 0), 1)
}
new_ie <- data.frame(tech = upd$tech, stage = upd$stage, imports_usd = upd$imports_usd_latest, import_hhi = upd$import_hhi_new,
                     china_share = upd$china_share_new, opposite_bloc_share = upd$opposite_bloc_share_new)
new_def <- data.frame(tech = upd$tech, stage = upd$stage, deficit_gdp = upd$deficit_gdp_new)
r1 <- rescore(tfe_replace_deficit_index(es, raw_def, new_def), tfe_replace_import_exposure(ie, new_ie))

# --- 4. output ----------------------------------------------------------------------------------------------------------
us0 <- r0$tbl[r0$tbl$iso3 == "USA" & r0$tbl$supply_chain != "Deployment", ]
us1 <- r1$tbl[r1$tbl$iso3 == "USA" & r1$tbl$supply_chain != "Deployment", ]
k <- match(paste(us0$tech, us0$supply_chain), paste(us1$tech, us1$supply_chain))
th <- as.numeric(dec$need_threshold %||% 0.67); fl <- as.numeric(dec$supply_chain_need$score_floor %||% 0.10)
out <- data.frame(tech = us0$tech, stage = us0$supply_chain,
                  supply_chain_need_engine = us0$supply_chain_need, need_score_engine = us0$supply_chain_need_score,
                  supply_chain_need_2026 = us1$supply_chain_need[k], need_score_2026 = us1$supply_chain_need_score[k],
                  sn_import_dependence_engine = us0$sn_import_dependence, sn_import_dependence_2026 = us1$sn_import_dependence[k],
                  sn_supplier_concentration_engine = us0$sn_supplier_concentration, sn_supplier_concentration_2026 = us1$sn_supplier_concentration[k],
                  sn_risky_supplier_exposure_engine = us0$sn_risky_supplier_exposure, sn_risky_supplier_exposure_2026 = us1$sn_risky_supplier_exposure[k],
                  sn_trusted_alternatives = us0$sn_trusted_alternatives, stringsAsFactors = FALSE)
out$need_high_engine <- !is.na(out$supply_chain_need_engine) & out$supply_chain_need_engine >= th & out$need_score_engine >= fl
out$need_high_2026 <- !is.na(out$supply_chain_need_2026) & out$supply_chain_need_2026 >= th & out$need_score_2026 >= fl
kk <- match(paste(out$tech, out$stage), paste(upd$tech, upd$stage))
for (v in mv) {
  out[[paste0(v, "_engine_2024")]] <- upd[[v]][kk]
  out[[paste0(v, "_census_jan_aug_", yrs[["base"]])]] <- upd[[paste0(v, "_base")]][kk]
  out[[paste0(v, "_census_jan_aug_", yrs[["latest"]])]] <- upd[[paste0(v, "_latest")]][kk]
  out[[paste0(v, "_used_", yrs[["latest"]])]] <- upd[[paste0(v, "_new")]][kk]
}
out$imports_usd_annualised_2026 <- upd$imports_usd_latest[kk]
out$rest_of_world_share_2026 <- upd$rest_of_world_share_latest[kk]
out <- out[!is.na(out$supply_chain_need_engine), ]
wcsv(out[order(-out$supply_chain_need_2026), ], "05c_need_update.csv")

# --- 5. checks ----------------------------------------------------------------------------------------------------------
add_qc("U2. Census January-August measures track the engine's full-year values (the engine's year)",
       all(vapply(mv, cor_of, numeric(1)) > 0.8),
       sprintf("Correlation across producing cells, engine (Comtrade 2024) vs Census January-August %d: %s; median absolute gap %s",
               yrs[["base"]], paste(sprintf("%s %.2f", mv, vapply(mv, cor_of, numeric(1))), collapse = ", "),
               paste(sprintf("%s %.3f", mv, vapply(mv, mad_of, numeric(1))), collapse = ", ")))
oth <- r1$tbl$iso3 != "USA" & r1$tbl$supply_chain != "Deployment"
d_oth <- max(abs(r1$tbl$supply_chain_need[oth] - r0$tbl$supply_chain_need[oth]), na.rm = TRUE)
add_qc("U3. Other economies keep their need (only their rank among the US moves)", d_oth <= 1 / 50,
       sprintf("Largest change in another economy's supply-chain need: %.4f (one rank step is about %.4f)", d_oth, 1 / sum(r0$tbl$tech == "Batteries" & r0$tbl$supply_chain == "Assembly" & !is.na(r0$tbl$supply_chain_need))))
add_qc("U4. Only the three trade-based families move for the US", isTRUE(all.equal(us0$sn_trusted_alternatives, us1$sn_trusted_alternatives[k])),
       sprintf("Trusted alternatives unchanged; families moved in %d of %d producing cells", sum(abs(out$need_score_2026 - out$need_score_engine) > 1e-12, na.rm = TRUE), nrow(out)))
ch <- out[out$need_high_engine != out$need_high_2026, ]
add_qc("U5. Cells whose high-need status changes on 2026 trade", TRUE,
       if (nrow(ch)) paste(sprintf("%s %s: %s -> %s (need %.2f -> %.2f)", ch$tech, tolower(ch$stage), ifelse(ch$need_high_engine, "high", "not high"),
                                   ifelse(ch$need_high_2026, "high", "not high"), ch$supply_chain_need_engine, ch$supply_chain_need_2026), collapse = "; ") else "none")
q_old <- utils::read.csv(file.path(data_out, "qc_checks.csv"), stringsAsFactors = FALSE)
q_old <- q_old[!grepl("^U[0-9]+\\.", q_old$check), ]
wcsv(rbind(q_old, do.call(rbind, qc)), "qc_checks.csv")
message(sprintf("US need on Jan-Aug %d trade: %d high-need producing cells (engine: %d); QC %d/%d pass.", yrs[["latest"]], sum(out$need_high_2026),
                sum(out$need_high_engine), sum(vapply(qc, function(x) isTRUE(x$pass), logical(1))), length(qc)))
