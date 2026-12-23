source(local({
  resolve_bootstrap_path <- function() {
    candidate_starts <- character()

    sf <- tryCatch(sys.frame(1)$ofile, error = function(e) "")
    if (!is.null(sf) && nzchar(sf)) candidate_starts <- c(candidate_starts, dirname(sf))

    frame_ofiles <- vapply(sys.frames(), function(fr) {
      val <- tryCatch(fr$ofile, error = function(e) "")
      if (is.null(val) || !nzchar(val)) "" else dirname(val)
    }, character(1))
    candidate_starts <- c(candidate_starts, frame_ofiles[nzchar(frame_ofiles)])

    fa <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
    if (length(fa) > 0) candidate_starts <- c(candidate_starts, dirname(sub("^--file=", "", fa[1])))

    candidate_starts <- unique(c(candidate_starts, getwd()))

    for (start in candidate_starts) {
      d <- normalizePath(start, winslash = "/", mustWork = FALSE)
      while (dirname(d) != d) {
        bootstrap <- file.path(d, "scripts", "utils", "bootstrap.R")
        if (file.exists(bootstrap)) return(bootstrap)

        bootstrap <- file.path(d, "utils", "bootstrap.R")
        if (file.exists(bootstrap)) return(bootstrap)

        d <- dirname(d)
      }
    }

    stop("Unable to resolve script path for bootstrap.")
  }

  resolve_bootstrap_path()
}))


# Tariff faced by each supplier in each import market, by technology x supply-chain stage, and its margin over rival
# suppliers (docs/tariffs_faced.md).
#
#   python -I scripts/fetchers/wits_tariffs.py data/reference/energy_hs6_master.csv \
#       data/reference/tariff_importers.csv data/raw/wits_tariffs          (once; about 15 minutes, no key)
#   Rscript scripts/69_build_tariffs_faced.R
#
# Inputs: data/raw/wits_tariffs/ (above); the bilateral trade of the basket, data/raw/comtrade_energy_dyads_all.csv
# (scripts/98) or OPSI_TARIFFS_DYADS (a .csv or .rds with the same columns); the Trade War Tracker files
# (data/raw/trade_war_tracker/, or OPSI_TWT_TRI_DIR; downloaded by scripts/28), without which the collected US duties
# are left out with a warning. Settings: config/tariffs_faced.yml (OPSI_TARIFFS_FACED).
#
# Writes to the outputs directory:
#   tariffs_faced_cells.{rds,csv}     importer x supplier x technology x stage, one block per basis
# and to diagnostics/tariffs_faced/: importer_vintage.csv, code_gaps.csv, unresolved_groups.csv.

for (f in c("R/strategic_position/tariffs_faced.R", "R/utils/supply_chain_stages.R")) source(file.path(repo_root, f))
suppressPackageStartupMessages(library(dplyr))
config <- getOption("opportunity_security.config")
if (is.null(config)) stop("Config not loaded; run scripts/00_setup.R first.")
cfg <- yaml::read_yaml(Sys.getenv("OPSI_TARIFFS_FACED", file.path(repo_root, "config", "tariffs_faced.yml")))
raw_dir <- file.path(repo_root, config$raw_data_dir)
outputs_dir <- if (!is.null(config$outputs_dir) && nzchar(config$outputs_dir)) {
  file.path(repo_root, config$outputs_dir)
} else {
  file.path(repo_root, config$processed_dir, "outputs")
}
diag_dir <- file.path(repo_root, "diagnostics", "tariffs_faced")
for (d in c(outputs_dir, diag_dir)) dir.create(d, recursive = TRUE, showWarnings = FALSE)
need_file <- function(path, hint) {
  if (!file.exists(path)) stop(path, " not found; ", hint)
  path
}
read_chr <- function(path) utils::read.csv(path, colClasses = "character", na.strings = character(), check.names = FALSE, fileEncoding = "UTF-8")
read_ref <- function(path) read_chr(file.path(repo_root, path))
step <- local({ t0 <- proc.time()[[3]]; function(x) message(sprintf("[%4.0fs] %s", proc.time()[[3]] - t0, x)) })
write_diag <- function(x, name) utils::write.csv(x, file.path(diag_dir, name), row.names = FALSE, na = "")

# --- basket and tariffs ----------------------------------------------------------------------------------
master <- read_ref("data/reference/energy_hs6_master.csv")
master <- master[toupper(master$excluded) != "TRUE" & master$stage %in% SUPPLY_CHAIN_STAGES, , drop = FALSE]
basket <- unique(data.frame(tech = master$tech, stage = master$stage, hs6 = formatC(master$hs6, width = 6, flag = "0")))

wits_dir <- file.path(raw_dir, "wits_tariffs")
listed <- read_ref(cfg$importers)$iso3
read_wits <- function(name) {
  x <- read_chr(need_file(file.path(wits_dir, name), "run scripts/fetchers/wits_tariffs.py."))
  for (k in c("simple_avg", "year")) x[[k]] <- suppressWarnings(as.numeric(x[[k]]))
  x[x$hs6 %in% basket$hs6 & x$reporter_iso %in% listed, , drop = FALSE]
}
bilateral <- read_wits("wits_bilateral_hs6.csv")
mfn_latest <- read_wits("wits_mfn_latest_hs6.csv")
codes <- read_chr(file.path(wits_dir, "wits_partner_codes.csv"))
single <- toupper(codes$is_group) != "YES" & grepl("^[A-Z]{3}$", codes$iso3) & grepl("^[0-9]{3}$", codes$code)
partner_iso <- c(TF_WITS_CODES, stats::setNames(codes$iso3[single], codes$code[single]))
partner_iso <- partner_iso[!duplicated(names(partner_iso))]
groups <- read_ref(cfg$preference_groups)
newer <- read_ref(cfg$newer_agreements)


importers <- sort(unique(c(bilateral$reporter_iso, mfn_latest$reporter_iso)))
if (length(setdiff(listed, importers))) warning("No tariffs in WITS for: ", paste(setdiff(listed, importers), collapse = ", "))
mfn <- tf_mfn(bilateral, mfn_latest, unlist(cfg$code_parents))
prefs <- tf_preferences(bilateral, partner_iso, groups, unlist(cfg$code_parents))
possible <- tf_possible(newer, groups, bilateral)

pref_rows <- bilateral[bilateral$tariff_type == "PREF", , drop = FALSE]
unknown <- pref_rows[!pref_rows$partner_code %in% c(names(partner_iso), groups$code[groups$status != "unresolved"]), , drop = FALSE]
if (nrow(unknown)) {
  u <- stats::aggregate(hs6 ~ reporter_iso + partner_code, data = unknown, FUN = length)
  names(u)[3] <- "n_codes"
  u$name <- codes$name[match(u$partner_code, codes$code)]
  u$listed <- u$partner_code %in% groups$code
  write_diag(u, "unresolved_groups.csv")
  if (any(!u$listed)) warning(sum(!u$listed), " importer-group pair(s) not in ", cfg$preference_groups, " (diagnostics/tariffs_faced/unresolved_groups.csv).")
}

step("tariffs read")

# --- trade -------------------------------------------------------------------------------------------------
dyad_path <- Sys.getenv("OPSI_TARIFFS_DYADS", file.path(raw_dir, "comtrade_energy_dyads_all.csv"))
invisible(need_file(dyad_path, "run scripts/98_pull_comtrade_energy_dyads.R or set OPSI_TARIFFS_DYADS."))
cols <- c("reporter_iso", "partner_iso", "flow_direction", "period", "cmd_code", "primary_value")
dyads <- if (grepl("\\.rds$", dyad_path)) {
  readRDS(dyad_path)[cols]
} else {
  as.data.frame(data.table::fread(dyad_path, select = cols, colClasses = list(character = c("cmd_code")), na.strings = c("", "NA")))
}
dyads$flow_direction <- tolower(dyads$flow_direction)
dyads <- dyads[as.integer(dyads$period) == cfg$trade_year & dyads$cmd_code %in% basket$hs6 &
                 grepl("^[A-Z]{3}$", dyads$partner_iso) & grepl("^[A-Z]{3}$", dyads$reporter_iso), , drop = FALSE]
imports <- tf_imports(dyads, importers, cfg$cif_fob_factor)
rm(dyads)

step("trade read")

# --- baseline -----------------------------------------------------------------------------------------------
keep <- tf_cell_suppliers(imports, basket, cfg$min_supplier_share)
baseline <- tf_baseline_rates(mfn, prefs, unique(keep$exporter), imports,
                              mfn_then = tf_mfn(bilateral, mfn_latest[0, ], unlist(cfg$code_parents)))
finish <- function(cells, basis) {
  cells <- dplyr::inner_join(cells, keep, by = c("tech", "stage", "exporter"))
  p <- match(paste(cells$importer, cells$exporter), paste(possible$importer, possible$exporter))
  # Only a rate that is not already zero can be overstated.
  flag <- basis == "baseline" & !is.na(p) & !is.na(cells$tariff) & cells$tariff > 0
  raised <- basis == "baseline" & !is.na(cells$raised) & cells$raised >= cfg$flag_raised_share
  why <- ifelse(flag, possible$reason[p], "")
  cells$may_overstate <- ifelse(raised, paste0(why, ifelse(nzchar(why), "; ", ""), "MFN raised since the preference year, this supplier's preference unknown"), why)
  cbind(basis = basis, cells, stringsAsFactors = FALSE)
}
out <- finish(tf_cells(baseline, imports, basket, cfg$min_coverage, keep), "baseline")

step("baseline built")

# --- United States: duties collected ---------------------------------------------------------------------------
tri_data <- file.path(Sys.getenv("OPSI_TWT_TRI_DIR", file.path(raw_dir, "trade_war_tracker", "how-restrictive-us-trade")), "data")
us_month <- NA_character_
if (dir.exists(file.path(tri_data, "imports-hs10")) && requireNamespace("arrow", quietly = TRUE)) {
  iso_of <- with(read_ref(cfg$partner_codes), stats::setNames(iso3, census_code))
  entity <- utils::read.csv(file.path(tri_data, "country-list.csv"), header = FALSE, colClasses = "character")[[1]]
  entity_file <- function(code) file.path(tri_data, "imports-hs10", paste0(code, "data-current.parquet"))
  us_month <- max(arrow::read_parquet(entity_file("TOTAL"), col_select = "time")$time)
  first <- format(seq(as.Date(paste0(us_month, "-01")), by = "-1 month", length.out = cfg$us_current$fallback_months)[cfg$us_current$fallback_months], "%Y-%m")
  rows <- do.call(rbind, lapply(entity, function(code) {
    t <- arrow::open_dataset(entity_file(code)) |>
      dplyr::filter(.data$time >= first) |>
      dplyr::select("CON_VAL_MO", "CAL_DUT_MO", "I_COMMODITY", "time") |>
      dplyr::collect()
    t <- t[substr(t$I_COMMODITY, 1, 6) %in% basket$hs6, , drop = FALSE]
    data.frame(exporter = rep(unname(iso_of[code]), nrow(t)), hs6 = substr(t$I_COMMODITY, 1, 6), time = t$time,
               value = suppressWarnings(as.numeric(t$CON_VAL_MO)), duty = suppressWarnings(as.numeric(t$CAL_DUT_MO)))
  }))
  if (anyNA(rows$exporter)) stop("Census partner code without ISO3 in ", cfg$partner_codes, ".")
  rows <- rows[!is.na(rows$value) & !is.na(rows$duty), , drop = FALSE]
  us <- tf_us_collected_rates(rows, us_month, cfg$us_current$fallback_months)
  # Census reports the EU as one partner here: its rate stands for every member.
  is_eu <- us$exporter == "EU"
  us <- rbind(us[!is_eu, ], tf_unnest(us[is_eu, ], rep(list(TF_EU27), sum(is_eu)), "exporter"))
  out <- rbind(out, finish(tf_cells(us, imports[imports$importer == "USA", , drop = FALSE], basket, cfg$min_coverage, keep), "us_collected"))
} else {
  warning("Trade War Tracker files or package 'arrow' not found: no us_collected block (run scripts/28 first).")
}

step("US collected duties built")

# --- write -------------------------------------------------------------------------------------------------------
vintage <- data.frame(importer = importers)
vy <- function(x, f) unname(tapply(x$year, factor(x$reporter_iso, importers), f))
vintage$preference_year <- vy(pref_rows, max)
vintage$mfn_year <- unname(tapply(mfn$mfn_year, factor(mfn$importer, importers), max))
if (all(vintage$mfn_year <= vintage$preference_year, na.rm = TRUE)) {
  warning("No importer has MFN rates later than its preferences: check mfn_latest in data/raw/wits_tariffs/fetch_log.csv.")
}
vintage$trade_source <- unname(tapply(imports$source, factor(imports$importer, importers), min))
vintage$imports_usd <- unname(tapply(imports$value, factor(imports$importer, importers), sum))
has <- paste(imports$importer, imports$hs6) %in% paste(mfn$importer, mfn$hs6)
vintage$share_with_tariff <- unname(tapply(imports$value * has, factor(imports$importer, importers), sum)) / vintage$imports_usd
write_diag(vintage, "importer_vintage.csv")
gaps <- imports[!has, , drop = FALSE]
if (nrow(gaps)) {
  gaps <- stats::aggregate(value ~ hs6, data = gaps, FUN = sum)
  write_diag(gaps[order(-gaps$value), ], "code_gaps.csv")
}
out$trade_year <- cfg$trade_year
out$tariff_year <- ifelse(out$basis == "us_collected", us_month,
                          vintage$preference_year[match(out$importer, vintage$importer)])
out <- out[order(out$basis, out$importer, out$tech, match(out$stage, SUPPLY_CHAIN_STAGES), -out$supplier_share, out$exporter), ]
rownames(out) <- NULL
saveRDS(out, file.path(outputs_dir, "tariffs_faced_cells.rds"))
num <- vapply(out, is.numeric, logical(1))
csv <- out
csv[num] <- lapply(csv[num], signif, 6)
utils::write.csv(csv, file.path(outputs_dir, "tariffs_faced_cells.csv"), row.names = FALSE, na = "")
message(nrow(out), " rows: ", length(importers), " importers, ", length(unique(out$exporter)), " suppliers, ",
        nrow(unique(out[c("tech", "stage")])), " cells; collected US duties: ", us_month, ".")
