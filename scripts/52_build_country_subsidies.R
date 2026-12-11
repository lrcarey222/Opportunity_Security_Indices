# Curated country subsidy ledgers (Japan, Korea): build (docs/jpn-subsidy-ledger-methodology.md,
# docs/kor-subsidy-ledger-methodology.md).
#
# Reads config/<iso>_subsidies/awards.csv (written by scripts/utils/<jp|kr>_config/classify_awards.py from the
# researched award list in data/reference/<iso>_subsidies/awards_source.csv), values each award at its subsidy value
# (CEEPR RC-2026-10 method, R/aus_subsidies/as_engine.R) and writes, to <out>/:
#   <iso>_subsidy_records.csv   one row per award and cell: face and subsidy value (local currency and 2024 USD), ratio basis, foreign flag
#   <iso>_subsidy_cells.csv     year x tech x stage x archetype x instrument x domestic/foreign totals (in / adjacent scope)
#   <iso>_subsidy_cim.csv       totals in CEEPR's scope (battery, EV, rare-earth and wind manufacturing), domestic only
#   <iso>_subsidy_policy.csv    totals by Industrial Policy Strength record (data/reference/industrial_policy/<iso> policy_id)
# Downloads the FRED exchange-rate and deflator series to <raw>/ when missing (--refresh to update).
#
# Usage:   Rscript scripts/52_build_country_subsidies.R --country <iso3> [--refresh]   (currencies: config/subsidy_currencies.csv)
# Environment: OPSI_SUBSIDY_RAW_DIR (default data/raw/<iso>_subsidies), OPSI_SUBSIDY_OUT_DIR (default data/processed/<iso>_subsidies)

repo_root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  starts <- c(if (length(fa)) dirname(sub("^--file=", "", fa[1])), getwd())
  for (start in starts) {
    d <- normalizePath(start, winslash = "/", mustWork = FALSE)
    repeat {
      if (dir.exists(file.path(d, "config", "aus_subsidies"))) return(d)
      if (dirname(d) == d) break
      d <- dirname(d)
    }
  }
  stop("Cannot find the repo root (a folder holding config/aus_subsidies).")
})
source(file.path(repo_root, "R", "federal_spending", "fs_engine.R"))
source(file.path(repo_root, "R", "aus_subsidies", "as_engine.R"))
args <- commandArgs(trailingOnly = TRUE)
refresh <- "--refresh" %in% args
iso <- { i <- match("--country", args); if (is.na(i) || i == length(args)) stop("Usage: --country <iso3>") else tolower(args[i + 1]) }
# Local currency (config/subsidy_currencies.csv) and FRED annual exchange-rate series by currency (config/fx_series.csv).
cur <- utils::read.csv(file.path(repo_root, "config", "subsidy_currencies.csv"), colClasses = "character")
lcu_code <- cur$currency[cur$iso == iso]
if (!length(lcu_code)) stop("No currency set up for ", iso, " in config/subsidy_currencies.csv")
fxs <- utils::read.csv(file.path(repo_root, "config", "fx_series.csv"), colClasses = "character", na.strings = character(0))
raw_dir <- Sys.getenv("OPSI_SUBSIDY_RAW_DIR", file.path(repo_root, "data", "raw", paste0(iso, "_subsidies")))
out_dir <- Sys.getenv("OPSI_SUBSIDY_OUT_DIR", file.path(repo_root, "data", "processed", paste0(iso, "_subsidies")))
dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE); dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
rd <- function(f) utils::read.csv(f, colClasses = "character", check.names = FALSE, na.strings = character(0))

aw <- utils::read.csv(file.path(repo_root, "config", paste0(iso, "_subsidies"), "awards.csv"), colClasses = "character", na.strings = character(0))
aw$currency[!nzchar(aw$currency)] <- lcu_code
need <- unique(c(lcu_code, aw$currency[aw$counts == "TRUE"])); need <- need[need != "USD"]
if (any(!need %in% fxs$currency)) stop("No FX series for ", paste(setdiff(need, fxs$currency), collapse = ", "), " in config/fx_series.csv")
# FRED annual exchange rates for every currency in use, and the BEA nonresidential fixed investment deflator
# (A008RD3Q086SBEA). FRED stalls R's default user agent.
for (s in c(fxs$fred_series[match(need, fxs$currency)], "A008RD3Q086SBEA")) {
  f <- file.path(raw_dir, paste0("fred_", s, ".csv"))
  if (file.exists(f) && !refresh) next
  h <- curl::new_handle(timeout = 60, useragent = "curl/8.0")
  tryCatch(curl::curl_fetch_disk(paste0("https://fred.stlouisfed.org/graph/fredgraph.csv?id=", s), f, handle = h), error = function(e) stop("FRED ", s, ": ", conditionMessage(e)))
}
fred <- function(s) { d <- rd(file.path(raw_dir, paste0("fred_", s, ".csv"))); data.frame(year = as.integer(substr(d[[1]], 1, 4)), v = suppressWarnings(as.numeric(d[[2]]))) }
per_usd <- function(code) {   # currency units per USD by year
  if (code == "USD") return(data.frame(year = 1990:2035, v = 1))
  x <- fxs[fxs$currency == code, ]; d <- fred(x$fred_series)
  if (x$quote == "usd_per_lcu") d$v <- 1 / d$v
  d
}
lcu_usd <- per_usd(lcu_code)
fx_usd_per_lcu <- data.frame(observation_date = paste0(lcu_usd$year, "-01-01"), v = 1 / lcu_usd$v)
fxt <- as_fx_table(fx_usd_per_lcu, rd(file.path(raw_dir, "fred_A008RD3Q086SBEA.csv")))

stopifnot(all(vapply(aw$cells, fs_cells_valid, logical(1))))
aw <- aw[aw$counts == "TRUE", , drop = FALSE]
aw$year <- as.integer(substr(aw$award_date, 1, 4))
yr_rate <- function(tab, y) { tab <- tab[!is.na(tab$v), ]; vapply(y, function(yy) tab$v[which.max(ifelse(tab$year <= yy, tab$year, -Inf))], numeric(1)) }   # latest year at or before
lcu_per_usd <- yr_rate(lcu_usd, aw$year)
# Any deal currency -> USD at its annual rate -> local currency.
cur_per_usd <- numeric(nrow(aw))
for (code in unique(aw$currency)) { k <- aw$currency == code; cur_per_usd[k] <- yr_rate(per_usd(code), aw$year[k]) }
aw$face_value_lcu <- as_num(aw$face_value) / cur_per_usd * lcu_per_usd
aw$source <- ifelse(aw$instrument %in% c("loan", "equity", "guarantee"), "financing", ifelse(aw$instrument == "production_payment", "contract", "grant"))
aw$activity <- aw$project; aw$program_label <- aw$program; aw$rule <- ""; aw$confidence <- "medium"
aw$scope <- ifelse(aw$cells == "Out of scope|All", "out", "in")
ledger <- as_ledger(as_value(aw, data.frame(agency = character(), instrument = character(), subsidy_ratio = character())), fxt)
lcu_names <- function(d) { names(d) <- sub("_lcu$", paste0("_", tolower(lcu_code)), names(d)); d }   # local-currency column names
utils::write.csv(lcu_names(ledger), file.path(out_dir, paste0(iso, "_subsidy_records.csv")), row.names = FALSE)

sup <- ledger[ledger$scope %in% c("in", "adjacent"), , drop = FALSE]
sup$location <- ifelse(sup$foreign_asset == "TRUE", "foreign", "domestic")
cells <- stats::aggregate(cbind(face_value_lcu, subsidy_lcu, face_value_usd2024, subsidy_usd2024) ~ year + scope + tech + stage + archetype + instrument + source + location,
                          data = sup, FUN = sum)
utils::write.csv(lcu_names(cells), file.path(out_dir, paste0(iso, "_subsidy_cells.csv")), row.names = FALSE)
cim <- as_cim_summary(sup[sup$location == "domestic", , drop = FALSE])
utils::write.csv(cim, file.path(out_dir, paste0(iso, "_subsidy_cim.csv")), row.names = FALSE)
pol <- sup[nzchar(sup$policy_id), , drop = FALSE]
if (nrow(pol)) utils::write.csv(lcu_names(stats::aggregate(cbind(face_value_lcu, subsidy_lcu, subsidy_usd2024) ~ policy_id + location, data = pol, FUN = sum)),
                 file.path(out_dir, paste0(iso, "_subsidy_policy.csv")), row.names = FALSE)

w <- sup[sup$year >= 2018 & sup$year <= 2025, , drop = FALSE]
for (loc in c("domestic", "foreign")) {
  x <- w[w$location == loc, , drop = FALSE]
  message(sprintf("2018-2025 %s: face value USD %.2fbn, subsidy value USD %.2fbn (2024 dollars; R&D USD %.2fbn of it)", loc, sum(x$face_value_usd2024) / 1e9,
                  sum(x$subsidy_usd2024) / 1e9, sum(x$subsidy_usd2024[x$archetype == "rd_grant_mission"]) / 1e9))
}
if (nrow(cim)) message(sprintf("CEEPR scope (domestic): %s", paste(sprintf("%s USD %.0fm", names(tapply(cim$subsidy_usd2024, cim$cim_group, sum)),
                                                                          tapply(cim$subsidy_usd2024, cim$cim_group, sum) / 1e6), collapse = ", ")))
message(sprintf("Missing subsidy ratio: %d records", sum(!ledger$subsidy_known[!duplicated(ledger$record_id)])))
