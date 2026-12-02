# IEA public energy RD&D budgets in nominal national currency, for the subsidy ledgers and the cross-country chart.
#
# Reads the IEA Energy Technology RD&D Budgets file (RDDPUBLIC.zip or its RDDPUBLIC.csv; manual download after
# signing in at https://www.iea.org/data-and-statistics/data-product/energy-technology-rdd-budgets) and writes
# <out>/iea_rdd_lcu.csv: iso3 x year x tech, national-currency millions, public sector (central government and
# state-owned bodies), research + development + demonstration. tech "TOTAL" is the country total; the other techs
# follow config/iea_rdd_tech_map.yml after pushing unallocated "<parent>UN" money down the code tree
# (R/utils/iea_rdd.R iea_rdd_allocate). Techs overlap (on-board batteries sit in Batteries and EVs), so never sum them.
# The IEA has no United States data after 2015.
#
# Usage:   Rscript scripts/54_extract_iea_rdd_lcu.R [--countries AUS,CAN,DEU,FRA,ITA,GBR,JPN,KOR,MEX,TUR,BRA,USA,EU]
# Environment: OPSI_IEA_RDD (path to RDDPUBLIC.zip or RDDPUBLIC.csv; default data/raw/iea_rdd/RDDPUBLIC.zip),
#              OPSI_SUBSIDY_CHART_DIR (default data/processed/subsidy_comparison)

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
source(file.path(repo_root, "R", "utils", "iea_rdd.R"))
args <- commandArgs(trailingOnly = TRUE)
arg_val <- function(flag, default) { i <- match(flag, args); if (is.na(i) || i == length(args)) default else args[i + 1] }
countries <- strsplit(arg_val("--countries", "AUS,CAN,DEU,FRA,ITA,GBR,JPN,KOR,MEX,TUR,BRA,USA,EU"), ",")[[1]]
src <- Sys.getenv("OPSI_IEA_RDD", file.path(repo_root, "data", "raw", "iea_rdd", "RDDPUBLIC.zip"))
out_dir <- Sys.getenv("OPSI_SUBSIDY_CHART_DIR", file.path(repo_root, "data", "processed", "subsidy_comparison"))
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
if (!file.exists(src)) stop("IEA RD&D file not found: ", src, " (set OPSI_IEA_RDD)")

con <- if (grepl("\\.zip$", src, ignore.case = TRUE)) {
  inner <- utils::unzip(src, list = TRUE)$Name; unz(src, inner[grepl("\\.csv$", inner, ignore.case = TRUE)][1])
} else src
raw <- readr::read_csv(con, col_select = c("COUNTRY", "RDD_SECTOR", "RDD_TYPE", "RDD_TECH", "UNIT", "TIME_PERIOD", "OBS_VALUE"),
                       col_types = readr::cols(.default = readr::col_character()), progress = FALSE)
values <- iea_rdd_public_lcu(as.data.frame(raw)); rm(raw)
values <- values[values$iso3 %in% countries & values$year >= 2015L, , drop = FALSE]
values <- iea_rdd_allocate(values)
map <- yaml::read_yaml(file.path(repo_root, "config", "iea_rdd_tech_map.yml"))
tech_codes <- lapply(map$techs, function(t) unlist(t$codes))
tv <- iea_rdd_tech_values(values, tech_codes)
tot <- values[values$code == "TOTAL" & !is.na(values$usd_m), ]
out <- rbind(data.frame(iso3 = tot$iso3, year = tot$year, tech = "TOTAL", lcu_m = tot$usd_m),
             data.frame(iso3 = tv$iso3, year = tv$year, tech = tv$tech, lcu_m = tv$usd_m))
out <- out[order(out$iso3, out$tech, out$year), ]
utils::write.csv(out, file.path(out_dir, "iea_rdd_lcu.csv"), row.names = FALSE)
message(sprintf("IEA public RD&D (national currency): %d rows for %s, %d-%d -> %s", nrow(out), paste(sort(unique(out$iso3)), collapse = ", "),
                min(out$year), max(out$year), file.path(out_dir, "iea_rdd_lcu.csv")))
