# Chart family 2: regional electricity balance (EIA-930 region files; large downloads, ~40 MB each).
#
#   Rscript charts/2026_year_in_review/scripts/21_ai_regional_data.R      (YIR_REFRESH=1 re-downloads)
#
# For each of the 13 EIA-930 Lower-48 regions: annual (and trailing-12-month) demand and net generation in TWh from the
# "Published Daily Data" sheet. Writes data/processed/02_ai/eia930_regions_annual.csv.
source(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])), "lib_render.R"))
suppressPackageStartupMessages(library(readxl))
FAMILY <- "02_ai"
regions <- c(CAL = "California", CAR = "Carolinas", CENT = "Central (SPP)", FLA = "Florida", MIDA = "Mid-Atlantic (PJM)",
             MIDW = "Midwest (MISO)", NE = "New England", NW = "Northwest", NY = "New York", SE = "Southeast",
             SW = "Southwest", TEN = "Tennessee (TVA)", TEX = "Texas (ERCOT)")
num <- function(x) suppressWarnings(as.numeric(x))
res <- list()
for (r in names(regions)) {
  url <- sprintf("https://www.eia.gov/electricity/gridmonitor/knownissues/xls/Region_%s.xlsx", r)
  f <- tryCatch(yir_fetch(url, file.path(FAMILY, "eia930", paste0("Region_", r, ".xlsx")), timeout = 900), error = function(e) NA)
  if (is.na(f)) { message("download failed: ", r); next }
  d <- suppressWarnings(read_excel(f, sheet = "Published Daily Data"))
  dcol <- grep("^Local date$|^Date$", names(d), value = TRUE)[1]
  x <- data.frame(region = r, date = as.Date(d[[dcol]]), demand = num(d$Demand), ng = num(d$`Net generation`))
  x <- x[!is.na(x$date), ]
  res[[r]] <- x
  message(r, ": ", nrow(x), " days to ", max(x$date))
}
daily <- do.call(rbind, res)
last_full <- max(stats::aggregate(date ~ region, daily, max)$date)
daily$year <- as.integer(format(daily$date, "%Y"))
ann <- stats::aggregate(cbind(demand, ng) ~ region + year, daily, function(z) sum(z, na.rm = TRUE) / 1e6, na.action = na.pass)
days <- stats::aggregate(cbind(days_demand = !is.na(demand), days_ng = !is.na(ng)) ~ region + year, daily, sum, na.action = na.pass)
ann <- merge(ann, days)
# Years with fewer than 360 valid days are incomplete: set to NA (never treat missing days as zero).
ann$demand[ann$days_demand < 360] <- NA; ann$ng[ann$days_ng < 360] <- NA
# Trailing 12 months to the latest common month end, and the same window one, two, three and four years earlier.
end_m <- as.Date(format(min(stats::aggregate(date ~ region, daily, max)$date) + 1, "%Y-%m-01")) - 1
win <- function(k) { e <- seq(end_m + 1, by = "-1 year", length.out = k + 1)[k + 1] - 1; c(seq(e + 1, by = "-1 year", length.out = 2)[2], e) }
t12 <- do.call(rbind, lapply(0:4, function(k) {
  w <- win(k); z <- daily[daily$date >= w[1] & daily$date <= w[2], ]
  a <- stats::aggregate(cbind(demand, ng) ~ region, z, function(v) sum(v, na.rm = TRUE) / 1e6, na.action = na.pass)
  nd <- stats::aggregate(cbind(days_demand = !is.na(demand), days_ng = !is.na(ng)) ~ region, z, sum, na.action = na.pass)
  a <- merge(a, nd); a$demand[a$days_demand < 360] <- NA; a$ng[a$days_ng < 360] <- NA
  a$window <- sprintf("T12M to %s", format(w[2], "%Y-%m")); a$lag_years <- k; a
}))
ann$region_name <- regions[ann$region]; t12$region_name <- regions[t12$region]
utils::write.csv(ann, yir_processed(FAMILY, "eia930_regions_annual.csv"), row.names = FALSE, na = "")
utils::write.csv(t12, yir_processed(FAMILY, "eia930_regions_t12m.csv"), row.names = FALSE, na = "")
yir_register_source("ai_eia930_regions", "Hourly Electric Grid Monitor (EIA-930), 13 Lower-48 region files (daily sheet)",
                    "U.S. Energy Information Administration", "https://www.eia.gov/electricity/gridmonitor/about", FAMILY,
                    units = "MWh per day, aggregated to TWh", coverage = "13 EIA-930 regions of the Lower 48", frequency = "daily",
                    licence = "Public domain",
                    limitations = "Balancing-authority operational data (subject to revision; some BA reporting gaps). Region boundaries are EIA's aggregation of balancing authorities, not ISO footprints (MIDA approximates PJM; TEX = ERCOT; MIDW approximates MISO). Net generation excludes behind-the-meter output.",
                    local_file = "data/raw/02_ai/eia930/Region_*.xlsx")
message("regional data done; T12M end ", end_m)
