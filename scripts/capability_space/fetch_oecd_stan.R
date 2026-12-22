# Industrial Capability Space: OECD STAN 2025 edition (international industry structure and productivity).
# Downloads one SDMX-CSV file per country from the keyless OECD SDMX API (OECD.STI.PIE, DSD_STAN@DF_STAN_2025),
# all ISIC Rev. 4 activities and measures, and writes:
#   outputs/capability_space/observations/oecd_stan.csv.gz        indicators in CS_STAN_INDICATORS
#   outputs/capability_space/normalized/oecd_stan/activities.csv.gz  ISIC/STAN activity codes and labels
#
# Countries: the auto-producing OECD members used as peers for the US pilot and the Korea extension. Override with
# --countries=USA,KOR,...  One request per country, spaced well inside the OECD API rate limit; files are cached by
# vintage (OPSI_CS_VINTAGE). China, India and other non-members are not in STAN.
# Run: Rscript scripts/capability_space/fetch_oecd_stan.R [--countries=USA,KOR] [--start=1990]

local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]))) else getwd()
  source(file.path(here, "..", "utils", "capability_space_io.R"))
})
root <- cs_find_root()
cfg <- cs_config(root)
cs_source_engine(root)

source_id <- "oecd_stan"
args <- commandArgs(trailingOnly = TRUE)
arg <- function(name, default) {
  a <- grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(a)) sub(paste0("^--", name, "="), "", a[1]) else default
}
countries <- strsplit(arg("countries", "USA,KOR,JPN,DEU,MEX,CAN,FRA,ITA,ESP,GBR,CZE,SVK,HUN,POL,SWE"), ",")[[1]]
start <- arg("start", "1990")
vintage <- cs_vintage()

files <- character()
for (iso in countries) {
  url <- cs_stan_url(iso, start_period = start)
  f <- cs_download(cfg, source_id, url, sprintf("stan_%s.csv", iso), vintage = vintage, timeout = 600,
                   headers = c(Accept = "application/vnd.sdmx.data+csv; charset=utf-8; labels=both"))
  if (is.na(f)) { cs_log(cfg, source_id, paste("no file for", iso)); next }
  files[iso] <- f
  Sys.sleep(5)  # spacing between requests, well inside the OECD API rate limit
}
if (!length(files)) stop("No STAN files downloaded; see the acquisition log.")

read_one <- function(f) utils::read.csv(f, check.names = FALSE, colClasses = "character", na.strings = "",
                                        fileEncoding = "UTF-8")
raws <- lapply(files, read_one)
obs <- do.call(rbind, lapply(raws, cs_stan_observations, source_id = source_id, vintage = vintage,
                             extraction_date = format(Sys.Date(), "%Y-%m-%d")))
acts <- unique(do.call(rbind, lapply(raws, cs_stan_activities)))
acts <- acts[!duplicated(acts$activity), ]

dup <- sum(duplicated(obs$observation_id))
if (dup) stop(dup, " duplicate observation ids in STAN observations")
for (iso in names(files)) {
  n <- sum(obs$geo_id == iso)
  c29 <- obs$geo_id == iso & obs$classification_code == "C29" & obs$indicator_id == "oecd_stan.value_added" &
    !is.na(obs$value)
  cs_log(cfg, source_id, sprintf("%s: %d observations; C29 value added %s", iso, n,
                                 if (any(c29)) paste(range(obs$period[c29]), collapse = "-") else "not published"))
}
cs_write_normalized(cfg, acts, source_id, "activities")
cs_write_observations(cfg, obs, source_id)
cat(sprintf("oecd_stan: %d observations, %d countries, %d activities; status: %s\n", nrow(obs), length(files),
            length(unique(obs$classification_code)),
            paste(names(table(obs$status)), table(obs$status), sep = "=", collapse = ", ")))
