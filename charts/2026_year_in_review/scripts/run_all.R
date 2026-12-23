# 2026 Year in Review: rebuild processed data and every figure, then the gallery.
#
#   Rscript charts/2026_year_in_review/scripts/run_all.R [--families 1,2,3,4,5] [--charts-only] [--refresh]
#
# Each family's scripts are numbered 10-19 (family 1) ... 50-59 (family 5) and run in numeric order. Scripts whose
# names contain "data", "fetch", "build" or "variants" retrieve and process data (cached in data/raw; --refresh sets YIR_REFRESH=1
# to re-download); the rest draw charts. --charts-only skips the data scripts and redraws from data/processed.
# Finally scripts/90_build_gallery.R rebuilds index.html and data/sources.csv.

fa <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
sdir <- normalizePath(dirname(sub("^--file=", "", fa[1])), winslash = "/")
args <- commandArgs(trailingOnly = TRUE)
arg <- function(flag, default = NULL) { i <- match(flag, args); if (is.na(i) || i == length(args)) default else args[i + 1] }
fams <- as.integer(strsplit(arg("--families", "1,2,3,4,5"), ",")[[1]])
charts_only <- "--charts-only" %in% args
if ("--refresh" %in% args) Sys.setenv(YIR_REFRESH = "1")
rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")

scripts <- sort(list.files(sdir, pattern = "^[1-5][0-9][a-z]?_.*\\.R$"))
scripts <- scripts[as.integer(substr(scripts, 1, 1)) %in% fams]
is_data <- grepl("data|fetch|build|variants", scripts)   # 51_policy_ips_variants reruns the IPS engine (slow)
if (charts_only) scripts <- scripts[!is_data]
t0 <- Sys.time()
for (s in scripts) {
  message(sprintf("[%s] %s", format(Sys.time(), "%H:%M:%S"), s))
  st <- system2(rscript, shQuote(file.path(sdir, s)))
  if (!identical(st, 0L)) stop("Failed: ", s, " (exit ", st, ")")
}
st <- system2(rscript, shQuote(file.path(sdir, "90_build_gallery.R")))
message(sprintf("Done in %.1f min", as.numeric(difftime(Sys.time(), t0, units = "mins"))))
