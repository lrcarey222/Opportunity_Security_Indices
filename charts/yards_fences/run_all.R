# Yards & Fences publication charts: regenerate everything.
#
#   Rscript charts/yards_fences/run_all.R                 # all figures, both grounds, PDFs, then gallery + docs
#   Rscript charts/yards_fences/run_all.R --skip-pdf      # faster iteration (no Edge PDF step)
#   Rscript charts/yards_fences/run_all.R --only 04,06    # selected figure scripts (gallery + docs always rebuilt)
#   Rscript charts/yards_fences/run_all.R --docs-only     # just the gallery, manifest and compiled docs
#
# Inputs are read from the roots in config.yml (override with YF_<KEY> env vars). Each figure script runs in its own
# R process so one failure does not stop the rest; failures are listed at the end and the exit code is non-zero.

args <- commandArgs(trailingOnly = TRUE)
fa <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
yf_dir <- normalizePath(if (length(fa)) dirname(sub("^--file=", "", fa[1])) else "charts/yards_fences", winslash = "/")
repo <- normalizePath(file.path(yf_dir, "..", ".."), winslash = "/")
rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")

only <- NULL
if ("--only" %in% args) only <- sprintf("%02d", as.integer(strsplit(args[which(args == "--only") + 1], ",")[[1]]))
env <- c(paste0("YF_DIR=", yf_dir), if ("--skip-pdf" %in% args) "YF_SKIP_PDF=1")

figs <- sort(list.files(file.path(yf_dir, "scripts"), pattern = "^(0[1-9]|10)_.*\\.R$"))
if (!is.null(only)) figs <- figs[substr(figs, 1, 2) %in% only]
if ("--docs-only" %in% args) figs <- character()

failed <- character()
for (s in figs) {
  message(sprintf("== %s", s)); t0 <- Sys.time()
  rc <- system2(rscript, file.path(yf_dir, "scripts", s), env = env)
  message(sprintf("   %s in %.0f s", if (rc == 0) "ok" else paste("FAILED, exit", rc), as.numeric(difftime(Sys.time(), t0, units = "secs"))))
  if (rc != 0) failed <- c(failed, s)
}
for (s in c("90_build_gallery.R")) {
  rc <- system2(rscript, file.path(yf_dir, "scripts", s), env = env)
  if (rc != 0) failed <- c(failed, s)
}
if (length(failed)) { message("Failed: ", paste(failed, collapse = ", ")); quit(status = 1) }
message("All done. Open ", file.path(yf_dir, "gallery.html"))
