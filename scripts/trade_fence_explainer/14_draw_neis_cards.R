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

# Every explainer chart as a NEIS Chart of the Day card, on the white and the navy (blue) ground: runs
# 02_draw_charts.R --cards=white and --cards=blue, each in its own R session (the ground switch reassigns the colour
# constants). Writes <output_dir>/neis_cards/{white,blue}/<chart>.{png,svg} and neis_cards/index.html. Run after
# 01_build_data.R (and 03, 05, 07, 08, 12 for the charts that read their outputs), like 02.

rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
script <- file.path(repo_root, "scripts", "trade_fence_explainer", "02_draw_charts.R")
for (ground in c("white", "blue")) {
  status <- system2(rscript, c(shQuote(script), paste0("--cards=", ground)))
  if (!identical(status, 0L)) stop("02_draw_charts.R --cards=", ground, " failed (status ", status, ").")
}
message("NEIS cards drawn on both grounds.")
