# NEIS integration, US batteries: rebuild everything in order. About 15 minutes on 7 workers, most of it in 02.
#   01 links -> 59/61 PAM dataset -> 02 portfolios -> 03 assessment -> 04 feedback -> 06 page (needs Python)
# 05_pam_fault_decomposition.R (the comparison with PAM commit 11afa2d9) is separate: it only changes when the engine does.
# Usage: Rscript scripts/neis_integration/run_all.R [--workers=7]
fa <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]); source(file.path(dirname(fa), "_common.R"))
w <- ni_opt("workers", "7"); rs <- file.path(R.home("bin"), "Rscript")
run <- function(s, ...) { cat("==", s, "\n"); t0 <- Sys.time(); if (system2(rs, c(shQuote(ni_path("scripts", s)), ...)) != 0) stop(s, " failed"); cat(round(as.numeric(difftime(Sys.time(), t0, units = "secs"))), "s\n") }
run("neis_integration/01_build_links.R")
run("59_build_portfolio_graphite_dataset.R", "--learning=central", "--allied=central"); run("61_build_portfolio_battery_chain.R")
run("neis_integration/02_run_portfolios.R", paste0("--workers=", w)); run("neis_integration/03_assess.R"); run("neis_integration/04_feedback.R")
py <- Sys.getenv("OPSI_PYTHON", Sys.which("python")[[1]]); if (!nzchar(py)) stop("Python not found: set OPSI_PYTHON, or run scripts/neis_integration/06_build_page.py by hand")
if (system2(py, shQuote(ni_path("scripts", "neis_integration/06_build_page.py"))) != 0) stop("06_build_page.py failed")
