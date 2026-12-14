# Portfolio allocation model: project economics of US graphite anode plants under candidate policy packages.
# Inputs: config/portfolio/pilot_us/graphite_plants.yml (plants, packages, price scenarios, response parameters).
# Method: R/portfolio/pm_econ.R (project vs equity cash flows, FCRA subsidy cost, price floors, investment response).
# Writes outputs/portfolio/pilot_us/graphite/: package_economics.csv, breakeven_prices.csv, opex_sensitivity.csv
# Every result is PROVISIONAL: several plant inputs and all behavioural response parameters are judgements ([J] in the yml).
#
# Usage: Rscript scripts/58_build_portfolio_graphite_economics.R
# Environment: OPSI_PM_OUT_DIR (default outputs/portfolio)

repo_root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  starts <- c(if (length(fa)) dirname(sub("^--file=", "", fa[1])), getwd())
  for (start in starts) {
    d <- normalizePath(start, winslash = "/", mustWork = FALSE)
    repeat { if (dir.exists(file.path(d, "R", "portfolio"))) return(d); if (dirname(d) == d) break; d <- dirname(d) }
  }
  stop("Cannot find the repo root (a folder holding R/portfolio).")
})
for (f in sort(list.files(file.path(repo_root, "R", "portfolio"), "\\.R$", full.names = TRUE))) source(f)
out_dir <- file.path(Sys.getenv("OPSI_PM_OUT_DIR", file.path(repo_root, "outputs", "portfolio")), "pilot_us", "graphite")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
cfg <- yaml::read_yaml(file.path(repo_root, "config", "portfolio", "pilot_us", "graphite_plants.yml"))
wcsv <- function(x, name) utils::write.csv(x, file.path(out_dir, name), row.names = FALSE, na = "")

econ <- do.call(rbind, lapply(names(cfg$plants), function(pn) {
  x <- pm_package_economics(cfg$plants[[pn]], cfg$packages, cfg$price_scenarios, resp = cfg$response,
                            social_price = cfg$price_scenarios[[cfg$social_price_scenario %||% "china_parity"]])
  cbind(plant_id = pn, x)
}))
wcsv(econ, "package_economics.csv")

be <- unique(econ[, c("plant_id", "package", "package_label", "breakeven_price")])
wcsv(be, "breakeven_prices.csv")

# Opex is the least-sourced plant input for the synthetic plant: break-even price across a range.
sens <- do.call(rbind, lapply(c(3500, 4500, 5500, 6500), function(vc) {
  pl <- utils::modifyList(cfg$plants$synthetic_us, list(var_cost = vc))
  data.frame(plant_id = "synthetic_us", var_cost = vc, package = names(cfg$packages),
             breakeven_price = vapply(names(cfg$packages), function(pk) pm_breakeven_price(pl, pm_package_policy(cfg$packages[[pk]], pl)), numeric(1)))
}))
wcsv(sens, "opex_sensitivity.csv")
cat("Wrote package economics for", length(cfg$plants), "plants x", length(cfg$packages), "packages x", length(cfg$price_scenarios), "prices to", out_dir, "\n")
