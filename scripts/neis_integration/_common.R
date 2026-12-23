# Shared by the integration scripts: repo root, readers, hashes and scratch copies of PAM. All file access lives here and in the
# numbered scripts; R/neis_integration holds the pure functions.
ni_root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE); starts <- c(if (length(fa)) dirname(sub("^--file=", "", fa[1])), getwd())
  for (s in starts) { d <- normalizePath(s, winslash = "/", mustWork = FALSE); repeat { if (dir.exists(file.path(d, "R", "portfolio"))) return(d); if (dirname(d) == d) break; d <- dirname(d) } }
  stop("Cannot find the repo root.")
})
ni_path <- function(...) file.path(ni_root, ...)
ni_source_all <- function(envir = globalenv()) for (d in c("portfolio", "neis_integration")) for (f in sort(list.files(ni_path("R", d), "\\.R$", full.names = TRUE))) sys.source(f, envir)
ni_opt <- function(n, default) { a <- grep(paste0("^--", n, "="), commandArgs(TRUE), value = TRUE); if (length(a)) sub(paste0("^--", n, "="), "", a[1]) else default }
ni_case_dir <- "usa_batteries"
ni_cfg <- function(...) ni_path("config", "neis_integration", ...)
ni_out <- function(...) { p <- ni_path("outputs", "neis_integration", ni_case_dir, ...); dir.create(if (grepl("\\.[a-z]+$", p)) dirname(p) else p, recursive = TRUE, showWarnings = FALSE); p }
ni_yaml <- function(p) yaml::read_yaml(p)
ni_csv <- function(p, ...) utils::read.csv(p, stringsAsFactors = FALSE, na.strings = c("", "NA"), check.names = FALSE, fileEncoding = "UTF-8-BOM", ...)
ni_json <- function(p) jsonlite::fromJSON(p, simplifyVector = FALSE)
ni_write <- function(d, p) { con <- file(p, open = "wb"); on.exit(close(con)); utils::write.csv(d, con, row.names = FALSE, na = "", eol = "\n") }
# md5 of a text file without carriage returns, so a Windows and a Linux checkout agree
ni_md5 <- function(p) { if (!file.exists(p)) return(NA_character_); x <- readBin(p, "raw", file.size(p)); tf <- tempfile(); on.exit(unlink(tf)); writeBin(x[x != as.raw(13)], tf); unname(tools::md5sum(tf)) }
ni_git <- function(...) { x <- suppressWarnings(system2("git", c("-C", shQuote(ni_root), ...), stdout = TRUE, stderr = FALSE)); if (length(x)) x[1] else NA_character_ }

# which copy of the Capability module's battery activities to read: its own file once it lands here, the pinned copy until then
ni_capability_file <- function(module) { s <- module$sources$cap_mapping; if (file.exists(ni_path(s$path))) s$path else s$snapshot }
ni_activities <- function(module) {
  ext <- ni_yaml(ni_path(ni_capability_file(module))); pil <- ni_yaml(ni_path(module$sources$cap_pilot$path)); onto <- ni_yaml(ni_path("data/capability_space/ontology/capabilities.yml"))
  nm <- list(); for (c in ni_or(onto$capabilities, onto)) { nm[[c$id]] <- c$name; for (m in c$manifestations) nm[[m$id]] <- m$name }
  a <- c(lapply(ext$activities, function(x) { x$source <- ni_capability_file(module); x }), lapply(ni_or(pil$activities, pil), function(x) { x$source <- module$sources$cap_pilot$path; x }))
  a <- lapply(a, function(x) { x$requires <- lapply(x$requires, function(r) { r$name <- ni_or(r$name, ni_or(nm[[r$cap]], r$cap)); r }); x })
  stats::setNames(a, vapply(a, function(x) x$id, character(1)))
}
ni_source_files <- function(module) { f <- lapply(names(module$sources), function(k) if (k == "cap_mapping") ni_capability_file(module) else module$sources[[k]]$path)
  c(stats::setNames(f, names(module$sources)), list(chain = "config/neis_integration/usa_batteries/chain.yml", instruments = "config/neis_integration/usa_batteries/instruments.yml",
    parameters = "config/neis_integration/usa_batteries/parameters.yml", supply_ladder = "config/neis_integration/usa_batteries/supply_ladder.csv")) }

# PAM plants in one shape: id, capability, plant list, output units
ni_plants <- function(chain, bc, gp) {
  key <- c(US_LI_CHEM = "lithium", US_PCAM = "pcam", US_CAM_NMC = "cam_nmc", US_CAM_LFP = "cam_lfp", US_GRAPHITE = "aam", US_CELLS_NMC = "cells_nmc", US_CELLS_LFP = "cells_lfp")
  lab <- c(natural_us = "Anode graphite, natural", synthetic_us = "Anode graphite, synthetic"); out <- list()
  for (id in names(chain$capabilities)) for (pid in chain$capabilities[[id]]$plants) {
    p <- bc$plants[[pid]]; if (is.null(p)) p <- gp$plants[[pid]]; cells <- grepl("^US_CELLS", id)
    out[[pid]] <- list(id = pid, capability = id, label = if (pid %in% names(lab)) lab[[pid]] else chain$capabilities[[id]]$label, plant = p, unit = if (cells) "$/kWh" else "$/t",
                       unit_scale = if (cells) 1e6 else 1, model_div = if (cells) 1 else 1000, price_key = key[[id]])
  }
  out
}

# PAM's 45X and loan packages for one step
ni_plant_packages <- function(capability, bc, gp) { k <- if (capability == "US_LI_CHEM") "li" else if (grepl("^US_CELLS", capability)) "cells" else "eam"
  if (capability == "US_GRAPHITE") list(cf = gp$packages$counterfactual, loan = gp$packages$US_GRA_LPO) else list(cf = bc$packages[[paste0("counterfactual_", k)]], loan = bc$packages[[paste0("loan_", k)]]) }

# Scratch copy of PAM: a case never touches the repository's own datasets
ni_pam_copy <- function(root) {
  for (d in c("R/portfolio", "config/portfolio/pilot_us", "outputs/portfolio/pilot_us/graphite", "outputs/neis_integration/usa_batteries/links")) {
    dir.create(file.path(root, d), recursive = TRUE, showWarnings = FALSE); fs <- list.files(ni_path(d), full.names = TRUE); file.copy(fs[!dir.exists(fs)], file.path(root, d), overwrite = TRUE)
  }
  for (d in c("outputs/portfolio/pilot_us/battery_chain", "scripts")) dir.create(file.path(root, d), recursive = TRUE, showWarnings = FALSE)
  file.copy(ni_path("scripts", c("59_build_portfolio_graphite_dataset.R", "61_build_portfolio_battery_chain.R")), file.path(root, "scripts"), overwrite = TRUE); invisible(root)
}
ni_write_override <- function(o, file) { yaml::write_yaml(lapply(o, function(x) if (is.numeric(x)) as.numeric(x) else x), file, precision = 15)
  x <- readLines(file); writeLines(sub("(: *)(-?[0-9]+)\\.$", "\\1\\2.0", x), file); file }
ni_pam_script <- function(root, script, args) {
  x <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), c(shQuote(file.path(root, "scripts", script)), args), stdout = TRUE, stderr = TRUE))
  if (!is.null(attr(x, "status"))) stop(script, " failed: ", paste(utils::tail(x, 6), collapse = " | ")); invisible(x)
}
ni_pam_load <- function(root, name) {
  dir <- file.path(root, "config", "portfolio", name); fs <- list.files(dir, "\\.csv$", full.names = TRUE)
  d <- stats::setNames(lapply(fs, function(f) utils::read.csv(f, colClasses = "character", na.strings = "", check.names = FALSE)), sub("\\.csv$", "", basename(fs)))
  det <- file.path(root, "outputs/portfolio/pilot_us/battery_chain", paste0("chain_packages_", name, ".csv")); gdet <- list.files(file.path(root, "outputs/portfolio/pilot_us/graphite"), "^graphite_dataset_packages_.*\\.csv$", full.names = TRUE)
  list(data = pm_coerce(d[intersect(names(d), names(pm_schema()))]), cfg = ni_yaml(file.path(root, "config", "portfolio", paste0("scenarios_", name, ".yml"))), packages = if (file.exists(det)) utils::read.csv(det))
}
