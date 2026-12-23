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
# dollar amounts above 2^31 come back as missing from the yaml reader unless they are read as decimals
ni_yaml <- function(p) yaml::read_yaml(p, handlers = list(int = function(x) { n <- suppressWarnings(as.numeric(x)); if (is.na(n)) x else if (abs(n) < 2^31) as.integer(n) else n }))
ni_csv <- function(p, ...) utils::read.csv(p, stringsAsFactors = FALSE, na.strings = c("", "NA"), check.names = FALSE, fileEncoding = "UTF-8-BOM", ...)
ni_json <- function(p) jsonlite::fromJSON(p, simplifyVector = FALSE)
ni_write <- function(d, p) { con <- file(p, open = "wb"); on.exit(close(con)); utils::write.csv(d, con, row.names = FALSE, na = "", eol = "\n") }
# md5 of a text file without carriage returns, so a Windows and a Linux checkout agree
ni_md5 <- function(p) { if (!file.exists(p)) return(NA_character_); x <- readBin(p, "raw", file.size(p)); tf <- tempfile(); on.exit(unlink(tf)); writeBin(x[x != as.raw(13)], tf); unname(tools::md5sum(tf)) }
ni_tag <- function(x) paste0("md5:", x)   # how hashes are stored: a bare quoted hash looks like an API key to the repository's secret scan
ni_md5_text <- function(x) { tf <- tempfile(); on.exit(unlink(tf)); con <- file(tf, "wb"); writeLines(x, con, sep = "\n", useBytes = TRUE); close(con); ni_md5(tf) }
# hash of a settings file without its comments, so that adding a note does not mark results as stale. A # inside quotes is text
ni_strip_comment <- function(l) { at <- gregexpr("(^|[[:space:]])#", l)[[1]]; for (i in at[at > 0]) if (nchar(gsub("[^\"]", "", substr(l, 1, i))) %% 2 == 0) return(substr(l, 1, i - 1)); l }
ni_md5_settings <- function(p) { x <- sub("[[:space:]]+$", "", vapply(readLines(p, warn = FALSE, encoding = "UTF-8"), ni_strip_comment, character(1), USE.NAMES = FALSE)); ni_md5_text(x[nzchar(x)]) }
# the same for an R file: its code without comments or layout
ni_md5_code <- function(p) { d <- utils::getParseData(parse(p, keep.source = TRUE, encoding = "UTF-8"), includeText = TRUE); ni_md5_text(d$text[d$terminal & d$token != "COMMENT"]) }
ni_hash_made_from <- function(rel) stats::setNames(lapply(rel, function(f) ni_tag(if (!file.exists(ni_path(f))) NA else if (grepl("\\.R$", f)) ni_md5_code(ni_path(f)) else ni_md5(ni_path(f)))), rel)
ni_hash_files <- function(rel) stats::setNames(lapply(rel, function(f) ni_tag(ni_md5(ni_path(f)))), rel)
# PAM's engine, its dataset builders and the PAM files those read that are not listed in module.yml; and the integration's own
# functions that turn settings into a run. Both are stored with the runs, so a change to either marks them as stale. The functions
# are hashed one by one: the files also hold code that runs later.
ni_engine_hashes <- function() ni_hash_files(c(file.path("R/portfolio", sort(list.files(ni_path("R/portfolio"), "\\.R$"), method = "radix")), "scripts/59_build_portfolio_graphite_dataset.R", "scripts/61_build_portfolio_battery_chain.R",
  "config/portfolio/pilot_us/battery_chain_scenarios.yml", "outputs/portfolio/pilot_us/graphite/graphite_demand_paths.csv", "outputs/portfolio/pilot_us/graphite/us_graphite_import_split_2024.csv"))
ni_engine_id <- function() ni_tag(ni_md5_text(unlist(ni_engine_hashes())))
ni_run_functions <- list("R/neis_integration/ni_contract.R" = c("ni_or", "ni_num"), "R/neis_integration/ni_evaluate.R" = c("ni_portfolio_options", "ni_set", "ni_scenario", "ni_read_run"), "R/neis_integration/ni_institutions.R" = c("ni_law_terms", "ni_existing_law_inputs", "ni_family_of"),
  "R/neis_integration/ni_capability.R" = "ni_learning_override", "R/neis_integration/ni_diagnosis.R" = "ni_partner_graphite", "scripts/neis_integration/_common.R" = c("ni_pam_copy", "ni_write_override", "ni_pam_script", "ni_pam_load"))
ni_function_hashes <- function(functions = ni_run_functions) { out <- list()
  for (f in names(functions)) { ex <- parse(ni_path(f), keep.source = TRUE, encoding = "UTF-8"); nm <- vapply(ex, function(e) if (is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]])) as.character(e[[2]]) else "", character(1))
    for (n in functions[[f]]) { i <- which(nm == n); if (length(i) != 1) stop("function not found once in ", f, ": ", n); out[[paste0(f, ":", n)]] <- ni_tag(ni_md5_text(as.character(attr(ex, "srcref")[[i]]))) } }
  out }
ni_table_hashes <- function(dir, files) lapply(files, function(f) list(file = f, md5 = ni_tag(ni_md5(file.path(dir, f)))))
# stop if a stored table was edited by hand, or was made with code or files (made_from) that have changed since
ni_require_fresh <- function(manifest, dir, redo) {
  for (t in manifest$tables) if (!identical(ni_tag(ni_md5(file.path(dir, t$file))), t$md5)) stop(t$file, " was changed after it was written: rerun ", redo)
  now <- c(if (length(manifest$engine)) ni_engine_hashes(), if (length(manifest$functions)) ni_function_hashes(), if (length(manifest$made_from)) ni_hash_made_from(names(manifest$made_from))); was <- c(manifest$engine, manifest$functions, manifest$made_from); bad <- union(setdiff(names(now), names(was)), names(was)[!vapply(names(was), function(k) identical(was[[k]], now[[k]]), logical(1))])
  if (length(bad)) stop("changed since the results were made (", paste(bad, collapse = ", "), "): rerun ", redo); invisible(TRUE)
}
# stop if a source, a setting or a table in links/ changed after step 1. Otherwise results would carry an inputs id they were not made from
ni_require_inputs <- function(man = ni_json(ni_out("links", "manifest.json"))) {
  bad <- Filter(function(x) !identical(ni_tag(ni_md5(ni_path(x$path))), x$md5), man$inputs)
  if (length(bad)) stop("changed since the links were built (", paste(vapply(bad, function(x) x$path, character(1)), collapse = ", "), "): rerun 01_build_links.R, then the steps after it")
  ni_require_fresh(man, ni_out("links"), "01_build_links.R"); invisible(man)
}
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
    parameters = "config/neis_integration/usa_batteries/parameters.yml", portfolios = "config/neis_integration/usa_batteries/portfolios.yml", supply_ladder = "config/neis_integration/usa_batteries/supply_ladder.csv")) }

# The links, built from the source files: checks the contract first, then returns one table per file in links/. Used by step 1, and
# by the tests, which build them again and compare with the files on disk. R/portfolio and R/neis_integration must be loaded.
ni_pam_ids <- c("US_LI_CHEM", "US_PCAM", "US_CAM_NMC", "US_CAM_LFP", "US_GRAPHITE", "US_CELLS_NMC", "US_CELLS_LFP")
ni_build_links <- function(module) {
  src <- ni_source_files(module); P <- function(k) ni_path(src[[k]]); by <- function(x, k) stats::setNames(x, vapply(x, function(z) z[[k]], character(1)))
  chain <- ni_yaml(P("chain")); ins <- ni_yaml(P("instruments")); brief <- ni_json(P("aib_brief")); acts <- ni_activities(module); bc <- ni_yaml(P("pam_config")); gp <- ni_yaml(P("pam_graphite"))
  laws <- by(Filter(function(x) !is.null(x$provision_id), ni_yaml(P("atlas_law"))$provisions), "provision_id"); est <- by(ni_yaml(P("evidence_params"))$parameter_registry, "parameter_id")
  partners <- ni_csv(P("aib_partners")); partners$iso3 <- ifelse(partners$Country == "United States", "USA", NA); nodes <- names(ni_yaml(ni_path("config/aib_node_functions.yml"))$nodes)
  plants <- ni_csv(P("pam_pipeline")); cells <- ni_csv(P("cap_cells")); money <- ni_money(ni_csv(P("atlas_money")), ins, laws)
  probs <- ni_bind(ni_check_edges(module), ni_check_sources(ni_csv(ni_cfg("authoritative_sources.csv")), module), ni_check_release(brief, ni_json(P("aib_posture"))),
                   ni_check_owned_values(ni_yaml(P("parameters")), est, bc$learning, bc$trade$cutoff_probability_annual, ni_yaml(P("portfolios"))$value_test, bc$vehicles$value_added_usd),
                   ni_check_law_limits(ni_yaml(P("portfolios"))$existing_law, ins),
                   ni_check_hashes(module$stored_results_made_with, lapply(stats::setNames(nm = names(module$stored_results_made_with)), function(f) ni_tag(ni_md5_settings(ni_path(f)))), "PAM's settings changed since its stored results were made (module.yml, stored_results_made_with): rerun scripts 64, 65 and pam_memo/02"),
                   ni_check_hashes(list(engine = module$stored_results_engine), list(engine = ni_engine_id()), "PAM's engine changed since its stored results were last confirmed (module.yml, stored_results_engine): rerun scripts 64, 65 and pam_memo/02, or show that they still hold, then record the new hash"),
                   ni_check_chain(chain, ni_pam_ids, brief, names(acts), nodes, c(names(bc$plants), names(gp$plants))), ni_check_money(money, ins))
  if (nrow(probs)) { print(probs, row.names = FALSE); stop("the integration contract does not hold") }
  if (!all(ni_csv(P("cap_patents"))$pam_capability %in% ni_pam_ids)) stop("unknown step in the patent file")
  gt <- ni_csv(P("graphite_trade")); gt <- data.frame(iso3 = gt$partner_iso, cmd_code = gt$cmd_code, tonnes = gt$tonnes, usd = gt$usd, partner = gt$partner_class == "partner"); gt <- gt[gt$cmd_code != "all", ]
  list(capability_links = ni_capability_links(chain, brief, partners), requirement_links = ni_requirement_links(chain, acts), us_base = ni_us_base(chain, plants, cells), project_links = ni_project_links(chain, plants, cells),
       instrument_links = ni_instrument_links(ins, ni_json(P("atlas_export"))), money = money, supply_ladder = ni_supply_ladder(ni_csv(P("supply_ladder")), gt, ni_csv(P("graphite_world")), bc$baseline$central, ni_cell_demand(bc)[["nmc"]]))
}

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
  det <- file.path(root, "outputs/portfolio/pilot_us/battery_chain", paste0("chain_packages_", name, ".csv")); gds <- list.files(file.path(root, "config/portfolio"), "^pilot_graphite_china_parity.*allied-central$"); gdet <- file.path(root, "outputs/portfolio/pilot_us/graphite", paste0("graphite_dataset_packages_", gds[1], ".csv"))
  pk <- function(f, id = NULL) if (file.exists(f)) { x <- utils::read.csv(f); if (is.null(x$capability_id)) x$capability_id <- id; x }
  list(data = pm_coerce(d[intersect(names(d), names(pm_schema()))]), cfg = ni_yaml(file.path(root, "config", "portfolio", paste0("scenarios_", name, ".yml"))), packages = pk(det), graphite_packages = pk(gdet, "US_GRAPHITE"))
}
