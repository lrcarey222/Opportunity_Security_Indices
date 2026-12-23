# NEIS integration, step 4: export PAM's findings back to the Explorer, Capability Space, Atlas and Evidence Base.
# Writes outputs/neis_integration/usa_batteries/feedback/: releases/<id>.json (never overwritten), current.json (a copy of the
# newest) and index.json. The id is a hash of the assessment, so the same results always give the same release.
# Also writes dashboard/public/data/portfolio-feedback/usa-batteries.json, the short copy the Explorer's cell panel shows.
# Usage: Rscript scripts/neis_integration/04_feedback.R
fa <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]); source(file.path(dirname(fa), "_common.R")); ni_source_all()
module <- ni_yaml(ni_cfg("module.yml")); A <- function(f) ni_csv(ni_out("assessment", f)); am <- ni_json(ni_out("assessment", "manifest.json")); man <- ni_json(ni_out("links", "manifest.json"))
if (!identical(am$inputs_id, man$inputs_id)) stop("the assessment is older than the links: run 02_run_portfolios.R and 03_assess.R")
main <- c(US_LI_CHEM = "lithium_us", US_PCAM = "pcam_us", US_CAM_NMC = "cathode_us", US_CAM_LFP = "cathode_lfp_us", US_GRAPHITE = "natural_us", US_CELLS_NMC = "cells_nmc_us", US_CELLS_LFP = "cells_lfp_us")
req <- ni_yaml(ni_cfg(ni_case_dir, "feedback_requests.yml"))$requests
tf <- tempfile(); writeLines(c(module$feedback_schema, vapply(am$tables, function(t) paste(t$file, t$md5), character(1)), ni_md5(ni_cfg(ni_case_dir, "feedback_requests.yml"))), tf); id <- paste0("fb-", substr(ni_md5(tf), 1, 12))
meta <- list(schema = module$feedback_schema, release_id = id, inputs_id = man$inputs_id, status = "descriptive_unreviewed", country = "USA", technology = "Batteries",
  usage_rules = c("Show beside a module's own findings. Do not feed into a score, a strategic choice or a PAM input.", "Coverage targets are test levels, not targets set by the Explorer.", "Costs are 2027 present values at 3%, in $ million, unless stated.", "Legal findings have not been reviewed by a lawyer."),
  explorer_release = Filter(function(x) x$id == "aib_posture", man$inputs)[[1]]$vintage)
fb <- ni_feedback(A("chain_assessment.csv"), A("competitiveness.csv"), A("taper.csv"), A("matching.csv"), A("evidence_gaps.csv"), A("objectives.csv"), A("home_vs_allied.csv"), A("reforms.csv"), main, meta, req)
js <- jsonlite::toJSON(fb, auto_unbox = TRUE, pretty = TRUE, digits = 8, na = "null", null = "null"); p <- ni_out("feedback", "releases", paste0(id, ".json"))
if (!file.exists(p)) writeLines(js, p, useBytes = TRUE); file.copy(p, ni_out("feedback", "current.json"), overwrite = TRUE)
ix <- ni_out("feedback", "index.json"); old <- if (file.exists(ix)) ni_json(ix)$releases else list(); old <- Filter(function(x) x$release_id != id, old)
writeLines(jsonlite::toJSON(list(current = id, releases = c(old, list(list(release_id = id, inputs_id = man$inputs_id, md5 = ni_md5(p))))), auto_unbox = TRUE, pretty = TRUE), ix, useBytes = TRUE)
# the Explorer's copy: one entry per step, filed under the Explorer's own cell and layer. Shown, never scored
ch <- ni_yaml(ni_cfg(ni_case_dir, "chain.yml"))$capabilities; r3 <- function(x) if (is.null(x) || is.na(x)) NULL else signif(x, 3)
ex <- lapply(fb$capabilities, function(k) { x <- ch[[k$pam_capability]]; co <- k$commercial_competitiveness; g <- k$residual_investment_gap; list(id = k$pam_capability, label = k$label, cell = x$aib_cell, layer = x$aib_layer, unit = co$unit, market_price = r3(co$market_price), full_cost = r3(co$full_cost), gap_share = r3(co$gap_share),
  reading_low = co$reading_low, reading_high = co$reading_high, chance_built = r3(g$chance_built_with_45x), tool = g$cheapest_tool_reaching_even_odds, tool_cost_usd_m = r3(g$federal_cost_per_plant_usd_m), tool_legal = g$legal_reading, us_plants_running = k$capability_potential$us_plants_running,
  after_support = k$capability_potential$after_support_evidence_only, after_support_with_learning = k$capability_potential$after_support_pam_learning, kept_in_cutoff = r3(k$security$share_kept_in_cutoff_2035_no_new_policy), kept_in_cutoff_low = r3(k$security$same_with_low_allied_graphite), last_signing_year = k$policy$last_signing_year) })
xp <- ni_path("dashboard/public/data/portfolio-feedback/usa-batteries.json"); dir.create(dirname(xp), recursive = TRUE, showWarnings = FALSE)
writeLines(jsonlite::toJSON(list(schema = "neis-pam-feedback-explorer/0.1.0", release_id = id, explorer_release = meta$explorer_release, iso3 = "USA", technology = "Batteries", status = meta$status, steps = ex), auto_unbox = TRUE, null = "null", na = "null", digits = 6), xp, useBytes = TRUE); cat("feedback release", id, "\n")
