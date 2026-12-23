# NEIS integration, step 4: export PAM's findings back to the Explorer, Capability Space, Atlas and Evidence Base.
# Writes outputs/neis_integration/usa_batteries/feedback/: releases/<id>.json (never overwritten), current.json (a copy of the
# newest) and index.json. The id is a hash of everything the release holds, inputs and Explorer release included, so the same
# content always gives the same id and any change gives a new one.
# Also writes dashboard/public/data/portfolio-feedback/usa-batteries.json, the short copy the Explorer's cell panel shows.
# Usage: Rscript scripts/neis_integration/04_feedback.R
fa <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]); source(file.path(dirname(fa), "_common.R")); ni_source_all()
module <- ni_yaml(ni_cfg("module.yml")); A <- function(f) ni_csv(ni_out("assessment", f)); am <- ni_json(ni_out("assessment", "manifest.json")); man <- ni_require_inputs()
if (!identical(am$inputs_id, man$inputs_id)) stop("the assessment is older than the links: run 02_run_portfolios.R and 03_assess.R")
main <- c(US_LI_CHEM = "lithium_us", US_PCAM = "pcam_us", US_CAM_NMC = "cathode_us", US_CAM_LFP = "cathode_lfp_us", US_GRAPHITE = "natural_us", US_CELLS_NMC = "cells_nmc_us", US_CELLS_LFP = "cells_lfp_us")
req <- ni_yaml(ni_cfg(ni_case_dir, "feedback_requests.yml"))$requests
ni_require_fresh(am, ni_out("assessment"), "03_assess.R")
meta <- list(schema = module$feedback_schema, release_id = "", inputs_id = man$inputs_id, status = "descriptive_unreviewed", country = "USA", technology = "Batteries",
  usage_rules = c("Show beside a module's own findings. Do not feed into a score, a strategic choice or a PAM input.", "Coverage targets are test levels, not targets set by the Explorer.", "Costs are 2027 present values at 3%, in $ million, unless stated.", "Legal findings have not been reviewed by a lawyer."),
  explorer_release = Filter(function(x) x$id == "aib_posture", man$inputs)[[1]]$vintage)
fb <- ni_feedback(A("chain_assessment.csv"), A("competitiveness.csv"), A("taper.csv"), A("matching.csv"), A("evidence_gaps.csv"), A("objectives.csv"), A("home_vs_allied.csv"), A("reforms.csv"), A("law_readings.csv"), main, meta, req)
as_json <- function(x) jsonlite::toJSON(x, auto_unbox = TRUE, pretty = TRUE, digits = 8, na = "null", null = "null"); tf <- tempfile(); writeLines(as_json(fb), tf, useBytes = TRUE); id <- paste0("fb-", substr(ni_md5(tf), 1, 12)); fb$release_id <- id
js <- as_json(fb); p <- ni_out("feedback", "releases", paste0(id, ".json"))
if (!file.exists(p)) writeLines(js, p, useBytes = TRUE); file.copy(p, ni_out("feedback", "current.json"), overwrite = TRUE)
ix <- ni_out("feedback", "index.json"); old <- if (file.exists(ix)) ni_json(ix)$releases else list(); old <- Filter(function(x) x$release_id != id, old)
writeLines(jsonlite::toJSON(list(current = id, made_from = ni_hash_made_from(c(file.path("outputs/neis_integration", ni_case_dir, "assessment/manifest.json"), file.path("config/neis_integration", ni_case_dir, "feedback_requests.yml"), "R/neis_integration/ni_feedback.R", "scripts/neis_integration/04_feedback.R")), releases = c(old, list(list(release_id = id, inputs_id = man$inputs_id, md5 = ni_tag(ni_md5(p)))))), auto_unbox = TRUE, pretty = TRUE), ix, useBytes = TRUE)
# the Explorer's copy
xp <- ni_path("dashboard/public/data/portfolio-feedback/usa-batteries.json"); dir.create(dirname(xp), recursive = TRUE, showWarnings = FALSE)
writeLines(jsonlite::toJSON(ni_explorer_copy(fb, ni_yaml(ni_cfg(ni_case_dir, "chain.yml"))$capabilities), auto_unbox = TRUE, null = "null", na = "null", digits = 6), xp, useBytes = TRUE); cat("feedback release", id, "\n")
