# Build the AIB Explorer policy-module pilot bundle (dashboard/public/data/policy-module/policy-module.json) for the
# sandbox at /lab/policy-module: the policy-strength cells of every country set (scripts/44 outputs), the Country
# module's posture core and the AIB module's candidate compacts shipped with the dashboard, joined by the pure
# functions in R/policy_module/pmod.R under config/policy_module/.
#
# Inputs (repo-relative): data/processed/industrial_policy/<set>/cell_scores.csv (scripts/44),
#   dashboard/public/data/policy-strength/policy-strength-sets.json and the set bundles (top policies per cell),
#   dashboard/public/data/posture/manifest.json -> posture core, dashboard/public/data/aib/manifest.json -> compacts.
# Environment: OPSI_IPS_PROCESSED_DIR  optional; the folder holding <set>/cell_scores.csv (default data/processed/industrial_policy)
# Also writes the slices the AIB Explorer's Country and Sector policy sections read:
#   dashboard/public/data/policy-strength/explorer/index.json + country-<ISO3>.<hash>.json + sector-<slug>.<hash>.json
# Usage: Rscript scripts/46_build_policy_module.R

suppressMessages({ library(jsonlite); library(yaml) })
repo_root <- normalizePath(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])), ".."), winslash = "/")
source(file.path(repo_root, "R", "policy_module", "pmod.R"))
source(file.path(repo_root, "R", "policy_module", "pmod_explorer.R"))
p <- function(...) file.path(repo_root, ...)
pub <- p("dashboard", "public", "data")
proc_dir <- Sys.getenv("OPSI_IPS_PROCESSED_DIR", p("data", "processed", "industrial_policy"))

lenses <- yaml::read_yaml(p("config", "policy_module", "goal_lenses.yml"))
crosswalk <- utils::read.csv(p("config", "policy_module", "aib_tech_crosswalk.csv"), stringsAsFactors = FALSE, na.strings = "")

idx <- jsonlite::fromJSON(file.path(pub, "policy-strength", "policy-strength-sets.json"), simplifyVector = FALSE)$sets
cells <- do.call(rbind, lapply(idx, function(s) {
  d <- utils::read.csv(file.path(proc_dir, s$set, "cell_scores.csv"), stringsAsFactors = FALSE, na.strings = c("", "NA"))
  d$set <- s$set
  d
}))

# top policies per cell from the set bundles: need-weighted contribution to strength and intensity contribution
top <- list()
for (s in idx) {
  b <- jsonlite::fromJSON(file.path(pub, "policy-strength", s$file), simplifyVector = FALSE)
  name_of <- setNames(vapply(b$records, function(r) r$policy_name %||% r$policy_id, character(1)), vapply(b$records, `[[`, character(1), "policy_id"))
  for (cl in b$cells) {
    k <- paste(cl$country, cl$tech, cl$stage, sep = "|")
    st <- cl$strongest %||% list(); it <- cl$intensity %||% list()
    inten <- setNames(vapply(it, function(x) as.numeric(x$i), numeric(1)), vapply(it, `[[`, character(1), "policy_id"))
    ids <- unique(c(vapply(st, `[[`, character(1), "policy_id"), names(inten)))
    if (!length(ids)) next
    contrib <- setNames(vapply(st, function(x) as.numeric(x$need_weighted_contribution %||% 0), numeric(1)), vapply(st, `[[`, character(1), "policy_id"))
    rows <- lapply(ids, function(id) list(policy_id = id, name = unname(name_of[id]), strength_contribution = round(100 * (contrib[id] %||% 0), 1),
                                          intensity_contribution = round(100 * (if (is.na(inten[id])) 0 else inten[id]), 1)))
    o <- order(-vapply(rows, `[[`, numeric(1), "strength_contribution"), -vapply(rows, `[[`, numeric(1), "intensity_contribution"))
    top[[k]] <- unname(rows[o][seq_len(min(5, length(o)))])
  }
}

pm <- jsonlite::fromJSON(file.path(pub, "posture", "manifest.json"))
posture <- pmod_decode_posture(jsonlite::fromJSON(file.path(pub, "posture", pm$core), simplifyVector = FALSE))
am <- jsonlite::fromJSON(file.path(pub, "aib", "manifest.json"), simplifyVector = FALSE)
cfile <- grep("^compacts", unlist(am, use.names = FALSE), value = TRUE)[1]
if (is.na(cfile)) cfile <- list.files(file.path(pub, "aib"), pattern = "^compacts.*json$")[1]
cj <- jsonlite::fromJSON(file.path(pub, "aib", cfile), simplifyVector = FALSE)
roles <- pmod_aib_roles(cj$compacts, cj$nodes, crosswalk, lenses)
roles <- roles[roles$iso3 %in% unique(cells$country), , drop = FALSE]

joined <- pmod_required(cells, posture, roles, lenses)
miss <- sum(is.na(joined$posture))
sets <- lapply(idx, function(s) list(iso3 = s$country, label = s$label, set = s$set, file = s$file, records = s$records,
                                     mean_strength = s$mean_strength, mean_intensity = s$mean_intensity %||% NA))
bundle <- pmod_bundle(joined, roles, sets, lenses,
                      meta = list(created = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
                                  sources = list(policy_methodology_version = unique(cells$methodology_version), posture_core = pm$core,
                                                 posture_created = pm$created, compacts = cfile)),
                      top = top)
dir.create(file.path(pub, "policy-module"), showWarnings = FALSE)
out <- file.path(pub, "policy-module", "policy-module.json")
jsonlite::write_json(bundle, out, auto_unbox = TRUE, na = "null", null = "null", digits = NA)
message(sprintf("Policy module: %d countries, %d cells, %d AIB role placements; %d cells without a posture row; %d choice mismatches -> %s (%.0f KB)",
                length(sets), nrow(joined), nrow(roles), miss,
                sum(!is.na(joined$verb) & !is.na(joined$aib_choice) & joined$verb != joined$aib_choice & joined$aib_choice != "not_assessed"),
                out, file.size(out) / 1024))

# ---- slices for the Explorer's Country and Sector policy sections ----------------------------------------------
xdir <- file.path(pub, "policy-strength", "explorer")
dir.create(xdir, showWarnings = FALSE, recursive = TRUE)
for (f in list.files(xdir, pattern = "^(country|sector)-.*\\.json$", full.names = TRUE)) file.remove(f)
xmeta <- list(methodology_version = unique(cells$methodology_version)[1], nipo_extract = lenses$sources$nipo_extract,
              created = bundle$created)
b2 <- jsonlite::fromJSON(out, simplifyVector = FALSE)   # the bundle as the dashboard reads it (lists, not frames)
write_hashed <- function(obj, stem) {
  tmp <- tempfile(fileext = ".json")
  jsonlite::write_json(obj, tmp, auto_unbox = TRUE, na = "null", null = "null", digits = NA)
  h <- substr(unname(tools::md5sum(tmp)), 1, 8)
  name <- sprintf("%s.%s.json", stem, h)
  file.copy(tmp, file.path(xdir, name), overwrite = TRUE); unlink(tmp)
  name
}
cfiles <- list(); sfiles <- list()
for (ct in b2$countries) cfiles[[ct$iso3]] <- write_hashed(pmod_explorer_country(b2, ct$iso3, xmeta), paste0("country-", ct$iso3))
for (t in unlist(b2$techs)) sfiles[[t]] <- write_hashed(pmod_explorer_sector(b2, t, xmeta), paste0("sector-", pmod_tech_slug(t)))
index <- list(schema = "osi-policy-strength-explorer-index", schema_version = 1L, created = b2$created, methodology_version = xmeta$methodology_version,
              nipo_extract = xmeta$nipo_extract, countries = cfiles, techs = sfiles,
              slugs = as.list(setNames(names(sfiles), vapply(names(sfiles), pmod_tech_slug, character(1)))))
jsonlite::write_json(index, file.path(xdir, "index.json"), auto_unbox = TRUE, na = "null", null = "null")
sz <- sum(file.size(list.files(xdir, full.names = TRUE)))
message(sprintf("Explorer slices: %d countries, %d technologies -> %s (%.0f KB in all)", length(cfiles), length(sfiles), xdir, sz / 1024))
