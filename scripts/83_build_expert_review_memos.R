#!/usr/bin/env Rscript
# Expert review memos (docs/expert_review_memos/README.md): build the fact layer from the Explorer's shipped
# data, then render each memo from its analytical source to Markdown, HTML, PDF and Word.
#
#   Rscript scripts/83_build_expert_review_memos.R --facts                  write the fact table and key index
#   Rscript scripts/83_build_expert_review_memos.R --render [--ids S01,C03] render memos (all when --ids is absent)
#   Rscript scripts/83_build_expert_review_memos.R --lint [--ids ...]       resolve and lint the sources only
#
# Options: --data-dir (dashboard/public/data), --out-dir (outputs/expert_review_memos), --edge <msedge.exe>,
# --python <python.exe>, --reviewers (qc/private/expert_review_reviewers.yml; optional, private).
#
# Inputs are the published bundles (posture, sector, aib, review), so a memo always describes what the public
# Explorer shows. Outputs: <out-dir>/facts.csv (every fact), <out-dir>/<ID>/ (memo .md/.html/.pdf/.docx,
# figures, facts used, lint report), <out-dir>/manifest.csv, docs/expert_review_memos/rendered/<ID>.md and
# docs/expert_review_memos/facts/<ID>.facts.csv (versioned), and, when the private reviewer file exists,
# <out-dir>/outreach_manifest.csv (never committed: outputs/ is git-ignored).

source(local({
  resolve_bootstrap_path <- function() {
    candidate_starts <- character()
    sf <- tryCatch(sys.frame(1)$ofile, error = function(e) "")
    if (!is.null(sf) && nzchar(sf)) candidate_starts <- c(candidate_starts, dirname(sf))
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

args <- commandArgs(trailingOnly = TRUE)
arg_flag <- function(flag) flag %in% args
arg_value <- function(flag, default = NULL) {
  i <- match(flag, args)
  if (is.na(i) || i == length(args)) default else args[[i + 1]]
}
step <- function(...) message(format(Sys.time(), "%H:%M:%S"), "  ", ...)
abs_path <- function(p) normalizePath(if (grepl("^([A-Za-z]:)?[/\\]", p)) p else file.path(repo_root, p), winslash = "/", mustWork = FALSE)

for (f in c("R/dashboard/dash_osb.R", "R/expert_memos/erm_data.R", "R/expert_memos/erm_facts.R",
            "R/expert_memos/erm_charts.R", "R/expert_memos/erm_doc.R", "scripts/utils/country_memos.R",
            "scripts/utils/expert_memos_io.R")) {
  source(file.path(repo_root, f))
}

cfg <- yaml::read_yaml(file.path(repo_root, "config", "expert_review_memos.yml"))
brief_cfg <- yaml::read_yaml(file.path(repo_root, "config", "country_brief.yml"))
data_dir <- abs_path(arg_value("--data-dir", "dashboard/public/data"))
out_dir <- abs_path(arg_value("--out-dir", "outputs/expert_review_memos"))
doc_dir <- file.path(repo_root, "docs", "expert_review_memos")
ids <- arg_value("--ids")
ids <- if (is.null(ids)) vapply(cfg$memos, function(m) m$id, "") else strsplit(ids, ",")[[1]]
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

read_json <- function(p) jsonlite::fromJSON(p, simplifyVector = FALSE)
read_osb <- function(path) {
  con <- gzfile(path, "rb")
  on.exit(close(con))
  b <- readBin(con, "raw", n = file.size(path) * 40 + 1e6)
  dash_osb_decode(b)$objects
}
one <- function(dir, pattern) {
  f <- list.files(dir, pattern = pattern, full.names = TRUE)
  if (length(f) != 1) stop("expected one file matching ", pattern, " in ", dir, ", found ", length(f))
  f
}

# ---- Inputs ----------------------------------------------------------------------------------------------
step("reading the shipped bundles in ", data_dir)
core <- read_json(one(file.path(data_dir, "posture"), "^posture-core\\.[0-9a-f]{8}\\.json$"))
robust <- read_json(file.path(data_dir, "review", "robustness.json"))
review_manifest <- read_json(file.path(data_dir, "review", "manifest.json"))
aib <- read_json(one(file.path(data_dir, "aib"), "^compacts\\.[0-9a-f]{8}\\.json$"))
smf <- read_json(file.path(data_dir, "sector", "manifest.json"))
chunk <- function(nm) { for (c in smf$chunks) if (identical(c$name, nm)) return(file.path(data_dir, "sector", c$file)); stop("no sector chunk ", nm) }
smeta <- read_osb(chunk("sector-meta"))
sfacts <- read_osb(chunk("sector-facts"))

cells <- erm_cells(core, robust)
division <- erm_division(core)
summ <- erm_sector_summary(smeta)
geo <- as.data.frame(smeta$dims$geo)
names_map <- c(stats::setNames(geo$name, geo$code), stats::setNames(unlist(core$countries$name), unlist(core$countries$iso3)))
names_map <- names_map[!duplicated(names(names_map), fromLast = TRUE)]
names_map[c("USA", "KOR", "GBR", "NLD", "COD", "PHL", "CZE", "EUU", "ARE", "TWN", "RUS", "VNM", "TUR", "LAO", "IRN")] <- c("the United States", "South Korea", "the United Kingdom",
  "the Netherlands", "the Democratic Republic of Congo", "the Philippines", "Czechia", "the European Union", "the United Arab Emirates",
  "Taiwan", "Russia", "Viet Nam", "Türkiye", "Laos", "Iran")

vars <- as.data.frame(smeta$dict$vars)
units <- as.data.frame(smeta$dict$units)
src_of_var <- stats::setNames(vars$source, vars$id)
src_of_var[src_of_var %in% c("comtrade_matrix", "comtrade_reported")] <- "comtrade"  # one UN Comtrade reference per memo
unit_kind <- stats::setNames(ifelse(vars$unit %in% c("share", "share_projects"), "share",
                                    ifelse(grepl("^usd_bn", vars$unit), "usd_bn", vars$unit)), vars$id)
unit_of_var <- stats::setNames(units$long[match(vars$unit, units$id)], vars$id)

meta_info <- list(
  explorer_release = if (is.character(robust$data_release)) robust$data_release else as.character(unlist(review_manifest$release_id %||% review_manifest$release))[1],
  posture_commit = core$git_commit, posture_created = core$created,
  sector_commit = smf$git_commit, sector_created = smf$created,
  aib_commit = aib$meta$git_commit, aib_created = aib$meta$created,
  year_label = paste0("posture run ", core$git_commit, ", ", substr(core$created, 1, 10)),
  posture_date = format(as.Date(substr(core$created, 1, 10)), "%d %B %Y"),
  aib_date = format(as.Date(substr(aib$meta$created, 1, 10)), "%d %B %Y"))

# ---- Sources ---------------------------------------------------------------------------------------------
# A Sector-page citation, its edition only when the citation does not already carry it, and its terms of use.
erm_source_text <- function(citation, edition, licence) {
  cit <- sub("[. ]+$", "", citation)
  ed <- ifelse(is.na(edition) | !nzchar(edition) | mapply(function(c, e) grepl(substr(e, 1, 10), c, fixed = TRUE), cit, ifelse(is.na(edition), "", edition)),
               "", paste0(" (", edition, ")"))
  lic <- ifelse(is.na(licence) | !nzchar(licence), "", ifelse(tolower(licence) == "attribution", " Used under attribution terms.",
                ifelse(tolower(licence) == "open", " Open data.", paste0(" ", sub("^(.)", "\\U\\1", licence, perl = TRUE), "."))))
  paste0(cit, ed, ".", lic)
}
ss <- as.data.frame(smeta$dict$sources)
erm_sources <- rbind(
  data.frame(id = "posture", text = sprintf("Allied Industrial Base Explorer, country strategy choices by technology and supply-chain step: supply-chain need, Strategic Industrial Value, Competitive Position, choice, yard and confidence. Computed by the NEIS Center (posture run %s of %s; data release %s). CC BY 4.0.", core$git_commit, substr(core$created, 1, 10), meta_info$explorer_release), licence = "CC BY 4.0", stringsAsFactors = FALSE),
  data.frame(id = "division", text = sprintf("Allied Industrial Base Explorer, division of supply among trusted economies by supply-chain step: the lead and backup trusted suppliers and their shares of trusted supply (posture run %s). Built on UN Comtrade, the Atlas of Economic Complexity and Clean Investment Monitor capacity data. CC BY 4.0.", core$git_commit), licence = "CC BY 4.0", stringsAsFactors = FALSE),
  data.frame(id = "aib", text = sprintf("Allied Industrial Base (AIB) model: supply gaps by product under a loss of Chinese supply, strategic compacts and the roles of economies across the trusted network of 64 economies, computed by the NEIS Center (run %s of %s). CC BY 4.0.", aib$meta$git_commit, substr(aib$meta$created, 1, 10)), licence = "CC BY 4.0", stringsAsFactors = FALSE),
  data.frame(id = "robust", text = sprintf("Allied Industrial Base Explorer review release %s: robustness of each choice to the decision thresholds and weights that can be re-run on the shipped data (stable, sensitive, fragile, not testable).", meta_info$explorer_release), licence = "CC BY 4.0", stringsAsFactors = FALSE),
  data.frame(id = "comtrade", text = "United Nations, UN Comtrade Database: HS6 bilateral trade (all reporters), reconciled by the NEIS Center; 2022-2024 benchmark. https://comtradeplus.un.org/", licence = "attribution", stringsAsFactors = FALSE),
  data.frame(id = "yf_nodes", text = "Yards & Fences node attributes (standardization, learning, industrial commons, substitutability, reconstitution time, control layers), curated by the NEIS Center from public sources. CC BY 4.0.", licence = "CC BY 4.0", stringsAsFactors = FALSE),
  data.frame(id = "policy", text = "Recorded industrial-policy priority by step: Global Trade Alert New Industrial Policy Observatory (subscription; titles, dates and links only) and IEA Policies and Measures Database, scored by the NEIS Center as a rank within each economy.", licence = "mixed", stringsAsFactors = FALSE),
  data.frame(id = ss$id, text = erm_source_text(ss$citation, ss$edition, ss$licence), licence = ss$licence, stringsAsFactors = FALSE)
)
erm_sources <- erm_sources[!duplicated(erm_sources$id), ]

# ---- Facts -----------------------------------------------------------------------------------------------
memo_isos <- unique(unlist(lapply(cfg$memos, function(m) c(m$scope$iso3, m$scope$members, m$compare %||% cfg$compare_default))))
memo_isos <- setdiff(unique(c(memo_isos, unlist(cfg$compare_default))), "EUU")
trusted <- unique(cells$iso3[cells$tier %in% c("core", "partner")])
fact_isos <- unique(c(memo_isos, trusted, "CHN"))

step("details and layers for ", length(memo_isos), " economies")
pdir <- file.path(data_dir, "posture")
details <- list(); layers <- list()
for (i in memo_isos) {
  f <- list.files(pdir, pattern = sprintf("^posture-detail-%s\\.[0-9a-f]{8}\\.json$", i), full.names = TRUE)
  if (length(f) != 1) next
  d <- read_json(f)
  details[[i]] <- erm_detail(d)
  layers[[i]] <- erm_layers(d, core)
}
details <- do.call(rbind, details)
layers <- do.call(rbind, layers)

items_all <- unique(summ$item)
obs_vars <- c("manufacturing.share_now", "manufacturing.share_2030", "manufacturing.capacity_now", "investment.annual",
              "trade.atlas_share", "production.ev_region", "consumption.ev_sales", "consumption.ev_sales_share",
              "investment.power_additions", "production.mining", "production.refining", "production.mine_usgs",
              "resources.mineral_reserves", "production.uranium", "manufacturing.share_etp", "technology.trl", "prices.yoy",
              "prices.vol_5y", "prices.latest", "consumption.self_sufficiency", "consumption.balance")
obs <- erm_sector_obs(smeta, sfacts, vars = obs_vars)
techs_all <- unlist(core$meta$techs)

step("facts")
mineral_demand <- as.data.frame(smeta$dims$mineral_demand)
mineral_demand$mineral <- as.data.frame(smeta$dims$items)$slug[mineral_demand$mineral + 1L]
nodes <- erm_aib_nodes(aib)
roles <- erm_compact_roles(aib)
facts <- rbind(
  erm_facts_cells(cells, fact_isos, meta_info$year_label),
  erm_facts_detail(details, names_map, meta_info$year_label),
  erm_facts_layers(layers, meta_info$year_label),
  erm_facts_division(division, names_map, meta_info$year_label),
  erm_facts_counts(cells, techs_all, meta_info$year_label),
  erm_facts_summary(summ, items_all, names_map, src_of_var, unit_of_var),
  erm_facts_obs(obs, names_map, src_of_var, unit_kind, isos = c(fact_isos, "EUU")),
  erm_facts_aib(nodes, roles, names_map, meta_info$year_label),
  erm_facts_minerals(mineral_demand, unique(mineral_demand$mineral)),
  erm_fact("x.posture_commit", NA, core$git_commit, "", "", "posture", "classification"),
  erm_fact("x.data_release", NA, meta_info$explorer_release, "", "", "posture", "classification"),
  erm_fact("x.posture_date", NA, format(as.Date(substr(core$created, 1, 10)), "%d %B %Y"), "", "", "posture", "classification"),
  erm_fact("x.aib_date", NA, format(as.Date(substr(aib$meta$created, 1, 10)), "%d %B %Y"), "", "", "aib", "model")
)
facts <- facts[!is.na(facts$display) & nzchar(facts$display), , drop = FALSE]
dup <- duplicated(facts$key)
if (any(dup)) {
  step("dropping ", sum(dup), " duplicate keys (first kept), e.g. ", paste(utils::head(facts$key[dup], 3), collapse = ", "))
  facts <- facts[!dup, , drop = FALSE]
}
if (arg_flag("--facts") || !file.exists(file.path(out_dir, "facts.csv"))) {
  utils::write.csv(facts, file.path(out_dir, "facts.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  utils::write.csv(erm_sources, file.path(out_dir, "sources.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  step(sprintf("%s facts written to %s", format(nrow(facts), big.mark = ","), file.path(out_dir, "facts.csv")))
}

ctx <- list(cfg = cfg, brief_cfg = brief_cfg, cells = cells, details = details, layers = layers, division = division,
            summ = summ, obs = obs, nodes = nodes, roles = roles, names_map = names_map, vars = vars, sources = erm_sources,
            mineral_demand = mineral_demand, meta = meta_info, core = core, robust = robust,
            src_of_var = as.list(src_of_var), short_names = sub("^the ", "", names_map))

if (arg_flag("--facts")) quit(save = "no", status = 0)

# ---- Render ----------------------------------------------------------------------------------------------
edge <- if (arg_flag("--lint")) NA_character_ else country_memo_edge(args)
python <- if (arg_flag("--lint")) NA_character_ else country_memo_python(args)
reviewers_path <- abs_path(arg_value("--reviewers", "qc/private/expert_review_reviewers.yml"))
reviewers <- if (file.exists(reviewers_path)) yaml::read_yaml(reviewers_path) else NULL
results <- list()
for (id in ids) {
  m <- Filter(function(x) identical(x$id, id), cfg$memos)
  if (!length(m)) stop("unknown memo id ", id)
  src <- file.path(doc_dir, "src", paste0(id, ".md"))
  if (!file.exists(src)) { step(id, ": no source yet (", src, ")"); next }
  step(id, ": ", m[[1]]$title)
  results[[id]] <- erm_build_memo(m[[1]], src, facts, ctx, out_dir, doc_dir, edge, python, lint_only = arg_flag("--lint"),
                                  reviewer = reviewers$memos[[id]])
}
if (length(results)) {
  # one manifest row per memo, written next to it; the combined manifest is assembled from all of them
  for (r in results) utils::write.csv(r$manifest, file.path(out_dir, r$manifest$id, paste0(r$manifest$id, ".manifest.csv")), row.names = FALSE, fileEncoding = "UTF-8")
  rows <- list.files(out_dir, pattern = "^[SC][0-9]{2}\\.manifest\\.csv$", recursive = TRUE, full.names = TRUE)
  man <- do.call(rbind, lapply(rows, utils::read.csv, stringsAsFactors = FALSE))
  man <- man[order(man$id), ]
  if (!arg_flag("--no-manifest")) utils::write.csv(man, file.path(out_dir, "manifest.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  if (!is.null(reviewers)) erm_write_outreach(cfg, reviewers, man, file.path(out_dir, "outreach_manifest.csv"))
  fails <- vapply(results, function(r) any(r$checks$status == "FAIL"), TRUE)
  step(sprintf("%d memo(s) built; %d with failed checks%s", length(results), sum(fails),
               if (any(fails)) paste0(" (", paste(names(results)[fails], collapse = ", "), ")") else ""))
  if (any(fails)) quit(save = "no", status = 1)
}
