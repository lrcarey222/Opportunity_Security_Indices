# Industrial Capability Space: US granted patents (PatentsView disambiguated bulk tables via the USPTO
# Open Data Portal) -> patent-level scope table, CPC x inventor-country counts, co-classification,
# citation flows and top-assignee counts. Pure transforms live in R/capability_space/cs_patents.R.
#
# Usage (from the repo root):
#   Rscript scripts/capability_space/fetch_patents.R                 # download (cached) + build
#   Rscript scripts/capability_space/fetch_patents.R --stage=download
#   Rscript scripts/capability_space/fetch_patents.R --stage=build [--skip-citations]
#   Rscript scripts/capability_space/fetch_patents.R --stage=scopes   # cached raw only: battery-stage overlay
#     tables (counts_battery_stage_*) + a check that the core scope counts still equal counts_scope_grant_year;
#     writes no other table and no observations (~25 min).
# Needs USPTO_KEY (config/capability_space/module.yml api_keys$uspto). Raw zips are read in place
# by extracting one member at a time to the R session temp dir (outside the repo), reading it in fread
# row chunks and deleting the temp copy.

suppressPackageStartupMessages({
  library(data.table)
})

args <- commandArgs(trailingOnly = TRUE)
stage <- sub("^--stage=", "", c(grep("^--stage=", args, value = TRUE), "--stage=all")[1])
skip_citations <- "--skip-citations" %in% args
if (!stage %in% c("download", "build", "all", "scopes")) stop("Unknown --stage: ", stage)
scopes_only <- stage == "scopes"

root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  start <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]), mustWork = FALSE)) else getwd()
  d <- normalizePath(start, winslash = "/", mustWork = FALSE)
  while (dirname(d) != d && !file.exists(file.path(d, "scripts", "utils", "capability_space_io.R"))) d <- dirname(d)
  d
})
source(file.path(root, "scripts", "utils", "capability_space_io.R"))
cfg <- cs_config(cs_find_root(root))
cs_source_engine(cfg$root)

SOURCE_ID <- "uspto_patentsview"
PRODUCT <- "PVGPATDIS"
ODP_BASE <- "https://api.uspto.gov/api/v1/datasets/products"
FILES <- c("data_dictionary_PVGPATDIS.xlsx", "g_cpc_title.tsv.zip", "g_location_disambiguated.tsv.zip",
           "g_application.tsv.zip", "g_patent.tsv.zip", "g_cpc_current.tsv.zip",
           "g_assignee_disambiguated.tsv.zip", "g_inventor_disambiguated.tsv.zip",
           "g_us_patent_citation.tsv.zip")

# Reuse the newest existing vintage folder (the raw files are ~4 GB; a vintage is a retrieval, not a run)
# unless OPSI_CS_VINTAGE is set.
vintage <- local({
  v <- Sys.getenv("OPSI_CS_VINTAGE", "")
  if (nzchar(v)) return(v)
  ex <- list.dirs(cs_path(cfg, "raw", SOURCE_ID), full.names = FALSE, recursive = FALSE)
  ex <- sort(ex[grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", ex)])
  if (length(ex)) tail(ex, 1) else cs_vintage()
})
raw_dir <- cs_raw_dir(cfg, SOURCE_ID, vintage)

# --- download -------------------------------------------------------------------------------------------
download_all <- function() {
  key <- cs_key(cfg, "uspto")
  hdr <- c(`X-API-KEY` = key)
  meta <- cs_download(cfg, SOURCE_ID, file.path(ODP_BASE, PRODUCT), "odp_product_PVGPATDIS.json",
                      vintage = vintage, headers = hdr)
  if (is.na(meta)) stop("ODP product metadata request failed (see acquisition log).")
  fb <- jsonlite::fromJSON(meta)$bulkDataProductBag$productFileBag$fileDataBag[[1]]
  for (f in FILES) {
    uri <- fb$fileDownloadURI[fb$fileName == f]
    if (!length(uri)) { cs_log(cfg, SOURCE_ID, paste("not listed in ODP product:", f)); next }
    t0 <- Sys.time()
    p <- cs_download(cfg, SOURCE_ID, uri, f, vintage = vintage, headers = hdr)
    exp_size <- fb$fileSize[fb$fileName == f]
    if (!is.na(p) && file.size(p) != exp_size)
      cs_log(cfg, SOURCE_ID, sprintf("size mismatch %s: %s vs listed %s", f, file.size(p), exp_size))
    cs_log(cfg, SOURCE_ID, sprintf("%s: %s (%.0f s)", f, if (is.na(p)) "FAILED" else "ok",
                                   as.numeric(difftime(Sys.time(), t0, units = "secs"))))
  }
}

if (stage %in% c("download", "all")) {
  op <- options(timeout = 7200)
  cfg$http$timeout_seconds <- 7200
  download_all()
  options(op)
}
if (stage == "download") quit(save = "no")

# --- build ------------------------------------------------------------------------------------------------
t_start <- Sys.time()
say <- function(...) cs_log(cfg, SOURCE_ID, sprintf("[%.1f min] %s", as.numeric(difftime(Sys.time(), t_start, units = "mins")), paste0(...)))
zip_path <- function(f) { p <- file.path(raw_dir, f); if (!file.exists(p)) stop("Missing raw file ", f, " (run --stage=download)"); p }
extraction_date <- format(Sys.Date(), "%Y-%m-%d")
conc_dir <- cs_path(cfg, "concordances")

# Stream a zipped TSV in row chunks (bounded memory). `fun(dt)` gets each chunk with the selected columns
# as character. R's unz() cannot open these archives ('seek not enabled') and pipes are very slow on
# Windows, so the member is extracted to a session temp directory (outside the repo), read with
# data.table::fread in skip/nrows chunks and deleted straight after. The raw zip in data/raw is never modified.
stream_tsv <- function(zipfile, select, fun, chunk = 5e6) {
  member <- sub("\\.zip$", "", basename(zipfile))
  tmp <- file.path(tempdir(), "cs_patents_unzip"); dir.create(tmp, showWarnings = FALSE)
  uz <- Sys.which("unzip")
  if (nzchar(uz)) {
    rc <- system2(uz, c("-o", "-q", shQuote(zipfile), shQuote(member), "-d", shQuote(tmp)))
    if (rc != 0) stop("unzip failed for ", basename(zipfile))
  } else {
    utils::unzip(zipfile, files = member, exdir = tmp, overwrite = TRUE)
  }
  path <- file.path(tmp, member)
  on.exit(unlink(path))
  header <- names(data.table::fread(path, sep = "\t", nrows = 0))
  idx <- match(select, header)
  if (anyNA(idx)) stop("Columns not found in ", member, ": ", paste(select[is.na(idx)], collapse = ", "))
  n <- 0
  repeat {
    dt <- data.table::fread(path, sep = "\t", skip = n + 1, nrows = chunk, header = FALSE, select = idx,
                            colClasses = list(character = idx), quote = "\"", na.strings = c("", "NULL"),
                            fill = TRUE, showProgress = FALSE, encoding = "UTF-8")
    if (!nrow(dt)) break
    data.table::setnames(dt, select[order(idx)])
    fun(dt)
    n <- n + nrow(dt)
    if (nrow(dt) < chunk) break
    rm(dt); invisible(gc())
  }
  n
}

scope_all <- data.table::fread(file.path(conc_dir, "patents_cpc_scope.csv"), na.strings = "")
# Core scopes: longest-prefix partition per layer. Battery supply-chain stage overlay (scope_set battery_stage,
# BSC-S1..S8): matched separately, scopes may overlap, never alters core results and never enters a layer.
scope <- data.table::copy(cs_patents_scope_set(scope_all, "core"))
bsc <- cs_patents_scope_set(scope_all, "battery_stage")
# Scope layers of the core set (auto rows; GRD- rows = grid pilot): longest-prefix matching runs within each layer, so a CPC
# row can carry one scope id per layer and overlapping rows across layers never steal codes from each other.
scope[, layer := cs_patents_scope_layer(scope_id)]
scope_issues <- cs_patents_scope_check(scope, scope$layer)
if (nrow(scope_issues)) stop("patents_cpc_scope.csv: ", paste(scope_issues$check, scope_issues$detail, collapse = "; "))
# Scope sets for the patent-level tables, from the technology specs (networks.yml D$patent_scope). Tables without a
# suffix hold the auto layer only; <table><suffix> holds a wider set (e.g. _auto_grid for the grid pilot).
scope_sets <- cs_patents_scope_sets(lapply(names(cfg$technologies), function(t) cs_tech_spec(cfg, t, "networks")$D$patent_scope),
                                    unique(scope$layer))
iso <- data.table::fread(file.path(conc_dir, "patents_iso2_iso3.csv"), na.strings = "", keepLeadingZeros = TRUE)
firms <- data.table::fread(file.path(conc_dir, "patents_firm_groups.csv"), na.strings = "")

# 1. Patents (utility, not withdrawn) and filing dates -------------------------------------------------
pat <- list()
stream_tsv(zip_path("g_patent.tsv.zip"), c("patent_id", "patent_type", "patent_date", "withdrawn"), function(d) {
  d <- d[patent_type == "utility" & (is.na(withdrawn) | withdrawn == "0")]
  pat[[length(pat) + 1]] <<- data.table::data.table(patent_id = cs_patents_numeric_id(d$patent_id),
                                                    grant_date = d$patent_date)
})
pat <- data.table::rbindlist(pat)[!is.na(patent_id)]
pat[, grant_year := cs_patents_year(grant_date)]
data.table::setkey(pat, patent_id)
say("utility patents: ", nrow(pat), "; grant dates ", min(pat$grant_date), " to ", max(pat$grant_date))

app <- list()
stream_tsv(zip_path("g_application.tsv.zip"), c("patent_id", "filing_date"), function(d) {
  app[[length(app) + 1]] <<- data.table::data.table(patent_id = cs_patents_numeric_id(d$patent_id), filing_date = d$filing_date)
})
app <- unique(data.table::rbindlist(app)[!is.na(patent_id)], by = "patent_id")
pat[app, filing_date := i.filing_date, on = "patent_id"]
pat[, filing_year := cs_patents_year(filing_date, min_year = 1900L)]
rm(app); invisible(gc())
max_grant_year <- max(pat$grant_year, na.rm = TRUE)
# A grant year is complete only if grants run to late December.
last_full_grant_year <- if (max(pat$grant_date) >= sprintf("%d-12-20", max_grant_year)) max_grant_year else max_grant_year - 1L
say("filing dates matched: ", sum(!is.na(pat$filing_year)), "; last complete grant year ", last_full_grant_year)

# 2. CPC current: all subclasses of every utility patent + in-scope CPC rows ------------------------------
sub_l <- list(); scope_l <- list(); bsc_l <- list()
scope_first3 <- unique(substr(scope$cpc_prefix, 1, 3))
bsc_sub <- unique(substr(bsc$cpc_prefix, 1, 4))
stream_tsv(zip_path("g_cpc_current.tsv.zip"), c("patent_id", "cpc_sequence", "cpc_subclass", "cpc_group", "cpc_type"), function(d) {
  pid <- cs_patents_numeric_id(d$patent_id)
  keep <- !is.na(pid) & !is.na(d$cpc_group)
  d <- d[keep]; pid <- pid[keep]
  if (!scopes_only) sub_l[[length(sub_l) + 1]] <<- unique(data.table::data.table(patent_id = pid, code = d$cpc_subclass))
  cb <- which(substr(d$cpc_group, 1, 4) %in% bsc_sub)
  if (length(cb)) {
    m <- cs_patents_scope_match_all(d$cpc_group[cb], bsc)
    if (nrow(m)) bsc_l[[length(bsc_l) + 1]] <<- unique(data.table::data.table(patent_id = pid[cb][m$row], scope_id = m$scope_id))
  }
  cand <- which(substr(d$cpc_group, 1, 3) %in% scope_first3)
  m <- cs_patents_scope_match_layered(d$cpc_group[cand], scope, scope$layer)
  hit <- cand[m$row]
  scope_l[[length(scope_l) + 1]] <<- data.table::data.table(patent_id = pid[hit], cpc_group = d$cpc_group[hit],
    scope_id = m$scope_id, cpc_type = d$cpc_type[hit], cpc_sequence = as.integer(d$cpc_sequence[hit]))
})
if (!scopes_only) {
  sub_all <- unique(data.table::rbindlist(sub_l))
  sub_all <- sub_all[patent_id %in% pat$patent_id]
}
rm(sub_l)
bsc_hits <- unique(data.table::rbindlist(bsc_l))
if (nrow(bsc_hits)) bsc_hits <- bsc_hits[patent_id %in% pat$patent_id]
rm(bsc_l)
sc <- data.table::rbindlist(scope_l)[patent_id %in% pat$patent_id]; rm(scope_l); invisible(gc())
sc <- merge(sc, scope[, .(scope_id, domain, innovation_type_hint, vehicle_specific, layer)], by = "scope_id")
in_scope <- sort(unique(sc$patent_id))   # any layer
set_rows <- function(st) sc[layer %in% st$layers]
set_ids <- lapply(scope_sets, function(st) sort(unique(set_rows(st)$patent_id)))
say(if (!scopes_only) paste0("CPC subclass pairs: ", nrow(sub_all), "; ") else "", "in-scope CPC rows ", nrow(sc), " on ",
    length(in_scope), " patents; by scope set: ",
    paste0(vapply(scope_sets, function(st) paste(st$layers, collapse = "+"), ""), " ", lengths(set_ids), collapse = ", "),
    "; battery-stage overlay patent x scope pairs ", nrow(bsc_hits), " on ", data.table::uniqueN(bsc_hits$patent_id), " patents")

# 3. Inventor countries ----------------------------------------------------------------------------------
loc <- local({
  l <- list()
  stream_tsv(zip_path("g_location_disambiguated.tsv.zip"), c("location_id", "disambig_country"), function(d) l[[length(l) + 1]] <<- d)
  l <- data.table::rbindlist(l)
  l[, iso3 := cs_patents_iso3(disambig_country, iso)]
  l
})
inv <- list()
stream_tsv(zip_path("g_inventor_disambiguated.tsv.zip"), c("patent_id", "location_id"), function(d) {
  pid <- cs_patents_numeric_id(d$patent_id)
  ok <- !is.na(pid)
  inv[[length(inv) + 1]] <<- data.table::data.table(patent_id = pid[ok], country = loc$iso3[match(d$location_id[ok], loc$location_id)])
})
inv <- data.table::rbindlist(inv)[patent_id %in% pat$patent_id]
inv[is.na(country), country := "XXX"]
shares <- cs_patents_inventor_shares(inv)
say("inventor rows: ", nrow(inv), "; share of inventors with unknown country ", round(mean(inv$country == "XXX"), 4))
if (!scopes_only)
  inv_summary <- inv[, .(n_inventors = .N, inventor_countries = paste(sort(unique(country)), collapse = ";")), by = patent_id]
rm(inv); invisible(gc())

# 4. Counts ---------------------------------------------------------------------------------------------
yrs_grant <- pat[, .(patent_id, year = grant_year)]
yrs_filing <- pat[, .(patent_id, year = filing_year)]

# 4a. Battery supply-chain stage overlay: counts by overlay scope and by stage (a patent counts once per scope
# and once per stage it touches; BSC-ANY = any overlay scope), grant and filing year, plus a patent-level list.
write_battery_stage <- function() {
  if (!nrow(bsc_hits)) { say("battery-stage overlay: no CPC rows matched; tables not written"); return(invisible()) }
  meta <- bsc[, .(code = scope_id, stage_id, stage, cpc_prefix, prefix_level, cpc_range_end, label, confidence)]
  ps <- unique(bsc_hits[, .(patent_id, code = scope_id)])
  pst <- unique(merge(ps, meta[, .(code, stage_id)], by = "code")[, .(patent_id, code = stage_id)])
  pst <- rbind(pst, unique(pst[, .(patent_id, code = "BSC-ANY")]))
  st_lab <- rbind(unique(meta[, .(code = stage_id, stage)]), data.table::data.table(code = "BSC-ANY", stage = "any_battery_stage_scope"))
  cnt_bs_g <- cs_patents_count_by(ps, yrs_grant, shares)
  cnt_st_g <- cs_patents_count_by(pst, yrs_grant, shares)
  cnt_st_f <- cs_patents_count_by(pst, yrs_filing, shares)
  cs_write_normalized(cfg, merge(cnt_bs_g, meta, by = "code"), SOURCE_ID, "counts_battery_stage_scope_grant_year")
  cs_write_normalized(cfg, merge(cnt_st_g, st_lab, by = "code"), SOURCE_ID, "counts_battery_stage_grant_year")
  cs_write_normalized(cfg, merge(cnt_st_f, st_lab, by = "code"), SOURCE_ID, "counts_battery_stage_filing_year")
  bp <- merge(ps[, .(scope_ids = paste(sort(unique(code)), collapse = ";")), by = patent_id],
              pst[code != "BSC-ANY", .(stage_ids = paste(sort(unique(code)), collapse = ";")), by = patent_id], by = "patent_id")
  bp <- merge(bp, pat[, .(patent_id, grant_date, grant_year, filing_year)], by = "patent_id")
  cs_write_normalized(cfg, bp[order(patent_id)], SOURCE_ID, "battery_stage_patents")
  say("battery-stage overlay: ", nrow(bp), " patents; ", data.table::uniqueN(ps$code), " of ", nrow(bsc), " scopes matched; ",
      "patents per stage (all years) ", paste(pst[, .N, by = code][order(code), paste0(code, "=", N)], collapse = ", "))
}
write_battery_stage()

if (scopes_only) {
  # Check that the overlay left the core scope counts unchanged (compares with the table of the last full build).
  cnt_scope_g <- cs_patents_count_by(unique(sc[, .(patent_id, code = scope_id)]), yrs_grant, shares)
  f_old <- cs_path(cfg, "normalized", SOURCE_ID, "counts_scope_grant_year.csv.gz")
  if (file.exists(f_old)) {
    old <- data.table::fread(f_old, select = c("code", "year", "country", "whole", "frac"), na.strings = "", keepLeadingZeros = TRUE)
    cmp <- merge(old, cnt_scope_g, by = c("code", "year", "country"), all = TRUE, suffixes = c("_old", "_new"))
    n_diff <- cmp[is.na(whole_old) | is.na(whole_new) | whole_old != whole_new | abs(frac_old - frac_new) > 1e-6, .N]
    say("core scope counts vs existing counts_scope_grant_year: ", nrow(cmp), " cells, ", n_diff, " differ")
  } else say("core scope check skipped: no existing counts_scope_grant_year")
  say("done (stage=scopes)")
  quit(save = "no")
}

cnt_total_g <- cs_patents_count_by(pat[, .(patent_id, code = "ALL")], yrs_grant, shares)
cnt_total_f <- cs_patents_count_by(pat[, .(patent_id, code = "ALL")], yrs_filing, shares)
cnt_sub_g <- cs_patents_count_by(sub_all, yrs_grant, shares)
cnt_sub_f <- cs_patents_count_by(sub_all, yrs_filing, shares)
mg <- unique(sc[, .(patent_id, code = cs_patents_main_group(cpc_group))])
cnt_mg_g <- cs_patents_count_by(mg, yrs_grant, shares)
cnt_scope_g <- cs_patents_count_by(unique(sc[, .(patent_id, code = scope_id)]), yrs_grant, shares)
cnt_dom_g <- cs_patents_count_by(unique(sc[, .(patent_id, code = domain)]), yrs_grant, shares)
cnt_dom_f <- cs_patents_count_by(unique(sc[, .(patent_id, code = domain)]), yrs_filing, shares)
say("counts built: subclass x grant year x country rows ", nrow(cnt_sub_g))

cs_write_normalized(cfg, cnt_total_g, SOURCE_ID, "counts_total_grant_year")
cs_write_normalized(cfg, cnt_total_f, SOURCE_ID, "counts_total_filing_year")
cs_write_normalized(cfg, cnt_sub_g, SOURCE_ID, "counts_subclass_grant_year")
cs_write_normalized(cfg, cnt_sub_f, SOURCE_ID, "counts_subclass_filing_year")
cs_write_normalized(cfg, cnt_mg_g, SOURCE_ID, "counts_main_group_grant_year_in_scope")
cs_write_normalized(cfg, merge(cnt_scope_g, scope[, .(code = scope_id, cpc_prefix, label, domain)], by = "code"),
                    SOURCE_ID, "counts_scope_grant_year")
cs_write_normalized(cfg, cnt_dom_g, SOURCE_ID, "counts_domain_grant_year")
cs_write_normalized(cfg, cnt_dom_f, SOURCE_ID, "counts_domain_filing_year")

# 5. Co-classification over the patents of each scope set (all their subclasses), by 5-year grant period -----
for (i in seq_along(scope_sets)) {
  ids <- set_ids[[i]]
  cooc <- cs_patents_cooccurrence(sub_all[patent_id %in% ids],
                                  pat[patent_id %in% ids, .(patent_id, period = cs_patents_period5(grant_year))])
  cs_write_normalized(cfg, cooc, SOURCE_ID, paste0("cooccurrence_subclass_period5_in_scope", scope_sets[[i]]$suffix))
  say("co-classification pairs", scope_sets[[i]]$suffix, ": ", nrow(cooc))
  rm(cooc); invisible(gc())
}

# 6. Assignees of in-scope patents ------------------------------------------------------------------------
asg <- list()
stream_tsv(zip_path("g_assignee_disambiguated.tsv.zip"),
           c("patent_id", "assignee_sequence", "assignee_id", "disambig_assignee_individual_name_first",
             "disambig_assignee_individual_name_last", "disambig_assignee_organization", "assignee_type", "location_id"),
           function(d) {
  pid <- cs_patents_numeric_id(d$patent_id)
  ok <- !is.na(pid) & pid %in% in_scope
  d <- d[ok]
  d[, patent_id := pid[ok]]
  asg[[length(asg) + 1]] <<- d
})
asg <- data.table::rbindlist(asg)
asg[, assignee_country := loc$iso3[match(location_id, loc$location_id)]]
asg[, assignee_type_label := cs_patents_assignee_type(assignee_type)]
asg[, assignee_name := data.table::fifelse(!is.na(disambig_assignee_organization), disambig_assignee_organization,
      trimws(paste(disambig_assignee_individual_name_first, disambig_assignee_individual_name_last)))]
asg[, firm_group := cs_patents_firm_group(disambig_assignee_organization, firms)]
asg[, assignee_sequence := as.integer(assignee_sequence)]
asg_all <- asg

# Tables per scope set. Only the set's own scope rows, patents and assignee rows are used, so a set's tables
# (including modal assignee countries) do not move when another layer is added.
for (i in seq_along(scope_sets)) {
  sx <- scope_sets[[i]]$suffix; ids <- set_ids[[i]]
  scs <- set_rows(scope_sets[[i]])
  asg <- asg_all[patent_id %in% ids]
  first_asg <- unique(asg[order(patent_id, assignee_sequence)], by = "patent_id")[,
    .(patent_id, assignee_id, assignee_name, assignee_type_label, assignee_country, firm_group)]

  # Patent-level in-scope table
  pl <- scs[, .(scope_ids = paste(sort(unique(scope_id)), collapse = ";"),
                domains = paste(sort(unique(domain)), collapse = ";"),
                scope_layers = paste(sort(unique(layer)), collapse = ";"),
                innovation_type_hints = paste(sort(unique(innovation_type_hint)), collapse = ";"),
                scope_cpc_groups = paste(sort(unique(cpc_group)), collapse = ";"),
                scope_inventional = any(cpc_type == "inventional"),
                scope_first_listed = any(cpc_sequence == 0L)), by = patent_id]
  pl <- merge(pl, pat, by = "patent_id")
  pl <- merge(pl, sub_all[patent_id %in% ids, .(cpc_subclasses = paste(sort(unique(code)), collapse = ";")), by = patent_id],
              by = "patent_id", all.x = TRUE)
  pl <- merge(pl, inv_summary, by = "patent_id", all.x = TRUE)
  pl <- merge(pl, first_asg, by = "patent_id", all.x = TRUE)
  pl[, n_assignees := asg[, .N, by = patent_id][match(pl$patent_id, patent_id), N]]
  pl[, innovation_type_hint_basis := "inferred"]
  cs_write_normalized(cfg, pl, SOURCE_ID, paste0("patents_in_scope", sx))
  say("patent-level in-scope table", sx, ": ", nrow(pl))
  rm(pl, first_asg); invisible(gc())

  # Firm-level country = the assignee's modal location (per-patent locations carry geocoding errors).
  asg[, assignee_country_modal := cs_patents_modal_country(assignee_id, assignee_country)]
  if (!nzchar(sx)) {
    # Top assignees in vehicle CPCs (vehicle_specific == yes or battery domain), whole counts by grant year
    veh_pat <- unique(scs[vehicle_specific == "yes" | domain == "battery", .(patent_id, domain)])
    va <- merge(unique(asg[, .(patent_id, assignee_id, assignee_name, assignee_type_label, assignee_country = assignee_country_modal, firm_group)]),
                veh_pat, by = "patent_id", allow.cartesian = TRUE)
    va <- merge(va, pat[, .(patent_id, grant_year)], by = "patent_id")
    top <- unique(va[, .(patent_id, assignee_id)])[, .N, by = assignee_id][order(-N)][1:min(.N, 60)]
    top_by_year <- va[assignee_id %in% top$assignee_id, .(n_patents = data.table::uniqueN(patent_id)),
                      by = .(assignee_id, assignee_name, assignee_type_label, assignee_country, firm_group, domain, grant_year)]
    top_by_year <- merge(top_by_year, top[, .(assignee_id, total_vehicle_battery_patents = N)], by = "assignee_id")
    cs_write_normalized(cfg, top_by_year[order(-total_vehicle_battery_patents, domain, grant_year)], SOURCE_ID,
                        "top_assignees_vehicle_battery_by_year")
    rm(va)
  }
  fg_all <- merge(unique(asg[!is.na(firm_group), .(patent_id, firm_group)]), unique(scs[, .(patent_id, domain)]), by = "patent_id",
                  allow.cartesian = TRUE)
  fg_all <- merge(fg_all, pat[, .(patent_id, grant_year)], by = "patent_id")
  fg_year <- fg_all[, .(n_patents = data.table::uniqueN(patent_id)), by = .(firm_group, domain, grant_year)]
  fg_year <- rbind(fg_year, fg_all[, .(domain = "ALL_IN_SCOPE", n_patents = data.table::uniqueN(patent_id)), by = .(firm_group, grant_year)])
  cs_write_normalized(cfg, fg_year[order(firm_group, domain, grant_year)], SOURCE_ID, paste0("firm_groups_by_domain_year", sx))
  fg_names <- asg[!is.na(firm_group), .(n_patents = data.table::uniqueN(patent_id)), by = .(firm_group, assignee_name, assignee_country)]
  cs_write_normalized(cfg, fg_names[order(firm_group, -n_patents)], SOURCE_ID, paste0("firm_groups_matched_names", sx))
  rm(asg, scs, fg_all); invisible(gc())
}
rm(asg_all); invisible(gc())
say("assignee tables written")

# 7. Citations made by in-scope patents -> subclass x subclass flows --------------------------------------
if (!skip_citations) {
  cit <- list()
  stream_tsv(zip_path("g_us_patent_citation.tsv.zip"), c("patent_id", "citation_patent_id"), function(d) {
    citing <- cs_patents_numeric_id(d$patent_id)
    ok <- !is.na(citing) & citing %in% in_scope
    cit[[length(cit) + 1]] <<- data.table::data.table(citing = citing[ok], cited = cs_patents_numeric_id(d$citation_patent_id[ok]),
                                                      cited_raw_numeric = grepl("^[0-9]+$", d$citation_patent_id[ok]))
  }, chunk = 3e6)
  cit <- data.table::rbindlist(cit)
  say("citations made by in-scope patents: ", nrow(cit), " (cited id non-utility: ", sum(!cit$cited_raw_numeric), ")")
  cit <- cit[!is.na(cited)]
  cited_codes <- sub_all[patent_id %in% unique(cit$cited)]
  cit[, cited_raw_numeric := NULL]
  cit[, period := cs_patents_period5(pat$grant_year[match(citing, pat$patent_id)])]
  for (i in seq_along(scope_sets)) {
    sx <- scope_sets[[i]]$suffix
    citing_codes <- unique(set_rows(scope_sets[[i]])[, .(patent_id, code = cs_patents_subclass(cpc_group))])
    citing_ids <- unique(cit$citing); citing_ids <- citing_ids[citing_ids %in% set_ids[[i]]]
    # Process in blocks of citing patents to bound the size of the code x code expansion.
    blocks <- split(citing_ids, cut(seq_along(citing_ids), 25, labels = FALSE))
    flows_p <- data.table::rbindlist(lapply(blocks, function(b) {
      cs_patents_citation_flows(cit[citing %in% b], citing_codes[patent_id %in% b], cited_codes, by = "period")
    }))
    flows_p <- flows_p[, .(whole = sum(whole), frac = sum(frac)), by = .(period, code_citing, code_cited)]
    flows_all <- flows_p[, .(period = "all", whole = sum(whole), frac = sum(frac)), by = .(code_citing, code_cited)]
    flows <- rbind(flows_all, flows_p[!is.na(period)], use.names = TRUE)
    flows[, cited_in_scope_subclass := code_cited %in% citing_codes$code]
    cs_write_normalized(cfg, flows, SOURCE_ID, paste0("citation_flows_subclass_in_scope", sx))
    say("citation flow rows", sx, ": ", nrow(flows))
    rm(flows, flows_p, flows_all, blocks, citing_codes); invisible(gc())
  }
  rm(cit); invisible(gc())
}

# 8. Observations -------------------------------------------------------------------------------------------
series <- "PatentsView PVGPATDIS (ODP release 2026-03-12): g_patent, g_application, g_cpc_current, g_inventor_disambiguated, g_location_disambiguated"
mk <- function(cnt, measure, ind, filing = FALSE) {
  o <- cs_patents_counts_to_obs(cnt, measure, ind, series)
  if (filing) {
    trunc <- as.integer(o$period) > max_grant_year - 4L
    o$quality_flag[trunc] <- "caution"
    o$quality_note[trunc] <- paste0(ifelse(is.na(o$quality_note[trunc]), "", paste0(o$quality_note[trunc], "; ")),
      "Filing year near the data end: applications still pending are not yet granted (truncation)")
  }
  partial <- as.integer(o$period) > last_full_grant_year
  if (!filing && any(partial)) { o$quality_flag[partial] <- "caution"; o$quality_note[partial] <- "Partial grant year" }
  o
}
obs <- data.table::rbindlist(list(
  mk(cnt_total_g, "whole", "uspto_pv.grants_whole"),
  mk(cnt_total_g, "frac", "uspto_pv.grants_frac"),
  mk(cnt_sub_g, "whole", "uspto_pv.grants_whole"),
  mk(cnt_sub_g, "frac", "uspto_pv.grants_frac"),
  mk(cnt_mg_g, "whole", "uspto_pv.grants_whole"),
  mk(cnt_mg_g, "frac", "uspto_pv.grants_frac"),
  mk(cnt_total_f, "frac", "uspto_pv.grants_by_filing_year_frac", filing = TRUE),
  mk(cnt_sub_f, "frac", "uspto_pv.grants_by_filing_year_frac", filing = TRUE)
))
obs <- obs[!is.na(value)]
obs <- cs_make_observations(obs, defaults = list(source_id = SOURCE_ID, vintage = vintage, extraction_date = extraction_date,
                                                 classification_version = "CPC current (PatentsView 2026-03 release)",
                                                 evidence_type = "derived"))
obs$evidence_type[obs$indicator_id == "uspto_pv.grants_whole"] <- "observed"
cs_write_observations(cfg, obs, SOURCE_ID)

# 9. Validation ------------------------------------------------------------------------------------------------
ind <- data.table::rbindlist(lapply(yaml::read_yaml(file.path(cs_path(cfg, "sources"), paste0(SOURCE_ID, ".yml")))$indicators,
                                    function(i) data.frame(indicator_id = i$indicator_id)))
iss <- rbind(cs_validate_table(obs, "observations", cfg$schema, cfg$vocab), cs_check_observations(obs, ind))
dq <- cs_path(cfg, "qa"); dir.create(dq, recursive = TRUE, showWarnings = FALSE)
readr::write_csv(iss, file.path(dq, paste0(SOURCE_ID, "_validation.csv")))
say("validation issues: ", nrow(iss), if (nrow(iss)) paste0(" -> ", paste(iss$check, iss$detail, collapse = " | ")) else "")

# Spot checks (log only)
sc23 <- cnt_total_g[year == 2023, sum(frac)]
h01m23 <- cnt_sub_g[year == 2023 & code == "H01M", sum(frac)]
say("spot: utility grants 2023 = ", round(sc23), "; with CPC H01M 2023 = ", round(h01m23),
    "; US-inventor fractional 2023 = ", round(cnt_total_g[year == 2023 & country == "USA", frac]))
h02b <- cnt_sub_g[code == "H02B" & year %between% c(2015L, 2024L)]
grd_b <- cnt_scope_g[code == "GRD-H02B" & year %between% c(2015L, 2024L)]
say("spot (grid): H02B 2015-2024 frac world/US = ", round(sum(h02b$frac)), "/", round(sum(h02b[country == "USA", frac])),
    "; GRD-H02B = ", round(sum(grd_b$frac)), "/", round(sum(grd_b[country == "USA", frac])))
say("done")
