# Industrial Capability Space diagnostics, Output L (auto spillovers), tests B1 and B2: do other US industries draw on US
# auto patents more than on those of seven comparison fields, and did the fields that drew on them most lose ground when
# US auto R&D fell in 2008-09? Runs the frozen plan docs/capability_space/AUTO_SPILLOVER_TEST_PLAN.md. Definitions the
# plan leaves open are listed at the top of R/capability_space/cs_spillover_knowledge.R, fixed before any result.
#
# Usage (from the repo root):
#   Rscript scripts/capability_space/diag_spillover_knowledge.R [--steps=tables,first_stage,pairs,b1,exposure,b2,read]
#           [--tmp=<scratch dir>] [--cpc=<parquet>] [--force] [--memory=3GB] [--min-free-gb=10]
#
# Reads the Parquet panels of build_patent_panels.R. tables and pairs write intermediate Parquet files to --tmp and are
# skipped when these exist. first_stage writes its file before any second-stage number exists. --cpc is the all-codes
# table build_patent_panels.R leaves in its own --tmp (raw_cpc.parquet: patent_id, cpc_group); only the check
# no_own_field_code needs it, and that check is left out without it.
#
# Outputs: outputs/capability_space/diagnostics/L_auto_spillovers/
#   L4_outside_citations.csv, L4_citation_ratios.csv, L4_who_uses_auto_patents.csv
#   L5_first_stage.csv, L5_exposure.csv, L5_event_study.csv, L5_post_effects.csv, L45_knowledge_reading.csv

args <- commandArgs(trailingOnly = TRUE)
arg <- function(name, default) sub(paste0("^--", name, "="), "", c(grep(paste0("^--", name, "="), args, value = TRUE), paste0("--", name, "=", default))[1])
ALL_STEPS <- c("tables", "first_stage", "pairs", "b1", "exposure", "b2", "read")
steps <- strsplit(arg("steps", paste(ALL_STEPS, collapse = ",")), ",")[[1]]
if (length(bad <- setdiff(steps, ALL_STEPS))) stop("Unknown step: ", paste(bad, collapse = ", "))
force <- "--force" %in% args
min_free <- as.numeric(arg("min-free-gb", "10"))
cpc_file <- arg("cpc", "")

root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  start <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]), mustWork = FALSE)) else getwd()
  d <- normalizePath(start, winslash = "/", mustWork = FALSE)
  while (dirname(d) != d && !file.exists(file.path(d, "scripts", "utils", "capability_space_io.R"))) d <- dirname(d)
  d
})
source(file.path(root, "scripts", "utils", "capability_space_io.R"))
cfg <- cs_config(cs_find_root(root))
for (f in c("cs_patent_fields.R", "cs_spillover_carryover.R", "cs_spillover_knowledge.R")) source(file.path(cfg$root, "R", "capability_space", f))
suppressPackageStartupMessages(library(data.table))
setDTthreads(1); fixest::setFixest_nthreads(1)  # several threads crash R on Windows here

norm <- function(...) cs_path(cfg, "normalized", ...)
panel_dir <- norm("uspto_patentsview", "panels")
L_DIR <- cs_path(cfg, "diagnostics", "L_auto_spillovers")
tmp <- normalizePath(arg("tmp", file.path(tempdir(), "knowledge")), winslash = "/", mustWork = FALSE)
for (d in c(L_DIR, tmp, file.path(tmp, "duck"))) dir.create(d, recursive = TRUE, showWarnings = FALSE)
t0 <- Sys.time()
say <- function(...) message(sprintf("[diag_spillover_knowledge %.1f min] ", as.numeric(difftime(Sys.time(), t0, units = "mins"))), ...)
write_l <- function(df, name) { utils::write.csv(df, file.path(L_DIR, name), row.names = FALSE, na = ""); say("wrote ", name, " (", nrow(df), " rows)") }
read_l <- function(name) { f <- file.path(L_DIR, name); if (!file.exists(f)) stop("Missing ", name, "; run the earlier step."); utils::read.csv(f, stringsAsFactors = FALSE, na.strings = "") }
mid <- function(x) file.path(tmp, paste0(x, ".parquet"))
Z <- stats::qnorm(0.975)

con <- DBI::dbConnect(duckdb::duckdb())
sql <- function(...) invisible(DBI::dbExecute(con, paste0(...)))
ask <- function(...) as.data.table(DBI::dbGetQuery(con, paste0(...)))
q <- function(p) paste0("'", gsub("'", "''", p, fixed = TRUE), "'")
sql("SET memory_limit='", arg("memory", "3GB"), "'")
sql("SET threads=4"); sql("SET preserve_insertion_order=false")
sql("SET temp_directory=", q(file.path(tmp, "duck")))
for (x in c("patents", "inventors", "firms", "citations")) {
  f <- file.path(panel_dir, paste0(x, ".parquet"))
  if (!file.exists(f)) stop("Missing ", basename(f), "; run scripts/capability_space/build_patent_panels.R first.")
  sql("CREATE VIEW ", x, " AS SELECT * FROM read_parquet(", q(f), ")")
}
check_disk <- function(need_gb = 0) {
  o <- tryCatch(system2("df", c("-Pk", shQuote(tmp)), stdout = TRUE), error = function(e) character())
  if (length(o) < 2) stop("Cannot read free disk space (df not found); run from a shell that has it.")
  free <- as.numeric(strsplit(trimws(sub("^.*?\\s([0-9]+\\s+[0-9]+\\s+[0-9]+\\s+[0-9]+%).*$", "\\1", o[2], perl = TRUE)), "\\s+")[[1]][3]) / 1024^2
  if (is.na(free) || free - need_gb < min_free) stop(sprintf("Free disk %.1f GB; the step needs %.1f GB and %.0f GB must stay free.", free, need_gb, min_free))
  say(sprintf("free disk %.1f GB", free))
}
copy_to <- function(query, name, need_gb = 2) {
  dest <- mid(name)
  if (file.exists(dest) && !force) { say(name, ": exists, skipped"); return(invisible()) }
  check_disk(need_gb)
  part <- paste0(dest, ".part"); unlink(part)
  n <- sql("COPY (", query, ") TO ", q(part), " (FORMAT parquet, COMPRESSION zstd)")
  if (file.exists(dest)) unlink(dest)
  if (!file.rename(part, dest)) stop("Cannot rename ", basename(part))
  say(sprintf("%s: %s rows, %.0f MB", name, format(n, big.mark = ","), file.size(dest) / 1024^2))
}
pq <- function(name) { if (!file.exists(mid(name))) stop("Missing ", name, "; run the earlier step."); paste0("read_parquet(", q(mid(name)), ")") }
cpc_titles <- function() {
  z <- rev(sort(Sys.glob(cs_path(cfg, "raw", "uspto_patentsview", "*", "g_cpc_title.tsv.zip"))))[1]
  if (is.na(z)) stop("Missing raw g_cpc_title.tsv.zip (scripts/capability_space/fetch_patents.R).")
  f <- utils::unzip(z, exdir = tmp); on.exit(unlink(f))
  unique(fread(f, select = c("cpc_subclass", "cpc_subclass_title"), showProgress = FALSE), by = "cpc_subclass")
}

# --- 1. Tables ------------------------------------------------------------------------------------------------------
if ("tables" %in% steps) {
  g <- fread(norm("uspto_patentsview", "firm_groups_matched_names.csv.gz"), select = c("firm_group", "assignee_name"), showProgress = FALSE)
  duckdb::duckdb_register(con, "carmaker_names", as.data.frame(g))
  copy_to(cs_sk_sql_orgs("firms", "carmaker_names"), "orgs", 1)
  copy_to(cs_sk_sql_attr("patents", "inventors", "firms", pq("orgs")), "attr", 4)
  copy_to(cs_sk_sql_applications(pq("attr")), "applications", 1)
  if (nzchar(cpc_file)) copy_to(cs_sk_sql_field_mask(paste0("read_parquet(", q(cpc_file), ")")), "field_mask", 3)
}

# --- 2. B2 first stage ------------------------------------------------------------------------------------------------
if ("first_stage" %in% steps) {
  long <- function(cols) ask("SELECT field, side, year, ", cols, " FROM ", pq("applications"), " GROUP BY ALL ORDER BY ALL")
  a <- long("CAST(sum(n) AS DOUBLE) AS n, CAST(sum(n_any_lag) AS DOUBLE) AS n_any_lag, CAST(sum(n_strict) AS DOUBLE) AS n_strict")
  comp <- setdiff(CS_SK_ORIGINS, "autos")
  wide <- function(f, s, col) { d <- a[field %in% f & side == s, list(v = sum(get(col))), by = year][order(year)]; stats::setNames(as.list(d$v), paste0("y", d$year)) }
  block <- function(col, version) {
    r <- cs_sk_first_stage(data.frame(field = a$field, side = a$side, year = a$year, n = a[[col]]))
    if (version != "main") r$role <- "check"
    y <- rbindlist(lapply(r$series, function(s) {
      sd <- if (startsWith(s, "foreign")) "foreign" else "US"
      f <- sub("^(US|foreign) ", "", s); f <- if (grepl("^comparison fields", f)) comp else f
      as.data.table(wide(f, sd, col))
    }))
    cbind(data.frame(measure = "patent applications", version = version, r), y, unit_note = "Granted US patents counted by application year (applications never granted are not in the data); yearly averages; ratio = 2009-11 over 2005-07; relative = US autos ratio over the series ratio")
  }
  pat <- lapply(list(c("n", "main"), c("n_any_lag", "no cap on the grant lag"), c("n_strict", "all inventors US against all inventors foreign")), function(z) block(z[1], z[2]))
  main_rule <- cs_sk_first_stage(data.frame(field = a$field, side = a$side, year = a$year, n = a$n))
  # BEA R&D investment, beside the rule
  b <- fread(cs_path(cfg, "observations", "bea_nipa_rd_investment.csv.gz"), select = c("indicator_id", "classification_code", "period", "value", "quality_note"), showProgress = FALSE)
  b <- b[indicator_id == "bea_rd.rd_investment_current" & period %in% as.character(2000:2017)]
  px <- fread(norm("bls_tfp_detail", "rd_price_index.csv.gz"), showProgress = FALSE)
  b[, `:=`(line = as.integer(sub("^T50605_line", "", classification_code)), year = as.integer(period))]
  b <- merge(b, px[, list(line = line_number, year, price_index)], by = c("line", "year"), all.x = TRUE)
  b[, name := sub("^line '(.*)'$", "\\1", quality_note)]
  mv <- b[grepl("^Motor vehicles", name), unique(line)]
  if (length(mv) != 1) stop("Expected one BEA motor-vehicle line, found ", length(mv))
  bea <- function(real) {
    d <- copy(b); d[, v := if (real) value / price_index * 100 else value]
    r <- d[, list(mean_2005_07 = mean(v[year %in% 2005:2007]), mean_2009_11 = mean(v[year %in% 2009:2011])), by = list(line, name)]
    r[, ratio := mean_2009_11 / mean_2005_07]
    r[, us_autos_relative_to_series := ifelse(line == mv, NA, ratio[line == mv] / ratio)]
    y <- dcast(d, line ~ paste0("y", year), value.var = "v")
    r <- merge(r, y, by = "line")[order(line != mv, line)]
    cbind(data.frame(measure = "BEA R&D investment", version = if (real) "real (BEA price index of the same line)" else "current dollars", series = r$name, r[, c("mean_2005_07", "mean_2009_11", "ratio", "us_autos_relative_to_series")],
                     role = "reported beside, not part of the rule", fell_by_10_percent = NA), r[, paste0("y", 2000:2017), with = FALSE],
          unit_note = "USD millions, R&D by funding industry (BEA NIPA table 5.6.5); yearly averages; relative = motor vehicles ratio over the line's ratio")
  }
  out <- rbindlist(c(pat, list(bea(FALSE), bea(TRUE))), use.names = TRUE)
  out[, first_stage_passes := attr(main_rule, "passes")]
  setcolorder(out, c(setdiff(names(out), "unit_note"), "unit_note"))
  write_l(out, "L5_first_stage.csv")
  say("first stage passes: ", attr(main_rule, "passes"))
}

# --- 3. B1 ------------------------------------------------------------------------------------------------------------
has_mask <- file.exists(mid("field_mask"))
if ("pairs" %in% steps) {
  copy_to(cs_sk_sql_pairs("citations", pq("attr"), if (has_mask) pq("field_mask")), "pairs", 5)
  copy_to(cs_sk_sql_counts(pq("pairs"), "citations", pq("attr")), "counts", 2)
}
VERS <- c(setdiff(CS_SK_VERSIONS, if (!has_mask) "no_own_field_code"), "no_vehicle_code_autos_only")
VERSION_NOTE <- c(main = "plan's B1 text: citing patent in another field, another firm, US-invented, not marked as the examiner's",
  no_vehicle_code = "as main, and the citing patent has no vehicle code of any kind (all origins)",
  no_vehicle_code_autos_only = "as main, with vehicle-coded citing patents left out for autos only (hardest on autos)",
  named_fields_only = "as main, leaving out citing patents in the catch-all field 'other'",
  category_known_only = "as main, only citations whose category is in the source (citing patents granted from 2002)",
  examiner_included = "as main, with citations marked as the examiner's kept",
  firm_groups = "as main, with firm ids merged by carmaker group and by the first words of the name",
  any_holder = "as main, without any firm condition (same firm and no organization kept)",
  no_own_field_code = "as main, and the citing patent has no code of the cited patent's field in any position",
  from_pharmaceuticals = "unrelated check: as main, only citations from pharmaceuticals", from_food = "unrelated check: as main, only citations from food")
if ("b1" %in% steps) {
  d <- ask("SELECT * FROM ", pq("counts"))
  d[, `:=`(claims_bin = cs_sk_bin_claims(n_claims), back_bin = cs_sk_bin_back(n_back), cluster = ifelse(is.na(main_fid), -patent_id, main_fid),
           no_vehicle_code_autos_only = ifelse(field == "autos", no_vehicle_code, main))]
  if (anyNA(d$claims_bin) || anyNA(d$back_bin)) stop("Controls missing for some patents.")
  coh <- c(list("1995-2012" = 1995:2012), CS_SK_COHORTS)
  means <- list(); ratios <- list()
  for (v in c(VERS, "from_pharmaceuticals", "from_food")) for (k in names(coh)) {
    s <- d[grant_year %in% coh[[k]] & (v == "any_holder" | !is.na(main_fid))]
    s[, y := get(v)]
    m <- s[, list(patents = .N, citations = sum(y), mean_outside_citations = mean(y), share_with_any = mean(y > 0)), by = list(field, side)]
    means[[length(means) + 1]] <- data.table(version = v, cohort = k, m)
    cells <- cs_sk_cells(s, v)
    mu <- function(f) s[side == "US" & field %in% f, mean(y)]
    add <- function(fit, model) {
      raw <- vapply(fit$comparison, function(cc) if (cc %in% CS_SK_ORIGINS) mu("autos") / mu(cc) else if (cc == "comparison") mu("autos") / mu(setdiff(CS_SK_ORIGINS, "autos")) else NA_real_, 0)
      ratios[[length(ratios) + 1]] <<- data.table(version = v, cohort = k, model = model, comparison = ifelse(fit$comparison == "comparison", "seven comparison fields, pooled", fit$comparison),
        ratio = exp(fit$log_ratio), ci_low = exp(fit$log_ratio - Z * fit$se), ci_high = exp(fit$log_ratio + Z * fit$se), log_ratio = fit$log_ratio, se_log = fit$se, raw_ratio = raw,
        autos_rank_among_eight = cs_sk_rank(fit), clusters = uniqueN(s$cluster), status = fit$status)
    }
    add(cs_sk_fit(cells), "controls, US and foreign cited patents")
    add(cs_sk_fit(cells, by_field = TRUE), "controls, US and foreign cited patents")
    if (v == "main") {
      add(cs_sk_fit(cells, controls = FALSE), "grant year only")
      add(cs_sk_fit(cells, us_only = TRUE), "controls, US cited patents only")
    }
    say(v, " ", k, " done")
  }
  means <- rbindlist(means); ratios <- rbindlist(ratios)
  means[, `:=`(sets_the_label = version == "main", version_note = VERSION_NOTE[version], unit_note = "Citations per patent received within ten years from US-invented patents of another field, under the version's rule; share_with_any is 0-1; cited patents of the eight origins with an organization")]
  ratios[, `:=`(sets_the_label = version == "main" & model == "controls, US and foreign cited patents", version_note = VERSION_NOTE[version],
                unit_note = "Expected outside citations of a US-invented auto patent over those of a US-invented patent of the comparison (1 = no difference); 95% interval clustered by the cited patent's largest organization")]
  write_l(means[order(match(version, names(VERSION_NOTE)), cohort, side, match(field, CS_SK_ORIGINS))], "L4_outside_citations.csv")
  write_l(ratios, "L4_citation_ratios.csv")

  # Who uses auto patents: outside citations to US auto patents, beside those to US comparison patents.
  who <- function(col, n_top = Inf) {
    w <- ask("SELECT ", col, " AS code, CAST(count(*) FILTER (WHERE cited_field = 'autos') AS DOUBLE) AS citations_to_us_autos, CAST(count(*) FILTER (WHERE cited_field = 'autos' AND NOT citing_vehicle) AS DOUBLE) AS of_which_citing_patent_has_no_vehicle_code,\n",
             "  CAST(count(DISTINCT citing_id) FILTER (WHERE cited_field = 'autos') AS DOUBLE) AS citing_patents, CAST(count(*) FILTER (WHERE cited_field <> 'autos') AS DOUBLE) AS citations_to_us_comparison_fields\n",
             "FROM ", pq("pairs"), " WHERE cited_side = 'US' AND ", cs_sk_rules()[["main"]], " GROUP BY 1")
    w[, `:=`(share_of_autos_total = citations_to_us_autos / sum(citations_to_us_autos), share_of_comparison_total = citations_to_us_comparison_fields / sum(citations_to_us_comparison_fields))]
    w[, relative_use := ifelse(share_of_comparison_total > 0, share_of_autos_total / share_of_comparison_total, NA)]
    w <- w[order(-citations_to_us_autos)][citations_to_us_autos > 0]
    w[, rank := seq_len(.N)]
    head(w, n_top)
  }
  ttl <- cpc_titles()
  wf <- who("citing_field"); wf[, `:=`(level = "field of the citing patent", title = cs_pf_fields()$label[match(code, cs_pf_fields()$field)])]
  ws <- who("citing_subclass"); ws[, `:=`(level = "CPC subclass of the citing patent", title = ttl$cpc_subclass_title[match(code, ttl$cpc_subclass)])]
  orgs <- ask("SELECT fid, organization FROM ", pq("orgs"))
  wo <- who("citing_fid", 100); wo[, `:=`(level = "largest organization on the citing patent (top 100)", title = orgs$organization[match(code, orgs$fid)])]; wo[, code := NA]
  w <- rbindlist(list(wf, ws, wo), use.names = TRUE)
  setcolorder(w, c("level", "rank", "code", "title"))
  w[, unit_note := "Outside citations (main version) to US-invented auto patents granted 1995-2012; relative_use = share of the autos total over share of the pooled comparison total (1 = as for the comparison fields); CPC subclasses stand in for industries"]
  write_l(w, "L4_who_uses_auto_patents.csv")
}

# --- 4. B2 exposure ----------------------------------------------------------------------------------------------------
if ("exposure" %in% steps) {
  fs <- read_l("L5_first_stage.csv")                           # the first stage must have been written already
  copy_to(cs_sk_sql_exposure("citations", pq("attr")), "exposure", 4)
  e <- ask("SELECT * FROM ", pq("exposure"), " ORDER BY subclass")
  pre <- ask("SELECT subclass, sum(n) FILTER (WHERE side = 'US') AS us, sum(n) FILTER (WHERE side = 'foreign') AS fo FROM ", pq("applications"), " WHERE year BETWEEN 2000 AND 2007 GROUP BY 1")
  ttl <- cpc_titles()
  o <- data.table(subclass = e$subclass, title = ttl$cpc_subclass_title[match(e$subclass, ttl$cpc_subclass)], field = cs_pf_assign(paste0(e$subclass, "99/00")),
                  excluded_as_auto = e$subclass %in% cs_sk_auto_subclasses(), citing_patents_1998_2005 = e$citing_patents, citations_all = e$n_all, citations_classifiable = e$n_known,
                  citations_classifiable_no_examiner = e$e_known, us_patents_filed_2000_07 = as.numeric(pre$us[match(e$subclass, pre$subclass)]), foreign_patents_filed_2000_07 = as.numeric(pre$fo[match(e$subclass, pre$subclass)]))
  for (f in CS_SK_ORIGINS) {
    o[[paste0("cites_us_", f)]] <- e[[paste0("x_", f)]]
    o[[paste0("exposure_", f)]] <- ifelse(e$n_known > 0, e[[paste0("x_", f)]] / e$n_known, NA)
  }
  o$exposure_autos_all_citations <- ifelse(e$n_all > 0, e$x_autos / e$n_all, NA)
  o$exposure_autos_no_examiner <- ifelse(e$e_known > 0, e$e_autos / e$e_known, NA)
  o$unit_note <- "Exposure = share (0-1) of the classifiable citations made by the subclass's US-invented patents granted 1998-2005 that went to US-invented patents of the field held by a different firm"
  write_l(o[order(-exposure_autos)], "L5_exposure.csv")
}

# --- 5. B2 second stage --------------------------------------------------------------------------------------------------
if ("b2" %in% steps) {
  passes <- isTRUE(as.logical(read_l("L5_first_stage.csv")$first_stage_passes[1]))
  ex <- as.data.table(read_l("L5_exposure.csv"))[excluded_as_auto == FALSE & citations_classifiable > 0]
  apps <- ask("SELECT subclass, side, year, CAST(sum(n) AS DOUBLE) AS n, CAST(sum(n_any_lag) AS DOUBLE) AS n_any_lag, CAST(sum(n_no_vehicle) AS DOUBLE) AS n_no_vehicle, CAST(sum(n_strict) AS DOUBLE) AS n_strict FROM ", pq("applications"), " GROUP BY ALL")
  ex[, patents_pre := fcoalesce(as.numeric(us_patents_filed_2000_07), 0) + fcoalesce(as.numeric(foreign_patents_filed_2000_07), 0)]
  ex[, equal_weight := ifelse(patents_pre > 0, 1 / patents_pre, NA)]
  ev_rows <- list(); post_rows <- list()
  run <- function(spec, field = "autos", e = ex, xcol = paste0("exposure_", field), value = "n", years = 2000:2017, panel_edit = identity, joint = FALSE, role = "check", ...) {
    e <- copy(e); e$exposure <- e[[xcol]]
    e <- e[!is.na(exposure)]
    p <- panel_edit(cs_sk_panel(apps, e, value, years))
    x <- if (joint) paste0("exposure_", CS_SK_ORIGINS) else "exposure"
    fit <- lapply(c(event = "event", post = "post", split = "split", trend = "trend"), function(t) cs_sk_b2(p, t, x = x, ...))
    if (any(vapply(fit, is.null, TRUE))) { say(spec, " / ", field, ": not estimable"); }
    trends <- isTRUE(list(...)$trends)   # subclass-side trends absorb the pre-trend, so event years and pre-trend tests mean nothing there
    jp <- if (is.null(fit$event) || joint || trends) NA_real_ else cs_sk_joint_pre(fit$event)
    used <- e[subclass %in% p$subclass]
    for (xx in x) {
      v <- used[[xx]]; s1 <- stats::sd(v); r9010 <- diff(stats::quantile(v, c(.1, .9), names = FALSE))
      mw <- stats::weighted.mean(v, used$patents_pre); sw <- sqrt(stats::weighted.mean((v - mw)^2, used$patents_pre))
      fld <- if (joint) sub("^exposure_", "", xx) else field
      tr <- if (is.null(fit$trend)) data.frame(estimate = NA_real_, se = NA_real_) else fit$trend[fit$trend$x == xx, ]
      pct <- function(b, k) 100 * (exp(b * k) - 1)
      common <- data.table(specification = spec, role = role, exposure_to = fld)
      if (!is.null(fit$event) && !trends) {
        z <- fit$event[fit$event$x == xx, ]
        z <- rbind(data.frame(year = as.integer(sub("^y", "", z$term)), estimate = z$estimate, se = z$se), data.frame(year = 2007L, estimate = 0, se = NA))
        z <- z[order(z$year), ]
        ev_rows[[length(ev_rows) + 1]] <<- data.table(common, z, log_effect_per_sd = z$estimate * s1, effect_per_sd_pct = pct(z$estimate, s1), ci_low_pct = pct(z$estimate - Z * z$se, s1), ci_high_pct = pct(z$estimate + Z * z$se, s1), exposure_sd = s1)
      }
      z <- rbind(fit$post, fit$split[fit$split$term != "y2008", ]); if (is.null(z)) next
      z <- z[z$x == xx, ]
      post_rows[[length(post_rows) + 1]] <<- data.table(common, period = c(y2008 = "2008", post = "2009-2017", post_2009_2011 = "2009-2011", post_2012_2017 = "2012-2017")[z$term],
        estimate = z$estimate, se = z$se, p_value = 2 * stats::pnorm(-abs(z$estimate / z$se)), log_effect_per_sd = z$estimate * s1, se_log_effect_per_sd = z$se * s1,
        effect_per_sd_pct = pct(z$estimate, s1), ci_low_pct = pct(z$estimate - Z * z$se, s1), ci_high_pct = pct(z$estimate + Z * z$se, s1),
        effect_p10_p90_pct = pct(z$estimate, r9010), p10_p90_ci_low_pct = pct(z$estimate - Z * z$se, r9010), p10_p90_ci_high_pct = pct(z$estimate + Z * z$se, r9010),
        effect_per_weighted_sd_pct = pct(z$estimate, sw), exposure_mean = mean(v), exposure_sd = s1, exposure_sd_patent_weighted = sw, exposure_p10_p90 = r9010,
        pretrend_per_year_per_sd_log = tr$estimate * s1, pretrend_p_value = 2 * stats::pnorm(-abs(tr$estimate / tr$se)), pretrend_joint_p_value = jp,
        subclasses = attr(fit$post, "n_subclasses"), observations = attr(fit$post, "n_obs"))
    }
    say(spec, " / ", field)
  }
  MAIN <- "main"
  run(MAIN, role = "main")
  others <- setdiff(CS_SK_ORIGINS, "autos")
  for (f in others) run(MAIN, field = f, e = ex[field != f], role = "comparison exposure")
  no_sy <- .cs_sk_fe[1:2]
  auto_class <- substr(ex$subclass, 1, 3) %in% substr(.cs_pf_autos, 1, 3)
  top <- ex$exposure_autos >= stats::quantile(ex$exposure_autos, 0.99)
  run("without side-year effects (the task's literal list)", fe = no_sy)
  for (f in others) run("without side-year effects (the task's literal list)", field = f, e = ex[field != f], fe = no_sy)
  run("no cap on the grant lag", value = "n_any_lag")
  run("application years to 2014 only", years = 2000:2014)
  run("patents without any vehicle code only", value = "n_no_vehicle")
  run("without subclasses in the auto CPC classes (B60, B62, F01, F02, F16)", e = ex[!auto_class])
  run("subclasses with 500+ patents filed 2000-07", e = ex[patents_pre >= 500])
  run("subclasses with 100+ classifiable citations", e = ex[citations_classifiable >= 100])
  run("exposure over all citations, including pre-1976 patents", xcol = "exposure_autos_all_citations")
  run("exposure without citations marked as the examiner's", xcol = "exposure_autos_no_examiner")
  run("all inventors US against all inventors foreign", value = "n_strict")
  run("every subclass weighted equally", e = ex[patents_pre > 0], weight = "equal_weight")
  run("log US/foreign ratio, unweighted", estimator = "ols")
  run("log US/foreign ratio, weighted by patents", e = ex[patents_pre > 0], estimator = "ols", weight = "patents_pre")
  run("against 2005-2007 only", years = 2005:2017)
  run("without the 1% most exposed subclasses", e = ex[!top])
  run("with subclass-side linear trends", trends = TRUE)
  run("all eight exposures together", joint = TRUE)
  P <- rbindlist(post_rows); E <- rbindlist(ev_rows)
  tag <- if (passes) "First stage passed: a test of the claim" else "NOT A TEST OF THE CLAIM: the first stage failed, so B2 is uninformative; reduced form shown for the record"
  P[, `:=`(standing = tag, unit_note = "Log change in US-invented over foreign-invented patents of a subclass after 2008 per unit of exposure (share 0-1), against 2000-2007; scaled columns are percent changes per one standard deviation of exposure across subclasses, or from its 10th to its 90th percentile; 95% intervals clustered by subclass")]
  E[, `:=`(standing = tag, unit_note = "Same scale as L5_post_effects.csv, by application year with 2007 = 0")]
  write_l(E, "L5_event_study.csv"); write_l(P, "L5_post_effects.csv")
}

# --- 6. Reading rules ------------------------------------------------------------------------------------------------------
if ("read" %in% steps) {
  r <- as.data.table(read_l("L4_citation_ratios.csv"))[model == "controls, US and foreign cited patents"]
  pooled <- r[comparison == "seven comparison fields, pooled"]
  u <- function(v, row) { z <- pooled[version == v & cohort == "1995-2012"]; if (is.na(z$log_ratio)) NA else cs_sc_clearly_smaller(row$log_ratio, row$se_log, z$log_ratio, z$se_log) }
  b1 <- rbindlist(lapply(intersect(names(VERSION_NOTE), setdiff(unique(r$version), c("from_pharmaceuticals", "from_food"))), function(v) {
    m <- pooled[version == v & cohort == "1995-2012"]
    co <- vapply(names(CS_SK_COHORTS), function(k) pooled[version == v & cohort == k]$ratio, 0)
    rk <- r[version == v & cohort == "1995-2012" & comparison != "seven comparison fields, pooled"]$autos_rank_among_eight[1]
    ph <- u("from_pharmaceuticals", m); fo <- u("from_food", m)
    data.table(test = "B1 use of auto knowledge", version = v, estimate = m$ratio, ci_low = m$ci_low, ci_high = m$ci_high, ratio_1995_2000 = co[1], ratio_2001_2006 = co[2], ratio_2007_2012 = co[3],
               cohorts_at_or_above_1_25 = sum(co >= CS_SC_MIN_RATIO), autos_rank_among_eight = rk, pharmaceuticals_clearly_smaller = ph, food_clearly_smaller = fo,
               label = cs_sc_read(m$ratio, m$ci_low, m$ci_high, co, rk, ph && fo, need = 2L), sets_the_verdict = v == "main", unit_note = "B1: ratio of outside citations, US auto over US comparison patents (1 = no difference)")
  }))
  p <- as.data.table(read_l("L5_post_effects.csv"))[period == "2009-2017"]
  passes <- isTRUE(as.logical(read_l("L5_first_stage.csv")$first_stage_passes[1]))
  b2 <- rbindlist(lapply(unique(p$specification), function(s) {
    m <- p[specification == s & exposure_to == "autos"]
    cc <- p[specification == s & exposure_to != "autos"]
    if (!nrow(cc)) cc <- p[specification == "main" & exposure_to != "autos"]
    sim <- cs_sk_similar_break(cc$log_effect_per_sd, cc$se_log_effect_per_sd, m$log_effect_per_sd)
    flat <- m$pretrend_p_value >= 0.05 && (is.na(m$pretrend_joint_p_value) || m$pretrend_joint_p_value >= 0.05)
    lab <- function(ok) cs_sk_read_b2(ok, m$estimate, m$se, flat, any(sim))
    data.table(test = "B2 the 2008-09 collapse", version = s, estimate = m$effect_per_sd_pct, ci_low = m$ci_low_pct, ci_high = m$ci_high_pct, first_stage_passes = passes, flat_before_2008 = flat,
               comparison_fields_with_a_similar_break = paste(cc$exposure_to[sim], collapse = "; "), label = lab(passes), label_if_the_first_stage_had_passed = lab(TRUE), sets_the_verdict = s == "main",
               unit_note = "B2: percent change in US over foreign patents, 2009-17 against 2000-07, per standard deviation of exposure to US auto patents")
  }))
  o <- rbindlist(list(b1, b2), use.names = TRUE, fill = TRUE)
  o[, claim_verdict := cs_sk_verdict(b1[sets_the_verdict == TRUE]$label, b2[sets_the_verdict == TRUE]$label)]
  setcolorder(o, c(setdiff(names(o), "unit_note"), "unit_note"))
  write_l(o, "L45_knowledge_reading.csv")
}
DBI::dbDisconnect(con, shutdown = TRUE)
say("done")
