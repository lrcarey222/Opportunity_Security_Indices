# Industrial Capability Space diagnostics, Output L (auto spillovers): checks chosen AFTER the results of tests A1, B1 and
# B2 had been seen, most of them suggested by two reviews. They reuse the samples, controls and clustering of
# diag_spillover_carryover.R and diag_spillover_knowledge.R, change one thing each, and set no label: labels and verdicts
# stay as the frozen plan docs/capability_space/AUTO_SPILLOVER_TEST_PLAN.md gives them.
#
#   A1  autos against (a) the four hardware origins only (and with one of the four left out), (b) without chemicals and
#       medical devices, (c) without computing; (d) target patents not held by a carmaker, for every origin alike; (e)
#       without inventors whose main firm is GM or Ford; (f) how much of the movers' patenting is in autos; the chance that
#       autos rank in the top three.
#   B1  the four hardware origins, without computing and medical devices, equal weights, all citations including the cited
#       patent's own field and firm, and any outside citation at all.
#   B2  the first stage without computing and medical devices.
#   Also: what the defense and grid storage fields hold.
#
# Usage (from the repo root):
#   Rscript scripts/capability_space/diag_spillover_postreview.R [--steps=tables,a1,b1,write] [--tmp=<scratch dir>]
#           [--force] [--memory=3GB] [--min-free-gb=10]
#
# Reads the Parquet panels of build_patent_panels.R, data/capability_space/concordances/patents_firm_groups.csv,
# normalized/uspto_patentsview/firm_groups_matched_names.csv.gz, L4_citation_ratios.csv and L5_first_stage.csv. The step
# tables builds the same intermediate files as the two test scripts and skips those already in --tmp, so their scratch
# directory can be reused.
# Output: outputs/capability_space/diagnostics/L_auto_spillovers/L7_postreview_checks.csv

args <- commandArgs(trailingOnly = TRUE)
arg <- function(name, default) sub(paste0("^--", name, "="), "", c(grep(paste0("^--", name, "="), args, value = TRUE), paste0("--", name, "=", default))[1])
ALL_STEPS <- c("tables", "a1", "b1", "write")
steps <- strsplit(arg("steps", paste(ALL_STEPS, collapse = ",")), ",")[[1]]
if (length(bad <- setdiff(steps, ALL_STEPS))) stop("Unknown step: ", paste(bad, collapse = ", "))
force <- "--force" %in% args
min_free <- as.numeric(arg("min-free-gb", "10"))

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

panel_dir <- cs_path(cfg, "normalized", "uspto_patentsview", "panels")
L_DIR <- cs_path(cfg, "diagnostics", "L_auto_spillovers")
tmp <- normalizePath(arg("tmp", file.path(tempdir(), "postreview")), winslash = "/", mustWork = FALSE)
for (d in c(tmp, file.path(tmp, "duck"))) dir.create(d, recursive = TRUE, showWarnings = FALSE)
t0 <- Sys.time()
say <- function(...) message(sprintf("[diag_spillover_postreview %.1f min] ", as.numeric(difftime(Sys.time(), t0, units = "mins"))), ...)
read_l <- function(name) { f <- file.path(L_DIR, name); if (!file.exists(f)) stop("Missing ", name, "; run the test scripts first."); as.data.table(utils::read.csv(f, stringsAsFactors = FALSE, na.strings = "")) }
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
pq <- function(name) { if (!file.exists(mid(name))) stop("Missing ", name, "; run the step tables."); paste0("read_parquet(", q(mid(name)), ")") }

# Saved results are keyed by the code that made them, so an interrupted run resumes and a changed script does not reuse them.
code_key <- substr(digest::digest(lapply(file.path(cfg$root, c("R/capability_space/cs_patent_fields.R", "R/capability_space/cs_spillover_carryover.R", "R/capability_space/cs_spillover_knowledge.R",
  "scripts/capability_space/diag_spillover_postreview.R")), readLines), "sha256"), 1, 10)
saved <- function(part) file.path(tmp, sprintf("post_%s_%s.rds", part, code_key))
W <- as.data.table(cs_sc_windows())
ALL_T <- c(CS_SC_TARGETS, CS_SC_UNRELATED)
SEVEN <- setdiff(CS_SC_ORIGINS, "autos")

# One output row. `ratio` holds the estimate named in `measure`.
rw <- function(test, check, target, window, measure, ratio, lo = NA_real_, hi = NA_real_, auto_cases = NA_real_, auto_total = NA_real_, comparison_cases = NA_real_, comparison_total = NA_real_, reason = "", unit_note = "")
  data.table(test, check, target, window, measure, ratio, lo, hi, auto_cases, auto_total, comparison_cases, comparison_total, reason, unit_note)

# --- 1. Tables ------------------------------------------------------------------------------------------------------
if ("tables" %in% steps) {
  copy_to(cs_sc_sql_inventor_ids("inventors", "patents"), "inventor_ids")
  copy_to(cs_sc_sql_ip("inventors", "patents", pq("inventor_ids")), "ip", 4)
  copy_to(cs_sc_sql_inventor_windows(pq("ip")), "inventor_windows", 3)
  copy_to(cs_sc_sql_firm_size("firms", "patents"), "firm_size")
  copy_to(cs_sc_sql_main_firm(pq("ip"), "firms", pq("firm_size")), "main_firm", 3)
  names_file <- file.path(cfg$root, "data", "capability_space", "concordances", "patents_firm_groups.csv")
  groups <- utils::read.csv(names_file, stringsAsFactors = FALSE)
  holders <- ask("SELECT DISTINCT organization FROM firms WHERE organization IS NOT NULL")
  holders[, kind := cs_sc_auto_holder(organization, groups)]
  holders <- holders[kind != ""]
  say(sprintf("organization names on the list: %d carmakers, %d large suppliers", sum(holders$kind == "carmaker"), sum(holders$kind == "large supplier")))
  duckdb::duckdb_register(con, "holder_names", as.data.frame(holders))
  copy_to(cs_sc_sql_target_holders(pq("ip"), "firms", "holder_names"), "target_holders", 2)
  g <- fread(cs_path(cfg, "normalized", "uspto_patentsview", "firm_groups_matched_names.csv.gz"), select = c("firm_group", "assignee_name"), showProgress = FALSE)
  duckdb::duckdb_register(con, "carmaker_names", as.data.frame(g))
  copy_to(cs_sk_sql_orgs("firms", "carmaker_names"), "orgs", 1)
  copy_to(cs_sk_sql_attr("patents", "inventors", "firms", pq("orgs")), "attr", 4)
  copy_to(cs_sk_sql_pairs("citations", pq("attr")), "pairs", 5)
  copy_to(cs_sk_sql_counts(pq("pairs"), "citations", pq("attr")), "counts", 2)
  copy_to(cs_sk_sql_all_citations("citations", pq("attr")), "every_citation", 3)
}

# --- 2. A1 ------------------------------------------------------------------------------------------------------------
A1_NOTE <- paste("Rate ratio, autos over the comparison (1 = no difference): US inventors at risk who get a first target patent without a vehicle code in the next five years.",
                 "Same sample, controls and firm clustering as L1_inventor_ratios.csv. Cases = movers, totals = inventors at risk; ties between origins split.")
R_POOL <- "the seven comparison origins pooled are mostly computing, chemicals and medical inventors"
if ("a1" %in% steps && !all(file.exists(saved(paste0("a1_", ALL_T))))) {
  iv <- ask("SELECT v.*, f.firm, f.firm_patents FROM ", pq("inventor_windows"), " v LEFT JOIN ", pq("main_firm"), " f USING (iid, w)")
  org <- ask("SELECT assignee_id, min(organization) AS organization FROM firms GROUP BY 1")
  iv[W, end := i.end, on = "w"]
  iv[, `:=`(b_patents = cs_sc_bin_patents(n_pat), b_years = cs_sc_bin_years(end - first_year), b_firm = cs_sc_bin_firm(firm_patents),
            cluster = ifelse(is.na(firm), -iid, match(firm, unique(firm))),
            gm_ford = grepl("^(GM |GENERAL MOTORS|FORD (GLOBAL|MOTOR))", toupper(org$organization[match(firm, org$assignee_id)])), auto_share = o_autos / n_pat)]
  rm(org)
  as <- as.data.table(cs_sc_assign(iv, "plurality"))
  hold <- ask("SELECT * FROM ", pq("target_holders"))
  set.seed(20261228); draws <- matrix(stats::rnorm(20000 * length(SEVEN)), ncol = length(SEVEN))
  cells_of <- function(d) d[, .(y = sum(y * weight), n = sum(weight)), by = .(origin, w, b_patents, b_years, b_firm, cluster)]
  for (tg in ALL_T) {
    if (file.exists(saved(paste0("a1_", tg)))) next
    oc <- cs_sc_outcome(iv, tg)
    d <- as[oc$status[row] == "at_risk"]
    d <- cbind(d, iv[d$row, .(iid, w, b_patents, b_years, b_firm, cluster, gm_ford, auto_share, o_autos)])
    d[, y := oc$y[row]]
    d[hold[target == tg], `:=`(not_carmaker = i.not_carmaker, not_auto_firm = i.not_auto_firm), on = c("iid", "w")]
    if (nrow(d[y == 1 & is.na(not_carmaker)])) stop("Movers without a holder flag: ", tg)
    out <- list()
    add <- function(check, cells, comparison, reason, windows = TRUE) for (k in if (windows) 0:4 else 0) {
      cc <- (if (k == 0) cells else cells[w == k])[origin %in% c("autos", comparison)]
      r <- cs_sc_ratio_against(cc, comparison); s <- cc[, .(y = sum(y), n = sum(n)), by = .(a = origin == "autos")]
      out[[length(out) + 1]] <<- rw("A1", check, tg, if (k == 0) "pooled" else W$window[k], "rate ratio", exp(r$log_ratio), exp(r$log_ratio - Z * r$se), exp(r$log_ratio + Z * r$se),
        s[a == TRUE]$y, s[a == TRUE]$n, s[a == FALSE]$y, s[a == FALSE]$n, reason, if (nzchar(r$note)) paste(A1_NOTE, r$note) else A1_NOTE)
    }
    cells <- cells_of(d)
    add("main version, refitted here", cells, SEVEN, "shows that this script gives the result of L1_inventor_ratios.csv")
    add("against the four hardware origins", cells, CS_SC_HARDWARE, R_POOL)
    for (o in CS_SC_HARDWARE) add(paste0("against the hardware origins without ", o), cells, setdiff(CS_SC_HARDWARE, o), "does one hardware origin drive the hardware comparison?", FALSE)
    add("without chemicals and medical devices", cells, setdiff(SEVEN, c("chemicals_polymers", "medical_devices")), paste0(R_POOL, "; both are also close to pharmaceuticals, an unrelated check"))
    add("without computing", cells, setdiff(SEVEN, "computing"), R_POOL)
    R_CAR <- "many carmaker patents carry no vehicle code, so work for the car industry can count as a move out of autos; the filter is by holder's name and applies to every origin"
    nc <- cells_of(copy(d)[, y := as.integer(y == 1 & not_carmaker %in% TRUE)]); ns <- cells_of(copy(d)[, y := as.integer(y == 1 & not_auto_firm %in% TRUE)])
    add("target patent not held by a carmaker", nc, SEVEN, R_CAR)
    add("target patent not held by a carmaker, against the four hardware origins", nc, CS_SC_HARDWARE, R_CAR)
    add("target patent not held by a carmaker or large supplier", ns, SEVEN, R_CAR, FALSE)
    add("target patent not held by a carmaker or large supplier, against the four hardware origins", ns, CS_SC_HARDWARE, R_CAR, FALSE)
    add("without inventors whose main firm is GM or Ford", cells_of(d[gm_ford == FALSE]), SEVEN, "are the auto movers concentrated in two firms?")
    # Shares of movers
    m <- d[y == 1]; a <- m[origin == "autos"]; cm <- m[origin != "autos"]
    sh <- function(check, xa, wa, xc, wc, reason, note) out[[length(out) + 1]] <<- rw("A1", check, tg, "pooled", "share (0-1)", sum(xa * wa) / sum(wa), auto_cases = sum(xa * wa), auto_total = sum(wa),
      comparison_cases = if (is.null(xc)) NA_real_ else sum(xc * wc), comparison_total = if (is.null(xc)) NA_real_ else sum(wc), reason = reason, unit_note = note)
    N_T <- "Share of auto movers; the comparison columns give the same for movers from the seven other origins. Ties between origins split"
    sh("movers whose target patents are all held by carmakers", !a$not_carmaker, a$weight, !cm$not_carmaker, cm$weight, R_CAR, N_T)
    sh("movers whose target patents are all held by carmakers or large suppliers", !a$not_auto_firm, a$weight, !cm$not_auto_firm, cm$weight, R_CAR, N_T)
    N_1 <- "Share of auto inventor-windows, each counted once (an inventor tied between autos and another origin counts fully)"
    R_PL <- "an inventor belongs to the origin with most patents among the eight, which can be a small part of all the inventor's patents"
    ar <- d[origin == "autos"]
    sh("movers with under half of their patents in autos", a$auto_share < 0.5, rep(1, nrow(a)), NULL, NULL, R_PL, N_1)
    sh("inventors at risk with under half of their patents in autos", ar$auto_share < 0.5, rep(1, nrow(ar)), NULL, NULL, R_PL, N_1)
    sh("inventors at risk with a single auto patent", ar$o_autos == 1, rep(1, nrow(ar)), NULL, NULL, R_PL, N_1)
    sh("movers whose main firm is GM or Ford", a$gm_ford, rep(1, nrow(a)), NULL, NULL, "are the auto movers concentrated in two firms?", N_1)
    out[[length(out) + 1]] <- rw("A1", "chance that autos rank in the top three of eight", tg, "pooled", "probability (0-1)", cs_sc_rank_chance(cells, draws), auto_cases = sum(a$weight), comparison_cases = sum(cm$weight),
      reason = "the plan's rank condition is read from point estimates only", unit_note = "Share of 20,000 draws from the clustered covariance of one model with a rate per origin in which autos rank third or higher")
    saveRDS(rbindlist(out), saved(paste0("a1_", tg)))
    say("A1 ", tg)
  }
  rm(iv, as, hold); invisible(gc())
}

# --- 3. B1 ------------------------------------------------------------------------------------------------------------
B1_NOTE <- "Expected citations of a US-invented auto patent over those of a US-invented comparison patent (1 = no difference). Same sample, controls and clustering as L4_citation_ratios.csv. Cases = citations, totals = US-invented patents"
if ("b1" %in% steps && !file.exists(saved("b1"))) {
  d <- ask("SELECT c.patent_id, c.field, c.side, c.grant_year, c.n_claims, c.n_back, c.main_fid, c.main, coalesce(e.every_citation, 0) AS every_citation FROM ", pq("counts"), " c LEFT JOIN ", pq("every_citation"), " e USING (patent_id) WHERE c.main_fid IS NOT NULL")
  d[, `:=`(claims_bin = cs_sk_bin_claims(n_claims), back_bin = cs_sk_bin_back(n_back), cluster = main_fid, any_outside = as.integer(main > 0))]
  out <- list()
  add <- function(check, col, fields, reason, years = 1995:2012, lab = "pooled") {
    s <- d[grant_year %in% years & field %in% c("autos", fields)]
    r <- cs_sk_fit(cs_sk_cells(s, col))
    if (r$status != "estimated") stop("B1 not estimated: ", check)
    k <- s[side == "US", .(y = sum(get(col)), n = .N), by = .(a = field == "autos")]
    out[[length(out) + 1]] <<- rw("B1", check, "all US fields", lab, "ratio of citations", exp(r$log_ratio), exp(r$log_ratio - Z * r$se), exp(r$log_ratio + Z * r$se), k[a == TRUE]$y, k[a == TRUE]$n, k[a == FALSE]$y, k[a == FALSE]$n, reason, B1_NOTE)
    say("B1 ", check, " ", lab)
  }
  R_B1 <- "computing and medical device patents receive far more outside citations than the others"
  add("main version, refitted here", "main", SEVEN, "shows that this script gives the result of L4_citation_ratios.csv")
  add("against the four hardware origins", "main", CS_SC_HARDWARE, R_B1)
  for (k in names(CS_SK_COHORTS)) add("against the four hardware origins", "main", CS_SC_HARDWARE, R_B1, CS_SK_COHORTS[[k]], k)
  add("without computing and medical devices", "main", setdiff(SEVEN, c("computing", "medical_devices")), R_B1)
  add("all citations, own field and firm included", "every_citation", SEVEN, "is low outside use special, or are auto patents cited less by everyone?")
  add("any outside citation at all", "any_outside", SEVEN, "do a few heavily cited patents drive the ratio?")
  saveRDS(rbindlist(out), saved("b1"))
}

# --- 4. The rest, and the file --------------------------------------------------------------------------------------------
if ("write" %in% steps) {
  eq <- read_l("L4_citation_ratios.csv")[version == "main" & cohort == "1995-2012" & model == "controls, US and foreign cited patents" & comparison == "unweighted mean of the seven"]
  stopifnot(nrow(eq) == 1)
  eq <- rw("B1", "seven origins given equal weight", "all US fields", "pooled", "ratio of citations", eq$ratio, eq$ci_low, eq$ci_high, reason = "the pooled ratio leans on the largest and most cited origins", unit_note = paste0(B1_NOTE, ". Estimated by the test script and read from its file"))
  fs <- read_l("L5_first_stage.csv")[measure == "patent applications" & version == "main"]
  f1 <- function(check, drop) { k <- fs[series %in% paste("US", setdiff(SEVEN, drop))]; rw("B2", check, "US auto applications", "2009-11 over 2005-07", "relative change (1 = as the comparison; the rule needs 0.90 or less)", cs_sk_first_stage_without(fs, drop),
    auto_cases = fs[series == "US autos"]$mean_2009_11, auto_total = fs[series == "US autos"]$mean_2005_07, comparison_cases = sum(k$mean_2009_11), comparison_total = sum(k$mean_2005_07),
    reason = "is the fall against US comparison fields a fall in autos or growth elsewhere?", unit_note = "Granted US patents by application year. Cases = yearly average 2009-11, totals = yearly average 2005-07") }
  b2 <- rbind(f1("first stage, all seven comparison fields", character()), f1("first stage without computing and medical devices", c("computing", "medical_devices")))
  # What two of the target fields hold
  sh <- function(test, check, tg, n, of, reason, note) rw(test, check, tg, "grants 2001-2025", "share (0-1)", n / of, auto_cases = n, auto_total = of, reason = reason, unit_note = note)
  N_F <- "Patents of the field without a vehicle code, granted 2001-2025, inventors of any country. Cases = patents in the group, totals = patents in the field"
  df <- ask("SELECT primary_subclass AS code, CAST(count(*) AS DOUBLE) AS n FROM patents WHERE field = 'defense' AND NOT any_vehicle AND grant_year BETWEEN 2001 AND 2025 GROUP BY 1 ORDER BY 2 DESC")
  R_D <- "the field covers all weapons by patent class, civilian ones included"
  gr <- ask("SELECT CAST(count(*) FILTER (WHERE NOT any_vehicle) AS DOUBLE) AS field_n, CAST(count(*) FILTER (WHERE NOT any_vehicle AND regexp_matches(primary_cpc, '^H02J ?0*7/')) AS DOUBLE) AS h02j7,\n",
            "  CAST(count(*) FILTER (WHERE regexp_matches(primary_cpc, '^H02J ?0*3/322')) AS DOUBLE) AS on_board, CAST(count(*) FILTER (WHERE any_vehicle AND regexp_matches(primary_cpc, '^H02J ?0*3/322')) AS DOUBLE) AS on_board_vehicle\n",
            "FROM patents WHERE field = 'grid_storage' AND grant_year BETWEEN 2001 AND 2025")
  fld <- rbind(rbindlist(lapply(seq_len(nrow(df)), function(i) sh("fields", paste0("defense field: primary code ", df$code[i]), "defense", df$n[i], sum(df$n), R_D, N_F))),
    sh("fields", "defense field: firearms, bows and air guns (F41A, F41B, F41C)", "defense", df[code %in% c("F41A", "F41B", "F41C"), sum(n)], sum(df$n), R_D, N_F),
    sh("fields", "grid storage field: battery and solar charging circuits (H02J 7/34, 7/35)", "grid_storage", gr$h02j7, gr$field_n, "the field's name suggests the electricity grid", N_F),
    sh("fields", "H02J 3/322 patents that carry a vehicle code", "grid_storage", gr$on_board_vehicle, gr$on_board, "the code range of the plan includes batteries on board vehicles", "All patents with this primary code granted 2001-2025. Cases = with a vehicle code, totals = all"))
  parts <- saved(c(paste0("a1_", ALL_T), "b1"))
  if (!all(file.exists(parts))) stop("Missing saved results; run the steps a1 and b1 with the same --tmp.")
  o <- rbind(rbindlist(lapply(parts, readRDS)), eq, b2, fld)
  o[, timing := "chosen after seeing results"]
  setcolorder(o, c(setdiff(names(o), "unit_note"), "unit_note"))
  # The refitted main versions must equal the published ones.
  p1 <- read_l("L1_inventor_ratios.csv")[version == "outside_autos" & specification == "main" & contrast == "autos / pooled other seven"]
  k <- merge(o[test == "A1" & check == "main version, refitted here", .(target, window, ratio, lo, hi)], p1[, .(target, window, r = ratio, l = ci_low, h = ci_high)], by = c("target", "window"))
  if (nrow(k) != 30 || max(abs(k[, c(ratio - r, lo - l, hi - h)]), na.rm = TRUE) > 1e-4) stop("The refitted A1 main version differs from L1_inventor_ratios.csv")
  p2 <- read_l("L4_citation_ratios.csv")[version == "main" & cohort == "1995-2012" & model == "controls, US and foreign cited patents" & comparison == "seven comparison fields, pooled"]
  if (abs(p2$ratio - o[test == "B1" & check == "main version, refitted here"]$ratio) > 1e-4) stop("The refitted B1 main version differs from L4_citation_ratios.csv")
  utils::write.csv(o, file.path(L_DIR, "L7_postreview_checks.csv"), row.names = FALSE, na = "")
  say("wrote L7_postreview_checks.csv (", nrow(o), " rows)")
}
DBI::dbDisconnect(con, shutdown = TRUE)
say("done")
