# Industrial Capability Space diagnostics, Output L6: does productivity in other US manufacturing industries grow
# faster when the R&D stock of motor vehicles, an industry they buy from, sell to or draw technology from, grows
# faster? Test B3 (supporting) of docs/capability_space/AUTO_SPILLOVER_TEST_PLAN.md. No causal reading.
# Pure helpers: R/capability_space/cs_spillover_tfp.R.
#
# Usage (from the repo root):  Rscript scripts/capability_space/diag_spillover_tfp.R [--tmp=<scratch dir>]
# Inputs:  normalized/bls_tfp_detail (fetch_bls_tfp_detail.R), normalized/bea_nipa_rd_investment (fetch_rd.R),
#          normalized/bea_io_{summary,detail} (fetch_bea_io_mne.R), observations/{bea_io_summary,bls_ip_via_fred},
#          normalized/uspto_patentsview/panels/{patents,citations}.parquet (build_patent_panels.R; optional)
# Outputs: outputs/capability_space/diagnostics/L_auto_spillovers/L6_tfp_spillover_models.csv, L6_power.csv
#
# Choices fixed before any coefficient was estimated (28 December 2026):
#   - recipients: every 4-digit manufacturing industry with BLS total factor productivity, except 3361, 3362 and 3363;
#   - main model: annual changes 1998-2023; R&D stocks from 1959, 15% depreciation, BEA price index for the same line,
#     stock at the end of the year before; links = purchases from each source per dollar of output in the 1997 Use
#     table (the earliest year held, so it comes before every growth year used); five sources, the finest split the
#     summary tables allow; industry and year effects; unweighted;
#   - 3- and 5-year changes as well, a choice made here (the plan's text describes levels and names no change length; no levels
#     model was run): non-overlapping blocks, and overlapping changes beside them;
#   - own R&D growth is that of the BEA line the recipient belongs to (BEA has no 4-digit R&D);
#   - the reading uses the wider of two intervals: clustered by 4-digit industry and year, and by I-O group and year
#     (link weights differ only between I-O groups in the summary tables), t with (smallest number of clusters - 1) df;
#   - 'no sizeable effect' needs an interval below the ceiling: an elasticity of 0.1 for a recipient at the 90th
#     percentile of the link weight against one at the 10th, or a rate of return of 100% in the return form;
#   - every model below is reported, whatever it shows.
# Added after the first full run had been seen (28 December 2026): the permutation checks, first run on a few models, now
# cover every model that allows them; two models (role 'check_added_after') repeat the overlapping 3- and 5-year models
# without the most linked I-O group; the column design_can_see_ceiling. No reading rule or earlier model was changed.

args <- commandArgs(trailingOnly = TRUE)
root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  d <- normalizePath(if (length(fa)) dirname(sub("^--file=", "", fa[1])) else getwd(), winslash = "/", mustWork = FALSE)
  while (dirname(d) != d && !file.exists(file.path(d, "scripts", "utils", "capability_space_io.R"))) d <- dirname(d)
  d
})
source(file.path(root, "scripts", "utils", "capability_space_io.R"))
cfg <- cs_config(cs_find_root(root))
source(file.path(cfg$root, "R", "capability_space", "cs_spillover_tfp.R"))
say <- function(...) message("[diag_spillover_tfp] ", ...)
L_DIR <- "L_auto_spillovers"
tmp <- sub("^--tmp=", "", c(grep("^--tmp=", args, value = TRUE), file.path(tempdir(), "spillover_tfp"))[1])
rd_norm <- function(src, name, ...) {
  f <- cs_path(cfg, "normalized", src, paste0(name, ".csv.gz"))
  if (!file.exists(f)) stop("Missing input: ", src, "/", basename(f))
  as.data.frame(data.table::fread(f, showProgress = FALSE, ...))
}
chr <- list(character = c("row_code", "col_code"))

# ---- 1. Inputs -----------------------------------------------------------------------------------------------------
tfp <- rd_norm("bls_tfp_detail", "tfp_index", colClasses = list(character = "naics"))
price <- rd_norm("bls_tfp_detail", "rd_price_index")
rd <- rd_norm("bea_nipa_rd_investment", "t50605_rd_lines")
AUTO3 <- c("3361", "3362", "3363")
rec <- cs_tfp_recipients(setdiff(sort(unique(tfp$naics)), AUTO3))
use_s <- rd_norm("bea_io_summary", "io_summary_use_before_redefinitions_pro", colClasses = chr)
imp_s <- rd_norm("bea_io_summary", "io_summary_import_matrix_before_redefinitions", colClasses = chr)
use_d <- rd_norm("bea_io_detail", "io_detail_use_before_redefinitions_pro", colClasses = chr)
obs <- cs_read_observations(cfg, c("bea_io_summary", "bls_ip_via_fred"))
go <- obs[obs$indicator_id == "io_sum.gross_output", ]
out97 <- obs[obs$indicator_id == "bls_ip.sectoral_output" & obs$period == "1997", ]
rm(obs)
say(nrow(rec), " recipient industries; productivity ", min(tfp$year), "-", max(tfp$year))

BROAD <- c("autos", "chemicals_pharma", "electronics", "aerospace", "other_mfg")
FINE <- c("autos", "pharma", "chemicals", "semiconductors", "computers_electronics", "aerospace", "other_mfg")
st <- lapply(c(d15 = .15, d10 = .10, d20 = .20), function(d)
  list(broad = cs_tfp_rd_stocks(rd, price, "broad", d), fine = cs_tfp_rd_stocks(rd, price, "fine", d)))

# Links
sup97 <- cs_tfp_weights_summary(use_s, rec, 1997, "supplier")
W <- list(supplier_1997 = sup97, supplier_1997_domestic = cs_tfp_weights_summary(use_s, rec, 1997, "supplier", imp_s),
          customer_1997 = cs_tfp_weights_summary(use_s, rec, 1997, "customer"),
          supplier_2007 = cs_tfp_weights_detail(use_d, rec, 2007), supplier_2017 = cs_tfp_weights_detail(use_d, rec, 2017))
W$both_1997 <- W$supplier_1997 + W$customer_1997
say("1997 link cells not shown by BEA and counted as 0: supplier ", attr(sup97, "not_shown"), ", customer ", attr(W$customer_1997, "not_shown"))

# Technology closeness: citations between primary CPC subclasses made by patents granted up to 1997. Aggregated inside
# DuckDB (memory limit, spill to disk) and cached as one small table.
pan <- cs_path(cfg, "normalized", "uspto_patentsview", "panels")
cite_f <- cs_path(cfg, "normalized", "bls_tfp_detail", "cpc_subclass_citations_to_1997.csv.gz")
if (!file.exists(cite_f) && all(file.exists(file.path(pan, c("patents.parquet", "citations.parquet"))))) {
  dir.create(file.path(tmp, "duck"), recursive = TRUE, showWarnings = FALSE)
  con <- DBI::dbConnect(duckdb::duckdb())
  for (s in c("SET memory_limit='3GB'", "SET threads=4", "SET preserve_insertion_order=false",
              sprintf("SET temp_directory='%s'", gsub("'", "''", file.path(tmp, "duck"))))) DBI::dbExecute(con, s)
  P <- sprintf("read_parquet('%s')", gsub("'", "''", file.path(pan, "patents.parquet")))
  C <- sprintf("read_parquet('%s')", gsub("'", "''", file.path(pan, "citations.parquet")))
  ct <- DBI::dbGetQuery(con, sprintf(
    "WITH a AS (SELECT patent_id, primary_subclass s FROM %s WHERE grant_year <= 1997 AND primary_subclass IS NOT NULL),
          c AS (SELECT citing_id, cited_id FROM %s WHERE citing_id IN (SELECT patent_id FROM a))
     SELECT x.s AS citing, y.s AS cited, count(*)::DOUBLE AS n FROM c JOIN a x ON c.citing_id = x.patent_id
     JOIN a y ON c.cited_id = y.patent_id GROUP BY 1, 2", P, C))
  DBI::dbDisconnect(con, shutdown = TRUE)
  cs_write_normalized(cfg, ct, "bls_tfp_detail", "cpc_subclass_citations_to_1997")
}
if (file.exists(cite_f)) {
  cites <- as.data.frame(data.table::fread(cite_f))
  W$technology_1997 <- cs_tfp_weights_tech(cites, rec)
  say(sprintf("technology closeness: %s citations to 1997; %d of %d recipients have a weight", format(sum(cites$n), big.mark = ","),
              sum(stats::complete.cases(W$technology_1997)), nrow(rec)))
} else say("patent panels not found: technology closeness not possible")

# R&D net investment per dollar of the source's output, for the rate-of-return form
codes <- list(chemicals_pharma = "325", electronics = "334", autos = "3361MV", aerospace = "3364OT",
              other_mfg = setdiff(.cs_tfp_mfg_groups, c("325", "334", "3361MV", "3364OT")))
inten <- do.call(rbind, lapply(names(codes), function(s) {
  a <- st$d15$broad[st$d15$broad$source == s, ]
  g <- go[go$classification_code %in% codes[[s]], ]
  y <- tapply(g$value, as.integer(g$period), function(v) if (length(v) == length(codes[[s]])) sum(v) else NA)
  data.frame(source = s, year = a$year, value = a$net_investment * a$price / 100 / as.numeric(y[as.character(a$year)]))
}))

# ---- 2. Models ---------------------------------------------------------------------------------------------------------
S <- list()
add <- function(id, role, note, w = "supplier_1997", years = c(1998, 2023), h = 1L, overlap = FALSE, lag = 1L, delta = "d15",
                sources = NULL, form = "growth", own = TRUE, industry_fe = TRUE, weighted = FALSE, drop_years = NULL,
                drop_group = NULL) {
  lev <- if (w %in% c("supplier_2007", "supplier_2017", "technology_1997")) "fine" else "broad"
  S[[id]] <<- list(id = id, role = role, note = note, w = w, years = years, h = h, overlap = overlap, lag = lag, delta = delta,
                   sources = if (is.null(sources)) (if (lev == "fine") FINE else BROAD) else sources, lev = lev, form = form,
                   own = own, industry_fe = industry_fe, weighted = weighted, drop_years = drop_years, drop_group = drop_group)
}
add("main", "main", "annual changes, 1997 supplier links, five sources together")
add("main_3y", "main", "3-year changes, non-overlapping blocks", h = 3L)
add("main_5y", "main", "5-year changes, non-overlapping blocks", h = 5L)
add("overlap_3y", "check", "3-year changes, overlapping", h = 3L, overlap = TRUE)
add("overlap_5y", "check", "5-year changes, overlapping", h = 5L, overlap = TRUE)
add("depr_10", "check", "R&D stock depreciation 10%", delta = "d10")
add("depr_20", "check", "R&D stock depreciation 20%", delta = "d20")
add("lag_0", "check", "R&D stock of the same year", lag = 0L)
add("lag_2", "check", "R&D stock two years earlier", lag = 2L)
add("domestic_links", "check", "1997 supplier links less imports", w = "supplier_1997_domestic")
add("customer_links", "check", "1997 customer links: share of the recipient group's product sold to each source", w = "customer_1997")
add("both_links", "check", "sum of 1997 supplier and customer links", w = "both_1997")
add("return_form", "check", "rate-of-return form: supplier link x net R&D investment per dollar of source output", form = "return")
add("detail_2007", "check", "2007 detail supplier links, seven sources, growth from 2008 (links precede sample)", w = "supplier_2007", years = c(2008, 2023))
add("detail_2007_3y", "check", "as detail_2007, 3-year changes, overlapping", w = "supplier_2007", years = c(2008, 2023), h = 3L, overlap = TRUE)
add("detail_2017_all_years", "check", "2017 detail supplier links, 1988-2023 (links do NOT precede sample)", w = "supplier_2017", years = c(1988, 2023))
add("links_1997_all_years", "check", "1997 supplier links, 1988-2023 (links do not precede the first ten years)", years = c(1988, 2023))
if (!is.null(W$technology_1997)) {
  add("technology", "check", "technology closeness from patent citations to 1997, seven sources", w = "technology_1997")
  add("technology_3y", "check", "as technology, 3-year changes, overlapping", w = "technology_1997", h = 3L, overlap = TRUE)
  add("technology_5y", "check", "as technology, 5-year changes, overlapping", w = "technology_1997", h = 5L, overlap = TRUE)
}
add("with_nonmfg", "check", "adds R&D of nonmanufacturing industries as a sixth source", sources = c(BROAD, "nonmfg"))
add("without_other_mfg", "check", "drops the 'other manufacturing' source", sources = setdiff(BROAD, "other_mfg"))
add("without_own", "check", "drops own R&D", own = FALSE)
add("no_industry_effects", "check", "year effects only", industry_fe = FALSE)
add("output_weighted", "check", "weighted by 1997 output", weighted = TRUE)
add("without_crisis_years", "check", "drops 2008-2010 and 2020-2021", drop_years = c(2008:2010, 2020:2021))
top <- rec$io_group[which.max(W$supplier_1997[, "autos"])]
add("without_most_linked", "check", paste0("drops the I-O group with the largest auto link (", top, ")"), drop_group = top)
for (h in c(3L, 5L)) add(sprintf("overlap_%dy_without_most_linked", h), "check_added_after", paste0("as overlap_", h, "y, without I-O group ", top),
                         h = h, overlap = TRUE, drop_group = top)
for (s in BROAD) add(paste0("alone_", s), "check", "one source at a time", sources = s)

ceiling_of <- function(form, spread) if (form == "return") 1 else if (is.na(spread) || spread <= 0) NA_real_ else 0.1 / spread
panel_of <- function(sp) {
  w <- W[[sp$w]][, sp$sources, drop = FALSE]
  r <- rec[stats::complete.cases(w), ]
  if (!is.null(sp$drop_group)) r <- r[r$io_group != sp$drop_group, ]
  w <- w[r$naics, , drop = FALSE]
  d <- cs_tfp_panel(tfp, st[[sp$delta]][[sp$lev]], w, r, sp$years, sp$h, sp$lag, sp$overlap, "own_fine", st[[sp$delta]]$fine, sp$form, inten)
  if (!is.null(sp$drop_years)) d <- d[!d$year %in% sp$drop_years, ]
  list(d = d, w = w, rec = r)
}
models <- list(); power <- list(); keep <- list()
for (sp in S) {
  p <- panel_of(sp); d <- p$d
  others <- setdiff(sp$sources, c("autos", "other_mfg", "nonmfg"))
  wt <- if (sp$weighted) out97$value[match(d$naics, out97$classification_code)] else NULL
  if (sp$weighted && anyNA(wt)) stop("missing 1997 output")
  f <- cs_tfp_fit(d, sp$sources, sp$own, industry_fe = sp$industry_fe, weights = wt, contrast = if ("autos" %in% sp$sources) others)
  z <- f$coef
  spread <- vapply(z$term, function(s) if (s %in% sp$sources) unname(diff(stats::quantile(p$w[, s], c(.1, .9)))) else NA_real_, 1)
  meta <- data.frame(spec = sp$id, spec_role = sp$role, change_years = sp$h, overlapping = sp$overlap,
                     years = paste(sp$years, collapse = "-"), links = sp$w, form = sp$form,
                     rd_lag = sp$lag, depreciation = as.numeric(sub("d", "0.", sp$delta)), n = nrow(d), industries = length(unique(d$naics)),
                     io_groups = length(unique(d$io_group)), periods = length(unique(d$year)))
  con_lo <- z$lo[z$term == "autos_minus_mean_of_others"]; if (!length(con_lo)) con_lo <- NA
  rank <- rep(NA_integer_, nrow(z)); k <- z$term %in% sp$sources; if (sum(k) > 1) rank[k] <- rank(-z$estimate[k])
  ceil <- mapply(ceiling_of, sp$form, spread)
  read <- vapply(seq_len(nrow(z)), function(i) if (z$term[i] == "autos") cs_tfp_reading(z$lo[i], z$hi[i], con_lo, ceil[i]) else NA_character_, "")
  mult <- if (sp$form == "return") 1 else spread
  models[[sp$id]] <- cbind(meta, z[, c("term", "estimate", "se", "lo", "hi", "p", "df", "interval_used")], rank_among_sources = rank,
    elasticity_high_vs_low_link = z$estimate * mult, elasticity_lo = z$lo * mult, elasticity_hi = z$hi * mult,
    z[, c("lo_ind_year", "hi_ind_year", "p_ind_year", "lo_group_year", "hi_group_year", "p_group_year", "lo_dk", "hi_dk", "p_dk")],
    reading = read, note = sp$note)
  sh <- do.call(rbind, lapply(sp$sources, function(s) cs_tfp_shocks(d, f, s, p$w, p$rec)))
  i <- match(sh$source, z$term)
  power[[sp$id]] <- cbind(meta[, c("spec", "spec_role", "change_years", "years", "links", "form")], sh, se = z$se[i], df = z$df[i],
    smallest_detectable_coefficient = z$mde_80pct[i], smallest_detectable_elasticity = z$mde_80pct[i] * mult[i],
    ceiling_coefficient = ceil[i], detectable_over_ceiling = z$mde_80pct[i] / ceil[i],
    design_can_see_ceiling = z$mde_80pct[i] <= ceil[i])
  keep[[sp$id]] <- list(p = p, f = f)
}
models <- do.call(rbind, models); power <- do.call(rbind, power)

# ---- 3. Permutation checks on the autos coefficient -----------------------------------------------------------------------
plain <- names(S)[vapply(S, function(sp) length(sp$sources) > 1 && sp$own && sp$industry_fe && !sp$weighted, NA)]
# a. National R&D series reassigned across the source industries, every permutation.
models$p_source_permutation <- NA_real_; models$n_permutations <- NA_integer_
for (id in plain) {
  b <- cs_tfp_permute(keep[[id]]$p$d, S[[id]]$sources)
  k <- models$spec == id & models$term == "autos"
  models$p_source_permutation[k] <- mean(abs(b) >= abs(models$estimate[k]) - 1e-9); models$n_permutations[k] <- length(b)
}
# b. The auto series replaced by its own values from earlier windows of the same length (from 1960 on).
models$p_earlier_windows <- NA_real_; models$n_windows <- NA_integer_
for (id in plain[vapply(S[plain], function(sp) sp$form == "growth", NA)]) {
  sp <- S[[id]]; d <- keep[[id]]$p$d; a <- st[[sp$delta]][[sp$lev]]; a <- a[a$source == "autos", ]
  g <- c(rep(NA, sp$h), 100 * diff(log(a$stock), lag = sp$h)); names(g) <- a$year; w <- keep[[id]]$p$w[, "autos"]
  shifts <- 0:(min(d$year) - sp$lag - min(a$year) - sp$h)
  b <- vapply(shifts, function(k) { x <- d; x$g_autos <- unname(g[as.character(d$year - sp$lag - k)]); x$p_autos <- w[d$naics] * x$g_autos
    f <- cs_tfp_fit(x, sp$sources)$coef; f$estimate[f$term == "autos"] }, 1)
  k <- models$spec == id & models$term == "autos"
  stopifnot(abs(b[1] - models$estimate[k]) < 1e-8)
  models$p_earlier_windows[k] <- mean(abs(b) >= abs(b[1]) - 1e-9); models$n_windows[k] <- length(b)
}

# ---- 4. Write -----------------------------------------------------------------------------------------------------------
models$unit_note <- paste("estimate: percentage points of total factor productivity growth per percentage point of R&D stock growth, per unit of link weight",
  "(growth form), or gross rate of return as a fraction (return form); elasticity_*: estimate x (90th - 10th percentile of the link weight), or the rate of return itself in the return form;",
  "own: coefficient on the recipient's own R&D line; lo, hi: 95% interval, wider of two-way clustering by industry and year or by I-O group and year; *_dk: Driscoll-Kraay, 3 lags; p_*: 0-1;",
  "reading follows the rule fixed before estimation and does not by itself take account of design strength: see design_can_see_ceiling and groups_effective in L6_power.csv")
power$unit_note <- paste("national_series: independent R&D series behind the coefficient; years: end years in the sample; years_effective: after persistence;",
  "groups_effective: recipient I-O groups carrying the link variation; weight_*: link weight, 0-1; rd_growth_*: percent per change period (growth form) or net R&D investment as percent of source output (return form);",
  "smallest_detectable_*: at 80% power, 5% two-sided; ceiling: elasticity 0.1 or 100% return; detectable_over_ceiling above 1 means the design cannot see an effect as large as the ceiling")
cs_write_table(cfg, models, "diagnostics", file.path(L_DIR, "L6_tfp_spillover_models.csv"))
cs_write_table(cfg, power, "diagnostics", file.path(L_DIR, "L6_power.csv"))
m <- models[models$term == "autos", ]
print(data.frame(m[, c("spec", "n", "periods")], est = signif(m$estimate, 3), lo = signif(m$lo, 3), hi = signif(m$hi, 3),
                 el = signif(m$elasticity_high_vs_low_link, 2), rank = m$rank_among_sources, reading = m$reading), row.names = FALSE)
say("done")
