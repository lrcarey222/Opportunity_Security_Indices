# Industrial Capability Space: helpers for tests B1 (use of auto knowledge) and B2 (the 2008-09 auto collapse) of the
# frozen plan docs/capability_space/AUTO_SPILLOVER_TEST_PLAN.md. Pure: SQL builders, models, reading rules; no IO.
# Fields come from cs_patent_fields.R; the B1 reading rule from cs_spillover_carryover.R (cs_sc_read, 2 of 3 cohorts).
#
# Conventions the plan leaves open, fixed here BEFORE any result was computed (28 December 2026):
#   Invented in  a patent is US-invented if more than half of its inventors with a known location are in the US, foreign
#                if fewer than half; at exactly half the first listed inventor with a known location decides. No known
#                location = no side, never guessed. Check: all inventors US against all inventors foreign.
#   Firm         PatentsView organization id. "Different firm" needs an organization on both patents and no id in common.
#                Check "firm_groups" also merges ids by carmaker group and by the first words of the name.
#   B1 sample    patents of the eight origins granted 1995-2012 with an organization and a known side.
#   B1 count     citing patent granted on or after the cited patent's date and within ten years of it, US-invented,
#                in another field of the plan's table ("other" counts as another field; no primary code does not), held by
#                a different firm, not marked as the examiner's. The source marks nothing before 2002; those are kept.
#   B1 main      as the plan's B1 text: own field = the field of the primary code. Shown beside it with its own label:
#                "no_vehicle_code", citing patents with any vehicle code left out for every origin.
#   B1 model     Poisson, fixed effects for grant year, claims (bins) and backward citations (bins); one group for autos
#                and one for the seven comparison origins, each split by US and foreign origin of the cited patent. The
#                statistic is US autos over US comparison. Clustered by the cited patent's largest organization.
#   B1 rank      place of US autos among the eight US origins in the same model with one group per origin.
#   B1 unrelated the same ratio counting only citations from pharmaceuticals and only from food; "clearly smaller" = the
#                95% interval of the gap (log scale, treated as independent) excludes zero for both.
#   First stage  counts are granted patents by application year, granted within 8 calendar years of filing in every year.
#                Passes only if US autos fell by 10% or more relative to BOTH the pooled US comparison fields and
#                foreign-invented autos (yearly averages 2009-11 over 2005-07).
#   B2 units     CPC subclasses of the primary code, leaving out every auto subclass, the rest of B60K, and B60L.
#   B2 exposure  citations made by US-invented patents granted 1998-2005. Numerator: to US-invented auto patents of a
#                different firm. Denominator: citations whose cited patent has a known field and side (from 1976 on).
#                Check: all citations as the denominator.
#   B2 model     Poisson on patents by subclass x side x application year 2000-2017, granted within 8 calendar years (the
#                most that every year up to 2017 can show), with subclass-year, subclass-side and side-year effects.
#                Side-year effects are added to the plan's list: without them any general US decline loads on exposure.
#                The model without them is reported too.
#   B2 post      exposure x US x 2009-2017 against 2000-2007; 2008 has its own term.
#   B2 flat      flat before 2008 = linear 2000-2007 trend not different from zero at 5% AND the joint test of the
#                2000-2006 event coefficients has p >= 0.05.
#   B2 similar   a comparison field shows a similar break if its post effect per standard deviation is negative, its
#                95% interval excludes zero and it is at least half as large as the autos effect.

CS_SK_ORIGINS <- c("autos", "aerospace", "metalworking_machinery", "electrical_equipment", "semiconductors", "computing",
                   "chemicals_polymers", "medical_devices")
CS_SK_COHORTS <- list("1995-2000" = 1995:2000, "2001-2006" = 2001:2006, "2007-2012" = 2007:2012)
CS_SK_VERSIONS <- c("main", "no_vehicle_code", "named_fields_only", "category_known_only", "examiner_included",
                    "firm_groups", "any_holder", "no_own_field_code")

.cs_sk_in <- function(x) paste0("(", paste0("'", x, "'", collapse = ", "), ")")

# --- patent attributes ------------------------------------------------------------------------------------------------
# First words of an organization name without punctuation, leading THE and legal forms; NULL if nothing is left.
cs_sk_sql_name_key <- function(col) {
  u <- sprintf("trim(regexp_replace(regexp_replace(upper(%s), '[^A-Z0-9]+', ' ', 'g'), '^ ?THE ', ''))", col)
  legal <- "( (INC|CORP|CORPORATION|CO|COMPANY|LTD|LIMITED|LLC|LP|PLC|AG|GMBH|SA|SPA|BV|NV|AB|OY|KK|KABUSHIKI|KAISHA))+$"
  long <- "^(\\S+ (OF|AND|DE|FOR|THE|INSTITUTE)( \\S+){0,2})"
  sprintf("nullif(CASE WHEN regexp_matches(%1$s, '%2$s') THEN regexp_extract(%1$s, '%2$s', 1) ELSE regexp_replace(regexp_extract(%1$s, '^(\\S+( \\S+)?)', 1), '%3$s', '') END, '')", u, long, legal)
}

# One row per organization: integer id, patents, group key. `G`: assignee_name, firm_group (carmaker groups).
cs_sk_sql_orgs <- function(F, G) paste0(
  "WITH o AS (SELECT assignee_id, min(organization) AS organization, CAST(count(DISTINCT patent_id) AS INTEGER) AS n_pat FROM ", F, " GROUP BY 1),\n",
  "g AS (SELECT assignee_name, min(firm_group) AS firm_group FROM ", G, " GROUP BY 1),\n",
  "k AS (SELECT o.*, coalesce('group: ' || g.firm_group, ", cs_sk_sql_name_key("o.organization"), ", 'id: ' || o.assignee_id) AS key\n",
  "  FROM o LEFT JOIN g ON o.organization = g.assignee_name)\n",
  "SELECT assignee_id, organization, n_pat, CAST(row_number() OVER (ORDER BY assignee_id) AS INTEGER) AS fid,\n",
  "  CAST(dense_rank() OVER (ORDER BY key) AS INTEGER) AS gid FROM k")

# One row per patent: dates, field, side of invention, organizations (lists of ids), largest organization.
cs_sk_sql_attr <- function(P, I, F, O) paste0(
  "WITH i AS (SELECT patent_id, count(*) FILTER (WHERE is_us IS NOT NULL) AS k, count(*) FILTER (WHERE is_us) AS u,\n",
  "    arg_min(is_us, inventor_sequence) FILTER (WHERE is_us IS NOT NULL) AS first_us FROM ", I, " GROUP BY patent_id),\n",
  "f AS (SELECT f.patent_id, list(DISTINCT o.fid) AS fids, list(DISTINCT o.gid) AS gids, -(max({'n': o.n_pat, 'f': -o.fid}).f) AS main_fid\n",
  "    FROM ", F, " f JOIN ", O, " o USING (assignee_id) GROUP BY f.patent_id)\n",
  "SELECT p.patent_id, p.grant_date, p.grant_year, p.filing_year, p.n_claims, p.primary_subclass AS subclass, p.field, p.any_vehicle,\n",
  "  CASE WHEN coalesce(i.k, 0) = 0 THEN NULL WHEN 2 * i.u > i.k OR (2 * i.u = i.k AND i.first_us) THEN 'US' ELSE 'foreign' END AS side,\n",
  "  CASE WHEN coalesce(i.k, 0) = 0 THEN NULL WHEN i.u = i.k THEN 'US' WHEN i.u = 0 THEN 'foreign' END AS side_strict,\n",
  "  f.fids, f.gids, f.main_fid\n",
  "FROM ", P, " p LEFT JOIN i USING (patent_id) LEFT JOIN f USING (patent_id)")

# Bit mask of the plan's fields present in ANY CPC position of a patent (for the check no_own_field_code).
cs_sk_field_bit <- function(field) as.integer(2^(match(field, cs_pf_fields()$field) - 1))
cs_sk_sql_field_mask <- function(cpc) paste0(
  "SELECT patent_id, bit_or(CASE fld ", paste(sprintf("WHEN '%s' THEN %d", cs_pf_fields()$field, cs_sk_field_bit(cs_pf_fields()$field)), collapse = " "),
  " ELSE 0 END) AS mask FROM (SELECT patent_id, ", cs_pf_sql_field("cpc_group"), " AS fld FROM ", cpc, ") GROUP BY patent_id")

# --- B1: pairs and counts ---------------------------------------------------------------------------------------------
# Cited patents of the B1 sample (an organization is required in the models, not here).
cs_sk_sql_cited <- function(A) paste0("SELECT * FROM ", A, " WHERE grant_year BETWEEN 1995 AND 2012 AND side IS NOT NULL AND field IN ", .cs_sk_in(CS_SK_ORIGINS))

# Every citation of a sample patent from a US-invented patent of another field within ten years, with one flag per rule.
# `M`: table with patent_id, mask (cs_sk_sql_field_mask) or NULL when it is not available.
cs_sk_sql_pairs <- function(C, A, M = NULL) paste0(
  "SELECT c.cited_id, d.field AS cited_field, d.side AS cited_side, d.grant_year AS cited_year, g.patent_id AS citing_id, g.field AS citing_field, g.subclass AS citing_subclass,\n",
  "  g.main_fid AS citing_fid,\n",
  "  d.fids IS NOT NULL AND g.fids IS NOT NULL AND NOT coalesce(list_has_any(d.fids, g.fids), FALSE) AS other_firm,\n",
  "  d.fids IS NOT NULL AND g.fids IS NOT NULL AND NOT coalesce(list_has_any(d.fids, g.fids), FALSE) AND NOT coalesce(list_has_any(d.gids, g.gids), FALSE) AS other_group,\n",
  "  c.by_examiner IS NOT DISTINCT FROM TRUE AS examiner, c.by_examiner IS NOT NULL AS category_known, coalesce(g.any_vehicle, TRUE) AS citing_vehicle,\n",
  if (is.null(M)) "  CAST(NULL AS BOOLEAN) AS own_code\n" else paste0("  (m.mask & (CASE d.field ", paste(sprintf("WHEN '%s' THEN %d", CS_SK_ORIGINS, cs_sk_field_bit(CS_SK_ORIGINS)), collapse = " "), " END)) <> 0 AS own_code\n"),
  "FROM ", C, " c JOIN (", cs_sk_sql_cited(A), ") d ON c.cited_id = d.patent_id\n",
  "JOIN (SELECT * FROM ", A, " WHERE side = 'US' AND field <> '", CS_PF_NO_PRIMARY, "' AND grant_year BETWEEN 1995 AND 2022) g ON c.citing_id = g.patent_id\n",
  if (!is.null(M)) paste0("LEFT JOIN ", M, " m ON c.citing_id = m.patent_id\n"),
  "WHERE g.field <> d.field AND g.grant_date >= d.grant_date AND g.grant_date <= d.grant_date + INTERVAL 10 YEAR")

# Rule (SQL condition on a row of the pairs) of each version.
cs_sk_rules <- function() c(
  main = "other_firm AND NOT examiner",
  no_vehicle_code = "other_firm AND NOT examiner AND NOT citing_vehicle",
  named_fields_only = "other_firm AND NOT examiner AND citing_field <> 'other'",
  category_known_only = "other_firm AND NOT examiner AND category_known",
  examiner_included = "other_firm",
  firm_groups = "other_group AND NOT examiner",
  any_holder = "NOT examiner",
  no_own_field_code = "other_firm AND NOT examiner AND NOT own_code",
  from_pharmaceuticals = "other_firm AND NOT examiner AND citing_field = 'pharmaceuticals'",
  from_food = "other_firm AND NOT examiner AND citing_field = 'food'")

# One row per sample patent with the count under every version (0 = none) and its number of backward citations.
cs_sk_sql_counts <- function(pairs, C, A) {
  r <- cs_sk_rules()
  paste0("WITH d AS (", cs_sk_sql_cited(A), "),\n",
         "n AS (SELECT cited_id, ", paste(sprintf("CAST(count(*) FILTER (WHERE %s) AS INTEGER) AS %s", r, names(r)), collapse = ",\n    "),
         "\n  FROM ", pairs, " GROUP BY cited_id),\n",
         "b AS (SELECT c.citing_id, CAST(count(*) AS INTEGER) AS n_back FROM ", C, " c SEMI JOIN d ON c.citing_id = d.patent_id GROUP BY c.citing_id)\n",
         "SELECT d.patent_id, d.field, d.side, d.grant_year, d.n_claims, d.main_fid, coalesce(b.n_back, 0) AS n_back,\n  ",
         paste(sprintf("coalesce(n.%1$s, 0) AS %1$s", names(r)), collapse = ", "),
         "\nFROM d LEFT JOIN n ON d.patent_id = n.cited_id LEFT JOIN b ON d.patent_id = b.citing_id")
}

cs_sk_bin_claims <- function(n) cut(n, c(-Inf, 5, 10, 15, 20, 30, Inf), labels = c("1-5", "6-10", "11-15", "16-20", "21-30", "31+"))
cs_sk_bin_back <- function(n) cut(n, c(-Inf, 0, 5, 10, 20, 50, Inf), labels = c("0", "1-5", "6-10", "11-20", "21-50", "51+"))

# --- B1: model ----------------------------------------------------------------------------------------------------------
# Collapse to cells within cluster: the Poisson estimates and the cluster-robust errors are unchanged.
cs_sk_cells <- function(d, version) {
  d <- data.table::as.data.table(d)
  d$y <- d[[version]]
  d[, list(y = sum(y), n = .N), by = c("field", "side", "grant_year", "claims_bin", "back_bin", "cluster")]
}

# Poisson with grant-year, claims and backward-citation effects. `by_field` FALSE: autos against the seven pooled.
# Returns rows with the log ratio of US autos to each comparison (and the unweighted mean of the seven when by_field).
cs_sk_fit <- function(cells, by_field = FALSE, controls = TRUE, us_only = FALSE) {
  cells <- data.table::as.data.table(cells)
  if (us_only) cells <- cells[cells$side == "US", ]
  g <- if (by_field) cells$field else ifelse(cells$field == "autos", "autos", "comparison")
  cells$grp <- factor(paste(g, cells$side, sep = "."))
  ref <- "autos.US"
  cells$grp <- stats::relevel(cells$grp, ref = ref)
  others <- if (by_field) setdiff(CS_SK_ORIGINS, "autos") else "comparison"
  bad <- function(why) data.frame(comparison = others, log_ratio = NA_real_, se = NA_real_, status = why, stringsAsFactors = FALSE)
  if (sum(cells$y[cells$field == "autos" & cells$side == "US"]) == 0) return(bad("not estimable: no citations to US auto patents"))
  f <- if (controls) y ~ grp | grant_year + claims_bin + back_bin else y ~ grp | grant_year
  m <- tryCatch(fixest::fepois(f, data = cells, offset = log(cells$n), cluster = cells$cluster, notes = FALSE, warn = FALSE, lean = TRUE),
                error = function(e) NULL)
  if (is.null(m) || !isTRUE(m$convStatus)) return(bad("not estimable: model did not converge"))
  b <- stats::coef(m); V <- stats::vcov(m)
  nm <- paste0("grp", others, ".US")
  have <- nm %in% names(b)
  # log(autos / other) = minus the coefficient of the other group
  out <- data.frame(comparison = others, log_ratio = ifelse(have, -b[nm], NA_real_), se = ifelse(have, sqrt(diag(V)[nm]), NA_real_),
                    status = ifelse(have, "estimated", "not estimable: no citations"), stringsAsFactors = FALSE)
  if (by_field && all(have)) {
    w <- rep(1 / length(nm), length(nm))
    out <- rbind(out, data.frame(comparison = "unweighted mean of the seven", log_ratio = -sum(w * b[nm]),
                                 se = sqrt(drop(t(w) %*% V[nm, nm] %*% w)), status = "estimated"))
  }
  rownames(out) <- NULL
  out
}

# Place of autos among the eight (1 = most cited), from the by-field rows.
cs_sk_rank <- function(fit) {
  r <- fit$log_ratio[fit$comparison %in% CS_SK_ORIGINS]
  if (length(r) != length(CS_SK_ORIGINS) - 1 || anyNA(r)) NA_integer_ else 1L + sum(r < 0)
}

# --- B2: exposure and counts --------------------------------------------------------------------------------------------
# Subclasses that are auto work by definition: every subclass of the auto field (so all of B60K) and B60L.
cs_sk_auto_subclasses <- function() unique(c(substr(.cs_pf_autos, 1, 4), "B60L"))

# Citations made by US-invented patents granted 1998-2005, by the citing patent's subclass. n_known: cited patent has a
# field and a side. x_<field>: cited patent US-invented, in the field, of a different firm. e_*: examiner's left out.
cs_sk_sql_exposure <- function(C, A) {
  num <- function(p, extra) paste(sprintf("CAST(count(*) FILTER (WHERE cited_side = 'US' AND cited_field = '%s' AND other_firm%s) AS INTEGER) AS %s_%s", CS_SK_ORIGINS, extra, p, CS_SK_ORIGINS), collapse = ",\n  ")
  known <- paste0("cited_side IS NOT NULL AND cited_field <> '", CS_PF_NO_PRIMARY, "'")
  paste0("SELECT subclass, CAST(count(DISTINCT citing_id) AS INTEGER) AS citing_patents, CAST(count(*) AS INTEGER) AS n_all,\n",
         "  CAST(count(*) FILTER (WHERE ", known, ") AS INTEGER) AS n_known, CAST(count(*) FILTER (WHERE ", known, " AND NOT ex) AS INTEGER) AS e_known,\n  ",
         num("x", ""), ",\n  ", num("e", " AND NOT ex"), "\n",
         "FROM (SELECT g.subclass, c.citing_id, c.by_examiner IS NOT DISTINCT FROM TRUE AS ex, d.side AS cited_side, d.field AS cited_field,\n",
         "    g.fids IS NOT NULL AND d.fids IS NOT NULL AND NOT coalesce(list_has_any(d.fids, g.fids), FALSE) AS other_firm\n",
         "  FROM ", C, " c JOIN (SELECT patent_id, subclass, fids FROM ", A, " WHERE side = 'US' AND subclass IS NOT NULL AND grant_year BETWEEN 1998 AND 2005) g ON c.citing_id = g.patent_id\n",
         "  LEFT JOIN (SELECT patent_id, side, field, fids FROM ", A, " WHERE grant_year <= 2005) d ON c.cited_id = d.patent_id)\nGROUP BY subclass")
}

# Patents by subclass, field, side and application year. n: granted within `lag` calendar years of filing.
cs_sk_sql_applications <- function(A, lag = 8L) {
  one <- function(side, cols) paste0("SELECT subclass, field, ", side, " AS side, filing_year AS year, ", cols, " FROM ", A,
    " WHERE subclass IS NOT NULL AND ", side, " IS NOT NULL AND filing_year BETWEEN 2000 AND 2017 GROUP BY ALL")
  ok <- sprintf("grant_year - filing_year <= %d", as.integer(lag))
  paste0("SELECT subclass, field, side, year, coalesce(a.n, 0) AS n, coalesce(a.n_any_lag, 0) AS n_any_lag, coalesce(a.n_no_vehicle, 0) AS n_no_vehicle, coalesce(b.n_strict, 0) AS n_strict\n",
         "FROM (", one("side", sprintf("count(*) FILTER (WHERE %1$s) AS n, count(*) AS n_any_lag, count(*) FILTER (WHERE %1$s AND NOT any_vehicle) AS n_no_vehicle", ok)), ") a\n",
         "FULL JOIN (", one("side_strict", sprintf("count(*) FILTER (WHERE %s) AS n_strict", ok)), ") b USING (subclass, field, side, year)")
}

# --- B2: first stage ------------------------------------------------------------------------------------------------------
# `counts`: field, side, year, n. Change of the yearly average 2009-11 over 2005-07 for US autos, alone and relative to
# the US comparison fields (pooled, each) and to foreign autos.
cs_sk_first_stage <- function(counts, need = 0.10) {
  avg <- function(fields, side, years) sum(counts$n[counts$field %in% fields & counts$side == side & counts$year %in% years]) / length(years)
  comp <- setdiff(CS_SK_ORIGINS, "autos")
  series <- c(list(list("US autos", "autos", "US"), list("US comparison fields, pooled", comp, "US"), list("foreign autos", "autos", "foreign"),
                   list("foreign comparison fields, pooled", comp, "foreign")), lapply(comp, function(f) list(paste("US", f), f, "US")))
  out <- do.call(rbind, lapply(series, function(s) data.frame(series = s[[1]], mean_2005_07 = avg(s[[2]], s[[3]], 2005:2007), mean_2009_11 = avg(s[[2]], s[[3]], 2009:2011))))
  out$ratio <- out$mean_2009_11 / out$mean_2005_07
  out$us_autos_relative_to_series <- ifelse(out$series == "US autos", NA, out$ratio[1] / out$ratio)
  out$role <- ifelse(out$series == "US autos", "tested", ifelse(out$series %in% c("US comparison fields, pooled", "foreign autos"), "sets the rule", "shown beside"))
  out$fell_by_10_percent <- out$us_autos_relative_to_series <= 1 - need
  rule <- out$fell_by_10_percent[out$role == "sets the rule"]
  attr(out, "passes") <- all(rule)
  out
}

# --- B2: panel and models ---------------------------------------------------------------------------------------------------
# Balanced subclass x side x year panel with exposure (a share, 0-1). A subclass-side-year without patents is a true zero.
cs_sk_panel <- function(apps, exposure, value = "n", years = 2000:2017) {
  a <- data.table::as.data.table(apps); e <- data.table::as.data.table(exposure)
  a$v <- a[[value]]
  a <- a[a$subclass %in% e$subclass & a$year %in% years, list(n = sum(v)), by = c("subclass", "side", "year")]
  p <- data.table::CJ(subclass = sort(unique(e$subclass)), side = c("US", "foreign"), year = as.integer(years))
  p <- merge(p, a, by = c("subclass", "side", "year"), all.x = TRUE)
  p$n[is.na(p$n)] <- 0
  p <- merge(p, e, by = "subclass")
  p$us <- as.integer(p$side == "US")
  p[order(p$subclass, p$side, p$year), ]
}

.cs_sk_fe <- c("subclass^year", "subclass^side", "side^year")

# One model. terms: "event" (year dummies, base 2007), "post" (2008; 2009-2017), "split" (2008; 2009-11; 2012-17) or
# "trend" (linear, years up to 2007). `x`: exposure columns interacted (each with the terms). estimator: "poisson", or
# "ols" on log(US / foreign) with subclass and year effects (years without patents on one side are dropped).
# `trends`: subclass-side linear trends. Returns one row per term and exposure column: estimate, se, plus model attributes.
cs_sk_b2 <- function(panel, terms = c("post", "event", "split", "trend"), x = "exposure", estimator = c("poisson", "ols"), fe = .cs_sk_fe,
                     weight = NULL, trends = FALSE) {
  terms <- match.arg(terms); estimator <- match.arg(estimator)
  p <- data.table::as.data.table(panel)
  if (terms == "trend") p <- p[p$year <= 2007, ]
  if (estimator == "ols") {
    w <- data.table::dcast(p, subclass + year ~ side, value.var = "n")
    p <- merge(p[p$side == "US", ], w, by = c("subclass", "year"))
    p <- p[p$US > 0 & p$foreign > 0, ]
    p$y <- log(p$US / p$foreign); p$z <- 1; fe <- c("subclass", "year")
  } else { p$y <- p$n; p$z <- p$us }
  years <- sort(unique(p$year))
  cut <- switch(terms,
    event = stats::setNames(lapply(setdiff(years, 2007), function(t) as.numeric(p$year == t)), paste0("y", setdiff(years, 2007))),
    post = list(y2008 = as.numeric(p$year == 2008), post = as.numeric(p$year >= 2009)),
    split = list(y2008 = as.numeric(p$year == 2008), post_2009_2011 = as.numeric(p$year %in% 2009:2011), post_2012_2017 = as.numeric(p$year >= 2012)),
    trend = list(trend = p$year - 2007))
  key <- expand.grid(term = names(cut), x = x, stringsAsFactors = FALSE)
  key$col <- paste0("v", seq_len(nrow(key)))
  for (i in seq_len(nrow(key))) p[[key$col[i]]] <- cut[[key$term[i]]] * p$z * p[[key$x[i]]]
  if (trends) fe <- c(fe, "subclass^side[year]")
  f <- stats::as.formula(paste("y ~", paste(key$col, collapse = " + "), "|", paste(fe, collapse = " + ")))
  if (!is.null(weight)) p$.w <- p[[weight]] else p$.w <- 1
  m <- tryCatch(if (estimator == "poisson") fixest::fepois(f, data = p, weights = p$.w, cluster = p$subclass, notes = FALSE, warn = FALSE)
                else fixest::feols(f, data = p, weights = p$.w, cluster = p$subclass, notes = FALSE, warn = FALSE), error = function(e) NULL)
  if (is.null(m)) return(NULL)
  # Terms the fixed effects absorb (one event year and the 2000-2007 trend under subclass-side trends) come back as NA.
  b <- stats::coef(m); V <- if (length(b)) stats::vcov(m) else matrix(0, 0, 0)
  i <- match(key$col, names(b))
  out <- data.frame(term = key$term, x = key$x, estimate = if (length(b)) unname(b)[i] else NA_real_, se = if (length(b)) unname(sqrt(diag(V)))[i] else NA_real_, stringsAsFactors = FALSE)
  attr(out, "vcov") <- V[intersect(key$col, colnames(V)), intersect(key$col, colnames(V)), drop = FALSE]
  attr(out, "n_obs") <- stats::nobs(m); attr(out, "n_subclasses") <- length(unique(p$subclass))
  out
}

# Joint test that the event coefficients of the years before 2007 are zero (chi-squared).
cs_sk_joint_pre <- function(event) {
  i <- which(event$term %in% paste0("y", 1990:2006))
  b <- event$estimate[i]; V <- attr(event, "vcov")[i, i, drop = FALSE]
  if (!length(i) || anyNA(b)) return(NA_real_)
  stats::pchisq(drop(t(b) %*% solve(V, b)), length(b), lower.tail = FALSE)
}

# --- B2: reading ---------------------------------------------------------------------------------------------------------------
# Does a comparison field show a break like the autos one? Both on the log scale per standard deviation of exposure.
cs_sk_similar_break <- function(est, se, est_autos) est < 0 & est + stats::qnorm(0.975) * se < 0 & est <= est_autos / 2

cs_sk_read_b2 <- function(first_stage_passes, est, se, flat_before, any_similar_break) {
  if (!isTRUE(first_stage_passes)) return("Uninformative")
  if (anyNA(c(est, se))) return("Can't tell")
  z <- stats::qnorm(0.975)
  if (est + z * se < 0 && isTRUE(flat_before) && identical(any_similar_break, FALSE)) return("Supports")
  if (est - z * se > 0) return("Counts against")
  "Can't tell"
}

cs_sk_verdict <- function(b1, b2) {
  if (b1 == "Supports" && b2 == "Supports") "Supported" else if (b1 == "Counts against" && b2 == "Counts against") "Contradicted" else "Mixed or unsettled"
}

# --- checks chosen AFTER the results were seen (diag_spillover_postreview.R) ----------------------------------------------------
# All citations of a B1 sample patent within ten years from US-invented patents, the cited patent's own field and firm
# included, without those marked as the examiner's.
cs_sk_sql_all_citations <- function(C, A) paste0(
  "SELECT c.cited_id AS patent_id, CAST(count(*) AS INTEGER) AS every_citation\nFROM ", C, " c JOIN (", cs_sk_sql_cited(A), ") d ON c.cited_id = d.patent_id\n",
  "JOIN (SELECT patent_id, grant_date FROM ", A, " WHERE side = 'US' AND grant_year BETWEEN 1995 AND 2022) g ON c.citing_id = g.patent_id\n",
  "WHERE c.by_examiner IS DISTINCT FROM TRUE AND g.grant_date >= d.grant_date AND g.grant_date <= d.grant_date + INTERVAL 10 YEAR GROUP BY 1")

# First stage of B2 with some comparison fields left out, from the rows of L5_first_stage.csv (main version): change of US
# auto applications over the change of the remaining US comparison fields pooled.
cs_sk_first_stage_without <- function(fs, drop = character()) {
  keep <- paste("US", setdiff(CS_SK_ORIGINS, c("autos", drop)))
  a <- fs[fs$series == "US autos", ]; k <- fs[fs$series %in% keep, ]
  if (nrow(a) != 1 || nrow(k) != length(keep)) stop("First-stage rows missing or repeated")
  (a$mean_2009_11 / a$mean_2005_07) / (sum(k$mean_2009_11) / sum(k$mean_2005_07))
}
