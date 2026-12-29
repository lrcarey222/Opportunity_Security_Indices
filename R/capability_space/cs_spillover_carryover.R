# Industrial Capability Space: helpers for tests A1 (inventors) and A2 (firms) of the frozen plan
# docs/capability_space/AUTO_SPILLOVER_TEST_PLAN.md. Pure: SQL builders, sample rules, models, reading rules; no IO.
# Fields come from cs_patent_fields.R.
#
# Conventions the plan leaves open, fixed here BEFORE any result was computed:
#   Windows    w = 1..4 are the four origin windows; w + 1 is the outcome window; w = 0 is every grant before 2001.
#   "Ever before"  up to the end of the origin window, so a target patent inside the window also excludes.
#   Version    "outside_autos" (main) counts only target patents without any vehicle code, both as the outcome and
#              as the earlier target patents that exclude; "all_patents" counts every target patent in both places.
#              The check "strict_prior" excludes anyone with an earlier target patent of either kind.
#   A1 sample  an inventor is in origin O through patents on which the inventor's own location is the US. The outcome
#              and the activity test use the inventor's patents at any location.
#   A1 origin  one origin per inventor and window: the one of the eight with most of the inventor's US-located patents
#              in the window; a k-way tie counts 1/k in each. The check "any_membership" puts the inventor, with full
#              weight, in every origin where he or she has a patent.
#   A1 controls (all measured in the origin window): number of patents in any field; years from first grant to the end
#              of the window; patents of the inventor's main firm (the organization on most of the inventor's patents,
#              then the larger one, then the id). No organization is its own size bin and its own cluster.
#   A1 model   Poisson with a log link on the yes/no outcome (a rate ratio), clustered by main firm.
#   A2 sample  organizations of any type with 10+ patents in the window; US if more than half of the inventor-patent
#              rows with a known location are in the US. The firm need not be active in the next window.
#   A2 model   logit on the firm's share of patents in each of the eight origins (all other fields are the reference),
#              log patents, number of plan fields, share of US inventors and window. Every firm's shares are set in turn
#              to 100% of one origin; the statistic is the average predicted probability for autos less the mean over
#              the seven comparison origins, divided by the mean entry rate. The reading rules are written for ratios
#              around 1, so they are applied to 1 + that number.
#   Reading    "holds in a window" = the window's ratio is at least 1.25; the stricter reading (interval above 1 too) is
#              shown beside it. "Clearly smaller" = the 95% interval of the gap to the unrelated field (log scale in A1)
#              excludes zero, for pharmaceuticals and for food, treating the two estimates as independent.

CS_SC_ORIGINS <- c("autos", "aerospace", "metalworking_machinery", "electrical_equipment", "semiconductors",
                   "computing", "chemicals_polymers", "medical_devices")
CS_SC_TARGETS <- c("batteries", "grid_storage", "robotics", "defense")
CS_SC_UNRELATED <- c("pharmaceuticals", "food")
CS_SC_VERSIONS <- c("outside_autos", "all_patents")
CS_SC_MIN_RATIO <- 1.25

cs_sc_windows <- function() data.frame(w = 1:4, window = c("2001-2005", "2006-2010", "2011-2015", "2016-2020"),
                                       next_window = c("2006-2010", "2011-2015", "2016-2020", "2021-2025"),
                                       end = c(2005L, 2010L, 2015L, 2020L), stringsAsFactors = FALSE)

# --- SQL builders (DuckDB) ----------------------------------------------------------------------------------------
.cs_sc_in <- function(x) paste0("(", paste0("'", x, "'", collapse = ", "), ")")
cs_sc_sql_w <- function(col = "grant_year") sprintf("CAST(CASE WHEN %s < 2001 THEN 0 ELSE (%s - 2001) // 5 + 1 END AS TINYINT)", col, col)
.cs_sc_targets_all <- function() c(CS_SC_TARGETS, CS_SC_UNRELATED)
# m_ = outside autos, a_ = all patents
.cs_sc_target_counts <- function() {
  t <- .cs_sc_targets_all()
  paste(c(sprintf("CAST(count(*) FILTER (WHERE field = '%s' AND NOT any_vehicle) AS INTEGER) AS m_%s", t, t),
          sprintf("CAST(count(*) FILTER (WHERE field = '%s') AS INTEGER) AS a_%s", t, t)), collapse = ",\n  ")
}
.cs_sc_tcols <- function() { t <- .cs_sc_targets_all(); c(paste0("m_", t), paste0("a_", t)) }
# Earlier target patents (cumulative to the end of the window) and next-window target patents, from table `a` keyed by `id`, w.
.cs_sc_prior <- function(id) paste(sprintf("CAST(sum(%s) OVER (PARTITION BY %s ORDER BY w) AS INTEGER) AS prior_%s", .cs_sc_tcols(), id, .cs_sc_tcols()), collapse = ",\n  ")
.cs_sc_next <- function() paste(sprintf("coalesce(n.%s, 0) AS next_%s", .cs_sc_tcols(), .cs_sc_tcols()), collapse = ", ")

# Every (inventor, patent) pair, once, of the inventors with a US-located origin patent in one of the four windows.
cs_sc_sql_inventor_ids <- function(I, P) paste0(
  "SELECT inventor_id, CAST(row_number() OVER (ORDER BY inventor_id) AS INTEGER) AS iid FROM (SELECT DISTINCT i.inventor_id FROM ", I, " i JOIN ", P,
  " p USING (patent_id) WHERE i.is_us AND p.grant_year BETWEEN 2001 AND 2020 AND p.field IN ", .cs_sc_in(CS_SC_ORIGINS), ")")
cs_sc_sql_ip <- function(I, P, ids) paste0(
  "SELECT s.iid, i.patent_id, bool_or(coalesce(i.is_us, FALSE)) AS is_us, any_value(", cs_sc_sql_w("p.grant_year"), ") AS w, ",
  "any_value(p.grant_year) AS grant_year, any_value(p.field) AS field, any_value(p.any_vehicle) AS any_vehicle\n",
  "FROM ", I, " i JOIN ", ids, " s USING (inventor_id) JOIN ", P, " p USING (patent_id) GROUP BY s.iid, i.patent_id")

# One row per inventor and origin window with a US-located origin patent.
cs_sc_sql_inventor_windows <- function(ip) {
  o <- CS_SC_ORIGINS
  paste0("WITH a AS (SELECT iid, w, CAST(count(*) AS INTEGER) AS n_pat, min(grant_year) AS y0,\n  ",
         paste(sprintf("CAST(count(*) FILTER (WHERE is_us AND field = '%s') AS INTEGER) AS o_%s", o, o), collapse = ",\n  "), ",\n  ",
         .cs_sc_target_counts(), "\n  FROM ", ip, " GROUP BY iid, w),\n",
         "c AS (SELECT *, min(y0) OVER (PARTITION BY iid) AS first_year,\n  ", .cs_sc_prior("iid"), " FROM a)\n",
         "SELECT c.iid, c.w, c.n_pat, c.first_year, ", paste0("c.o_", o, collapse = ", "), ", n.iid IS NOT NULL AS active_next, ",
         paste0("c.prior_", .cs_sc_tcols(), collapse = ", "), ", ", .cs_sc_next(),
         "\nFROM c LEFT JOIN a n ON n.iid = c.iid AND n.w = c.w + 1\nWHERE c.w BETWEEN 1 AND 4 AND (", paste0("c.o_", o, collapse = " + "), ") > 0")
}

cs_sc_sql_firm_size <- function(FI, P) paste0(
  "SELECT f.assignee_id, ", cs_sc_sql_w("p.grant_year"), " AS w, CAST(count(DISTINCT f.patent_id) AS INTEGER) AS firm_patents FROM ", FI, " f JOIN ", P,
  " p USING (patent_id) WHERE p.grant_year BETWEEN 2001 AND 2020 GROUP BY ALL")
# Main firm of each inventor in each window.
cs_sc_sql_main_firm <- function(ip, FI, size) paste0(
  "WITH x AS (SELECT ip.iid, ip.w, f.assignee_id, sum(f.weight) AS n FROM ", ip, " ip JOIN ", FI, " f USING (patent_id) WHERE ip.w BETWEEN 1 AND 4 GROUP BY ALL)\n",
  "SELECT x.iid, x.w, max({'n': round(x.n, 6), 's': s.firm_patents, 'f': x.assignee_id}).f AS firm, max({'n': round(x.n, 6), 's': s.firm_patents, 'f': x.assignee_id}).s AS firm_patents\n",
  "FROM x JOIN ", size, " s USING (assignee_id, w) GROUP BY x.iid, x.w")

# For each inventor, window and target: is an organization on the next-window target patents also on one of the
# inventor's patents in the origin window? `same_word` compares only the first word of the names: an upper bound that
# catches firms split over several ids, and also joins unrelated firms that share a first word.
cs_sc_sql_moves <- function(ip, FI) {
  word <- "regexp_extract(upper(organization), '[A-Z0-9&]+')"
  one <- function(v, cond) paste0(
    "SELECT t.iid, t.w, t.field AS target, '", v, "' AS version, bool_or(coalesce(o.assignee_id IS NOT NULL, FALSE)) AS same_id, ",
    "bool_or(coalesce(ow.word IS NOT NULL, FALSE)) AS same_word, bool_or(t.assignee_id IS NOT NULL) AS target_has_org, ",
    "bool_or(h.iid IS NOT NULL) AS origin_has_org\nFROM t LEFT JOIN o ON o.iid = t.iid AND o.w = t.w AND o.assignee_id = t.assignee_id ",
    "LEFT JOIN ow ON ow.iid = t.iid AND ow.w = t.w AND ow.word = t.word LEFT JOIN h ON h.iid = t.iid AND h.w = t.w", cond, " GROUP BY ALL")
  paste0("WITH t AS (SELECT ip.iid, ip.w - 1 AS w, ip.field, ip.any_vehicle, f.assignee_id, ", word, " AS word FROM ", ip, " ip LEFT JOIN ", FI,
         " f USING (patent_id) WHERE ip.w BETWEEN 2 AND 5 AND ip.field IN ", .cs_sc_in(.cs_sc_targets_all()), "),\n",
         "o AS (SELECT DISTINCT ip.iid, ip.w, f.assignee_id, ", word, " AS word FROM ", ip, " ip JOIN ", FI, " f USING (patent_id) WHERE ip.w BETWEEN 1 AND 4),\n",
         "ow AS (SELECT DISTINCT iid, w, word FROM o WHERE word <> ''), h AS (SELECT DISTINCT iid, w FROM o)\n",
         one("outside_autos", " WHERE NOT t.any_vehicle"), "\nUNION ALL\n", one("all_patents", ""))
}

# One row per firm and origin window with at least `min_pat` patents: patents by field, target patents before and
# after, and inventor rows with a known / US location.
cs_sc_sql_firm_patents <- function(P, FI) paste0(
  "SELECT DISTINCT f.assignee_id, f.patent_id, ", cs_sc_sql_w("p.grant_year"), " AS w, p.field, p.any_vehicle FROM ", FI, " f JOIN ", P, " p USING (patent_id)")
cs_sc_sql_firm_windows <- function(fp, I, min_pat = 10L) {
  f <- cs_pf_fields()$field
  allf <- c(f, CS_PF_OTHER, CS_PF_NO_PRIMARY)
  paste0("WITH a AS (SELECT assignee_id, w, CAST(count(*) AS INTEGER) AS n_pat, CAST(count(DISTINCT field) FILTER (WHERE field <> '", CS_PF_NO_PRIMARY, "') AS INTEGER) AS n_fields,\n  ",
         paste(sprintf("CAST(count(*) FILTER (WHERE field = '%s') AS INTEGER) AS f_%s", allf, allf), collapse = ",\n  "), ",\n  ",
         .cs_sc_target_counts(), "\n  FROM ", fp, " GROUP BY assignee_id, w),\n",
         "c AS (SELECT *, ", .cs_sc_prior("assignee_id"), " FROM a),\n",
         "k AS (SELECT * FROM c WHERE w BETWEEN 1 AND 4 AND n_pat >= ", as.integer(min_pat), "),\n",
         "u AS (SELECT fp.assignee_id, fp.w, CAST(count(i.is_us) AS INTEGER) AS n_located, CAST(count(*) FILTER (WHERE i.is_us) AS INTEGER) AS n_us\n",
         "  FROM ", fp, " fp SEMI JOIN k ON k.assignee_id = fp.assignee_id AND k.w = fp.w JOIN ", I, " i USING (patent_id) GROUP BY 1, 2)\n",
         "SELECT k.assignee_id, k.w, k.n_pat, k.n_fields, ", paste0("k.f_", allf, collapse = ", "), ", coalesce(u.n_located, 0) AS n_located, coalesce(u.n_us, 0) AS n_us, ",
         "n.assignee_id IS NOT NULL AS active_next, ", paste0("k.prior_", .cs_sc_tcols(), collapse = ", "), ", ", .cs_sc_next(),
         "\nFROM k LEFT JOIN u ON u.assignee_id = k.assignee_id AND u.w = k.w LEFT JOIN a n ON n.assignee_id = k.assignee_id AND n.w = k.w + 1")
}

# --- samples ----------------------------------------------------------------------------------------------------
.cs_sc_bin <- function(x, lower, labels) factor(labels[findInterval(x, lower)], levels = labels)
cs_sc_bin_patents <- function(n) .cs_sc_bin(n, c(1, 2, 3, 5, 10, 20), c("1", "2", "3-4", "5-9", "10-19", "20+"))
cs_sc_bin_years <- function(y) .cs_sc_bin(y, c(0, 5, 10, 15, 20, 30), c("0-4", "5-9", "10-14", "15-19", "20-29", "30+"))
cs_sc_bin_firm <- function(n) {
  labels <- c("no organization", "1-9", "10-99", "100-999", "1000-9999", "10000+")
  out <- .cs_sc_bin(ifelse(is.na(n), 0, n), c(0, 1, 10, 100, 1000, 10000), labels)
  out
}

# Long table inventor-window x origin with a weight. `iv` has o_<origin> counts; rule as described at the top.
cs_sc_assign <- function(iv, rule = c("plurality", "any_membership")) {
  rule <- match.arg(rule)
  m <- as.matrix(as.data.frame(iv)[paste0("o_", CS_SC_ORIGINS)])
  hit <- if (rule == "plurality") m > 0 & m == do.call(pmax, as.data.frame(m)) else m > 0
  k <- if (rule == "plurality") rowSums(hit) else rep(1, nrow(m))
  ix <- which(hit, arr.ind = TRUE)
  data.frame(row = unname(ix[, 1]), origin = CS_SC_ORIGINS[ix[, 2]], weight = 1 / k[ix[, 1]], stringsAsFactors = FALSE)
}

.cs_sc_prefix <- function(version) switch(version, outside_autos = "m_", all_patents = "a_", stop("Unknown version: ", version))
# Status of each unit for one target: excluded, or at risk with outcome 0/1. `min_next` target patents make an entry.
# `need_active` drops units without a patent in the next window (A1); `strict` also excludes on vehicle target patents.
cs_sc_outcome <- function(d, target, version = "outside_autos", min_next = 1L, need_active = TRUE, strict = FALSE) {
  px <- .cs_sc_prefix(version)
  prior <- d[[paste0(if (strict) "prior_a_" else paste0("prior_", px), target)]]
  status <- ifelse(prior > 0, "prior_target", ifelse(need_active & !d$active_next, "inactive_next", "at_risk"))
  y <- as.integer(d[[paste0("next_", px, target)]] >= min_next)
  data.frame(status = status, y = ifelse(status == "at_risk", y, NA_integer_), stringsAsFactors = FALSE)
}

# US firm: more than half of the located inventor rows are in the US; NA when no inventor has a location.
cs_sc_us_firm <- function(n_us, n_located) ifelse(n_located > 0, n_us / n_located > 0.5, NA)

# --- A1 model -----------------------------------------------------------------------------------------------------
# `cells`: y (movers), n (inventors), g (group), w, bins and cluster. Poisson with offset log(n) on summed cells gives
# the same estimate and the same clustered interval as the person-level model.
CS_SC_BINS <- c("b_patents", "b_years", "b_firm")
.cs_sc_fe <- function(controls, one_window) {
  w <- if (one_window) character() else "w"
  fe <- switch(controls, bins = c(CS_SC_BINS, w), none = w, interacted = paste(c(CS_SC_BINS, w), collapse = "^"), stop("Unknown controls"))
  if (length(fe)) paste("|", paste(fe, collapse = " + ")) else ""
}
.cs_sc_fit <- function(rhs, cells, controls) {
  fml <- stats::as.formula(paste("y ~", rhs, .cs_sc_fe(controls, length(unique(cells$w)) == 1)))
  tryCatch(suppressWarnings(fixest::fepois(fml, data = cells, offset = ~log(n), cluster = ~cluster, notes = FALSE, glm.tol = 1e-9)),
           error = function(e) NULL)
}
.cs_sc_row <- function(contrast, est = NA_real_, se = NA_real_, note = "") data.frame(contrast = contrast, log_ratio = est, se = se, note = note, stringsAsFactors = FALSE)

# Rate of `tested` over the pooled rate of the other origins in `cells`.
cs_sc_ratio_pooled <- function(cells, tested, controls = "bins") {
  nm <- paste0(tested, " / pooled other seven")
  is_t <- cells$origin == tested
  if (sum(cells$y[is_t]) == 0 || sum(cells$y[!is_t]) == 0) return(.cs_sc_row(nm, note = "not estimable: no movers on one side"))
  cells$g <- as.integer(is_t)
  m <- .cs_sc_fit("g", cells, controls)
  if (is.null(m) || !isTRUE(m$convStatus)) return(.cs_sc_row(nm, note = "not estimable: model did not converge"))
  .cs_sc_row(nm, unname(stats::coef(m)["g"]), unname(sqrt(diag(stats::vcov(m)))["g"]))
}

# Rate of `tested` over each other origin, and over their unweighted (geometric) mean.
cs_sc_ratio_each <- function(cells, tested = "autos", controls = "bins") {
  others <- setdiff(CS_SC_ORIGINS, tested)
  ev <- tapply(cells$y, factor(cells$origin, CS_SC_ORIGINS), sum); ev[is.na(ev)] <- 0
  eqn <- paste0(tested, " / equal-weight mean of other seven")
  gone <- others[ev[others] == 0]; keep <- setdiff(others, gone)
  if (ev[tested] == 0 || !length(keep)) return(do.call(rbind, lapply(c(paste0(tested, " / ", others), eqn), .cs_sc_row, note = "not estimable: no movers on one side")))
  cells <- cells[cells$origin %in% c(tested, keep), ]
  for (k in keep) cells[[paste0("d_", k)]] <- as.integer(cells$origin == k)
  m <- .cs_sc_fit(paste0("d_", keep, collapse = " + "), cells, controls)
  if (is.null(m) || !isTRUE(m$convStatus)) return(.cs_sc_row(eqn, note = "not estimable: model did not converge"))
  b <- stats::coef(m)[paste0("d_", keep)]; V <- stats::vcov(m)[paste0("d_", keep), paste0("d_", keep), drop = FALSE]
  out <- lapply(seq_along(keep), function(i) .cs_sc_row(paste0(tested, " / ", keep[i]), -unname(b[i]), sqrt(V[i, i])))
  out <- c(out, lapply(gone, function(k) .cs_sc_row(paste0(tested, " / ", k), note = "not estimable: no movers on one side")))
  out <- c(out, list(if (length(gone)) .cs_sc_row(eqn, note = "not estimable: an origin has no movers") else .cs_sc_row(eqn, -mean(b), sqrt(sum(V)) / length(b))))
  do.call(rbind, out)
}

# --- A2 model -------------------------------------------------------------------------------------------------------
# Cluster-robust variance of a glm (scores summed by cluster, G / (G - 1) correction).
cs_sc_cluster_vcov <- function(X, resid, bread, cluster) {
  s <- rowsum(X * resid, cluster)
  G <- nrow(s)
  bread %*% crossprod(s) %*% bread * G / (G - 1)
}

# `d`: y, s_<origin> (shares 0-1), log_patents, n_fields, us_share, w, cluster. Returns, for each origin as the tested one,
# the change in entry probability against the mean of the other seven, as a ratio to the mean entry rate; and for `tested`
# against each other origin. link = "logit" (main) or "linear" (check).
cs_sc_firm_model <- function(d, tested = "autos", link = c("logit", "linear")) {
  link <- match.arg(link)
  sh <- paste0("s_", CS_SC_ORIGINS)
  X <- cbind(1, as.matrix(as.data.frame(d)[c(sh, "log_patents", "n_fields", "us_share")]))
  ws <- sort(unique(d$w))
  for (k in ws[-1]) X <- cbind(X, as.numeric(d$w == k))
  colnames(X) <- c("(Intercept)", sh, "log_patents", "n_fields", "us_share", if (length(ws) > 1) paste0("w", ws[-1]))
  ybar <- mean(d$y)
  bad <- function(note) data.frame(contrast = c(paste0(CS_SC_ORIGINS, " / mean of other seven"), paste0(tested, " / ", setdiff(CS_SC_ORIGINS, tested))),
                                   change = NA_real_, se_change = NA_real_, p_tested = NA_real_, p_comparison = NA_real_, mean_rate = ybar, note = note, stringsAsFactors = FALSE)
  if (sum(d$y) < 10) return(bad("not estimated: fewer than 10 entries"))
  fam <- if (link == "logit") stats::binomial() else stats::gaussian()
  m <- suppressWarnings(stats::glm.fit(X, d$y, family = fam, control = stats::glm.control(maxit = 100)))
  if (!m$converged || m$rank < ncol(X)) return(bad("not estimable: model did not converge"))
  b <- m$coefficients
  mu <- m$fitted.values
  W <- if (link == "logit") mu * (1 - mu) else rep(1, length(mu))
  bread <- tryCatch(solve(crossprod(X * sqrt(W))), error = function(e) NULL)
  if (is.null(bread)) return(bad("not estimable: singular information"))
  V <- cs_sc_cluster_vcov(X, d$y - mu, bread, d$cluster)
  # Average prediction, and its gradient, with every firm wholly in one origin.
  pg <- lapply(sh, function(k) {
    Z <- X; Z[, sh] <- 0; Z[, k] <- 1
    eta <- drop(Z %*% b)
    if (link == "logit") { p <- stats::plogis(eta); list(p = mean(p), g = colMeans(Z * (p * (1 - p)))) } else list(p = mean(eta), g = colMeans(Z))
  })
  p <- vapply(pg, `[[`, 0, "p"); g <- do.call(rbind, lapply(pg, `[[`, "g"))
  contrast <- function(nm, a) {
    gr <- drop(a %*% g)
    data.frame(contrast = nm, change = sum(a * p), se_change = sqrt(drop(gr %*% V %*% gr)), p_tested = sum(p[a > 0]),
               p_comparison = -sum((a * p)[a < 0]), mean_rate = ybar, note = "", stringsAsFactors = FALSE)
  }
  n <- length(sh); it <- match(tested, CS_SC_ORIGINS)
  out <- lapply(seq_len(n), function(i) { a <- rep(-1 / (n - 1), n); a[i] <- 1; contrast(paste0(CS_SC_ORIGINS[i], " / mean of other seven"), a) })
  out <- c(out, lapply(setdiff(seq_len(n), it), function(j) { a <- rep(0, n); a[it] <- 1; a[j] <- -1; contrast(paste0(tested, " / ", CS_SC_ORIGINS[j]), a) }))
  do.call(rbind, out)
}

# --- intervals and reading rules ---------------------------------------------------------------------------------
# Holm step-down: adjusted p-values, and for each estimate the interval at the level its rank is tested at.
cs_sc_holm <- function(est, se, alpha = 0.05) {
  p <- 2 * stats::pnorm(-abs(est / se))
  m <- sum(!is.na(p))
  lev <- alpha / (m - rank(p, ties.method = "first", na.last = "keep") + 1)
  z <- stats::qnorm(1 - lev / 2)
  data.frame(p = p, p_holm = stats::p.adjust(p, "holm"), holm_level = 1 - lev, lo = est - z * se, hi = est + z * se)
}

# The plan's table, applied to one main result. `windows` = the four window ratios (NA = not estimable, does not hold).
# `rank` = place of autos among the eight; `unrelated_clearly_smaller` = TRUE/FALSE/NA.
cs_sc_read <- function(ratio, lo, hi, windows, rank, unrelated_clearly_smaller, min_ratio = CS_SC_MIN_RATIO, need = 3L) {
  if (anyNA(c(ratio, lo, hi))) return("Can't tell")
  held <- sum(windows >= min_ratio, na.rm = TRUE)
  if (ratio >= min_ratio && lo > 1 && held >= need && isTRUE(rank <= 3) && isTRUE(unrelated_clearly_smaller)) return("Supports")
  if (hi < 1) return("Counts against")
  if (lo <= 1 && hi >= 1 && hi < min_ratio) return("No difference from other industries")
  "Can't tell"
}

# Is the unrelated ratio clearly below the target's? Estimates on the scale they are compared on; independent.
cs_sc_clearly_smaller <- function(est, se, est_u, se_u, z = stats::qnorm(0.975)) (est - est_u) - z * sqrt(se^2 + se_u^2) > 0

# Verdict on carry-over for one target from its A1 and A2 labels.
cs_sc_verdict <- function(a1, a2) {
  if (a1 == "Supports" && a2 == "Supports") "Supported"
  else if (a1 == "Counts against" && a2 == "Counts against") "Contradicted" else "Mixed or unsettled"
}

# --- checks chosen AFTER the results were seen (diag_spillover_postreview.R) ----------------------------------------
# Suggested by two reviews of the finished tests. They reuse the A1 sample, controls and clustering and change one thing
# each. They set no label.
CS_SC_HARDWARE <- c("aerospace", "metalworking_machinery", "electrical_equipment", "semiconductors")

# Who holds a patent: "carmaker", "large supplier" or "" (anyone else, or no organization). Names are matched to the
# patterns of patents_firm_groups.csv for the groups below, plus the carmakers and suppliers that file does not list.
# Small electric-vehicle start-ups are not on the list, so carmaker-held patents are, if anything, undercounted.
CS_SC_CARMAKER_GROUPS <- c("Toyota group", "General Motors", "Ford", "Hyundai Motor Group", "BYD", "Tesla", "Honda", "Nissan", "Volkswagen group", "BMW",
                           "Mercedes-Benz / Daimler", "Stellantis / FCA / PSA", "Rivian")
CS_SC_SUPPLIER_GROUPS <- c("Bosch", "Denso")
CS_SC_CARMAKER_EXTRA <- "^(KABUSHIKI KAISHA TOYOTA|HONDA|ATIEVA|LUCID (GROUP|MOTORS|USA)|FISKER|FARADAY ?& ?FUTURE|MAZDA MOTOR|SUBARU|RENAULT|VOLVO|DR\\. ING\\. H\\.? ?C\\.? F\\. PORSCHE)\\b"
CS_SC_SUPPLIER_EXTRA <- "^(BOSCH|DELPHI)\\b"
cs_sc_auto_holder <- function(organization, groups) {
  need <- c(CS_SC_CARMAKER_GROUPS, CS_SC_SUPPLIER_GROUPS)
  if (length(gone <- setdiff(need, groups$firm_group))) stop("Firm groups missing from the name file: ", paste(gone, collapse = ", "))
  x <- toupper(ifelse(is.na(organization), "", organization))
  hit <- function(g, extra) Reduce(`|`, lapply(c(groups$pattern[groups$firm_group %in% g], extra), grepl, x = x, perl = TRUE))
  ifelse(hit(CS_SC_CARMAKER_GROUPS, CS_SC_CARMAKER_EXTRA), "carmaker", ifelse(hit(CS_SC_SUPPLIER_GROUPS, CS_SC_SUPPLIER_EXTRA), "large supplier", ""))
}

# For each inventor, origin window and target: is any next-window target patent without a vehicle code held by nobody on
# the list? A patent counts as held by a carmaker when any of its organizations is one. `K`: organization, kind.
cs_sc_sql_target_holders <- function(ip, FI, K) paste0(
  "WITH h AS (SELECT f.patent_id, bool_or(k.kind = 'carmaker') AS car, bool_or(k.kind = 'large supplier') AS sup FROM ", FI, " f JOIN ", K, " k USING (organization) GROUP BY 1)\n",
  "SELECT ip.iid, CAST(ip.w - 1 AS TINYINT) AS w, ip.field AS target, bool_or(NOT coalesce(h.car, FALSE)) AS not_carmaker,\n",
  "  bool_or(NOT coalesce(h.car, FALSE) AND NOT coalesce(h.sup, FALSE)) AS not_auto_firm\n",
  "FROM ", ip, " ip LEFT JOIN h USING (patent_id) WHERE ip.w BETWEEN 2 AND 5 AND NOT ip.any_vehicle AND ip.field IN ", .cs_sc_in(.cs_sc_targets_all()), " GROUP BY 1, 2, 3")

# Rate of `tested` over the pooled rate of a chosen set of origins, refitted on those origins only.
cs_sc_ratio_against <- function(cells, comparison, tested = "autos") {
  if (!length(comparison) || length(bad <- setdiff(comparison, setdiff(CS_SC_ORIGINS, tested)))) stop("Not a comparison origin: ", paste(bad, collapse = ", "))
  r <- cs_sc_ratio_pooled(cells[cells$origin %in% c(tested, comparison), ], tested)
  r$contrast <- paste0(tested, " / ", paste(comparison, collapse = " + "))
  r
}

# How often `tested` ranks in the top `top` when the eight rates are redrawn from the clustered covariance of one model
# with a term per origin. `z`: standard normal draws, one column per comparison origin (passed in, so the result is fixed).
cs_sc_rank_chance <- function(cells, z, tested = "autos", top = 3L) {
  others <- setdiff(CS_SC_ORIGINS, tested)
  for (k in others) cells[[paste0("d_", k)]] <- as.integer(cells$origin == k)
  d <- paste0("d_", others)
  m <- .cs_sc_fit(paste(d, collapse = " + "), cells, "bins")
  if (is.null(m) || !isTRUE(m$convStatus) || !all(d %in% names(stats::coef(m)))) return(NA_real_)
  draws <- sweep(z %*% chol(stats::vcov(m)[d, d]), 2, stats::coef(m)[d], "+")
  mean(1 + rowSums(draws > 0) <= top)
}
