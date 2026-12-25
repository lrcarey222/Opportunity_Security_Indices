# Industrial Capability Space: pure helpers for diagnostics D (innovation profile), F (production network)
# and the patent / input-output / co-location relatedness methods of E (no IO).
# Reuses cs_analysis.R (cs_long_to_matrix, cs_cosine_rows, cs_method_agreement, ...).

# Default categorical order (validated reference palette; fixed order, never cycled) + neutral for "other".
CS_DIAG_NETWORKS_PALETTE <- c("#257de0", "#f47230", "#00b894", "#f2a600", "#ee7fac", "#008a17", "#6a4ce2", "#ec4647")
CS_DIAG_NETWORKS_OTHER <- "#9c9c9c"

# Inventor country -> reporting group (fractional counts are additive across groups).
cs_diag_networks_country_group <- function(iso3, keep = c("USA", "JPN", "KOR", "CHN", "DEU"), unknown = "XXX") {
  iso3 <- as.character(iso3)
  ifelse(iso3 %in% keep, iso3, ifelse(is.na(iso3) | iso3 == unknown, "unknown", "other"))
}

# Truncation flag: years after `last_complete` are incomplete (pending applications / citation lags).
cs_diag_networks_truncation_flag <- function(year, last_complete) {
  ifelse(is.na(year), NA_character_, ifelse(year > last_complete, "incomplete_recent", "complete"))
}

# Period label "2021-2025" -> its last year.
cs_diag_networks_period_end <- function(period) suppressWarnings(as.integer(sub("^.*-", "", as.character(period))))

# Does a ";"-separated code list contain any code matching one of `prefixes` (prefix match)?
cs_diag_networks_has_any <- function(codes, prefixes) {
  pat <- paste0("(^|;)(", paste(prefixes, collapse = "|"), ")")
  !is.na(codes) & grepl(pat, codes, perl = TRUE)
}

# Co-occurrence long table (code_a <= code_b, diagonal = patents with the code) -> full symmetric matrix.
cs_diag_networks_cooc_matrix <- function(cooc, value = "n_patents") {
  d <- data.frame(a = cooc$code_a, b = cooc$code_b, v = as.numeric(cooc[[value]]), stringsAsFactors = FALSE)
  off <- d[d$a != d$b, ]
  full <- rbind(d, data.frame(a = off$b, b = off$a, v = off$v, stringsAsFactors = FALSE))
  cs_long_to_matrix(full, "a", "b", "v")
}

# Association strength of co-classification links: n_ab / sqrt(n_a * n_b) (Salton cosine on counts).
cs_diag_networks_association <- function(n_ab, n_a, n_b) {
  den <- sqrt(as.numeric(n_a) * as.numeric(n_b))
  ifelse(is.na(den) | den == 0, NA_real_, n_ab / den)
}

# Links table from a symmetric co-occurrence matrix: one row per unordered off-diagonal pair.
cs_diag_networks_links <- function(m) {
  d <- diag(m)
  idx <- which(upper.tri(m) & m > 0, arr.ind = TRUE)
  out <- data.frame(code_a = rownames(m)[idx[, 1]], code_b = colnames(m)[idx[, 2]], n_patents = m[idx],
                    n_a = d[idx[, 1]], n_b = d[idx[, 2]], stringsAsFactors = FALSE)
  out$association <- cs_diag_networks_association(out$n_patents, out$n_a, out$n_b)
  out[order(-out$n_patents), ]
}

# Map a CPC subclass to a reporting group: explicit map first (named vector subclass -> group), then
# CPC section / class fallbacks.
cs_diag_networks_cpc_group <- function(code, map) {
  code <- as.character(code)
  out <- unname(map[code])
  sec <- substr(code, 1, 1); cls <- substr(code, 1, 3)
  fb <- ifelse(code == "UNCLASSIFIED", "unclassified (pre-1976 / non-utility)",
        ifelse(cls %in% c("B60", "B62"), "other vehicle subclasses (B60/B62)",
        ifelse(cls == "G06", "computing (G06)",
        ifelse(sec == "Y", "Y tagging schemes",
        ifelse(sec %in% c("A", "D", "E"), "other: A/D/E sections",
        ifelse(sec == "B", "other: B (operations, transport)",
        ifelse(sec == "C", "other: C (chemistry, metallurgy)",
        ifelse(sec == "F", "other: F (mechanical engineering)",
        ifelse(sec == "G", "other: G (physics)",
        ifelse(sec == "H", "other: H (electricity)", "other"))))))))))
  ifelse(is.na(out), fb, out)
}

# Aggregate rows of a matrix (e.g. co-occurrence or citation flows) to sectors. `mapping`: data.frame
# with sector_id, native_code. Only codes present in rownames(m) are used. Returns sectors x cols.
cs_diag_networks_sector_rows <- function(m, mapping) {
  mp <- mapping[mapping$native_code %in% rownames(m), ]
  sectors <- unique(mp$sector_id)
  out <- t(vapply(sectors, function(s) colSums(m[mp$native_code[mp$sector_id == s], , drop = FALSE]), numeric(ncol(m))))
  if (length(sectors) == 1) out <- matrix(out, nrow = 1)
  dimnames(out) <- list(sectors, colnames(m))
  out
}

# Output-weighted aggregation of direct-requirements columns to sectors: A_s = sum_j A[, j] g_j / sum g_j.
# `A`: commodity x industry coefficients; `g`: named industry output; returns commodity x sector.
cs_diag_networks_sector_columns <- function(A, g, mapping) {
  mp <- mapping[mapping$native_code %in% colnames(A) & mapping$native_code %in% names(g), ]
  sectors <- unique(mp$sector_id)
  out <- vapply(sectors, function(s) {
    j <- mp$native_code[mp$sector_id == s]
    w <- g[j]
    as.numeric(A[, j, drop = FALSE] %*% w) / sum(w)
  }, numeric(nrow(A)))
  if (!is.matrix(out)) out <- matrix(out, ncol = length(sectors))
  dimnames(out) <- list(rownames(A), sectors)
  out
}

# County co-location with withheld cells kept missing. `cty`: geo_id, sector_id, employment (NA = withheld,
# 0 = no establishments / reported zero). Each sector's employment is turned into shares of its reported
# total; similarity = Pearson correlation over counties where both sectors are non-missing, with the number
# of such counties. Pairs with fewer than `min_n` common counties get NA.
cs_diag_networks_colocation <- function(cty, min_n = 20) {
  m <- cs_long_to_matrix(cty[!is.na(cty$employment), ], "sector_id", "geo_id", "employment", fill_zero = TRUE)
  geos <- sort(unique(cty$geo_id)); secs <- sort(unique(cty$sector_id))
  full <- matrix(0, length(secs), length(geos), dimnames = list(secs, geos))
  full[rownames(m), colnames(m)] <- m
  na <- cty[is.na(cty$employment), ]
  if (nrow(na)) full[cbind(match(na$sector_id, secs), match(na$geo_id, geos))] <- NA
  sh <- full / rowSums(full, na.rm = TRUE)
  ok <- !is.na(sh)
  n <- ok %*% t(ok) + 0
  r <- suppressWarnings(stats::cor(t(sh), use = "pairwise.complete.obs"))
  r[n < min_n] <- NA
  list(similarity = r, n_common = n)
}

# Similarity matrix -> E_relatedness long format (upper triangle; a != b). `n_basis`: scalar or a
# matrix aligned with `s`.
cs_diag_networks_relatedness_long <- function(s, method, n_basis, note = "") {
  idx <- which(upper.tri(s), arr.ind = TRUE)
  nb <- if (is.matrix(n_basis)) n_basis[cbind(rownames(s)[idx[, 1]], colnames(s)[idx[, 2]])] else rep(n_basis, nrow(idx))
  out <- data.frame(sector_a = rownames(s)[idx[, 1]], sector_b = colnames(s)[idx[, 2]], similarity = s[idx],
                    method = method, n_basis = as.numeric(nb), note = note, stringsAsFactors = FALSE)
  out[order(out$sector_a, -out$similarity), ]
}

# E_relatedness long table (either triangle) -> full symmetric similarity matrix (NA where absent).
cs_diag_networks_long_to_sim <- function(d) {
  ids <- sort(unique(c(d$sector_a, d$sector_b)))
  s <- matrix(NA_real_, length(ids), length(ids), dimnames = list(ids, ids))
  s[cbind(d$sector_a, d$sector_b)] <- d$similarity
  s[cbind(d$sector_b, d$sector_a)] <- d$similarity
  diag(s) <- 1
  s
}

# Rank of each comparator under each method for one focal sector (1 = most similar).
cs_diag_networks_focal_ranks <- function(sims, focal) {
  out <- lapply(names(sims), function(mth) {
    s <- sims[[mth]]
    if (!focal %in% rownames(s)) return(NULL)
    v <- s[focal, setdiff(colnames(s), focal)]
    v <- v[!is.na(v)]
    if (!length(v)) return(NULL)
    data.frame(focal = focal, method = mth, sector = names(v), similarity = as.numeric(v),
               rank = rank(-v, ties.method = "min"), n_ranked = length(v), stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}

# Top-n rows within groups by a value column (base R).
cs_diag_networks_top_n <- function(df, by, value, n) {
  sp <- split(df, df[[by]])
  do.call(rbind, lapply(sp, function(d) utils::head(d[order(-d[[value]]), ], n)))
}

# --- technology specs (config/capability_space/technologies/<tech>/networks.yml) ---------------------------

# "--technology=<id>" from command-line arguments; `default` when absent or empty.
cs_diag_networks_parse_technology <- function(args, default = "auto") {
  a <- grep("^--technology=", args, value = TRUE)
  v <- if (length(a)) sub("^--technology=", "", a[length(a)]) else ""
  if (nzchar(v)) v else default
}

# Append a coverage note to a chart caption, wrapped to `width` characters. NULL / empty coverage leaves the
# caption unchanged.
cs_diag_networks_caption <- function(caption, coverage = NULL, width = 150) {
  if (is.null(coverage) || !nzchar(coverage)) return(caption)
  paste(c(caption, strwrap(coverage, width = width)), collapse = "\n")
}

# Rename values with a named map (old -> new); unmapped values are kept.
cs_diag_networks_rename <- function(x, map = NULL) {
  if (is.null(map) || !length(map)) return(x)
  map <- unlist(map)
  hit <- x %in% names(map)
  x[hit] <- unname(map[x[hit]])
  x
}

# Does `code` match one entry of a code spec: a character vector of codes, or a list with `pattern` (regex)?
cs_diag_networks_code_match <- function(codes, spec) {
  if (is.list(spec) && !is.null(spec$pattern)) grepl(spec$pattern, codes) else codes %in% unlist(spec)
}

# Final-demand column labels. `labels`: named list/vector; names starting with "^" are regexes, others exact
# codes; the first match wins; unmatched codes are returned unchanged.
cs_diag_networks_fd_label <- function(codes, labels) {
  out <- rep(NA_character_, length(codes))
  for (k in names(labels)) {
    hit <- is.na(out) & (if (startsWith(k, "^")) grepl(k, codes) else codes == k)
    out[hit] <- labels[[k]]
  }
  ifelse(is.na(out), codes, out)
}

# User group of each I-O use column: the first group in `groups` (named list of code specs, in order) that
# matches; then final-demand columns (`fd_codes`) get their final-demand label; anything else is `other`.
cs_diag_networks_user_group <- function(codes, groups, fd_codes, fd_labels, other = "Other industries") {
  out <- rep(NA_character_, length(codes))
  for (g in names(groups)) {
    hit <- is.na(out) & !codes %in% fd_codes & cs_diag_networks_code_match(codes, groups[[g]])
    out[hit] <- g
  }
  fd <- is.na(out) & codes %in% fd_codes
  out[fd] <- cs_diag_networks_fd_label(codes[fd], fd_labels)
  ifelse(is.na(out), other, out)
}

# Sum use-table columns into named channels. `U`: commodity x column matrix; `channels`: named list of column
# codes; `row`: commodity code(s) (summed). Returns channel, value, share of `total`.
cs_diag_networks_channel_sums <- function(U, row, channels, total) {
  row <- intersect(row, rownames(U))
  v <- vapply(channels, function(cols) sum(U[row, intersect(unlist(cols), colnames(U)), drop = FALSE]), numeric(1))
  data.frame(channel = names(channels), value = unname(v),
             share = if (is.na(total) || total == 0) NA_real_ else unname(v) / total, stringsAsFactors = FALSE)
}

# Domains written to the D1/D2 CSVs: those of `layers` (scope layers; NULL = all layers), restricted to `domains`
# when that list is given. `scope`: patents_cpc_scope.csv rows; `layer`: layer of each row.
cs_diag_networks_csv_domains <- function(scope, domains = NULL, layers = NULL, layer = rep(NA_character_, nrow(scope))) {
  d <- as.character(scope$domain)
  if (!is.null(layers)) d <- d[layer %in% unlist(layers)]
  d <- sort(unique(d))
  if (is.null(domains)) d else intersect(d, unlist(domains))
}
