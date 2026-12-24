# Industrial Capability Space: US granted patents (PatentsView disambiguated tables). Pure transforms (no IO).
# Inputs are data.frames/data.tables already read by scripts/capability_space/fetch_patents.R.
# Conventions: patent ids are kept as integers for utility patents only (PatentsView ids that are all
# digits); design (D), plant (PP), reissue (RE), SIR (H) and defensive (T) ids are dropped upstream.

# Integer id for utility patents; NA for anything with a letter prefix.
cs_patents_numeric_id <- function(x) {
  x <- as.character(x)
  out <- rep(NA_integer_, length(x))
  ok <- !is.na(x) & grepl("^[0-9]+$", x)
  out[ok] <- suppressWarnings(as.integer(x[ok]))
  out
}

# Year from 'YYYY-MM-DD'; implausible years (PatentsView has '1074-08-14' style typos) become NA.
cs_patents_year <- function(date, min_year = 1790L, max_year = 2100L) {
  y <- suppressWarnings(as.integer(substr(as.character(date), 1, 4)))
  y[!is.na(y) & (y < min_year | y > max_year)] <- NA_integer_
  y
}

# 5-year period label; bins anchored on `start` (1976 -> 1976-1980, 1981-1985, ...).
cs_patents_period5 <- function(year, start = 1976L) {
  b <- start + ((as.integer(year) - start) %/% 5L) * 5L
  ifelse(is.na(year) | year < start, NA_character_, paste0(b, "-", b + 4L))
}

# CPC main group ('H01M10/052' -> 'H01M10') and subclass ('H01M').
cs_patents_main_group <- function(cpc_group) sub("/.*$", "", as.character(cpc_group))
cs_patents_subclass <- function(cpc_group) substr(as.character(cpc_group), 1, 4)

# Longest-prefix match of CPC group codes (e.g. 'Y02T10/64') against the scope list
# (data/capability_space/concordances/patents_cpc_scope.csv: cpc_prefix, scope_id, ...).
# Returns the scope_id of the most specific matching prefix, NA when out of scope. Pass only the core set
# (cs_patents_scope_set(scope, "core")): overlay sets are matched with cs_patents_scope_match_all.
cs_patents_scope_match <- function(cpc_group, scope) {
  cpc_group <- as.character(cpc_group)
  out <- rep(NA_character_, length(cpc_group))
  ord <- order(-nchar(scope$cpc_prefix), scope$cpc_prefix)
  for (i in ord) {
    hit <- is.na(out) & startsWith(cpc_group, scope$cpc_prefix[i])
    hit[is.na(hit)] <- FALSE
    out[hit] <- scope$scope_id[i]
  }
  out
}

# Rows of one scope set. The scope file holds the original longest-prefix partition (scope_set 'core', also
# blank/NA or a file without the column) and overlay sets such as 'battery_stage' that are matched
# separately (cs_patents_scope_match_all), so adding an overlay never changes the core scope counts.
cs_patents_scope_set <- function(scope, set = "core") {
  if (!"scope_set" %in% names(scope)) return(if (identical(set, "core")) scope else scope[0, , drop = FALSE])
  s <- as.character(scope$scope_set)
  s[is.na(s) | !nzchar(s)] <- "core"
  scope[s == set, , drop = FALSE]
}

# Sort key for a CPC subgroup number. CPC subgroups order as decimal fractions ('36' < '362' < '38' <
# '5825' < '583' < '62'), so the digits are right-padded with zeros to a fixed width and compared as strings.
cs_patents_subgroup_key <- function(sub, width = 12L) {
  sub <- as.character(sub)
  out <- rep(NA_character_, length(sub))
  ok <- !is.na(sub) & grepl("^[0-9]+$", sub) & nchar(sub) <= width
  out[ok] <- paste0(sub[ok], strrep("0", width - nchar(sub[ok])))
  out
}

# All scopes that each CPC group code falls in (overlapping scopes allowed). Scope rows need scope_id,
# cpc_prefix and prefix_level; rows with prefix_level 'subtree' or 'range' also use cpc_range_end:
# - subtree / range: same main group as cpc_prefix and subgroup in [cpc_prefix, cpc_range_end) in CPC
#   decimal order; a blank cpc_range_end runs to the end of the main group. 'subtree' marks ranges checked
#   to equal one group plus all its CPC descendants; 'range' marks other contiguous runs of groups.
# - any other level: plain prefix match (startsWith), as in cs_patents_scope_match.
# Returns a data.frame(row = index into cpc_group, scope_id), one row per (code, matching scope).
cs_patents_scope_match_all <- function(cpc_group, scope) {
  cpc_group <- as.character(cpc_group)
  mg <- sub("/.*$", "", cpc_group)
  key <- cs_patents_subgroup_key(ifelse(grepl("/", cpc_group, fixed = TRUE), sub("^[^/]*/", "", cpc_group), NA_character_))
  end <- if ("cpc_range_end" %in% names(scope)) as.character(scope$cpc_range_end) else rep(NA_character_, nrow(scope))
  lvl <- as.character(scope$prefix_level)
  rows <- list()
  for (i in seq_len(nrow(scope))) {
    p <- as.character(scope$cpc_prefix[i])
    if (lvl[i] %in% c("subtree", "range")) {
      lo <- cs_patents_subgroup_key(sub("^[^/]*/", "", p))
      hit <- mg == sub("/.*$", "", p) & !is.na(key) & key >= lo
      if (!is.na(end[i]) && nzchar(end[i])) {
        if (sub("/.*$", "", end[i]) != sub("/.*$", "", p)) stop("cpc_range_end outside the main group of ", p)
        hit <- hit & key < cs_patents_subgroup_key(sub("^[^/]*/", "", end[i]))
      }
    } else {
      hit <- startsWith(cpc_group, p)
    }
    hit[is.na(hit)] <- FALSE
    if (any(hit)) rows[[length(rows) + 1]] <- data.frame(row = which(hit), scope_id = scope$scope_id[i], stringsAsFactors = FALSE)
  }
  if (!length(rows)) return(data.frame(row = integer(), scope_id = character(), stringsAsFactors = FALSE))
  out <- do.call(rbind, rows)
  out[order(out$row, out$scope_id), , drop = FALSE]
}

# ISO2 -> ISO3 with the curated concordance (iso2, iso3). Unknown or missing -> `unknown` ('XXX').
cs_patents_iso3 <- function(iso2, conc, unknown = "XXX") {
  m <- conc$iso3[match(as.character(iso2), conc$iso2)]
  m[is.na(m)] <- unknown
  m
}

# Inventor country shares per patent. `inv`: patent_id, country (one row per inventor). Returns one row
# per patent x country with whole = 1 (patent counted once for each country with >= 1 inventor) and
# frac = share of the patent's inventors located in that country (sums to 1 per patent).
cs_patents_inventor_shares <- function(inv) {
  dt <- data.table::as.data.table(inv)[, c("patent_id", "country"), with = FALSE]
  n <- dt[, .(n_country = .N), by = c("patent_id", "country")]
  n[, frac := n_country / sum(n_country), by = "patent_id"]
  n[, whole := 1]
  n[, c("patent_id", "country", "whole", "frac"), with = FALSE][]
}

# Count patents by code x year x country. `codes`: patent_id, code (distinct pairs; a patent with several
# codes is counted in each). `years`: patent_id, year. `shares`: output of cs_patents_inventor_shares.
# Patents with no inventor record get country `unknown` with whole = frac = 1.
cs_patents_count_by <- function(codes, years, shares, unknown = "XXX") {
  cd <- unique(data.table::as.data.table(codes)[, c("patent_id", "code"), with = FALSE])
  yr <- data.table::as.data.table(years)[!is.na(year), c("patent_id", "year"), with = FALSE]
  sh <- data.table::as.data.table(shares)
  miss <- setdiff(unique(cd$patent_id), sh$patent_id)
  if (length(miss)) sh <- rbind(sh, data.table::data.table(patent_id = miss, country = unknown, whole = 1, frac = 1))
  x <- merge(cd, yr, by = "patent_id")
  x <- merge(x, sh, by = "patent_id", allow.cartesian = TRUE)
  x[, .(whole = sum(whole), frac = sum(frac)), by = c("code", "year", "country")][order(code, year, country)]
}

# Co-classification counts. `codes`: patent_id, code (distinct). `periods`: patent_id, period.
# Returns code_a <= code_b pairs (diagonal = patents with the code) with n_patents per period, and
# frac_patents where each patent contributes 1 split evenly across its unordered pairs (incl. diagonal
# only when the patent has a single code).
cs_patents_cooccurrence <- function(codes, periods) {
  cd <- unique(data.table::as.data.table(codes)[, c("patent_id", "code"), with = FALSE])
  cd <- merge(cd, data.table::as.data.table(periods)[!is.na(period)], by = "patent_id")
  cd[, k := .N, by = "patent_id"]
  pairs <- merge(cd[, .(patent_id, period, k, code_a = code)], cd[, .(patent_id, code_b = code)],
                 by = "patent_id", allow.cartesian = TRUE)[code_a <= code_b]
  pairs[, w := ifelse(k == 1L, 1, ifelse(code_a == code_b, 0, 1 / (k * (k - 1) / 2)))]
  pairs[, .(n_patents = .N, frac_patents = sum(w)), by = c("period", "code_a", "code_b")][order(period, code_a, code_b)]
}

# Citation flows aggregated to code x code. `cites`: citing, cited (patent ids). `citing_codes` and
# `cited_codes`: patent_id, code (distinct). Cited patents without codes (pre-1976 or non-utility) get
# code `unclassified`. whole = citation counted once per (citing code, cited code) combination;
# frac = each citation split evenly over its code combinations (sums to the number of citations).
# `by`: optional extra grouping columns carried on `cites` (e.g. 'period'). Results are additive across
# disjoint blocks of citing patents, so callers can process large citation tables in blocks.
cs_patents_citation_flows <- function(cites, citing_codes, cited_codes, unclassified = "UNCLASSIFIED", by = NULL) {
  ct <- unique(data.table::as.data.table(cites)[, c("citing", "cited", by), with = FALSE], by = c("citing", "cited"))
  a <- data.table::as.data.table(citing_codes)[, .(citing = patent_id, code_citing = code)]
  b <- data.table::as.data.table(cited_codes)[, .(cited = patent_id, code_cited = code)]
  x <- merge(ct, unique(a), by = "citing", allow.cartesian = TRUE)
  x <- merge(x, unique(b), by = "cited", all.x = TRUE, allow.cartesian = TRUE)
  x[is.na(code_cited), code_cited := unclassified]
  x[, w := 1 / .N, by = c("citing", "cited")]
  x[, .(whole = .N, frac = sum(w)), by = c(by, "code_citing", "code_cited")][order(-whole)]
}

# Firm group for an assignee organisation name (case-insensitive regex list: firm_group, pattern).
cs_patents_firm_group <- function(org, groups) {
  org <- toupper(trimws(as.character(org)))
  out <- rep(NA_character_, length(org))
  for (i in seq_len(nrow(groups))) {
    hit <- is.na(out) & !is.na(org) & grepl(groups$pattern[i], org, perl = TRUE, ignore.case = TRUE)
    out[hit] <- groups$firm_group[i]
  }
  out
}

# PatentsView assignee_type codes (data dictionary). 1x = part interest; keep the base type.
cs_patents_assignee_type <- function(code) {
  code <- suppressWarnings(as.integer(code))
  base <- ifelse(!is.na(code) & code >= 10, code %% 10, code)
  lab <- c(`1` = "unassigned", `2` = "us_company", `3` = "foreign_company", `4` = "us_individual",
           `5` = "foreign_individual", `6` = "us_federal_government", `7` = "foreign_government",
           `8` = "us_county_government", `9` = "us_state_government")
  out <- unname(lab[as.character(base)])
  out[is.na(out)] <- "unknown"
  out
}

# Counts (code, year, country, whole, frac) -> long rows ready for cs_make_observations(). `measure`
# picks the column; `indicator_id` names it; classification code '' or NA -> system NONE.
cs_patents_counts_to_obs <- function(counts, measure, indicator_id, series_id, unknown = "XXX") {
  d <- data.table::as.data.table(counts)
  code <- as.character(d$code)
  none <- is.na(code) | !nzchar(code) | code == "ALL"
  data.frame(
    indicator_id = indicator_id,
    geo_id = d$country,
    geo_level = "country",
    classification_system = ifelse(none, "NONE", "CPC_PATENT"),
    classification_code = ifelse(none, NA_character_, code),
    period = as.character(d$year),
    period_type = "annual",
    value = d[[measure]],
    unit = "patents",
    price_basis = "not_applicable",
    source_series_id = series_id,
    quality_flag = ifelse(d$country == unknown, "caution", "good"),
    quality_note = ifelse(d$country == unknown, "Inventor location missing or not disambiguated (geo XXX)", NA_character_),
    stringsAsFactors = FALSE
  )
}

# Modal (most frequent) country per id, ignoring missing/blank countries; ties broken alphabetically.
# PatentsView assignee locations are per patent and include geocoding errors (e.g. a Japanese automaker
# placed in SSD or PRK on a handful of patents), so firm-level tables use the modal country. `w` optional
# weights (e.g. patent counts). Returns a vector aligned with `id` (NA when no country is known).
cs_patents_modal_country <- function(id, country, w = NULL) {
  d <- data.table::data.table(id = id, country = as.character(country), w = if (is.null(w)) 1 else w)
  k <- d[!is.na(country) & nzchar(country), .(w = sum(w)), by = c("id", "country")]
  data.table::setorderv(k, c("id", "w", "country"), c(1L, -1L, 1L))
  m <- k[, .(modal = country[1]), by = "id"]
  m$modal[match(id, m$id)]
}

# Scope layers. Each technology pilot keeps its own exclusive longest-prefix hierarchy in
# patents_cpc_scope.csv: rows whose scope_id starts with a registered prefix (GRD- -> grid) form that
# layer; all other rows are the original auto/EV layer. Within a layer a CPC row matches at most one
# scope id (longest prefix); across layers it can match one per layer, so overlapping rows (e.g.
# ADJ-H02J3 and GRD-H02J3, MAT-C22C and GRD-C22C38) never steal codes from each other. Domains must
# belong to a single layer (cs_patents_scope_check), so domain counts never count a patent twice.
# Layers divide the core scope set only: take cs_patents_scope_set(scope, "core") first. The battery supply-chain
# overlay (scope_set battery_stage, ids BSC-) is matched separately and may overlap; its ids get their own label
# here so that they can never be read as auto rows, even from the unfiltered file.
cs_patents_scope_layer <- function(scope_id, prefixes = c(`GRD-` = "grid", `BSC-` = "battery_stage"), default = "auto") {
  scope_id <- as.character(scope_id)
  out <- rep(default, length(scope_id))
  for (p in names(prefixes)) out[!is.na(scope_id) & startsWith(scope_id, p)] <- prefixes[[p]]
  out
}

# Longest-prefix match within each layer. Returns a data.frame with one row per hit: row (index into
# cpc_group), scope_id, layer. A CPC code can appear once per layer; codes out of scope are absent.
cs_patents_scope_match_layered <- function(cpc_group, scope, layer = cs_patents_scope_layer(scope$scope_id)) {
  res <- lapply(sort(unique(layer)), function(l) {
    sid <- cs_patents_scope_match(cpc_group, scope[layer == l, , drop = FALSE])
    hit <- which(!is.na(sid))
    data.frame(row = hit, scope_id = sid[hit], layer = rep(l, length(hit)), stringsAsFactors = FALSE)
  })
  do.call(rbind, c(list(data.frame(row = integer(), scope_id = character(), layer = character(),
                                   stringsAsFactors = FALSE)), res))
}

# Integrity checks on the scope list: duplicated scope ids, the same prefix twice in one layer (the
# second row could never match) and domains used in more than one layer. Returns a data.frame of
# issues (check, detail); zero rows when clean.
cs_patents_scope_check <- function(scope, layer = cs_patents_scope_layer(scope$scope_id)) {
  iss <- list()
  d <- unique(scope$scope_id[duplicated(scope$scope_id)])
  if (length(d)) iss[[length(iss) + 1]] <- data.frame(check = "duplicate_scope_id", detail = d)
  key <- paste(layer, scope$cpc_prefix)
  d <- unique(key[duplicated(key)])
  if (length(d)) iss[[length(iss) + 1]] <- data.frame(check = "duplicate_prefix_in_layer", detail = d)
  nl <- tapply(layer, scope$domain, function(x) length(unique(x)))
  d <- names(nl)[nl > 1]
  if (length(d)) iss[[length(iss) + 1]] <- data.frame(check = "domain_in_several_layers", detail = d)
  do.call(rbind, c(list(data.frame(check = character(), detail = character())), iss))
}

# Scope sets: which layers go into the patent-level tables (patents in scope, co-classification, citation
# flows, firm groups). Each technology spec names its set (networks.yml D$patent_scope: layers, table_suffix).
# `scopes`: list of those blocks, one per technology. The set with suffix "" is the auto layer alone, so the
# original table names keep their content when a layer is added; other sets are written as <table><suffix>.
# Returns the distinct sets, "" first, each list(suffix, layers). Stops when a layer
# is unknown, one suffix stands for two layer sets, or the "" set is missing.
cs_patents_scope_sets <- function(scopes, known_layers) {
  out <- list(); suffixes <- character()
  for (s in Filter(Negate(is.null), scopes)) {
    ly <- sort(unique(as.character(unlist(s$layers))))
    sx <- if (is.null(s$table_suffix)) "" else as.character(s$table_suffix)
    if (!length(ly) || !all(ly %in% known_layers))
      stop("patent_scope: unknown or empty layers: ", paste(ly, collapse = ", "))
    i <- match(sx, suffixes)
    if (is.na(i)) {
      suffixes <- c(suffixes, sx)
      out[[length(out) + 1]] <- list(suffix = sx, layers = ly)
    } else if (!identical(out[[i]]$layers, ly)) {
      stop("patent_scope: table_suffix '", sx, "' is used for two different layer sets")
    }
  }
  if (!"" %in% suffixes) stop("patent_scope: no technology uses table_suffix ''")
  out[order(suffixes != "", suffixes)]
}

# Normalized table name for a scope set.
cs_patents_scope_table <- function(table, scope = NULL) {
  paste0(table, if (is.null(scope$table_suffix)) "" else scope$table_suffix)
}

# Domains whose scope rows sit in the given layers.
cs_patents_layer_domains <- function(scope, layers, layer = cs_patents_scope_layer(scope$scope_id)) {
  sort(unique(as.character(scope$domain[layer %in% layers])))
}
