# Industrial Capability Space: occupational diagnostics (Output C, Output E occupational methods, scored
# capability -> occupation concordance). Pure helpers (no IO); scripts/capability_space/diag_occupations.R
# does all reading and writing. Prefix cs_diag_occupations_.
#
# Conventions
#   - SOC codes are 'NN-NNNN'. A code ending in 0 is a SOC broad (or minor/major) group; 'X' is a wildcard
#     used by the Census OCCP -> SOC crosswalk (e.g. '51-20XX').
#   - Missing (not published / suppressed / not requested) stays NA; zero is only used where a source
#     reports zero or where a function documents that NA is filled for a geometric operation (cosine).

# SOC code (possibly with X wildcards or trailing-zero group codes) -> anchored regex over 'NN-NNNN'.
# '17-2141' -> '^17-2141$'; '17-2110' -> '^17-211[0-9]$'; '51-20XX' -> '^51-20[0-9][0-9]$'; '51-0000' -> '^51-[0-9]{4}$'.
cs_diag_occupations_soc_regex <- function(code) {
  code <- toupper(trimws(as.character(code)))
  vapply(code, function(cd) {
    if (is.na(cd) || !grepl("^[0-9]{2}-[0-9X]{4}$", cd)) return(NA_character_)
    ch <- strsplit(cd, "")[[1]]
    # trailing zeros of the 4-digit part become wildcards (group codes), X is a wildcard everywhere
    tail4 <- ch[4:7]
    k <- 4
    while (k >= 1 && tail4[k] %in% c("0", "X")) { tail4[k] <- "X"; k <- k - 1 }
    paste0("^", ch[1], ch[2], "-", paste(ifelse(tail4 == "X", "[0-9]", tail4), collapse = ""), "$")
  }, character(1), USE.NAMES = FALSE)
}

# Match source occupation codes to a universe of detailed SOC codes. `map` has columns from_code, to_code
# (one row per pair; several to_codes per from_code allowed). Returns from_code, soc (detailed, from the
# universe), n_match (number of universe codes the from_code reaches).
cs_diag_occupations_match_soc <- function(map, universe) {
  universe <- unique(as.character(universe))
  map <- unique(map[!is.na(map$to_code), c("from_code", "to_code")])
  rx <- cs_diag_occupations_soc_regex(map$to_code)
  out <- lapply(seq_len(nrow(map)), function(i) {
    if (is.na(rx[i])) return(NULL)
    hit <- universe[grepl(rx[i], universe)]
    if (!length(hit)) return(NULL)
    data.frame(from_code = map$from_code[i], soc = hit, stringsAsFactors = FALSE)
  })
  out <- unique(do.call(rbind, c(out, list(data.frame(from_code = character(), soc = character())))))
  if (nrow(out)) out$n_match <- as.integer(stats::ave(rep(1, nrow(out)), out$from_code, FUN = length))
  else out$n_match <- integer()
  out
}

# Allocation of source occupation codes to SOC major groups. If a from_code's to_codes fall in several
# major groups its weight is split equally and allocation = 'split'. Returns from_code, major, weight, allocation.
cs_diag_occupations_major_alloc <- function(map) {
  map <- unique(map[!is.na(map$to_code), c("from_code", "to_code")])
  map$major <- substr(map$to_code, 1, 2)
  u <- unique(map[, c("from_code", "major")])
  n <- stats::ave(rep(1, nrow(u)), u$from_code, FUN = length)
  u$weight <- 1 / n
  u$allocation <- ifelse(n > 1, "split", "single")
  rownames(u) <- NULL
  u
}

# Occupation-category flags from a SOC code (detailed, broad or with X). Definitions (documented in README):
#   engineering: SOC 17-2xxx (engineers) + 17-3xxx (drafters, engineering technicians)
#   stem: 11-3021, 11-9041, 11-9121, 15-xxxx, 17-xxxx, 19-1xxx, 19-2xxx, 19-4xxx (social sciences 19-3 excluded)
#   production: 51-xxxx; maintenance: 49-xxxx
cs_diag_occupations_flags <- function(soc) {
  soc <- toupper(as.character(soc))
  data.frame(soc = soc,
             engineering = grepl("^17-[23]", soc),
             stem = grepl("^(15-|17-|19-[124])", soc) | soc %in% c("11-3021", "11-9041", "11-9121"),
             production = grepl("^51-", soc),
             maintenance = grepl("^49-", soc),
             stringsAsFactors = FALSE)
}

# SOC major group labels (SOC 2018; titles stable since SOC 2000 for the groups used here).
cs_diag_occupations_major_labels <- function() {
  data.frame(major = c("11", "13", "15", "17", "19", "21", "23", "25", "27", "29", "31", "33", "35", "37", "39",
                       "41", "43", "45", "47", "49", "51", "53", "55"),
             major_label = c("Management", "Business & financial", "Computer & mathematical",
                             "Architecture & engineering", "Life, physical & social science",
                             "Community & social service", "Legal", "Education", "Arts, design & media",
                             "Healthcare practitioners", "Healthcare support", "Protective service",
                             "Food preparation", "Building & grounds", "Personal care", "Sales",
                             "Office & admin support", "Farming, fishing & forestry", "Construction & extraction",
                             "Installation, maintenance & repair", "Production", "Transportation & material moving",
                             "Military specific"),
             stringsAsFactors = FALSE)
}

# Location quotient: occupation share in an industry over its share in a reference population.
cs_diag_occupations_lq <- function(emp_occ_ind, emp_ind, emp_occ_ref, emp_ref) {
  s_i <- emp_occ_ind / emp_ind; s_r <- emp_occ_ref / emp_ref
  ifelse(is.na(s_r) | s_r <= 0, NA_real_, s_i / s_r)
}

# OEWS: reduce one industry's reported codes to non-overlapping SOC broad-group values.
# `e` has industry, soc, value (NA = requested but not published). Detailed and OEWS-aggregate codes are
# rolled up to their broad group ('NN-NNN0'); a reported broad value is preferred over the sum of its
# reported detailed codes (OEWS publishes broad aggregates alongside some detailed codes, so summing both
# would double count). Major ('NN-0000') and minor ('NN-N000') totals are excluded here.
cs_diag_occupations_oews_broad <- function(e) {
  e <- e[!grepl("^[0-9]{2}-(0000|[0-9]000)$", e$soc), , drop = FALSE]
  e$broad <- paste0(substr(e$soc, 1, 6), "0")
  e$is_broad <- e$soc == e$broad
  key <- paste(e$industry, e$broad)
  out <- lapply(split(e, key), function(d) {
    b <- d[d$is_broad & !is.na(d$value), ]
    det <- d[!d$is_broad & !is.na(d$value), ]
    v <- if (nrow(b)) b$value[1] else if (nrow(det)) sum(det$value) else NA_real_
    src <- if (nrow(b)) "broad_reported" else if (nrow(det)) "sum_of_detailed" else "not_published"
    data.frame(industry = d$industry[1], broad = d$broad[1], value = v, basis = src, stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, out)
  rownames(out) <- NULL
  out
}

# OEWS occupation-share vectors on a common basis. `e`: industry, soc, value with major-group rows
# ('NN-0000') and the all-occupations total ('00-0000'). The basis is the SOC broad groups requested for
# every industry (`requested`: industry, soc of all requested series) plus, per major group, a residual
# 'NN-other' = major total - sum of basis broad groups in that major group (floored at 0). Unpublished
# cells enter the cosine as 0 (counted in n_unpublished). Returns a long table industry, dim, share,
# and attributes n_basis.
cs_diag_occupations_oews_vectors <- function(e, requested) {
  inds <- unique(e$industry)
  req_b <- lapply(inds, function(i) {
    s <- requested$soc[requested$industry == i]
    s <- s[!grepl("^[0-9]{2}-(0000|[0-9]000)$", s)]
    unique(paste0(substr(s, 1, 6), "0"))
  })
  common <- Reduce(intersect, req_b)
  br <- cs_diag_occupations_oews_broad(e)
  br <- br[br$broad %in% common, ]
  tot <- e[e$soc == "00-0000", c("industry", "value")]
  names(tot)[2] <- "total"
  maj <- e[grepl("^[0-9]{2}-0000$", e$soc) & e$soc != "00-0000", c("industry", "soc", "value")]
  maj$major <- substr(maj$soc, 1, 2)
  rows <- list()
  for (i in inds) {
    t <- tot$total[tot$industry == i]
    b <- br[br$industry == i, ]
    bv <- stats::setNames(ifelse(is.na(b$value), 0, b$value), b$broad)
    bv <- bv[common[common %in% names(bv)]]
    miss <- setdiff(common, names(bv))
    bv[miss] <- 0
    m <- maj[maj$industry == i, ]
    res <- vapply(m$major, function(g) {
      mv <- m$value[m$major == g]
      if (is.na(mv)) return(0)
      max(0, mv - sum(bv[substr(names(bv), 1, 2) == g]))
    }, numeric(1))
    names(res) <- paste0(m$major, "-other")
    v <- c(bv, res)
    rows[[i]] <- data.frame(industry = i, dim = names(v), employment = as.numeric(v), share = as.numeric(v) / t,
                            n_unpublished = sum(is.na(b$value)) + length(miss) + sum(is.na(m$value)),
                            stringsAsFactors = FALSE)
  }
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  attr(out, "n_basis") <- length(unique(out$dim))
  out
}

# Aggregate native-code employment to sector ids. `emp`: native_code, occ, employment. `map`: sector_id,
# native_code. Several native codes per sector are summed; a native code used by several sectors is
# copied (callers must flag such sectors as sharing one vector).
cs_diag_occupations_to_sectors <- function(emp, map) {
  j <- merge(map[, c("sector_id", "native_code")], emp, by = "native_code")
  stats::aggregate(employment ~ sector_id + occ, data = j, FUN = sum)
}

# Split source-occupation employment across the detailed SOC codes it reaches (equal shares), so that
# cs_industry_profiles() can weight O*NET ratings. `emp`: industry, occ, employment; `match`: from_code,
# soc, n_match. Returns list(emp = industry, soc, employment; coverage = industry, emp_total, emp_matched,
# coverage) where coverage is the share of employment in occupations that reach at least one SOC code.
cs_diag_occupations_split_to_soc <- function(emp, match) {
  emp <- emp[!is.na(emp$employment) & emp$employment > 0, c("industry", "occ", "employment")]
  j <- merge(emp, match[, c("from_code", "soc", "n_match")], by.x = "occ", by.y = "from_code")
  j$employment <- j$employment / j$n_match
  tot <- stats::aggregate(employment ~ industry, data = emp, FUN = sum)
  mt <- if (nrow(j)) stats::aggregate(employment ~ industry, data = j, FUN = sum) else data.frame(industry = character(), employment = numeric())
  cov <- merge(tot, mt, by = "industry", all.x = TRUE, suffixes = c("_total", "_matched"))
  cov$employment_matched[is.na(cov$employment_matched)] <- 0
  names(cov) <- c("industry", "emp_total", "emp_matched")
  cov$coverage <- cov$emp_matched / cov$emp_total
  list(emp = stats::aggregate(employment ~ industry + soc, data = j, FUN = sum), coverage = cov)
}

# Industry x element profile matrix -> similarity. Each element is z-scored across the industries first
# (removing the profile shape common to all manufacturing), then rows are compared by cosine, which on
# centred data equals the Pearson correlation of deviations. Elements with zero variance are dropped.
cs_diag_occupations_profile_similarity <- function(p) {
  mu <- colMeans(p); sdv <- apply(p, 2, stats::sd)
  keep <- !is.na(sdv) & sdv > 0
  z <- sweep(sweep(p[, keep, drop = FALSE], 2, mu[keep], "-"), 2, sdv[keep], "/")
  s <- cs_cosine_rows(z)
  attr(s, "n_basis") <- sum(keep)
  s
}

# Resolve O*NET element names against the content model, restricted to id prefixes (e.g. '2.C.' for
# knowledge, c('2.A.', '2.B.') for skills). Returns name, element_id (NA when unresolved).
cs_diag_occupations_resolve <- function(names, cm, prefixes) {
  ok <- Reduce(`|`, lapply(prefixes, function(p) startsWith(cm$element_id, p)))
  cand <- cm[ok, ]
  # deepest element first, so a leaf wins over a same-named group (e.g. 2.C.10 'Transportation' is a leaf at depth 3)
  cand <- cand[order(-lengths(strsplit(cand$element_id, ".", fixed = TRUE))), ]
  data.frame(name = names, element_id = cand$element_id[match(tolower(trimws(names)), tolower(cand$element_name))],
             stringsAsFactors = FALSE)
}

# Scored vs curated occupations per capability. `scored`: capability_id, soc (SOC 2018 detailed), score, rank.
# `curated`: capability_id, soc. `all_scores`: capability_id, soc, score, pct_rank (percentile of the
# occupation's score among all scored occupations for that capability; 1 = top). Returns one row per
# capability with overlap counts and the curated codes that rank outside the top decile.
cs_diag_occupations_validation <- function(scored, curated, all_scores, low_pct = 0.9) {
  caps <- sort(unique(c(scored$capability_id, curated$capability_id)))
  rows <- lapply(caps, function(cp) {
    s <- unique(scored$soc[scored$capability_id == cp])
    cu <- unique(curated$soc[curated$capability_id == cp])
    a <- all_scores[all_scores$capability_id == cp, ]
    pr <- a$pct_rank[match(cu, a$soc)]
    low <- cu[!is.na(pr) & pr < low_pct]
    unscored <- cu[is.na(pr)]
    data.frame(capability_id = cp, n_curated = length(cu), n_scored_top = length(s),
               n_overlap = length(intersect(s, cu)),
               share_curated_in_top = if (length(cu)) length(intersect(s, cu)) / length(cu) else NA_real_,
               median_curated_pct_rank = if (any(!is.na(pr))) stats::median(pr, na.rm = TRUE) else NA_real_,
               curated_in_top = paste(intersect(cu, s), collapse = ";"),
               curated_low = paste(sprintf("%s(p%.0f)", low, 100 * pr[match(low, cu)]), collapse = ";"),
               curated_unscored = paste(unscored, collapse = ";"),
               stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

# Percentile rank of every occupation's capability score (mean z over the capability's elements), for
# validation of curated codes beyond the top-N. Same arithmetic as cs_capability_occupation_scores().
cs_diag_occupations_all_scores <- function(onet, cap_elements) {
  im <- onet[onet$scale_id == "IM" & onet$element_id %in% cap_elements$element_id, c("onetsoc_code", "element_id", "data_value")]
  im$data_value <- as.numeric(im$data_value)
  im$z <- stats::ave(im$data_value, im$element_id, FUN = function(x) (x - mean(x, na.rm = TRUE)) / stats::sd(x, na.rm = TRUE))
  out <- lapply(unique(cap_elements$capability_id), function(cp) {
    els <- cap_elements$element_id[cap_elements$capability_id == cp]
    s <- im[im$element_id %in% els, ]
    sc <- tapply(s$z, s$onetsoc_code, mean, na.rm = TRUE)
    n <- tapply(s$z, s$onetsoc_code, function(x) sum(!is.na(x)))
    sc <- sc[n == length(els)]
    data.frame(capability_id = cp, onetsoc_code = names(sc), score = as.numeric(sc),
               pct_rank = rank(as.numeric(sc)) / length(sc), stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}

# Descriptive transferability, kept at occupation level: for each of a capability's top scored occupations,
# the focal industries' share of that occupation's cross-industry employment (auto pilot: NAICS 3361-3363; grid
# pilot: NAICS 3353). The capability is a grouping label from the scored concordance only: no employment is summed
# to a capability (industry data are never assigned to capability nodes). `top`: capability_id, soc. `xind`: soc,
# employment (cross-industry; NA = not published). `focal`: soc, employment (NA = not published). The share is NA
# when either is unpublished. `tag` names the focal columns: employment_<tag>, <tag>_share (the auto run passes
# tag = "auto" so its committed column names employment_auto / auto_share stay unchanged).
cs_diag_occupations_transferability <- function(top, xind, focal, tag = "focal") {
  top <- unique(top[, c("capability_id", "soc")])
  j <- merge(merge(top, xind, by = "soc", all.x = TRUE), focal, by = "soc", all.x = TRUE, suffixes = c("_xind", "_focal"))
  j$focal_share <- ifelse(!is.na(j$employment_xind) & j$employment_xind > 0 & !is.na(j$employment_focal),
                          j$employment_focal / j$employment_xind, NA_real_)
  out <- j[order(j$capability_id, j$soc), c("capability_id", "soc", "employment_xind", "employment_focal", "focal_share")]
  names(out) <- cs_diag_occupations_tag_names(names(out), tag)
  rownames(out) <- NULL
  out
}

# Rename neutral 'focal' tokens in column names to a technology tag: emp_focal -> emp_<tag>,
# focal_share -> <tag>_share. Only whole '_'-separated tokens are replaced; tag = "focal" is the identity.
cs_diag_occupations_tag_names <- function(x, tag = "focal") {
  stopifnot(is.character(tag), length(tag) == 1L, grepl("^[A-Za-z][A-Za-z0-9]*$", tag))
  sub("(^|_)focal(_|$)", paste0("\\1", tag, "\\2"), x)
}

# --technology=<id> from command-line arguments (default `default`). Ids are lower-case letters, digits, '_'.
cs_diag_occupations_parse_technology <- function(args, default = "auto") {
  a <- grep("^--technology=", args, value = TRUE)
  if (!length(a)) return(default)
  tech <- sub("^--technology=", "", a[length(a)])
  if (!grepl("^[a-z][a-z0-9_]*$", tech)) stop("Invalid --technology value: '", tech, "'")
  tech
}

# Problems in a technologies/<tech>/occupations.yml spec (character(0) when complete).
cs_diag_occupations_spec_check <- function(spec) {
  need <- list(c("technology"), c("column_tag"), c("c1", "focal_industries"), c("c2", "industries"),
               c("c2", "occupations"), c("c2", "short_labels"), c("c3", "industries"), c("c3", "highlight"),
               c("c4", "focal_indp"), c("c4", "file"), c("c6", "groups"), c("c6", "focal_group"),
               c("relatedness", "agreement_focals"), c("relatedness", "chart_focal"), c("c8", "focal_industries"),
               c("c8", "file"))
  miss <- vapply(need, function(k) is.null(Reduce(function(x, n) if (is.list(x)) x[[n]] else NULL, k, spec)), logical(1))
  out <- if (any(miss)) paste("missing", vapply(need[miss], paste, "", collapse = ".")) else character()
  if (!is.null(spec$c2$industries) && !is.null(spec$c2$short_labels)) {
    nl <- setdiff(unlist(spec$c2$industries), names(spec$c2$short_labels))
    if (length(nl)) out <- c(out, paste("c2.short_labels lacks", paste(nl, collapse = ", ")))
  }
  if (!is.null(spec$c6$groups) && !is.null(spec$c6$focal_group) &&
      !spec$c6$focal_group %in% vapply(spec$c6$groups, `[[`, "", "group"))
    out <- c(out, "c6.focal_group is not one of c6.groups")
  if (!is.null(spec$c2$occupations)) {
    bad <- unlist(spec$c2$occupations)[!grepl("^[0-9]{2}-[0-9]{4}$", unlist(spec$c2$occupations))]
    if (length(bad)) out <- c(out, paste("c2.occupations not SOC:", paste(bad, collapse = ", ")))
  }
  out
}

# Capability ids named in a mappings file (parsed YAML with `activities`, each with `requires` rows carrying `cap`).
cs_diag_occupations_activity_capabilities <- function(mapping) {
  caps <- unlist(lapply(mapping$activities, function(a) vapply(a$requires, function(r) if (is.null(r$cap)) NA_character_ else as.character(r$cap), "")))
  sort(unique(caps[!is.na(caps) & nzchar(caps)]))
}

# Industry groups for the ACS history (C6), one row per group x INDP code for survey year `year`. `groups`: list of
# list(group, indp); the code "MFG" expands to every manufacturing INDP code of that year (1070-3990) in `indp_year`.
cs_diag_occupations_hist_groups <- function(groups, indp_year, year) {
  indp_year <- unique(as.character(indp_year))
  mfg <- indp_year[indp_year >= "1070" & indp_year <= "3990"]
  rows <- lapply(groups, function(g) {
    codes <- unlist(g$indp)
    codes <- unique(c(codes[codes != "MFG"], if ("MFG" %in% codes) mfg))
    data.frame(group = g$group, indp = codes, stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  out$year <- rep(year, nrow(out))
  out
}

# Drop sectors that share one vector with another sector before rank agreement (shared vectors inflate rank
# agreement). If the focal is in the shared set, the other members are dropped; otherwise one representative
# (`keep`) stays and the rest are dropped. `S` is a square similarity matrix with dimnames.
cs_diag_occupations_drop_shared <- function(S, focal, shared, keep = NULL) {
  drop <- if (focal %in% shared) setdiff(shared, focal) else setdiff(shared, keep)
  k <- setdiff(rownames(S), drop)
  S[k, k, drop = FALSE]
}
