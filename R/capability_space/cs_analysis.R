# Industrial Capability Space: analytical helpers for the diagnostics (pure; no IO).
# Relatedness measures are deliberately kept separate (brief WS7): each function returns one method's
# matrix, and cs_method_agreement() compares methods without combining them.

# Long (row, col, value) -> numeric matrix (rows x cols), missing = 0 only where `fill_zero` is TRUE.
cs_long_to_matrix <- function(df, row, col, value, fill_zero = TRUE) {
  r <- as.character(df[[row]]); c <- as.character(df[[col]]); v <- as.numeric(df[[value]])
  rs <- sort(unique(r)); cs <- sort(unique(c))
  m <- matrix(if (fill_zero) 0 else NA_real_, length(rs), length(cs), dimnames = list(rs, cs))
  agg <- tapply(v, list(r, c), sum, na.rm = TRUE)
  m[rownames(agg), colnames(agg)][!is.na(agg)] <- agg[!is.na(agg)]
  m
}

# Cosine similarity among the rows of a matrix. Rows with zero norm get NA similarities.
cs_cosine_rows <- function(m) {
  n <- sqrt(rowSums(m^2))
  n[n == 0] <- NA
  x <- m / n
  s <- x %*% t(x)
  s
}

# Row-normalise to shares (each row sums to 1).
cs_row_shares <- function(m) {
  rs <- rowSums(m); rs[rs == 0] <- NA
  m / rs
}

# Similarity matrix -> long table (upper triangle by default), with a method label.
cs_similarity_long <- function(s, method, upper_only = TRUE) {
  idx <- which(!is.na(s), arr.ind = TRUE)
  out <- data.frame(a = rownames(s)[idx[, 1]], b = colnames(s)[idx[, 2]], similarity = s[idx], method = method,
                    stringsAsFactors = FALSE)
  out <- out[out$a != out$b, ]
  if (upper_only) out <- out[out$a < out$b, ]
  out[order(out$a, -out$similarity), ]
}

# Spearman rank agreement between methods for the similarities of one focal entity to the others.
# `sims` is a named list of full similarity matrices sharing (some) row names.
cs_method_agreement <- function(sims, focal) {
  methods <- names(sims)
  vecs <- lapply(sims, function(s) if (focal %in% rownames(s)) s[focal, setdiff(colnames(s), focal)] else NULL)
  vecs <- vecs[!vapply(vecs, is.null, logical(1))]
  methods <- names(vecs)
  out <- list()
  for (i in seq_along(methods)) for (j in seq_along(methods)) if (i < j) {
    common <- intersect(names(vecs[[i]]), names(vecs[[j]]))
    a <- vecs[[i]][common]; b <- vecs[[j]][common]
    ok <- !is.na(a) & !is.na(b)
    rho <- if (sum(ok) >= 4) suppressWarnings(stats::cor(a[ok], b[ok], method = "spearman")) else NA_real_
    out[[length(out) + 1]] <- data.frame(focal = focal, method_a = methods[i], method_b = methods[j],
                                         n_common = sum(ok), spearman = rho, stringsAsFactors = FALSE)
  }
  if (length(out)) do.call(rbind, out) else NULL
}

# O*NET-based capability -> occupation scores. `onet` long table with onetsoc_code, element_id, scale_id,
# data_value (importance 'IM' on 1-5). `cap_elements` = capability_id, element_id. The score is the mean of
# the occupation's standardized importance (z across occupations, per element) over the capability's elements.
# A transparent, reproducible profile match; it shows similarity of knowledge requirements, not that an
# occupation holds the capability.
cs_capability_occupation_scores <- function(onet, cap_elements, top_n = 15) {
  im <- onet[onet$scale_id == "IM" & onet$element_id %in% cap_elements$element_id, c("onetsoc_code", "element_id", "data_value")]
  im$data_value <- as.numeric(im$data_value)
  z <- stats::ave(im$data_value, im$element_id, FUN = function(x) (x - mean(x, na.rm = TRUE)) / stats::sd(x, na.rm = TRUE))
  im$z <- z
  out <- list()
  for (cap in unique(cap_elements$capability_id)) {
    els <- cap_elements$element_id[cap_elements$capability_id == cap]
    s <- im[im$element_id %in% els, ]
    if (!nrow(s)) next
    sc <- tapply(s$z, s$onetsoc_code, mean, na.rm = TRUE)
    n <- tapply(s$z, s$onetsoc_code, function(x) sum(!is.na(x)))
    sc <- sc[n == length(els)]
    top <- utils::head(sort(sc, decreasing = TRUE), top_n)
    out[[cap]] <- data.frame(capability_id = cap, onetsoc_code = names(top), score = as.numeric(top),
                             rank = seq_along(top), n_elements = length(els), stringsAsFactors = FALSE)
  }
  do.call(rbind, out)
}

# Industry knowledge profile: employment-weighted mean O*NET importance per element, from an
# industry x occupation employment table (industry, soc, employment) and O*NET (soc6 = first 7 chars).
cs_industry_profiles <- function(emp, onet, scale = "IM") {
  o <- onet[onet$scale_id == scale, c("onetsoc_code", "element_id", "data_value")]
  o$soc <- substr(o$onetsoc_code, 1, 7)
  o <- stats::aggregate(as.numeric(data_value) ~ soc + element_id, data = o, FUN = mean)
  names(o)[3] <- "value"
  e <- emp[!is.na(emp$employment) & emp$employment > 0, c("industry", "soc", "employment")]
  j <- merge(e, o, by = "soc")
  j$wv <- j$employment * j$value
  num <- stats::aggregate(wv ~ industry + element_id, data = j, FUN = sum)
  den <- stats::aggregate(employment ~ industry + element_id, data = j, FUN = sum)
  p <- merge(num, den, by = c("industry", "element_id"))
  p$profile <- p$wv / p$employment
  p[, c("industry", "element_id", "profile")]
}

# Location quotients and a simple co-location measure between industries across counties: the Pearson
# correlation of LQ-1 deviations weighted by county size is avoided for transparency; we report the
# correlation of county employment shares (each industry's distribution over counties).
cs_colocation <- function(cty) {   # cty: geo_id, industry, employment
  m <- cs_long_to_matrix(cty, "industry", "geo_id", "employment")
  sh <- cs_row_shares(m)
  s <- suppressWarnings(stats::cor(t(sh), use = "pairwise.complete.obs"))
  s
}

# Import penetration with components retained: imports / (shipments - exports + imports).
cs_import_penetration <- function(shipments, imports, exports) {
  apparent <- shipments - exports + imports
  pen <- ifelse(is.na(apparent) | apparent <= 0, NA_real_, imports / apparent)
  data.frame(apparent_consumption = apparent, import_penetration = pen,
             flag = ifelse(is.na(apparent), "missing_component", ifelse(apparent <= 0, "nonpositive_apparent_consumption",
                    ifelse(exports > shipments, "exports_exceed_shipments", "ok"))))
}

# Index a series to base year = 100 within groups.
cs_index_to_base <- function(df, value = "value", year = "year", group = "series", base) {
  b <- df[df[[year]] == base, c(group, value)]
  names(b)[2] <- ".base"
  out <- merge(df, b, by = group, all.x = TRUE)
  out$index <- 100 * out[[value]] / out$.base
  out$.base <- NULL
  out
}

# Herfindahl-Hirschman index of source shares (0-1).
cs_hhi <- function(values) {
  v <- values[!is.na(values) & values > 0]
  if (!length(v)) return(NA_real_)
  s <- v / sum(v)
  sum(s^2)
}
