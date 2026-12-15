# US Industrial Policy Handbook 2027 research pack: pure helpers for the `sectors` producer (chapters 1 and 4).
# No IO. scripts/75_handbook_sector_exhibits.R reads the inputs, calls these, and writes the outputs.

hbs_pct <- function(x, digits = 1) ifelse(is.na(x), HB_MISSING_LABEL, paste0(formatC(100 * x, format = "f", digits = digits), "%"))
hbs_usd <- function(x) ifelse(is.na(x), HB_MISSING_LABEL, paste0("$", hb_fmt(x)))

# Active NEIS basket rows: excluded and legacy codes dropped, one row per tech x stage x code.
hbs_active_basket <- function(b) {
  b$hs6 <- sprintf("%06s", as.character(b$hs6)); b$hs6 <- gsub(" ", "0", b$hs6)
  keep <- !as.logical(b$excluded) & !as.logical(b$legacy_hs)
  unique(b[keep, c("tech", "stage", "sub_sector", "hs6", "essential", "note")])
}

# Codes mapped to more than one technology (documented shared dependencies in the basket).
hbs_shared_codes <- function(ab, techs = NULL) {
  if (!is.null(techs)) ab <- ab[ab$tech %in% techs, ]
  per <- stats::aggregate(tech ~ hs6, data = unique(ab[, c("hs6", "tech")]), FUN = function(v) paste(sort(unique(v)), collapse = "; "))
  names(per)[2] <- "techs"
  per$n_tech <- lengths(strsplit(per$techs, "; "))
  st <- stats::aggregate(stage ~ hs6, data = unique(ab[, c("hs6", "stage")]), FUN = function(v) paste(intersect(HB_STAGE_ORDER, v), collapse = "; "))
  ss <- stats::aggregate(sub_sector ~ hs6, data = unique(ab[, c("hs6", "sub_sector")]), FUN = function(v) paste(sort(unique(v)), collapse = "; "))
  out <- merge(merge(per, st, by = "hs6"), ss, by = "hs6")
  out[order(-out$n_tech, out$hs6), ]
}

# Technology x technology matrix: number of distinct HS6 codes both technologies list (diagonal = codes per tech).
hbs_pair_matrix <- function(ab, techs) {
  ab <- unique(ab[ab$tech %in% techs, c("hs6", "tech")])
  sets <- lapply(stats::setNames(techs, techs), function(t) unique(ab$hs6[ab$tech == t]))
  g <- expand.grid(tech_a = techs, tech_b = techs, stringsAsFactors = FALSE)
  g$n_codes <- mapply(function(a, b) length(intersect(sets[[a]], sets[[b]])), g$tech_a, g$tech_b)
  g
}

# Trade summed over DISTINCT codes (the many-to-many basket counts a code once per technology otherwise).
hbs_dedup_trade <- function(trade, codes) {
  t <- trade[trade$hs6 %in% unique(codes), ]
  c(imports = sum(t$imports, na.rm = TRUE), exports = sum(t$exports, na.rm = TRUE), n_codes = length(unique(t$hs6)))
}

# Concentration of one measure across countries (aggregates and "rest of world" rows must be dropped by the caller).
hbs_concentration <- function(country, value) {
  ok <- !is.na(value) & value > 0; country <- country[ok]; value <- value[ok]
  if (!length(value)) return(list(total = NA_real_, top1 = NA_character_, top1_share = NA_real_, top3_share = NA_real_, hhi = NA_real_))
  o <- order(-value); s <- value / sum(value)
  list(total = sum(value), top1 = country[o[1]], top1_share = s[o[1]], top3_share = sum(s[o][seq_len(min(3, length(s)))]),
       hhi = sum(s^2))
}

# One fact row in the canonical columns (fills the rest with "").
hbs_fact <- function(id, statement, value, unit, geography, period, src, location, dataset, record = "", status = "repository_computed",
                     caveats = "", exhibits = "", headline = "FALSE", chapter = "1") {
  hb_rows(HB_FACT_COLS, fact_id = id, chapter = chapter, statement = statement, value = value, unit = unit, geography = geography,
          period = period, primary_source_id = src, source_location = location, dataset = dataset, record_id = record,
          verification_status = status, caveats = caveats, exhibit_ids = exhibits, headline = headline)
}

# Calendar year from a CIM "YYYY-QN" quarter string.
hbs_cim_year <- function(q) as.integer(substr(q, 1, 4))

# BNEF Energy Transition Supply Chains 2025, sheet "Figures 1, 3" (read with col_names = FALSE): manufacturing capacity
# by location in 2024. Returns one row per product with world total, US, China and top-three shares. Top three = China
# plus the next two of US, Europe, Japan and South Korea; "ROW" is not one producer and is excluded. Pure (no IO).
hbs_bnef_capacity <- function(x) {
  x <- as.data.frame(x, stringsAsFactors = FALSE)
  clean <- function(v) trimws(gsub("[[:space:]]+", " ", as.character(v)))
  rp <- which(clean(x[[3]]) == "Module")[1]
  if (is.na(rp)) stop("hbs_bnef_capacity(): product header row ('Module' in column 3) not found")
  cols <- 3:16
  grp <- clean(unlist(x[rp - 1, cols])); for (i in seq_along(grp)[-1]) if (is.na(grp[i]) || grp[i] %in% c("", "NA")) grp[i] <- grp[i - 1]
  prod <- clean(unlist(x[rp, cols]))
  reg <- clean(x[[2]]); rt <- which(reg == "Total" & seq_along(reg) > rp)[1]
  rr <- (rp + 1):rt
  val <- sapply(cols, function(j) as.numeric(unlist(x[rr, j])))
  rownames(val) <- reg[rr]
  need <- c("Mainland China", "US", "Europe", "Japan", "South Korea", "ROW", "Total")
  if (!all(need %in% rownames(val))) stop("hbs_bnef_capacity(): unexpected regions: ", paste(rownames(val), collapse = ", "))
  peers <- c("US", "Europe", "Japan", "South Korea")
  out <- data.frame(group = grp, product = prod, world = val["Total", ], china = val["Mainland China", ], us = val["US", ],
                    stringsAsFactors = FALSE)
  out$china_share <- out$china / out$world; out$us_share <- out$us / out$world
  out$top2_peers <- apply(val[peers, , drop = FALSE], 2, function(v) paste(peers[order(-v)][1:2], collapse = ", "))
  out$top3_share <- apply(val[c("Mainland China", peers), , drop = FALSE], 2, function(v) v[1] + sum(sort(v[-1], decreasing = TRUE)[1:2])) / out$world
  out$top1 <- apply(val[c("Mainland China", peers), , drop = FALSE], 2, function(v) c("China", peers)[which.max(v)])
  out$top1_share <- apply(val[c("Mainland China", peers), , drop = FALSE], 2, max) / out$world
  out
}
