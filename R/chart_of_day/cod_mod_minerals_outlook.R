# Chart of the Day module: the IEA's outlook for who mines and refines the key energy-transition minerals (pure).
# Input: more$cm_supply, sheet "2 Total supply for key minerals" of the IEA Critical Minerals Dataset 2026, read with
# col_names = FALSE. The sheet holds side-by-side blocks ("Copper - Mining" in one column, "Copper - Refining" four
# columns to the right), each with ~6 producers, "Rest of world" and "Total" (kt, base case) for 2025, 2030, 2035, 2040.

COD_MODULE_MINERALS_OUTLOOK <- list(templates = c("mineral_outlook"), label = "IEA Critical Minerals Dataset 2026")

# Block header -> mineral (the project's technology name), step and the phrase used in titles.
COD_MO_BLOCKS <- list(
  `Copper - Mining` = list(tech = "Copper", stage = "Extraction", noun = "copper"),
  `Copper - Refining` = list(tech = "Copper", stage = "Refining", noun = "copper"),
  `Cobalt - Mining` = list(tech = "Cobalt", stage = "Extraction", noun = "cobalt"),
  `Cobalt - Refining` = list(tech = "Cobalt", stage = "Refining", noun = "cobalt"),
  `Lithium - Mining` = list(tech = "Lithium", stage = "Extraction", noun = "lithium"),
  `Lithium - Refining` = list(tech = "Lithium", stage = "Refining", noun = "lithium"),
  `Nickel - Mining` = list(tech = "Nickel", stage = "Extraction", noun = "nickel"),
  `Nickel - Refining` = list(tech = "Nickel", stage = "Refining", noun = "nickel"),
  `Graphite - Mining (natural)` = list(tech = "Graphite", stage = "Extraction", noun = "natural graphite"),
  `Graphite - Battery grade` = list(tech = "Graphite", stage = "Refining", noun = "battery-grade graphite"),
  `Magnet rare earth elements - Mining` = list(tech = "Rare Earths", stage = "Extraction", noun = "magnet rare earths"),
  `Magnet rare earth elements - Refining` = list(tech = "Rare Earths", stage = "Refining", noun = "magnet rare earths"))

COD_MO_FROM <- 2025L
COD_MO_TO <- 2035L

#' IEA country names to ISO3.
cod_mo_iso3 <- function(country) {
  fix <- c(Korea = "KOR", `Viet Nam` = "VNM", `Democratic Republic of Congo` = "COD", `Lao People's Democratic Republic` = "LAO",
           `Rest of world` = "ROW", Total = "WLD", `Total clean technologies` = "WLD")
  suppressWarnings(countrycode::countrycode(country, "country.name", "iso3c", custom_match = fix))
}

#' Parse the supply sheet into one row per block x country x year: tech, stage, block, noun, country, iso3 (ROW for
#' "Rest of world", WLD for the block total), year, kt, total_kt, share (of the block total).
cod_mo_parse <- function(x) {
  x <- as.data.frame(x, stringsAsFactors = FALSE)
  cell <- function(i, j) if (j <= ncol(x)) as.character(x[[j]][i]) else NA_character_
  num <- function(v) suppressWarnings(as.numeric(v))
  # header blocks: any cell naming a known block
  hits <- which(as.matrix(x) %in% names(COD_MO_BLOCKS))
  if (!length(hits)) return(NULL)
  hr <- (hits - 1) %% nrow(x) + 1; hc <- (hits - 1) %/% nrow(x) + 1
  # the year row: the last row above the first block with 4+ numbers that look like years
  yr_row <- NA
  for (i in seq_len(min(hr) - 1)) {
    v <- num(unlist(x[i, ])); if (sum(!is.na(v) & v >= 2000 & v <= 2100) >= 4) yr_row <- i
  }
  if (is.na(yr_row)) return(NULL)
  out <- lapply(seq_along(hits), function(k) {
    r <- hr[k]; j <- hc[k]; b <- COD_MO_BLOCKS[[cell(r, j)]]
    ycols <- j + 1:4
    years <- as.integer(num(vapply(ycols, function(jj) cell(yr_row, jj), "")))
    rows <- list(); i <- r + 1
    while (i <= nrow(x)) {
      lab <- cell(i, j)
      if (is.na(lab) || grepl("share", lab, ignore.case = TRUE)) break
      v <- num(vapply(ycols, function(jj) cell(i, jj), ""))
      rows[[length(rows) + 1]] <- data.frame(country = lab, year = years, kt = v, stringsAsFactors = FALSE)
      if (grepl("^Total", lab)) break
      i <- i + 1
    }
    if (!length(rows)) return(NULL)
    t <- do.call(rbind, rows)
    data.frame(tech = b$tech, stage = b$stage, block = cell(r, j), noun = b$noun, t, stringsAsFactors = FALSE)
  })
  t <- do.call(rbind, out)
  t <- t[!is.na(t$year) & !is.na(t$kt), ]
  t$iso3 <- cod_mo_iso3(t$country)
  t <- t[!is.na(t$iso3), ]
  tot <- t[t$iso3 == "WLD", ]
  t$total_kt <- tot$kt[match(paste(t$block, t$year), paste(tot$block, tot$year))]
  t$share <- t$kt / t$total_kt
  t <- t[!is.na(t$share), c("tech", "stage", "block", "noun", "country", "iso3", "year", "kt", "total_kt", "share")]
  rownames(t) <- NULL
  t
}

cod_prep_minerals_outlook <- function(more, d) {
  if (is.null(more$cm_supply)) return(NULL)
  cod_mo_parse(more$cm_supply)
}

#' One row per producer listed in a block: share in 2025 and 2035 and the 2035 rank among listed producers.
cod_mo_table <- function(d) {
  m <- d$mod_minerals_outlook
  if (is.null(m) || !nrow(m)) return(NULL)
  p <- m[!m$iso3 %in% c("ROW", "WLD"), ]
  a <- p[p$year == COD_MO_FROM, ]; b <- p[p$year == COD_MO_TO, ]
  k <- function(z) paste(z$block, z$iso3)
  a$to <- b$share[match(k(a), k(b))]; a$kt_to <- b$kt[match(k(a), k(b))]
  a$from <- a$share; a$kt_from <- a$kt
  a <- a[!is.na(a$to), ]
  a$rank_from <- stats::ave(-a$from, a$block, FUN = function(v) rank(v, ties.method = "min"))
  a$rank_to <- stats::ave(-a$to, a$block, FUN = function(v) rank(v, ties.method = "min"))
  a[c("tech", "stage", "block", "noun", "country", "iso3", "from", "to", "kt_from", "kt_to", "rank_from", "rank_to")]
}

cod_cand_mineral_outlook <- function(d, cfg) {
  t <- cod_mo_table(d)
  if (is.null(t)) return(NULL)
  t <- t[pmax(t$from, t$to) >= 0.03 & !t$iso3 %in% c("CHN", "HKG", "MAC"), ]
  if (!nrow(t)) return(NULL)
  move <- abs(t$to - t$from)
  top3 <- pmin(t$rank_from, t$rank_to) <= 3
  # flat small shares are weak stories; a top-3 position or a move of 10+ points scores highest (0.6-2.0)
  int <- 0.6 + ifelse(top3, 0.6, 0) + 0.8 * pmin(move / 0.10, 1)
  cod_cand("mineral_outlook", "world_supply_share_outlook", "share_of_world", t$tech, t$stage, t$iso3, round(int, 2), TRUE)
}

#' Share as text: one decimal under 10% (so small producers never read "0%" or "3%" for 2.6%), whole points above.
cod_mo_pct <- function(x) cod_pct(x, ifelse(x < 0.095, 1, 0))

cod_build_mineral_outlook <- function(c, d, cfg) {
  t <- cod_mo_table(d)
  m <- d$mod_minerals_outlook
  t <- t[t$tech == c$tech & t$stage == c$stage, ]
  f <- t[t$iso3 == c$iso3, ]
  blk <- m[m$block == f$block, ]
  row_w <- blk[blk$iso3 == "ROW", ]
  tot <- blk[blk$iso3 == "WLD", ]
  t <- t[order(-t$to), ]
  rows <- data.frame(label = cod_country_label(t$iso3, d$countries), from = t$from, to = t$to, tech = c$tech, stage = c$stage,
                     imports = t$kt_to, stringsAsFactors = FALSE)
  if (nrow(row_w)) {
    rows <- rbind(rows, data.frame(label = "Rest of world", from = row_w$share[row_w$year == COD_MO_FROM],
                                   to = row_w$share[row_w$year == COD_MO_TO], tech = c$tech, stage = c$stage,
                                   imports = row_w$kt[row_w$year == COD_MO_TO], stringsAsFactors = FALSE))
  }
  who <- cod_country_name(c$iso3, d$countries)
  verb <- if (c$stage == "Extraction") "mine" else if (c$tech == "Graphite") "produce" else "refine"
  step <- if (c$stage == "Extraction") "mine output" else if (c$tech == "Graphite") "output" else "refined output"
  noun <- f$noun
  chg <- f$to - f$from
  head <- sprintf("The IEA expects %s to %s %s of the world's %s in %d", who, verb, cod_mo_pct(f$to), noun, COD_MO_TO)
  # "about the same" only when the move is small in points and relative to the share
  title <- if (abs(chg) < 0.01 && abs(chg) < 0.15 * f$from) {
    sprintf("%s, about the same share as in %d (%s)", head, COD_MO_FROM, cod_mo_pct(f$from))
  } else {
    sprintf("%s, %s from %s in %d", head, if (chg > 0) "up" else "down", cod_mo_pct(f$from), COD_MO_FROM)
  }
  unit <- if (c$tech == "Lithium") "kt of lithium content" else "kt"
  sub <- sprintf("Share of world %s of %s, %d and %d (IEA base case): the producers the IEA lists", step, noun, COD_MO_FROM, COD_MO_TO)
  kt <- function(v) if (v >= 100) format(round(v), big.mark = ",") else format(signif(v, 2))
  t0 <- tot$kt[tot$year == COD_MO_FROM]; t1 <- tot$kt[tot$year == COD_MO_TO]
  notes <- paste(
    sprintf("World supply in the base case: %s %s in %d and %s %s in %d.", kt(t0), unit, COD_MO_FROM, kt(t1), unit, COD_MO_TO),
    "The base case counts operating mines and refineries plus announced projects weighted by their chance of coming online (financing, permits, studies); projects not yet announced are not in it, so it is a supply pipeline, not a forecast of demand.",
    switch(paste(c$tech, c$stage),
           `Rare Earths Extraction` = "Magnet rare earths: neodymium, praseodymium, terbium and dysprosium.",
           `Rare Earths Refining` = "Magnet rare earths: neodymium, praseodymium, terbium and dysprosium.",
           `Graphite Extraction` = "Natural graphite only; synthetic graphite is made from petroleum coke, not mined.",
           `Graphite Refining` = "Battery-grade (anode) graphite, natural and synthetic.",
           ""))
  s <- cod_spec(c, title, sub,
                list(type = "dumbbell", format = "pct", from_label = as.character(COD_MO_FROM),
                     to_label = sprintf("%d (IEA base case)", COD_MO_TO),
                     key_from = sprintf("Share of world supply, %d", COD_MO_FROM),
                     key_to = sprintf("IEA base case, %d", COD_MO_TO),
                     imports_label = sprintf("Base-case supply in %d (%s)", COD_MO_TO, unit), imports_format = "num"),
                rows, trimws(notes), "IEA, Critical Minerals Dataset 2026 (CC BY 4.0)", d)
  s$period <- sprintf("%d-%d", COD_MO_FROM, COD_MO_TO)
  s
}
