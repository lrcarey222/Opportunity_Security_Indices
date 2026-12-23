# Industrial Capability Space: country-level mining and refining supply of battery minerals. Pure helpers (no IO).
#   iea_critical_minerals  IEA Critical Minerals Dataset 2026 (xlsx), sheet '2 Total supply for key minerals':
#                          side-by-side blocks '<Mineral> - <Stage>' (mining | refining), one row per listed country
#                          plus 'Rest of world', 'Total' and 'Top 3 share', one column per year (the earliest year
#                          column is the base year of the 'base case' table, its basis (actual or estimate) not
#                          stated; later columns are the IEA 'base case' projection).
#   usgs_mcs               USGS Mineral Commodity Summaries 2026 data release, MCS2026_Commodities_Data.csv
#                          (long table: chapter, section, country, statistic, unit, year, value, notes): world mine
#                          production by country.
# Inputs are data frames already read by scripts/capability_space/fetch_minerals.R: the IEA sheet via
# readxl::read_excel(col_names = FALSE, col_types = "text"), the USGS CSV as text columns (windows-1252 decoded).
#
# Descriptive only: levels as published, country shares of the published table total, and checks of the published
# arithmetic. No index, score or weighting. Mineral supply is not assigned to capability nodes, and no technology or
# AIB node id is attached (nickel, cobalt, lithium and graphite serve many end uses besides batteries).

# --- battery supply-chain stages ------------------------------------------------------------------------------

# The eight battery supply-chain stages used across the batteries extension (stage ids are shared with the other
# battery workstreams). Minerals data here speak only to BSC-S1 and BSC-S2.
cs_min_bsc_stages <- function() {
  data.frame(
    stage_id = paste0("BSC-S", 1:8),
    stage = c("mining_extraction", "refining_conversion", "components_materials", "cell_manufacturing",
              "modules_packs_bms", "end_uses", "recycling_recovery", "production_equipment"),
    stringsAsFactors = FALSE)
}

# IEA supply blocks -> mineral, stage slug and BSC stage. DRAFT mapping drafted by an AI assistant from the block
# labels of the 2026 sheet; not reviewed. in_scope = battery minerals emitted as observations (copper and magnet
# rare earths are parsed into the normalized table only). An unknown block label stops the parser, so a renamed or
# added block in a later release is seen rather than dropped.
cs_min_iea_block_map <- function() {
  b <- data.frame(
    block_label = c("Lithium - Mining", "Lithium - Refining", "Nickel - Mining", "Nickel - Refining",
                    "Cobalt - Mining", "Cobalt - Refining", "Graphite - Mining (natural)", "Graphite - Battery grade",
                    "Copper - Mining", "Copper - Refining",
                    "Magnet rare earth elements - Mining", "Magnet rare earth elements - Refining"),
    mineral = c("lithium", "lithium", "nickel", "nickel", "cobalt", "cobalt", "graphite", "graphite",
                "copper", "copper", "magnet_ree", "magnet_ree"),
    stage_slug = c("mining", "refining", "mining", "refining", "mining", "refining", "mining_natural",
                   "battery_grade", "mining", "refining", "mining", "refining"),
    bsc_stage_id = c("BSC-S1", "BSC-S2", "BSC-S1", "BSC-S2", "BSC-S1", "BSC-S2", "BSC-S1", "BSC-S2",
                     NA, NA, NA, NA),
    in_scope = c(rep(TRUE, 8), rep(FALSE, 4)),
    stringsAsFactors = FALSE)
  b$mapping_status <- ifelse(b$in_scope, "DRAFT", NA_character_)
  b$basis <- ifelse(b$in_scope, "expert_judgement", NA_character_)
  b$confidence <- ifelse(!b$in_scope, NA_character_,
                         ifelse(b$block_label == "Graphite - Battery grade", "medium", "high"))
  b$mapping_note <- ifelse(!b$in_scope, "not a battery mineral in this workstream; normalized table only",
    ifelse(b$stage_slug %in% c("mining", "mining_natural"), "AI-drafted from the IEA block label 'Mining': ores and concentrates (BSC-S1)",
    ifelse(b$block_label == "Graphite - Battery grade",
           "AI-drafted: the sheet does not define 'Battery grade'. Placed in BSC-S2 (purified/spherical graphite); the IEA volume may also cover synthetic graphite and finished anode material, which sit at the BSC-S2/BSC-S3 boundary",
           "AI-drafted from the IEA block label 'Refining': chemicals and refined intermediates (BSC-S2)")))
  b
}

# --- geography -----------------------------------------------------------------------------------------------

# Country names used by the IEA supply sheet and the USGS MCS world tables -> ISO3. IEA writes 'Korea' for the
# Republic of Korea. Apostrophes are normalised before lookup. Names outside this list stop the parser.
CS_MIN_COUNTRY_ISO3 <- c(
  "Argentina" = "ARG", "Australia" = "AUS", "Austria" = "AUT", "Brazil" = "BRA", "Canada" = "CAN", "Chile" = "CHL",
  "China" = "CHN", "Congo (Kinshasa)" = "COD", "Democratic Republic of Congo" = "COD",
  "Democratic Republic of the Congo" = "COD", "Cuba" = "CUB", "C\u00f4te d'Ivoire" = "CIV", "Cote d'Ivoire" = "CIV",
  "Finland" = "FIN", "France" = "FRA", "Gabon" = "GAB", "Germany" = "DEU", "Ghana" = "GHA", "India" = "IND",
  "Indonesia" = "IDN", "Japan" = "JPN", "Korea" = "KOR", "Korea, Republic of" = "KOR", "Korea, North" = "PRK",
  "Lao People's Democratic Republic" = "LAO", "Madagascar" = "MDG", "Malaysia" = "MYS", "Mali" = "MLI",
  "Mexico" = "MEX", "Mozambique" = "MOZ", "Myanmar" = "MMR", "Burma" = "MMR", "New Caledonia" = "NCL",
  "Norway" = "NOR", "Papua New Guinea" = "PNG", "Peru" = "PER", "Philippines" = "PHL", "Portugal" = "PRT",
  "Russia" = "RUS", "South Africa" = "ZAF", "Sri Lanka" = "LKA", "Tanzania" = "TZA", "Turkey" = "TUR",
  "Ukraine" = "UKR", "United States" = "USA", "Viet Nam" = "VNM", "Vietnam" = "VNM", "Zambia" = "ZMB",
  "Zimbabwe" = "ZWE", "Belgium" = "BEL", "Namibia" = "NAM", "Morocco" = "MAR", "Spain" = "ESP",
  "United Kingdom" = "GBR", "Sweden" = "SWE", "Kazakhstan" = "KAZ", "Saudi Arabia" = "SAU")

# Aggregate rows: kept as distinct codes, never dropped. The residual rows differ in composition by table (the
# countries not listed in that table), so their code is only meaningful within one indicator x period.
CS_MIN_GROUP_ROWS <- data.frame(
  label = c("Rest of world", "Total", "Total clean technologies", "Other countries", "World total", "Top 3 share"),
  geo_id = c("IEA-ROW", "WLD", "WLD", "USGS-OTHER", "WLD", NA),
  geo_level = c("region_custom", "world", "world", "region_custom", "world", NA),
  row_type = c("residual", "total", "total", "residual", "total", "top3_share"),
  stringsAsFactors = FALSE)

.cs_min_clean <- function(x) {
  x <- as.character(x)
  x <- gsub("[\u00a0\u200b\r\n\t]+", " ", x)
  x <- gsub(" +", " ", x)
  x <- trimws(x)
  x[!is.na(x) & !nzchar(x)] <- NA_character_
  x
}

# Row labels -> geo_id, geo_level, row_type (country | residual | total | top3_share). Unknown labels stop.
cs_min_geo <- function(label) {
  lab <- gsub("[\u2018\u2019\u0092`]", "'", .cs_min_clean(label))
  g <- match(lab, CS_MIN_GROUP_ROWS$label)
  iso <- unname(CS_MIN_COUNTRY_ISO3[lab])
  unk <- is.na(g) & is.na(iso)
  if (any(unk)) stop("Minerals: unmapped country or row labels: ", paste(unique(lab[unk]), collapse = "; "))
  data.frame(
    row_label = lab,
    geo_id = ifelse(is.na(g), iso, CS_MIN_GROUP_ROWS$geo_id[g]),
    geo_level = ifelse(is.na(g), "country", CS_MIN_GROUP_ROWS$geo_level[g]),
    row_type = ifelse(is.na(g), "country", CS_MIN_GROUP_ROWS$row_type[g]),
    stringsAsFactors = FALSE)
}

# --- IEA sheet ------------------------------------------------------------------------------------------------

.cs_min_year <- function(x) {
  n <- suppressWarnings(as.numeric(x))
  ifelse(!is.na(n) & n >= 1990 & n <= 2100 & n == round(n), n, NA_real_)
}

# IEA value cell -> value and status. Numbers are reported (zero when 0); a blank cell inside a block is missing;
# any other text is not_available with the text kept. Never imputes.
cs_min_iea_value <- function(cell) {
  cell <- .cs_min_clean(cell)
  num <- suppressWarnings(as.numeric(gsub(",", "", cell)))
  status <- ifelse(!is.na(num), ifelse(num == 0, "zero", "reported"), ifelse(is.na(cell), "missing", "not_available"))
  note <- ifelse(is.na(num) & !is.na(cell), paste0("unrecognised cell text '", cell, "'"),
                 ifelse(is.na(cell), "blank cell in the IEA block", NA_character_))
  data.frame(value = num, status = status, cell_note = note, stringsAsFactors = FALSE)
}

# Title, unit, case label and notes of the supply sheet. The unit is the parenthesised text that ends the title
# ('... base case (kt)' -> 'kt'). Notes are the column-A lines from the first 'Notes' line to the end.
# The 2026 note quotes "Base case" with typographic quotes (U+201C/U+201D; readxl returns them as valid UTF-8).
# Readers that decode the output as windows-1252 or ASCII show them as mojibake or replacement characters, so the
# meta text is read as UTF-8 and typographic quotes, apostrophes and dashes are written as their ASCII forms (the
# wording is unchanged). Text that arrives double-decoded (UTF-8 bytes read as windows-1252) is repaired first.
.cs_min_ascii_punct <- function(x) {
  x <- enc2utf8(as.character(x))
  # double-decoded sequences (UTF-8 bytes of the punctuation read as windows-1252) -> the intended character
  moji <- c("\u00e2\u20ac\u0153" = "\u201c", "\u00e2\u20ac\u009d" = "\u201d", "\u00e2\u20ac\u2122" = "\u2019",
            "\u00e2\u20ac\u02dc" = "\u2018", "\u00e2\u20ac\u201c" = "\u2013", "\u00e2\u20ac\u201d" = "\u2014")
  for (k in names(moji)) x <- gsub(k, moji[[k]], x, fixed = TRUE)
  x <- gsub("[\u201c\u201d\u201e\u201f]", "\"", x)
  x <- gsub("[\u2018\u2019\u201a\u201b]", "'", x)
  x <- gsub("[\u2013\u2014]", "-", x)
  x
}
cs_min_iea_sheet_meta <- function(raw) {
  col1 <- .cs_min_ascii_punct(.cs_min_clean(raw[[1]]))
  title <- col1[!is.na(col1)][1]
  unit <- if (!is.na(title) && grepl("\\(([^()]+)\\)\\s*$", title)) sub("^.*\\(([^()]+)\\)\\s*$", "\\1", title) else NA_character_
  case <- if (!is.na(title) && grepl("base case", title, ignore.case = TRUE)) "base case" else NA_character_
  n0 <- which(grepl("^Notes?\\b", col1))
  notes <- if (length(n0)) paste(col1[n0[1]:length(col1)][!is.na(col1[n0[1]:length(col1)])], collapse = " ") else NA_character_
  data.frame(title = title, unit = unit, case_label = case, notes = notes, stringsAsFactors = FALSE)
}

# Supply sheet -> one row per block x row x year column. Layout: a header row with the year columns (two or more
# cells holding a year); each run of consecutive year columns belongs to the label column just left of it; inside
# that label column a block starts at a '<Mineral> - <Stage>' label with empty year cells and runs to the next
# blank label cell. Lines below the blocks (notes) are not data.
cs_min_parse_iea_supply <- function(raw, block_map = cs_min_iea_block_map()) {
  raw <- as.data.frame(raw, stringsAsFactors = FALSE)
  m <- as.matrix(raw)
  m[] <- .cs_min_clean(m)
  yr <- matrix(.cs_min_year(m), nrow(m))
  hdr <- which(rowSums(!is.na(yr)) >= 2)
  if (!length(hdr)) stop("IEA supply sheet: no header row with year columns")
  hdr <- hdr[1]
  ycols <- which(!is.na(yr[hdr, ]))
  runs <- split(ycols, cumsum(c(1, diff(ycols) != 1)))
  block_rx <- "^[A-Z][A-Za-z ]+ - [A-Za-z ()]+$"
  out <- list()
  for (pnl in seq_along(runs)) {
    run <- runs[[pnl]]
    L <- run[1] - 1L
    if (L < 1) stop("IEA supply sheet: year columns without a label column to their left")
    block <- NA_character_
    for (r in seq.int(hdr + 1L, nrow(m))) {
      l <- unname(m[r, L])
      vals <- unname(m[r, run])
      if (is.na(l)) { block <- NA_character_; next }
      if (all(is.na(vals)) && grepl(block_rx, l) && nchar(l) < 80 && !grepl("^Notes?\\b", l)) { block <- l; next }
      if (is.na(block)) next
      out[[length(out) + 1L]] <- data.frame(panel = pnl, block_label = block, row_label = l, sheet_row = r, sheet_col = run,
                                           year = as.integer(yr[hdr, run]), cell = vals, stringsAsFactors = FALSE)
    }
  }
  if (!length(out)) stop("IEA supply sheet: no '<Mineral> - <Stage>' blocks found")
  t <- do.call(rbind, out)
  unk <- setdiff(unique(t$block_label), block_map$block_label)
  if (length(unk)) stop("IEA supply sheet: blocks not in cs_min_iea_block_map(): ", paste(unk, collapse = "; "))
  t <- cbind(t, cs_min_geo(t$row_label)[, c("geo_id", "geo_level", "row_type")])
  t$row_label <- cs_min_geo(t$row_label)$row_label
  t <- cbind(t, cs_min_iea_value(t$cell))
  t$measure_kind <- ifelse(t$row_type == "top3_share", "share_published", "level")
  base_year <- min(t$year)
  t$period_role <- ifelse(t$year == base_year, "base_year", "projection")
  t <- merge(t, block_map[, c("block_label", "mineral", "stage_slug", "bsc_stage_id", "in_scope")], by = "block_label")
  k <- paste(t$block_label, t$row_label, t$year)
  if (any(duplicated(k))) stop("IEA supply sheet: duplicate block x row x year: ", paste(utils::head(unique(k[duplicated(k)]), 5), collapse = "; "))
  t <- t[order(t$panel, t$sheet_row, t$year), ]
  rownames(t) <- NULL
  t
}

# Published arithmetic checks per block x year: listed countries + 'Rest of world' against the total row, and
# the top-3 share computed from the listed country rows against the published 'Top 3 share'.
cs_min_iea_consistency <- function(tidy) {
  k <- unique(tidy[, c("block_label", "year")])
  do.call(rbind, lapply(seq_len(nrow(k)), function(i) {
    d <- tidy[tidy$block_label == k$block_label[i] & tidy$year == k$year[i], ]
    parts <- d[d$row_type %in% c("country", "residual"), ]
    tot <- d[d$row_type == "total", ]
    pub3 <- d[d$row_type == "top3_share", ]
    cty <- d[d$row_type == "country" & !is.na(d$value), ]
    total <- if (nrow(tot) == 1) tot$value else NA_real_
    s <- if (all(!is.na(parts$value))) sum(parts$value) else NA_real_
    top3 <- if (nrow(cty) >= 3 && !is.na(total) && total > 0) sum(sort(cty$value, decreasing = TRUE)[1:3]) / total else NA_real_
    data.frame(block_label = k$block_label[i], year = k$year[i], total_label = if (nrow(tot)) tot$row_label[1] else NA_character_,
               total = total, sum_listed_and_rest = s, sum_minus_total = s - total,
               rel_diff = if (!is.na(total) && total > 0) (s - total) / total else NA_real_,
               top3_share_published = if (nrow(pub3) == 1) pub3$value else NA_real_, top3_share_computed = top3,
               top3_abs_diff = if (nrow(pub3) == 1) top3 - pub3$value else NA_real_,
               stringsAsFactors = FALSE)
  }))
}

# --- USGS MCS world mine production ----------------------------------------------------------------------------

# Chapters read from MCS2026_Commodities_Data.csv, with the section, Unit column and content basis (from the
# chapter's 'Other notes' or the section title) each must carry; a mismatch stops the parser.
cs_min_usgs_specs <- function() {
  data.frame(
    chapter = c("LITHIUM", "NICKEL", "COBALT", "GRAPHITE (NATURAL)", "MANGANESE"),
    mineral = c("lithium", "nickel", "cobalt", "graphite_natural", "manganese"),
    section = c(rep("World Mine Production and Reserves", 4), "World Mine Production (manganese content) and Reserves"),
    unit_col = c(rep("metric tons", 4), "thousand metric tons"),
    basis_pattern = c("metric tons, lithium content", "metric tons, nickel content", "metric tons, cobalt content",
                      "Data in metric tons unless otherwise specified", "manganese content"),
    basis_field = c(rep("other_notes", 4), "section"),
    unit = c("metric tons (lithium content)", "metric tons (nickel content)", "metric tons (cobalt content)",
             "metric tons", "thousand metric tons (manganese content)"),
    indicator_id = paste0("usgs_mcs.", c("lithium", "nickel", "cobalt", "graphite_natural", "manganese"), "_mine_production"),
    bsc_stage_id = "BSC-S1",
    stringsAsFactors = FALSE)
}

# USGS value cell + row notes -> value, status, quality flag, note. Never imputes.
#   number          reported (zero when 0); estimated_by_source when the row notes say 'Estimated.'
#   'W'             withheld_disclosure (withheld to avoid disclosing company proprietary data)
#   em dash         zero, quality caution: read as zero following the MCS symbol convention; the data-release CSV
#                   carries no symbol key
#   'NA'            not_available;  'XX' not_applicable;  blank missing;  other text not_available (text kept)
cs_min_usgs_value <- function(value, notes = NA_character_) {
  v <- .cs_min_clean(value); notes <- .cs_min_clean(notes)
  n <- length(v)
  if (length(notes) == 1 && n > 1) notes <- rep(notes, n)
  num <- suppressWarnings(as.numeric(gsub(",", "", v)))
  num[!is.na(v) & !grepl("^-?[0-9][0-9,]*(\\.[0-9]+)?$", v)] <- NA_real_
  dash <- !is.na(v) & v %in% c("\u2014", "\u2013", "\u0097", "--")
  est <- !is.na(notes) & grepl("(^|\\s)Estimated\\.", notes)
  status <- ifelse(!is.na(num), ifelse(num == 0, "zero", ifelse(est, "estimated_by_source", "reported")),
            ifelse(dash, "zero", ifelse(is.na(v), "missing", ifelse(v == "W", "withheld_disclosure",
            ifelse(v == "NA", "not_available", ifelse(v == "XX", "not_applicable", "not_available"))))))
  value_out <- ifelse(dash, 0, num)
  sym <- ifelse(dash, "USGS symbol em dash read as zero (MCS symbol convention; no symbol key in the data-release CSV)",
         ifelse(!is.na(v) & v == "W", "USGS W: withheld to avoid disclosing company proprietary data",
         ifelse(is.na(num) & !is.na(v) & !v %in% c("NA", "XX"), paste0("USGS cell text '", v, "'"), NA_character_)))
  qf <- ifelse(is.na(value_out), "unknown", ifelse(dash | est, "caution", "good"))
  data.frame(value = value_out, status = status, quality_flag = qf, cell = v, symbol_note = sym, stringsAsFactors = FALSE)
}

# Commodities data (text columns as published) -> tidy world mine production rows for the spec chapters.
cs_min_parse_usgs <- function(df, specs = cs_min_usgs_specs()) {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  need <- c("MCS chapter", "Section", "Commodity", "Country", "Statistics", "Statistics_detail", "Unit", "Year", "Value",
            "Notes", "Other notes")
  miss <- setdiff(need, names(df))
  if (length(miss)) stop("USGS MCS data lacks columns: ", paste(miss, collapse = ", "))
  for (nm in need) df[[nm]] <- .cs_min_clean(df[[nm]])
  out <- list()
  for (i in seq_len(nrow(specs))) {
    s <- specs[i, ]
    d <- df[df$`MCS chapter` %in% s$chapter & df$Section %in% s$section & df$Statistics %in% "Production" &
              df$Statistics_detail %in% c("Mine production", "Mine production: rounded"), ]
    if (!nrow(d)) stop("USGS MCS: no world mine production rows for ", s$chapter, " (section '", s$section, "')")
    if (!all(d$Unit == s$unit_col)) stop("USGS MCS ", s$chapter, ": unexpected Unit ", paste(unique(d$Unit), collapse = ", "))
    basis <- if (s$basis_field == "section") d$Section else d$`Other notes`
    if (!all(grepl(s$basis_pattern, basis, fixed = TRUE)))
      stop("USGS MCS ", s$chapter, ": content basis '", s$basis_pattern, "' not found in ", s$basis_field)
    p <- cs_min_usgs_value(d$Value, d$Notes)
    g <- cs_min_geo(d$Country)
    out[[i]] <- data.frame(chapter = s$chapter, mineral = s$mineral, indicator_id = s$indicator_id,
                           bsc_stage_id = s$bsc_stage_id, unit = s$unit, section = d$Section,
                           statistics_detail = d$Statistics_detail, country_label = d$Country, g[, c("geo_id", "geo_level", "row_type")],
                           year = as.integer(d$Year), p, usgs_notes = d$Notes, stringsAsFactors = FALSE)
  }
  t <- do.call(rbind, out)
  k <- paste(t$chapter, t$geo_id, t$year)
  if (any(duplicated(k))) stop("USGS MCS: duplicate chapter x country x year: ", paste(utils::head(unique(k[duplicated(k)]), 5), collapse = "; "))
  rownames(t) <- NULL
  t
}

# --- shares (derived, descriptive) -----------------------------------------------------------------------------

.cs_min_has_value <- function(status) status %in% c("reported", "zero", "estimated_by_source")

# Country shares of the published table total, per series x year. `df` needs series, year, geo_id, row_type,
# value, status. share = value / total (both published, total > 0); a residual row gets a share too, but is never
# ranked, and zero rows are not ranked. Shares use the table total as published (rounded where the source rounds it;
# USGS lithium's world total excludes US production). Returns list(country = per-row shares with rank among listed countries, summary = per series x year:
# top-3 listed countries and their combined share, and the US value / share or why there is none).
cs_min_shares <- function(df) {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  key <- unique(df[, c("series", "year")])
  rows <- list(); summ <- list()
  for (i in seq_len(nrow(key))) {
    d <- df[df$series == key$series[i] & df$year == key$year[i] & df$row_type %in% c("country", "residual", "total"), ]
    tot <- d[d$row_type == "total", ]
    total <- if (nrow(tot) == 1 && .cs_min_has_value(tot$status)) tot$value else NA_real_
    p <- d[d$row_type != "total", ]
    ok <- .cs_min_has_value(p$status) & !is.na(p$value) & !is.na(total) & total > 0
    p$total <- total
    p$share <- ifelse(ok, p$value / total, NA_real_)
    cty <- p$row_type == "country" & ok
    pos <- cty & p$value > 0
    p$rank_among_listed <- NA_integer_   # rank among listed countries with a positive value; zero rows are not ranked
    p$rank_among_listed[pos] <- as.integer(rank(-p$value[pos], ties.method = "min"))
    rows[[i]] <- p
    c3 <- p[pos, ]; c3 <- c3[order(-c3$value), ][seq_len(min(3, nrow(c3))), ]
    us <- p[p$geo_id == "USA", ]
    us_note <- if (!nrow(us)) "USA not listed separately (inside the residual row, or absent from the table)" else
      if (is.na(us$share)) paste0("USA row status ", us$status) else if (us$status == "zero") "USA row is zero" else NA_character_
    summ[[i]] <- data.frame(series = key$series[i], year = key$year[i], total = total,
      n_countries_listed = sum(p$row_type == "country"),
      top3 = paste(c3$geo_id, collapse = ";"), top3_share = if (nrow(c3) == 3) sum(c3$value) / total else NA_real_,
      top1 = if (nrow(c3)) c3$geo_id[1] else NA_character_, top1_share = if (nrow(c3)) c3$share[1] else NA_real_,
      residual_share = if (any(p$row_type == "residual")) p$share[p$row_type == "residual"][1] else NA_real_,
      us_value = if (nrow(us)) us$value else NA_real_, us_status = if (nrow(us)) us$status else NA_character_,
      us_share = if (nrow(us)) us$share else NA_real_, us_rank_among_listed = if (nrow(us)) us$rank_among_listed else NA_integer_,
      us_note = us_note, stringsAsFactors = FALSE)
  }
  list(country = do.call(rbind, rows), summary = do.call(rbind, summ))
}

# --- observations ----------------------------------------------------------------------------------------------

# Indicator id of an IEA in-scope level row: base year -> '<mineral>_<stage>_supply' (evidence_type observed, as
# published, quality caution); later years -> '<mineral>_<stage>_supply_base_case' (modeled projection).
cs_min_iea_indicator_id <- function(mineral, stage_slug, period_role) {
  paste0("iea_cm.", mineral, "_", stage_slug, "_supply", ifelse(period_role == "projection", "_base_case", ""))
}

CS_MIN_IEA_SHEET <- "2 Total supply for key minerals"

cs_min_iea_observations <- function(tidy, meta, source_id = "iea_critical_minerals", vintage, extraction_date = vintage,
                                    release = "IEA Critical Minerals Dataset 2026") {
  t <- tidy[tidy$in_scope & tidy$measure_kind == "level", ]
  if (is.na(meta$unit)) stop("IEA supply sheet: no unit in the title")
  proj <- t$period_role == "projection"
  add <- function(a, b) ifelse(is.na(b), a, paste0(a, "; ", b))
  # Base-year rows keep evidence_type observed (as published) but are flagged caution: the column belongs to the
  # base-case supply table, and the sheet does not state whether its values are actual production or estimates.
  note <- ifelse(proj,
    paste0("IEA ", meta$case_label, " projection (modeled); sheet note: ", meta$notes),
    paste0("IEA base-year value (from the base-case table): the earliest year column of the '", meta$case_label,
           "' supply table; the sheet does not state whether it is actual production or an estimate"))
  note <- add(note, ifelse(t$row_type == "residual", "Rest of world: countries not listed in this table (composition differs by table)", NA_character_))
  note <- add(note, ifelse(t$row_type == "total" & t$row_label != "Total",
                           paste0("sheet total row labelled '", t$row_label, "'; mapped to WLD as the table total"), NA_character_))
  note <- add(note, t$cell_note)
  qf <- ifelse(is.na(t$value), "unknown", "caution")   # projections and base-year rows alike (see above)
  cs_make_observations(data.frame(
    indicator_id = cs_min_iea_indicator_id(t$mineral, t$stage_slug, t$period_role),
    geo_id = t$geo_id, geo_level = t$geo_level, classification_system = "NONE",
    classification_version = paste0(release, ", sheet '", CS_MIN_IEA_SHEET, "'; code = block label"),
    classification_code = t$block_label, period = as.character(t$year), period_type = "annual",
    value = t$value, unit = meta$unit, price_basis = "quantity", status = t$status, source_id = source_id,
    source_series_id = paste0(CS_MIN_IEA_SHEET, "!", t$block_label, "!", t$row_label),
    vintage = vintage, extraction_date = extraction_date, evidence_type = ifelse(proj, "modeled", "observed"),
    quality_flag = qf, quality_note = note, stringsAsFactors = FALSE))
}

cs_min_usgs_observations <- function(tidy, source_id = "usgs_mcs", vintage, extraction_date = vintage,
                                     file = "MCS2026_Commodities_Data.csv") {
  add <- function(a, b) ifelse(is.na(b), a, ifelse(is.na(a), b, paste0(a, "; ", b)))
  note <- add(ifelse(is.na(tidy$usgs_notes), NA_character_, paste0("USGS notes: ", tidy$usgs_notes)), tidy$symbol_note)
  note <- add(note, ifelse(tidy$statistics_detail == "Mine production: rounded", "USGS world total, rounded", NA_character_))
  note <- add(note, ifelse(tidy$row_type == "residual", "Other countries: producers not listed in this chapter's table", NA_character_))
  cs_make_observations(data.frame(
    indicator_id = tidy$indicator_id, geo_id = tidy$geo_id, geo_level = tidy$geo_level, classification_system = "NONE",
    classification_version = paste0("USGS MCS 2026 data release, ", file, "; code = chapter: statistic"),
    classification_code = paste0(tidy$chapter, ": Mine production"), period = as.character(tidy$year),
    period_type = "annual", value = tidy$value, unit = tidy$unit, price_basis = "quantity", status = tidy$status,
    source_id = source_id,
    source_series_id = paste0(sub("\\.csv$", "", file), ":", tidy$chapter, ":", tidy$statistics_detail, ":", tidy$country_label),
    vintage = vintage, extraction_date = extraction_date, evidence_type = "observed",
    quality_flag = tidy$quality_flag, quality_note = note, stringsAsFactors = FALSE))
}
