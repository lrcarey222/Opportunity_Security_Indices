# Industrial Capability Space: BEA input-output accounts and BEA activities of multinational enterprises
# (pure functions; no IO). Used by scripts/capability_space/fetch_bea_io_mne.R.
#
# Conventions for matrices: base R numeric matrices with dimnames (row codes, column codes). Long tables
# carry row_code, col_code, value (+ year, level, table added by the caller).

# --- long <-> matrix ------------------------------------------------------------------------------------

# Long (row_code, col_code, value) -> dense matrix. Missing cells are 0 (I-O tables publish blanks for
# empty cells, which are true zeros in the accounting identity). `rows` / `cols` fix the order.
cs_bea_io_mne_to_matrix <- function(long, rows = NULL, cols = NULL) {
  rows <- if (is.null(rows)) unique(long$row_code) else rows
  cols <- if (is.null(cols)) unique(long$col_code) else cols
  m <- matrix(0, length(rows), length(cols), dimnames = list(rows, cols))
  keep <- long$row_code %in% rows & long$col_code %in% cols & !is.na(long$value)
  idx <- cbind(match(long$row_code[keep], rows), match(long$col_code[keep], cols))
  m[idx] <- long$value[keep]
  m
}

# Dense matrix -> long (row_code, col_code, value). `drop_zero` drops exact zeros (keeps files small;
# a dropped cell in a matrix file means 0, never missing).
cs_bea_io_mne_to_long <- function(m, drop_zero = TRUE) {
  out <- data.frame(row_code = rep(rownames(m), times = ncol(m)),
                    col_code = rep(colnames(m), each = nrow(m)),
                    value = as.vector(m), stringsAsFactors = FALSE)
  if (drop_zero) out <- out[!is.na(out$value) & out$value != 0, ]
  rownames(out) <- NULL
  out
}

# --- BEA spreadsheet / API parsers ----------------------------------------------------------------------

# BEA total rows/columns that carry no code in the summary spreadsheets: label -> BEA total code.
cs_bea_io_mne_total_codes <- function() {
  c("total intermediate" = "T005", "total value added" = "T006", "total industry output" = "T008",
    "total commodity output" = "T007", "total final uses (gdp)" = "T004", "total use of products" = "T019",
    "total industry output (basic prices)" = "T018")
}

cs_bea_io_mne_fill_codes <- function(codes, labels) {
  tc <- cs_bea_io_mne_total_codes()
  lab <- tolower(trimws(gsub("\\s*/[0-9]+/\\s*$", "", labels)))
  miss <- is.na(codes) | !nzchar(codes)
  fill <- ifelse(lab %in% names(tc), tc[lab], paste0("TOTAL:", gsub("[^a-z]+", "_", lab)))
  unname(ifelse(miss & !is.na(labels) & nzchar(labels), fill, codes))
}

# Parse one BEA I-O matrix sheet (Use / Make / Import / Requirements, summary or detail) read with
# readxl::read_excel(col_names = FALSE). The header row has "Code" or "IOCode" in column 1. Detail sheets
# put column codes on that row and labels on the row above; summary sheets put labels on that row and codes
# on the row above: the row whose column cells look like codes wins. Rows without a code but with a label
# (summary total lines) get the BEA total code (T005 ...). Blank cells are empty (0) cells; non-numeric
# markers (e.g. "...") give value NA with the marker kept in `flag`. Footnote rows are dropped.
cs_bea_io_mne_parse_matrix_sheet <- function(x) {
  x <- as.data.frame(x, stringsAsFactors = FALSE)
  x[] <- lapply(x, function(v) trimws(as.character(v)))
  hdr <- which(x[[1]] %in% c("Code", "IOCode"))[1]
  if (is.na(hdr)) stop("No 'Code' / 'IOCode' header row found")
  looks_code <- function(v) { v <- v[!is.na(v)]; if (!length(v)) 0 else mean(grepl("^[0-9A-Z][0-9A-Za-z]{0,7}$", v)) }
  a <- unlist(x[hdr, -(1:2)]); b <- if (hdr > 1) unlist(x[hdr - 1, -(1:2)]) else rep(NA_character_, length(a))
  if (looks_code(a) >= looks_code(b)) { col_codes <- a; col_labels <- b } else { col_codes <- b; col_labels <- a }
  col_codes <- cs_bea_io_mne_fill_codes(col_codes, col_labels)
  body <- x[(hdr + 1):nrow(x), , drop = FALSE]
  body[[1]] <- cs_bea_io_mne_fill_codes(body[[1]], body[[2]])
  ok <- !is.na(body[[1]]) & nzchar(body[[1]]) & nchar(body[[1]]) <= 40 &
        !grepl("^[0-9]+\\.\\s|^Note|^Source|^Legend", body[[1]])
  body <- body[ok, , drop = FALSE]
  keepc <- !is.na(col_codes) & nzchar(col_codes)
  vals <- as.matrix(body[, -(1:2), drop = FALSE])[, keepc, drop = FALSE]
  row_codes <- body[[1]]; row_labels <- body[[2]]
  long <- data.frame(row_code = rep(row_codes, times = sum(keepc)),
                     col_code = rep(unname(col_codes[keepc]), each = length(row_codes)),
                     raw = as.vector(vals), stringsAsFactors = FALSE)
  long <- long[!is.na(long$raw) & nzchar(long$raw), ]
  long$value <- suppressWarnings(as.numeric(long$raw))
  long$flag <- ifelse(is.na(long$value), long$raw, NA_character_)
  long$raw <- NULL
  rownames(long) <- NULL
  list(long = long,
       rows = data.frame(code = row_codes, label = row_labels, stringsAsFactors = FALSE),
       cols = data.frame(code = unname(col_codes[keepc]), label = unname(col_labels[keepc]), stringsAsFactors = FALSE))
}

# Parse the BEA API InputOutput Data frame (TableID, Year, RowCode, RowDescr, RowType, ColCode, ColDescr,
# ColType, DataValue). Empty row/col codes are BEA total lines: given a stable code from the description.
cs_bea_io_mne_parse_api_io <- function(d) {
  fix <- function(code, descr) ifelse(is.na(code) | !nzchar(code), paste0("TOTAL:", gsub("[^A-Za-z]+", "_", descr)), code)
  v <- trimws(as.character(d$DataValue))
  num <- suppressWarnings(as.numeric(gsub(",", "", v)))
  data.frame(table_id = as.character(d$TableID), year = as.integer(d$Year),
             row_code = fix(d$RowCode, d$RowDescr), row_label = d$RowDescr, row_type = d$RowType,
             col_code = fix(d$ColCode, d$ColDescr), col_label = d$ColDescr, col_type = d$ColType,
             value = num, flag = ifelse(is.na(num), v, NA_character_), stringsAsFactors = FALSE)
}

# Parse the "NAICS Codes" sheet of the BEA detail I-O workbooks into one row per BEA code at every level
# (sector, summary, u_summary, detail) with its parents and, for detail codes, BEA's related 2017 NAICS text.
# Layout (hierarchical): sector code col 1 + title col 2; summary code col 2 + title col 3; U.summary code
# col 3 + title col 4; detail code col 4 + title col 5, notes col 6, NAICS col 7.
cs_bea_io_mne_parse_naics_sheet <- function(x) {
  x <- as.data.frame(x, stringsAsFactors = FALSE); x[] <- lapply(x, function(v) trimws(as.character(v)))
  while (ncol(x) < 7) x[[ncol(x) + 1]] <- NA_character_
  hdr <- which(x[[1]] == "Sector")[1]
  if (is.na(hdr)) stop("No 'Sector' header in NAICS sheet")
  x <- x[(hdr + 1):nrow(x), ]
  nz <- function(v) !is.na(v) && nzchar(v)
  iscode <- function(v) nz(v) && grepl("^[0-9A-Z][0-9A-Z]{1,6}$", v)
  sector <- summary <- usum <- NA_character_
  out <- list()
  add <- function(code, label, level, naics = NA_character_, note = NA_character_)
    out[[length(out) + 1]] <<- data.frame(bea_code = code, label = label, level = level, sector_code = sector,
      summary_code = summary, u_summary_code = usum, naics_2017_text = naics, note = note, stringsAsFactors = FALSE)
  for (i in seq_len(nrow(x))) {
    r <- unlist(x[i, 1:7])
    if (nz(r[1]) && nz(r[2])) { sector <- r[1]; summary <- usum <- NA_character_; add(r[1], r[2], "sector") }
    else if (!nz(r[1]) && iscode(r[2]) && nz(r[3])) { summary <- r[2]; usum <- NA_character_; add(r[2], r[3], "summary") }
    else if (!nz(r[1]) && !nz(r[2]) && iscode(r[3]) && nz(r[4]) && !nz(r[5])) { usum <- r[3]; add(r[3], r[4], "u_summary") }
    else if (!nz(r[1]) && !nz(r[2]) && !nz(r[3]) && iscode(r[4]) && nz(r[5])) add(r[4], r[5], "detail", r[7], r[6])
  }
  out <- do.call(rbind, out); rownames(out) <- NULL
  out
}

# Expand BEA's NAICS text ("336111", "33631-2", "3363A*, 336390", "n.a.") to one row per NAICS code and grade
# the mapping (pass detail rows only): exact = one BEA code <-> one NAICS code with the same digits (trailing
# zeros ignored: 336120 <-> 33612); partial = BEA code covers several
# NAICS codes or a NAICS code split across BEA codes; inferred = range expansion; ambiguous = no NAICS given.
cs_bea_io_mne_expand_naics <- function(conc) {
  rows <- list()
  for (i in seq_len(nrow(conc))) {
    txt <- conc$naics_2017_text[i]
    parts <- if (is.na(txt) || !nzchar(txt) || grepl("^n\\.?a", txt, ignore.case = TRUE)) character() else
      trimws(unlist(strsplit(txt, ",")))
    codes <- character(); range_used <- FALSE
    for (p in parts) {
      p <- gsub("\\*$|\\s", "", p)
      if (grepl("^[0-9]+-[0-9]+$", p)) {
        a <- sub("-.*", "", p); b <- sub(".*-", "", p)
        if (nchar(b) < nchar(a)) b <- paste0(substr(a, 1, nchar(a) - nchar(b)), b)
        if (nchar(a) == nchar(b) && as.numeric(b) >= as.numeric(a) && as.numeric(b) - as.numeric(a) < 1000) {
          codes <- c(codes, as.character(seq(as.numeric(a), as.numeric(b)))); range_used <- TRUE
        } else codes <- c(codes, p)
      } else if (nzchar(p)) codes <- c(codes, p)
    }
    if (!length(codes)) codes <- NA_character_
    rows[[i]] <- data.frame(conc[rep(i, length(codes)), setdiff(names(conc), "naics_2017_text"), drop = FALSE],
                            naics_code = codes, range_expanded = range_used, stringsAsFactors = FALSE)
  }
  out <- do.call(rbind, rows); rownames(out) <- NULL
  n_per_bea <- as.vector(table(out$bea_code)[out$bea_code])
  nn <- table(out$naics_code[!is.na(out$naics_code)])
  n_per_naics <- rep(NA_integer_, nrow(out))
  has <- !is.na(out$naics_code)
  n_per_naics[has] <- as.vector(nn[out$naics_code[has]])
  out$mapping_quality <- ifelse(!has, "ambiguous",
    ifelse(out$range_expanded, "inferred",
      ifelse(n_per_bea == 1 & n_per_naics == 1 &
             sub("0+$", "", gsub("[^0-9]", "", out$bea_code)) == sub("0+$", "", out$naics_code), "exact", "partial")))
  out$range_expanded <- NULL
  out
}

# --- input-output algebra -----------------------------------------------------------------------------

# Direct requirements: column-normalise flows by output (Z diag(1/x)). Zero/NA output gives a 0 column.
cs_bea_io_mne_direct_requirements <- function(Z, x) {
  stopifnot(ncol(Z) == length(x))
  inv <- ifelse(is.na(x) | x == 0, 0, 1 / x)
  sweep(Z, 2, inv, `*`)
}

# Leontief inverse (I - A)^-1 from a square direct requirements matrix.
cs_bea_io_mne_leontief <- function(A) {
  stopifnot(nrow(A) == ncol(A))
  L <- solve(diag(nrow(A)) - A)
  dimnames(L) <- dimnames(A)
  L
}

# BEA industry-technology requirements from the Make-Use framework (Horowitz and Planting 2009, ch. 12).
# U: commodity x industry use (intermediate block); V: industry x commodity make; g: industry output;
# q: commodity output; `scrap` commodity code(s) handled by the scrap-adjusted market-share matrix
# D = diag(1/(1-p)) W, p = scrap share of each industry's output. Returns B (CxI direct), D (IxC market
# shares), and total requirements CxC, IxC, IxI.
cs_bea_io_mne_requirements <- function(U, V, g, q, scrap = character()) {
  stopifnot(identical(rownames(U), colnames(V)), identical(colnames(U), rownames(V)))
  B <- cs_bea_io_mne_direct_requirements(U, g)
  W <- cs_bea_io_mne_direct_requirements(V, q)
  if (length(scrap) && any(scrap %in% colnames(V))) {
    sc <- intersect(scrap, colnames(V))
    p <- rowSums(V[, sc, drop = FALSE]) / ifelse(g == 0, NA, g); p[is.na(p)] <- 0
    W[, sc] <- 0
    D <- sweep(W, 1, 1 / (1 - p), `*`)
  } else D <- W
  nc <- nrow(B); ni <- ncol(B)
  CxC <- solve(diag(nc) - B %*% D); dimnames(CxC) <- list(rownames(B), rownames(B))
  IxC <- D %*% CxC; dimnames(IxC) <- list(colnames(B), rownames(B))
  IxI <- solve(diag(ni) - D %*% B); dimnames(IxI) <- list(colnames(B), colnames(B))
  list(B = B, D = D, CxC = CxC, IxC = IxC, IxI = IxI)
}

# Rasmussen (1956) linkages on a Leontief inverse L: backward = column sums / mean column sum (power of
# dispersion); forward = row sums / mean row sum (sensitivity of dispersion). Values > 1 = above average.
cs_bea_io_mne_rasmussen <- function(L) {
  cs <- colSums(L); rs <- rowSums(L)
  data.frame(code = colnames(L), backward_sum = cs, backward_index = cs / mean(cs),
             forward_sum = rs[colnames(L)], forward_index = rs[colnames(L)] / mean(rs),
             stringsAsFactors = FALSE, row.names = NULL)
}

# Ghosh forward linkage (supply-side): row sums of (I - Bg)^-1, Bg = diag(1/x) Z. Reported alongside
# Rasmussen forward, which mixes demand-side coefficients and is criticised for forward linkage.
cs_bea_io_mne_ghosh_forward <- function(Z, x) {
  inv <- ifelse(is.na(x) | x == 0, 0, 1 / x)
  Bg <- sweep(Z, 1, inv, `*`)
  G <- solve(diag(nrow(Bg)) - Bg)
  rs <- rowSums(G)
  data.frame(code = rownames(Z), ghosh_forward_sum = rs, ghosh_forward_index = rs / mean(rs), row.names = NULL)
}

# Share of each row's total output sold (as intermediate input) to the target columns: rowSums(U[, target])
# / output. Use with a commodity x industry use table and commodity output (or an industry x industry flow
# matrix and industry output). Rows with zero output give NA.
cs_bea_io_mne_share_of_sales <- function(U, target, output) {
  target <- intersect(target, colnames(U))
  s <- rowSums(U[, target, drop = FALSE])
  out <- ifelse(is.na(output) | output == 0, NA_real_, s / output)
  data.frame(code = rownames(U), sales_to_target = s, output = output, share = out, stringsAsFactors = FALSE,
             row.names = NULL)
}

# Motor-vehicle industries in a BEA I-O code list: summary 3361MV; detail 3361xx assembly, 3362xx bodies and
# trailers, 3363xx parts (together = summary 3361MV). `assembly_only` keeps 3361xx.
cs_bea_io_mne_mv_codes <- function(codes, assembly_only = FALSE) {
  pat <- if (assembly_only) "^3361[0-9A-Z]{2}$" else "^336[123][0-9A-Z]{2}$|^3361MV$"
  codes[grepl(pat, codes)]
}

# Core commodity / industry codes of a requirements or use table: drops BEA totals (T..., TOTAL:...),
# value-added rows (V...), final-demand columns (F...) and tax / adjustment lines.
cs_bea_io_mne_is_core_code <- function(codes) {
  !grepl("^T[0-9]{3}|^TOTAL:|^V[0-9]{3,5}$|^F[0-9]{2,3}[A-Z0-9]*$", codes) &
    !(codes %in% c("VABAS", "VAPRO", "MDTY", "TOP", "SUB", "T00OSUB", "T00OTOP", "T00SUB", "T00TOP"))
}

# --- BEA MNE (activities of multinational enterprises / FDI) ------------------------------------------------

# Map BEA MNE DataValue strings to value + observation status. BEA codes: (D) suppressed to avoid
# disclosure of individual companies; (*) non-zero but less than $500,000 (+/-) or fewer than 50 employees;
# employment size ranges A..M replace a suppressed employment figure; "n.a." / "...." not available.
cs_bea_io_mne_mne_status <- function(v) {
  v <- trimws(as.character(v))
  num <- suppressWarnings(as.numeric(gsub(",", "", v)))
  ranges <- c(A = "1-499", F = "500-999", G = "1,000-2,499", H = "2,500-4,999", I = "5,000-9,999",
              J = "10,000-24,999", K = "25,000-49,999", L = "50,000-99,999", M = "100,000 or more")
  status <- ifelse(!is.na(num), ifelse(num == 0, "zero", "reported"),
            ifelse(v %in% c("(D)", names(ranges)), "withheld_disclosure",
            ifelse(v == "(*)", "suppressed", "not_available")))
  note <- ifelse(v == "(D)", "BEA (D): suppressed to avoid disclosure of individual companies",
          ifelse(v == "(*)", "BEA (*): non-zero but less than +/-$500,000 or fewer than 50 employees",
          ifelse(v %in% names(ranges), paste0("BEA employment size range ", v, ": ", ranges[v], " employees"),
          ifelse(is.na(num) & !is.na(v) & nzchar(v), paste0("BEA flag: ", v), NA_character_))))
  data.frame(value = num, status = status, quality_note = unname(note),
             quality_flag = ifelse(!is.na(num), "good", "unknown"), stringsAsFactors = FALSE)
}

# Unit label from BEA TableScale text; values are kept in the published unit (no rescaling).
cs_bea_io_mne_mne_unit <- function(scale) {
  s <- tolower(trimws(scale))
  ifelse(grepl("thousands of employees", s), "thousand persons",
  ifelse(grepl("^employees$|number of employees", s), "persons",
  ifelse(grepl("millions of dollars", s), "USD millions",
  ifelse(grepl("billions of dollars", s), "USD billions",
  ifelse(grepl("thousands of dollars", s), "USD thousands", scale)))))
}

# BEA international country codes -> ISO3 (countries only; aggregates and residuals are absent).
cs_bea_io_mne_country_iso3 <- function() {
  c("100" = "CAN", "200" = "ARG", "202" = "BRA", "203" = "CHL", "204" = "COL", "205" = "CRI", "207" = "DOM",
    "208" = "ECU", "210" = "GTM", "212" = "HND", "213" = "MEX", "215" = "PAN", "217" = "PER", "218" = "URY",
    "219" = "VEN", "250" = "BHS", "251" = "BRB", "252" = "BMU", "258" = "JAM", "261" = "TTO", "275" = "CUW",
    "301" = "AUT", "302" = "BEL", "304" = "CYP", "305" = "DNK", "306" = "FIN", "307" = "FRA", "308" = "DEU",
    "309" = "GIB", "310" = "GRC", "312" = "ISL", "313" = "IRL", "314" = "ITA", "315" = "LIE", "316" = "LUX",
    "317" = "MLT", "318" = "MCO", "319" = "NLD", "320" = "NOR", "321" = "PRT", "322" = "SMR", "323" = "ESP",
    "324" = "SWE", "325" = "CHE", "326" = "TUR", "327" = "GBR", "331" = "EST", "332" = "LVA", "333" = "LTU",
    "341" = "RUS", "344" = "UKR", "351" = "BGR", "354" = "HUN", "355" = "POL", "356" = "ROU", "359" = "HRV",
    "363" = "SVN", "364" = "CZE", "365" = "SVK", "410" = "EGY", "418" = "KEN", "426" = "MAR", "429" = "NGA",
    "436" = "ZAF", "453" = "MUS", "501" = "BHR", "502" = "IRN", "504" = "ISR", "505" = "JOR", "506" = "KWT",
    "507" = "LBN", "508" = "OMN", "510" = "QAT", "511" = "SAU", "513" = "ARE", "601" = "AUS", "611" = "HKG",
    "612" = "IND", "613" = "IDN", "614" = "JPN", "616" = "MAC", "617" = "MYS", "620" = "NZL", "622" = "PAK",
    "623" = "PHL", "625" = "SGP", "626" = "KOR", "628" = "TWN", "629" = "THA", "650" = "CHN", "653" = "VNM",
    "199" = "USA")
}

# Long table from one BEA MNE GetData Data frame. `row_dim` / `col_dim` say which of Row / Column is the
# industry and which the country ('industry' / 'country' / 'series'). Residual rows/columns without a code
# ("Other", "Other-Chemicals") get a code from their label (and parent) so they stay distinct, never merged
# with totals.
cs_bea_io_mne_parse_mne <- function(d, row_dim, col_dim) {
  slug <- function(x) gsub("^-|-$", "", gsub("[^A-Za-z0-9]+", "-", trimws(x)))
  r0 <- trimws(d$RowCode); c0 <- trimws(d$ColumnCode)
  ord <- if (!is.null(d$TableColumnDisplayOrder)) paste0("-c", sub("\\.0+$", "", d$TableColumnDisplayOrder)) else ""
  rord <- if (!is.null(d$TableRowDisplayOrder)) paste0("-r", sub("\\.0+$", "", d$TableRowDisplayOrder)) else ""
  # Residual lines ("Other") share code 0 / blank under the same parent: the display order keeps them apart.
  rc <- ifelse(is.na(r0) | !nzchar(r0) | r0 == "0", paste0("OTHER-", slug(d$Row), rord), r0)
  cc <- ifelse(is.na(c0) | !nzchar(c0) | c0 == "0", paste0("OTHER-", slug(paste(d$ColumnParentCode, d$Column)), ord), c0)
  n <- nrow(d)
  ind <- if (row_dim == "industry") list(rc, d$Row) else if (col_dim == "industry") list(cc, d$Column) else
    list(rep("0000", n), rep("All Industries Total", n))
  cty <- if (row_dim == "country") list(rc, d$Row) else if (col_dim == "country") list(cc, d$Column) else
    list(rep("000", n), rep("All Countries Total", n))
  st <- cs_bea_io_mne_mne_status(d$DataValue)
  data.frame(series_id = as.character(d$SeriesID), series_name = d$SeriesName, year = as.character(d$Year),
             industry_code = ind[[1]], industry_label = trimws(ind[[2]]),
             country_code = cty[[1]], country_label = trimws(gsub("^-+\\s*", "", cty[[2]])),
             unit = cs_bea_io_mne_mne_unit(d$TableScale), raw_value = d$DataValue, st, stringsAsFactors = FALSE)
}

# Counterpart (UBO country) id for MNE observations: NA for the all-countries total, ISO3 when mapped,
# 'BEA-CTY-<code>' for BEA aggregates / residuals.
cs_bea_io_mne_counterpart <- function(country_code) {
  iso <- cs_bea_io_mne_country_iso3()
  unname(ifelse(country_code == "000", NA_character_,
         ifelse(country_code %in% names(iso), iso[country_code], paste0("BEA-CTY-", country_code))))
}

# --- technology I-O targets (config/capability_space/technologies/<tech>/networks.yml io_targets) ------------

# Target industries of one share-of-sales indicator: a regex over the table's industry codes (`pattern`) or an
# explicit code list (`targets`; codes absent from the table are dropped later by cs_bea_io_mne_share_of_sales).
cs_bea_io_mne_target_codes <- function(codes, targets = NULL, pattern = NULL) {
  if (!is.null(pattern)) codes[grepl(pattern, codes)] else as.character(unlist(targets))
}

# Union of one io_targets field ("summary", "detail") over technology specs, first technology first.
cs_bea_io_mne_io_targets <- function(specs, what) {
  unique(as.character(unlist(lapply(specs, function(s) s[[what]]))))
}

# All share-of-sales definitions over technology specs, in order; an indicator listed twice is kept once.
cs_bea_io_mne_share_specs <- function(specs) {
  out <- unlist(lapply(specs, function(s) s$share_of_sales), recursive = FALSE)
  if (!length(out)) return(list())
  ids <- vapply(out, function(x) x$indicator, "")
  out[!duplicated(ids)]
}
