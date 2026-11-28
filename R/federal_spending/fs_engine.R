# Federal spending tracker: classification engine (docs/federal-spending-tracker-methodology.md). Pure: data frames in,
# data frames out; all IO is in scripts/47_pull_federal_spending.R and scripts/48_build_federal_spending.R.
#
# Five ledgers are kept apart and never added together:
#   authorized    statute (config/federal_spending/legislation_provisions.csv, statutory_programs.csv)
#   appropriated  budget authority by Treasury account (USAspending File A, budget_authority_appropriated_amount)
#   obligated     USAspending File B obligations_incurred by account x program activity x object class x DEFC
#   outlaid       USAspending File B gross_outlay_amount (and Treasury Table 5 outlays for refundable / elective-pay credits)
#   tax_expenditure  Treasury OTA revenue-loss estimates by provision (a projection; not additive across provisions)
#
# Every amount is mapped to NIPO's technology x supply-chain stage cells (with shares for multi-technology lines) and to
# an instrument archetype of config/industrial_policy/instruments.csv (and so to a GTA NIPO intervention type).

fs_num <- function(x) { v <- suppressWarnings(as.numeric(x)); v[is.na(v)] <- 0; v }

# "Solar|Deployment:0.6;Wind|Deployment:0.4" -> data.frame(tech, stage, share). A cell without a share takes the rest.
fs_parse_cells <- function(x) {
  if (is.na(x) || !nzchar(x)) return(data.frame(tech = "Unclassified", stage = "All", share = 1, stringsAsFactors = FALSE))
  parts <- trimws(strsplit(x, ";", fixed = TRUE)[[1]])
  cell <- sub(":.*$", "", parts)
  sh <- ifelse(grepl(":", parts), suppressWarnings(as.numeric(sub("^.*:", "", parts))), NA_real_)
  if (any(is.na(sh))) sh[is.na(sh)] <- (1 - sum(sh, na.rm = TRUE)) / sum(is.na(sh))
  data.frame(tech = sub("\\|.*$", "", cell), stage = sub("^.*\\|", "", cell), share = sh, stringsAsFactors = FALSE)
}

fs_cells_valid <- function(x) {
  p <- fs_parse_cells(x)
  abs(sum(p$share) - 1) < 1e-6 && all(nzchar(p$tech)) && all(nzchar(p$stage))
}

# First matching rule (by priority) for each row; '' in a rule column matches anything.
fs_first_match <- function(df, rules, cols) {
  rules <- rules[order(as.numeric(rules$priority)), , drop = FALSE]
  out <- rep(NA_integer_, nrow(df))
  for (k in seq_len(nrow(rules))) {
    todo <- is.na(out)
    if (!any(todo)) break
    ok <- todo
    for (cn in names(cols)) {
      pat <- rules[[cn]][k]
      if (!is.na(pat) && nzchar(pat)) ok <- ok & grepl(pat, df[[cols[[cn]]]], perl = TRUE, ignore.case = TRUE)
    }
    out[ok] <- k
  }
  list(index = out, rules = rules)
}

fs_tag_legislation <- function(df, rules) {
  m <- fs_first_match(df, rules, list(defc_regex = "disaster_emergency_fund_code", account_regex = "federal_account_symbol",
                                      bpoa_regex = "beginning_period_of_availability", epoa_regex = "ending_period_of_availability",
                                      pa_regex = "program_activity_name"))
  ifelse(is.na(m$index), "Base", m$rules$legislation[m$index])
}

# Program map: rows keyed by federal account (exact) and a program-activity regex; the most specific row wins
# (priority column, then a non-default regex before the account default '.*').
fs_match_program <- function(df, pmap) {
  # an agency default ("012-*") is tried after every account-specific row; file order breaks ties
  default_pri <- ifelse(grepl("\\*", pmap$federal_account), 1000, ifelse(pmap$pa_regex %in% c("", ".*"), 100, 10)) + seq_len(nrow(pmap)) / 1e4
  pmap$priority <- if (is.null(pmap$priority)) default_pri else ifelse(is.na(pmap$priority) | !nzchar(pmap$priority), default_pri, pmap$priority)
  pmap$account_regex <- paste0("^", gsub("\\*", "[0-9]{4}", pmap$federal_account), "$")
  pmap$pa_regex[is.na(pmap$pa_regex) | !nzchar(pmap$pa_regex)] <- ".*"
  m <- fs_first_match(df, pmap, list(account_regex = "federal_account_symbol", pa_regex = "program_activity_name"))
  list(index = m$index, map = m$rules)
}

# Object class -> instrument family by longest matching prefix.
fs_object_class <- function(code, ocmap) {
  code <- as.character(code)
  fam <- rep("unknown", length(code)); sup <- rep(TRUE, length(code)); best <- rep(0L, length(code))
  for (k in seq_len(nrow(ocmap))) {
    p <- ocmap$object_class_prefix[k]
    hit <- startsWith(code, p) & nchar(p) > best
    fam[hit] <- ocmap$instrument_family[k]; sup[hit] <- toupper(ocmap$counts_as_support[k]) == "TRUE"; best[hit] <- nchar(p)
  }
  data.frame(instrument_family = fam, counts_as_support = sup, stringsAsFactors = FALSE)
}

# The archetype of a File B line: the program map's archetype for support lines, `program_administration` for overhead;
# a map row may give `archetype_by_family` overrides ("grant_or_subsidy=capital_grant;rd_contract=rd_grant_mission").
fs_archetype <- function(map_arch, by_family, family, support) {
  out <- ifelse(support, map_arch, "program_administration")
  for (i in which(support & !is.na(by_family) & nzchar(by_family))) {
    kv <- strsplit(strsplit(by_family[i], ";", fixed = TRUE)[[1]], "=", fixed = TRUE)
    hit <- Filter(function(p) length(p) == 2 && trimws(p[1]) == family[i], kv)
    if (length(hit)) out[i] <- trimws(hit[[1]][2])
  }
  out[is.na(out) | !nzchar(out)] <- "unclassified"
  out
}

# Classify File B rows (one data frame of all agencies and years) and split them across cells.
# Reimbursable lines (work for other agencies) are dropped to avoid double counting the same dollars.
fs_classify_file_b <- function(b, pmap, ocmap, rules) {
  b <- b[toupper(b$direct_or_reimbursable_funding_source) != "R", , drop = FALSE]
  b$legislation <- fs_tag_legislation(b, rules)
  oc <- fs_object_class(b$object_class_code, ocmap)
  b$instrument_family <- oc$instrument_family; b$counts_as_support <- oc$counts_as_support
  pm <- fs_match_program(b, pmap)
  mp <- pm$map[pm$index, , drop = FALSE]
  if (!is.null(mp$support_override)) b$counts_as_support[!is.na(pm$index) & toupper(mp$support_override) == "FALSE"] <- FALSE
  b$map_id <- ifelse(is.na(pm$index), NA_character_, mp$map_id)
  b$ips_records <- ifelse(is.na(pm$index), NA_character_, mp$ips_records)
  b$scope <- ifelse(is.na(pm$index), "unmapped", mp$scope)
  b$innovation_stage <- ifelse(is.na(pm$index), NA_character_, mp$innovation_stage)
  b$archetype <- fs_archetype(ifelse(is.na(pm$index), "unclassified", mp$archetype), if (is.null(mp$archetype_by_family)) NA else mp$archetype_by_family,
                              b$instrument_family, b$counts_as_support)
  b$cells <- ifelse(is.na(pm$index), NA_character_, mp$cells)
  b$obligations <- fs_num(b$obligations_incurred); b$outlays <- fs_num(if (!is.null(b$gross_outlay_amount_FYB_to_period_end)) b$gross_outlay_amount_FYB_to_period_end else b$gross_outlay_amount)
  keep <- c("fiscal_year", "agency", "federal_account_symbol", "federal_account_name", "treasury_account_symbol", "beginning_period_of_availability",
            "ending_period_of_availability", "program_activity_name", "object_class_code", "disaster_emergency_fund_code", "legislation",
            "instrument_family", "counts_as_support", "map_id", "ips_records", "scope", "innovation_stage", "archetype", "cells", "obligations", "outlays")
  b <- b[, intersect(keep, names(b)), drop = FALSE]
  fs_split_cells(b)
}

# Expand each row across its cells (amount columns x share).
fs_split_cells <- function(df, amount_cols = c("obligations", "outlays")) {
  if (!nrow(df)) return(cbind(df, tech = character(), stage = character(), share = numeric()))
  keys <- unique(df$cells)
  parsed <- lapply(keys, fs_parse_cells); names(parsed) <- ifelse(is.na(keys), "<NA>", keys)
  idx <- rep(seq_len(nrow(df)), vapply(df$cells, function(k) nrow(parsed[[ifelse(is.na(k), "<NA>", k)]]), integer(1)))
  cel <- do.call(rbind, lapply(df$cells, function(k) parsed[[ifelse(is.na(k), "<NA>", k)]]))
  out <- cbind(df[idx, , drop = FALSE], cel)
  for (a in intersect(amount_cols, names(out))) out[[a]] <- out[[a]] * out$share
  rownames(out) <- NULL
  out
}

# Budget authority (File A, by TAS and year) split across cells and archetypes in proportion to the direct support
# obligations of the same TAS (all years pooled); a TAS with no classified obligations falls back to its federal
# account's mix, then to "Unclassified". Each row says which basis it used.
fs_allocate_budget_authority <- function(a, classified) {
  a$budget_authority <- fs_num(a$budget_authority_appropriated_amount)
  a <- a[a$budget_authority != 0, , drop = FALSE]
  sup <- classified[classified$counts_as_support & classified$obligations > 0, , drop = FALSE]
  mix_of <- function(key_col) {
    if (!nrow(sup)) return(list())
    g <- stats::aggregate(obligations ~ k + tech + stage + archetype + legislation + scope,
                          data = transform(sup, k = sup[[key_col]]), FUN = sum)
    split(g, g$k)
  }
  by_tas <- mix_of("treasury_account_symbol"); by_fa <- mix_of("federal_account_symbol")
  rows <- lapply(seq_len(nrow(a)), function(i) {
    r <- a[i, ]
    mix <- by_tas[[r$treasury_account_symbol]]; basis <- "tas_obligation_mix"
    if (is.null(mix)) { mix <- by_fa[[r$federal_account_symbol]]; basis <- "account_obligation_mix" }
    if (is.null(mix)) return(data.frame(fiscal_year = r$fiscal_year, agency = r$agency, federal_account_symbol = r$federal_account_symbol,
      treasury_account_symbol = r$treasury_account_symbol, tech = "Unclassified", stage = "All", archetype = "unclassified", legislation = NA_character_,
      scope = "unmapped", budget_authority = r$budget_authority, basis = "none", stringsAsFactors = FALSE))
    w <- mix$obligations / sum(mix$obligations)
    data.frame(fiscal_year = r$fiscal_year, agency = r$agency, federal_account_symbol = r$federal_account_symbol,
               treasury_account_symbol = r$treasury_account_symbol, tech = mix$tech, stage = mix$stage, archetype = mix$archetype,
               legislation = mix$legislation, scope = mix$scope, budget_authority = r$budget_authority * w, basis = basis, stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

# Treasury OTA tax expenditures (long: edition, fiscal_year, line, table, amount_musd) -> cells via the map.
fs_classify_tax_expenditures <- function(te, temap) {
  m <- fs_first_match(te, transform(temap, priority = seq_len(nrow(temap))), list(ota_line_regex = "line"))
  te <- te[!is.na(m$index), , drop = FALSE]; mp <- m$rules[m$index[!is.na(m$index)], , drop = FALSE]
  te$provision <- mp$provision; te$archetype <- mp$archetype; te$cells <- mp$cells; te$scope <- mp$scope
  te$amount <- fs_num(te$amount_musd) * 1e6
  fs_split_cells(te, "amount")
}

# Statutory layer (authorized / appropriated by law, or scored tax expenditures) split across cells.
fs_statutory_cells <- function(prov) {
  prov <- prov[toupper(prov$counted_in_total) == "TRUE", , drop = FALSE]
  prov$amount <- fs_num(prov$amount_usd)
  fs_split_cells(prov, "amount")
}

# Treasury OTA workbook sheet (read with col_names = FALSE, all text) -> long rows. The year header row is the first row
# holding four-digit years; data rows have a line number in column 1 and the provision in column 2.
fs_parse_ota_sheet <- function(sheet, edition, table) {
  s <- as.data.frame(sheet, stringsAsFactors = FALSE)
  is_year <- function(v) grepl("^(19|20)[0-9]{2}(\\.0)?$", trimws(v))
  hdr <- which(apply(s, 1, function(r) sum(is_year(r), na.rm = TRUE) >= 5))[1]
  if (is.na(hdr)) return(data.frame())
  ycols <- which(is_year(unlist(s[hdr, ])))
  years <- as.integer(as.numeric(unlist(s[hdr, ycols])))
  body <- s[(hdr + 1):nrow(s), , drop = FALSE]
  line_ok <- grepl("^[0-9]+(\\.0)?$", trimws(body[[1]])) & !is.na(body[[2]])
  body <- body[line_ok, , drop = FALSE]
  if (!nrow(body)) return(data.frame())
  out <- do.call(rbind, lapply(seq_along(ycols), function(j) data.frame(
    edition = edition, table = table, line_no = as.integer(as.numeric(body[[1]])), line = trimws(gsub("\\s+[0-9]+/\\s*$", "", body[[2]])),
    fiscal_year = years[j], amount_musd = suppressWarnings(as.numeric(body[[ycols[j]]])), first_year = j == 1, stringsAsFactors = FALSE)))
  out[!is.na(out$amount_musd), , drop = FALSE]
}

# Total over any grouping, for one amount column.
fs_total <- function(df, by, amount) {
  if (!nrow(df)) return(data.frame())
  f <- stats::as.formula(paste(amount, "~", paste(by, collapse = " + ")))
  stats::aggregate(f, data = df, FUN = sum)
}
