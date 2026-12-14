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
# (priority column, then a non-default regex before the account default '.*'). An optional `defc_regex` limits a row to
# lines with a matching disaster emergency fund code (e.g. IIJA money only) and puts it ahead of the account's other rows.
fs_match_program <- function(df, pmap) {
  # an agency default ("012-*") is tried after every account-specific row; file order breaks ties
  has_defc <- if (is.null(pmap$defc_regex)) rep(FALSE, nrow(pmap)) else !is.na(pmap$defc_regex) & nzchar(pmap$defc_regex)
  default_pri <- ifelse(grepl("\\*", pmap$federal_account), 1000, ifelse(pmap$pa_regex %in% c("", ".*"), 100, 10)) - 5 * has_defc + seq_len(nrow(pmap)) / 1e4
  pmap$priority <- if (is.null(pmap$priority)) default_pri else ifelse(is.na(pmap$priority) | !nzchar(pmap$priority), default_pri, pmap$priority)
  pmap$account_regex <- paste0("^", gsub("\\*", "[0-9]{4}", pmap$federal_account), "$")
  pmap$pa_regex[is.na(pmap$pa_regex) | !nzchar(pmap$pa_regex)] <- ".*"
  cols <- list(account_regex = "federal_account_symbol", pa_regex = "program_activity_name")
  if (any(has_defc) && !is.null(df$disaster_emergency_fund_code)) {
    pmap$defc_regex[!has_defc] <- ""
    cols$defc_regex <- "disaster_emergency_fund_code"
  }
  m <- fs_first_match(df, pmap, cols)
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
fs_classify_file_b <- function(b, pmap, ocmap, rules, award_mix = NULL) {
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
  # "AWARD_MIX": split by the classified awards funded from the same federal account (EPA reports program activity as
  # UNKNOWN); without awards the line stays Unclassified. Scope then follows each cell's technology. Keys, first hit
  # wins: same fiscal year and IIJA money only (IIJA lines), IIJA pooled, then same year all money, TAS, federal account.
  # Only File C (fs_award_financial_mix) gives IIJA and year keys; among same-name keys the first wins, so it goes first.
  am <- !is.na(b$cells) & b$cells == "AWARD_MIX"
  if (any(am)) {
    mix <- if (is.null(award_mix)) character(0) else award_mix
    tas <- b$treasury_account_symbol[am]; fa <- b$federal_account_symbol[am]; iija <- b$legislation[am] == "IIJA"
    fy <- paste0("FY", b$fiscal_year[am], ":")
    keys <- cbind(ifelse(iija, paste0(fy, "IIJA-TAS:", tas), ""), ifelse(iija, paste0("IIJA-TAS:", tas), ""), ifelse(iija, paste0("IIJA-FA:", fa), ""),
                  paste0(fy, "TAS:", tas), paste0("TAS:", tas), paste0("FA:", fa))
    pick <- rep(NA_character_, sum(am))
    for (j in seq_len(ncol(keys))) { hit <- is.na(pick) & keys[, j] %in% names(mix); pick[hit] <- unname(mix[keys[hit, j]]) }
    b$cells[am] <- pick
    b$scope[am] <- "by_cell"
  }
  b$obligations <- fs_num(b$obligations_incurred); b$outlays <- fs_num(if (!is.null(b$gross_outlay_amount_FYB_to_period_end)) b$gross_outlay_amount_FYB_to_period_end else b$gross_outlay_amount)
  keep <- c("fiscal_year", "agency", "federal_account_symbol", "federal_account_name", "treasury_account_symbol", "beginning_period_of_availability",
            "ending_period_of_availability", "program_activity_name", "object_class_code", "disaster_emergency_fund_code", "legislation",
            "instrument_family", "counts_as_support", "map_id", "ips_records", "scope", "innovation_stage", "archetype", "cells", "obligations", "outlays")
  b <- b[, intersect(keep, names(b)), drop = FALSE]
  out <- fs_split_cells(b)
  out$scope <- fs_normalise_scope(out$scope, out$tech)
  out
}

# Scope follows each cell's technology for lines marked in / adjacent / by_cell (a mixed line can hold both); "out" and
# "unmapped" stay; an Unclassified cell is "unclassified".
fs_normalise_scope <- function(scope, tech) {
  derive <- scope %in% c("in", "adjacent", "by_cell")
  s <- ifelse(derive, fs_scope_of_tech(tech), scope)
  ifelse(tech == "Unclassified" & scope != "unmapped", "unclassified", s)
}

FS_HEADLINE_TECHS <- c("Batteries", "Solar", "Electric Grid", "Electric Vehicles", "Wind", "Nuclear", "Gas", "Oil", "Coal", "Geothermal", "Green Hydrogen")
fs_scope_of_tech <- function(tech) ifelse(tech %in% FS_HEADLINE_TECHS, "in", ifelse(tech %in% c("Out of scope", "Unclassified"), ifelse(tech == "Unclassified", "unmapped", "out"), "adjacent"))

# ---- Award level (prime award summaries from scripts/49) ------------------------------------------------------------

# "068-2022/2031-0108-000" or "068-X-0103-000" -> federal account and availability.
fs_parse_tas <- function(tas) {
  tas <- trimws(sub(";.*$", "", tas))
  p <- strsplit(tas, "-", fixed = TRUE)
  p <- lapply(p, function(x) if (length(x) == 5) x[-1] else x)   # drop an allocation-transfer agency prefix ("068-068-X-8145-000")
  get <- function(i) vapply(p, function(x) if (length(x) >= i) x[i] else "", character(1))
  ag <- get(1); per <- get(2); main <- get(3)
  data.frame(federal_account_symbol = ifelse(nzchar(main), paste0(ag, "-", main), ""), treasury_account_symbol = tas,
             beginning_period_of_availability = ifelse(grepl("/", per), sub("/.*$", "", per), ""),
             ending_period_of_availability = ifelse(grepl("/", per), sub("^.*/", "", per), ""), stringsAsFactors = FALSE)
}

fs_rule_field <- function(aw, field) switch(field,
  recipient = aw$recipient_name, description = aw$prime_award_base_transaction_description, cfda = aw$cfda_numbers_and_titles,
  stop("Unknown award rule field: ", field))

fs_first_rule <- function(aw, rules) {
  rules <- rules[order(as.numeric(rules$priority)), , drop = FALSE]
  out <- rep(NA_integer_, nrow(aw))
  for (k in seq_len(nrow(rules))) {
    todo <- is.na(out); if (!any(todo)) break
    v <- fs_rule_field(aw, rules$field[k]); v[is.na(v)] <- ""
    ok <- todo & grepl(rules$regex[k], v, perl = TRUE, ignore.case = TRUE)
    flt <- if (is.null(rules$cfda_filter)) "" else rules$cfda_filter[k]   # a rule can be limited to some assistance listings
    if (!is.na(flt) && nzchar(flt)) ok <- ok & grepl(flt, fs_rule_field(aw, "cfda"), perl = TRUE)
    out[ok] <- k
  }
  list(index = out, rules = rules)
}

# Classify prime awards: programme and legislation (DEFC Z/1 -> IIJA; else the programme rule; else the
# funding TAS through the legislation rules), technology cells and archetype (award rules), and the four measures.
fs_classify_awards <- function(aw, arules, aprog, leg_rules) {
  if (!nrow(aw)) return(data.frame())
  aw$fiscal_year <- suppressWarnings(as.integer(aw$award_base_action_date_fiscal_year))
  tr <- fs_first_rule(aw, arules); mp <- tr$rules[tr$index, , drop = FALSE]
  pr <- fs_first_rule(aw, aprog); pp <- pr$rules[pr$index, , drop = FALSE]
  tas <- fs_parse_tas(if (is.null(aw$treasury_accounts_funding_this_award)) rep("", nrow(aw)) else aw$treasury_accounts_funding_this_award)
  defc <- if (is.null(aw$disaster_emergency_fund_codes)) rep("", nrow(aw)) else aw$disaster_emergency_fund_codes
  tas_leg <- fs_tag_legislation(cbind(tas, disaster_emergency_fund_code = "", program_activity_name =
                                        if (is.null(aw$program_activities_funding_this_award)) "" else aw$program_activities_funding_this_award), leg_rules)
  leg <- ifelse(grepl("(^|;)[[:space:]]*(Z|1)[[:space:]]*:", defc), "IIJA",
           ifelse(!is.na(pr$index) & pp$legislation != "Base", pp$legislation, tas_leg))
  out <- data.frame(pull_id = aw$pull_id, award_key = aw$assistance_award_unique_key %||% aw$award_id_fain, fiscal_year = aw$fiscal_year,
                    recipient_name = aw$recipient_name, cfda = sub(":.*$", "", aw$cfda_numbers_and_titles),
                    program = ifelse(is.na(pr$index), NA_character_, pp$program), legislation = leg,
                    federal_account_symbol = tas$federal_account_symbol, treasury_account_symbol = tas$treasury_account_symbol, rule = ifelse(is.na(tr$index), NA_character_, mp$priority),
                    cells = ifelse(is.na(tr$index), NA_character_, mp$cells), archetype = ifelse(is.na(tr$index), "unclassified", mp$archetype),
                    scope = ifelse(is.na(tr$index), "unmapped", mp$scope), confidence = ifelse(is.na(tr$index), NA_character_, mp$confidence),
                    ips_records = ifelse(is.na(tr$index), NA_character_, mp$ips_records),
                    obligations = fs_num(aw$total_obligated_amount), outlays = fs_num(aw$total_outlayed_amount),
                    loan_face_value = fs_num(aw$total_face_value_of_loan), loan_subsidy_cost = fs_num(aw$total_loan_subsidy_cost),
                    loan_number = aw$loan_number %||% NA_character_, superseded = aw$superseded %||% FALSE,
                    stringsAsFactors = FALSE)
  out <- fs_split_cells(out, c("obligations", "outlays", "loan_face_value", "loan_subsidy_cost"))
  out$scope <- fs_normalise_scope(out$scope, out$tech)
  out
}

# Loan terms from transactions (scripts/49 *_transactions.csv). USAspending restates the full face value on every
# modification and the award summary adds them up, so: current face value and subsidy cost = the latest transaction with a
# non-zero value; peak = the largest; loan number read from the descriptions (A1031, EIR0005, 1349, F1039...).
fs_loan_terms <- function(tx) {
  if (is.null(tx) || !nrow(tx)) return(data.frame())
  tx <- tx[order(tx$assistance_award_unique_key, tx$action_date, tx$modification_number), , drop = FALSE]
  num <- function(v) { x <- suppressWarnings(as.numeric(v)); x[is.na(x)] <- 0; x }
  tx$fv <- num(tx$face_value_of_loan); tx$sc <- num(tx$original_loan_subsidy_cost)
  loan_no <- function(txt) {
    m <- regmatches(txt, regexpr("(EIR[0-9]{4}|TE[0-9]{4}|[AF][0-9]{4}|LOAN( NUMBER| NO[.]?)? #?[0-9]{3,5})", toupper(txt)))
    if (length(m)) gsub("[^A-Z0-9]", "", sub("^LOAN( NUMBER| NO[.]?)? #?", "", m[1])) else NA_character_
  }
  do.call(rbind, lapply(split(tx, tx$assistance_award_unique_key), function(d) {
    nzf <- d$fv[d$fv != 0]; nzs <- d$sc[d$sc != 0]
    nos <- stats::na.omit(vapply(paste(d$transaction_description, d$prime_award_base_transaction_description), loan_no, character(1)))
    data.frame(award_key = d$assistance_award_unique_key[1], loan_face_value = if (length(nzf)) utils::tail(nzf, 1) else 0,
               loan_face_peak = if (length(nzf)) max(nzf) else 0, loan_subsidy_cost = if (length(nzs)) utils::tail(nzs, 1) else 0,
               loan_number = if (length(nos)) nos[1] else NA_character_, last_action_date = max(d$action_date), stringsAsFactors = FALSE)
  }))
}

# Replace award-summary loan amounts with the transaction terms, and keep one award per borrower and loan number (a
# conditional commitment and its closing can be two awards for the same loan; the latest wins, the others are zeroed
# and marked superseded).
fs_apply_loan_terms <- function(aw, terms) {
  if (!nrow(terms)) { aw$loan_number <- NA_character_; aw$superseded <- FALSE; return(aw) }
  k <- match(aw$assistance_award_unique_key, terms$award_key); hit <- !is.na(k)
  aw$total_face_value_of_loan[hit] <- terms$loan_face_value[k[hit]]
  aw$total_loan_subsidy_cost[hit] <- terms$loan_subsidy_cost[k[hit]]
  aw$loan_face_peak <- ifelse(hit, terms$loan_face_peak[k], NA_real_)
  aw$loan_number <- ifelse(hit, terms$loan_number[k], NA_character_)
  last <- ifelse(hit, terms$last_action_date[k], aw$award_base_action_date)
  aw$superseded <- FALSE
  grp <- ifelse(is.na(aw$loan_number), NA_character_, paste(aw$recipient_name, aw$loan_number))
  for (g in unique(grp[!is.na(grp) & duplicated(grp)])) {
    i <- which(grp == g); keep <- i[which.max(as.Date(substr(aw$award_base_action_date[i], 1, 10)))]
    drop <- setdiff(i, keep)
    aw$superseded[drop] <- TRUE; aw$total_face_value_of_loan[drop] <- "0"; aw$total_loan_subsidy_cost[drop] <- "0"
  }
  aw
}

# Cell mix of classified awards (by obligations) as cells strings, keyed "TAS:<treasury account>" and "FA:<federal
# account>", for AWARD_MIX lines (TAS first: one federal account can hold IIJA water money and IRA GGRF money).
fs_award_mix <- function(classified_awards, min_share = 0.001) {
  a <- classified_awards[classified_awards$obligations > 0, , drop = FALSE]
  if (!nrow(a)) return(character(0))
  one <- function(key) {
    a$k <- key[classified_awards$obligations > 0]
    x <- a[nzchar(a$k) & a$k != "TAS:" & a$k != "FA:", , drop = FALSE]
    if (!nrow(x)) return(character(0))
    g <- stats::aggregate(obligations ~ k + tech + stage, data = x, FUN = sum)
    fs_mix_strings(split(g, g$k), min_share)
  }
  c(one(paste0("TAS:", classified_awards$treasury_account_symbol)), one(paste0("FA:", classified_awards$federal_account_symbol)))
}

# Cell mix from File C (award financial: one row per award x Treasury account x DEFC, scripts/49): each row is
# classified by the award rules on its own assistance listing and description, weighted by the obligations it draws
# from that account. Keyed "IIJA-TAS:" / "IIJA-FA:" (rows with DEFC Z or 1) and "TAS:" / "FA:" (all rows); these keys go
# before the award-summary mix, whose weights are award totals across every account funding an award. A
# tech x stage cell whose net obligations under a key are not positive (deobligations) is dropped.
fs_award_financial_mix <- function(fc, arules, min_share = 0.001) {
  if (is.null(fc) || !nrow(fc)) return(character(0))
  aw <- data.frame(recipient_name = fc$recipient_name, prime_award_base_transaction_description = fc$prime_award_base_transaction_description,
                   cfda_numbers_and_titles = paste0(fc$cfda_number, ": ", fc$cfda_title), stringsAsFactors = FALSE)
  tr <- fs_first_rule(aw, arules); mp <- tr$rules[tr$index, , drop = FALSE]
  x <- data.frame(row = seq_len(nrow(fc)), tas = fc$treasury_account_symbol, fa = fc$federal_account_symbol,
                  iija = grepl("^(Z|1)$", trimws(fc$disaster_emergency_fund_code)),
                  cells = ifelse(is.na(tr$index), "Unclassified|All", mp$cells), obligations = fs_num(fc$transaction_obligated_amount),
                  stringsAsFactors = FALSE)
  x <- fs_split_cells(x, "obligations")
  one <- function(prefix, key, rows) {
    d <- x[rows & nzchar(key), , drop = FALSE]
    if (!nrow(d)) return(character(0))
    d$k <- paste0(prefix, key[rows & nzchar(key)])
    g <- stats::aggregate(obligations ~ k + tech + stage, data = d, FUN = sum)
    g <- g[g$obligations > 0, , drop = FALSE]
    if (!nrow(g)) return(character(0))
    fs_mix_strings(split(g, g$k), min_share)
  }
  all_rows <- rep(TRUE, nrow(x))
  pooled <- c(one("IIJA-TAS:", x$tas, x$iija), one("IIJA-FA:", x$fa, x$iija), one("TAS:", x$tas, all_rows), one("FA:", x$fa, all_rows))
  # File C breaks each fiscal year's File B down by award, so year-keyed mixes ("FY2024:IIJA-TAS:...") come first: a
  # pooled mix would carry one year's programmes into another (NEVI got its own listing and most of its obligations in
  # FY2026, outside the File B years).
  if (is.null(fc$fiscal_year)) return(pooled)
  yr <- paste0("FY", fc$fiscal_year[x$row])
  c(one("", paste0(yr, ":IIJA-TAS:", x$tas), x$iija), one("", paste0(yr, ":TAS:", x$tas), all_rows), pooled)
}

fs_mix_strings <- function(groups, min_share) {
  vapply(groups, function(x) {
    w <- x$obligations / sum(x$obligations); keep <- w >= min_share; w <- w[keep] / sum(w[keep]); x <- x[keep, ]
    w <- round(w, 6); w[length(w)] <- 1 - sum(w[-length(w)])
    paste0(x$tech, "|", x$stage, ":", format(w, scientific = FALSE, trim = TRUE), collapse = ";")
  }, character(1))
}

`%||%` <- function(a, b) if (is.null(a)) b else a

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

# IIJA cumulative budgetary resources by agency (USAspending DEFC endpoint, Z + 1; File A carries no DEFC, and the
# endpoint's federal-account breakdown times out) split across cells by each agency's IIJA support-obligation mix.
# `defc`: code (3-digit toptier), description, total_budgetary_resources, obligation, outlay. Agencies with no IIJA
# obligations in the classified lines (not pulled) stay one unmapped row.
fs_allocate_defc_totals <- function(defc, classified) {
  sup <- classified[classified$legislation == "IIJA" & classified$counts_as_support & classified$obligations > 0, , drop = FALSE]
  sup$code <- substr(sup$federal_account_symbol, 1, 3)
  g <- if (nrow(sup)) stats::aggregate(obligations ~ code + tech + stage + archetype + scope, data = sup, FUN = sum) else NULL
  do.call(rbind, lapply(seq_len(nrow(defc)), function(i) {
    d <- defc[i, ]; tbr <- fs_num(d$total_budgetary_resources)
    mix <- if (is.null(g)) g else g[g$code == d$code, , drop = FALSE]
    if (is.null(mix) || !nrow(mix)) return(data.frame(code = d$code, agency_name = d$description, tech = "Unclassified", stage = "All",
      archetype = "unclassified", scope = "unmapped", budget_authority = tbr, basis = "agency_not_in_pull", stringsAsFactors = FALSE))
    data.frame(code = d$code, agency_name = d$description, tech = mix$tech, stage = mix$stage, archetype = mix$archetype, scope = mix$scope,
               budget_authority = tbr * mix$obligations / sum(mix$obligations), basis = "defc_agency_total_x_iija_obligation_mix",
               stringsAsFactors = FALSE)
  }))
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
