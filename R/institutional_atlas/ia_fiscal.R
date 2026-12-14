# Institutional Atlas: fiscal crosswalk to the federal spending tracker (pure).
#
# The Atlas does NOT build a second fiscal database. Obligations, outlays, loan principal/subsidy and tax
# expenditures come from outputs/federal_spending (scripts/48); the Atlas only attributes tracker rows to Atlas
# programs, through the links the tracker already carries (map_id, ips_records, tax provision labels).
#
# Rules (docs/institutional_atlas/METHODOLOGY.md, section 5):
#   * fiscal measures are never added across types (IA_SPENDING_MEASURES vs IA_EXPOSURE_MEASURES vs IA_TAX_MEASURES);
#   * a tracker row linked to more than one Atlas program is reported in each with shared = TRUE and must not be summed
#     across programs;
#   * loan face value is exposure (loan_principal); only loan_subsidy_cost is spending;
#   * tax expenditure outlays (elective pay, refundable portions) also appear in File B obligations of 020-09xx
#     accounts: both are kept, flagged, never added.

ia_split_ids <- function(x) {
  if (is.null(x) || is.na(x) || !nzchar(x)) return(character())
  v <- trimws(unlist(strsplit(x, "[;|,]")))
  v[nzchar(v)]
}

# Program -> tracker keys (map_ids, IPS ids, tax provision labels).
ia_program_fiscal_keys <- function(programs, prog_ips) {
  rows <- list()
  for (i in seq_len(nrow(programs))) {
    pid <- programs$program_id[i]
    add <- function(kind, keys) if (length(keys)) rows[[length(rows) + 1]] <<-
      data.frame(program_id = pid, key_type = kind, key = keys, stringsAsFactors = FALSE)
    add("map_id", ia_split_ids(programs$fedspend_map_ids[i]))
    add("ips", prog_ips$policy_id[prog_ips$program_id == pid])
    tp <- programs$tax_expenditure_provisions[i]
    if (!is.na(tp) && nzchar(tp)) {   # labels such as "45 / 45Y" contain "/" and spaces: split on ";" only
      v <- trimws(strsplit(tp, ";", fixed = TRUE)[[1]])
      add("tax_provision", v[nzchar(v)])
    }
  }
  if (!length(rows)) return(data.frame(program_id = character(), key_type = character(), key = character()))
  unique(do.call(rbind, rows))
}

# Vectorised: ids "a;b" on row r -> data.frame(row_id, policy_id)
ia_explode_ids <- function(row_ids, strings) {
  parts <- strsplit(ifelse(is.na(strings), "", strings), "[;|,]")
  parts <- lapply(parts, function(v) { v <- trimws(v); v[nzchar(v)] })
  data.frame(row_id = rep(row_ids, lengths(parts)), policy_id = unlist(parts), stringsAsFactors = FALSE)
}

ia_num <- function(x) { v <- suppressWarnings(as.numeric(x)); v[is.na(v)] <- 0; v }

# File B lines -> program x FY x cell obligations/outlays.
ia_fiscal_file_b <- function(file_b, keys) {
  if (is.null(file_b) || !nrow(file_b) || !nrow(keys)) return(NULL)
  fb <- file_b
  fb$row_id <- seq_len(nrow(fb))
  link <- list()
  mk <- keys[keys$key_type == "map_id", ]
  if (nrow(mk)) {
    m <- merge(fb[c("row_id", "map_id")], mk, by.x = "map_id", by.y = "key")
    if (nrow(m)) link[[length(link) + 1]] <- m[c("row_id", "program_id")]
  }
  ik <- keys[keys$key_type == "ips", ]
  if (nrow(ik)) {
    has <- which(!is.na(fb$ips_records) & nzchar(fb$ips_records))
    if (length(has)) {
      ex <- ia_explode_ids(has, fb$ips_records[has])
      m <- merge(ex, ik, by.x = "policy_id", by.y = "key")
      if (nrow(m)) link[[length(link) + 1]] <- m[c("row_id", "program_id")]
    }
  }
  if (!length(link)) return(NULL)
  link <- unique(do.call(rbind, link))
  nprog <- table(link$row_id)
  link$shared <- as.integer(nprog[as.character(link$row_id)]) > 1
  d <- merge(link, fb, by = "row_id")
  d$obligations <- ia_num(d$obligations); d$outlays <- ia_num(d$outlays)
  agg <- stats::aggregate(cbind(obligations, outlays) ~ program_id + fiscal_year + tech + stage + federal_account_symbol +
                            legislation + shared, data = d, FUN = sum)
  agg
}

# Award summaries -> loan principal / subsidy / obligations by program (superseded rows dropped).
ia_fiscal_awards <- function(awards, keys) {
  if (is.null(awards) || !nrow(awards)) return(NULL)
  ik <- keys[keys$key_type == "ips", ]
  if (!nrow(ik)) return(NULL)
  aw <- awards[!(awards$superseded %in% c("TRUE", "true")) & !is.na(awards$ips_records) & nzchar(awards$ips_records), ]
  if (!nrow(aw)) return(NULL)
  aw$row_id <- seq_len(nrow(aw))
  ex <- ia_explode_ids(aw$row_id, aw$ips_records)
  m <- merge(ex, ik, by.x = "policy_id", by.y = "key")
  if (!nrow(m)) return(NULL)
  m <- unique(m[c("row_id", "program_id")])
  nprog <- table(m$row_id)
  m$shared <- as.integer(nprog[as.character(m$row_id)]) > 1
  d <- merge(m, aw, by = "row_id")
  for (v in c("obligations", "loan_face_value", "loan_subsidy_cost")) d[[v]] <- ia_num(d[[v]])
  stats::aggregate(cbind(obligations, loan_face_value, loan_subsidy_cost) ~ program_id + fiscal_year + tech + stage +
                     pull_id + shared, data = d, FUN = sum)
}

# Treasury tax expenditures -> program x FY (edition rule: each edition's first year, plus the latest edition for
# later years; the same rule as the tracker's ledger).
ia_fiscal_tax <- function(tax, keys) {
  if (is.null(tax) || !nrow(tax)) return(NULL)
  tk <- keys[keys$key_type == "tax_provision", ]
  if (!nrow(tk)) return(NULL)
  t <- merge(tax, tk, by.x = "provision", by.y = "key")
  if (!nrow(t)) return(NULL)
  t$amount <- ia_num(t$amount)
  t$fy <- as.integer(t$fiscal_year)
  latest <- max(t$edition)
  first <- t[t$first_year %in% c("TRUE", "true"), ]
  later <- t[t$edition == latest & t$fy > max(as.integer(first$fiscal_year), na.rm = TRUE), ]
  t <- rbind(first, later)
  t$fiscal_measure <- ifelse(t$table == "outlays", "tax_expenditure_outlays", "tax_expenditure_revenue_loss")
  t$basis <- ifelse(t$first_year %in% c("TRUE", "true"), "first_year_estimate", "projection_latest_edition")
  stats::aggregate(amount ~ program_id + fiscal_year + fiscal_measure + tech + stage + basis + provision, data = t, FUN = sum)
}

# Long fiscal table: program x FY x measure, with source and shared flag. Never summed across measures.
ia_program_fiscal <- function(comp, fedspend) {
  keys <- ia_program_fiscal_keys(comp$registries$programs, comp$prog_ips)
  out <- list()
  fb <- ia_fiscal_file_b(fedspend$file_b, keys)
  if (!is.null(fb) && nrow(fb)) {
    for (m in c("obligations", "outlays")) out[[length(out) + 1]] <- data.frame(
      program_id = fb$program_id, fiscal_year = fb$fiscal_year, tech = fb$tech, stage = fb$stage,
      account_id = fb$federal_account_symbol, legislation = fb$legislation,
      fiscal_measure = if (m == "obligations") "obligated" else "outlaid", amount_usd = fb[[m]],
      source = "federal_spending:file_b_lines", shared = fb$shared, basis = "account_line", stringsAsFactors = FALSE)
  }
  aw <- ia_fiscal_awards(fedspend$awards, keys)
  if (!is.null(aw) && nrow(aw)) {
    for (m in c("loan_face_value", "loan_subsidy_cost")) {
      sel <- aw[[m]] != 0
      if (any(sel)) out[[length(out) + 1]] <- data.frame(
        program_id = aw$program_id[sel], fiscal_year = aw$fiscal_year[sel], tech = aw$tech[sel], stage = aw$stage[sel],
        account_id = NA_character_, legislation = NA_character_,
        fiscal_measure = if (m == "loan_face_value") "loan_principal" else "loan_subsidy_cost",
        amount_usd = aw[[m]][sel], source = paste0("federal_spending:awards_classified:", aw$pull_id[sel]),
        shared = aw$shared[sel], basis = "award_latest_transaction", stringsAsFactors = FALSE)
    }
  }
  tx <- ia_fiscal_tax(fedspend$tax, keys)
  if (!is.null(tx) && nrow(tx)) out[[length(out) + 1]] <- data.frame(
    program_id = tx$program_id, fiscal_year = tx$fiscal_year, tech = tx$tech, stage = tx$stage,
    account_id = NA_character_, legislation = "Tax code", fiscal_measure = tx$fiscal_measure, amount_usd = tx$amount,
    source = paste0("federal_spending:tax_expenditures:", tx$provision), shared = FALSE, basis = tx$basis,
    stringsAsFactors = FALSE)
  if (!length(out)) return(data.frame(program_id = character(), fiscal_year = character(), tech = character(),
                                      stage = character(), account_id = character(), legislation = character(),
                                      fiscal_measure = character(), amount_usd = numeric(), source = character(),
                                      shared = logical(), basis = character(), stringsAsFactors = FALSE))
  res <- do.call(rbind, out)
  res[res$amount_usd != 0, ]
}

# Registry-side funding (statutory amounts typed in programs.yml and program_appropriations.csv).
ia_registry_funding <- function(inp_programs, xw_approps) {
  rows <- list()
  for (p in inp_programs) for (f in p[["funding"]] %||% list()) {
    rows[[length(rows) + 1]] <- data.frame(
      program_id = p$program_id, fiscal_measure = f$fiscal_measure %||% NA_character_,
      amount_usd = suppressWarnings(as.numeric(f$amount_usd %||% NA)), period = as.character(f$period %||% NA),
      law = as.character(f$law %||% NA), account_id = as.character(f$account_id %||% NA),
      source_id = as.character(f$source_id %||% NA), location = as.character(f$location %||% NA),
      note = as.character(f$note %||% NA), origin = "programs.yml", stringsAsFactors = FALSE)
  }
  if (!is.null(xw_approps) && nrow(xw_approps)) rows[[length(rows) + 1]] <- data.frame(
    program_id = xw_approps$program_id, fiscal_measure = xw_approps$fiscal_measure,
    amount_usd = suppressWarnings(as.numeric(xw_approps$amount_usd)), period = xw_approps$fiscal_year,
    law = xw_approps$legislation_id, account_id = xw_approps$account_id, source_id = xw_approps$source_id,
    location = xw_approps$source_location, note = xw_approps$note, origin = "program_appropriations.csv",
    stringsAsFactors = FALSE)
  if (!length(rows)) return(data.frame())
  out <- do.call(rbind, rows)
  # The same statutory line is often recorded both in programs.yml funding (summary) and in
  # program_appropriations.csv (line level). Where the crosswalk has rows for a program x measure, the programs.yml
  # entries for that measure are summaries of the same money and are not counted again.
  xk <- unique(paste(out$program_id, out$fiscal_measure)[out$origin == "program_appropriations.csv"])
  drop <- out$origin == "programs.yml" & paste(out$program_id, out$fiscal_measure) %in% xk
  out[!drop, ]
}

# Observed use: program x tech x stage cells with tracker money (obligations FY2018+ or loan principal).
ia_observed_cells <- function(fiscal) {
  if (!nrow(fiscal)) return(ia_normalize_xw(NULL, "program_sector_node"))
  f <- fiscal[fiscal$fiscal_measure %in% c("obligated", "loan_principal") & !is.na(fiscal$tech) &
                !fiscal$tech %in% c("Out of scope", "Unclassified") & fiscal$amount_usd > 0, ]
  if (!nrow(f)) return(ia_normalize_xw(NULL, "program_sector_node"))
  a <- stats::aggregate(amount_usd ~ program_id + tech + stage + fiscal_measure, data = f, FUN = sum)
  a$fy_range <- NA_character_
  rows <- data.frame(
    program_id = a$program_id, tech = a$tech, stage = a$stage, sector_id = NA_character_, node_id = NA_character_,
    coverage_type = NA_character_, basis = "observed_use", reach = NA_character_,
    source_id = "neis_federal_spending_tracker", source_location = paste0("outputs/federal_spending (", a$fiscal_measure, ")"),
    effective_date = NA_character_, date_accessed = NA_character_, geography = "United States",
    verification_status = "source_checked",
    limitations = "Tracker attribution of account lines/awards to tech x stage uses program_map shares (often assumptions)",
    observed_measure = a$fiscal_measure, observed_amount_usd = a$amount_usd, stringsAsFactors = FALSE)
  rows
}
