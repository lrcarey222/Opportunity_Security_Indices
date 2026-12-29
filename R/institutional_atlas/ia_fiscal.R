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

# Country ledgers (v0.3): the NEIS subsidy-value ledger for a country (scripts/51 for Australia) carries one row per
# award x technology cell with the IPS policy_id it belongs to. Face value is attributed by instrument: grants and
# funding agreements are commitments (obligated); loans and convertible notes are loan principal (exposure) with the
# ledger's concessional cost as loan_subsidy_cost; equity and guarantees are exposure; paid production / underwriting
# payments are outlaid. Rows without a policy_id are not attributed (no program link is guessed).
IA_LEDGER_MEASURE <- c(grant = "obligated", loan = "loan_principal", convertible_note = "loan_principal",
                       equity = "equity_exposure", guarantee = "guarantee_exposure", production_payment_paid = "outlaid",
                       production_payment = "obligated")   # awarded production / price-gap contract (not yet paid)

# `overrides` (optional; record_id, program_id, fiscal_measure, reason) re-files single ledger records for the Atlas only;
# the ledger itself is never changed. `label` names the ledger in the source column.
ia_fiscal_ledger <- function(ledger, keys, overrides = NULL, label = "aus_subsidy_ledger") {
  if (is.null(ledger) || !nrow(ledger) || !nrow(keys)) return(NULL)
  ik <- keys[keys$key_type == "ips", ]
  if (!is.null(overrides) && nrow(overrides)) {
    ledger$override_measure <- overrides$fiscal_measure[match(ledger$record_id, overrides$record_id)]
    to <- overrides$program_id[match(ledger$record_id, overrides$record_id)]
    ledger$policy_id <- ifelse(is.na(to), ledger$policy_id, to)
    extra <- setdiff(stats::na.omit(to), ik$key)   # programs minted by the Atlas have no IPS id: match them on the program id
    if (length(extra)) ik <- rbind(ik, data.frame(program_id = extra, key_type = "ips", key = extra, stringsAsFactors = FALSE))
  }
  d <- ledger[!is.na(ledger$policy_id) & nzchar(ledger$policy_id) & !ledger$tech %in% c("Out of scope", NA), ]
  d <- merge(d, ik, by.x = "policy_id", by.y = "key")
  if (!nrow(d)) return(NULL)
  lcu <- function(stem) { k <- intersect(paste0(stem, c("_aud", "_jpy", "_krw", "_eur", "_gbp", "_cad", "_lcu")), names(d)); if (length(k)) d[[k[1]]] else NA }
  d$face <- ia_num(lcu("face_value")); d$sub <- ia_num(lcu("subsidy"))
  d$measure <- unname(IA_LEDGER_MEASURE[d$instrument])
  if (!is.null(d$override_measure)) d$measure <- ifelse(is.na(d$override_measure) | !nzchar(d$override_measure), d$measure, d$override_measure)
  d <- d[!is.na(d$measure), ]
  out <- data.frame(program_id = d$program_id, fiscal_year = d$year, tech = d$tech, stage = d$stage, account_id = NA_character_,
                    legislation = NA_character_, fiscal_measure = d$measure, amount = d$face,
                    source = paste0(label, ":", d$source), shared = FALSE,
                    basis = paste0("ledger_", d$instrument, "_", d$status), stringsAsFactors = FALSE)
  ln <- d$instrument %in% c("loan", "convertible_note") & d$sub > 0 & d$subsidy_known %in% c("TRUE", "true")
  if (any(ln)) out <- rbind(out, data.frame(program_id = d$program_id[ln], fiscal_year = d$year[ln], tech = d$tech[ln],
    stage = d$stage[ln], account_id = NA_character_, legislation = NA_character_, fiscal_measure = "loan_subsidy_cost",
    amount = d$sub[ln], source = paste0(label, ":", d$source[ln]), shared = FALSE,
    basis = paste0("ledger_concessional_cost_", d$ratio_basis[ln]), stringsAsFactors = FALSE))
  ia_agg(amount ~ program_id + fiscal_year + tech + stage + fiscal_measure + source + basis, data = out, FUN = sum)
}

# Ledger money by the institution that provided it, for programs run by several institutions. `ledger_agencies` in the
# country block of vocab.yml maps a ledger agency label to an institution id (or to a plain label where the money passed through
# several bodies and the ledger does not say which); unmapped labels are left out here and stay
# with the program's lead institution. NULL when a country declares no map.
ia_ledger_by_institution <- function(comp, ledger) {
  map <- unlist(comp$country$ledger_agencies)
  if (is.null(ledger) || !length(map) || !"agency" %in% names(ledger)) return(NULL)
  keys <- ia_program_fiscal_keys(comp$registries$programs, comp$prog_ips)
  ov <- attr(ledger, "overrides")
  rows <- lapply(names(map), function(a) {
    x <- ia_fiscal_ledger(ledger[ledger$agency %in% a, ], keys, overrides = ov)
    if (is.null(x) || !nrow(x)) NULL else cbind(x[c("program_id", "fiscal_year", "tech", "stage", "fiscal_measure", "amount")], actor_id = map[[a]])
  })
  do.call(rbind, rows)
}

# Split money (program x keys, `amount`) between institutions: money whose provider the ledger names goes to that provider
# only; the rest is listed under every institution holding a financing, administering or allocating role in the program.
# `roles`: institution_id, program_id. Returns the rows with institution_id and named (TRUE when the ledger names the provider).
ia_split_by_provider <- function(money, roles, by_inst, keys) {
  money$named <- rep(FALSE, nrow(money))
  if (!is.null(by_inst) && nrow(by_inst) && nrow(money)) {
    k <- function(d) do.call(paste, c(lapply(d[keys], as.character), sep = "\u001f"))
    taken <- tapply(by_inst$amount, k(by_inst), sum)
    t0 <- as.numeric(taken[k(money)]); money$amount <- money$amount - ifelse(is.na(t0), 0, t0)
    money <- money[money$amount > 1, ]
    nm <- ia_agg(stats::as.formula(paste("amount ~ actor_id +", paste(keys, collapse = " + "))), data = by_inst, FUN = sum)
    names(nm)[1] <- "institution_id"; nm$named <- TRUE
  } else nm <- NULL
  out <- merge(unique(roles[c("institution_id", "program_id")]), money[c(keys, "amount", "named")], by = "program_id")
  out <- out[c("institution_id", keys, "amount", "named")]
  rbind(out, if (!is.null(nm)) nm[names(out)])
}

# Long fiscal table: program x FY x measure, with source and shared flag. Never summed across measures.
ia_program_fiscal <- function(comp, fedspend, ledger = NULL) {
  keys <- ia_program_fiscal_keys(comp$registries$programs, comp$prog_ips)
  out <- list()
  fb <- ia_fiscal_file_b(fedspend$file_b, keys)
  if (!is.null(fb) && nrow(fb)) {
    for (m in c("obligations", "outlays")) out[[length(out) + 1]] <- data.frame(
      program_id = fb$program_id, fiscal_year = fb$fiscal_year, tech = fb$tech, stage = fb$stage,
      account_id = fb$federal_account_symbol, legislation = fb$legislation,
      fiscal_measure = if (m == "obligations") "obligated" else "outlaid", amount = fb[[m]],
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
        amount = aw[[m]][sel], source = paste0("federal_spending:awards_classified:", aw$pull_id[sel]),
        shared = aw$shared[sel], basis = "award_latest_transaction", stringsAsFactors = FALSE)
    }
  }
  tx <- ia_fiscal_tax(fedspend$tax, keys)
  if (!is.null(tx) && nrow(tx)) out[[length(out) + 1]] <- data.frame(
    program_id = tx$program_id, fiscal_year = tx$fiscal_year, tech = tx$tech, stage = tx$stage,
    account_id = NA_character_, legislation = "Tax code", fiscal_measure = tx$fiscal_measure, amount = tx$amount,
    source = paste0("federal_spending:tax_expenditures:", tx$provision), shared = FALSE, basis = tx$basis,
    stringsAsFactors = FALSE)
  lg <- ia_fiscal_ledger(ledger, keys, overrides = attr(ledger, "overrides"),
                         label = comp$country$fiscal_source %||% "aus_subsidy_ledger")
  if (!is.null(lg) && nrow(lg)) out[[length(out) + 1]] <- data.frame(
    program_id = lg$program_id, fiscal_year = lg$fiscal_year, tech = lg$tech, stage = lg$stage, account_id = NA_character_,
    legislation = NA_character_, fiscal_measure = lg$fiscal_measure, amount = lg$amount, source = lg$source, shared = FALSE,
    basis = lg$basis, stringsAsFactors = FALSE)
  if (!length(out)) return(data.frame(program_id = character(), fiscal_year = character(), tech = character(),
                                      stage = character(), account_id = character(), legislation = character(),
                                      fiscal_measure = character(), amount = numeric(), source = character(),
                                      shared = logical(), basis = character(), stringsAsFactors = FALSE))
  res <- do.call(rbind, out)
  res[res$amount != 0, ]
}

# Registry-side funding (statutory amounts typed in programs.yml and program_appropriations.csv).
ia_registry_funding <- function(inp_programs, xw_approps) {
  rows <- list()
  for (p in inp_programs) for (f in p[["funding"]] %||% list()) {
    rows[[length(rows) + 1]] <- data.frame(
      program_id = p$program_id, fiscal_measure = f$fiscal_measure %||% NA_character_,
      amount = ia_amt(f), period = as.character(f$period %||% NA),
      law = as.character(f$law %||% NA), account_id = as.character(f$account_id %||% NA),
      source_id = as.character(f$source_id %||% NA), location = as.character(f$location %||% NA),
      note = as.character(f$note %||% NA), limitations = as.character(f$limitations %||% NA), origin = "programs.yml",
      stringsAsFactors = FALSE)
  }
  if (!is.null(xw_approps) && nrow(xw_approps)) rows[[length(rows) + 1]] <- data.frame(
    program_id = xw_approps$program_id, fiscal_measure = xw_approps$fiscal_measure,
    amount = suppressWarnings(as.numeric(xw_approps[["amount"]] %||% xw_approps[["amount_usd"]] %||% xw_approps[["amount_aud"]] %||% xw_approps[["amount_jpy"]] %||% xw_approps[["amount_krw"]] %||% xw_approps[["amount_eur"]] %||% xw_approps[["amount_gbp"]] %||% xw_approps[["amount_cad"]])), period = xw_approps$fiscal_year,
    law = xw_approps$legislation_id, account_id = xw_approps$account_id, source_id = xw_approps$source_id,
    location = xw_approps$source_location, note = xw_approps$note, limitations = as.character(xw_approps[["limitations"]] %||% rep(NA, nrow(xw_approps))), origin = "program_appropriations.csv",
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
ia_observed_cells <- function(fiscal, country = IA_COUNTRY_DEFAULTS) {
  if (!nrow(fiscal)) return(ia_normalize_xw(NULL, "program_sector_node"))
  led <- grepl("subsidy_ledger", fiscal$source)
  obs_m <- fiscal$fiscal_measure %in% c("obligated", "loan_principal") |
    (led & fiscal$fiscal_measure %in% c("equity_exposure", "guarantee_exposure", "outlaid"))
  f <- fiscal[obs_m & !is.na(fiscal$tech) &
                !fiscal$tech %in% c("Out of scope", "Unclassified") & (fiscal$amount > 0 | (led & isTRUE(country$net_ledger_adjustments))), ]
  if (!nrow(f)) return(ia_normalize_xw(NULL, "program_sector_node"))
  a <- stats::aggregate(amount ~ program_id + tech + stage + fiscal_measure, data = f, FUN = sum)
  a <- a[a$amount > 0, ]   # later reductions in the ledger are netted where the country asks for it
  a$fy_range <- NA_character_
  rows <- data.frame(
    program_id = a$program_id, tech = a$tech, stage = a$stage, sector_id = NA_character_, node_id = NA_character_,
    coverage_type = NA_character_, basis = "observed_use", reach = NA_character_,
    source_id = country$fiscal_source_id,
    source_location = paste0(if (identical(country$iso3, "USA")) "outputs/federal_spending (" else sprintf("data/processed/%1$s_subsidies/%1$s_subsidy_records.csv (", tolower(country$iso3)), a$fiscal_measure, ")"),
    effective_date = NA_character_, date_accessed = NA_character_, geography = country$name,
    verification_status = "source_checked",
    limitations = if (identical(country$iso3, "USA")) "Tracker attribution of account lines/awards to tech x stage uses program_map shares (often assumptions)" else
      "Ledger attribution of awards to tech x stage uses the ledger's classification rules and cell shares (analyst rules); only awards carrying an IPS policy_id are attributed",
    observed_measure = a$fiscal_measure, observed_amount = a$amount, stringsAsFactors = FALSE)
  rows
}
