# NEIS integration: what institutions can deliver, read from the Institutional Atlas (pure; no IO).
# Descriptive and not legally reviewed. "Not shown" means no source read shows the power; it does not mean "no".

ni_expiry_year <- function(expiration) {   # Atlas text "date: 2028-10-01; rule: ..." -> last calendar year in which a new deal can be signed
  if (is.null(expiration) || !length(expiration) || is.na(expiration)) return(NA_real_)
  m <- regmatches(expiration, regexpr("date: *'?[0-9]{4}-[0-9]{2}-[0-9]{2}", expiration)); if (!length(m)) return(NA_real_)
  as.numeric(sub(".*date: *'?([0-9]{4}).*", "\\1", m))
}
ni_authority_end <- function(export, program_id, authority_id) {
  p <- Filter(function(x) identical(x$program_id, program_id), export$programs); if (!length(p)) return(NA_real_)
  a <- Filter(function(x) identical(x$authority_id, authority_id), p[[1]]$authorities)
  y <- vapply(a, function(x) ni_expiry_year(x$expiration), numeric(1)); if (length(y) && any(!is.na(y))) min(y, na.rm = TRUE) else NA_real_
}
ni_program <- function(export, program_id) { p <- Filter(function(x) identical(x$program_id, program_id), export$programs); if (length(p)) p[[1]] else NULL }
ni_min <- function(x) if (all(is.na(x))) NA_real_ else min(x, na.rm = TRUE)

# One row per PAM instrument family. A family needs all its powers at once, so the tightest limit binds.
ni_instrument_links <- function(instruments, export) {
  do.call(rbind, lapply(names(instruments$families), function(k) {
    f <- instruments$families[[k]]
    pw <- lapply(f$powers, function(p) {
      yr <- c(if (!is.null(p$atlas_authority)) ni_authority_end(export, p$atlas_program, p$atlas_authority), ni_num(p$money_end))
      list(name = p$name, end = ni_min(yr), years = ni_num(p$contract_years_max), share = ni_num(p$loan_share_max), prog = ni_or(p$atlas_program, NA), inst = ni_or(p$atlas_institution, NA), note = ni_or(p$note, ""))
    })
    g <- function(n) vapply(pw, function(z) ni_num(z[[n]]), numeric(1)); ch <- function(n) vapply(pw, function(z) as.character(z[[n]]), character(1))
    data.frame(pam_kind = k, label = f$label, pam_status = f$pam_status, pam_institution = f$pam_institution, legal_finding = f$legal_finding, powers = paste(ch("name"), collapse = ";"),
               atlas_institutions = paste(stats::na.omit(ch("inst")), collapse = ";"), atlas_programs = paste(stats::na.omit(ch("prog")), collapse = ";"),
               last_signing_year = ni_min(g("end")), contract_years_max = ni_min(g("years")), loan_share_max = ni_min(g("share")),
               limits = paste(ch("note"), collapse = " "), change_needed = ni_or(f$change_needed, ""), legal_review = ni_or(instruments$reviewed_by, "none"), stringsAsFactors = FALSE)
  }))
}

# Money on record for the institutions named, by type. The types are never added together.
ni_money <- function(positions, instruments) {
  ids <- unique(unlist(lapply(instruments$families, function(f) lapply(f$powers, function(p) p$atlas_institution))))
  cls <- c(available_funding = "unspent balance", credit_subsidy_available = "unspent balance", annual_appropriation = "appropriated", statutory_ceiling = "ceiling, not money", remaining_authority = "room under a ceiling, not money",
           outstanding_commitments = "already committed", historical_deployment = "past spending", budget_request = "request, not enacted")
  d <- positions[positions$institution_id %in% ids, ]
  data.frame(institution = d$institution_id, account = d$program_or_authority, measure = d$measure, reading = unname(cls[d$measure]), usd_m = as.numeric(d$amount) / 1e6, period = d$period,
             usable_as_budget = d$measure %in% c("available_funding", "credit_subsidy_available"), note = d$note, stringsAsFactors = FALSE)
}

# Existing law with its recorded limits, as PAM inputs. The federal loan replaces part of the plant's normal debt, so the debt
# carries a blended rate, and only the federal part of it carries a subsidy cost.
ni_existing_law_inputs <- function(law, public_rate = 0.045, private_rate = 0.08) {
  w <- law$federal_loan_share / law$total_debt_share; rate <- w * public_rate + (1 - w) * private_rate; cr <- law$osc_subsidy_rate * w
  pk <- function(n) stats::setNames(list(law$total_debt_share, rate), paste0("packages.", n, c(".debt_share", ".public_loan_rate")))
  list(chain = c(list("contract.years" = law$contract_years, "credit_rate" = cr), pk("loan_eam"), pk("loan_li"), pk("loan_cells")),
       graphite = c(list("contract.years" = law$contract_years, "credit_rate" = cr), pk("US_GRA_LPO")), federal_part_of_debt = w)
}
# rows of a PAM dataset that belong to one instrument family
ni_family_of <- function(iv) ifelse(grepl("_COMMITTED_|^MARKET_", iv$intervention_id), "baseline", ifelse(iv$delivery == "stockpile", "stockpile", ifelse(iv$delivery == "sourcing", "offtake",
  ifelse(iv$delivery %in% c("partner", "joint"), "allied_jv", ifelse(grepl("^US_CELLS", iv$capability_id), "cells", "materials")))))
