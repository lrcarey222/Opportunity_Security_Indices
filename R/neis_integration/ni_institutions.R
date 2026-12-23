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

# One row per PAM instrument family. A family needs all its powers at once, so the tightest limit binds. A top-up improves the deal
# but is not needed, so it sets no signing date. power_end and money_end stay apart: one needs Congress to change the law, the other
# an appropriation. last_signing_year is the earlier of the two.
ni_instrument_links <- function(instruments, export) {
  do.call(rbind, lapply(names(instruments$families), function(k) {
    f <- instruments$families[[k]]
    pw <- lapply(f$powers, function(p) {
      yr <- c(if (!is.null(p$atlas_authority)) ni_authority_end(export, p$atlas_program, p$atlas_authority), ni_num(p$power_end))
      list(name = p$name, power = ni_min(yr), money = ni_num(p$money_end), years = ni_num(p$contract_years_max), share = ni_num(p$loan_share_max), prog = ni_or(p$atlas_program, NA), inst = ni_or(p$atlas_institution, NA), note = ni_or(p$note, ""))
    }); tu <- f$top_up; t1 <- if (length(tu)) tu[[1]] else NULL
    g <- function(n) vapply(pw, function(z) ni_num(z[[n]]), numeric(1)); ch <- function(n) vapply(pw, function(z) as.character(z[[n]]), character(1))
    data.frame(pam_kind = k, label = f$label, pam_status = f$pam_status, pam_institution = f$pam_institution, legal_finding = f$legal_finding, powers = paste(ch("name"), collapse = ";"),
               atlas_institutions = paste(stats::na.omit(ch("inst")), collapse = ";"), atlas_programs = paste(stats::na.omit(ch("prog")), collapse = ";"),
               power_end = ni_min(g("power")), money_end = ni_min(g("money")), last_signing_year = ni_min(c(g("power"), g("money"))), contract_years_max = ni_min(g("years")), loan_share_max = ni_min(c(g("share"), ni_num(t1$loan_share_max))),
               top_up = ni_chr(lapply(tu, function(p) p$name)), top_up_end = if (is.null(t1$atlas_authority)) NA_real_ else ni_authority_end(export, t1$atlas_program, t1$atlas_authority),
               limits = paste(ch("note"), collapse = " "), change_needed = ni_or(f$change_needed, ""), legal_review = ni_or(instruments$reviewed_by, "none"), stringsAsFactors = FALSE)
  }))
}

# Money on record for the institutions named, by type. The types are never added together. An appropriation with no recorded balance
# is listed as such, and a balance the Atlas itself says is spent or restricted is not marked usable.
#   provisions: the Atlas's legislation records, by provision_id
ni_institutions_named <- function(instruments) unique(unlist(lapply(instruments$families, function(f) lapply(c(f$powers, f$top_up, f$alternatives), function(p) p$atlas_institution))))
ni_money <- function(positions, instruments, provisions = list()) {
  ids <- ni_institutions_named(instruments)
  cls <- c(available_funding = "unspent balance", credit_subsidy_available = "unspent balance", annual_appropriation = "appropriated", statutory_ceiling = "ceiling, not money", remaining_authority = "room under a ceiling, not money",
           outstanding_commitments = "already committed", historical_deployment = "past spending", budget_request = "request, not enacted")
  d <- positions[positions$institution_id %in% ids, ]
  out <- data.frame(institution = d$institution_id, account = d$program_or_authority, measure = d$measure, reading = unname(cls[d$measure]), usd_m = as.numeric(d$amount) / 1e6, period = d$period,
             usable_as_budget = d$measure %in% c("available_funding", "credit_subsidy_available"), note = d$note, stringsAsFactors = FALSE)
  for (x in instruments$not_spendable) { i <- out$institution == x$atlas_institution & grepl(x$account, out$account, fixed = TRUE); if (!any(i)) stop("not in the Atlas money table: ", x$account); out$usable_as_budget[i] <- FALSE; out$reading[i] <- "old or restricted balance, not money to spend"; out$note[i] <- paste(x$why, out$note[i]) }
  ap <- lapply(instruments$appropriations, function(x) { p <- provisions[[x$provision_id]]; if (is.null(p)) stop("unknown provision ", x$provision_id)
    data.frame(institution = x$atlas_institution, account = paste0(p$heading, " (", x$provision_id, ")"), measure = "annual_appropriation", reading = "appropriated, balance not recorded", usd_m = as.numeric(p$amount_usd) / 1e6, period = paste("available to", x$available_to), usable_as_budget = FALSE, note = "The Atlas has the appropriation but no balance.", stringsAsFactors = FALSE) })
  rbind(out, do.call(rbind, ap))
}
# every institution a needed power relies on must have at least one money row, so a missing record shows
ni_check_money <- function(money, instruments) {
  need <- unique(unlist(lapply(instruments$families, function(f) lapply(f$powers, function(p) p$atlas_institution)))); miss <- setdiff(need, money$institution)
  if (length(miss)) ni_problem("money", miss, "a power relies on it and no money record was found") else ni_no_problems()
}

# Existing law with its recorded limits, as PAM inputs. The federal loan replaces part of the plant's normal debt, so the debt
# carries a blended rate, and only the federal part of it carries a subsidy cost. With no federal loan the plant keeps its own debt.
ni_law_terms <- function(law, reading = NULL) utils::modifyList(law[c("contract_years", "federal_loan_share", "total_debt_share", "osc_subsidy_rate")], reading[intersect(names(reading), c("contract_years", "federal_loan_share", "total_debt_share"))])
ni_existing_law_inputs <- function(law, public_rate = 0.045, private_rate = 0.08) {
  w <- law$federal_loan_share / law$total_debt_share; rate <- w * public_rate + (1 - w) * private_rate; cr <- law$osc_subsidy_rate * w
  pk <- function(n) stats::setNames(list(law$total_debt_share, rate), paste0("packages.", n, c(".debt_share", ".public_loan_rate")))
  list(chain = c(list("contract.years" = law$contract_years, "credit_rate" = cr), pk("loan_eam"), pk("loan_li"), pk("loan_cells")),
       graphite = c(list("contract.years" = law$contract_years, "credit_rate" = cr), pk("US_GRA_LPO")), federal_part_of_debt = w)
}
# rows of a PAM dataset that belong to one instrument family
ni_family_of <- function(iv) ifelse(grepl("_COMMITTED_|^MARKET_", iv$intervention_id), "baseline", ifelse(iv$delivery == "stockpile", "stockpile", ifelse(iv$delivery == "sourcing", "offtake",
  ifelse(iv$delivery %in% c("partner", "joint"), "allied_jv", ifelse(grepl("^US_CELLS", iv$capability_id), "cells", "materials")))))
