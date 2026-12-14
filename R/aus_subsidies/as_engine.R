# Australian subsidy ledger: classification and valuation engine (docs/aus-subsidy-ledger-methodology.md). Pure: data
# frames in, data frames out; IO is in scripts/50_pull_aus_subsidies.R and scripts/51_build_aus_subsidies.R.
#
# Follows the subsidy-value method of CEEPR RC-2026-10 (Berit and Reese, "Apples-to-Apples", Nov 2026): grants and tax
# benefits at full value; loans, notes and equity at the below-market part only (face value x a published or derived
# subsidy ratio); production- or revenue-contingent contracts at what had been paid; announcements, conditional
# approvals and ceilings not counted; federal support only. Each record is mapped to the NIPO technology x six-stage
# cells (the US federal spending tracker's cells strings, R/federal_spending/fs_engine.R) and an instrument archetype,
# and keeps its face value beside its subsidy value.
#
# Requires fs_parse_cells, fs_split_cells and fs_normalise_scope from R/federal_spending/fs_engine.R.

as_num <- function(x) { v <- suppressWarnings(as.numeric(x)); v[is.na(v)] <- 0; v }

# GrantConnect detail fields are cut from page text at the next field label; labels the pull script did not know run on
# ("21-Mar-2018 Publish Date: 9-Aug-2018"), so cut again at any label here.
AS_DETAIL_LABELS <- c("Agency", "Publish Date", "Approval Date", "Variation Publish Date", "Variation Date", "Category", "Grant Term",
                      "Value \\(AUD\\)", "Varies", "One-off/Ad hoc", "Aggregate Grant Award", "PBS Program Name", "Grant Program",
                      "Grant Activity", "Purpose", "GO ID", "GO Title", "InternalReferenceId", "Selection Process",
                      "Confidentiality - Contract", "Grant Recipient Details", "Recipient Name", "Recipient ABN",
                      "Grant Recipient Location", "Suburb", "Town/City", "Postcode", "State/Territory", "Country",
                      "Grant Delivery Location", "Contact Details")
as_clean_field <- function(x) {
  x <- ifelse(is.na(x) | x == "NA", NA_character_, x)
  pat <- paste0(" (", paste(AS_DETAIL_LABELS, collapse = "|"), "):.*$")
  x <- sub(pat, "", x, perl = TRUE)
  # Section headings carry no colon ("... Grant Recipient Location Suburb: ...").
  trimws(sub(" (Grant Recipient Details|Grant Recipient Location|Grant Delivery Location|Contact Details|Return to top)( .*)?$", "", x, perl = TRUE))
}

as_parse_date <- function(x) {
  d <- suppressWarnings(as.Date(x, format = "%d-%b-%Y"))
  d
}

# One row per GrantConnect award with the detail fields joined (where fetched) and the year the grant counts in: the
# approval year from the detail page, else the approval-year search the award came from.
as_prepare_grants <- function(awards, details = NULL) {
  g <- data.frame(record_id = awards$GA.ID, source = "grant", agency = awards$Agency, recipient = awards$Recipient.Name,
                  activity = awards$Grant.Activity, go_id = awards$GO.ID, category = awards$Category,
                  face_value_lcu = as_num(awards$Value..AUD.), year = as.integer(awards$approval_year), stringsAsFactors = FALSE)
  g$program <- ""; g$purpose <- ""; g$approval_date <- as.Date(NA)
  if (!is.null(details) && nrow(details)) {
    k <- match(g$record_id, details$GA.ID)
    prog <- as_clean_field(details$grant_program[k]); got <- as_clean_field(details$go_title[k])
    g$program <- ifelse(!is.na(prog) & nzchar(prog), prog, ifelse(!is.na(got), got, ""))
    g$purpose <- ifelse(is.na(k), "", ifelse(is.na(as_clean_field(details$purpose[k])), "", as_clean_field(details$purpose[k])))
    g$approval_date <- as_parse_date(as_clean_field(details$approval_date[k]))
    y <- as.integer(format(g$approval_date, "%Y"))
    g$year <- ifelse(is.na(y), g$year, y)
    # A grant opportunity's title applies to all its awards when only one of them was fetched.
    go_prog <- tapply(g$program, g$go_id, function(p) { p <- p[nzchar(p)]; if (length(p)) names(sort(table(p), decreasing = TRUE))[1] else "" })
    miss <- !nzchar(g$program) & g$go_id != "NA" & g$go_id %in% names(go_prog)
    g$program[miss] <- go_prog[g$go_id[miss]]
  }
  g$instrument <- "grant"
  g
}

# ARENA projects (arena.gov.au WordPress API, flattened by the build). ARENA publishes the project start date, not the
# approval date, so the start year is the year the grant counts in. The same project can appear on two pages and GMS
# numbers are reused, so duplicates are dropped on title + amount. Hydrogen Headstart amounts are ten-year production
# contract ceilings: they are dropped here (contract_payments.csv records them at what has been paid).
as_prepare_arena <- function(a) {
  g <- data.frame(record_id = paste0("ARENA-", a$id), source = "arena", agency = "Australian Renewable Energy Agency",
                  recipient = a$lead_organisation, activity = a$title, go_id = "", category = a$technology_label,
                  face_value_lcu = as_num(a$arena_funding_provided), year = as.integer(substr(a$start_date, 1, 4)),
                  program = ifelse(is.na(a$program), "", a$program), purpose = paste(a$technology_label, a$portfolio_name),
                  approval_date = as.Date(NA), instrument = "grant", gms_number = a$gms_number, stringsAsFactors = FALSE)
  g <- g[!duplicated(paste(tolower(g$activity), g$face_value_lcu)), , drop = FALSE]
  g[!grepl("Headstart", g$program, ignore.case = TRUE), , drop = FALSE]
}

# GrantConnect lists a few ARENA awards (published from 2026) that the ARENA list also has; drop a GrantConnect ARENA
# award when an ARENA project carries the same amount (within AUD 1,000).
as_drop_arena_duplicates <- function(grants, arena) {
  is_arena <- grepl("Renewable Energy Agency", grants$agency)
  dup <- is_arena & vapply(grants$face_value_lcu, function(v) any(abs(arena$face_value_lcu - v) <= 1000), logical(1))
  grants[!dup, , drop = FALSE]
}

# First matching rule by priority. Rule columns ending in _regex are matched (Perl, case-insensitive) against the row
# field of the same stem: program, activity, recipient, purpose, agency, go_id, text (activity + purpose + program).
# An empty pattern matches anything; a rule must set at least one pattern.
as_match_rules <- function(df, rules) {
  rules <- rules[order(as.numeric(rules$priority)), , drop = FALSE]
  df$text <- paste(df$activity, df$purpose, df$program)
  pats <- grep("_regex$", names(rules), value = TRUE)
  out <- rep(NA_integer_, nrow(df))
  for (k in seq_len(nrow(rules))) {
    todo <- is.na(out); if (!any(todo)) break
    ok <- todo
    for (p in pats) {
      pat <- rules[[p]][k]
      if (is.na(pat) || !nzchar(pat)) next
      v <- df[[sub("_regex$", "", p)]]; v[is.na(v)] <- ""
      ok <- ok & grepl(pat, v, perl = TRUE, ignore.case = TRUE)
    }
    out[ok] <- k
  }
  list(index = out, rules = rules)
}

# Two rule tables (config/aus_subsidies/):
#   program_rules  what the programme is: archetype, a default cells string, whether it overrides the technology rules
#                  (force_cells: community-infrastructure programmes whose solar panels are incidental stay out),
#                  policy record and label. Matched on go_id, program, agency, recipient, activity.
#   tech_rules     what the award is about: cells, CEEPR scope group (cim_group: battery | ev | rare_earth | wind for
#                  manufacturing in CEEPR's scope), policy record. Matched on text (activity + purpose + program), recipient.
# cells: force_cells programme > technology rule > programme default > "Out of scope|All". Unmatched awards are out of
# scope, never unclassified, because the pull covers whole GrantConnect categories. cim_group is dropped for R&D,
# workforce and other non-manufacturing archetypes (CEEPR excludes R&D).
AS_NON_MANUFACTURING <- c("rd_grant_mission", "workforce_skills", "public_data_information", "program_administration", "out_of_scope",
                          "enabling_infrastructure", "standards_certification_testing", "strategic_stockpile")
as_classify <- function(df, program_rules, tech_rules) {
  pm <- as_match_rules(df, program_rules); p <- pm$rules[pm$index, , drop = FALSE]; ph <- !is.na(pm$index)
  tm <- as_match_rules(df, tech_rules); t <- tm$rules[tm$index, , drop = FALSE]; th <- !is.na(tm$index)
  col <- function(r, hit, cn, default) if (is.null(r[[cn]])) rep(default, nrow(df)) else ifelse(hit & !is.na(r[[cn]]) & nzchar(r[[cn]]), r[[cn]], default)
  force <- ph & toupper(col(p, ph, "force_cells", "FALSE")) == "TRUE"
  p_cells <- col(p, ph, "cells", ""); t_cells <- col(t, th, "cells", "")
  df$cells <- ifelse(force & nzchar(p_cells), p_cells, ifelse(nzchar(t_cells), t_cells, ifelse(nzchar(p_cells), p_cells, "Out of scope|All")))
  df$archetype <- ifelse(df$cells == "Out of scope|All", "out_of_scope", col(p, ph, "archetype", "capital_grant"))
  df$program_rule <- ifelse(ph, p$priority, NA_character_); df$tech_rule <- ifelse(th & !force, t$priority, NA_character_)
  df$rule <- ifelse(!is.na(df$tech_rule), paste0("t", df$tech_rule), ifelse(!is.na(df$program_rule), paste0("p", df$program_rule), NA_character_))
  df$scope <- ifelse(df$cells == "Out of scope|All", "out", "in")   # refined per cell by fs_normalise_scope
  df$confidence <- ifelse(!is.na(df$tech_rule), col(t, th, "confidence", "medium"), col(p, ph, "confidence", "medium"))
  t_pol <- col(t, th, "policy_id", ""); p_pol <- col(p, ph, "policy_id", "")
  df$policy_id <- ifelse(nzchar(p_pol), p_pol, ifelse(!force, t_pol, ""))
  df$cim_group <- ifelse(force | df$archetype %in% AS_NON_MANUFACTURING, "", col(t, th, "cim_group", ""))
  df$program_label <- col(p, ph, "program_label", "")
  df
}

# Subsidy ratio: a record's own ratio wins; else the agency x instrument ratio; else the "*" x instrument ratio; else NA
# (face value kept, subsidy value missing and flagged).
as_value <- function(df, ratios) {
  key <- function(a, i) paste(a, i, sep = "\r")
  rk <- key(ratios$agency, ratios$instrument); rv <- suppressWarnings(as.numeric(ratios$subsidy_ratio))
  own <- if (is.null(df$subsidy_ratio)) rep(NA_real_, nrow(df)) else suppressWarnings(as.numeric(df$subsidy_ratio))
  by_agency <- rv[match(key(df$agency, df$instrument), rk)]; by_any <- rv[match(key("*", df$instrument), rk)]
  df$subsidy_ratio <- ifelse(!is.na(own), own, ifelse(!is.na(by_agency), by_agency, by_any))
  df$ratio_basis <- ifelse(!is.na(own), if (is.null(df$ratio_basis)) "record" else ifelse(is.na(df$ratio_basis) | !nzchar(df$ratio_basis), "record", df$ratio_basis),
                           ifelse(!is.na(by_agency), paste(df$agency, df$instrument), ifelse(!is.na(by_any), paste("all agencies", df$instrument), "missing")))
  df$subsidy_lcu <- df$face_value_lcu * df$subsidy_ratio
  df
}

# Annual USD per local currency unit and a deflator index rebased to 2024 (quarterly BEA deflator averaged to calendar
# years). Years after the last annual rate (the current year) carry the latest rate forward.
as_fx_table <- function(fx, defl) {
  fx$year <- as.integer(substr(fx[[1]], 1, 4)); fx$usd_per_lcu <- suppressWarnings(as.numeric(fx[[2]]))
  defl$year <- as.integer(substr(defl[[1]], 1, 4)); defl$v <- suppressWarnings(as.numeric(defl[[2]]))
  d <- stats::aggregate(v ~ year, data = defl[!is.na(defl$v), ], FUN = mean)
  out <- merge(fx[!is.na(fx$usd_per_lcu), c("year", "usd_per_lcu")], d, by = "year", all.y = TRUE)
  out <- out[order(out$year), ]
  for (k in seq_len(nrow(out))[-1]) if (is.na(out$usd_per_lcu[k])) out$usd_per_lcu[k] <- out$usd_per_lcu[k - 1]
  out <- out[!is.na(out$usd_per_lcu), ]
  out$to_2024 <- out$v[out$year == 2024] / out$v
  out[, c("year", "usd_per_lcu", "to_2024")]
}

as_to_usd2024 <- function(aud, year, fxt) {
  k <- match(year, fxt$year)
  aud * fxt$usd_per_lcu[k] * fxt$to_2024[k]
}

# Expand records across cells and convert to 2024 USD.
AS_LEDGER_COLS <- c("record_id", "source", "year", "agency", "program", "program_label", "recipient", "activity", "instrument",
                    "archetype", "scope", "confidence", "policy_id", "cim_group", "rule", "cells", "face_value_lcu",
                    "subsidy_ratio", "ratio_basis", "subsidy_lcu", "status", "foreign_asset", "demand_side")
as_ledger <- function(records, fxt) {
  for (m in setdiff(AS_LEDGER_COLS, names(records))) records[[m]] <- if (m %in% c("face_value_lcu", "subsidy_lcu", "subsidy_ratio")) NA_real_ else ""
  r <- records[, AS_LEDGER_COLS, drop = FALSE]
  r$subsidy_known <- !is.na(r$subsidy_lcu)
  r$subsidy_lcu[is.na(r$subsidy_lcu)] <- 0
  out <- fs_split_cells(r, c("face_value_lcu", "subsidy_lcu"))
  out$scope <- fs_normalise_scope(out$scope, out$tech)
  out$face_value_usd2024 <- as_to_usd2024(out$face_value_lcu, out$year, fxt)
  out$subsidy_usd2024 <- as_to_usd2024(out$subsidy_lcu, out$year, fxt)
  out
}

# Totals for comparison with CEEPR RC-2026-10 (Australia: about USD 0.1bn of manufacturing subsidies 2018-2025 for
# batteries, EVs, rare earths and wind; rare earths USD 91m; grants 78% of the subsidy value).
AS_CIM_GROUPS <- c("battery", "ev", "rare_earth", "wind")   # CEEPR's scope; battery_flow is reported beside it
# Records tagged "mixed_mfg" (multi-technology manufacturing credits) count only their in-scope cells: battery cells at
# manufacturing stages, EV assembly, wind manufacturing.
as_cim_summary <- function(ledger, years = 2018:2025) {
  mfg <- c("Refining", "Components", "Assembly")
  mx <- ledger$cim_group == "mixed_mfg"
  ledger$cim_group[mx] <- ifelse(ledger$tech[mx] == "Batteries" & ledger$stage[mx] %in% mfg, "battery",
                                 ifelse(ledger$tech[mx] == "Electric Vehicles" & ledger$stage[mx] == "Assembly", "ev",
                                        ifelse(ledger$tech[mx] == "Wind" & ledger$stage[mx] %in% mfg, "wind", "")))
  x <- ledger[nzchar(ledger$cim_group) & ledger$year %in% years & ledger$archetype != "rd_grant_mission", , drop = FALSE]
  if (!nrow(x)) return(data.frame())
  stats::aggregate(cbind(face_value_usd2024, subsidy_usd2024) ~ cim_group + instrument, data = x, FUN = sum)
}
