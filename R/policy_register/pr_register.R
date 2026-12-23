# Policy register: one list of policies shared by the NIPO policy count, Industrial Policy Strength (IPS) and the
# subsidy-value ledgers. Pure (no IO); the build is scripts/59_build_policy_register.R, the method docs/policy_register.md.
#
# The three sources cut policies at different grains: NIPO itemises instances (a policy's awards, country rates, rounds),
# IPS records are usually one programme but sometimes one technology slice of it (45X batteries / solar / wind) or a
# bundle of several (AUS aluminium support), and the ledgers follow budget programmes. The register therefore keeps
# each source's units and links them, without forcing a one-to-one match:
#   same      the two units are the same policy
#   part_of   the NIPO policy is one of several policies inside an IPS record (the record is a bundle)
#   contains  the NIPO policy (usually a law or package) spans several IPS records
# Measures attach to the unit that owns them (NIPO entries, IPS scores, ledger dollars) and roll up along links.
#
#   pr_slug(x)                                  -> upper-case id fragment
#   pr_label_iso(label)                         -> ISO3 (EU, MULTI for joint schemes) for a NIPO implementer label
#   pr_nipo_units(u)                            -> one row per NIPO policy (statement-scope entries), with policy_id
#   pr_ips_units(records, scores)               -> one row per IPS record with its score summary
#   pr_link_nipo_ips(entry_policy, screens)     -> NIPO policy <-> IPS record links with relation
#   pr_attribute_funding(fiscal, ...)           -> fiscal rows with the policy_id that owns each dollar
#   pr_funding_by_policy(attr, years)           -> dollars per policy_id
#   pr_name_candidates(a, b)                    -> fuzzy name matches between two unit tables (same country)
#   pr_rollup(nipo, links, ips, funding)        -> NIPO policies with linked strength and dollars

PR_LABEL_ISO <- c("United States" = "USA", "Canada" = "CAN", "United Kingdom" = "GBR", "Japan" = "JPN", "Korea" = "KOR",
                  "Australia" = "AUS", "EU" = "EU", "(shared)" = "EU", "Germany" = "DEU", "Italy" = "ITA", "France" = "FRA",
                  "Spain" = "ESP", "Poland" = "POL", "Netherlands" = "NLD", "Sweden" = "SWE", "Finland" = "FIN",
                  "Denmark" = "DNK", "Austria" = "AUT", "Portugal" = "PRT", "Belgium" = "BEL", "Greece" = "GRC",
                  "Czechia" = "CZE", "Romania" = "ROU", "Hungary" = "HUN", "Slovakia" = "SVK", "Lithuania" = "LTU",
                  "Ireland" = "IRL", "Estonia" = "EST", "Latvia" = "LVA", "Slovenia" = "SVN", "Bulgaria" = "BGR",
                  "Luxembourg" = "LUX", "Cyprus" = "CYP", "Malta" = "MLT", "Croatia" = "HRV")

pr_slug <- function(x, n = 48) {
  s <- toupper(iconv(x, to = "ASCII//TRANSLIT", sub = ""))
  s <- gsub("[^A-Z0-9]+", "-", s)
  s <- gsub("^-+|-+$", "", s)
  substr(s, 1, n)
}

pr_label_iso <- function(label) {
  out <- unname(PR_LABEL_ISO[label])
  out[is.na(out)] <- "MULTI"
  out
}

pr_unique_ids <- function(id) {
  d <- stats::ave(seq_along(id), id, FUN = seq_along)
  ifelse(d > 1, paste0(id, "-", d), id)
}

pr_collapse <- function(x) paste(sort(unique(x[!is.na(x) & x != ""])), collapse = "; ")

# u: statement-scope NIPO entries after pr_name_nipo(); novelty: data/reference/policy_register/nipo_policy_novelty.csv.
pr_nipo_units <- function(u, novelty) {
  ann <- pr_as_date(u[["Announcement Date"]])
  keys <- unique(u$policy_key)
  g <- split(seq_len(nrow(u)), factor(u$policy_key, levels = keys))
  units <- do.call(rbind, lapply(keys, function(k) {
    i <- g[[k]]
    st <- table(u$status[i])
    data.frame(policy_key = k, policy_name = u$policy_name[i[1]], scope = u$policy_scope[i[1]],
               implementer = pr_collapse(u$impl[i]), n_entries = length(i),
               n_entries_not_removed = sum(u$status[i] != PR_REMOVED), n_state_acts = length(unique(u[["State Act ID"]][i])),
               first_announced = min(ann[i], na.rm = TRUE), last_announced = max(ann[i], na.rm = TRUE),
               entry_statuses = paste(names(st), as.integer(st), collapse = "; "),
               buckets = pr_collapse(u$bucket[i]), grouping_basis = pr_collapse(u$group_basis[i]),
               name_reviewed = u$name_reviewed[i[1]], example_title = as.character(u[["Title"]][i[1]]),
               stringsAsFactors = FALSE)
  }))
  units$iso <- pr_label_iso(units$scope)
  units$policy_id <- pr_unique_ids(paste0("NIPO-", units$iso, "-", pr_slug(units$policy_name)))
  units <- cbind(units, pr_novelty(units$scope, units$policy_name, novelty))
  units$origin <- "nipo"
  units[order(units$iso, units$policy_name), ]
}

# records: one row per IPS record and set (columns set, policy_id, policy_name, country, package_id, announcement_date,
# status, instrument_archetype); scores: rows of every set's policy_scores.csv (policy_id, tech, stage, final_score).
pr_ips_units <- function(records, scores) {
  sc <- scores[!is.na(scores$final_score), , drop = FALSE]
  sc$cell <- paste(sc$country, sc$tech, sc$stage)
  lead <- sc[order(sc$cell, -sc$final_score), , drop = FALSE]
  lead <- lead[!duplicated(lead$cell), , drop = FALSE]
  ids <- unique(records$policy_id)
  do.call(rbind, lapply(ids, function(id) {
    r <- records[records$policy_id == id, , drop = FALSE]
    s <- sc[sc$policy_id == id, , drop = FALSE]
    data.frame(policy_id = id, policy_name = r$policy_name[1], ips_sets = pr_collapse(r$set), iso = r$country[1],
               package_id = r$package_id[1], announcement_date = r$announcement_date[1], ips_status = r$status[1],
               instrument_archetype = r$instrument_archetype[1], ips_cells = length(unique(s$cell)),
               ips_mean_score = if (nrow(s)) mean(s$final_score) else NA_real_,
               ips_max_score = if (nrow(s)) max(s$final_score) else NA_real_,
               ips_lead_cells = sum(lead$policy_id == id), origin = "ips", stringsAsFactors = FALSE)
  }))
}

# entry_policy: data frame entry_id, policy_id (NIPO units); screens: entry_id, decision, record_id (all IPS sets).
pr_link_nipo_ips <- function(entry_policy, screens) {
  s <- screens[screens$decision != "excluded" & !is.na(screens$record_id) & screens$record_id != "", , drop = FALSE]
  s <- s[!duplicated(paste(s$entry_id, s$record_id)), , drop = FALSE]
  m <- merge(entry_policy, s[, c("entry_id", "record_id")], by = "entry_id")
  if (!nrow(m)) return(data.frame(policy_id = character(), ips_id = character(), relation = character(), n_entries = integer()))
  l <- stats::aggregate(entry_id ~ policy_id + record_id, data = m, FUN = length)
  names(l) <- c("policy_id", "ips_id", "n_entries")
  per_policy <- table(l$policy_id); per_record <- table(l$ips_id)
  l$relation <- ifelse(as.vector(per_policy[l$policy_id]) > 1, "contains",
                       ifelse(as.vector(per_record[l$ips_id]) > 1, "part_of", "same"))
  l[order(l$policy_id, l$ips_id), c("policy_id", "ips_id", "relation", "n_entries")]
}

# fiscal: rows with country, year, scope, tech, usd2024, program, source (the subsidy-comparison basis).
# ledger_map: country, program, policy_id (IPS id carried by ledger records); te_map: provision, tech_regex, policy_id.
# US obligation rows should already carry program = IPS id(s) (";"-separated) or the federal account name.
# prog_map: country, program_regex, tech_regex, policy_id, basis (data/reference/policy_register/ledger_programme_map.csv),
# read only for rows the sources above leave unlinked; the first matching row wins. ips_techs: policy_id, tech (the
# technologies each IPS record maps). A record only receives dollars in technologies it covers, so money the ledger files
# under another technology stays with the funding programme. basis "predecessor" marks a scheme the record replaced: its
# dollars also stay with the funding programme, under their own attribution label.
pr_attribute_funding <- function(fiscal, ledger_map, te_map, ips_ids, prog_map = NULL, ips_techs = NULL) {
  f <- fiscal
  f$policy_id <- NA_character_; f$attribution <- NA_character_
  k <- match(paste(f$country, f$program, sep = "\r"), paste(ledger_map$country, ledger_map$program, sep = "\r"))
  hit <- !is.na(k) & !f$source %in% c("US tax expenditures", "US tracker obligations")
  f$policy_id[hit] <- ledger_map$policy_id[k[hit]]; f$attribution[hit] <- "ledger record policy_id"
  te <- which(f$source == "US tax expenditures")
  for (i in te) {
    j <- which(te_map$provision == f$program[i] & vapply(te_map$tech_regex, function(r) grepl(r, f$tech[i], perl = TRUE), logical(1)))
    if (length(j)) { f$policy_id[i] <- te_map$policy_id[j[1]]; f$attribution[i] <- "US tax expenditure map" }
  }
  ob <- f$source == "US tracker obligations" & f$program %in% ips_ids
  f$policy_id[ob] <- f$program[ob]; f$attribution[ob] <- "US tracker IPS link"
  agg <- f$source == "IEA RD&D"
  f$policy_id[agg] <- paste0("AGG-", f$country[agg], "-IEA-RDD"); f$attribution[agg] <- "aggregate (IEA RD&D, no programme detail)"
  predecessor <- rep(FALSE, nrow(f))
  if (!is.null(prog_map) && nrow(prog_map)) {
    j <- pr_match_programmes(f, prog_map)
    j[!is.na(f$policy_id)] <- NA_integer_
    covered <- !is.na(j) & paste(prog_map$policy_id[j], f$tech, sep = "\r") %in% paste(ips_techs$policy_id, ips_techs$tech, sep = "\r")
    predecessor <- covered & prog_map$basis[j] == "predecessor"
    hit <- covered & !predecessor
    f$policy_id[hit] <- prog_map$policy_id[j[hit]]; f$attribution[hit] <- "ledger programme map"
  }
  rest <- is.na(f$policy_id)
  f$policy_id[rest] <- paste0("FUND-", f$country[rest], "-", pr_slug(f$program[rest], 56))
  f$attribution[rest] <- ifelse(predecessor[rest], "funding programme (replaced by an IPS record's scheme)",
                                "funding programme (no IPS record)")
  f
}

# Row of prog_map that each fiscal row matches (same country, program_regex and tech_regex; first match), or NA.
pr_match_programmes <- function(fiscal, prog_map) {
  out <- rep(NA_integer_, nrow(fiscal))
  for (i in seq_len(nrow(prog_map))) {
    k <- which(is.na(out) & fiscal$country == prog_map$country[i])
    k <- k[grepl(prog_map$program_regex[i], fiscal$program[k], perl = TRUE) & grepl(prog_map$tech_regex[i], fiscal$tech[k], perl = TRUE)]
    out[k] <- i
  }
  out
}

pr_funding_by_policy <- function(attr, years = 2024:2025, fossil = c("Oil", "Gas", "Coal")) {
  a <- attr[attr$scope == "in", , drop = FALSE]
  sum_by <- function(x) if (nrow(x)) stats::aggregate(usd2024 ~ policy_id, data = x, FUN = sum) else data.frame(policy_id = character(), usd2024 = numeric())
  w <- a[a$year %in% years, , drop = FALSE]
  out <- data.frame(policy_id = unique(a$policy_id), stringsAsFactors = FALSE)
  for (nm in c("usd2024_window_exfossil", "usd2024_window_all", "usd2024_all_years")) out[[nm]] <- 0
  x <- sum_by(w[!w$tech %in% fossil, , drop = FALSE]); out$usd2024_window_exfossil[match(x$policy_id, out$policy_id)] <- x$usd2024
  x <- sum_by(w); out$usd2024_window_all[match(x$policy_id, out$policy_id)] <- x$usd2024
  x <- sum_by(a); out$usd2024_all_years[match(x$policy_id, out$policy_id)] <- x$usd2024
  out
}

PR_STOP <- c("the", "of", "for", "and", "to", "in", "a", "an", "on", "under", "with", "scheme", "programme", "program",
             "support", "fund", "funding", "state", "aid", "grant", "grants", "new", "national", "government", "plan")

pr_tokens <- function(x) {
  t <- strsplit(tolower(iconv(x, to = "ASCII//TRANSLIT", sub = "")), "[^a-z0-9]+")
  lapply(t, function(v) unique(v[nchar(v) > 2 & !v %in% PR_STOP]))
}

# Fuzzy matches between unit names in the same country: Jaccard overlap of distinctive words.
pr_name_candidates <- function(a, b, min_score = 0.3) {
  ta <- pr_tokens(a$policy_name); tb <- pr_tokens(b$policy_name)
  out <- list()
  for (i in seq_len(nrow(a))) {
    j <- which(b$iso == a$iso[i])
    if (!length(j) || !length(ta[[i]])) next
    s <- vapply(j, function(jj) { u <- union(ta[[i]], tb[[jj]]); if (!length(u)) 0 else length(intersect(ta[[i]], tb[[jj]])) / length(u) }, numeric(1))
    n_shared <- vapply(j, function(jj) length(intersect(ta[[i]], tb[[jj]])), integer(1))
    keep <- s >= min_score & n_shared >= 2
    if (any(keep)) out[[length(out) + 1]] <- data.frame(from_id = a$policy_id[i], from_name = a$policy_name[i],
                                                        to_id = b$policy_id[j[keep]], to_name = b$policy_name[j[keep]],
                                                        score = round(s[keep], 3), shared_words = n_shared[keep],
                                                        stringsAsFactors = FALSE)
  }
  if (!length(out)) return(data.frame(from_id = character(), from_name = character(), to_id = character(), to_name = character(),
                                      score = numeric(), shared_words = integer()))
  r <- do.call(rbind, out)
  r[order(-r$score), ]
}

# nipo: pr_nipo_units(); links: data frame policy_id, target_id, relation, source (ips / funding / manual);
# ips: pr_ips_units(); funding: pr_funding_by_policy().
pr_rollup <- function(nipo, links, ips, funding) {
  n <- nipo
  get_links <- function(id) links[links$policy_id == id, , drop = FALSE]
  fund_of <- function(ids, col) sum(funding[[col]][funding$policy_id %in% ids])
  rows <- lapply(n$policy_id, function(id) {
    l <- get_links(id); li <- l[l$target_id %in% ips$policy_id, , drop = FALSE]
    s <- ips[ips$policy_id %in% li$target_id, , drop = FALSE]
    targets <- unique(c(id, l$target_id))
    scored <- !is.na(s$ips_max_score)
    data.frame(ips_records = pr_collapse(li$target_id), ips_relation = pr_collapse(li$relation),
               ips_max_score = if (any(scored)) max(s$ips_max_score[scored]) else NA_real_,
               ips_mean_score = if (any(scored)) mean(s$ips_mean_score[scored]) else NA_real_,
               ips_cells = if (nrow(s)) sum(s$ips_cells) else 0L,
               funding_links = pr_collapse(l$target_id[!l$target_id %in% ips$policy_id]),
               usd2024_window_exfossil = fund_of(targets, "usd2024_window_exfossil"),
               usd2024_window_all = fund_of(targets, "usd2024_window_all"),
               funding_shared = any(l$relation == "part_of"), stringsAsFactors = FALSE)
  })
  cbind(n, do.call(rbind, rows))
}
