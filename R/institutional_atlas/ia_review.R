# Institutional Atlas: human verification queue and coverage statistics (pure).

ia_review_queue <- function(comp, inp, issues) {
  q <- list()
  add <- function(priority, record_type, record_id, field, issue, question, reviewer) {
    q[[length(q) + 1]] <<- data.frame(priority = priority, record_type = record_type, record_id = record_id, field = field,
                                     issue = issue, question_for_reviewer = question, suggested_reviewer = reviewer,
                                     status = "open", stringsAsFactors = FALSE)
  }
  bm <- ia_benchmarks(comp$vocab); bm_a <- bm$authority_id; bm_p <- bm$program_id
  us <- ia_is_us(comp$vocab); cq <- ia_country(comp$vocab)
  A <- comp$registries$authorities; P <- comp$registries$programs
  for (id in bm_a) {
    vs <- A$verification_status[A$authority_id == id]
    if (!length(vs)) next
    if (!identical(vs, "researcher_verified")) add(1, "authorities", id, "*", "benchmark authority not researcher-verified",
      if (us) "Check citation, amendments (incl. P.L. 119-21), legal status, decision maker and limits against the U.S. Code." else
        cq$review_legal_question %||% "Check citation, amendments, legal status, decision maker and limits against the compiled Act on the Federal Register of Legislation.", "legal")
  }
  for (id in bm_p) {
    vs <- P$verification_status[P$program_id == id]
    if (!length(vs)) next
    if (!identical(vs, "researcher_verified")) add(1, "programs", id, "*", "benchmark program not researcher-verified",
      "Check implementation status, funding entries (measure, amount, law) and administering institutions.", "fiscal")
  }
  for (r in inp$authorities %||% list()) for (f in r[["interpretation_flags"]] %||% list())
    add(if (r$authority_id %in% bm_a) 1 else 2, "authorities", r$authority_id, "interpretation_flags", "open statutory interpretation", as.character(f), "legal")
  for (rt in c("institutions", "authorities", "programs", "committees", "legislation", "provisions", "accounts", "arrangements")) {
    for (r in inp[[rt]] %||% list()) if (identical(r[["provenance"]]$conflict, "conflict_flagged"))
      add(1, rt, as.character(r[[IA_ID_FIELD[[rt]]]]), "*", "sources conflict", paste0("Resolve the source conflict: ", r[["provenance"]]$limitations %||% "see record"), if (rt %in% c("committees", "legislation", "provisions")) "congressional" else "subject")
  }
  ac <- comp$xw$authority_committee
  inf <- ac[ac$jurisdiction_basis %in% "inferred", ]
  for (i in seq_len(nrow(inf))) add(2, "authority_committee", paste(inf$authority_id[i], inf$committee_id[i], sep = " -> "), "jurisdiction_basis",
                                    "inferred committee jurisdiction", if (us) "Confirm against House Rule X / Senate Rule XXV and referral precedent." else
                                    cq$review_committee_question %||% "Confirm against the Senate allocation of portfolios to committees, House standing order 215 and committee practice.", "congressional")
  st <- comp$registries$institutions
  for (i in which(st$operational_status %in% c("unknown", "active_restructured")))
    add(2, "institutions", st$institution_id[i], "operational_status", paste0("status ", st$operational_status[i]),
        if (us) "Confirm current organisation and remit (2025-26 reorganisations)." else "Confirm current organisation and remit (machinery-of-government changes).", "subject")
  for (i in which(A$legal_status %in% c("unknown", "enjoined_or_litigated")))
    add(1, "authorities", A$authority_id[i], "legal_status", paste0("legal status ", A$legal_status[i]), "Confirm current legal status.", "legal")
  for (i in which(P$implementation_status %in% "unknown"))
    add(3, "programs", P$program_id[i], "implementation_status", "implementation status unknown", "Confirm whether the program is active.", "subject")
  w <- issues[issues$severity == "warning", ]
  for (i in seq_len(nrow(w))) add(3, w$record_type[i], w$record_id[i], w$field[i], paste0(w$check[i], ": ", w$message[i]), "Resolve validation warning.", "data")
  if (!length(q)) return(data.frame())
  out <- do.call(rbind, q)
  out <- out[order(out$priority, out$record_type, out$record_id), ]
  out$queue_id <- sprintf("IAQ-%04d", seq_len(nrow(out)))
  out[c("queue_id", setdiff(names(out), "queue_id"))]
}

ia_coverage_stats <- function(comp, inp, fiscal) {
  reg <- comp$registries
  vs_tab <- function(df, rt) {
    if (!nrow(df)) return(NULL)
    t <- table(factor(df$verification_status, levels = c("ai_extracted", "source_checked", "researcher_verified")), useNA = "no")
    data.frame(record_type = rt, n = nrow(df), ai_extracted = t[[1]], source_checked = t[[2]], researcher_verified = t[[3]],
               conflict_flagged = sum(df$conflict %in% "conflict_flagged"), stringsAsFactors = FALSE)
  }
  reg_stats <- do.call(rbind, Filter(Negate(is.null), lapply(names(reg), function(n) vs_tab(reg[[n]], n))))
  xw_stats <- do.call(rbind, Filter(Negate(is.null), lapply(names(comp$xw), function(n) vs_tab(comp$xw[[n]], n))))
  ips_ids <- vapply(inp$ips_records, function(r) r[["policy_id"]] %||% NA_character_, "")
  ips_fed <- vapply(inp$ips_records, function(r) !grepl("^US-(STATE|CA-|RGGI|NJ-)|^AUS-(STATE|WA-|QLD-|NSW-|VIC-|SA-)", r[["policy_id"]] %||% ""), logical(1))
  P <- reg$programs
  sec <- ia_explode_sectors(comp$program_sector_all, comp$sectors)
  sector_cov <- do.call(rbind, lapply(unique(comp$sectors$sector_id), function(s) {
    d <- sec[sec$sector %in% s, ]
    data.frame(sector = s, programs = length(unique(d$program_id)),
               programs_formal_or_stated = length(unique(d$program_id[d$basis %in% c(IA_BASIS_GROUPS$formal_targeting, "stated_targeting")])),
               programs_ips_mapping = length(unique(d$program_id[d$basis == "ips_mapping"])), stringsAsFactors = FALSE)
  }))
  list(
    registries = reg_stats, crosswalks = xw_stats,
    ips_universe = data.frame(ips_us_records = length(ips_ids), ips_federal_like = sum(ips_fed),
                              covered_by_programs = length(intersect(ips_ids, comp$prog_ips$policy_id))),
    programs_by_origin = as.data.frame(table(origin = P$program_origin), stringsAsFactors = FALSE),
    programs_by_status = as.data.frame(table(status = P$implementation_status), stringsAsFactors = FALSE),
    programs_with_fiscal = length(unique(fiscal$program_id)),
    sector_coverage = sector_cov
  )
}
