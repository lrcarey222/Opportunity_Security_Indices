# Partnership Memos: the memo text (docs/partnership_memos.md, "Memo"). Builds partnership_memo.md from the
# tables. Every bullet carries a tag: [Data] (OSI tables), [External Exx] (curated evidence layer, with its id
# and verification), [Inference] (a rule applied to data) or [Recommendation]. Pure functions.

pm_md_table <- function(x, cols = names(x), header = cols) {
  if (!nrow(x)) return("_None._")
  esc <- function(v) { v <- ifelse(is.na(v), "", as.character(v)); gsub("\\|", "/", gsub("\n", " ", v)) }
  c(paste0("| ", paste(header, collapse = " | "), " |"), paste0("|", paste(rep("---", length(cols)), collapse = "|"), "|"),
    vapply(seq_len(nrow(x)), function(i) paste0("| ", paste(vapply(cols, function(k) esc(x[[k]][i]), character(1)), collapse = " | "), " |"), character(1)))
}
pm_f2 <- function(x) ifelse(is.na(x), "n/a", formatC(x, format = "f", digits = 2))
pm_usd <- function(x) ifelse(is.na(x), "n/a", ifelse(abs(x) >= 1e9, sprintf("US$%.1fbn", x / 1e9), sprintf("US$%.0fm", x / 1e6)))
pm_ev_tag <- function(e) sprintf("[External %s, %s]", e$evidence_id, e$verification)
# The memo states the fact; the researcher's process notes ("I could not confirm ...") stay in the evidence
# register and the verification status goes with the source.
PM_PROCESS_NOTE_RE <- "(^|\\s)I\\s|\\bmy (sources|searches)\\b|not opened|could not be opened|search summar|not confirmed|unverified|not checked|unchecked|not captured|not verified|was not (read|fetched)|did not (verify|resolve|open|find)|\\bnot found\\b|\\bwas (not )?found in this research\\b|shown here is partial|\\binferred\\b|date approximate|approximate date|identified through press|search snippet"
pm_claim_clean <- function(x) vapply(x, function(s) {
  # a process note in brackets goes first, so it cannot take the substantive clause around it with it
  p <- regmatches(s, gregexpr("\\s*\\([^()]*\\)", s, perl = TRUE))[[1]]
  for (q in p[grepl(PM_PROCESS_NOTE_RE, p, perl = TRUE)]) s <- sub(q, "", s, fixed = TRUE)
  cl <- trimws(strsplit(sub("\\.\\s*$", "", s), ";\\s+")[[1]])
  drop <- grepl(PM_PROCESS_NOTE_RE, cl, ignore.case = FALSE)
  keep <- if (all(drop)) cl[1] else cl[!drop]
  paste0(paste(keep, collapse = "; "), ".")
}, character(1), USE.NAMES = FALSE)
pm_ev_line <- function(ev, ids, include_unverified = FALSE) {
  e <- ev[ev$evidence_id %in% ids, , drop = FALSE]
  if (!include_unverified) e <- e[e$verification != "unverified", , drop = FALSE]
  if (!nrow(e)) return(character())
  e <- e[order(e$publication_date, e$evidence_id), ]
  sprintf("- %s %s", pm_ev_tag(e), pm_claim_clean(e$claim))
}
# Dated caveats on time-limited authorities for a "Financing lanes" line (config `institution_caveats`, P02/I03):
# one sentence naming each listed institution that has a caveat, "" when none does. `listed` holds the
# institutions the line names (abbreviations, as institutions.csv), `isos` the economies whose institutions it
# names.
# A caveat prints its `label` when it has one (else the abbreviation) and cites its own `src` as an evidence tag
# ([External <id>, <verification>]; pm_caveat_evidence() adds the item to the evidence the document reads).
pm_institution_caveats <- function(listed, isos, caveats) {
  if (!length(listed) || !length(caveats)) return("")
  hit <- Filter(function(z) isTRUE(z[["abbreviation"]] %in% listed) && (is.null(z[["iso3"]]) || any(z[["iso3"]] %in% isos)), caveats)
  if (!length(hit)) return("")
  as_of <- unique(vapply(hit, function(z) if (is.null(z[["as_of"]])) NA_character_ else as.character(z[["as_of"]]), ""))
  as_of <- as_of[!is.na(as_of)]
  tags <- unique(unlist(lapply(hit, function(z) {
    s <- z[["src"]]
    if (is.null(s) || is.null(s[["id"]])) character() else sprintf(" [External %s, %s]", s[["id"]], s[["verification"]] %||% "partial")
  })))
  sprintf(" Time-limited authority%s: %s.%s", if (length(as_of)) sprintf(" (checked %s)", paste(as_of, collapse = ", ")) else "",
          paste(vapply(hit, function(z) sprintf("%s: %s", z[["label"]] %||% z[["abbreviation"]], sub("[.]\\s*$", "", z[["text"]])), ""), collapse = "; "),
          paste(tags, collapse = ""))
}

# The statutory sources of the institution caveats as rows of the evidence layer (policy_evidence.csv columns,
# all character), so the memo's source list names them. `columns`: the evidence table's column names.
pm_caveat_evidence <- function(caveats, columns) {
  hit <- Filter(function(z) !is.null(z[["src"]]) && !is.null(z[["src"]][["id"]]), caveats %||% list())
  if (!length(hit)) return(NULL)
  rows <- lapply(hit, function(z) {
    s <- z[["src"]]
    r <- stats::setNames(as.list(rep("", length(columns))), columns)
    # the caveat's own economies (its iso3), so the evidence row names the country the authority belongs to
    val <- list(evidence_id = s[["id"]], item_type = "policy", name = s[["name"]], institution = s[["institution"]],
                countries = paste(unlist(z[["iso3"]]), collapse = ";"), status = "in_force", publication_date = s[["publication_date"]] %||% "",
                access_date = s[["access_date"]] %||% "", technology = "cross_sector", compact = "cross_sector",
                stage = "cross_stage", instrument = "statute", source = s[["source"]], url = s[["url"]] %||% "",
                claim = s[["name"]], verification = s[["verification"]] %||% "partial", basis = "external")
    for (k in intersect(names(val), columns)) r[[k]] <- as.character(val[[k]] %||% "")
    as.data.frame(r, stringsAsFactors = FALSE, check.names = FALSE)
  })
  do.call(rbind, rows)
}

# `ev` with the caveat sources appended (an id already in `ev` is not added twice).
pm_add_caveat_evidence <- function(ev, caveats) {
  add <- pm_caveat_evidence(caveats, names(ev))
  if (is.null(add)) return(ev)
  add <- add[!add$evidence_id %in% ev$evidence_id, , drop = FALSE]
  if (!nrow(add)) return(ev)
  rbind(ev, add[names(ev)])
}

pm_need_txt <- function(band, need) ifelse(is.na(band), "n/a", ifelse(band == "not_measured", "not measured",
  ifelse(band == "low" & !is.na(need) & need >= 0.67, sprintf("low (cell %s; not a material buyer)", pm_f2(need)),
         ifelse(is.na(need), band, sprintf("%s %s", band, pm_f2(need))))))
# Product-definition caveats a reader needs beside a node's numbers: AIB mapping notes that say the HS codes mix products,
# are shared, or mostly hold something else (not notes that only explain why a node sits in its compact; 2026-11-17)
PM_CAVEAT_RE <- "also (covers|feeds|makes)|Mostly|most of which|Most of the value|One node for|mixes|alike|dominates|artefact|one heading for|generally|shared with|not only"
# chain specialisation needs no buyer shortage, so "supplies ... where X is short" reads only the supply states
PM_SUPPLY_STATES <- c("a_supplies_b_needs", "b_supplies_a_needs", "capacity_constrained_trusted_supply")
pm_pos_txt <- function(band, share, unit_type) ifelse(unit_type == "node",
  sprintf("%s (%s of world supply)", band, pm_pct(share, 1)), sprintf("%s", band))

#   node_notes: named list node_id -> AIB mapping note that is a caveat (PM_CAVEAT_RE); shown only for the nodes the
#               memo acts on (tiers 1-3). data_notes: node_id -> config data caveat for this pair's countries, always
#               shown. A dagger marks those nodes and Section 2 prints the notes (2026-11-17: all 20-odd mapping notes
#               had been printed in every memo)
pm_memo_sections <- function(d, prof, cc, arch, trade_tbl, inv_tbl, third, deals, mea, nonp, ev, mech, sroles,
                             agreements, compacts, pair_cfg, cfg, institutions = NULL, node_notes = NULL, data_notes = NULL) {
  a <- pair_cfg$a; b <- pair_cfg$b; A <- pair_cfg$a_short; B <- pair_cfg$b_short
  Ar <- if (is.null(pair_cfg$a_ref)) A else pair_cfg$a_ref; Br <- if (is.null(pair_cfg$b_ref)) B else pair_cfg$b_ref
  ucf <- function(s) paste0(toupper(substr(s, 1, 1)), substr(s, 2, nchar(s)))
  nm <- function(iso) ifelse(is.na(iso), "both", ifelse(iso == a, A, ifelse(iso == b, B, iso)))
  ev_vintage <- max(ev$access_date)
  # caveated nodes carry a dagger wherever their label is printed
  nodes_d <- d$unit_id[d$unit_type == "node"]
  acted <- d$unit_id[d$unit_type == "node" & d$priority_tier %in% 1:3]
  node_notes <- c(if (length(node_notes)) node_notes[intersect(names(node_notes), acted)], if (length(data_notes)) data_notes[intersect(names(data_notes), nodes_d)])
  if (length(node_notes)) node_notes <- as.list(vapply(split(unlist(node_notes), names(node_notes)), function(z) paste(sub("\\.?\\s*$", ".", z), collapse = " "), character(1)))
  noted <- names(node_notes)
  if (length(noted)) {
    k <- d$unit_type == "node" & d$unit_id %in% noted
    d$node_label[k] <- paste0(d$node_label[k], " †")
    if (nrow(inv_tbl)) inv_tbl$node_label <- ifelse(inv_tbl$unit_id %in% noted, paste0(inv_tbl$node_label, " †"), inv_tbl$node_label)
  }
  # public institutions by family (institutions.csv), for the finance and governance lines; `cm` limits them to the
  # institutions in scope for those compacts (scope_compacts)
  inst_of <- function(iso, fam, cm = NULL) {
    if (is.null(institutions) || !nrow(institutions)) return(character())
    ok <- if (length(cm)) pm_inst_scope_ok(institutions, cm) else rep(TRUE, nrow(institutions))
    z <- institutions[institutions$iso3 == iso & grepl(fam, institutions$instrument_families) & ok, , drop = FALSE]
    z$abbreviation
  }
  inst_txt <- function(iso, fam, none = "no institution listed", cm = NULL) { z <- inst_of(iso, fam, cm); if (length(z)) paste(z, collapse = ", ") else none }
  sstate <- function(x) x$relationship_state %in% PM_SUPPLY_STATES
  mission_txt <- function(m) if (is.na(m) || !nzchar(m)) "n/a" else sub("\\.\\s*$", "", m)
  # what each side brings, from its AIB strategic roles (primary first)
  role_brings <- c(CBH = "coordination across allied chains", CIA = "capital", DMA = "demand and offtake", DSP = "sites for development and scale-up",
                   RPA = "resources and processing", SMI = "scale manufacturing", STM = "specialised technology and manufacturing")
  brings <- function(iso) {
    r <- sroles[sroles$iso3 == iso & sroles$primary_or_secondary %in% c("primary", "secondary"), , drop = FALSE]
    r <- r[order(r$primary_or_secondary != "primary", -as.numeric(r$role_strength)), , drop = FALSE]
    v <- unique(stats::na.omit(role_brings[r$role_code]))
    if (!length(v)) "no AIB anchor role" else paste(utils::head(v, 3), collapse = ", ")
  }
  # joint bets, grouped: one bundle per compact (or technology), best unit first
  # joint bets: tier-1 units inside the electro-industrial compacts, bundled one per compact, nodes before cells
  jb_all <- d[d$priority_tier == 1 & !is.na(d$primary_compact), , drop = FALSE]
  jb_all$group <- jb_all$primary_compact
  jb_all <- jb_all[order(jb_all$unit_type != "node", jb_all$priority_rank), ]
  grp_best <- jb_all[!duplicated(jb_all$group), ]
  gu <- tapply(jb_all$urgency, jb_all$group, max, na.rm = TRUE)
  # a bundle's importance is its best member's, like its urgency (the lead unit alone let a US$0.1bn node outrank magnets)
  gi <- tapply(jb_all$strategic_importance, jb_all$group, max, na.rm = TRUE)
  # bundles inside the recommended compacts (Section 7) come first
  rec_cc <- cc$strategic_compact_id[cc$recommended]
  grp_best <- grp_best[order(!grp_best$group %in% rec_cc, -(gu[grp_best$group] >= 0.4), -gi[grp_best$group], grp_best$priority_rank), ]
  jb <- utils::head(grp_best, cfg$priority$max_joint_bets)
  short_state <- function(r) ifelse(r$relationship_state == "shared_vulnerability", "joint",
                                    ifelse(is.na(r$supplier), "", sprintf("%s->%s", nm(r$supplier), nm(r$buyer))))
  # a cell's label carries its node list in brackets; the summary table names the cell only
  slab <- function(x) ifelse(x$unit_type == "cell", sub(" \\(.*\\)$", "", x$node_label), x$node_label)
  jb$members <- vapply(jb$group, function(g) {
    m <- jb_all[jb_all$group == g & jb_all$unit_type == "node", ]
    if (!nrow(m)) m <- jb_all[jb_all$group == g, ][1, ]
    paste(sprintf("%s (%s)", slab(m), vapply(seq_len(nrow(m)), function(i) short_state(m[i, ]), character(1))), collapse = "; ")
  }, character(1))
  jb_off <- d[d$priority_tier == 1 & is.na(d$primary_compact), , drop = FALSE]
  cname <- setNames(cc$strategic_compact_name, cc$strategic_compact_id)
  grp_name <- function(g) ifelse(g %in% names(cname), cname[g], g)
  contrib <- function(r, iso) {
    if (r$relationship_state == "shared_vulnerability") return(sprintf("its demand for pooled offtake, and finance for supply outside %s", if (is.na(r$coercive_top_iso3) || !nzchar(r$coercive_top_iso3)) "the coercive supplier" else r$coercive_top_iso3))
    if (!is.na(r$supplier) && r$supplier == iso) {
      sh <- if (iso == a) r$world_share_a else r$world_share_b
      return(if (r$unit_type == "node") sprintf("trusted capacity (%s of world exports or production)", pm_pct(sh, 0)) else if (r$position_band_a %in% "strong" || r$position_band_b %in% "strong") "trusted capacity (top-quarter position)" else "trusted capacity (a named contender)")
    }
    if (!is.na(r$buyer) && r$buyer == iso) return("demand and long-term offtake")
    "-"
  }
  L <- character()
  add <- function(...) L <<- c(L, ...)

  # ---- Title ---------------------------------------------------------------------------------------------
  add(sprintf("# %s", pair_cfg$title), "",
      sprintf("_Partnership Memo, generated %s by scripts/34_build_partnership_memo.R. OSI data: six-stage strategic-position table (trade 2022-24 benchmark, flows 2024, NIPO policy as of 2025) and the Allied Industrial Base strategic layer (%s scenario). External evidence: %d curated items, accessed %s (verified %d, partial %d, unverified %d)._",
              format(Sys.Date()), cfg$inputs$aib_scenario, nrow(ev), ev_vintage, sum(ev$verification == "verified"), sum(ev$verification == "partial"), sum(ev$verification == "unverified")),
      "", sprintf("_Tags: **[Data]** OSI tables; **[External Exx, verification]** curated evidence layer; **[Inference]** a documented rule applied to the data; **[Recommendation]** what the two governments should do. Country A is %s in every table (`_a`), country B is %s (`_b`)._", pair_cfg$a_name, pair_cfg$b_name), "")
  if (!is.null(pair_cfg$note)) add(sprintf("_%s_", pair_cfg$note), "")
  # a bloc side names the member that holds its position
  lm_txt <- function(x) ifelse(is.na(x) | !nzchar(ifelse(is.na(x), "", x)), "", sprintf(" (%s)", x))

  # ---- Executive summary ---------------------------------------------------------------------------------
  # state counts leave out the cells read at node grain: their products are counted once, as nodes
  du <- d[!d$node_grain_covered %in% TRUE, , drop = FALSE]
  n_ctx <- sum(d$node_grain_covered %in% TRUE)
  st <- table(factor(du$relationship_state, levels = PM_STATES))
  roles <- function(iso) { r <- sroles[sroles$iso3 == iso & sroles$primary_or_secondary %in% c("primary", "secondary"), ]; r <- r[order(-as.numeric(r$role_strength)), ]; paste(sprintf("%s (%s)", r$strategic_role, r$primary_or_secondary), collapse = ", ") }
  sup_a <- d[sstate(d) & d$supplier %in% a & d$priority_tier %in% 1:2 & d$unit_type == "node", ]
  sup_b <- d[sstate(d) & d$supplier %in% b & d$priority_tier %in% 1:2 & d$unit_type == "node", ]
  spec <- d[d$relationship_state == "complementary_specialization" & d$priority_tier %in% 1:2 & d$unit_type == "node", ]
  shared <- d[d$relationship_state == "shared_vulnerability" & d$unit_type == "node", ]
  add("## Executive Decision Summary", "",
      "**Why this partnership matters.**",
      sprintf("- [Data] Of %d technology x stage cells and electro-industrial nodes assessed for the pair%s, %d show an active complementarity (a supplier meeting the other's need, a shared chokepoint, a capacity-constrained trusted supplier or a chain specialisation), %d direct competition and %d no strategic case. The relationship is not one of general similarity: most of the electro-industrial base needs no bilateral intervention.",
              nrow(du), if (n_ctx) sprintf(" (not counting %d cells whose products are read node by node)", n_ctx) else "",
              sum(du$relationship_state %in% PM_ACTIVE_STATES), st[["direct_competition"]], st[["low_strategic_case"]]),
      sprintf("- [Data] AIB strategic roles: %s %s; %s %s.", A, roles(a), B, roles(b)),
      "", "**The central bilateral bargain.**",
      sprintf("- [Inference] %s; %s; %s%s.",
              {s <- unique(pm_lc(sup_b$node_label[order(sup_b$priority_rank)])); if (length(s)) sprintf("%s supplies %s where %s is short", ucf(Br), paste(utils::head(s, 4), collapse = ", "), Ar) else sprintf("%s supplies nothing at the top two tiers that %s is short of", ucf(Br), Ar)},
              {s <- unique(pm_lc(sup_a$node_label[order(sup_a$priority_rank)])); if (length(s)) sprintf("%s supplies %s where %s is short", Ar, paste(utils::head(s, 4), collapse = ", "), Br) else sprintf("%s supplies nothing at the top two tiers that %s is short of", Ar, Br)},
              if (nrow(shared)) sprintf("the two share exposure to coercive suppliers in %s, where neither can supply the other and the answer is joint demand, finance and third-country capacity",
                                        paste(utils::head(unique(pm_lc(shared$node_label)), 6), collapse = ", ")) else "they share no node-level chokepoint where neither supplies",
              if (nrow(spec)) sprintf("; and they specialise at different steps of the same chains in %s", paste(utils::head(unique(pm_lc(spec$node_label[order(spec$priority_rank)])), 4), collapse = ", ")) else ""),
      sprintf("- [Inference] From the AIB roles, %s brings %s; %s brings %s.%s The trade is market access and demand certainty for trusted capacity.",
              Ar, brings(a), Br, brings(b),
              if (length(c(inst_of(a, "finance"), inst_of(b, "finance")))) sprintf(" Public finance runs through %s on the %s side and %s on the %s side.", inst_txt(a, "finance"), A, inst_txt(b, "finance"), B) else ""),
      "", sprintf("**The %d highest-priority joint bets** (tier 1 by the rules in Section 3, one per compact; recommended compacts first, then by urgency and importance):", nrow(jb)), "")
  bundle_contrib <- function(g, iso) {
    m <- jb_all[jb_all$group == g, ]; m <- m[order(m$unit_type != "node"), ]
    v <- unique(vapply(seq_len(nrow(m)), function(i) { cx <- contrib(m[i, ], iso); if (cx == "-") "" else sprintf("%s: %s", slab(m[i, ]), cx) }, character(1)))
    v <- v[nzchar(v)]; if (!length(v)) "-" else paste(utils::head(v, 2), collapse = "; ")
  }
  jt <- data.frame(Priority = seq_len(nrow(jb)), Sector = vapply(jb$group, grp_name, character(1)),
                   Node = jb$members, Problem = gsub("_", " ", jb$constraint_type),
                   A = vapply(jb$group, bundle_contrib, character(1), iso = a),
                   B = vapply(jb$group, bundle_contrib, character(1), iso = b),
                   Instrument = gsub("_", " ", jb$main_instrument), Timing = pm_horizon(jb$execution_speed), stringsAsFactors = FALSE)
  add(pm_md_table(jt, names(jt), c("Priority", "Sector", "Nodes in the bet (direction)", "Strategic problem", paste(A, "contribution"), paste(B, "contribution"), "Main instrument (lead node)", "Timing")), "")
  if (nrow(jb_off)) add(sprintf("- [Inference] Outside the electro-industrial compacts, the rules also find fuel-trade lanes (%s); they are handled in the trade agenda, not as compacts.", paste(pm_lc(jb_off$node_label), collapse = "; ")), "")
  add("**Do not prioritise** (Section 10):", sprintf("- [Recommendation] %s", utils::head(nonp$text, 3)), "")
  add("**Existing mechanisms and the MEA question** (Section 8):",
      sprintf("- [Inference] MEA assessment: **%s**. %s", switch(mea$option, none = "no framework (no sectoral compact passes)", existing = "use the existing mechanisms", upgrade = sprintf("upgrade an existing framework (%s)", mea$host_mechanism), new_mea = "a new MEA-style framework is warranted"),
              if (length(mea$gaps)) paste0("Gaps: ", paste(mea$gaps, collapse = "; "), ".") else ""),
      sprintf("- [Recommendation] %s", switch(mea$option,
        none = "Do not build a framework around this pair now: no sectoral compact passes. Run the joint bets as individual transactions through the existing channels and re-test after the next data run.",
        existing = "Run the compacts through the existing mechanisms; no new umbrella.",
        upgrade = sprintf("Do not sign a new energy MOU. Give %s a sector strategy, reciprocal commitments and a KPI dashboard covering the recommended compacts, reviewed every %d months.", mea$host_mechanism, cfg$mea$review_cycle_months),
        new_mea = "Package the compacts into one multi-year framework with a shared pipeline, KPIs and review.")), "")

  # ---- 1. Current state ----------------------------------------------------------------------------------
  pair_ev <- ev[vapply(strsplit(ev$countries, "\\|"), function(z) all(c(a, b) %in% z), logical(1)), ]
  # Sections 1, 6 and 7 list every pair item, or at most `evidence_list_cap` per list where the pair config sets one (a bloc pair,
  # whose member-state items would otherwise crowd the memo past the page limit)
  s1_lines <- function(ids) {
    if (is.null(pair_cfg$evidence_list_cap)) return(pm_ev_line(ev, ids))
    x <- pm_ev_lines_capped(ev, ids, pair_cfg$evidence_list_cap)
    c(x$lines, if (x$n_more > 0) sprintf("- [Data] %d further item%s in the evidence layer (policy_evidence.csv).", x$n_more, if (x$n_more > 1) "s are" else " is"))
  }
  # Section 1 subheadings say so when they are empty, and remember what they printed (Section 6 does not repeat it)
  s1_ids <- character()
  s1n <- function(ids) { s1_ids <<- c(s1_ids, ids); x <- s1_lines(ids); if (length(x)) x else "- [Data] None recorded in the evidence layer." }
  # items behind an investment vehicle, plus cross-sector projects and financing
  vehicle_ids <- unique(c(unlist(strsplit(mech$evidence_ids[mech$mechanism_type %in% "investment_vehicle"], "\\|")),
                          pair_ev$evidence_id[pair_ev$item_type %in% c("project", "financing") & pair_ev$compact %in% "cross_sector"]))
  ids_of <- function(types, techs = NULL) { x <- pair_ev[pair_ev$item_type %in% types, ]; if (!is.null(techs)) x <- x[x$technology %in% techs | x$compact %in% techs, ]; x$evidence_id }
  ag <- agreements[agreements$iso3 %in% c(a, b), ]
  plur <- sort(unique(ag$agreement[ag$iso3 == b]))
  add("## 1. Current State of the Relationship", "",
      paste0("This section sets out what already exists before anything new is proposed. Facts are from the curated evidence layer (accessed ", ev_vintage, "); items marked partial or unverified rest on secondary sources and should be confirmed before citation."), "",
      "**Alliance and plurilateral architecture**",
      sprintf("- [Data] %s's memberships in OSI's economic-security agreements table: %s.", B, paste(plur, collapse = ", ")),
      {s1_ids <- c(s1_ids, pair_ev$evidence_id[pair_ev$item_type %in% c("plurilateral", "dialogue")]); s1_lines(pair_ev$evidence_id[pair_ev$item_type %in% c("plurilateral", "dialogue")])}, "",
      "**Trade architecture and frictions**",
      sprintf("- [Data] In the OSI energy basket, %s imported %s from %s and %s imported %s from %s (bilateral flows 2024, summed over the technology x stage cells).",
              A, pm_usd(sum(d$a_imports_from_b_usd[d$unit_type == "cell"], na.rm = TRUE)), B, B, pm_usd(sum(d$b_imports_from_a_usd[d$unit_type == "cell"], na.rm = TRUE)), A),
      {i1 <- pair_ev$evidence_id[pair_ev$item_type %in% c("agreement") & pair_ev$instrument %in% c("trade_agreement", "tariff")]; i2 <- pair_ev$evidence_id[pair_ev$item_type == "dispute"]
       s1_ids <- c(s1_ids, i1, i2); c(s1_lines(i1), s1_lines(i2))}, "",
      "**Industrial and energy agreements**",
      s1n(pair_ev$evidence_id[pair_ev$item_type %in% c("framework", "institution") | (pair_ev$item_type == "agreement" & !pair_ev$instrument %in% c("trade_agreement", "tariff")) |
                                           (pair_ev$item_type == "agreement" & pair_ev$instrument == "trade_agreement" & pair_ev$technology != "cross_sector")]), "",
      "**Investment vehicle, project pipeline and financing**",
      s1n(pair_ev$evidence_id[pair_ev$evidence_id %in% vehicle_ids & pair_ev$item_type %in% c("project", "financing", "corporate")]), "",
      "**Corporate relationships in the recommended compacts**",
      s1n(pair_ev$evidence_id[pair_ev$item_type %in% c("corporate", "project", "financing") & !pair_ev$evidence_id %in% vehicle_ids &
                                           pair_ev$compact %in% cc$strategic_compact_id[cc$recommended]]), "",
      "- [Data] Unverified items are left out of this section; they stay in the evidence register (`evidence_register.csv`) and the evidence layer.", "",
      {ch <- mech[mech$status %in% PM_ACTIVE_MECH & (mech$has_pipeline %in% c("TRUE", "partial") | mech$has_finance %in% c("TRUE", "partial")), , drop = FALSE]
       feat <- function(r) paste(c(if (r$has_pipeline %in% c("TRUE", "partial")) "a project pipeline", if (r$has_finance %in% c("TRUE", "partial")) "finance"), collapse = " and ")
       if (nrow(ch)) sprintf("- [Inference] Working channels today: %s.%s", paste(vapply(seq_len(nrow(ch)), function(i) sprintf("%s (%s)", ch$name[i], feat(ch[i, ])), ""), collapse = "; "),
                             if (length(mea$gaps)) paste0(" What the relationship lacks: ", paste(mea$gaps, collapse = "; "), ".") else "") else
         "- [Inference] The evidence layer records no signed bilateral mechanism with a project pipeline or finance; compacts would start from dialogue, not from an existing vehicle."}, "")

  # ---- 2. Profiles ---------------------------------------------------------------------------------------
  cells <- d[d$unit_type == "cell", ]
  code <- function(p, n) paste0(substr(ifelse(is.na(p), "-", c(strong = "S", moderate = "M", weak = "W", not_measured = "-")[p]), 1, 1),
                                "/", ifelse(is.na(n), "-", c(high = "H", low = "L", not_measured = "-", demand = "D")[n]))
  stages <- c("Extraction", "Refining", "Components", "Assembly", "Deployment", "Recovery")
  mat <- do.call(rbind, lapply(sort(unique(cells$tech)), function(t) {
    x <- cells[cells$tech == t, ]
    v <- vapply(stages, function(s) { r <- x[x$stage == s, ]; if (!nrow(r)) "" else sprintf("%s · %s", code(r$position_band_a, r$need_band_a), code(r$position_band_b, r$need_band_b)) }, character(1))
    data.frame(Technology = t, t(v), stringsAsFactors = FALSE, check.names = FALSE)
  }))
  add("## 2. What Each Country Is Good At — and What It Needs", "",
      sprintf("Cell codes: position / need for **%s · %s**. Position S strong (top quarter of contenders and above the capability floor), M contender, W not a contender; need H high (supply-chain need >= %.2f, or deployment need >= %.2f at Deployment), L low; - not measured. Source: strategic_position_tbl (engine choices are in country_profiles.csv).", A, B, cfg$thresholds$need_high, cfg$thresholds$deployment_need_high), "",
      pm_md_table(mat, names(mat)), "")
  nd <- d[d$unit_type == "node" & (d$position_band_a %in% c("strong", "moderate") | d$position_band_b %in% c("strong", "moderate") | d$need_band_a %in% c("high", "demand") | d$need_band_b %in% c("high", "demand")), ]
  nd <- nd[order(nd$compact, nd$step_order), ]
  ndl_a <- if ("lead_member_a" %in% names(nd)) nd$lead_member_a else rep(NA_character_, nrow(nd))
  ndl_b <- if ("lead_member_b" %in% names(nd)) nd$lead_member_b else rep(NA_character_, nrow(nd))
  nt <- data.frame(Compact = nd$compact, Node = nd$node_label, Stage = nd$stage,
                   A_share = paste0(pm_pct(nd$world_share_a, 1), lm_txt(ndl_a)), A_rca = pm_f2(nd$rca_a), A_need = pm_need_txt(nd$need_band_a, nd$strategic_need_a), A_demand = pm_pct(nd$demand_share_a, 0),
                   B_share = paste0(pm_pct(nd$world_share_b, 1), lm_txt(ndl_b)), B_rca = pm_f2(nd$rca_b), B_need = pm_need_txt(nd$need_band_b, nd$strategic_need_b), B_demand = pm_pct(nd$demand_share_b, 0),
                   AIB = nd$aib_class, Coercive = ifelse(is.na(nd$coercive_top_iso3) | !nzchar(ifelse(is.na(nd$coercive_top_iso3), "", nd$coercive_top_iso3)), "-",
                                                         sprintf("%s %s", nd$coercive_top_iso3, pm_pct(nd$coercive_world_share, 0))), stringsAsFactors = FALSE)
  add(sprintf("**Electro-industrial nodes where either country has a position or a need** (AIB division of labour, 2024 trade; share = world export or production share; need is the node's technology x stage need, inherited, so a proxy; demand = share of allied demand). %d of %d nodes:", nrow(nt), sum(d$unit_type == "node")), "",
      pm_md_table(nt, names(nt), c("Compact", "Node", "Stage", paste(A, "share"), paste(A, "RCA"), paste(A, "need"), paste(A, "demand"), paste(B, "share"), paste(B, "RCA"), paste(B, "need"), paste(B, "demand"), "AIB class", "Coercive top supplier")), "")
  if (length(noted)) add(sprintf("- [Data] † %s: %s", sub(" †$", "", d$node_label[match(noted, d$unit_id)]), unlist(node_notes[noted])), "")
  pp <- cells[cells$stage != "Deployment", ]
  top_pp <- function(sfx) { v <- pp[[paste0("policy_priority_", sfx)]]; o <- order(-v); x <- pp[o, ][1:5, ]; paste(sprintf("%s %s (%.2f)", x$tech, tolower(x$stage), v[o][1:5]), collapse = "; ") }
  add(sprintf("- [Data] Revealed policy priority (NIPO / IEA PAMS within-country percentile; policy never enters the classification) is highest for %s in: %s; for %s in: %s.", A, top_pp("a"), B, top_pp("b")),
      sprintf("- [Data] Evidence quality: %d of %d cells have high stage-specific evidence for both countries; %d units are flagged low-evidence.", sum(cells$evidence_quality >= 1, na.rm = TRUE), nrow(cells), sum(d$low_evidence)), "")

  # ---- 3. Complementarity map ----------------------------------------------------------------------------
  cm <- d[d$relationship_state %in% c(PM_ACTIVE_STATES, "direct_competition") & !d$node_grain_covered %in% TRUE, ]
  cm <- cm[order(cm$priority_rank), ]
  cml_a <- if ("lead_member_a" %in% names(cm)) cm$lead_member_a else rep(NA_character_, nrow(cm))
  cml_b <- if ("lead_member_b" %in% names(cm)) cm$lead_member_b else rep(NA_character_, nrow(cm))
  ct <- data.frame(Rank = cm$priority_rank, Tier = cm$priority_label, Technology = ifelse(cm$unit_type == "node", vapply(cm$compact, grp_name, character(1)), cm$tech),
                   Unit = cm$node_label, Stage = cm$stage,
                   A = paste0(pm_pos_txt(cm$position_band_a, cm$world_share_a, cm$unit_type), ifelse(cm$position_band_a %in% c("strong", "moderate"), lm_txt(cml_a), "")),
                   B = paste0(pm_pos_txt(cm$position_band_b, cm$world_share_b, cm$unit_type), ifelse(cm$position_band_b %in% c("strong", "moderate"), lm_txt(cml_b), "")),
                   State = cm$state_label, Case = sprintf("%s; need %s / %s", gsub("_", " ", cm$constraint_type), pm_f2(cm$strategic_need_a), pm_f2(cm$strategic_need_b)),
                   Confidence = pm_band(cm$evidence_quality), stringsAsFactors = FALSE)
  add("## 3. Bilateral Complementarity Map", "",
      sprintf("[Data] State counts over the units in this map%s: %s.", if (n_ctx) sprintf(" (%d cells read at node grain are left out)", n_ctx) else "",
              paste(sprintf("%s %d", pm_state_label(names(st)[st > 0], A, B), st[st > 0]), collapse = "; ")),
      "", "[Inference] Rules (Section 3 of docs/partnership_memos.md): two strong positions are **direct competition**, never complementarity; a supplier must be strong (or a contender the engine names as the other's trusted partner) and the buyer must have high need, or material demand where trusted capacity is short or a chokepoint exists; **capacity-constrained** where the AIB finds allied capacity short of demand; **shared vulnerability** where both need the node, neither supplies it, and a coercive supplier holds at least half of world supply or both import heavily from coercive suppliers.", "",
      pm_md_table(ct, names(ct), c("Rank", "Tier", "Technology", "Unit", "Stage", paste(A, "position"), paste(B, "position"), "Dyadic relationship", "Strategic case", "Confidence")), "")
  # no bilateral case, so low priority for the pair; the trade blind spots are not open-market nodes and are listed in Section 11
  low <- d[d$relationship_state == "low_strategic_case" & d$unit_type == "node" & !d$unit_id %in% names(cfg$trade_blind_spots), ]
  n_cov <- sum(d$node_grain_covered %in% TRUE & d$relationship_state %in% c(PM_ACTIVE_STATES, "direct_competition"))
  add(sprintf("- [Data] Nodes with no bilateral case (low priority for the pair; not necessarily open-market) (%d): %s.", nrow(low), paste(pm_lc(low$node_label), collapse = ", ")),
      if (n_cov) sprintf("- [Inference] %d technology x stage cells whose products are assessed node by node are context only and left out of this map (their cell states are in dyad_complementarity.csv): the node reading is the more specific one.", n_cov) else character(),
      sprintf("- [Data] Deployment cells are demand context, not supply relations: high deployment need in %s.", paste(sprintf("%s (%s)", d$tech[d$relationship_state == "deployment_demand"], gsub(".*need is high in (.*): demand.*", "\\1", d$state_reason[d$relationship_state == "deployment_demand"])), collapse = "; ")), "")

  # ---- 4. Trade ------------------------------------------------------------------------------------------
  tt <- trade_tbl
  q <- function(type) tt[tt$action_type %in% type, ]
  lab_of <- function(ids) paste(unique(pm_lc(d$node_label[match(ids, d$unit_id)])), collapse = ", ")
  exp_of <- function(iso) { z <- unique(d$node_label[sstate(d) & d$supplier %in% iso & d$priority_tier %in% 1:2]); if (length(z)) paste(z, collapse = "; ") else "none at the top two tiers" }
  add("## 4. Trade Agenda", "",
      sprintf("- [Inference] **What %s should export to %s:** %s.", Ar, Br, exp_of(a)),
      sprintf("- [Inference] **What %s should export to %s:** %s.", Br, Ar, exp_of(b)),
      sprintf("- [Inference] **Where tariffs would undermine allied specialisation:** %s.", if (nrow(q("tariff_risk"))) lab_of(q("tariff_risk")$unit_id) else "no node where the buyer's protection priority is in its top third and the partner is the trusted supplier"),
      sprintf("- [Inference] **Procurement, standards and content rules to recognise mutually:** %s.", if (nrow(q(c("procurement_recognition", "mutual_recognition")))) lab_of(q(c("procurement_recognition", "mutual_recognition"))$unit_id) else "none"),
      sprintf("- [Inference] **Where third-country circumvention safeguards are genuinely required:** %s.", if (nrow(q("anti_circumvention"))) paste0(lab_of(q("anti_circumvention")$unit_id), "; elsewhere they would add cost without security") else "none"),
      sprintf("- [Inference] **Where unrestricted global sourcing is acceptable:** %s.", if (nrow(q("open_sourcing"))) lab_of(q("open_sourcing")$unit_id) else "none identified"),
      "", if (nrow(tt)) pm_md_table(transform(tt, unit_label = d$node_label[match(tt$unit_id, d$unit_id)], action_type = gsub("_", " ", tt$action_type)),
                                    c("rec_id", "direction", "unit_label", "action_type", "action"), c("ID", "Direction", "Unit", "Action type", "Action")) else "_No trade action passes the rules._", "")
  ef <- pair_ev[pair_ev$instrument %in% "tariff", , drop = FALSE]
  if (length(pm_ev_line(ev, ef$evidence_id))) add("- [External] The tariff measures in force or in dispute between the two, the baseline any binding of the nodes above works from:", pm_ev_line(ev, ef$evidence_id), "")

  # ---- 5. Investment -------------------------------------------------------------------------------------
  add("## 5. Investment Agenda", "")
  lanes <- list(c(sprintf("%s -> %s", a, b), sprintf("### %s → %s investment (%s capital and firms expanding in %s)", A, B, A, B)),
                c(sprintf("%s -> %s", b, a), sprintf("### %s → %s investment (%s capital and firms expanding in %s)", B, A, B, A)),
                c("joint", "### Joint investment (at home or in third countries)"))
  if (nrow(inv_tbl)) inv_tbl$public_instrument <- gsub("_", " ", inv_tbl$public_instrument)
  for (ln in lanes) {
    x <- if (nrow(inv_tbl)) inv_tbl[inv_tbl$lane == ln[1], ] else inv_tbl
    add(ln[2], "", if (nrow(x)) pm_md_table(x, c("rec_id", "node_label", "capability_owner", "destination", "investment_logic", "demand_case", "private_actors", "public_instrument", "additionality_label", "additionality_rationale", "key_obstacle", "time_horizon"),
                                               c("ID", "Node", "Capital / capability owner", "Destination", "Logic", "Demand case", "Private actors (evidence)", "Public instrument", "Additionality", "Additionality components", "Key obstacle", "Horizon")) else "_No lane passes the rules._", "")
  }
  add("- [Inference] Additionality = mean of three named components: the market failure (chokepoint 1, capacity constraint 0.75, gap or emerging bottleneck 0.5, none 0), one minus an existing commitment in the evidence layer (committed 1, announced 0.5) and one minus a working market (the buyer already takes 30% or more of its imports from the supplier). It is **low** whenever there is no failure or the investment is already committed: public support would then not be additional.", "")

  # ---- 6. Third-country ----------------------------------------------------------------------------------
  add("## 6. Third-Country and Development Cooperation", "")
  if (nrow(third)) {
    words <- function(v) gsub(";", ", ", gsub("_", " ", ifelse(is.na(v), "", v)))
    third_disp <- transform(third, recipient_choice = words(third$recipient_choice), recipient_anchor = words(third$recipient_anchor),
                            a_need = words(third$a_need), b_need = words(third$b_need), tools = words(third$tools))
    add(sprintf("- [Data] From the development-partnership pairs (scripts/93: a donor's need meets a developing economy's credible Catch Up pathway in the same step), %s and %s are both donors at %d recipient steps. Ranked: both donors' own need first, then steps inside a recommended compact.", A, B, nrow(third)),
        sprintf("- [Inference] Roles: %s brings %s; %s brings %s (AIB strategic roles).", A, third$a_contribution[1], B, third$b_contribution[1]), "",
        pm_md_table(third_disp, c("rec_id", "recipient", "technology", "stage", "compact", "recipient_choice", "recipient_anchor", "a_need", "b_need", "tools", "evidence_quality"),
                    c("ID", "Recipient", "Technology", "Stage", "Compact", "Recipient choice", "Recipient anchor", paste(A, "interest"), paste(B, "interest"), "Tools", "Evidence")), "")
  } else add("- [Data] No recipient step has both countries as donors in the development-partnership pairs (scripts/93).", "")
  # external items on third-country work: the pair plus a third country that is a recipient above, or a claim about
  # third markets or development finance; nothing already printed in Section 1
  third_re <- "third[- ](market|countr)|development finance|\\bODA\\b|official development|blended finance"
  x6 <- pair_ev[vapply(strsplit(pair_ev$countries, "\\|"), function(z) length(z) > 2 && any(z %in% third$recipient_iso3), logical(1)) |
                  grepl(third_re, pair_ev$claim, ignore.case = TRUE) | pair_ev$item_type %in% "development", , drop = FALSE]
  x6 <- x6[!x6$evidence_id %in% s1_ids, , drop = FALSE]
  if (nrow(x6)) add("- [External] Third-country items in the evidence layer:", s1_lines(x6$evidence_id), "")

  # ---- 7. Compacts ---------------------------------------------------------------------------------------
  node_lab <- function(id) { v <- d$node_label[match(id, d$unit_id)]; ifelse(is.na(v), id, pm_lc(v)) }
  role_txt <- function(role, lead) if (is.na(role) || !nzchar(role)) "holds no compact role" else if (is.na(lead) || !nzchar(lead)) role else sprintf("%s (lead node %s)", role, lead)
  sel <- cc[cc$recommended, ]
  add("## 7. Recommended Sectoral Compacts", "",
      sprintf("[Inference] %d compacts pass (rule: at least one joint bet, at least two active nodes and both countries holding an AIB compact role; or, labelled **evidence-led**, an existing bilateral pipeline or at least %d bilateral project items where OSI measures a need but cannot see the partner's capability). The hypothesis test for every AIB compact:", nrow(sel), cfg$evidence_led_min_items), "",
      pm_md_table(cc, c("compact_rank", "strategic_compact_name", "compact_fit", "n_joint_bets", "n_coordinate", "n_manage_competition", "role_a", "role_b", "mechanisms", "n_evidence_items", "recommended"),
                  c("Rank", "Compact", "Verdict", "Joint bets", "Coordinate", "Manage competition", paste(A, "role"), paste(B, "role"), "Bilateral mechanisms", "Evidence items", "Recommended")), "")
  for (i in seq_len(nrow(sel))) {
    s <- sel[i, ]; cmid <- s$strategic_compact_id
    x <- d[d$unit_type == "node" & d$compact %in% cmid, ]; act <- x[x$relationship_state %in% PM_ACTIVE_STATES, ]; act <- act[order(act$priority_rank), ]
    meta <- compacts[compacts$strategic_compact_id == cmid, ]
    ar <- arch[arch$strategic_compact_id == cmid, ]
    third_h <- unique(unlist(strsplit(paste(act$aib_third_hosts, collapse = ";"), ";"))); third_h <- third_h[nzchar(third_h)]
    dl <- deals[deals$compact %in% cmid, ]
    add(sprintf("### %d. %s%s", i, s$strategic_compact_name, if (s$compact_fit == "evidence-led candidate") " (evidence-led)" else ""), "")
    if (s$compact_fit == "evidence-led candidate") {
      needx <- x[x$need_band_a %in% c("high", "demand") | x$need_band_b %in% c("high", "demand"), ]
      add(if (!nrow(act)) sprintf("- [Inference] **Basis: external evidence.** OSI trade data show no bilateral complementarity at this compact's nodes (%s world share: %s); the case rests on the bilateral pipeline and corporate evidence listed at the end of this compact.",
                                  Br, paste(sprintf("%s %s", pm_lc(x$node_label), pm_pct(x$world_share_b, 1)), collapse = ", "))
          else sprintf("- [Inference] **Basis: external evidence.** OSI trade data find coordinate-tier complementarities here (%s) but no joint bet; the recommendation rests on them plus the bilateral pipeline and corporate evidence listed at the end of this compact.",
                       paste(utils::head(pm_lc(act$node_label), 5), collapse = ", ")),
          sprintf("- [Data] Need that OSI does measure in the compact: %s.", if (nrow(needx)) paste(sprintf("%s (%s %s, %s of allied demand; %s %s)", pm_lc(needx$node_label), A, pm_need_txt(needx$need_band_a, needx$strategic_need_a), pm_pct(needx$demand_share_a, 0), B, pm_need_txt(needx$need_band_b, needx$strategic_need_b)), collapse = "; ") else "none at node level"))
    }
    act_c <- act[!act$constraint_type %in% "no_material_intervention", , drop = FALSE]
    add("**Strategic objective**",
        sprintf("- [Data] AIB mission: %s.", if (nrow(meta)) mission_txt(meta$mission_statement[1]) else "n/a"),
        if (nrow(act_c)) sprintf("- [Recommendation] Change the outcome at %s: %s.", paste(pm_lc(act_c$node_label[1:min(3, nrow(act_c))]), collapse = ", "), paste(unique(gsub("_", " ", act_c$constraint_type[1:min(3, nrow(act_c))])), collapse = "; ")) else
          sprintf("- [Recommendation] Use %s to tie the announced projects to the nodes where OSI measures need, and verify the partner capability that trade data cannot see (ownership abroad, domestic sales, heavy components) before any public finance is added.", if (nzchar(s$mechanisms)) gsub(";", ", ", s$mechanisms) else "the existing bilateral channels"),
        "", "**Why this pair?**",
        if (nrow(act)) sprintf("- [Inference] %s", paste(sprintf("%s: %s (%s).", act$node_label, act$state_label, act$state_reason), collapse = " ")) else "- [Inference] No OSI-observed complementarity; see the evidence below.",
        sprintf("- [Data] AIB compact roles: %s %s; %s %s.", A, role_txt(s$role_a, node_lab(s$lead_node_a)), B, role_txt(s$role_b, node_lab(s$lead_node_b))),
        "", "**Supply-chain architecture**", "",
        pm_md_table(transform(ar, unit = ifelse(is.na(ar$unit), "-", d$node_label[match(ar$unit, d$unit_id)]),
                              relationship_state = ifelse(is.na(ar$relationship_state), ifelse(ar$treatment %in% "see the node rows", "context only", "-"),
                                                          pm_state_label(ar$relationship_state, A, B)),
                              position_a = gsub("_", " ", ar$position_a), position_b = gsub("_", " ", ar$position_b),
                              main_instrument = gsub("_", " ", ar$main_instrument)),
                    c("stage", "unit", "basis", "position_a", "position_b", "relationship_state", "treatment", "main_instrument"),
                    c("Stage", "Unit", "Basis", paste(A, "position"), paste(B, "position"), "Desired bilateral arrangement", "Treatment", "Instrument")), "",
        "**Reciprocal bargain**",
        {sa <- act[sstate(act), , drop = FALSE]; sp <- act[act$relationship_state == "complementary_specialization", , drop = FALSE]
         c(sprintf("- %s provides: %s.", A, paste(unique(c(if (any(sa$supplier %in% a)) sprintf("supply of %s", paste(pm_lc(sa$node_label[sa$supplier %in% a]), collapse = ", ")),
                                                        if (any(sp$supplier %in% a)) sprintf("its specialised step in %s", paste(pm_lc(sp$node_label[sp$supplier %in% a]), collapse = ", ")),
                                                        if (any(sa$buyer %in% a)) sprintf("long-term demand and offtake for %s", paste(pm_lc(sa$node_label[sa$buyer %in% a]), collapse = ", ")),
                                                        "procurement recognition of the partner as trusted supply",
                                                        if (length(inst_of(a, "finance", cmid))) sprintf("finance for the compact's nodes (%s)", inst_txt(a, "finance", cm = cmid)))), collapse = "; ")),
           sprintf("- %s provides: %s.", B, paste(unique(c(if (any(sa$supplier %in% b)) sprintf("capacity and technology in %s", paste(pm_lc(sa$node_label[sa$supplier %in% b]), collapse = ", ")),
                                                        if (any(sp$supplier %in% b)) sprintf("its specialised step in %s", paste(pm_lc(sp$node_label[sp$supplier %in% b]), collapse = ", ")),
                                                        if (any(sa$buyer %in% b)) sprintf("long-term demand for %s", paste(pm_lc(sa$node_label[sa$buyer %in% b]), collapse = ", ")),
                                                        "procurement recognition of the partner as trusted supply",
                                                        if (length(inst_of(b, "finance", cmid))) sprintf("finance for capacity in the partner market (%s)", inst_txt(b, "finance", cm = cmid)))), collapse = "; ")))},
        sprintf("- Jointly: %s.", if (any(act$relationship_state == "shared_vulnerability")) sprintf("pooled offtake and finance for non-coercive %s", paste(pm_lc(act$node_label[act$relationship_state == "shared_vulnerability"]), collapse = ", ")) else "common specifications and qualification"),
        sprintf("- Third-country partners needed: %s.", if (length(third_h)) paste(third_h, collapse = ", ") else "none identified by the AIB host model"),
        {bp <- x[!is.na(x$largest_trusted_supplier) & !x$largest_trusted_supplier %in% c(a, b) & x$aib_class %in% c("BUILD", "COORDINATE") &
                   !(x$position_band_a == "strong" | x$position_band_b == "strong"), ]
         if (nrow(bp)) sprintf("- [Data] Better placed than this pair (largest trusted supplier once China is removed, AIB): %s. The bilateral compact should not try to replace them there.",
                               paste(sprintf("%s at %s", bp$largest_trusted_supplier, pm_lc(bp$node_label)), collapse = "; ")) else character()},
        "", "**Policy instruments (minimum necessary)**",
        if (nrow(act[!is.na(act$main_instrument), ])) sprintf("- [Recommendation] %s", paste(unique(sprintf("%s for %s", gsub("_", " ", act$main_instrument[!is.na(act$main_instrument)]), pm_lc(act$node_label[!is.na(act$main_instrument)]))), collapse = "; ")) else
          sprintf("- [Recommendation] Run it through the existing mechanism (%s); no new instrument.", if (nzchar(s$mechanisms)) gsub(";", ", ", s$mechanisms) else "the bilateral channels in Section 1"),
        "", "**Priority transactions**",
        if (nrow(dl)) sprintf("- [Recommendation] %s (%s).", dl$deal, dl$rec_id) else "- See Section 9; no OSI-ranked deal in this compact.",
        "", "**Success by 2030**",
        if (nrow(act)) {
          shr <- ifelse(act$supplier %in% a, act$b_imports_from_a_share, act$a_imports_from_b_share)
          sprintf("- %s: %s%s",
                  act$node_label,
                  ifelse(act$chokepoint, sprintf("coercive share of supply to the two buyers below %s (%s now holds %s of world supply)", pm_pct(cfg$thresholds$chokepoint_share), act$coercive_top_iso3, pm_pct(act$coercive_world_share)),
                         ifelse(!is.na(act$residual_gap), sprintf("allied residual gap under the China shock closed (now %s of allied demand)", pm_pct(act$residual_gap)), "trusted capacity added and contracted")),
                  # the import-share clause only for a supply relation with a measured bilateral share
                  ifelse(is.na(act$supplier) | !sstate(act) | is.na(shr), ".", sprintf("; %s's share of %s's imports up from %s.", nm(act$supplier), nm(act$buyer), pm_pct(shr, 0))))
        } else "- Projects in the pipeline reach final investment decision with partner-made equipment in the bill of materials.",
        if (any(act$aib_class %in% "BUILD")) sprintf("- The AIB node class of %s moves from BUILD to COORDINATE or LOW INTERVENTION on the next run.", paste(pm_lc(act$node_label[act$aib_class %in% "BUILD"]), collapse = ", ")) else character(),
        "", "**Failure / exit conditions**",
        "- No signed offtake or financing within 24 months of launch: drop the node from the compact.",
        {lo <- act$aib_class %in% "LOW INTERVENTION"
         c(if (any(!lo)) "- The coercive share of world supply falls below the chokepoint line, or a node's AIB class turns LOW INTERVENTION: move that node to open-market treatment." else
             "- The coercive share of world supply falls below the chokepoint line: move the node to open-market treatment.",
           if (any(lo)) sprintf("- %s already sit%s in the AIB's LOW INTERVENTION class: public support there rests on the chokepoint or capacity case above alone, and ends when that case does.",
                                ucf(paste(pm_lc(act$node_label[lo]), collapse = ", ")), if (sum(lo) == 1) "s" else "") else character())},
        "- Projects proceed on commercial terms without public support: stop the support (it is not additional).", "")
    eids <- unique(unlist(strsplit(paste(x$evidence_id_list, collapse = ";"), ";")))
    eids <- c(eids, ev$evidence_id[ev$compact %in% cmid & vapply(strsplit(ev$countries, "\\|"), function(z) all(c(a, b) %in% z), logical(1))])
    if (length(unique(eids[nzchar(eids)]))) add("**Evidence (external)**", s1_lines(unique(eids)), "")
  }

  # ---- 8. MEA --------------------------------------------------------------------------------------------
  hm <- mech[mech$mechanism_id %in% mea$host_mechanism, ]
  add("## 8. Master Energy Agreement Assessment", "",
      sprintf("- [Inference] Rule: **existing** if every recommended compact is covered by a mechanism with both a pipeline and finance and a cross-sector mechanism has KPIs and a review cycle; **upgrade** if at least %s of compacts are covered by a mechanism with finance or a pipeline, or a cross-sector mechanism with a pipeline exists, or a signed cross-sector framework, investment vehicle, finance line or dialogue exists to host them; **new MEA** otherwise.", pm_pct(cfg$mea$upgrade_min_coverage)),
      sprintf("- [Inference] Result: **%s**; coverage %s of recommended compacts; cross-sector mechanism with KPIs and review: %s.", mea$option, pm_pct(mea$coverage_share), ifelse(mea$cross_sector_with_kpis, "yes", "no")), "",
      pm_md_table(mea$per_compact, names(mea$per_compact), c("Compact", "Any mechanism", "Finance or pipeline", "Pipeline and finance")), "",
      pm_md_table(mech, c("mechanism_id", "name", "status", "scope_compacts", "cross_sector", "has_pipeline", "has_finance", "has_kpis", "has_review", "reciprocal", "sunset"),
                  c("ID", "Mechanism", "Status", "Scope", "Cross-sector", "Pipeline", "Finance", "KPIs", "Review", "Reciprocal", "Sunset")), "")
  if (!mea$option %in% c("existing", "none")) {
    sc <- sel$strategic_compact_name
    add(sprintf("**Recommended: %s**", if (mea$option == "upgrade") sprintf("upgrade %s into the execution framework for the compacts", if (nrow(hm)) hm$name else mea$host_mechanism) else "a new MEA-style framework"),
        sprintf("- **Scope:** %s; no other sectors.", paste(sc, collapse = "; ")),
        {sa <- unique(pm_lc(d$node_label[d$unit_type == "node" & sstate(d) & d$supplier %in% a & d$priority_tier %in% 1:2 & d$compact %in% sel$strategic_compact_id]))
         sb <- unique(pm_lc(d$node_label[d$unit_type == "node" & sstate(d) & d$supplier %in% b & d$priority_tier %in% 1:2 & d$compact %in% sel$strategic_compact_id]))
         lst <- function(v) if (length(v)) paste(utils::head(v, 4), collapse = ", ") else "none inside the recommended compacts"
         sprintf("- **Reciprocal commitments:** %s commits demand certainty (procurement recognition and anchor offtake) and market-access predictability for the nodes %s supplies (%s); %s commits the same for the nodes %s supplies (%s). Each commits public finance for the compact nodes, at home, in the partner or with named third-country hosts.",
                 A, B, lst(sb), B, A, lst(sa))},
        sprintf("- **Compact portfolio:** %s.", paste(sprintf("%s (%s)", sc, sel$compact_fit), collapse = "; ")),
        {scm <- sel$strategic_compact_id
         both <- function(fam) { z <- c(inst_of(a, fam, scm), inst_of(b, fam, scm)); if (length(z)) paste(unique(z), collapse = ", ") else "none listed" }
         listed <- unique(c(inst_of(a, "finance", scm), inst_of(b, "finance", scm), inst_of(a, "demand|security", scm), inst_of(b, "demand|security", scm),
                            inst_of(a, "development", scm), inst_of(b, "development", scm)))
         sprintf("- **Financing lanes:** %s: %s; %s: %s; demand-side tools (offtake, stockpiles, procurement): %s; third-country finance: %s.%s",
                 A, inst_txt(a, "finance", cm = scm), B, inst_txt(b, "finance", cm = scm), both("demand|security"), both("development"),
                 pm_institution_caveats(listed, c(a, b), cfg[["institution_caveats"]]))},
        {oth <- mech$name[!mech$mechanism_id %in% mea$host_mechanism & mech$status %in% PM_ACTIVE_MECH & !mech$mechanism_type %in% c("plurilateral", "trade_agreement", "trade_policy", "dialogue")]
         sprintf("- **Governance:** one bilateral steering line inside %s%s. Projects are selected by a joint committee, not by one side.",
                 if (nrow(hm)) hm$name[1] else "a new joint steering committee", if (length(oth)) sprintf(", with the existing sector mechanisms running their workstreams (%s)", paste(oth, collapse = "; ")) else "")},
        "- **Milestones:** the 12-month milestones of the deal pipeline (Section 9).",
        "- **KPI dashboard:** per compact node, the coercive share of each country's supply, the bilateral import share, offtake signed (volume), capacity at FID and operating, and public money committed vs private.",
        sprintf("- **Review cycle:** every %d months, with the OSI tables re-run on new trade data.", cfg$mea$review_cycle_months),
        sprintf("- **Sunset / exit:** each compact carries the exit conditions in Section 7; %s",
                if (nrow(hm) && !is.na(hm$sunset[1]) && nzchar(hm$sunset[1])) sprintf("the framework expires with %s (%s) unless renewed on evidence.", hm$name[1], hm$sunset[1])
                else if (nrow(hm) && hm$mechanism_type[1] %in% "investment_vehicle") "the framework expires with the investment vehicle unless renewed on evidence."
                else sprintf("%sthe framework is reviewed for renewal at each %d-month review and lapses unless renewed on evidence.", if (nrow(hm)) "the host has no sunset, so " else "", cfg$mea$review_cycle_months)), "")
  }

  # ---- 9. Deals ------------------------------------------------------------------------------------------
  add("## 9. 12–36 Month Deal Pipeline", "",
      "[Inference] Ranked lexicographically on separate fields (importance, then additionality, urgency, tractability, execution speed, value-chain interdependency, evidence quality); urgency is not importance. At most two deals per compact.", "",
      pm_md_table(if (nrow(deals)) transform(deals, constraint_type = gsub("_", " ", deals$constraint_type), instrument = gsub("_", " ", deals$instrument)) else deals,
                  c("rank", "deal", "compact", "stage", "constraint_type", "instrument", "responsible_institutions", "private_actors", "scale", "milestone_12m", "outcome_36m", "importance", "urgency", "additionality", "confidence"),
                  c("Rank", "Deal / action", "Compact", "Stage", "Problem solved", "Instrument", "Responsible institutions", "Private actors (evidence)", "Capital / demand scale", "12m milestone", "36m outcome", "Importance", "Urgency", "Additionality", "Confidence")), "")

  # ---- 10. Not to do -------------------------------------------------------------------------------------
  add("## 10. What Not to Do", "", sprintf("- [Recommendation] **%s** %s", nonp$rec_id, nonp$text), "")

  # ---- 11. Evidence --------------------------------------------------------------------------------------
  used <- unique(unlist(strsplit(paste(c(d$evidence_id_list, deals$evidence_ids, inv_tbl$evidence_ids), collapse = ";"), ";")))
  add("## 11. Evidence Register", "",
      "- [Data] Every recommendation (IDs J, C, T, I, X, D, N, M) has rows in `evidence_register.csv`: the OSI metrics behind it (variable, value for each country, year, source, evidence specificity) and any external items, with URL and access date. Recommendations that rest on external research only carry `basis = external`.",
      sprintf("- [Data] External evidence vintage: accessed %s; %d items (%s).", ev_vintage, nrow(ev), paste(sprintf("%s %d", names(table(ev$verification)), table(ev$verification)), collapse = ", ")),
      "", "**Where the findings are weak or counterintuitive**",
      sprintf("- Joint bets resting on a node need inherited from its cell (a proxy): %s.", paste(jb$node_label[jb$unit_type == "node"], collapse = "; ")),
      sprintf("- Evidence-led compacts (OSI cannot see the partner's capability in trade data): %s.", {z <- cc$strategic_compact_name[cc$compact_fit == "evidence-led candidate"]; if (length(z)) paste(z, collapse = "; ") else "none"}),
      sprintf("- %s has no listed trade position (under 1%% of world supply) at nodes where %s has material demand: %s. Trade data miss capability that is owned abroad or sold at home, so these nodes cannot show complementarity even where corporate evidence suggests it.",
              Br, Ar, {z <- pm_lc(d$node_label[which(d$unit_type == "node" & d$world_share_b < 0.01 & d$need_band_a %in% c("high", "demand"))]); if (length(z)) paste(z, collapse = ", ") else "none"}),
      if (length(noted)) sprintf("- Product-definition caveats (†) at %d node%s: the notes are under the Section 2 node table.", length(noted), if (length(noted) == 1) "" else "s") else character(),
      {cf <- d[which(d$unit_type == "node" & d$relationship_state == "low_strategic_case"), ]
       mf <- pair_ev[pair_ev$item_type == "market_fact" & pair_ev$aib_node %in% cf$node_id & grepl("deficit|shortage|lead time|gap|only|sole", pair_ev$claim, ignore.case = TRUE), ]
       if (nrow(mf)) sprintf("- OSI reads %s as low strategic case, but the evidence layer records a capacity problem the annual trade data cannot see: %s %s Treat it as an emerging bottleneck to re-test, not a settled open-market node.",
                             mf$aib_node, pm_ev_tag(mf), pm_claim_clean(mf$claim)) else character()},
      sprintf("- Low-evidence units among the active states: %s.", { z <- d$node_label[d$low_evidence & d$relationship_state %in% PM_ACTIVE_STATES & !d$node_grain_covered %in% TRUE]; if (length(z)) paste(pm_lc(z), collapse = ", ") else "none" }),
      {bs <- cfg$trade_blind_spots; z <- intersect(names(bs), d$unit_id)
       if (length(z)) sprintf("- Trade data understate concentration at %s: %s", pm_lc(d$node_label[match(z, d$unit_id)]), unlist(bs[z])) else character()},
      if (nrow(jb_off)) sprintf("- Fuel-trade lanes reach tier 1 (%s; buyer: %s): real energy-security lanes, but outside the electro-industrial compacts and with no market failure beyond the supply concentration the engine measures.",
                                paste(unique(pm_lc(jb_off$node_label)), collapse = "; "), paste(unique(ifelse(is.na(jb_off$buyer), "both", nm(jb_off$buyer))), collapse = " and ")) else character(),
      "")
  # the summary boxes of the print document (the briefs' choice boxes)
  tsel <- function(types) { x <- trade_tbl[trade_tbl$action_type %in% types, , drop = FALSE]; unique(pm_lc(d$node_label[match(x$unit_id, d$unit_id)])) }
  box_build <- paste0(paste(sprintf("%s: %s", jt$Sector, jt$Node), collapse = ". "), ".")
  box_trade <- paste(c(
    if (length(tsel(c("procurement_recognition", "mutual_recognition")))) sprintf("Recognise trusted partner supply of %s in procurement and content rules.", paste(utils::head(tsel(c("procurement_recognition", "mutual_recognition")), 3), collapse = "; ")),
    if (length(tsel("anti_circumvention"))) sprintf("Common anti-circumvention rules for %s.", paste(tsel("anti_circumvention"), collapse = " and ")),
    if (length(tsel("tariff_risk"))) sprintf("Keep market access open and predictable for %s (no new tariff on the trusted supplier).", paste(tsel("tariff_risk"), collapse = ", ")),
    if (length(tsel("open_sourcing"))) sprintf("Keep %s open to global sourcing.", paste(utils::head(tsel("open_sourcing"), 3), collapse = "; "))), collapse = " ")
  box_mea <- switch(mea$option,
    none = "No sectoral compact passes the rules, so no new framework: run the joint bets as individual deals through existing channels.",
    existing = "Run the compacts through the existing mechanisms; no new umbrella.",
    upgrade = sprintf("Upgrade %s: sector strategy, reciprocal commitments, a KPI dashboard and an annual review. No new MOU.", if (nrow(mech[mech$mechanism_id %in% mea$host_mechanism, ])) mech$name[mech$mechanism_id %in% mea$host_mechanism][1] else mea$host_mechanism),
    new_mea = "A new multi-year framework with a shared pipeline, KPIs and review is warranted.")
  box_out <- paste(vapply(utils::head(nonp$text, 3), function(t) sub("^(Do not [^:.;]*).*$", "\\1.", t), ""), collapse = " ")
  boxes <- pm_doc_boxes(box_build, box_trade, box_mea, box_out)
  list(markdown = L, boxes = boxes, recommendations = pm_recommendations(jb, cc, trade_tbl, inv_tbl, third, deals, nonp, mea, ev, mech, a, b), joint_bets = jb$unit_id)
}

# Every recommendation in one frame: rec_id, rec_type, unit_id, text, evidence_ids.
pm_recommendations <- function(jb, cc, trade_tbl, inv_tbl, third, deals, nonp, mea, ev, mech, a, b) {
  r <- list()
  pair_ev <- ev[vapply(strsplit(ev$countries, "\\|"), function(z) all(c(a, b) %in% z), logical(1)), , drop = FALSE]
  cc_ev <- function(cm) paste(pair_ev$evidence_id[pair_ev$compact == cm], collapse = ";")
  mech_ev <- function(ids) paste(unique(unlist(strsplit(mech$evidence_ids[mech$mechanism_id %in% ids], "\\|"))), collapse = ";")
  if (nrow(jb)) r$jb <- data.frame(rec_id = sprintf("J%02d", seq_len(nrow(jb))), rec_type = "joint_bet", unit_id = jb$unit_id,
                                   text = sprintf("%s: %s via %s", jb$node_label, jb$state_label, jb$main_instrument), evidence_ids = jb$evidence_id_list, stringsAsFactors = FALSE)
  sel <- cc[cc$recommended, , drop = FALSE]
  if (nrow(sel)) r$cc <- data.frame(rec_id = sprintf("C%02d", seq_len(nrow(sel))), rec_type = "compact", unit_id = sel$lead_node,
                                    text = sprintf("Bilateral compact priority (%s): %s", sel$compact_fit, sel$strategic_compact_name),
                                    evidence_ids = vapply(sel$strategic_compact_id, cc_ev, character(1)), stringsAsFactors = FALSE)
  if (nrow(trade_tbl)) r$tr <- data.frame(rec_id = trade_tbl$rec_id, rec_type = "trade", unit_id = trade_tbl$unit_id, text = trade_tbl$action, evidence_ids = "", stringsAsFactors = FALSE)
  if (nrow(inv_tbl)) r$iv <- data.frame(rec_id = inv_tbl$rec_id, rec_type = "investment", unit_id = inv_tbl$unit_id,
                                        text = sprintf("%s investment lane: %s (%s)", inv_tbl$lane, inv_tbl$node_label, inv_tbl$public_instrument), evidence_ids = inv_tbl$evidence_ids, stringsAsFactors = FALSE)
  if (nrow(third)) r$x <- data.frame(rec_id = third$rec_id, rec_type = "third_country", unit_id = paste(third$technology, third$stage, sep = "|"),
                                     text = sprintf("Joint third-country step: %s %s %s", third$recipient, third$technology, third$stage), evidence_ids = "", stringsAsFactors = FALSE)
  if (nrow(deals)) r$dl <- data.frame(rec_id = deals$rec_id, rec_type = "deal", unit_id = deals$unit_id, text = deals$deal, evidence_ids = deals$evidence_ids, stringsAsFactors = FALSE)
  if (nrow(nonp)) r$np <- data.frame(rec_id = nonp$rec_id, rec_type = "non_priority", unit_id = nonp$unit_id, text = nonp$text,
                                     evidence_ids = ifelse(nonp$kind == "institution", mech_ev(mech$mechanism_id), ""), stringsAsFactors = FALSE)
  r$mea <- data.frame(rec_id = "M01", rec_type = "mea", unit_id = NA_character_, text = sprintf("MEA assessment: %s (%s)", mea$option, mea$host_mechanism),
                      evidence_ids = mech_ev(mech$mechanism_id), stringsAsFactors = FALSE)
  out <- do.call(rbind, r)
  rownames(out) <- NULL
  out
}
