# Institutional Atlas: analytical views generated from the relational tables (pure).
# Every view is a LONG table: dimension columns + counts + the ids of the programs / authorities / sources behind
# each cell, so any matrix cell can be traced back. Wide count matrices are derived from the long tables only.

IA_DELIVERY_ROLES <- c("administrator", "allocator", "financier", "purchaser", "regulator", "policymaker")

ia_collapse <- function(x) { x <- sort(unique(x[!is.na(x) & nzchar(x)])); if (length(x)) paste(x, collapse = "; ") else NA_character_ }

# Aggregate an edge table (one row per supporting link) into a view.
ia_view <- function(edges, dims, name) {
  if (is.null(edges) || !nrow(edges)) {
    out <- as.data.frame(setNames(replicate(length(dims), character(), simplify = FALSE), dims), stringsAsFactors = FALSE)
    out$n_programs <- integer(); out$program_ids <- character(); out$authority_ids <- character()
    out$source_ids <- character(); out$bases <- character(); out$view <- character()
    return(out)
  }
  for (c in c("program_id", "authority_id", "source_id", "basis")) if (!c %in% names(edges)) edges[[c]] <- NA_character_
  key <- do.call(paste, c(edges[dims], sep = "\u001f"))
  sp <- split(seq_len(nrow(edges)), key)
  rows <- lapply(sp, function(ix) {
    e <- edges[ix, , drop = FALSE]
    d <- e[1, dims, drop = FALSE]
    d$n_programs <- length(unique(stats::na.omit(e$program_id)))
    d$program_ids <- ia_collapse(e$program_id)
    d$authority_ids <- ia_collapse(e$authority_id)
    d$source_ids <- ia_collapse(e$source_id)
    d$bases <- ia_collapse(e$basis)
    d
  })
  out <- do.call(rbind, rows)
  out$view <- name
  rownames(out) <- NULL
  out[do.call(order, out[dims]), ]
}

ia_wide <- function(view, row, col, value = "n_programs") {
  if (!nrow(view)) return(data.frame())
  rs <- sort(unique(view[[row]])); cs <- sort(unique(view[[col]]))
  m <- matrix(0L, length(rs), length(cs), dimnames = list(rs, cs))
  for (i in seq_len(nrow(view))) m[view[[row]][i], view[[col]][i]] <- view[[value]][i]
  data.frame(setNames(list(rs), row), as.data.frame.matrix(m), check.names = FALSE, stringsAsFactors = FALSE)
}

# Build all views. `fiscal` is ia_program_fiscal(); `observed` is ia_observed_cells().
# `by_inst` (optional): ia_ledger_by_institution(), for ledgers that name the body providing the money.
ia_build_views <- function(comp, fiscal, observed, by_inst = NULL) {
  reg <- comp$registries; xw <- comp$xw
  inst <- xw$institution_program_role
  inst_i <- inst[inst$actor_type == "institution", c("actor_id", "program_id", "role", "source_id")]
  names(inst_i)[1] <- "institution_id"
  inst_d <- inst_i[inst_i$role %in% IA_DELIVERY_ROLES, ]
  pi <- xw$program_instrument[c("program_id", "instrument_id", "primacy", "source_id")]
  sect_all <- comp$program_sector_all
  sect_all$observed_amount <- NA_real_
  if (nrow(observed)) {
    obs <- observed[names(observed) %in% names(sect_all)]
    for (c in setdiff(names(sect_all), names(obs))) obs[[c]] <- NA
    obs$observed_amount <- observed$observed_amount
    sect_all <- rbind(sect_all, obs[names(sect_all)])
  }
  sect <- ia_explode_sectors(sect_all, comp$sectors)
  sect$cell <- ifelse(is.na(sect$tech), NA_character_, paste(sect$tech, sect$stage, sep = "|"))
  pa <- xw$program_authority[c("program_id", "authority_id", "source_id")]
  # primary views: formal eligibility and explicit targeting (v0.2); indirect / potential rows have their own matrices
  elig <- sect[sect$basis %in% IA_BASIS_GROUPS$formal_targeting, ]
  obsd <- sect[sect$basis %in% "observed_use", ]

  v <- list()
  e <- merge(inst_d, pi[c("program_id", "instrument_id")], by = "program_id")
  e$basis <- e$role
  v$institution_x_instrument <- ia_view(e, c("institution_id", "instrument_id"), "institution_x_instrument")

  e <- merge(inst_d[c("institution_id", "program_id", "source_id")], elig[c("program_id", "sector", "basis")], by = "program_id")
  v$institution_x_sector <- ia_view(e[!is.na(e$sector), ], c("institution_id", "sector"), "institution_x_sector")

  e <- merge(pi[c("program_id", "instrument_id", "source_id")], elig[c("program_id", "cell", "basis")], by = "program_id")
  v$instrument_x_node <- ia_view(e[!is.na(e$cell), ], c("instrument_id", "cell"), "instrument_x_node")

  e <- merge(merge(inst_d[c("institution_id", "program_id", "source_id")], pi[c("program_id", "instrument_id")], by = "program_id"),
             elig[c("program_id", "sector", "basis")], by = "program_id")
  v$institution_x_instrument_x_sector <- ia_view(e[!is.na(e$sector), ], c("institution_id", "instrument_id", "sector"),
                                                 "institution_x_instrument_x_sector")

  # authority x instrument: statutory permission (registry) and observed program use, kept as separate bases
  a <- reg$authorities
  ae <- do.call(rbind, lapply(seq_len(nrow(a)), function(i) {
    ins <- ia_vals(a$permitted_instruments[i]); if (!length(ins)) return(NULL)
    data.frame(authority_id = a$authority_id[i], instrument_id = ins, basis = "statutory_permission",
               program_id = NA_character_, source_id = ia_vals(a$prov_source_ids[i])[1] %||% NA_character_, stringsAsFactors = FALSE)
  }))
  pe <- merge(pa, pi[c("program_id", "instrument_id")], by = "program_id")
  if (nrow(pe)) pe$basis <- "program_use"
  v$authority_x_instrument <- ia_view(rbind(ae[c("authority_id", "instrument_id", "basis", "program_id", "source_id")],
                                            pe[c("authority_id", "instrument_id", "basis", "program_id", "source_id")]),
                                      c("authority_id", "instrument_id", "basis"), "authority_x_instrument")

  e <- merge(pa, elig[c("program_id", "sector", "basis")], by = "program_id")
  v$authority_x_sector <- ia_view(e[!is.na(e$sector), ], c("authority_id", "sector"), "authority_x_sector")

  e <- inst[c("actor_id", "actor_type", "program_id", "role", "source_id")]
  v$program_x_institution_x_role <- ia_view(e, c("program_id", "actor_id", "actor_type", "role"), "program_x_institution_x_role")

  # program x sector x funding: eligibility rows joined to tracker totals by program (FY2022-FY2025, not summed across measures)
  ft <- if (nrow(fiscal)) {
    f <- fiscal[as.integer(fiscal$fiscal_year) >= 2022 & as.integer(fiscal$fiscal_year) <= 2025, ]
    if (nrow(f)) ia_agg(amount ~ program_id + fiscal_measure + shared, data = f, FUN = sum) else NULL
  } else NULL
  ps <- unique(elig[!is.na(elig$sector), c("program_id", "sector", "basis")])
  if (!is.null(ft) && nrow(ft)) {
    pf <- merge(ps, ft, by = "program_id", all.x = TRUE)
  } else { pf <- ps; pf$fiscal_measure <- NA_character_; pf$amount <- NA_real_; pf$shared <- NA }
  names(pf)[names(pf) == "amount"] <- "program_total_fy2022_2025"
  pf$note <- "Program-level tracker total (not split by sector); never add across measures or across programs flagged shared"
  v$program_x_sector_x_funding <- pf[order(pf$sector, pf$program_id), ]

  # institution x sector x observed investment (tracker money attributed to cells)
  if (nrow(obsd)) {
    # one row per institution and program: an institution holding two of these roles must not count the money twice
    e <- merge(unique(inst_d[inst_d$role %in% c("financier", "administrator", "allocator"), c("institution_id", "program_id")]),
               obsd[c("program_id", "sector", "tech", "stage", "observed_amount", "source_location")], by = "program_id")
    e$measure <- sub(".*\\((.*)\\).*", "\\1", e$source_location)
    if (!is.null(by_inst) && nrow(by_inst) && nrow(observed)) {
      m <- data.frame(program_id = observed$program_id, tech = observed$tech, stage = observed$stage,
                      measure = observed$observed_measure, amount = observed$observed_amount, stringsAsFactors = FALSE)
      b <- by_inst; b$measure <- b$fiscal_measure
      b <- b[paste(b$program_id, b$tech, b$stage, b$measure) %in% paste(m$program_id, m$tech, m$stage, m$measure), ]
      e <- ia_split_by_provider(m, unique(inst_d[inst_d$role %in% c("financier", "administrator", "allocator"), c("institution_id", "program_id")]),
                                b, c("program_id", "tech", "stage", "measure"))
      e <- e[e$institution_id %in% reg$institutions$institution_id, ]
      names(e)[names(e) == "amount"] <- "observed_amount"
      e$sector_id <- NA_character_
      for (i in which(!is.na(comp$sectors$fedspend_techs)))   # ledger labels without a taxonomy cell (other critical minerals)
        e$sector_id[e$tech %in% strsplit(comp$sectors$fedspend_techs[i], ";", fixed = TRUE)[[1]]] <- comp$sectors$sector_id[i]
      e <- ia_explode_sectors(e, comp$sectors)
    }
    if (nrow(e) && any(!is.na(e$sector))) {
      agg <- ia_agg(observed_amount ~ institution_id + sector + measure, data = e[!is.na(e$sector), ], FUN = sum)
      progs <- ia_agg(program_id ~ institution_id + sector + measure, data = e[!is.na(e$sector), ], FUN = ia_collapse)
      if (nrow(agg)) v$institution_x_sector_x_observed <- merge(agg, progs, by = c("institution_id", "sector", "measure"))
      v$institution_x_sector_x_observed$note <- if (is.null(by_inst)) "Tracker obligations FY2018-FY2025 (obligated) or loan face value (loan_principal); a program with several administering institutions appears under each" else
        "Tracker obligations FY2018-FY2025 (obligated) or loan face value (loan_principal); money goes to the body the ledger names, and otherwise appears under each institution that finances, administers or allocates the program (do not add across institutions)"
      if (!is.null(comp$country$observed_view_note)) v$institution_x_sector_x_observed$note <- paste0(v$institution_x_sector_x_observed$note, ". ", comp$country$observed_view_note)
    }
  }
  if (is.null(v$institution_x_sector_x_observed)) v$institution_x_sector_x_observed <- data.frame()

  # ---- congressional views: committee -> authority (formal/interpretation) -> program -> instrument / sector ----
  ac <- xw$authority_committee
  jb <- c("formal_rule", "rule_interpretation", "inferred", if (!identical(comp$country$formal_jurisdiction_source, "authority_committee")) "reported_or_markup")
  ac <- ac[ac$jurisdiction_basis %in% jb, c("authority_id", "committee_id", "jurisdiction_basis")]
  e <- merge(merge(ac, pa[c("program_id", "authority_id")], by = "authority_id"), pi[c("program_id", "instrument_id")], by = "program_id")
  names(e)[names(e) == "jurisdiction_basis"] <- "basis"
  v$committee_x_instrument <- ia_view(e, c("committee_id", "instrument_id"), "committee_x_instrument")
  e <- merge(merge(ac, pa[c("program_id", "authority_id")], by = "authority_id"), elig[c("program_id", "sector")], by = "program_id")
  names(e)[names(e) == "jurisdiction_basis"] <- "basis"
  v$committee_x_sector <- ia_view(e[!is.na(e$sector), ], c("committee_id", "sector"), "committee_x_sector")
  # appropriations route: program -> account -> subcommittees
  pb <- xw$program_budget_account[c("program_id", "account_id", "source_id")]
  acc <- reg$accounts[c("account_id", "house_subcommittee_id", "senate_subcommittee_id")]
  pbs <- merge(pb, acc, by = "account_id")
  ap <- rbind(data.frame(program_id = pbs$program_id, committee_id = pbs$house_subcommittee_id, account_id = pbs$account_id, stringsAsFactors = FALSE),
              data.frame(program_id = pbs$program_id, committee_id = pbs$senate_subcommittee_id, account_id = pbs$account_id, stringsAsFactors = FALSE))
  ap <- ap[!is.na(ap$committee_id), ]
  if (nrow(ap)) {
    ap$basis <- "appropriations_allocation"
    v$appropriations_subcommittee_x_program <- ia_view(ap, c("committee_id", "program_id"), "appropriations_subcommittee_x_program")
  } else v$appropriations_subcommittee_x_program <- data.frame()
  # ---- three sector-coverage matrices, one per basis group (v0.2) ----
  for (g in names(IA_BASIS_GROUPS)) {
    sg <- sect[sect$basis %in% IA_BASIS_GROUPS[[g]], ]
    sg$source_id <- if ("source_id" %in% names(sg)) sg$source_id else NA_character_
    cells <- sg[!is.na(sg$tech) & sg$tech != "All" & !is.na(sg$stage), ]
    v[[paste0("coverage_", g, "_cells")]] <- ia_view(cells, c("tech", "stage"), paste0("coverage_", g, "_cells"))
    e <- merge(inst_d[c("institution_id", "program_id")], sg[!is.na(sg$sector), c("program_id", "sector", "basis", "source_id")], by = "program_id")
    v[[paste0("coverage_", g, "_institution_sector")]] <- ia_view(e, c("institution_id", "sector"), paste0("coverage_", g, "_institution_sector"))
  }
  hz <- sect[sect$basis %in% IA_BASIS_GROUPS$formal_targeting & (sect$tech %in% "All" | sect$coverage_type %in% "horizontal"), ]
  v$horizontal_programs <- if (nrow(hz)) unique(hz[c("program_id", "coverage_type", "conditions")]) else data.frame()
  v
}

# Matrices (wide) from the long views; written next to the long tables.
ia_wide_views <- function(v) {
  list(
    institution_x_instrument = ia_wide(v$institution_x_instrument, "institution_id", "instrument_id"),
    institution_x_sector = ia_wide(v$institution_x_sector, "institution_id", "sector"),
    instrument_x_node = ia_wide(v$instrument_x_node, "instrument_id", "cell"),
    committee_x_instrument = ia_wide(v$committee_x_instrument, "committee_id", "instrument_id"),
    committee_x_sector = ia_wide(v$committee_x_sector, "committee_id", "sector"),
    authority_x_sector = ia_wide(v$authority_x_sector, "authority_id", "sector"),
    coverage_formal_targeting_cells = ia_wide(v$coverage_formal_targeting_cells, "tech", "stage"),
    coverage_observed_cells = ia_wide(v$coverage_observed_cells, "tech", "stage"),
    coverage_indirect_potential_cells = ia_wide(v$coverage_indirect_potential_cells, "tech", "stage")
  )
}

# A deterministic fingerprint of the views (reproducibility test).
ia_views_fingerprint <- function(v) {
  txt <- vapply(sort(names(v)), function(n) {
    d <- v[[n]]; if (!is.data.frame(d) || !nrow(d)) return(paste(n, "empty"))
    d <- d[do.call(order, lapply(d, as.character)), , drop = FALSE]
    paste(n, paste(utils::capture.output(utils::write.csv(d, row.names = FALSE)), collapse = "\n"))
  }, "")
  paste(txt, collapse = "\n")
}
