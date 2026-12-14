# US trade interventions mapped to the technologies and stages they reach and to their stated objective (chart 09 of
# the trade-fence explainer). Pure functions: the policy snapshot, a reviewed coverage table, the audit's line table and
# a reviewed objectives table in; long and summary tables out (scripts/trade_fence_explainer/08_build_objective_map.R).
#
# Objectives are the instrument's STATED aim, read from its own text, in three high-level groups that mirror the posture
# lenses (Security ~ Secure, Industrial competitiveness ~ Compete, Affordability & deployment ~ Deploy) plus Other.

TFE_OBJECTIVES <- c("Security", "Industrial competitiveness", "Affordability & deployment", "Other")

# HS6 codes named in free text ("8541.43.0010; 2804.61" -> 854143, 280461).
tfe_hs6_from_text <- function(x) {
  x <- ifelse(is.na(x), "", as.character(x))
  lapply(regmatches(x, gregexpr("[0-9]{4}[.][0-9]{2}", x)), function(v) unique(gsub(".", "", v, fixed = TRUE)))
}

tfe_parse_cells <- function(s) {
  s <- trimws(unlist(strsplit(ifelse(is.na(s), "", s), ";", fixed = TRUE)))
  s <- s[nzchar(s)]
  if (!length(s)) return(data.frame(tech = character(), stage = character()))
  p <- strsplit(s, "|", fixed = TRUE)
  data.frame(tech = trimws(vapply(p, `[`, "", 1)), stage = trimws(vapply(p, `[`, "", 2)), stringsAsFactors = FALSE)
}

# Cells each measure reaches. `coverage`: entry_id (one or more entries per snapshot measure), row_id (the snapshot
# row), coverage_rule (hs | cells | hs_row | all | partner | s232 | s338 | adcvd), cells. `snapshot`: the policy snapshot (row order = row_id). `basket`: tech, stage, hs6 (producing stages).
# `lines`: hs6, iso3, w (2024 imports), s232, adcvd (the audit line table). `s338_hs6`: basket codes in the Canada 338
# basket. `min_share`: for line-tagged rules, the share of the cell's 2024 imports a measure must reach to count.
tfe_intervention_cells <- function(snapshot, coverage, basket, lines, s338_hs6 = character(), min_share = 0.01) {
  basket <- unique(basket[c("tech", "stage", "hs6")])
  all_cells <- unique(basket[c("tech", "stage")])
  lk <- merge(basket, lines[c("hs6", "iso3", "w", "s232", "adcvd")], by = "hs6")
  tot <- stats::aggregate(w ~ tech + stage, data = lk, FUN = sum)
  share_cells <- function(keep, basis) {
    if (!any(keep)) return(NULL)
    a <- stats::aggregate(w ~ tech + stage, data = lk[keep, , drop = FALSE], FUN = sum)
    a$share <- a$w / tot$w[match(paste(a$tech, a$stage), paste(tot$tech, tot$stage))]
    a <- a[a$share >= min_share, , drop = FALSE]
    if (!nrow(a)) return(NULL)
    data.frame(tech = a$tech, stage = a$stage, basis = basis, import_share_2024 = a$share, stringsAsFactors = FALSE)
  }
  hs_cells <- function(codes, basis) {
    h <- basket[basket$hs6 %in% codes, c("tech", "stage")]
    if (!nrow(h)) return(NULL)
    h <- unique(h); h$basis <- basis; h$import_share_2024 <- NA_real_
    h
  }
  one <- function(i) {
    rule <- coverage$coverage_rule[i]; arg <- coverage$cells[i]; rid <- as.integer(coverage$row_id[i]); eid <- as.character(coverage$entry_id[i])
    out <- switch(rule,
      hs = hs_cells(tfe_hs6_from_text(snapshot$affected_hs_codes[rid])[[1]], "HS codes named"),
      cells = { c0 <- tfe_parse_cells(arg); if (nrow(c0)) transform(c0, basis = "reviewed", import_share_2024 = NA_real_) else NULL },
      all = transform(all_cells, basis = "all goods", import_share_2024 = NA_real_),
      partner = share_cells(lk$iso3 %in% trimws(unlist(strsplit(arg, ";"))), paste("imports from", arg)),
      s232 = share_cells(lk$s232 %in% arg, paste("lines tagged", arg)),
      adcvd = share_cells(!is.na(lk$adcvd) & lk$adcvd > 0, "lines with an AD/CVD deposit"),
      s338 = hs_cells(s338_hs6, "Canada 338 basket codes"),
      hs_row = NULL,
      stop("tfe_intervention_cells(): unknown coverage_rule ", rule))
    if (is.null(out) || !nrow(out)) return(NULL)
    out$entry_id <- eid
    out[c("entry_id", "tech", "stage", "basis", "import_share_2024")]
  }
  res <- do.call(rbind, lapply(seq_len(nrow(coverage)), one))
  # an entry that shares another entry's coverage (hs_row: cells names that entry)
  for (i in which(coverage$coverage_rule == "hs_row")) {
    src <- res[res$entry_id == as.character(coverage$cells[i]), , drop = FALSE]
    if (nrow(src)) { src$entry_id <- as.character(coverage$entry_id[i]); res <- rbind(res, src) }
  }
  rownames(res) <- NULL
  res
}

# Technology x objective summary: the instruments (short labels, deduplicated) in force that reach each technology,
# grouped by stated primary objective. `cells_long`: entry_id, tech, stage; `meta`: entry_id, short_label, instrument,
# in_force, primary_objective.
tfe_objective_matrix <- function(cells_long, meta, techs, in_force_values = "yes") {
  m <- merge(cells_long, meta, by = "entry_id")
  m <- m[m$in_force %in% in_force_values, , drop = FALSE]
  grid <- expand.grid(tech = techs, objective = TFE_OBJECTIVES, stringsAsFactors = FALSE)
  grid$n_instruments <- 0L; grid$instruments <- ""; grid$stages <- ""
  for (k in seq_len(nrow(grid))) {
    x <- m[m$tech == grid$tech[k] & m$primary_objective == grid$objective[k], , drop = FALSE]
    if (!nrow(x)) next
    ins <- unique(x$instrument)
    grid$n_instruments[k] <- length(ins)
    grid$instruments[k] <- paste(ins, collapse = "; ")
    grid$stages[k] <- paste(intersect(c("Extraction", "Refining", "Components", "Assembly", "Recovery"), unique(x$stage)), collapse = ", ")
  }
  grid
}
