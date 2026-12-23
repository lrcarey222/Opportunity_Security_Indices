# Chart family 4 (international industrial cooperation): pure data functions, no IO.
#
# The 2026 agreements database extends the NEIS partnership-agreements layer
# (data/reference/partnership_agreements/curated_agreements.csv, config/partnership_agreements.yml) and the
# partnership-evidence tables. Vocabularies below map the NEIS codes onto the spec's instrument list and the
# five-step status ladder; every function takes data frames and returns data frames.

# ---- Vocabularies ------------------------------------------------------------------------------------------------
COOP_STATUS <- c(announced = "Announced", negotiation = "Under negotiation", signed = "Signed or concluded",
                 implementation = "In implementation", operational = "Operational projects / realised finance")
COOP_STATUS_SHORT <- c(announced = "Announced", negotiation = "Negotiating", signed = "Signed / concluded",
                       implementation = "Implementing", operational = "Projects financed or built")

# Spec instrument list (4A) with the NEIS instrument codes that map onto each.
COOP_INSTRUMENTS <- c(trade_market_access = "Trade and market access", strategic_investment = "Strategic investment",
                      public_finance = "Public finance and guarantees", offtake_demand = "Offtake and demand commitments",
                      rd_cooperation = "R&D cooperation", standards_regulatory = "Standards and regulatory alignment",
                      economic_security = "Economic security arrangements", stockpiling = "Stockpiling",
                      infrastructure_project = "Infrastructure and project development",
                      dialogue_coordination = "Dialogue and coordination only")
COOP_NEIS_INSTRUMENT_XWALK <- c(
  trade_preference = "trade_market_access", tariff_reduction = "trade_market_access", market_access = "trade_market_access",
  investment_facilitation = "strategic_investment", fdi_framework = "strategic_investment",
  joint_investment_fund = "strategic_investment", joint_venture = "strategic_investment",
  co_production = "strategic_investment", manufacturing_cooperation = "strategic_investment",
  public_finance = "public_finance", export_credit = "public_finance", development_finance = "public_finance",
  loan_guarantee = "public_finance",
  offtake = "offtake_demand", demand_guarantee = "offtake_demand", price_support = "offtake_demand",
  long_term_supply = "offtake_demand", government_procurement = "offtake_demand",
  critical_mineral_supply = "economic_security", supply_chain_monitoring = "economic_security",
  early_warning = "economic_security", data_sharing = "economic_security",
  rd_cooperation = "rd_cooperation", technology_cooperation = "rd_cooperation", technology_transfer = "rd_cooperation",
  workforce_skills = "rd_cooperation",
  standards_cooperation = "standards_regulatory", regulatory_cooperation = "standards_regulatory",
  mutual_recognition = "standards_regulatory", permitting_coordination = "standards_regulatory",
  strategic_dialogue = "dialogue_coordination", working_group = "dialogue_coordination", other = "dialogue_coordination")

# Six colour groups used on charts (publication legibility); each spec instrument belongs to one.
COOP_INSTR_GROUP <- c(trade_market_access = "trade", strategic_investment = "investment",
                      infrastructure_project = "investment", public_finance = "finance", offtake_demand = "offtake",
                      stockpiling = "offtake", economic_security = "security", standards_regulatory = "security",
                      rd_cooperation = "dialogue", dialogue_coordination = "dialogue")
COOP_INSTR_GROUP_LABEL <- c(trade = "Trade and market access", investment = "Strategic investment and projects",
                            finance = "Public finance", offtake = "Offtake, price floors, stockpiles",
                            security = "Economic security and rules", dialogue = "R&D and dialogue")
# YIR_COL role for each instrument group (resolved per ground at draw time).
COOP_INSTR_GROUP_ROLE <- c(trade = "blue", investment = "accent", finance = "green", offtake = "rose",
                           security = "teal", dialogue = "other")

COOP_CLASS <- c(conventional_fta = "Conventional FTAs", managed_trade = "Managed-trade and tariff deals",
                critical_minerals = "Critical-minerals agreements", strategic_investment = "Strategic investment arrangements",
                sector_compact = "Sector compacts (nuclear, batteries, ships)",
                public_finance_offtake = "Public finance and offtake", economic_security = "Economic-security partnerships")

COOP_FORMS <- c("bilateral", "plurilateral", "unilateral", "national_programme")
COOP_STAGES <- c("Extraction", "Refining", "Components", "Assembly", "Deployment", "Recovery", "cross_stage")

# NEIS sector codes -> technology groups used for 4C/4D.
COOP_TECH_GROUP <- c(critical_minerals = "Critical minerals", nuclear = "Nuclear", batteries = "Batteries and EVs",
                     evs = "Batteries and EVs", grid_equipment = "Grid", transformers = "Grid", transmission = "Grid",
                     power_electronics = "Grid", semiconductors = "Chips and AI", data_centers = "Chips and AI",
                     fossil_fuels = "Oil, gas and coal", solar = "Other clean energy", wind = "Other clean energy",
                     hydrogen = "Other clean energy", geothermal = "Other clean energy",
                     general_clean_energy = "Other clean energy", ccs = "Other clean energy",
                     industrial_heat = "Other clean energy", steel = "Economy-wide and other industry",
                     aluminum = "Economy-wide and other industry", cement = "Economy-wide and other industry",
                     general_industrial = "Economy-wide and other industry", trade = "Economy-wide and other industry",
                     science_rd = "Economy-wide and other industry")
COOP_FINANCE_STAGES <- c(headline = "Headline pledge", allocated = "Projects selected or earmarked",
                         committed = "Finance signed or approved", disbursed = "Disbursed")

# Bloc and non-ISO participant codes allowed alongside ISO3 country codes.
COOP_BLOCS <- c(EU = "European Union", AFR53 = "53 African countries (China zero-tariff)")

# ---- Helpers -------------------------------------------------------------------------------------------------------
coop_split <- function(x) { x <- as.character(x); x[is.na(x)] <- ""; lapply(strsplit(x, "|", fixed = TRUE), function(v) trimws(v[nzchar(trimws(v))])) }
coop_join <- function(v) paste(unique(v[!is.na(v) & nzchar(v)]), collapse = "|")
coop_blank <- function(x) is.na(x) | !nzchar(trimws(as.character(x)))
coop_status_rank <- function(s) match(s, names(COOP_STATUS))

# Map NEIS curated instrument codes to spec categories.
coop_map_neis_instruments <- function(codes) {
  out <- unname(COOP_NEIS_INSTRUMENT_XWALK[codes]); out[is.na(out)] <- "dialogue_coordination"; unique(out)
}

# Fill blank technology / stage / instrument / source fields of records that cite a NEIS curated row, and
# recode the NEIS EU party code (EUU) to the YIR aggregate code (EU).
coop_fill_from_neis <- function(rec, curated) {
  cur <- curated; rownames(cur) <- cur$curated_id
  rec$instruments_basis <- ifelse(coop_blank(rec$instruments), NA_character_, "yir_coded")
  for (i in seq_len(nrow(rec))) {
    refs <- coop_split(rec$neis_ref[i])[[1]]
    cid <- refs[refs %in% cur$curated_id][1]
    if (is.na(cid)) next
    cr <- cur[cid, ]
    if (coop_blank(rec$technologies[i])) rec$technologies[i] <- cr$sectors
    if (coop_blank(rec$stages[i])) rec$stages[i] <- cr$supply_chain_segments
    neis_ins <- coop_split(cr$instruments)[[1]]
    if (length(neis_ins)) {
      mapped <- coop_map_neis_instruments(neis_ins)
      rec$instruments[i] <- coop_join(c(coop_split(rec$instruments[i])[[1]], mapped))
      rec$instruments_basis[i] <- if (is.na(rec$instruments_basis[i])) "neis_curated_crosswalk" else "neis_curated_crosswalk+yir_coded"
    }
    if (coop_blank(rec$source_url[i])) rec$source_url[i] <- cr$source_url
    if (coop_blank(rec$source_publisher[i])) rec$source_publisher[i] <- cr$publisher
    if (coop_blank(rec$source_type[i])) rec$source_type[i] <- "primary_gov"
    if (coop_blank(rec$verified_on[i])) rec$verified_on[i] <- cr$last_verified
  }
  # Still no instrument coded (NEIS text not read): fall back to the primary instrument alone.
  miss <- coop_blank(rec$instruments)
  rec$instruments[miss] <- rec$primary_instrument[miss]
  rec$instruments_basis[miss] <- "primary_only"
  # The primary instrument (YIR coding) is always one of the record's instruments.
  rec$instruments <- mapply(function(a, b) coop_join(c(b, coop_split(a)[[1]])), rec$instruments, rec$primary_instrument, USE.NAMES = FALSE)
  rec$technologies[coop_blank(rec$technologies)] <- "critical_minerals"
  rec$stages[coop_blank(rec$stages)] <- "cross_stage"
  rec$participants <- gsub("(^|\\|)EUU(\\||$)", "\\1EU\\2", rec$participants)
  rec$n_participants <- lengths(coop_split(rec$participants))
  rec$year_2026 <- coop_is_2026(rec)
  rec
}

# A record belongs to the 2026 database when one of its dates falls in 2026 or its 2026 event is recorded.
coop_is_2026 <- function(rec) {
  d <- cbind(rec$announce_date, rec$sign_date, rec$effective_date)
  any26 <- apply(d, 1, function(v) any(substr(v[!is.na(v)], 1, 4) == "2026"))
  any26 | !coop_blank(rec$event_2026)
}

# ---- Validation ----------------------------------------------------------------------------------------------------
# Returns a character vector of problems (empty when the database is valid).
coop_validate <- function(rec, valid_iso3, finance = NULL, delivery = NULL) {
  p <- character()
  if (anyDuplicated(rec$agreement_id)) p <- c(p, paste("duplicate ids:", paste(rec$agreement_id[duplicated(rec$agreement_id)], collapse = ", ")))
  codes <- unique(unlist(coop_split(rec$participants)))
  bad <- setdiff(codes, c(valid_iso3, names(COOP_BLOCS)))
  if (length(bad)) p <- c(p, paste("invalid participant codes:", paste(bad, collapse = ", ")))
  if (any(!rec$status %in% names(COOP_STATUS))) p <- c(p, "status outside vocabulary")
  if (any(!rec$arrangement_class %in% names(COOP_CLASS))) p <- c(p, "class outside vocabulary")
  if (any(!rec$form %in% COOP_FORMS)) p <- c(p, "form outside vocabulary")
  ins <- unique(unlist(coop_split(rec$instruments)))
  if (length(setdiff(ins, names(COOP_INSTRUMENTS)))) p <- c(p, paste("instrument outside vocabulary:", paste(setdiff(ins, names(COOP_INSTRUMENTS)), collapse = ", ")))
  if (any(!rec$primary_instrument %in% names(COOP_INSTRUMENTS))) p <- c(p, "primary instrument outside vocabulary")
  inprim <- mapply(function(a, b) a %in% b, rec$primary_instrument, coop_split(rec$instruments))
  if (!all(inprim)) p <- c(p, paste("primary instrument not among instruments:", paste(rec$agreement_id[!inprim], collapse = ", ")))
  st <- unique(unlist(coop_split(rec$stages)))
  if (length(setdiff(st, COOP_STAGES))) p <- c(p, paste("stage outside six-stage taxonomy:", paste(setdiff(st, COOP_STAGES), collapse = ", ")))
  tech <- unique(unlist(coop_split(rec$technologies)))
  if (length(setdiff(tech, names(COOP_TECH_GROUP)))) p <- c(p, paste("technology outside NEIS sectors:", paste(setdiff(tech, names(COOP_TECH_GROUP)), collapse = ", ")))
  for (dc in c("announce_date", "sign_date", "effective_date")) {
    v <- rec[[dc]]; v <- v[!coop_blank(v)]
    if (length(v) && any(is.na(as.Date(v, optional = TRUE)))) p <- c(p, paste("unparseable", dc))
  }
  if (any(coop_blank(rec$source_url))) p <- c(p, paste("missing source:", paste(rec$agreement_id[coop_blank(rec$source_url)], collapse = ", ")))
  if (any(!rec$year_2026)) p <- c(p, paste("not a 2026 record:", paste(rec$agreement_id[!rec$year_2026], collapse = ", ")))
  frm <- ifelse(rec$n_participants == 2 & rec$form == "plurilateral", "bad", "ok")
  if (any(frm == "bad")) p <- c(p, "plurilateral with two participants")
  if (any(rec$form == "bilateral" & rec$n_participants != 2)) p <- c(p, "bilateral without exactly two participants")
  if (!is.null(finance)) {
    if (any(!finance$agreement_id %in% rec$agreement_id)) p <- c(p, "finance rows for unknown agreements")
    if (any(!finance$stage %in% names(COOP_FINANCE_STAGES))) p <- c(p, "finance stage outside vocabulary")
    if (any(abs(finance$amount * finance$fx_usd_per_unit - finance$amount_usd) > 1e6)) p <- c(p, "finance USD conversion mismatch")
    nest <- finance$nested_in[!coop_blank(finance$nested_in)]
    if (any(!nest %in% rec$agreement_id)) p <- c(p, "nested_in points to unknown agreement")
    if (anyDuplicated(finance[, c("agreement_id", "stage", "kind")])) p <- c(p, "duplicate finance stage rows")
  }
  if (!is.null(delivery)) {
    if (any(!delivery$agreement_id %in% rec$agreement_id)) p <- c(p, "delivery rows for unknown agreements")
    if (anyDuplicated(delivery$delivery_id)) p <- c(p, "duplicate delivery ids")
  }
  p
}

# ---- Long tables ---------------------------------------------------------------------------------------------------
coop_long <- function(rec, col, name) {
  v <- coop_split(rec[[col]])
  out <- data.frame(agreement_id = rep(rec$agreement_id, lengths(v)), value = as.character(unlist(v)), stringsAsFactors = FALSE)
  names(out)[2] <- name
  out
}
coop_participants_long <- function(rec, institutions = TRUE) {
  pl <- coop_long(rec, "participants", "participant")
  pl$participant_type <- ifelse(pl$participant %in% names(COOP_BLOCS), "bloc", "country")
  pl$form <- rec$form[match(pl$agreement_id, rec$agreement_id)]
  pl$status <- rec$status[match(pl$agreement_id, rec$agreement_id)]
  if (!institutions) return(pl)
  il <- coop_long(rec, "institutions", "participant")
  il$participant_type <- "institution"; il$form <- rec$form[match(il$agreement_id, rec$agreement_id)]
  il$status <- rec$status[match(il$agreement_id, rec$agreement_id)]
  rbind(pl, il)
}
coop_instruments_long <- function(rec) {
  il <- coop_long(rec, "instruments", "instrument")
  il$instrument_label <- unname(COOP_INSTRUMENTS[il$instrument])
  il$instrument_group <- unname(COOP_INSTR_GROUP[il$instrument])
  il$is_primary <- il$instrument == rec$primary_instrument[match(il$agreement_id, rec$agreement_id)]
  il$status <- rec$status[match(il$agreement_id, rec$agreement_id)]
  il
}
coop_tech_long <- function(rec) {
  tl <- coop_long(rec, "technologies", "technology")
  tl$tech_group <- unname(COOP_TECH_GROUP[tl$technology])
  unique(tl[, c("agreement_id", "tech_group")])
}

# ---- Finance totals (no double counting) ---------------------------------------------------------------------------
# Sums one stage across agreements, never across stages, and drops rows nested inside another agreement's headline.
coop_finance_totals <- function(fin, kind = "investment_finance") {
  f <- fin[fin$kind == kind & coop_blank(fin$nested_in), ]
  agg <- stats::aggregate(amount_usd ~ stage, f, sum)
  agg$n_agreements <- as.integer(table(f$stage)[agg$stage])
  agg$stage <- factor(agg$stage, names(COOP_FINANCE_STAGES)); agg[order(agg$stage), ]
}

# ---- Network building ----------------------------------------------------------------------------------------------
# International records only (a national programme has no counterpart).
coop_international <- function(rec) rec[rec$form != "national_programme" & rec$n_participants >= 2, ]

# Bilateral relationship edges: one row per country pair x instrument group, width = agreements on that pair.
coop_pair_edges <- function(rec) {
  b <- coop_international(rec); b <- b[b$form == "bilateral", ]
  if (!nrow(b)) return(NULL)
  pp <- coop_split(b$participants)
  a <- vapply(pp, function(v) sort(v)[1], ""); z <- vapply(pp, function(v) sort(v)[2], "")
  d <- data.frame(from = a, to = z, group = unname(COOP_INSTR_GROUP[b$primary_instrument]),
                  status_rank = coop_status_rank(b$status), agreement_id = b$agreement_id, stringsAsFactors = FALSE)
  key <- paste(d$from, d$to, d$group)
  out <- do.call(rbind, lapply(split(d, key), function(g) data.frame(from = g$from[1], to = g$to[1], group = g$group[1],
    n = nrow(g), status = names(COOP_STATUS)[max(g$status_rank)], agreements = paste(g$agreement_id, collapse = "|"),
    stringsAsFactors = FALSE)))
  out$n_pair <- stats::ave(out$n, paste(out$from, out$to), FUN = sum)
  out$k <- stats::ave(seq_len(nrow(out)), paste(out$from, out$to), FUN = seq_along)
  out$m <- stats::ave(seq_len(nrow(out)), paste(out$from, out$to), FUN = length)
  rownames(out) <- NULL; out
}

# Hypergraph spokes: each plurilateral or unilateral record becomes an agreement node linked to its participants.
coop_hyper_edges <- function(rec) {
  p <- coop_international(rec); p <- p[p$form %in% c("plurilateral", "unilateral"), ]
  if (!nrow(p)) return(NULL)
  pp <- coop_split(p$participants)
  data.frame(from = rep(paste0("AG:", p$agreement_id), lengths(pp)), to = unlist(pp),
             group = rep(unname(COOP_INSTR_GROUP[p$primary_instrument]), lengths(pp)),
             status = rep(p$status, lengths(pp)), agreement_id = rep(p$agreement_id, lengths(pp)), stringsAsFactors = FALSE)
}

# Node table: actors (countries, blocs) with manufacturing value added, plus agreement nodes.
coop_nodes <- function(rec, mva = NULL, names_map = NULL) {
  r <- coop_international(rec)
  actors <- sort(unique(unlist(coop_split(r$participants))))
  n <- data.frame(id = actors, type = ifelse(actors %in% names(COOP_BLOCS), "bloc", "country"), stringsAsFactors = FALSE)
  n$label <- if (!is.null(names_map)) ifelse(is.na(names_map[n$id]), n$id, names_map[n$id]) else n$id
  n$mva_usd <- if (!is.null(mva)) mva$mva_usd[match(n$id, mva$iso3)] else NA_real_
  n$mva_year <- if (!is.null(mva)) mva$year[match(n$id, mva$iso3)] else NA_integer_
  pl <- r[r$form %in% c("plurilateral", "unilateral"), ]
  ag <- data.frame(id = if (nrow(pl)) paste0("AG:", pl$agreement_id) else character(), type = rep("agreement", nrow(pl)), label = pl$short_label,
                   mva_usd = rep(NA_real_, nrow(pl)), mva_year = rep(NA_integer_, nrow(pl)), stringsAsFactors = FALSE)
  out <- rbind(n, ag)
  deg <- table(c(unlist(coop_split(r$participants))))
  out$n_agreements <- as.integer(ifelse(out$type == "agreement", NA, deg[out$id]))
  out
}

# Layouts. coords: data frame iso3, lon, lat (geographic). Returns nodes with x, y.
coop_layout <- function(nodes, pair_edges, hyper_edges, type = c("force", "circle", "geo"), coords = NULL, seed = 2026,
                        region = NULL) {
  type <- match.arg(type)
  el <- rbind(if (!is.null(pair_edges)) data.frame(from = pair_edges$from, to = pair_edges$to, w = pair_edges$n),
              if (!is.null(hyper_edges)) data.frame(from = hyper_edges$from, to = hyper_edges$to, w = 1))
  g <- igraph::graph_from_data_frame(el, directed = FALSE, vertices = nodes["id"])
  set.seed(seed)
  if (type == "force") {
    xy <- igraph::layout_with_fr(g, weights = igraph::E(g)$w, niter = 2000)
  } else if (type == "circle") {
    act <- nodes$type != "agreement"
    xy <- matrix(0, nrow(nodes), 2)
    ia <- which(act)[order(if (is.null(region)) 1 else region[nodes$id[act]], nodes$id[act])]
    th <- 2 * pi * (seq_along(ia) - 1) / length(ia)
    xy[ia, ] <- cbind(cos(th), sin(th))
    # Agreement nodes sit inside the ring at the mean position of their members.
    for (i in which(!act)) {
      mem <- hyper_edges$to[hyper_edges$from == nodes$id[i]]
      xy[i, ] <- colMeans(xy[match(mem, nodes$id), , drop = FALSE]) * 0.55
    }
  } else {
    xy <- cbind(coords$lon[match(nodes$id, coords$iso3)], coords$lat[match(nodes$id, coords$iso3)])
    # Agreement nodes: a position given in coords (schematic layouts) wins; otherwise the members' centroid.
    for (i in which(nodes$type == "agreement" & is.na(xy[, 1]))) {
      mem <- hyper_edges$to[hyper_edges$from == nodes$id[i]]
      xy[i, ] <- colMeans(xy[match(mem, nodes$id), , drop = FALSE], na.rm = TRUE)
    }
  }
  nodes$x <- xy[, 1]; nodes$y <- xy[, 2]
  nodes
}

# Segment data for drawing: attaches coordinates to edges and offsets parallel edges of one pair.
coop_edge_segments <- function(nodes, pair_edges, hyper_edges, offset = 0.025) {
  pos <- function(id, col) nodes[[col]][match(id, nodes$id)]
  pe <- NULL
  if (!is.null(pair_edges) && nrow(pair_edges)) {
    pe <- pair_edges
    pe$x <- pos(pe$from, "x"); pe$y <- pos(pe$from, "y"); pe$xend <- pos(pe$to, "x"); pe$yend <- pos(pe$to, "y")
    span <- max(diff(range(nodes$x, na.rm = TRUE)), diff(range(nodes$y, na.rm = TRUE)))
    sh <- (pe$k - (pe$m + 1) / 2) * offset * span
    dx <- pe$xend - pe$x; dy <- pe$yend - pe$y; len <- sqrt(dx^2 + dy^2); len[len == 0] <- 1
    pe$x <- pe$x - dy / len * sh; pe$xend <- pe$xend - dy / len * sh
    pe$y <- pe$y + dx / len * sh; pe$yend <- pe$yend + dx / len * sh
  }
  he <- NULL
  if (!is.null(hyper_edges) && nrow(hyper_edges)) {
    he <- hyper_edges
    he$x <- pos(he$from, "x"); he$y <- pos(he$from, "y"); he$xend <- pos(he$to, "x"); he$yend <- pos(he$to, "y")
  }
  list(pairs = pe, spokes = he)
}

# ---- Matrix (4C) ---------------------------------------------------------------------------------------------------
# Country x country counts of bilateral agreements (each agreement counted once per pair) plus, for each actor,
# the number of plurilateral agreements it joined (kept separate so clubs are not read as bilateral ties).
coop_matrix <- function(rec, actors = NULL) {
  r <- coop_international(rec)
  b <- r[r$form == "bilateral", ]
  pp <- coop_split(b$participants)
  d <- data.frame(a = vapply(pp, `[`, "", 1), z = vapply(pp, `[`, "", 2), status = b$status,
                  group = unname(COOP_INSTR_GROUP[b$primary_instrument]), stringsAsFactors = FALSE)
  d <- rbind(d, data.frame(a = d$z, z = d$a, status = d$status, group = d$group))
  if (!is.null(actors)) d <- d[d$a %in% actors & d$z %in% actors, ]
  if (!nrow(d)) return(list(cells = d[0, ], plurilateral = data.frame()))
  cells <- stats::aggregate(list(n = rep(1, nrow(d))), d[, c("a", "z")], sum)
  top <- stats::aggregate(group ~ a + z, d, function(g) names(sort(table(g), decreasing = TRUE))[1])
  best <- stats::aggregate(status ~ a + z, d, function(s) names(COOP_STATUS)[max(coop_status_rank(s))])
  cells <- merge(merge(cells, top), best)
  pl <- r[r$form %in% c("plurilateral", "unilateral"), ]
  pm <- coop_long(pl, "participants", "a")
  plc <- if (nrow(pm)) stats::aggregate(list(n_plurilateral = rep(1, nrow(pm))), pm["a"], sum) else data.frame(a = character(), n_plurilateral = numeric())
  list(cells = cells, plurilateral = plc)
}

# ---- Status summaries (4D) -----------------------------------------------------------------------------------------
# Counts of agreements by a grouping x status. by = "country" counts an agreement once per participant;
# "technology" once per technology group; "instrument" once per instrument category; "form" once.
coop_status_by <- function(rec, by = c("country", "technology", "instrument", "form", "class")) {
  by <- match.arg(by)
  r <- coop_international(rec)
  key <- switch(by,
    country = { x <- coop_long(r, "participants", "key"); x },
    technology = { x <- coop_tech_long(r); names(x)[2] <- "key"; x },
    instrument = { x <- coop_long(r, "instruments", "key"); x$key <- unname(COOP_INSTRUMENTS[x$key]); x },
    form = data.frame(agreement_id = r$agreement_id, key = ifelse(r$form == "bilateral", "Bilateral", "Plurilateral or unilateral")),
    class = data.frame(agreement_id = r$agreement_id, key = unname(COOP_CLASS[r$arrangement_class])))
  key$status <- r$status[match(key$agreement_id, r$agreement_id)]
  out <- stats::aggregate(list(n = rep(1, nrow(key))), key[, c("key", "status")], sum)
  out$status <- factor(out$status, names(COOP_STATUS))
  tot <- stats::aggregate(n ~ key, out, sum); names(tot)[2] <- "total"
  impl <- stats::aggregate(n ~ key, out[out$status %in% c("implementation", "operational"), , drop = FALSE], sum)
  names(impl)[2] <- "n_implementing"
  out <- merge(merge(out, tot), impl, all.x = TRUE); out$n_implementing[is.na(out$n_implementing)] <- 0
  out$share_implementing <- out$n_implementing / out$total
  out[order(-out$total, out$key, out$status), ]
}

# ---- 4E historical series ------------------------------------------------------------------------------------------
# WTO RTA records -> goods/services agreements entering into force per year (accessions and early announcements out).
coop_wto_series <- function(wto, years = 2015:2026) {
  eif <- as.Date(substr(as.character(wto[["Date of Entry into Force (G)"]]), 1, 10))
  keep <- !is.na(eif) & !grepl("Early announcement", wto$Status) & !(wto[["Accession?"]] %in% "Yes")
  y <- as.integer(format(eif[keep], "%Y"))
  data.frame(year = years, n = as.integer(table(factor(y, years))), series = "WTO RTAs entering into force")
}
# DESTA base treaties signed per year.
coop_desta_series <- function(desta, years = 2015:2026) {
  d <- desta[desta$entry_type == "base_treaty", ]
  y <- suppressWarnings(as.integer(d$year))
  out <- data.frame(year = years, n = as.integer(table(factor(y, years))), series = "DESTA trade agreements signed")
  out$n[out$year > max(y, na.rm = TRUE)] <- NA  # not covered (DESTA 2.3 ends Sept 2025), never zero
  out
}
# NEIS-recorded post-FTA arrangements by class and year (announcement year). `hist` = curated layer rows mapped to
# classes; `rec26` = the 2026 database. Pre-2026 rows of the 2026 database are already in `hist` or reported as
# year of announcement.
coop_class_series <- function(hist, years = 2015:2026) {
  h <- hist[!is.na(hist$year) & hist$year %in% years, ]
  out <- stats::aggregate(list(n = rep(1, nrow(h))), h[, c("year", "arrangement_class")], sum)
  full <- expand.grid(year = years, arrangement_class = names(COOP_CLASS), stringsAsFactors = FALSE)
  out <- merge(full, out, all.x = TRUE); out$n[is.na(out$n)] <- 0
  out
}
# Map a NEIS curated row to a 4E class (rule-based, documented in notes/04_trade.md).
coop_class_from_curated <- function(cur) {
  s <- cur$sectors; ty <- cur$agreement_type; rc <- cur$relationship_category; id <- cur$curated_id
  out <- ifelse(grepl("^US-ART", id), "managed_trade",
         ifelse(rc == "investment_finance" | grepl("URIF|SPA-|JFS-|CTIP", id), "strategic_investment",
         ifelse(grepl("critical_minerals", s), "critical_minerals",
         ifelse(rc == "plurilateral_club", "economic_security",
         ifelse(rc == "trade_economic", "managed_trade", "sector_compact")))))
  out
}
