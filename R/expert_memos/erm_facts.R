# Expert review memos: the fact layer (pure; no IO).
#
# A fact is one value a memo may quote, with its display form, unit, year, source and basis:
#   key      stable dotted id used as {{key}} in docs/expert_review_memos/src/<id>.md
#   value    the raw number (NA for text facts)
#   display  the text the memo prints
#   unit     unit of the raw value
#   year     reference year or period
#   source   id in the memo source registry (scripts/83 builds it from the bundles)
#   basis    observed | announced | projection | model | classification
#              observed       measured data (trade, operating capacity, investment, production)
#              announced      announced or planned projects (not yet operating)
#              projection     scenario projections (IEA)
#              model          NEIS model output (scores, the AIB model)
#              classification NEIS rules-based analytical classification (choices, yards, robustness)
# Key families: c. cell, l. layer, d. allied division, n. counts, s. sector summary, o. per-economy observation,
# r. rank, a. AIB, m. mineral demand, x. bundle metadata.

erm_round <- function(x, digits = 0) {
  # half-up, as the dashboard rounds (R's round() is half-to-even)
  m <- 10^digits
  sign(x) * floor(abs(x) * m + 0.5 + 1e-9) / m
}

erm_fmt_pct <- function(x) {
  out <- ifelse(is.na(x), NA_character_,
                ifelse(abs(x) < 0.0005 & x != 0, "<0.1%",
                       ifelse(abs(x) < 0.095, paste0(formatC(erm_round(100 * x, 1), format = "f", digits = 1), "%"),
                              paste0(formatC(erm_round(100 * x, 0), format = "f", digits = 0), "%"))))
  out[!is.na(x) & x == 0] <- "0%"
  out
}

erm_fmt_score <- function(x) ifelse(is.na(x), NA_character_, formatC(erm_round(100 * x, 0), format = "f", digits = 0))

erm_fmt_num <- function(x, digits = 1) {
  ifelse(is.na(x), NA_character_, formatC(erm_round(x, digits), format = "f", digits = digits, big.mark = ","))
}

erm_fmt_usd <- function(x) {
  # x in US dollars
  vapply(x, function(v) {
    if (is.na(v)) return(NA_character_)
    if (abs(v) >= 1e9) return(paste0("US$", erm_fmt_num(v / 1e9, if (abs(v) >= 1e11) 0 else 1), " billion"))
    if (abs(v) >= 1e6) return(paste0("US$", erm_fmt_num(v / 1e6, if (abs(v) >= 1e8) 0 else 1), " million"))
    paste0("US$", erm_fmt_num(v, 0))
  }, "", USE.NAMES = FALSE)
}

erm_fact <- function(key, value = NA_real_, display, unit = "", year = "", source = "", basis = "observed", note = "") {
  n <- length(key)
  rep_n <- function(x) if (length(x) == n) x else rep(x, length.out = n)
  data.frame(key = key, value = rep_n(as.numeric(value)), display = rep_n(as.character(display)), unit = rep_n(unit),
             year = rep_n(as.character(year)), source = rep_n(source), basis = rep_n(basis), note = rep_n(note),
             stringsAsFactors = FALSE)
}

erm_key_stage <- function(tech, stage) paste(erm_slug(tech), tolower(stage), sep = ".")

erm_and <- function(x) if (length(x) <= 1) paste(x, collapse = "") else paste0(paste(x[-length(x)], collapse = ", "), " and ", x[length(x)])

erm_country_name <- function(iso3, names_map) {
  nm <- unname(names_map[iso3])
  nm[is.na(nm)] <- iso3[is.na(nm)]
  nm
}

# Cells of the given economies (choice, scores, yard, confidence, robustness).
erm_facts_cells <- function(cells, isos, year_label) {
  x <- cells[cells$iso3 %in% isos, , drop = FALSE]
  if (!nrow(x)) return(erm_fact(character(), display = character()))
  k <- paste0("c.", x$iso3, ".", erm_key_stage(x$tech, x$stage))
  # per-economy counts of steps by choice and by robustness class
  nw <- c("none", "one", "two", "three", "four", "five", "six", "seven", "eight", "nine", "ten")
  cnt <- function(by, what) {
    t <- stats::aggregate(list(n = rep(1L, nrow(x))), by = list(iso3 = x$iso3, v = by), FUN = sum)
    erm_fact(paste0("k.", t$iso3, ".", what, erm_slug(t$v)), t$n, ifelse(t$n <= 10, nw[t$n + 1], as.character(t$n)), "steps", year_label,
             if (what == "robust.") "robust" else "posture", "classification")
  }
  rb <- ifelse(is.na(x$robust), "not tested", x$robust)
  rbind(
    cnt(x$choice, ""), cnt(rb, "robust."),
    erm_fact(paste0(k, ".choice"), NA, x$choice, "", year_label, "posture", "classification"),
    erm_fact(paste0(k, ".step"), NA, x$step, "", year_label, "posture", "classification"),
    erm_fact(paste0(k, ".need"), x$need, erm_fmt_score(x$need), "score 0-100", year_label, "posture", "model"),
    erm_fact(paste0(k, ".siv"), x$siv, erm_fmt_score(x$siv), "score 0-100", year_label, "posture", "model"),
    erm_fact(paste0(k, ".cp"), x$cp, erm_fmt_score(x$cp), "score 0-100", year_label, "posture", "model"),
    erm_fact(paste0(k, ".share"), x$share, erm_fmt_pct(x$share), "share of world supply", year_label, "posture", "observed"),
    erm_fact(paste0(k, ".yard"), NA, ifelse(is.na(x$yard), "none", x$yard), "", year_label, "posture", "classification"),
    erm_fact(paste0(k, ".conf"), NA, ifelse(is.na(x$conf), "none", x$conf), "", year_label, "posture", "classification"),
    erm_fact(paste0(k, ".robust"), NA, ifelse(is.na(x$robust), "not tested", x$robust), "", "review release", "robust", "classification"),
    erm_fact(paste0(k, ".alignment"), NA, gsub("_", " ", ifelse(is.na(x$alignment), "none", x$alignment)), "", year_label, "posture", "classification")
  )
}

# Drivers of the given economies' cells (posture-detail).
erm_facts_detail <- function(det, names_map, year_label) {
  if (is.null(det) || !nrow(det)) return(erm_fact(character(), display = character()))
  k <- paste0("c.", det$iso3, ".", erm_key_stage(det$tech, det$stage))
  pl <- vapply(strsplit(det$partners, ";"), function(p) if (!length(p) || all(!nzchar(p))) "none" else erm_and(erm_country_name(p, names_map)), "")
  rbind(
    erm_fact(paste0(k, ".import_dependence"), det$import_dependence, erm_fmt_pct(det$import_dependence), "imports / apparent use", "2022-2024", "comtrade", "observed"),
    erm_fact(paste0(k, ".top_supplier"), NA, erm_country_name(det$top_supplier, names_map), "", "2022-2024", "comtrade", "observed"),
    erm_fact(paste0(k, ".top_supplier_share"), det$top_supplier_share, erm_fmt_pct(det$top_supplier_share), "share of imports", "2022-2024", "comtrade", "observed"),
    erm_fact(paste0(k, ".china_import_share"), det$china_import_share, erm_fmt_pct(det$china_import_share), "share of imports", "2022-2024", "comtrade", "observed"),
    erm_fact(paste0(k, ".coercive_top"), NA, erm_country_name(det$coercive_top, names_map), "", "2022-2024", "posture", "observed"),
    erm_fact(paste0(k, ".coercive_world_share"), det$coercive_world_share, erm_fmt_pct(det$coercive_world_share), "share of world supply", "2022-2024", "posture", "observed"),
    erm_fact(paste0(k, ".trusted_world_share"), det$trusted_world_share, erm_fmt_pct(det$trusted_world_share), "share of world supply", "2022-2024", "posture", "observed"),
    erm_fact(paste0(k, ".home_share"), det$home_share, erm_fmt_pct(det$home_share), "share of world supply", "2022-2024", "posture", "observed"),
    erm_fact(paste0(k, ".reconstitution"), NA, gsub("y1to3", "one to three years", gsub("y3plus|gt3y", "more than three years", gsub("m6to12", "six to twelve months", gsub("lt1y", "under a year", ifelse(is.na(det$reconstitution), "not recorded", det$reconstitution))))), "", "", "yf_nodes", "classification"),
    erm_fact(paste0(k, ".substitutability"), NA, ifelse(is.na(det$substitutability), "not recorded", det$substitutability), "", "", "yf_nodes", "classification"),
    erm_fact(paste0(k, ".partners"), NA, pl, "", year_label, "aib", "model"),
    erm_fact(paste0(k, ".prize_note"), NA, ifelse(is.na(det$prize_note), "", det$prize_note), "", "", "posture", "model"),
    erm_fact(paste0(k, ".policy_priority"), det$policy_priority, erm_fmt_score(det$policy_priority), "within-economy rank 0-100", "2026", "policy", "model"),
    erm_fact(paste0(k, ".policy_alignment"), NA, gsub("_", " ", ifelse(is.na(det$policy_alignment), "none", det$policy_alignment)), "", "2026", "policy", "classification"),
    erm_fact(paste0(k, ".export_share"), det$benchmark_share, erm_fmt_pct(det$benchmark_share), "share of world exports", "2022-2024", "comtrade", "observed"),
    erm_fact(paste0(k, ".rca"), det$benchmark_rca, erm_fmt_num(det$benchmark_rca, 1), "RCA ratio", "2022-2024", "comtrade", "observed"),
    erm_fact(paste0(k, ".exports"), det$benchmark_exports, erm_fmt_usd(det$benchmark_exports), "US$", "2022-2024 mean", "comtrade", "observed"),
    erm_fact(paste0(k, ".reason"), NA, ifelse(is.na(det$reason), "", det$reason), "", year_label, "posture", "classification")
  )
}

erm_facts_layers <- function(layers, year_label) {
  if (is.null(layers) || !nrow(layers)) return(erm_fact(character(), display = character()))
  k <- paste0("l.", layers$iso3, ".", erm_slug(layers$tech), ".", layers$layer_id)
  rbind(
    erm_fact(paste0(k, ".label"), NA, layers$label, "", year_label, "yf_nodes", "classification"),
    erm_fact(paste0(k, ".choice"), NA, layers$choice, "", year_label, "posture", "classification"),
    erm_fact(paste0(k, ".yard"), NA, layers$yard, "", year_label, "posture", "classification"),
    erm_fact(paste0(k, ".step"), NA, paste(layers$tech, layers$stage), "", year_label, "posture", "classification")
  )
}

erm_facts_division <- function(div, names_map, year_label) {
  if (!nrow(div)) return(erm_fact(character(), display = character()))
  k <- paste0("d.", erm_key_stage(div$tech, div$stage))
  nm <- function(x) erm_country_name(x, names_map)
  rbind(
    erm_fact(paste0(k, ".leader"), NA, nm(div$leader), "", year_label, "division", "observed"),
    erm_fact(paste0(k, ".leader_share"), div$leader_share, erm_fmt_pct(div$leader_share), "share of world supply", year_label, "division", "observed"),
    erm_fact(paste0(k, ".allied_world_share"), div$allied_world_share, erm_fmt_pct(div$allied_world_share), "share of world supply", year_label, "division", "observed"),
    erm_fact(paste0(k, ".coercive_world_share"), div$coercive_world_share, erm_fmt_pct(div$coercive_world_share), "share of world supply", year_label, "division", "observed"),
    erm_fact(paste0(k, ".primary"), NA, nm(div$primary), "", year_label, "division", "observed"),
    erm_fact(paste0(k, ".primary_share"), div$primary_share, erm_fmt_pct(div$primary_share), "share of trusted supply", year_label, "division", "observed"),
    erm_fact(paste0(k, ".backup_1"), NA, nm(div$backup_1), "", year_label, "division", "observed"),
    erm_fact(paste0(k, ".backup_2"), NA, nm(div$backup_2), "", year_label, "division", "observed"),
    erm_fact(paste0(k, ".redundancy"), div$redundancy, erm_fmt_num(div$redundancy, 0), "trusted suppliers", year_label, "division", "observed"),
    erm_fact(paste0(k, ".basis"), NA, gsub("_", " ", ifelse(is.na(div$source), "not recorded", div$source)), "", year_label, "division", "observed")
  )
}

# Counts of choices across the core members and partners, by step.
erm_facts_counts <- function(cells, techs, year_label) {
  x <- cells[cells$tech %in% techs & cells$tier %in% c("core", "partner"), , drop = FALSE]
  if (!nrow(x)) return(erm_fact(character(), display = character()))
  tab <- stats::aggregate(list(n = rep(1L, nrow(x))), by = list(tech = x$tech, stage = x$stage, choice = x$choice), FUN = sum)
  k <- paste0("n.", erm_key_stage(tab$tech, tab$stage), ".", erm_slug(tab$choice))
  nw <- c("none", "one", "two", "three", "four", "five", "six", "seven", "eight", "nine", "ten")
  disp <- ifelse(tab$n <= 10, nw[tab$n + 1], as.character(tab$n))
  rbind(erm_fact(k, tab$n, disp, "economies (core members and partners)", year_label, "posture", "classification"),
        erm_fact("n.trusted_core_partner", length(unique(x$iso3)), as.character(length(unique(x$iso3))), "economies", year_label, "posture", "classification"))
}

erm_var_key <- function(var) gsub("\\.", "-", var)

# Sector concentration summary of the given items (all measures and years).
erm_facts_summary <- function(summ, items, names_map, src_of_var, unit_of_var, year_note = NULL) {
  x <- summ[summ$item %in% items, , drop = FALSE]
  if (!nrow(x)) return(erm_fact(character(), display = character()))
  sfx <- ifelse(x$eu_mode == "bloc", ".bloc", "")
  k <- paste0("s.", x$item, ".", erm_var_key(x$var), ".", x$year, sfx)
  src <- unname(src_of_var[x$var])
  basis <- ifelse(grepl("share_2030|capacity$", x$var), "announced", ifelse(grepl("^consumption.mineral|production.(mining|refining)$", x$var), "projection", "observed"))
  is_usd <- grepl("^investment.annual", x$var)
  wdisp <- ifelse(is_usd, paste0("US$", erm_fmt_num(x$W, 1), " billion"), erm_fmt_num(x$W, 1))
  rbind(
    erm_fact(paste0(k, ".world"), x$W, wdisp, unname(unit_of_var[x$var]), x$year, src, basis),
    erm_fact(paste0(k, ".china"), x$china, erm_fmt_pct(x$china), "share of world", x$year, src, basis),
    erm_fact(paste0(k, ".core"), x$core, erm_fmt_pct(x$core), "share of world", x$year, src, basis),
    erm_fact(paste0(k, ".partner"), x$partner, erm_fmt_pct(x$partner), "share of world", x$year, src, basis),
    erm_fact(paste0(k, ".trusted"), x$core + x$partner, erm_fmt_pct(x$core + x$partner), "share of world", x$year, src, basis),
    erm_fact(paste0(k, ".rest"), x$rest, erm_fmt_pct(x$rest), "share of world", x$year, src, basis),
    erm_fact(paste0(k, ".top1"), NA, erm_country_name(x$top1, names_map), "", x$year, src, basis),
    erm_fact(paste0(k, ".top1_share"), x$top1_share, erm_fmt_pct(x$top1_share), "share of world", x$year, src, basis),
    erm_fact(paste0(k, ".top3_share"), x$top3_share, erm_fmt_pct(x$top3_share), "share of world", x$year, src, basis),
    erm_fact(paste0(k, ".hhi"), ifelse(x$hhi <= 1, 10000 * x$hhi, x$hhi), erm_fmt_num(ifelse(x$hhi <= 1, 10000 * x$hhi, x$hhi), 0), "HHI points (0-10,000)", x$year, src, basis),
    erm_fact(paste0(k, ".growth"), x$growth, erm_fmt_pct(x$growth), gsub("_", " ", ifelse(is.na(x$growth_kind), "", x$growth_kind)), x$year, src, basis)
  )
}

# Per-economy observations and top-five ranks of the given items and measures.
erm_facts_obs <- function(obs, names_map, src_of_var, unit_kind, isos = NULL, top_n = 5) {
  if (!nrow(obs)) return(erm_fact(character(), display = character()))
  fmt <- function(v, var) {
    u <- unit_kind[var]
    ifelse(u %in% "share", erm_fmt_pct(v),
           ifelse(u %in% "usd_bn", ifelse(abs(v) < 0.1, paste0("US$", erm_fmt_num(v * 1000, 0), " million"), paste0("US$", erm_fmt_num(v, 1), " billion")),
                  ifelse(u %in% "pct" & grepl("yoy|growth|change", var), paste0(ifelse(v > 0, "+", ""), erm_fmt_num(v, 0), "%"),
                  ifelse(u %in% c("pct", "pct_change"), paste0(erm_fmt_num(v, 0), "%"),
                  ifelse(u %in% c("vehicles", "count", "count_projects", "tu", "mw"), erm_fmt_num(v, 0),
                  ifelse(u %in% "pct_of_consumption", paste0(erm_fmt_num(v, 1), "%"),
                         ifelse(u %in% "vol", erm_fmt_pct(v), erm_fmt_num(v, 1))))))))
  }
  basis_of <- function(var) ifelse(grepl("share_2030|^manufacturing.capacity$", var), "announced", "observed")
  x <- if (is.null(isos)) obs else obs[obs$geo %in% isos | grepl("^prices[.]", obs$var), , drop = FALSE]
  out <- erm_fact(paste0("o.", erm_var_key(x$var), ".", x$item, ".", x$year, ".", x$geo), x$value, fmt(x$value, x$var),
                  unname(unit_kind[x$var]), x$year, unname(src_of_var[x$var]), basis_of(x$var))
  grp <- split(obs, paste(obs$var, obs$item, obs$year))
  rk <- lapply(grp, function(g) {
    g <- g[!is.na(g$value) & g$geo != "EUU" & !grepl("^(WLD|RoW|ROW|OTH)", g$geo), , drop = FALSE]
    g <- g[order(-g$value), , drop = FALSE]
    g <- utils::head(g, top_n)
    if (!nrow(g)) return(NULL)
    k <- paste0("r.", erm_var_key(g$var), ".", g$item, ".", g$year, ".", seq_len(nrow(g)))
    rbind(erm_fact(k, NA, erm_country_name(g$geo, names_map), "", g$year, unname(src_of_var[g$var]), basis_of(g$var)),
          erm_fact(paste0(k, ".value"), g$value, fmt(g$value, g$var), unname(unit_kind[g$var]), g$year, unname(src_of_var[g$var]), basis_of(g$var)))
  })
  rbind(out, do.call(rbind, rk))
}

erm_facts_aib <- function(nodes, roles, names_map, year_label) {
  a <- erm_fact(paste0("a.node.", nodes$id, ".cls"), NA, nodes$cls, "", year_label, "aib", "model")
  b <- erm_fact(paste0("a.node.", nodes$id, ".reason"), NA, ifelse(is.na(nodes$reason), "", nodes$reason), "", year_label, "aib", "model")
  l <- erm_fact(paste0("a.node.", nodes$id, ".label"), NA, nodes$label, "", year_label, "aib", "model")
  r <- erm_fact(paste0("a.role.", roles$compact, ".", roles$iso3), NA, roles$role, "", year_label, "aib", "model")
  f <- erm_fact(paste0("a.role.", roles$compact, ".", roles$iso3, ".functions"), NA, roles$functions, "", year_label, "aib", "model")
  # the numbers inside the AIB reasons, as facts of their own
  grab <- function(re) { v <- suppressWarnings(as.numeric(sub(paste0(".*", re, ".*"), "\\1", nodes$reason))); v[!grepl(re, nodes$reason)] <- NA; v / 100 }
  parts <- list(gap = grab("a ([0-9]+)% gap remains"), world_removed = grab("removes ([0-9]+)% of world production"),
                allied_removed = grab("([0-9]+)% of allied traded demand"), demand_removed = grab("removes ([0-9]+)% of demand"),
                restored = grab("restore ([0-9]+)% of demand"))
  pf <- do.call(rbind, lapply(names(parts), function(nm) {
    v <- parts[[nm]]; ok <- !is.na(v)
    erm_fact(paste0("a.node.", nodes$id[ok], ".", nm), v[ok], erm_fmt_pct(v[ok]), "share", year_label, "aib", "model")
  }))
  cn <- unique(roles[, c("compact", "compact_name")])
  n <- erm_fact(paste0("a.compact.", cn$compact, ".name"), NA, cn$compact_name, "", year_label, "aib", "model")
  rbind(a, b, l, r, f, n, pf)
}

erm_facts_minerals <- function(md, minerals) {
  # IEA clean-technology demand: totals are the "Total clean technologies" rows (the other rows are its parts);
  # multiples are against the observed 2025 total
  x <- md[md$mineral %in% minerals & md$label %in% "Total clean technologies", , drop = FALSE]
  if (!nrow(x)) return(erm_fact(character(), display = character()))
  out <- erm_fact(paste0("m.", x$mineral, ".", erm_slug(x$scenario), ".", x$year), x$kt, paste0(erm_fmt_num(x$kt, 0), " kt"),
                  "kt", x$year, "iea_cm", ifelse(x$scenario == "observed", "observed", "projection"))
  base <- x[x$scenario == "observed", c("mineral", "year", "kt")]
  fut <- x[x$scenario != "observed", , drop = FALSE]
  fut$base <- base$kt[match(fut$mineral, base$mineral)]
  fut$base_year <- base$year[match(fut$mineral, base$mineral)]
  fut <- fut[!is.na(fut$base) & fut$base > 0, , drop = FALSE]
  g <- erm_fact(paste0("m.", fut$mineral, ".", erm_slug(fut$scenario), ".x", fut$year), fut$kt / fut$base,
                paste0(erm_fmt_num(fut$kt / fut$base, 1), "x"), paste0("multiple of ", fut$base_year), fut$year, "iea_cm", "projection")
  # by end use (technology rows) for the latest observed year and the scenario years
  y <- md[md$mineral %in% minerals & !md$label %in% "Total clean technologies", , drop = FALSE]
  u <- erm_fact(paste0("m.", y$mineral, ".", erm_slug(y$scenario), ".", y$year, ".", erm_slug(y$label)), y$kt,
                paste0(erm_fmt_num(y$kt, 0), " kt"), "kt", y$year, "iea_cm", ifelse(y$scenario == "observed", "observed", "projection"))
  rbind(out, g, u)
}
