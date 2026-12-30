# Institutional Atlas: Handbook exhibits in the NEIS house style (pure: each builder returns the card spec;
# scripts/73 renders it). The style is the NEIS card used by the chart packs (scripts/utils/chart_pack_render.R,
# R/chart_of_day/cod_card.R) and the 2026 Year in Review: white ground, NEIS ink scale, the house ggplot theme,
# NEIS blue sequential fills, orange as the single accent, and title / subtitle / source on the card frame.
#
# Each builder returns list(plot, data, body_h, width, title, subtitle, notes):
#   plot    a ggplot without title/subtitle/caption (the card sets them)
#   body_h  chart height on the card, inches;  width  card width (6.5 = standard card, 10 = wide card for big matrices)
# Charts show counts of programs/records or tracker dollars by measure - never scores or rankings.

# NEIS ink, white ground (same values as CHART_PACK_INK / yir_palette("white")).
IA_INK <- c(primary = "#111827", secondary = "#374151", muted = "#6b7280", grid = "#e5e7eb", faint = "#f3f4f6",
            surface = "#ffffff", hairline = "#d1d5db", placeholder = "#9ca3af")
IA_NEIS <- c(blue = "#1889b0", dark_blue = "#016787", navy = "#001f3e", orange = "#f58229", green = "#7f9a1f",
             teal = "#2a9d9e", rose = "#b8505e", purple = "#7b5aa6", gold = "#c08a00", light_blue = "#7cc0db",
             pale_blue = "#c6e3ef", grey = "#9ca3af", light_grey = "#d1d5db")
# Sequential scale for counts (house heatmap scale without its near-white first step, so a count of 1 stays visible).
IA_SEQ <- c("#c6e3ef", "#7cc0db", "#1889b0", "#016787", "#001f3e")
IA_VS_COL <- c(ai_extracted = "#d1d5db", source_checked = "#1889b0", researcher_verified = "#7f9a1f")
IA_CARD_STD <- 6.5
IA_CARD_WIDE <- 10

IA_SOURCE <- "Source: NEIS %s v0.1 (AI-provisional; not researcher-verified), as of %s."

ia_pt <- function(x) x / ggplot2::.pt

# House theme (the chart packs' acp_theme / yir_theme).
ia_theme <- function(base = 9.5, family = "", grid = c("none", "x", "y", "both")) {
  grid <- match.arg(grid)
  gl <- ggplot2::element_line(colour = IA_INK[["grid"]], linewidth = 0.3); bl <- ggplot2::element_blank()
  ggplot2::theme_minimal(base_size = base, base_family = family) +
    ggplot2::theme(
      panel.grid.minor = bl,
      panel.grid.major.x = if (grid %in% c("x", "both")) gl else bl,
      panel.grid.major.y = if (grid %in% c("y", "both")) gl else bl,
      axis.text = ggplot2::element_text(colour = IA_INK[["secondary"]]), axis.ticks = bl,
      axis.title = ggplot2::element_text(colour = IA_INK[["secondary"]], size = ggplot2::rel(0.92)),
      strip.text = ggplot2::element_text(colour = IA_INK[["primary"]], face = "bold", hjust = 0, size = ggplot2::rel(1)),
      legend.position = "top", legend.justification = "left", legend.title = bl,
      legend.text = ggplot2::element_text(colour = IA_INK[["primary"]], size = ggplot2::rel(0.92)),
      legend.margin = ggplot2::margin(0, 0, 0, 0), legend.box.margin = ggplot2::margin(0, 0, 2, -4),
      legend.key.size = ggplot2::unit(0.75, "lines"), text = ggplot2::element_text(colour = IA_INK[["primary"]]),
      plot.background = ggplot2::element_rect(fill = NA, colour = NA),
      panel.background = ggplot2::element_rect(fill = NA, colour = NA), plot.margin = ggplot2::margin(4, 14, 2, 8))
}

ia_card <- function(plot, data, body_h, width, title, subtitle, as_of, notes = character()) {
  title <- ia_l10n(title); subtitle <- ia_l10n(subtitle); notes <- ia_l10n(notes)
  if (!is.null(plot$labels$x)) plot$labels$x <- ia_l10n(plot$labels$x)
  list(plot = plot, data = data, body_h = body_h, width = width, title = title, subtitle = subtitle,
       notes = c(notes, sprintf(IA_SOURCE, getOption("ia.atlas_title", "US Industrial Policy Institutional Atlas"), as_of)))
}

# Shorter chart labels for a country's own names (vocab country$chart_labels, ordered list of {from, to} patterns).
ia_chart_names <- function(comp, x) { for (r in comp$country$chart_labels %||% list()) x <- sub(r$from, r$to, x); x }

ia_inst_label <- function(comp, ids) {
  I <- comp$registries$institutions
  a <- I$acronym[match(ids, I$institution_id)]
  nm <- sub(" \\(category\\)$", "", I$name[match(ids, I$institution_id)])
  ifelse(!is.na(a), a, ifelse(!is.na(nm), ia_chart_names(comp, nm), ids))
}

# Instrument display names from config/industrial_policy/instruments.csv (ids unchanged in the data).
ia_instr_label <- function(comp, ids) {
  nm <- comp$instruments$name[match(ids, comp$instruments$instrument_id)]
  nm <- ifelse(is.na(nm), ids, nm)
  ifelse(nchar(nm) > 30, paste0(trimws(substr(nm, 1, 28)), "\u2026"), nm)
}

ia_wrap <- function(x, width = 28) vapply(x, function(s) paste(strwrap(s, width), collapse = "\n"), "", USE.NAMES = FALSE)

# Count heatmap in the house style: NEIS blue sequential tiles, direct labels (no colour bar), white tile borders.
ia_heat <- function(d, x, y, fill = "n", family = "", base = 9, xlab = NULL, ylab = NULL, label_pt = 7, right_margin = 90) {
  hi <- max(d[[fill]], na.rm = TRUE)
  d$.dark <- d[[fill]] >= max(2, 0.45 * hi)
  if (!is.factor(d[[y]])) d[[y]] <- factor(d[[y]], levels = rev(sort(unique(d[[y]]))))
  ggplot2::ggplot(d, ggplot2::aes(x = .data[[x]], y = .data[[y]], fill = .data[[fill]])) +
    ggplot2::geom_tile(colour = IA_INK[["surface"]], linewidth = 0.6) +
    ggplot2::geom_text(ggplot2::aes(label = .data[[fill]], colour = .data$.dark), size = ia_pt(label_pt), family = family,
                       show.legend = FALSE) +
    ggplot2::scale_colour_manual(values = c(`TRUE` = "#ffffff", `FALSE` = IA_INK[["primary"]]), guide = "none") +
    ggplot2::scale_fill_gradientn(colours = IA_SEQ, limits = c(1, max(2, hi)), guide = "none") +
    ggplot2::scale_x_discrete(position = "top") +
    ggplot2::labs(x = xlab, y = ylab) +
    ia_theme(base, family, "none") +
    ggplot2::theme(axis.text.x.top = ggplot2::element_text(angle = 50, hjust = 0, vjust = 0, colour = IA_INK[["secondary"]]),
                   axis.text.y = ggplot2::element_text(colour = IA_INK[["primary"]]),
                   plot.margin = ggplot2::margin(4, right_margin, 2, 8))
}

# 1. Institutional architecture
ia_chart_architecture <- function(comp, as_of, family = "") {
  I <- comp$registries$institutions
  I <- I[I$functional_group != "subnational", ]
  grp <- c(executive_coordination = "Executive coordination", industrial_energy_policy = "Industrial & energy policy",
           economic_national_security = "Economic & national security", trade = "Trade", public_finance = "Public finance",
           infrastructure_regulation_deployment = "Infrastructure, regulation & deployment",
           innovation_workforce_regional = "Innovation, workforce & regional", evaluation_oversight = "Evaluation & oversight")
  I$group <- factor(grp[I$functional_group], levels = grp)
  I$label <- ifelse(is.na(I$acronym) | startsWith(I$name, I$acronym), I$name, paste0(I$acronym, ": ", ia_chart_names(comp, I$name)))
  I$label <- ifelse(nchar(I$label) > 40, paste0(trimws(substr(I$label, 1, 38)), "\u2026"), I$label)
  same <- !is.na(I$parent_id) & I$parent_id %in% I$institution_id &
    I$functional_group == I$functional_group[match(I$parent_id, I$institution_id)]
  # sort key: the top-level ancestor within the same panel (grandchildren stay under their department)
  root <- I$institution_id
  for (k in 1:4) {
    par <- I$parent_id[match(root, I$institution_id)]
    up <- !is.na(par) & par %in% I$institution_id & I$functional_group[match(par, I$institution_id)] == I$functional_group
    root[up] <- par[up]
  }
  I$parent_label <- I$label[match(root, I$institution_id)]
  I$is_child <- same
  I$indent <- ifelse(is.na(I$parent_id), 0, 0.06)
  I <- I[order(I$group, I$parent_label, I$is_child, I$label), ]
  I$pos <- stats::ave(seq_len(nrow(I)), I$group, FUN = seq_along)
  I$status <- factor(ifelse(I$operational_status %in% "active", "Active",
                            ifelse(I$operational_status %in% "active_restructured", "Restructured", "Other / unknown")),
                     levels = c("Active", "Restructured", "Other / unknown"))
  # one panel, four columns x two bands; each band is as tall as its longest list (group headers drawn as text)
  gi <- as.integer(I$group); I$col <- (gi - 1) %% 4; band <- (gi - 1) %/% 4
  n_by <- tabulate(gi, nbins = length(grp)); band_rows <- c(max(n_by[1:4]), max(n_by[5:8]))
  band_top <- c(0, -(band_rows[1] + 2.6))
  I$x <- I$col + ifelse(I$is_child, 0.05, 0)
  I$y <- band_top[band + 1] - 1.2 - (I$pos - 1)
  hd <- data.frame(group = grp, x = (seq_along(grp) - 1) %% 4, y = band_top[(seq_along(grp) - 1) %/% 4 + 1])
  p <- ggplot2::ggplot(I, ggplot2::aes(x, y)) +
    ggplot2::geom_text(data = hd, ggplot2::aes(x = x - 0.02, y = y, label = group), hjust = 0, size = ia_pt(8.8),
                       family = family, fontface = "bold", colour = IA_INK[["primary"]], inherit.aes = FALSE) +
    ggplot2::geom_point(ggplot2::aes(colour = status), size = 1.7) +
    ggplot2::geom_text(ggplot2::aes(x = x + 0.04, label = label), hjust = 0, size = ia_pt(7), family = family,
                       colour = IA_INK[["primary"]]) +
    ggplot2::scale_colour_manual(values = c(Active = IA_NEIS[["blue"]], Restructured = IA_NEIS[["orange"]],
                                            `Other / unknown` = IA_NEIS[["grey"]]), drop = TRUE) +
    ggplot2::scale_x_continuous(limits = c(-0.03, 4), expand = c(0, 0)) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(add = c(0.6, 0.6))) +
    ggplot2::labs(x = NULL, y = NULL) +
    ia_theme(9, family, "none") + ggplot2::theme(axis.text = ggplot2::element_blank())
  nmax <- sum(band_rows) + 3.8
  ia_card(p, I[c("institution_id", "name", "acronym", "parent_id", "functional_group", "operational_status")],
          body_h = nmax * 0.19 + 0.3, width = IA_CARD_WIDE,
          title = "US industrial policy institutional architecture",
          subtitle = "Federal institutions in the Atlas by function; sub-agency offices indented under their parent", as_of = as_of,
          notes = "Note: Operational status as recorded at the as-of date; restructured covers 2025-26 renamings and reorganisations.")
}

# 2. Instruments by administering institution
ia_chart_instruments_by_institution <- function(comp, views, as_of, family = "") {
  v <- views$institution_x_instrument
  if (!nrow(v)) return(NULL)
  d <- ia_agg(n_programs ~ institution_id + instrument_id, data = v, FUN = sum)
  names(d)[3] <- "n"
  keep <- names(sort(tapply(d$n, d$institution_id, sum), decreasing = TRUE))[1:min(30, length(unique(d$institution_id)))]
  d <- d[d$institution_id %in% keep, ]
  d$inst <- ia_inst_label(comp, d$institution_id)
  d$instrument <- ia_instr_label(comp, d$instrument_id)
  p <- ia_heat(d, "instrument", "inst", "n", family)
  ia_card(p, d, body_h = 0.2 * length(unique(d$inst)) + 2.1, width = IA_CARD_WIDE,
          title = "Federal industrial policy instruments by administering institution",
          subtitle = "Number of Atlas programs in which the institution administers, allocates, finances, purchases, regulates or sets policy",
          as_of = as_of, notes = "Note: The 30 institutions with the most program links are shown.")
}

# 3. Statutory authorities and permitted instruments
ia_chart_authorities <- function(comp, views, as_of, family = "") {
  v <- views$authority_x_instrument
  if (!nrow(v)) return(NULL)
  w <- ia_agg(basis ~ authority_id + instrument_id, data = v, FUN = function(b) paste(sort(unique(b)), collapse = "+"))
  w$basis <- factor(w$basis, levels = c("statutory_permission", "program_use", "program_use+statutory_permission"),
                    labels = c("Permitted by statute", "Used by a program (not listed as permitted)", "Permitted and used"))
  A <- comp$registries$authorities
  k <- match(w$authority_id, A$authority_id)
  w$auth <- if (is.null(comp$vocab[["country"]])) paste0(w$authority_id, " [", A$legal_status[k], "]") else {
    ttl <- ifelse(is.na(A$title[k]), w$authority_id, A$title[k])   # country Atlases: Act titles, not ids
    ttl <- ia_chart_names(comp, ttl)
    ttl <- ifelse(nchar(ttl) > 62, paste0(substr(ttl, 1, 60), "\u2026"), ttl)
    paste0(ttl, " [", gsub("_", " ", A$legal_status[k]), "]")
  }
  w$instrument <- ia_instr_label(comp, w$instrument_id)
  w$auth <- factor(w$auth, levels = rev(sort(unique(w$auth))))
  p <- ggplot2::ggplot(w, ggplot2::aes(instrument, auth, fill = basis)) +
    ggplot2::geom_tile(colour = IA_INK[["surface"]], linewidth = 0.5) +
    ggplot2::scale_fill_manual(values = c(IA_NEIS[["light_blue"]], IA_NEIS[["orange"]], IA_NEIS[["dark_blue"]]), drop = FALSE) +
    ggplot2::scale_x_discrete(position = "top") + ggplot2::labs(x = NULL, y = NULL) +
    ia_theme(8.5, family, "none") +
    ggplot2::theme(axis.text.x.top = ggplot2::element_text(angle = 50, hjust = 0, vjust = 0),
                   axis.text.y = ggplot2::element_text(colour = IA_INK[["primary"]], size = ggplot2::rel(0.9)),
                   plot.margin = ggplot2::margin(4, 90, 2, 8))
  ia_card(p, w, body_h = max(6, 0.15 * length(unique(w$auth)) + 2.4), width = IA_CARD_WIDE,
          title = "Principal statutory authorities and permitted instruments",
          subtitle = "Instruments each authority permits (registry) and instruments its programs use; legal status in brackets",
          as_of = as_of)
}

# 4. Federal financial resources by institution (tracker, by measure; never summed across measures)
# `by_inst` (optional, ia_ledger_by_institution()): money whose providing institution the ledger names goes to that institution.
ia_chart_financial <- function(comp, fiscal, as_of, family = "", by_inst = NULL) {
  if (is.null(fiscal) || !nrow(fiscal)) return(NULL)
  r <- comp$xw$institution_program_role
  r <- r[r$actor_type == "institution" & r$role %in% c("financier", "administrator", "allocator"), c("actor_id", "program_id", "role")]
  f <- fiscal[as.integer(fiscal$fiscal_year) %in% 2022:2025 & fiscal$fiscal_measure %in% c("obligated", "loan_principal", "equity_exposure", "guarantee_exposure", "tax_expenditure_revenue_loss"), ]
  if (!nrow(f)) return(NULL)
  pf <- ia_agg(amount ~ program_id + fiscal_measure, data = f, FUN = sum)
  # attribute each program to ONE institution (financier, else administrator, else allocator; ties alphabetical)
  r <- r[order(r$program_id, match(r$role, c("financier", "administrator", "allocator")), r$actor_id), ]
  first <- r[!duplicated(r$program_id), ]
  named <- if (is.null(by_inst)) NULL else by_inst[as.integer(by_inst$fiscal_year) %in% 2022:2025 & by_inst$fiscal_measure %in% f$fiscal_measure, ]
  if (!is.null(named) && nrow(named)) {
    named <- ia_agg(amount ~ program_id + fiscal_measure + actor_id, data = named, FUN = sum)
    taken <- ia_agg(amount ~ program_id + fiscal_measure, data = named, FUN = sum)
    k <- match(paste(pf$program_id, pf$fiscal_measure), paste(taken$program_id, taken$fiscal_measure))
    pf$amount <- pf$amount - ifelse(is.na(k), 0, taken$amount[k])
    pf <- pf[pf$amount > 1, ]
  } else named <- NULL
  d <- merge(pf, first, by = "program_id")[c("actor_id", "fiscal_measure", "amount")]
  if (!is.null(named)) d <- rbind(d, named[c("actor_id", "fiscal_measure", "amount")])
  d <- ia_agg(amount ~ actor_id + fiscal_measure, data = d, FUN = sum)
  d$inst <- ia_inst_label(comp, d$actor_id)
  lv <- c("obligated", "loan_principal", "equity_exposure", "guarantee_exposure", "tax_expenditure_revenue_loss")
  lb <- c("Obligations (spending)", "Loan principal (exposure, not spending)", "Equity (exposure, not spending)", "Guarantees (exposure, not spending)", "Tax expenditure (revenue loss)")
  keep <- lv %in% d$fiscal_measure
  d$measure <- factor(d$fiscal_measure, levels = lv[keep], labels = ia_l10n(lb[keep]))
  d <- d[d$amount > 0, ]
  d <- d[order(d$measure, d$amount), ]
  d$key <- factor(paste(d$inst, d$measure, sep = "___"), levels = unique(paste(d$inst, d$measure, sep = "___")))
  sym <- getOption("ia.currency_symbol", "$")
  d$lab <- ifelse(sym == "\u20a9" & d$amount >= 1e12, sprintf("%s%.1ftn", sym, d$amount / 1e12), ifelse(d$amount >= 1e9, sprintf("%s%.1fbn", sym, d$amount / 1e9), sprintf("%s%.0fm", sym, d$amount / 1e6)))
  np <- nlevels(droplevels(d$measure)); ncol <- if (np > 3) 2 else np   # four panels in one row cut off headings and labels
  mcol <- stats::setNames(c(IA_NEIS[["blue"]], IA_NEIS[["orange"]], IA_NEIS[["teal"]], IA_NEIS[["gold"]], IA_NEIS[["green"]])[keep], ia_l10n(lb[keep]))
  p <- ggplot2::ggplot(d, ggplot2::aes(amount / 1e9, key, fill = measure)) +
    ggplot2::geom_col(width = 0.68) +
    ggplot2::geom_text(ggplot2::aes(label = lab), hjust = -0.12, size = ia_pt(7), family = family, colour = IA_INK[["secondary"]]) +
    ggplot2::facet_wrap(~measure, scales = "free", ncol = ncol) +
    ggplot2::scale_y_discrete(labels = function(x) sub("___.*$", "", x)) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0, 0.36))) +
    ggplot2::scale_fill_manual(values = mcol, guide = "none") +
    ggplot2::labs(x = "US$ billion (nominal, sum FY2022-FY2025)", y = NULL) +
    ia_theme(9, family, "x")
  ia_card(p, d[c("actor_id", "inst", "fiscal_measure", "amount")], body_h = if (np > ncol) sum(tapply(table(d$measure), (seq_along(levels(d$measure)) - 1) %/% ncol, max)) * 0.19 + 1.9 else 0.17 * max(table(d$measure)) + 1.1,
          width = IA_CARD_WIDE, title = "Federal financial resources by institution, FY2022-FY2025",
          subtitle = "NEIS federal spending tracker attributed to Atlas programs (each program counted once, under its financier or administrator); panels are different measures and must not be added",
          as_of = as_of, notes = c("Note: Loan principal is face value committed (exposure), not spending. Tax expenditures are Treasury revenue-loss estimates.",
            if (!is.null(named)) "Where the ledger names the body that provided the money, the amount is shown under that body.", comp$country$financial_note))
}

# 5. Institutional coverage of the electro-industrial stack
ia_chart_stack <- function(comp, as_of, family = "") {
  s <- comp$program_sector_all
  s <- s[!is.na(s$tech) & s$tech %in% c("Batteries", "Electric Vehicles", "Electric Grid", "Nuclear", "Solar", "Wind") & !s$basis %in% "observed_use", ]
  r <- comp$xw$institution_program_role
  r <- r[r$actor_type == "institution" & r$role %in% IA_DELIVERY_ROLES, c("actor_id", "program_id")]
  d <- unique(merge(s[c("program_id", "tech", "stage")], r, by = "program_id"))
  if (!nrow(d)) return(NULL)
  d <- ia_agg(program_id ~ actor_id + tech + stage, data = d, FUN = function(x) length(unique(x)))
  names(d)[4] <- "n"
  keep <- names(sort(tapply(d$n, d$actor_id, sum), decreasing = TRUE))[1:min(22, length(unique(d$actor_id)))]
  d <- d[d$actor_id %in% keep, ]
  d$inst <- ia_inst_label(comp, d$actor_id)
  d$stage <- factor(d$stage, levels = c(SUPPLY_CHAIN_STAGES, "All"))
  p <- ia_heat(d, "stage", "inst", "n", family, label_pt = 6.5, right_margin = 30) + ggplot2::facet_wrap(~tech, nrow = 1) +
    ggplot2::theme(panel.spacing.x = ggplot2::unit(0.12, "in"))
  ia_card(p, d, body_h = 0.2 * length(unique(d$inst)) + 1.4, width = IA_CARD_WIDE,
          title = "Institutional coverage of the electro-industrial stack",
          subtitle = "Programs with a mapped technology x stage cell, by institution with a delivery role (eligibility and mappings, not observed use)",
          as_of = as_of, notes = "Note: The 22 institutions with the most program-cell links are shown.")
}

# 6. Sector-level institutional map (one per priority profile)
ia_chart_sector_map <- function(comp, profile_id, as_of, family = "") {
  S <- comp$sectors
  sids <- S$sector_id[S$profile_id %in% profile_id]
  cells <- ia_explode_sectors(comp$program_sector_all[comp$program_sector_all$basis %in% c(IA_BASIS_GROUPS$formal_targeting, IA_BASIS_GROUPS$observed), ], S)
  cells <- cells[cells$sector %in% sids, ]
  r <- comp$xw$institution_program_role
  r <- r[r$actor_type == "institution" & r$role %in% IA_DELIVERY_ROLES, c("actor_id", "program_id", "role")]
  d <- unique(merge(cells[c("program_id", "stage")], r, by = "program_id"))
  if (!nrow(d)) return(NULL)
  d <- ia_agg(program_id ~ actor_id + stage, data = d, FUN = function(x) length(unique(x)))
  names(d)[3] <- "n"
  nostage <- length(setdiff(cells$program_id, cells$program_id[!is.na(cells$stage)]))
  d$inst <- ia_inst_label(comp, d$actor_id)
  d$stage <- factor(d$stage, levels = c(SUPPLY_CHAIN_STAGES, "All"))
  lab <- paste(S$label[S$sector_id %in% sids], collapse = " / ")
  p <- ia_heat(d, "stage", "inst", "n", family, right_margin = 14) + ggplot2::theme(axis.text.x.top = ggplot2::element_text(angle = 0, hjust = 0.5))
  ia_card(p, d, body_h = 0.2 * length(unique(d$inst)) + 0.5, width = IA_CARD_STD,
          title = sprintf("Institutional map: %s", lab),
          subtitle = "Programs by supply-chain stage and institution with a delivery role (formal eligibility, explicit targeting or observed use; independently sourced)",
          as_of = as_of, notes = if (nostage) sprintf("Note: %d %s mapped to the sector without a supply-chain stage and %s not shown.", nostage, if (nostage == 1) "program is" else "programs are", if (nostage == 1) "is" else "are") else character())
}

ia_committee_labels <- function(comp, ids) {
  C <- comp$registries$committees
  short <- function(x) sub("^(Senate |House )?Standing Committee (on|for) (the )?", "", sub("^Committee on (the )?", "", sub(" Committee$", "", x)))
  nm <- short(C$name[match(ids, C$committee_id)])
  par <- C$parent_id[match(ids, C$committee_id)]
  pn <- short(C$name[match(par, C$committee_id)])
  nm <- ifelse(!is.na(par) & !is.na(pn), paste0(pn, ": ", sub("^Subcommittee on ", "", nm)), nm)
  ch <- C$chamber[match(ids, C$committee_id)]
  letter <- ifelse(is.na(ch), toupper(substr(ids, 1, 1)), toupper(substr(ch, 1, 1)))   # House / Senate / Joint
  if (any(C$chamber %in% "House of Councillors"))   # Japan: both Houses start with "H"
    letter <- ifelse(ch %in% "House of Councillors", "HC", ifelse(ch %in% "House of Representatives", "HR", letter))
  if (any(C$chamber %in% "House of Lords"))   # United Kingdom: both Houses start with "H"
    letter <- ifelse(ch %in% "House of Lords", "HL", ifelse(ch %in% "House of Commons", "HC", letter))
  for (r in comp$country$committee_chart_labels %||% list()) nm <- sub(r$from, r$to, nm)   # shorter names in charts only
  if (any(C$chamber %in% "Bundesrat")) letter <- ifelse(ch %in% "Bundesrat", "BR", "BT")   # Germany: both chambers start with "B"
  if (any(C$chamber %in% "European Parliament"))   # EU: Parliament committees and Council configurations
    { letter <- ifelse(ch %in% "European Parliament", "EP", "Council"); nm <- ifelse(C$committee_kind[match(ids, C$committee_id)] %in% "preparatory_body", sub(" of the Council$", "", C$name[match(ids, C$committee_id)]), sub("( of the)? Council$", "", nm)) }
  if (length(unique(stats::na.omit(C$chamber))) == 1) return(ifelse(is.na(nm), ids, nm))   # one chamber: no letter needed
  paste0(ifelse(is.na(nm), ids, nm), " (", letter, ")")
}

ia_chart_committee <- function(comp, views, what, as_of, family = "") {
  v <- views[[paste0("committee_x_", what)]]
  if (is.null(v) || !nrow(v)) return(NULL)
  col <- if (what == "instrument") "instrument_id" else "sector"
  d <- stats::aggregate(v$n_programs, by = list(committee_id = v$committee_id, key = v[[col]]), FUN = sum)
  names(d) <- c("committee_id", col, "n")
  d$committee <- ia_committee_labels(comp, d$committee_id)
  if (what == "instrument") d$instrument <- ia_instr_label(comp, d$instrument_id) else {
    sl <- comp$sectors$label[match(d$sector, comp$sectors$sector_id)]
    d$sector_label <- ifelse(is.na(sl), d$sector, sl)
  }
  p <- ia_heat(d, if (what == "instrument") "instrument" else "sector_label", "committee", "n", family)
  ttl <- if (what == "instrument") "Congressional jurisdictions by policy instrument" else "Congressional jurisdictions by sector"
  ia_card(p, d, body_h = 0.2 * length(unique(d$committee)) + 2, width = IA_CARD_WIDE, title = ttl,
          subtitle = "Programs whose authorities fall under each committee's jurisdiction (formal rule, interpretation or inferred; H = House, S = Senate, J = Joint)",
          as_of = as_of, notes = "Note: Inferred links (from rule text, not stated in it) are included and listed in the review queue for congressional review.")
}

ia_chart_evidence <- function(comp, as_of, family = "") {
  e <- rbind(cbind(comp$xw$program_evidence[c("evidence_ref", "evidence_class", "theme")], level = "program"),
             cbind(comp$xw$institution_evidence[c("evidence_ref", "evidence_class", "theme")], level = "institution"))
  if (!nrow(e)) return(NULL)
  e <- unique(e[c("evidence_ref", "evidence_class", "theme")])
  d <- as.data.frame(table(theme = e$theme, evidence_class = e$evidence_class), stringsAsFactors = FALSE)
  d <- d[d$Freq > 0, ]
  tl <- if (exists("IA_THEME_LABEL")) IA_THEME_LABEL else stats::setNames(d$theme, d$theme)
  d$theme_label <- ifelse(d$theme %in% names(tl), tl[d$theme], d$theme)
  d$theme_label <- stats::reorder(d$theme_label, d$Freq, sum)
  cls <- c(descriptive_audit = "Descriptive / audit", causal_research = "Causal research", modelled_result = "Modelled result",
           qualitative_institutional = "Qualitative institutional", administrative_record = "Administrative record",
           associational_research = "Associational research", statutory_fact = "Statutory fact")
  d$class_label <- factor(cls[d$evidence_class], levels = cls)
  p <- ggplot2::ggplot(d, ggplot2::aes(Freq, theme_label, fill = class_label)) +
    ggplot2::geom_col(width = 0.68, colour = IA_INK[["surface"]], linewidth = 0.25) +
    ggplot2::scale_fill_manual(values = c(`Descriptive / audit` = IA_NEIS[["blue"]], `Causal research` = IA_NEIS[["navy"]],
                                          `Modelled result` = IA_NEIS[["green"]], `Qualitative institutional` = IA_NEIS[["orange"]],
                                          `Administrative record` = IA_NEIS[["grey"]], `Associational research` = IA_NEIS[["grey"]], `Statutory fact` = IA_NEIS[["purple"]])) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0, 0.05))) +
    ggplot2::guides(fill = ggplot2::guide_legend(nrow = 2)) +
    ggplot2::labs(x = "Linked findings", y = NULL) + ia_theme(9.5, family, "x")
  ia_card(p, d[c("theme", "evidence_class", "Freq")], body_h = 0.24 * length(unique(d$theme)) + 1, width = IA_CARD_STD,
          title = "Evidence on institutional design and implementation",
          subtitle = "Evidence Base findings linked to Atlas programs and institutions, by theme and evidence class (audit evidence is descriptive, not causal)",
          as_of = as_of)
}

ia_chart_coverage <- function(coverage, as_of, family = "") {
  r <- rbind(transform(coverage$registries, kind = "Registries"), transform(coverage$crosswalks, kind = "Crosswalks"))
  if (!nrow(r)) return(NULL)
  d <- stats::reshape(r[c("record_type", "kind", "ai_extracted", "source_checked", "researcher_verified")], direction = "long",
                      varying = c("ai_extracted", "source_checked", "researcher_verified"), v.names = "n", timevar = "status",
                      times = c("ai_extracted", "source_checked", "researcher_verified"), idvar = c("record_type", "kind"))
  d$status_label <- factor(c(ai_extracted = "AI-extracted", source_checked = "Source-checked", researcher_verified = "Researcher-verified")[d$status],
                           levels = c("AI-extracted", "Source-checked", "Researcher-verified"))
  d$record_label <- gsub("_", " ", d$record_type)
  d$kind <- factor(d$kind, levels = c("Registries", "Crosswalks"))
  p <- ggplot2::ggplot(d, ggplot2::aes(n, record_label, fill = status_label)) +
    ggplot2::geom_col(width = 0.68) +
    ggplot2::facet_wrap(~kind, scales = "free", ncol = 2) +
    ggplot2::scale_fill_manual(values = c(`AI-extracted` = IA_VS_COL[["ai_extracted"]], `Source-checked` = IA_VS_COL[["source_checked"]],
                                          `Researcher-verified` = IA_VS_COL[["researcher_verified"]]), drop = FALSE) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0, 0.05))) +
    ggplot2::labs(x = "Records / rows", y = NULL) + ia_theme(9, family, "x")
  ia_card(p, d[c("record_type", "kind", "status", "n")], body_h = 0.18 * max(table(d$kind)) / 3 + 1.2, width = IA_CARD_WIDE,
          title = "Data coverage, verification and outstanding gaps",
          subtitle = "Records by verification status; nothing is researcher-verified yet", as_of = as_of)
}

# 5a-c. Sector coverage by basis group: technology x stage, number of programs (v0.2).
ia_chart_coverage_group <- function(comp, views, group, as_of, family = "") {
  v <- views[[paste0("coverage_", group, "_cells")]]
  if (is.null(v) || !nrow(v)) return(NULL)
  d <- v[v$tech %in% comp$technologies$tech, c("tech", "stage", "n_programs")]
  names(d)[3] <- "n"
  S <- comp$program_sector_all; S <- S[S$basis %in% IA_BASIS_GROUPS[[group]] & !S$tech %in% "All" & !S$coverage_type %in% "horizontal", ]
  nocell <- length(setdiff(S$program_id, S$program_id[!is.na(S$tech) & !is.na(S$stage)]))   # sector named, no technology or stage
  d$stage <- factor(d$stage, levels = c(SUPPLY_CHAIN_STAGES, "All"))
  ord <- c("Batteries", "Electric Vehicles", "Electric Grid", "Nuclear", "Solar", "Wind", "Green Hydrogen", "Geothermal", "Gas", "Oil", "Coal")
  d$tech <- factor(d$tech, levels = rev(ord[ord %in% d$tech]))
  p <- ia_heat(d, "stage", "tech", "n", family, right_margin = 14) +
    ggplot2::theme(axis.text.x.top = ggplot2::element_text(angle = 0, hjust = 0.5))
  sub <- c(formal_targeting = "Programs whose statute, regulations or solicitations make the cell eligible or name it as a target",
           observed = "Programs with documented awards, loans or obligations in the cell (award data, announcements, spending tracker)",
           indirect_potential = "Programs supporting an input the cell depends on, or broadly available programs that could apply on their terms")[[group]]
  ia_card(p, d, body_h = 0.3 * length(unique(d$tech)) + 0.6, width = IA_CARD_STD,
          title = sprintf("Sector coverage: %s", tolower(IA_BASIS_GROUP_LABEL[[group]])), subtitle = sub, as_of = as_of,
          notes = paste0("Note: Horizontal programs (eligibility not limited by sector) are counted separately and not spread across cells. Inherited NEIS Industrial Policy Strength mappings are excluded.",
            if (nocell) sprintf(" %d %s to a sector but no technology and stage (for example critical minerals in general) and %s not shown.", nocell, if (nocell == 1) "program is mapped" else "programs are mapped", if (nocell == 1) "is" else "are") else "",
            if (group == "observed" && !is.null(comp$country$observed_use_note)) paste0(" ", comp$country$observed_use_note) else ""))
}
