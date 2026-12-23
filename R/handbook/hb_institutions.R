# US Industrial Policy Handbook 2027 research pack, producer "institutions" (chapters 10-13, exhibits I01-I09, I11, I12).
# Pure helpers (no IO). scripts/77_handbook_institution_exhibits.R reads the Institutional Atlas v0.2, the Evidence Base
# and the IPS country sets, calls these builders and writes figures, tables, profiles, briefs and registry fragments.
# Charts show counts of records/programs or dollars by a single named measure. Never scores, postures or rankings.
# Depends on hb_style.R (HB_*), and on the Atlas engine (ia_heat, ia_theme, ia_pt, ia_inst_label, ia_explode_sectors, ...).

HB_INST_VS <- c(source_checked = "ai_source_checked", ai_extracted = "ai_extracted", researcher_verified = "researcher_verified",
                draft_extraction = "ai_extracted", abstract_reviewed = "ai_extracted")
hb_inst_vs <- function(x) { v <- unname(HB_INST_VS[as.character(x)]); ifelse(is.na(v), "ai_extracted", v) }

# Weakest status in a set (used when a fact rests on several records).
hb_inst_vs_min <- function(x) {
  v <- hb_inst_vs(x)
  for (s in c("ai_extracted", "ai_source_checked", "researcher_verified")) if (s %in% v) return(s)
  "ai_extracted"
}

hb_inst_first <- function(x, n = 1) { x <- x[!is.na(x) & nzchar(x)]; if (!length(x)) NA_character_ else x[seq_len(min(n, length(x)))] }
hb_inst_str <- function(x, sep = "; ") { if (is.null(x) || !length(x) || all(is.na(unlist(x)))) return(NA_character_); paste(as.character(unlist(x)), collapse = sep) }
hb_nz <- function(x) ifelse(is.na(x), "", as.character(x))
hb_inst_sentence <- function(x, max = 420) {
  x <- gsub("\\s+", " ", as.character(x)); x[is.na(x)] <- ""
  ifelse(nchar(x) > max, paste0(substr(x, 1, max - 1), "\u2026"), x)
}
hb_usd <- function(x) ifelse(is.na(x), HB_MISSING_LABEL, ifelse(abs(x) >= 1e9, sprintf("$%.2fbn", x / 1e9),
                                                         ifelse(abs(x) >= 1e6, sprintf("$%.1fm", x / 1e6), paste0("$", formatC(x, format = "f", digits = 0, big.mark = ",")))))

HB_MEASURE_LABEL <- c(statutory_ceiling = "Statutory ceiling", remaining_authority = "Remaining authority",
                      outstanding_commitments = "Outstanding commitments", historical_deployment = "Historical deployment",
                      annual_appropriation = "Annual appropriation", available_funding = "Available funding",
                      credit_subsidy_available = "Credit subsidy available", budget_request = "Budget request (not enacted)")

# Convert an Atlas card (list(plot, data, body_h, width, title, subtitle, notes)) to a handbook figure spec.
hb_from_ia <- function(x, id, chapter, question, units, period, source_note, caveats, verification_status, explanation,
                       interpretation_risks, denominator = "", status = "available", title = NULL, subtitle = NULL,
                       fact_ids = character(), src_ids = character(), script = "") {
  if (is.null(x)) return(hb_figure(id, NULL, NULL, title %||% id, subtitle %||% "", question, units, period, source_note,
                                   c(caveats, "The Atlas builder returned no data."), "unavailable", explanation,
                                   interpretation_risks, denominator, chapter, "unavailable", fact_ids = fact_ids,
                                   src_ids = src_ids, script = script))
  hb_figure(id, x$plot, x$data, title %||% x$title, subtitle %||% x$subtitle, question, units, period, source_note, caveats,
            verification_status, explanation, interpretation_risks, denominator, chapter, status, x$body_h, x$width,
            fact_ids, src_ids, script)
}

# Institutions with a delivery role x stage, for one or more Atlas sector ids (formal/targeting + observed use).
hb_inst_sector_cells <- function(comp, sector_ids, bases) {
  cells <- ia_explode_sectors(comp$program_sector_all[comp$program_sector_all$basis %in% bases, ], comp$sectors)
  cells <- cells[cells$sector %in% sector_ids, ]
  cells$stage[is.na(cells$stage) | !nzchar(cells$stage)] <- "All"   # sector-level rows without a stage are not stage-specific
  r <- comp$xw$institution_program_role
  r <- r[r$actor_type == "institution" & r$role %in% IA_DELIVERY_ROLES, c("actor_id", "program_id", "role")]
  unique(merge(cells[intersect(c("program_id", "tech", "stage", "basis", "sector"), names(cells))], r, by = "program_id"))
}

hb_inst_sector_map <- function(comp, sector_ids, label, family = "") {
  d <- hb_inst_sector_cells(comp, sector_ids, c(IA_BASIS_GROUPS$formal_targeting, IA_BASIS_GROUPS$observed))
  if (!nrow(d)) return(NULL)
  d <- stats::aggregate(program_id ~ actor_id + stage, data = d, FUN = function(x) length(unique(x)))
  names(d)[3] <- "n"
  d$inst <- ia_inst_label(comp, d$actor_id)
  d$stage <- factor(ifelse(d$stage %in% HB_STAGE_ORDER, HB_STAGE_LABEL[d$stage], "All stages"),
                    levels = c(unname(HB_STAGE_LABEL), "All stages"))
  d$stage <- droplevels(d$stage)
  levels(d$stage) <- hb_wrap(levels(d$stage), 12)
  p <- ia_heat(d, "stage", "inst", "n", family, right_margin = 14) +
    ggplot2::theme(axis.text.x.top = ggplot2::element_text(angle = 0, hjust = 0.5, size = 7.5))
  list(plot = p, data = d[c("actor_id", "inst", "stage", "n")], body_h = 0.2 * length(unique(d$inst)) + 0.7, width = 6.5,
       title = sprintf("Institutional map: %s", label),
       subtitle = "Atlas programs by supply-chain stage and institution with a delivery role (formal eligibility, explicit targeting or observed use)")
}

# Institution x sector heat for one basis group (I05a/b).
hb_inst_sector_heat <- function(comp, view, family = "", top = 28) {
  if (is.null(view) || !nrow(view)) return(NULL)
  d <- stats::aggregate(n_programs ~ institution_id + sector, data = view, FUN = sum)
  names(d)[3] <- "n"
  keep <- names(sort(tapply(d$n, d$institution_id, sum), decreasing = TRUE))[seq_len(min(top, length(unique(d$institution_id))))]
  d <- d[d$institution_id %in% keep, ]
  d$inst <- ia_inst_label(comp, d$institution_id)
  sl <- comp$sectors$label[match(d$sector, comp$sectors$sector_id)]
  ord <- comp$sectors$sector_id
  d$sector_label <- factor(ifelse(is.na(sl), d$sector, sl), levels = unique(c(comp$sectors$label[match(ord, comp$sectors$sector_id)], sl)))
  d$sector_label <- droplevels(d$sector_label)
  p <- ia_heat(d, "sector_label", "inst", "n", family, right_margin = 60)
  list(plot = p, data = d[c("institution_id", "inst", "sector", "n")], body_h = 0.2 * length(unique(d$inst)) + 2.2, width = 10)
}

# Public finance institutions: financial position by measure (I04). Each panel is one measure; bars never stacked.
hb_fin_position_plot <- function(fp, inst_label, family = "") {
  d <- fp
  d$amount <- as.numeric(d$amount_usd)
  d$measure_label <- factor(HB_MEASURE_LABEL[d$measure], levels = HB_MEASURE_LABEL)
  d$inst <- inst_label[d$institution_id]
  short <- sub("\\s*\\(.*$", "", d$program_or_authority)
  dup <- stats::ave(paste(d$institution_id, short, d$as_of), d$measure, FUN = function(x) duplicated(x) | duplicated(x, fromLast = TRUE)) == "TRUE"
  d$item <- paste0(d$inst, ": ", ifelse(dup, d$program_or_authority, short), " (", d$as_of, ")")
  d$item <- ifelse(nchar(d$item) > 70, paste0(substr(d$item, 1, 68), "\u2026"), d$item)
  d <- d[order(d$measure_label, d$amount), ]
  d$key <- factor(paste(d$item, d$measure_label, sep = "___"), levels = unique(paste(d$item, d$measure_label, sep = "___")))
  d$lab <- hb_usd(d$amount)
  p <- ggplot2::ggplot(d, ggplot2::aes(amount / 1e9, key, fill = inst)) +
    ggplot2::geom_col(width = 0.7) +
    ggplot2::geom_text(ggplot2::aes(label = lab), hjust = -0.1, size = hb_pt(6.6), family = family, colour = HB_INK[["secondary"]]) +
    ggplot2::facet_wrap(~measure_label, scales = "free", ncol = 2) +
    ggplot2::scale_y_discrete(labels = function(x) sub("___.*$", "", x)) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0, 0.35))) +
    ggplot2::scale_fill_manual(values = stats::setNames(c(HB_NEIS[["dark_blue"]], HB_NEIS[["orange"]], HB_NEIS[["teal"]],
                                                          HB_NEIS[["purple"]], HB_NEIS[["gold"]], HB_NEIS[["rose"]],
                                                          HB_NEIS[["green"]], HB_NEIS[["navy"]])[seq_along(unique(d$inst))],
                                                        sort(unique(d$inst)))) +
    ggplot2::labs(x = "US$ billion (nominal)", y = NULL) +
    hb_theme(8.2, family, "x") + ggplot2::theme(axis.text.y = ggplot2::element_text(size = 6.6),
                                               panel.spacing.y = ggplot2::unit(0.15, "in"))
  nl <- nlevels(droplevels(d$measure_label)); mx <- max(table(droplevels(d$measure_label)))
  list(plot = p, data = d[c("institution_id", "inst", "measure", "program_or_authority", "amount", "as_of", "period", "basis",
                           "source_id", "location", "note")], body_h = ceiling(nl / 2) * (0.15 * mx + 0.5) + 0.5, width = 10)
}

# Committees x policy function, one glyph per jurisdiction layer present (I08). Layers are shown side by side, never merged.
HB_LAYER_LABEL <- c(formal_jurisdiction = "Formal jurisdiction (rule text or interpretation)", inferred_jurisdiction = "Inferred jurisdiction",
                    legislative_activity = "Actual legislative activity (referral, markup, report)", appropriations = "Appropriations",
                    oversight = "Oversight relationship")
HB_LAYER_COL <- c(formal_jurisdiction = "#001f3e", inferred_jurisdiction = "#9ca3af", legislative_activity = "#f58229",
                  appropriations = "#1889b0", oversight = "#7f9a1f")

hb_layer_glyphs <- function(layers, comp, family = "") {
  if (is.null(layers) || !nrow(layers)) return(NULL)
  C <- comp$registries$committees
  top <- layers$committee_id
  for (k in 1:3) { p <- C$parent_id[match(top, C$committee_id)]; top <- ifelse(!is.na(p) & nzchar(p), p, top) }
  # subcommittee codes absent from the registry (e.g. hsas02) roll up to the full-committee code (hsas00) when it exists
  full <- paste0(substr(top, 1, 4), "00")
  top <- ifelse(!top %in% C$committee_id & full %in% C$committee_id, full, top)
  ex <- do.call(rbind, lapply(seq_len(nrow(layers)), function(i) data.frame(committee_id = top[i], policy_function = layers$policy_function[i],
    layer = layers$layer[i], authority_id = strsplit(layers$authority_ids[i], "; ", fixed = TRUE)[[1]], stringsAsFactors = FALSE)))
  d <- stats::aggregate(authority_id ~ committee_id + policy_function + layer, data = unique(ex), FUN = function(x) length(unique(x)))
  names(d)[4] <- "n_authorities"
  d$committee <- ia_committee_labels(comp, d$committee_id)
  nr <- !d$committee_id %in% C$committee_id
  d$committee[nr] <- paste0(d$committee_id[nr], " (", toupper(substr(d$committee_id[nr], 1, 1)), "; not in Atlas registry)")
  d$layer <- factor(d$layer, levels = names(HB_LAYER_LABEL))
  d$fx <- as.integer(factor(d$policy_function, levels = sort(unique(d$policy_function))))
  d$x <- d$fx + (as.integer(d$layer) - 3) * 0.15
  cl <- unique(d[c("committee_id", "committee")]); cl$ch <- substr(cl$committee_id, 1, 1)
  cl <- cl[order(cl$ch, cl$committee, decreasing = TRUE), ]
  d$committee <- factor(d$committee, levels = cl$committee)
  fl <- sort(unique(d$policy_function))
  p <- ggplot2::ggplot(d, ggplot2::aes(x, committee, colour = layer)) +
    ggplot2::geom_vline(xintercept = seq(0.5, length(fl) + 0.5, 1), colour = HB_INK[["grid"]], linewidth = 0.3) +
    ggplot2::geom_point(shape = 15, size = 1.9) +
    ggplot2::scale_colour_manual(values = HB_LAYER_COL, labels = HB_LAYER_LABEL, drop = FALSE) +
    ggplot2::scale_x_continuous(breaks = seq_along(fl), labels = hb_wrap(fl, 16), position = "top", limits = c(0.5, length(fl) + 0.5),
                                expand = c(0, 0)) +
    ggplot2::guides(colour = ggplot2::guide_legend(nrow = 2, override.aes = list(size = 3))) +
    ggplot2::labs(x = NULL, y = NULL) + hb_theme(8.5, family, "y") +
    ggplot2::theme(axis.text.x.top = ggplot2::element_text(size = 7.2, colour = HB_INK[["primary"]]),
                   axis.text.y = ggplot2::element_text(size = 7.2), legend.position = "bottom")
  list(plot = p, data = d[c("committee_id", "committee", "policy_function", "layer", "n_authorities")],
       body_h = 0.17 * nrow(cl) + 1.6, width = 10)
}

# Documented audit findings by institution and theme (I11): counts of distinct findings, not outcomes scored.
hb_audit_heat <- function(d, comp, family = "") {
  if (is.null(d) || !nrow(d)) return(NULL)
  a <- stats::aggregate(evidence_ref ~ institution_id + theme, data = unique(d[c("institution_id", "theme", "evidence_ref")]),
                        FUN = function(x) length(unique(x)))
  names(a)[3] <- "n"
  a$inst <- ia_inst_label(comp, a$institution_id)
  a$theme_label <- gsub("_", " ", a$theme)
  a$theme_label <- paste0(toupper(substr(a$theme_label, 1, 1)), substr(a$theme_label, 2, nchar(a$theme_label)))
  p <- ia_heat(a, "theme_label", "inst", "n", family, right_margin = 60)
  list(plot = p, data = a[c("institution_id", "inst", "theme", "n")], body_h = 0.2 * length(unique(a$inst)) + 1.8, width = 7.5)
}

# International arrangements: partner economy x international function (I12a).
hb_intl_heat <- function(arr, focus, family = "") {
  if (is.null(arr) || !nrow(arr)) return(NULL)
  rows <- list()
  for (i in seq_len(nrow(arr))) {
    pp <- trimws(strsplit(arr$partners[i] %||% "", ";")[[1]]); ff <- trimws(strsplit(arr$international_functions[i] %||% "", ";")[[1]])
    pp <- pp[nzchar(pp)]; ff <- ff[nzchar(ff)]
    if (length(pp) && length(ff)) rows[[length(rows) + 1]] <- expand.grid(partner = pp, international_function = ff,
                                                                          arrangement_id = arr$arrangement_id[i], stringsAsFactors = FALSE)
  }
  e <- do.call(rbind, rows)
  e <- e[e$partner %in% focus, ]
  if (!nrow(e)) return(NULL)
  d <- stats::aggregate(arrangement_id ~ partner + international_function, data = e, FUN = function(x) length(unique(x)))
  names(d)[3] <- "n"
  d$function_label <- gsub("_", " ", d$international_function)
  d$partner <- factor(d$partner, levels = rev(focus[focus %in% d$partner]))
  p <- ia_heat(d, "function_label", "partner", "n", family, right_margin = 50)
  list(plot = p, data = d[c("partner", "international_function", "n")], body_h = 0.24 * length(unique(d$partner)) + 1.7, width = 7.5)
}

# IPS country sets: records by owning institution (named facts; counts of records, not strengths) (I12b).
hb_split_owner <- function(x) {
  x <- gsub("\\(.*?\\)", "", x)
  v <- trimws(unlist(strsplit(x, "\\s*(/|;|,| and )\\s*")))
  v <- ifelse(tolower(v) == "member states", "EU member states", v)
  v[nzchar(v)]
}
hb_country_owner_plot <- function(d, family = "", top = 6) {
  if (is.null(d) || !nrow(d)) return(NULL)
  a <- stats::aggregate(policy_id ~ country + owner, data = d, FUN = function(x) length(unique(x)))
  names(a)[3] <- "n"
  a <- a[order(a$country, -a$n, a$owner), ]
  a <- do.call(rbind, lapply(split(a, a$country), function(z) utils::head(z, top)))
  a$key <- factor(paste(a$owner, a$country, sep = "___"), levels = rev(paste(a$owner, a$country, sep = "___")))
  p <- ggplot2::ggplot(a, ggplot2::aes(n, key)) +
    ggplot2::geom_col(width = 0.68, fill = HB_NEIS[["blue"]]) +
    ggplot2::geom_text(ggplot2::aes(label = n), hjust = -0.25, size = hb_pt(7), family = family, colour = HB_INK[["secondary"]]) +
    ggplot2::facet_wrap(~country, scales = "free_y", ncol = 4) +
    ggplot2::scale_y_discrete(labels = function(x) { s <- sub("___.*$", "", x); ifelse(nchar(s) > 24, paste0(substr(s, 1, 22), "\u2026"), s) }) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0, 0.3)), breaks = function(l) unique(floor(pretty(l)))) +
    ggplot2::labs(x = "Programme records naming the institution as owner", y = NULL) +
    hb_theme(8.2, family, "x") + ggplot2::theme(axis.text.y = ggplot2::element_text(size = 7))
  list(plot = p, data = a[c("country", "owner", "n")], body_h = 0.15 * top * ceiling(length(unique(a$country)) / 4) + 1.2, width = 10)
}

# Markdown helpers.
hb_md_esc <- function(x) { x <- ifelse(is.na(x), "", as.character(x)); gsub("\\|", "/", gsub("[\r\n]+", " ", x)) }
hb_md_table <- function(df, cols = names(df), headers = cols) {
  if (!nrow(df)) return("_No rows._")
  c(paste0("| ", paste(headers, collapse = " | "), " |"), paste0("|", paste(rep("---", length(cols)), collapse = "|"), "|"),
    apply(df[cols], 1, function(r) paste0("| ", paste(hb_md_esc(r), collapse = " | "), " |")))
}
hb_fact_table <- function(f) {
  hb_md_table(f, c("fact_id", "statement", "value", "unit", "geography", "period", "primary_source_id", "source_location",
                   "dataset", "verification_status", "caveats"),
              c("Fact ID", "Statement", "Value", "Unit", "Geography", "Period", "Source (SRC id)", "Location",
                "Dataset / record", "Status", "Caveats"))
}
