# US Industrial Policy Handbook 2027 research pack: shared vocabulary, ordering, palette and figure-spec helpers.
# Pure (no IO). scripts/utils/handbook_io.R renders and writes; scripts/75-79 and 81 build exhibits with these.
#
# House style = the NEIS card used by the Institutional Atlas (R/institutional_atlas/ia_charts.R), the chart packs and
# the 2026 Year in Review: white ground, NEIS ink scale, NEIS blue sequential fills, orange as a single neutral accent.
# Colour distinguishes categories only. It never encodes a favourable/unfavourable assessment.

HB_INK <- c(primary = "#111827", secondary = "#374151", muted = "#6b7280", grid = "#e5e7eb", faint = "#f3f4f6",
            surface = "#ffffff", hairline = "#d1d5db", placeholder = "#9ca3af")
HB_NEIS <- c(blue = "#1889b0", dark_blue = "#016787", navy = "#001f3e", orange = "#f58229", green = "#7f9a1f",
             teal = "#2a9d9e", rose = "#b8505e", purple = "#7b5aa6", gold = "#c08a00", light_blue = "#7cc0db",
             pale_blue = "#c6e3ef", grey = "#9ca3af", light_grey = "#d1d5db")
HB_SEQ <- c("#c6e3ef", "#7cc0db", "#1889b0", "#016787", "#001f3e")
# Missing values are drawn as hatched/placeholder grey and labelled "n/a"; zero is drawn as a real value. Never merge them.
HB_MISSING_FILL <- "#f3f4f6"
HB_MISSING_LABEL <- "n/a"

# Technology order (AIB Explorer / strategic_position_tbl ids; electro-industrial first, then fossil comparators).
HB_TECH_ORDER <- c("Solar", "Wind", "Batteries", "Electric Vehicles", "Electric Grid", "Nuclear", "Geothermal",
                   "Green Hydrogen", "Gas", "Oil", "Coal")
HB_TECH_SHORT <- c(Solar = "Solar", Wind = "Wind", Batteries = "Batteries", `Electric Vehicles` = "EVs",
                   `Electric Grid` = "Grid", Nuclear = "Nuclear", Geothermal = "Geothermal", `Green Hydrogen` = "Hydrogen",
                   Gas = "Gas", Oil = "Oil", Coal = "Coal")
HB_PRIORITY_TECH <- c("Batteries", "Electric Vehicles", "Electric Grid", "Nuclear", "Solar", "Wind")  # + critical minerals
HB_STAGE_ORDER <- c("Extraction", "Refining", "Components", "Assembly", "Deployment", "Recovery")
HB_STAGE_LABEL <- c(Extraction = "Extraction", Refining = "Refining & Processing", Components = "Component Manufacturing",
                    Assembly = "Assembly", Deployment = "Deployment & Use", Recovery = "Recovery")
HB_TECH_COL <- c(Solar = "#c08a00", Wind = "#2a9d9e", Batteries = "#7b5aa6", `Electric Vehicles` = "#1889b0",
                 `Electric Grid` = "#016787", Nuclear = "#b8505e", Geothermal = "#f58229", `Green Hydrogen` = "#7f9a1f",
                 Gas = "#7cc0db", Oil = "#374151", Coal = "#9ca3af")
HB_STAGE_COL <- c(Extraction = "#001f3e", Refining = "#016787", Components = "#1889b0", Assembly = "#7cc0db",
                  Deployment = "#f58229", Recovery = "#7f9a1f")

# Verification vocabulary (AI source-checking is NOT researcher verification).
HB_VERIFICATION <- c(
  repository_computed = "Computed reproducibly from a repository dataset; the input's own status applies",
  ai_extracted = "Extracted by an AI agent from a source; not checked",
  ai_source_checked = "Checked against the cited source by an AI second pass; not researcher-verified",
  researcher_verified = "Checked by a named NEIS researcher",
  unavailable = "Exhibit or fact could not be produced from available data")
HB_EXHIBIT_STATUS <- c("available", "partial", "unavailable")
HB_EVIDENCE_TYPES <- c("causal", "descriptive", "structural_model", "historical_case", "audit_finding", "review", "other")

# Registry columns (fragments written by each producer are merged by scripts/79).
HB_FACT_COLS <- c("fact_id", "chapter", "statement", "value", "unit", "geography", "period", "primary_source_id",
                  "source_location", "dataset", "record_id", "verification_status", "caveats", "exhibit_ids", "headline")
HB_EVID_COLS <- c("evid_id", "chapter", "theme", "eb_study_id", "eb_finding_id", "citation", "research_question",
                  "intervention", "country", "sector", "period", "method", "evidence_type", "finding", "effect_estimate",
                  "outcome", "limitations", "contradictory", "location", "source_id", "verification_status")
HB_SRC_COLS <- c("src_id", "type", "author", "year", "title", "publisher", "url", "accessed", "locator_note",
                 "license", "bibtex_key", "neis_dataset", "notes")
HB_EXHIBIT_COLS <- c("exhibit_id", "chapter", "title", "question", "status", "units", "period", "denominator",
                     "source_note", "caveats", "verification_status", "explanation", "interpretation_risks", "png", "svg",
                     "csv", "script", "fact_ids", "src_ids")

hb_pt <- function(x) x / ggplot2::.pt

hb_theme <- function(base = 9.5, family = "", grid = c("none", "x", "y", "both")) {
  grid <- match.arg(grid)
  gl <- ggplot2::element_line(colour = HB_INK[["grid"]], linewidth = 0.3); bl <- ggplot2::element_blank()
  ggplot2::theme_minimal(base_size = base, base_family = family) +
    ggplot2::theme(
      panel.grid.minor = bl,
      panel.grid.major.x = if (grid %in% c("x", "both")) gl else bl,
      panel.grid.major.y = if (grid %in% c("y", "both")) gl else bl,
      axis.text = ggplot2::element_text(colour = HB_INK[["secondary"]]), axis.ticks = bl,
      axis.title = ggplot2::element_text(colour = HB_INK[["secondary"]], size = ggplot2::rel(0.92)),
      strip.text = ggplot2::element_text(colour = HB_INK[["primary"]], face = "bold", hjust = 0),
      legend.position = "top", legend.justification = "left", legend.title = bl,
      legend.text = ggplot2::element_text(colour = HB_INK[["primary"]], size = ggplot2::rel(0.92)),
      legend.key.size = ggplot2::unit(0.75, "lines"), text = ggplot2::element_text(colour = HB_INK[["primary"]]),
      plot.background = ggplot2::element_rect(fill = NA, colour = NA),
      panel.background = ggplot2::element_rect(fill = NA, colour = NA), plot.margin = ggplot2::margin(4, 14, 2, 8))
}

hb_tech_factor <- function(x) factor(x, levels = intersect(HB_TECH_ORDER, unique(c(HB_TECH_ORDER, x))))
hb_stage_factor <- function(x) factor(x, levels = HB_STAGE_ORDER)
hb_wrap <- function(x, width = 28) vapply(x, function(s) paste(strwrap(s, width), collapse = "\n"), "", USE.NAMES = FALSE)

# Figure spec. Every exhibit is built as one of these; handbook_io.R renders it and writes PNG/SVG/CSV/metadata.
# plot = NULL with status "unavailable" records an exhibit that could not be produced (metadata only, no image).
hb_figure <- function(id, plot, data, title, subtitle, question, units, period, source_note, caveats,
                      verification_status, explanation, interpretation_risks, denominator = "", chapter = "",
                      status = "available", body_h = 4, width = 6.5, fact_ids = character(), src_ids = character(),
                      script = "") {
  stopifnot(grepl("^FIG-[STI][0-9]{2}[a-z]?$", id), status %in% HB_EXHIBIT_STATUS,
            verification_status %in% names(HB_VERIFICATION))
  for (f in c("title", "question", "source_note", "explanation")) if (!nzchar(get(f))) stop(id, ": empty ", f)
  if (status != "unavailable" && is.null(plot)) stop(id, ": plot missing for status ", status)
  list(id = id, plot = plot, data = data, title = title, subtitle = subtitle, question = question, units = units,
       period = period, denominator = denominator, source_note = source_note, caveats = caveats,
       verification_status = verification_status, explanation = explanation,
       interpretation_risks = interpretation_risks, chapter = chapter, status = status, body_h = body_h, width = width,
       fact_ids = fact_ids, src_ids = src_ids, script = script)
}

# Card footer notes for a spec: source, caveat, verification line.
hb_card_notes <- function(spec) {
  c(paste0("Source: ", spec$source_note),
    if (length(spec$caveats) && any(nzchar(spec$caveats))) paste0("Note: ", paste(spec$caveats, collapse = " ")),
    paste0("Status: ", gsub("_", " ", spec$verification_status), "; ", spec$status, "."))
}

# One exhibit-registry row from a spec.
hb_exhibit_row <- function(spec, png = "", svg = "", csv = "") {
  r <- list(exhibit_id = spec$id, chapter = spec$chapter, title = spec$title, question = spec$question,
            status = spec$status, units = spec$units, period = spec$period, denominator = spec$denominator,
            source_note = spec$source_note, caveats = paste(spec$caveats, collapse = " "),
            verification_status = spec$verification_status, explanation = spec$explanation,
            interpretation_risks = paste(spec$interpretation_risks, collapse = " "), png = png, svg = svg, csv = csv,
            script = spec$script, fact_ids = paste(spec$fact_ids, collapse = ";"),
            src_ids = paste(spec$src_ids, collapse = ";"))
  as.data.frame(r[HB_EXHIBIT_COLS], stringsAsFactors = FALSE)
}

# Empty registry frame with the canonical columns; rows are added with hb_rows().
hb_empty <- function(cols) as.data.frame(stats::setNames(replicate(length(cols), character(), simplify = FALSE), cols),
                                        stringsAsFactors = FALSE)
hb_rows <- function(cols, ...) {
  x <- list(...); n <- max(lengths(x))
  out <- lapply(cols, function(k) if (is.null(x[[k]])) rep("", n) else rep_len(as.character(x[[k]]), n))
  as.data.frame(stats::setNames(out, cols), stringsAsFactors = FALSE)
}

# Format a number for statements: 1234567 -> "1.23 million" etc. (no rounding hidden in the data columns).
hb_fmt <- function(x, digits = 3) {
  ifelse(is.na(x), HB_MISSING_LABEL,
         ifelse(abs(x) >= 1e12, paste0(signif(x / 1e12, digits), " trillion"),
                ifelse(abs(x) >= 1e9, paste0(signif(x / 1e9, digits), " billion"),
                       ifelse(abs(x) >= 1e6, paste0(signif(x / 1e6, digits), " million"),
                              format(signif(x, digits), big.mark = ",", scientific = FALSE, trim = TRUE)))))
}
