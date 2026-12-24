# Industrial Capability Space: registry diagnostics.
#   Output B  capability map of a technology pilot (which capabilities each activity needs, how the technology
#             transition touches them, how well each mapping is supported)
#   Output H  quantitative evidence inventory (literature relationship links joined to Evidence Base studies,
#             findings and estimates; one row per link, conflicts kept side by side)
#   Output I  capability preservation research matrix (capability x dimension, evidence status and basis;
#             no scores, no aggregation across dimensions)
#
# Technologies (config/capability_space/technologies/<id>/registry.yml plus module.yml technologies.<id>):
#   auto  US auto/EV pilot -> outputs/capability_space/diagnostics/{B,H,I}_*/ (unchanged by the grid pilot)
#   grid  US grid equipment pilot -> outputs/capability_space/diagnostics/grid/{B,H,I}_*/
#
# Reads outputs/capability_space/tables/ (scripts/66), outputs/evidence_base/evidence_base.json (scripts/50) and
# data/capability_space/{literature,curated}/.
# Run: Rscript scripts/capability_space/diag_registry.R [--technology=auto|grid|all]   (after scripts/50 and 66)

local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]))) else getwd()
  source(file.path(here, "..", "utils", "capability_space_io.R"))
})
root <- cs_find_root()
cfg <- cs_config(root)
cs_source_engine(root)
suppressPackageStartupMessages(library(ggplot2))

targ <- grep("^--technology=", commandArgs(trailingOnly = TRUE), value = TRUE)
techs <- if (length(targ)) strsplit(sub("^--technology=", "", targ[1]), ",")[[1]] else "auto"
if (identical(techs, "all")) techs <- names(cfg$technologies)
bad <- setdiff(techs, names(cfg$technologies))
if (length(bad)) stop("Unknown technology: ", paste(bad, collapse = ", "), " (module.yml technologies: ",
                      paste(names(cfg$technologies), collapse = ", "), ")")

tables <- cs_path(cfg, "tables")
rt <- function(name) read.csv(file.path(tables, name), colClasses = "character", na.strings = "")
wcsv <- function(df, d, name) readr::write_csv(df, file.path(d, name), na = "")
capabilities <- rt("capabilities.csv")
lit_dir <- file.path(root, "data", "capability_space", "literature")

eb_file <- file.path(root, "outputs", "evidence_base", "evidence_base.json")
if (!file.exists(eb_file)) stop("Run scripts/50_build_evidence_base.R first (", eb_file, " missing).")
eb <- jsonlite::fromJSON(eb_file)
for (n in c("studies", "findings", "estimates")) {
  df <- eb[[n]]
  for (c in names(df)) if (is.list(df[[c]])) df[[c]] <- vapply(df[[c]], function(x) paste(unlist(x), collapse = ";"), "")
  eb[[n]] <- df
}

ov_file <- file.path(root, "data", "capability_space", "curated", "preservation_overrides.csv")
overrides_all <- if (file.exists(ov_file)) read.csv(ov_file, colClasses = "character", na.strings = "") else NULL
if (!is.null(overrides_all)) {
  overrides_all$refs[is.na(overrides_all$refs)] <- ""
  bad <- setdiff(overrides_all$evidence_status, cfg$vocab$evidence_status)
  if (length(bad)) stop("Override evidence_status not in vocab: ", paste(bad, collapse = ", "))
  refs <- unlist(strsplit(overrides_all$refs[nzchar(overrides_all$refs)], ";"))
  if (length(setdiff(refs, eb$studies$study_id))) stop("Override refs not in Evidence Base: ",
                                                        paste(setdiff(refs, eb$studies$study_id), collapse = ", "))
  if ("technology" %in% names(overrides_all)) {
    bt <- setdiff(overrides_all$technology[!is.na(overrides_all$technology) & nzchar(overrides_all$technology)],
                  names(cfg$technologies))
    if (length(bt)) stop("Override technology not in module.yml technologies: ", paste(bt, collapse = ", "))
  }
}

run_registry <- function(tech) {
  spec <- cs_tech_spec(cfg, tech, "registry")
  if (is.null(spec)) stop("Missing config/capability_space/technologies/", tech, "/registry.yml")
  tcfg <- cfg$technologies[[tech]]
  ch <- spec$charts
  # Grid charts carry a coverage caveat under the source line.
  caption <- if (is.null(ch$coverage)) ch$caption else
    paste(c(ch$caption, strwrap(ch$coverage, 150)), collapse = "\n")
  out_dir <- function(sub) {
    d <- if (nzchar(spec$out_subdir)) cs_path(cfg, "diagnostics", spec$out_subdir, sub) else cs_path(cfg, "diagnostics", sub)
    dir.create(d, recursive = TRUE, showWarnings = FALSE); d
  }
  cat(sprintf("\n--- registry diagnostics: %s (%s) ---\n", tech, tcfg$label))

  cmatrix <- rt(spec$tables$matrix)
  ice_ev <- rt(spec$tables$transition_summary)
  ice_ev$n_activities <- as.integer(ice_ev$n_activities)
  link_files <- sort(unique(unlist(lapply(unlist(spec$literature_links), function(g) Sys.glob(file.path(lit_dir, g))))))
  links <- if (length(link_files)) do.call(rbind, lapply(link_files, read.csv, colClasses = "character", na.strings = "")) else {
    tmpl <- sort(Sys.glob(file.path(lit_dir, "links_*.csv")))
    if (!length(tmpl)) stop("No literature link file to take the column layout from in ", lit_dir)
    read.csv(tmpl[1], colClasses = "character", na.strings = "", nrows = 1)[0, ]
  }
  missing_f <- setdiff(links$finding_id, eb$findings$finding_id)
  if (length(missing_f)) stop("Links cite findings not in the Evidence Base: ", paste(missing_f, collapse = ", "))

  # --- Output B ---------------------------------------------------------------------------------------
  dB <- out_dir("B_capability_map")
  cmap <- cs_capability_map(cmatrix, capabilities, relation_col = spec$relation_column, out_col = spec$map_relations_column)
  wcsv(cmap, dB, "capability_map.csv")
  wcsv(cmatrix, dB, "activity_capability_matrix.csv")
  fam <- unique(capabilities[capabilities$level == "family", c("capability_id", "name")])
  cmatrix$family <- fam$name[match(cmatrix$family_id, fam$capability_id)]
  cmatrix$cap_label <- paste(cmatrix$capability_id, substr(cmatrix$capability_name, 1, 45))
  cmatrix$act_label <- paste(cmatrix$activity_id, substr(cmatrix$industrial_process, 1, 40))
  cmatrix$essentiality <- factor(cmatrix$essentiality, levels = cfg$vocab$essentiality)
  cmatrix$relation <- cmatrix[[spec$relation_column]]
  pB <- ggplot(cmatrix, aes(x = act_label, y = cap_label, fill = relation)) +
    geom_tile(aes(alpha = essentiality), colour = "white") +
    scale_alpha_manual(values = c(essential = 1, complementary = 0.6, substitutable = 0.3), drop = FALSE) +
    scale_fill_manual(values = cs_transition_palette(tcfg$transition_values), na.value = "grey80") +
    facet_grid(family ~ ., scales = "free_y", space = "free_y") +
    labs(title = ch$B_title, subtitle = ch$B_subtitle, x = NULL, y = NULL, fill = ch$B_fill,
         alpha = "Essentiality", caption = caption) +
    theme_minimal(base_size = 8) +
    theme(axis.text.x = element_text(angle = 60, hjust = 1), strip.text.y = element_text(angle = 0, hjust = 0),
          panel.grid = element_blank())
  ggsave(file.path(dB, "B1_activity_capability_map.png"), pB, width = ch$B_size[[1]], height = ch$B_size[[2]],
         dpi = 150, bg = "white")
  cat("Output B:", nrow(cmap), "capabilities across", length(unique(cmatrix$activity_id)), "activities\n")

  # --- Output H ---------------------------------------------------------------------------------------
  dH <- out_dir("H_evidence_inventory")
  inv <- cs_evidence_inventory(links, eb$studies, eb$findings, eb$estimates)
  wcsv(inv, dH, "evidence_inventory.csv")
  if (nrow(inv)) {
    summ <- cs_evidence_summary(inv)
    wcsv(summ, dH, "evidence_inventory_summary.csv")
    summ$causal_credibility <- factor(summ$causal_credibility, levels = rev(c("credible_causal", "plausibly_causal",
      "structural_model", "descriptive_correlation", "qualitative", "theoretical")))
    pH <- ggplot(summ, aes(x = n_links, y = category, fill = causal_credibility)) + geom_col() +
      scale_fill_manual(values = c(credible_causal = "#1B4965", plausibly_causal = "#5FA8D3", structural_model = "#62B6CB",
                                   descriptive_correlation = "#CAE9FF", qualitative = "#E0E0E0", theoretical = "#F2E8CF")) +
      labs(title = "Output H. Literature relationship links by category and research design",
           subtitle = sprintf("%d links to %d studies; %d carry a recorded estimate; %d flag a conflicting finding.",
                              nrow(inv), length(unique(inv$study_id)), sum(inv$has_estimate),
                              sum(!is.na(inv$conflicts_with) & nzchar(inv$conflicts_with))),
           x = "Relationship links", y = NULL, fill = "Design", caption = caption) +
      theme_minimal(base_size = 9)
    ggsave(file.path(dH, "H1_evidence_by_category.png"), pH, width = 10, height = 5.5, dpi = 150, bg = "white")
  } else {
    # Empty state: header-only files, a candidate list (not screened, not linked) and a README saying so.
    wcsv(cs_evidence_inventory_empty(c("category", "causal_credibility", "n_links", "n_studies", "n_with_estimate",
                                       "n_flagged_conflict")), dH, "evidence_inventory_summary.csv")
    cand <- spec$candidate_studies
    cand_df <- if (length(cand)) do.call(rbind, lapply(cand, function(x) data.frame(
      title = x$title, publisher = x$publisher, year = as.character(x$year),
      relationship_types = x$relationship_types, note = x$note, status = "candidate_not_screened"))) else
      cs_evidence_inventory_empty(c("title", "publisher", "year", "relationship_types", "note", "status"))
    wcsv(cand_df, dH, "candidate_studies.csv")
    stale <- file.path(dH, "H1_evidence_by_category.png")
    if (file.exists(stale)) file.remove(stale)
    writeLines(c(
      sprintf("# Output H (%s): evidence inventory, empty state", tech), "",
      sprintf("No literature relationship link for the %s pilot exists yet, so `evidence_inventory.csv` and", tcfg$label),
      "`evidence_inventory_summary.csv` carry the column layout of the auto inventory and no rows. No chart is drawn.", "",
      "The auto pilot's links are not reused: they come from automotive and general-manufacturing studies, and",
      "inheriting them through capability families would overstate what is known about grid equipment.", "",
      sprintf("`candidate_studies.csv` lists %d studies a reviewer could screen for links", nrow(cand_df)),
      sprintf("(config/capability_space/technologies/%s/registry.yml, candidate_studies). They are not in the", tech),
      "Evidence Base and no link has been made to them; verify each citation before adding it. To add links: enter",
      sprintf("the study in the Evidence Base (scripts/50), write data/capability_space/literature/links_%s_*.csv", tech),
      "and list the glob under literature_links in the registry spec.", "",
      "Descriptive only: no scores, no recommendations."), file.path(dH, "README.md"))
  }
  cat("Output H:", nrow(inv), "links,", length(unique(inv$study_id)), "studies\n")

  # --- Output I ---------------------------------------------------------------------------------------
  dI <- out_dir("I_preservation_matrix")
  links$effect_sign <- eb$findings$effect_sign[match(links$finding_id, eb$findings$finding_id)]
  pspec <- spec$preservation
  dims <- cs_preservation_dimensions(pspec$focal_dimension)
  keep_ids <- if (isTRUE(pspec$restrict_to_required)) cs_required_capability_ids(cmatrix, capabilities) else NULL
  if (length(tcfg$exclude_capabilities))
    keep_ids <- setdiff(if (is.null(keep_ids)) capabilities$capability_id else keep_ids, unlist(tcfg$exclude_capabilities))
  overrides <- cs_preservation_overrides_for(overrides_all, tech)
  pmat <- function(tags) cs_preservation_matrix(capabilities, links, ice_ev, overrides, auto_domains = unlist(tcfg$focal_domains),
    focal_dimension = pspec$focal_dimension, focal_label = pspec$focal_label, relation_label = pspec$relation_label,
    relation_basis = pspec$relation_basis, capability_ids = keep_ids, tags = tags)
  # Draft capability-level resolution of the family tags (AI-drafted, adversarially checked, awaiting expert review);
  # named by the technology's spec (auto only: the grid pilot has no literature links).
  tags <- NULL
  if (!is.null(pspec$link_capability_tags)) {
    tag_file <- file.path(lit_dir, pspec$link_capability_tags)
    if (!file.exists(tag_file)) stop("Missing link tag file: ", tag_file)
    tags <- read.csv(tag_file, colClasses = "character", na.strings = "")
    tags$capability_ids[is.na(tags$capability_ids)] <- ""
    tag_issues <- cs_validate_link_tags(tags, links, capabilities)
    if (nrow(tag_issues)) { print(tag_issues); stop(basename(tag_file), " has ", nrow(tag_issues), " problem(s)") }
  }
  pm <- pmat(tags)
  pm$name <- capabilities$name[match(pm$capability_id, capabilities$capability_id)]
  if (!is.null(tags)) {
    # What the draft tags change relative to pure family inheritance (cells, not scores).
    pm0 <- pmat(NULL)
    k <- match(paste(pm$capability_id, pm$dimension), paste(pm0$capability_id, pm0$dimension))
    chg <- pm$link_ids != pm0$link_ids[k] | pm$evidence_status != pm0$evidence_status[k]
    eff <- data.frame(capability_id = pm$capability_id, name = pm$name, dimension = pm$dimension,
                      status_family_only = pm0$evidence_status[k], status_with_tags = pm$evidence_status,
                      links_family_only = pm0$link_ids[k], links_with_tags = pm$link_ids, basis = pm$basis)[chg, ]
    wcsv(eff, dI, "preservation_tag_effect.csv")
    cat("Draft tags:", nrow(tags), "(link, family) pairs;", sum(tags$resolution == "specific"), "specific;",
        sum(chg), "cells change,", sum(chg & pm$evidence_status != pm0$evidence_status[k]), "change status\n")
  }
  wcsv(pm, dI, "preservation_matrix_long.csv")
  wide <- cs_preservation_wide(pm, dims)
  wide$name <- capabilities$name[match(wide$capability_id, capabilities$capability_id)]
  wcsv(wide[, c("capability_id", "name", dims)], dI, "preservation_matrix_wide.csv")
  st <- as.data.frame(table(dimension = pm$dimension, evidence_status = pm$evidence_status))
  wcsv(st[st$Freq > 0, ], dI, "preservation_status_counts.csv")
  pmc <- pm[pm$level == "capability", ]
  pmc$label <- paste(pmc$capability_id, substr(pmc$name, 1, 42))
  pmc$dimension <- factor(pmc$dimension, levels = dims)
  pmc$evidence_status <- factor(pmc$evidence_status, levels = c("measured", "partially_evidenced", "contested", "hypothesized", "unknown"))
  pI <- ggplot(pmc, aes(x = dimension, y = label, fill = evidence_status)) + geom_tile(colour = "white") +
    geom_point(data = pmc[pmc$curated, ], shape = 4, size = 1.4, show.legend = FALSE) +
    scale_fill_manual(values = c(measured = "#1B4965", partially_evidenced = "#5FA8D3", contested = "#E9C46A",
                                 hypothesized = "#E0E0E0", unknown = "#FFFFFF"), drop = FALSE) +
    scale_y_discrete(limits = rev) +
    labs(title = ch$I_title, subtitle = ch$I_subtitle, x = NULL, y = NULL, fill = "Evidence status",
         caption = caption) +
    theme_minimal(base_size = 8) + theme(axis.text.x = element_text(angle = 35, hjust = 1), panel.grid = element_blank())
  ggsave(file.path(dI, "I1_preservation_evidence_status.png"), pI, width = ch$I_size[[1]], height = ch$I_size[[2]],
         dpi = 150, bg = "white")
  cat("Output I:", nrow(pm), "cells,", sum(pm$curated), "curated overrides\n")
  print(table(pm$dimension, pm$evidence_status))
  invisible(NULL)
}

for (tech in techs) run_registry(tech)
