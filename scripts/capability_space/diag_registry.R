# Industrial Capability Space: registry diagnostics.
#   Output B  capability map of the US auto/EV pilot (which capabilities each activity needs, how the ICE-to-EV
#             shift touches them, how well each mapping is supported)
#   Output H  quantitative evidence inventory (literature relationship links joined to Evidence Base studies,
#             findings and estimates; one row per link, conflicts kept side by side)
#   Output I  capability preservation research matrix (capability x dimension, evidence status and basis;
#             no scores, no aggregation across dimensions)
#
# Reads outputs/capability_space/tables/ (scripts/66), outputs/evidence_base/evidence_base.json (scripts/50) and
# data/capability_space/{literature,curated}/. Writes outputs/capability_space/diagnostics/{B,H,I}_*/.
# Run: Rscript scripts/capability_space/diag_registry.R   (after scripts/50 and scripts/66)

local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]))) else getwd()
  source(file.path(here, "..", "utils", "capability_space_io.R"))
})
root <- cs_find_root()
cfg <- cs_config(root)
cs_source_engine(root)
suppressPackageStartupMessages(library(ggplot2))

tables <- cs_path(cfg, "tables")
rt <- function(name) read.csv(file.path(tables, name), colClasses = "character", na.strings = "")
out_dir <- function(sub) { d <- cs_path(cfg, "diagnostics", sub); dir.create(d, recursive = TRUE, showWarnings = FALSE); d }
wcsv <- function(df, d, name) readr::write_csv(df, file.path(d, name), na = "")
note <- "Source: RMI NEIS Industrial Capability Space (pilot mapping and literature registry). Descriptive; no scores."

capabilities <- rt("capabilities.csv")
cmatrix <- rt("capability_matrix.csv")
# Output B is the auto pilot's map: extension technologies (GPE-, BES-, ROB-, DGV-, HPC- activities) are reported in
# X_extensibility and J_anchor_role (J3) instead.
cmatrix <- cmatrix[startsWith(cmatrix$activity_id, "ACT-"), ]
ice_ev <- rt("capability_ice_ev_summary.csv")
ice_ev$n_activities <- as.integer(ice_ev$n_activities)
links <- do.call(rbind, lapply(sort(Sys.glob(file.path(root, "data", "capability_space", "literature", "links_*.csv"))),
                               read.csv, colClasses = "character", na.strings = ""))
eb_file <- file.path(root, "outputs", "evidence_base", "evidence_base.json")
if (!file.exists(eb_file)) stop("Run scripts/50_build_evidence_base.R first (", eb_file, " missing).")
eb <- jsonlite::fromJSON(eb_file)
for (n in c("studies", "findings", "estimates")) {
  df <- eb[[n]]
  for (c in names(df)) if (is.list(df[[c]])) df[[c]] <- vapply(df[[c]], function(x) paste(unlist(x), collapse = ";"), "")
  eb[[n]] <- df
}
missing_f <- setdiff(links$finding_id, eb$findings$finding_id)
if (length(missing_f)) stop("Links cite findings not in the Evidence Base: ", paste(missing_f, collapse = ", "))

# --- Output B -----------------------------------------------------------------------------------------
dB <- out_dir("B_capability_map")
cmap <- cs_capability_map(cmatrix, capabilities)
wcsv(cmap, dB, "capability_map.csv")
wcsv(cmatrix, dB, "activity_capability_matrix.csv")
fam <- unique(capabilities[capabilities$level == "family", c("capability_id", "name")])
cmatrix$family <- fam$name[match(cmatrix$family_id, fam$capability_id)]
cmatrix$cap_label <- paste(cmatrix$capability_id, substr(cmatrix$capability_name, 1, 45))
cmatrix$act_label <- paste(cmatrix$activity_id, substr(cmatrix$industrial_process, 1, 40))
cmatrix$essentiality <- factor(cmatrix$essentiality, levels = cfg$vocab$essentiality)
pB <- ggplot(cmatrix, aes(x = act_label, y = cap_label, fill = ice_ev_relation)) +
  geom_tile(aes(alpha = essentiality), colour = "white") +
  scale_alpha_manual(values = c(essential = 1, complementary = 0.6, substitutable = 0.3), drop = FALSE) +
  scale_fill_manual(values = c(shared = "#7A8B99", ev_increasing = "#2E86AB", ev_new = "#1B998B",
                               ice_declining = "#E07A5F", not_vehicle_specific = "#C9B79C"), na.value = "grey80") +
  facet_grid(family ~ ., scales = "free_y", space = "free_y") +
  labs(title = "Output B. Capabilities required by US auto/EV production activities",
       subtitle = "Colour: how the ICE-to-EV shift touches the requirement. Shade: essentiality. Curated mapping, not measured.",
       x = NULL, y = NULL, fill = "ICE/EV relation", alpha = "Essentiality", caption = note) +
  theme_minimal(base_size = 8) +
  theme(axis.text.x = element_text(angle = 60, hjust = 1), strip.text.y = element_text(angle = 0, hjust = 0),
        panel.grid = element_blank())
ggsave(file.path(dB, "B1_activity_capability_map.png"), pB, width = 13, height = 15, dpi = 150, bg = "white")
cat("Output B:", nrow(cmap), "capabilities across", length(unique(cmatrix$activity_id)), "activities\n")

# --- Output H -----------------------------------------------------------------------------------------
dH <- out_dir("H_evidence_inventory")
inv <- cs_evidence_inventory(links, eb$studies, eb$findings, eb$estimates)
wcsv(inv, dH, "evidence_inventory.csv")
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
       x = "Relationship links", y = NULL, fill = "Design", caption = note) +
  theme_minimal(base_size = 9)
ggsave(file.path(dH, "H1_evidence_by_category.png"), pH, width = 10, height = 5.5, dpi = 150, bg = "white")
cat("Output H:", nrow(inv), "links,", length(unique(inv$study_id)), "studies\n")

# --- Output I -----------------------------------------------------------------------------------------
dI <- out_dir("I_preservation_matrix")
links$effect_sign <- eb$findings$effect_sign[match(links$finding_id, eb$findings$finding_id)]
ov_file <- file.path(root, "data", "capability_space", "curated", "preservation_overrides.csv")
overrides <- if (file.exists(ov_file)) read.csv(ov_file, colClasses = "character", na.strings = "") else NULL
if (!is.null(overrides)) {
  overrides$refs[is.na(overrides$refs)] <- ""
  bad <- setdiff(overrides$evidence_status, cfg$vocab$evidence_status)
  if (length(bad)) stop("Override evidence_status not in vocab: ", paste(bad, collapse = ", "))
  refs <- unlist(strsplit(overrides$refs[nzchar(overrides$refs)], ";"))
  if (length(setdiff(refs, eb$studies$study_id))) stop("Override refs not in Evidence Base: ",
                                                        paste(setdiff(refs, eb$studies$study_id), collapse = ", "))
}
# Draft capability-level resolution of the family tags (AI-drafted, adversarially checked, awaiting expert review).
tag_file <- file.path(root, "data", "capability_space", "literature", "link_capability_tags.csv")
tags <- if (file.exists(tag_file)) read.csv(tag_file, colClasses = "character", na.strings = "") else NULL
if (!is.null(tags)) {
  tags$capability_ids[is.na(tags$capability_ids)] <- ""
  tag_issues <- cs_validate_link_tags(tags, links, capabilities)
  if (nrow(tag_issues)) { print(tag_issues); stop("link_capability_tags.csv has ", nrow(tag_issues), " problem(s)") }
}
pm <- cs_preservation_matrix(capabilities, links, ice_ev, overrides, tags = tags)
pm$name <- capabilities$name[match(pm$capability_id, capabilities$capability_id)]
if (!is.null(tags)) {
  # What the draft tags change relative to pure family inheritance (cells, not scores).
  pm0 <- cs_preservation_matrix(capabilities, links, ice_ev, overrides)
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
wide <- cs_preservation_wide(pm)
wide$name <- capabilities$name[match(wide$capability_id, capabilities$capability_id)]
wcsv(wide[, c("capability_id", "name", CS_PRESERVATION_DIMENSIONS)], dI, "preservation_matrix_wide.csv")
st <- as.data.frame(table(dimension = pm$dimension, evidence_status = pm$evidence_status))
wcsv(st[st$Freq > 0, ], dI, "preservation_status_counts.csv")
pmc <- pm[pm$level == "capability", ]
pmc$label <- paste(pmc$capability_id, substr(pmc$name, 1, 42))
pmc$dimension <- factor(pmc$dimension, levels = CS_PRESERVATION_DIMENSIONS)
pmc$evidence_status <- factor(pmc$evidence_status, levels = c("measured", "partially_evidenced", "contested", "hypothesized", "unknown"))
pI <- ggplot(pmc, aes(x = dimension, y = label, fill = evidence_status)) + geom_tile(colour = "white") +
  geom_point(data = pmc[pmc$curated, ], shape = 4, size = 1.4, show.legend = FALSE) +
  scale_fill_manual(values = c(measured = "#1B4965", partially_evidenced = "#5FA8D3", contested = "#E9C46A",
                               hypothesized = "#E0E0E0", unknown = "#FFFFFF"), drop = FALSE) +
  scale_y_discrete(limits = rev) +
  labs(title = "Output I. Capability preservation research matrix: state of evidence",
       subtitle = "Each cell says what is known, not how much a capability is worth. x = curated override. Family-level links reach the capabilities named in the draft tag file, else the whole family.",
       x = NULL, y = NULL, fill = "Evidence status", caption = note) +
  theme_minimal(base_size = 8) + theme(axis.text.x = element_text(angle = 35, hjust = 1), panel.grid = element_blank())
ggsave(file.path(dI, "I1_preservation_evidence_status.png"), pI, width = 11, height = 12, dpi = 150, bg = "white")
cat("Output I:", nrow(pm), "cells,", sum(pm$curated), "curated overrides\n")
print(table(pm$dimension, pm$evidence_status))
