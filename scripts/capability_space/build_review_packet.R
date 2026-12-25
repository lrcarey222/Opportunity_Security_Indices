# Industrial Capability Space: expert review packet (backlog #3 and #4).
#
# Every capability, activity requirement and draft capability-level literature tag in the module is AI-drafted
# (status "draft"). This script writes one workbook for sector experts to accept, revise or reject them:
#   README             what to review and how decisions are applied
#   Capabilities       families, capabilities and manifestations (definitions, skills, assets, processes)
#   Requirements       activity x capability requirements of the US auto/EV and grid equipment pilots and the draft
#                      extensions (column technology)
#   Link tags          draft resolution of family-level literature links to capabilities, with the link summary
#   Overrides          curated preservation-matrix overrides
# Reviewer columns (decision dropdown, suggested change, comment, reviewer, date) are blank. Decisions are applied
# by editing the source files named in the README; nothing reads the workbook back automatically.
#
# Reads outputs/capability_space/tables/ (scripts/66) and data/capability_space/{literature,curated}/.
# Writes outputs/capability_space/review/capability_space_review_packet.xlsx.
# Run: Rscript scripts/capability_space/build_review_packet.R   (after scripts/66; needs openxlsx)

local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]))) else getwd()
  source(file.path(here, "..", "utils", "capability_space_io.R"))
})
root <- cs_find_root()
cfg <- cs_config(root)
if (!requireNamespace("openxlsx", quietly = TRUE)) stop("build_review_packet.R needs the openxlsx package.")

tables <- cs_path(cfg, "tables")
rt <- function(name) read.csv(file.path(tables, name), colClasses = "character", na.strings = "")
lit <- file.path(root, "data", "capability_space", "literature")

caps <- rt("capabilities.csv")
apps <- rt("capability_applications.csv")
acts <- rt("pilot_activities.csv")
links <- do.call(rbind, lapply(sort(Sys.glob(file.path(lit, "links_*.csv"))), read.csv, colClasses = "character",
                               na.strings = ""))
tag_file <- file.path(lit, "link_capability_tags.csv")
tags <- if (file.exists(tag_file)) read.csv(tag_file, colClasses = "character", na.strings = "") else NULL
ov_file <- file.path(root, "data", "capability_space", "curated", "preservation_overrides.csv")
overrides <- if (file.exists(ov_file)) read.csv(ov_file, colClasses = "character", na.strings = "") else NULL

DECISIONS <- c("accept", "revise", "reject", "unsure")
reviewer_cols <- c("decision", "suggested_change", "comment", "reviewer", "review_date")
add_reviewer <- function(df) { for (c in reviewer_cols) df[[c]] <- NA_character_; df }

fam_name <- setNames(caps$name[caps$level == "family"], caps$capability_id[caps$level == "family"])
cap_sheet <- caps[, c("capability_id", "level", "family_id", "parent_id", "name", "definition", "knowledge_skills",
                      "equipment_assets", "processes", "applications", "transferability_status",
                      "transferability_evidence", "granularity_note", "references", "status")]
cap_sheet <- add_reviewer(cap_sheet[order(cap_sheet$family_id, cap_sheet$capability_id), ])

req <- merge(apps, acts[, c("activity_id", "name", "vehicle_scope")], by = "activity_id", all.x = TRUE)
req$capability_name <- caps$name[match(req$capability_id, caps$capability_id)]
req_sheet <- add_reviewer(req[order(req$activity_id, req$capability_id),
  c("mapping_id", "technology", "activity_id", "name", "vehicle_scope", "capability_id", "capability_name", "industrial_process",
    "requirement_nature", "essentiality", "ice_ev_relation", "transition_relation", "evidence", "evidence_refs", "basis", "confidence", "notes")])
names(req_sheet)[names(req_sheet) == "name"] <- "activity_name"

tag_sheet <- NULL
if (!is.null(tags)) {
  t <- merge(tags, links[, c("link_id", "study_id", "relationship_type", "independent_variable", "dependent_variable",
                             "mechanism", "causal_credibility")], by = "link_id", all.x = TRUE)
  t$family_name <- unname(fam_name[t$family_id])
  t$capability_names <- vapply(strsplit(ifelse(is.na(t$capability_ids), "", t$capability_ids), ";"), function(ids)
    paste(caps$name[match(ids, caps$capability_id)], collapse = "; "), "")
  tag_sheet <- add_reviewer(t[order(t$family_id, t$link_id),
    c("link_id", "study_id", "family_id", "family_name", "resolution", "capability_ids", "capability_names", "basis",
      "confidence", "tag_status", "verifier_note", "relationship_type", "independent_variable", "dependent_variable",
      "mechanism", "causal_credibility")])
}

readme <- data.frame(item = c(
  "What this is",
  "Why review",
  "How to review",
  "Decision values",
  "Capabilities sheet",
  "Requirements sheet",
  "Link tags sheet",
  "Overrides sheet",
  "How decisions are applied",
  "Not in scope"),
  text = c(
  "Review packet for the Industrial Capability Space module (US auto/EV and grid equipment pilots plus the draft technology extensions). Built by scripts/capability_space/build_review_packet.R.",
  "Every capability, requirement and literature tag here was drafted with AI from engineering and economics literature and checked only by AI. Outputs B (capability map) and I (preservation matrix) depend on them. Nothing feeds the AIB Explorer before this review.",
  "Fill the decision column on each row you look at; use suggested_change for the exact new text or ids and comment for reasoning. Leave rows you did not review blank. Add your name or initials and the date.",
  "accept = correct as written; revise = right idea, change as suggested; reject = remove (say why); unsure = needs another reviewer.",
  "One row per family, capability and manifestation. Check the definition, the boundary with neighbouring capabilities, the knowledge/assets/processes lists and the transferability status. Source: data/capability_space/ontology/*.yml.",
  "One row per activity x capability requirement. Check whether the activity really needs the capability, essentiality (essential/complementary/substitutable) and the transition relation (ice_ev_relation: ICE to EV, auto pilot; transition_relation: the technology's own axis, e.g. legacy to modernized grid). Source: data/capability_space/mappings/*.yml.",
  "Each literature link was tagged with capability families. The draft resolves each (link, family) pair: specific = the evidence speaks to the listed capabilities only; family_general = it applies to the whole family; family_tag_doubtful = the family tag itself looks wrong. tag_status says whether an AI verifier accepted, revised or was unsure. Source: data/capability_space/literature/link_capability_tags.csv.",
  "Curated cells of the preservation matrix that replace the derived status. Source: data/capability_space/curated/preservation_overrides.csv.",
  "The module team edits the source files above, sets status from draft to reviewed where accepted, records the reviewer, and reruns scripts/66 and scripts/67. The workbook is not read back automatically.",
  "No scores, rankings or policy recommendations are being reviewed: the module does not produce them."))

wb <- openxlsx::createWorkbook()
hdr <- openxlsx::createStyle(textDecoration = "bold", fgFill = "#1B4965", fontColour = "#FFFFFF", wrapText = TRUE,
                             valign = "top")
wrap <- openxlsx::createStyle(wrapText = TRUE, valign = "top")
rev_fill <- openxlsx::createStyle(fgFill = "#FFF6D5", wrapText = TRUE, valign = "top")
add_sheet <- function(name, df, widths) {
  openxlsx::addWorksheet(wb, name)
  openxlsx::writeData(wb, name, df, headerStyle = hdr, keepNA = FALSE)
  n <- nrow(df)
  if (n) {
    openxlsx::addStyle(wb, name, wrap, rows = 2:(n + 1), cols = seq_along(df), gridExpand = TRUE)
    rc <- which(names(df) %in% reviewer_cols)
    if (length(rc)) {
      openxlsx::addStyle(wb, name, rev_fill, rows = 2:(n + 1), cols = rc, gridExpand = TRUE)
      dc <- which(names(df) == "decision")
      if (length(dc)) openxlsx::dataValidation(wb, name, cols = dc, rows = 2:(n + 1), type = "list",
                                               value = sprintf('"%s"', paste(DECISIONS, collapse = ",")))
    }
  }
  openxlsx::setColWidths(wb, name, cols = seq_along(df), widths = widths(names(df)))
  openxlsx::freezePane(wb, name, firstActiveRow = 2, firstActiveCol = if (name == "README") 1 else 2)
}
w_default <- function(nm) ifelse(nm %in% c("definition", "knowledge_skills", "equipment_assets", "processes",
  "transferability_evidence", "granularity_note", "references", "industrial_process", "evidence", "notes", "basis",
  "verifier_note", "independent_variable", "dependent_variable", "mechanism", "suggested_change", "comment", "text",
  "capability_names", "note"), 45, ifelse(nm %in% c("name", "activity_name", "capability_name", "family_name"), 30, 16))
add_sheet("README", readme, function(nm) ifelse(nm == "text", 110, 24))
add_sheet("Capabilities", cap_sheet, w_default)
add_sheet("Requirements", req_sheet, w_default)
if (!is.null(tag_sheet)) add_sheet("Link tags", tag_sheet, w_default)
if (!is.null(overrides)) add_sheet("Overrides", add_reviewer(overrides), w_default)

out <- cs_path(cfg, "review")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
f <- file.path(out, "capability_space_review_packet.xlsx")
openxlsx::saveWorkbook(wb, f, overwrite = TRUE)
cat(sprintf("Wrote %s: %d capability rows, %d requirements, %d link tags, %d overrides\n", f, nrow(cap_sheet),
            nrow(req_sheet), if (is.null(tag_sheet)) 0L else nrow(tag_sheet), if (is.null(overrides)) 0L else nrow(overrides)))
