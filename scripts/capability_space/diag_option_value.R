# Industrial Capability Space diagnostics, Output J3 (anchor role): option value of the US auto pilot's
# capabilities. For each non-auto technology mapped onto the capability registry (grid_activities.yml,
# extension_*.yml), how many of its requirements name a capability an auto pilot activity (ACT-*) already requires, and how many requirements
# the registry cannot describe at all (unmapped_requirements). Descriptive counts; no score.
# Pure helpers: R/capability_space/cs_option_value.R (+ cs_extend.R, cs_ontology.R, cs_schema.R).
#
# Reads the mapping YAMLs directly (not capability_applications.csv), so it reflects mapping files added since
# the last scripts/66 build.
#
# Usage (from the repo root):
#   Rscript scripts/capability_space/diag_option_value.R
#
# Inputs:  data/capability_space/mappings/*.yml, outputs/capability_space/tables/capabilities.csv
# Outputs: outputs/capability_space/diagnostics/J_anchor_role/J3_option_value_by_requirement.csv,
#          J3_option_value_by_technology.csv, J3_option_value.png, README_J3.md

suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
})

root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  start <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]), mustWork = FALSE)) else getwd()
  d <- normalizePath(start, winslash = "/", mustWork = FALSE)
  while (dirname(d) != d && !file.exists(file.path(d, "scripts", "utils", "capability_space_io.R"))) d <- dirname(d)
  d
})
source(file.path(root, "scripts", "utils", "capability_space_io.R"))
cfg <- cs_config(cs_find_root(root))
# Source only the helpers this script needs (other workstreams add R/capability_space files concurrently).
for (f in c("cs_schema.R", "cs_ontology.R", "cs_extend.R", "cs_option_value.R")) source(file.path(cfg$root, "R", "capability_space", f))

say <- function(...) message("[diag_option_value] ", ...)
J_DIR <- cs_path(cfg, "diagnostics", "J_anchor_role")
dir.create(J_DIR, recursive = TRUE, showWarnings = FALSE)
AUTO <- "ACT"

# ---- Inputs -------------------------------------------------------------------------------------------------
map_files <- sort(list.files(file.path(cfg$root, cfg$paths$mappings), pattern = "\\.ya?ml$", full.names = TRUE))
maps <- lapply(map_files, yaml::read_yaml)
names(maps) <- basename(map_files)
maps <- maps[vapply(maps, function(y) length(y$activities) > 0, logical(1))]
say("mapping files: ", paste(names(maps), collapse = ", "))

caps <- fread(file.path(cfg$root, cfg$paths$tables, "capabilities.csv"), select = c("capability_id", "level", "name"))
act <- cs_compile_activities(list(activities = unlist(lapply(maps, `[[`, "activities"), recursive = FALSE)))
apps <- act$applications
if (anyDuplicated(apps$mapping_id)) stop("duplicate mapping_id across mapping files")
bad <- setdiff(apps$capability_id, caps$capability_id[caps$level != "family"])
if (length(bad)) stop("capability ids not in capabilities.csv (or family level): ", paste(bad, collapse = ", "))

# File-level metadata: technology prefix, label from the file name, the header's own status line.
meta <- rbindlist(lapply(names(maps), function(nm) {
  hdr <- readLines(map_files[basename(map_files) == nm], n = 25, warn = FALSE)
  st <- grep("^#\\s*status:", hdr, ignore.case = TRUE, value = TRUE)[1]
  st <- if (is.na(st)) NA_character_ else sub("[.]+$", "", trimws(sub("^#\\s*status:\\s*", "", st, ignore.case = TRUE)))
  # technologies with a module.yml entry (the grid pilot) use its label without the country; the others the file name
  spec <- cfg$technologies[[if (is.null(maps[[nm]]$technology)) "auto" else maps[[nm]]$technology]]
  lab <- if (!is.null(spec$label)) sub("^US ", "", spec$label) else gsub("_", " ", sub("^extension_", "", sub("\\.ya?ml$", "", nm)))
  lab <- paste0(toupper(substr(lab, 1, 1)), substring(lab, 2))
  px <- unique(cs_activity_prefix(vapply(maps[[nm]]$activities, `[[`, "", "id")))
  data.table(file = nm, technology = px, technology_label = lab, mapping_status = st)
}))
if (anyDuplicated(meta$technology)) stop("an activity prefix appears in more than one mapping file")

# ---- Classification -----------------------------------------------------------------------------------------
req <- as.data.table(cs_option_value_requirements(apps, auto_prefix = AUTO))
un <- cs_option_value_unmapped(maps)
un$recorded <- un$recorded[un$recorded$technology != AUTO, ]
tech <- as.data.table(cs_option_value_by_technology(as.data.frame(req), un))

req[caps, capability_name := i.name, on = "capability_id"]
req[meta, `:=`(technology_label = i.technology_label, mapping_status = i.mapping_status), on = "technology"]
req[, row_type := "mapped_requirement"]
unr <- as.data.table(un$rows)[technology != AUTO]
unr[meta, `:=`(technology_label = i.technology_label, mapping_status = i.mapping_status), on = "technology"]
unr <- unr[, .(technology, technology_label, mapping_status, activity_id, row_type = "unmapped_requirement",
               option_value_class = "unmapped", need, nearest_existing_cap, why_not_covered)]
by_req <- rbind(req, unr, fill = TRUE)
lead <- c("technology", "technology_label", "mapping_status", "activity_id", "row_type", "capability_id", "capability_name",
          "base_capability", "essentiality", "option_value_class")
setcolorder(by_req, c(lead, setdiff(names(by_req), lead)))
by_req[, cls_order := match(option_value_class, c(cs_option_value_classes(), "unmapped"))]
setorder(by_req, technology, activity_id, cls_order, capability_id, na.last = TRUE)
by_req[, cls_order := NULL]

tech <- merge(meta[technology != AUTO, .(technology, technology_label, mapping_status, file)], tech, by = "technology")
setcolorder(tech, c("technology", "technology_label", "mapping_status", "file"))
n_auto_act <- length(unique(apps$activity_id[startsWith(apps$activity_id, paste0(AUTO, "-"))]))
tech[, n_auto_activities_compared := n_auto_act]
# How much room the registry leaves for `not_in_auto`: the registry was built for the auto pilot, so most of its
# capabilities are required by some auto activity by construction.
reg_ids <- caps$capability_id[caps$level != "family"]
auto_ids <- unique(apps$capability_id[startsWith(apps$activity_id, paste0(AUTO, "-"))])
n_reg <- length(reg_ids); n_reg_auto <- sum(reg_ids %in% auto_ids)
n_reg_auto_base <- sum(cs_base_capability(reg_ids) %in% cs_base_capability(auto_ids))
tech[, `:=`(n_registry_capabilities = n_reg, n_registry_capabilities_required_by_auto = n_reg_auto)]
say("registry capabilities/manifestations: ", n_reg, "; required by an auto activity: ", n_reg_auto,
    "; sharing a base with one: ", n_reg_auto_base)

fwrite(by_req, file.path(J_DIR, "J3_option_value_by_requirement.csv"))
fwrite(tech, file.path(J_DIR, "J3_option_value_by_technology.csv"))
say("wrote ", nrow(by_req), " requirement rows (", nrow(req), " mapped, ", nrow(unr), " unmapped) and ",
    nrow(tech), " technology rows")

# ---- Figure: counts per technology, mapped classes plus the unmapped requirements ----------------------------
seg_levels <- c(cs_option_value_classes(), "unmapped")
seg_labels <- c(auto_anchored_essential = "Same capability, essential to an auto activity",
                same_capability = "Same capability, auto uses it only as non-essential",
                same_base_capability = "Same base capability only",
                not_in_auto = "Registry capability not used by auto",
                unmapped = "No registry capability (unmapped)")
seg_cols <- c(auto_anchored_essential = "#1757ac", same_capability = "#338ced", same_base_capability = "#84b9f3",
              not_in_auto = "#6f6f6f", unmapped = "#f47230")
for (k in seg_levels) if (!nrow(req[option_value_class == k]) && !nrow(unr[option_value_class == k]))
  seg_labels[k] <- paste0(seg_labels[k], " (none in any technology)")
cnt <- rbind(req[, .N, by = .(technology, option_value_class)],
             unr[, .N, by = .(technology, option_value_class)])
cnt <- merge(cnt, tech[, .(technology, technology_label, mapping_status, n_requirements, n_unmapped, unmapped_recorded)],
             by = "technology")
# Zero-count rows for classes no technology has, so the legend still shows them (no bar or label is drawn).
miss <- setdiff(seg_levels, cnt$option_value_class)
if (length(miss)) cnt <- rbind(cnt, cnt[rep(1L, length(miss))][, `:=`(option_value_class = miss, N = 0L)])
cnt[, seg := factor(option_value_class, levels = rev(seg_levels))]
tech[, ylab := sprintf("%s (%s)\n%d mapped requirements; unmapped: %s%s", technology_label, technology, n_requirements,
                       ifelse(unmapped_recorded, as.character(n_unmapped), "not recorded"),
                       ifelse(grepl("draft", mapping_status, ignore.case = TRUE), "; AI-drafted, not reviewed", ""))]
ord <- tech[order(-(n_auto_anchored_essential + n_same_capability) / n_requirements), technology]
cnt[tech, ylab := i.ylab, on = "technology"]
cnt[, ylab := factor(ylab, levels = rev(tech$ylab[match(ord, tech$technology)]))]
p <- ggplot(cnt, aes(x = N, y = ylab, fill = seg)) +
  geom_col(width = 0.62, colour = "white", linewidth = 0.6) +
  geom_text(data = function(d) d[d$N > 0, ], aes(label = N, colour = seg), position = position_stack(vjust = 0.5), size = 3.3, show.legend = FALSE) +
  scale_fill_manual(values = seg_cols[seg_levels], breaks = seg_levels, labels = seg_labels[seg_levels], name = NULL) +
  scale_colour_manual(values = c(auto_anchored_essential = "white", same_capability = "white", same_base_capability = "#191919",
                                 not_in_auto = "white", unmapped = "#191919"), guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.03))) +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
  labs(x = "Number of requirements (unweighted; one row per activity x capability, plus unmapped needs)", y = NULL,
       title = "How much of other technologies' requirements the US auto pilot's capabilities already name",
       subtitle = paste0("Each requirement of a non-auto technology mapped onto the capability registry, by whether one of the ",
                         n_auto_act, " auto pilot activities (ACT-*) requires the same capability.\n",
                         "Overlap is potential, not feasibility, and largely built in: ", n_reg_auto, " of the registry's ", n_reg,
                         " capabilities are auto pilot capabilities. AI-drafted mappings are not reviewed."),
       caption = "Source: Industrial Capability Space mapping files (data/capability_space/mappings); capability registry. Output J3.") +
  theme_minimal(base_size = 10) +
  theme(legend.position = "top", legend.justification = "left", panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank(), plot.title.position = "plot", plot.caption.position = "plot",
        axis.text.y = element_text(hjust = 0, colour = "#191919"), plot.subtitle = element_text(colour = "#666666"))
ggsave(file.path(J_DIR, "J3_option_value.png"), p, width = 11.5, height = 5.8, dpi = 150, bg = "white")

# ---- README --------------------------------------------------------------------------------------------------
pct <- function(x) ifelse(is.na(x), "n/a", sprintf("%.0f%%", 100 * x))
tline <- function(r) sprintf(
  "- **%s (%s)**, %s. %d activities, %d mapped requirements (%d essential), %d distinct capabilities. Same capability as an auto activity: %d (%s of mapped), of which essential to at least one auto activity: %d (%s). Same base capability only: %d (%s). Registry capability not used by auto: %d (%s). Unmapped requirements: %s%s. Low-confidence mappings: %d.",
  r$technology_label, r$technology, ifelse(is.na(r$mapping_status), "status not stated", paste0("status: ", r$mapping_status)),
  r$n_activities, r$n_requirements, r$n_essential_requirements, r$n_distinct_capabilities,
  r$n_auto_anchored_essential + r$n_same_capability, pct(r$share_of_mapped_auto_anchored_essential + r$share_of_mapped_same_capability),
  r$n_auto_anchored_essential, pct(r$share_of_mapped_auto_anchored_essential),
  r$n_same_base_capability, pct(r$share_of_mapped_same_base_capability),
  r$n_not_in_auto, pct(r$share_of_mapped_not_in_auto),
  ifelse(r$unmapped_recorded, as.character(r$n_unmapped), "not recorded (the file has no unmapped_requirements list; unknown, not zero)"),
  ifelse(r$unmapped_recorded, sprintf(" (%s of mapped + unmapped)", pct(r$share_of_listed_unmapped)), ""),
  r$n_low_confidence_mappings)
ess_line <- function(r) sprintf(
  "- %s: of %d essential requirements, %d name a capability essential to an auto activity, %d a capability auto uses only as non-essential, %d share only a base capability, %d are not used by auto.",
  r$technology, r$n_essential_requirements, r$n_essential_auto_anchored_essential, r$n_essential_same_capability,
  r$n_essential_same_base_capability, r$n_essential_not_in_auto)
not_auto <- req[option_value_class == "not_in_auto", .(n = .N, techs = paste(sort(unique(technology)), collapse = ", ")),
                by = .(capability_id, capability_name)][order(-n, capability_id)]
top_anchor <- req[option_value_class == "auto_anchored_essential", .(n = .N, techs = paste(sort(unique(technology)), collapse = ", ")),
                  by = .(capability_id, capability_name)][order(-n, capability_id)][seq_len(min(.N, 10))]
tr <- split(tech, seq_len(nrow(tech)))
readme <- c(
  "# J3. Option value: how much of other technologies' requirements the US auto pilot's capabilities already name",
  "",
  "**What is shown.**",
  "- `J3_option_value_by_requirement.csv`: one row per requirement of each non-auto technology mapped onto the capability registry (activity x capability, from `grid_activities.yml` and `extension_*.yml` in `data/capability_space/mappings/`), plus one row per `unmapped_requirements` entry (`row_type = unmapped_requirement`, with the nearest existing capability and why it does not cover the need).",
  sprintf("- Each mapped requirement is placed in one class, compared with the %d auto pilot activities (`ACT-*` in `pilot_activities.yml`; other extensions never count as auto):", n_auto_act),
  "  - `auto_anchored_essential`: the exact capability id is required by at least one auto activity and is `essential` to at least one;",
  "  - `same_capability`: the exact id is required by auto activities, but only as complementary or substitutable;",
  "  - `same_base_capability`: only the base capability is shared (e.g. the technology needs `CAP-DES-003-grid-inverter`, auto needs `CAP-DES-003-ev-traction-inverter`);",
  "  - `not_in_auto`: neither the id nor its base is required by any auto activity.",
  "- Side columns: which auto activities require the id (`auto_same_in`), in which it is essential (`auto_essential_in`), base-only matches (`auto_base_only_in`, `n_auto_base_essential`), the ICE/EV relation of the capability in auto (`auto_ice_ev_relations`; `ice_declining` there means the overlap rests on a capability the pilot hypothesises will shrink in autos), and the mapping's own essentiality, confidence and basis.",
  "- `J3_option_value_by_technology.csv`: counts per class, the same counts for the technology's essential requirements only, the number of unmapped requirements, and shares on two named denominators side by side: `share_of_mapped_*` (mapped requirements) and `share_of_listed_*` (mapped + unmapped). No composite or score.",
  "- `J3_option_value.png`: requirement counts per technology by class, with unmapped requirements as a separate segment.",
  "",
  "**Results (descriptive).**",
  vapply(tr, tline, character(1)),
  "",
  "Essential requirements only:",
  vapply(tr, ess_line, character(1)),
  "",
  "Capabilities most often behind `auto_anchored_essential` requirements:",
  if (nrow(top_anchor)) sprintf("- %s %s: %d requirements (%s)", top_anchor$capability_id, top_anchor$capability_name, top_anchor$n, top_anchor$techs) else "- none",
  "",
  "Registry capabilities these technologies need that no auto activity requires (`not_in_auto`):",
  if (nrow(not_auto)) sprintf("- %s %s: %d requirements (%s)", not_auto$capability_id, not_auto$capability_name, not_auto$n, not_auto$techs) else "- none",
  "",
  "**What this does not show.**",
  sprintf("- **High overlap is largely built in.** The capability registry was written for the auto pilot: %d of its %d capabilities and manifestations are required by at least one auto activity, and %d share a base capability with one. A requirement can only land in `not_in_auto` if it uses one of the other %d, so near-total overlap of mapped requirements is expected and is not by itself evidence of an anchor role. The informative counts are the `unmapped_requirements` (needs the registry, and hence the auto-derived capability set, does not describe) and the split between `auto_anchored_essential` and the weaker classes.",
          n_reg_auto, n_reg, n_reg_auto_base, n_reg - n_reg_auto),
  "- **The mappings are hypotheses.** Every technology was AI-drafted in December 2026 and has not been reviewed by a domain expert (`mapping_status`). The grid equipment pilot (GRD) added new capabilities to the registry where none fitted, instead of listing unmapped requirements, so its unmapped count is `not recorded` (NA), not zero, and its needs outside the auto set appear as `not_in_auto`.",
  "- **Unweighted counts.** Every requirement row counts once, whatever its cost, scarcity or importance; the module assigns no importance weights. A technology with many rows on a few broad capabilities (e.g. CAP-TST-002, CAP-MFG-003) can show high overlap for that reason.",
  "- **Overlap is potential, not feasibility.** A shared capability id says the same kind of capability is named on both sides. It does not say US auto firms, plants or workers have it at the level, scale or certification another industry needs, that they could switch, or at what cost. It says nothing about US capability levels at all.",
  "- **Granularity.** Capabilities are registry-level categories. A same-id match can hide differences inside the category (several drafters flagged partial fits as low confidence); `same_base_capability` is weaker still.",
  "- **Unmapped requirements are a lower bound of the gap.** They are the needs each drafter judged no registry capability covers; a different drafter or a reviewer may list more or fewer. Their essentiality is not recorded consistently, so they are counted, not classed.",
  "- **Auto includes ICE.** The comparison set is the whole auto pilot, including ICE-only activities; check `auto_ice_ev_relations` before reading overlap with a declining capability as durable.",
  "- No causal claim: this is a description of the mapping files, not evidence that the auto industry created or sustains any capability another industry uses.",
  "",
  sprintf("Built by `scripts/capability_space/diag_option_value.R` from the mapping YAMLs directly (%s) and `capabilities.csv`; it does not need a `scripts/66` rebuild. Pure helpers: `R/capability_space/cs_option_value.R`.",
          paste(names(maps), collapse = ", "))
)
writeLines(readme, file.path(J_DIR, "README_J3.md"), useBytes = TRUE)
say("done: ", J_DIR)
