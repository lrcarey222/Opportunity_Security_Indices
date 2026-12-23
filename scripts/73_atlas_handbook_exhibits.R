# Industrial Policy Institutional Atlas: Handbook exhibits and draft chapters (US Part III default; --country aus
# writes the Australian companion chapters to outputs/institutional_atlas/aus/).
#
# Rebuilds the compiled Atlas in memory (same inputs as scripts/71), then writes
#   outputs/institutional_atlas/figures/ex01..ex10*.png (+ the CSV behind each figure)
#   outputs/institutional_atlas/HANDBOOK_PART_III_DRAFT.md
# Exhibits: 1 architecture; 2 instruments by institution; 3 authorities x instruments; 4 financial resources;
# 5 stack coverage; 6a-f sector maps; 7 committees x instruments; 8 committees x sectors; 9 evidence; 10 coverage.
#
# Figures are NEIS cards (orange bar, logo, Roboto headline, source footer): set OPSI_FONT_DIR to a folder with
# Roboto-{Regular,Bold,Italic,Medium}.ttf (Arial otherwise). PNG (300 dpi) + SVG; data behind each in figures/data/.
#
# Usage: Rscript scripts/73_atlas_handbook_exhibits.R [--country aus]  (run scripts/71 first for the review queue)

for (p in c("yaml", "jsonlite", "ggplot2")) if (!requireNamespace(p, quietly = TRUE)) stop("Package '", p, "' is required.")
local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]), winslash = "/")) else "scripts"
  source(file.path(here, "utils", "institutional_atlas_io.R"), local = FALSE)
})
repo_root <- ia_find_root()
ia_source_engine(repo_root)
ia_apply_country_arg(commandArgs(trailingOnly = TRUE))
paths <- ia_paths(repo_root)
inp <- ia_read_inputs(repo_root)
ia_set_country_options(inp$vocab)
ev <- ia_read_evidence_index(repo_root)
comp <- ia_compile(inp)
ev$findings <- ia_findings_from_notes(rbind(ev$findings, ia_audit_findings(comp$xw, comp$sources)), comp$xw, comp$country)
comp$registry_funding <- ia_registry_funding(inp$programs, comp$xw$program_appropriations)
coverage_all <- comp; comp <- ia_without_proposals(comp)   # no-op unless the country separates proposals
as_of <- inp$vocab$as_of
fiscal <- ia_program_fiscal(comp, inp$fedspend, inp$ledger)
observed <- ia_observed_cells(fiscal, comp$country)
by_inst <- ia_ledger_by_institution(comp, inp$ledger)
views <- ia_build_views(comp, fiscal, observed, by_inst)
coverage <- ia_coverage_stats(coverage_all, inp, fiscal)
rq_path <- file.path(paths$review, "review_queue.csv")
rq <- if (file.exists(rq_path)) ia_read_csv(rq_path) else data.frame()
if (nrow(rq)) rq$priority <- as.integer(rq$priority)

# ---- NEIS cards (house style: R/chart_of_day/cod_card.R frame, scripts/utils/chart_pack_render.R fonts) ----
for (p in c("ragg", "systemfonts", "svglite")) if (!requireNamespace(p, quietly = TRUE)) stop("Package '", p, "' is required.")
source(file.path(repo_root, "R", "chart_of_day", "cod_card.R"))
source(file.path(repo_root, "scripts", "utils", "chart_pack_render.R"))
fonts <- chart_pack_fonts()   # Roboto from OPSI_FONT_DIR, else Arial
FAM <- fonts[["family"]]
fig_dir <- file.path(paths$out, "figures")
dir.create(file.path(fig_dir, "data"), recursive = TRUE, showWarnings = FALSE)
unlink(list.files(fig_dir, pattern = "\\.csv$", full.names = TRUE))   # data now lives in figures/data/
EYEBROW <- comp$country$handbook_eyebrow %||% "US Industrial Policy Handbook 2027 | Part III"
save_ex <- function(x, name, label) {
  if (is.null(x)) { message("  ", name, ": no data, skipped"); return(invisible()) }
  if (length(comp$proposal_names) && grepl("^ex0[2567]|^ex08", name)) x$notes <- append(x$notes, sprintf("Proposals that are not law are left out: %s.", paste(comp$proposal_names, collapse = "; ")), length(x$notes) - 1)
  spec <- COD_CARD; spec$width <- x$width
  ragg::agg_capture(width = spec$width, height = 30, units = "in", res = 72)
  card <- tryCatch({
    b <- cod_card_body(x$plot, x$body_h, spec = spec)
    cod_card(b$grob, b$height, x$title, x$subtitle, x$notes, ink = IA_INK, family = FAM, family_medium = fonts[["medium"]],
             eyebrow = EYEBROW, label = label, spec = spec)
  }, finally = grDevices::dev.off())
  f <- file.path(fig_dir, name)
  ragg::agg_png(paste0(f, ".png"), width = card$width, height = card$height, units = "in", res = 300, background = IA_INK[["surface"]])
  grid::grid.draw(card$grob); grDevices::dev.off()
  svglite::svglite(paste0(f, ".svg"), width = card$width, height = card$height, bg = IA_INK[["surface"]])
  grid::grid.draw(card$grob); grDevices::dev.off()
  ia_write_csv(as.data.frame(x$data), file.path(fig_dir, "data", paste0(name, ".csv")))
  cat(sprintf("  %-34s %.1f x %.1f in\n", name, card$width, card$height))
}
save_ex(ia_chart_architecture(comp, as_of, FAM), "ex01_architecture", "Exhibit 1")
save_ex(ia_chart_instruments_by_institution(comp, views, as_of, FAM), "ex02_instruments_by_institution", "Exhibit 2")
save_ex(ia_chart_authorities(comp, views, as_of, FAM), "ex03_authorities", "Exhibit 3")
save_ex(ia_chart_financial(comp, fiscal, as_of, FAM, by_inst), "ex04_financial", "Exhibit 4")
unlink(file.path(fig_dir, c("ex05_stack.png", "ex05_stack.svg", "data/ex05_stack.csv")))   # replaced by 5a-c in v0.2
save_ex(ia_chart_coverage_group(comp, views, "formal_targeting", as_of, FAM), "ex05a_coverage_formal", "Exhibit 5a")
save_ex(ia_chart_coverage_group(comp, views, "observed", as_of, FAM), "ex05b_coverage_observed", "Exhibit 5b")
save_ex(ia_chart_coverage_group(comp, views, "indirect_potential", as_of, FAM), "ex05c_coverage_indirect", "Exhibit 5c")
k <- 0
for (pid in unique(stats::na.omit(comp$sectors$profile_id))) { k <- k + 1
  save_ex(ia_chart_sector_map(comp, pid, as_of, FAM), paste0("ex06_sector_", pid), paste0("Exhibit 6", letters[k])) }
save_ex(ia_chart_committee(comp, views, "instrument", as_of, FAM), "ex07_committee_instrument", "Exhibit 7")
save_ex(ia_chart_committee(comp, views, "sector", as_of, FAM), "ex08_committee_sector", "Exhibit 8")
save_ex(ia_chart_evidence(comp, as_of, FAM), "ex09_evidence", "Exhibit 9")
save_ex(ia_chart_coverage(coverage, as_of, FAM), "ex10_coverage", "Exhibit 10")

legis <- comp$xw$legislation_committee
if (!nrow(legis) && !is.null(inp$congress$bill_committees)) legis <- inp$congress$bill_committees
v02 <- ia_v02_tables(comp, inp, legis)
md <- ia_handbook_part3(comp, views, fiscal, observed, coverage, ev$findings, rq, as_of, legis, v02,
                         inst_cases = if (comp$country$iso3 != "USA") ev$institutional_cases)
writeLines(md, file.path(paths$out, "HANDBOOK_PART_III_DRAFT.md"), useBytes = TRUE)
cat("Wrote ", file.path(paths$out, "HANDBOOK_PART_III_DRAFT.md"), "\n", sep = "")
