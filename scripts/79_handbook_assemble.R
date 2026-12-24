# US Industrial Policy Handbook 2027 research pack: assembly.
#
# Run after the producers (scripts/75, 76, 77, 78, 81). It:
#   1. merges registries/fragments/* into registries/{facts,evidence,sources,exhibits}.csv (sources deduplicated
#      by URL/title, aliases remapped), writes references.bib and BIBLIOGRAPHY.md;
#   2. checks referential integrity and figure files -> quality_control/registry_integrity.csv;
#   3. writes HANDBOOK_RESEARCH_PACK.md (executive overview + all chapter briefs), FIGURE_CONTACT_SHEET.pdf;
#   4. with --zip, writes outputs/handbook_research_pack_<date>.zip.
#
# Usage: Rscript scripts/79_handbook_assemble.R [--zip]

local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]), winslash = "/")) else "scripts"
  source(file.path(here, "utils", "handbook_io.R"), local = FALSE)
})
args <- commandArgs(TRUE)
root <- hb_find_root(); P <- hb_paths(root)
source(file.path(root, "R", "handbook", "hb_style.R")); source(file.path(root, "R", "handbook", "hb_assemble.R"))
AS_OF <- "2026-12-14"

# ---- 1. registries ----
read_frags <- function(kind) {
  f <- list.files(P$fragments, pattern = paste0("_", kind, "\\.csv$"), full.names = TRUE)
  stats::setNames(lapply(f, function(x) { d <- hb_read_csv(x); d[] <- lapply(d, as.character); d }),
                  sub(paste0("_", kind, "\\.csv$"), "", basename(f)))
}
F <- hb_bind_fragments(read_frags("facts"), HB_FACT_COLS)
E <- hb_bind_fragments(read_frags("evidence"), HB_EVID_COLS)
S <- hb_bind_fragments(read_frags("sources"), HB_SRC_COLS)
dd <- hb_dedupe_sources(S$df)
src <- dd$sources
facts <- F$df; facts$primary_source_id <- hb_remap_ids(facts$primary_source_id, dd$alias)
evid <- E$df; evid$source_id <- hb_remap_ids(evid$source_id, dd$alias)

`%||%` <- function(a, b) if (is.null(a)) b else a
metas <- list.files(P$meta, pattern = "\\.json$", full.names = TRUE)
ex <- if (length(metas)) do.call(rbind, lapply(metas, function(m) {
  j <- jsonlite::fromJSON(m); r <- j[HB_EXHIBIT_COLS]; r[vapply(r, is.null, TRUE)] <- ""
  r <- lapply(r, function(v) paste(v, collapse = ";"))
  as.data.frame(c(r, part = j$part %||% "", subtitle = j$subtitle %||% ""), stringsAsFactors = FALSE)
})) else hb_empty(c(HB_EXHIBIT_COLS, "part", "subtitle"))
ex$src_ids <- hb_remap_ids(ex$src_ids, dd$alias)
ex <- ex[order(match(substr(ex$exhibit_id, 5, 5), c("S", "T", "I")), ex$exhibit_id), , drop = FALSE]
ex$png_exists <- nzchar(ex$png) & file.exists(file.path(P$pack, ex$png))
ex$svg_exists <- nzchar(ex$svg) & file.exists(file.path(P$pack, ex$svg))
ex$csv_exists <- nzchar(ex$csv) & file.exists(file.path(P$pack, ex$csv))

# Normalise flags and chapter codes written differently by producers (QC R61; "03" vs "3").
hl <- tolower(trimws(facts$headline))
facts$headline <- ifelse(hl %in% c("true", "yes", "1", "y"), "TRUE", "FALSE")
norm_ch <- function(x) { x <- trimws(x); ifelse(grepl("^0+[0-9]", x), sub("^0+", "", x), x) }
facts$chapter <- norm_ch(facts$chapter); evid$chapter <- norm_ch(evid$chapter); ex$chapter <- norm_ch(ex$chapter)
hb_write_csv(facts, file.path(P$registries, "facts.csv"))
hb_write_csv(evid, file.path(P$registries, "evidence.csv"))
hb_write_csv(src, file.path(P$registries, "sources.csv"))
hb_write_csv(dd$alias[dd$alias$src_id != dd$alias$canonical_src_id, ], file.path(P$registries, "source_aliases.csv"))
hb_write_csv(ex, file.path(P$registries, "exhibits.csv"))
bib <- hb_bibtex(src)
writeLines(bib$text, file.path(P$registries, "references.bib"), useBytes = TRUE)
writeLines(hb_bibliography_md(src, AS_OF), file.path(P$registries, "BIBLIOGRAPHY.md"), useBytes = TRUE)

# ---- 2. integrity ----
integ <- hb_integrity(facts, evid, src, ex)
integ <- rbind(integ,
  data.frame(check = "duplicate FACT ids across owners", n_refs = nrow(facts), n_missing = length(F$dup_ids), missing_examples = paste(utils::head(F$dup_ids, 8), collapse = ";")),
  data.frame(check = "duplicate EVID ids across owners", n_refs = nrow(evid), n_missing = length(E$dup_ids), missing_examples = paste(utils::head(E$dup_ids, 8), collapse = ";")),
  data.frame(check = "exhibits (not unavailable) without PNG+SVG", n_refs = sum(ex$status != "unavailable"),
             n_missing = sum(ex$status != "unavailable" & !(ex$png_exists & ex$svg_exists)),
             missing_examples = paste(utils::head(ex$exhibit_id[ex$status != "unavailable" & !(ex$png_exists & ex$svg_exists)], 8), collapse = ";")),
  data.frame(check = "exhibits without CSV", n_refs = nrow(ex), n_missing = sum(!ex$csv_exists & ex$status != "unavailable"),
             missing_examples = paste(utils::head(ex$exhibit_id[!ex$csv_exists & ex$status != "unavailable"], 8), collapse = ";")))
hb_write_csv(integ, file.path(P$qc, "registry_integrity.csv"))
print(integ[, c("check", "n_refs", "n_missing")], row.names = FALSE)

# ---- 3a. consolidated Markdown ----
chap <- sort(list.files(P$chapters, pattern = "^[0-9]{2}_.*\\.md$", full.names = TRUE))
parts <- list(I = 1:4, II = 5:8, III = 9:13, IV = 14:15)
part_title <- c(I = "Part I - Sectors", II = "Part II - Tools", III = "Part III - Institutions", IV = "Part IV - State of the field")
out <- c("# US Industrial Policy Handbook 2027: consolidated research pack", "",
         sprintf("_Snapshot %s. Research pack, not the Handbook: facts, empirical findings, exhibits and sources for the author. Fact ids (`FACT-`), findings (`EVID-`), exhibits (`FIG-`) and sources (`SRC-`) resolve in `registries/`. Exhibit images are in `figures/`; full tables in `tables/`; profiles in `profiles/`._", AS_OF),
         "", "## Contents", "", "- Executive overview",
         unlist(lapply(names(parts), function(p) c(paste0("- ", part_title[[p]]),
           paste0("  - ", sub("\\.md$", "", basename(chap[as.integer(substr(basename(chap), 1, 2)) %in% parts[[p]]])))))), "")
eo <- file.path(P$pack, "EXECUTIVE_OVERVIEW.md")
if (file.exists(eo)) out <- c(out, hb_demote(readLines(eo, encoding = "UTF-8", warn = FALSE), 1), "")
for (p in names(parts)) {
  out <- c(out, paste0("# ", part_title[[p]]), "")
  for (f in chap[as.integer(substr(basename(chap), 1, 2)) %in% parts[[p]]])
    out <- c(out, hb_demote(readLines(f, encoding = "UTF-8", warn = FALSE), 1), "", "---", "")
}
writeLines(enc2utf8(out), file.path(P$pack, "HANDBOOK_RESEARCH_PACK.md"), useBytes = TRUE)

# ---- 3b. contact sheet (one page per 6 figures, with id, status, title) ----
pngs <- ex[ex$png_exists, , drop = FALSE]
pdf_path <- file.path(P$pack, "FIGURE_CONTACT_SHEET.pdf")
if (nrow(pngs)) {
  grDevices::cairo_pdf(pdf_path, width = 11, height = 8.5, onefile = TRUE)
  per <- 6
  unav <- ex[ex$status == "unavailable", c("exhibit_id", "title")]
  for (pg in split(seq_len(nrow(pngs)), ceiling(seq_len(nrow(pngs)) / per))) {
    grid::grid.newpage()
    grid::grid.text(sprintf("Handbook 2027 research pack - figure contact sheet (snapshot %s)", AS_OF), x = 0.02, y = 0.975,
                    just = "left", gp = grid::gpar(fontsize = 11, fontface = "bold", col = "#111827"))
    for (k in seq_along(pg)) {
      i <- pg[k]; col <- (k - 1) %% 3; row <- (k - 1) %/% 3
      vp <- grid::viewport(x = 0.02 + col * 0.327, y = 0.93 - row * 0.46, width = 0.31, height = 0.44, just = c("left", "top"))
      grid::pushViewport(vp)
      img <- png::readPNG(file.path(P$pack, pngs$png[i]))
      asp <- dim(img)[1] / dim(img)[2]
      box_asp <- (0.44 * 0.86 * 8.5) / (0.31 * 0.98 * 11)   # height/width of the image area in inches
      if (asp > box_asp) grid::grid.raster(img, x = 0.5, y = 0.55, height = grid::unit(0.86, "npc"), interpolate = TRUE)
      else grid::grid.raster(img, x = 0.5, y = 0.55, width = grid::unit(0.98, "npc"), interpolate = TRUE)
      grid::grid.text(sprintf("%s [%s]  %s", pngs$exhibit_id[i], pngs$status[i], ifelse(nchar(pngs$title[i]) > 48, paste0(substr(pngs$title[i], 1, 47), "\u2026"), pngs$title[i])),
                      x = 0.0, y = 0.04, just = "left", gp = grid::gpar(fontsize = 6.5, col = "#374151"))
      grid::popViewport()
    }
  }
  if (nrow(unav)) {
    grid::grid.newpage()
    grid::grid.text("Exhibits recorded as unavailable (no image; see registries/exhibits.csv for the reason)", x = 0.02, y = 0.96,
                    just = "left", gp = grid::gpar(fontsize = 11, fontface = "bold"))
    grid::grid.text(paste(sprintf("%s  %s", unav$exhibit_id, unav$title), collapse = "\n"), x = 0.02, y = 0.92,
                    just = c("left", "top"), gp = grid::gpar(fontsize = 8))
  }
  grDevices::dev.off()
}

cat(sprintf("\nfacts %d | evidence %d | sources %d (from %d before dedupe) | exhibits %d (%s)\n", nrow(facts), nrow(evid),
            nrow(src), nrow(S$df), nrow(ex), paste(names(table(ex$status)), table(ex$status), collapse = ", ")))

# ---- 4. ZIP ----
if ("--zip" %in% args) {
  z <- file.path(dirname(P$pack), sprintf("handbook_research_pack_%s.zip", AS_OF))
  if (file.exists(z)) file.remove(z)
  files <- list.files(P$pack, recursive = TRUE, all.files = FALSE)
  files <- files[!grepl("^registries/fragments/|^figures/_meta/", files)]
  zip::zip(z, files = file.path("handbook_research_pack", files), root = dirname(P$pack))
  cat("zip:", z, sprintf("(%.1f MB)\n", file.size(z) / 1e6))
}
