# 2026 Year in Review: compile chart_catalog.md and methodology.md from the family notes and chart metadata.
#
#   Rscript charts/2026_year_in_review/scripts/91_compile_docs.R
#
# chart_catalog.md = an index of every rendered chart (from figures/<family>/meta/*.json) followed by each family's
# "Chart catalogue" section from notes/<family>.md. methodology.md = the shared standards below followed by each
# family's methodology, database, blockers and run-order sections. findings.md is written by hand (it synthesises).

fa <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
yir_dir <- normalizePath(file.path(dirname(sub("^--file=", "", fa[1])), ".."), winslash = "/")
families <- c("01_hormuz" = "1. Hormuz and the electrification response",
              "02_ai" = "2. The financial and physical economies of AI",
              "03_abundance" = "3. Electricity abundance and national competitiveness",
              "04_trade" = "4. The emerging architecture of international industrial cooperation",
              "05_industrial_policy" = "5. Industrial policy strength, spending and strategic prioritization")
`%||%` <- function(a, b) if (is.null(a) || (length(a) == 1 && is.na(a))) b else a
one <- function(x) gsub("\\s+", " ", gsub("|", "/", paste(unlist(x %||% ""), collapse = " "), fixed = TRUE))

# Sections of a notes file whose "## " heading matches `pattern`; headings are demoted one level.
sections <- function(fam, pattern) {
  f <- file.path(yir_dir, "notes", paste0(fam, ".md"))
  if (!file.exists(f)) return(sprintf("_Notes for this family are not available (%s)._", basename(f)))
  x <- readLines(f, warn = FALSE, encoding = "UTF-8")
  h <- grep("^## ", x); if (!length(h)) return(character())
  ends <- c(h[-1] - 1, length(x))
  keep <- which(grepl(pattern, x[h], ignore.case = TRUE))
  # headings inside ``` fences are code comments, not headings: leave them alone
  in_fence <- cumsum(grepl("^\\s*```", x)) %% 2 == 1 & !grepl("^\\s*```", x)
  h <- h[!in_fence[h]]; ends <- c(h[-1] - 1, length(x)); keep <- which(grepl(pattern, x[h], ignore.case = TRUE))
  out <- unlist(lapply(keep, function(k) { idx <- h[k]:ends[k]; s <- x[idx]
    hd <- !in_fence[idx] & grepl("^#+ ", s); s[hd] <- sub("^(#+) ", "#\\1 ", s[hd]); c(s, "") }))
  # strip the "1." style numbering on the demoted section titles
  sub("^### [0-9]+\\. ", "### ", out)
}

# ---- chart catalogue ----
cat_lines <- c("# Editorial chart catalogue", "",
  "One entry per visualisation for the 2026 year-in-review Substack. The index table lists every rendered chart (from",
  "its metadata); the family sections that follow give the editorial assessment (what it shows, why it matters, the",
  "most interesting finding, the 2026 link, the 2027 question, data quality, originality, publication suitability,",
  "limitations and recommended headline). Recommendations are based on the empirical results, not the proposed",
  "narrative. All files: `figures/<family>/{white,blue}/<id>.png|svg`, PDF on white, data in `figures/<family>/data/<id>.csv`.", "")
cat_lines <- c(cat_lines, "## Recommended chart per family", "")
for (fam in names(families)) {
  fs <- list.files(file.path(yir_dir, "figures", fam, "meta"), pattern = "\\.json$", full.names = TRUE)
  ms <- lapply(fs, jsonlite::fromJSON, simplifyVector = FALSE)
  rec <- Filter(function(m) isTRUE(m$recommended), ms)
  cat_lines <- c(cat_lines, sprintf("- **%s**: %s", families[[fam]],
                                    if (length(rec)) paste(sprintf("`%s` — %s", vapply(rec, `[[`, "", "id"), vapply(rec, function(m) one(m$title), "")), collapse = "; ") else "_none flagged_"))
}
cat_lines <- c(cat_lines, "")
for (fam in names(families)) {
  fs <- sort(list.files(file.path(yir_dir, "figures", fam, "meta"), pattern = "\\.json$", full.names = TRUE))
  fs <- fs[!grepl("^00_", basename(fs))]
  ms <- lapply(fs, jsonlite::fromJSON, simplifyVector = FALSE)
  cat_lines <- c(cat_lines, sprintf("## %s", families[[fam]]), "",
                 sprintf("%d charts. Index:", length(ms)), "",
                 "| Chart | Version | Title | Principal finding |", "|---|---|---|---|")
  for (m in ms) {
    ver <- paste0(if (identical(m$publication, FALSE)) "analytical" else "publication", if (isTRUE(m$recommended)) " **(recommended)**" else "")
    cat_lines <- c(cat_lines, sprintf("| [`%s`](%s) | %s | %s | %s |", m$id, m$files$white$png %||% "", ver, one(m$title), one(m$finding)))
  }
  cat_lines <- c(cat_lines, "", sections(fam, "catalogue|catalog"), "")
}
writeLines(cat_lines, file.path(yir_dir, "chart_catalog.md"), useBytes = TRUE)

# ---- methodology ----
src <- file.path(yir_dir, "data", "sources.csv")
n_src <- if (file.exists(src)) nrow(utils::read.csv(src)) else NA
met <- c("# Methodology and source register", "",
  sprintf("Machine-readable source register: `data/sources.csv` (%s sources; merged from `data/sources_<family>.csv` by",
          if (is.na(n_src)) "?" else n_src),
  "`scripts/90_build_gallery.R`). Each row gives URL, publisher, retrieval and publication dates, units, coverage,",
  "frequency, status (observed / estimate / forecast / announced), licence, limitations and the cached local file.", "",
  "## Standards applied to every family", "",
  "- **Real data only.** No mock or illustrative charts. Hand-entered values (from PDFs or releases) sit in",
  "  `data/raw/<family>/manual/*.csv` with a source URL per row. Nothing is interpolated and presented as observed.",
  "- **Missing is not zero.** Missing values are drawn as grey placeholders or labelled n/a; explicit zeros are drawn as 0.",
  "- **Status grammar.** Observed solid, forecast/scenario dashed; announced hollow, realized filled; proposed hollow,",
  "  enacted solid; partial 2026 labelled with its months and compared with the same months of earlier years.",
  "- **Units.** Energy (TWh) is compared with energy and capacity (GW) with capacity; nominal and real values and FX",
  "  conversions are labelled; stocks and flows are not mixed without a note.",
  "- **Countries.** One country code set and one colour per country across all families (`R/yir_style.R`). The EU is",
  "  an aggregate code and is never shown alongside its own members in the same total.",
  "- **2026 events** were verified by web search on 1-3 December 2026; each family records its event sources.",
  "- **Sensitivity.** Each family reports alternative definitions, windows and normalisations and whether they change",
  "  the finding. Specifications were not chosen for drama.",
  "- **Reproducibility.** `scripts/run_all.R` rebuilds data and figures (`--charts-only`, `--refresh`, `--families`);",
  "  downloads are cached in `data/raw`; each family's run order is below.",
  "- **Style.** NEIS card (`R/chart_of_day/cod_card.R`): white and navy grounds, Roboto, 6.5 in wide (1950 px PNG),",
  "  legible at 700-800 px.", "")
for (fam in names(families)) {
  met <- c(met, sprintf("## %s", families[[fam]]), "",
           sections(fam, "methodolog|database|blockers|run order|data gaps|questions"), "")
}
writeLines(met, file.path(yir_dir, "methodology.md"), useBytes = TRUE)
message("Wrote chart_catalog.md and methodology.md")
