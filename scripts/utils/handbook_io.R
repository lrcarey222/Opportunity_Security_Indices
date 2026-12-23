# US Industrial Policy Handbook 2027 research pack: IO helpers (paths, rendering, registry fragments).
# Source from a script in scripts/:  source(file.path(here, "utils", "handbook_io.R"))
#
#   root <- hb_find_root();  P <- hb_paths(root);  hb_source_engine(root)
#   R <- hb_renderer(P)                      # NEIS card renderer (Roboto from OPSI_FONT_DIR or the repo's YIR fonts)
#   R$save(spec, part = "sectors")           # writes figures/<part>/<id>.png|.svg, figure_data/<id>.csv, metadata JSON
#   hb_write_fragment(df, "facts", "sectors", P)   # registries/fragments/<owner>_<kind>.csv
#
# Inputs from other worktrees/modules are located by environment variables (no hard-coded paths):
#   OPSI_STAGES_DIR   the supply-chain-stages checkout whose data/processed holds the AIB/strategic-position tables
#                     (default: a sibling folder named "stages" next to this checkout's parent)
#   OPSI_FONT_DIR     folder with Roboto-*.ttf (default: charts/2026_year_in_review/fonts in this repo)

hb_find_root <- function(marker = file.path("config", "institutional_atlas")) {
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  starts <- c(if (length(fa)) dirname(sub("^--file=", "", fa[1])), getwd())
  for (start in starts) {
    d <- normalizePath(start, winslash = "/", mustWork = FALSE)
    repeat {
      if (dir.exists(file.path(d, marker))) return(d)
      if (dirname(d) == d) break
      d <- dirname(d)
    }
  }
  stop("Unable to find the repo root (a parent directory holding ", marker, ").")
}

hb_paths <- function(root) {
  pack <- file.path(root, "outputs", "handbook_research_pack")
  stages <- Sys.getenv("OPSI_STAGES_DIR", file.path(dirname(root), "stages"))
  p <- list(root = root, pack = pack, stages = stages, stages_processed = file.path(stages, "data", "processed"),
            chapters = file.path(pack, "chapters"), profiles = file.path(pack, "profiles"),
            figures = file.path(pack, "figures"), tables = file.path(pack, "tables"),
            figure_data = file.path(pack, "figure_data"), registries = file.path(pack, "registries"),
            fragments = file.path(pack, "registries", "fragments"), meta = file.path(pack, "figures", "_meta"),
            qc = file.path(pack, "quality_control"))
  for (d in p[c("chapters", "figures", "tables", "figure_data", "fragments", "meta", "qc")]) dir.create(d, recursive = TRUE, showWarnings = FALSE)
  for (s in c("sectors", "instruments", "institutions")) dir.create(file.path(p$profiles, s), recursive = TRUE, showWarnings = FALSE)
  for (s in c("sectors", "tools", "institutions")) dir.create(file.path(p$figures, s), recursive = TRUE, showWarnings = FALSE)
  p
}

hb_source_engine <- function(root) {
  source(file.path(root, "R", "handbook", "hb_style.R"), local = FALSE)
  source(file.path(root, "R", "chart_of_day", "cod_card.R"), local = FALSE)
  source(file.path(root, "scripts", "utils", "chart_pack_render.R"), local = FALSE)
  invisible(TRUE)
}

hb_read_csv <- function(path) utils::read.csv(path, stringsAsFactors = FALSE, na.strings = c("", "NA"), check.names = FALSE,
                                             fileEncoding = "UTF-8")
hb_write_csv <- function(df, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(df, path, row.names = FALSE, na = "", fileEncoding = "UTF-8")
}

hb_renderer <- function(P, eyebrow = "US Industrial Policy Handbook 2027 | Research pack") {
  for (p in c("ragg", "systemfonts", "svglite", "jsonlite")) if (!requireNamespace(p, quietly = TRUE)) stop("Package '", p, "' is required.")
  if (!nzchar(Sys.getenv("OPSI_FONT_DIR"))) Sys.setenv(OPSI_FONT_DIR = file.path(P$root, "charts", "2026_year_in_review", "fonts"))
  fonts <- chart_pack_fonts()
  save <- function(spec, part) {
    stopifnot(part %in% c("sectors", "tools", "institutions"))
    rel <- function(f) sub(paste0("^", P$pack, "/"), "", f)
    csv <- file.path(P$figure_data, paste0(spec$id, ".csv"))
    if (!is.null(spec$data)) hb_write_csv(as.data.frame(spec$data), csv) else csv <- ""
    png <- svg <- ""
    if (spec$status != "unavailable") {
      cs <- COD_CARD; cs$width <- spec$width
      ragg::agg_capture(width = cs$width, height = 30, units = "in", res = 72)
      card <- tryCatch({
        b <- cod_card_body(spec$plot, spec$body_h, spec = cs)
        cod_card(b$grob, b$height, spec$title, spec$subtitle, hb_card_notes(spec), ink = HB_INK, family = fonts[["family"]],
                 family_medium = fonts[["medium"]], eyebrow = eyebrow, label = sub("^FIG-", "", spec$id), spec = cs)
      }, finally = grDevices::dev.off())
      f <- file.path(P$figures, part, spec$id)
      ragg::agg_png(paste0(f, ".png"), width = card$width, height = card$height, units = "in", res = 300,
                    background = HB_INK[["surface"]])
      grid::grid.draw(card$grob); grDevices::dev.off()
      svglite::svglite(paste0(f, ".svg"), width = card$width, height = card$height, bg = HB_INK[["surface"]])
      grid::grid.draw(card$grob); grDevices::dev.off()
      png <- paste0(f, ".png"); svg <- paste0(f, ".svg")
    }
    row <- hb_exhibit_row(spec, rel(png), rel(svg), if (nzchar(csv)) rel(csv) else "")
    meta <- c(as.list(row), list(subtitle = spec$subtitle, part = part))
    writeLines(jsonlite::toJSON(meta, auto_unbox = TRUE, pretty = TRUE), file.path(P$meta, paste0(spec$id, ".json")), useBytes = TRUE)
    cat(sprintf("  %-9s %-11s %s\n", spec$id, spec$status, spec$title))
    invisible(row)
  }
  list(save = save, fonts = fonts, family = fonts[["family"]])
}

# Registry fragment: kind in facts/evidence/sources; owner = producer name. Validates columns.
hb_write_fragment <- function(df, kind, owner, P) {
  cols <- switch(kind, facts = HB_FACT_COLS, evidence = HB_EVID_COLS, sources = HB_SRC_COLS, stop("unknown kind ", kind))
  miss <- setdiff(cols, names(df)); if (length(miss)) stop(kind, " fragment missing columns: ", paste(miss, collapse = ", "))
  id <- cols[1]; d <- df[[id]][duplicated(df[[id]])]
  if (length(d)) stop(kind, " fragment has duplicate ids: ", paste(utils::head(d, 5), collapse = ", "))
  hb_write_csv(df[, cols, drop = FALSE], file.path(P$fragments, paste0(owner, "_", kind, ".csv")))
}
