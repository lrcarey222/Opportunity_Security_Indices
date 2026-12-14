# Yards & Fences publication charts: shared rendering + input helpers (IO). Source at the top of every chart script:
#
#   source(file.path(<project dir>, "scripts", "lib_render.R"))   # sets YF_DIR, REPO_ROOT, fonts, sources R/yf_style.R
#   yf_figure("fig04")                                             # names the figure for the input register
#
# Inputs: yf_in("posture_outputs", "strategic_position_tbl.rds") resolves a file under a configured input root
# (config.yml, overridable with env var YF_<KEY>, e.g. YF_POSTURE_OUTPUTS) and records its path, size, mtime and md5 in
# data/inputs_used/<figure>.csv, so every chart states exactly which vintage it read.
#
# Output, for each chart:
#   yf_render(id = "fig04a_value_vs_position", figure = "fig04",
#             build = function() <ggplot using YF_INK / YF_COL / YF_YARD / FAM>,   # rebuilt per ground
#             body_h = 4.2, title = "...", subtitle = "...", notes = c("Note: ..."), source = "Source: ...",
#             data = <exact plotted data>, meta = list(headline=, caption=, finding=, caveats=, vintage=, status=, ...))
# writes figures/png/<id>.png (white ground, 300 dpi) and figures/png/<id>_blue.png (NEIS navy ground), the same under
# figures/svg and figures/pdf (Edge headless prints the SVG with Roboto embedded), figures/data/<id>.csv and
# figures/meta/<id>.json (read by scripts/90_build_gallery.R). `build` may return list(grob=, height=) for a custom
# body (see yf_panels()).

local({
  fa <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]), winslash = "/")) else getwd()
  d <- Sys.getenv("YF_DIR", "")
  if (!nzchar(d)) d <- if (basename(here) == "scripts") dirname(here) else here
  assign("YF_DIR", normalizePath(d, winslash = "/"), envir = globalenv())
  assign("REPO_ROOT", normalizePath(file.path(YF_DIR, "..", ".."), winslash = "/"), envir = globalenv())
})
source(file.path(REPO_ROOT, "R", "chart_of_day", "cod_card.R"))
source(file.path(YF_DIR, "R", "yf_style.R"))
suppressPackageStartupMessages(library(ggplot2))

yf_path <- function(...) file.path(YF_DIR, ...)
yf_processed <- function(...) { p <- yf_path("data", "processed", ...); dir.create(dirname(p), recursive = TRUE, showWarnings = FALSE); p }

# ---- Inputs ------------------------------------------------------------------------------------------------------
# Input roots live in config.yml (key -> path; "~" expands; relative paths resolve against the repo root). An env var
# YF_<KEY> (upper case) overrides a key. "repo" is always this checkout's root.
yf_config <- function() {
  cfg <- yaml::read_yaml(yf_path("config.yml"))
  roots <- cfg$inputs
  for (k in names(roots)) {
    ev <- Sys.getenv(paste0("YF_", toupper(k)), "")
    if (nzchar(ev)) roots[[k]] <- ev
  }
  roots$repo <- REPO_ROOT
  cfg$inputs <- lapply(roots, function(p) {
    p <- path.expand(p)
    if (!grepl("^([A-Za-z]:|/)", p)) p <- file.path(REPO_ROOT, p)
    normalizePath(p, winslash = "/", mustWork = FALSE)
  })
  cfg
}
YF_CFG <- yf_config()
YF_FIGURE <- NULL

yf_figure <- function(fig) { assign("YF_FIGURE", fig, envir = globalenv()); invisible(fig) }

yf_in <- function(root, ..., must_exist = TRUE) {
  base <- YF_CFG$inputs[[root]]
  if (is.null(base)) stop("Unknown input root '", root, "' (see charts/yards_fences/config.yml)")
  p <- file.path(base, ...)
  if (!file.exists(p)) { if (must_exist) stop("Input not found: ", p, " (root ", root, ")") else return(p) }
  if (!is.null(YF_FIGURE)) {
    f <- yf_path("data", "inputs_used", paste0(YF_FIGURE, ".csv")); dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
    info <- file.info(p)
    row <- data.frame(figure = YF_FIGURE, root = root, file = paste(c(...), collapse = "/"),
                      bytes = if (isTRUE(info$isdir)) NA else info$size, modified = format(info$mtime, "%Y-%m-%d %H:%M"),
                      md5 = if (isTRUE(info$isdir)) NA else unname(tools::md5sum(p)), stringsAsFactors = FALSE)
    row[] <- lapply(row, as.character)
    old <- if (file.exists(f)) utils::read.csv(f, stringsAsFactors = FALSE, colClasses = "character") else row[0, ]
    old <- old[!(old$root == row$root & old$file == row$file), , drop = FALSE]
    # md5 unquoted: CI's secret scan flags any quoted 32-hex string (the shape of an API key)
    out <- rbind(old, row)
    utils::write.csv(out, f, row.names = FALSE, na = "", quote = which(names(out) != "md5"))
  }
  p
}
# Convenience readers that log the input.
yf_rds <- function(root, ...) readRDS(yf_in(root, ...))
yf_csv <- function(root, ..., na = c("", "NA")) utils::read.csv(yf_in(root, ...), stringsAsFactors = FALSE, check.names = FALSE, na.strings = na)

# ---- Fonts -------------------------------------------------------------------------------------------------------
FAM <- "Arial"; FAM_MEDIUM <- "Arial"
local({
  fd <- Sys.getenv("YF_FONT_DIR", yf_path("fonts"))
  roboto <- file.path(fd, paste0("Roboto-", c("Regular", "Bold", "Italic", "Medium"), ".ttf"))
  if (all(file.exists(roboto))) {
    systemfonts::register_font("Roboto", plain = roboto[1], bold = roboto[2], italic = roboto[3], bolditalic = roboto[2])
    systemfonts::register_font("Roboto Medium", plain = roboto[4], bold = roboto[2])
    assign("FAM", "Roboto", envir = globalenv()); assign("FAM_MEDIUM", "Roboto Medium", envir = globalenv())
  } else message("Roboto not found in ", fd, "; using Arial")
})

# ---- Panels --------------------------------------------------------------------------------------------------------
# Stack several ggplots (each with an optional short bold panel title) into one card body. Call inside `build`.
# panels: list(list(plot = p, h = 2.2, title = "A. ..."), ...). Returns list(grob, height).
yf_panels <- function(panels, title_h = 0.3, spec = COD_CARD) {
  ptitle <- function(txt) grid::textGrob(txt, x = grid::unit(0.2, "in"), hjust = 0,
                                         gp = grid::gpar(fontfamily = FAM_MEDIUM, fontsize = 10, col = YF_INK[["primary"]]))
  grobs <- list(); hs <- numeric()
  for (pn in panels) {
    b <- if (inherits(pn$plot, "ggplot")) cod_card_body(pn$plot, pn$h, spec = spec) else list(grob = pn$plot, height = pn$h)
    if (!is.null(pn$title) && nzchar(pn$title)) { grobs <- c(grobs, list(ptitle(pn$title))); hs <- c(hs, title_h) }
    grobs <- c(grobs, list(b$grob)); hs <- c(hs, b$height)
  }
  list(grob = do.call(gridExtra::arrangeGrob, c(grobs, list(ncol = 1, heights = grid::unit(hs, "in")))), height = sum(hs))
}

# ---- PDF via Edge headless ------------------------------------------------------------------------------------------
yf_edge <- function() {
  cand <- c(Sys.getenv("YF_EDGE"), "C:/Program Files (x86)/Microsoft/Edge/Application/msedge.exe",
            "C:/Program Files/Microsoft/Edge/Application/msedge.exe")
  cand <- cand[nzchar(cand) & file.exists(cand)]
  if (length(cand)) cand[1] else NA_character_
}
yf_svg_to_pdf <- function(svg, pdf, width_in, height_in) {
  edge <- yf_edge(); if (is.na(edge)) return(invisible(FALSE))
  fd <- normalizePath(Sys.getenv("YF_FONT_DIR", yf_path("fonts")), winslash = "/")
  ff <- function(fam, file, weight) sprintf("@font-face{font-family:'%s';src:url('file:///%s/%s') format('truetype');font-weight:%s;}", fam, fd, file, weight)
  css <- paste(ff("Roboto", "Roboto-Regular.ttf", 400), ff("Roboto", "Roboto-Bold.ttf", 700), ff("Roboto Medium", "Roboto-Medium.ttf", 400),
               ff("Roboto Medium", "Roboto-Bold.ttf", 700),
               sprintf("@page{size:%.3fin %.3fin;margin:0}html,body{margin:0;padding:0}svg{display:block;width:%.3fin;height:%.3fin}", width_in, height_in, width_in, height_in))
  svg_txt <- paste(readLines(svg, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  svg_txt <- sub("^<\\?xml[^>]*>", "", svg_txt)
  html <- tempfile(fileext = ".html")
  writeLines(c("<!doctype html><html><head><meta charset='utf-8'><style>", css, "</style></head><body>", svg_txt, "</body></html>"), html, useBytes = TRUE)
  out <- normalizePath(pdf, winslash = "\\", mustWork = FALSE)
  if (file.exists(pdf)) unlink(pdf)
  ud <- tempfile("yf_edge_profile_")  # own profile per print: a hung Edge locks a shared one
  suppressWarnings(system2(edge, c("--headless", "--disable-gpu", "--no-pdf-header-footer", "--allow-file-access-from-files",
                                   paste0("--user-data-dir=", shQuote(ud)), paste0("--print-to-pdf=", shQuote(out)),
                                   paste0("file:///", normalizePath(html, winslash = "/"))), stdout = FALSE, stderr = FALSE, timeout = 60))
  invisible(file.exists(pdf))
}

# ---- Main renderer ---------------------------------------------------------------------------------------------------
# width: card width in inches (6.5 = report text width; up to 9 for landscape appendix exhibits).
# Set YF_SKIP_PDF=1 while iterating to skip the slow Edge PDF step.
yf_render <- function(id, figure, build, body_h, title, subtitle = NULL, notes = character(), source = "",
                      data = NULL, meta = list(), grounds = c("white", "blue"), eyebrow = NULL, label = NULL,
                      pdf = !identical(Sys.getenv("YF_SKIP_PDF"), "1"), width = 6.5) {
  if (is.null(eyebrow)) eyebrow <- "Yards & Fences"
  if (is.null(label)) label <- paste("Figure", sub("^fig0?([0-9]+)([a-z]?).*$", "\\1\\U\\2", id, perl = TRUE))
  spec <- utils::modifyList(COD_CARD, list(width = width))
  files <- list(); heights <- c()
  for (d in c("png", "svg", "pdf")) dir.create(yf_path("figures", d), recursive = TRUE, showWarnings = FALSE)
  for (ground in grounds) {
    list2env(yf_palette(ground), globalenv())
    suffix <- if (ground == "white") "" else paste0("_", ground)
    ragg::agg_capture(width = width, height = 20, units = "in", res = 72)
    card <- tryCatch({
      b <- build()
      if (inherits(b, "ggplot")) b <- cod_card_body(b, body_h, spec = spec)
      cod_card(b$grob, b$height, title, subtitle, c(notes[nzchar(notes)], source), ink = YF_INK,
               family = FAM, family_medium = FAM_MEDIUM, eyebrow = eyebrow, label = label, spec = spec)
    }, finally = grDevices::dev.off())
    stem <- paste0(id, suffix)
    png <- yf_path("figures", "png", paste0(stem, ".png")); svg <- yf_path("figures", "svg", paste0(stem, ".svg"))
    ragg::agg_png(png, width = card$width, height = card$height, units = "in", res = 300, background = YF_INK[["surface"]])
    grid::grid.draw(card$grob); grDevices::dev.off()
    svglite::svglite(svg, width = card$width, height = card$height, bg = YF_INK[["surface"]])
    grid::grid.draw(card$grob); grDevices::dev.off()
    files[[ground]] <- list(png = sprintf("figures/png/%s.png", stem), svg = sprintf("figures/svg/%s.svg", stem))
    pdf_f <- yf_path("figures", "pdf", paste0(stem, ".pdf"))
    if (pdf && yf_svg_to_pdf(svg, pdf_f, card$width, card$height)) files[[ground]]$pdf <- sprintf("figures/pdf/%s.pdf", stem)
    else if (file.exists(pdf_f)) files[[ground]]$pdf <- sprintf("figures/pdf/%s.pdf", stem)
    heights[ground] <- card$height
  }
  list2env(yf_palette("white"), globalenv())
  if (!is.null(data)) {
    dd <- yf_path("figures", "data"); dir.create(dd, recursive = TRUE, showWarnings = FALSE)
    utils::write.csv(data, file.path(dd, paste0(id, ".csv")), row.names = FALSE, na = "")
    files$data <- sprintf("figures/data/%s.csv", id)
  }
  md <- yf_path("figures", "meta"); dir.create(md, recursive = TRUE, showWarnings = FALSE)
  m <- c(list(id = id, figure = figure, title = title, subtitle = if (is.null(subtitle)) "" else subtitle,
              notes = I(as.list(notes)), source = source, files = files, width_in = width, height_in = as.list(heights),
              rendered = format(Sys.time(), "%Y-%m-%d %H:%M")), meta)
  for (k in c("caveats", "sources", "inputs")) if (!is.null(m[[k]])) m[[k]] <- I(as.list(m[[k]]))
  jsonlite::write_json(m, file.path(md, paste0(id, ".json")), auto_unbox = TRUE, pretty = TRUE, null = "null", na = "null")
  message(sprintf("Rendered %s (%s) %.1f x %.1f in", id, paste(grounds, collapse = "+"), width, heights[[1]]))
  invisible(files)
}
