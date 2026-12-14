# 2026 Year in Review: shared rendering helpers (IO). Source this at the top of every chart script:
#
#   source(file.path(yir_dir, "scripts", "lib_render.R"))   # sets YIR_DIR, REPO_ROOT, fonts, sources R/yir_style.R
#
# then, for each chart,
#
#   yir_render(id = "01A_hormuz_electrification_response", family = "01_hormuz",
#              build = function() <ggplot using YIR_INK / YIR_COL / FAM>,   # rebuilt per ground
#              body_h = 4.2, title = "...", subtitle = "...", notes = c("Note: ..."), source = "Source: ...",
#              data = <data frame behind the chart>,
#              meta = list(measures = "...", finding = "...", coverage = "...", vintage = "...", caveats = c("..."),
#                          publication = TRUE, recommended = FALSE, question_2027 = "..."))
#
# Writes figures/<family>/<ground>/<id>.png (300 dpi, 6.5 in = 1950 px) and .svg for each ground, a .pdf of the white
# card (Edge headless prints the SVG with the Roboto fonts embedded; falls back silently if Edge is missing),
# figures/<family>/data/<id>.csv and figures/<family>/meta/<id>.json (read by scripts/90_build_gallery.R).
# `build` may instead return list(grob=, height=) for a custom multi-panel body (use yir_panels()).

local({
  fa <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]), winslash = "/")) else getwd()
  # scripts/ -> project dir; project dir -> repo root (charts/2026_year_in_review)
  d <- Sys.getenv("YIR_DIR", "")
  if (!nzchar(d)) d <- if (basename(here) == "scripts") dirname(here) else here
  assign("YIR_DIR", normalizePath(d, winslash = "/"), envir = globalenv())
  assign("REPO_ROOT", normalizePath(file.path(YIR_DIR, "..", ".."), winslash = "/"), envir = globalenv())
})
source(file.path(REPO_ROOT, "R", "chart_of_day", "cod_card.R"))
source(file.path(YIR_DIR, "R", "yir_style.R"))
suppressPackageStartupMessages(library(ggplot2))

yir_path <- function(...) file.path(YIR_DIR, ...)
yir_raw <- function(...) { p <- yir_path("data", "raw", ...); dir.create(dirname(p), recursive = TRUE, showWarnings = FALSE); p }
yir_processed <- function(...) { p <- yir_path("data", "processed", ...); dir.create(dirname(p), recursive = TRUE, showWarnings = FALSE); p }

# ---- Fonts -------------------------------------------------------------------------------------------------------
FAM <- "Arial"; FAM_MEDIUM <- "Arial"
local({
  fd <- Sys.getenv("YIR_FONT_DIR", yir_path("fonts"))
  roboto <- file.path(fd, paste0("Roboto-", c("Regular", "Bold", "Italic", "Medium"), ".ttf"))
  if (all(file.exists(roboto))) {
    systemfonts::register_font("Roboto", plain = roboto[1], bold = roboto[2], italic = roboto[3], bolditalic = roboto[2])
    systemfonts::register_font("Roboto Medium", plain = roboto[4], bold = roboto[2])
    assign("FAM", "Roboto", envir = globalenv()); assign("FAM_MEDIUM", "Roboto Medium", envir = globalenv())
  } else message("Roboto not found in ", fd, "; using Arial")
})

# ---- Cached downloads ----------------------------------------------------------------------------------------------
# Download once into data/raw (re-download with YIR_REFRESH=1 or refresh = TRUE). Returns the local path.
yir_fetch <- function(url, dest, refresh = identical(Sys.getenv("YIR_REFRESH"), "1"), ua = "curl/8.0", timeout = 300) {
  if (!grepl("^([A-Za-z]:|/)", dest)) dest <- yir_raw(dest)
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  if (file.exists(dest) && file.info(dest)$size > 0 && !refresh) return(dest)
  h <- curl::new_handle(useragent = ua, followlocation = TRUE, timeout = timeout)
  tmp <- paste0(dest, ".part")
  curl::curl_download(url, tmp, handle = h, quiet = TRUE)
  file.rename(tmp, dest)
  dest
}

# ---- Source register -----------------------------------------------------------------------------------------------
# Append or replace one row of data/sources_<family>.csv (keyed by source_id; one file per family so parallel builds
# never race). scripts/90_build_gallery.R merges them into data/sources.csv. Every external dataset a script uses calls this.
yir_register_source <- function(source_id, name, publisher, url, family, retrieved = as.character(Sys.Date()),
                                published = NA, units = NA, coverage = NA, frequency = NA, status = "observed",
                                licence = NA, limitations = NA, local_file = NA) {
  f <- yir_path("data", paste0("sources_", family, ".csv"))
  # the repo's source register (scripts/03) requires lower snake_case ids; upstream series codes (FRED DCOILBRENTEU,
  # tickers) arrive in capitals
  source_id <- tolower(source_id)
  # store local files relative to the project folder (no machine-specific paths in the register)
  if (!is.na(local_file)) local_file <- sub(paste0("^", YIR_DIR, "/"), "", normalizePath(local_file, winslash = "/", mustWork = FALSE), fixed = FALSE)
  row <- data.frame(source_id = source_id, name = name, publisher = publisher, url = url, family = family,
                    retrieved = retrieved, published = published, units = units, coverage = coverage, frequency = frequency,
                    status = status, licence = licence, limitations = limitations, local_file = local_file,
                    stringsAsFactors = FALSE)
  old <- if (file.exists(f)) utils::read.csv(f, stringsAsFactors = FALSE, check.names = FALSE, na.strings = "") else row[0, ]
  for (nm in setdiff(names(row), names(old))) old[[nm]] <- NA
  old <- old[old$source_id != source_id, names(row), drop = FALSE]
  out <- rbind(old, row); out <- out[order(out$family, out$source_id), ]
  utils::write.csv(out, f, row.names = FALSE, na = "")
  invisible(out)
}

# ---- Panels --------------------------------------------------------------------------------------------------------
# Stack several ggplots (each with a short bold panel title) into one card body. Call inside `build`.
# panels: list(list(plot = p, h = 2.2, title = "A. ..."), ...). Returns list(grob, height).
yir_panels <- function(panels, title_h = 0.3) {
  ptitle <- function(txt) grid::textGrob(txt, x = grid::unit(0.2, "in"), hjust = 0,
                                         gp = grid::gpar(fontfamily = FAM_MEDIUM, fontsize = 10, col = YIR_INK[["primary"]]))
  grobs <- list(); hs <- numeric()
  for (pn in panels) {
    b <- cod_card_body(pn$plot, pn$h)
    if (!is.null(pn$title) && nzchar(pn$title)) { grobs <- c(grobs, list(ptitle(pn$title))); hs <- c(hs, title_h) }
    grobs <- c(grobs, list(b$grob)); hs <- c(hs, b$height)
  }
  list(grob = do.call(gridExtra::arrangeGrob, c(grobs, list(ncol = 1, heights = grid::unit(hs, "in")))), height = sum(hs))
}

# ---- PDF via Edge headless ------------------------------------------------------------------------------------------
yir_edge <- function() {
  cand <- c(Sys.getenv("YIR_EDGE"), "C:/Program Files (x86)/Microsoft/Edge/Application/msedge.exe",
            "C:/Program Files/Microsoft/Edge/Application/msedge.exe")
  cand <- cand[nzchar(cand) & file.exists(cand)]
  if (length(cand)) cand[1] else NA_character_
}
yir_svg_to_pdf <- function(svg, pdf, width_in, height_in) {
  edge <- yir_edge(); if (is.na(edge)) return(invisible(FALSE))
  fd <- normalizePath(Sys.getenv("YIR_FONT_DIR", yir_path("fonts")), winslash = "/")
  ff <- function(fam, file, weight) sprintf("@font-face{font-family:'%s';src:url('file:///%s/%s') format('truetype');font-weight:%s;}", fam, fd, file, weight)
  css <- paste(ff("Roboto", "Roboto-Regular.ttf", 400), ff("Roboto", "Roboto-Bold.ttf", 700), ff("Roboto Medium", "Roboto-Medium.ttf", 400),
               ff("Roboto Medium", "Roboto-Bold.ttf", 700),
               sprintf("@page{size:%.3fin %.3fin;margin:0}html,body{margin:0;padding:0}svg{display:block;width:%.3fin;height:%.3fin}", width_in, height_in, width_in, height_in))
  svg_txt <- paste(readLines(svg, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  svg_txt <- sub("^<\\?xml[^>]*>", "", svg_txt)
  html <- tempfile(fileext = ".html")
  writeLines(c("<!doctype html><html><head><meta charset='utf-8'><style>", css, "</style></head><body>", svg_txt, "</body></html>"), html, useBytes = TRUE)
  out <- normalizePath(pdf, winslash = "\\", mustWork = FALSE)
  ud <- file.path(tempdir(), "yir_edge_profile")
  res <- suppressWarnings(system2(edge, c("--headless", "--disable-gpu", "--no-pdf-header-footer", "--allow-file-access-from-files",
                                          paste0("--user-data-dir=", shQuote(ud)), paste0("--print-to-pdf=", shQuote(out)),
                                          paste0("file:///", normalizePath(html, winslash = "/"))), stdout = FALSE, stderr = FALSE, timeout = 60))
  invisible(file.exists(pdf))
}

# ---- Interactive HTML (optional) -------------------------------------------------------------------------------------
# A plotly version of a ggplot, sharing one library folder per family (no pandoc needed).
yir_interactive <- function(p, id, family, title = NULL) {
  if (!requireNamespace("plotly", quietly = TRUE)) return(invisible(NULL))
  d <- yir_path("figures", family, "interactive"); dir.create(d, recursive = TRUE, showWarnings = FALSE)
  w <- tryCatch(plotly::ggplotly(p), error = function(e) NULL)
  if (is.null(w)) return(invisible(NULL))
  if (!is.null(title)) w <- plotly::layout(w, title = list(text = title, x = 0, font = list(size = 14)))
  f <- file.path(d, paste0(id, ".html"))
  htmlwidgets::saveWidget(w, f, selfcontained = FALSE, libdir = "lib", title = id)
  invisible(f)
}

# ---- Main renderer ---------------------------------------------------------------------------------------------------
yir_render <- function(id, family, build, body_h, title, subtitle = NULL, notes = character(), source = "",
                       data = NULL, meta = list(), grounds = c("white", "blue"), eyebrow = NULL, label = NULL,
                       pdf = TRUE, interactive = FALSE) {
  fam_labels <- c("01_hormuz" = "Hormuz and electrification", "02_ai" = "The physical economy of AI",
                  "03_abundance" = "Electricity abundance", "04_trade" = "Industrial cooperation",
                  "05_industrial_policy" = "Industrial policy")
  if (is.null(eyebrow)) eyebrow <- paste("2026 in review |", fam_labels[[family]])
  if (is.null(label)) label <- paste("Chart", sub("^0?([0-9]+[A-Z]?).*$", "\\1", id))
  fdir <- yir_path("figures", family)
  files <- list()
  heights <- c()
  for (ground in grounds) {
    list2env(yir_palette(ground), globalenv())
    gdir <- file.path(fdir, ground); dir.create(gdir, recursive = TRUE, showWarnings = FALSE)
    ragg::agg_capture(width = COD_CARD$width, height = 16, units = "in", res = 72)
    card <- tryCatch({
      b <- build()
      if (inherits(b, "ggplot")) b <- cod_card_body(b, body_h)
      cod_card(b$grob, b$height, title, subtitle, c(notes[nzchar(notes)], source), ink = YIR_INK,
               family = FAM, family_medium = FAM_MEDIUM, eyebrow = eyebrow, label = label)
    }, finally = grDevices::dev.off())
    f <- file.path(gdir, id)
    ragg::agg_png(paste0(f, ".png"), width = card$width, height = card$height, units = "in", res = 300, background = YIR_INK[["surface"]])
    grid::grid.draw(card$grob); grDevices::dev.off()
    svglite::svglite(paste0(f, ".svg"), width = card$width, height = card$height, bg = YIR_INK[["surface"]])
    grid::grid.draw(card$grob); grDevices::dev.off()
    files[[ground]] <- list(png = sprintf("figures/%s/%s/%s.png", family, ground, id), svg = sprintf("figures/%s/%s/%s.svg", family, ground, id))
    if (pdf && ground == "white" && yir_svg_to_pdf(paste0(f, ".svg"), paste0(f, ".pdf"), card$width, card$height))
      files[[ground]]$pdf <- sprintf("figures/%s/%s/%s.pdf", family, ground, id)
    heights[ground] <- card$height
  }
  list2env(yir_palette("white"), globalenv())
  if (!is.null(data)) {
    dd <- file.path(fdir, "data"); dir.create(dd, recursive = TRUE, showWarnings = FALSE)
    utils::write.csv(data, file.path(dd, paste0(id, ".csv")), row.names = FALSE, na = "")
    files$data <- sprintf("figures/%s/data/%s.csv", family, id)
  }
  if (interactive) {
    p <- tryCatch(build(), error = function(e) NULL)
    if (inherits(p, "ggplot")) { h <- yir_interactive(p, id, family, title); if (!is.null(h)) files$interactive <- sprintf("figures/%s/interactive/%s.html", family, id) }
  }
  md <- file.path(fdir, "meta"); dir.create(md, recursive = TRUE, showWarnings = FALSE)
  m <- c(list(id = id, family = family, title = title, subtitle = if (is.null(subtitle)) "" else subtitle,
              notes = I(as.list(notes)), source = source, files = files, height_in = as.list(heights),
              rendered = format(Sys.time(), "%Y-%m-%d %H:%M")), meta)
  for (k in c("caveats", "sources")) if (!is.null(m[[k]])) m[[k]] <- I(as.list(m[[k]]))
  jsonlite::write_json(m, file.path(md, paste0(id, ".json")), auto_unbox = TRUE, pretty = TRUE, null = "null", na = "null")
  message(sprintf("Rendered %s (%s) %.1f in tall", id, paste(grounds, collapse = "+"), heights[[1]]))
  invisible(files)
}
