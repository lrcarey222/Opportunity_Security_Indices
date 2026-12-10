# Print a PDF for every figures/svg/*.svg that lacks one (IO). Edge headless times out when many charts render in
# parallel; run this once, sequentially, after a parallel build. Card size is read from the SVG's width/height (pt).
source(file.path(Sys.getenv("YF_DIR", "charts/yards_fences"), "scripts", "lib_render.R"))
svgs <- list.files(yf_path("figures", "svg"), pattern = "\\.svg$", full.names = TRUE)
svgs <- svgs[!grepl("fig00_", svgs)]
todo <- svgs[!file.exists(file.path(yf_path("figures", "pdf"), sub("\\.svg$", ".pdf", basename(svgs))))]
message(length(todo), " of ", length(svgs), " SVGs lack a PDF")
for (s in todo) {
  head <- paste(readLines(s, n = 3, warn = FALSE), collapse = " ")
  w <- as.numeric(sub(".*width='([0-9.]+)pt'.*", "\\1", head)) / 72
  h <- as.numeric(sub(".*height='([0-9.]+)pt'.*", "\\1", head)) / 72
  out <- file.path(yf_path("figures", "pdf"), sub("\\.svg$", ".pdf", basename(s)))
  ok <- FALSE
  for (k in 1:2) if (!ok) ok <- yf_svg_to_pdf(s, out, w, h)
  message(sprintf("%-60s %s", basename(out), if (ok) "ok" else "FAILED"))
  # keep the meta JSON's file list in step
  id <- sub("_blue$", "", sub("\\.svg$", "", basename(s))); ground <- if (grepl("_blue\\.svg$", s)) "blue" else "white"
  mf <- yf_path("figures", "meta", paste0(id, ".json"))
  if (ok && file.exists(mf)) {
    m <- jsonlite::read_json(mf)
    m$files[[ground]]$pdf <- sprintf("figures/pdf/%s", basename(out))
    for (k in c("notes", "caveats", "sources", "inputs")) if (!is.null(m[[k]])) m[[k]] <- I(m[[k]])
    jsonlite::write_json(m, mf, auto_unbox = TRUE, pretty = TRUE, null = "null", na = "null")
  }
}
