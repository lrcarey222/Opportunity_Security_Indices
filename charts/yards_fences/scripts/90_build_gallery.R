# Gallery, manifest and compiled docs for the Yards & Fences charts (IO).
#
# Reads figures/meta/*.json (written by yf_render) and notes/figNN.md (written by each figure script), then writes:
#   chart_manifest.csv  one row per chart: id, figure, version, headline, status, placement, vintage, files
#   captions.md         headline + caption + source note per chart, in figure order
#   methodology.md      the Method + Caveats + Discrepancies sections of every notes file, plus the input register
#   qc_report.md        the QC sections of every notes file + the input vintage register (data/inputs_used/*.csv)
#   gallery.html        standalone contact sheet (relative links; open from this folder) with white/navy toggle
# findings.md and README.md are written by hand.

fa <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]), winslash = "/")) else "charts/yards_fences/scripts"
yf_dir <- normalizePath(Sys.getenv("YF_DIR", dirname(here)), winslash = "/")
p <- function(...) file.path(yf_dir, ...)

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0 || (length(a) == 1 && is.na(a))) b else a
one <- function(x) if (is.null(x)) "" else paste(unlist(x), collapse = " ")
esc <- function(x) { x <- gsub("&", "&amp;", x, fixed = TRUE); x <- gsub("<", "&lt;", x, fixed = TRUE); gsub(">", "&gt;", x, fixed = TRUE) }

metas <- lapply(sort(list.files(p("figures", "meta"), pattern = "\\.json$", full.names = TRUE)), jsonlite::read_json)
metas <- Filter(function(m) !grepl("^fig00", m$id), metas)
fig_of <- function(id) sub("^fig([0-9]+).*$", "\\1", id)

# ---- notes ---------------------------------------------------------------------------------------------------------
read_notes <- function(n) { f <- p("notes", sprintf("fig%s.md", n)); if (file.exists(f)) readLines(f, warn = FALSE, encoding = "UTF-8") else character() }
section <- function(lines, heads) {
  if (!length(lines)) return(character())
  idx <- grep("^## ", lines); out <- character()
  for (k in seq_along(idx)) {
    h <- sub("^## +", "", lines[idx[k]])
    if (any(vapply(heads, function(x) grepl(paste0("^", x), h, ignore.case = TRUE), logical(1)))) {
      end <- if (k < length(idx)) idx[k + 1] - 1 else length(lines)
      out <- c(out, sub("^## ", "### ", lines[idx[k]:end]), "")
    }
  }
  out
}
fig_titles <- c("01" = "Three yards, variable fences", "02" = "Concentration is not vulnerability",
                "03" = "Cooperation versus new productive capacity", "04" = "Strategic industrial value versus US competitive position",
                "05" = "One technology, multiple yards", "06" = "Tariff exposure among trusted and coercive suppliers",
                "07" = "Strategic priorities versus actual tariff policy (tariff alignment audit)",
                "08" = "The affordability cost of protection (exploratory)", "09" = "Industrial capabilities evolve over time (exploratory)",
                "10" = "Complementary allied industrial capabilities (exploratory)")
figs <- sort(unique(c(vapply(metas, function(m) fig_of(m$id), ""), sub("^fig([0-9]+)\\.md$", "\\1", list.files(p("notes"), pattern = "^fig[0-9]+\\.md$")))))

# ---- manifest ------------------------------------------------------------------------------------------------------
man <- do.call(rbind, lapply(metas, function(m) data.frame(
  id = m$id, figure = fig_of(m$id), version = one(m$version), headline = one(m$headline %||% m$title),
  title_on_chart = one(m$title), status = one(m$status), placement = one(m$placement), vintage = one(m$vintage),
  width_in = one(m$width_in), height_in = one(m$height_in$white),
  png = one(m$files$white$png), png_blue = one(m$files$blue$png), svg = one(m$files$white$svg), svg_blue = one(m$files$blue$svg),
  pdf = one(m$files$white$pdf), pdf_blue = one(m$files$blue$pdf), data = one(m$files$data),
  notes = sprintf("notes/fig%s.md", fig_of(m$id)), rendered = one(m$rendered), stringsAsFactors = FALSE)))
utils::write.csv(man, p("chart_manifest.csv"), row.names = FALSE, na = "")

# ---- captions.md ---------------------------------------------------------------------------------------------------
cap <- c("# Yards & Fences: proposed headlines, captions and source notes", "",
         "Compiled by scripts/90_build_gallery.R from each chart's metadata. The on-chart title is the proposed headline unless noted.", "")
for (n in figs) {
  cap <- c(cap, sprintf("## Figure %s. %s", as.integer(n), fig_titles[[n]] %||% ""), "")
  for (m in Filter(function(m) fig_of(m$id) == n, metas)) {
    cap <- c(cap, sprintf("### `%s`%s", m$id, if (nzchar(one(m$version))) paste0(" (", one(m$version), ")") else ""), "",
             sprintf("**Headline:** %s", one(m$headline %||% m$title)), "",
             if (nzchar(one(m$subtitle))) c(sprintf("**Subtitle:** %s", one(m$subtitle)), "") else NULL,
             sprintf("**Caption:** %s", one(m$caption)), "",
             if (length(m$notes)) c(sprintf("**Notes on chart:** %s", one(m$notes)), "") else NULL,
             sprintf("**Source note:** %s", one(m$source)), "",
             sprintf("**Status:** %s. **Vintage:** %s", one(m$status), one(m$vintage)), "")
  }
}
writeLines(enc2utf8(cap), p("captions.md"), useBytes = TRUE)

# ---- methodology.md / qc_report.md ---------------------------------------------------------------------------------
reg <- list.files(p("data", "inputs_used"), pattern = "\\.csv$", full.names = TRUE)
reg_tbl <- if (length(reg)) do.call(rbind, lapply(reg, utils::read.csv, stringsAsFactors = FALSE, colClasses = "character")) else NULL
reg_md <- if (is.null(reg_tbl)) "(no inputs logged)" else c("| Figure | Root | File | Bytes | Modified | md5 |", "|---|---|---|---:|---|---|",
  sprintf("| %s | %s | `%s` | %s | %s | `%s` |", reg_tbl$figure, reg_tbl$root, reg_tbl$file, reg_tbl$bytes, reg_tbl$modified, substr(reg_tbl$md5, 1, 10)))
meth <- c("# Yards & Fences charts: methodology", "",
          "Compiled from the Method, Caveats and Discrepancies sections of notes/figNN.md by scripts/90_build_gallery.R. Shared rules, data vintage and code layout: PLAN.md. Input roots: config.yml.", "")
qc <- c("# Yards & Fences charts: QC report", "",
        "Compiled from the QC sections of notes/figNN.md (builder checks, then an independent reviewer's adversarial pass) by scripts/90_build_gallery.R.", "")
for (n in figs) {
  nl <- read_notes(n)
  meth <- c(meth, sprintf("## Figure %s. %s", as.integer(n), fig_titles[[n]] %||% ""), "", section(nl, c("Method", "Caveats", "Discrepanc")))
  qc <- c(qc, sprintf("## Figure %s. %s", as.integer(n), fig_titles[[n]] %||% ""), "", section(nl, c("QC", "Status")))
}
meth <- c(meth, "## Input vintage register", "", "Every file each figure script read (via yf_in), with size, timestamp and md5.", "", reg_md, "")
qc <- c(qc, "## Input vintage register", "", reg_md, "")
writeLines(enc2utf8(meth), p("methodology.md"), useBytes = TRUE)
writeLines(enc2utf8(qc), p("qc_report.md"), useBytes = TRUE)

# ---- gallery.html --------------------------------------------------------------------------------------------------
status_class <- function(s) if (grepl("^Publication", s, TRUE)) "ready" else if (grepl("valid", s, TRUE)) "validate" else "explore"
cards <- character()
for (n in figs) {
  ms <- Filter(function(m) fig_of(m$id) == n, metas)
  if (!length(ms)) next
  cards <- c(cards, sprintf("<section id='fig%s'><h2>Figure %s <span>%s</span></h2><div class='grid'>", n, as.integer(n), esc(fig_titles[[n]] %||% "")))
  for (m in ms) {
    st <- one(m$status)
    links <- c(sprintf("<a href='%s'>data (CSV)</a>", one(m$files$data)),
               sprintf("<a href='%s'>SVG</a>", one(m$files$white$svg)), if (nzchar(one(m$files$white$pdf))) sprintf("<a href='%s'>PDF</a>", one(m$files$white$pdf)),
               sprintf("<a href='%s'>PNG</a>", one(m$files$white$png)), sprintf("<a href='notes/fig%s.md'>notes &amp; method</a>", n))
    cards <- c(cards, sprintf(paste0(
      "<article><div class='meta'><code>%s</code>%s<span class='st %s'>%s</span></div>",
      "<a href='%s' target='_blank'><img loading='lazy' class='w' src='%s' alt='%s'><img loading='lazy' class='b' src='%s' alt='%s (navy)'></a>",
      "<h3>%s</h3><p class='cap'>%s</p><p><b>Takeaway.</b> %s</p><p class='small'><b>Vintage.</b> %s</p><p class='links'>%s</p></article>"),
      esc(m$id), if (nzchar(one(m$version))) sprintf(" <span class='ver'>%s</span>", esc(one(m$version))) else "",
      status_class(st), esc(st), one(m$files$white$png), one(m$files$white$png), esc(one(m$title)), one(m$files$blue$png), esc(one(m$title)),
      esc(one(m$headline %||% m$title)), esc(one(m$caption)), esc(one(m$finding)), esc(one(m$vintage)), paste(links, collapse = " · ")))
  }
  cards <- c(cards, "</div></section>")
}
nav <- paste(sprintf("<a href='#fig%s'>%s</a>", figs, as.integer(figs)), collapse = "")
html <- c("<!doctype html><html lang='en'><head><meta charset='utf-8'><meta name='viewport' content='width=device-width,initial-scale=1'>",
  "<title>Yards &amp; Fences: chart gallery</title><style>",
  "body{font-family:Roboto,Segoe UI,Arial,sans-serif;margin:0;background:#f3f4f6;color:#111827}",
  "header{background:#001f3e;color:#fff;padding:22px 32px;border-top:6px solid #f58229}header h1{margin:0;font-weight:500}header p{margin:6px 0 0;color:#d1d5db;max-width:70em}",
  "nav{position:sticky;top:0;background:#fff;border-bottom:1px solid #e5e7eb;padding:8px 32px;z-index:2;display:flex;gap:6px;align-items:center;flex-wrap:wrap}",
  "nav a{padding:3px 9px;border-radius:4px;background:#eef6f9;color:#016787;text-decoration:none;font-weight:500}nav label{margin-left:auto;font-size:14px}",
  "section{padding:8px 32px}h2{font-weight:500;border-bottom:3px solid #f58229;display:inline-block;padding-bottom:2px}h2 span{color:#374151;font-weight:400}",
  ".grid{display:grid;grid-template-columns:repeat(auto-fill,minmax(440px,1fr));gap:20px}",
  "article{background:#fff;border:1px solid #e5e7eb;border-radius:6px;padding:14px}article img{width:100%;border:1px solid #e5e7eb}",
  "body.navy img.w{display:none}body:not(.navy) img.b{display:none}",
  "h3{font-size:16px;font-weight:500;margin:10px 0 6px}.cap{color:#374151;font-size:14px}p{font-size:14px;line-height:1.45}.small{font-size:12.5px;color:#6b7280}",
  ".meta{display:flex;gap:8px;align-items:center;font-size:12px;margin-bottom:8px}.ver{background:#eef6f9;color:#016787;padding:1px 6px;border-radius:3px}",
  ".st{margin-left:auto;padding:2px 8px;border-radius:10px;font-weight:500}.ready{background:#dcf2f2;color:#0f5f5f}.validate{background:#fde6d4;color:#9a3f00}.explore{background:#e5e7eb;color:#374151}",
  ".links a{color:#016787}</style></head><body>",
  "<header><h1>Yards &amp; Fences: publication chart gallery</h1><p>Every exhibit and alternative version for the NEIS Center's Yards &amp; Fences report, on the white and NEIS navy grounds. Status: <b>Publication-ready</b>, <b>Requires targeted validation</b> or <b>Exploratory</b>. Click a chart for the full-resolution PNG; data, SVG, PDF and methodology links sit under each card. Recommended package and findings: findings.md.</p></header>",
  sprintf("<nav>Figures %s<label><input type='checkbox' onchange=\"document.body.classList.toggle('navy',this.checked)\"> NEIS navy ground</label></nav>", nav),
  cards, sprintf("<section><p class='small'>Built %s from figures/meta and notes/. Manifest: <a href='chart_manifest.csv'>chart_manifest.csv</a> · <a href='captions.md'>captions.md</a> · <a href='methodology.md'>methodology.md</a> · <a href='findings.md'>findings.md</a> · <a href='qc_report.md'>qc_report.md</a></p></section>", format(Sys.Date())),
  "</body></html>")
writeLines(enc2utf8(html), p("gallery.html"), useBytes = TRUE)
message(sprintf("Gallery: %d charts across %d figures -> %s", length(metas), length(figs), p("gallery.html")))
