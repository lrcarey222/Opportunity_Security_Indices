# 2026 Year in Review: build the chart gallery (index.html) and the merged source register (data/sources.csv).
#
#   Rscript charts/2026_year_in_review/scripts/90_build_gallery.R
#
# Reads figures/<family>/meta/*.json written by yir_render() and data/sources_<family>.csv written by
# yir_register_source(). The page shows every chart on the white or navy ground (toggle), groups variants under their
# parent chart (meta$variant_of), and links the PNG / SVG / PDF / CSV / interactive files.

fa <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
yir_dir <- normalizePath(file.path(dirname(sub("^--file=", "", fa[1])), ".."), winslash = "/")
rd_json <- function(f) jsonlite::fromJSON(f, simplifyVector = FALSE)
esc <- function(x) { x <- if (is.null(x)) "" else paste(unlist(x), collapse = " "); x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE); gsub(">", "&gt;", x, fixed = TRUE) }
`%||%` <- function(a, b) if (is.null(a) || (length(a) == 1 && is.na(a))) b else a

families <- c("01_hormuz" = "1. Hormuz and the electrification response",
              "02_ai" = "2. The financial and physical economies of AI",
              "03_abundance" = "3. Electricity abundance and national competitiveness",
              "04_trade" = "4. The emerging architecture of international industrial cooperation",
              "05_industrial_policy" = "5. Industrial policy strength, spending and strategic prioritization")
fam_q <- c("01_hormuz" = "Did the 2026 energy security shock accelerate electrification, and how did the response differ across countries?",
           "02_ai" = "How quickly are the financial, investment, manufacturing and electricity foundations of the AI economy expanding relative to one another?",
           "03_abundance" = "Which countries are building abundant, affordable electricity systems capable of supporting electrification and industrial growth?",
           "04_trade" = "What international economic architecture is emerging beneath ongoing trade tensions, and how much of it is translating into industrial activity?",
           "05_industrial_policy" = "Which countries are developing strong industrial policy mixes, where are they deploying fiscal resources, and how well do priorities align with capabilities?")

# ---- merge source registers ----
src_files <- list.files(file.path(yir_dir, "data"), pattern = "^sources_.*\\.csv$", full.names = TRUE)
if (length(src_files)) {
  S <- do.call(rbind, lapply(src_files, function(f) { x <- utils::read.csv(f, stringsAsFactors = FALSE, check.names = FALSE, na.strings = "")
    x[] <- lapply(x, as.character); x }))
  S <- S[order(S$family, S$source_id), ]
  utils::write.csv(S, file.path(yir_dir, "data", "sources.csv"), row.names = FALSE, na = "")
  message("Merged ", nrow(S), " sources into data/sources.csv")
}

# ---- collect chart metadata ----
metas <- list()
for (fam in names(families)) {
  fs <- sort(list.files(file.path(yir_dir, "figures", fam, "meta"), pattern = "\\.json$", full.names = TRUE))
  fs <- fs[!grepl("^00_", basename(fs))]
  for (f in fs) { m <- rd_json(f); m$family <- fam; metas[[m$id]] <- m }
}
message("Charts: ", length(metas))

link <- function(href, label) if (is.null(href) || !nzchar(href)) "" else sprintf('<a href="%s" target="_blank" rel="noopener">%s</a>', esc(href), label)
li <- function(x) { x <- unlist(x); x <- x[nzchar(x)]; if (!length(x)) "" else paste0("<ul>", paste0("<li>", vapply(x, esc, ""), "</li>", collapse = ""), "</ul>") }
field <- function(lbl, val, html = FALSE) { v <- if (html) val else esc(val); if (!nzchar(v)) "" else sprintf('<div class="f"><span class="k">%s</span><div class="v">%s</div></div>', lbl, v) }

variant_html <- function(m, active) {
  fw <- m$files$white %||% list(); fb <- m$files$blue %||% list()
  # the published copy carries PNGs and CSVs only (SVG/PDF stay in the repository folder)
  dl <- if (PUB) paste(c(link(fw$png, "PNG"), link(fb$png, "PNG (navy)"), link(m$files$data, "Chart data (CSV)")), collapse = " ") else
    paste(c(link(fw$png, "PNG"), link(fb$png, "PNG (navy)"), link(fw$svg, "SVG"), link(fb$svg, "SVG (navy)"), link(fw$pdf, "PDF"),
            link(m$files$data, "Chart data (CSV)"), link(m$files$interactive, "Interactive")), collapse = " ")
  dl <- gsub("\\s+", " ", dl)
  badges <- paste0(if (isTRUE(m$recommended)) '<span class="badge rec">Recommended for this family</span>' else "",
                   if (identical(m$publication, FALSE)) '<span class="badge an">Analytical version</span>' else '<span class="badge pub">Publication version</span>')
  sprintf(paste0('<div class="variant%s" data-id="%s">',
                 '<div class="fig"><img loading="lazy" class="g-white" src="%s" alt="%s"><img loading="lazy" class="g-blue" src="%s" alt="%s (navy)"></div>',
                 '<div class="meta"><div class="idline"><code>%s</code>%s</div><h3>%s</h3><p class="sub">%s</p>%s%s%s%s%s%s<div class="dl">%s</div></div></div>'),
          if (active) " active" else "", esc(m$id), esc(fw$png %||% ""), esc(m$title), esc(fb$png %||% fw$png %||% ""), esc(m$title),
          esc(m$id), badges, esc(m$title), esc(m$subtitle),
          field("Measures", m$measures %||% ""), field("Principal finding", m$finding %||% ""),
          field("Coverage", m$coverage %||% ""), field("Vintage", m$vintage %||% ""),
          field("Caveats", li(m$caveats %||% list()), html = TRUE),
          field("Question for 2027", m$question_2027 %||% ""), dl)
}


# ---- page assembly ----------------------------------------------------------------------------------------------------
# Two outputs: index.html (local, full document, links to SVG/PDF/interactive files) and publish/index.html (the claude.ai
# artifact copy: page content only, PNG + CSV links; scripts/92_stage_publish.R copies the files it references).
build_sections <- function() {
  sections <- character(); toc <- character()
  for (fam in names(families)) {
    ms <- Filter(function(m) identical(m$family, fam), metas)
    if (!length(ms)) {
      sections <- c(sections, sprintf('<section id="%s"><h2>%s</h2><p class="q">%s</p><p class="empty">No charts rendered yet.</p></section>', fam, esc(families[[fam]]), esc(fam_q[[fam]])))
      toc <- c(toc, sprintf('<a href="#%s">%s</a>', fam, esc(sub("^([0-9]+)\\. ", "\\1 ", families[[fam]]))))
      next
    }
    ids <- names(ms)
    parent <- vapply(ms, function(m) { v <- m$variant_of %||% ""; if (nzchar(v) && v %in% ids) v else m$id }, "")
    for (k in seq_along(parent)) { p <- parent[k]; while (parent[[p]] != p) p <- parent[[p]]; parent[k] <- p }   # variant chains
    groups <- split(ids, factor(parent, levels = unique(parent[order(parent)])))
    cards <- vapply(names(groups), function(g) {
      members <- c(g, setdiff(groups[[g]], g))
      tabs <- if (length(members) > 1) paste0('<div class="tabs" role="tablist">', paste0(sprintf('<button class="tab%s" data-target="%s">%s</button>',
                                       ifelse(seq_along(members) == 1, " active", ""), members,
                                       vapply(members, function(i) esc(sub(paste0("^", g, "_?"), "", i) %||% i), "")), collapse = ""), '</div>') else ""
      tabs <- gsub('>(</button>)', '>main\\1', tabs)
      body <- paste0(vapply(seq_along(members), function(k) variant_html(ms[[members[k]]], k == 1), ""), collapse = "")
      rec <- any(vapply(members, function(i) isTRUE(ms[[i]]$recommended), TRUE))
      sprintf('<article class="chart%s" id="c-%s">%s%s</article>', if (rec) " recommended" else "", esc(g), tabs, body)
    }, "")
    sections <- c(sections, sprintf('<section id="%s"><h2>%s</h2><p class="q">%s</p><p class="count">%d charts in %d groups; the orange-outlined card is the recommended chart for this family</p>%s</section>',
                                    fam, esc(families[[fam]]), esc(fam_q[[fam]]), length(ms), length(groups), paste(cards, collapse = "\n")))
    toc <- c(toc, sprintf('<a href="#%s">%s <span>%d</span></a>', fam, esc(sub("^([0-9]+)\\. ", "\\1 ", families[[fam]])), length(ms)))
  }
  list(sections = sections, toc = toc)
}

# Layout: a navy NEIS masthead, a sticky family nav with the chart-ground toggle, then one card per chart group.
css <- '
:root{--navy:#001f3e;--orange:#f58229;--bg:#f3f4f6;--card:#ffffff;--ink:#111827;--ink2:#374151;--muted:#6b7280;--line:#e5e7eb;
  --chip:#eef6fa;--chip-ink:#016787;--chip-line:#c6e3ef;--head-ink:#ffffff;--head-sub:#d1d5db;--head-link:#fbbf77;
  --sans:Roboto,system-ui,-apple-system,"Segoe UI",sans-serif}
@media (prefers-color-scheme:dark){:root:not([data-theme="light"]){--bg:#0b1726;--card:#10233a;--ink:#f3f4f6;--ink2:#d1d5db;--muted:#9ca3af;--line:#24405f;
  --chip:#0e2a47;--chip-ink:#8fd0ea;--chip-line:#24405f;color-scheme:dark}}
:root[data-theme="dark"]{--bg:#0b1726;--card:#10233a;--ink:#f3f4f6;--ink2:#d1d5db;--muted:#9ca3af;--line:#24405f;
  --chip:#0e2a47;--chip-ink:#8fd0ea;--chip-line:#24405f;color-scheme:dark}
*{box-sizing:border-box}
body{margin:0;background:var(--bg);color:var(--ink);font:15px/1.5 var(--sans)}
.gut{max-width:1280px;margin:0 auto;padding-left:max(16px,env(safe-area-inset-left,0px));padding-right:max(16px,env(safe-area-inset-right,0px))}
header{background:var(--navy);color:var(--head-ink);border-top:6px solid var(--orange);padding-block:28px 22px}
header h1{font-weight:500;font-size:clamp(22px,3.2vw,32px);line-height:1.2;margin:0 0 8px;text-wrap:balance}
header p{color:var(--head-sub);margin:0;max-width:70ch}
header a{color:var(--head-link)}
nav{position:sticky;top:env(safe-area-inset-top,0px);z-index:5;background:var(--card);border-bottom:1px solid var(--line)}
nav .gut{display:flex;gap:10px;align-items:center;padding-block:8px}
nav .toc{display:flex;gap:6px;overflow-x:auto;min-width:0;flex:1}
nav a{white-space:nowrap;color:var(--ink2);text-decoration:none;padding:6px 10px;border-radius:6px;font-size:13.5px}
nav a:hover,nav a:focus-visible{background:var(--bg)} nav a span{color:var(--muted);font-size:12px}
.toggle{margin-left:auto;display:flex;border:1px solid var(--line);border-radius:999px;overflow:hidden;flex:none}
.toggle button{border:0;background:var(--card);padding:6px 12px;font:inherit;font-size:13px;cursor:pointer;color:var(--ink2)}
.toggle button.on{background:var(--navy);color:#ffffff}
main{padding-block:8px 64px}
section{margin-top:36px}
section h2{font-weight:500;font-size:22px;margin:0 0 4px;padding-top:8px;border-top:3px solid var(--orange);display:inline-block;text-wrap:balance}
.q{color:var(--ink2);margin:4px 0 2px;max-width:75ch}.count{color:var(--muted);font-size:13px;margin:0 0 14px}
.empty{color:var(--muted);font-style:italic}
article.chart{background:var(--card);border:1px solid var(--line);border-radius:10px;margin:16px 0;padding:14px}
article.recommended{border-color:var(--orange);box-shadow:0 0 0 1px var(--orange)}
.tabs{display:flex;flex-wrap:wrap;gap:6px;margin-bottom:10px}
.tab{border:1px solid var(--line);background:var(--card);border-radius:999px;padding:4px 10px;font:inherit;font-size:12.5px;cursor:pointer;color:var(--ink2)}
.tab.active{background:var(--navy);border-color:var(--navy);color:#ffffff}
button:focus-visible{outline:2px solid var(--orange);outline-offset:2px}
.variant{display:none;gap:18px;grid-template-columns:minmax(0,1.25fr) minmax(0,1fr)}
.variant.active{display:grid}
.fig,.meta{min-width:0}
.fig img{width:100%;max-width:100%;height:auto;display:block;border:1px solid var(--line);border-radius:4px}
body.blue .g-white,body:not(.blue) .g-blue{display:none}
.idline{display:flex;flex-wrap:wrap;gap:6px;align-items:center}
code{font-size:12px;background:var(--bg);padding:2px 6px;border-radius:4px;color:var(--ink2);overflow-wrap:anywhere}
.badge{font-size:11.5px;padding:2px 8px;border-radius:999px;border:1px solid var(--line);color:var(--muted)}
.badge.rec{background:var(--orange);border-color:var(--orange);color:#ffffff}
.badge.an{background:var(--chip);color:var(--chip-ink);border-color:var(--chip-line)}
.meta h3{font-weight:500;font-size:17px;line-height:1.3;margin:8px 0 4px;text-wrap:balance}
.sub{color:var(--ink2);margin:0 0 10px;font-size:14px}
.f{margin:8px 0}.k{display:block;font-size:11.5px;text-transform:uppercase;letter-spacing:.04em;color:var(--muted)}
.v{font-size:14px;font-variant-numeric:tabular-nums}.v ul{margin:2px 0 0 18px;padding:0}
.dl{margin-top:12px;display:flex;flex-wrap:wrap;gap:6px}
.dl a{font-size:12.5px;color:var(--chip-ink);text-decoration:none;border:1px solid var(--chip-line);border-radius:6px;padding:3px 8px}
.dl a:hover,.dl a:focus-visible{background:var(--chip)}
footer{padding-block:0 40px;color:var(--muted);font-size:13px}
@media (max-width:900px){.variant.active{grid-template-columns:1fr}}
'
js <- '
(function(){
  var btns=document.querySelectorAll(".toggle button");
  function setGround(g,save){btns.forEach(function(x){x.classList.toggle("on",x.dataset.g===g);x.setAttribute("aria-pressed",x.dataset.g===g)});
    document.body.classList.toggle("blue",g==="blue");if(save){try{localStorage.setItem("yir-ground",g)}catch(e){}}}
  btns.forEach(function(b){b.addEventListener("click",function(){setGround(b.dataset.g,true)})});
  var saved=null;try{saved=localStorage.getItem("yir-ground")}catch(e){}
  setGround(saved||"white",false);
  document.querySelectorAll("article.chart").forEach(function(a){
    a.querySelectorAll(".tab").forEach(function(t){t.addEventListener("click",function(){
      a.querySelectorAll(".tab").forEach(function(x){x.classList.toggle("active",x===t)});
      a.querySelectorAll(".variant").forEach(function(v){v.classList.toggle("active",v.dataset.id===t.dataset.target)});
    })});
  });
})();
'
page_body <- function(S) {
  docs <- 'Read alongside: <a href="findings.md">findings memo</a> &middot; <a href="chart_catalog.md">chart catalogue</a> &middot; <a href="methodology.md">methodology</a> &middot; <a href="data/sources.csv">source register (CSV)</a>.'
  c('<header><div class="gut"><h1>Five Moments That Defined Energy Industrial Strategy in 2026</h1>',
    sprintf('<p>Chart gallery for the NEIS Center year-in-review Substack: every primary chart and defensible alternative, with what it measures, its finding, coverage, caveats and data. Data run %s. %s</p></div></header>', format(Sys.Date(), "%d %B %Y"), docs),
    '<nav aria-label="Chart families"><div class="gut"><div class="toc">', paste(S$toc, collapse = ""), '</div>',
    '<div class="toggle" role="group" aria-label="Chart ground"><button class="on" data-g="white" aria-pressed="true">White</button><button data-g="blue" aria-pressed="false">Navy</button></div></div></nav>',
    '<main class="gut">', S$sections, '</main>',
    '<footer class="gut">Charts: NEIS Center. Data are observed unless labelled as estimates, forecasts or announcements; partial-year 2026 values are labelled; missing values are shown as missing, never as zero. See the methodology for definitions and limitations.</footer>',
    '<script>', js, '</script>')
}

for (PUB in c(FALSE, TRUE)) {
  S <- build_sections()
  fonts <- '<link rel="preconnect" href="https://fonts.googleapis.com"><link href="https://fonts.googleapis.com/css2?family=Roboto:wght@400;500;700&display=swap" rel="stylesheet">'
  if (!PUB) {
    html <- c('<!doctype html><html lang="en"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1,viewport-fit=cover">',
              '<title>2026 Year in Review Charts</title>', fonts, '<style>', css, '</style></head><body>', page_body(S), '</body></html>')
    out <- file.path(yir_dir, "index.html")
  } else {
    html <- c('<!DOCTYPE html><html lang="en"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1">',
              '<title>2026 Year in Review Charts</title>', fonts, '<style>', css, '</style></head><body>', page_body(S), '</body></html>')
    dir.create(file.path(yir_dir, "publish"), showWarnings = FALSE)
    out <- file.path(yir_dir, "publish", "index.html")
  }
  writeLines(html, out, useBytes = TRUE)
  message("Wrote ", out)
}
