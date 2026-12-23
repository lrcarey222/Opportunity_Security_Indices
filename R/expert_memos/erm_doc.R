# Expert review memos: document assembly (pure; no IO).
#
# A memo source (docs/expert_review_memos/src/<id>.md) is Markdown with three additions:
#   {{key}}            a fact from the fact table (R/expert_memos/erm_facts.R); {{key|cap}} capitalizes the
#                      first letter, {{key|lower}} lowers it
#   [[src:id]]         cites a registry source where a sentence rests on a method or curated input, not on a fact
#   ```exhibit ...```  a YAML block that becomes a numbered exhibit (R/expert_memos/erm_charts.R)
# The front matter (between --- lines) carries `subtitle`.
#
# erm_resolve() turns the source into final Markdown: values in, exhibits replaced by image references and
# captions, the sources of every paragraph appended as bracketed reference numbers in order of first use.
# erm_lint() checks it. erm_html() and erm_ast() give the print HTML and the structure the Word builder reads.

`%||%` <- function(a, b) if (is.null(a)) b else a

erm_split_front <- function(lines) {
  if (length(lines) && trimws(lines[1]) == "---") {
    end <- which(trimws(lines) == "---")[2]
    list(front = yaml::yaml.load(paste(lines[2:(end - 1)], collapse = "\n")), body = lines[(end + 1):length(lines)])
  } else list(front = list(), body = lines)
}

erm_cap <- function(x) paste0(toupper(substr(x, 1, 1)), substr(x, 2, nchar(x)))

# Replace {{key}} tokens in one string; returns list(text, keys, missing).
erm_fill <- function(text, fx) {
  m <- gregexpr("\\{\\{[^}]+\\}\\}", text, perl = TRUE)[[1]]
  if (m[1] == -1) return(list(text = text, keys = character(), missing = character()))
  toks <- regmatches(text, list(m))[[1]]
  keys <- character(); missing <- character()
  vals <- vapply(toks, function(t) {
    inner <- trimws(gsub("^\\{\\{|\\}\\}$", "", t))
    parts <- strsplit(inner, "|", fixed = TRUE)[[1]]
    key <- trimws(parts[1]); mod <- if (length(parts) > 1) trimws(parts[2]) else ""
    v <- fx$display[match(key, fx$key)]
    if (is.na(v)) { missing <<- c(missing, key); return(paste0("[[MISSING ", key, "]]")) }
    keys <<- c(keys, key)
    if (mod == "cap") v <- erm_cap(v)
    if (mod == "lower") v <- paste0(tolower(substr(v, 1, 1)), substr(v, 2, nchar(v)))
    v
  }, "")
  regmatches(text, list(m)) <- list(vals)
  list(text = text, keys = keys, missing = missing)
}

# Parse ```exhibit blocks out of the body: the block is replaced by a marker line "@@EXHIBIT n@@".
erm_extract_exhibits <- function(body) {
  out <- character(); ex <- list(); i <- 1
  while (i <= length(body)) {
    if (grepl("^```exhibit\\s*$", body[i])) {
      j <- i + 1
      while (j <= length(body) && !grepl("^```\\s*$", body[j])) j <- j + 1
      ex[[length(ex) + 1]] <- yaml::yaml.load(paste(body[(i + 1):(j - 1)], collapse = "\n"))
      out <- c(out, sprintf("@@EXHIBIT %d@@", length(ex)))
      i <- j + 1
    } else {
      out <- c(out, body[i]); i <- i + 1
    }
  }
  list(body = out, exhibits = ex)
}

# Split Markdown lines into blocks (paragraphs, list items, tables, headings) for source accounting.
erm_blocks <- function(body) {
  kind <- ifelse(grepl("^\\s*$", body), "blank",
          ifelse(grepl("^#{1,6} ", body), "heading",
          ifelse(grepl("^\\s*\\|", body), "table",
          ifelse(grepl("^\\s*([-*]|[0-9]+\\.) ", body), "item",
          ifelse(grepl("^@@EXHIBIT [0-9]+@@$", body), "exhibit",
          ifelse(grepl("^<", body), "html", "text"))))))
  id <- integer(length(body)); cur <- 0L; prev <- "blank"
  for (i in seq_along(body)) {
    k <- kind[i]
    new <- switch(k, blank = TRUE, heading = TRUE, exhibit = TRUE, html = TRUE, item = TRUE,
                  table = prev != "table", text = !(prev %in% c("text", "item")))
    if (new) cur <- cur + 1L
    id[i] <- cur
    if (k == "text" && prev == "item") kind[i] <- "item"
    prev <- if (k == "blank") "blank" else kind[i]
  }
  data.frame(line = body, kind = kind, block = id, stringsAsFactors = FALSE)
}

# Resolve a memo source. `exhibit_render(spec, n)` draws exhibit n and returns list(file, file_svg, alt, units,
# year, definitions, sources, keys). Returns list(md, keys, missing, refs, exhibits, front).
erm_resolve <- function(src_lines, fx, sources, exhibit_render) {
  sp <- erm_split_front(src_lines)
  ex <- erm_extract_exhibits(sp$body)
  bl <- erm_blocks(ex$body)
  ref_ids <- character()
  ref_of <- function(ids) {
    ids <- unique(ids[!is.na(ids) & nzchar(ids)])
    for (s in ids) if (!s %in% ref_ids) ref_ids <<- c(ref_ids, s)
    match(ids, ref_ids)
  }
  src_of_keys <- function(keys) unlist(strsplit(fx$source[match(keys, fx$key)], "[;|, ]+"))
  all_keys <- character(); missing <- character(); out <- character(); ex_out <- list()
  for (b in unique(bl$block)) {
    rows <- bl[bl$block == b, , drop = FALSE]
    k <- rows$kind[1]
    if (k == "exhibit") {
      n <- as.integer(sub("^@@EXHIBIT ([0-9]+)@@$", "\\1", rows$line[1]))
      spec <- ex$exhibits[[n]]
      txt <- lapply(spec[c("headline", "interpretation", "note")], function(s) if (is.null(s)) NULL else erm_fill(s, fx))
      keys <- unlist(lapply(txt, `[[`, "keys"))
      missing <- c(missing, unlist(lapply(txt, `[[`, "missing")))
      r <- exhibit_render(spec, n)
      refs <- ref_of(c(src_of_keys(keys), r$sources))
      all_keys <- c(all_keys, keys, r$keys)
      ex_out[[n]] <- list(n = n, type = spec$type, file = r$file, file_svg = r$file_svg, headline = txt$headline$text,
                          units = r$units, year = r$year, refs = refs)
      out <- c(out, sprintf("**Exhibit %d. %s**", n, txt$headline$text), "",
               sprintf("![%s](%s)", r$alt, r$file), "",
               sprintf("<span class=\"exnote\">**Reading the exhibit.** %s Units: %s. Reference year: %s. %s%s Source: [%s].</span>",
                       txt$interpretation$text %||% "", r$units, r$year, r$definitions,
                       if (!is.null(txt$note)) paste0(" ", txt$note$text) else "", paste(sort(refs), collapse = ", ")), "")
      next
    }
    filled <- lapply(rows$line, erm_fill, fx = fx)
    lines <- vapply(filled, `[[`, "", "text")
    keys <- unlist(lapply(filled, `[[`, "keys"))
    missing <- c(missing, unlist(lapply(filled, `[[`, "missing")))
    cites <- unlist(regmatches(lines, gregexpr("\\[\\[src:[a-z0-9_]+\\]\\]", lines)))
    lines <- gsub("\\s*\\[\\[src:[a-z0-9_]+\\]\\]", "", lines)
    all_keys <- c(all_keys, keys)
    srcs <- c(src_of_keys(keys), sub("^\\[\\[src:([a-z0-9_]+)\\]\\]$", "\\1", cites))
    if (k %in% c("text", "item") && length(srcs)) {
      refs <- ref_of(srcs)
      lines[length(lines)] <- paste0(lines[length(lines)], " [", paste(sort(refs), collapse = ", "), "]")
    }
    out <- c(out, lines)
    if (k == "table" && length(srcs)) {
      refs <- ref_of(srcs)
      out <- c(out, "", sprintf("<span class=\"exnote\">Sources: [%s].</span>", paste(sort(refs), collapse = ", ")))
    }
  }
  refs <- data.frame(n = seq_along(ref_ids), id = ref_ids, text = sources$text[match(ref_ids, sources$id)], stringsAsFactors = FALSE)
  refs$text[is.na(refs$text)] <- paste0("[unregistered source: ", refs$id[is.na(refs$text)], "]")
  list(md = out, keys = unique(all_keys), missing = unique(missing), refs = refs, exhibits = ex_out, front = sp$front)
}

# Paragraphs of the SOURCE that quote an announced or projected fact without saying so.
erm_basis_unqualified <- function(src_lines, fx) {
  sp <- erm_split_front(src_lines)
  ex <- erm_extract_exhibits(sp$body)
  bl <- erm_blocks(ex$body)
  ann <- fx$key[fx$basis %in% c("announced", "projection")]
  words <- "announc|plann|pipeline|project|scenario|forecast|STEPS|expect|outlook|by 2030|to 2030|by 2035|to 2035|by 2040|under construction|would|could|if built"
  out <- character()
  for (b in unique(bl$block)) {
    t <- paste(bl$line[bl$block == b], collapse = " ")
    keys <- gsub("^\\{\\{\\s*|\\s*(\\|[a-z]+)?\\}\\}$", "", unlist(regmatches(t, gregexpr("\\{\\{[^}]+\\}\\}", t))))
    if (length(intersect(keys, ann)) && !grepl(words, t, ignore.case = TRUE)) out <- c(out, substr(t, 1, 90))
  }
  out
}

# Lint the resolved memo. Returns a data frame (check, status, note).
erm_lint <- function(res, fx, lint_cfg, basis_bad = character()) {
  rows <- list()
  add <- function(check, ok, note = NA_character_, warn = FALSE) {
    rows[[length(rows) + 1]] <<- data.frame(check = check, status = if (ok) "PASS" else if (warn) "WARN" else "FAIL",
                                            note = if (ok) NA_character_ else note, stringsAsFactors = FALSE)
  }
  add("every {{key}} resolves", !length(res$missing), paste(utils::head(res$missing, 8), collapse = ", "))
  add("every cited source is registered", !any(grepl("^\\[unregistered", res$refs$text)),
      paste(res$refs$id[grepl("^\\[unregistered", res$refs$text)], collapse = ", "))
  body <- res$md
  prose <- body[!grepl("^\\s*\\||^!\\[|^<span|^#", body)]
  prose <- gsub("\\[[0-9, ]+\\]", "", prose)
  txt <- paste(prose, collapse = "\n")
  allow <- paste(c("(19|20)[0-9]{2}(-[0-9]{2,4})?|Exhibits? [0-9]+|HS ?[0-9]+([.][0-9]+)?|[A-F][.]|[0-9]+(st|nd|rd|th)|0-100|(?m)^[0-9]+[.] ",
                   lint_cfg$digit_ok), collapse = "|")
  txt <- gsub(allow, " ", txt, perl = TRUE)
  vals <- unique(fx$display[match(res$keys, fx$key)])
  vals <- vals[order(-nchar(vals))]
  for (v in vals) if (grepl("[0-9]", v)) txt <- gsub(v, " ", txt, fixed = TRUE)
  stray <- unique(regmatches(txt, gregexpr("[0-9][0-9.,]*%?", txt))[[1]])
  add("no number in prose without a fact", !length(stray), paste(utils::head(stray, 12), collapse = " "), warn = TRUE)
  add("announced and projected values are worded as such", !length(basis_bad), paste(utils::head(basis_bad, 4), collapse = " | "), warn = TRUE)
  flat <- paste(prose, collapse = " ")
  banned <- unlist(lint_cfg$banned)
  hits <- banned[vapply(banned, function(w) grepl(paste0("\\b", w, "\\b"), flat), TRUE)]
  add("no banned vocabulary", !length(hits), paste(hits, collapse = ", "), warn = TRUE)
  avoid <- unlist(lint_cfg$avoid)
  hits <- avoid[vapply(avoid, function(w) grepl(paste0("\\b", w, "\\b"), flat, ignore.case = TRUE), TRUE)]
  add("no jargon from the avoid list", !length(hits), paste(hits, collapse = ", "), warn = TRUE)
  heads <- sub("^## ", "", grep("^## ", body, value = TRUE))
  need <- c("A.", "B.", "C.", "D.", "E.", "F.")
  have <- vapply(need, function(h) any(startsWith(heads, h)), TRUE)
  add("sections A to F present", all(have), paste(need[!have], collapse = " "))
  nx <- length(res$exhibits)
  add(sprintf("exhibits: %d (target 4-6)", nx), nx >= 4 && nx <= 6, "outside the target", warn = TRUE)
  do.call(rbind, rows)
}

erm_escape <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}

erm_md_html <- function(x) commonmark::markdown_html(paste(x, collapse = "\n"), extensions = TRUE, smart = TRUE)

# Print HTML: the NEIS look (Roboto, ink #111827, orange accent), US Letter, the questionnaire on its own page.
erm_html <- function(res, meta, questionnaire_md, font_b64 = NULL, after_refs_md = character()) {
  body <- erm_md_html(res$md)
  body <- gsub('<img src="([^"]+)\\.png" alt="([^"]*)" />', '<img src="\\1.svg" alt="\\2" class="exhibit" />', body)
  refs <- paste0("<ol class=\"refs\">", paste0("<li>", erm_escape(res$refs$text), "</li>", collapse = ""), "</ol>")
  font_css <- if (!is.null(font_b64)) sprintf("@font-face{font-family:'Roboto';src:url(data:font/woff2;base64,%s) format('woff2');font-weight:100 900;}", font_b64) else ""
  css <- paste0(font_css, "
@page{size:Letter;margin:0.65in 0.72in 0.7in 0.72in}
body{font-family:'Roboto',Arial,sans-serif;color:#111827;font-size:9.6pt;line-height:1.42;margin:0}
.top{display:flex;justify-content:space-between;align-items:center;border-bottom:3px solid #111827;padding-bottom:5px}
.series{font-size:7.6pt;color:#4b5563;letter-spacing:.05em;text-transform:uppercase}
.badge{border:1px solid #f58229;color:#b45309;font-size:7pt;letter-spacing:.06em;text-transform:uppercase;padding:2px 7px;border-radius:2px}
h1{font-size:20pt;line-height:1.15;margin:12px 0 3px;font-weight:700}
.subtitle{font-size:11pt;color:#374151;margin:0 0 8px}
.prov{font-size:7.4pt;color:#4b5563;border-top:1px solid #d1d5db;border-bottom:1px solid #d1d5db;padding:4px 0;margin:4px 0 12px}
.prov a{color:#1889b0}
h2{font-size:12pt;margin:16px 0 6px;padding-top:5px;border-top:2px solid #f58229;break-after:avoid}
h3{font-size:10pt;margin:10px 0 3px;break-after:avoid}
p{margin:0 0 6px} ul,ol{margin:0 0 7px 0;padding-left:17px} li{margin:0 0 3.5px}
a{color:#1889b0;text-decoration:none}
table{border-collapse:collapse;width:100%;font-size:7.9pt;margin:5px 0 3px}
th{background:#f3f4f6;text-align:left;border-bottom:1.5px solid #111827;padding:3px 4px;vertical-align:bottom}
td{border-bottom:1px solid #e5e7eb;padding:3px 4px;vertical-align:top} tr{break-inside:avoid}
img.exhibit{width:100%;margin:3px 0 0}
p:has(> img.exhibit){break-inside:avoid;break-before:avoid;margin:0}
.exnote{display:block;font-size:7.3pt;color:#4b5563;line-height:1.35;margin:0 0 10px}
p:has(> strong:only-child){break-after:avoid;margin:10px 0 2px}
.refs{font-size:7.4pt;color:#374151;padding-left:20px} .refs li{margin-bottom:2px}
.qpage{break-before:page}
.qpage h2{border-top-color:#1889b0}
.foot{font-size:7.2pt;color:#6b7280;margin-top:14px;border-top:1px solid #e5e7eb;padding-top:4px}
")
  sprintf('<!DOCTYPE html><html lang="en"><head><meta charset="utf-8"><title>%s</title><style>%s</style></head><body>
<div class="top"><span class="series">%s</span><span class="badge">%s</span></div>
<h1>%s</h1><div class="subtitle">%s</div>
<div class="prov">%s</div>
%s
<h2>References</h2>%s
%s
<div class="qpage">%s</div>
<div class="foot">%s</div>
</body></html>',
          erm_escape(meta$title_full), css, erm_escape(meta$series), erm_escape(meta$release_label),
          erm_escape(meta$title_full), erm_escape(res$front$subtitle %||% ""), meta$prov_html, body, refs,
          if (length(after_refs_md)) erm_md_html(after_refs_md) else "", erm_md_html(questionnaire_md), erm_escape(meta$footer))
}

# The Word builder's structure from commonmark's XML: a list of blocks with inline runs.
erm_ast <- function(md_lines) {
  x <- xml2::read_xml(commonmark::markdown_xml(paste(md_lines, collapse = "\n"), extensions = TRUE, smart = TRUE))
  xml2::xml_ns_strip(x)
  inl <- function(node, style = list()) {
    out <- list()
    for (ch in xml2::xml_contents(node)) {
      nm <- xml2::xml_name(ch)
      if (nm %in% c("text", "code")) out[[length(out) + 1]] <- c(list(t = xml2::xml_text(ch)), style)
      else if (nm == "softbreak") out[[length(out) + 1]] <- c(list(t = " "), style)
      else if (nm == "linebreak") out[[length(out) + 1]] <- c(list(t = "\n"), style)
      else if (nm == "strong") out <- c(out, inl(ch, c(style, list(b = TRUE))))
      else if (nm == "emph") out <- c(out, inl(ch, c(style, list(i = TRUE))))
      else if (nm == "link") out <- c(out, inl(ch, c(style, list(href = xml2::xml_attr(ch, "destination")))))
      else if (nm == "html_inline") {
        t <- xml2::xml_text(ch)
        if (grepl("^<span", t)) style$small <- TRUE
        if (grepl("^</span", t)) style$small <- NULL
      } else if (nm == "image") out[[length(out) + 1]] <- list(img = xml2::xml_attr(ch, "destination"), alt = xml2::xml_text(ch))
      else out <- c(out, inl(ch, style))
    }
    out
  }
  blk <- function(node) {
    nm <- xml2::xml_name(node)
    if (nm == "heading") return(list(type = "heading", level = as.integer(xml2::xml_attr(node, "level")), runs = inl(node)))
    if (nm == "paragraph") return(list(type = "p", runs = inl(node)))
    if (nm == "list") {
      items <- lapply(xml2::xml_children(node), function(it) unlist(lapply(xml2::xml_children(it), inl), recursive = FALSE))
      return(list(type = "list", ordered = identical(xml2::xml_attr(node, "type"), "ordered"), items = items))
    }
    if (nm == "table") {
      rows <- lapply(xml2::xml_children(node), function(r) lapply(xml2::xml_children(r), inl))
      return(list(type = "table", rows = rows))
    }
    if (nm == "html_block") return(list(type = "html", text = xml2::xml_text(node)))
    if (nm == "thematic_break") return(list(type = "rule"))
    list(type = "p", runs = list(list(t = xml2::xml_text(node))))
  }
  lapply(xml2::xml_children(x), blk)
}

# Terms an outside reader needs, included only when the memo uses them (trigger regex -> definition).
ERM_GLOSSARY <- list(
  list("\\bAIB\\b|Allied Industrial Base model", "**Allied Industrial Base (AIB) model**", "the NEIS Center's model of supply across the trusted network. Its shock test removes Chinese supply and re-optimizes trade among trusted economies; the \"gap\" is the share of allied demand still unmet. Strategic compacts are groups of economies with complementary roles in a supply chain."),
  list("trusted network|core members? and partners", "**Trusted network**", "the economies the Explorer treats as reliable suppliers: 31 core members and 28 partners (59), plus five economies treated as allied in the AIB model (64)."),
  list("control measure|supply-control", "**Supply-control measure**", "world supply of a step by location, with a host's share re-attributed to the headquarters economies of the majority owners of its capacity where a curated ownership register has sourced entries (mainly battery cells); it can differ from export shares, for example when the leading producer consumes its own output."),
  list("Competitive Position", "**Competitive Position**", "a 0-100 rank of an economy among the economies that supply a step (exports, production, capacity, investment); a rank, not a market share."),
  list("Strategic Industrial Value", "**Strategic Industrial Value**", "a 0-100 score of how valuable domestic capability in a step is (market size, industrial commons, future options); market size alone cannot clear the bar of 60."),
  list("supply-chain need|\\bneed\\b", "**Supply-chain need**", "a 0-100 score of how much an economy depends on a step: import reliance, concentration of its suppliers and the step's importance."),
  list("Secure|Preserve|Catch Up|Partner|Watch", "**Strategic choices**", "Secure: an acute vulnerability to remediate (trusted supply, stocks, control of command paths). Preserve: a top-quarter position in a valuable step. Catch Up: a valuable step with a credible, corroborated path to a stronger position. Partner: high need without a domestic path, met with trusted suppliers. Watch: open, competitive sourcing. Deployment steps get a High, Medium or Low deployment priority. Choices follow fixed rules applied to each economy's data."),
  list("[Yy]ard", "**Yards**", "the Yards & Fences framework assigns each capability (a step, or a named layer inside it such as firmware or magnets) to a Small yard (acute security vulnerability, high fence), a Medium yard (a capability with a strategic and competitiveness rationale) or a Large yard (affordable, diversified access should prevail). Mixed steps hold layers in different yards."),
  list("fragile|sensitive", "**Robust, sensitive, fragile**", "whether a choice survives re-running the rules with changed thresholds and weights: stable if it never changes, sensitive if it changes under some, fragile if under many."),
  list("trusted supply", "**Share of trusted supply**", "an economy's share of the supply held by trusted economies only (not of world supply)."),
  list("\\bLEU\\b|HALEU", "**LEU, HALEU**", "low-enriched uranium (below 5% U-235) for today's reactors; high-assay LEU (5-20%) for many advanced designs."),
  list("SCADA|\\bEMS\\b|DERMS", "**SCADA, EMS, DERMS**", "grid supervisory control, energy-management and distributed-energy-resource management systems."),
  list("HVDC", "**HVDC**", "high-voltage direct current transmission."),
  list("\\bLFP\\b|\\bNMC\\b", "**LFP, NMC**", "lithium iron phosphate and nickel-manganese-cobalt battery chemistries."),
  list("\\bPGMs?\\b", "**PGMs**", "platinum-group metals."),
  list("\\bMSP\\b|FORGE", "**MSP, FORGE**", "the Minerals Security Partnership and its successor forum."),
  list("\\bHS ?[0-9]", "**HS codes**", "Harmonized System product codes; a step's trade is read from a basket of six-digit codes, which can include products outside the technology.")
)

erm_glossary_md <- function(md) {
  txt <- paste(md, collapse = " ")
  hit <- Filter(function(g) grepl(g[[1]], txt, perl = TRUE), ERM_GLOSSARY)
  if (!length(hit)) return(character())
  c("## Terms used in this memo", "", vapply(hit, function(g) paste0("- ", g[[2]], ": ", g[[3]]), ""), "")
}
