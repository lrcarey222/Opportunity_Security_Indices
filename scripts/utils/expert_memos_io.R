# Expert review memos: rendering and file output (IO; used by scripts/83_build_expert_review_memos.R).
# The pure parts are in R/expert_memos/. Reuses the Country brief helpers in scripts/utils/country_memos.R
# (headless Edge PDF, python runner, UTF-8 text writer).

erm_questionnaire_md <- function(cfg, reviewer = NULL, public = FALSE) {
  q <- c(
    "## Expert review questionnaire", "",
    "**Purpose:** We would value your expert assessment of this analytical memo, generated using the NEIS Center's Allied Industrial Base Explorer. We are particularly interested in substantive disagreements, omissions and evidence that would change our conclusions.", "",
    "Please focus on your areas of expertise. There is no expectation that you answer every question or independently verify every data point.", "",
    "1. **Accuracy:** Does the memo accurately characterize the industry or country? Are there material factual errors, misleading figures or outdated assumptions?",
    "2. **Completeness:** What important technologies, capabilities, supply-chain segments, market dynamics or policy developments are missing?",
    "3. **Strategic significance:** Are we identifying the right industrial opportunities and security risks? Are we overstating or understating their importance?",
    "4. **Competitiveness:** Is our assessment of existing capabilities and future competitive potential credible? What determinants of competitiveness are missing?",
    "5. **International specialization:** Do our conclusions about domestic production, trusted international partnerships and open-market sourcing make sense?",
    "6. **Policy implications:** Are our proposed industrial, trade, investment and cooperation priorities appropriate, commercially realistic and actionable?",
    "7. **Evidence and methodology:** What indicators, datasets, assumptions, sources or analytical approaches would you change?",
    "8. **Decision usefulness:** What would make this analysis more useful to an actual policymaker, investor or industry leader?", "",
    "**Overall assessment:** What are the three most important changes you would make, and is there a major conclusion you believe we have got wrong?", "")
  if (public || is.null(reviewer$question) || !nzchar(reviewer$question)) return(q)
  c(q, "---", "", paste0("**Optional memo-specific question:** ", reviewer$question), "")
}

erm_save_plot <- function(ex, dir, stem, dpi = 220) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  png <- file.path(dir, paste0(stem, ".png"))
  svg <- file.path(dir, paste0(stem, ".svg"))
  ggplot2::ggsave(png, ex$plot, width = 7, height = ex$height, dpi = dpi, device = ragg::agg_png, bg = "white")
  ggplot2::ggsave(svg, ex$plot, width = 7, height = ex$height, device = svglite::svglite, bg = "white")
  c(png = png, svg = svg)
}

erm_words <- function(md) {
  x <- md[!grepl("^\\s*\\||^!\\[|^<span|^#", md)]
  x <- gsub("\\[[0-9, ]+\\]", "", x)
  sum(lengths(regmatches(x, gregexpr("[[:alpha:]][[:alnum:]'’-]*", x))))
}

erm_build_memo <- function(m, src, facts, ctx, out_dir, doc_dir, edge, python, lint_only = FALSE, reviewer = NULL) {
  id <- m$id
  odir <- file.path(out_dir, id)
  dir.create(odir, showWarnings = FALSE, recursive = TRUE)
  src_lines <- readLines(src, encoding = "UTF-8", warn = FALSE)
  render <- function(spec, n) {
    ex <- erm_exhibit(spec, ctx)
    stem <- sprintf("%s-E%d", id, n)
    if (!lint_only) erm_save_plot(ex, file.path(odir, "figures"), stem)
    ex$file <- file.path("figures", paste0(stem, ".png"))
    ex$file_svg <- file.path("figures", paste0(stem, ".svg"))
    ex
  }
  res <- erm_resolve(src_lines, facts, ctx$sources, render)
  lint <- erm_lint(res, facts, ctx$brief_cfg$lint, erm_basis_unqualified(src_lines, facts))
  fx_used <- facts[facts$key %in% res$keys, , drop = FALSE]
  dir.create(file.path(doc_dir, "facts"), showWarnings = FALSE, recursive = TRUE)
  utils::write.csv(fx_used, file.path(doc_dir, "facts", paste0(id, ".facts.csv")), row.names = FALSE, fileEncoding = "UTF-8")
  utils::write.csv(lint, file.path(odir, paste0(id, ".lint.csv")), row.names = FALSE, fileEncoding = "UTF-8")

  title_full <- sprintf("%s · %s", id, m$title)
  head_commit <- tryCatch(system2("git", c("-C", shQuote(repo_root), "rev-parse", "--short", "HEAD"), stdout = TRUE, stderr = FALSE)[1], error = function(e) NA)
  links <- paste0(ctx$cfg$explorer_base, unlist(m$explorer))
  prov_md <- sprintf(paste0("Explorer data release %s · strategic choices: posture run %s (%s) · Allied Industrial Base model run %s (%s) · ",
                            "method: Strategic Position framework at repository commit %s · generated %s. Explorer pages: %s"),
                     ctx$meta$explorer_release, ctx$meta$posture_commit, ctx$meta$posture_date, ctx$meta$aib_commit, ctx$meta$aib_date,
                     head_commit, format(Sys.Date(), "%d %B %Y"),
                     paste(sprintf("[%s](%s)", unlist(m$explorer), links), collapse = ", "))
  prov_html <- gsub("^<p>|</p>\\s*$", "", erm_md_html(prov_md))
  footer <- sprintf("%s · %s. AI-assisted analysis drafted from the Explorer's data; every number is generated from the data release named above. Not for citation or circulation beyond the intended reviewers.",
                    ctx$cfg$release_label, title_full)
  meta <- list(title_full = title_full, series = ctx$cfg$series, release_label = ctx$cfg$release_label, prov_html = prov_html, footer = footer)

  # the glossary of the terms this memo uses, after the references
  gloss <- erm_glossary_md(res$md)
  q_priv <- erm_questionnaire_md(ctx$cfg, reviewer, public = FALSE)
  q_pub <- erm_questionnaire_md(ctx$cfg, reviewer, public = TRUE)
  refs_md <- c("## References", "", paste0(res$refs$n, ". ", res$refs$text), "", gloss)
  head_md <- c(paste0("# ", title_full), "", paste0("*", res$front$subtitle %||% "", "*"), "", paste0("*", ctx$cfg$release_label, ". ", prov_md, "*"), "")
  md_full <- c(head_md, res$md, "", refs_md, "", "@@PAGEBREAK@@", "", q_priv, "", paste0("*", footer, "*"))
  md_pub <- c(head_md, res$md, "", refs_md, "", q_pub, "", paste0("*", footer, "*"))
  country_memo_write_text(paste(md_full, collapse = "\n"), file.path(odir, paste0(id, ".md")))
  # the versioned copy: no personalised question; its figures are copied next to it
  dir.create(file.path(doc_dir, "rendered", "figures"), showWarnings = FALSE, recursive = TRUE)
  country_memo_write_text(paste(md_pub, collapse = "\n"), file.path(doc_dir, "rendered", paste0(id, ".md")))
  if (!lint_only) for (e in res$exhibits) file.copy(file.path(odir, e$file), file.path(doc_dir, "rendered", e$file), overwrite = TRUE)
  words <- erm_words(res$md)
  checks <- lint
  pages <- NA_integer_; subst <- NA_integer_
  if (!lint_only) {
    font <- file.path(repo_root, "dashboard", "node_modules", "@fontsource-variable", "roboto", "files", "roboto-latin-wght-normal.woff2")
    font_b64 <- if (file.exists(font)) jsonlite::base64_enc(readBin(font, "raw", file.size(font))) else NULL
    html <- erm_html(res, meta, q_priv, font_b64, after_refs_md = gloss)
    country_memo_write_text(html, file.path(odir, paste0(id, ".html")))
    pdf <- country_memo_pdf(html, edge, odir)
    file.copy(pdf, file.path(odir, paste0(id, ".pdf")), overwrite = TRUE); unlink(pdf)
    unlink(file.path(odir, "memo.print.html"))
    ast <- erm_ast(c(res$md, "", refs_md, "", "@@PAGEBREAK@@", "", q_priv))
    ast_path <- file.path(odir, paste0(id, ".ast.json"))
    country_memo_write_text(as.character(jsonlite::toJSON(list(meta = meta, subtitle = res$front$subtitle %||% "", prov = prov_md, blocks = ast),
                                                          auto_unbox = TRUE, null = "null")), ast_path)
    py <- file.path(repo_root, "scripts", "utils", "expert_memo_docx.py")
    country_memo_py(python, py, c("--in", ast_path, "--out", file.path(odir, paste0(id, ".docx")), "--base", odir))
    pj <- file.path(odir, "pdf_pages.json")
    country_memo_py(python, py, c("--pdf-pages", file.path(odir, paste0(id, ".pdf")), "--out", pj))
    pp <- jsonlite::fromJSON(pj)
    pages <- length(pp)
    subst <- which(vapply(pp, function(t) grepl("\\bReferences\\b", t), TRUE))[1]
    subst <- if (is.na(subst)) pages else subst - (if (grepl("References\\s*$|References\\s*\\n\\s*1\\.", pp[[subst]])) 1L else 0L)
    tgt <- unlist(ctx$cfg$pages_target)
    checks <- rbind(checks, data.frame(check = sprintf("substantive pages: %s of %d (target %d-%d)", subst, pages, tgt[1], tgt[2]),
                                       status = if (!is.na(subst) && subst >= tgt[1] && subst <= tgt[2] + 1) "PASS" else "WARN", note = NA))
    unlink(pj)
  }
  utils::write.csv(checks, file.path(odir, paste0(id, ".checks.csv")), row.names = FALSE, fileEncoding = "UTF-8")
  for (i in seq_len(nrow(checks))) if (checks$status[i] != "PASS") message(sprintf("    %s %s: %s", checks$status[i], checks$check[i], checks$note[i] %||% ""))
  z <- function(x) if (is.null(x) || !length(x)) NA else x
  list(checks = checks, manifest = data.frame(
    id = id, title = m$title, kind = m$kind, words = words, pages = pages, substantive_pages = subst, exhibits = length(res$exhibits),
    references = nrow(res$refs), facts = nrow(fx_used), explorer_release = z(ctx$meta$explorer_release), posture_commit = z(ctx$meta$posture_commit),
    aib_commit = z(ctx$meta$aib_commit), method_commit = z(head_commit), generated = format(Sys.time(), "%Y-%m-%dT%H:%M:%S"),
    lint_fail = sum(checks$status == "FAIL"), lint_warn = sum(checks$status == "WARN"),
    pdf = file.path(odir, paste0(id, ".pdf")), docx = file.path(odir, paste0(id, ".docx")), md = file.path(odir, paste0(id, ".md")),
    stringsAsFactors = FALSE))
}

erm_write_outreach <- function(cfg, reviewers, man, path) {
  rows <- list()
  for (m in cfg$memos) {
    r <- reviewers$memos[[m$id]]
    if (is.null(r)) next
    mm <- man[man$id == m$id, , drop = FALSE]
    for (p in r$reviewers %||% list()) {
      rows[[length(rows) + 1]] <- data.frame(
        memo_id = m$id, title = m$title, reviewer = p$name %||% "", organization = p$organization %||% "", expertise = p$expertise %||% "",
        personalized_question = r$question %||% "", file_pdf = if (nrow(mm)) mm$pdf else "", file_docx = if (nrow(mm)) mm$docx else "",
        outstanding_issues = r$outstanding_issues %||% "", internal_review_status = r$status %||% "draft: not yet reviewed internally",
        stringsAsFactors = FALSE)
    }
  }
  if (length(rows)) utils::write.csv(do.call(rbind, rows), path, row.names = FALSE, fileEncoding = "UTF-8")
}
