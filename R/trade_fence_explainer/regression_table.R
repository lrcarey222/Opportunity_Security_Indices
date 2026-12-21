# A classic regression table of the TRI regression (scripts/trade_fence_explainer/13_tri_regression_table.R). Pure:
# frames and specifications in, tables and strings out. Uses tfe_reg_models(), tfe_model_vars(), tfe_cv3() and
# tfe_level() from tri_regression.R.

# One column: the fixest model `model` (M1-M4) of outcome `y` on `vars`, weighted, with each coefficient's cluster
# jackknife (CV3) standard error on the dimension its variable varies on (policy unit for supplier, country, supplier x
# technology and pair variables; technology for cell and technology variables) and a t test with G - 1 degrees of freedom.
tfe_table_column <- function(s, y, vars, model, weights = "unique_share", level = TFE_REG_LEVEL) {
  m <- tfe_reg_models(s, y, vars, cluster = ~ unit, weights = stats::as.formula(paste("~", weights)), level = level)[[model]]
  terms <- setdiff(names(stats::coef(m)), grep("^stage", names(stats::coef(m)), value = TRUE))
  terms <- setdiff(terms, "(Intercept)")
  lv <- tfe_level(terms, level)
  by_tech <- terms[lv %in% c("cell", "tech")]; by_unit <- setdiff(terms, by_tech)
  cv <- rbind(if (length(by_unit)) cbind(tfe_cv3(s, y, vars, by_unit, model, "unit", weights, level), cl = "policy unit"),
              if (length(by_tech)) cbind(tfe_cv3(s, y, vars, by_tech, model, "tech", weights, level), cl = "technology"))
  cv$t <- cv$estimate / cv$se_cv3
  cv$p <- 2 * stats::pt(abs(cv$t), cv$clusters - 1, lower.tail = FALSE)
  r2w <- tryCatch(unname(fixest::r2(m, "wr2")), error = function(e) NA_real_)
  list(coefs = cv, n = stats::nobs(m), units = length(unique(s$unit)), r2 = unname(fixest::r2(m, "r2")), r2_within = r2w)
}

tfe_stars <- function(p) ifelse(is.na(p), "", ifelse(p < 0.01, "***", ifelse(p < 0.05, "**", ifelse(p < 0.10, "*", ""))))

# Long table: one block of two rows (coefficient with stars; standard error in parentheses) per variable, a header row
# per group, then the specification rows. `cols`: named list of tfe_table_column() results; `rows`: data.frame(term,
# label, group); `spec`: named list of character vectors (row label -> one value per column).
tfe_table_frame <- function(cols, rows, spec, digits = 2) {
  f <- function(x) formatC(x, format = "f", digits = digits)
  body <- do.call(rbind, lapply(unique(rows$group), function(g) {
    r <- rows[rows$group == g, ]
    hdr <- data.frame(kind = "group", label = g, t(stats::setNames(rep("", length(cols)), names(cols))), check.names = FALSE)
    blk <- do.call(rbind, lapply(seq_len(nrow(r)), function(i) {
      est <- vapply(cols, function(cl) { k <- match(r$term[i], cl$coefs$term)
        if (is.na(k)) "" else paste0(f(cl$coefs$estimate[k]), tfe_stars(cl$coefs$p[k])) }, character(1))
      se <- vapply(cols, function(cl) { k <- match(r$term[i], cl$coefs$term)
        if (is.na(k)) "" else paste0("(", f(cl$coefs$se_cv3[k]), ")") }, character(1))
      rbind(data.frame(kind = "coef", label = r$label[i], t(est), check.names = FALSE),
            data.frame(kind = "se", label = "", t(se), check.names = FALSE))
    }))
    rbind(hdr, blk)
  }))
  sp <- do.call(rbind, lapply(names(spec), function(k) data.frame(kind = "spec", label = k, t(stats::setNames(spec[[k]], names(cols))), check.names = FALSE)))
  rbind(body, sp)
}

tfe_table_latex <- function(tab, header, caption, notes, label = "tab:tri_regression") {
  esc <- function(x) gsub("([%&_#$])", "\\\\\\1", x)
  nc <- ncol(tab) - 2
  # adjacent columns with the same outcome share one spanning header with a rule beneath it
  r <- rle(header$outcome); last <- cumsum(r$lengths); first <- last - r$lengths + 1
  span <- ifelse(r$lengths > 1, sprintf("\\multicolumn{%d}{c}{%s}", r$lengths, esc(r$values)), esc(r$values))
  out <- c("\\begin{table}[htbp]\\centering\\footnotesize", sprintf("\\caption{%s}\\label{%s}", esc(caption), label),
           sprintf("\\begin{tabular}{l*{%d}{c}}", nc), "\\toprule",
           paste0(" & ", paste(span, collapse = " & "), " \\\\"),
           paste(sprintf("\\cmidrule(lr){%d-%d}", first + 1, last + 1), collapse = ""),
           paste0(" & ", paste(esc(header$fe), collapse = " & "), " \\\\"),
           paste0(" & ", paste(sprintf("(%d)", seq_len(nc)), collapse = " & "), " \\\\"), "\\midrule")
  for (i in seq_len(nrow(tab))) {
    v <- unlist(tab[i, -(1:2)])
    v <- gsub("\\*\\*\\*$", "$^{***}$", gsub("([^*])\\*\\*$", "\\1$^{**}$", gsub("([^*])\\*$", "\\1$^{*}$", v)))
    if (tab$kind[i] == "group") out <- c(out, sprintf("\\multicolumn{%d}{l}{\\textit{%s}} \\\\", nc + 1, esc(tab$label[i])))
    else {
      if (tab$kind[i] == "spec" && (i == 1 || tab$kind[i - 1] != "spec")) out <- c(out, "\\midrule")
      out <- c(out, paste0(esc(tab$label[i]), " & ", paste(v, collapse = " & "), " \\\\"))
    }
  }
  notes <- gsub(" ([<>]) ", " $\\1$ ", esc(notes))
  c(out, "\\bottomrule", "\\end{tabular}", sprintf("\\par\\vspace{2pt}\\parbox{\\linewidth}{\\scriptsize %s}", notes), "\\end{table}")
}

tfe_table_markdown <- function(tab, header, notes) {
  nc <- ncol(tab) - 2
  out <- c(paste0("| | ", paste(sprintf("(%d)", seq_len(nc)), collapse = " | "), " |"),
           paste0("|---|", paste(rep("---:", nc), collapse = "|"), "|"),
           paste0("| Outcome | ", paste(header$outcome, collapse = " | "), " |"),
           paste0("| Fixed effects | ", paste(header$fe, collapse = " | "), " |"))
  for (i in seq_len(nrow(tab))) {
    v <- unlist(tab[i, -(1:2)]); v <- gsub("\\*", "\\\\*", v)
    lab <- if (tab$kind[i] == "group") paste0("*", tab$label[i], "*") else tab$label[i]
    out <- c(out, paste0("| ", lab, " | ", paste(v, collapse = " | "), " |"))
  }
  c(out, "", notes)
}
