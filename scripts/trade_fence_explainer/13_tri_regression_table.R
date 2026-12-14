source(local({
  resolve_bootstrap_path <- function() {
    candidate_starts <- character()
    fa <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
    if (length(fa) > 0) candidate_starts <- c(candidate_starts, dirname(sub("^--file=", "", fa[1])))
    candidate_starts <- unique(c(candidate_starts, getwd()))
    for (start in candidate_starts) {
      d <- normalizePath(start, winslash = "/", mustWork = FALSE)
      while (dirname(d) != d) {
        bootstrap <- file.path(d, "scripts", "utils", "bootstrap.R")
        if (file.exists(bootstrap)) return(bootstrap)
        d <- dirname(d)
      }
    }
    stop("Unable to resolve script path for bootstrap.")
  }
  resolve_bootstrap_path()
}))

# The classic regression table of the TRI regression: eight models as columns, coefficients per standard deviation with
# cluster-jackknife standard errors and stars. Run after 10_tri_regression.R (reads the fitted-model file). Writes
# regression_table.{html,docx,tex,md,csv} to the regression output folder. The verdicts in REPORT.md rest on the
# bootstrap and permutation tests (primary_tests.csv), not on these stars.

for (f in c("tri_regression.R", "regression_table.R")) source(file.path(repo_root, "R", "trade_fence_explainer", f))
config <- getOption("opportunity_security.config")
cfg <- yaml::read_yaml(Sys.getenv("OPSI_TRADE_FENCE_EXPLAINER", file.path(repo_root, "config", "trade_fence_explainer.yml")))
rc <- cfg$tri_regression
abs_path <- function(p) if (grepl("^([A-Za-z]:)?[/\\\\]", p)) p else file.path(repo_root, p)
need <- function(p) { if (!file.exists(p)) stop(p, " not found."); p }
out <- abs_path(rc$output_dir)
x <- readRDS(need(file.path(repo_root, config$processed_dir, rc$models_out)))
s <- x$data; G <- x$groups; allv <- c(unlist(G, use.names = FALSE), x$controls)

COLS <- list(
  c(y = "tri_stat", model = "M1", outcome = "Level, Dec 2026", fe = "None"),
  c(y = "tri_stat", model = "M3", outcome = "Level, Dec 2026", fe = "Product"),
  c(y = "d_tri_stat", model = "M1", outcome = "Change 2024-26", fe = "None"),
  c(y = "d_tri_stat", model = "M3", outcome = "Change 2024-26", fe = "Product"),
  c(y = "d_spec", model = "M3", outcome = "Partner-specific change", fe = "Product"),
  c(y = "d_tri_stat", model = "M2", outcome = "Change 2024-26", fe = "Supplier"),
  c(y = "d_tri_stat", model = "M4", outcome = "Change 2024-26", fe = "Supplier + product"),
  c(y = "tri_2024", model = "M3", outcome = "Level, 2024 (pre-period)", fe = "Product"))
names(COLS) <- sprintf("(%d)", seq_along(COLS))
fits <- lapply(COLS, function(k) { message("column ", k[["y"]], " ", k[["model"]]); tfe_table_column(s, k[["y"]], allv, k[["model"]]) })

ROWS <- data.frame(term = c("geo_distance", "need", "cell_hhi", "partner_share", "siv", "cp_us", "cp_partner", "mkt_access", "deploy_need",
                            "rule_rate", "dyad_deficit_share", "log_pledge", "fdi_rank", "log_cmfdi_projects", "log_unit_trade", "fta", "cmfdi_tech_covered"),
                   label = c("UN-vote distance from the US", "US supply-chain need (product)", "Concentration of US imports (product)",
                             "Partner's share of US imports (pair)", "Strategic Industrial Value (product)", "US competitive position (product)",
                             "Partner's competitive position (pair)", "Partner's tariff on US goods", "US deployment need (technology)",
                             "April 2025 deficit-rule rate", "US deficit with partner in product (pair)", "Pledge to invest in the US (log)",
                             "FDI position in the US (rank)", "Clean-tech plants in the US (log)", "Trade with the US (log)", "US FTA partner",
                             "FDI tracker covers technology"),
                   group = c("1 Geopolitical conflict", rep("2 Supply-chain vulnerability", 3), rep("3 Industrial competition", 3),
                             "4a Market access (reciprocity)", "4b Deployment need", rep("5 Balance of trade", 2), rep("6 Investment leverage", 3),
                             rep("Controls", 3)), stringsAsFactors = FALSE)
yn <- function(v) ifelse(v, "Yes", "No")
SPEC <- list(`Stage dummies` = yn(vapply(COLS, function(k) k[["model"]] %in% c("M1", "M2"), logical(1))),
             `Product (technology x stage) fixed effects` = yn(vapply(COLS, function(k) k[["model"]] %in% c("M3", "M4"), logical(1))),
             `Supplier fixed effects` = yn(vapply(COLS, function(k) k[["model"]] %in% c("M2", "M4"), logical(1))),
             Observations = vapply(fits, function(f) format(f$n, big.mark = ","), character(1)),
             `Policy units` = vapply(fits, function(f) as.character(f$units), character(1)),
             `R-squared` = vapply(fits, function(f) formatC(f$r2, format = "f", digits = 3), character(1)),
             `Within R-squared` = vapply(fits, function(f) if (is.na(f$r2_within)) "" else formatC(f$r2_within, format = "f", digits = 3), character(1)))
tab <- tfe_table_frame(fits, ROWS, SPEC)
header <- list(outcome = vapply(COLS, `[[`, "", "outcome"), fe = vapply(COLS, `[[`, "", "fe"))
caption <- "What explains US tariffs on electro-industrial goods? Trade Restrictiveness Index of supplier x product pairs"
notes <- paste(
  "Unit: supplier x product (technology x supply-chain stage) pairs with at least USD 1 million of 2024 US imports; 29 of the 30 largest US suppliers in 21 policy units (EU members as one), 35 products.",
  "Outcomes: Waugh Trade Restrictiveness Index on statutory rates (Trade War Tracker engine, corrected for Section 232 metals, the expired Section 201 safeguard and China's Section 301 four-year review), 2024 import weights.",
  "Partner-specific change: the 2024-26 change minus the change each partner's product mix would show at the common (median) added duty on every line.",
  "Regressors standardized at their own level (each policy unit, product or technology counted once); coefficients are index points per standard deviation. US FTA partner and FDI tracker coverage are 0/1.",
  "Observations weighted so that HS6 lines shared by several products count once.",
  "Standard errors in parentheses: cluster jackknife (CV3) by policy unit for supplier and pair variables, by technology for product and technology variables; t tests with G - 1 degrees of freedom.",
  "* p < 0.10, ** p < 0.05, *** p < 0.01.",
  "A variable is shown only in the models that identify it. The report's verdicts rest on wild cluster bootstrap and permutation tests with Holm's correction (Table 3), not on these stars.")
wcsv <- function(x, f) utils::write.csv(x, file.path(out, f), row.names = FALSE)
wcsv(cbind(tab[1:2], tab[-(1:2)]), "regression_table.csv")
writeLines(tfe_table_markdown(tab, header, paste("Notes:", notes)), file.path(out, "regression_table.md"), useBytes = TRUE)
writeLines(tfe_table_latex(tab, header, caption, paste("Notes:", notes)), file.path(out, "regression_table.tex"), useBytes = TRUE)

# HTML and Word through gt
gtab <- tab; gtab$label[gtab$kind == "group"] <- gtab$label[gtab$kind == "group"]
g <- gt::gt(gtab[-1], rowname_col = "label")
g <- gt::tab_header(g, title = caption)
g <- gt::tab_spanner(g, label = "Level, Dec 2026", columns = c("(1)", "(2)"))
g <- gt::tab_spanner(g, label = "Change 2024-26", columns = c("(3)", "(4)"))
g <- gt::tab_spanner(g, label = "Partner-specific change", columns = "(5)")
g <- gt::tab_spanner(g, label = "Change 2024-26 ", columns = c("(6)", "(7)"))
g <- gt::tab_spanner(g, label = "Level, 2024", columns = "(8)")
g <- gt::tab_style(g, gt::cell_text(style = "italic", weight = "bold"), gt::cells_stub(rows = gtab$kind == "group"))
g <- gt::tab_style(g, gt::cell_text(color = "#555555", size = gt::px(11)), gt::cells_body(rows = gtab$kind == "se"))
g <- gt::tab_style(g, gt::cell_borders(sides = "top", color = "#333333", weight = gt::px(1)),
                   list(gt::cells_body(rows = which(gtab$kind == "spec")[1]), gt::cells_stub(rows = which(gtab$kind == "spec")[1])))
g <- gt::cols_align(g, "center", columns = dplyr::everything())
g <- gt::tab_source_note(g, paste("Notes:", notes))
g <- gt::tab_options(g, table.font.size = gt::px(12), data_row.padding = gt::px(1), heading.align = "left", table.border.top.style = "solid",
                     column_labels.border.bottom.color = "#333333", table_body.border.bottom.color = "#333333")
gt::gtsave(g, file.path(out, "regression_table.html"))
# Word: gt needs pandoc for .docx, so the table is written with officer (a plain Word table, landscape section)
ok_docx <- tryCatch({
  wt <- tab[-1]; names(wt)[1] <- " "
  wt <- rbind(stats::setNames(data.frame(t(c("Outcome", header$outcome)), check.names = FALSE), names(wt)),
              stats::setNames(data.frame(t(c("Fixed effects", header$fe)), check.names = FALSE), names(wt)), wt)
  doc <- officer::read_docx()
  doc <- officer::body_add_par(doc, caption, style = "heading 2")
  doc <- officer::body_add_table(doc, wt, style = "table_template", header = TRUE)
  doc <- officer::body_add_par(doc, paste("Notes:", notes), style = "Normal")
  doc <- officer::body_end_section_landscape(doc)
  print(doc, target = file.path(out, "regression_table.docx")); TRUE
}, error = function(e) { message("docx: ", conditionMessage(e)); FALSE })
ok_png <- tryCatch({ gt::gtsave(g, file.path(out, "regression_table.png"), expand = 10); TRUE }, error = function(e) { message("png: ", conditionMessage(e)); FALSE })
message(sprintf("Regression table: %d columns, %d variable rows; docx %s; png %s.", length(COLS), nrow(ROWS), if (ok_docx) "written" else "skipped",
                if (ok_png) "written" else "skipped"))
print(tab, row.names = FALSE)
