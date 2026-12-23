# Industrial Capability Space diagnostics, Output J5 (anchor role): US auto manufacturing as an R&D anchor.
# Descriptive only: published measures, shares of published totals and plain sorted tables of one measure.
# Pure helpers: R/capability_space/cs_rd.R. Inputs come from scripts/capability_space/fetch_rd.R.
#
# Usage (from the repo root):
#   Rscript scripts/capability_space/diag_anchor_rd.R
#
# Inputs:  outputs/capability_space/normalized/nsf_berd/berd_tidy.csv.gz
#          outputs/capability_space/normalized/bea_nipa_rd_investment/t50605_rd_lines.csv.gz
# Outputs: outputs/capability_space/diagnostics/J_anchor_role/J5_*.csv, J5_*.png, README_J5.md

suppressPackageStartupMessages(library(ggplot2))

root <- local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  start <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]), mustWork = FALSE)) else getwd()
  d <- normalizePath(start, winslash = "/", mustWork = FALSE)
  while (dirname(d) != d && !file.exists(file.path(d, "scripts", "utils", "capability_space_io.R"))) d <- dirname(d)
  d
})
source(file.path(root, "scripts", "utils", "capability_space_io.R"))
cfg <- cs_config(cs_find_root(root))
source(file.path(cfg$root, "R", "capability_space", "cs_rd.R"))

say <- function(...) message("[diag_anchor_rd] ", ...)
J_DIR <- cs_path(cfg, "diagnostics", "J_anchor_role")
dir.create(J_DIR, recursive = TRUE, showWarnings = FALSE)
rd_csv <- function(f) utils::read.csv(gzfile(f), stringsAsFactors = FALSE, na.strings = "", check.names = FALSE,
                                      colClasses = c(naics_code = "character", naics_cell = "character"))
berd_f <- cs_path(cfg, "normalized", "nsf_berd", "berd_tidy.csv.gz")
bea_f <- cs_path(cfg, "normalized", "bea_nipa_rd_investment", "t50605_rd_lines.csv.gz")
if (!file.exists(berd_f) || !file.exists(bea_f)) stop("Run scripts/capability_space/fetch_rd.R first.")
berd <- rd_csv(berd_f)
bea <- utils::read.csv(gzfile(bea_f), stringsAsFactors = FALSE, na.strings = "")
write <- function(df, name) { utils::write.csv(df, file.path(J_DIR, name), row.names = FALSE, na = ""); say("wrote ", name) }
fmt <- function(x, d = 0) ifelse(is.na(x), "-", formatC(x, format = "f", digits = d, big.mark = ","))
pct <- function(x, d = 1) ifelse(is.na(x), "-", paste0(formatC(x, format = "f", digits = d), "%"))

# ---- 1. Autos' share of business R&D performed and of R&D employees (BERD) ----------------------------------
sh_perf <- cs_rd_shares(berd, "rd_performed")
sh_emp <- cs_rd_shares(berd, "rd_employees")
shares <- rbind(cbind(measure = "domestic R&D performed (USD millions; 2024 release Table 58, revised series)", sh_perf),
                cbind(measure = "domestic R&D employees (thousands; each survey year's own release)", sh_emp))
write(shares, "J5_berd_auto_share.csv")
latest <- max(sh_perf$year[!is.na(sh_perf$share_of_all_industries)])
lp <- sh_perf[sh_perf$year == latest, ]
say(sprintf("autos share of domestic R&D performed %d: %.2f%% of all industries, %.2f%% of manufacturing", latest,
            lp$share_of_all_industries, lp$share_of_manufacturing))

# ---- 2. Rank on domestic R&D performed (plain sorted table, latest year) and rank by year --------------------
rk <- cs_rd_rank_table(berd, latest)
write(rk$table, sprintf("J5_berd_rank_rd_performed_%d.csv", latest))
yrs <- sort(unique(berd$year[berd$measure == "rd_performed"]))
rank_years <- do.call(rbind, lapply(yrs, function(y) {
  r <- cs_rd_rank_table(berd, y)$focal_rank
  a <- berd[berd$measure == "rd_performed" & berd$year == y & berd$naics_code == CS_RD_AUTOS, ]
  if (is.null(r)) data.frame(year = y, measure = "rd_performed", focal = CS_RD_AUTOS, focal_value = NA_real_,
                             focal_status = a$status, focal_cell = a$cell, leaf_rows = NA, leaf_rows_with_value = NA,
                             rank_best = NA, rank_worst = NA, rows_possibly_above = NA, mfg_leaf_rows = NA,
                             mfg_rank_best = NA, mfg_rank_worst = NA)
  else cbind(r[, 1:4], focal_status = a$status, focal_cell = a$cell, r[, -(1:4)])
}))
rank_years$coverage_note <- cs_rd_berd_coverage_note(rank_years$year)
write(rank_years, "J5_berd_autos_rank_by_year.csv")
fr <- rk$focal_rank
say(sprintf("%d: autos rank %d-%d of %d leaf rows; manufacturing %d-%d of %d", latest, fr$rank_best, fr$rank_worst,
            fr$leaf_rows, fr$mfg_rank_best, fr$mfg_rank_worst, fr$mfg_leaf_rows))

# ---- 3. R&D intensity, autos vs comparators (published measures) ---------------------------------------------
comp <- c("21-23, 31-33, 42-81", "31-33", "3361-63", "336", "3364", "333", "334", "3344", "335", "325", "3254", "5112", "5417")
inten <- cs_rd_intensity(berd, comp)
write(inten, "J5_berd_intensity.csv")

# ---- 4. BEA: motor-vehicle R&D investment and its share, 1959-2025 --------------------------------------------
bsh <- cs_rd_bea_shares(bea)
bsh <- bsh[!is.na(bsh$mv_value) | !is.na(bsh$business_value), ]
write(bsh, "J5_bea_rd_investment.csv")
bl <- bsh[bsh$year == max(bsh$year), ]
pk <- bsh[which.max(bsh$mv_share_of_business), ]
say(sprintf("BEA %d: motor vehicles %s of %s business R&D investment (%.2f%%); peak share %.2f%% in %d",
            bl$year, fmt(bl$mv_value), fmt(bl$business_value), bl$mv_share_of_business, pk$mv_share_of_business, pk$year))

# ---- 5. Charts -------------------------------------------------------------------------------------------------
PAL <- c("#257de0", "#f47230")   # validated default categorical slots 1-2 (light surface)
GREY <- "#9c9c9c"; INK <- "#191919"; INK2 <- "#666666"
theme_j5 <- theme_minimal(base_size = 10) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(colour = "#e6e6e6", linewidth = 0.3),
        axis.text = element_text(colour = INK2), axis.title = element_text(colour = INK2),
        strip.text = element_text(colour = INK, face = "bold", hjust = 0), legend.position = "top",
        legend.text = element_text(colour = INK), plot.title = element_text(colour = INK, face = "bold"),
        plot.caption = element_text(colour = INK2, hjust = 0, size = 7.5))

sp <- rbind(
  data.frame(panel = "A. BERD: autos' share of US business R&D performed (company-performed, domestic)",
             year = sh_perf$year, denom = "of all industries", share = sh_perf$share_of_all_industries,
             lo = sh_perf$share_of_all_industries_lo, hi = sh_perf$share_of_all_industries_hi),
  data.frame(panel = "A. BERD: autos' share of US business R&D performed (company-performed, domestic)",
             year = sh_perf$year, denom = "of manufacturing", share = sh_perf$share_of_manufacturing,
             lo = sh_perf$share_of_manufacturing_lo, hi = sh_perf$share_of_manufacturing_hi),
  data.frame(panel = "B. BEA: motor vehicles' share of private R&D investment (funder basis)",
             year = bsh$year, denom = "of business", share = bsh$mv_share_of_business, lo = NA, hi = NA),
  data.frame(panel = "B. BEA: motor vehicles' share of private R&D investment (funder basis)",
             year = bsh$year, denom = "of manufacturing", share = bsh$mv_share_of_manufacturing, lo = NA, hi = NA))
# panel B's wider denominator is BEA's 'Business' line, so it shares the colour but not the label of panel A's
sp$denom[sp$denom %in% c("of all industries", "of business")] <- "of all industries (A) / of business (B)"
sp$denom <- factor(sp$denom, levels = c("of all industries (A) / of business (B)", "of manufacturing"))
# lines break at the BERD coverage change (2017 | 2018) so non-comparable years are not joined
sp$seg <- interaction(sp$denom, sp$panel, ifelse(grepl("^A", sp$panel) & sp$year >= 2018, "2018+", "pre"))
rng <- sp[!is.na(sp$lo) & !is.na(sp$hi) & (sp$hi - sp$lo) < 5, ]   # narrow published ranges drawn as ticks
wide <- sh_perf$year[!is.na(sh_perf$share_of_all_industries_lo) & (sh_perf$share_of_all_industries_hi - sh_perf$share_of_all_industries_lo) >= 5]
p1 <- ggplot(sp, aes(year, share, colour = denom)) +
  geom_line(aes(group = seg), linewidth = 0.7, na.rm = TRUE) + geom_point(size = 1.6, na.rm = TRUE) +
  geom_linerange(data = rng, aes(ymin = lo, ymax = hi), linewidth = 1.6, na.rm = TRUE, show.legend = FALSE) +
  geom_point(data = rng, aes(y = (lo + hi) / 2), shape = 21, fill = "white", size = 2.2, stroke = 0.9,
             show.legend = FALSE) +
  geom_vline(data = data.frame(panel = unique(sp$panel)[1], x = 2017.5), aes(xintercept = x), colour = GREY,
             linetype = "dashed", linewidth = 0.3) +
  facet_wrap(~panel, ncol = 1, scales = "free_x") +
  scale_colour_manual(values = PAL, name = NULL) +
  scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, NA)) +
  labs(x = NULL, y = "Share",
       title = "US auto manufacturing as an R&D anchor: two published measures, not combined",
       caption = paste0("A: NCSES BERD 2024 data tables (NSF 27-300) Table 58, NAICS 3361-63, domestic R&D paid for by the company and others and performed by the company. ",
                        "\nGaps: not available 2008-2009, withheld (D) 2010-2012; ", paste(wide, collapse = ", "),
                        " published only as a wide range. Hollow points: NCSES published a narrow range instead of an estimate\n",
                        "(range of the share shown). Dashed line: survey coverage break (estimates before 2018 not comparable with 2018+).\n",
                        "B: BEA NIPA Table 5.6.5, line 'Motor vehicles, bodies and trailers, and parts manufacturing' over 'Business' and\n",
                        "'Manufacturing' private R&D investment, current dollars. Different concepts: A is R&D performed, B is R&D funded and owned.")) +
  theme_j5
ggsave(file.path(J_DIR, "J5_rd_anchor.png"), p1, width = 9, height = 7, dpi = 150, bg = "white")
say("wrote J5_rd_anchor.png")

lab_codes <- c("21-23, 31-33, 42-81" = "All industries", "31-33" = "Manufacturing", "3361-63" = "Autos (3361-63)",
               "3364" = "Aerospace (3364)", "333" = "Machinery (333)", "3344" = "Semiconductors (3344)",
               "3254" = "Pharmaceuticals (3254)")
il <- inten[inten$naics_code %in% names(lab_codes), ]
il <- rbind(data.frame(metric = "R&D employees per 100 domestic employees (published %)", naics_code = il$naics_code,
                       year = il$year, value = il$rd_employee_share),
            data.frame(metric = "Domestic R&D per domestic R&D employee (USD thousands)", naics_code = il$naics_code,
                       year = il$year, value = il$rd_per_rd_employee))
il$label <- unname(lab_codes[il$naics_code]); il$autos <- il$naics_code == CS_RD_AUTOS
ends <- il[il$year == max(il$year) & !is.na(il$value), ]
# end labels pushed apart within each panel so none is dropped (minimum gap: 5% of the panel's range)
ends$label_y <- ends$value
for (m in unique(ends$metric)) {
  i <- which(ends$metric == m); i <- i[order(ends$value[i])]
  gap <- 0.05 * diff(range(il$value[il$metric == m], na.rm = TRUE))
  for (k in seq_along(i)[-1]) ends$label_y[i[k]] <- max(ends$label_y[i[k]], ends$label_y[i[k - 1]] + gap)
}
p2 <- ggplot(il, aes(year, value, group = label)) +
  geom_vline(xintercept = 2017.5, colour = GREY, linetype = "dashed", linewidth = 0.3) +
  geom_line(data = il[!il$autos, ], colour = GREY, linewidth = 0.5, na.rm = TRUE) +
  geom_line(data = il[il$autos, ], colour = PAL[1], linewidth = 1, na.rm = TRUE) +
  geom_point(data = il[il$autos, ], colour = PAL[1], size = 1.6, na.rm = TRUE) +
  geom_text(data = ends, aes(y = label_y, label = label), hjust = 0, nudge_x = 0.2, size = 2.6, colour = INK) +
  facet_wrap(~metric, ncol = 2, scales = "free_y") +
  scale_x_continuous(breaks = seq(2015, 2024, 3), expand = expansion(add = c(0.3, 3.5))) +
  scale_y_continuous(limits = c(0, NA)) +
  labs(x = NULL, y = NULL, title = "R&D intensity of BERD companies: autos (blue) vs comparators (grey)",
       caption = paste0("NCSES BERD data tables, one original release per survey year (2015-2024): total and R&D employment table (domestic) and R&D per R&D employee table (domestic).\n",
                        "Denominators are employees of companies in the BERD frame only. Dashed line: coverage break (before 2018 not comparable).")) +
  theme_j5
ggsave(file.path(J_DIR, "J5_rd_intensity.png"), p2, width = 9, height = 4.2, dpi = 150, bg = "white")
say("wrote J5_rd_intensity.png")

# ---- 6. README ---------------------------------------------------------------------------------------------------
ap <- sh_perf
row_txt <- function(y) {
  r <- ap[ap$year == y, ]
  if (!is.na(r$share_of_all_industries))
    sprintf("| %d | %s | %s | %s | %s |", y, fmt(r$focal_value), r$focal_status, pct(r$share_of_all_industries, 2), pct(r$share_of_manufacturing, 2))
  else if (!is.na(r$focal_range_lo))
    sprintf("| %d | range %s-%s | %s | %s-%s (range) | %s-%s (range) |", y, fmt(r$focal_range_lo), fmt(r$focal_range_hi), r$focal_status,
            pct(r$share_of_all_industries_lo, 2), pct(r$share_of_all_industries_hi, 2), pct(r$share_of_manufacturing_lo, 2), pct(r$share_of_manufacturing_hi, 2))
  else sprintf("| %d | - | %s | - | - |", y, r$focal_status)
}
top <- rk$table[!is.na(rk$table$rank_among_leaf_rows), ]
top <- top[order(top$rank_among_leaf_rows), ][1:min(10, nrow(top)), ]
top_txt <- sprintf("| %d | %s | %s | %s |", top$rank_among_leaf_rows, top$naics_code, top$industry_label, fmt(top$value))
ai <- inten[inten$naics_code == CS_RD_AUTOS, ]
lat_i <- inten[inten$year == max(inten$year), ]
int_txt <- sprintf("| %s | %s | %s | %s | %s |", lat_i$naics_code, lat_i$industry_label, fmt(lat_i$rd_employees),
                   ifelse(is.na(lat_i$rd_employee_share), lat_i$rd_employee_share_status, pct(lat_i$rd_employee_share)),
                   ifelse(is.na(lat_i$rd_per_rd_employee), lat_i$rd_per_rd_employee_status, fmt(lat_i$rd_per_rd_employee, 1)))
semp <- sh_emp[order(sh_emp$year), ]
bea_dec <- bsh[bsh$year %in% c(1959, 1970, 1980, 1990, 2000, 2010, 2020, max(bsh$year)), ]
bea_txt <- sprintf("| %d | %s | %s | %s | %s |", bea_dec$year, fmt(bea_dec$mv_value), fmt(bea_dec$business_value),
                   pct(bea_dec$mv_share_of_business), pct(bea_dec$mv_share_of_manufacturing))
pre <- fr$rows_possibly_above
emp_at <- function(y) inten$employees[inten$naics_code == CS_RD_AUTOS & inten$year == y]
readme <- c(
  "# J5. US auto manufacturing as an R&D anchor (NCSES BERD and BEA NIPA Table 5.6.5)",
  "",
  "How large a part of US business R&D do motor-vehicle, body, trailer and parts companies account for, and how R&D-intensive are they compared with other industries? Two published sources answer this with different concepts. They are reported side by side and never combined. Nothing here is a score, and nothing identifies an effect of the auto industry on anyone else's R&D.",
  "",
  "## What is shown",
  "",
  "- `J5_berd_auto_share.csv`: autos' (NAICS 3361-63) share of domestic R&D performed by all industries and by manufacturing, by year, 2008-2024. Source: NCSES BERD 2024 release (NSF 27-300) Table 58, which carries NCSES's revised series for all years. The file also gives autos' share of domestic R&D employees, 2015-2024, from each survey year's own release. Each row keeps the published status of the autos cell. Where NCSES published a range instead of an estimate, the share is NA and the range of the share is given (`share_of_*_lo/_hi`). `coverage_note` marks the survey break (see caveats).",
  sprintf("- `J5_berd_rank_rd_performed_%d.csv`: a plain table of every BERD industry row sorted by one measure, domestic R&D performed in %d (USD millions). Rows are typed:", latest, latest),
  "  - `total`: all industries, manufacturing, nonmanufacturing;",
  "  - `parent`: the row has published sub-rows in the table, e.g. 336 or 3364;",
  "  - `leaf`: leaf rows do not overlap, so only they are ranked (`rank_among_leaf_rows`, and `rank_among_manufacturing_leaf_rows` within manufacturing).",
  "  - Withheld, not-available and range cells are listed but not ranked.",
  "- `J5_berd_autos_rank_by_year.csv`: autos' rank among leaf rows on the same measure in every year it is published. The rank is given as bounds: `rank_best` counts leaf rows certainly above autos; `rank_worst` adds rows that could be above (withheld, not available, or a range reaching above autos' value), capped by the published arithmetic: under each parent or total row with a value, only as many unpublished rows can exceed autos as the parent's unexplained residual allows. `rows_possibly_above` lists them as 'at most k of {rows} (under parent)'.",
  "- `J5_berd_intensity.csv`: published R&D intensity measures by survey year (2015-2024, each from its own release) for autos and comparators: all industries, manufacturing, 325, 3254, 333, 334, 3344, 335, 336, 3364, 5112, 5417. Columns:",
  "  - domestic employees and domestic R&D employees (thousands);",
  "  - NCSES's percentage of domestic employees in R&D (= R&D employees per 100 employees);",
  "  - domestic company-performed R&D per domestic R&D employee (USD thousands);",
  "  - each with its status. Autos' share of all-industry R&D employees is in `J5_berd_auto_share.csv`.",
  "- `J5_bea_rd_investment.csv`: BEA private fixed investment in R&D by the 'Motor vehicles, bodies and trailers, and parts manufacturing' line of NIPA Table 5.6.5, current USD millions, 1959-2025, and its share of business, manufacturing and total R&D investment.",
  "- `J5_rd_anchor.png` (both share series) and `J5_rd_intensity.png` (autos vs six comparators on the two intensity measures).",
  "",
  "## Descriptive results",
  "",
  sprintf("**Share of US business R&D performed (BERD, revised series).** In %d autos performed $%s million of domestic R&D. That is %s of all industries' $%s million and %s of manufacturing's.",
          latest, fmt(lp$focal_value), pct(lp$share_of_all_industries, 1), fmt(lp$all_industries_value), pct(lp$share_of_manufacturing, 1)),
  "",
  "| Year | Autos R&D performed (USD m) | Status | Share of all industries | Share of manufacturing |",
  "|---|---|---|---|---|",
  vapply(yrs, row_txt, character(1)),
  "",
  sprintf("Autos' share of all-industry domestic R&D employees (each year's own release): %s.",
          paste(sprintf("%d %s", semp$year, pct(semp$share_of_all_industries)), collapse = "; ")),
  "",
  sprintf("**Rank on domestic R&D performed, %d.** Among %d non-overlapping leaf rows, autos rank %s. Within manufacturing leaf rows the rank is %s of %d. Rows that could be above autos but are not published as values: %s. For reference, aerospace (3364, a parent row) reported $%s million in total; its sub-rows' statuses: %s. Top ten leaf rows:",
          latest, fr$leaf_rows, if (fr$rank_best == fr$rank_worst) fr$rank_best else paste0(fr$rank_best, "-", fr$rank_worst),
          if (fr$mfg_rank_best == fr$mfg_rank_worst) fr$mfg_rank_best else paste0(fr$mfg_rank_best, "-", fr$mfg_rank_worst),
          fr$mfg_leaf_rows, if (nzchar(pre)) pre else "none",
          fmt(rk$table$value[rk$table$naics_code == "3364"]),
          { sub3364 <- rk$table[startsWith(rk$table$naics_code, "33641"), ]
            paste(sprintf("%s %s", sub3364$naics_code, sub3364$status), collapse = "; ") }),
  "",
  "| Rank (leaf rows) | NAICS | Industry | Domestic R&D performed (USD m) |",
  "|---|---|---|---|",
  top_txt,
  "",
  sprintf("Autos' rank by year (bounds) is in `J5_berd_autos_rank_by_year.csv`: %s.",
          paste(sprintf("%d %s", rank_years$year, ifelse(is.na(rank_years$rank_best), paste0("not ranked (", rank_years$focal_status, ")"),
                ifelse(rank_years$rank_best == rank_years$rank_worst, rank_years$rank_best, paste0(rank_years$rank_best, "-", rank_years$rank_worst)))), collapse = "; ")),
  "",
  sprintf("**R&D intensity, %d** (each from the %d release):", max(inten$year), max(inten$year)),
  "",
  "| NAICS | Industry | Domestic R&D employees (thousands) | R&D employees per 100 domestic employees | Domestic R&D per R&D employee (USD thousands) |",
  "|---|---|---|---|---|",
  int_txt,
  "",
  sprintf("Autos over 2015-2024: R&D employees %s thousand; R&D employees per 100 employees %s; R&D per R&D employee $%s thousand.",
          paste(fmt(ai$rd_employees), collapse = ", "), paste(fmt(ai$rd_employee_share, 1), collapse = ", "),
          paste(fmt(ai$rd_per_rd_employee, 0), collapse = ", ")),
  "",
  sprintf("**BEA R&D investment, motor vehicles, 1959-%d.** In %d BEA's motor-vehicle line was $%s million. That is %s of business R&D investment and %s of manufacturing's. Its highest share of business R&D investment was %s, in %d.",
          max(bsh$year), bl$year, fmt(bl$mv_value), pct(bl$mv_share_of_business), pct(bl$mv_share_of_manufacturing), pct(pk$mv_share_of_business), pk$year),
  "",
  "| Year | Motor vehicles (USD m) | Business R&D investment (USD m) | Share of business | Share of manufacturing |",
  "|---|---|---|---|---|",
  bea_txt,
  "",
  "## What it does not show (caveats)",
  "",
  "- **Two concepts, never combined.**",
  "  - BERD measures R&D *performed* in the United States by companies, whoever pays for it.",
  "  - BEA's Table 5.6.5 measures R&D *capitalized as investment* and allocated to the industry that funds and owns it. BEA builds it largely from NCSES data with national-accounts adjustments.",
  "  - The two levels and shares differ and are not interchangeable. Neither is the R&D embodied in purchased parts or equipment.",
  "- **Company-level classification.** BERD assigns all of a company's R&D to one industry: its dominant business code for domestic R&D, or the sampling-frame code if none is reported.",
  "  - An automaker's battery, software or autonomy R&D counts as autos.",
  "  - R&D done for automakers by suppliers classified elsewhere (semiconductors, software, engineering services 5413, R&D services 5417) does not.",
  sprintf("  - Rows can move between releases: autos' domestic employment is %s thousand in the 2016 release and %s thousand in the 2017 release. A change in a large company's industry code and the 2017 coverage change (5+ to 10+ domestic employees) can both shift a row; the tables do not say which applies.",
          fmt(emp_at(2016)), fmt(emp_at(2017))),
  "- **Coverage break before 2018.**",
  "  - BERD covered companies with 5+ domestic employees in 2008-2016 and 10+ from 2017.",
  "  - From 2018 its statistics represent companies that performed or funded $50,000 or more of R&D. NCSES states that 2018+ estimates are not comparable with earlier years.",
  "  - Every pre-2018 row is flagged (`coverage_note`, and `quality_note` in the observations). Charts mark the break with a dashed line.",
  "  - NAICS basis also changes: 2002 for 2008, 2007 for 2009-2013, 2012 for 2014-2019, 2017 from 2020.",
  "- **Suppressed years are not filled.**",
  "  - Autos' R&D performed is not available for 2008-2009 and withheld (D) for 2010-2012.",
  "  - NCSES published ranges instead of estimates for 2016 (0-47,558, uninformative) and 2020 (23,516-23,521).",
  "  - These are kept as `suppressed` with the range in `quality_note`; shares for them are given only as ranges.",
  "- **Vintages.** The R&D-performed series is Table 58 of the 2024 release (revised). The employment and R&D-per-employee measures are each survey year's original release (not revised). The R&D-employee share in `J5_berd_auto_share.csv` therefore uses same-release numerators and denominators, and the two share series are not on the same vintage.",
  "- **Intensity denominators** are employees of the companies in the BERD frame (R&D performers and funders), not all industry employment. R&D per R&D employee includes non-labour costs such as materials, prototypes, depreciation and purchased services.",
  "- **Leaf-row ranks** depend on how finely NCSES publishes each sector. Autos (3361-63) is a four-digit group; comparators range from three- to six-digit rows and residual 'other' rows. Withheld rows cannot be ranked, so rank bounds are given.",
  "- **Not measured here:** R&D quality or output (patents are in the module's patent workstream), spillovers to other industries, and where the R&D is located within the US.",
  "",
  "## Sources and reproduction",
  "",
  "- `nsf_berd` (`config/capability_space/sources/nsf_berd.yml`) and `bea_nipa_rd_investment` (`config/capability_space/sources/bea_nipa_rd_investment.yml`). Fetched by `scripts/capability_space/fetch_rd.R`: one request per published file, cached by vintage. The BEA table is a single API request with the module key, and the key is scrubbed from the saved response.",
  "- This output: `Rscript scripts/capability_space/diag_anchor_rd.R`. Helpers: `R/capability_space/cs_rd.R`. Tests: `tests/testthat/test-capability-space-rd.R`."
)
writeLines(readme, file.path(J_DIR, "README_J5.md"), useBytes = TRUE)
say("wrote README_J5.md")
