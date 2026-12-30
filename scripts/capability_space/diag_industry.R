# Industrial Capability Space diagnostics A (US industrial transformation) and G (historical competitive
# exposure) for one technology. Reads schema observations, writes CSV tables and PNG figures to
# outputs/capability_space/diagnostics/[<tech>/]{A_industrial_transformation,G_competitive_exposure}/.
# Code lists, labels and titles come from config/capability_space/technologies/<tech>/industry.yml:
# layout auto = the auto pilot's sections (outputs unchanged from the pre-spec script); layout generic = the
# sections a second technology can fill from its spec (grid is the first). Descriptive and exploratory only.
# Run: Rscript scripts/capability_space/diag_industry.R [--technology=auto|grid]

suppressPackageStartupMessages({
  library(data.table); library(ggplot2); library(scales)
})
local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]))) else getwd()
  source(file.path(here, "..", "utils", "capability_space_io.R"))
})
root <- cs_find_root()
cs_source_engine(root)
cfg <- cs_config(root)

tech <- cs_diag_industry_technology(commandArgs(trailingOnly = TRUE))
S <- cs_tech_spec(cfg, tech, "industry")
if (is.null(S)) stop("No spec config/capability_space/technologies/", tech, "/industry.yml")
u <- function(x) as.character(unlist(x))
nv <- cs_diag_industry_named
message("diag_industry: technology ", tech, " (layout ", S$layout, ")")

sub_dir <- if (is.null(S$output_subdir)) "" else S$output_subdir
dir_a <- if (nzchar(sub_dir)) cs_path(cfg, "diagnostics", sub_dir, "A_industrial_transformation") else
  cs_path(cfg, "diagnostics", "A_industrial_transformation")
dir_g <- if (nzchar(sub_dir)) cs_path(cfg, "diagnostics", sub_dir, "G_competitive_exposure") else
  cs_path(cfg, "diagnostics", "G_competitive_exposure")
for (d in c(dir_a, dir_g)) dir.create(d, recursive = TRUE, showWarnings = FALSE)

num <- cs_diag_industry_num
cols <- c("indicator_id", "geo_id", "geo_level", "classification_system", "classification_version",
          "classification_code", "counterpart_geo_id", "period", "period_type", "value", "unit", "status",
          "quality_flag", "source_id")
read_obs <- function(src, indicators = NULL, codes = NULL, extra = NULL, more_cols = NULL) {
  x <- fread(cs_path(cfg, "observations", paste0(src, ".csv.gz")), select = c(cols, more_cols), colClasses = "character",
             showProgress = FALSE)
  if (!is.null(indicators)) x <- x[indicator_id %in% indicators]
  if (!is.null(codes)) x <- x[classification_code %in% codes]
  if (!is.null(extra)) x <- x[eval(extra)]
  x[, value := num(value)]
  x[is.na(counterpart_geo_id), counterpart_geo_id := ""]
  x[]
}
int_breaks <- function(lims) { b <- scales::breaks_pretty(7)(lims); b[abs(b - round(b)) < 1e-9] }
save_png <- function(p, path, int_x = TRUE, width = 10, height = 6, wrap = if (width == 10) 185 else floor(16.5 * width)) {
  cap <- p$labels$caption
  if (!is.null(cap)) p$labels$caption <- paste(unlist(lapply(strsplit(cap, "\n")[[1]], function(l)
    strwrap(l, width = wrap))), collapse = "\n")
  if (!identical(S$layout, "auto")) {   # long spec titles wrap instead of running off the page
    fold <- function(x, n) if (is.null(x)) NULL else
      paste(unlist(lapply(strsplit(x, "\n")[[1]], strwrap, width = n)), collapse = "\n")
    p$labels$title <- fold(p$labels$title, floor(9.1 * width))
    p$labels$subtitle <- fold(p$labels$subtitle, floor(12.2 * width))
  }
  if (int_x) p <- p + scale_x_continuous(breaks = int_breaks, labels = function(x) sprintf("%d", as.integer(round(x))))
  ggsave(path, p, width = width, height = height, dpi = 150, bg = "white")
}
write_tab <- function(x, path) fwrite(as.data.table(x), path)
th <- theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold"), plot.caption = element_text(hjust = 0, size = 8, colour = "grey30"),
        legend.position = "bottom", panel.grid.minor = element_blank(), strip.text = element_text(face = "bold"))

# Events (table if present, plus yml events not yet compiled into it) ----------------------------------------
ev_tab <- cs_path(cfg, "tables", "events.csv")
ev_files <- list.files(cs_path(cfg, "events"), pattern = "\\.yml$", full.names = TRUE)
ev_yml <- lapply(ev_files, yaml::read_yaml)
ev_list <- if (file.exists(ev_tab)) {
  ev_raw <- fread(ev_tab)
  cs_diag_industry_merge_events(lapply(seq_len(nrow(ev_raw)), function(i) as.list(ev_raw[i])), ev_yml)
} else ev_yml
events <- cs_diag_industry_event_table(ev_list)
us_events <- u(S$events$ids)
ev_us <- events[events$event_id %in% us_events, ]
if (!is.null(S$events$label_strip)) ev_us$short <- sub(S$events$label_strip, "", ev_us$short)
miss_ev <- setdiff(us_events, ev_us$event_id)
if (length(miss_ev)) message("Events listed in the spec but not found: ", paste(miss_ev, collapse = ", "))
ev_caption <- "Dotted lines: episodes marked for reference (data/capability_space/events); no causal interpretation."
add_events <- function(p, xmin, xmax, ev = ev_us) {
  e <- ev[ev$year >= xmin & ev$year <= xmax, ]
  if (!nrow(e)) return(p)
  p + geom_vline(data = e, aes(xintercept = year), linetype = "dotted", colour = "grey45", linewidth = 0.4) +
    geom_text(data = e, aes(x = year, y = Inf, label = short), angle = 90, hjust = 1.05, vjust = -0.3,
              size = 2.3, colour = "grey35", inherit.aes = FALSE)
}

ind_cols <- nv(S$industry_colours)
ind_lab <- nv(S$industry_labels)
lab_ind <- function(code) ind_lab[code]
mfg_code <- S$inputs$mfg_code

# Shared readers -------------------------------------------------------------------------------------------
message("A: reading BLS IP, CES, FRB")
bls_codes <- u(S$inputs$bls_codes)
bls <- read_obs("bls_ip_via_fred", codes = bls_codes, indicators = paste0("bls_ip.", u(S$inputs$bls_indicators)))
bls[, year := as.integer(period)]
ces <- read_obs("bls_ces", codes = u(S$inputs$ces_codes), indicators = u(S$inputs$ces_indicators))
ces[, year := as.integer(period)]
frb <- read_obs("frb_g17_via_fred", indicators = u(S$inputs$frb_indicators), codes = u(S$inputs$frb_codes))

# CES-derived manufacturing hours: production employees x average weekly hours x 52 (million hours).
ces_w <- dcast(ces, classification_code + year ~ indicator_id, value.var = "value")
setnames(ces_w, c("bls_ces.all_employees_annual_avg", "bls_ces.production_employees_annual_avg",
                  "bls_ces.avg_weekly_hours_production_annual_avg"), c("emp_all", "emp_prod", "wkhrs_prod"),
         skip_absent = TRUE)
ces_w[, prod_hours_mn := emp_prod * wkhrs_prod * 52 / 1000]
frb_ip_ann <- as.data.table(cs_diag_industry_annual_mean(
  as.data.frame(frb[indicator_id == "frb_g17.ip_index_sa"]), by = c("indicator_id", "classification_code")))

# Manufacturing comparator (derived from CES and FRB; not a BLS productivity measure).
mfg <- rbind(
  ces_w[classification_code == mfg_code & !is.na(emp_all),
        .(series_source = "BLS CES (bls_ces)", indicator_id = "bls_ces.all_employees_annual_avg",
          classification_system = "NAICS", classification_version = "2022", classification_code, measure = "Employment",
          year, value = emp_all, unit = "thousand persons")],
  ces_w[classification_code == mfg_code & !is.na(prod_hours_mn),
        .(series_source = "Derived from BLS CES: production employees x avg weekly hours x 52 (production workers only)",
          indicator_id = "bls_ces.production_employees_annual_avg*bls_ces.avg_weekly_hours_production_annual_avg*52",
          classification_system = "NAICS", classification_version = "2022", classification_code, measure = "Hours worked",
          year, value = prod_hours_mn, unit = "million hours (derived)")],
  frb_ip_ann[classification_code == mfg_code & complete_year == TRUE,
             .(series_source = "FRB G.17 industrial production, annual mean of monthly SA index",
               indicator_id = "frb_g17.ip_index_sa", classification_system = "NAICS", classification_version = "2017",
               classification_code, measure = "Real output", year, value, unit = "index 2022=100")])
mfg_lp <- merge(mfg[measure == "Real output", .(year, out = value)], mfg[measure == "Hours worked", .(year, hrs = value)],
                by = "year")
mfg <- rbind(mfg, mfg_lp[, .(series_source = "Derived: FRB IP 31-33 / CES production-worker hours (mixed sources; not a BLS productivity measure)",
                              indicator_id = "frb_g17.ip_index_sa/derived_ces_hours", classification_system = "NAICS",
                              classification_version = "2017/2022", classification_code = mfg_code,
                              measure = "Labor productivity", year, value = out / hrs, unit = "ratio (derived)")])
meas_map <- nv(S$A1$measures)
base_years <- as.integer(u(S$A1$base_years))

if (identical(S$layout, "auto")) {
# =====================================================================================================
# AUTO LAYOUT. A. US automotive industrial transformation
# =====================================================================================================
# --- (1) indexed lines ---------------------------------------------------------------------------------
a1_bls <- bls[classification_code %in% u(S$A1$codes) & indicator_id %in% names(meas_map),
              .(series_source = "BLS productivity (bls_ip_via_fred)", indicator_id, classification_system,
                classification_version, classification_code, measure = meas_map[indicator_id], year, value, unit)]
a1 <- rbind(a1_bls, mfg)
a1[, series := paste(classification_code, measure, series_source, sep = " | ")]
a1_idx <- rbindlist(lapply(base_years, function(b)
  as.data.table(cs_diag_industry_rebase(as.data.frame(a1), base = b, group = "series"))))
a1_idx[, industry := lab_ind(classification_code)]
a1_idx[, measure := factor(measure, levels = unique(unname(meas_map)))]
write_tab(a1_idx[order(base_year, classification_code, measure, year),
                 .(base_year, classification_code, industry, measure, year, value, unit, index, series_source,
                   indicator_id, classification_system, classification_version)],
          file.path(dir_a, "A1_indexed_series.csv"))
for (b in base_years) {
  d <- a1_idx[base_year == b & !is.na(index) & year >= 1987]
  p <- ggplot(d, aes(year, index, colour = industry, linetype = industry == lab_ind(mfg_code))) +
    geom_hline(yintercept = 100, colour = "grey70") + geom_line(linewidth = 0.7) +
    facet_wrap(~measure, nrow = 2, scales = "free_y") + scale_colour_manual(values = ind_cols, name = NULL) +
    scale_linetype_manual(values = c(`FALSE` = "solid", `TRUE` = "22"), guide = "none") +
    labs(title = sprintf(S$A1$title, b),
         x = NULL, y = sprintf("Index, %d = 100", b),
         caption = paste0("Sources: BLS detailed-industry productivity via FRED (bls_ip.employment, .hours, .real_output_index, ",
                          ".labor_productivity, .tfp; NAICS 2017; TFP to 2023).\nManufacturing (dashed): employment BLS CES 31-33; ",
                          "hours derived = CES production employees x weekly hours x 52 (production workers only, from 1990);\n",
                          "real output = FRB G.17 IP index 31-33 (annual mean); labor productivity = derived ratio of the two. ",
                          "No BLS TFP for total manufacturing in this module. Not comparable in level with BLS series.")) + th
  save_png(p, file.path(dir_a, sprintf("A1_index_base%d.png", b)))
}

# --- (2) decomposition ----------------------------------------------------------------------------------
dw <- dcast(bls[classification_code %in% u(S$A2$codes) &
                  indicator_id %in% c("bls_ip.real_output_index", "bls_ip.hours", "bls_ip.labor_productivity")],
            classification_code + year ~ indicator_id, value.var = "value")
dec_in <- rbind(
  dw[, .(series = classification_code, year, output = bls_ip.real_output_index, hours = bls_ip.hours,
         lp = bls_ip.labor_productivity)],
  merge(mfg[measure == "Real output", .(year, output = value)], mfg[measure == "Hours worked", .(year, hours = value)],
        by = "year")[, .(series = mfg_code, year, output, hours, lp = NA_real_)])
dec <- as.data.table(cs_diag_industry_log_decomp(as.data.frame(dec_in)))
dec[, `:=`(
  output_source = fifelse(series == mfg_code, "frb_g17.ip_index_sa (FRB G.17, annual mean)", "bls_ip.real_output_index"),
  hours_source = fifelse(series == mfg_code, "derived from bls_ces production employees x weekly hours (production workers)", "bls_ip.hours"),
  lp_source = fifelse(series == mfg_code, "derived = output - hours (identity holds by construction)", "bls_ip.labor_productivity (published)"),
  classification_system = "NAICS", classification_version = fifelse(series == mfg_code, "2017/2022", "2017"))]
dec[, note := fifelse(period_clipped, "period clipped to available years", "")]
write_tab(dec, file.path(dir_a, "A2_decomposition_log_changes.csv"))

# Comparators and 5-digit parts industries: same identity, table only.
cmp_codes <- u(S$A2$comparator_codes)
dwc <- dcast(bls[classification_code %in% cmp_codes &
                   indicator_id %in% c("bls_ip.real_output_index", "bls_ip.hours", "bls_ip.labor_productivity", "bls_ip.tfp")],
             classification_code + year ~ indicator_id, value.var = "value")
if (nrow(dwc)) {
  decc <- as.data.table(cs_diag_industry_log_decomp(as.data.frame(
    dwc[, .(series = classification_code, year, output = bls_ip.real_output_index, hours = bls_ip.hours,
            lp = bls_ip.labor_productivity)])))
  decc[, `:=`(source_id = "bls_ip_via_fred", output_source = "bls_ip.real_output_index", hours_source = "bls_ip.hours",
              lp_source = "bls_ip.labor_productivity (published)", classification_system = "NAICS",
              classification_version = "2017", note = fifelse(period_clipped, "period clipped to available years", ""))]
  write_tab(decc, file.path(dir_a, "A2b_decomposition_comparators_and_parts_5digit.csv"))
  a1c <- bls[classification_code %in% cmp_codes & indicator_id %in% names(meas_map)]
  a1c[, series := paste(classification_code, indicator_id)]
  a1c_idx <- rbindlist(lapply(base_years, function(b)
    as.data.table(cs_diag_industry_rebase(as.data.frame(a1c), base = b, group = "series"))))
  write_tab(a1c_idx[order(base_year, classification_code, indicator_id, year),
                    .(base_year, classification_code, measure = meas_map[indicator_id], year, value, unit, index,
                      source_id = "bls_ip_via_fred", indicator_id, classification_system, classification_version)],
            file.path(dir_a, "A1b_indexed_comparators_and_parts_5digit.csv"))
}
dl <- melt(dec[, .(series, period, lp_pct_per_year, hours_pct_per_year, output_pct_per_year, start_year, end_year)],
           id.vars = c("series", "period", "start_year", "end_year", "output_pct_per_year"))
dl[, component := fifelse(variable == "lp_pct_per_year", "Labor productivity", "Hours")]
dl[, series_lab := nv(S$A2$series_labels)[series]]
dl[, series_lab := factor(series_lab, levels = u(S$A2$series_order))]
dl[, period_lab := paste0(start_year, "-", end_year)]
p <- ggplot(dl, aes(period, value, fill = component)) + geom_hline(yintercept = 0, colour = "grey50") +
  geom_col(width = 0.65) +
  geom_point(data = unique(dl[, .(series_lab, period, output_pct_per_year)]), aes(period, output_pct_per_year),
             inherit.aes = FALSE, shape = 23, size = 2.6, fill = "white") +
  facet_wrap(~series_lab, nrow = 1) + scale_fill_manual(values = c("Labor productivity" = "#1b6ca8", Hours = "#e6ab02"), name = NULL) +
  labs(title = S$A2$title,
       subtitle = "Diamond = real output growth. Last period ends 2025. Manufacturing first period starts 1990 (CES hours).",
       x = NULL, y = "Average log change, % per year",
       caption = paste0("Sources: BLS detailed-industry productivity via FRED (bls_ip.real_output_index, bls_ip.hours, bls_ip.labor_productivity; NAICS 2017).\n",
                        "Manufacturing: FRB G.17 IP 31-33 and CES production-worker hours (derived). Residuals in A2_decomposition_log_changes.csv. Accounting identity, not causal attribution.")) +
  th + theme(axis.text.x = element_text(angle = 45, hjust = 1))
save_png(p, file.path(dir_a, "A2_decomposition.png"), int_x = FALSE)

# --- (3) LP vs TFP and capital intensity -----------------------------------------------------------------
a3 <- bls[classification_code %in% u(S$A3$codes) &
            indicator_id %in% c("bls_ip.labor_productivity", "bls_ip.tfp", "bls_ip.capital_productivity",
                                "bls_ip.capital_input_index", "bls_ip.hours_index")]
a3w <- dcast(a3, classification_code + year ~ indicator_id, value.var = "value")
a3w[, capital_per_hour := 100 * bls_ip.capital_input_index / bls_ip.hours_index]
a3l <- melt(a3w, id.vars = c("classification_code", "year"), variable.name = "measure", value.name = "index_2017")
a3l <- a3l[measure != "bls_ip.hours_index" & !is.na(index_2017)]
a3l[, measure_lab := c(bls_ip.labor_productivity = "Labor productivity", bls_ip.tfp = "Total factor productivity",
                       bls_ip.capital_productivity = "Capital productivity", bls_ip.capital_input_index = "Capital input",
                       capital_per_hour = "Capital input per hour (derived)")[as.character(measure)]]
a3l[, `:=`(industry = lab_ind(classification_code), source_id = "bls_ip_via_fred",
           indicator_id = fifelse(measure == "capital_per_hour", "bls_ip.capital_input_index/bls_ip.hours_index",
                                  as.character(measure)), classification_system = "NAICS", classification_version = "2017")]
write_tab(a3l[, .(classification_code, industry, measure = measure_lab, year, index_2017, source_id, indicator_id,
                  classification_system, classification_version)], file.path(dir_a, "A3_lp_tfp_capital.csv"))
p <- ggplot(a3l[measure != "bls_ip.capital_input_index"], aes(year, index_2017, colour = measure_lab)) +
  geom_hline(yintercept = 100, colour = "grey70") + geom_line(linewidth = 0.7) + facet_wrap(~industry) +
  scale_colour_manual(values = c("Labor productivity" = "#1b6ca8", "Total factor productivity" = "#d95f02",
                                 "Capital productivity" = "#7570b3", "Capital input per hour (derived)" = "#1b9e77"), name = NULL) +
  scale_y_log10() +
  labs(title = S$A3$title,
       subtitle = "Index 2017 = 100, log scale. LP to 2025; TFP, capital productivity and capital input to 2023.",
       x = NULL, y = "Index, 2017 = 100 (log scale)",
       caption = paste0("Source: BLS detailed-industry productivity via FRED (bls_ip.labor_productivity, .tfp, .capital_productivity, ",
                        ".capital_input_index, .hours_index; NAICS 2017).\nCapital input per hour = capital_input_index / hours_index (derived). ",
                        "BLS TFP is sectoral output per unit of combined capital, labor, energy, materials and services inputs.")) + th
save_png(p, file.path(dir_a, "A3_lp_vs_tfp.png"))

# LP vs TFP growth by period
lt <- dcast(bls[classification_code %in% u(S$A3$lp_tfp_period_codes) & indicator_id %in% c("bls_ip.labor_productivity", "bls_ip.tfp")],
            classification_code + year ~ indicator_id, value.var = "value")
lt_dec <- rbindlist(lapply(split(lt, lt$classification_code), function(d) {
  per <- cs_diag_industry_periods()
  rbindlist(lapply(seq_len(nrow(per)), function(k) {
    a <- per$start[k]; b <- if (is.na(per$end[k])) max(d[!is.na(bls_ip.tfp)]$year) else per$end[k]
    ra <- d[year == a]; rb <- d[year == b]
    if (!nrow(ra) || !nrow(rb)) return(NULL)
    data.table(classification_code = d$classification_code[1], period = per$period[k], start_year = a, end_year = b,
               lp_pct_per_year = 100 * log(rb$bls_ip.labor_productivity / ra$bls_ip.labor_productivity) / (b - a),
               tfp_pct_per_year = 100 * log(rb$bls_ip.tfp / ra$bls_ip.tfp) / (b - a))
  }))
}))
lt_dec[, lp_minus_tfp := lp_pct_per_year - tfp_pct_per_year]
lt_dec[, `:=`(source_id = "bls_ip_via_fred", indicator_ids = "bls_ip.labor_productivity; bls_ip.tfp",
              classification_system = "NAICS", classification_version = "2017",
              note = "last period ends 2023 (TFP latest); LP-TFP gap reflects input deepening (capital, intermediates) per hour, not a residual 'capability' measure")]
write_tab(lt_dec, file.path(dir_a, "A3_lp_vs_tfp_by_period.csv"))

# Capital intensity (BEA fixed assets; NIPA FTE; BLS hours)
fa <- read_obs("bea_fixed_assets", codes = u(S$A3b$fa_codes), indicators = u(S$A3b$fa_indicators))
fa[, year := as.integer(period)]
nipa <- read_obs("bea_nipa_industry_employment", codes = u(S$A3b$nipa_codes), indicators = u(S$A3b$nipa_indicators))
nipa[, year := as.integer(period)]
hs_codes <- u(S$A3b$hours_sum_codes)
mv_hours <- bls[classification_code %in% hs_codes & indicator_id == "bls_ip.hours",
                .(value = sum(value), n = .N), by = year][n == length(hs_codes), .(year, value)]
ci_specs <- lapply(S$A3b$specs, function(s) {
  den <- if (identical(s$den, "nipa_fte"))
    nipa[indicator_id == "bea_nipa.fte_employees" & classification_code == s$den_code, .(year, value)] else mv_hours
  list(ind = s$ind, lab = s$lab, den = den, den_lab = s$den_lab, den_id = s$den_id)
})
ci <- rbindlist(lapply(ci_specs, function(s) {
  numr <- fa[indicator_id == "bea_fa.net_stock_qi_all" & classification_code == s$ind, .(year, value)]
  r <- as.data.table(cs_diag_industry_ratio_index(as.data.frame(numr), as.data.frame(s$den), base = 2017))
  r[, `:=`(industry = s$lab, denominator = s$den_lab, numerator_id = "bea_fa.net_stock_qi_all (real net stock, quantity index 2017=100)",
           denominator_id = s$den_id, source_ids = "bea_fixed_assets; bea_nipa_industry_employment / bls_ip_via_fred",
           classification_system = "NAICS", classification_version = "2017 basis")]
  r
}))
write_tab(ci, file.path(dir_a, "A3_capital_intensity.csv"))
inv <- fa[indicator_id %in% c("bea_fa.investment_all", "bea_fa.net_stock_qi_all", "bea_fa.investment_qi_all"),
          .(indicator_id, classification_code, year, value, unit, source_id)]
write_tab(inv, file.path(dir_a, "A3_fixed_assets_series.csv"))
ci_labs <- unique(vapply(ci_specs, function(s) s$lab, character(1)))
p <- ggplot(ci[!is.na(ratio_index)], aes(year, ratio_index, colour = industry, linetype = denominator)) +
  geom_hline(yintercept = 100, colour = "grey70") + geom_line(linewidth = 0.8) +
  scale_colour_manual(values = setNames(c("#1b6ca8", "grey35")[seq_along(ci_labs)], ci_labs), name = NULL) +
  scale_linetype_manual(values = c("per FTE employee" = "solid", "per hour worked" = "22"), name = NULL) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(title = S$A3b$title,
       subtitle = "Index 2017 = 100. BEA Fixed Assets aggregate 3361-3363 (no separate vehicles vs parts split in Fixed Assets).",
       x = NULL, y = "Index, 2017 = 100",
       caption = paste0("Sources: BEA Fixed Assets Table 3.2ESI (bea_fa.net_stock_qi_all); BEA NIPA Table 6.5D FTE employees (bea_nipa.fte_employees, NAICS, 1998+);\n",
                        "hours = BLS bls_ip.hours summed over 3361-3363 (1987+). Derived ratios; owned assets only (leased assets sit with the lessor).")) + th
save_png(p, file.path(dir_a, "A3b_capital_intensity.png"))

# --- (4) physical production and utilization ---------------------------------------------------------
asm_ids <- u(S$A4$assembly_indicators)
a4 <- as.data.table(cs_diag_industry_annual_mean(as.data.frame(frb[indicator_id %in% asm_ids]),
                                                 by = c("indicator_id", "classification_code", "unit")))
a4 <- a4[!(indicator_id == "frb_g17.capacity_utilization" & !classification_code %in% u(S$A4$utilization_codes))]
a4[, `:=`(source_id = "frb_g17_via_fred", classification_system = "NAICS", classification_version = "2017",
          value_note = fifelse(grepl("assemblies", indicator_id), "annual mean of SAAR = approx. calendar-year units (million)",
                               "annual mean of monthly utilization rate"))]
a4[, label := nv(S$A4$labels)[indicator_id]]
a4[indicator_id == "frb_g17.capacity_utilization", label := nv(S$A4$utilization_labels)[classification_code]]
write_tab(a4[, .(indicator_id, label, classification_code, year, value, unit, n_months, complete_year, value_note,
                 source_id, classification_system, classification_version)], file.path(dir_a, "A4_assemblies_utilization.csv"))
pa <- a4[grepl("assemblies", indicator_id) & indicator_id %in% u(S$A4$plot_assemblies)]
pa[, panel := "Assemblies, million units per year"]
pu <- a4[indicator_id == "frb_g17.capacity_utilization" & year >= 1967]
pu[, panel := "Capacity utilization, % of capacity"]
pd <- rbind(pa, pu)[complete_year == TRUE | year == max(year)]
p <- ggplot(pd, aes(year, value, colour = label)) + geom_line(linewidth = 0.7) +
  facet_wrap(~panel, ncol = 1, scales = "free_y") +
  scale_colour_manual(values = c(Autos = "#1b6ca8", "Light trucks" = "#d95f02", "All trucks (incl. heavy & medium)" = "#e6ab02",
                                 "Total assemblies" = "black", "Utilization: motor vehicles & parts (3361-3363)" = "#7570b3",
                                 "Utilization: automobiles & light trucks (33611)" = "#1b9e77", "Utilization: manufacturing (31-33)" = "grey50"),
                      name = NULL) + guides(colour = guide_legend(ncol = 3)) +
  labs(title = S$A4$title,
       subtitle = "Light-truck series starts 1977; before that only 'all trucks'. 2026 = January-October average.",
       x = NULL, y = NULL,
       caption = paste0("Source: Federal Reserve G.17 via FRED (frb_g17.assemblies_autos, .assemblies_light_trucks, .assemblies_trucks, .assemblies_total_sa ",
                        "[annual mean of SAAR]; frb_g17.capacity_utilization).\nAssemblies are product counts (autos vs trucks is a body-type split; ",
                        "the shift reflects product mix, including SUVs classed as light trucks).")) + th
save_png(add_events(p, 1967, 2026) + labs(caption = paste(p$labels$caption, ev_caption, sep = "\n")),
         file.path(dir_a, "A4_assemblies_utilization.png"))

# --- (5) long-run FTE employment, editions kept separate -------------------------------------------------
ed_lab <- nv(S$A5$editions)
a5 <- nipa[classification_code %in% u(S$A5$nipa_codes),
           .(indicator_id, edition = ed_lab[indicator_id], classification_system, classification_version, classification_code,
             year, value, unit, status, source_id)]
ces_mv <- ces[indicator_id == "bls_ces.all_employees_annual_avg" & classification_code %in% u(S$A5$ces_codes)]
a5c <- ces_mv[, .(indicator_id, edition = paste0("BLS CES all employees, NAICS ", classification_code, " (jobs, not FTE)"),
                  classification_system, classification_version, classification_code, year, value, unit, status, source_id)]
write_tab(rbind(a5, a5c), file.path(dir_a, "A5_fte_employment_editions.csv"))
ov <- rbind(
  cs_diag_industry_overlap(a5[indicator_id == names(ed_lab)[1]], a5[indicator_id == names(ed_lab)[2]], ed_lab[1], ed_lab[2]),
  cs_diag_industry_overlap(a5[indicator_id == names(ed_lab)[2]], a5[indicator_id == names(ed_lab)[3]], ed_lab[2], ed_lab[3]),
  cs_diag_industry_overlap(a5[indicator_id == names(ed_lab)[3]], a5[indicator_id == names(ed_lab)[4]], ed_lab[3], ed_lab[4]))
ov$source_id <- "bea_nipa_industry_employment"
write_tab(ov, file.path(dir_a, "A5_edition_overlaps.csv"))
pd <- rbind(a5[, .(edition, year, value)],
            a5c[!classification_code %in% u(S$A5$ces_plot_exclude), .(edition, year, value)])
p <- ggplot(pd, aes(year, value, colour = edition)) + geom_line(linewidth = 0.8) +
  geom_point(data = pd[year %in% c(1948, 1987, 1998:2000) & !grepl("CES", edition)], size = 1.3) +
  scale_colour_manual(values = c("#999999", "#7570b3", "#1b9e77", "#1b6ca8", "#d95f02", "#e6ab02"), name = NULL) +
  guides(colour = guide_legend(ncol = 2)) + scale_y_continuous(labels = comma) +
  labs(title = S$A5$title,
       subtitle = sprintf("Overlap 1998-2000: NAICS FTE is %.0f-%.0f%% above SIC 1987 (scope differs). Points mark overlap years.",
                          100 * (min(ov$ratio_b_over_a[ov$year >= 1998]) - 1), 100 * (max(ov$ratio_b_over_a[ov$year >= 1998]) - 1)),
       x = NULL, y = "Thousand persons",
       caption = paste0("Sources: BEA NIPA Table 6.5A-D full-time equivalent employees (bea_nipa.fte_employees_sic_pre1972, _sic1972, _sic1987, ",
                        "bea_nipa.fte_employees); BLS CES annual averages (bls_ces.all_employees_annual_avg; jobs, NAICS 3361 and 3363).\n",
                        "SIC 'motor vehicles and equipment' (SIC 371) and NAICS 3361-3363 differ in scope: see data/capability_space/concordances/bea_industry_sic_naics_motor_vehicles.csv.")) + th
save_png(add_events(p, 1929, 2025) + labs(caption = paste(p$labels$caption, ev_caption, sep = "\n")),
         file.path(dir_a, "A5_fte_long_run.png"))

# --- (6) BEA real value added vs real gross output -------------------------------------------------------
gdp <- read_obs("bea_gdp_by_industry", codes = u(S$A6$gdp_codes),
                indicators = c("bea_gdpind.value_added_qi", "bea_gdpind.gross_output_qi", "bea_gdpind.real_value_added",
                               "bea_gdpind.real_gross_output"))
ugdp_rx <- S$A6$ugdp_regex
ugdp <- read_obs("bea_underlying_gdp_by_industry", indicators = c("bea_ugdp.value_added_qi", "bea_ugdp.gross_output_qi",
                                                                 "bea_ugdp.real_value_added", "bea_ugdp.real_gross_output"),
                 extra = quote(classification_system == "BEA_GDP" & grepl(ugdp_rx, classification_code)))
message("ugdp 336 codes: ", paste(unique(ugdp$classification_code), collapse = " "))
a6 <- rbind(gdp, ugdp)[, .(source_id, indicator_id, classification_system, classification_version, classification_code,
                           year = as.integer(period), value, unit, status)]
write_tab(a6, file.path(dir_a, "A6_bea_real_value_added_gross_output.csv"))
code_lab <- nv(S$A6$code_labels)
pd <- a6[grepl("_qi$", indicator_id)]
pd[, measure := fifelse(grepl("value_added", indicator_id), "Real value added", "Real gross output")]
pd[, lab := fifelse(is.na(code_lab[classification_code]), classification_code, code_lab[classification_code])]
p <- ggplot(pd, aes(year, value, colour = measure)) + geom_hline(yintercept = 100, colour = "grey70") +
  geom_line(linewidth = 0.7) + facet_wrap(~lab, scales = "free_y") +
  scale_colour_manual(values = c("Real value added" = "#1b6ca8", "Real gross output" = "#d95f02"), name = NULL) +
  labs(title = S$A6$title,
       subtitle = "Divergence = change in real intermediate inputs relative to output (outsourcing, content, mix).",
       x = NULL, y = "Index, 2017 = 100",
       caption = paste0("Sources: BEA GDP by industry (bea_gdpind.value_added_qi, bea_gdpind.gross_output_qi; codes 3361MV, 31G) and underlying detail ",
                        "(bea_ugdp.value_added_qi, bea_ugdp.gross_output_qi; BEA_GDP codes, 2017 NAICS basis).\n",
                        "Underlying-detail estimates are of lower quality than published aggregates (BEA). Separate scales per panel.")) + th
save_png(p, file.path(dir_a, "A6_bea_value_added_vs_gross_output.png"))

# =====================================================================================================
# AUTO LAYOUT. G. Historical competitive exposure
# =====================================================================================================
message("G: trade, shipments, BEA gross output")
tn <- read_obs("census_trade_naics", indicators = c("trade_naics.imports_consumption", "trade_naics.exports_total"),
               codes = u(S$G1$trade_codes), extra = quote(counterpart_geo_id == "WLD"))
tn[, year := as.integer(period)]
asm <- read_obs("census_asm", indicators = "census_asm.shipments", extra = quote(geo_id == "USA"),
                codes = u(S$G1$asm_codes))
asm[, year := as.integer(period)]
# where a year is published on two NAICS bases keep the one matching the year's ASM basis (latest version <= year)
asm[, vnum := as.integer(gsub("[^0-9]", "", classification_version))]
asm <- asm[vnum <= year][order(classification_code, year, -vnum)][, .SD[1], by = .(classification_code, year)]
ecn <- read_obs("census_ecn", indicators = "census_ecn.shipments", extra = quote(geo_id == "USA"),
                codes = u(S$G1$ecn_codes))
ecn[, year := as.integer(period)]
ecn <- unique(ecn, by = c("classification_code", "year"))
bea_rx <- S$G1$bea_regex
bgo <- read_obs("bea_underlying_gdp_by_industry", indicators = "bea_ugdp.gross_output_detail",
                extra = quote(grepl(bea_rx, classification_code)))
bgo[, year := as.integer(period)]
bea_sum <- function(codes) bgo[classification_code %in% codes, .(value = sum(value) * 1e9, n = .N), by = year][n == length(codes), .(year, value)]

trade_get <- function(code, ind) tn[classification_code == code & indicator_id == ind, .(year, value, trade_version = classification_version)]
trade_series <- function(codes_by_year) {   # list(code = years)
  rbindlist(lapply(names(codes_by_year), function(cd) {
    yrs <- codes_by_year[[cd]]
    m <- merge(trade_get(cd, "trade_naics.imports_consumption")[year %in% yrs],
               trade_get(cd, "trade_naics.exports_total")[year %in% yrs, .(year, exports = value)], by = "year", all = TRUE)
    setnames(m, "value", "imports"); m[, trade_code := cd]; m
  }))
}
pen_specs <- lapply(S$G1$series, function(s) {
  yrs <- as.integer(s$years)
  list(id = s$id, lab = s$lab, trade = trade_series(setNames(list(yrs[1]:yrs[2]), s$trade)),
       asm = if (is.null(s$asm) || !nzchar(s$asm)) NA else s$asm, ecn = u(s$ecn),
       bea = if (!is.null(s$bea_regex_codes)) unique(bgo[grepl(s$bea_regex_codes, classification_code), classification_code]) else u(s$bea))
})
g1 <- rbindlist(lapply(pen_specs, function(s) {
  tr <- s$trade
  dens <- list()
  if (!is.na(s$asm)) dens[["Census ASM shipments"]] <- asm[classification_code == s$asm,
       .(year, shipments = value * 1e3, shipments_version = classification_version, shipments_indicator = "census_asm.shipments",
         shipments_source = "census_asm", shipments_code = classification_code)]
  dens[["Census Economic Census shipments"]] <- ecn[classification_code %in% s$ecn,
       .(year, shipments = value * 1e3, shipments_version = classification_version, shipments_indicator = "census_ecn.shipments",
         shipments_source = "census_ecn", shipments_code = classification_code)]
  b <- bea_sum(s$bea)
  dens[["BEA gross output (detail)"]] <- b[, .(year, shipments = value, shipments_version = "BEA_IO detail, 2017 NAICS basis",
       shipments_indicator = "bea_ugdp.gross_output_detail", shipments_source = "bea_underlying_gdp_by_industry",
       shipments_code = paste(s$bea, collapse = "+"))]
  rbindlist(lapply(names(dens), function(nm) {
    m <- merge(tr, dens[[nm]], by = "year")
    if (!nrow(m)) return(NULL)
    m[, `:=`(naics_code = s$id, series_label = s$lab, denominator_source = nm)]
    as.data.table(cs_diag_industry_import_pen(as.data.frame(m)))
  }))
}), fill = TRUE)
g1[, `:=`(trade_source = "census_trade_naics", imports_indicator = "trade_naics.imports_consumption",
          exports_indicator = "trade_naics.exports_total", unit = "USD (current)")]
for (en in S$G1$extra_notes) g1[naics_code == en$id & year >= en$from_year, mismatch_note := paste0(mismatch_note, en$note)]
setcolorder(g1, c("naics_code", "series_label", "year", "denominator_source", "shipments", "imports", "exports",
                  "apparent_consumption", "import_penetration", "flag", "version_mismatch", "mismatch_note"))
write_tab(g1[order(naics_code, denominator_source, year)], file.path(dir_g, "G1_import_penetration.csv"))
g1_plot <- u(S$G1$plot_ids)
pd <- g1[naics_code %in% g1_plot & !is.na(import_penetration)]
pd[, series_label := factor(series_label, levels = unique(g1$series_label[match(g1_plot, g1$naics_code)]))]
p <- ggplot(pd, aes(year, 100 * import_penetration, colour = denominator_source, shape = denominator_source)) +
  geom_line(data = pd[denominator_source != "Census Economic Census shipments"], linewidth = 0.7) + geom_point(size = 1.8) +
  facet_wrap(~series_label, nrow = 2) +
  scale_colour_manual(values = c("Census ASM shipments" = "#1b6ca8", "Census Economic Census shipments" = "black",
                                 "BEA gross output (detail)" = "#d95f02"), name = "Domestic output measure:") +
  scale_shape_manual(values = c("Census ASM shipments" = 16, "Census Economic Census shipments" = 17,
                                "BEA gross output (detail)" = 15), name = "Domestic output measure:") +
  labs(title = S$G1$title,
       subtitle = "Trade codes are product-based (HS -> NAICS); output is establishment-based. ASM ends 2021; Economic Census 2017, 2022.\nValues above 100% (336111 with BEA output) are a scope mismatch, not a market share.",
       x = NULL, y = "Import penetration, %",
       caption = paste0("Sources: Census international trade by NAICS (trade_naics.imports_consumption, trade_naics.exports_total; world total; NAICS 2012/2017/2022 by year);\n",
                        "Census ASM (census_asm.shipments), Economic Census (census_ecn.shipments), BEA underlying GDP by industry (bea_ugdp.gross_output_detail; 3361 = 336111+336112+336120).\n",
                        "Import penetration is one indicator of competitive pressure, not the full measure. Components and flags in G1_import_penetration.csv.")) + th
save_png(add_events(p, 2013, 2025, ev_us[ev_us$year >= 2013, ]) + labs(caption = paste(p$labels$caption, ev_caption, sep = "\n")),
         file.path(dir_g, "G1_import_penetration.png"))

# --- G2 partner shares -----------------------------------------------------------------------------------
partners <- u(S$G2$partners)
hs_rx <- S$G2$hs_regex
th6 <- read_obs("census_trade_hs", indicators = "trade_hs.imports_general",
                extra = quote(grepl(hs_rx, classification_code) & nchar(classification_code) == 6 &
                                counterpart_geo_id %in% c(partners, "WLD")))
th6[, year := as.integer(period)]
code_grp <- unlist(lapply(S$G2$code_groups, function(g) setNames(rep(g$group, length(g$codes)), u(g$codes))))
grp <- function(code) unname(code_grp[code])
g2_in <- rbind(
  rbindlist(lapply(S$G2$prefix_groups, function(g)
    th6[grepl(g$prefix, classification_code), .(group = g$group, year, partner = counterpart_geo_id, value,
                                                classification_code, classification_version)])),
  th6[!is.na(grp(classification_code)), .(group = grp(classification_code), year, partner = counterpart_geo_id, value,
                                          classification_code, classification_version)])
g2_agg <- g2_in[, .(value = sum(value), hs_codes = paste(sort(unique(classification_code)), collapse = " "),
                    hs_version = paste(unique(classification_version), collapse = "|")), by = .(group, year, partner)]
g2 <- as.data.table(cs_diag_industry_partner_shares(as.data.frame(g2_agg[, .(group, year, partner, value)]),
                                                    partners = partners, overlapping = u(S$G2$overlapping)))
g2 <- merge(g2, unique(g2_agg[partner == "WLD", .(group, year, hs_codes, hs_version)]), by = c("group", "year"), all.x = TRUE)
g2[, `:=`(source_id = "census_trade_hs", indicator_id = "trade_hs.imports_general", classification_system = "HS",
          unit = "USD (current); share 0-1",
          note = fifelse(partner == "EU27", "EU27 includes DEU (overlapping; excluded from 'Other' residual); Census EU aggregate includes GBR before 2020",
                         fifelse(recorded, "", "no recorded trade (API omits zero cells)")))]
write_tab(g2[order(group, partner, year)], file.path(dir_g, "G2_partner_import_shares.csv"))
pcol <- nv(S$G2$partner_colours)
g2[, partner_lab := fifelse(partner == "EU27", "EU27 (incl. DEU)", partner)]
pc2 <- setNames(pcol, fifelse(names(pcol) == "EU27", "EU27 (incl. DEU)", names(pcol)))
p <- ggplot(g2[total > 0], aes(year, 100 * share, colour = partner_lab, linetype = partner == "EU27")) +
  geom_line(linewidth = 0.7) + facet_wrap(~group, nrow = 2) + scale_colour_manual(values = pc2, name = NULL) +
  scale_linetype_manual(values = c(`FALSE` = "solid", `TRUE` = "22"), guide = "none") + guides(colour = guide_legend(nrow = 1)) +
  labs(title = S$G2$title,
       subtitle = "Share of US general imports (customs value). EU27 (dashed) contains Germany; lines do not sum to 100%.",
       x = NULL, y = "Share of US imports, %",
       caption = paste0("Source: Census international trade by HS6 (trade_hs.imports_general; HS2012 2013-16, HS2017 2017-21, HS2022 2022+). ",
                        "870360-870380 exist from 2017. Country of origin, not owner nationality.")) + th
save_png(add_events(p, 2013, 2025, ev_us[ev_us$year >= 2013, ]) + labs(caption = paste(p$labels$caption, ev_caption, sep = "\n")),
         file.path(dir_g, "G2_partner_import_shares.png"))

# --- G3 Atlas world export shares and RCA ---------------------------------------------------------------------
ctry <- u(S$G3$countries)
at <- read_obs("atlas_hs92", indicators = c("atlas_hs92.basket_world_export_share", "atlas_hs92.basket_rca"),
               extra = quote(geo_id %in% ctry))
# Only this technology's basket groups: the Atlas observations also hold basket:grid:<group> (grid pilot) and
# basket:battery_chain_* (battery supply-chain extension, read by Output K).
at <- at[grepl(S$G3$basket_regex, classification_code)]
if (!is.null(S$G3$basket_exclude_regex)) at <- at[!grepl(S$G3$basket_exclude_regex, classification_code)]
at[, year := as.integer(period)]
at[, basket := sub(paste0("^", S$G3$basket_prefix), "", classification_code)]
write_tab(at[, .(geo_id, indicator_id, classification_system, classification_version, classification_code, basket, year, value,
                 unit, status, quality_flag, source_id)][order(indicator_id, basket, geo_id, year)],
          file.path(dir_g, "G3_atlas_export_share_rca.csv"))
ccol <- nv(S$G3$country_colours)
for (ind in c("atlas_hs92.basket_world_export_share", "atlas_hs92.basket_rca")) {
  d <- at[indicator_id == ind]
  isrca <- grepl("rca", ind)
  p <- ggplot(d, aes(year, if (isrca) value else 100 * value, colour = geo_id)) +
    { if (isrca) geom_hline(yintercept = 1, colour = "grey60") } + geom_line(linewidth = 0.7) +
    facet_wrap(~basket, scales = "free_y") + scale_colour_manual(values = ccol, name = NULL) +
    guides(colour = guide_legend(nrow = 1)) +
    labs(title = if (isrca) S$G3$title_rca else S$G3$title_share,
         subtitle = if (isrca) "Balassa RCA = country's basket share of its exports / world basket share of world exports (1 = world average)" else
                      "Share of world exports of the basket group, %",
         x = NULL, y = if (isrca) "RCA (Balassa index)" else "World export share, %",
         caption = paste0("Source: Harvard Growth Lab Atlas, HS1992 (", ind, "); basket groups from data/capability_space/concordances/auto_trade_hs6.csv. ",
                          "HS1992 has no BEV code: 'finished_vehicles_ice' covers all 8703 cars.")) + th
  p <- add_events(p, 1995, 2024, ev_us[ev_us$event_id %in% u(S$events$atlas_ids), ])
  save_png(p + labs(caption = paste(p$labels$caption, ev_caption, sep = "\n")),
           file.path(dir_g, if (isrca) "G3b_atlas_rca.png" else "G3a_atlas_world_export_share.png"))
}

# --- G4 curated history 1974-1995 -----------------------------------------------------------------------------
ch <- read_obs("curated_auto_history", indicators = u(S$G4$curated_indicators))
# These series come only from the git-ignored Ward's/Atsumi rows (data/capability_space/curated/restricted/);
# G4 outputs are git-ignored too and are skipped on a clone without that file.
if (!nrow(ch)) {
  message("G4 skipped: no restricted curated_auto_history rows (see data/capability_space/curated/restricted/README.md)")
} else {
ch[, year := as.integer(period)]
write_tab(ch[, .(indicator_id, geo_id, year, value, unit, status, quality_flag, source_id)], file.path(dir_g, "G4_curated_auto_history.csv"))
ch[, label := c(auto_hist.us_import_share_new_cars = "Imports, % of US new-car sales", auto_hist.jpn_car_exports_to_us = "Japanese car exports to the US",
                auto_hist.jpn_us_ver_limit = "VER ceiling (Japanese fiscal year)", auto_hist.jpn_transplant_us_production = "Japanese transplant production in the US",
                auto_hist.us_new_car_sales_total = "US new-car sales", auto_hist.us_imported_car_sales = "US imported-car sales")[indicator_id]]
ch[, panel := fifelse(indicator_id == "auto_hist.us_import_share_new_cars", "a. Import share of US new-car sales (%)",
                      "b. Units (millions)")]
ch[panel != "a. Import share of US new-car sales (%)", value := value / 1e6]
p <- ggplot(ch[!indicator_id %in% c("auto_hist.us_new_car_sales_total")], aes(year, value, colour = label)) +
  geom_line(linewidth = 0.7) + geom_point(size = 1.2) + facet_wrap(~panel, ncol = 2, scales = "free_y") +
  scale_colour_manual(values = c("Imports, % of US new-car sales" = "black", "Japanese car exports to the US" = "#7570b3",
                                 "VER ceiling (Japanese fiscal year)" = "#d7301f", "Japanese transplant production in the US" = "#1b9e77",
                                 "US imported-car sales" = "#e6ab02"), name = NULL) + guides(colour = guide_legend(nrow = 2)) +
  labs(title = "Curated history: Japanese import competition, the VER and transplant production, 1974-1995",
       x = NULL, y = NULL,
       caption = paste0("Source: curated_auto_history (auto_hist.us_import_share_new_cars, .us_imported_car_sales, .jpn_car_exports_to_us, .jpn_us_ver_limit, ",
                        ".jpn_transplant_us_production), compiled from Atsumi (2017) / Ward's / JAMA; quality flag 'caution'.\n",
                        "US sales series cover 1974-1984 only. VER ceilings are Japanese fiscal years (April-March); other series calendar years.")) + th
p <- add_events(p, 1974, 1995)
save_png(p + labs(caption = paste(p$labels$caption, ev_caption, sep = "\n")), file.path(dir_g, "G4_curated_auto_history.png"))
}

# --- G5 foreign-owned domestic production -----------------------------------------------------------------------
am_focal <- S$G5$amne_focal
am <- read_obs("bea_amne_inward", indicators = "amne_in.employment", codes = u(S$G5$amne_codes))
am[, year := as.integer(period)]
message("AMNE ", am_focal, " counterparts: ", paste(sort(unique(am[classification_code == am_focal]$counterpart_geo_id)), collapse = " "))
ubo <- u(S$G5$ubo)
am <- am[counterpart_geo_id %in% ubo]
am <- unique(am, by = c("classification_code", "counterpart_geo_id", "year"))
den_fte <- nipa[indicator_id == "bea_nipa.fte_employees" & classification_code == S$G5$nipa_den_code, .(year, fte = value)]
den_ces <- ces[indicator_id == "bls_ces.all_employees_annual_avg" & classification_code == S$G5$ces_den_code, .(year, ces = value)]
g5 <- merge(merge(am[classification_code == am_focal, .(year, ubo_country = fifelse(counterpart_geo_id == "", "All countries", counterpart_geo_id),
                                                         employment_mousa = value, status)], den_fte, by = "year", all.x = TRUE),
            den_ces, by = "year", all.x = TRUE)
g5[, `:=`(share_of_bea_fte = employment_mousa / fte, share_of_ces_jobs = employment_mousa / ces,
          numerator = "amne_in.employment (BEA AMNE, majority-owned US affiliates, industry of affiliate ISI 3368, by UBO country; year-end headcount)",
          denominator_fte = "bea_nipa.fte_employees, NIPA 6.5D motor vehicles, bodies & trailers, and parts (annual FTE)",
          denominator_ces = "bls_ces.all_employees_annual_avg, NAICS 3361-3363 (annual average jobs)",
          note = "denominator mismatch: AMNE counts year-end employees of affiliates classified by their main industry; NIPA counts FTE and CES counts jobs by establishment; shares are indicative",
          unit = "thousand persons; shares 0-1")]
write_tab(g5[order(ubo_country, year)], file.path(dir_g, "G5_foreign_owned_employment_share.csv"))
top <- g5[year == max(year[!is.na(employment_mousa)]) & ubo_country != "All countries" & !is.na(employment_mousa)][order(-employment_mousa)]$ubo_country
show <- c("All countries", head(top, 4))
pd <- melt(g5[ubo_country %in% show], id.vars = c("year", "ubo_country"), measure.vars = c("share_of_bea_fte", "share_of_ces_jobs"),
           variable.name = "denominator")
pd[, denominator := fifelse(denominator == "share_of_bea_fte", "Share of BEA NIPA FTE (3361-3363)", "Share of BLS CES jobs (3361-3363)")]
p <- ggplot(pd, aes(year, 100 * value, colour = ubo_country, linetype = denominator)) + geom_line(linewidth = 0.7, na.rm = TRUE) +
  geom_point(data = pd[denominator == "Share of BEA NIPA FTE (3361-3363)"], size = 1.2, na.rm = TRUE) +
  scale_colour_manual(values = c("All countries" = "black", JPN = "#7570b3", DEU = "#666666", KOR = "#1b9e77", CAN = "#e6ab02",
                                 GBR = "#a6761d", FRA = "#1b6ca8", ITA = "#66a61e", NLD = "#e7298a", CHE = "#d95f02", SWE = "#999999",
                                 CHN = "#d7301f", MEX = "#4daf4a"), name = "Ultimate beneficial owner") +
  scale_linetype_manual(values = c("Share of BEA NIPA FTE (3361-3363)" = "solid", "Share of BLS CES jobs (3361-3363)" = "22"), name = NULL) +
  guides(colour = guide_legend(nrow = 1), linetype = guide_legend(nrow = 1)) +
  labs(title = S$G5$title,
       subtitle = "As % of total industry employment, two denominators shown. Points = published years; gaps = withheld (D) or size-range cells.\nKorea is not published separately for this industry. Largest four UBO countries in 2024 shown.",
       x = NULL, y = "% of industry employment",
       caption = paste0("Sources: BEA AMNE inward (amne_in.employment, ISI 3368, by UBO country); BEA NIPA 6.5D (bea_nipa.fte_employees); BLS CES (bls_ces.all_employees_annual_avg 3361-3363).\n",
                        "Numerator is year-end headcount by affiliate's main industry; denominators are FTE / jobs by establishment industry: ratios are indicative, not exact shares.")) + th
p <- add_events(p + theme(legend.box = "vertical"), 2007, 2024, ev_us[ev_us$year >= 2007, ])
save_png(p + labs(caption = paste(p$labels$caption, ev_caption, sep = "\n")), file.path(dir_g, "G5_foreign_owned_employment.png"))

# --- G6 context timeline: productivity, patents, import penetration --------------------------------------------
pat <- fread(cs_path(cfg, "normalized", "uspto_patentsview", "counts_domain_grant_year.csv.gz"))
pat <- pat[code %in% u(S$G6$patent_domains)]
pat_w <- pat[, .(world_frac = sum(frac), usa_frac = sum(frac[country == "USA"]), usa_whole = sum(whole[country == "USA"])), by = .(code, year)]
pat_w[, usa_share := usa_frac / world_frac]
g6 <- rbind(
  bls[classification_code %in% u(S$G6$lp_codes) & indicator_id == "bls_ip.labor_productivity",
      .(panel = "a. BLS labor productivity, index 2017=100", series = lab_ind(classification_code), year, value,
        source_id, indicator_id, classification_code, unit)],
  pat_w[, .(panel = "b. US-inventor share of US patent grants in domain, %", series = code, year, value = 100 * usa_share,
            source_id = "uspto_patentsview", indicator_id = "uspto_pv.grants_frac (normalized counts_domain_grant_year: USA frac / all-country frac)",
            classification_code = code, unit = "percent")],
  g1[naics_code %in% u(S$G6$pen_codes) & denominator_source == "BEA gross output (detail)",
     .(panel = "c. Import penetration (BEA gross output denominator), %", series = series_label, year, value = 100 * import_penetration,
       source_id = "census_trade_naics; bea_underlying_gdp_by_industry", indicator_id = "trade_naics.imports_consumption/(bea_ugdp.gross_output_detail-exports+imports)",
       classification_code = naics_code, unit = "percent")])
write_tab(g6, file.path(dir_g, "G6_context_timeline.csv"))
write_tab(pat_w[, .(domain = code, grant_year = year, world_grants_frac = world_frac, usa_inventor_grants_frac = usa_frac,
                    usa_inventor_grants_whole = usa_whole, usa_share, source_id = "uspto_patentsview")], file.path(dir_g, "G6_patents_us_share.csv"))
dom_lab <- nv(S$G6$domain_labels)
g6[, series := fifelse(series %in% names(dom_lab), dom_lab[series], series)]
p <- ggplot(g6[year >= 1976 & year <= 2025], aes(year, value, colour = series)) + geom_line(linewidth = 0.7) +
  facet_wrap(~panel, ncol = 1, scales = "free_y") +
  scale_colour_manual(values = c("3361 Motor vehicles" = "#1b6ca8", "3363 Parts" = "#d95f02", "EV patents" = "#1b9e77",
                                 "Conventional-vehicle patents" = "#666666", "Battery patents" = "#7570b3",
                                 "3363 Motor vehicle parts" = "#d95f02"), name = NULL) +
  guides(colour = guide_legend(nrow = 1)) +
  labs(title = "Context lines: productivity, US-located invention and import penetration",
       x = NULL, y = NULL,
       caption = paste0("Sources: BLS bls_ip.labor_productivity (3361, 3363); USPTO PatentsView grants by inventor country (fractional; domains per data/capability_space/concordances/patents_cpc_scope.csv);\n",
                        "G1 import penetration (BEA denominator). Patents are US grants only, by inventor location (not owner). Series are not on a common scale.")) + th
p <- add_events(p, 1976, 2025)
save_png(p + labs(caption = paste(p$labels$caption, ev_caption, sep = "\n")), file.path(dir_g, "G6_context_timeline.png"))
write_tab(ev_us, file.path(dir_g, "G_events_marked.csv"))
write_tab(ev_us[ev_us$year >= 1929, ], file.path(dir_a, "A_events_marked.csv"))

# Key numbers for the READMEs/report ------------------------------------------------------------------------------
message("done; key numbers follow")
print(dec[, .(series, period, start_year, end_year, output_pct_per_year, lp_pct_per_year, hours_pct_per_year, residual)])
print(lt_dec[, .(classification_code, period, lp_pct_per_year, tfp_pct_per_year)])
print(ov)
print(g1[naics_code %in% g1_plot & year %in% c(2013, 2017, 2019, 2021, 2022, 2024, 2025),
         .(naics_code, year, denominator_source, ip = round(import_penetration, 3), flag)])
print(g2[year %in% c(2017, 2024, 2025) & partner %in% partners, .(group, year, partner, share = round(share, 3))])
print(at[indicator_id == "atlas_hs92.basket_world_export_share" & year %in% c(1995, 2024), .(basket, geo_id, year, share = round(value, 3))][order(basket, year)])
print(g5[year %in% c(2007, 2015, 2022, 2024) & ubo_country %in% show, .(ubo_country, year, employment_mousa, share_of_bea_fte = round(share_of_bea_fte, 3), share_of_ces_jobs = round(share_of_ces_jobs, 3))])
print(a4[year %in% c(1967, 1977, 1985, 2000, 2009, 2019, 2025) & !is.na(value), .(label, year, value = round(value, 2))])
print(ci[year %in% c(1987, 1998, 2007, 2017, 2023, 2025), .(industry, denominator, year, ratio_index = round(ratio_index, 1))])
print(pat_w[year %in% c(1980, 2000, 2010, 2024), .(code, year, usa_share = round(usa_share, 3))])

} else if (identical(S$layout, "generic")) {
# =====================================================================================================
# GENERIC LAYOUT (grid is the first user). Every chart carries the spec's coverage caveat.
# =====================================================================================================
cav <- paste0("Coverage: ", S$coverage_caveat)
cap <- function(...) paste0(paste0(...), "\n", cav)
cap_hs <- function(...) paste0(paste0(...), "\nCoverage: ", S$coverage_caveat_hs)   # HS product-group charts
ev_caption <- paste(ev_caption, S$events$label_key)
ev_us$short <- sub("-[0-9]{4}$", "", ev_us$short)   # the axis already gives the year; keeps labels off the lines
line_cols <- c("#1b6ca8", "#d95f02", "#1b9e77", "#7570b3", "#e7298a", "#66a61e", "#e6ab02", "#a6761d", "#444444", "#d7301f")
# events in the same year share one label so the vertical texts do not overprint
comb <- function(e) {
  if (!nrow(e)) return(e)
  out <- stats::aggregate(short ~ year, data = e, FUN = function(s) paste(s, collapse = " / "))
  out[order(out$year), ]
}
ev_us <- ev_us[order(ev_us$year, ev_us$start_date), ]

# --- A1 indexed lines ----------------------------------------------------------------------------------
a1_codes <- u(S$A1$codes)
a1_bls <- bls[classification_code %in% a1_codes & indicator_id %in% names(meas_map),
              .(series_source = "BLS productivity (bls_ip_via_fred)", indicator_id, classification_system,
                classification_version, classification_code, measure = meas_map[indicator_id], year, value, unit)]
a1 <- rbind(a1_bls, mfg)
a1[, series := paste(classification_code, measure, series_source, sep = " | ")]
a1_idx <- rbindlist(lapply(base_years, function(b)
  as.data.table(cs_diag_industry_rebase(as.data.frame(a1), base = b, group = "series"))))
a1_idx[, industry := lab_ind(classification_code)]
a1_idx[, measure := factor(measure, levels = unique(unname(meas_map)))]
write_tab(a1_idx[order(base_year, classification_code, measure, year),
                 .(base_year, classification_code, industry, measure, year, value, unit, index, series_source,
                   indicator_id, classification_system, classification_version)],
          file.path(dir_a, "A1_indexed_series.csv"))
# identical-scope check (BLS 3353 and 33531 are the same industry: NAICS 3353 has one 5-digit child)
for (pr in S$A1$identical_pairs) {
  x <- merge(bls[classification_code == pr[[1]], .(indicator_id, year, a = value)],
             bls[classification_code == pr[[2]], .(indicator_id, year, b = value)], by = c("indicator_id", "year"))
  message(sprintf("A1 check: %s vs %s, %d common values, max abs diff %s", pr[[1]], pr[[2]], nrow(x),
                  if (nrow(x)) format(max(abs(x$a - x$b), na.rm = TRUE)) else "NA"))
}
for (b in base_years) {
  d <- a1_idx[base_year == b & !is.na(index) & year >= 1987]
  p <- ggplot(d, aes(year, index, colour = industry, linetype = industry == lab_ind(mfg_code))) +
    geom_hline(yintercept = 100, colour = "grey70") + geom_line(linewidth = 0.7) +
    facet_wrap(~measure, nrow = 2, scales = "free_y") + scale_colour_manual(values = ind_cols, name = NULL) +
    scale_linetype_manual(values = c(`FALSE` = "solid", `TRUE` = "22"), guide = "none") + guides(colour = guide_legend(nrow = 2)) +
    labs(title = sprintf(S$A1$title, b), x = NULL, y = sprintf("Index, %d = 100", b),
         caption = cap("Sources: BLS detailed-industry productivity via FRED (bls_ip.employment, .hours, .real_output_index, .labor_productivity, .tfp; ",
                       "NAICS 2017; TFP to 2023; no TFP for 335). ", S$A1$note, "\nManufacturing (dashed): CES employment and production-worker hours, ",
                       "FRB G.17 IP 31-33 (annual mean); labor productivity = derived ratio. Not comparable in level with BLS series.")) + th
  save_png(p, file.path(dir_a, sprintf("A1_index_base%d.png", b)))
}

# --- A2 decomposition --------------------------------------------------------------------------------------
dw <- dcast(bls[classification_code %in% u(S$A2$codes) &
                  indicator_id %in% c("bls_ip.real_output_index", "bls_ip.hours", "bls_ip.labor_productivity")],
            classification_code + year ~ indicator_id, value.var = "value")
dec_in <- rbind(
  dw[, .(series = classification_code, year, output = bls_ip.real_output_index, hours = bls_ip.hours,
         lp = bls_ip.labor_productivity)],
  merge(mfg[measure == "Real output", .(year, output = value)], mfg[measure == "Hours worked", .(year, hours = value)],
        by = "year")[, .(series = mfg_code, year, output, hours, lp = NA_real_)])
dec <- as.data.table(cs_diag_industry_log_decomp(as.data.frame(dec_in)))
dec[, `:=`(
  output_source = fifelse(series == mfg_code, "frb_g17.ip_index_sa (FRB G.17, annual mean)", "bls_ip.real_output_index"),
  hours_source = fifelse(series == mfg_code, "derived from bls_ces production employees x weekly hours (production workers)", "bls_ip.hours"),
  lp_source = fifelse(series == mfg_code, "derived = output - hours (identity holds by construction)", "bls_ip.labor_productivity (published)"),
  classification_system = "NAICS", classification_version = fifelse(series == mfg_code, "2017/2022", "2017"))]
dec[, note := fifelse(period_clipped, "period clipped to available years", "")]
write_tab(dec, file.path(dir_a, "A2_decomposition_log_changes.csv"))
dl <- melt(dec[, .(series, period, lp_pct_per_year, hours_pct_per_year, output_pct_per_year, start_year, end_year)],
           id.vars = c("series", "period", "start_year", "end_year", "output_pct_per_year"))
dl[, component := fifelse(variable == "lp_pct_per_year", "Labor productivity", "Hours")]
dl[, series_lab := nv(S$A2$series_labels)[series]]
dl[, series_lab := factor(series_lab, levels = u(S$A2$series_order))]
p <- ggplot(dl, aes(period, value, fill = component)) + geom_hline(yintercept = 0, colour = "grey50") +
  geom_col(width = 0.65) +
  geom_point(data = unique(dl[, .(series_lab, period, output_pct_per_year)]), aes(period, output_pct_per_year),
             inherit.aes = FALSE, shape = 23, size = 2.6, fill = "white") +
  facet_wrap(~series_lab, nrow = 1) + scale_fill_manual(values = c("Labor productivity" = "#1b6ca8", Hours = "#e6ab02"), name = NULL) +
  labs(title = S$A2$title,
       subtitle = "Diamond = real output growth. Last period ends 2025. Manufacturing first period starts 1990 (CES hours).",
       x = NULL, y = "Average log change, % per year",
       caption = cap("Sources: BLS detailed-industry productivity via FRED (bls_ip.real_output_index, bls_ip.hours, bls_ip.labor_productivity; NAICS 2017). ",
                     "Manufacturing: FRB G.17 IP 31-33 and CES production-worker hours (derived). Residuals in A2_decomposition_log_changes.csv. ",
                     "Accounting identity, not causal attribution.")) +
  th + theme(axis.text.x = element_text(angle = 45, hjust = 1))
save_png(p, file.path(dir_a, "A2_decomposition.png"), int_x = FALSE)

# --- A3 LP vs TFP ----------------------------------------------------------------------------------------------
a3 <- bls[classification_code %in% u(S$A3$codes) &
            indicator_id %in% c("bls_ip.labor_productivity", "bls_ip.tfp", "bls_ip.capital_productivity",
                                "bls_ip.capital_input_index", "bls_ip.hours_index")]
a3w <- dcast(a3, classification_code + year ~ indicator_id, value.var = "value")
a3w[, capital_per_hour := 100 * bls_ip.capital_input_index / bls_ip.hours_index]
a3l <- melt(a3w, id.vars = c("classification_code", "year"), variable.name = "measure", value.name = "index_2017")
a3l <- a3l[measure != "bls_ip.hours_index" & !is.na(index_2017)]
a3l[, measure_lab := c(bls_ip.labor_productivity = "Labor productivity", bls_ip.tfp = "Total factor productivity",
                       bls_ip.capital_productivity = "Capital productivity", bls_ip.capital_input_index = "Capital input",
                       capital_per_hour = "Capital input per hour (derived)")[as.character(measure)]]
a3l[, `:=`(industry = lab_ind(classification_code), source_id = "bls_ip_via_fred",
           indicator_id = fifelse(measure == "capital_per_hour", "bls_ip.capital_input_index/bls_ip.hours_index",
                                  as.character(measure)), classification_system = "NAICS", classification_version = "2017")]
write_tab(a3l[, .(classification_code, industry, measure = measure_lab, year, index_2017, source_id, indicator_id,
                  classification_system, classification_version)], file.path(dir_a, "A3_lp_tfp_capital.csv"))
p <- ggplot(a3l[measure != "bls_ip.capital_input_index"], aes(year, index_2017, colour = measure_lab)) +
  geom_hline(yintercept = 100, colour = "grey70") + geom_line(linewidth = 0.7) + facet_wrap(~industry) +
  scale_colour_manual(values = c("Labor productivity" = "#1b6ca8", "Total factor productivity" = "#d95f02",
                                 "Capital productivity" = "#7570b3", "Capital input per hour (derived)" = "#1b9e77"), name = NULL) +
  scale_y_log10() +
  labs(title = S$A3$title,
       subtitle = "Index 2017 = 100, log scale. LP to 2025; TFP, capital productivity and capital input to 2023.",
       x = NULL, y = "Index, 2017 = 100 (log scale)",
       caption = cap("Source: BLS detailed-industry productivity via FRED (bls_ip.labor_productivity, .tfp, .capital_productivity, ",
                     ".capital_input_index, .hours_index; NAICS 2017). Capital input per hour = capital_input_index / hours_index (derived).")) + th
save_png(p, file.path(dir_a, "A3_lp_vs_tfp.png"))
lt <- dcast(bls[classification_code %in% u(S$A3$lp_tfp_period_codes) & indicator_id %in% c("bls_ip.labor_productivity", "bls_ip.tfp")],
            classification_code + year ~ indicator_id, value.var = "value")
lt_dec <- rbindlist(lapply(split(lt, lt$classification_code), function(d) {
  per <- cs_diag_industry_periods()
  rbindlist(lapply(seq_len(nrow(per)), function(k) {
    a <- per$start[k]; b <- if (is.na(per$end[k])) max(d[!is.na(bls_ip.tfp)]$year) else per$end[k]
    ra <- d[year == a]; rb <- d[year == b]
    if (!nrow(ra) || !nrow(rb)) return(NULL)
    data.table(classification_code = d$classification_code[1], period = per$period[k], start_year = a, end_year = b,
               lp_pct_per_year = 100 * log(rb$bls_ip.labor_productivity / ra$bls_ip.labor_productivity) / (b - a),
               tfp_pct_per_year = 100 * log(rb$bls_ip.tfp / ra$bls_ip.tfp) / (b - a))
  }))
}))
lt_dec[, lp_minus_tfp := lp_pct_per_year - tfp_pct_per_year]
lt_dec[, `:=`(source_id = "bls_ip_via_fred", indicator_ids = "bls_ip.labor_productivity; bls_ip.tfp",
              classification_system = "NAICS", classification_version = "2017",
              note = "last period ends 2023 (TFP latest); LP-TFP gap reflects input deepening per hour, not a residual 'capability' measure")]
write_tab(lt_dec, file.path(dir_a, "A3_lp_vs_tfp_by_period.csv"))

# --- A3b capital intensity at the level BEA Fixed Assets publishes (335 for grid) ---------------------------------
fa <- read_obs("bea_fixed_assets", codes = u(S$A3b$fa_codes), indicators = u(S$A3b$fa_indicators))
fa[, year := as.integer(period)]
nipa <- read_obs("bea_nipa_industry_employment", codes = u(S$A3b$nipa_codes), indicators = u(S$A3b$nipa_indicators))
nipa[, year := as.integer(period)]
hs_codes <- u(S$A3b$hours_sum_codes)
sum_hours <- bls[classification_code %in% hs_codes & indicator_id == "bls_ip.hours",
                 .(value = sum(value), n = .N), by = year][n == length(hs_codes), .(year, value)]
ci <- rbindlist(lapply(S$A3b$specs, function(s) {
  den <- if (identical(s$den, "nipa_fte"))
    nipa[indicator_id == "bea_nipa.fte_employees" & classification_code == s$den_code, .(year, value)] else sum_hours
  numr <- fa[indicator_id == "bea_fa.net_stock_qi_all" & classification_code == s$ind, .(year, value)]
  if (!nrow(numr) || !nrow(den)) return(NULL)
  r <- as.data.table(cs_diag_industry_ratio_index(as.data.frame(numr), as.data.frame(den), base = 2017))
  r[, `:=`(industry = s$lab, denominator = s$den_lab, numerator_id = "bea_fa.net_stock_qi_all (real net stock, quantity index 2017=100)",
           denominator_id = s$den_id, source_ids = "bea_fixed_assets; bea_nipa_industry_employment / bls_ip_via_fred",
           classification_system = "NAICS", classification_version = "2017 basis")]
  r
}))
write_tab(ci, file.path(dir_a, "A3_capital_intensity.csv"))
write_tab(fa[indicator_id %in% c("bea_fa.investment_all", "bea_fa.net_stock_qi_all", "bea_fa.investment_qi_all"),
             .(indicator_id, classification_code, year, value, unit, source_id)], file.path(dir_a, "A3_fixed_assets_series.csv"))
if (nrow(ci)) {
  ci_labs <- unique(ci$industry)
  p <- ggplot(ci[!is.na(ratio_index)], aes(year, ratio_index, colour = industry, linetype = denominator)) +
    geom_hline(yintercept = 100, colour = "grey70") + geom_line(linewidth = 0.8) +
    scale_colour_manual(values = setNames(c("#1b6ca8", "grey35", "#d95f02")[seq_along(ci_labs)], ci_labs), name = NULL) +
    scale_linetype_manual(values = c("per FTE employee" = "solid", "per hour worked" = "22"), name = NULL) +
    guides(colour = guide_legend(nrow = 2)) +
    labs(title = S$A3b$title, subtitle = S$A3b$subtitle, x = NULL, y = "Index, 2017 = 100",
         caption = cap("Sources: BEA Fixed Assets (bea_fa.net_stock_qi_all); BEA NIPA FTE employees (bea_nipa.fte_employees, NAICS, 1998+); ",
                       "BLS bls_ip.hours. Derived ratios; owned assets only. ", S$A3b$caveat)) + th
  save_png(p, file.path(dir_a, "A3b_capital_intensity.png"))
}

# --- A4 industrial production and utilization (FRB G.17) -------------------------------------------------------------
a4 <- as.data.table(cs_diag_industry_annual_mean(as.data.frame(frb[indicator_id %in% u(S$A4$indicators)]),
                                                 by = c("indicator_id", "classification_code", "unit")))
a4 <- a4[!(indicator_id == "frb_g17.capacity_utilization" & !classification_code %in% u(S$A4$utilization_codes))]
a4[, `:=`(source_id = "frb_g17_via_fred", classification_system = "NAICS", classification_version = "2017",
          value_note = fifelse(indicator_id == "frb_g17.capacity_utilization", "annual mean of monthly utilization rate",
                               "annual mean of monthly SA index"))]
a4[, label := fifelse(indicator_id == "frb_g17.capacity_utilization", paste("Utilization:", lab_ind(classification_code)),
                      paste("IP:", lab_ind(classification_code)))]
write_tab(a4[, .(indicator_id, label, classification_code, year, value, unit, n_months, complete_year, value_note,
                 source_id, classification_system, classification_version)], file.path(dir_a, "A4_production_utilization.csv"))
pd <- a4[complete_year == TRUE | year == max(year)]
pd[, panel := fifelse(indicator_id == "frb_g17.capacity_utilization", "Capacity utilization, % of capacity",
                      "Industrial production index (FRB base), annual mean")]
p <- ggplot(pd, aes(year, value, colour = label)) + geom_line(linewidth = 0.7) +
  facet_wrap(~panel, ncol = 1, scales = "free_y") + guides(colour = guide_legend(ncol = 3)) +
  scale_colour_brewer(palette = "Dark2", name = NULL) +
  labs(title = S$A4$title, subtitle = S$A4$subtitle, x = NULL, y = NULL,
       caption = cap("Source: Federal Reserve G.17 via FRED (frb_g17.ip_index_sa, frb_g17.capacity_utilization; annual means of monthly values; ",
                     "last year partial). FRB publishes no physical-unit series (MVA, units) for electrical equipment.")) + th
save_png(add_events(p, 1972, 2026, comb(ev_us)) + labs(caption = paste(p$labels$caption, ev_caption, sep = "\n")),
         file.path(dir_a, "A4_production_utilization.png"))

# --- A5 employment: NAICS FTE at the published level, CES jobs for the 4-digit industries -------------------------
a5 <- nipa[indicator_id == "bea_nipa.fte_employees" & classification_code %in% u(S$A5$nipa_codes),
           .(indicator_id, edition = paste0("BEA NIPA FTE, ", S$A5$nipa_label), classification_system, classification_version,
             classification_code, year, value, unit, status, source_id)]
a5c <- ces[indicator_id == "bls_ces.all_employees_annual_avg" & classification_code %in% u(S$A5$ces_codes),
           .(indicator_id, edition = paste0("BLS CES all employees, ", lab_ind(classification_code), " (jobs, not FTE)"),
             classification_system, classification_version, classification_code, year, value, unit, status, source_id)]
a5_all <- rbind(a5, a5c)
write_tab(a5_all, file.path(dir_a, "A5_employment.csv"))
# Same industry colours as the other charts; the BEA line has no 4-digit code and takes the 335 colour.
a5_ed <- unique(a5_all[, .(edition, classification_code)])
a5_cols <- setNames(unname(ind_cols[unname(lab_ind(a5_ed$classification_code))]), a5_ed$edition)
a5_cols[is.na(a5_cols)] <- "#7570b3"
p <- ggplot(a5_all, aes(year, value, colour = edition)) + geom_line(linewidth = 0.8) +
  scale_colour_manual(values = a5_cols, name = NULL) +
  guides(colour = guide_legend(ncol = 1)) + scale_y_continuous(labels = comma) +
  labs(title = S$A5$title, subtitle = S$A5$subtitle, x = NULL, y = "Thousand persons",
       caption = cap("Sources: BEA NIPA Table 6.5D (bea_nipa.fte_employees); BLS CES annual averages (bls_ces.all_employees_annual_avg). ",
                     S$A5$caveat)) + th
save_png(add_events(p, min(a5_all$year), max(a5_all$year), comb(ev_us)) + labs(caption = paste(p$labels$caption, ev_caption, sep = "\n")),
         file.path(dir_a, "A5_employment.png"))

# --- A6 BEA real value added vs gross output (aggregate) and real gross output by detail line -----------------------
gdp <- read_obs("bea_gdp_by_industry", codes = u(S$A6$gdp_codes),
                indicators = c("bea_gdpind.value_added_qi", "bea_gdpind.gross_output_qi", "bea_gdpind.real_value_added",
                               "bea_gdpind.real_gross_output"))
ugdp <- read_obs("bea_underlying_gdp_by_industry",
                 indicators = c("bea_ugdp.gross_output_detail_qi", "bea_ugdp.real_gross_output_detail", "bea_ugdp.gross_output_detail",
                                "bea_ugdp.gross_output_detail_pi"),
                 codes = u(S$A6$detail_codes))
a6 <- rbind(gdp, ugdp)[, .(source_id, indicator_id, classification_system, classification_version, classification_code,
                           year = as.integer(period), value, unit, status)]
write_tab(a6, file.path(dir_a, "A6_bea_value_added_gross_output.csv"))
code_lab <- nv(S$A6$code_labels)
pd <- a6[indicator_id %in% c("bea_gdpind.value_added_qi", "bea_gdpind.gross_output_qi", "bea_ugdp.gross_output_detail_qi")]
pd[, measure := fifelse(grepl("value_added", indicator_id), "Real value added",
                        fifelse(grepl("detail", indicator_id), "Real gross output (detail line)", "Real gross output"))]
pd[, lab := fifelse(is.na(code_lab[classification_code]), classification_code, code_lab[classification_code])]
pd[, lab := factor(lab, levels = unique(c(unname(code_lab), lab)))]
p <- ggplot(pd, aes(year, value, colour = measure)) + geom_hline(yintercept = 100, colour = "grey70") +
  geom_line(linewidth = 0.7) + facet_wrap(~lab, scales = "free_y") +
  scale_colour_manual(values = c("Real value added" = "#1b6ca8", "Real gross output" = "#d95f02",
                                 "Real gross output (detail line)" = "#7570b3"), name = NULL) +
  labs(title = S$A6$title, subtitle = S$A6$subtitle, x = NULL, y = "Quantity index, 2017 = 100",
       caption = cap("Sources: BEA GDP by industry (bea_gdpind.value_added_qi, .gross_output_qi) and underlying detail (bea_ugdp.gross_output_detail_qi; ",
                     "BEA_IO codes, 2017 NAICS basis). BEA publishes no value added below 335; detail lines are lower-quality estimates.")) + th
save_png(p, file.path(dir_a, "A6_bea_value_added_vs_gross_output.png"))

# --- A7 industry structure at 6 digits: Census ASM (to 2021) and Economic Census (2012/2017/2022) ----------------
s_codes <- u(S$A7$codes)
s_inds <- u(S$A7$indicators)
asm7 <- read_obs("census_asm", indicators = paste0("census_asm.", s_inds), codes = s_codes, extra = quote(geo_id == "USA"))
asm7[, year := as.integer(period)]
asm7[, vnum := as.integer(gsub("[^0-9]", "", classification_version))]
asm7 <- asm7[!is.na(vnum) & vnum <= year][order(indicator_id, classification_code, year, -vnum)][, .SD[1], by = .(indicator_id, classification_code, year)]
ecn7 <- read_obs("census_ecn", indicators = paste0("census_ecn.", s_inds), codes = s_codes, extra = quote(geo_id == "USA"))
ecn7[, year := as.integer(period)]
ecn7 <- unique(ecn7, by = c("indicator_id", "classification_code", "year"))
a7 <- rbind(asm7[, .(source_id, indicator_id, measure = sub("^census_asm\\.", "", indicator_id), classification_code,
                     classification_version, year, value, unit, status)],
            ecn7[, .(source_id, indicator_id, measure = sub("^census_ecn\\.", "", indicator_id), classification_code,
                     classification_version, year, value, unit, status)])
a7[, industry := lab_ind(classification_code)]
write_tab(a7[order(measure, classification_code, source_id, year)], file.path(dir_a, "A7_industry_structure_6digit.csv"))
miss7 <- setdiff(s_codes, unique(a7$classification_code))
if (length(miss7)) message("A7: no ASM/ECN rows for ", paste(miss7, collapse = ", "))
pd <- a7[!is.na(value) & !classification_code %in% u(S$A7$plot_exclude)]   # large industries flatten the rest; kept in the CSV
pd[, v := fifelse(measure == "employment", value / 1e3, value / 1e6)]   # ASM/ECN $1,000 -> $bn; employees -> thousands
pd[, panel := c(shipments = "Shipments, $bn (current)", value_added = "Value added, $bn (current)",
                employment = "Employees, thousands")[measure]]
pd[, src := fifelse(source_id == "census_asm", "ASM", "Economic Census")]
p <- ggplot(pd, aes(year, v, colour = industry)) +
  geom_line(data = pd[src == "ASM"], linewidth = 0.7) + geom_point(aes(shape = src), size = 1.6) +
  facet_wrap(~panel, ncol = 3, scales = "free_y") + scale_colour_brewer(palette = "Dark2", name = NULL) +
  scale_shape_manual(values = c(ASM = 16, "Economic Census" = 17), name = NULL) +
  guides(colour = guide_legend(ncol = 2)) +
  labs(title = S$A7$title, subtitle = S$A7$subtitle, x = NULL, y = NULL,
       caption = cap("Sources: Census Annual Survey of Manufactures (census_asm; NAICS basis of each year; ends 2021) and Economic Census ",
                     "(census_ecn; 2012, 2017, 2022). Current dollars, not deflated.")) + th
save_png(p, file.path(dir_a, "A7_industry_structure_6digit.png"), width = 12, height = 6.5)

# =====================================================================================================
# GENERIC LAYOUT. G. Competitive exposure
# =====================================================================================================
message("G: trade, shipments, BEA gross output")
g1_specs <- S$G1$series
tr_codes <- unique(vapply(g1_specs, function(s) s$trade, character(1)))
tn <- read_obs("census_trade_naics", indicators = c("trade_naics.imports_consumption", "trade_naics.exports_total"),
               codes = tr_codes, extra = quote(counterpart_geo_id == "WLD"))
tn[, year := as.integer(period)]
asm <- read_obs("census_asm", indicators = "census_asm.shipments", extra = quote(geo_id == "USA"),
                codes = unique(u(lapply(g1_specs, function(s) s$asm))))
asm[, year := as.integer(period)]
asm[, vnum := as.integer(gsub("[^0-9]", "", classification_version))]
asm <- asm[vnum <= year][order(classification_code, year, -vnum)][, .SD[1], by = .(classification_code, year)]
ecn <- read_obs("census_ecn", indicators = "census_ecn.shipments", extra = quote(geo_id == "USA"),
                codes = unique(u(lapply(g1_specs, function(s) s$ecn))))
ecn[, year := as.integer(period)]
ecn <- unique(ecn, by = c("classification_code", "year"))
bgo <- read_obs("bea_underlying_gdp_by_industry", indicators = "bea_ugdp.gross_output_detail",
                codes = unique(u(lapply(g1_specs, function(s) s$bea))))
bgo[, year := as.integer(period)]
bgo_df <- as.data.frame(bgo[, .(code = classification_code, year, value)])
g1 <- rbindlist(lapply(g1_specs, function(s) {
  yrs <- as.integer(s$years)
  tr <- merge(tn[classification_code == s$trade & indicator_id == "trade_naics.imports_consumption" & year >= yrs[1] & year <= yrs[2],
                 .(year, imports = value, trade_version = classification_version)],
              tn[classification_code == s$trade & indicator_id == "trade_naics.exports_total" & year >= yrs[1] & year <= yrs[2],
                 .(year, exports = value)], by = "year", all = TRUE)
  tr[, trade_code := s$trade]
  dens <- list()
  if (length(s$asm)) dens[["Census ASM shipments"]] <- asm[classification_code == s$asm,
       .(year, shipments = value * 1e3, shipments_version = classification_version, shipments_indicator = "census_asm.shipments",
         shipments_source = "census_asm", shipments_code = classification_code)]
  if (length(s$ecn)) dens[["Census Economic Census shipments"]] <- ecn[classification_code %in% u(s$ecn),
       .(year, shipments = value * 1e3, shipments_version = classification_version, shipments_indicator = "census_ecn.shipments",
         shipments_source = "census_ecn", shipments_code = classification_code)]
  if (length(s$bea)) {
    b <- as.data.table(cs_diag_industry_complete_sum(bgo_df, u(s$bea)))
    dens[["BEA gross output (detail)"]] <- b[, .(year, shipments = value * 1e9, shipments_version = "BEA_IO detail, 2017 NAICS basis",
         shipments_indicator = "bea_ugdp.gross_output_detail", shipments_source = "bea_underlying_gdp_by_industry",
         shipments_code = paste(u(s$bea), collapse = "+"))]
  }
  rbindlist(lapply(names(dens), function(nm) {
    m <- merge(tr, dens[[nm]], by = "year")
    if (!nrow(m)) return(NULL)
    m[, `:=`(naics_code = s$id, series_label = s$lab, denominator_source = nm)]
    out <- as.data.table(cs_diag_industry_import_pen(as.data.frame(m)))
    if (!is.null(s$note)) out[, mismatch_note := paste0(mismatch_note, "; ", s$note)]
    out
  }))
}), fill = TRUE)
g1[, `:=`(trade_source = "census_trade_naics", imports_indicator = "trade_naics.imports_consumption",
          exports_indicator = "trade_naics.exports_total", unit = "USD (current)")]
setcolorder(g1, c("naics_code", "series_label", "year", "denominator_source", "shipments", "imports", "exports",
                  "apparent_consumption", "import_penetration", "flag", "version_mismatch", "mismatch_note"))
write_tab(g1[order(naics_code, denominator_source, year)], file.path(dir_g, "G1_import_penetration.csv"))
g1_plot <- u(S$G1$plot_ids)
pd <- g1[naics_code %in% g1_plot & !is.na(import_penetration)]
pd[, series_label := factor(series_label, levels = unique(g1$series_label[match(g1_plot, g1$naics_code)]))]
p <- ggplot(pd, aes(year, 100 * import_penetration, colour = denominator_source, shape = denominator_source)) +
  geom_line(data = pd[denominator_source != "Census Economic Census shipments"], linewidth = 0.7) + geom_point(size = 1.8) +
  facet_wrap(~series_label, nrow = 2, labeller = label_wrap_gen(34)) +
  scale_colour_manual(values = c("Census ASM shipments" = "#1b6ca8", "Census Economic Census shipments" = "black",
                                 "BEA gross output (detail)" = "#d95f02"), name = "Domestic output measure:") +
  scale_shape_manual(values = c("Census ASM shipments" = 16, "Census Economic Census shipments" = 17,
                                "BEA gross output (detail)" = 15), name = "Domestic output measure:") +
  labs(title = S$G1$title, subtitle = S$G1$subtitle, x = NULL, y = "Import penetration, %",
       caption = cap("Sources: Census international trade by NAICS (trade_naics.imports_consumption, trade_naics.exports_total; world total); ",
                     "Census ASM and Economic Census shipments; BEA underlying GDP by industry (bea_ugdp.gross_output_detail; sums of BEA_IO lines in G1 CSV). ",
                     "Import penetration is one indicator of competitive pressure, not the full measure.")) + th
save_png(add_events(p, 2013, 2025, comb(ev_us[ev_us$year >= 2013 & ev_us$event_id %in% u(S$events$trade_ids), ])) +
           labs(caption = paste(p$labels$caption, ev_caption, sep = "\n")),
         file.path(dir_g, "G1_import_penetration.png"), width = 12, height = 7)

# --- G2 partner shares by product group (basket concordance) -------------------------------------------------------
basket <- fread(cs_path(cfg, "concordances", S$G2$basket_file), colClasses = "character")
basket <- basket[!product_group %in% u(S$G2$exclude_groups)]
gmap <- cs_diag_industry_hs_group_map(as.data.frame(basket))
glab <- nv(S$G2$group_labels)
gshared <- nv(S$G2$shared_use)
partners <- u(S$G2$partners)
th6 <- read_obs("census_trade_hs", indicators = "trade_hs.imports_general", codes = names(gmap),
                extra = quote(counterpart_geo_id %in% c(partners, "WLD")))
th6[, year := as.integer(period)]
miss_hs <- setdiff(names(gmap), unique(th6$classification_code))
if (length(miss_hs)) message("G2: no Census HS6 rows for ", paste(miss_hs, collapse = ", "))
th6[, group := gmap[classification_code]]
g2_agg <- th6[!is.na(value), .(value = sum(value), hs_codes = paste(sort(unique(classification_code)), collapse = " "),
                               hs_version = paste(sort(unique(classification_version)), collapse = "|")), by = .(group, year, partner = counterpart_geo_id)]
g2 <- as.data.table(cs_diag_industry_partner_shares(as.data.frame(g2_agg[, .(group, year, partner, value)]),
                                                    partners = partners, overlapping = u(S$G2$overlapping)))
g2 <- merge(g2, unique(g2_agg[partner == "WLD", .(group, year, hs_codes, hs_version)]), by = c("group", "year"), all.x = TRUE)
mq <- basket[, .(mapping_quality = paste(sort(unique(mapping_quality)), collapse = "|")), by = .(group = product_group)]
g2 <- merge(g2, mq, by = "group", all.x = TRUE)
g2[, `:=`(group_label = fifelse(is.na(glab[group]), group, glab[group]),
          shared_use = fifelse(is.na(gshared[group]), "", gshared[group]),
          source_id = "census_trade_hs", indicator_id = "trade_hs.imports_general", classification_system = "HS",
          unit = "USD (current); share 0-1",
          note = fifelse(partner == "EU27", "EU27 includes DEU (overlapping; excluded from 'Other' residual); Census EU aggregate includes GBR before 2020",
                         fifelse(recorded, "", "no recorded trade (API omits zero cells)")))]
write_tab(g2[order(group, partner, year)], file.path(dir_g, "G2_partner_import_shares.csv"))
pcol <- nv(S$G2$partner_colours)
g2[, partner_lab := fifelse(partner == "EU27", "EU27 (incl. DEU)", partner)]
pc2 <- setNames(pcol, fifelse(names(pcol) == "EU27", "EU27 (incl. DEU)", names(pcol)))
pd <- g2[total > 0]
pd[, panel := fifelse(nzchar(shared_use), paste0(group_label, "\u00a0*"), group_label)]
p <- ggplot(pd, aes(year, 100 * share, colour = partner_lab, linetype = partner == "EU27")) +
  geom_line(linewidth = 0.6) + facet_wrap(~panel, ncol = 4, labeller = label_wrap_gen(38)) +
  scale_colour_manual(values = pc2, name = NULL) +
  scale_linetype_manual(values = c(`FALSE` = "solid", `TRUE` = "22"), guide = "none") + guides(colour = guide_legend(nrow = 1)) +
  labs(title = S$G2$title, subtitle = S$G2$subtitle, x = NULL, y = "Share of US imports, %",
       caption = cap_hs("Source: Census international trade by HS6 (trade_hs.imports_general; HS2012 2013-16, HS2017 2017-21, HS2022 2022+); ",
                     "groups from data/capability_space/concordances/", S$G2$basket_file, ". Country of origin, not owner nationality. ",
                     "* = HS codes shared with non-grid uses (", paste(sprintf("%s: %s", glab[names(gshared)], gshared), collapse = "; "), ").")) + th
save_png(add_events(p, 2013, 2025, comb(ev_us[ev_us$year >= 2013 & ev_us$event_id %in% u(S$events$trade_ids), ])) +
           labs(caption = paste(p$labels$caption, ev_caption, sep = "\n")),
         file.path(dir_g, "G2_partner_import_shares.png"), width = 13, height = 11)

# --- G3 Atlas world export shares and RCA ---------------------------------------------------------------------------
ctry <- u(S$G3$countries)
at <- read_obs("atlas_hs92", indicators = c("atlas_hs92.basket_world_export_share", "atlas_hs92.basket_rca"),
               extra = quote(geo_id %in% ctry))
at <- at[grepl(S$G3$basket_regex, classification_code)]
at[, year := as.integer(period)]
at[, basket := sub(paste0("^", S$G3$basket_prefix), "", classification_code)]
at <- at[!basket %in% u(S$G2$exclude_groups)]
at[, basket_label := fifelse(is.na(glab[basket]), basket, glab[basket])]
write_tab(at[, .(geo_id, indicator_id, classification_system, classification_version, classification_code, basket, basket_label, year, value,
                 unit, status, quality_flag, source_id)][order(indicator_id, basket, geo_id, year)],
          file.path(dir_g, "G3_atlas_export_share_rca.csv"))
ccol <- nv(S$G3$country_colours)
for (ind in c("atlas_hs92.basket_world_export_share", "atlas_hs92.basket_rca")) {
  d <- at[indicator_id == ind]
  isrca <- grepl("rca", ind)
  p <- ggplot(d, aes(year, if (isrca) value else 100 * value, colour = geo_id)) +
    { if (isrca) geom_hline(yintercept = 1, colour = "grey60") } + geom_line(linewidth = 0.6) +
    facet_wrap(~basket_label, scales = "free_y", ncol = 4, labeller = label_wrap_gen(38)) +
    scale_colour_manual(values = ccol, name = NULL) + guides(colour = guide_legend(nrow = 1)) +
    labs(title = if (isrca) S$G3$title_rca else S$G3$title_share,
         subtitle = if (isrca) "Balassa RCA = country's group share of its exports / world group share of world exports (1 = world average)" else
                      "Share of world exports of the product group, %",
         x = NULL, y = if (isrca) "RCA (Balassa index)" else "World export share, %",
         caption = cap_hs("Source: Harvard Growth Lab Atlas, HS1992 (", ind, "); groups from data/capability_space/concordances/", S$G2$basket_file,
                       " via its hs92_code column (several HS2012+ codes map n:1 onto one HS92 code). ", S$G3$caveat)) + th + theme(plot.margin = margin(5.5, 16, 5.5, 5.5))
  p <- add_events(p, 1995, 2024, comb(ev_us[ev_us$event_id %in% u(S$events$atlas_ids), ]))
  save_png(p + labs(caption = paste(p$labels$caption, ev_caption, sep = "\n")),
           file.path(dir_g, if (isrca) "G3b_atlas_rca.png" else "G3a_atlas_world_export_share.png"), width = 13, height = 11)
}

# --- G4 lead times and prices -------------------------------------------------------------------------------------
# (a) BLS producer prices (monthly, rebased so the base-year mean = 100; each FRED series keeps its own base)
ppi_ids <- vapply(S$G4$ppi_series, function(s) s$id, character(1))
ppi_lab <- setNames(vapply(S$G4$ppi_series, function(s) s$label, character(1)), ppi_ids)
ppi_panel <- setNames(vapply(S$G4$ppi_series, function(s) s$panel, character(1)), ppi_ids)
ppi <- read_obs("bls_ppi_via_fred", more_cols = "source_series_id")[source_series_id %in% ppi_ids]
miss_ppi <- setdiff(ppi_ids, unique(ppi$source_series_id))
if (length(miss_ppi)) message("G4: PPI series missing: ", paste(miss_ppi, collapse = ", "))
ppi_base <- as.integer(S$G4$ppi_base_year)
g4a <- as.data.table(cs_diag_industry_rebase_monthly(as.data.frame(ppi[, .(series = source_series_id, period, value)]), ppi_base))
g4a <- merge(g4a, ppi[, .(series = source_series_id, period, indicator_id, classification_system, classification_code, unit, status, source_id)],
             by = c("series", "period"))
g4a[, `:=`(label = ppi_lab[series], panel = ppi_panel[series])]
write_tab(g4a[order(series, period), .(series_id = series, label, indicator_id, classification_system, classification_code, period, value,
                                       index_base_year_mean_100 = index, base_year, unit, status, source_id)],
          file.path(dir_g, "G4a_ppi_monthly.csv"))
ann <- as.data.table(cs_diag_industry_annual_mean(as.data.frame(ppi[, .(series = source_series_id, period, value)]), by = "series"))
chg <- rbindlist(lapply(S$G4$ppi_change_windows, function(w) {
  w <- as.integer(w)
  a <- ann[year == w[1] & complete_year == TRUE, .(series, v0 = value)]
  b <- ann[year == w[2] & complete_year == TRUE, .(series, v1 = value)]
  m <- merge(a, b, by = "series")
  m[, .(series, label = ppi_lab[series], start_year = w[1], end_year = w[2], pct_change = 100 * (v1 / v0 - 1),
        measure = "annual mean of monthly index, complete years only", source_id = "bls_ppi_via_fred")]
}))
write_tab(chg, file.path(dir_g, "G4a_ppi_changes.csv"))
pd <- g4a[!is.na(index) & as.integer(substr(period, 1, 4)) >= as.integer(S$G4$ppi_plot_from)]
pd[, date := as.Date(paste0(period, "-01"))]
p <- ggplot(pd, aes(date, index, colour = label)) + geom_hline(yintercept = 100, colour = "grey70") +
  geom_line(linewidth = 0.6) + facet_wrap(~panel, ncol = 2) +
  scale_colour_manual(values = line_cols, name = NULL) + guides(colour = guide_legend(ncol = 2)) +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
  labs(title = S$G4$title_ppi, subtitle = paste0(sprintf("Monthly producer price indexes rebased to %d average = 100 (series keep different BLS base periods).", ppi_base), S$G4$ppi_note),
       x = NULL, y = sprintf("Index, %d = 100", ppi_base),
       caption = cap("Source: BLS producer price indexes via FRED (bls_ppi_via_fred; series ids in G4a_ppi_monthly.csv). ",
                     "BLS publishes no electrical-steel PPI: cold-rolled sheet and strip (WPU101707) is a proxy. ",
                     "Price indexes of US producers' output, not import prices or contract prices quoted to utilities.")) + th
pe <- ev_us[ev_us$year >= as.integer(S$G4$ppi_plot_from), ]
if (nrow(pe)) {
  pe$date <- as.Date(paste0(substr(pe$start_date, 1, 7), "-01"))
  p <- p + geom_vline(data = pe, aes(xintercept = date), linetype = "dotted", colour = "grey45", linewidth = 0.4) +
    geom_text(data = pe, aes(x = date, y = Inf, label = short), angle = 90, hjust = 1.05, vjust = -0.3, size = 2.2,
              colour = "grey35", inherit.aes = FALSE)
}
save_png(p + labs(caption = paste(p$labels$caption, ev_caption, sep = "\n")), file.path(dir_g, "G4a_ppi_prices.png"),
         int_x = FALSE, width = 12, height = 7)

# (b) curated lead times (public sources only; see the curated CSV for page references)
ltc <- fread(cs_path(cfg, "curated", S$G4$curated_file), colClasses = "character")
ltc[, `:=`(value = num(value), value_weeks = num(value_weeks), year = as.integer(substr(period, 1, 4)))]
ltc[, panel := NA_character_]
for (r in S$G4$lead_time_panels) ltc[is.na(panel) & grepl(r$regex, equipment), panel := r$panel]
write_tab(ltc, file.path(dir_g, "G4b_lead_times_prices_curated.csv"))
ltw <- ltc[indicator_id %in% c("gridlt.lead_time", "gridlt.manufacturing_time") & !is.na(value_weeks)]
stat_lab <- c(average = "average", upper_bound = "upper bound", implied = "implied (derived)", point = "single value", range = "range")
ltw[, is_range := statistic %in% c("range_low", "range_high")]
ltw[, item := paste0(sub(" \\((average, )?Wood Mackenzie[^)]*\\)", "", equipment), fifelse(indicator_id == "gridlt.manufacturing_time", " [factory time only]", ""), ", ",
                     fifelse(grepl("Q[1-4]$", period_note), period_note, as.character(year)))]
g4b <- ltw[, .(lo = min(value_weeks), hi = max(value_weeks), stat = if (is_range[1]) "range" else statistic[1]),
           by = .(panel, item, source_publisher, year, period_note = fifelse(is_range, "", period_note), indicator_id)]
g4b <- g4b[order(panel, -year, item)]
g4b[, row_lab := paste0(item, " - ", source_publisher)]
g4b[, row_lab := factor(row_lab, levels = rev(unique(row_lab)))]
g4b[, `:=`(stat = factor(stat_lab[stat], levels = stat_lab),
           txt = fifelse(lo == hi, sprintf("%.0f", hi), sprintf("%.0f-%.0f", lo, hi)))]
p <- ggplot(g4b, aes(y = row_lab, colour = stat)) +
  geom_segment(aes(x = lo, xend = hi, yend = row_lab), linewidth = 2.4, alpha = 0.7, show.legend = FALSE) +
  geom_point(data = g4b[lo == hi], aes(x = hi, shape = stat), size = 2.8) +
  geom_point(data = g4b[lo != hi], aes(x = hi, shape = stat), size = 2.8) +
  geom_point(data = g4b[lo != hi], aes(x = lo, shape = stat), size = 2.8) +
  geom_text(aes(x = hi, label = txt), nudge_x = 3, hjust = 0, size = 2.9, colour = "grey20") +
  facet_grid(panel ~ ., scales = "free_y", space = "free_y", labeller = label_wrap_gen(22)) +
  scale_colour_manual(values = setNames(c("#1b6ca8", "#d95f02", "grey45", "#7570b3", "#1b9e77"), stat_lab), name = NULL) +
  scale_shape_manual(values = setNames(c(16, 17, 1, 15, 18), stat_lab), name = NULL) +
  scale_x_continuous(expand = expansion(mult = c(0.01, 0.12))) + expand_limits(x = 0) +
  labs(title = S$G4$title_lead_times, subtitle = S$G4$subtitle_lead_times, x = "Weeks", y = NULL,
       caption = paste0("Source: data/capability_space/curated/", S$G4$curated_file, " (page references per row). Years are the year each ",
                     "statement refers to. Definitions (order to delivery vs factory time), equipment classes and samples differ: not one consistent ",
                     "series.\nMonths and years converted to weeks (derived). ", S$G4$lead_time_caveat)) + th +
  theme(strip.text.y = element_text(angle = 0, hjust = 0), plot.title.position = "plot", plot.caption.position = "plot")
save_png(p, file.path(dir_g, "G4b_lead_times.png"), int_x = FALSE, width = 13, height = 7.5)

# (c) curated price statements next to PPI changes
pc <- ltc[indicator_id == "gridpr.price_change_pct"]
cmp <- rbind(
  pc[, .(item = paste0(equipment, fifelse(statistic == "upper_bound", ", up to", ""), " (", period_note, ")"), pct_change = value,
         source = paste0("Curated: ", source_publisher), kind = "curated statement")],
  chg[, .(item = paste0(label, " (", start_year, "-", end_year, ")"), pct_change, source = "BLS PPI (annual means)", kind = "BLS PPI")])
write_tab(cmp, file.path(dir_g, "G4c_price_change_comparison.csv"))
cmp[, item := factor(item, levels = rev(unique(item)))]
p <- ggplot(cmp, aes(pct_change, item, fill = kind)) + geom_col(width = 0.7) +
  geom_text(aes(label = sprintf("%+.0f%%", pct_change), hjust = ifelse(pct_change < 0, 1.15, -0.15)), size = 2.8) +
  scale_fill_manual(values = c("curated statement" = "#d95f02", "BLS PPI" = "#1b6ca8"), name = NULL) +
  scale_x_continuous(expand = expansion(mult = c(0.1, 0.12))) +
  labs(title = S$G4$title_prices, subtitle = "Percent change over the stated window. Curated figures are survey or press statements; PPI = US producers' output prices.",
       x = "Percent change", y = NULL,
       caption = cap("Sources: curated rows GPR003-GPR009 in ", S$G4$curated_file, "; BLS PPI via FRED (G4a_ppi_changes.csv). Windows differ; ",
                     "NREL's 4-9x distribution-transformer multiple (GPR001-002) is a unit-price multiple and is only in G4b_lead_times_prices_curated.csv.")) + th +
  theme(plot.title.position = "plot", plot.caption.position = "plot")
save_png(p, file.path(dir_g, "G4c_price_change_comparison.png"), int_x = FALSE, width = 11, height = 7)

# --- G5 foreign-owned affiliates (BEA AMNE; totals only for these industries) ------------------------------------
am <- read_obs("bea_amne_inward", indicators = u(S$G5$amne_indicators), codes = u(S$G5$amne_codes))
am[, year := as.integer(period)]
am <- am[counterpart_geo_id == ""]
am <- unique(am, by = c("indicator_id", "classification_code", "year"))
den_ces <- ces[indicator_id == "bls_ces.all_employees_annual_avg" & classification_code %in% u(S$G5$amne_codes),
               .(classification_code, year, ces = value)]
den_bls <- bls[indicator_id == "bls_ip.employment" & classification_code %in% u(S$G5$amne_codes),
               .(classification_code, year, bls_emp = value)]
g5 <- merge(merge(am[indicator_id == "amne_in.employment", .(classification_code, year, employment_mousa = value, status)],
                  den_ces, by = c("classification_code", "year"), all.x = TRUE), den_bls, by = c("classification_code", "year"), all.x = TRUE)
g5[, `:=`(industry = lab_ind(classification_code), share_of_ces_jobs = employment_mousa / ces, share_of_bls_employment = employment_mousa / bls_emp,
          numerator = "amne_in.employment (BEA AMNE, majority-owned US affiliates of foreign MNEs, all countries, industry of affiliate; year-end headcount)",
          denominator_ces = "bls_ces.all_employees_annual_avg (annual average jobs, establishment industry)",
          denominator_bls = "bls_ip.employment (BLS productivity program employment)",
          note = "AMNE classifies each affiliate by its main industry and counts year-end employees; denominators are establishment-based: shares are indicative. Withheld (D) years are NA.",
          unit = "thousand persons; shares 0-1")]
write_tab(g5[order(classification_code, year)], file.path(dir_g, "G5_foreign_owned_employment_share.csv"))
write_tab(am[, .(indicator_id, classification_code, industry = lab_ind(classification_code), year, value, unit, status, source_id)][order(indicator_id, classification_code, year)],
          file.path(dir_g, "G5_amne_affiliate_series.csv"))
pd <- melt(g5, id.vars = c("year", "industry"), measure.vars = c("share_of_ces_jobs", "share_of_bls_employment"), variable.name = "denominator")
pd[, denominator := fifelse(denominator == "share_of_ces_jobs", "Share of BLS CES jobs", "Share of BLS productivity-program employment")]
p <- ggplot(pd, aes(year, 100 * value, colour = industry, linetype = denominator)) + geom_line(linewidth = 0.7, na.rm = TRUE) +
  geom_point(size = 1.3, na.rm = TRUE) + scale_colour_manual(values = ind_cols, name = NULL) +
  scale_linetype_manual(values = c("Share of BLS CES jobs" = "solid", "Share of BLS productivity-program employment" = "22"), name = NULL) +
  guides(colour = guide_legend(nrow = 1), linetype = guide_legend(nrow = 1)) +
  labs(title = S$G5$title, subtitle = S$G5$subtitle, x = NULL, y = "% of industry employment",
       caption = cap("Sources: BEA AMNE inward (amne_in.employment, all UBO countries; by-country rows are not published for these industries); ",
                     "BLS CES; BLS productivity via FRED. Numerator = year-end headcount by affiliate's main industry; ratios are indicative.")) + th
p <- add_events(p + theme(legend.box = "vertical"), 2007, 2024, comb(ev_us[ev_us$year >= 2007, ]))
save_png(p + labs(caption = paste(p$labels$caption, ev_caption, sep = "\n")), file.path(dir_g, "G5_foreign_owned_employment.png"))

# --- G6 context timeline --------------------------------------------------------------------------------------------
pat <- fread(cs_path(cfg, "normalized", "uspto_patentsview", "counts_domain_grant_year.csv.gz"))
pat <- pat[code %in% u(S$G6$patent_domains)]
pat_w <- pat[, .(world_frac = sum(frac), usa_frac = sum(frac[country == "USA"]), usa_whole = sum(whole[country == "USA"])), by = .(code, year)]
pat_w[, usa_share := usa_frac / world_frac]
dom_lab <- nv(S$G6$domain_labels)
g6 <- rbind(
  bls[classification_code %in% u(S$G6$lp_codes) & indicator_id == "bls_ip.labor_productivity",
      .(panel = "a. BLS labor productivity, index 2017=100", series = lab_ind(classification_code), year, value,
        source_id, indicator_id, classification_code, unit)],
  pat_w[, .(panel = "b. US-inventor share of US patent grants in domain, %", series = dom_lab[code], year, value = 100 * usa_share,
            source_id = "uspto_patentsview", indicator_id = "uspto_pv.grants_frac (normalized counts_domain_grant_year: USA frac / all-country frac)",
            classification_code = code, unit = "percent")],
  g1[naics_code %in% u(S$G6$pen_codes) & denominator_source == "BEA gross output (detail)",
     .(panel = "c. Import penetration (BEA gross output denominator), %", series = series_label, year, value = 100 * import_penetration,
       source_id = "census_trade_naics; bea_underlying_gdp_by_industry", indicator_id = "trade_naics.imports_consumption/(bea_ugdp.gross_output_detail-exports+imports)",
       classification_code = naics_code, unit = "percent")])
write_tab(g6, file.path(dir_g, "G6_context_timeline.csv"))
write_tab(pat_w[, .(domain = code, grant_year = year, world_grants_frac = world_frac, usa_inventor_grants_frac = usa_frac,
                    usa_inventor_grants_whole = usa_whole, usa_share, source_id = "uspto_patentsview")], file.path(dir_g, "G6_patents_us_share.csv"))
p <- ggplot(g6[year >= 1976 & year <= 2025], aes(year, value, colour = series)) + geom_line(linewidth = 0.7) +
  facet_wrap(~panel, ncol = 1, scales = "free_y") + scale_colour_manual(values = line_cols, name = NULL) +
  guides(colour = guide_legend(nrow = 3)) +
  labs(title = S$G6$title, x = NULL, y = NULL,
       caption = cap("Sources: BLS bls_ip.labor_productivity; USPTO PatentsView grants by inventor country (fractional; grid domains = GRD- rows of ",
                     "data/capability_space/concordances/patents_cpc_scope.csv); G1 import penetration (BEA denominator). Patents are US grants only, ",
                     "by inventor location. Series are not on a common scale.")) + th
p <- add_events(p, 1976, 2025, comb(ev_us))
save_png(p + labs(caption = paste(p$labels$caption, ev_caption, sep = "\n")), file.path(dir_g, "G6_context_timeline.png"), height = 7.5)
write_tab(ev_us, file.path(dir_g, "G_events_marked.csv"))
write_tab(ev_us, file.path(dir_a, "A_events_marked.csv"))

# Key numbers for the results note ----------------------------------------------------------------------------------
message("done; key numbers follow")
print(dec[, .(series, period, start_year, end_year, output_pct_per_year, lp_pct_per_year, hours_pct_per_year)])
print(lt_dec[, .(classification_code, period, lp_pct_per_year, tfp_pct_per_year)])
print(g1[year %in% c(2013, 2017, 2021, 2022, 2024, 2025), .(naics_code, year, denominator_source, ip = round(import_penetration, 3), flag)], nrows = 300)
print(g2[year %in% c(2017, 2024) & partner %in% c("CHN", "MEX", "KOR", "CAN"), .(group, year, partner, share = round(share, 3))][order(group, partner, year)], nrows = 300)
print(at[geo_id == "USA" & year %in% c(1995, 2024), .(basket, indicator_id, year, value = round(value, 3))][order(basket, indicator_id, year)], nrows = 100)
print(chg)
print(g5[, .(classification_code, year, employment_mousa, share_of_ces_jobs = round(share_of_ces_jobs, 3))])
print(pat_w[year %in% c(2000, 2010, 2024), .(code, year, usa_share = round(usa_share, 3))])
print(a7[measure == "shipments" & year %in% c(2002, 2012, 2017, 2021, 2022), .(classification_code, source_id, year, value)][order(classification_code, year)], nrows = 100)

} else stop("Unknown layout in industry spec: ", S$layout)
