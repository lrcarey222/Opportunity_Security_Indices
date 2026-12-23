# Industrial Capability Space diagnostics A (US automotive industrial transformation) and G (historical
# competitive exposure). Reads schema observations, writes CSV tables, PNG figures and README.md files to
# outputs/capability_space/diagnostics/{A_industrial_transformation,G_competitive_exposure}/.
# Descriptive and exploratory only. Run: Rscript scripts/capability_space/diag_industry.R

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

dir_a <- cs_path(cfg, "diagnostics", "A_industrial_transformation")
dir_g <- cs_path(cfg, "diagnostics", "G_competitive_exposure")
for (d in c(dir_a, dir_g)) dir.create(d, recursive = TRUE, showWarnings = FALSE)

num <- cs_diag_industry_num
cols <- c("indicator_id", "geo_id", "geo_level", "classification_system", "classification_version",
          "classification_code", "counterpart_geo_id", "period", "period_type", "value", "unit", "status",
          "quality_flag", "source_id")
read_obs <- function(src, indicators = NULL, codes = NULL, extra = NULL) {
  x <- fread(cs_path(cfg, "observations", paste0(src, ".csv.gz")), select = cols, colClasses = "character",
             showProgress = FALSE)
  if (!is.null(indicators)) x <- x[indicator_id %in% indicators]
  if (!is.null(codes)) x <- x[classification_code %in% codes]
  if (!is.null(extra)) x <- x[eval(extra)]
  x[, value := num(value)]
  x[is.na(counterpart_geo_id), counterpart_geo_id := ""]
  x[]
}
int_breaks <- function(lims) { b <- scales::breaks_pretty(7)(lims); b[abs(b - round(b)) < 1e-9] }
save_png <- function(p, path, int_x = TRUE) {
  cap <- p$labels$caption
  if (!is.null(cap)) p$labels$caption <- paste(unlist(lapply(strsplit(cap, "\n")[[1]], function(l)
    strwrap(l, width = 185))), collapse = "\n")
  if (int_x) p <- p + scale_x_continuous(breaks = int_breaks, labels = function(x) sprintf("%d", as.integer(round(x))))
  ggsave(path, p, width = 10, height = 6, dpi = 150, bg = "white")
}
write_tab <- function(x, path) fwrite(as.data.table(x), path)
th <- theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold"), plot.caption = element_text(hjust = 0, size = 8, colour = "grey30"),
        legend.position = "bottom", panel.grid.minor = element_blank(), strip.text = element_text(face = "bold"))

# Events (table if present, else yml) -----------------------------------------------------------------
ev_tab <- cs_path(cfg, "tables", "events.csv")
if (file.exists(ev_tab)) {
  ev_raw <- fread(ev_tab)
  events <- cs_diag_industry_event_table(lapply(seq_len(nrow(ev_raw)), function(i) as.list(ev_raw[i])))
} else {
  ev_files <- list.files(cs_path(cfg, "events"), pattern = "\\.yml$", full.names = TRUE)
  events <- cs_diag_industry_event_table(lapply(ev_files, yaml::read_yaml))
}
us_events <- c("EVT-USA-JPN-IMP-1974", "EVT-USA-JPN-VER-1981", "EVT-USA-JPN-FDI-1982", "EVT-USA-KOR-ENT-1986",
               "EVT-USA-MEX-NAFTA-1994", "EVT-CHN-WTO-2001", "EVT-USA-KOR-FDI-2005", "EVT-CHN-NEV-2009",
               "EVT-USA-CHN-301-2018", "EVT-USA-MEX-USMCA-2020", "EVT-USA-IRA-2022", "EVT-USA-CHN-301-2024")
ev_us <- events[events$event_id %in% us_events, ]
ev_caption <- "Dotted lines: episodes marked for reference (data/capability_space/events); no causal interpretation."
add_events <- function(p, xmin, xmax, ev = ev_us) {
  e <- ev[ev$year >= xmin & ev$year <= xmax, ]
  if (!nrow(e)) return(p)
  p + geom_vline(data = e, aes(xintercept = year), linetype = "dotted", colour = "grey45", linewidth = 0.4) +
    geom_text(data = e, aes(x = year, y = Inf, label = short), angle = 90, hjust = 1.05, vjust = -0.3,
              size = 2.3, colour = "grey35", inherit.aes = FALSE)
}

ind_cols <- c("3361 Motor vehicles" = "#1b6ca8", "3362 Bodies & trailers" = "#8c6d31",
              "3363 Parts" = "#d95f02", "31-33 Manufacturing" = "grey35")

# =====================================================================================================
# A. US automotive industrial transformation
# =====================================================================================================
message("A: reading BLS IP, CES, FRB, BEA")
bls_codes <- c("3361", "3362", "3363", "336", "3364", "3353", "3344", "33631", "33632", "33635", "33621")
bls <- read_obs("bls_ip_via_fred", codes = bls_codes,
                indicators = paste0("bls_ip.", c("labor_productivity", "tfp", "real_output_index", "sectoral_output",
                                                 "hours", "hours_index", "employment", "employment_index",
                                                 "capital_productivity", "capital_input_index",
                                                 "combined_inputs_index", "intermediate_inputs_index")))
bls[, year := as.integer(period)]
ces <- read_obs("bls_ces", codes = c("31-33", "3361", "3362", "3363", "3361-3363"),
                indicators = c("bls_ces.all_employees_annual_avg", "bls_ces.production_employees_annual_avg",
                               "bls_ces.avg_weekly_hours_production_annual_avg"))
ces[, year := as.integer(period)]
frb <- read_obs("frb_g17_via_fred",
                indicators = c("frb_g17.ip_index_sa", "frb_g17.capacity_utilization", "frb_g17.assemblies_autos",
                               "frb_g17.assemblies_light_trucks", "frb_g17.assemblies_trucks",
                               "frb_g17.assemblies_heavy_medium_trucks", "frb_g17.assemblies_total_sa"),
                codes = c("31-33", "3361", "3362", "3363", "3361-3363", "33611", "336111", "336112", "336120"))

# CES-derived manufacturing hours: production employees x average weekly hours x 52 (million hours).
ces_w <- dcast(ces, classification_code + year ~ indicator_id, value.var = "value")
setnames(ces_w, c("bls_ces.all_employees_annual_avg", "bls_ces.production_employees_annual_avg",
                  "bls_ces.avg_weekly_hours_production_annual_avg"), c("emp_all", "emp_prod", "wkhrs_prod"),
         skip_absent = TRUE)
ces_w[, prod_hours_mn := emp_prod * wkhrs_prod * 52 / 1000]
frb_ip_ann <- as.data.table(cs_diag_industry_annual_mean(
  as.data.frame(frb[indicator_id == "frb_g17.ip_index_sa"]), by = c("indicator_id", "classification_code")))

# --- (1) indexed lines ---------------------------------------------------------------------------------
lab_ind <- function(code) c("3361" = "3361 Motor vehicles", "3362" = "3362 Bodies & trailers", "3363" = "3363 Parts",
                            "31-33" = "31-33 Manufacturing")[code]
meas_map <- c("bls_ip.employment" = "Employment", "bls_ip.hours" = "Hours worked",
              "bls_ip.real_output_index" = "Real output", "bls_ip.labor_productivity" = "Labor productivity",
              "bls_ip.tfp" = "Total factor productivity")
a1_bls <- bls[classification_code %in% c("3361", "3362", "3363") & indicator_id %in% names(meas_map),
              .(series_source = "BLS productivity (bls_ip_via_fred)", indicator_id, classification_system,
                classification_version, classification_code, measure = meas_map[indicator_id], year, value, unit)]
mfg <- rbind(
  ces_w[classification_code == "31-33" & !is.na(emp_all),
        .(series_source = "BLS CES (bls_ces)", indicator_id = "bls_ces.all_employees_annual_avg",
          classification_system = "NAICS", classification_version = "2022", classification_code, measure = "Employment",
          year, value = emp_all, unit = "thousand persons")],
  ces_w[classification_code == "31-33" & !is.na(prod_hours_mn),
        .(series_source = "Derived from BLS CES: production employees x avg weekly hours x 52 (production workers only)",
          indicator_id = "bls_ces.production_employees_annual_avg*bls_ces.avg_weekly_hours_production_annual_avg*52",
          classification_system = "NAICS", classification_version = "2022", classification_code, measure = "Hours worked",
          year, value = prod_hours_mn, unit = "million hours (derived)")],
  frb_ip_ann[classification_code == "31-33" & complete_year == TRUE,
             .(series_source = "FRB G.17 industrial production, annual mean of monthly SA index",
               indicator_id = "frb_g17.ip_index_sa", classification_system = "NAICS", classification_version = "2017",
               classification_code, measure = "Real output", year, value, unit = "index 2022=100")])
mfg_lp <- merge(mfg[measure == "Real output", .(year, out = value)], mfg[measure == "Hours worked", .(year, hrs = value)],
                by = "year")
mfg <- rbind(mfg, mfg_lp[, .(series_source = "Derived: FRB IP 31-33 / CES production-worker hours (mixed sources; not a BLS productivity measure)",
                              indicator_id = "frb_g17.ip_index_sa/derived_ces_hours", classification_system = "NAICS",
                              classification_version = "2017/2022", classification_code = "31-33",
                              measure = "Labor productivity", year, value = out / hrs, unit = "ratio (derived)")])
a1 <- rbind(a1_bls, mfg)
a1[, series := paste(classification_code, measure, series_source, sep = " | ")]
a1_idx <- rbindlist(lapply(c(1997L, 2017L), function(b)
  as.data.table(cs_diag_industry_rebase(as.data.frame(a1), base = b, group = "series"))))
a1_idx[, industry := lab_ind(classification_code)]
a1_idx[, measure := factor(measure, levels = c("Employment", "Hours worked", "Real output", "Labor productivity",
                                               "Total factor productivity"))]
write_tab(a1_idx[order(base_year, classification_code, measure, year),
                 .(base_year, classification_code, industry, measure, year, value, unit, index, series_source,
                   indicator_id, classification_system, classification_version)],
          file.path(dir_a, "A1_indexed_series.csv"))
for (b in c(1997L, 2017L)) {
  d <- a1_idx[base_year == b & !is.na(index) & year >= 1987]
  p <- ggplot(d, aes(year, index, colour = industry, linetype = industry == "31-33 Manufacturing")) +
    geom_hline(yintercept = 100, colour = "grey70") + geom_line(linewidth = 0.7) +
    facet_wrap(~measure, nrow = 2, scales = "free_y") + scale_colour_manual(values = ind_cols, name = NULL) +
    scale_linetype_manual(values = c(`FALSE` = "solid", `TRUE` = "22"), guide = "none") +
    labs(title = sprintf("US motor vehicles (3361), bodies (3362) and parts (3363) vs manufacturing, index %d = 100", b),
         x = NULL, y = sprintf("Index, %d = 100", b),
         caption = paste0("Sources: BLS detailed-industry productivity via FRED (bls_ip.employment, .hours, .real_output_index, ",
                          ".labor_productivity, .tfp; NAICS 2017; TFP to 2023).\nManufacturing (dashed): employment BLS CES 31-33; ",
                          "hours derived = CES production employees x weekly hours x 52 (production workers only, from 1990);\n",
                          "real output = FRB G.17 IP index 31-33 (annual mean); labor productivity = derived ratio of the two. ",
                          "No BLS TFP for total manufacturing in this module. Not comparable in level with BLS series.")) + th
  save_png(p, file.path(dir_a, sprintf("A1_index_base%d.png", b)))
}

# --- (2) decomposition ----------------------------------------------------------------------------------
dw <- dcast(bls[classification_code %in% c("3361", "3362", "3363", "336") &
                  indicator_id %in% c("bls_ip.real_output_index", "bls_ip.hours", "bls_ip.labor_productivity")],
            classification_code + year ~ indicator_id, value.var = "value")
dec_in <- rbind(
  dw[, .(series = classification_code, year, output = bls_ip.real_output_index, hours = bls_ip.hours,
         lp = bls_ip.labor_productivity)],
  merge(mfg[measure == "Real output", .(year, output = value)], mfg[measure == "Hours worked", .(year, hours = value)],
        by = "year")[, .(series = "31-33", year, output, hours, lp = NA_real_)])
dec <- as.data.table(cs_diag_industry_log_decomp(as.data.frame(dec_in)))
dec[, `:=`(
  output_source = fifelse(series == "31-33", "frb_g17.ip_index_sa (FRB G.17, annual mean)", "bls_ip.real_output_index"),
  hours_source = fifelse(series == "31-33", "derived from bls_ces production employees x weekly hours (production workers)", "bls_ip.hours"),
  lp_source = fifelse(series == "31-33", "derived = output - hours (identity holds by construction)", "bls_ip.labor_productivity (published)"),
  classification_system = "NAICS", classification_version = fifelse(series == "31-33", "2017/2022", "2017"))]
dec[, note := fifelse(period_clipped, "period clipped to available years", "")]
write_tab(dec, file.path(dir_a, "A2_decomposition_log_changes.csv"))

# Comparators (3364 aerospace, 3353 electrical equipment, 3344 semiconductors) and 5-digit parts industries
# (33631 engines, 33632 electrical, 33635 transmissions, 33621 bodies & trailers): same identity, table only.
cmp_codes <- c("3364", "3353", "3344", "33631", "33632", "33635", "33621")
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
  a1c_idx <- rbindlist(lapply(c(1997L, 2017L), function(b)
    as.data.table(cs_diag_industry_rebase(as.data.frame(a1c), base = b, group = "series"))))
  write_tab(a1c_idx[order(base_year, classification_code, indicator_id, year),
                    .(base_year, classification_code, measure = meas_map[indicator_id], year, value, unit, index,
                      source_id = "bls_ip_via_fred", indicator_id, classification_system, classification_version)],
            file.path(dir_a, "A1b_indexed_comparators_and_parts_5digit.csv"))
}
dl <- melt(dec[, .(series, period, lp_pct_per_year, hours_pct_per_year, output_pct_per_year, start_year, end_year)],
           id.vars = c("series", "period", "start_year", "end_year", "output_pct_per_year"))
dl[, component := fifelse(variable == "lp_pct_per_year", "Labor productivity", "Hours")]
dl[, series_lab := c("3361" = "3361 Motor vehicles", "3362" = "3362 Bodies & trailers", "3363" = "3363 Parts",
                     "336" = "336 Transp. equipment", "31-33" = "31-33 Mfg (derived)")[series]]
dl[, series_lab := factor(series_lab, levels = c("3361 Motor vehicles", "3363 Parts", "3362 Bodies & trailers", "336 Transp. equipment", "31-33 Mfg (derived)"))]
dl[, period_lab := paste0(start_year, "-", end_year)]
p <- ggplot(dl, aes(period, value, fill = component)) + geom_hline(yintercept = 0, colour = "grey50") +
  geom_col(width = 0.65) +
  geom_point(data = unique(dl[, .(series_lab, period, output_pct_per_year)]), aes(period, output_pct_per_year),
             inherit.aes = FALSE, shape = 23, size = 2.6, fill = "white") +
  facet_wrap(~series_lab, nrow = 1) + scale_fill_manual(values = c("Labor productivity" = "#1b6ca8", Hours = "#e6ab02"), name = NULL) +
  labs(title = "Real output growth = labor productivity growth + hours growth (log changes, % per year)",
       subtitle = "Diamond = real output growth. Last period ends 2025. Manufacturing first period starts 1990 (CES hours).",
       x = NULL, y = "Average log change, % per year",
       caption = paste0("Sources: BLS detailed-industry productivity via FRED (bls_ip.real_output_index, bls_ip.hours, bls_ip.labor_productivity; NAICS 2017).\n",
                        "Manufacturing: FRB G.17 IP 31-33 and CES production-worker hours (derived). Residuals in A2_decomposition_log_changes.csv. Accounting identity, not causal attribution.")) +
  th + theme(axis.text.x = element_text(angle = 45, hjust = 1))
save_png(p, file.path(dir_a, "A2_decomposition.png"), int_x = FALSE)

# --- (3) LP vs TFP and capital intensity -----------------------------------------------------------------
a3 <- bls[classification_code %in% c("3361", "3363") &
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
  labs(title = "Labor productivity is not total factor productivity: vehicles (3361) vs parts (3363)",
       subtitle = "Index 2017 = 100, log scale. LP to 2025; TFP, capital productivity and capital input to 2023.",
       x = NULL, y = "Index, 2017 = 100 (log scale)",
       caption = paste0("Source: BLS detailed-industry productivity via FRED (bls_ip.labor_productivity, .tfp, .capital_productivity, ",
                        ".capital_input_index, .hours_index; NAICS 2017).\nCapital input per hour = capital_input_index / hours_index (derived). ",
                        "BLS TFP is sectoral output per unit of combined capital, labor, energy, materials and services inputs.")) + th
save_png(p, file.path(dir_a, "A3_lp_vs_tfp.png"))

# LP vs TFP growth by period
lt <- dcast(bls[classification_code %in% c("3361", "3363", "3362") & indicator_id %in% c("bls_ip.labor_productivity", "bls_ip.tfp")],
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
fa <- read_obs("bea_fixed_assets", codes = c("motor_vehicles_bodies_and_trailers_and_parts", "manufacturing"),
               indicators = c("bea_fa.net_stock_qi_all", "bea_fa.net_stock_qi_equipment", "bea_fa.investment_all",
                              "bea_fa.investment_qi_all", "bea_fa.net_stock_all"))
fa[, year := as.integer(period)]
nipa <- read_obs("bea_nipa_industry_employment",
                 codes = c("motor_vehicles_and_equipment", "motor_vehicles_bodies_and_trailers_and_parts", "manufacturing"),
                 indicators = c("bea_nipa.fte_employees", "bea_nipa.fte_employees_sic1987", "bea_nipa.fte_employees_sic1972",
                                "bea_nipa.fte_employees_sic_pre1972"))
nipa[, year := as.integer(period)]
mv_hours <- bls[classification_code %in% c("3361", "3362", "3363") & indicator_id == "bls_ip.hours",
                .(value = sum(value), n = .N), by = year][n == 3, .(year, value)]
ci_specs <- list(
  list(ind = "motor_vehicles_bodies_and_trailers_and_parts", lab = "Motor vehicles, bodies, trailers & parts (3361-3363)",
       den = nipa[indicator_id == "bea_nipa.fte_employees" & classification_code == "motor_vehicles_bodies_and_trailers_and_parts", .(year, value)],
       den_lab = "per FTE employee", den_id = "bea_nipa.fte_employees (NAICS, 1998+)"),
  list(ind = "motor_vehicles_bodies_and_trailers_and_parts", lab = "Motor vehicles, bodies, trailers & parts (3361-3363)",
       den = mv_hours, den_lab = "per hour worked",
       den_id = "sum of bls_ip.hours for 3361+3362+3363 (derived)"),
  list(ind = "manufacturing", lab = "Manufacturing",
       den = nipa[indicator_id == "bea_nipa.fte_employees" & classification_code == "manufacturing", .(year, value)],
       den_lab = "per FTE employee", den_id = "bea_nipa.fte_employees (NAICS, 1998+)"))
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
p <- ggplot(ci[!is.na(ratio_index)], aes(year, ratio_index, colour = industry, linetype = denominator)) +
  geom_hline(yintercept = 100, colour = "grey70") + geom_line(linewidth = 0.8) +
  scale_colour_manual(values = c("Motor vehicles, bodies, trailers & parts (3361-3363)" = "#1b6ca8", Manufacturing = "grey35"), name = NULL) +
  scale_linetype_manual(values = c("per FTE employee" = "solid", "per hour worked" = "22"), name = NULL) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(title = "Capital intensity (derived): real net stock of fixed assets per FTE employee or per hour",
       subtitle = "Index 2017 = 100. BEA Fixed Assets aggregate 3361-3363 (no separate vehicles vs parts split in Fixed Assets).",
       x = NULL, y = "Index, 2017 = 100",
       caption = paste0("Sources: BEA Fixed Assets Table 3.2ESI (bea_fa.net_stock_qi_all); BEA NIPA Table 6.5D FTE employees (bea_nipa.fte_employees, NAICS, 1998+);\n",
                        "hours = BLS bls_ip.hours summed over 3361-3363 (1987+). Derived ratios; owned assets only (leased assets sit with the lessor).")) + th
save_png(p, file.path(dir_a, "A3b_capital_intensity.png"))

# --- (4) physical production and utilization ---------------------------------------------------------
asm_ids <- c("frb_g17.assemblies_autos", "frb_g17.assemblies_light_trucks", "frb_g17.assemblies_trucks",
             "frb_g17.assemblies_heavy_medium_trucks", "frb_g17.assemblies_total_sa", "frb_g17.capacity_utilization")
a4 <- as.data.table(cs_diag_industry_annual_mean(as.data.frame(frb[indicator_id %in% asm_ids]),
                                                 by = c("indicator_id", "classification_code", "unit")))
a4 <- a4[!(indicator_id == "frb_g17.capacity_utilization" & !classification_code %in% c("3361-3363", "33611", "31-33"))]
a4[, `:=`(source_id = "frb_g17_via_fred", classification_system = "NAICS", classification_version = "2017",
          value_note = fifelse(grepl("assemblies", indicator_id), "annual mean of SAAR = approx. calendar-year units (million)",
                               "annual mean of monthly utilization rate"))]
a4[, label := c(frb_g17.assemblies_autos = "Autos", frb_g17.assemblies_light_trucks = "Light trucks",
                frb_g17.assemblies_trucks = "All trucks (incl. heavy & medium)", frb_g17.assemblies_heavy_medium_trucks = "Heavy & medium trucks",
                frb_g17.assemblies_total_sa = "Total assemblies")[indicator_id]]
a4[indicator_id == "frb_g17.capacity_utilization",
   label := c("3361-3363" = "Utilization: motor vehicles & parts (3361-3363)", "33611" = "Utilization: automobiles & light trucks (33611)",
              "31-33" = "Utilization: manufacturing (31-33)")[classification_code]]
write_tab(a4[, .(indicator_id, label, classification_code, year, value, unit, n_months, complete_year, value_note,
                 source_id, classification_system, classification_version)], file.path(dir_a, "A4_assemblies_utilization.csv"))
pa <- a4[grepl("assemblies", indicator_id) & indicator_id %in% c("frb_g17.assemblies_autos", "frb_g17.assemblies_light_trucks",
                                                                  "frb_g17.assemblies_trucks", "frb_g17.assemblies_total_sa")]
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
  labs(title = "Physical production: US motor vehicle assemblies (autos vs trucks) and capacity utilization, 1967-2026",
       subtitle = "Light-truck series starts 1977; before that only 'all trucks'. 2026 = January-October average.",
       x = NULL, y = NULL,
       caption = paste0("Source: Federal Reserve G.17 via FRED (frb_g17.assemblies_autos, .assemblies_light_trucks, .assemblies_trucks, .assemblies_total_sa ",
                        "[annual mean of SAAR]; frb_g17.capacity_utilization).\nAssemblies are product counts (autos vs trucks is a body-type split; ",
                        "the shift reflects product mix, including SUVs classed as light trucks).")) + th
save_png(add_events(p, 1967, 2026) + labs(caption = paste(p$labels$caption, ev_caption, sep = "\n")),
         file.path(dir_a, "A4_assemblies_utilization.png"))

# --- (5) long-run FTE employment, editions kept separate -------------------------------------------------
ed_lab <- c("bea_nipa.fte_employees_sic_pre1972" = "SIC pre-1972 edition (NIPA 6.5A, 1929-1948)",
            "bea_nipa.fte_employees_sic1972" = "SIC 1972 edition (NIPA 6.5B, 1948-1987)",
            "bea_nipa.fte_employees_sic1987" = "SIC 1987 edition (NIPA 6.5C, 1987-2000)",
            "bea_nipa.fte_employees" = "NAICS edition (NIPA 6.5D, 1998-2025; 3361-3363)")
a5 <- nipa[classification_code %in% c("motor_vehicles_and_equipment", "motor_vehicles_bodies_and_trailers_and_parts"),
           .(indicator_id, edition = ed_lab[indicator_id], classification_system, classification_version, classification_code,
             year, value, unit, status, source_id)]
ces_mv <- ces[indicator_id == "bls_ces.all_employees_annual_avg" & classification_code %in% c("3361", "3363", "3361-3363")]
a5c <- ces_mv[, .(indicator_id, edition = paste0("BLS CES all employees, NAICS ", classification_code, " (jobs, not FTE)"),
                  classification_system, classification_version, classification_code, year, value, unit, status, source_id)]
write_tab(rbind(a5, a5c), file.path(dir_a, "A5_fte_employment_editions.csv"))
ov <- rbind(
  cs_diag_industry_overlap(a5[indicator_id == "bea_nipa.fte_employees_sic_pre1972"], a5[indicator_id == "bea_nipa.fte_employees_sic1972"],
                           ed_lab[1], ed_lab[2]),
  cs_diag_industry_overlap(a5[indicator_id == "bea_nipa.fte_employees_sic1972"], a5[indicator_id == "bea_nipa.fte_employees_sic1987"],
                           ed_lab[2], ed_lab[3]),
  cs_diag_industry_overlap(a5[indicator_id == "bea_nipa.fte_employees_sic1987"], a5[indicator_id == "bea_nipa.fte_employees"],
                           ed_lab[3], ed_lab[4]))
ov$source_id <- "bea_nipa_industry_employment"
write_tab(ov, file.path(dir_a, "A5_edition_overlaps.csv"))
pd <- rbind(a5[, .(edition, year, value)],
            a5c[classification_code != "3361-3363", .(edition, year, value)])
p <- ggplot(pd, aes(year, value, colour = edition)) + geom_line(linewidth = 0.8) +
  geom_point(data = pd[year %in% c(1948, 1987, 1998:2000) & !grepl("CES", edition)], size = 1.3) +
  scale_colour_manual(values = c("#999999", "#7570b3", "#1b9e77", "#1b6ca8", "#d95f02", "#e6ab02"), name = NULL) +
  guides(colour = guide_legend(ncol = 2)) + scale_y_continuous(labels = comma) +
  labs(title = "US motor vehicle industry employment since 1929: separate classification editions, not spliced",
       subtitle = sprintf("Overlap 1998-2000: NAICS FTE is %.0f-%.0f%% above SIC 1987 (scope differs). Points mark overlap years.",
                          100 * (min(ov$ratio_b_over_a[ov$year >= 1998]) - 1), 100 * (max(ov$ratio_b_over_a[ov$year >= 1998]) - 1)),
       x = NULL, y = "Thousand persons",
       caption = paste0("Sources: BEA NIPA Table 6.5A-D full-time equivalent employees (bea_nipa.fte_employees_sic_pre1972, _sic1972, _sic1987, ",
                        "bea_nipa.fte_employees); BLS CES annual averages (bls_ces.all_employees_annual_avg; jobs, NAICS 3361 and 3363).\n",
                        "SIC 'motor vehicles and equipment' (SIC 371) and NAICS 3361-3363 differ in scope: see data/capability_space/concordances/bea_industry_sic_naics_motor_vehicles.csv.")) + th
save_png(add_events(p, 1929, 2025) + labs(caption = paste(p$labels$caption, ev_caption, sep = "\n")),
         file.path(dir_a, "A5_fte_long_run.png"))

# --- (6) BEA real value added vs real gross output -------------------------------------------------------
gdp <- read_obs("bea_gdp_by_industry", codes = c("3361MV", "31G"),
                indicators = c("bea_gdpind.value_added_qi", "bea_gdpind.gross_output_qi", "bea_gdpind.real_value_added",
                               "bea_gdpind.real_gross_output"))
ugdp <- read_obs("bea_underlying_gdp_by_industry", indicators = c("bea_ugdp.value_added_qi", "bea_ugdp.gross_output_qi",
                                                                 "bea_ugdp.real_value_added", "bea_ugdp.real_gross_output"),
                 extra = quote(classification_system == "BEA_GDP" & grepl("^336|^3362|^3363", classification_code)))
message("ugdp 336 codes: ", paste(unique(ugdp$classification_code), collapse = " "))
a6 <- rbind(gdp, ugdp)[, .(source_id, indicator_id, classification_system, classification_version, classification_code,
                           year = as.integer(period), value, unit, status)]
write_tab(a6, file.path(dir_a, "A6_bea_real_value_added_gross_output.csv"))
code_lab <- c("31G" = "31G Manufacturing", "3361MV" = "3361MV Motor vehicles, bodies & parts", "336111" = "336111 Automobiles",
              "336112" = "336112 Light trucks & utility vehicles", "33612" = "33612 Heavy duty trucks",
              "3362BP" = "3362BP Bodies, trailers & parts (3362+3363)")
pd <- a6[grepl("_qi$", indicator_id)]
pd[, measure := fifelse(grepl("value_added", indicator_id), "Real value added", "Real gross output")]
pd[, lab := fifelse(is.na(code_lab[classification_code]), classification_code, code_lab[classification_code])]
p <- ggplot(pd, aes(year, value, colour = measure)) + geom_hline(yintercept = 100, colour = "grey70") +
  geom_line(linewidth = 0.7) + facet_wrap(~lab, scales = "free_y") +
  scale_colour_manual(values = c("Real value added" = "#1b6ca8", "Real gross output" = "#d95f02"), name = NULL) +
  labs(title = "BEA real value added vs real gross output, 1997-2025 (chain-type quantity indexes)",
       subtitle = "Divergence = change in real intermediate inputs relative to output (outsourcing, content, mix).",
       x = NULL, y = "Index, 2017 = 100",
       caption = paste0("Sources: BEA GDP by industry (bea_gdpind.value_added_qi, bea_gdpind.gross_output_qi; codes 3361MV, 31G) and underlying detail ",
                        "(bea_ugdp.value_added_qi, bea_ugdp.gross_output_qi; BEA_GDP codes, 2017 NAICS basis).\n",
                        "Underlying-detail estimates are of lower quality than published aggregates (BEA). Separate scales per panel.")) + th
save_png(p, file.path(dir_a, "A6_bea_value_added_vs_gross_output.png"))

# =====================================================================================================
# G. Historical competitive exposure
# =====================================================================================================
message("G: trade, shipments, BEA gross output")
tr_codes <- c("3361", "3363", "3362", "33611", "336111", "336112", "336110", "335911", "335910")
tn <- read_obs("census_trade_naics", indicators = c("trade_naics.imports_consumption", "trade_naics.exports_total"),
               codes = tr_codes, extra = quote(counterpart_geo_id == "WLD"))
tn[, year := as.integer(period)]
asm <- read_obs("census_asm", indicators = "census_asm.shipments", extra = quote(geo_id == "USA"),
                codes = c("3361", "3363", "3362", "33611", "336111", "336112", "335911"))
asm[, year := as.integer(period)]
# where a year is published on two NAICS bases keep the one matching the year's ASM basis (latest version <= year)
asm[, vnum := as.integer(gsub("[^0-9]", "", classification_version))]
asm <- asm[vnum <= year][order(classification_code, year, -vnum)][, .SD[1], by = .(classification_code, year)]
ecn <- read_obs("census_ecn", indicators = "census_ecn.shipments", extra = quote(geo_id == "USA"),
                codes = c("3361", "3363", "3362", "33611", "336110", "336111", "336112", "335911", "335910"))
ecn[, year := as.integer(period)]
ecn <- unique(ecn, by = c("classification_code", "year"))
bgo <- read_obs("bea_underlying_gdp_by_industry", indicators = "bea_ugdp.gross_output_detail",
                extra = quote(grepl("^3361|^3362|^3363|^33591", classification_code)))
bgo[, year := as.integer(period)]
bea_sum <- function(codes) bgo[classification_code %in% codes, .(value = sum(value) * 1e9, n = .N), by = year][n == length(codes), .(year, value)]
bea_3363 <- unique(bgo[grepl("^3363", classification_code), classification_code])
bea_3362 <- unique(bgo[grepl("^3362", classification_code), classification_code])

trade_get <- function(code, ind) tn[classification_code == code & indicator_id == ind, .(year, value, trade_version = classification_version)]
trade_series <- function(codes_by_year) {   # list(code = years)
  rbindlist(lapply(names(codes_by_year), function(cd) {
    yrs <- codes_by_year[[cd]]
    m <- merge(trade_get(cd, "trade_naics.imports_consumption")[year %in% yrs],
               trade_get(cd, "trade_naics.exports_total")[year %in% yrs, .(year, exports = value)], by = "year", all = TRUE)
    setnames(m, "value", "imports"); m[, trade_code := cd]; m
  }))
}
trade_sum <- function(codes, yrs) {
  x <- rbindlist(lapply(codes, function(cd) trade_series(setNames(list(yrs), cd))))
  x[, .(imports = sum(imports), exports = sum(exports), n = .N, trade_version = trade_version[1],
        trade_code = paste(codes, collapse = "+")), by = year][n == length(codes)][, n := NULL][]
}
pen_specs <- list(
  list(id = "3361", lab = "3361 Motor vehicles", trade = trade_series(list("3361" = 2013:2025)),
       asm = "3361", ecn = "3361", bea = c("336111", "336112", "336120")),
  list(id = "3363", lab = "3363 Motor vehicle parts", trade = trade_series(list("3363" = 2013:2025)),
       asm = "3363", ecn = "3363", bea = bea_3363),
  list(id = "3362", lab = "3362 Bodies & trailers", trade = trade_series(list("3362" = 2013:2025)),
       asm = "3362", ecn = "3362", bea = bea_3362),
  list(id = "336111", lab = "336111 Automobiles (to 2022)", trade = trade_series(list("336111" = 2013:2022)),
       asm = "336111", ecn = "336111", bea = "336111"),
  list(id = "336112", lab = "336112 Light trucks & SUVs (to 2022)", trade = trade_series(list("336112" = 2013:2022)),
       asm = "336112", ecn = "336112", bea = "336112"),
  list(id = "33611", lab = "33611 = 336111+336112 (336110 from 2023)",
       trade = rbind(trade_series(list("33611" = 2013:2025))), asm = "33611", ecn = c("33611"), bea = c("336111", "336112")),
  list(id = "335911", lab = "335911 Storage batteries (to 2022)", trade = trade_series(list("335911" = 2013:2022)),
       asm = "335911", ecn = "335911", bea = "335911"),
  list(id = "335910", lab = "335910 Batteries (2022 NAICS; incl. primary)", trade = trade_series(list("335910" = 2023:2025)),
       asm = NA, ecn = "335910", bea = c("335911", "335912")))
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
g1[naics_code == "33611" & year >= 2023, mismatch_note := paste0(mismatch_note, "; trade 33611 parent vs NAICS 2022 336110")]
g1[naics_code == "335910", mismatch_note := paste0(mismatch_note, "; 335910 includes primary batteries (old 335912)")]
setcolorder(g1, c("naics_code", "series_label", "year", "denominator_source", "shipments", "imports", "exports",
                  "apparent_consumption", "import_penetration", "flag", "version_mismatch", "mismatch_note"))
write_tab(g1[order(naics_code, denominator_source, year)], file.path(dir_g, "G1_import_penetration.csv"))
pd <- g1[naics_code %in% c("3361", "3363", "336111", "336112", "335911", "335910") & !is.na(import_penetration)]
pd[, series_label := factor(series_label, levels = unique(g1$series_label[match(c("3361", "3363", "336111", "336112", "335911", "335910"), g1$naics_code)]))]
p <- ggplot(pd, aes(year, 100 * import_penetration, colour = denominator_source, shape = denominator_source)) +
  geom_line(data = pd[denominator_source != "Census Economic Census shipments"], linewidth = 0.7) + geom_point(size = 1.8) +
  facet_wrap(~series_label, nrow = 2) +
  scale_colour_manual(values = c("Census ASM shipments" = "#1b6ca8", "Census Economic Census shipments" = "black",
                                 "BEA gross output (detail)" = "#d95f02"), name = "Domestic output measure:") +
  scale_shape_manual(values = c("Census ASM shipments" = 16, "Census Economic Census shipments" = 17,
                                "BEA gross output (detail)" = 15), name = "Domestic output measure:") +
  labs(title = "Import penetration = imports / (domestic output - exports + imports), 2013-2025",
       subtitle = "Trade codes are product-based (HS -> NAICS); output is establishment-based. ASM ends 2021; Economic Census 2017, 2022.\nValues above 100% (336111 with BEA output) are a scope mismatch, not a market share.",
       x = NULL, y = "Import penetration, %",
       caption = paste0("Sources: Census international trade by NAICS (trade_naics.imports_consumption, trade_naics.exports_total; world total; NAICS 2012/2017/2022 by year);\n",
                        "Census ASM (census_asm.shipments), Economic Census (census_ecn.shipments), BEA underlying GDP by industry (bea_ugdp.gross_output_detail; 3361 = 336111+336112+336120).\n",
                        "Import penetration is one indicator of competitive pressure, not the full measure. Components and flags in G1_import_penetration.csv.")) + th
save_png(add_events(p, 2013, 2025, ev_us[ev_us$year >= 2013, ]) + labs(caption = paste(p$labels$caption, ev_caption, sep = "\n")),
         file.path(dir_g, "G1_import_penetration.png"))

# --- G2 partner shares -----------------------------------------------------------------------------------
partners <- c("CHN", "JPN", "KOR", "MEX", "CAN", "DEU", "EU27")
th6 <- read_obs("census_trade_hs", indicators = "trade_hs.imports_general",
                extra = quote(grepl("^8703|^8708|^850760", classification_code) & nchar(classification_code) == 6 &
                                counterpart_geo_id %in% c(partners, "WLD")))
th6[, year := as.integer(period)]
grp <- function(code) fifelse(code == "870380", "870380 Battery-electric vehicles (BEV)",
                       fifelse(code %in% c("870360", "870370"), "870360+870370 Plug-in hybrids (PHEV)",
                       fifelse(code == "850760", "850760 Lithium-ion accumulators", NA_character_)))
g2_in <- rbind(
  th6[grepl("^8703", classification_code), .(group = "8703 Passenger vehicles (all HS6 under 8703)", year,
                                              partner = counterpart_geo_id, value, classification_code, classification_version)],
  th6[grepl("^8708", classification_code), .(group = "8708 Motor vehicle parts (all HS6 under 8708)", year,
                                              partner = counterpart_geo_id, value, classification_code, classification_version)],
  th6[!is.na(grp(classification_code)), .(group = grp(classification_code), year, partner = counterpart_geo_id, value,
                                          classification_code, classification_version)])
g2_agg <- g2_in[, .(value = sum(value), hs_codes = paste(sort(unique(classification_code)), collapse = " "),
                    hs_version = paste(unique(classification_version), collapse = "|")), by = .(group, year, partner)]
g2 <- as.data.table(cs_diag_industry_partner_shares(as.data.frame(g2_agg[, .(group, year, partner, value)]),
                                                    partners = partners, overlapping = "EU27"))
g2 <- merge(g2, unique(g2_agg[partner == "WLD", .(group, year, hs_codes, hs_version)]), by = c("group", "year"), all.x = TRUE)
g2[, `:=`(source_id = "census_trade_hs", indicator_id = "trade_hs.imports_general", classification_system = "HS",
          unit = "USD (current); share 0-1",
          note = fifelse(partner == "EU27", "EU27 includes DEU (overlapping; excluded from 'Other' residual); Census EU aggregate includes GBR before 2020",
                         fifelse(recorded, "", "no recorded trade (API omits zero cells)")))]
write_tab(g2[order(group, partner, year)], file.path(dir_g, "G2_partner_import_shares.csv"))
pcol <- c(CHN = "#d7301f", JPN = "#1b6ca8", KOR = "#7570b3", MEX = "#1b9e77", CAN = "#e6ab02", DEU = "#666666",
          EU27 = "#a6761d", "Other (rest of world)" = "#bbbbbb")
g2[, partner_lab := fifelse(partner == "EU27", "EU27 (incl. DEU)", partner)]
pc2 <- setNames(pcol, c(names(pcol)[1:6], "EU27 (incl. DEU)", "Other (rest of world)"))
p <- ggplot(g2[total > 0], aes(year, 100 * share, colour = partner_lab, linetype = partner == "EU27")) +
  geom_line(linewidth = 0.7) + facet_wrap(~group, nrow = 2) + scale_colour_manual(values = pc2, name = NULL) +
  scale_linetype_manual(values = c(`FALSE` = "solid", `TRUE` = "22"), guide = "none") + guides(colour = guide_legend(nrow = 1)) +
  labs(title = "Partner shares of US imports: vehicles by powertrain, Li-ion cells and parts, 2013-2025",
       subtitle = "Share of US general imports (customs value). EU27 (dashed) contains Germany; lines do not sum to 100%.",
       x = NULL, y = "Share of US imports, %",
       caption = paste0("Source: Census international trade by HS6 (trade_hs.imports_general; HS2012 2013-16, HS2017 2017-21, HS2022 2022+). ",
                        "870360-870380 exist from 2017. Country of origin, not owner nationality.")) + th
save_png(add_events(p, 2013, 2025, ev_us[ev_us$year >= 2013, ]) + labs(caption = paste(p$labels$caption, ev_caption, sep = "\n")),
         file.path(dir_g, "G2_partner_import_shares.png"))

# --- G3 Atlas world export shares and RCA ---------------------------------------------------------------------
ctry <- c("USA", "CHN", "JPN", "KOR", "DEU", "MEX")
# Automotive basket groups only: the battery supply-chain extension adds basket:battery_chain_* groups to the same
# Atlas observations (Output K reads those); G3 keeps the auto pilot's groups.
at <- read_obs("atlas_hs92", indicators = c("atlas_hs92.basket_world_export_share", "atlas_hs92.basket_rca"),
               extra = quote(geo_id %in% ctry & !startsWith(classification_code, "basket:battery_chain_")))
at[, year := as.integer(period)]
at[, basket := sub("^basket:", "", classification_code)]
write_tab(at[, .(geo_id, indicator_id, classification_system, classification_version, classification_code, basket, year, value,
                 unit, status, quality_flag, source_id)][order(indicator_id, basket, geo_id, year)],
          file.path(dir_g, "G3_atlas_export_share_rca.csv"))
ccol <- c(USA = "#1b6ca8", CHN = "#d7301f", JPN = "#7570b3", KOR = "#1b9e77", DEU = "#666666", MEX = "#e6ab02")
for (ind in c("atlas_hs92.basket_world_export_share", "atlas_hs92.basket_rca")) {
  d <- at[indicator_id == ind]
  isrca <- grepl("rca", ind)
  p <- ggplot(d, aes(year, if (isrca) value else 100 * value, colour = geo_id)) +
    { if (isrca) geom_hline(yintercept = 1, colour = "grey60") } + geom_line(linewidth = 0.7) +
    facet_wrap(~basket, scales = "free_y") + scale_colour_manual(values = ccol, name = NULL) +
    guides(colour = guide_legend(nrow = 1)) +
    labs(title = if (isrca) "Revealed comparative advantage in automotive basket groups, 1995-2024" else
                   "World export shares in automotive basket groups, 1995-2024",
         subtitle = if (isrca) "Balassa RCA = country's basket share of its exports / world basket share of world exports (1 = world average)" else
                      "Share of world exports of the basket group, %",
         x = NULL, y = if (isrca) "RCA (Balassa index)" else "World export share, %",
         caption = paste0("Source: Harvard Growth Lab Atlas, HS1992 (", ind, "); basket groups from data/capability_space/concordances/auto_trade_hs6.csv. ",
                          "HS1992 has no BEV code: 'finished_vehicles_ice' covers all 8703 cars.")) + th
  p <- add_events(p, 1995, 2024, ev_us[ev_us$event_id %in% c("EVT-CHN-WTO-2001", "EVT-USA-CHN-301-2018", "EVT-USA-IRA-2022"), ])
  save_png(p + labs(caption = paste(p$labels$caption, ev_caption, sep = "\n")),
           file.path(dir_g, if (isrca) "G3b_atlas_rca.png" else "G3a_atlas_world_export_share.png"))
}

# --- G4 curated history 1974-1995 -----------------------------------------------------------------------------
ch <- read_obs("curated_auto_history", indicators = c("auto_hist.us_import_share_new_cars", "auto_hist.jpn_car_exports_to_us",
                                                      "auto_hist.jpn_us_ver_limit", "auto_hist.jpn_transplant_us_production",
                                                      "auto_hist.us_new_car_sales_total", "auto_hist.us_imported_car_sales"))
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
am <- read_obs("bea_amne_inward", indicators = "amne_in.employment", codes = c("3368", "3361", "3363"))
am[, year := as.integer(period)]
message("AMNE 3368 counterparts: ", paste(sort(unique(am[classification_code == "3368"]$counterpart_geo_id)), collapse = " "))
ubo <- c("", "JPN", "DEU", "KOR", "CAN", "GBR", "FRA", "ITA", "NLD", "CHN", "MEX", "CHE", "SWE")
am <- am[counterpart_geo_id %in% ubo]
am <- unique(am, by = c("classification_code", "counterpart_geo_id", "year"))
den_fte <- nipa[indicator_id == "bea_nipa.fte_employees" & classification_code == "motor_vehicles_bodies_and_trailers_and_parts", .(year, fte = value)]
den_ces <- ces[indicator_id == "bls_ces.all_employees_annual_avg" & classification_code == "3361-3363", .(year, ces = value)]
g5 <- merge(merge(am[classification_code == "3368", .(year, ubo_country = fifelse(counterpart_geo_id == "", "All countries", counterpart_geo_id),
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
  labs(title = "Employment in majority-foreign-owned US affiliates, motor vehicles, bodies, trailers & parts, 2007-2024",
       subtitle = "As % of total industry employment, two denominators shown. Points = published years; gaps = withheld (D) or size-range cells.\nKorea is not published separately for this industry. Largest four UBO countries in 2024 shown.",
       x = NULL, y = "% of industry employment",
       caption = paste0("Sources: BEA AMNE inward (amne_in.employment, ISI 3368, by UBO country); BEA NIPA 6.5D (bea_nipa.fte_employees); BLS CES (bls_ces.all_employees_annual_avg 3361-3363).\n",
                        "Numerator is year-end headcount by affiliate's main industry; denominators are FTE / jobs by establishment industry: ratios are indicative, not exact shares.")) + th
p <- add_events(p + theme(legend.box = "vertical"), 2007, 2024, ev_us[ev_us$year >= 2007, ])
save_png(p + labs(caption = paste(p$labels$caption, ev_caption, sep = "\n")), file.path(dir_g, "G5_foreign_owned_employment.png"))

# --- G6 context timeline: productivity, patents, import penetration --------------------------------------------
pat <- fread(cs_path(cfg, "normalized", "uspto_patentsview", "counts_domain_grant_year.csv.gz"))
pat <- pat[code %in% c("electric_vehicle", "conventional_vehicle", "battery")]
pat_w <- pat[, .(world_frac = sum(frac), usa_frac = sum(frac[country == "USA"]), usa_whole = sum(whole[country == "USA"])), by = .(code, year)]
pat_w[, usa_share := usa_frac / world_frac]
g6 <- rbind(
  bls[classification_code %in% c("3361", "3363") & indicator_id == "bls_ip.labor_productivity",
      .(panel = "a. BLS labor productivity, index 2017=100", series = lab_ind(classification_code), year, value,
        source_id, indicator_id, classification_code, unit)],
  pat_w[, .(panel = "b. US-inventor share of US patent grants in domain, %", series = code, year, value = 100 * usa_share,
            source_id = "uspto_patentsview", indicator_id = "uspto_pv.grants_frac (normalized counts_domain_grant_year: USA frac / all-country frac)",
            classification_code = code, unit = "percent")],
  g1[naics_code %in% c("3361", "3363") & denominator_source == "BEA gross output (detail)",
     .(panel = "c. Import penetration (BEA gross output denominator), %", series = series_label, year, value = 100 * import_penetration,
       source_id = "census_trade_naics; bea_underlying_gdp_by_industry", indicator_id = "trade_naics.imports_consumption/(bea_ugdp.gross_output_detail-exports+imports)",
       classification_code = naics_code, unit = "percent")])
write_tab(g6, file.path(dir_g, "G6_context_timeline.csv"))
write_tab(pat_w[, .(domain = code, grant_year = year, world_grants_frac = world_frac, usa_inventor_grants_frac = usa_frac,
                    usa_inventor_grants_whole = usa_whole, usa_share, source_id = "uspto_patentsview")], file.path(dir_g, "G6_patents_us_share.csv"))
g6[, series := fifelse(series == "electric_vehicle", "EV patents", fifelse(series == "conventional_vehicle", "Conventional-vehicle patents",
                fifelse(series == "battery", "Battery patents", series)))]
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
print(g1[naics_code %in% c("3361", "3363", "336111", "336112", "335911", "335910") & year %in% c(2013, 2017, 2019, 2021, 2022, 2024, 2025),
         .(naics_code, year, denominator_source, ip = round(import_penetration, 3), flag)])
print(g2[year %in% c(2017, 2024, 2025) & partner %in% c("CHN", "JPN", "KOR", "MEX", "CAN", "DEU", "EU27"), .(group, year, partner, share = round(share, 3))])
print(at[indicator_id == "atlas_hs92.basket_world_export_share" & year %in% c(1995, 2024), .(basket, geo_id, year, share = round(value, 3))][order(basket, year)])
print(g5[year %in% c(2007, 2015, 2022, 2024) & ubo_country %in% show, .(ubo_country, year, employment_mousa, share_of_bea_fte = round(share_of_bea_fte, 3), share_of_ces_jobs = round(share_of_ces_jobs, 3))])
print(a4[year %in% c(1967, 1977, 1985, 2000, 2009, 2019, 2025) & !is.na(value), .(label, year, value = round(value, 2))])
print(ci[year %in% c(1987, 1998, 2007, 2017, 2023, 2025), .(industry, denominator, year, ratio_index = round(ratio_index, 1))])
print(pat_w[year %in% c(1980, 2000, 2010, 2024), .(code, year, usa_share = round(usa_share, 3))])
