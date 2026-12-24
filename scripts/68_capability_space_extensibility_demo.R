# Industrial Capability Space: extensibility demonstration (brief Phase 6). Architecture validation only; not a
# second empirical pilot, and no conclusion about Korea or grid power electronics should be drawn from it.
#
# Technology: grid equipment, the second technology pilot, data/capability_space/mappings/grid_activities.yml
#   (it reuses registry capabilities and adds eight). Output: how each requirement reuses capabilities the auto pilot already maps.
# Country: Korea, added by filtering observations the acquisition scripts already hold for every country
#   (Atlas HS92 exports, USPTO PatentsView inventor-country counts). Output: Korea vs the United States on
#   export RCA for the pilot's product groups plus the grid mapping's HS6 codes, and patent
#   specialization in the CPC subclasses that the grid mapping and the auto pilot share.
#   Plus OECD STAN (fetch_oecd_stan.R): labour productivity growth and the motor-vehicle industry's place in
#   manufacturing, as within-country ratios against 14 OECD peers (no currency conversion).
#
# Writes outputs/capability_space/diagnostics/X_extensibility/. Run after scripts/66 and the trade and patent
# fetchers: Rscript scripts/68_capability_space_extensibility_demo.R [--countries=KOR,USA]

local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]), winslash = "/")) else "scripts"
  source(file.path(here, "utils", "capability_space_io.R"), local = FALSE)
})
root <- cs_find_root(); cs_source_engine(root); cfg <- cs_config(root)
suppressPackageStartupMessages(library(ggplot2))
arg <- grep("^--countries=", commandArgs(trailingOnly = TRUE), value = TRUE)
countries <- if (length(arg)) strsplit(sub("^--countries=", "", arg), ",")[[1]] else c("KOR", "USA")
d <- cs_path(cfg, "diagnostics", "X_extensibility"); dir.create(d, recursive = TRUE, showWarnings = FALSE)
wcsv <- function(df, name) readr::write_csv(df, file.path(d, name), na = "")
note <- "Source: RMI NEIS Industrial Capability Space; Growth Lab Atlas (HS92); USPTO PatentsView. Architecture demonstration."

# --- 1. Technology extension: capability reuse ----------------------------------------------------------
apps <- read.csv(file.path(cs_path(cfg, "tables"), "capability_applications.csv"), colClasses = "character", na.strings = "")
if (!any(startsWith(apps$activity_id, "GRD-"))) stop("No GRD activities in capability_applications.csv: rerun scripts/66 first.")
# compared with the auto pilot (ACT-) only: the other extensions (BES, BSC, DGV, HPC, ROB) are not the pilot
reuse <- cs_capability_reuse(apps[grepl("^(ACT|GRD)-", apps$activity_id), ], "GRD-")
wcsv(reuse, "grid_capability_reuse.csv")
cat("Grid equipment pilot:", nrow(reuse), "requirements;", paste(names(table(reuse$reuse)), table(reuse$reuse), collapse = ", "), "\n")

# --- 2. Country extension: export RCA -------------------------------------------------------------------
read_obs <- function(source_id, keep) {
  f <- file.path(cs_path(cfg, "observations"), paste0(source_id, ".csv.gz"))
  if (!file.exists(f)) stop("Missing observations: ", f, " (run the fetcher first)")
  readr::read_csv(f, col_types = readr::cols(.default = "c"), progress = FALSE,
                  col_select = dplyr::all_of(keep))
}
cols <- c("indicator_id", "geo_id", "classification_code", "period", "value", "status")
atlas <- read_obs("atlas_hs92", cols)
auto_hs <- read.csv(file.path(root, "data", "capability_space", "concordances", "auto_trade_hs6.csv"), colClasses = "character")
# The auto pilot's product groups only: the battery supply-chain extension adds battery_chain_* groups to the same
# concordance (for the trade pull); they are not part of this demonstration.
auto_hs <- auto_hs[!startsWith(auto_hs$product_group, "battery_chain_"), ]
gpe <- yaml::read_yaml(file.path(root, "data", "capability_space", "mappings", "grid_activities.yml"))$activities
groups <- rbind(unique(data.frame(code = auto_hs$hs92_code, group = auto_hs$product_group)),
                data.frame(code = unique(unlist(lapply(gpe, `[[`, "hs6"))), group = "grid equipment (GRD pilot)"))
groups <- groups[!is.na(groups$code) & nzchar(groups$code), ]
dup <- groups$code[duplicated(groups$code)]
if (length(dup)) cat("Note: HS92 codes in more than one group (counted in each):", paste(unique(dup), collapse = ", "), "\n")
ex <- atlas[atlas$indicator_id == "atlas_hs92.exports" & atlas$status %in% c("reported", "zero"), ]
sh <- atlas[atlas$indicator_id == "atlas_hs92.world_export_share" & atlas$status %in% c("reported", "zero"), ]
ex <- data.frame(geo_id = ex$geo_id, period = as.integer(ex$period), code = ex$classification_code, value = as.numeric(ex$value))
sh <- data.frame(geo_id = sh$geo_id, period = as.integer(sh$period), code = sh$classification_code, world_share = as.numeric(sh$value))
ex <- merge(ex, sh, by = c("geo_id", "period", "code"), all.x = TRUE)
absent <- setdiff(groups$code, ex$code)
if (length(absent)) cat("WARNING: mapped HS92 codes with no Atlas observations (rerun fetch_trade.R --only=atlas):",
                        paste(absent, collapse = ", "), "\n")
tot <- atlas[atlas$indicator_id == "atlas_hs92.total_exports" & atlas$status == "reported", ]
tot <- data.frame(geo_id = tot$geo_id, period = as.integer(tot$period), value = as.numeric(tot$value))
rm(atlas); invisible(gc())
rca <- cs_group_rca(ex, tot, groups)
rca_c <- rca[rca$geo_id %in% countries, ]
wcsv(rca_c, "export_rca_by_group.csv")
p1 <- ggplot(rca_c, aes(period, rca, colour = geo_id)) + geom_hline(yintercept = 1, colour = "grey60") + geom_line() +
  facet_wrap(~ group, scales = "free_y") +
  labs(title = sprintf("Extensibility demo: export RCA by product group, %s", paste(countries, collapse = " vs ")),
       subtitle = "Same code path as the US pilot; the grid equipment group comes from the grid mapping file.",
       x = NULL, y = "Revealed comparative advantage (1 = world average)", colour = NULL, caption = note) +
  theme_minimal(base_size = 9)
ggsave(file.path(d, "X1_export_rca.png"), p1, width = 12, height = 7, dpi = 150, bg = "white")

# --- 3. Country extension: patent specialization -------------------------------------------------------
pat <- read_obs("uspto_patentsview", cols)
pat <- pat[pat$indicator_id == "uspto_pv.grants_by_filing_year_frac" & pat$status == "reported", ]
# Patent observations are fractional counts by inventor country x CPC subclass (classification_code); the
# all-classes total has no code. Subclasses shared by the grid mapping and the auto pilot:
subclasses <- c(H02M = "Power conversion (inverters, converters)", H02J = "Power supply and distribution circuits (incl. grid, charging)",
                H01F = "Magnets, inductors, transformers", H02K = "Electric machines", H01M = "Batteries and fuel cells",
                B60L = "Electric vehicle propulsion and charging", F02B = "Internal-combustion piston engines")
if (!any(pat$classification_code %in% names(subclasses))) stop("Patent observations carry no CPC subclass codes in classification_code.")
pc <- pat[pat$classification_code %in% names(subclasses), ]
pc <- data.frame(geo_id = pc$geo_id, period = as.integer(pc$period), scope = pc$classification_code, value = as.numeric(pc$value))
pt <- pat[is.na(pat$classification_code), ]
pt <- data.frame(geo_id = pt$geo_id, period = as.integer(pt$period), value = as.numeric(pt$value))
spec <- cs_patent_specialization(pc, pt)
spec_c <- spec[spec$geo_id %in% countries & spec$period >= 1990 & spec$period <= 2021, ]
spec_c$label <- paste(spec_c$scope, subclasses[spec_c$scope])
wcsv(spec_c[, setdiff(names(spec_c), "label")], "patent_specialization_by_subclass.csv")
p2 <- ggplot(spec_c, aes(period, specialization, colour = geo_id)) + geom_hline(yintercept = 1, colour = "grey60") +
  geom_line() + facet_wrap(~ label, scales = "free_y", ncol = 3) +
  labs(title = "Extensibility demo: US patent grants, inventor-country specialization by CPC subclass",
       subtitle = "Fractional counts by filing year; (country share of the subclass) / (country share of all grants). Filing years after 2021 are truncated by grant lags.",
       x = "Filing year", y = "Specialization (1 = average)", colour = NULL, caption = note) +
  theme_minimal(base_size = 8)
ggsave(file.path(d, "X2_patent_specialization.png"), p2, width = 12, height = 9, dpi = 150, bg = "white")

# --- 4. Country extension: industry structure and productivity (OECD STAN) -----------------------------------
# Within-country ratios only (STAN is in national currency; no PPP conversion). All STAN countries are drawn in
# grey as context; the --countries are highlighted. Skipped with a message if the STAN fetcher has not run.
stan_file <- file.path(cs_path(cfg, "observations"), "oecd_stan.csv.gz")
if (!file.exists(stan_file)) {
  message("OECD STAN observations missing: run scripts/capability_space/fetch_oecd_stan.R for X3/X4.")
} else {
  stan <- as.data.frame(read_obs("oecd_stan", c("indicator_id", "geo_id", "classification_code", "period", "value",
                                                "status")))
  stan$value <- suppressWarnings(as.numeric(stan$value))
  acts <- c(C29 = "C29 Motor vehicles, trailers and semi-trailers",
            C29_30 = "C29_30 Motor vehicles and other transport equipment",
            C27 = "C27 Electrical equipment", C26 = "C26 Computer, electronic and optical products")
  ratios <- cs_stan_ratios(stan, activities = names(acts), base_year = 2010)
  ratios <- ratios[ratios$year >= 1995, ]
  wcsv(ratios, "stan_ratios_by_country.csv")
  # What STAN cannot produce is reported, not hidden: e.g. no C29 value-added volume for KOR or JPN (they publish it
  # only for C29_30) and no GFCF by activity for KOR.
  cov <- cs_stan_ratio_coverage(ratios, sort(unique(stan$geo_id)), names(acts))
  wcsv(cov, "stan_ratio_coverage.csv")
  gaps <- function(ratio, act) {
    g <- cov$geo_id[cov$ratio == ratio & cov$activity == act & cov$n_years == 0]
    if (length(g)) paste0(act, " ", ratio, " not published for ", paste(g, collapse = ", ")) else NULL
  }
  gap_note <- paste(c(unlist(lapply(names(acts), function(a) gaps("lp_index", a)))), collapse = "; ")
  ratios$activity_label <- factor(unname(acts[ratios$activity]), levels = unname(acts))
  lp <- ratios[ratios$ratio == "lp_index" & !is.na(ratios$value), ]
  p3 <- ggplot(lp, aes(year, value, group = geo_id)) +
    geom_hline(yintercept = 100, colour = "grey70") +
    geom_line(data = lp[!lp$geo_id %in% countries, ], colour = "grey80", linewidth = 0.4) +
    geom_line(data = lp[lp$geo_id %in% countries, ], aes(colour = geo_id), linewidth = 0.9) +
    facet_wrap(~ activity_label, ncol = 2, scales = "free_y") +
    labs(title = sprintf("Extensibility demo: labour productivity by industry, %s against OECD STAN peers",
                         paste(countries, collapse = " and ")),
         subtitle = paste0("Value-added volume per person employed, 2010 = 100 within each country (grey: other STAN countries). Growth, not levels: STAN has no currency conversion.\n",
                           if (nzchar(gap_note)) paste0("Missing from a panel because STAN does not publish it: ", gap_note, ".") else ""),
         x = NULL, y = "Index, 2010 = 100", colour = NULL,
         caption = "Source: OECD STAN 2025 edition (ISIC Rev. 4). Many cells are OECD estimates (ingredient_status in stan_ratios_by_country.csv). Architecture demonstration.") +
    theme_minimal(base_size = 9)
  ggsave(file.path(d, "X3_stan_labour_productivity.png"), p3, width = 12, height = 8, dpi = 150, bg = "white")
  # Drawn from 2000: SVK 1995-1998 (plant build-out on a small value-added base) reaches an investment rate of about
  # 900% and a labour share near 150%, which flattens every other line. Those years stay in the CSV.
  sh <- ratios[ratios$activity == "C29" & ratios$ratio != "lp_index" & !is.na(ratios$value) & ratios$year >= 2000, ]
  sh$ratio_label <- c(va_share_mfg = "Share of manufacturing value added (%)", emp_share_mfg = "Share of manufacturing employment (%)",
                      labour_share = "Labour share: compensation / value added (%)", invest_rate = "Investment rate: GFCF / value added (%)")[sh$ratio]
  gap4 <- paste(unlist(lapply(c("va_share_mfg", "emp_share_mfg", "labour_share", "invest_rate"), gaps, act = "C29")),
                collapse = "; ")
  p4 <- ggplot(sh, aes(year, value, group = geo_id)) +
    geom_line(data = sh[!sh$geo_id %in% countries, ], colour = "grey80", linewidth = 0.4) +
    geom_line(data = sh[sh$geo_id %in% countries, ], aes(colour = geo_id), linewidth = 0.9) +
    facet_wrap(~ ratio_label, ncol = 2, scales = "free_y") +
    labs(title = "Extensibility demo: motor vehicles (ISIC C29) in each country's manufacturing",
         subtitle = paste0("Within-country ratios, current prices or persons; grey: other STAN countries. Descriptive context, not a capability measure.\nDrawn from 2000; SVK 1995-98 (investment up to 9x value added during plant build-out) is in stan_ratios_by_country.csv.",
                           if (nzchar(gap4)) paste0("\nNot published by STAN: ", gap4, ".") else ""),
         x = NULL, y = NULL, colour = NULL,
         caption = "Source: OECD STAN 2025 edition. C29 approximates NAICS 3361-3363 (data/capability_space/concordances/isic4_naics_stan.csv).") +
    theme_minimal(base_size = 9)
  ggsave(file.path(d, "X4_stan_motor_vehicles_structure.png"), p4, width = 11, height = 7.5, dpi = 150, bg = "white")
  cat("STAN ratio coverage for the highlighted countries (years with a value):\n")
  print(cov[cov$geo_id %in% countries & cov$activity %in% c("C29", "C29_30"),
            c("geo_id", "activity", "ratio", "n_years", "first_year", "last_year", "share_estimated")], row.names = FALSE)
}

# --- 5. Technology extension: grid power electronics as a data pilot (backlog #19) -------------------------
# The US industries and HS6 codes of the grid power-electronics scope (a subset of grid_activities.yml), through the same
# fetchers as the auto pilot: industry structure (Census ASM), import penetration (Census NAICS trade over ASM and
# Economic Census shipments) and partner shares of US imports (Census HS6). Descriptive only; the NAICS codes are
# broader than grid power electronics (335999 also holds UPS and other electrical equipment, 335311 all
# transformers), and that caveat is printed on every chart.
gpe_naics <- c("335311", "335313", "335999")
gpe_lab <- c("335311" = "335311 Transformers (power, distribution, specialty)",
             "335313" = "335313 Switchgear and switchboard apparatus",
             "335999" = "335999 All other electrical equipment (incl. static converters, inverters, UPS)")
rd <- function(src, inds, codes = NULL) {
  f <- file.path(cs_path(cfg, "observations"), paste0(src, ".csv.gz"))
  if (!file.exists(f)) stop("Missing observations: ", f)
  x <- data.table::fread(f, colClasses = "character", showProgress = FALSE,
         select = c("indicator_id", "geo_id", "classification_code", "classification_version", "counterpart_geo_id",
                    "period", "value", "status", "unit"))
  x <- x[x$indicator_id %in% inds & (is.null(codes) | x$classification_code %in% codes), ]
  x$value <- suppressWarnings(as.numeric(x$value)); x$year <- as.integer(x$period)
  as.data.frame(x)
}
# ASM: national rows; where a year is published on two NAICS bases keep the one matching the year's basis (as G1).
asm <- rd("census_asm", c("census_asm.shipments", "census_asm.value_added", "census_asm.employment"), gpe_naics)
asm <- asm[asm$geo_id == "USA", ]
asm$vnum <- as.integer(gsub("[^0-9]", "", asm$classification_version))
asm <- asm[!is.na(asm$vnum) & asm$vnum <= asm$year, ]
asm <- asm[order(asm$indicator_id, asm$classification_code, asm$year, -asm$vnum), ]
asm <- asm[!duplicated(asm[, c("indicator_id", "classification_code", "year")]), ]
x5 <- data.frame(naics_code = asm$classification_code, year = asm$year, indicator_id = asm$indicator_id,
                 value = asm$value, status = asm$status, naics_version = asm$classification_version, unit = asm$unit)
wcsv(x5[order(x5$indicator_id, x5$naics_code, x5$year), ], "grid_industry_structure.csv")
x5p <- x5[!is.na(x5$value), ]
x5p$panel <- c(census_asm.shipments = "Shipments, $bn (current)", census_asm.value_added = "Value added, $bn (current)",
               census_asm.employment = "Employees, thousands")[x5p$indicator_id]
x5p$v <- ifelse(x5p$indicator_id == "census_asm.employment", x5p$value / 1e3, x5p$value / 1e6)   # ASM $1,000 -> $bn
x5p$label <- unname(gpe_lab[x5p$naics_code])
p5 <- ggplot(x5p, aes(year, v, colour = label)) + geom_line(linewidth = 0.8) + geom_point(size = 0.9) +
  scale_x_continuous(breaks = c(2002, 2006, 2010, 2014, 2018, 2021)) +
  facet_wrap(~ panel, ncol = 3, scales = "free_y") +
  labs(title = "Grid power-electronics extension: US industry structure, 2002-2021 (Census ASM)",
       subtitle = "The NAICS codes are broader than grid power electronics: 335999 also holds UPS and other electrical equipment; 335311 all transformers.\nASM ended with 2021 (replaced by the Annual Integrated Economic Survey); 2017 is an Economic Census year with no ASM, so lines bridge it.",
       x = NULL, y = NULL, colour = NULL, caption = "Source: Census Annual Survey of Manufactures (census_asm); NAICS basis of each year. Architecture demonstration.") +
  theme_minimal(base_size = 9) + theme(legend.position = "bottom", legend.direction = "vertical")
ggsave(file.path(d, "X5_grid_industry_structure.png"), p5, width = 12, height = 5.5, dpi = 150, bg = "white")

# Import penetration: imports / (shipments - exports + imports), ASM (to 2021) and Economic Census (2017, 2022)
tn <- rd("census_trade_naics", c("trade_naics.imports_consumption", "trade_naics.exports_total"), gpe_naics)
tn <- tn[tn$counterpart_geo_id == "WLD", ]
miss_tn <- setdiff(gpe_naics, unique(tn$classification_code))
if (length(miss_tn)) message("No Census NAICS trade for: ", paste(miss_tn, collapse = ", "), " (rerun fetch_trade.R --only=naics)")
tr <- merge(tn[tn$indicator_id == "trade_naics.imports_consumption", c("classification_code", "year", "value", "classification_version")],
            tn[tn$indicator_id == "trade_naics.exports_total", c("classification_code", "year", "value")],
            by = c("classification_code", "year"), all = TRUE, suffixes = c("_imp", "_exp"))
names(tr) <- c("naics_code", "year", "imports", "trade_version", "exports")
ecn <- rd("census_ecn", "census_ecn.shipments", gpe_naics)
ecn <- ecn[ecn$geo_id == "USA", ]; ecn <- ecn[!duplicated(ecn[, c("classification_code", "year")]), ]
den <- rbind(
  data.frame(naics_code = asm$classification_code, year = asm$year, shipments = asm$value * 1e3,
             shipments_version = asm$classification_version, denominator_source = "Census ASM shipments")[asm$indicator_id == "census_asm.shipments", ],
  data.frame(naics_code = ecn$classification_code, year = ecn$year, shipments = ecn$value * 1e3,
             shipments_version = ecn$classification_version, denominator_source = "Census Economic Census shipments"))
x6 <- merge(tr, den, by = c("naics_code", "year"))
x6 <- if (nrow(x6)) cs_diag_industry_import_pen(x6) else x6
wcsv(x6[order(x6$naics_code, x6$denominator_source, x6$year), ], "grid_import_penetration.csv")
if (nrow(x6)) {
  x6p <- x6[!is.na(x6$import_penetration), ]
  x6p$label <- unname(gpe_lab[x6p$naics_code])
  p6 <- ggplot(x6p, aes(year, 100 * import_penetration, colour = label, shape = denominator_source)) +
    scale_x_continuous(breaks = seq(2013, 2022, 2)) +
    geom_line(data = x6p[x6p$denominator_source == "Census ASM shipments", ], linewidth = 0.7) + geom_point(size = 2) +
    labs(title = "Grid power-electronics extension: US import penetration by industry",
         subtitle = "Imports for consumption / (domestic shipments - exports + imports). Trade is product-based (HS->NAICS), shipments establishment-based;\ncomponents and flags in grid_import_penetration.csv. Lines: ASM (to 2021); points also Economic Census (2017, 2022).",
         x = NULL, y = "Import penetration, %", colour = NULL, shape = NULL,
         caption = "Source: Census international trade by NAICS; Census ASM and Economic Census. Import penetration is one indicator of competitive pressure. Architecture demonstration.") +
    theme_minimal(base_size = 9) + theme(legend.position = "bottom", legend.box = "vertical")
  ggsave(file.path(d, "X6_grid_import_penetration.png"), p6, width = 10, height = 6.5, dpi = 150, bg = "white")
}

# Partner shares of US general imports for the grid mapping's HS6 codes (HS code sets, not activities, so no code
# is counted twice).
gpe_partners <- c("CHN", "MEX", "KOR", "JPN", "TWN", "VNM", "THA", "MYS", "DEU", "CAN", "EU27")
gpe_groups <- list("850440 Static converters (inverters, rectifiers, chargers, UPS)" = "850440",
                   "850490 Parts of transformers and static converters" = "850490",
                   "854129 Transistors, 1 W or more (power devices)" = "854129",
                   "850421-850431 Transformers (liquid-dielectric, incl. large power; small dry-type)" = c("850421", "850422", "850423", "850431"))
th <- rd("census_trade_hs", "trade_hs.imports_general", unlist(gpe_groups))
th <- th[th$counterpart_geo_id %in% c(gpe_partners, "WLD"), ]
miss_hs <- setdiff(unlist(gpe_groups), unique(th$classification_code))
if (length(miss_hs)) message("No Census HS6 rows for: ", paste(miss_hs, collapse = ", "), " (rerun fetch_trade.R --only=hs)")
grp_of <- setNames(rep(names(gpe_groups), lengths(gpe_groups)), unlist(gpe_groups))
th$group <- unname(grp_of[th$classification_code])
agg <- stats::aggregate(value ~ group + year + counterpart_geo_id, data = th[!is.na(th$value), ], FUN = sum)
names(agg)[3] <- "partner"
x7 <- if (nrow(agg)) cs_diag_industry_partner_shares(agg, partners = gpe_partners, overlapping = "EU27") else agg
x7$note <- ifelse(x7$partner == "EU27", "EU27 includes DEU (excluded from 'Other' residual)",
                  ifelse(x7$recorded, "", "no recorded trade (API omits zero cells)"))
wcsv(x7[order(x7$group, x7$partner, x7$year), ], "grid_partner_import_shares.csv")
if (nrow(x7)) {
  x7p <- x7[x7$total > 0 & x7$partner != "EU27", ]
  p7 <- ggplot(x7p, aes(year, 100 * share, colour = partner)) + geom_line(linewidth = 0.7) +
    facet_wrap(~ group, ncol = 2) +
    scale_colour_manual(values = c(CHN = "#d7301f", MEX = "#1b9e77", KOR = "#7570b3", JPN = "#1b6ca8", TWN = "#e7298a",
                                   VNM = "#66a61e", THA = "#a6761d", MYS = "#17becf", DEU = "#666666", CAN = "#e6ab02", "Other (rest of world)" = "#bbbbbb"), name = NULL) +
    scale_x_continuous(breaks = seq(2013, 2025, 2)) +
    labs(title = "Grid power-electronics extension: partner shares of US imports, 2013-2025",
         subtitle = "Share of US general imports (customs value) for the HS6 codes in the grid mapping. Country of origin, not owner nationality.\n850440 and 854129 also serve EVs, data centres and consumer electronics: the codes cannot isolate grid use.",
         x = NULL, y = "Share of US imports, %",
         caption = "Source: Census international trade by HS6 (trade_hs.imports_general; HS2012 2013-16, HS2017 2017-21, HS2022 2022+). Architecture demonstration.") +
    theme_minimal(base_size = 9) + theme(legend.position = "bottom") + guides(colour = guide_legend(nrow = 1))
  ggsave(file.path(d, "X7_grid_partner_import_shares.png"), p7, width = 11, height = 7.5, dpi = 150, bg = "white")
}
cat("Grid extension: structure rows", nrow(x5), "; import penetration rows", nrow(x6), "; partner-share rows", nrow(x7), "\n")
cat("Wrote", d, "\n")
