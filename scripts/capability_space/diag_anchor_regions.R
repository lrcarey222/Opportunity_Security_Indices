# Industrial Capability Space, anchor role J2: regional dependence on the auto industry.
# Bounds county auto employment (NAICS 3361+3362+3363) from CBP establishment counts by size class where CBP
# withholds the employment cell (R/capability_space/cs_anchor_regions.R), then reports how many counties are
# certainly / possibly auto-dependent at several thresholds. Intervals only; nothing imputed.
#
# Reads: normalized/census_cbp_county_totals/cbp_county_sizeclass.csv.gz and observations census_cbp (county
# employment cells) and census_cbp_county_totals (county totals). Run after
#   Rscript scripts/capability_space/fetch_census_structure.R --only=cbp,cbp_county_totals,cbp_county_sizeclass
# Writes outputs/capability_space/diagnostics/J_anchor_role/J2_*.
# Run: Rscript scripts/capability_space/diag_anchor_regions.R

local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]))) else getwd()
  source(file.path(here, "..", "utils", "capability_space_io.R"))
})
root <- cs_find_root(); cfg <- cs_config(root); cs_source_engine(root)
suppressPackageStartupMessages({ library(data.table); library(ggplot2) })
d <- cs_path(cfg, "diagnostics", "J_anchor_role"); dir.create(d, recursive = TRUE, showWarnings = FALSE)
wcsv <- function(df, name) fwrite(df, file.path(d, name), na = "")

szf <- cs_path(cfg, "normalized", "census_cbp_county_totals", "cbp_county_sizeclass.csv.gz")
if (!file.exists(szf)) stop("Missing ", szf, ": run fetch_census_structure.R --only=cbp_county_sizeclass")
sz <- fread(szf, colClasses = c(year = "integer", naics = "character", state = "character", county = "character",
                                empszes = "character", size_label = "character", estab = "numeric"))
obs_read <- function(src, ind, codes) {
  x <- fread(cs_path(cfg, "observations", paste0(src, ".csv.gz")), colClasses = "character",
             select = c("indicator_id", "geo_id", "geo_level", "classification_code", "period", "value", "status"))
  x <- x[geo_level == "county" & indicator_id == ind & classification_code %in% codes]
  x[, `:=`(state = substr(geo_id, 8, 9), county = substr(geo_id, 10, 12), year = as.integer(period),
           value = suppressWarnings(as.numeric(value)))]
  x[]
}
rep <- obs_read("census_cbp", "census_cbp.employment", c("3361", "3362", "3363"))
reported <- rep[status == "reported", .(year, naics = classification_code, state, county, emp = value)]
tot <- obs_read("census_cbp_county_totals", "cbp_cty.employment", c("00", "31-33"))
tot[status != "reported", value := NA_real_]
totals <- dcast(tot, year + state + county ~ classification_code, value.var = "value", fun.aggregate = function(v) v[1])
setnames(totals, c("00", "31-33"), c("total_emp", "mfg_emp"))

b <- as.data.table(cs_anchor_auto_bounds(as.data.frame(sz), as.data.frame(reported), as.data.frame(totals)))

# Arithmetic check: after aggregate classes are dropped, the leaf classes must sum to the all-establishments count
# wherever CBP publishes it for the same county x code x year.
rg <- cs_anchor_size_range(sz$size_label)
szr <- cbind(as.data.frame(sz), rg)
leaf <- as.data.table(cs_anchor_leaf_classes(szr))
lsum <- leaf[, .(leaf_estab = sum(estab)), by = .(year, naics, state, county)]
allr <- as.data.table(szr)[is.na(lower) & grepl("^All", size_label), .(year, naics, state, county, all_estab = estab)]
lc <- merge(lsum, allr, by = c("year", "naics", "state", "county"))
leaf_chk <- lc[, .(n_compared = .N, n_equal = sum(leaf_estab == all_estab)), by = year][order(year)]
wcsv(leaf_chk, "J2_leaf_class_sum_check.csv")
if (any(leaf_chk$n_equal < leaf_chk$n_compared)) warning("Leaf size classes do not sum to the published total in some cells")
b[, county_fips := paste0(state, county)]
setcolorder(b, c("year", "county_fips", "state", "county"))
wcsv(b, "J2_county_auto_employment_bounds.csv")

# Coverage check: the county intervals must bracket the national CBP total for 3361-3363 (sum of reported codes). The
# intervals are wide, so this detects missing counties (as from 2017), not small errors in the arithmetic (see the
# leaf-class check above).
nat <- fread(cs_path(cfg, "observations", "census_cbp.csv.gz"), colClasses = "character",
             select = c("indicator_id", "geo_level", "classification_code", "period", "value", "status"))
nat <- nat[geo_level == "country" & indicator_id == "census_cbp.employment" & classification_code %in% c("3361", "3362", "3363") &
             status == "reported", .(national_emp = sum(as.numeric(value)), n = .N), by = .(year = as.integer(period))][n == 3]
chk <- merge(b[, .(sum_lower = sum(lower), sum_upper = sum(upper[is.finite(upper)]), n_unbounded = sum(!is.finite(upper)),
                   n_counties = .N, n_exact = sum(exact)), by = year], nat[, .(year, national_emp)], by = "year", all.x = TRUE)
chk[, brackets := sum_lower <= national_emp & (n_unbounded > 0 | sum_upper >= national_emp)]
wcsv(chk, "J2_national_bracket_check.csv")
if (any(chk$brackets %in% FALSE)) warning("County bounds do not bracket the national total in: ", paste(chk$year[chk$brackets %in% FALSE], collapse = ", "))

# Only years whose county intervals bracket the national total are summarized. From 2017 CBP publishes county size
# classes only for disclosable cells (a few dozen rows nationally for 3361), so most plant counties cannot be bounded;
# 2012-2013 have no county size classes at all. Those years are listed, not counted.
ok_years <- chk[brackets %in% TRUE, year]
excl <- chk[!(year %in% ok_years), .(year, reason = fifelse(n_counties < 500,
  "CBP county size classes published only for disclosable cells (most plant counties missing)",
  "county bounds do not bracket the national total"))]
excl <- rbind(excl, data.table(year = setdiff(1998:2023, chk$year), reason = "no county size classes published"))
wcsv(excl[order(year)], "J2_years_not_bounded.csv")
bb <- b[year %in% ok_years]
s <- rbind(as.data.table(cs_anchor_dependence_summary(as.data.frame(bb), share = "mfg")),
           as.data.table(cs_anchor_dependence_summary(as.data.frame(bb), share = "total")))
wcsv(s, "J2_dependence_summary.csv")

sp <- s[share_of == "mfg"]
spl <- melt(sp, id.vars = c("year", "threshold"), measure.vars = c("counties_certain", "counties_possible", "counties_unknown_denominator"),
            variable.name = "kind", value.name = "counties")
lab <- c(counties_certain = "Certain (lower bound meets threshold)", counties_possible = "Possible (only upper bound does)",
         counties_unknown_denominator = "Unknown (county manufacturing employment withheld)")
spl[, kind := factor(lab[as.character(kind)], levels = rev(unname(lab)))]   # certain drawn at the base
spl[, thr := factor(sprintf("Auto >= %d%% of county manufacturing jobs", round(100 * threshold)),
                    levels = sprintf("Auto >= %d%% of county manufacturing jobs", round(100 * sort(unique(threshold)))))]
p <- ggplot(spl, aes(year, counties, fill = kind)) + geom_col(position = "stack", width = 0.85) +
  facet_wrap(~ thr, ncol = 3, scales = "free_y") +
  scale_fill_manual(values = c("Certain (lower bound meets threshold)" = "#1B4965", "Possible (only upper bound does)" = "#BFD7EA",
                               "Unknown (county manufacturing employment withheld)" = "#E0E0E0"), name = NULL) +
  labs(title = "Anchor role J2: US counties where the auto industry (NAICS 3361-3363) is a large share of manufacturing jobs",
       subtitle = "County auto employment is withheld for most plant counties, so it is bounded from establishment counts by size class (CBP).\n'Certain' counts only counties whose lower bound meets the threshold. Shown only for years whose county bounds bracket the national total\n(1998-2011, 2014-2016): CBP published no county size classes for 2012-13, and from 2017 only for disclosable cells (J2_years_not_bounded.csv).\n2014-2016 publish 1,000+ as one open class, so intervals are wider. Grey: counties whose manufacturing total is withheld (many in 2007-2014).\nCBP employment is noise-infused from 2007; J2_dependence_summary.csv also counts counties that clear the threshold by 5% (counties_certain_margin).",
       x = NULL, y = "Counties", caption = "Source: Census County Business Patterns (census_cbp, census_cbp_county_totals). Intervals, not estimates. RMI NEIS Industrial Capability Space.") +
  theme_minimal(base_size = 9) + theme(legend.position = "bottom")
ggsave(file.path(d, "J2_county_dependence.png"), p, width = 12, height = 6, dpi = 150, bg = "white")
# --- Commuting zones (2020 ERS): the same bounds summed to labour markets ------------------------------------------
# A CZ's manufacturing denominator is known only when every member county's is; a county withheld anywhere in the CZ
# makes the CZ share unknown (never imputed).
cw <- fread(file.path(cs_path(cfg, "concordances"), "county_cz2020.csv"), colClasses = "character")
# CZ denominators come from every member county's totals, not only from the counties with auto establishments.
tot_cz <- as.data.frame(totals[, .(county_fips = paste0(state, county), year, mfg_emp, total_emp)][!endsWith(county_fips, "999")])
bz <- as.data.table(cs_cz_aggregate_bounds(as.data.frame(bb), cw, tot_cz))
bz <- merge(bz, unique(cw[, .(cz2020, cz_name)])[!duplicated(cz2020)], by = "cz2020", all.x = TRUE)
setcolorder(bz, c("year", "cz2020", "cz_name"))
wcsv(bz[order(year, cz2020)], "J2_cz_auto_employment_bounds.csv")
sz_cz <- rbind(as.data.table(cs_anchor_dependence_summary(as.data.frame(bz), share = "mfg")),
               as.data.table(cs_anchor_dependence_summary(as.data.frame(bz), share = "total")))
setnames(sz_cz, c("counties_certain", "counties_certain_margin", "counties_possible", "counties_unknown_denominator"),
         c("czs_certain", "czs_certain_margin", "czs_possible", "czs_unknown_denominator"))
wcsv(sz_cz, "J2_cz_dependence_summary.csv")
top <- bz[year == max(bz$year) & !is.na(share_mfg_lower) & share_mfg_lower >= 0.25][order(-share_mfg_lower)]
wcsv(top[, .(year, cz2020, cz_name, auto_emp_lower = lower, auto_emp_upper = upper, mfg_emp, share_mfg_lower, share_mfg_upper)],
     "J2_cz_certain_25pct_latest.csv")
# Sensitivity: NAICS 3362 (bodies and trailers) includes recreational vehicles and truck trailers, which dominate some
# places (e.g. the South Bend-Elkhart CZ). The same bounds without 3362 (vehicle assembly 3361 + parts 3363 only):
b_core <- as.data.table(cs_anchor_auto_bounds(as.data.frame(sz[naics %in% c("3361", "3363")]),
                                              as.data.frame(reported[naics %in% c("3361", "3363")]), as.data.frame(totals)))
b_core[, county_fips := paste0(state, county)]
b_core <- b_core[year %in% ok_years]
bz_core <- as.data.table(cs_cz_aggregate_bounds(as.data.frame(b_core), cw, tot_cz))
sens <- rbind(as.data.table(cs_anchor_dependence_summary(as.data.frame(b_core), share = "mfg"))[, `:=`(unit = "county", codes = "3361+3363")],
              as.data.table(cs_anchor_dependence_summary(as.data.frame(bz_core), share = "mfg"))[, `:=`(unit = "commuting zone", codes = "3361+3363")],
              as.data.table(cs_anchor_dependence_summary(as.data.frame(bb), share = "mfg"))[, `:=`(unit = "county", codes = "3361-3363")],
              as.data.table(cs_anchor_dependence_summary(as.data.frame(bz), share = "mfg"))[, `:=`(unit = "commuting zone", codes = "3361-3363")])
wcsv(sens, "J2_sensitivity_excluding_3362.csv")
print(sens[year == 2016, .(unit, codes, threshold, certain = counties_certain, certain_margin = counties_certain_margin, floor = auto_emp_floor_in_certain)])
cat("J2 CZ:", nrow(bz), "CZ-years;", nrow(top), "CZs certainly >= 25% of manufacturing jobs in", max(bz$year), "\n")
print(sz_cz[share_of == "mfg" & year %in% c(1998, 2007, 2016)])

cat("J2:", nrow(b), "county-years;", sum(b$exact), "exact;", sum(!is.finite(b$upper)), "unbounded\n")
print(chk[year %in% c(2002, 2007, 2016, 2017, 2022)])
print(sp[year %in% c(1998, 2002, 2007, 2011, 2016)])
