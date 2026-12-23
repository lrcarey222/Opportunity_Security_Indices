# Industrial Capability Space, anchor role J4: county outcomes around assembly-plant openings and closures.
# Descriptive event study (R/capability_space/cs_anchor_events.R): each clean event county indexed to the year
# before the event and compared with the median of the same state's counties that never hosted an assembly plant.
# Not causal: plant siting and closure decisions are not random and comparison counties are matched on state only.
#
# Reads: data/capability_space/curated/us_light_vehicle_assembly_plants.csv + assembly_plants_county.csv; observations
# census_cbp_county_totals (00, 31-33) and census_cbp (county 3361-3363 establishments).
# Writes outputs/capability_space/diagnostics/J_anchor_role/J4_*.
# Run: Rscript scripts/capability_space/diag_anchor_events.R

local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]))) else getwd()
  source(file.path(here, "..", "utils", "capability_space_io.R"))
})
root <- cs_find_root(); cfg <- cs_config(root); cs_source_engine(root)
suppressPackageStartupMessages({ library(data.table); library(ggplot2) })
d <- cs_path(cfg, "diagnostics", "J_anchor_role"); dir.create(d, recursive = TRUE, showWarnings = FALSE)
wcsv <- function(df, name) fwrite(df, file.path(d, name), na = "")
cur <- cs_path(cfg, "curated")

plants <- fread(file.path(cur, "us_light_vehicle_assembly_plants.csv"), colClasses = "character")
pc <- fread(file.path(cur, "assembly_plants_county.csv"), colClasses = "character")
pl <- merge(plants[, .(plant_id, plant_name, start_production_year, closure_year)], pc[, .(plant_id, county_fips)], by = "plant_id")
ev <- rbind(pl[grepl("^[0-9]{4}$", start_production_year), .(plant_id, plant_name, county_fips, event_type = "opening", event_year = as.integer(start_production_year))],
            pl[grepl("^[0-9]{4}$", closure_year), .(plant_id, plant_name, county_fips, event_type = "closure", event_year = as.integer(closure_year))])
ev <- ev[!is.na(county_fips) & nzchar(county_fips)]
ev <- as.data.table(cs_anchor_clean_events(as.data.frame(ev), buffer = 5))
ev[, in_data := event_year >= 1999 & event_year <= 2023]   # base year (event - 1) must be in CBP 1998-2023
# Curated exclusions (unverified dates, same-site or adjacent-county replacements), kept visible with their reason.
exf <- file.path(cur, "assembly_plant_event_exclusions.csv")
exc <- if (file.exists(exf)) fread(exf, colClasses = "character") else data.table(plant_id = character(), event_type = character(), reason = character())
ev <- merge(ev, exc[, .(plant_id, event_type, excluded_reason = reason)], by = c("plant_id", "event_type"), all.x = TRUE)
ev[is.na(excluded_reason), excluded_reason := ""]
ev[, used := clean & in_data & !nzchar(excluded_reason)]
wcsv(ev[order(event_type, event_year)], "J4_events.csv")

rd <- function(src, ind, codes) {
  x <- fread(cs_path(cfg, "observations", paste0(src, ".csv.gz")), colClasses = "character",
             select = c("indicator_id", "geo_id", "geo_level", "classification_code", "period", "value", "status"))
  x <- x[geo_level == "county" & indicator_id == ind & classification_code %in% codes]
  x[, `:=`(county_fips = substr(geo_id, 8, 12), state = substr(geo_id, 8, 9), year = as.integer(period),
           value = fifelse(status %in% c("reported", "zero"), suppressWarnings(as.numeric(value)), NA_real_))]
  x[, .(county_fips, state, year, code = classification_code, value)]
}
tot_emp <- rd("census_cbp_county_totals", "cbp_cty.employment", c("00", "31-33"))
tot_est <- rd("census_cbp_county_totals", "cbp_cty.establishments", "31-33")
auto_est <- rd("census_cbp", "census_cbp.establishments", c("3361", "3362", "3363"))
# Establishment outcomes built from the auto codes stop in 2016. Through 2016 CBP publishes every county cell with at
# least one establishment, so an absent county x code is a zero; from 2017 cells with fewer than 3 establishments are
# not published, so absence is unknown and the outcomes would mix zeros with missing values.
est_years <- 1998:2016
grid <- CJ(county_fips = unique(tot_est$county_fips), year = est_years)
grid[, state := substr(county_fips, 1, 2)]
fill0 <- function(x) { m <- merge(grid, x, by = c("county_fips", "state", "year"), all.x = TRUE); m[is.na(value), value := 0]; m[] }
parts_panel <- fill0(auto_est[code == "3363" & year <= 2016, .(county_fips, state, year, value)])
ae <- fill0(auto_est[year <= 2016, .(value = sum(value, na.rm = TRUE)), by = .(county_fips, state, year)])
setnames(ae, "value", "auto_estab")
panels <- list(
  "All-industry employment" = tot_emp[code == "00", .(county_fips, state, year, value)],
  "Manufacturing employment" = tot_emp[code == "31-33", .(county_fips, state, year, value)],
  "Manufacturing establishments" = tot_est[, .(county_fips, state, year, value)],
  "Auto-parts establishments (3363), to 2016" = parts_panel[, .(county_fips, state, year, value)],
  "Non-auto manufacturing establishments, to 2016" = merge(tot_est[year <= 2016, .(county_fips, state, year, mfg = value)], ae,
                                                  by = c("county_fips", "state", "year"))[, .(county_fips, state, year, value = mfg - auto_estab)])
# Comparison pool: real counties (not CBP statewide xx999 pseudo-counties) that never hosted a listed assembly plant
# (including both candidate counties of a plant whose county is undetermined) and never had any NAICS 3361 (vehicle
# assembly, incl. heavy trucks) establishment in 1998-2023.
cand <- unlist(regmatches(pc$note, gregexpr("\\b[0-9]{5}\\b", pc$note))[!nzchar(pc$county_fips)])
plant_counties <- unique(c(pl$county_fips[nzchar(pl$county_fips)], cand))
any3361 <- unique(auto_est[code == "3361" & !is.na(value) & value > 0, county_fips])
all_counties <- unique(tot_emp$county_fips)
all_counties <- all_counties[!endsWith(all_counties, "999")]
comparison <- setdiff(all_counties, c(plant_counties, any3361))

use <- as.data.frame(ev[used == TRUE])
paths <- rbindlist(lapply(names(panels), function(nm) {
  p <- as.data.table(cs_anchor_event_paths(use, as.data.frame(panels[[nm]]), comparison, window = c(-5, 8)))
  if (nrow(p)) p[, outcome := nm]
  p
}), fill = TRUE)
wcsv(paths, "J4_event_paths.csv")
summ <- rbindlist(lapply(split(paths, paths$outcome), function(p) {
  s <- as.data.table(cs_anchor_event_summary(as.data.frame(p))); if (nrow(s)) s[, outcome := p$outcome[1]]; s
}), fill = TRUE)
setcolorder(summ, c("outcome", "event_type", "rel_year"))
wcsv(summ, "J4_event_summary.csv")

sp <- summ[n_events >= 3]
sp[, outcome := factor(outcome, levels = names(panels))]
p <- ggplot(sp, aes(rel_year, median_gap, colour = event_type, fill = event_type)) +
  geom_hline(yintercept = 0, colour = "grey60") + geom_vline(xintercept = -0.5, colour = "grey80", linetype = 2) +
  geom_ribbon(aes(ymin = q25_gap, ymax = q75_gap), alpha = 0.15, colour = NA) + geom_line(linewidth = 0.8) + geom_point(size = 1.2) +
  facet_wrap(~ outcome, ncol = 3, scales = "free_y") +
  scale_colour_manual(values = c(closure = "#C0392B", opening = "#1B4965"), name = NULL) +
  scale_fill_manual(values = c(closure = "#C0392B", opening = "#1B4965"), name = NULL) +
  labs(title = "Anchor role J4: county outcomes around US assembly-plant openings and closures (descriptive)",
       subtitle = sprintf("Event county index (year before event = 100) minus the median of same-state comparison counties (never a vehicle-assembly county); line = median, band = interquartile range.\nClean events (no other plant event in the county within 5 years; curated exclusions in J4_events.csv): %d closures, %d openings. Events per point vary by outcome and year (J4_event_summary.csv n_events); points need 3+.\nEstablishment outcomes built from the auto codes stop in 2016 (CBP stops publishing small county cells). Not causal: siting and closures are not random.",
                          uniqueN(paths[event_type == "closure", plant_id]), uniqueN(paths[event_type == "opening", plant_id])),
       x = "Years relative to the event", y = "Index-point gap vs comparison counties",
       caption = "Source: Census County Business Patterns (census_cbp_county_totals, census_cbp); curated plant list. Establishment counts are never suppressed; employment can be. RMI NEIS Industrial Capability Space.") +
  theme_minimal(base_size = 9) + theme(legend.position = "bottom")
ggsave(file.path(d, "J4_event_study.png"), p, width = 12, height = 7, dpi = 150, bg = "white")
cat("J4 events:", nrow(ev), "total,", sum(ev$used), "used;", sum(nzchar(ev$excluded_reason)), "curated exclusions; comparison counties:", length(comparison), "\n")
print(summ[rel_year %in% c(0, 3, 5, 8), .(outcome, event_type, rel_year, n_events, median_gap = round(median_gap, 1),
                                          iqr = sprintf("%.1f to %.1f", q25_gap, q75_gap), share_negative = round(share_negative, 2))])
