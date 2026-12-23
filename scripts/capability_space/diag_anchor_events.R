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
# --- Further designs: pre-trend-matched counties and commuting zones -----------------------------------------------
# The same-state comparison above leaves the pre-trends visible. Further descriptive designs are reported next to it,
# never pooled with it. In every matched design each event gets the 10 comparison units whose pre-period index path
# (rel_years -5..-2) is closest, among units of similar size (0.25x-4x the event unit's base-year level):
#   (b) counties, national pool, excluding counties in the event county's own commuting zone (exposed neighbours);
#   (c) counties, pool restricted to the event's Census region (keeps regional deindustrialization in the comparison);
#   (d) commuting zones (2020 ERS CZs): an event is clean only if no other plant event occurs in its CZ within 5 years;
#       comparison CZs contain no listed plant county and no NAICS 3361 county. These comparison CZs are all smaller,
#       non-metro labour markets, while most event CZs are metro areas, so (d) is a weak comparison;
#   (e) as (b) but only for events that are also clean at CZ level, to separate design from event composition.
# A placebo runs design (b) on pseudo-events in comparison counties at the real event years.
summ_of <- function(paths) rbindlist(lapply(split(paths, paths$outcome), function(p) {
  s <- as.data.table(cs_anchor_event_summary(as.data.frame(p))); if (nrow(s)) s[, outcome := p$outcome[1]]; s
}), fill = TRUE)
k_match <- 10
cw <- fread(file.path(cs_path(cfg, "concordances"), "county_cz2020.csv"), colClasses = "character")
cz_of <- setNames(cw$cz2020, cw$county_fips)
region_of <- function(units) setNames(unname(CS_CENSUS_REGION[substr(units, 1, 2)]), units)
own_cz <- function(e) cw$county_fips[cw$cz2020 %in% cz_of[e$unit]]
run_matched <- function(evs, pnl, pool, unit_col, design, ...) {
  res <- lapply(names(pnl), function(nm) {
    pn <- as.data.frame(pnl[[nm]][, .(unit = get(unit_col), year, value)])
    p <- cs_anchor_event_paths_matched(evs, pn, pool, window = c(-5, 8), pre = c(-5, -2), k = k_match, ...)
    list(paths = if (nrow(p)) as.data.table(p)[, outcome := nm] else data.table(),
         dropped = if (nrow(attr(p, "dropped"))) as.data.table(attr(p, "dropped"))[, outcome := nm] else data.table(),
         matches = if (nrow(attr(p, "matches"))) as.data.table(attr(p, "matches"))[, outcome := nm] else data.table())
  })
  lapply(c(paths = "paths", dropped = "dropped", matches = "matches"), function(x)
    rbindlist(lapply(res, `[[`, x), fill = TRUE)[, design := design])
}
ev_cty <- transform(use, unit = county_fips)
all_units <- unique(unlist(lapply(panels, function(p) p$county_fips)))
D <- list()
D$b <- run_matched(ev_cty, panels, comparison, "county_fips", "Counties vs 10 pre-trend-matched counties (national)", exclude = own_cz)
D$c <- run_matched(ev_cty, panels, comparison, "county_fips", "Counties vs 10 pre-trend-matched counties (same Census region)",
                   exclude = own_cz, group = region_of(all_units))

evz <- merge(ev, cw[, .(county_fips, cz2020)], by = "county_fips", all.x = TRUE)[!is.na(cz2020)]
evz <- as.data.table(cs_anchor_clean_events(as.data.frame(evz[, .(plant_id, plant_name, county_fips = cz2020, event_type, event_year,
                                                                  in_data, excluded_reason)]), buffer = 5))
setnames(evz, "county_fips", "cz2020")
evz[, used := clean & in_data & !nzchar(excluded_reason)]
wcsv(evz[order(event_type, event_year)], "J4_cz_events.csv")
cz_panels <- lapply(panels, function(pn) as.data.table(cs_cz_aggregate_panel(as.data.frame(pn[, .(county_fips, year, value)]), cw)))
bad_cz <- unique(cw[county_fips %in% c(plant_counties, any3361), cz2020])
cz_pool <- setdiff(unique(cw$cz2020), bad_cz)
D$d <- run_matched(as.data.frame(evz[used == TRUE, .(unit = cz2020, plant_id, event_type, event_year)]), cz_panels, cz_pool, "cz2020",
                   "Commuting zones vs 10 pre-trend-matched CZs")
cz_clean_ids <- evz[used == TRUE, paste(plant_id, event_type)]
D$e <- run_matched(ev_cty[paste(ev_cty$plant_id, ev_cty$event_type) %in% cz_clean_ids, ], panels, comparison, "county_fips",
                   "Counties vs 10 matched counties, CZ-clean events only", exclude = own_cz)
for (x in c("paths", "dropped", "matches")) wcsv(rbindlist(lapply(D, `[[`, x), fill = TRUE), sprintf("J4_matched_%s.csv", x))

# Placebo for design (b): pseudo-events in comparison counties of similar size at the real event years (fixed seed,
# up to 25 draws per real event and outcome), matched exactly as (b). A matching artefact would show up as a non-zero placebo gap.
set.seed(20261220)
plac <- rbindlist(lapply(names(panels), function(nm) {
  pn <- as.data.frame(panels[[nm]][, .(unit = county_fips, year, value)])
  # pseudo-events are drawn among comparison counties of similar size to the real event county in its base year
  # (0.25x-4x), since small counties are far noisier than the large counties that host assembly plants
  base_of <- function(u, y) { v <- pn$value[pn$unit %in% u & pn$year == y]; names(v) <- pn$unit[pn$unit %in% u & pn$year == y]; v }
  pse <- do.call(rbind, lapply(seq_len(nrow(ev_cty)), function(i) {
    y0 <- ev_cty$event_year[i] - 1
    eb <- base_of(ev_cty$county_fips[i], y0)
    if (!length(eb) || is.na(eb) || eb <= 0) return(NULL)
    cb <- base_of(comparison, y0); cand <- names(cb)[!is.na(cb) & cb >= 0.25 * eb & cb <= 4 * eb]
    if (length(cand) < 5) return(NULL)
    u <- sample(cand, min(25, length(cand)))
    data.frame(unit = u, plant_id = paste0("placebo_", i, "_", seq_along(u)), event_type = ev_cty$event_type[i],
               event_year = ev_cty$event_year[i])
  }))
  if (is.null(pse)) return(data.table())
  p <- cs_anchor_event_paths_matched(pse, pn, comparison, window = c(-5, 8), pre = c(-5, -2), k = k_match,
                                     exclude = function(e) c(e$unit, own_cz(e)))
  if (nrow(p)) as.data.table(p)[, outcome := nm] else data.table()
}), fill = TRUE)
# The real lines are medians over n events, so the yardstick is the distribution of the median of n placebo events:
# 1,000 random draws of n pseudo-events (n = the real event count in design (b) at that outcome x event type x year).
nb <- summ_of(D$b$paths)[, .(outcome, event_type, rel_year, n = n_events)]
plac_s <- merge(plac[!is.na(gap)], nb, by = c("outcome", "event_type", "rel_year"))[
  , {g <- gap; nn <- n[1]; meds <- replicate(1000, stats::median(sample(g, min(nn, length(g)))))
     .(n_real_events = nn, n_pseudo_events = length(g), placebo_median = stats::median(g),
       median_of_n_p05 = stats::quantile(meds, 0.05), median_of_n_p95 = stats::quantile(meds, 0.95))},
  by = .(outcome, event_type, rel_year)]
wcsv(plac_s[order(outcome, event_type, rel_year)], "J4_placebo_summary.csv")

key_out <- c("All-industry employment", "Manufacturing employment", "Non-auto manufacturing establishments, to 2016")
lvl <- c("Counties vs same-state comparison counties", unique(unlist(lapply(D, function(x) x$paths$design[1]))))
cmp <- rbindlist(c(list(summ[, design := lvl[1]]), lapply(D, function(x) summ_of(x$paths)[, design := x$paths$design[1]])), fill = TRUE)
cmp <- cmp[outcome %in% key_out & n_events >= 3]
cmp[, outcome := factor(outcome, levels = key_out)][, design := factor(design, levels = lvl)]
wcsv(cmp, "J4_design_comparison.csv")
plac_line <- plac_s[outcome %in% key_out][, `:=`(outcome = factor(outcome, levels = key_out))]
n_lab <- cmp[rel_year == 3, .(n = paste(n_events, collapse = "/")), by = .(design, event_type)]
pc2 <- ggplot(cmp, aes(rel_year, median_gap, colour = design)) +
  geom_ribbon(data = plac_line, aes(x = rel_year, ymin = median_of_n_p05, ymax = median_of_n_p95), inherit.aes = FALSE, fill = "grey85", alpha = 0.6) +
  geom_hline(yintercept = 0, colour = "grey60") + geom_vline(xintercept = -0.5, colour = "grey80", linetype = 2) +
  geom_line(linewidth = 0.7) + geom_point(size = 0.9) + facet_grid(event_type ~ outcome, scales = "free_y") +
  scale_colour_manual(values = c("#7F8C8D", "#1B4965", "#5FA8D3", "#C0392B", "#E9A23B"), name = NULL) +
  labs(title = "Anchor role J4b: the same plant events under five comparison designs (median gap, index points)",
       subtitle = paste0("Matched designs pick, per event, the 10 similar-size comparison units with the closest pre-period path (rel. years -5 to -2), so pre-event gaps are near zero by construction.\n",
                         "Grey band: 5-95% range of the median of the same number of placebo events (similar-size comparison counties at the real event years,\n",
                         "matched like the national design). Event sets differ by design (counts in J4_design_comparison.csv; dropped events in J4_matched_dropped.csv).\n",
                         "Comparison CZs are all non-metro. All descriptive; none identifies a causal effect."),
       x = "Years relative to the event", y = "Median gap", caption = "Source: Census CBP; USDA ERS 2020 commuting zones; curated plant list. RMI NEIS Industrial Capability Space.") +
  theme_minimal(base_size = 9) + theme(legend.position = "bottom", legend.direction = "vertical")
ggsave(file.path(d, "J4b_design_comparison.png"), pc2, width = 12.5, height = 7.8, dpi = 150, bg = "white")
cat("Designs:", paste(names(D), vapply(D, function(x) uniqueN(x$paths$plant_id), 1L), sep = "=", collapse = " "),
    "; placebo pseudo-events:", uniqueN(plac$plant_id), "\n")

cat("J4 events:", nrow(ev), "total,", sum(ev$used), "used;", sum(nzchar(ev$excluded_reason)), "curated exclusions; comparison counties:", length(comparison), "\n")
print(summ[rel_year %in% c(0, 3, 5, 8), .(outcome, event_type, rel_year, n_events, median_gap = round(median_gap, 1),
                                          iqr = sprintf("%.1f to %.1f", q25_gap, q75_gap), share_negative = round(share_negative, 2))])
