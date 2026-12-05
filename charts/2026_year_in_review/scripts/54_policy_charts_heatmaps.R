# Chart family 5: 5D where countries place their industrial bets (heatmaps of IPS strength by country, technology and
# the six AIB supply-chain stages; relative prioritisation; stage focus). Reads ips_cells.csv and country_tech.csv.
# Usage: Rscript scripts/54_policy_charts_heatmaps.R   (POL_ONLY=<regex> renders a subset)
source(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])), "lib_render.R"))
source(yir_path("R", "policy_data.R")); source(yir_path("R", "policy_charts.R"))
FAMD <- "05_industrial_policy"
rend <- function(id, ...) if (!nzchar(Sys.getenv("POL_ONLY")) || grepl(Sys.getenv("POL_ONLY"), id)) yir_render(id, ...)
ips <- utils::read.csv(yir_processed(FAMD, "ips_cells.csv"), stringsAsFactors = FALSE)
ct <- utils::read.csv(yir_processed(FAMD, "country_tech.csv"), stringsAsFactors = FALSE)
ROWS <- setdiff(POL_ROWS, "EU")
TECH8 <- c("Batteries", "Solar", "Electric Grid", "Nuclear", "Critical minerals", "Wind", "Electric Vehicles", "Green Hydrogen")
TECH7 <- setdiff(TECH8, "Critical minerals")
STAGE_ABBR <- c(Extraction = "Ext", Refining = "Ref", Components = "Com", Assembly = "Asm", Deployment = "Dep", Recovery = "Rec")
SRC <- "Source: NEIS Industrial Policy Strength module (methodology 0.9.0; records from GTA NIPO Dec 2026 extract, IEA PAMS and statute, to Nov 30 2026)."
NOTE <- paste("Note: Strength (0-100) = need-weighted coverage of each cell's binding constraints by the policies in force; 60+ is 'high' in the",
              "index. It is not a measure of money or of outcomes; cells with no recorded policy score 0 ('no records', not proven absence).",
              "China scores low by design: leading, mature industries have few uncovered constraints. Record depth: US 123 records, others 10-55.",
              "Germany, France and Italy include EU-wide instruments.")
cm <- list(coverage = "19 IPS country sets x 11 technologies x 6 stages (Extraction, Refining, Components, Assembly, Deployment, Recovery)",
  vintage = "IPS 0.9.0, outputs 2026-11-30 (ipstrength 38bc8312)",
  caveats = c("Draft, unreviewed judgements outside the US Batteries/Solar/Grid pilot.", "Record depth differs by country.",
              "Strength is need-coverage: low strength can mean little remaining need (leaders) or unaddressed need."),
  event_link = "Moment 5: where 2026 national strategies concentrate (stages and technologies).",
  question_2027 = "Will upstream (Extraction, Refining) and Recovery cells, the weakest stages almost everywhere, attract operational instruments in 2027 (minerals reserves, price floors, offtake)?",
  data_quality = "medium", originality = "high")

# ---- Country x technology ---------------------------------------------------------------------------------------------
h <- ct[ct$tech %in% TECH8 & ct$country %in% ROWS, ]
h$country_lab <- pol_country_label(h$country); h$tech_lab <- pol_tech_label(h$tech)
best <- h[h$tech %in% TECH7, ]; best <- best[order(-best$strength), ][1:5, ]
tech_mean <- tapply(h$strength, h$tech, mean)
rend("05D_policy_bets_heatmap", FAMD, function() pol_heatmap(h, "tech_lab", "country_lab", "strength", pol_tech_label(TECH8), pol_country_label(ROWS),
       pol_strength_fill(), family = FAM, label_dark_above = 30), body_h = 5.6,
  title = "The US scores highest in seven of eight technologies, on the deepest record set",
  subtitle = "Industrial policy strength by country and technology (mean of six supply-chain stages, 0-100)",
  notes = NOTE, source = SRC, data = h,
  meta = c(cm, list(measures = "Mean IPS strength across six stages per country-technology pair.",
    finding = sprintf("Highest pairs: %s. Technology means: %s. Hydrogen and geothermal are weakest.",
                      paste(sprintf("%s %s %.0f", trimws(pol_country_label(best$country)), pol_tech_label(best$tech), best$strength), collapse = ", "),
                      paste(sprintf("%s %.0f", pol_tech_label(names(sort(-tech_mean))), sort(tech_mean, decreasing = TRUE)), collapse = ", ")),
    publication = TRUE, recommended = FALSE, variant_of = NULL, headline = "The US scores highest in seven of eight technologies, on the deepest record set")))

# ---- Faceted five priority technologies x six stages ----------------------------------------------------------------
cmc <- merge(ips, POL_CRITMIN_CELLS, by = c("tech", "stage"))
cms <- stats::aggregate(strength ~ country + stage, data = cmc, FUN = mean); cms$tech <- "Critical minerals"
st <- rbind(ips[ips$tech %in% POL_PRIORITY5, c("country", "tech", "stage", "strength")], cms[, c("country", "tech", "stage", "strength")])
st <- st[st$country %in% ROWS, ]
st$country_lab <- pol_country_label(st$country); st$stage_lab <- unname(STAGE_ABBR[st$stage])
st$facet <- factor(pol_tech_label(st$tech), levels = pol_tech_label(POL_PRIORITY5))
st$facet <- factor(sub("Critical\nminerals", "Crit.\nminerals", st$facet), levels = sub("Critical\nminerals", "Crit.\nminerals", levels(st$facet)))
stage_mean <- tapply(ips$strength[ips$tech %in% POL_CLEAN_TECHS], ips$stage[ips$tech %in% POL_CLEAN_TECHS], mean)
rend("05D_priority_tech_stages", FAMD, function() pol_stage_facets(st, pol_country_label(ROWS), pol_strength_fill(c(0, 80)), family = FAM) +
  ggplot2::theme(strip.clip = "off", plot.margin = ggplot2::margin(4, 22, 2, 8)), body_h = 5.6,
  title = "Policy is strongest at deployment and thinnest upstream and in recycling",
  subtitle = "Industrial policy strength by stage for the five priority technologies (Ext extraction, Ref refining, Com components, Asm assembly, Dep deployment, Rec recovery)",
  notes = c(NOTE, "Critical minerals = mean of the battery, EV and wind Extraction / Refining cells (rare-earth separation filed under both EVs and Wind)."),
  source = SRC, data = st,
  meta = c(cm, list(measures = "IPS strength per country x stage for batteries, solar, grid, nuclear and critical minerals.",
    finding = paste("Mean strength by stage (8 clean technologies, 19 countries):", paste(sprintf("%s %.0f", names(stage_mean), stage_mean)[order(match(names(stage_mean), POL_STAGES))], collapse = ", ")),
    publication = TRUE, recommended = FALSE, variant_of = NULL, headline = "Policy is strongest at deployment and thinnest upstream and in recycling")))

# Separate per-technology heatmaps with values (analytical).
for (t in POL_PRIORITY5) {
  s <- st[st$tech == t, ]; s$facet <- pol_tech_label(t)
  id <- paste0("05D_stage_heatmap_", tolower(gsub("[^A-Za-z]+", "_", t)))
  top <- s[order(-s$strength), ][1:3, ]
  rend(id, FAMD, function() pol_stage_facets(s, pol_country_label(ROWS), pol_strength_fill(c(0, 80)), family = FAM, show_values = TRUE, text_size = 6.5), body_h = 5.4,
    title = sprintf("%s: policy strength by country and supply-chain stage", gsub("\n", " ", pol_tech_label(t))),
    subtitle = "IPS strength (0-100) per country and stage", notes = NOTE, source = SRC, data = s,
    meta = c(cm, list(measures = sprintf("IPS strength by country x stage, %s.", t),
      finding = paste("Strongest cells:", paste(sprintf("%s %s %.0f", trimws(pol_country_label(top$country)), top$stage, top$strength), collapse = ", ")),
      publication = FALSE, variant_of = "05D_priority_tech_stages", headline = sprintf("%s by stage", t))))
}

# ---- Relative prioritisation (strength / the country's own mean over 7 technologies) ---------------------------------
r <- pol_relative(ct[ct$tech %in% TECH7 & ct$country %in% ROWS, ])
r$country_lab <- pol_country_label(r$country); r$lr <- log2(pmax(r$relative, 1 / 8))
rel_fill <- ggplot2::scale_fill_gradientn(colours = YIR_DIV, limits = c(-2, 2), oob = scales::squish, name = "Strength relative to the country's own average",
  breaks = c(-2, -1, 0, 1, 2), labels = c("1/4x", "1/2x", "1x", "2x", "4x"),
  guide = ggplot2::guide_colourbar(barwidth = grid::unit(1.8, "in"), barheight = grid::unit(0.12, "in"), title.position = "top"))
topr <- r[r$strength >= 10, ]; topr <- topr[order(-topr$relative), ][1:6, ]
rend("05D_relative_prioritisation", FAMD, function() pol_heatmap(r, "tech", "country_lab", "lr", TECH7, pol_country_label(ROWS), rel_fill, family = FAM,
       label_fmt = function(v) sprintf("%.1fx", 2^v), label_dark_above = 1.2, text_size = 6) +
       ggplot2::scale_x_discrete(position = "top", labels = pol_tech_label), body_h = 5.6,
  title = "Relative to their own average, countries do pick favourites",
  subtitle = "Each technology's strength divided by the country's mean across seven technologies (1x = the country's average)",
  notes = c(NOTE, "Relative prioritisation separates focus from absolute strength: a low-strength country can still favour one technology strongly."),
  source = SRC, data = r,
  meta = c(cm, list(measures = "Within-country relative prioritisation (strength / country mean).",
    finding = paste("Most pronounced favourites (strength >= 10):", paste(sprintf("%s %s %.1fx", trimws(pol_country_label(topr$country)), pol_tech_label(topr$tech), topr$relative), collapse = ", ")),
    publication = FALSE, variant_of = "05D_policy_bets_heatmap", headline = "Relative to their own average, countries do pick favourites")))

# ---- Stage focus: share of each country's summed strength by stage (8 clean technologies) ----------------------------
sf <- stats::aggregate(strength ~ country + stage, data = ips[ips$tech %in% POL_CLEAN_TECHS & ips$country %in% ROWS, ], FUN = sum)
sf <- do.call(rbind, lapply(split(sf, sf$country), function(x) { x$share <- x$strength / sum(x$strength); x }))
sf$country_lab <- pol_country_label(sf$country)
stage_cols <- c(Extraction = YIR_COL[["coal"]], Refining = YIR_COL[["rose"]], Components = YIR_COL[["accent"]], Assembly = YIR_COL[["solar"]],
                Deployment = YIR_COL[["blue"]], Recovery = YIR_COL[["green"]])
dep <- sf[sf$stage == "Deployment", ]; dep <- dep[order(-dep$share), ]
rend("05D_stage_focus", FAMD, function() pol_stack(sf, "stage", POL_STAGES, stage_cols, family = FAM, ylevels = pol_country_label(ROWS),
       xlab = "Share of the country's summed strength across 8 clean technologies"), body_h = 5.2,
  title = "Deployment carries the largest share of policy strength in most countries",
  subtitle = "Distribution of policy strength across the six supply-chain stages, by country (8 clean technologies)",
  notes = NOTE, source = SRC, data = sf,
  meta = c(cm, list(measures = "Share of each country's summed IPS strength by stage.",
    finding = sprintf("Deployment share highest in %s; lowest in %s.", paste(sprintf("%s %.0f%%", trimws(pol_country_label(dep$country[1:3])), 100 * dep$share[1:3]), collapse = ", "),
                      paste(sprintf("%s %.0f%%", trimws(pol_country_label(tail(dep$country, 3))), 100 * tail(dep$share, 3)), collapse = ", ")),
    publication = FALSE, variant_of = "05D_priority_tech_stages", headline = "Deployment carries the largest share of policy strength in most countries")))
