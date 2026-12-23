# US Industrial Policy Handbook 2027 research pack, Chapter 3 (US sector profiles): pure helpers for
# scripts/81_handbook_sector_profiles.R. No IO. Builds indicator rows, partner tables, evidence selections, fact-sheet
# plots and Markdown fragments from data frames the script has already read.
# Uses only underlying indicators (values, shares, counts, dollars). Never composite scores, postures or rankings.

HBP_SLUG <- c(Solar = "solar", Wind = "wind", Batteries = "batteries", `Electric Vehicles` = "electric_vehicles",
              `Electric Grid` = "electric_grid", Nuclear = "nuclear", Geothermal = "geothermal",
              `Green Hydrogen` = "green_hydrogen", Gas = "gas", Oil = "oil", Coal = "coal",
              `Critical Minerals` = "critical_minerals")
HBP_SHEET_LETTER <- stats::setNames(letters[seq_along(HBP_SLUG)], names(HBP_SLUG))
HBP_TRADE_STAGES <- c("Extraction", "Refining", "Components", "Assembly", "Recovery")

# Evidence Base technology keys per AIB technology (studies YAML `technologies`).
HBP_EB_KEYS <- list(Solar = "solar", Wind = "wind", Batteries = "batteries", `Electric Vehicles` = "electric_vehicles",
                    `Electric Grid` = "electric_grid", Nuclear = "nuclear", Geothermal = "geothermal",
                    `Green Hydrogen` = "green_hydrogen", Gas = "gas", Oil = "oil", Coal = "coal",
                    `Critical Minerals` = c("critical_minerals", "rare_earths"))
HBP_EB_DOC <- c(Solar = "solar_wind.md", Wind = "solar_wind.md", Batteries = "batteries_evs.md",
                `Electric Vehicles` = "batteries_evs.md", `Electric Grid` = "grid_equipment.md", Nuclear = "nuclear.md",
                `Critical Minerals` = "critical_minerals_rare_earths.md")

# AIB trade-network node groups (aib_observed_supply.csv `techs`) -> AIB technology used in the profiles.
HBP_NODE_TECH <- c(`Battery materials` = "Batteries", `Battery minerals/refining` = "Critical Minerals",
                   Cathodes = "Batteries", `Cells/packs` = "Batteries", Graphite = "Critical Minerals",
                   `EVs/drivetrains` = "Electric Vehicles", Motors = "Electric Vehicles", Magnets = "Electric Vehicles",
                   `Cables/conductors` = "Electric Grid", `Controls/sensors` = "Electric Grid",
                   `Digital grid/GETs` = "Electric Grid", `Electrical steel` = "Electric Grid",
                   `Power electronics` = "Electric Grid", `Switchgear/protection` = "Electric Grid",
                   Transformers = "Electric Grid", Solar = "Solar", Polysilicon = "Solar", `Onshore wind` = "Wind",
                   `Nuclear reactor systems` = "Nuclear", `Uranium/fuel` = "Nuclear",
                   `Electrolysers/H2 equipment` = "Green Hydrogen", `Copper/aluminum` = "Critical Minerals",
                   `Critical minerals` = "Critical Minerals", `Rare earths` = "Critical Minerals")

hbp_pct <- function(x, digits = 1) ifelse(is.na(x), HB_MISSING_LABEL, paste0(formatC(100 * x, format = "f", digits = digits), "%"))
hbp_usd <- function(x) ifelse(is.na(x), HB_MISSING_LABEL, paste0("USD ", hb_fmt(x)))
hbp_bn <- function(x, digits = 1) ifelse(is.na(x), HB_MISSING_LABEL, formatC(x / 1e9, format = "f", digits = digits))
hbp_num <- function(x, digits = 3) ifelse(is.na(x), HB_MISSING_LABEL, hb_fmt(x, digits))

# One indicator row (tech x stage x indicator). value NA = missing (never coerced to 0).
hbp_ind <- function(tech, stage, indicator, value, unit, year, src_id, dataset, note = "", geography = "USA",
                    text_value = "") {
  n <- max(length(tech), length(stage), length(value))
  data.frame(tech = rep_len(tech, n), stage = rep_len(stage, n), indicator = rep_len(indicator, n),
             value = rep_len(as.numeric(value), n), text_value = rep_len(as.character(text_value), n),
             unit = rep_len(unit, n), year = rep_len(as.character(year), n), geography = rep_len(geography, n),
             src_id = rep_len(src_id, n), dataset = rep_len(dataset, n), note = rep_len(note, n),
             stringsAsFactors = FALSE)
}

# Raw rows of a long AIB table for one country (iso3c), with the stage label kept as supply_chain.
hbp_raw <- function(x, iso = "USA", vars = NULL) {
  x <- x[x$data_type == "raw" & !is.na(x$iso3c) & x$iso3c == iso, , drop = FALSE]
  if (!is.null(vars)) x <- x[x$variable %in% vars, , drop = FALSE]
  x
}

# Largest exporter per tech x stage from the Atlas world-export-share rows of trade_concentration_tbl.
hbp_top_exporters <- function(tc) {
  s <- tc[tc$data_type == "raw" & tc$variable == "market_share" & grepl("^[A-Z]{3}$", tc$iso3c) & !is.na(tc$value), ]
  s <- s[order(s$tech, s$supply_chain, -s$value), ]
  k <- !duplicated(s[, c("tech", "supply_chain")])
  out <- s[k, c("tech", "supply_chain", "iso3c", "value", "Year")]
  names(out) <- c("tech", "stage", "top_iso3", "top_share", "year")
  sec <- s[!k, ]; sec <- sec[!duplicated(sec[, c("tech", "supply_chain")]), c("tech", "supply_chain", "iso3c", "value")]
  names(sec) <- c("tech", "stage", "second_iso3", "second_share")
  merge(out, sec, by = c("tech", "stage"), all.x = TRUE)
}

# Top-n import partners for one reporter by tech x stage (annual partner cells), with shares of the reporter total.
hbp_top_partners <- function(cells, reporter = "USA", n = 5) {
  u <- cells[cells$reporter_iso == reporter & !is.na(cells$imports_usd), ]
  tot <- stats::aggregate(imports_usd ~ tech + supply_chain, u, sum)
  names(tot)[3] <- "total_imports_usd"
  u <- u[order(u$tech, u$supply_chain, -u$imports_usd), ]
  u$rank <- stats::ave(u$imports_usd, u$tech, u$supply_chain, FUN = seq_along)
  u <- merge(u[u$rank <= n, ], tot, by = c("tech", "supply_chain"))
  u$share <- u$imports_usd / u$total_imports_usd
  u <- u[order(u$tech, u$supply_chain, u$rank), c("tech", "supply_chain", "rank", "partner_iso", "imports_usd",
                                                    "total_imports_usd", "share")]
  names(u)[2] <- "stage"
  u
}

# Mineral supply concentration (mining/refining/reserves) from major_supplier_shares_tbl: top three and US per mineral.
hbp_mineral_summary <- function(mss, measures = c("iea_mineral_mining", "iea_mineral_refining", "usgs_reserves",
                                                   "ei_mineral_mining", "uranium_mine_production", "uranium_resources")) {
  m <- mss[mss$measure %in% measures & !mss$is_aggregate, ]
  m$mineral[m$measure %in% c("uranium_mine_production", "uranium_resources")] <- "Uranium"
  m <- m[!duplicated(m[, c("measure", "mineral", "iso3")]), ]
  keys <- unique(m[, c("measure", "mineral")])
  rows <- lapply(seq_len(nrow(keys)), function(i) {
    s <- m[m$measure == keys$measure[i] & m$mineral == keys$mineral[i], ]
    s <- s[order(-s$world_share), ]
    us <- s[s$iso3 == "USA", ]
    data.frame(measure = keys$measure[i], mineral = keys$mineral[i], year = s$year[1], unit = s$unit[1],
               measure_label = s$measure_label[1], source = s$source[1],
               top1 = s$iso3[1], top1_share = s$world_share[1], top2 = s$iso3[2], top2_share = s$world_share[2],
               top3 = s$iso3[3], top3_share = s$world_share[3],
               us_value = if (nrow(us)) us$value[1] else NA_real_, us_share = if (nrow(us)) us$world_share[1] else NA_real_,
               us_listed = nrow(us) > 0, n_listed = nrow(s), stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

# "279 -> 761 TWh (2024-2035)" -> c(from, to, total)
hbp_parse_weo_context <- function(ctx) {
  m <- regmatches(ctx, regexec("([0-9.]+) -> ([0-9.]+) TWh \\(([0-9]{4})-([0-9]{4})\\) in a ([0-9.]+) TWh", ctx))
  do.call(rbind, lapply(m, function(z) if (length(z) == 6) as.numeric(z[2:6]) else rep(NA_real_, 5)))
}

# Map Evidence Base causal designation (and publisher) to the handbook evidence-type vocabulary.
hbp_evidence_type <- function(causal, publisher = "") {
  a <- grepl("GAO|Government Accountability|Inspector General|Congressional Budget Office|\\bCBO\\b", publisher)
  out <- ifelse(causal %in% c("causal_experimental", "causal_quasi_experimental"), "causal",
         ifelse(causal %in% c("causal_structural", "modelled"), "structural_model",
         ifelse(causal %in% c("associational", "descriptive"), "descriptive",
         ifelse(causal == "synthesis", "review",
         ifelse(causal == "qualitative_mechanism", "historical_case", "other")))))
  ifelse(a, "audit_finding", out)
}
hbp_verif <- function(v) ifelse(v == "source_checked", "ai_source_checked", "ai_extracted")

# Select Evidence Base findings for each technology. `fin` has one row per finding with study fields attached
# (study_technologies as ";"-joined keys). Preference: source_checked, then causal designs, then relevance.
hbp_select_findings <- function(fin, keys, n_by_tech) {
  vrank <- c(source_checked = 1, draft_extraction = 2, abstract_reviewed = 3)
  crank <- c(causal_experimental = 1, causal_quasi_experimental = 1, causal_structural = 2, modelled = 3,
             associational = 3, descriptive = 3, synthesis = 4, qualitative_mechanism = 4, theoretical_mechanism = 5)
  rrank <- c(high = 1, medium = 2, low = 3)
  out <- list()
  for (tech in names(keys)) {
    hit <- vapply(strsplit(fin$study_technologies, ";", fixed = TRUE), function(t) any(t %in% keys[[tech]]), TRUE)
    s <- fin[hit & fin$relevance %in% c("high", "medium"), ]
    if (!nrow(s)) next
    s <- s[order(vrank[s$verification_status], rrank[s$relevance], crank[s$causal_designation], s$finding_id), ]
    s <- s[!duplicated(s$study_id) | seq_len(nrow(s)) <= 2, ]  # spread across studies where possible
    s <- utils::head(s, n_by_tech[[tech]] %||% 3)
    s$tech <- tech
    out[[tech]] <- s
  }
  do.call(rbind, out)
}
`%||%` <- function(a, b) if (is.null(a)) b else a

# Fact-sheet card body: a stage x indicator text grid. d has row, col, label, missing (logical).
hbp_sheet_plot <- function(d, row_levels, col_levels, wrap = 13, text_size = 6.9, ywrap = 14) {
  d$row <- factor(d$row, levels = rev(row_levels)); d$col <- factor(d$col, levels = col_levels)
  ggplot2::ggplot(d, ggplot2::aes(x = col, y = row)) +
    ggplot2::geom_tile(ggplot2::aes(fill = missing), colour = HB_INK[["hairline"]], linewidth = 0.3,
                       width = 0.97, height = 0.9) +
    ggplot2::geom_text(ggplot2::aes(label = label, colour = missing), size = hb_pt(text_size), lineheight = 0.88) +
    ggplot2::scale_fill_manual(values = c(`FALSE` = HB_INK[["surface"]], `TRUE` = HB_MISSING_FILL), guide = "none") +
    ggplot2::scale_colour_manual(values = c(`FALSE` = HB_INK[["primary"]], `TRUE` = HB_INK[["placeholder"]]),
                                 guide = "none") +
    ggplot2::scale_x_discrete(position = "top", labels = function(x) hb_wrap(x, wrap)) +
    ggplot2::scale_y_discrete(labels = function(x) hb_wrap(x, ywrap)) +
    hb_theme(grid = "none") +
    ggplot2::theme(axis.title = ggplot2::element_blank(),
                   axis.text.x = ggplot2::element_text(size = 7, face = "bold", colour = HB_INK[["secondary"]],
                                                       lineheight = 0.9, vjust = 0),
                   axis.text.y = ggplot2::element_text(size = 7.6, colour = HB_INK[["primary"]], face = "bold",
                                                       lineheight = 0.9))
}

# Markdown table from a data frame (pipes escaped; NA shown as n/a).
hbp_md_table <- function(df) {
  if (!nrow(df)) return("_No rows._")
  esc <- function(x) { x <- as.character(x); x[is.na(x) | x == "NA"] <- HB_MISSING_LABEL; gsub("|", "/", x, fixed = TRUE) }
  c(paste0("| ", paste(names(df), collapse = " | "), " |"), paste0("|", paste(rep("---", ncol(df)), collapse = "|"), "|"),
    apply(df, 1, function(r) paste0("| ", paste(esc(r), collapse = " | "), " |")))
}
