# Chart family 5: 5E how industrial strategy changed in 2026. Uses the project-level engine reruns of scripts/51 (same
# methodology 0.9.0, same ontology, same contexts): records dated on or before 2025-12-01 vs 2026-12-01 (undated records
# in both), and the enacted-only sensitivity. This is an ADDITIONS-ONLY reconstruction: the record sets were assembled
# in Nov 2026 and exclude measures that had expired or been repealed by then, so lapses during 2026 cannot be added back
# to the 2025 snapshot (see notes). Fiscal change is not charted: 2026 ledger years are partial or forward estimates.
# Usage: Rscript scripts/55_policy_charts_change.R   (POL_ONLY=<regex> renders a subset)
source(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])), "lib_render.R"))
source(yir_path("R", "policy_data.R")); source(yir_path("R", "policy_charts.R"))
FAMD <- "05_industrial_policy"
rend <- function(id, ...) if (!nzchar(Sys.getenv("POL_ONLY")) || grepl(Sys.getenv("POL_ONLY"), id)) yir_render(id, ...)
vv <- utils::read.csv(yir_processed(FAMD, "ips_variants", "variant_cell_scores.csv"), stringsAsFactors = FALSE)
inv <- utils::read.csv(yir_processed(FAMD, "ips_record_inventory.csv"), stringsAsFactors = FALSE)
inv$record_date[!is.na(inv$record_date) & !nzchar(inv$record_date)] <- NA
inv$record_date <- as.character(inv$record_date)
TECH7 <- c("Batteries", "Solar", "Electric Grid", "Nuclear", "Wind", "Electric Vehicles", "Green Hydrogen")
ROWS <- setdiff(POL_ROWS, "EU")
cm7 <- function(v) { x <- vv[vv$variant == v & vv$tech %in% TECH7, ]; stats::aggregate(strength ~ country, data = x, FUN = mean) }
a <- cm7("cutoff_2025_12"); b <- cm7("cutoff_2026_12"); e <- cm7("enacted_only"); base <- cm7("baseline")
ch <- data.frame(country = b$country, s2025 = a$strength[match(b$country, a$country)], s2026 = b$strength)
ch$change <- ch$s2026 - ch$s2025
ch$baseline <- base$strength[match(ch$country, base$country)]; ch$enacted_only <- e$strength[match(ch$country, e$country)]
win <- inv[!is.na(inv$record_date) & as.Date(inv$record_date) > as.Date("2025-12-01") & as.Date(inv$record_date) <= as.Date("2026-12-01"), ]
after <- inv[!is.na(inv$record_date) & as.Date(inv$record_date) > as.Date("2026-12-01"), ]
ch$n_records_2026 <- vapply(ch$country, function(c) sum(win$country == c), integer(1))
ch$undated_share <- vapply(ch$country, function(c) mean(is.na(inv$record_date[inv$country == c])), numeric(1))
utils::write.csv(ch, yir_processed(FAMD, "change_2025_2026_country.csv"), row.names = FALSE)
utils::write.csv(win[, c("country", "policy_id", "policy_name", "status", "announcement_date", "implementation_date", "legal_form", "archetype", "techs")],
                 yir_processed(FAMD, "records_dated_2025-12_to_2026-12.csv"), row.names = FALSE)
cell <- merge(vv[vv$variant == "cutoff_2025_12", c("country", "tech", "stage", "strength")], vv[vv$variant == "cutoff_2026_12", c("country", "tech", "stage", "strength")],
              by = c("country", "tech", "stage"), suffixes = c("_2025", "_2026"))
cell$change <- cell$strength_2026 - cell$strength_2025
utils::write.csv(cell, yir_processed(FAMD, "change_2025_2026_cells.csv"), row.names = FALSE)
moved <- cell[abs(cell$change) >= 1, ]; moved <- moved[order(-abs(moved$change)), ]
message(sprintf("5E: %d records dated in the window, %d after 2026-12-01; %d of %d cells move by >= 1 point; mean country change %.2f",
                nrow(win), nrow(after), nrow(moved), nrow(cell), mean(ch$change)))

SRC <- "Source: NEIS Industrial Policy Strength module, methodology 0.9.0, rerun by NEIS on records filtered by date (project-level variant); NEIS analysis."
NOTE <- paste("Note: Both years use the same methodology, ontology and cell contexts; only the record cutoff differs (latest of announcement and",
              "implementation dates on or before 1 Dec 2025 vs 1 Dec 2026). Undated records (458 of 670) count in both years. ADDITIONS ONLY: measures that",
              "expired or were repealed before the records were compiled (Nov 2026) are not in the record base, so 2026 lapses (e.g. US consumer",
              "EV and residential clean-energy credits ended in 2025) cannot be restored to the 2025 snapshot; strength in 2025 is understated where that happened.")
cm <- list(coverage = "19 countries x 7 clean technologies x 6 stages", vintage = "IPS 0.9.0 config; records as of 2026-11-30; reruns 2026-12",
  caveats = c("Additions-only reconstruction; lapses and repeals during 2026 are missing from the 2025 snapshot.", "68% of records carry no date and are assumed to predate both cutoffs.",
              "The big 2026 announcements are mostly strategies or proposals, which the index caps at 40 or has not yet recorded."),
  event_link = "Moment 5: did 2026's headline strategies move policy strength?",
  question_2027 = "Will the Japan Growth Strategy, K-GX, the EU IAA and Korea's production tax credit become operational, recorded instruments in 2027?",
  data_quality = "low-medium: dating is sparse and lapses cannot be reconstructed", originality = "high")
d <- ch[ch$country %in% ROWS, ]; d$lab <- trimws(pol_country_label(d$country)); d <- d[order(d$change, d$s2026), ]
d$y <- factor(d$lab, levels = d$lab)
top <- d[order(-d$change), ][1:4, ]
rend("05E_strength_change_2025_2026", FAMD, function() {
  ggplot2::ggplot(d, ggplot2::aes(y = y)) +
    ggplot2::geom_segment(ggplot2::aes(x = s2025, xend = s2026, yend = y), colour = YIR_INK[["muted"]], linewidth = 0.6) +
    ggplot2::geom_point(ggplot2::aes(x = s2025), shape = 21, fill = YIR_INK[["surface"]], colour = YIR_COL[["blue"]], size = 2.2, stroke = 0.8) +
    ggplot2::geom_point(ggplot2::aes(x = s2026), shape = 21, fill = YIR_COL[["blue"]], colour = YIR_COL[["blue"]], size = 2.2) +
    ggplot2::geom_text(ggplot2::aes(x = pmax(s2025, s2026) + 1, label = ifelse(change >= 0.05, sprintf("+%.1f (%d record%s)", change, n_records_2026, ifelse(n_records_2026 == 1, "", "s")), ifelse(n_records_2026 > 0, sprintf("+0.0 (%d record%s)", n_records_2026, ifelse(n_records_2026 == 1, "", "s")), ""))),
                       hjust = 0, size = yir_pt(7), family = FAM, colour = YIR_INK[["secondary"]]) +
    ggplot2::scale_x_continuous(limits = c(0, max(d$s2026) + 12), expand = c(0, 0)) +
    yir_theme(family = FAM, grid = "x") + ggplot2::labs(x = "Mean policy strength, 7 clean technologies x 6 stages (0-100)", y = NULL) +
    ggplot2::theme(axis.text.y = ggplot2::element_text(hjust = 0, colour = YIR_INK[["primary"]]))
}, body_h = 5,
  title = "On the record, 2026 barely moved policy strength",
  subtitle = "Mean strength with records dated to 1 Dec 2025 (hollow) and to 1 Dec 2026 (filled), same methodology; label: change and records dated in between",
  notes = NOTE, source = SRC, data = d,
  meta = c(cm, list(measures = "Policy strength reconstructed at two record cutoffs one year apart, same methodology version.",
    finding = sprintf("%d records (of %d) are dated between the cutoffs; %d of %d cells move by 1 point or more; largest country gains: %s. Country means change by %.2f points on average.",
                      nrow(win), nrow(inv), nrow(moved), nrow(cell), paste(sprintf("%s +%.1f", trimws(pol_country_label(top$country)), top$change), collapse = ", "), mean(ch$change)),
    publication = FALSE, recommended = FALSE, variant_of = NULL, headline = "On the record, 2026 barely moved policy strength")))

hc <- stats::aggregate(change ~ country + tech, data = cell[cell$tech %in% TECH7 & cell$country %in% ROWS, ], FUN = mean)
hc$country_lab <- pol_country_label(hc$country)
dfill <- ggplot2::scale_fill_gradientn(colours = YIR_DIV, limits = c(-6, 6), oob = scales::squish, name = "Change in mean strength, points",
  guide = ggplot2::guide_colourbar(barwidth = grid::unit(1.8, "in"), barheight = grid::unit(0.12, "in"), title.position = "top"))
rend("05E_strength_change_heatmap", FAMD, function() pol_heatmap(hc, "tech", "country_lab", "change", TECH7, pol_country_label(ROWS), dfill, family = FAM,
       label_fmt = function(v) ifelse(abs(v) < 0.05, "", sprintf("%+.1f", v)), label_dark_above = 4, text_size = 6.5) +
       ggplot2::scale_x_discrete(position = "top", labels = pol_tech_label), body_h = 5.4,
  title = "Where 2026's recorded measures added strength",
  subtitle = "Change in mean strength (six stages) between the Dec 2025 and Dec 2026 record cutoffs, by country and technology",
  notes = NOTE, source = SRC, data = hc,
  meta = c(cm, list(measures = "Country x technology change in strength between cutoffs.",
    finding = paste("Largest cell moves:", paste(sprintf("%s %s %s %+.1f", trimws(pol_country_label(moved$country[1:5])), moved$tech[1:5], moved$stage[1:5], moved$change[1:5]), collapse = "; ")),
    publication = FALSE, variant_of = "05E_strength_change_2025_2026", headline = "Where 2026's recorded measures added strength")))

# Proposed / announced vs enacted: how much strength rests on records that are not yet operational law.
d2 <- ch[ch$country %in% ROWS, ]; d2$lab <- trimws(pol_country_label(d2$country)); d2$gap <- d2$baseline - d2$enacted_only
d2 <- d2[order(d2$baseline), ]; d2$y <- factor(d2$lab, levels = d2$lab)
ne <- inv[!inv$status %in% POL_ENACTED_STATUS, ]
rend("05E_enacted_vs_all_records", FAMD, function() {
  ggplot2::ggplot(d2, ggplot2::aes(y = y)) +
    ggplot2::geom_segment(ggplot2::aes(x = enacted_only, xend = baseline, yend = y), colour = YIR_INK[["muted"]], linewidth = 0.6) +
    ggplot2::geom_point(ggplot2::aes(x = enacted_only), shape = 21, fill = YIR_COL[["blue"]], colour = YIR_COL[["blue"]], size = 2.2) +
    ggplot2::geom_point(ggplot2::aes(x = baseline), shape = 21, fill = YIR_INK[["surface"]], colour = YIR_COL[["accent"]], size = 2.2, stroke = 0.8) +
    yir_theme(family = FAM, grid = "x") + ggplot2::labs(x = "Mean policy strength, 7 clean technologies x 6 stages (0-100)", y = NULL) +
    ggplot2::theme(axis.text.y = ggplot2::element_text(hjust = 0, colour = YIR_INK[["primary"]]))
}, body_h = 5,
  title = "Announced and signed measures add little to measured strength",
  subtitle = "Mean strength from enacted, operational records only (filled) and from all records incl. announced, signed and proposed (hollow)",
  notes = c(sprintf("Note: %d of %d records are not enacted (%s). The index already caps announcements without an operational instrument at 40 and weights status in intensity; this rerun drops them entirely.",
                    nrow(ne), nrow(inv), paste(names(table(ne$status)), table(ne$status), collapse = ", ")), NOTE[0]),
  source = SRC, data = d2,
  meta = c(cm, list(measures = "Strength with and without non-enacted records.",
    finding = sprintf("Largest dependence on non-enacted records: %s.", paste(sprintf("%s %.1f points", d2$lab[order(-d2$gap)][1:3], sort(d2$gap, decreasing = TRUE)[1:3]), collapse = ", ")),
    publication = FALSE, variant_of = "05E_strength_change_2025_2026", headline = "Announced and signed measures add little to measured strength")))
