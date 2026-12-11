# Chart family 2: sensitivity checks for the 2A common index (base period, nominal vs real, capex definition).
#
#   Rscript charts/2026_year_in_review/scripts/24_ai_sensitivity.R
# Writes data/processed/02_ai/sensitivity_2a.csv and renders 02A_ai_common_index_sensitivity.
source(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])), "lib_render.R"))
source(yir_path("R", "ai_data.R")); source(yir_path("R", "ai_charts.R"))
FAMILY <- "02_ai"
raw <- utils::read.csv(yir_processed(FAMILY, "quarterly_series_raw.csv"), stringsAsFactors = FALSE)
cpi <- utils::read.csv(yir_raw(FAMILY, "fred", "CPIAUCSL.csv"), stringsAsFactors = FALSE); names(cpi) <- c("date", "value")
cpi$value <- suppressWarnings(as.numeric(cpi$value))
cq <- ai_quarterly_mean(as.Date(cpi$date), cpi$value); cq <- cq[cq$n_obs == 3, ]
defl <- data.frame(quarter = cq$quarter, price_level = cq$value)
# T4Q flows: deflate each quarter before summing would be ideal; here the T4Q value is deflated by the 4-quarter mean CPI.
defl_t4q <- data.frame(quarter = defl$quarter, price_level = stats::filter(defl$price_level, rep(1 / 4, 4), sides = 1))
pub <- AI_SERIES[AI_SERIES$publication, ]
f0s <- function(x) formatC(x, format = "f", digits = 0)
lastq <- function(d) { L <- ai_last(d); stats::setNames(L$index, L$series_id) }
base_avg <- ai_build_index(raw, pub)
base_q1 <- ai_build_index(raw, pub, base = "2022Q1")
real <- do.call(rbind, lapply(pub$series_id, function(id) {
  k <- raw$kind[raw$series_id == id][1]
  ai_build_index(raw, pub[pub$series_id == id, ], deflator = if (identical(k, "flow_t4q")) defl_t4q else defl)
}))
latest_q <- ai_last(base_avg)$quarter[match(pub$series_id, ai_last(base_avg)$series_id)]
sens <- data.frame(series_id = pub$series_id, label = pub$short, category = pub$category, latest_quarter = latest_q,
                   base_2022avg = lastq(base_avg)[pub$series_id], base_2022q1 = lastq(base_q1)[pub$series_id],
                   real_cpi = lastq(real)[pub$series_id], stringsAsFactors = FALSE)
sens$real_cpi[!grepl("^(eq_|capex_|vip_|semi_)", sens$series_id)] <- NA   # physical units: no deflation
sens$rank_2022avg <- rank(-sens$base_2022avg); sens$rank_2022q1 <- rank(-sens$base_2022q1)
sens$rank_real <- rank(-ifelse(is.na(sens$real_cpi), sens$base_2022avg, sens$real_cpi))
# Capex definition: Microsoft + Amazon cash capex vs cash + finance-lease assets (2022 = 100, latest quarter)
fl <- ai_build_index(raw, data.frame(series_id = c("capex_msft_amzn", "capex_msft_amzn_incl_fl"), label = c("MSFT+AMZN cash capex", "MSFT+AMZN cash capex + finance leases"),
                                     short = c("MSFT+AMZN cash", "MSFT+AMZN incl. finance leases"), category = "Investment", publication = FALSE))
flv <- lastq(fl)
extra <- data.frame(series_id = names(flv), label = c("MSFT+AMZN cash capex", "MSFT+AMZN cash + finance-lease assets")[match(names(flv), c("capex_msft_amzn", "capex_msft_amzn_incl_fl"))],
                    category = "Investment (capex definition check)", latest_quarter = ai_last(fl)$quarter, base_2022avg = flv, base_2022q1 = lastq(ai_build_index(raw, fl[!duplicated(fl$series_id), c("series_id", "label", "short", "category", "publication")], base = "2022Q1")),
                    real_cpi = NA, rank_2022avg = NA, rank_2022q1 = NA, rank_real = NA, stringsAsFactors = FALSE)
sens_all <- rbind(sens, extra)
utils::write.csv(sens_all, yir_processed(FAMILY, "sensitivity_2a.csv"), row.names = FALSE, na = "")
print(sens_all[, c("label", "latest_quarter", "base_2022avg", "base_2022q1", "real_cpi")], digits = 4)
same_order <- identical(order(-sens$base_2022avg), order(-sens$base_2022q1))
cpi_2022 <- mean(defl$price_level[substr(defl$quarter, 1, 4) == "2022"]); cpi_last <- defl$price_level[defl$quarter == "2026Q3"]
message(sprintf("Order unchanged by Q1-2022 base: %s; CPI 2026Q3 vs 2022 avg: %+.1f%%", same_order, 100 * (cpi_last / cpi_2022 - 1)))

long <- rbind(data.frame(label = sens$label, category = sens$category, spec = "2022 average = 100 (baseline)", index = sens$base_2022avg),
              data.frame(label = sens$label, category = sens$category, spec = "Q1 2022 = 100", index = sens$base_2022q1),
              data.frame(label = sens$label, category = sens$category, spec = "Real (CPI-deflated), 2022 = 100", index = sens$real_cpi))
long <- long[!is.na(long$index), ]
long$label <- factor(long$label, sens$label[order(sens$base_2022avg)])
build <- function() {
  ggplot2::ggplot(long, ggplot2::aes(index, label)) +
    ggplot2::geom_vline(xintercept = 100, colour = YIR_INK[["muted"]], linewidth = 0.3) +
    ggplot2::geom_point(ggplot2::aes(shape = spec, colour = spec), size = 2.2, stroke = 0.8) +
    ggplot2::scale_shape_manual(values = c("2022 average = 100 (baseline)" = 16, "Q1 2022 = 100" = 1, "Real (CPI-deflated), 2022 = 100" = 4)) +
    ggplot2::scale_colour_manual(values = c("2022 average = 100 (baseline)" = YIR_COL[["blue"]], "Q1 2022 = 100" = YIR_COL[["accent"]],
                                            "Real (CPI-deflated), 2022 = 100" = YIR_INK[["primary"]])) +
    ggplot2::scale_x_log10(breaks = c(100, 150, 200, 300, 500, 800)) +
    yir_theme(family = FAM, grid = "x") + ggplot2::labs(x = "Latest index value (log scale)", y = NULL) +
    ggplot2::theme(axis.text.y = ggplot2::element_text(colour = YIR_INK[["primary"]]), legend.position = "top") +
    ggplot2::guides(shape = ggplot2::guide_legend(nrow = 2), colour = ggplot2::guide_legend(nrow = 2))
}
d_sox <- sens[sens$series_id == "eq_SOX", ]
yir_render("02A_ai_common_index_sensitivity", FAMILY, build = build, body_h = 3.4,
  title = "The base period reshuffles the leaders, not the gap between AI spending and the grid",
  subtitle = "Latest value of each Chart 2A series under three specifications",
  notes = c(sprintf("Note: Real = deflated by CPI-U (all items; up %.0f%% from the 2022 average to 2026Q3); physical series (electricity, capacity) are not deflated. A Q1-2022 base raises flows indexed to the year to Q1 2022 and lowers equities (SOX %s -> %s), because 2022 was a bear market.",
                100 * (cpi_last / cpi_2022 - 1), formatC(d_sox$base_2022avg, format = "f", digits = 0), formatC(d_sox$base_2022q1, format = "f", digits = 0))),
  source = "Sources: as Chart 2A; BLS CPI-U via FRED (CPIAUCSL).", data = sens_all,
  meta = list(measures = "Robustness of the 2A index to base period (2022 average vs Q1 2022) and to deflation.",
              finding = sprintf("Data-centre construction, hyperscaler capex and chip stocks stay between %s and %s under every specification, against %s-%s for the electricity series. A Q1-2022 base puts capex (%s) above chip stocks (%s) and Virginia commercial sales (%s) above chip-equipment sales (%s). CPI deflation lowers USD series by about %.0f%%. Finance-lease assets move the MSFT+AMZN capex index from %s to %s.",
                                f0s(min(unlist(sens[sens$series_id %in% c("vip_data_center", "capex_big4", "eq_SOX"), c("base_2022avg", "base_2022q1", "real_cpi")]))),
                                f0s(max(unlist(sens[sens$series_id %in% c("vip_data_center", "capex_big4", "eq_SOX"), c("base_2022avg", "base_2022q1", "real_cpi")]))),
                                f0s(min(unlist(sens[sens$category == "Electricity", c("base_2022avg", "base_2022q1")]))),
                                f0s(max(unlist(sens[sens$category == "Electricity", c("base_2022avg", "base_2022q1")]))),
                                f0s(sens$base_2022q1[sens$series_id == "capex_big4"]), f0s(sens$base_2022q1[sens$series_id == "eq_SOX"]),
                                f0s(sens$base_2022q1[sens$series_id == "elec_va_commercial"]), f0s(sens$base_2022q1[sens$series_id == "semi_world"]),
                                100 * (1 - cpi_2022 / cpi_last), f0s(flv[["capex_msft_amzn"]]), f0s(flv[["capex_msft_amzn_incl_fl"]])),
              coverage = "As Chart 2A", vintage = "As Chart 2A", publication = FALSE, recommended = FALSE, variant_of = "02A_ai_common_index",
              caveats = c("CPI is a consumer deflator; investment-goods deflators (e.g. for data-centre construction) rose differently.",
                          "Equity series are price returns; total returns would add roughly 1 percentage point a year for the S&P 500."),
              data_quality = "high", originality = "n/a (robustness)", suitability = "analytical"))
