# Input screen charts (pure: return ggplot objects; the script saves them). Colours: blue for central, grey for range.

pis_theme <- function() pm_theme() + ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(), legend.position = "top", legend.justification = "left",
  plot.subtitle = ggplot2::element_text(colour = "#4b5563", margin = ggplot2::margin(b = 8)),
  plot.caption = ggplot2::element_text(colour = "#6b7280", face = "plain", size = 8.5, hjust = 0), axis.text.y = ggplot2::element_text(size = 10.5, colour = "#374151"))

# Lowest cell coverage that the stored 80% portfolio really gives when each input is required: central, and the range.
pis_chart_coverage <- function(fx, short, floor) {
  d <- fx[fx$portfolio == "80%" & fx$inputs %in% c(names(short), "ALL"), ]
  w <- stats::reshape(d[, c("inputs", "case", "lowest_coverage")], idvar = "inputs", timevar = "case", direction = "wide")
  names(w) <- sub("lowest_coverage.", "", names(w), fixed = TRUE)
  w$name <- ifelse(w$inputs == "ALL", "All nine together", short[w$inputs])
  o <- order(w$inputs == "ALL", -w$central, -w$adverse); w$name <- factor(w$name, levels = rev(c("All nine together", rev(w$name[o][w$inputs[o] != "ALL"]))))
  pct <- function(x) paste0(round(100 * x), "%")
  lab <- function(x) ifelse(round(100 * x) == round(100 * floor), sprintf("%.1f%%", 100 * x), pct(x))   # 79.8%, not "80%", for a small miss
  ggplot2::ggplot(w, ggplot2::aes(y = name)) +
    ggplot2::geom_vline(xintercept = floor, colour = "#6b7280", linetype = "dashed") +
    ggplot2::geom_segment(ggplot2::aes(x = adverse, xend = favourable, yend = name, colour = "Adverse to favourable"), linewidth = 2.6, lineend = "round") +
    ggplot2::geom_point(ggplot2::aes(x = central, colour = "Central"), size = 4) +
    ggplot2::geom_text(data = w[w$central < floor - 1e-4, ], ggplot2::aes(x = central, label = lab(central), hjust = ifelse(floor - central < 0.03, 1.15, 0.5)), vjust = -1.1, size = 3.3, colour = "#374151") +
    ggplot2::scale_colour_manual(values = c(Central = pm_pal[["blue"]], `Adverse to favourable` = "#cbd5e1"), breaks = c("Central", "Adverse to favourable")) +
    ggplot2::scale_x_continuous(limits = c(0, 0.86), breaks = seq(0, 0.8, 0.2), labels = pct) +
    ggplot2::scale_y_discrete(expand = ggplot2::expansion(add = c(0.6, 0.9))) +
    ggplot2::labs(title = "What the 80% portfolio covers once each missing input is required",
                  subtitle = "Coverage of the worse-covered US cell type in 2035, one-year cutoff of Chinese supply. Purchases held fixed.",
                  x = NULL, y = NULL, colour = NULL,
                  caption = "Dashed line: the 80% target; inputs without a label stay at 80% centrally. Screen, not a costed result. Many supply figures are judgement.") + pis_theme()
}

# Trusted supply as a share of what the 80% portfolio needs, each input on its own.
pis_chart_gap <- function(gp, short) {
  d <- gp[gp$basis == "alone" & gp$target == "80%" & !is.na(gp$need) & gp$need > 1e-6, ]
  d$cover <- d$supply / d$need; ce <- d[d$case == "central", ]
  ce$name <- factor(short[ce$input_id], levels = short[ce$input_id][order(-ce$cover)])
  up <- function(x, k = 0) base::floor(x * 10^k + 0.5 + 1e-9) / 10^k   # halves up, as in the text
  num <- function(x) ifelse(x >= 100, format(up(x), big.mark = ",", trim = TRUE), ifelse(x >= 10, sprintf("%.0f", up(x)), sprintf("%.1f", up(x, 1))))
  ce$lab <- sprintf("%s of %s %s", num(ce$supply), num(ce$need), sub("/yr", "", ce$unit)); ce$short <- ce$cover < 1 - 1e-6
  cap <- 1.5
  ggplot2::ggplot(ce, ggplot2::aes(pmin(cover, cap), name)) +
    ggplot2::geom_col(ggplot2::aes(fill = ifelse(short, "Short of need", "Enough")), width = 0.6) +
    ggplot2::geom_vline(xintercept = 1, colour = "#374151", linetype = "dashed") +
    ggplot2::geom_label(ggplot2::aes(label = paste0(lab, ifelse(cover > cap, " (bar cut)", ""))), hjust = 0, nudge_x = 0.01, size = 3.3,
                        colour = "#374151", fill = "white", label.size = NA, label.padding = ggplot2::unit(1.5, "pt")) +
    ggplot2::scale_fill_manual(values = c(`Short of need` = pm_pal[["orange"]], Enough = pm_pal[["blue"]]), breaks = c("Short of need", "Enough")) +
    ggplot2::scale_x_continuous(limits = c(0, 2.15), breaks = seq(0, 1.5, 0.5), labels = function(x) paste0(round(100 * x), "%"), expand = c(0, 0)) +
    ggplot2::labs(title = "Trusted supply against the need of the 80% portfolio",
                  subtitle = "Central case, 2035, one-year cutoff. Trusted supply (US and allied) as a share of the need for 80% of cells.",
                  x = NULL, y = NULL, fill = NULL, caption = "Dashed line: enough. Each input is tested on its own. Metal sulphates are in contained metal.\nAllied shipments are counted at the model's 90% delivery rate. Iron phosphate: US pipeline plants only; funded plants are assumed to use iron powder.") + pis_theme()
}
