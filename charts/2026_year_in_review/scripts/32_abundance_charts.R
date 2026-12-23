# Chart family 3 (Electricity abundance and national competitiveness): draw every chart from data/processed/03_abundance.
#
#   Rscript charts/2026_year_in_review/scripts/32_abundance_charts.R            (all charts)
#   AB_CHARTS=3A,3C Rscript .../32_abundance_charts.R                           (only some groups)
#
# Run 31_abundance_data.R first.
source(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])), "lib_render.R"))
source(yir_path("R", "abundance_data.R"))
source(yir_path("R", "abundance_charts.R"))
FAMILY <- "03_abundance"
rd <- function(name) utils::read.csv(yir_processed(FAMILY, name), stringsAsFactors = FALSE, check.names = FALSE)
want <- strsplit(Sys.getenv("AB_CHARTS", "3A,3B,3C,3D,3E"), ",")[[1]]
panel <- rd("panel.csv"); pr <- rd("prices_annual.csv"); ratio <- rd("elec_gas_ratio.csv"); chg <- rd("change_2021_latest.csv")
stor <- rd("storage.csv"); CTRY <- ab_countries()
SHOWN <- c(AB_CORE, AB_PEER)
SRC_EMBER <- "Ember Yearly Electricity Data (Dec 2026 release, CC BY 4.0)"
SRC_IEA <- "IEA World Energy Balances Highlights 2026 (free data, via IEA data browser)"
SRC_WB <- "World Bank WDI"
SRC_PRICES <- "EIA (Electric Power Annual table 2.4; avgprice_annual); Eurostat nrg_pc_205 band ID excl. VAT; METI/ANRE 'Japan's Energy 2025' fig. 3-1 (fiscal years); KEPCO via KPX EPSIS"
VINT <- "Ember release of 1 Dec 2026; IEA highlights Oct 2026 edition; WDI API Nov 2026; Eurostat Oct 2026; EIA EPA Oct 2026; METI Apr 2026; EPSIS retrieved 2 Dec 2026"
pct <- function(v) paste0(round(100 * v), "%")

# Real industrial electricity price index (base 2017-2019 = 100) per iso.
price_index <- function(pr, what = "electricity", base = 2017:2019, from = 2008) {
  p <- pr[pr$what == what & !is.na(pr$defl), ]
  out <- do.call(rbind, lapply(split(p, p$iso), function(s) { s <- s[order(s$year), ]; s$value <- ab_real_index(s$lcu_kwh, s$defl, s$year, base); s }))
  out[out$year >= from & !is.na(out$value), ]
}

# ================================ 3A ======================================================================================
if ("3A" %in% want) {
  pa <- panel[panel$iso %in% SHOWN & panel$year >= 2000, ]
  dA <- data.frame(iso = pa$iso, year = pa$year, value = pa$gen_mwh_pc, label = ab_name(pa$iso))
  dB <- data.frame(iso = pa$iso, year = pa$year, value = 100 * pa$elec_share_tfc, label = ab_name(pa$iso), prov = pa$year >= 2025)
  dB <- dB[!is.na(dB$value), ]
  pidx <- price_index(pr)
  pidx <- pidx[pidx$iso %in% c("USA", "EU", "JPN", "KOR"), ]
  dC <- data.frame(iso = pidx$iso, year = pidx$year, value = pidx$value,
                   label = ifelse(pidx$iso == "JPN", "Japan (FY)", ab_name(pidx$iso)))
  last <- function(d, i) { s <- d[d$iso == i & !is.na(d$value), ]; s[which.max(s$year), ] }
  fA <- sapply(SHOWN, function(i) { s <- dA[dA$iso == i & !is.na(dA$value), ]; c(v2000 = s$value[s$year == 2000], vlast = s$value[which.max(s$year)], ylast = max(s$year)) })
  fC <- do.call(rbind, lapply(unique(dC$iso), function(i) last(dC, i)))
  finding <- sprintf("Generation per person rose %.1fx in China (%.1f to %.1f MWh, 2000-%d); China overtook the EU (%.1f MWh in the latest year) in %s. India rose %.1fx. It fell in the US (%.1f to %.1f), the EU and Japan. Real industrial electricity prices (2017-19 = 100) stood at %s in the latest year.",
    fA["vlast", "CHN"] / fA["v2000", "CHN"], fA["v2000", "CHN"], fA["vlast", "CHN"], fA["ylast", "CHN"], fA["vlast", "EU"],
    { s <- merge(dA[dA$iso == "CHN", ], dA[dA$iso == "EU", ], by = "year"); min(s$year[s$value.x > s$value.y]) }, fA["vlast", "IND"] / fA["v2000", "IND"],
    fA["v2000", "USA"], fA["vlast", "USA"],
    paste(sprintf("%s %.0f (%d)", fC$label, fC$value, fC$year), collapse = ", "))
  build3A <- function() yir_panels(list(
    list(plot = ab_line_panel(dA, "MWh per person", family = FAM), h = 2.15, title = "A. Electricity generation per person"),
    list(plot = ab_line_panel(dB, "% of final consumption", family = FAM, xlim = c(2000, 2025)), h = 2.0,
         title = "B. Electricity's share of total final energy consumption"),
    list(plot = ab_line_panel(dC, "Index, 2017-2019 = 100", family = FAM, xlim = c(2008, 2025), hline = 100), h = 2.0,
         title = "C. Real industrial electricity price (deflated by national GDP deflator)")))
  data3A <- rbind(cbind(panel = "A_gen_mwh_per_person", dA[, c("iso", "year", "value")]),
                  cbind(panel = "B_elec_share_tfc_pct", dB[, c("iso", "year", "value")]),
                  cbind(panel = "C_real_ind_price_idx_2017_19", dC[, c("iso", "year", "value")]))
  yir_render("03A_electricity_divergence", FAMILY, build3A, body_h = 6.8,
    title = "China built an electricity economy while most rich economies plateaued",
    subtitle = "Generation per person, electricity's share of final energy and real industrial power prices, 2000-latest",
    notes = c("Note: Panel B uses total final consumption incl. non-energy use (latest 2024). Panel C: China, India, Australia and Canada have no comparable official industrial price series (not shown, not zero). Japan is fiscal-year METI data incl. renewable surcharge; EU is Eurostat band ID excl. VAT; US and Korea are average revenue per kWh."),
    source = paste0("Sources: ", SRC_EMBER, " and ", SRC_WB, " population; ", SRC_IEA, "; ", SRC_PRICES, "; EU deflator = Eurostat (EU-27 GDP price index)."),
    data = data3A,
    meta = list(measures = "Three time series: electricity generation per person, electricity's share of total final consumption, and the real industrial electricity price index.",
                finding = finding, coverage = "US, China, EU-27, Japan, Korea, India, Australia, Canada; 2000-2025 (A), 2000-2024/25 (B), 2008-2025 (C)",
                vintage = VINT, publication = TRUE, recommended = FALSE, variant_of = NULL,
                caveats = c("Low per-capita generation is not scarcity: income, climate, industrial mix and efficiency differ.",
                            "Price series differ in definition (average revenue vs. a consumption band) - compare trends, not levels.",
                            "Electricity share uses TFC including non-energy use (IEA convention); excluding it raises China's share most."),
                why_it_matters = "Electricity abundance and affordability underpin electrification of industry, transport and data centres.",
                event_link = "BAAJA (Senate-passed 19 Nov 2026) is premised on US electricity supply having stalled; panel A shows the stall.",
                question_2027 = "Does US generation per person break out of its 25-year plateau as data-centre and industrial load arrive?",
                data_quality = "high for A/B (Ember, IEA); medium for C (national price definitions differ)",
                originality = "medium: combines availability, electrification and affordability in one view",
                suitability = "high: three clear panels, direct labels", headline = "China built an electricity economy while most rich economies plateaued",
                subhead = "Generation per person, electrification and real industrial power prices, 2000-latest"))

  # Analytical variant: consumption per person, industry electrification, absolute prices at market FX and PPP.
  dA2 <- data.frame(iso = pa$iso, year = pa$year, value = pa$demand_mwh_pc, label = ab_name(pa$iso))
  dB2 <- data.frame(iso = pa$iso, year = pa$year, value = 100 * pa$elec_share_ind, label = ab_name(pa$iso), prov = pa$year >= 2025)
  dB2 <- dB2[!is.na(dB2$value), ]
  pp <- pr[pr$what == "electricity" & pr$iso %in% c("USA", "EU", "JPN", "KOR") & pr$year >= 2008, ]
  dC2 <- data.frame(iso = pp$iso, year = pp$year, value = pp$usd_mwh, label = ifelse(pp$iso == "JPN", "Japan (FY)", ab_name(pp$iso)))
  dD2 <- data.frame(iso = pp$iso, year = pp$year, value = pp$ppp_mwh, label = ifelse(pp$iso == "JPN", "Japan (FY)", ab_name(pp$iso)))
  dC2 <- dC2[!is.na(dC2$value), ]; dD2 <- dD2[!is.na(dD2$value), ]
  yir_render("03A_electricity_divergence_analytical", FAMILY, function() yir_panels(list(
    list(plot = ab_line_panel(dA2, "MWh per person", family = FAM), h = 1.9, title = "A. Electricity demand (generation + net imports) per person"),
    list(plot = ab_line_panel(dB2, "% of industry final energy", family = FAM), h = 1.9, title = "B. Electricity's share of industrial final energy"),
    list(plot = ab_line_panel(dC2, "USD per MWh, nominal", family = FAM, xlim = c(2008, 2025)), h = 1.9, title = "C. Industrial electricity price at market exchange rates"),
    list(plot = ab_line_panel(dD2, "PPP $ per MWh", family = FAM, xlim = c(2008, 2025)), h = 1.9, title = "D. Industrial electricity price at purchasing-power parity"))),
    body_h = 8.5, title = "Consumption, industrial electrification and price levels behind the divergence",
    subtitle = "Analytical companion to Chart 3A: alternative availability, electrification and affordability measures",
    notes = c("Note: Panel B: IEA industry sector (excl. non-energy use and energy-industry own use). Price levels are not like-for-like: US/Korea average revenue per kWh; EU band ID excl. VAT; Japan fiscal-year average incl. renewable surcharge. PPP = WDI GDP PPP conversion factor."),
    source = paste0("Sources: ", SRC_EMBER, "; ", SRC_IEA, "; ", SRC_PRICES, "; ", SRC_WB, " (FX, PPP)."),
    data = rbind(cbind(panel = "A_demand_mwh_pc", dA2[, c("iso", "year", "value")]), cbind(panel = "B_elec_share_industry_pct", dB2[, c("iso", "year", "value")]),
                 cbind(panel = "C_usd_mwh", dC2[, c("iso", "year", "value")]), cbind(panel = "D_ppp_mwh", dD2[, c("iso", "year", "value")])),
    meta = list(measures = "Demand per person, industrial electricity share and industrial price levels (market FX and PPP).",
                finding = sprintf("Industrial electricity shares: %s (latest). At market FX the US paid $%.0f/MWh in %d vs EU $%.0f, Japan $%.0f, Korea $%.0f.",
                                  paste(sapply(SHOWN, function(i) { s <- dB2[dB2$iso == i & !dB2$prov, ]; sprintf("%s %.0f%%", ab_name(i), s$value[which.max(s$year)]) }), collapse = ", "),
                                  dC2$value[dC2$iso == "USA" & dC2$year == 2024], 2024L, dC2$value[dC2$iso == "EU" & dC2$year == 2024],
                                  dC2$value[dC2$iso == "JPN" & dC2$year == 2024], dC2$value[dC2$iso == "KOR" & dC2$year == 2024]),
                coverage = "As 3A", vintage = VINT, publication = FALSE, recommended = FALSE, variant_of = "03A_electricity_divergence",
                caveats = c("PPP conversion uses the whole-economy GDP PPP, not an energy-specific PPP.", "Japan FY2024 = Apr 2024-Mar 2025."),
                data_quality = "medium", originality = "medium", suitability = "analytical (dense)"))
}

# ================================ 3C ======================================================================================
if ("3C" %in% want) {
  C_ISO <- c("CHN", "USA", "EU", "IND", "BRA", "JPN", "AUS", "KOR", "CAN", "VNM")
  lab_y <- function(iso, y1) ifelse(y1 == 2025, ab_name(iso), paste0(ab_name(iso), " (to ", y1, ")"))
  prep <- function(var, rel = c("abs", "pct", "pc")) {
    rel <- match.arg(rel)
    d <- chg[chg$var == var & chg$iso %in% C_ISO & !is.na(chg$change), ]
    tot0 <- stats::aggregate(start ~ iso, d, sum); d$tot0 <- tot0$start[match(d$iso, tot0$iso)]
    pop <- panel$pop[match(paste(d$iso, d$y1), paste(panel$iso, panel$year))]
    d$value <- switch(rel, abs = d$change, pct = 100 * d$change / d$tot0, pc = 1e9 * d$change / pop)
    d$label <- lab_y(d$iso, d$y1)
    net <- stats::aggregate(value ~ label + iso, d, sum)
    pos <- stats::aggregate(value ~ label, d, function(v) sum(v[v > 0])); net$pos <- pos$value[match(net$label, pos$label)]
    lv <- net$label[order(net$value)]; d$label <- factor(d$label, levels = lv); net$label <- factor(net$label, levels = lv)
    list(d = d, net = net)
  }
  fmt_n <- function(v, unit, digits = 0) paste0(ifelse(v >= 0, "+", ""), formatC(v, format = "f", digits = digits, big.mark = ","), unit)
  a <- prep("gw", "abs"); b <- prep("gw", "pct")
  a$net$txt <- fmt_n(a$net$value, " GW"); b$net$txt <- fmt_n(b$net$value, "%")
  st <- stor; st$label <- ab_name(st$iso)
  st_lv <- c("China", "US", "EU", "India", "Japan", "Korea")
  st_d <- data.frame(label = rep(st_lv, each = 2), year = rep(c(2021, 2025), length(st_lv)))
  st_d$gw <- st$gw[match(paste(st_d$label, st_d$year), paste(st$label, st$year))]
  st_d$bound <- st$bound[match(paste(st_d$label, st_d$year), paste(st$label, st$year))]
  st_d$label <- factor(st_d$label, levels = rev(st_lv))
  build_storage <- function() {
    m <- st_d[is.na(st_d$gw) & st_d$year == 2025, ]
    ggplot(st_d[!is.na(st_d$gw), ], aes(y = label, x = gw, fill = factor(year))) +
      geom_col(position = position_dodge(width = 0.8), width = 0.75) +
      geom_text(aes(label = paste0(year, ": ", ifelse(bound %in% "lower", ">", ""), round(gw), " GW")), position = position_dodge(width = 0.8),
                hjust = -0.1, family = FAM, size = yir_pt(7), colour = YIR_INK[["primary"]]) +
      geom_text(data = m, aes(y = label, x = 0, label = "n/a: no verified official stock figure used"), inherit.aes = FALSE, hjust = 0,
                family = FAM, size = yir_pt(7), colour = YIR_INK[["muted"]], fontface = "italic") +
      scale_fill_manual(values = c("2021" = YIR_COL[["other"]], "2025" = YIR_COL[["storage"]]), guide = "none") +
      scale_x_continuous(expand = expansion(mult = c(0, 0.25))) + yir_theme(family = FAM, grid = "x") +
      theme(axis.text.y = element_text(colour = YIR_INK[["primary"]], size = 8.5)) + labs(x = "GW of storage power capacity (end of year)", y = NULL)
  }
  chn <- a$net$value[a$net$iso == "CHN"]; usa <- a$net$value[a$net$iso == "USA"]
  top3 <- function(n) paste(sprintf("%s (%s)", as.character(n$label[order(-n$value)][1:3]), n$txt[order(-n$value)][1:3]), collapse = ", ")
  fin3C <- sprintf("China added a net %s GW of generating capacity 2021-2025, %.1fx the US (%s GW) and %.1fx the other nine economies shown combined (%s GW). Relative to 2021 system size the fastest builders were %s.",
                   format(round(chn), big.mark = ","), chn / usa, format(round(usa), big.mark = ","), chn / sum(a$net$value[a$net$iso != "CHN"]),
                   format(round(sum(a$net$value[a$net$iso != "CHN"])), big.mark = ","), top3(b$net))
  yir_render("03C_capacity_additions", FAMILY, function() yir_panels(list(
    list(plot = ab_stack_bars(a$d, "Net change in generating capacity, GW", family = FAM, net = a$net), h = 3.0, title = "A. Net generating capacity added, end-2021 to latest (GW)"),
    list(plot = ab_stack_bars(b$d, "Net change as % of 2021 generating capacity", family = FAM, net = b$net, legend = FALSE,
                              fmt = function(v) paste0(v, "%")), h = 2.4, title = "B. Relative to the size of each system in 2021"),
    list(plot = build_storage(), h = 1.7, title = "C. Battery / new-type storage, shown separately (power capacity)"))),
    body_h = 7.6, title = "China is building the electricity economy at a scale no one else approaches",
    subtitle = "Net change in installed generating capacity by technology, end-2021 to end-2025 (or latest year), and storage",
    notes = c("Note: Nameplate capacity. A GW of solar (capacity factor ~10-25%) yields far less energy than a GW of nuclear (~90%): see the generation version of this chart. Storage is not generation and is excluded from A-B. Tick and label = net total. China 2021 storage is a lower bound. US storage = utility-scale only. Missing data are not zero."),
    source = paste0("Sources: ", SRC_EMBER, " (capacity); storage: EIA-860M Dec 2021 and Dec 2025 (US), China NEA (2021 via NEA interpretation article; 2025 NEA New-Type Storage Development Report 2026)."),
    data = rbind(cbind(panel = "A_gw", a$d[, c("iso", "tech", "start", "end", "value")]), cbind(panel = "B_pct_of_2021", b$d[, c("iso", "tech", "start", "end", "value")])),
    meta = list(measures = "Net change in installed generating capacity by technology between end-2021 and the latest year, absolute and relative to 2021 system size; storage separately.",
                finding = fin3C, coverage = paste0(paste(ab_name(C_ISO), collapse = ", "), "; end-2021 to end-2025 (Ember capacity)"),
                vintage = VINT, publication = TRUE, recommended = TRUE, variant_of = NULL,
                caveats = c("Ember capacity excludes batteries and (mostly) pumped hydro.", "Net change nets retirements; gross additions are larger.",
                            "Bioenergy is grouped with geothermal and other renewables: firm but not necessarily low-carbon."),
                why_it_matters = "Capacity build-out is the leading indicator of electricity abundance.", event_link = "BAAJA targets permitting, transmission and interconnection constraints on US build-out.",
                question_2027 = "Can the US lift net additions with interconnection and transmission reform, or does the queue bind?",
                data_quality = "high (Ember); storage medium", originality = "medium", suitability = "high", headline = "China is building the electricity economy at a scale no one else approaches",
                subhead = "Net capacity added by technology, 2021-2025, absolute and relative to system size"))

  g <- prep("twh", "abs"); g2 <- prep("twh", "pct")
  g$net$txt <- fmt_n(g$net$value, " TWh"); g2$net$txt <- fmt_n(g2$net$value, "%")
  fin3Cg <- sprintf("Annual generation grew %s TWh in China between 2021 and 2025 vs %s TWh in the US; relative to 2021 output the fastest growth was %s.",
                    format(round(g$net$value[g$net$iso == "CHN"]), big.mark = ","), format(round(g$net$value[g$net$iso == "USA"]), big.mark = ","), top3(g2$net))
  yir_render("03C_generation_growth", FAMILY, function() yir_panels(list(
    list(plot = ab_stack_bars(g$d, "Change in annual generation, TWh", family = FAM, net = g$net), h = 3.0, title = "A. Change in annual generation, 2021 to latest (TWh)"),
    list(plot = ab_stack_bars(g2$d, "Change as % of 2021 generation", family = FAM, net = g2$net, legend = FALSE, fmt = function(v) paste0(v, "%")), h = 2.4,
         title = "B. Relative to 2021 generation"))),
    body_h = 5.7, title = "Energy, not just capacity: where the new electricity came from",
    subtitle = "Change in annual electricity generation by source, 2021 to 2025 (or latest year)",
    notes = c("Note: Segments left of zero are sources whose output fell (e.g. fossil generation displaced). Tick and label = net change. Weather, hydrology and demand also move year-to-year generation."),
    source = paste0("Source: ", SRC_EMBER, "."),
    data = rbind(cbind(panel = "A_twh", g$d[, c("iso", "tech", "start", "end", "value")]), cbind(panel = "B_pct_of_2021", g2$d[, c("iso", "tech", "start", "end", "value")])),
    meta = list(measures = "Incremental annual generation by source between 2021 and the latest year.", finding = fin3Cg,
                coverage = "As 03C_capacity_additions", vintage = VINT, publication = TRUE, recommended = FALSE, variant_of = "03C_capacity_additions",
                caveats = c("Generation change mixes new capacity with utilisation, weather and demand."),
                data_quality = "high", originality = "medium", suitability = "high"))

  pc <- prep("gw", "pc"); pc$net$txt <- fmt_n(pc$net$value, " W")
  pg <- prep("twh", "pc"); pg$net$txt <- fmt_n(pg$net$value, " kWh")
  yir_render("03C_capacity_additions_per_capita", FAMILY, function() yir_panels(list(
    list(plot = ab_stack_bars(pc$d, "Net capacity added per person, watts", family = FAM, net = pc$net), h = 3.0, title = "A. Net generating capacity added per person, 2021 to latest (W)"),
    list(plot = ab_stack_bars(pg$d, "Change in annual generation per person, kWh", family = FAM, net = pg$net, legend = FALSE), h = 2.4, title = "B. Change in annual generation per person (kWh)"))),
    body_h = 5.7, title = sprintf("Per person, %s and %s built fastest", as.character(pc$net$label[which.max(pc$net$value)]), as.character(pc$net$label[order(-pc$net$value)][2])),
    subtitle = "Net generating capacity added and change in annual generation per person, 2021 to 2025 (or latest year)",
    notes = c("Note: Population in the end year (World Bank WDI). Capacity is nameplate."), source = paste0("Sources: ", SRC_EMBER, "; ", SRC_WB, "."),
    data = rbind(cbind(panel = "A_w_per_person", pc$d[, c("iso", "tech", "value")]), cbind(panel = "B_kwh_per_person", pg$d[, c("iso", "tech", "value")])),
    meta = list(measures = "Capacity and generation additions normalised by population.",
                finding = sprintf("Net capacity added per person 2021-latest: %s.", paste(sprintf("%s %s", as.character(pc$net$label[order(-pc$net$value)]), pc$net$txt[order(-pc$net$value)]), collapse = ", ")),
                coverage = "As 03C_capacity_additions", vintage = VINT, publication = FALSE, recommended = FALSE, variant_of = "03C_capacity_additions",
                caveats = c("Per-capita normalisation favours small, rich, sunny systems."), data_quality = "high", originality = "medium", suitability = "medium"))
  out_chk <- rbind(cbind(measure = "gw_abs", a$net[, c("iso", "value")]), cbind(measure = "gw_pct_2021", b$net[, c("iso", "value")]),
                   cbind(measure = "twh_abs", g$net[, c("iso", "value")]), cbind(measure = "twh_pct_2021", g2$net[, c("iso", "value")]),
                   cbind(measure = "w_per_person", pc$net[, c("iso", "value")]), cbind(measure = "kwh_per_person", pg$net[, c("iso", "value")]))
  out_chk$rank <- stats::ave(-out_chk$value, out_chk$measure, FUN = rank)
  utils::write.csv(out_chk, yir_processed(FAMILY, "sens_3C_rankings.csv"), row.names = FALSE)
}

# ================================ 3B ======================================================================================
PRICE4 <- c("USA", "EU", "JPN", "KOR")
NO_PRICE <- c("CHN", "IND", "AUS", "CAN", "BRA", "GBR", "MEX", "IDN", "VNM")
el <- pr[pr$what == "electricity", ]
pv <- function(iso, yr, col) el[[col]][match(paste(iso, yr), paste(el$iso, el$year))]
pnv <- function(iso, yr, col) panel[[col]][match(paste(iso, yr), paste(panel$iso, panel$year))]
# Latest non-missing value at or before yr (used for MVA and electricity share, which lag by a year in places).
pnv_last <- function(iso, yr, col) mapply(function(i, y) { s <- panel[panel$iso == i & panel$year <= y & !is.na(panel[[col]]), ]; if (nrow(s)) s[[col]][which.max(s$year)] else NA_real_ }, iso, yr)
latest_share <- function(iso) sapply(iso, function(i) { s <- panel[panel$iso == i & !is.na(panel$elec_share_tfc), ]; s$elec_share_tfc[which.max(s$year)] })
bub_frame <- function(isos, yr_price, yr_x, price_col = "usd_mwh") {
  data.frame(iso = isos, x = pnv(isos, yr_x, "gen_mwh_pc"), y = pv(isos, yr_price, price_col), size = unname(pnv_last(isos, pmin(yr_x, 2024), "mva_cd")),
             share = unname(pnv_last(isos, pmin(yr_x, 2024), "elec_share_tfc")), label = ab_name(isos),
             year_lab = ifelse(isos == "JPN", paste0("FY", yr_price), as.character(yr_price)), stringsAsFactors = FALSE)
}
strip_plot <- function(isos, yr, xlim) {
  s <- data.frame(iso = isos, x = pnv(isos, yr, "gen_mwh_pc"), label = ab_name(isos))
  ggplot(s, aes(x, 0)) + geom_hline(yintercept = 0, colour = YIR_INK[["hairline"]], linewidth = 0.3) +
    geom_point(shape = 21, size = 2.6, fill = YIR_COL[["missing"]], colour = YIR_COL[["missing_line"]], stroke = 0.5) +
    ggrepel::geom_text_repel(aes(label = label), family = FAM, size = yir_pt(7.5), colour = YIR_INK[["muted"]], direction = "x", nudge_y = 0.6,
                             segment.size = 0.2, segment.colour = YIR_INK[["hairline"]], seed = 4, max.overlaps = Inf, box.padding = 0.15) +
    scale_y_continuous(limits = c(-0.3, 1.2)) + scale_x_continuous(expand = expansion(mult = 0.06)) + coord_cartesian(xlim = xlim, clip = "off") +
    yir_theme(family = FAM, grid = "none") + theme(axis.text.y = element_blank()) + labs(x = "Electricity generation per person, MWh", y = NULL)
}
if ("3B" %in% want) {
  XL <- c(0, 16.5)
  b24 <- bub_frame(PRICE4, 2024, 2024)
  lead <- b24[order(b24$y), ]
  fin3B <- sprintf("In 2024 the US combined the highest generation per person among economies with comparable industrial price data (%.1f MWh) with the cheapest industrial power ($%.0f/MWh), against Korea $%.0f, Japan $%.0f (FY) and the EU $%.0f (band ID, excl. VAT); China and India lack comparable official industrial price series.",
                   b24$x[b24$iso == "USA"], b24$y[b24$iso == "USA"], b24$y[b24$iso == "KOR"], b24$y[b24$iso == "JPN"], b24$y[b24$iso == "EU"])
  yir_render("03B_abundance_geography", FAMILY, function() yir_panels(list(
    list(plot = ab_bubble(b24, xlab = "Electricity generation per person, MWh (2024)", ylab = "Industrial price, USD/MWh (cheaper = higher)",
                          family = FAM, xlim = XL, share_lims = c(0.18, 0.32)), h = 4.0, title = "A. Economies with a comparable official industrial price series"),
    list(plot = strip_plot(NO_PRICE, 2024, XL), h = 0.95, title = "B. No comparable official industrial price series (position on generation axis only)"))),
    body_h = 5.3, title = "The US pairs abundant electricity with the cheapest industrial power among major peers",
    subtitle = "Generation per person vs industrial electricity price at market exchange rates, latest common year (2024)",
    notes = c("Note: Bubble area = manufacturing value added (current USD, latest year to 2024); colour = electricity share of total final consumption. Prices are not identically defined: US and Korea average revenue per kWh; EU Eurostat band ID (2-20 GWh/yr) excl. VAT; Japan METI fiscal-year average incl. renewable surcharge. Grey = no comparable data, not zero."),
    source = paste0("Sources: ", SRC_EMBER, "; ", SRC_IEA, "; ", SRC_PRICES, "; ", SRC_WB, " (population, MVA, FX)."),
    data = b24, meta = list(measures = "Cross-country bubble scatter: electricity availability (generation per person) vs industrial affordability, with manufacturing scale and electrification.",
      finding = fin3B, coverage = "US, EU-27, Japan, Korea plotted; China, India, Australia, Canada, Brazil, UK, Mexico, Indonesia, Vietnam on the availability axis only; 2024",
      vintage = VINT, publication = TRUE, recommended = FALSE, variant_of = NULL,
      caveats = c("Only four economies have comparable official industrial price series; China and India cannot be placed.", "Market-FX levels swing with exchange rates (yen, won).",
                  "Generation per person reflects climate, income and industrial structure, not only abundance."),
      why_it_matters = "Abundance and affordability are distinct; the chart shows where they coincide.", event_link = "BAAJA framed around US affordability; the US is already the cheapest of the four on industrial power.",
      question_2027 = "Will US industrial prices stay below peers as load growth tightens supply?", data_quality = "medium (price definitions differ; four economies)",
      originality = "medium-high", suitability = "medium: honest but sparse", headline = "The US pairs abundant electricity with the cheapest industrial power among major peers",
      subhead = "Generation per person vs industrial electricity price, 2024"))

  # Latest available year per country (distinguished by label).
  ly <- sapply(PRICE4, function(i) max(el$year[el$iso == i & !is.na(el$usd_mwh)]))
  bl <- do.call(rbind, lapply(PRICE4, function(i) { f <- bub_frame(i, ly[[i]], min(ly[[i]], 2025)); f$size <- unname(pnv_last(i, 2024, "mva_cd")); f$share <- latest_share(i); f }))
  yir_render("03B_abundance_geography_latest", FAMILY, function() yir_panels(list(
    list(plot = ab_bubble(bl, xlab = "Electricity generation per person, MWh (price year)", ylab = "Industrial price, USD/MWh (cheaper = higher)",
                          family = FAM, xlim = XL, share_lims = c(0.18, 0.32), show_year = TRUE), h = 4.0, title = "A. Latest available year for each economy (year in label)"),
    list(plot = strip_plot(NO_PRICE, 2025, XL), h = 0.95, title = "B. No comparable official industrial price series (2025 generation)"))),
    body_h = 5.3, title = "Latest data: the ranking of industrial power prices is unchanged",
    subtitle = "Generation per person vs industrial electricity price, latest available year for each economy",
    notes = c("Note: Years differ by economy (label). Japan latest is FY2024 (Apr 2024-Mar 2025). MVA and electricity share are 2024 values. See Chart 3B for definitions."),
    source = paste0("Sources: as Chart 3B."), data = bl,
    meta = list(measures = "As 03B_abundance_geography, using each economy's latest price year.",
                finding = paste(sprintf("%s %s: %.1f MWh/person, $%.0f/MWh", bl$label, bl$year_lab, bl$x, bl$y), collapse = "; "),
                coverage = "US 2025, EU 2025, Korea 2025, Japan FY2024", vintage = VINT, publication = FALSE, recommended = FALSE, variant_of = "03B_abundance_geography",
                caveats = c("Mixed years; do not read gaps between points as same-year differences."), data_quality = "medium", originality = "medium", suitability = "medium"))

  # Arrows 2015 -> 2024 in real 2024 USD.
  ar <- data.frame(iso = PRICE4, x0 = pnv(PRICE4, 2015, "gen_mwh_pc"), y0 = pv(PRICE4, 2015, "real_usd2024_mwh"),
                   x1 = pnv(PRICE4, 2024, "gen_mwh_pc"), y1 = pv(PRICE4, 2024, "real_usd2024_mwh"), label = ab_name(PRICE4))
  ar$label2 <- ifelse(ar$iso == "JPN", "Japan (FY)", ar$label)
  build_ar <- function() ggplot(ar) +
    geom_segment(aes(x = x0, y = y0, xend = x1, yend = y1, colour = iso), linewidth = 0.9, arrow = grid::arrow(length = grid::unit(0.09, "in"), type = "closed")) +
    geom_point(aes(x0, y0, colour = iso), shape = 21, fill = YIR_INK[["surface"]], size = 2.2, stroke = 0.8) +
    geom_text(aes(x1, y1, label = label2, colour = iso), family = FAM, size = yir_pt(8.5), nudge_x = 0.55, hjust = 0) +
    ab_scale_country(PRICE4) + scale_y_reverse(expand = expansion(mult = 0.12)) + scale_x_continuous(limits = c(5, 15.5)) +
    yir_theme(family = FAM, grid = "both") + labs(x = "Electricity generation per person, MWh", y = "Real 2024 USD/MWh (cheaper = higher)")
  yir_render("03B_abundance_arrows", FAMILY, build_ar, body_h = 3.8,
    title = "Since 2015, real industrial power got dearer in Korea, Japan and the EU and cheaper in the US",
    subtitle = "Movement from 2015 (hollow) to 2024 (arrowhead): generation per person vs real industrial electricity price",
    notes = c("Note: Prices deflated with each economy's GDP deflator (EU: Eurostat EU-27 GDP price index) and converted at 2024 exchange rates, so currency swings do not drive the arrows. Japan fiscal years. China and India: no comparable price series."),
    source = paste0("Sources: as Chart 3B."), data = ar,
    meta = list(measures = "Change 2015-2024 in generation per person and real industrial electricity price.",
                finding = paste(sprintf("%s: %.1f->%.1f MWh/person, $%.0f->$%.0f/MWh (real 2024)", ar$label2, ar$x0, ar$x1, ar$y0, ar$y1), collapse = "; "),
                coverage = "US, EU, Japan (FY), Korea; 2015 and 2024", vintage = VINT, publication = TRUE, recommended = FALSE, variant_of = "03B_abundance_geography",
                caveats = c("Two endpoints only; 2022 price spike not shown."), data_quality = "medium", originality = "medium-high", suitability = "high"))

  # EU-member sensitivity: every EU member + the four economies (members never summed; EU aggregate shown for reference).
  mem <- CTRY$iso[CTRY$role == "eu_member"]
  bm <- bub_frame(c(PRICE4, mem), 2024, 2024)
  bm <- bm[!is.na(bm$x) & !is.na(bm$y), ]
  bm$group <- ifelse(bm$iso %in% PRICE4, "highlight", "context")
  sp <- suppressWarnings(stats::cor(bm$x, bm$y, method = "spearman"))
  yir_render("03B_abundance_eu_members", FAMILY, function() ab_scatter(bm, "Electricity generation per person, MWh (2024)", "Industrial price, USD/MWh (cheaper = higher)",
             family = FAM, yrev = TRUE), body_h = 4.6,
    title = "Within Europe, more electricity per person does not buy cheaper industrial power",
    subtitle = "EU member states (grey) with the EU aggregate, US, Japan and Korea, 2024",
    notes = c(sprintf("Note: Sensitivity view. Members are shown individually and are not added to the EU aggregate. Spearman rank correlation between generation per person and price across all points: %.2f. Eurostat band ID excl. VAT for members.", sp)),
    source = "Sources: as Chart 3B; Eurostat nrg_pc_205 for EU members.", data = bm,
    meta = list(measures = "Generation per person vs industrial price across EU members and the four comparable economies.",
                finding = sprintf("Spearman rank correlation %.2f (n = %d): high-generation Nordic states are cheap, but Germany, Italy and Ireland are expensive at moderate generation; abundance alone does not determine price.", sp, nrow(bm)),
                coverage = "EU-27 members + EU, US, Japan, Korea; 2024", vintage = VINT, publication = FALSE, recommended = FALSE, variant_of = "03B_abundance_geography",
                caveats = c("Member prices are band ID excl. VAT; network charges and levy exemptions vary by member."), data_quality = "medium-high", originality = "medium", suitability = "medium"))

  # Alternative specifications (2x2), reported with rank correlations in sens_3B_specs.csv.
  base <- bm[, c("iso", "label", "group")]
  base$gen_pc <- pnv(base$iso, 2024, "gen_mwh_pc")
  base$gen_cagr <- 100 * ab_cagr(pnv(base$iso, 2015, "gen_twh"), pnv(base$iso, 2024, "gen_twh"), 9)
  base$gen_per_mva <- pnv(base$iso, 2024, "gen_kwh_per_usd_mva")
  base$price_usd <- pv(base$iso, 2024, "usd_mwh"); base$price_ppp <- pv(base$iso, 2024, "ppp_mwh")
  base$ratio <- ratio$ratio[match(paste(base$iso, 2024), paste(ratio$iso, ratio$year))]
  specs <- list(list(x = "gen_cagr", y = "price_usd", xl = "Generation growth 2015-24, % a year", yl = "USD/MWh", t = "A. Supply growth vs price"),
                list(x = "gen_per_mva", y = "price_usd", xl = "Generation per USD of manufacturing VA, kWh", yl = "USD/MWh", t = "B. Supply relative to industry vs price"),
                list(x = "gen_pc", y = "ratio", xl = "Generation per person, MWh", yl = "Electricity / gas price ratio", t = "C. Electricity-to-gas price ratio"),
                list(x = "gen_pc", y = "price_ppp", xl = "Generation per person, MWh", yl = "PPP $/MWh", t = "D. Price at purchasing-power parity"))
  sens <- do.call(rbind, lapply(specs, function(s) { k <- !is.na(base[[s$x]]) & !is.na(base[[s$y]])
    data.frame(spec = s$t, x = s$x, y = s$y, n = sum(k), spearman = suppressWarnings(stats::cor(base[[s$x]][k], base[[s$y]][k], method = "spearman")),
               us_rank_y_low_is_1 = { r <- rank(base[[s$y]][k])[base$iso[k] == "USA"]; if (length(r)) r else NA }, n_ranked = sum(k)) }))
  sens <- rbind(data.frame(spec = "Base: generation per person vs USD price", x = "gen_pc", y = "price_usd", n = nrow(bm), spearman = sp,
                           us_rank_y_low_is_1 = rank(bm$y)[bm$iso == "USA"], n_ranked = nrow(bm)), sens)
  utils::write.csv(sens, yir_processed(FAMILY, "sens_3B_specs.csv"), row.names = FALSE)
  mk <- function(s) { d <- base[!is.na(base[[s$x]]) & !is.na(base[[s$y]]), ]; d$x <- d[[s$x]]; d$y <- d[[s$y]]
    ab_scatter(d, s$xl, s$yl, family = FAM, yrev = TRUE, label_all = FALSE) + theme(axis.title = element_text(size = 7.5)) }
  yir_render("03B_abundance_sensitivities", FAMILY, function() yir_panels(lapply(specs, function(s) list(plot = mk(s), h = 2.3, title = s$t))),
    body_h = 10, title = "Alternative specifications: the US stays among the cheapest; the abundance-price link stays weak",
    subtitle = "EU members (grey) with the EU, US, Japan and Korea, 2024; lower price / ratio plotted higher",
    notes = c(sprintf("Note: Spearman rank correlations: %s. Ratio = industrial electricity price / industrial gas price (US and Eurostat only).",
                      paste(sprintf("%s %.2f (n=%d)", sub("^[A-D]\\. ", "", sens$spec), sens$spearman, sens$n), collapse = "; "))),
    source = "Sources: as Chart 3B and 3D.", data = base,
    meta = list(measures = "Four alternative specifications of the 3B scatter.", finding = paste(sprintf("%s: rho %.2f, US price rank %s of %d", sens$spec, sens$spearman, sens$us_rank_y_low_is_1, sens$n_ranked), collapse = "; "),
                coverage = "As 03B_abundance_eu_members", vintage = VINT, publication = FALSE, recommended = FALSE, variant_of = "03B_abundance_geography",
                caveats = c("Correlations are descriptive, small-n and dominated by European members."), data_quality = "medium", originality = "medium", suitability = "analytical"))
}

# ================================ 3D ======================================================================================
if ("3D" %in% want) {
  BE <- 3.3   # heat pump (seasonal COP ~3) vs 90%-efficient gas boiler: break-even electricity/gas price ratio = 3 / 0.9
  rt <- ratio[ratio$year >= 2008 & ratio$iso %in% c("USA", "EU"), ]
  dT <- data.frame(iso = rt$iso, year = rt$year, value = rt$ratio, label = ab_name(rt$iso))
  mem <- CTRY$iso[CTRY$role == "eu_member"]
  avg <- function(v, iso, yrs, df) sapply(iso, function(i) mean(df[[v]][df$iso == i & df$year %in% yrs], na.rm = TRUE))
  sc <- data.frame(iso = c("USA", "EU", mem))
  sc$x <- avg("ratio", sc$iso, 2022:2024, ratio)
  sc$y <- 100 * avg("elec_share_ind", sc$iso, 2022:2024, panel)
  sc$y_tfc <- 100 * avg("elec_share_tfc", sc$iso, 2022:2024, panel)
  sc <- sc[is.finite(sc$x) & is.finite(sc$y), ]
  sc$label <- ab_name(sc$iso); sc$group <- ifelse(sc$iso %in% c("USA", "EU"), "highlight", "context")
  rho_ind <- stats::cor(sc$x, sc$y, method = "spearman"); rho_tfc <- stats::cor(sc$x, sc$y_tfc, method = "spearman")
  lastv <- function(i) { s <- dT[dT$iso == i, ]; s[which.max(s$year), ] }
  fin3D <- sprintf("Industrial electricity cost %.1fx gas per kWh in the US and %.1fx in the EU in %d (US %.1fx, EU %.1fx in 2019). Across the EU members and the US, a lower 2022-24 ratio goes with a higher industrial electricity share (Spearman %.2f; %.2f for total final consumption).",
                   lastv("USA")$value, lastv("EU")$value, lastv("EU")$year, dT$value[dT$iso == "USA" & dT$year == 2019], dT$value[dT$iso == "EU" & dT$year == 2019], rho_ind, rho_tfc)
  pT <- ab_line_panel(dT, "Electricity price / gas price (per kWh)", family = FAM, xlim = c(2008, 2025), hline = BE) +
    annotate("text", x = 2009.3, y = BE, label = "Heat-pump break-even (~3.3)", hjust = 0, vjust = -0.5, family = FAM, size = yir_pt(7), colour = YIR_INK[["muted"]])
  pS <- ab_scatter(sc, "Electricity / gas price ratio, industrial, 2022-24 average", "Electricity share of industrial final energy, %",
                   family = FAM, vline = BE, vlab = "Heat pump COP 3 vs\n90% gas boiler")
  yir_render("03D_elec_gas_ratio", FAMILY, function() yir_panels(list(
    list(plot = pT, h = 2.2, title = "A. Industrial electricity-to-gas price ratio"),
    list(plot = pS, h = 3.2, title = "B. Price ratio vs industrial electrification (EU members in grey)"))),
    body_h = 5.8, title = "Gas, not electricity, still sets the terms of industrial electrification",
    subtitle = "Industrial electricity price per kWh relative to industrial gas, and the share of industrial energy met by electricity",
    notes = c("Note: Ratios per kWh of energy (gas on gross calorific value). US: EIA industrial electricity / EIA industrial gas delivered by utilities (excludes cheaper direct purchases, so the US ratio is understated). EU: Eurostat band ID electricity / band I3 gas, both excl. VAT. Below ~3.3 a COP-3 heat pump beats a gas boiler on running cost; motors and EVs compete at far higher ratios. Japan, Korea, China, India: no comparable industrial gas price series."),
    source = paste0("Sources: EIA; Eurostat nrg_pc_205, nrg_pc_203; ", SRC_IEA, "."),
    data = rbind(data.frame(panel = "A", iso = dT$iso, year = dT$year, x = NA, value = dT$value), data.frame(panel = "B", iso = sc$iso, year = NA, x = sc$x, value = sc$y)),
    meta = list(measures = "Industrial electricity-to-gas price ratio over time (US, EU) and against industrial electrification across EU members and the US.",
                finding = fin3D, coverage = "US and EU 2008-2025; EU-27 members 2022-24", vintage = VINT, publication = TRUE, recommended = FALSE, variant_of = NULL,
                caveats = c("US gas price covers only LDC-delivered gas.", "Cross-section dominated by Europe; correlation is not causation (hydro-rich Nordics have both cheap power and electrified industry)."),
                why_it_matters = "Relative energy prices decide whether process heat electrifies.", event_link = "Hormuz and gas shocks raised gas more than power in 2022, then reversed.",
                question_2027 = "Does the post-2023 fall in gas prices re-widen the ratio and stall industrial electrification in Europe?",
                data_quality = "medium", originality = "medium-high", suitability = "high",
                headline = "Gas, not electricity, still sets the terms of industrial electrification", subhead = "Industrial electricity-to-gas price ratio and industrial electrification"))

  # Tax-basis sensitivity for the ratio (Eurostat only).
  tx <- ratio[ratio$iso %in% c("EU", "DEU", "FRA", "ITA", "ESP", "POL", "NLD", "SWE") & ratio$year >= 2015, c("iso", "year", "ratio", "ratio_x_tax", "ratio_i_tax")]
  tl <- rbind(data.frame(iso = tx$iso, year = tx$year, basis = "Excl. VAT (headline)", value = tx$ratio),
              data.frame(iso = tx$iso, year = tx$year, basis = "Excl. all taxes", value = tx$ratio_x_tax),
              data.frame(iso = tx$iso, year = tx$year, basis = "All taxes incl.", value = tx$ratio_i_tax))
  tl <- tl[!is.na(tl$value), ]; tl$label <- ab_name(tl$iso)
  bcol <- c("Excl. VAT (headline)" = YIR_COL[["blue"]], "Excl. all taxes" = YIR_COL[["accent"]], "All taxes incl." = YIR_INK[["muted"]])
  yir_render("03D_ratio_tax_sensitivity", FAMILY, function() ggplot(tl, aes(year, value, colour = basis)) +
      geom_hline(yintercept = BE, colour = YIR_INK[["hairline"]]) + geom_line(linewidth = 0.7) + facet_wrap(~label, ncol = 4) +
      scale_colour_manual(values = bcol) + scale_x_continuous(breaks = c(2016, 2020, 2024)) + yir_theme(family = FAM) +
      labs(x = NULL, y = "Electricity / gas price ratio"), body_h = 4.2,
    title = "Taxes and levies tilt the ratio against electricity in several member states",
    subtitle = "Industrial electricity-to-gas price ratio under three tax bases, EU and selected member states, 2015-2025",
    notes = c("Note: Eurostat bands ID (electricity) and I3 (gas). Grey line = heat-pump break-even ratio (~3.3). EU members shown individually as a sensitivity, not added to the EU."),
    source = "Source: Eurostat nrg_pc_205, nrg_pc_203.", data = tl,
    meta = list(measures = "Sensitivity of the electricity/gas ratio to tax treatment.",
                finding = paste(sapply(unique(tl$label), function(l) { s <- tl[tl$label == l & tl$year == max(tl$year[tl$label == l]), ]
                  sprintf("%s %d: %s", l, s$year[1], paste(sprintf("%s %.1f", s$basis, s$value), collapse = ", ")) }), collapse = "; "),
                coverage = "EU and 7 members, 2015-2025", vintage = VINT, publication = FALSE, recommended = FALSE, variant_of = "03D_elec_gas_ratio",
                caveats = c("Excl.-tax prices still include network charges."), data_quality = "high", originality = "medium", suitability = "analytical"))
  utils::write.csv(data.frame(spec = c("ratio vs industry elec share", "ratio vs TFC elec share"), spearman = c(rho_ind, rho_tfc), n = nrow(sc)),
                   yir_processed(FAMILY, "sens_3D.csv"), row.names = FALSE)
}

# ================================ 3E ======================================================================================
if ("3E" %in% want) {
  E_ISO <- c("USA", "CHN", "EU", "JPN", "KOR", "IND", "AUS", "CAN")
  e <- panel[panel$iso %in% E_ISO & panel$year >= 2005 & panel$year <= 2024, ]
  idx <- do.call(rbind, lapply(split(e, e$iso), function(s) { s <- s[order(s$year), ]
    rbind(data.frame(iso = s$iso, year = s$year, series = "Manufacturing value added (constant USD)", value = yir_index(s$mva_kd, s$year == 2010)),
          data.frame(iso = s$iso, year = s$year, series = "Industrial electricity consumption (TWh)", value = yir_index(s$ind_elec_twh, s$year == 2010))) }))
  idx <- idx[!is.na(idx$value), ]; idx$label <- factor(ab_name(idx$iso), levels = ab_name(E_ISO))
  scol <- c("Manufacturing value added (constant USD)" = YIR_COL[["blue"]], "Industrial electricity consumption (TWh)" = YIR_COL[["accent"]])
  cg <- function(v, i, y0, y1) ab_cagr(e[[v]][e$iso == i & e$year == y0], e[[v]][e$iso == i & e$year == y1], y1 - y0)
  fin3E <- paste(sapply(E_ISO, function(i) sprintf("%s MVA %+.1f%%/yr vs industrial electricity %+.1f%%/yr", ab_name(i), 100 * cg("mva_kd", i, 2015, 2024), 100 * cg("ind_elec_twh", i, 2015, 2024))), collapse = "; ")
  yir_render("03E_industrial_demand", FAMILY, function() ggplot(idx, aes(year, value, colour = series)) +
      geom_hline(yintercept = 100, colour = YIR_INK[["hairline"]], linewidth = 0.3) + geom_line(linewidth = 0.75) +
      facet_wrap(~label, ncol = 4, scales = "free_y") + scale_colour_manual(values = scol) +
      scale_x_continuous(breaks = c(2005, 2015, 2024)) + guides(colour = guide_legend(nrow = 2)) +
      yir_theme(family = FAM) + labs(x = NULL, y = "Index, 2010 = 100"), body_h = 4.4,
    title = "Industrial output and industrial electricity use have decoupled outside Asia's emerging economies",
    subtitle = "Manufacturing value added and industrial electricity consumption, index 2010 = 100, 2005-2024",
    notes = c("Note: Free y-axis per panel; starts 2005 to avoid early IEA reclassification breaks (US, Australia). Industrial electricity = IEA industry sector final consumption (excludes energy-industry own use and data centres, which sit in commercial services). Rising electricity use is not a goal in itself: efficiency gains lower it. US MVA: BEA real value added (FRED RVAMA) spliced to the WDI 2015 level; China: WDI industry value-added growth used as a proxy (flagged)."),
    source = paste0("Sources: ", SRC_IEA, "; ", SRC_WB, " (NV.IND.MANF.KD); BEA via FRED (RVAMA)."), data = idx,
    meta = list(measures = "Growth of manufacturing output vs industrial electricity use by economy.", finding = fin3E,
                coverage = "8 economies, 2005-2024", vintage = VINT, publication = TRUE, recommended = FALSE, variant_of = NULL,
                caveats = c("MVA in constant 2015 USD; China MVA series from WDI.", "IEA industry electricity excludes self-generation reporting differences across countries."),
                why_it_matters = "Shows whether industrial expansion is pulling electricity demand.", event_link = "BAAJA and reshoring policies assume new US industry needs new power.",
                question_2027 = "Does US industrial electricity use finally turn up with the 2022-25 factory build-out?",
                data_quality = "high", originality = "medium", suitability = "medium-high"))

  # Cross-country scatter: CAGR 2015-2024 of MVA vs industrial electricity.
  all_iso <- CTRY$iso[CTRY$role != "eu_member"]
  sx <- data.frame(iso = all_iso)
  pg <- function(v, i, y0, y1) ab_cagr(pnv(i, y0, v), pnv(i, y1, v), y1 - y0)
  sx$x <- 100 * pg("mva_kd", sx$iso, 2015, 2024); sx$y <- 100 * pg("ind_elec_twh", sx$iso, 2015, 2024)
  sx <- sx[is.finite(sx$x) & is.finite(sx$y), ]; sx$label <- ab_name(sx$iso); sx$group <- ifelse(sx$iso %in% E_ISO, "highlight", "context")
  rho <- stats::cor(sx$x, sx$y, method = "spearman")
  sx2 <- sx; sx2$x <- 100 * pg("mva_kd", sx2$iso, 2005, 2015); sx2$y <- 100 * pg("ind_elec_twh", sx2$iso, 2005, 2015)
  rho2 <- stats::cor(sx2$x, sx2$y, method = "spearman", use = "complete.obs")
  yir_render("03E_industry_scatter", FAMILY, function() ab_scatter(sx, "Manufacturing value added, % a year (2015-2024)", "Industrial electricity use, % a year (2015-2024)",
             family = FAM, diag = TRUE, hline = 0) + geom_vline(xintercept = 0, colour = YIR_INK[["hairline"]], linewidth = 0.3), body_h = 4.6,
    title = "Where factories grew fastest, industrial electricity use grew with them",
    subtitle = "Annual growth of manufacturing value added vs industrial electricity consumption, 2015-2024",
    notes = c(sprintf("Note: Dashed line = equal growth (constant electricity intensity). Points above it electrified or shifted to power-intensive industry; below it became more efficient or less power-intensive. Spearman %.2f (2005-15 window: %.2f).", rho, rho2)),
    source = paste0("Sources: ", SRC_IEA, "; ", SRC_WB, "."), data = sx,
    meta = list(measures = "Cross-country growth of manufacturing output vs industrial electricity use.",
                finding = sprintf("Spearman %.2f across %d economies (2015-24); %s.", rho, nrow(sx), paste(sprintf("%s (%.1f%%, %.1f%%)", sx$label[sx$group == "highlight"], sx$x[sx$group == "highlight"], sx$y[sx$group == "highlight"]), collapse = ", ")),
                coverage = "21 non-EU-member economies + EU; 2015-2024", vintage = VINT, publication = TRUE, recommended = FALSE, variant_of = "03E_industrial_demand",
                caveats = c("Growth rates are endpoint CAGRs; 2015 and 2024 cyclical positions differ."), data_quality = "high", originality = "medium", suitability = "high"))
  utils::write.csv(data.frame(window = c("2015-2024", "2005-2015"), spearman = c(rho, rho2)), yir_processed(FAMILY, "sens_3E.csv"), row.names = FALSE)

  it <- e[!is.na(e$ind_elec_kwh_per_usd_mva), ]
  dI <- data.frame(iso = it$iso, year = it$year, value = it$ind_elec_kwh_per_usd_mva, label = ab_name(it$iso))
  yir_render("03E_industrial_intensity", FAMILY, function() ab_line_panel(dI, "kWh per USD of manufacturing value added (2015 prices)", family = FAM, xlim = c(2000, 2024)),
    body_h = 3.6, title = "Industrial electricity intensity: falling almost everywhere except where industry is getting heavier",
    subtitle = "Industrial electricity consumption per USD of manufacturing value added (constant 2015 USD), 2000-2024",
    notes = c("Note: Industry electricity (IEA) includes mining and construction; denominator is manufacturing only, so mining-heavy Australia and Canada read high."),
    source = paste0("Sources: ", SRC_IEA, "; ", SRC_WB, "."), data = dI,
    meta = list(measures = "Industrial electricity intensity of manufacturing output.",
                finding = paste(sapply(E_ISO, function(i) { s <- dI[dI$iso == i, ]; sprintf("%s %.2f->%.2f", ab_name(i), s$value[s$year == min(s$year)], s$value[s$year == max(s$year)]) }), collapse = "; "),
                coverage = "8 economies, 2000-2024", vintage = VINT, publication = FALSE, recommended = FALSE, variant_of = "03E_industrial_demand",
                caveats = c("Numerator/denominator scope mismatch (industry vs manufacturing)."), data_quality = "medium", originality = "low", suitability = "analytical"))
}
