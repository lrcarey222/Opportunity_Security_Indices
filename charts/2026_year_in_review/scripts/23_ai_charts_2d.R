# Chart family 2: Chart 2D (data centres versus electricity supply): historical, scenario and regional versions.
#
#   Rscript charts/2026_year_in_review/scripts/23_ai_charts_2d.R
source(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])), "lib_render.R"))
source(yir_path("R", "ai_data.R")); source(yir_path("R", "ai_charts.R"))
FAMILY <- "02_ai"
rd <- function(f, ...) utils::read.csv(yir_processed(FAMILY, f), stringsAsFactors = FALSE, check.names = FALSE, na.strings = c("", "NA"), ...)
f0 <- function(x) formatC(x, format = "f", digits = 0, big.mark = ",")
f1 <- function(x) formatC(x, format = "f", digits = 1, big.mark = ",")
args <- commandArgs(trailingOnly = TRUE)
todo <- if (length(args)) strsplit(args[1], ",")[[1]] else c("hist", "scen", "reg")
VINTAGE <- paste0("Retrieved ", format(Sys.Date(), "%d %b %Y"), "; Ember monthly to Oct 2026; EIA-860M Oct 2026; EIA-930 to Nov 2026; EIA-861M to Sep 2026.")

# ---- shared inputs ------------------------------------------------------------------------------------------------------
em <- rd("ember_monthly.csv"); em$year <- as.integer(substr(em$date, 1, 4))
us <- em[em$iso == "USA", ]
ny <- stats::aggregate(date ~ year, us[us$source == "Demand", ], length)
full_years <- ny$year[ny$date == 12]
ya <- stats::aggregate(twh ~ year + source, us[us$year %in% full_years, ], sum)
ch <- function(src, y0, y1) ya$twh[ya$source == src & ya$year == y1] - ya$twh[ya$source == src & ya$year == y0]
Y0 <- 2023; Y1 <- max(full_years)
iea <- utils::read.csv(yir_path("data", "raw", FAMILY, "manual", "iea_datacentre_projections.csv"), stringsAsFactors = FALSE)
ieav <- function(reg, y) iea$value[iea$region == reg & iea$year == y & iea$metric == "data-centre electricity consumption"]
lbnl <- utils::read.csv(yir_path("data", "raw", FAMILY, "manual", "lbnl_us_datacentre_2025update.csv"), stringsAsFactors = FALSE)

gens <- rd("eia860m_generators.csv"); gens$op_year <- as.integer(substr(gens$op_date, 1, 4))
pl <- rd("eia860m_planned.csv"); pl$op_year <- as.integer(substr(pl$op_date, 1, 4))
obs <- stats::aggregate(mw ~ op_year + group, gens[gens$op_year >= 2018 & !is.na(gens$mw), ], sum)
obs$type <- ifelse(obs$op_year == 2026, "partial", "observed")
plan <- stats::aggregate(mw ~ op_year + group, pl[pl$op_year >= 2026 & pl$op_year <= 2030 & !is.na(pl$mw), ], sum); plan$type <- "planned"
pl$advanced <- grepl("^\\((U|V|TS)\\)", pl$plan_status)
adv <- stats::aggregate(mw ~ op_year, pl[pl$op_year >= 2026 & pl$op_year <= 2030 & !is.na(pl$mw), ], sum)
advu <- stats::aggregate(mw ~ op_year, pl[pl$op_year >= 2026 & pl$op_year <= 2030 & pl$advanced & !is.na(pl$mw), ], sum)
adv$under_construction <- advu$mw[match(adv$op_year, advu$op_year)]
utils::write.csv(adv, yir_processed(FAMILY, "eia860m_planned_by_year_status.csv"), row.names = FALSE)
addn <- rbind(obs, plan); addn$gw <- addn$mw / 1e3
addn$year_lab <- ifelse(addn$type == "partial", "2026\nJan-Oct", ifelse(addn$type == "planned", paste0(addn$op_year, "\nplan"), as.character(addn$op_year)))
addn$year_lab[addn$type == "planned" & addn$op_year == 2026] <- "2026\nNov-Dec plan"
utils::write.csv(addn, yir_processed(FAMILY, "us_capacity_additions.csv"), row.names = FALSE)
tot <- stats::aggregate(gw ~ op_year + type, addn, sum)
tgw <- function(y, ty = "observed") f1(tot$gw[tot$op_year == y & tot$type == ty])

# ---- 2D historical ------------------------------------------------------------------------------------------------------
if ("hist" %in% todo) {
  dc_ch <- ieav("United States", Y1) - ieav("United States", Y0)
  gen_src <- c(Solar = "Solar", Wind = "Wind", Gas = "Gas", Coal = "Coal", Nuclear = "Nuclear", Hydro = "Hydro")
  other <- sum(sapply(c("Bioenergy", "Other renewables", "Other fossil"), ch, Y0, Y1))
  inc <- rbind(data.frame(item = "Data centres (IEA estimate)", group = "Data centres", twh = dc_ch),
               data.frame(item = "Total US electricity demand", group = "Total demand", twh = ch("Demand", Y0, Y1)),
               data.frame(item = "US generation, by source", group = c(names(gen_src), "Other"),
                          twh = c(sapply(gen_src, ch, Y0, Y1), other)))
  firm_ch <- sum(sapply(c("Gas", "Coal", "Nuclear", "Hydro", "Bioenergy", "Other fossil", "Other renewables"), ch, Y0, Y1))
  vre_ch <- ch("Solar", Y0, Y1) + ch("Wind", Y0, Y1)
  utils::write.csv(inc, yir_processed(FAMILY, "us_energy_increments.csv"), row.names = FALSE)
  hist_add <- addn[addn$type != "planned", ]
  hist_add$year_lab <- factor(hist_add$year_lab, unique(hist_add$year_lab[order(hist_add$op_year)]))
  fin2d <- sprintf("%d-%d: US data-centre use rose about %s TWh (IEA estimate) while total demand rose %s TWh and solar plus wind generation %s TWh (dispatchable sources %s TWh). Capacity entering service: %s GW in 2023, %s GW in 2024, %s GW in 2025, mostly solar and batteries.",
                   Y0, Y1, f0(dc_ch), f0(ch("Demand", Y0, Y1)), f0(vre_ch), sprintf("%+.0f", firm_ch), tgw(2023), tgw(2024), tgw(2025))
  message(fin2d)
  yir_render("02D_ai_datacentres_vs_supply", FAMILY,
    build = function() yir_panels(list(
      list(plot = ai_chart_2d_energy(inc, FAM), h = 2.0, title = sprintf("A. Energy: change in annual electricity, %d to %d (TWh)", Y0, Y1)),
      list(plot = ai_chart_capacity_additions(hist_add, FAM), h = 2.5, title = "B. Capacity: new generating capacity entering service each year (GW)"))),
    title = "So far, new US supply has outpaced data-centre demand growth",
    subtitle = sprintf("United States. Energy (TWh) and capacity (GW) shown separately: change %d-%d and annual additions 2018-2026", Y0, Y1),
    notes = c(sprintf("Note: Data-centre consumption is an IEA modelled estimate (%d TWh in %d, %d in %d). Generation and demand from Ember (demand = generation + net imports). Capacity = net summer MW entering operation (EIA-860M, incl. units since retired); 2026 = Jan-Oct (faded). A GW of solar or batteries yields far fewer TWh, and less firm supply, than a GW of gas or nuclear.",
                  ieav("United States", Y0), Y0, ieav("United States", Y1), Y1)),
    source = "Sources: IEA, Key Questions on Energy and AI (2026), Table A.4; Ember monthly electricity data; EIA-860M (Oct 2026 inventory).",
    data = rbind(data.frame(panel = "A", item = inc$item, group = inc$group, year = paste(Y0, Y1, sep = "-"), value = inc$twh, unit = "TWh change"),
                 data.frame(panel = "B", item = "capacity added", group = hist_add$group, year = as.character(hist_add$op_year), value = hist_add$gw, unit = "GW")),
    meta = list(measures = "US data-centre electricity growth against total demand and generation growth (TWh), and annual capacity additions (GW).",
                finding = fin2d, coverage = sprintf("United States; %d-%d (energy), 2018-Oct 2026 (capacity)", Y0, Y1), vintage = VINTAGE,
                caveats = c("Data-centre TWh are modelled estimates (IEA); LBNL differs (147 TWh in 2022 -> 192 TWh in 2024).",
                            "The national balance hides regional constraints (see 02D_ai_regional_balance).",
                            "GW of solar/batteries and GW of firm capacity are not equivalent in energy or reliability terms."),
                publication = TRUE, recommended = FALSE, variant_of = NULL,
                why_it_matters = "Tests directly whether physical supply has kept up with AI-driven demand, comparing like with like units.",
                event_link = "Huang placed energy at the base of the AI stack; this is the base layer's recent record.",
                question_2027 = "Can firm additions (gas turbines, nuclear uprates, geothermal) and batteries keep pace if data-centre demand follows LBNL's reference path?",
                data_quality = "medium-high: official generation and inventory data; data-centre TWh modelled",
                originality = "medium", suitability = "high", headline = "So far, new US supply has outpaced data-centre demand growth",
                subhead = "TWh and GW shown separately"))
}

# ---- 2D scenario -----------------------------------------------------------------------------------------------------------
if ("scen" %in% todo) {
  plan_add <- addn[addn$op_year >= 2023, ]
  plan_add$year_lab <- factor(plan_add$year_lab, unique(plan_add$year_lab[order(plan_add$op_year, plan_add$type != "planned")]))
  plan_add$year_lab <- factor(plan_add$year_lab, unique(plan_add$year_lab[order(plan_add$op_year, plan_add$type == "planned")]))
  incr <- data.frame(item = c("Data centres: LBNL reference", "Data centres: IEA Base Case", "All US demand: IEA forecast"),
                     twh = c(lbnl$twh[lbnl$series == "reference" & lbnl$year == 2030] - lbnl$twh[lbnl$series == "reference" & lbnl$year == 2025],
                             ieav("United States", 2030) - ieav("United States", 2025),
                             iea$value[iea$metric == "total electricity demand (net)" & iea$year == 2030] - iea$value[iea$metric == "total electricity demand (net)" & iea$year == 2025]))
  utils::write.csv(incr, yir_processed(FAMILY, "us_increments_2025_2030.csv"), row.names = FALSE)
  p_incr <- function() ggplot2::ggplot(incr, ggplot2::aes(twh, factor(item, rev(item)))) +
    ggplot2::geom_col(fill = YIR_INK[["surface"]], colour = rep(c(YIR_COL[["accent"]], YIR_COL[["blue"]], YIR_INK[["secondary"]]), length.out = 3),
                      linewidth = 0.7, linetype = "22", width = 0.6) +
    ggplot2::geom_text(ggplot2::aes(label = paste0("+", f0(twh), " TWh")), hjust = -0.1, size = yir_pt(7.5), family = FAM, colour = YIR_INK[["primary"]]) +
    ggplot2::scale_x_continuous(limits = c(0, max(incr$twh) * 1.28), expand = c(0, 0)) + yir_theme(family = FAM, grid = "x") +
    ggplot2::labs(x = "Increase in TWh per year, 2025 to 2030", y = NULL) + ggplot2::theme(axis.text.y = ggplot2::element_text(colour = YIR_INK[["primary"]]))
  uc <- adv[adv$op_year %in% 2027:2030, ]
  uc_share <- 100 * sum(uc$under_construction, na.rm = TRUE) / sum(uc$mw)
  pgw <- function(y) f0(tot$gw[tot$op_year == y & tot$type == "planned"])
  yir_render("02D_ai_datacentres_vs_supply_scenarios", FAMILY,
    build = function() yir_panels(list(
      list(plot = ai_chart_dc_scenario(lbnl, iea, FAM), h = 2.4, title = "A. US data-centre electricity use, history and projections (TWh)"),
      list(plot = p_incr(), h = 1.15, title = "B. Projected growth, 2025 to 2030 (TWh)"),
      list(plot = ai_chart_capacity_additions(plan_add, FAM, ylab = "GW"), h = 2.3,
           title = "C. Capacity entering service: observed 2023-26 and developer plans (GW; faded = plan)"))),
    title = "On LBNL's central path, data centres alone would add as much demand as IEA expects for the whole US",
    subtitle = "United States. Energy (TWh) and capacity (GW) in separate panels; dashed, hollow and faded = projections and plans",
    notes = c(sprintf("Note: LBNL band = its 'compounded uncertainty' range; LBNL values digitized from the report figure where not stated (+/-2-8 TWh). IEA forecasts net demand. Plans are developer-reported EIA-860M units: %s%% of 2027-2030 planned GW was under construction or testing in Oct 2026; planned volumes fall in later years partly because developers report late.", f0(uc_share))),
    source = "Sources: LBNL, US Data Center Energy Usage Report: 2025 Update (2026); IEA, Key Questions on Energy and AI and Electricity 2026; EIA-860M (Oct 2026).",
    data = rbind(data.frame(panel = "A", series = lbnl$series, year = lbnl$year, value = lbnl$twh, unit = "TWh"),
                 data.frame(panel = "B", series = incr$item, year = 2030, value = incr$twh, unit = "TWh increase 2025-2030"),
                 data.frame(panel = "C", series = paste(plan_add$group, plan_add$type), year = plan_add$op_year, value = plan_add$gw, unit = "GW")),
    meta = list(measures = "US data-centre electricity projections to 2030 against projected total demand growth and planned capacity additions.",
                finding = sprintf("LBNL's reference path adds %s TWh of data-centre demand 2025-2030, about as much as IEA's forecast for all US demand growth (+%s TWh); IEA's own data-centre Base Case adds %s TWh. Developers report %s GW planned for 2027 and %s GW for 2028 (%s%% of 2027-30 plans under construction).",
                                  f0(incr$twh[1]), f0(incr$twh[3]), f0(incr$twh[2]), pgw(2027), pgw(2028), f0(uc_share)),
                coverage = "United States; 2017-2030", vintage = "LBNL 2025 Update (Jun 2026); IEA Apr 2026 / Feb 2026; EIA-860M Oct 2026",
                caveats = c("Projections span a wide range (2030: IEA 426 TWh vs LBNL 521-843 TWh).", "Planned capacity is not committed capacity.",
                            "LBNL and IEA differ in scope and method; IEA total-demand forecast (Feb 2026) predates its Apr 2026 data-centre case."),
                publication = TRUE, recommended = FALSE, variant_of = "02D_ai_datacentres_vs_supply",
                data_quality = "medium: projections and digitized values", originality = "medium", suitability = "medium-high"))
}

# ---- 2D regional -----------------------------------------------------------------------------------------------------------
if ("reg" %in% todo) {
  rg <- rd("eia930_regions_t12m.csv")
  r0 <- rg[rg$lag_years == 0, ]; r4 <- rg[rg$lag_years == 4, ]
  rr <- merge(r0[, c("region", "region_name", "demand", "ng", "window")], r4[, c("region", "demand", "ng", "window")], by = "region", suffixes = c("", "_0"))
  rr$d_demand <- rr$demand - rr$demand_0; rr$d_ng <- rr$ng - rr$ng_0
  utils::write.csv(rr, yir_processed(FAMILY, "eia930_regions_change.csv"), row.names = FALSE)
  s <- rd("eia861m_sales_state_monthly.csv"); s$date <- as.Date(s$date)
  last_m <- max(s$date)
  w1 <- s$date > seq(last_m, by = "-1 year", length.out = 2)[2]
  w0 <- s$date > seq(last_m, by = "-5 years", length.out = 2)[2] & s$date <= seq(last_m, by = "-4 years", length.out = 2)[2]
  com <- merge(stats::aggregate(commercial ~ state, s[w1, ], sum), stats::aggregate(commercial ~ state, s[w0, ], sum), by = "state", suffixes = c("", "_0"))
  com$d_twh <- (com$commercial - com$commercial_0) / 1e6
  com <- com[order(-com$d_twh), ]
  utils::write.csv(com, yir_processed(FAMILY, "commercial_sales_change_by_state.csv"), row.names = FALSE)
  top <- utils::head(com, 10); top$state <- factor(top$state, rev(top$state))
  p_state <- function() ggplot2::ggplot(top, ggplot2::aes(d_twh, state)) + ggplot2::geom_col(fill = YIR_COL[["accent"]], width = 0.65) +
    ggplot2::geom_text(ggplot2::aes(label = paste0("+", f1(d_twh))), hjust = -0.15, size = yir_pt(7), family = FAM, colour = YIR_INK[["secondary"]]) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0, 0.15))) + yir_theme(family = FAM, grid = "x") +
    ggplot2::labs(x = "Change in commercial-sector retail sales, TWh per year", y = NULL)
  mida <- rr[rr$region == "MIDA", ]; tex <- rr[rr$region == "TEX", ]
  fin <- sprintf("Over the four years to Nov 2026, Texas (ERCOT) demand rose %s TWh and in-region generation %s TWh; the Mid-Atlantic (PJM) region's demand rose %s TWh but generation %s TWh. Virginia led commercial-sales growth (+%s TWh, 12 months to %s vs four years earlier).",
                 f0(tex$d_demand), f0(tex$d_ng), f0(mida$d_demand), f0(mida$d_ng), f1(com$d_twh[com$state == "VA"]), format(last_m, "%b %Y"))
  message(fin)
  yir_render("02D_ai_regional_balance", FAMILY,
    build = function() yir_panels(list(
      list(plot = ai_chart_regional(rr, FAM), h = 3.3, title = "A. Change in annual demand and in-region generation, 12 months to Nov 2026 vs Nov 2022 (TWh)"),
      list(plot = p_state(), h = 2.3, title = sprintf("B. Commercial-sector sales growth, top 10 states (12 months to %s vs %s)", format(last_m, "%b %Y"), format(seq(last_m, by = "-4 years", length.out = 2)[2], "%b %Y"))))),
    title = "Texas built generation to match its demand surge; in the Mid-Atlantic, demand outgrew local supply",
    subtitle = "Lower-48 regions (EIA-930) and states (EIA-861M); trailing 12 months, change over four years, TWh",
    notes = c("Note: Regions are EIA-930 balancing-authority aggregates (Mid-Atlantic approximates PJM, Texas = ERCOT, Midwest approximates MISO). Demand growth above in-region generation growth means more imports or fewer exports, not a shortage in itself. Commercial sales include most data centres but also other buildings; some data centres are billed as industrial."),
    source = "Sources: EIA Hourly Electric Grid Monitor (EIA-930) region files; EIA-861M monthly sales by state.",
    data = rr,
    meta = list(measures = "Regional mismatch between demand growth and in-region generation growth (TWh), and state commercial-sales growth.",
                finding = fin, coverage = "13 Lower-48 regions; 50 states + DC", vintage = VINTAGE, publication = TRUE,
                caveats = c("EIA-930 is operational data subject to revision; one day missing in some 12-month windows (364 days).",
                            "Regions trade power; a gap between demand and in-region generation growth is a change in net imports, not unserved demand."),
                recommended = FALSE, variant_of = "02D_ai_datacentres_vs_supply",
                data_quality = "medium-high", originality = "high: regional energy balance rather than national totals", suitability = "medium-high"))
}
