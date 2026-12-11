# Datawrapper versions of the trade-fence explainer charts (scripts/trade_fence_explainer/04_datawrapper.R).
# Pure: takes the chart CSVs (outputs/trade_fence_explainer/data/, read by the script into a named list `d`) and
# returns one spec per chart: key, title, Datawrapper type, data frame, and metadata (describe, annotate, visualize,
# axes). The script creates or updates the charts through the Datawrapper API in the NEIS theme.
#
# Settings use Datawrapper's documented metadata keys and otherwise lean on the NEIS theme defaults. Categorical
# cell grids (charts 5 and 6 of the article) are tables whose cells carry coloured-square glyphs, because a table
# heatmap colours numbers, not categories.

TFE_DW_SOURCE <- "NEIS analysis of US Census Bureau data (via the Trade War Tracker), UN Comtrade and Federal Register notices"
TFE_DW_BYLINE <- "NEIS / RMI"
TFE_DW_CAUSAL <- "Policy events are shown for context; changes in trade flows cannot be attributed to individual measures from these descriptive charts alone."
TFE_DW_TRI <- "Trade Restrictiveness Index (Waugh): the uniform tariff with the same welfare cost as the actual tariffs, on 2024 import weights; it is not an average tariff."
TFE_DW_VERDICT_SQ <- c(Aligned = "\U0001F7E9", `Taxes trusted partners` = "\U0001F7EA", `Fence above recommendation` = "\U0001F7E7",
                       `Fence below recommendation / missing` = "\U0001F7E5")
TFE_DW_TECH <- c(Batteries = "Batteries", `Electric Vehicles` = "Electric vehicles", Solar = "Solar", Wind = "Wind",
                 `Electric Grid` = "Electric grid", Nuclear = "Nuclear", Gas = "Gas", Oil = "Oil", Coal = "Coal")
TFE_DW_VERDICT_COL <- c(Aligned = "#0e8a3a", `Taxes trusted partners` = "#7b4fbf", `Fence above recommendation` = "#c98500",
                        `Fence below recommendation / missing` = "#d03b3b")
# The 25 November 2026 USTR Section 301 structural-excess-capacity proposals (PROPOSED, NOT IN FORCE; R/trade_fence_explainer/
# ustr_proposal.R). Every chart that shows them names the source and says they are not in force.
TFE_DW_USTR <- "USTR determinations and proposed actions of 25 November 2026"
TFE_DW_USTR_SOURCE <- paste0("NEIS analysis of the ", TFE_DW_USTR, " (14 Section 301 structural-excess-capacity investigations), Trade War Tracker statutory rates and US Census Bureau data")
TFE_DW_PROP_COL <- "#d6457c"
tfe_dw_ustr_note <- function(snapshot = "4 December 2026") {
  sprintf("Proposed, not in force: %s in 14 Section 301 structural-excess-capacity investigations (comments due 5 January 2027, hearings from 25 January 2027). Each notice's 'up to' rate is added to the %s statutory regime, net of MFN and existing Section 301 tariffs (EU, Japan, Korea, Switzerland, Taiwan), of existing Section 301 tariffs (the others) or, for China, of the forced-labour Section 301 duty only; annex goods and goods under the listed Section 232 actions are exempt, except for China.",
          TFE_DW_USTR, snapshot)
}

tfe_dw_spec <- function(key, title, type, data, intro, notes, source = TFE_DW_SOURCE, visualize = list(), axes = NULL,
                        source_url = "") {
  meta <- list(describe = list(intro = intro, `source-name` = source, `source-url` = source_url, byline = TFE_DW_BYLINE),
               annotate = list(notes = notes), visualize = visualize)
  if (!is.null(axes)) meta$axes <- axes
  list(key = key, title = title, type = type, data = data, metadata = meta)
}
r1 <- function(x, d = 1) round(x, d)
bn <- function(x) round(x / 1e9, 1)

tfe_dw_specs <- function(d, period = "January-August", data_month = "August 2026", snapshot = "4 December 2026") {
  out <- list()
  add <- function(s) out[[length(out) + 1]] <<- s
  snap_lab <- paste(sub("^([0-9]+ [A-Za-z]{3})[A-Za-z]* ", "\\1 ", snapshot), "statutory")   # "4 Dec 2026 statutory"
  f1d <- function(x) sprintf("%.1f", x)

  # 1a-1d: what America trades
  bt <- d$tech[!is.na(d$tech$imports_2026), ]
  lab <- function(x) sprintf("%s (net %s$%sbn)", TFE_DW_TECH[x$tech], ifelse(x$balance_2026 < 0, "−", "+"), formatC(abs(x$balance_2026) / 1e9, format = "f", digits = 1))
  for (g in c("Clean energy and grid", "Fuels (oil, gas, coal)")) {
    x <- bt[bt$group == g, ]
    x <- x[order(-x$imports_2026), ]
    add(tfe_dw_spec(
      if (g == "Clean energy and grid") "00a_trade_by_tech_clean" else "00a_trade_by_tech_fuels",
      if (g == "Clean energy and grid") "America imports far more clean-energy and grid goods than it exports" else "The US is a net exporter of fuels",
      "d3-bars-grouped",
      data.frame(Technology = lab(x), `Imports ($bn)` = bn(x$imports_2026), `Exports ($bn)` = bn(x$exports_2026), check.names = FALSE),
      sprintf("US imports and exports, %s 2026, $bn; net balance in brackets.", period),
      "Technology totals are attributed: a product in several technologies (static converters, switchgear, cable) counts in each, so rows overlap. Producing stages only (Deployment repeats Assembly).",
      visualize = list(`custom-colors` = list(`Imports ($bn)` = "#016787", `Exports ($bn)` = "#a3b53a"))))
  }
  st <- d$stage
  for (b in unique(st$basket)) {
    x <- st[st$basket == b, ]
    clean <- grepl("^Clean", b)
    add(tfe_dw_spec(
      if (clean) "00a_trade_by_stage_clean" else "00a_trade_by_stage_all",
      if (clean) sprintf("%s%% of clean-energy and grid imports are assembled goods", round(100 * x$import_share_of_basket[x$stage == "Assembly"])) else "Across all electro-industrial goods, the US exports raw materials and fuels and imports equipment",
      "d3-bars-grouped",
      data.frame(Stage = x$stage, `Imports ($bn)` = bn(x$imports_2026), `Exports ($bn)` = bn(x$exports_2026), check.names = FALSE),
      sprintf("US imports and exports by supply-chain stage, %s 2026, $bn (%s).", period, tolower(b)),
      "Each HS6 product is counted once; a product in different stages of different technologies is split equally between them. Deployment is not a traded stage.",
      visualize = list(`custom-colors` = list(`Imports ($bn)` = "#016787", `Exports ($bn)` = "#a3b53a"))))
  }

  # 2: rewiring scatter and timeline table
  rw <- d$rewiring[!d$rewiring$tech %in% c("Oil", "Gas", "Coal", "Refined copper cathodes"), ]
  add(tfe_dw_spec("00b_trade_rewiring", "US electro-industrial trade is being rewired, not simply reduced", "d3-scatter-plot",
    stats::setNames(data.frame(ifelse(is.na(rw$label), rw$tech, rw$label), r1(rw$imports_change_pct), r1(100 * (rw$china_share_2026 - rw$china_share_2024)),
                               bn(rw$imports_2026), rw$kind),
                    c("Label", "Change in imports (%)", "Change in China's share (pts)", sprintf("Imports %s 2026 ($bn)", period), "Kind")),
    sprintf("Change in US imports and in China's share of them, %s 2024 to 2026; bubble size is 2026 imports. Left/below zero = falling imports / falling China share.", period),
    paste("A falling China share is not by itself a success: it can reflect rerouting, Chinese-owned plants abroad or a smaller market. China = imports recorded from China (Hong Kong and Macao not separable).", TFE_DW_CAUSAL),
    axes = list(x = "Change in imports (%)", y = "Change in China's share (pts)", size = sprintf("Imports %s 2026 ($bn)", period), color = "Kind", labels = "Label"),
    visualize = list(`color-category` = list(map = list(Technology = "#1189b1", `Product group` = "#55c3c4")), `show-color-key` = TRUE,
                     size = "dynamic", `max-size` = 40)))
  tl <- d$timeline[toupper(d$timeline$key_event) == "TRUE", ]
  # proposed actions (e.g. the 25 November 2026 USTR Section 301 proposals) are flagged in their own column
  prop_tl <- grepl("propos", paste(tl$authority, tl$short_label), ignore.case = TRUE)
  add(tfe_dw_spec("00c_policy_timeline", "The policy environment changed fast between the two trade windows", "tables",
    data.frame(Date = tl$date, Measure = tl$short_label, Status = ifelse(prop_tl, "Proposed, not in force", "Adopted"),
               Authority = tl$authority, Products = tl$products_technologies, Countries = tl$countries, check.names = FALSE),
    sprintf("Key US measures for the electro-industrial stack, January 2024 to the %s snapshot%s.", snapshot,
            if (any(prop_tl)) ", including USTR's proposed Section 301 actions of 25 November 2026 (proposed, not in force)" else ""),
    paste(TFE_DW_CAUSAL, if (any(prop_tl)) sprintf("Status 'Proposed, not in force': the %s in 14 Section 301 structural-excess-capacity investigations, open for comment until 5 January 2027 (hearings from 25 January 2027); they are not part of the %s regime.", TFE_DW_USTR, snapshot),
          "Full list with primary-source links: data/00_policy_timeline.csv."),
    source = paste0("Federal Register; HTSUS; Trade War Tracker registry (2025 IEEPA steps)", if (any(prop_tl)) paste0("; ", TFE_DW_USTR) else "")))

  # 2c: global export growth (multiple lines)
  if (!is.null(d$world)) {
    wx <- d$world
    tl <- c("Batteries", "Electric Vehicles", "Solar", "Wind", "Electric Grid", "Nuclear", "Gas", "Oil", "Coal")
    wide <- stats::reshape(wx[c("time", "tech", "index")], idvar = "time", timevar = "tech", direction = "wide")
    names(wide) <- sub("^index\\.", "", names(wide))
    wide <- wide[order(wide$time), c("time", intersect(tl, names(wide)))]
    wide[-1] <- lapply(wide[-1], function(v) round(v, 1))
    names(wide) <- c("Month", unname(TFE_DW_TECH[names(wide)[-1]]))
    endm <- wx$end_month[1]
    last <- wx[wx$time == endm, ]
    last <- last[order(-last$index), ]
    add(tfe_dw_spec("00d_world_export_growth", "Global exports of electro-industrial technologies since 2020", "multiple-lines", wide,
      sprintf("Exports by the world's main reporting economies, 12-month rolling total; index, 12 months to January 2020 = 100. Latest (12 months to %s): %s.",
              format(as.Date(paste0(endm, "-01")), "%B %Y"), paste(sprintf("%s %s", TFE_DW_TECH[last$tech], round(last$index)), collapse = ", ")),
      sprintf("Current US dollars, not volumes. Balanced panel of %d economies reporting every month to UN Comtrade from February 2019; China's exports after December 2024 (when its monthly reports end) are estimated from partners' imports from China, scaled to China's own 2024 figures. Hong Kong (re-exports) excluded, Taiwan does not report; Russia, the UAE and Qatar stop reporting, so fuel lines cover reporting exporters only. Technology baskets overlap.", wx$panel_reporters[1]),
      source = "NEIS analysis of UN Comtrade monthly data", visualize = list(`base-color` = "#1189b1")))
  }

  # 2d: distortive policy interventions worldwide (GTA NIPO): by type (stacked columns) and by government (lines)
  if (!is.null(d$nipo_family)) {
    nc <- d$nipo_cfg; nf <- d$nipo_family; nj <- d$nipo_jurisdiction; ns <- d$nipo_sensitivity; nw <- d$nipo_window; nsm <- d$nipo_scope
    NM <- stats::setNames(d$nipo_meta$value, d$nipo_meta$item)
    prov <- as.integer(NM[["provisional_from"]])
    ylab <- function(y) ifelse(y >= prov, paste0(y, " (provisional)"), as.character(y))
    tot <- stats::aggregate(n ~ year, data = nf, FUN = sum)
    avg <- function(a, b, v = tot$n, y = tot$year) mean(v[y >= a & y <= b])
    fy <- as.integer(NM[["first_year"]]); mult <- avg(prov - 3, prov - 1) / avg(fy, fy + 4)
    cur <- max(nw$year); wn <- function(y) nw$main[nw$year == y]
    ex <- function(id) { x <- nsm$Freq[nsm$reason == paste0("excluded: ", id)]; if (length(x)) x else 0L }
    fams <- c("Domestic subsidies", "Export incentives", "Import tariffs and barriers", "Trade defence", "Export restrictions",
              "Localisation, procurement and FDI rules", "Sanctions and other")
    wide <- stats::reshape(nf[c("year", "family", "n")], idvar = "year", timevar = "family", direction = "wide")
    names(wide) <- sub("^n[.]", "", names(wide))
    wide <- wide[order(wide$year), c("year", fams)]
    wide$year <- ylab(wide$year)
    names(wide)[1] <- "Year announced"
    scope_note <- sprintf("One count per Global Trade Alert intervention (%s%% firm-specific), not trade-weighted. In scope: assessed 'Distortive'; names at least one of %s electro-industrial HS6 products (materials, components, finished goods, fuels) and no more than %s codes; government or national financial institution (multilateral banks left out). Left out as unrelated: %s Chinese listed-company firm-year subsidy disclosures (documented only to 2024), %s Buy America steel conditions on transport and water grants, %s general vehicle support, and chip, broadband and aircraft-engine entries; %s reviewed sector-targeted measures added (oil price caps, China's 2025 rare-earth controls).",
                          round(100 * as.numeric(NM[["firm_specific_share"]])), NM[["basket_hs6_codes"]], nc$max_hs_codes, format(ex("china_listed_company"), big.mark = ","),
                          format(ex("buy_america_steel"), big.mark = ","), format(ex("general_vehicles"), big.mark = ","), nsm$included_by_review[nsm$reason == "in scope"])
    prov_note <- sprintf("%d is provisional: GTA keeps adding and re-coding entries (its count rose %s%% between the February and October 2026 extracts). Entries before 2023 come from the main GTA database; coverage of some economies (e.g. Chinese provinces) has grown since 2022.",
                         prov, round(100 * (d$nipo_lag$n[d$nipo_lag$vintage == nc$label & d$nipo_lag$year == prov] /
                                              d$nipo_lag$n[d$nipo_lag$vintage == nc$vintages[[1]]$label & d$nipo_lag$year == prov] - 1)))
    add(tfe_dw_spec("00e_distortive_policies_by_type",
      sprintf("Distortive measures touching electro-industrial goods are running at %s times their early-2010s rate", formatC(mult, format = "f", digits = 1)),
      "stacked-column-chart", wide,
      sprintf("Interventions worldwide that Global Trade Alert assesses as distortive and that name at least one product of the nine technologies, by year announced and type: %s a year in %d-%d, %s in %d-%d. From 1 January to %s, %d is running at %s against %s in the same months of %d.",
              format(round(avg(fy, fy + 4)), big.mark = ","), fy, fy + 4, format(round(avg(prov - 3, prov - 1)), big.mark = ","), prov - 3, prov - 1,
              trimws(format(as.Date(NM[["as_of"]]), "%e %B")), cur, format(wn(cur), big.mark = ","), format(wn(cur - 1), big.mark = ","), cur - 1),
      paste(scope_note, prov_note, sprintf("On a stricter scope (electro-industrial goods at least %s%% of the products named) the rise is about %s times.",
                                            round(100 * as.numeric(nc$focused_share)), formatC(avg(prov - 3, prov - 1, ns$focused, ns$year) / avg(fy, fy + 4, ns$focused, ns$year), format = "f", digits = 1))),
      source = paste("NEIS analysis of the", nc$attribution),
      visualize = list(`custom-colors` = list(`Domestic subsidies` = "#001f3e", `Export incentives` = "#1189b1", `Import tariffs and barriers` = "#f58229",
                                              `Trade defence` = "#fbc08f", `Export restrictions` = "#a3b53a", `Localisation, procurement and FDI rules` = "#55c3c4",
                                              `Sanctions and other` = "#c4c9cf"))))
    grp <- c("China", "United States", "European Union", "India", "Other economies")
    wj <- stats::reshape(nj[c("year", "jurisdiction_group", "n")], idvar = "year", timevar = "jurisdiction_group", direction = "wide")
    names(wj) <- sub("^n[.]", "", names(wj))
    wj <- wj[order(wj$year), c("year", grp)]
    names(wj)[1] <- "Year announced"
    add(tfe_dw_spec("00e_distortive_policies_by_government", "Who announces the distortive measures touching electro-industrial goods",
      "d3-lines", wj,
      sprintf("Interventions assessed as distortive by Global Trade Alert that name electro-industrial products, by implementing government and year announced (%d provisional). The European Union includes EU-level measures and member states' own.", prov),
      paste(scope_note, prov_note), source = paste("NEIS analysis of the", nc$attribution),
      visualize = list(`custom-colors` = list(China = "#f58229", `United States` = "#001f3e", `European Union` = "#1189b1", India = "#a3b53a",
                                              `Other economies` = "#919aa1"))))
  }

  # 3: fence rising
  f1 <- d$rising[d$rising$supplier_group %in% c("China", "Coercive", "Nonaligned", "Trusted", "All suppliers"), ]
  f1 <- f1[match(c("China", "Coercive", "Nonaligned", "Trusted", "All suppliers"), f1$supplier_group), ]
  blocs1 <- "Trusted = US-leaning UN-voting bloc; coercive = China, Hong Kong, Macao, Russia and the China-leaning bloc (incl. Vietnam, Indonesia)."
  df1 <- data.frame(`Supplier group` = c("China", "Coercive suppliers", "Nonaligned suppliers", "Trusted suppliers", "All suppliers"),
                    `2024` = r1(f1$tri_2024), `August 2026` = r1(f1$tri_latest), check.names = FALSE)
  intro1 <- sprintf("Trade Restrictiveness Index on all US goods imports, 2024 and %s, %%. Trusted suppliers +%s points (×%s); China +%s points.", data_month,
                    r1(f1$change_points[f1$supplier_group == "Trusted"]), r1(f1$ratio[f1$supplier_group == "Trusted"]), r1(f1$change_points[f1$supplier_group == "China"]))
  # with the 25 November 2026 USTR proposals (proposed, not in force): a dot plot with the 4 December statutory regime and
  # the proposal on top of it next to the observed 2024 and latest values
  if (all(c("tri_dec4_modeled", "tri_proposal_base") %in% names(f1)) && !anyNA(f1$tri_proposal_base)) {
    p1 <- function(g, v) f1d(f1[[v]][f1$supplier_group == g])
    dec4_lab <- snap_lab
    df1[[dec4_lab]] <- r1(f1$tri_dec4_modeled)
    df1[["Nov 25 proposal (not in force)"]] <- r1(f1$tri_proposal_base)
    names(df1)[3] <- data_month
    cols1 <- stats::setNames(list("#919aa1", "#001f3e", "#1189b1", TFE_DW_PROP_COL), names(df1)[-1])
    add(tfe_dw_spec("01_fence_rising", "The US raised the fence against China, and sharply raised the floor under its allies", "d3-dot-plot", df1,
      paste(intro1, sprintf("On the %s statutory regime: trusted %s%%, China %s%%. With USTR's 25 November proposals on top (proposed, not in force): trusted %s%%, China %s%%, all suppliers %s%%.",
                            snapshot, p1("Trusted", "tri_dec4_modeled"), p1("China", "tri_dec4_modeled"), p1("Trusted", "tri_proposal_base"),
                            p1("China", "tri_proposal_base"), p1("All suppliers", "tri_proposal_base"))),
      paste(sprintf("Census calculated duty; AD/CVD excluded throughout. %s statutory: observed %s duty plus the statutory changes to %s, modelled with the Trade War Tracker engine.",
                    sub(" statutory$", "", dec4_lab), data_month, snapshot),
            tfe_dw_ustr_note(snapshot), TFE_DW_TRI, blocs1),
      source = paste0(TFE_DW_SOURCE, "; ", TFE_DW_USTR),
      visualize = list(`custom-colors` = cols1, `show-color-key` = TRUE)))
  } else {
    add(tfe_dw_spec("01_fence_rising", "The US raised the fence against China, and sharply raised the floor under its allies", "d3-range-plot", df1, intro1,
      paste("Census calculated duty; AD/CVD excluded.", TFE_DW_TRI, blocs1),
      visualize = list(`range-value-labels` = "both", `custom-colors` = list(`2024` = "#919aa1", `August 2026` = "#001f3e"))))
  }

  # 4: tariff map (table heatmap)
  tm <- d$map
  techs <- c("Batteries", "Electric Vehicles", "Solar", "Wind", "Electric Grid", "Nuclear", "Gas", "Oil", "Coal")
  stages <- c("Extraction", "Refining", "Components", "Assembly", "Deployment", "Recovery")
  grid <- do.call(rbind, lapply(techs, function(t) {
    row <- tm[tm$tech == t, ]
    v <- vapply(stages, function(s) { x <- row[row$stage == s, ]; if (nrow(x) && isTRUE(as.logical(x$in_basket))) r1(x$tri_all, 0) else NA_real_ }, numeric(1))
    data.frame(Technology = TFE_DW_TECH[[t]], t(v), check.names = FALSE)
  }))
  names(grid)[names(grid) == "Deployment"] <- "Deployment*"
  add(tfe_dw_spec("02_tariff_map", "Where has America actually built tariff walls?", "tables", grid,
    sprintf("Trade Restrictiveness Index by technology and supply-chain stage, all suppliers, %s Census duty plus AD/CVD deposits, %%. Blank: no traded goods.", data_month),
    paste("*Deployment has no traded goods of its own; it repeats the Assembly basket. AD/CVD lines capped at 100%.", TFE_DW_TRI),
    visualize = list(heatmap = list(enabled = TRUE, mode = "continuous", stops = "equidistant", rangeMin = "0", rangeMax = "40",
                                    colors = list(list(color = "#ecf1f4", position = 0), list(color = "#88c6d9", position = 0.35), list(color = "#1189b1", position = 0.7),
                                                  list(color = "#001f3e", position = 1))),
                     columns = stats::setNames(lapply(setdiff(names(grid), "Technology"), function(x) list(heatmap = TRUE)), setdiff(names(grid), "Technology")))))

  # 4b: how much the 25 November USTR proposals (proposed, not in force) would add to each cell's tariff wall
  if (!is.null(d$ustr_cells)) {
    uc <- d$ustr_cells
    gb <- do.call(rbind, lapply(techs, function(t) {
      v <- vapply(stages, function(s) { x <- uc[uc$tech == t & uc$stage == s, ]; if (nrow(x) && !is.na(x$delta_all_base[1])) r1(x$delta_all_base[1]) else NA_real_ }, numeric(1))
      data.frame(Technology = TFE_DW_TECH[[t]], t(v), check.names = FALSE)
    }))
    names(gb)[names(gb) == "Deployment"] <- "Deployment*"
    inb <- uc[!is.na(uc$delta_all_base) & uc$stage != "Deployment", ]
    top <- inb[order(-inb$delta_all_base), ][1:min(4, nrow(inb)), ]
    nm2 <- function(x) paste(sub("electric vehicles", "EV", tolower(unname(TFE_DW_TECH[x$tech]))), tolower(x$stage))
    add(tfe_dw_spec("02b_ustr_proposal_delta", sprintf("USTR's proposals would raise the tariff wall most at %s and %s", nm2(top[1, ]), nm2(top[2, ])), "tables", gb,
      sprintf("Change in the Trade Restrictiveness Index (all suppliers, statutory rates incl. AD/CVD) if USTR's 25 November proposals took effect on top of the %s regime (proposed, not in force), points. %d of %d producing-stage cells would rise by 2 points or more; the largest rises: %s. Blank: no traded goods.",
              snapshot, sum(inb$delta_all_base >= 2), nrow(inb), paste(sprintf("%s +%s", nm2(top), f1d(top$delta_all_base)), collapse = ", ")),
      paste("*Deployment has no traded goods of its own; it repeats the Assembly basket. AD/CVD lines capped at 100%.", tfe_dw_ustr_note(snapshot), TFE_DW_TRI),
      source = TFE_DW_USTR_SOURCE,
      visualize = list(heatmap = list(enabled = TRUE, mode = "continuous", stops = "equidistant", rangeMin = "0",
                                      rangeMax = as.character(max(1, ceiling(max(inb$delta_all_base)))),
                                      colors = list(list(color = "#f9eef3", position = 0), list(color = "#eaa3bf", position = 0.35),
                                                    list(color = TFE_DW_PROP_COL, position = 0.7), list(color = "#7a1840", position = 1))),
                       columns = stats::setNames(lapply(setdiff(names(gb), "Technology"), function(x) list(heatmap = TRUE)), setdiff(names(gb), "Technology")))))
  }

  # 5: policy intensity (table; each cell is the band word, with † where it rests on one measure)
  ft <- d$tools
  ft$cell <- paste0(ft$band, ifelse(as.logical(ft$single_measure), "†", ""))
  ft$row <- paste0(c(`Electric Grid` = "Grid", Solar = "Solar", Batteries = "Batteries")[ft$tech], ": ", ft$stage)
  tools <- unique(ft$tool)
  tg <- do.call(rbind, lapply(unique(ft$row), function(r) {
    x <- ft[ft$row == r, ]
    data.frame(`Chain and stage` = r, t(stats::setNames(x$cell[match(tools, x$tool)], tools)), check.names = FALSE)
  }))
  add(tfe_dw_spec("04_multi_tool_fence", "America's new trade regime is not really just a tariff regime", "tables", tg,
    "Relative intensity of each US policy tool by stage: how often the tool falls on a stage's products compared with the same tool across all US imports (High = top 10% of products, Medium = next 30%, Low = the rest).",
    "Bands compare each tool with itself, not tools with each other: a High procurement cell is not market closure equal to a High tariff. † = band rests on a single measure. Non-tariff tools count Global Trade Alert NIPO measures in force on 31 Oct 2026 naming each HS6 code. From 4 Dec 2026 Section 232 adds a 15% tariff and price floors on solar wafers, cells and modules.",
    source = "NEIS analysis of Global Trade Alert NIPO and US Census Bureau data"))

  # 6: Yards & Fences audit (table with verdict squares) + summary bars + dollars
  au <- d$audit
  ag <- do.call(rbind, lapply(techs, function(t) {
    row <- au[au$tech == t, ]
    v <- vapply(stages, function(s) {
      x <- row[row$stage == s, ]
      if (!nrow(x)) return("")
      if (is.na(x$verdict4) || !nzchar(x$verdict4)) return(if (isTRUE(as.logical(x$in_basket)) || identical(x$strategic_choice, "not_assessed")) "not assessed" else "")
      paste(TFE_DW_VERDICT_SQ[[x$verdict4]], x$choice_label)
    }, character(1))
    data.frame(Technology = TFE_DW_TECH[[t]], t(v), check.names = FALSE)
  }))
  vs <- d$summary
  th <- d$threshold
  add(tfe_dw_spec("05_yards_fences_audit", sprintf("Only %d of %d electro-industrial tariff fences match the strategic posture Yards & Fences recommends", vs$cells_observed[vs$verdict == "Aligned"], sum(vs$cells_observed)),
    "tables", ag,
    paste0(paste(sprintf("%s %s: %d", TFE_DW_VERDICT_SQ[vs$verdict], vs$verdict, vs$cells_observed), collapse = " · "),
           ". Each cell names the recommended choice. Aligned cells under other open-gate lines: ",
           paste(sprintf("%s%% → %d of %d", th$open_threshold, th$Aligned, th$assessed_cells), collapse = "; "), "."),
    sprintf("Tariff fence = %s Census duty plus AD/CVD (TRI). Secure needs 15%%+ on coercive and under 5%% on trusted suppliers; Preserve, Catch Up, Partner and Accelerate need trusted partners under 5%%; Watch needs all suppliers under 5%%. Unchanged on the %s statutory regime.", data_month, snapshot)))
  add(tfe_dw_spec("05b_verdict_summary", sprintf("%d of %d US electro-industrial tariff fences match the strategy", vs$cells_observed[vs$verdict == "Aligned"], sum(vs$cells_observed)), "d3-bars",
    data.frame(Verdict = vs$verdict, Cells = vs$cells_observed),
    "Technology x supply-chain stage cells by verdict: US tariffs against the Yards & Fences posture.",
    sprintf("Observed %s Census duty plus AD/CVD; open gate under 5%%, high fence 15%% and over.", data_month),
    visualize = list(`custom-colors` = list(Aligned = "#0e8a3a", `Taxes trusted partners` = "#7b4fbf", `Fence above recommendation` = "#c98500",
                                           `Fence below recommendation / missing` = "#d03b3b"))))

  # 6e: the audit under the 25 November USTR proposals (proposed, not in force), open gate 5%
  if (!is.null(d$ustr_verdicts)) {
    uv <- d$ustr_verdicts[d$ustr_verdicts$open_threshold == 5, ]
    scl <- c(observed = sprintf("Observed, %s", data_month), dec4 = snap_lab, proposal_base = "Nov 25 proposal (not in force)",
             proposal_high = "Nov 25 proposal, higher rates (not in force)")
    scl <- scl[names(scl) %in% uv$scenario]
    vn <- names(TFE_DW_VERDICT_COL)
    cnt <- function(s, v) { x <- uv$cells[uv$scenario == s & uv$verdict == v]; if (length(x)) x else 0L }
    vd <- do.call(rbind, lapply(names(scl), function(s) data.frame(Scenario = scl[[s]], t(stats::setNames(vapply(vn, cnt, numeric(1), s = s), vn)), check.names = FALSE)))
    al_d <- cnt("dec4", "Aligned"); al_p <- cnt("proposal_base", "Aligned")
    tot5 <- sum(vapply(vn, cnt, numeric(1), s = "dec4"))
    same <- all(vapply(vn, function(v) cnt("dec4", v) == cnt("proposal_base", v), logical(1)))
    add(tfe_dw_spec("05f_ustr_verdict_shift",
      if (same) sprintf("USTR's proposals would leave the audit unchanged: %d of %d tariff fences would still match the Yards & Fences posture", al_p, tot5)
      else sprintf("Under USTR's proposals, %d of %d tariff fences would match the Yards & Fences posture, against %d on %s", al_p, tot5, al_d, snapshot),
      "d3-bars-stacked", vd,
      sprintf("Technology x supply-chain stage cells by verdict: observed %s rates, the %s statutory regime and USTR's 25 November proposals on top of it (proposed, not in force). Cells that tax trusted partners: %d on %s, %d under the proposals (%d with the higher alternative rates).",
              data_month, snapshot, cnt("dec4", "Taxes trusted partners"), snapshot, cnt("proposal_base", "Taxes trusted partners"), cnt("proposal_high", "Taxes trusted partners")),
      paste("Verdict rule as in chart 5 (open gate under 5%, high fence 15% and over): Secure needs 15%+ on coercive and under 5% on trusted suppliers; Preserve, Catch Up, Partner and Accelerate need trusted partners under 5%; Watch needs all suppliers under 5%. Tariff fence = Trade Restrictiveness Index incl. AD/CVD. Higher rates: the alternative rates each notice sets if consultations or commitments are judged unsatisfactory (China 40% on all goods).",
            tfe_dw_ustr_note(snapshot)),
      source = TFE_DW_USTR_SOURCE,
      visualize = list(`custom-colors` = as.list(TFE_DW_VERDICT_COL), `stack-percentages` = FALSE)))
  }

  # 6a-6c: the posture question in three lenses (scatter plots; reference lines at the engine threshold and the 15% fence)
  if (!is.null(d$lens_secure)) {
    choice_col <- list(map = list(Secure = "#f58229", Preserve = "#1889b0", `Catch Up` = "#b4e7fe", Partner = "#55c4c5",
                                  Accelerate = "#a3b63b", Watch = "#4b5563"))
    cell <- function(x) ifelse(x$stage == "Deployment", unname(TFE_DW_TECH[x$tech]), paste(sub("Electric vehicles", "EV", unname(TFE_DW_TECH[x$tech])), tolower(x$stage)))
    lines <- function(xl, ymax) paste(sprintf("%s,0,%s,%s", xl, xl, ymax), sprintf("0,15,1,%s", 15), sep = "\n")
    fence_note <- sprintf("Fence: Trade Restrictiveness Index on the %s regime (observed %s duty plus modelled statutory changes and AD/CVD in force); tariffs and AD/CVD only, not bans, quotas or export controls. Bubble size: 2024 US imports. Colour: the Yards & Fences choice for the US.", snapshot, data_month)
    ls <- d$lens_secure
    nc <- ls[is.na(ls$tri_coercive), ]
    ls <- ls[!is.na(ls$tri_coercive), ]
    hn <- ls[as.logical(ls$need_high), ]
    sec <- ls[ls$choice %in% "Secure", ]
    latest <- "need_basis" %in% names(ls) && identical(ls$need_basis[1], "latest")
    xcol <- if (latest) "Supply-chain need, Jan-Aug 2026 trade (0-1)" else "Supply-chain need (0-1)"
    dfc <- data.frame(Stage = cell(ls), x = round(ls$supply_chain_need, 3), `Fence on coercive suppliers (%)` = r1(ls$tri_coercive),
                      `Imports 2024 ($bn)` = bn(ls$imports_usd), `Yards & Fences choice` = ls$choice, check.names = FALSE)
    names(dfc)[2] <- xcol
    if (latest) dfc[["Supply-chain need, 2024 trade (0-1)"]] <- round(ls$supply_chain_need_engine, 3)
    n_eng <- if (latest) sum(as.logical(d$lens_secure$need_high_engine)) else NA
    add(tfe_dw_spec("05c_secure_lens", "Is the US defending where it's vulnerable?", "d3-scatter-plot", dfc,
      sprintf("%sUS supply-chain need is high in %d producing stages%s. Where coercive suppliers sell into them, %d face a high fence (15%%+) and %d do not, including %s, the one stage the posture engine marks Secure (%s%%).",
              if (latest) "On January-August 2026 trade, " else "", sum(as.logical(d$lens_secure$need_high)), if (latest) sprintf(" (%d on 2024 trade)", n_eng) else "",
              sum(hn$tri_coercive >= 15), sum(hn$tri_coercive < 15), cell(sec), r1(sec$tri_coercive)),
      paste(sprintf("Supply-chain need: the posture engine's vulnerability percentile (import dependence, supplier concentration, exposure to China and opposite-bloc suppliers, lack of trusted alternatives); high = 0.67+. Not shown: %s (no 2024 imports from coercive suppliers).", paste(cell(nc), collapse = ", ")),
            if (latest) "US need recomputed on January-August 2026 trade: the engine's 2024 trade measures moved by their January-August 2024-26 change (Census imports by partner, UN Comtrade), re-ranked against other economies on 2024 trade; the 2024-trade value is in the tooltip. The colour is the engine's 2024 choice." else "",
            fence_note, "Russian enriched uranium (nuclear refining) is banned by the Prohibiting Russian Uranium Imports Act of 2024 (waivers possible until 1 January 2028), which the index does not capture."),
      source = "NEIS posture engine; US Census Bureau (via the Trade War Tracker); UN Comtrade; Commerce AD/CVD notices",
      axes = list(x = xcol, y = "Fence on coercive suppliers (%)", size = "Imports 2024 ($bn)", color = "Yards & Fences choice", labels = "Stage"),
      visualize = list(`color-category` = choice_col, `show-color-key` = TRUE, size = "dynamic", `max-size` = 40,
                       `custom-lines` = lines(0.67, ceiling(max(ls$tri_coercive) / 10) * 10))))
    lcp <- d$lens_compete
    hv <- lcp[as.logical(lcp$prize_high), ]; hvp <- hv[hv$tri_all >= 15, ]; lv <- lcp[!as.logical(lcp$prize_high), ]
    add(tfe_dw_spec("05d_compete_lens", "Is the US developing industries where it could be competitive?", "d3-scatter-plot",
      data.frame(Stage = cell(lcp), `Strategic Industrial Value (0-1)` = round(lcp$strategic_industrial_value, 3), `Fence on all suppliers (%)` = r1(lcp$tri_all),
                 `Fence on trusted partners (%)` = r1(lcp$tri_trusted), `Imports 2024 ($bn)` = bn(lcp$imports_usd), `Yards & Fences choice` = lcp$choice, check.names = FALSE),
      sprintf("%d of the %d producing stages with a high Strategic Industrial Value face a high fence (15%%+), all where the US has a strong position (Preserve) or a credible path (Catch Up). But %d of the %d lower-value stages are fenced as high too, and in %d of the %d protected high-value stages trusted partners also pay 15%%+.",
              nrow(hvp), nrow(hv), sum(lv$tri_all >= 15), nrow(lv), sum(hvp$tri_trusted >= 15), nrow(hvp)),
      paste("Strategic Industrial Value: the posture engine's prize (market, industrial commons, future option); high = 0.6+ and not market-only. It belongs to the technology and stage, so it is nearly the same for the US and its allies.", fence_note),
      source = "NEIS posture engine; US Census Bureau (via the Trade War Tracker); Commerce AD/CVD notices",
      axes = list(x = "Strategic Industrial Value (0-1)", y = "Fence on all suppliers (%)", size = "Imports 2024 ($bn)", color = "Yards & Fences choice", labels = "Stage"),
      visualize = list(`color-category` = choice_col, `show-color-key` = TRUE, size = "dynamic", `max-size` = 40,
                       `custom-lines` = lines(0.6, ceiling(max(lcp$tri_all) / 10) * 10))))
    ld <- d$lens_deploy
    dx <- if ("lens_x_measure" %in% names(ld)) ld$lens_x_measure[1] else "deployment_need"
    xv <- if ("lens_x" %in% names(ld)) ld$lens_x else ld$deployment_need
    hi <- ld[xv >= 0.6, ]; hi <- hi[order(-xv[xv >= 0.6]), ]
    lst <- function(x) { x <- tolower(TFE_DW_TECH[x]); if (length(x) > 1) paste(paste(x[-length(x)], collapse = ", "), "and", x[length(x)]) else x }
    if (dx == "dn_demand") {
      xname <- "Demand adequacy (0-1)"
      hi_t <- hi[hi$tri_all >= 15, ]; hi_o <- hi[hi$tri_all < 15, ]
      intro <- sprintf("On demand adequacy alone, the US ranks in the top 40%% of economies for %s; the equipment to deploy %s faces fences of %s%%.%s",
                       lst(hi$tech), if (nrow(hi_o)) paste("all but", lst(hi_o$tech)) else "them", paste(round(range(hi_t$tri_all)), collapse = "-"),
                       if (nrow(hi_o)) sprintf(" Only %s (%s%%) combines strong demand with a low fence.", lst(hi_o$tech), r1(hi_o$tri_all, 0)) else "")
      defn <- "Demand adequacy: one of the three families of the posture engine's deployment need, ranked within each technology across economies. For the US (current policies): electricity demand growth and the technology's own generation growth to 2035 (IEA WEO 2025), EV sales-share growth (IEA Global EV Outlook 2026) and oil-use growth (Energy Institute). Line at 0.6, the engine's Accelerate line for deployment need as a whole; the colour is the engine's choice on all three families. Deployment equipment = the technology's Assembly basket."
    } else {
      xname <- "Deployment need (0-1)"
      acc <- ld[ld$choice %in% "Accelerate", ]; acc <- acc[order(-acc$deployment_need), ]
      intro <- sprintf("US deployment need is highest for %s, where the posture engine says Accelerate, and the equipment to deploy them faces fences of %s. No technology combines high deployment need with a low fence.",
                       paste(tolower(TFE_DW_TECH[acc$tech]), collapse = " and "), paste0(r1(acc$tri_all, 0), "%", collapse = " and "))
      defn <- "Deployment need: the posture engine's Deployment & Use measure (demand adequacy, gap to national targets, system need), ranked within each technology across economies; Accelerate = 0.6+. Deployment equipment = the technology's Assembly basket."
    }
    dfe <- data.frame(Technology = cell(ld), x = round(xv, 3), `Fence on deployment equipment (%)` = r1(ld$tri_all),
                      `Imports 2024 ($bn)` = bn(ld$imports_usd), `Yards & Fences choice` = ld$choice, `Deployment need, all families (0-1)` = round(ld$deployment_need, 3),
                      check.names = FALSE)
    names(dfe)[2] <- xname
    if (dx != "deployment_need") dfe <- dfe else dfe[["Deployment need, all families (0-1)"]] <- NULL
    add(tfe_dw_spec("05e_deploy_lens", "Is the US encouraging deployment where it's demanded?", "d3-scatter-plot", dfe, intro,
      paste(defn, fence_note),
      source = "NEIS posture engine (IEA WEO 2025, IEA Global EV Outlook 2026, Energy Institute); US Census Bureau (via the Trade War Tracker); Commerce AD/CVD notices",
      axes = list(x = xname, y = "Fence on deployment equipment (%)", size = "Imports 2024 ($bn)", color = "Yards & Fences choice", labels = "Technology"),
      visualize = list(`color-category` = choice_col, `show-color-key` = TRUE, size = "dynamic", `max-size` = 40,
                       `custom-lines` = lines(0.6, ceiling(max(ld$tri_all) / 10) * 10))))
  }
  # 6d: stated objectives of US trade interventions (table)
  if (!is.null(d$obj_matrix)) {
    om <- d$obj_matrix
    for (v in c("instruments", "carveouts")) om[[v]][is.na(om[[v]])] <- ""
    objs <- c("Security", "Industrial competitiveness", "Affordability & deployment", "Other")
    rows <- c(d$obj_posture$row, "All technologies (economy-wide)")
    cellv <- function(r, o) {
      x <- om[om$row == r & om$objective == o, ]
      if (!nrow(x)) return("")
      if (nzchar(x$instruments[1])) return(x$instruments[1])
      if (nzchar(x$carveouts[1])) return(paste0("(", x$carveouts[1], ")"))
      ""
    }
    tb9 <- data.frame(Technology = rows, check.names = FALSE, stringsAsFactors = FALSE)
    for (o in objs) tb9[[o]] <- vapply(rows, cellv, character(1), o = o)
    tb9[["Posture engine choices (US)"]] <- c(d$obj_posture$text, "")
    inf <- d$obj_measures[d$obj_measures$in_force %in% "yes", ]
    nb <- function(o) length(unique(inf$row_id[inf$primary_objective == o]))
    add(tfe_dw_spec("09_stated_objectives", "US trade interventions cite security or competitiveness, never affordability or deployment", "tables", tb9,
      sprintf("The stated objective of each US trade measure in force on %s, by technology: %d cite national security (mostly Section 232), %d industrial competitiveness (AD/CVD and Section 301), %d something else, none affordability or deployment.",
              snapshot, nb("Security"), nb("Industrial competitiveness"), nb("Other")),
      "Stated objective: the aim each instrument gives in its own text (proclamation, Federal Register notice or statute). Section 232 rests on a national-security finding even where the text also names the industrial base; AD/CVD, Section 201 and 301 remedy injury or unfair practices; clauses are classified by their own aim. Carve-outs in brackets: supply or deployment aims stated only as exceptions inside other measures. A measure counts for a technology when it names its products or reaches at least 1% of a stage's 2024 imports; economy-wide measures are in the last row. Last column: the posture engine's choices for the US by stage.",
      source = "NEIS analysis of the 4 December 2026 policy snapshot; Federal Register; Public Law 118-62; NEIS posture engine"))
  }

  dw <- d$dollars[d$dollars$basis == "dedup_equal_split" & grepl("^observed", d$dollars$verdict_basis), ]
  bars <- c(`All suppliers` = "All imports", `Trusted partners` = "From trusted partners", `All suppliers (excl. oil, gas, coal)` = "Clean energy and grid: all imports",
            `Trusted partners (excl. oil, gas, coal)` = "Clean energy and grid: from trusted partners")
  verd <- c("Aligned", "Taxes trusted partners", "Fence above recommendation", "Fence below recommendation / missing")
  dd <- do.call(rbind, lapply(names(bars), function(b) {
    x <- dw[dw$suppliers == b, ]
    data.frame(Imports = sprintf("%s ($%.0fbn)", bars[[b]], x$basis_total_usd[1] / 1e9), t(stats::setNames(r1(100 * x$share[match(verd, x$verdict)]), verd)), check.names = FALSE)
  }))
  cl <- dw[dw$suppliers == "All suppliers (excl. oil, gas, coal)", ]
  add(tfe_dw_spec("06_dollar_weighted_misalignment", sprintf("Outside oil, gas and coal, only %s%% of the imports behind these fences meet an aligned one", round(100 * cl$share[cl$verdict == "Aligned"])),
    "d3-bars-stacked", dd, "2024 US imports in the assessed basket by the verdict of the cells they sit in, %, each HS6 product counted once.",
    "A product in several technologies is split equally across the producing-stage cells it sits in; Deployment cells, which repeat Assembly, are left out. Aligned dollars across all technologies are mostly crude oil and refined products.",
    visualize = list(`custom-colors` = list(Aligned = "#0e8a3a", `Taxes trusted partners` = "#7b4fbf", `Fence above recommendation` = "#c98500",
                                           `Fence below recommendation / missing` = "#d03b3b"), `stack-percentages` = FALSE)))

  # 6f: dollars behind each verdict, 4 December statutory regime against the 25 November USTR proposals (proposed, not in force)
  if (!is.null(d$ustr_dollars)) {
    ud <- d$ustr_dollars[d$ustr_dollars$basis == "dedup_equal_split", ]
    scb <- c(`^statutory` = snap_lab, `^USTR.*\\(base\\)` = "Nov 25 proposal (not in force)")
    ush <- function(b, pat, v) { x <- ud[ud$suppliers == b & grepl(pat, ud$verdict_basis) & ud$verdict == v, ]; if (nrow(x)) x$share[1] else 0 }
    db <- do.call(rbind, lapply(names(bars), function(b) do.call(rbind, lapply(names(scb), function(p) {
      x <- ud[ud$suppliers == b & grepl(p, ud$verdict_basis), ]
      data.frame(Imports = sprintf("%s ($%.0fbn): %s", bars[[b]], x$basis_total_usd[1] / 1e9, scb[[p]]),
                 t(stats::setNames(r1(100 * x$share[match(verd, x$verdict)]), verd)), check.names = FALSE)
    }))))
    tc <- "Trusted partners (excl. oil, gas, coal)"
    a6 <- round(100 * ush(tc, names(scb)[1], "Taxes trusted partners")); b6 <- round(100 * ush(tc, names(scb)[2], "Taxes trusted partners"))
    add(tfe_dw_spec("06b_ustr_dollar_weighted",
      if (a6 == b6) sprintf("Under USTR's proposals, %s%% of clean-energy and grid imports from trusted partners would still sit behind fences that tax them", b6)
      else sprintf("Under USTR's proposals, %s%% of clean-energy and grid imports from trusted partners would sit behind fences that tax them, %s %s%%", b6, if (b6 > a6) "up from" else "against", a6),
      "d3-bars-stacked", db,
      sprintf("2024 US imports in the assessed basket by the verdict of the cells they sit in, %%, each HS6 product counted once: the %s statutory regime and USTR's 25 November proposals on top of it (proposed, not in force).", snapshot),
      paste("A product in several technologies is split equally across the producing-stage cells it sits in; Deployment cells, which repeat Assembly, are left out. Verdict rule as in chart 5.",
            tfe_dw_ustr_note(snapshot)),
      source = TFE_DW_USTR_SOURCE,
      visualize = list(`custom-colors` = as.list(TFE_DW_VERDICT_COL), `stack-percentages` = FALSE)))
  }

  # 7: why allies pay (dot plot)
  wa <- d$allies
  sc <- c(`Dec 4 statutory (all measures)` = "All measures, 4 Dec 2026", `Without Section 232` = "Without Section 232", `Without Section 301` = "Without Section 301",
          `Without Section 338` = "Without Section 338", `Without AD/CVD` = "Without AD/CVD", `2024 rates (pre-2025 baseline)` = "2024 duty rates")
  has_p7 <- "Nov 25 USTR proposal" %in% wa$scenario
  if (has_p7) sc <- c(sc, `Nov 25 USTR proposal` = "Nov 25 USTR proposal (not in force)")
  cells <- unique(wa$key)
  dp <- do.call(rbind, lapply(cells, function(k) {
    x <- wa[wa$key == k, ]
    data.frame(Cell = paste(TFE_DW_TECH[[x$tech[1]]], tolower(x$stage[1])), t(stats::setNames(r1(x$tri[match(names(sc), x$scenario)]), unname(sc))),
               `Observed August 2026` = r1(x$observed_aug2026_trusted_tri[1]), check.names = FALSE)
  }))
  # the proposal's added points (as in the PNG chart 7): the title says the fence would broaden when half the cells gain 2+ points
  f7 <- wa[wa$scenario == "Dec 4 statutory (all measures)", ]
  dp7 <- if (has_p7) { x <- wa[wa$scenario == "Nov 25 USTR proposal", ]; x$tri[match(f7$key, x$key)] - f7$tri } else numeric(0)
  broad7 <- has_p7 && sum(dp7 >= 2, na.rm = TRUE) >= ceiling(nrow(f7) / 2)
  cols7 <- list(`All measures, 4 Dec 2026` = "#001f3e", `Without Section 232` = "#f58229", `Without Section 301` = "#1189b1",
                `Without Section 338` = "#646e77", `Without AD/CVD` = "#7b4fbf", `2024 duty rates` = "#bfc5ca")
  if (has_p7) cols7[["Nov 25 USTR proposal (not in force)"]] <- TFE_DW_PROP_COL
  cols7[["Observed August 2026"]] <- "#a3b53a"
  add(tfe_dw_spec("07_why_allies_pay",
    if (broad7) "Today, metals tariffs explain much of the allied burden. USTR's proposals would broaden the fence"
    else "Steel, aluminium and copper tariffs explain most of what trusted partners pay for clean-energy equipment", "d3-dot-plot", dp,
    paste0(sprintf("Trusted-partner Trade Restrictiveness Index on the %s statutory regime, and with one authority switched off at a time, %%.", snapshot),
           if (has_p7) sprintf(" USTR's 25 November proposals (proposed, not in force) would add %s-%s points.", f1d(min(dp7, na.rm = TRUE)), f1d(max(dp7, na.rm = TRUE))) else ""),
    paste("Each scenario starts from observed August 2026 duty and adds the statutory change to 4 December modelled with the Trade War Tracker engine, with every action of one authority removed. Section 338 (Canada) coverage checked against HTSUS Revision 23, chapter 99 U.S. note 51.",
          if (has_p7) tfe_dw_ustr_note(snapshot), TFE_DW_TRI),
    source = if (has_p7) paste0(TFE_DW_SOURCE, "; ", TFE_DW_USTR) else TFE_DW_SOURCE,
    visualize = list(`custom-colors` = cols7)))

  # 8: trade response
  so <- d$solar
  origins <- c("Vietnam", "Thailand", "Malaysia", "Cambodia", "India", "Indonesia", "Laos", "Philippines", "Africa", "China", "All other")
  so <- so[so$origin %in% origins, ]
  wide <- stats::reshape(so[c("time", "origin", "value")], idvar = "time", timevar = "origin", direction = "wide")
  names(wide) <- sub("^value\\.", "", names(wide))
  wide <- wide[order(wide$time), c("time", intersect(origins, names(wide)))]
  wide[-1] <- lapply(wide[-1], function(v) round(ifelse(is.na(v), 0, v) / 1e6, 0))
  est <- c("Cambodia", "Laos", "Philippines", "Africa")
  names(wide) <- ifelse(names(wide) %in% est, paste0(names(wide), " (est.)"), names(wide))
  names(wide)[1] <- "Month"
  pal <- c(Vietnam = "#001f3e", Thailand = "#1189b1", Malaysia = "#4ca7c5", Cambodia = "#88c6d9", India = "#f58229", Indonesia = "#f6a05f", Laos = "#f6bd95",
           Philippines = "#55c3c4", Africa = "#a3b53a", China = "#646e77", `All other` = "#d3dce2")
  names(pal) <- ifelse(names(pal) %in% est, paste0(names(pal), " (est.)"), names(pal))
  add(tfe_dw_spec("08a_solar_trade_response", "Solar module imports collapsed and moved to new sources", "stacked-column-chart", wide,
    "US imports of crystalline-silicon modules (HTS 8541.43.0010) by origin, $m per month.",
    "Origins outside the Trade War Tracker's 30 partners (est.) split the Census remainder by each country's monthly share of US imports of HS 8541.43 in UN Comtrade; the monthly totals are exact. Africa: mainly Ethiopia, Kenya and Nigeria.",
    visualize = list(`custom-colors` = as.list(pal))))
  cap <- d$capacity
  add(tfe_dw_spec("08a_us_module_capacity", "US module factories grew, but cell capacity stayed small", "column-chart",
    data.frame(Period = cap$label, `Operating module capacity (GW)` = cap$value, check.names = FALSE),
    "Operating nameplate module manufacturing capacity in the US, GW. Crystalline-silicon cell capacity was about 3 GW in mid-2026.",
    "Capacity is not production: output was about 12 GW in 2024 and 31 GW in 2025 (Wood Mackenzie via NREL; vintages differ). Announced capacity is excluded.",
    source = "SEIA/Wood Mackenzie US Solar Market Insight (secondary source)", visualize = list(`base-color` = "#1189b1")))
  bo <- d$battery[d$battery$origin %in% c("China", "Korea", "Japan", "Malaysia", "Thailand", "Vietnam", "All other"), ]
  bo <- bo[match(c("China", "Japan", "Korea", "Malaysia", "Thailand", "Vietnam", "All other"), bo$origin), ]
  ow <- d$ownership
  o <- ow[ow$status_group == "All projects" & ow$destination_iso3 %in% c("MYS", "THA"), ]
  p1 <- bo$base_period[1]; p2 <- bo$latest_period[1]
  y1 <- sub(".* ", "", p1); y2 <- sub(".* ", "", p2)
  tb <- data.frame(bo$origin, bn(bo$value_base), bn(bo$value_latest), ifelse(bo$value_base < 5e7, "new", sprintf("%+.0f%%", bo$change_pct)),
                   sprintf("%s%% \u2192 %s%%", round(100 * bo$share_base), round(100 * bo$share_latest)),
                   ifelse(bo$origin == "All other", "", bo$chinese_ownership))
  names(tb) <- c("Origin", sprintf("Imports %s ($bn)", sub("January-August", "Jan-Aug", p1)), sprintf("Imports %s ($bn)", sub("January-August", "Jan-Aug", p2)),
                 "Change", sprintf("Share of US imports, %s \u2192 %s", y1, y2), "Chinese-owned battery investment in the origin country")
  add(tfe_dw_spec("08b_battery_trade_response", "Battery imports diversified away from China by origin more than by ownership", "tables", tb,
    sprintf("US imports of lithium-ion batteries (HTS 8507.60) by origin, %s vs %s, and how much recent battery-manufacturing investment in each origin has a Chinese parent.", p1, p2),
    "Country of origin is not ownership. Ownership column: battery-manufacturing FDI projects in the origin country with a Chinese parent company, out of all such projects (NEIS CM-FDI database; projects announced since about 2017, all statuses; capital weighted by project attribution, where disclosed). It covers recent cross-border projects, not the whole installed base or the exporters of these shipments. Cells and packs cannot be separated in trade data.",
    source = "NEIS analysis of US Census Bureau data (via the Trade War Tracker) and the NEIS CM-FDI project database"))

  # sidebar and analysis scatters
  pg <- d$partners[as.logical(d$partners$plotted), ]
  add(tfe_dw_spec("03_who_gets_through_gate", "The US has a China gate. It does not yet have a coherent trusted-partner gate", "d3-scatter-plot",
    data.frame(Partner = pg$name, `UN-voting position (0 = China, 1 = US)` = round(pg$s_partner, 3), `Effective tariff, Jun-Aug 2026 (%)` = r1(pg$effective_rate),
               `Two-way goods trade 2024 ($bn)` = bn(pg$two_way_trade_2024_usd), Group = pg$group, check.names = FALSE),
    "Effective tariff (duties collected / imports, all goods, June-August 2026) against each partner's position on the US-China axis of UN votes; bubble size is 2024 two-way trade.",
    "Sidebar: all goods, not the electro-industrial basket. Coercive = China, Russia and the China-leaning UN-voting bloc (incl. Vietnam, Indonesia); nonaligned includes Mexico, India, Thailand, Malaysia. Taiwan has no UN vote. Rates exclude AD/CVD.",
    axes = list(x = "UN-voting position (0 = China, 1 = US)", y = "Effective tariff, Jun-Aug 2026 (%)", size = "Two-way goods trade 2024 ($bn)", color = "Group", labels = "Partner"),
    visualize = list(`color-category` = list(map = list(Trusted = "#1189b1", Nonaligned = "#919aa1", Coercive = "#f58229")), `show-color-key` = TRUE,
                     size = "dynamic", `max-size` = 45)))
  # sidebar b: average tariff by partner, 4 December statutory regime and with the 25 November USTR proposals (proposed,
  # not in force); the 22 largest suppliers by 2024 imports, the rest of the world left out
  if (!is.null(d$ustr_partners)) {
    up <- d$ustr_partners[!d$ustr_partners$iso3 %in% "ROW", ]
    up <- up[order(-up$imports_2024_usd), ][seq_len(min(22, nrow(up))), ]
    up$name <- d$partners$name[match(up$iso3, d$partners$iso3)]
    up$name[is.na(up$name)] <- up$iso3[is.na(up$name)]
    dec4_col <- snap_lab
    dr <- data.frame(Partner = paste0(up$name, ifelse(up$ustr_status %in% "Not targeted", " (not targeted)", "")),
                     a = r1(up$mean_dec4), b = r1(up$mean_proposal_base), check.names = FALSE)
    names(dr)[2:3] <- c(dec4_col, "Nov 25 proposal (not in force)")
    tr <- up[up$group == "Trusted", ]; tr_t <- tr[tr$ustr_status == "USTR target", ]
    wavg <- function(x, v) sum(x[[v]] * x$imports_2024_usd) / sum(x$imports_2024_usd)
    nt <- up$iso3[up$ustr_status %in% "Not targeted"]
    add(tfe_dw_spec("03b_ustr_partner_gate",
      {                                   # by policy unit (EU members share one proposal), as the static chart 03b
        un <- c(EU = "the EU", JPN = "Japan", KOR = "Korea", CAN = "Canada", GBR = "the UK", ISR = "Israel", AUS = "Australia")
        ls <- function(x, conj) { x <- ifelse(x %in% names(un), un[x], x); if (length(x) > 1) paste(paste(x[-length(x)], collapse = ", "), conj, x[length(x)]) else x }
        tn <- tr[tr$ustr_status %in% "Not targeted", ]
        sprintf("USTR's proposals would tax %s, but not %s", ls(unique(tr_t$ustr_economy), "and"), ls(c(head(tn$iso3[order(-tn$imports_2024_usd)], 3), "Mexico"), "or"))
      },
      "d3-range-plot", dr,
      sprintf("Average tariff on 2024 US imports from the %d largest suppliers (statutory rates incl. AD/CVD, import-weighted), %%: the %s regime and with USTR's 25 November proposals on top of it (proposed, not in force). Targeted trusted partners would rise by %s points on average, China by %s; partners not targeted would not change.",
              nrow(up), snapshot, r1(wavg(tr_t, "increment_mean")), r1(up$increment_mean[up$iso3 == "CHN"])),
      paste("All goods, not only the electro-industrial basket. Average tariff: import-weighted mean of line-level statutory rates on 2024 US imports (AD/CVD deposits in force on 4 December included; line rates capped at 100%), not the Trade Restrictiveness Index. EU members are shown separately but share the EU proposal; 'not targeted' = no affirmative determination.",
            tfe_dw_ustr_note(snapshot), "Trusted = US-leaning UN-voting bloc."),
      source = TFE_DW_USTR_SOURCE,
      visualize = list(`range-value-labels` = "both", `custom-colors` = stats::setNames(list("#001f3e", TFE_DW_PROP_COL), names(dr)[2:3]))))
  }
  fv <- d$fence
  add(tfe_dw_spec("analysis_fence_change_vs_diversification", "Analysis: higher fences and lower coercive dependence rarely coincide", "d3-scatter-plot",
    data.frame(Cell = paste(TFE_DW_TECH[fv$tech], tolower(fv$stage)), `Change in TRI (pts)` = r1(fv$tri_change_pts),
               `Change in coercive-supplier share (pts)` = r1(fv$coercive_share_change_pts), `Imports 2024 ($bn)` = bn(fv$imports_2024),
               Archetype = fv$archetype, check.names = FALSE),
    "Technology x stage cells: change in all-supplier Trade Restrictiveness Index (2024 rates to August 2026) against change in coercive-supplier share (January-August 2024 to 2026).",
    paste("Analytical exploration, not for publication. Archetype lines: +10 points of TRI, -5 points of coercive share.", TFE_DW_CAUSAL),
    axes = list(x = "Change in TRI (pts)", y = "Change in coercive-supplier share (pts)", size = "Imports 2024 ($bn)", color = "Archetype", labels = "Cell"),
    visualize = list(`show-color-key` = TRUE, size = "dynamic", `max-size` = 35)))
  # 7a-7c: what explains US tariffs (TRI regression, scripts 10-12)
  if (!is.null(d$reg_a)) {
    ra <- d$reg_a; rb <- d$reg_b; rcf <- d$reg_c
    reg_src <- "NEIS analysis of Trade War Tracker statutory rates and US Census data, the NEIS posture engine, UN votes (Bailey, Strezhnev and Voeten), UN Comtrade, WITS/TRAINS, BEA and government announcements"
    reg_sample <- sprintf("%d supplier x product pairs with at least $1m of 2024 US imports (the 30 largest US suppliers less Taiwan; EU members as one policy unit); lines shared by several products count once.", ra$n_dyads[1])
    reg_method <- "Supplier explanations compared within a product (wild cluster bootstrap by policy unit); product explanations across products net of supplier mix (permutation test); Holm correction across the seven; verdicts also require the result to survive without China and without the most influential partners."
    ests <- c(change_total = "2025-26 increases", level = "Level, 4 Dec 2026")
    wa <- stats::reshape(ra[c("label", "estimand", "r2")], idvar = "label", timevar = "estimand", direction = "wide")
    wa <- wa[match(unique(ra$label), wa$label), ]
    ta <- data.frame(Factor = wa$label, check.names = FALSE)
    for (e in names(ests)) ta[[ests[[e]]]] <- r1(100 * wa[[paste0("r2.", e)]])
    add(tfe_dw_spec("10a_tri_variance_explained", d$reg_titles[["10a"]], "d3-bars-grouped", ta,
      "Share of the variation in the tariff index across supplier x product pairs explained by product and supplier identity and by the candidate explanations, %. The 'of which' rows split what the explanations add over the controls (Shapley values).",
      paste("Identity: R-squared of product and supplier fixed effects. Controls: total trade with the US, US FTA partner, clean-tech FDI coverage, stage.", reg_sample, TFE_DW_TRI),
      source = reg_src, visualize = list(`custom-colors` = list(`2025-26 increases` = "#f58229", `Level, 4 Dec 2026` = "#016787"))))
    fp <- function(p) ifelse(is.na(p), "", ifelse(p < 0.001, "<0.001", sprintf("%.3f", p)))
    tb10 <- data.frame(Explanation = rb$label, `p, 2025-26 (primary)` = fp(rb$p.primary), `Verdict, 2025-26` = rb$verdict.primary,
                       `p, 2025-26 total` = fp(rb$p.change_total), `p, level 4 Dec 2026` = fp(rb$p.level), `Verdict, level` = rb$verdict.level,
                       check.names = FALSE)
    add(tfe_dw_spec("10b_tri_explanation_tests", d$reg_titles[["10b"]], "tables", tb10,
      "Test of each candidate explanation of US tariffs on electro-industrial goods: smaller p-values are stronger evidence. Primary test: for supplier explanations, the partner-specific part of the 2025-26 increase (net of product mix); for product explanations, the whole increase. Supported: passes Holm's correction and survives without China and the most influential partners; suggestive: p < 0.05 without passing all of that.",
      paste(reg_method, reg_sample), source = reg_src))
    ec <- rcf[rcf$estimand == "primary", ]
    ec <- data.frame(Explanation = sprintf("%s: %s (%s)", sub("^[0-9a-b]+ ", "", ec$label), ec$var_label, ec$expected), `Lower 95%` = r1(ec$lo, 2),
                     Estimate = r1(ec$estimate, 2), `Upper 95%` = r1(ec$hi, 2), check.names = FALSE)
    add(tfe_dw_spec("10c_tri_effects", d$reg_titles[["10c"]], "d3-dot-plot", ec,
      "Change in the 2025-26 tariff increase (tariff-index points) for a one-standard-deviation difference in each explanation's main measure, with its 95% interval. Expected sign in brackets.",
      paste("Intervals: cluster-jackknife standard errors by policy unit (supplier measures), HC3 across products (product measures). The tariff-level estimates are in the regression folder.", reg_sample),
      source = reg_src, visualize = list(`custom-colors` = list(`Lower 95%` = "#bfc5ca", Estimate = "#001f3e", `Upper 95%` = "#bfc5ca"))))
    if (!is.null(d$reg_d)) {
      rd10 <- d$reg_d
      dsrc <- "NEIS analysis of Trade War Tracker statutory rates (4 December 2026) and US Census 2024 imports"
      dnote <- "Statutory rates, corrected for Section 232 metals, the expired Section 201 safeguard and China's four-year review; AD/CVD not included. Section 232: metals and derivatives, autos and parts, polysilicon. Section 301: the 2026 forced-labour tiers and caps, Brazil and China's four-year-review increases. The forced-labour duty does not stack on Section 232 goods, so the two effects are not additive."
      dot <- function(x) { x <- x[order(x$order), ]; data.frame(Group = x$label, `All measures` = r1(x$total), `No Section 232` = r1(x$without_232),
                                                                `No Section 301` = r1(x$without_301), check.names = FALSE) }
      cols <- list(`All measures` = "#001f3e", `No Section 232` = "#f58229", `No Section 301` = "#1189b1")
      prod <- rbind(dot(rd10[rd10$panel == "By supply-chain stage", ]), dot(rd10[rd10$panel == "By technology", ]))
      add(tfe_dw_spec("10d_instruments_products", d$reg_titles[["10d"]], "d3-dot-plot", prod,
        "Average tariff added on US imports between 2024 and the 4 December 2026 regime, percentage points, by supply-chain stage (first four rows) and technology: with all measures and without the 2025-26 Section 232 or Section 301 actions.",
        dnote, source = dsrc, visualize = list(`custom-colors` = cols)))
      su <- rd10[rd10$panel == "By supplier (policy unit)", ]
      g1 <- function(u, k) su[[k]][su$group == u]
      st <- sprintf("Without Section 301, China's added tariff falls from %.0f to %.0f points; without Section 232, Mexico's falls from %.0f to %.0f",
                    g1("CHN", "total"), g1("CHN", "without_301"), g1("MEX", "total"), g1("MEX", "without_232"))
      add(tfe_dw_spec("10d_instruments_suppliers", st, "d3-dot-plot",
        dot(rd10[rd10$panel == "By supplier (policy unit)", ]),
        "Average tariff added on US imports from each supplier between 2024 and the 4 December 2026 regime, percentage points: with all measures and without the 2025-26 Section 232 or Section 301 actions.",
        dnote, source = dsrc, visualize = list(`custom-colors` = cols)))
    }
  }

  out
}
