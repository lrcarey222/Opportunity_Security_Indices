# Chart family 4: draw charts 4B-4E from data/processed/04_trade (run scripts/40_trade_data.R first).
#   Rscript scripts/41_trade_charts.R [chart-prefix ...]   e.g. 04B 04D   (default: all)
source(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])), "lib_render.R"))
source(yir_path("R", "trade_coop.R")); source(yir_path("R", "trade_charts.R"))
FAMD <- "04_trade"
# YIR_IDS=id1,id2 renders only those chart ids (data and layouts are still computed).
rr <- function(id, ...) { ids <- Sys.getenv("YIR_IDS"); if (nzchar(ids) && !id %in% strsplit(ids, ",")[[1]]) return(invisible()); yir_render(id, ...) }
args <- commandArgs(trailingOnly = TRUE); want <- function(id) !length(args) || any(startsWith(id, args) | startsWith(args, id))
rp <- function(f) utils::read.csv(yir_processed(FAMD, f), stringsAsFactors = FALSE, check.names = FALSE, na.strings = "", encoding = "UTF-8")
rec <- rp("agreements_2026.csv"); fin <- rp("finance_ladder.csv"); dlv <- rp("delivery_evidence.csv")
nodes0 <- rp("network_nodes.csv"); coords <- rp("country_coords.csv")
for (k in c("announce_date", "sign_date", "effective_date", "neis_ref", "institutions", "event_2026")) rec[[k]][is.na(rec[[k]])] <- ""
rec$n_participants <- lengths(coop_split(rec$participants))
names_map <- stats::setNames(nodes0$label, nodes0$id)
SRC_DB <- "Sources: NEIS 2026 agreements database (77 records verified against government, institution or company sources, Nov-Dec 2026), built on the NEIS partnership-agreements layer; World Bank WDI (manufacturing value added)."
n_int <- sum(rec$form != "national_programme")
st_tab <- table(factor(rec$status[rec$form != "national_programme"], names(COOP_STATUS)))
FIN_TOT <- coop_finance_totals(fin)

# ---- Network helpers -----------------------------------------------------------------------------------------------
net_inputs <- function(r, keep = NULL) {
  if (!is.null(keep)) {
    r$participants <- vapply(coop_split(r$participants), function(v) coop_join(v[v %in% keep]), "")
    r$n_participants <- lengths(coop_split(r$participants))
    r <- r[r$n_participants >= 2, ]
  }
  nd <- coop_nodes(r, data.frame(iso3 = nodes0$id, mva_usd = nodes0$mva_usd, year = nodes0$mva_year), names_map)
  list(rec = r, nodes = nd, pairs = coop_pair_edges(r), spokes = coop_hyper_edges(r))
}
region <- stats::setNames(coords$region, coords$iso3)
net_df <- function(ni, lay) {  # chart data: edge list with agreement ids
  rbind(if (!is.null(ni$pairs)) data.frame(kind = "bilateral", from = ni$pairs$from, to = ni$pairs$to, instrument_group = ni$pairs$group,
                                           status = ni$pairs$status, n_agreements = ni$pairs$n, agreements = ni$pairs$agreements),
        if (!is.null(ni$spokes)) data.frame(kind = "plurilateral_spoke", from = ni$spokes$from, to = ni$spokes$to,
                                            instrument_group = ni$spokes$group, status = ni$spokes$status, n_agreements = 1,
                                            agreements = ni$spokes$agreement_id))
}
deg <- table(unlist(coop_split(rec$participants[rec$form != "national_programme"])))
G20 <- c("ARG", "AUS", "BRA", "CAN", "CHN", "FRA", "DEU", "IND", "IDN", "ITA", "JPN", "KOR", "MEX", "RUS", "SAU", "ZAF", "TUR", "GBR", "USA", "EU")
keep_reduced <- union(G20, names(deg)[deg >= 3])
COMMON_META <- list(event_link = "The 2026 trade war (IEEPA tariffs struck down in Feb, Section 122/301 replacements) and China's rare-earth export controls pushed governments toward minerals frameworks, investment packages and managed-trade deals rather than conventional FTAs.",
  data_quality = "Medium: every 2026 record cites a primary or authoritative source, but the database is a curated census, not a complete enumeration; China-led and South-South agreements are under-captured.",
  vintage = "Agreements verified 2026-11-06 (NEIS layer) and 2026-12-02 (web checks); WDI MVA latest year per country (mostly 2023-2024).")

# ---- 4B network ----------------------------------------------------------------------------------------------------
if (want("04B")) {
  # Publication version: a schematic world (Americas left, Europe and the Gulf centre, Asia-Pacific right), the main
  # economies plus China's 2026 partners, and the plurilateral agreements with the widest reach.
  SCHEMA <- data.frame(iso3 = c("USA", "CAN", "MEX", "BRA", "ARG", "GBR", "EU", "DEU", "POL", "RUS", "KAZ",
                                "SAU", "ARE", "EGY", "AFR53", "IND", "CHN", "KOR", "JPN", "AUS", "IDN", "VNM", "PHL", "SGP",
                                "AG:CHN-AFR-ZT-2026", "AG:QUAD-CMI-2026", "AG:ACFTA-3-2026"),
    lon = c(1.8, 2.4, 0.7, 2.8, 1.3, 4.4, 5.5, 6.7, 7.4, 8.8, 9.4, 6.5, 7.5, 5.6, 4.6, 8.7, 9.8, 11.0, 12.1, 11.7, 10.1, 10.4, 11.5, 9.1,
            6.2, 8.2, 11.0),
    lat = c(5.0, 7.3, 3.0, 0.9, 0.2, 7.6, 6.9, 7.8, 7.4, 7.8, 6.3, 3.7, 2.2, 2.0, 0.8, 2.6, 4.9, 7.6, 5.6, 0.6, 1.5, 3.4, 3.0, 1.8,
            0.9, 4.5, 2.4))
  PUB_PLURI <- c("FORGE-2026", "ATCM-2026", "QUAD-CMI-2026", "ACFTA-3-2026", "EU-MERCOSUR-2026", "CHN-AFR-ZT-2026")
  rpub <- rec[rec$form == "bilateral" | rec$agreement_id %in% PUB_PLURI, ]
  ni <- net_inputs(rpub, SCHEMA$iso3)
  nd <- coop_layout(ni$nodes, ni$pairs, ni$spokes, "geo", coords = SCHEMA)
  sg <- coop_edge_segments(nd, ni$pairs, ni$spokes, offset = 0.010)
  n_pl_omitted <- sum(rec$form %in% c("plurilateral", "unilateral")) - length(PUB_PLURI)
  red_ids <- nd$id[nd$type != "agreement"]
  n_dropped <- length(setdiff(names(deg), red_ids))
  usa_bi <- sum(rec$form == "bilateral" & grepl("USA", rec$participants))
  rr("04B_industrial_partnership_network", FAMD,
    build = function() coop_net_plot(nd, sg, family = FAM, label_ids = red_ids, ag_labels = TRUE, size_max = 14, edge_max = 1.8, spoke_alpha = 0.35),
    body_h = 5.5, interactive = FALSE,
    title = "The US is the hub of 2026's new industrial deals, but China cut its own",
    subtitle = sprintf("Industrial cooperation agreements announced, concluded or put into effect in 2026 among %d major economies and China's partners. Squares are plurilateral agreements; circles sized by manufacturing value added", length(red_ids)),
    notes = c(sprintf("Note: Lines are bilateral agreements (colour = main instrument, width = number of agreements, style = status); thin spokes join members to a plurilateral agreement rather than assuming bilateral ties. Schematic positions (west to east), not a map. Omitted here and shown in the analytical version: %d smaller partners (mostly single US critical-minerals frameworks) and %d smaller plurilateral agreements.", n_dropped, n_pl_omitted)),
    source = SRC_DB, data = net_df(ni),
    meta = c(COMMON_META, list(measures = "Who signed what with whom in 2026: bilateral agreements as edges and plurilateral agreements as their own nodes.",
      finding = sprintf("The US appears in %d of %d international records, %d of them bilateral; Japan, Korea, Australia and India form a dense allied core, while China's links run through managed-trade deals with the US, Canada and the EU and through its own ASEAN, Africa and Egypt arrangements.", sum(grepl("USA", rec$participants) & rec$form != "national_programme"), n_int, usa_bi),
      coverage = "International agreements in the NEIS 2026 database; reduced to G20 economies plus actors in 3+ agreements",
      caveats = c("A curated census: the count reflects what NEIS verified, not every agreement signed", "Node area uses the latest WDI manufacturing value added (current US$); grey placeholders have no WDI value", "Schematic west-to-east positions, not a map; smaller partners and plurilaterals are left to the analytical version"),
      publication = TRUE, recommended = FALSE, why_it_matters = "Shows the architecture forming under the tariff war is US-centred and minerals-heavy, with China pursuing a parallel set of trade arrangements.",
      question_2027 = "Will the allied frameworks converge into the plurilateral ATCM with price floors, or stay a set of US bilateral spokes?",
      originality = "High: hypergraph treatment of plurilaterals on a hand-verified 2026 database", suitability = "Medium-high: legible at 800 px, dense centre",
      headline = "The US is the hub of 2026's new industrial deals, but China cut its own", subhead = "Industrial cooperation agreements of 2026 by partner, instrument and status")))

  # Comprehensive (analytical): every actor, force layout.
  na <- net_inputs(rec)
  nda <- coop_layout(na$nodes, na$pairs, na$spokes, "force", seed = 5)
  sga <- coop_edge_segments(nda, na$pairs, na$spokes, offset = 0.010)
  rr("04B_industrial_partnership_network_analytical", FAMD,
    build = function() coop_net_plot(nda, sga, family = FAM, label_ids = NULL, ag_labels = TRUE, size_max = 13, label_size = 6.4, ag_label_size = 5.8),
    body_h = 7.2, title = "All 2026 industrial cooperation agreements in the NEIS database",
    subtitle = sprintf("%d international agreements, %d actors (countries, the EU and one African bloc node) and %d plurilateral agreement nodes", n_int, sum(na$nodes$type != "agreement"), sum(na$nodes$type == "agreement")),
    notes = c("Note: Same encoding as Chart 4B. Grey placeholder nodes have no WDI manufacturing value added (Cook Islands, New Caledonia, Taiwan, the African bloc). Force-directed layout."),
    source = SRC_DB, data = net_df(na),
    meta = c(COMMON_META, list(measures = "Comprehensive network of every international record.", finding = "Eighteen US bilateral critical-minerals frameworks form a single-hub star; outside it, ties are mostly allied pairs.",
      coverage = "All international records", caveats = c("Dense; for analysis not publication"), publication = FALSE, variant_of = "04B_industrial_partnership_network",
      originality = "High", suitability = "Low at 800 px (analytical)")))

  # Geographic layout.
  mp <- ggplot2::map_data("world"); mp <- mp[mp$region != "Antarctica", ]
  ndg <- coop_layout(na$nodes, na$pairs, na$spokes, "geo", coords = coords)
  sgg <- coop_edge_segments(ndg, na$pairs, na$spokes, offset = 0.004)
  rr("04B_industrial_partnership_network_geo", FAMD,
    build = function() coop_net_plot(ndg, sgg, family = FAM, edge_max = 1.6, label_ids = c(COOP_KEY_ACTORS, "SAU", "ARE", "IDN", "BRA", "EGY", "COD", "VNM", "KAZ", "MEX", "ARG", "POL", "DEU", "FRA"),
                                     ag_labels = FALSE, map = mp, size_max = 11, label_size = 6.2, xlim = c(-170, 180), ylim = c(-55, 78)),
    body_h = 3.7, title = "Geography of 2026's industrial agreements: an Atlantic-Pacific US web and a China-South axis",
    subtitle = "Same agreements as Chart 4B on a map (capital-city positions; the EU at Brussels); straight lines, not routes",
    notes = c("Note: Plurilateral agreement squares sit at the centroid of their members and are unlabelled. Lines crossing the map edge are not wrapped."),
    source = SRC_DB, data = net_df(na),
    meta = c(COMMON_META, list(measures = "Geographic layout of the comprehensive network.", finding = "Allied minerals frameworks reach Latin America, Central Asia and Africa from Washington; China's 2026 links run to ASEAN, Africa and Egypt.",
      coverage = "All international records", caveats = c("Straight lines overlap over Europe and the Atlantic"), publication = FALSE, variant_of = "04B_industrial_partnership_network",
      originality = "Medium", suitability = "Medium")))

  # Circular layout grouped by World Bank region.
  ndc <- coop_layout(na$nodes, na$pairs, na$spokes, "circle", region = region)
  sgc <- coop_edge_segments(ndc, na$pairs, na$spokes, offset = 0.006)
  rr("04B_industrial_partnership_network_circle", FAMD,
    build = function() coop_net_plot(ndc, sgc, family = FAM, label_ids = NULL, ag_labels = FALSE, size_max = 10, label_size = 6, repel = TRUE),
    body_h = 6.2, title = "2026 industrial agreements on a ring, grouped by region",
    subtitle = "Actors ordered by World Bank region around the circle; plurilateral agreements inside the ring at their members' mean position",
    notes = c("Note: Same encoding as Chart 4B."), source = SRC_DB, data = net_df(na),
    meta = c(COMMON_META, list(measures = "Circular layout of the comprehensive network.", finding = "Cross-regional ties dominate: most 2026 agreements link North America or Europe to Asia-Pacific, Latin America and Africa.",
      coverage = "All international records", caveats = c("Ring order is by region then code"), publication = FALSE, variant_of = "04B_industrial_partnership_network",
      originality = "Medium", suitability = "Low")))

  # Per-sector networks (critical minerals; nuclear; trade and managed-trade deals).
  tl <- coop_tech_long(rec)
  sector_net <- function(ids, seed) { ni <- net_inputs(rec[rec$agreement_id %in% ids, ]); nd <- coop_layout(ni$nodes, ni$pairs, ni$spokes, "force", seed = seed)
    list(ni = ni, nd = nd, sg = coop_edge_segments(nd, ni$pairs, ni$spokes, offset = 0.012)) }
  s_cm <- sector_net(tl$agreement_id[tl$tech_group == "Critical minerals"], 3)
  s_nu <- sector_net(tl$agreement_id[tl$tech_group == "Nuclear"], 3)
  s_tr <- sector_net(rec$agreement_id[rec$arrangement_class %in% c("conventional_fta", "managed_trade")], 9)
  sdat <- rbind(cbind(sector = "Critical minerals", net_df(s_cm$ni)), cbind(sector = "Nuclear", net_df(s_nu$ni)), cbind(sector = "Trade deals", net_df(s_tr$ni)))
  rr("04B_industrial_partnership_network_sectors", FAMD,
    build = function() yir_panels(list(
      list(plot = coop_net_plot(s_cm$nd, s_cm$sg, family = FAM, ag_labels = FALSE, size_max = 10, label_size = 6, edge_max = 1.2,
                                legend = FALSE), h = 4.6,
           title = sprintf("A. Critical minerals (%d agreements)", length(unique(tl$agreement_id[tl$tech_group == "Critical minerals"])))),
      list(plot = coop_net_plot(s_nu$nd, s_nu$sg, family = FAM, ag_labels = TRUE, size_max = 10, label_size = 6.4, legend = FALSE), h = 2.6,
           title = sprintf("B. Nuclear (%d agreements): US reactor deals and Russia's two new plant agreements", length(unique(tl$agreement_id[tl$tech_group == "Nuclear"])))),
      list(plot = coop_net_plot(s_tr$nd, s_tr$sg, family = FAM, ag_labels = TRUE, size_max = 10, label_size = 6.2, ag_label_size = 5.6,
                                edge_max = 1.6), h = 4.4,
           title = sprintf("C. FTAs and managed-trade deals (%d agreements)", sum(rec$arrangement_class %in% c("conventional_fta", "managed_trade")))))),
    body_h = 11, title = "Three different architectures: minerals, nuclear and trade",
    subtitle = "2026 agreements by sector; same encoding as Chart 4B, each panel with its own force-directed layout",
    notes = c("Note: The legend in panel C applies to all panels. Panel A leaves plurilateral agreement squares unlabelled (named in Chart 4B analytical). An agreement covering several technologies appears in each relevant minerals or nuclear panel; batteries (8) and grid (2) are too sparse for their own network and are shown in Chart 4C."),
    source = SRC_DB, data = sdat,
    meta = c(COMMON_META, list(measures = "Sector networks for critical minerals, nuclear and trade agreements.",
      finding = "Minerals agreements radiate from the US; nuclear deals split into a US-led group (Korea, Saudi Arabia, Poland, Slovakia, Hungary) and Russian plant agreements with Vietnam and Kazakhstan; trade deals put the EU and China at the centre, not the US.",
      coverage = "All international records by sector", caveats = c("Batteries and grid omitted for sparsity"), publication = FALSE, variant_of = "04B_industrial_partnership_network",
      originality = "High", suitability = "Medium")))
}

# ---- 4C matrix -----------------------------------------------------------------------------------------------------
if (want("04C")) {
  mk <- function(r, n_act = 18) {
    m <- coop_matrix(r)
    if (!nrow(m$cells)) return(NULL)
    tot <- stats::aggregate(n ~ a, m$cells, sum); tot <- tot[order(-tot$n), ]
    # Greedy pick: key actors first, then the busiest others, keeping only actors with a cell among those already shown
    # (so no row is empty, e.g. Russia whose 2026 partners are Vietnam and Kazakhstan).
    key <- intersect(COOP_KEY_ACTORS, tot$a); act <- key
    for (x in setdiff(tot$a, key)) {
      if (length(act) >= n_act) break
      if (any(m$cells$a == x & m$cells$z %in% act)) act <- c(act, x)
    }
    act <- act[order(match(act, c(COOP_KEY_ACTORS, tot$a)))]
    list(m = m, act = act)
  }
  a_all <- mk(rec, 20)
  mdat <- function(x, lab) cbind(version = lab, x$m$cells[x$m$cells$a %in% x$act & x$m$cells$z %in% x$act, ])
  rr("04C_partnership_matrix", FAMD,
    build = function() coop_matrix_plot(a_all$m$cells, a_all$m$plurilateral, a_all$act, names_map, family = FAM),
    body_h = 5.6, title = "Who signed with whom in 2026: the US row is full, most others are near-empty",
    subtitle = "Bilateral industrial cooperation agreements of 2026 between pairs (number + main instrument); 'Clubs' counts plurilateral agreements each actor joined",
    notes = c("Note: Letters give the most common main instrument in the cell: T trade and market access, I strategic investment and projects, F public finance, O offtake/price floors/stockpiles, S economic security and rules, D R&D and dialogue. EU-level agreements are counted for the EU, not its member states; member-state agreements (e.g. US-Poland) are counted separately. Plurilateral agreements are not split into bilateral cells."),
    source = SRC_DB, data = mdat(a_all, "all"),
    meta = c(COMMON_META, list(measures = "Country-by-country count of bilateral 2026 agreements, with plurilateral memberships shown separately.",
      finding = sprintf("The US has bilateral 2026 agreements with %d of the %d other actors shown; outside US rows the densest pairs are Japan-Australia and Japan-India.", sum(a_all$m$cells$a == "USA" & a_all$m$cells$z %in% a_all$act), length(a_all$act) - 1),
      coverage = "Top 20 actors by bilateral agreements", caveats = c("Counts, not depth or value"), publication = TRUE, recommended = FALSE,
      why_it_matters = "Shows how hub-and-spoke the 2026 architecture is.", question_2027 = "Do spokes start connecting to each other (e.g. Japan-EU, Korea-India) rather than only to Washington?",
      originality = "Medium", suitability = "High")))
  a_imp <- mk(rec[rec$status %in% c("implementation", "operational"), ], 16)
  tl <- coop_tech_long(rec)
  techs <- c("Critical minerals", "Nuclear", "Batteries and EVs")
  mats <- lapply(techs, function(t) mk(rec[rec$agreement_id %in% tl$agreement_id[tl$tech_group == t], ], 12))
  names(mats) <- techs
  pan <- list(list(plot = coop_matrix_plot(a_imp$m$cells, a_imp$m$plurilateral, a_imp$act, names_map, family = FAM), h = 4.4,
                   title = sprintf("A. Agreements in implementation or with financed/built projects (%d of %d)", sum(rec$status %in% c("implementation", "operational") & rec$form != "national_programme"), n_int)))
  for (i in seq_along(techs)) if (!is.null(mats[[i]])) pan[[length(pan) + 1]] <- list(plot = coop_matrix_plot(mats[[i]]$m$cells, mats[[i]]$m$plurilateral,
    mats[[i]]$act, names_map, family = FAM), h = if (length(mats[[i]]$act) > 8) 3.7 else 2.6,
    title = sprintf("%s. %s (%d agreements)", LETTERS[i + 1], techs[i], length(unique(tl$agreement_id[tl$tech_group == techs[i]]))))
  cdat <- do.call(rbind, c(list(mdat(a_imp, "implementing")), lapply(techs, function(t) if (!is.null(mats[[t]])) mdat(mats[[t]], t))))
  rr("04C_partnership_matrix_analytical", FAMD,
    build = function() yir_panels(pan), body_h = 18,
    title = "Partnership matrices: what is being implemented, and by technology",
    subtitle = "Bilateral 2026 agreements by pair; same encoding as Chart 4C",
    notes = c("Note: Technology panels count an agreement in every technology it covers. Grid is not shown as a panel: it has two agreements (JBIC's loan for India's Khavda HVDC line; the EU-Egypt grid package), both bilateral finance deals."),
    source = SRC_DB, data = cdat,
    meta = c(COMMON_META, list(measures = "Matrix variants: implementation only and per technology.",
      finding = "Implementation is concentrated in a few pairs (US-Japan, US-Australia, US-Korea, Japan-Australia) and in managed-trade deals with China; nuclear and batteries are mostly signed-not-implemented.",
      coverage = "Top actors per panel", caveats = c("Grid and batteries are sparse"), publication = FALSE, variant_of = "04C_partnership_matrix",
      originality = "Medium", suitability = "Low (long analytical card)")))
}

# ---- 4D announcement to delivery -----------------------------------------------------------------------------------
if (want("04D")) {
  lab <- c(`US-JPN-SII-2025` = "US-Japan $550bn investment initiative", `US-KOR-SII-2025` = "US-Korea $350bn investment MOU",
           `US-KOR-POWER-2026` = "  of which: nuclear earmark (Project Power)", `QUAD-CMI-2026` = "Quad critical-minerals framework",
           `PROJVAULT-2026` = "Project Vault stockpile (US, domestic)", `US-AUS-CMF-2025` = "US-Australia minerals framework",
           `G7-CMPA-2026` = "G7 minerals alliance, round 2", `JBIC-RINCON-2026` = "Rincon lithium co-finance (JBIC/EFA)",
           `EU-EGY-GRID-2026` = "EU-Egypt grid (Global Gateway)", `JBIC-PGCIL-2026` = "JBIC loan, India HVDC line",
           `US-UKR-URIF-2025` = "US-Ukraine reconstruction fund")
  lad <- fin[fin$kind == "investment_finance" & fin$agreement_id %in% names(lab) & fin$stage != "disbursed", ]
  lad <- lad[!(lad$agreement_id == "US-KOR-SHIP-2026"), ]
  lad$label <- lab[lad$agreement_id]; lad <- lad[order(match(lad$agreement_id, names(lab))), ]
  ft <- stats::setNames(FIN_TOT$amount_usd, as.character(FIN_TOT$stage))
  comm_ex_vault <- ft[["committed"]] - fin$amount_usd[fin$agreement_id == "PROJVAULT-2026" & fin$stage == "committed"]
  st_cls <- coop_status_by(rec, "class")
  rr("04D_announcement_to_delivery", FAMD,
    build = function() yir_panels(list(
      list(plot = coop_ladder_plot(lad, family = FAM), h = 3.9, title = "A. Investment and finance pledged, assigned to projects and actually signed"),
      list(plot = coop_status_plot(st_cls, family = FAM, wrap = 30), h = 2.3, title = sprintf("B. Status of %d international agreements of 2026, by type", n_int)))),
    body_h = 6.6, title = "Trillion-dollar pledges, billion-dollar delivery",
    subtitle = sprintf("Of %s in headline investment pledges, %s has been assigned to named projects and %s of finance signed, %s outside the domestic Project Vault loan", yir_usd(ft[["headline"]]), yir_usd(ft[["allocated"]]), yir_usd(ft[["committed"]], 1), yir_usd(comm_ex_vault, 1)),
    notes = c("Note: Panel A shows each package's stages separately and never adds them up; totals in the subtitle sum one stage across packages and exclude amounts nested in a larger pledge (Korea's US$120bn nuclear and US$150bn shipbuilding earmarks). 'Finance signed' = loan, equity or grant agreements signed or board-approved; private co-finance is excluded except where shown. Purchase pledges (India's US$500bn, China's US$17bn a year of farm goods) are not investment and are not shown. C$ at 0.71 and EUR at 1.16 US$."),
    source = paste(SRC_DB, "Amounts from US Commerce, MOTIR, JBIC, EXIM, EIB, Natural Resources Canada, DFC and company filings (see data)."),
    data = lad,
    meta = c(COMMON_META, list(measures = "For each investment or finance package: headline pledge, amount assigned to named projects, and finance actually signed; plus agreement status by type.",
      finding = sprintf("Headline pledges total %s; %s (%.0f%%) is assigned to named projects and %s (%.1f%%) is signed finance, of which %s is Project Vault's domestic EXIM loan. Only %d of %d international agreements have reached financed or built projects.",
        yir_usd(ft[["headline"]]), yir_usd(ft[["allocated"]]), 100 * ft[["allocated"]] / ft[["headline"]], yir_usd(ft[["committed"]], 1), 100 * ft[["committed"]] / ft[["headline"]], yir_usd(1e10), st_tab[["operational"]], n_int),
      coverage = "Packages with disclosed amounts; 77 records", caveats = c("Selected-project values are announced costs, not capital spent", "JBIC amounts are JBIC's share only", "No disbursement data are published for any package"),
      publication = TRUE, recommended = TRUE, why_it_matters = "Separates diplomatic headline numbers from industrial outcomes, the core question of the family.",
      question_2027 = "How much of the US$109bn of Japanese-selected projects and Korea's US$22bn Project Star reaches financial close, and do the selected projects shift from gas plants to manufacturing?",
      originality = "High: stage-separated ladder from primary sources", suitability = "High",
      headline = "Trillion-dollar pledges, billion-dollar delivery", subhead = "2026 industrial cooperation packages: pledged vs assigned to projects vs finance signed")))

  # Analytical: status by country / technology / instrument / form.
  sc <- coop_status_by(rec, "country"); st <- coop_status_by(rec, "technology"); si <- coop_status_by(rec, "instrument"); sf <- coop_status_by(rec, "form")
  rr("04D_announcement_to_delivery_analytical", FAMD,
    build = function() yir_panels(list(
      list(plot = coop_status_plot(sc, family = FAM, key_labels = names_map, top = 16), h = 3.6, title = "A. By participant (top 16; an agreement counts for each participant)"),
      list(plot = coop_status_plot(st, family = FAM, legend = FALSE), h = 2.3, title = "B. By technology (an agreement counts in each technology it covers)"),
      list(plot = coop_status_plot(si, family = FAM, legend = FALSE, wrap = 34), h = 2.7, title = "C. By instrument (an agreement counts for each instrument)"),
      list(plot = coop_status_plot(sf, family = FAM, legend = FALSE, pct = TRUE), h = 1.1, title = "D. Bilateral vs plurilateral (share)"))),
    body_h = 10, title = "Where 2026 agreements stand, by country, technology, instrument and form",
    subtitle = sprintf("%d international agreements of 2026 by implementation status", n_int),
    notes = c("Note: Panels A-C count an agreement once per participant, technology or instrument, so they do not add up to the agreement total; panel D counts each agreement once. 'Implementing' = governance bodies, project selection or trade concessions in effect; 'Projects financed or built' = a linked project reached financial close, FID, construction or an investment was made."),
    source = SRC_DB, data = rbind(cbind(by = "country", sc), cbind(by = "technology", st), cbind(by = "instrument", si), cbind(by = "form", sf)),
    meta = c(COMMON_META, list(measures = "Status mix by participant, technology, instrument and bilateral vs plurilateral.",
      finding = sprintf("Critical minerals is the largest category but the least implemented (%s implementing or beyond); trade deals and finance agreements are the most implemented.", yir_pct(st$share_implementing[st$key == "Critical minerals"][1])),
      coverage = "All international records", caveats = c("Multiple counting across rows by design"), publication = FALSE, variant_of = "04D_announcement_to_delivery",
      originality = "Medium", suitability = "Low (analytical)")))

  # Delivery examples timeline.
  short <- c(D01 = "US-Japan: batch 1 selected ($36bn)", D02 = "US-Japan: batch 2 selected incl. SMRs ($73bn)",
             D04 = "US-Japan: JBIC loan, gas + data centre SPV", D05 = "US-Japan: JBIC loan, Texas gas SPV", D06 = "US-Japan: JBIC loan, Pennsylvania gas SPV",
             D07 = "US-Korea: Project Star gas plant selected", D09 = "US-Korea: Hanwha Philly Navy ship contract",
             D10 = "US-Australia: EFA equity in Arafura", D11 = "US-Australia: Arafura Nolans FID", D12 = "US-Australia: DoW equity, Alcoa gallium",
             D13 = "US-Australia: Sunrise scandium FID (OSC loan)", D20 = "Japan-Australia-Argentina: Rincon lithium loans",
             D21 = "Japan-India: JBIC loan, Khavda HVDC", D22 = "EU-Egypt: grid loan and grants", D23 = "G7 alliance: 30 Canadian projects",
             D24 = "Project Vault: EXIM US$10bn loan", D15 = "US-Ukraine fund: first investment", D17 = "US-Poland: AP1000 EPC terms agreed",
             D25 = "Canada-China: canola exports C$1.7bn", D27 = "EU-China: first EV price undertaking")
  dd <- dlv[dlv$delivery_id %in% names(short), ]
  dd$label <- short[dd$delivery_id]; dd$date <- as.Date(dd$date)
  dd$milestone_group <- ifelse(dd$milestone %in% c("project_selected"), "Selected",
                        ifelse(dd$milestone %in% c("financing_committed", "investment_made"), "Finance signed",
                        ifelse(dd$milestone %in% c("construction", "final_investment_decision"), "Construction / FID", "Trade or other")))
  dd <- dd[order(match(dd$milestone_group, c("Construction / FID", "Finance signed", "Selected", "Trade or other")), dd$date), ]
  rr("04D_delivery_examples", FAMD,
    build = function() coop_delivery_plot(dd, family = FAM), body_h = 4.8,
    title = "What 2026 agreements actually delivered",
    subtitle = "Dated delivery milestones linked to 2026 agreements: project selection, signed finance, final investment decisions and construction (dot area = amount where disclosed)",
    notes = c("Note: Amounts are the value of the milestone (selected-project cost, JBIC's or the lender's share, or equity); they are not additive. The Alcoa-Sojitz gallium project is both a US-Australia and a Japan-Australia pipeline project and is shown once."),
    source = SRC_DB, data = dd,
    meta = c(COMMON_META, list(measures = "Concrete delivery events linked to 2026 agreements.", finding = "Only four minerals projects tied to the frameworks (Arafura, Alcoa gallium, Sunrise scandium, Rincon lithium) reached FID, construction or signed finance in 2026; the largest signed sums finance US gas generation under the Japan initiative.",
      coverage = "Delivery evidence table (29 items, 20 shown)", caveats = c("Selection of verifiable milestones, not a census"), publication = TRUE, variant_of = "04D_announcement_to_delivery",
      originality = "Medium", suitability = "High")))
}

# ---- 4E evolution --------------------------------------------------------------------------------------------------
if (want("04E")) {
  fta <- rp("history_fta_series.csv"); cls <- rp("history_by_class.csv")
  wto26 <- fta$n[fta$series == "WTO RTAs entering into force" & fta$year == 2026]
  wto_avg <- mean(fta$n[fta$series == "WTO RTAs entering into force" & fta$year %in% 2022:2025])
  c26 <- sum(cls$n[cls$year == 2026]); c25 <- sum(cls$n[cls$year == 2025])
  rr("04E_post_fta_architecture", FAMD,
    build = function() yir_panels(list(
      list(plot = coop_fta_plot(fta, family = FAM), h = 2.1, title = "A. Conventional trade agreements: no surge in 2026"),
      list(plot = coop_class_plot(cls, family = FAM), h = 3.1, title = "B. Post-FTA arrangements recorded by NEIS, by type and year first announced"))),
    body_h = 5.6, title = "The new deals are not FTAs, and most of them date from 2025-26",
    subtitle = "Panel A: regional trade agreements per year (WTO entry into force; DESTA signatures). Panel B: minerals, investment, sector, finance and security arrangements in the NEIS records",
    notes = c(sprintf("Note: WTO 2021 spike = UK post-Brexit continuity agreements. 2026 counts run to 2 Dec (WTO notifications lag). DESTA v2.3 ends Sep 2025 (no 2026 value, not zero). Panel B is not a census: NEIS began systematic collection in 2025-26, so earlier years are lower bounds and the rise partly reflects collection; EU raw-materials partnerships (2021-26) and US minerals frameworks are complete series. %d records in 2026 vs %d in 2025.", c26, c25)),
    source = "Sources: WTO RTA database (export retrieved 2 Dec 2026); DESTA v2.3 (Dur, Baccini and Elsig); NEIS partnership-agreements layer and 2026 agreements database.",
    data = rbind(data.frame(panel = "A", year = fta$year, series = fta$series, arrangement_class = NA, n = fta$n),
                 data.frame(panel = "B", year = cls$year, series = cls$source, arrangement_class = cls$arrangement_class, n = cls$n)),
    meta = c(COMMON_META, list(measures = "Conventional trade agreements per year vs NEIS-recorded post-FTA arrangements by type, 2015-2026.",
      finding = sprintf("RTAs entering into force stayed flat (%d so far in 2026 vs a 2022-25 average of %.1f) while NEIS-recorded post-FTA arrangements rose to %d in 2026, dominated by critical-minerals frameworks; but pre-2025 coverage is incomplete, so the rise is partly a collection artefact.", wto26, wto_avg, c26),
      coverage = "2015-2026 (2026 YTD)", caveats = c("Coverage bias in panel B: database built in 2026", "WTO notification lags understate 2026", "GSP strategic-partnership documents averaged ~120 a year in 2015-2020, so partnership diplomacy is not new (see data)"),
      publication = TRUE, recommended = FALSE, why_it_matters = "Tests whether the architecture is really shifting away from FTAs or just being measured more.",
      question_2027 = "Do the 2026 minerals frameworks harden into binding agreements (ATCM) that would show up in the WTO register?",
      originality = "Medium", suitability = "Medium: needs the caveat")))
}
