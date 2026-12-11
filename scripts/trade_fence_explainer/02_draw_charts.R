source(local({
  resolve_bootstrap_path <- function() {
    candidate_starts <- character()
    sf <- tryCatch(sys.frame(1)$ofile, error = function(e) "")
    if (!is.null(sf) && nzchar(sf)) candidate_starts <- c(candidate_starts, dirname(sf))
    frame_ofiles <- vapply(sys.frames(), function(fr) {
      val <- tryCatch(fr$ofile, error = function(e) "")
      if (is.null(val) || !nzchar(val)) "" else dirname(val)
    }, character(1))
    candidate_starts <- c(candidate_starts, frame_ofiles[nzchar(frame_ofiles)])
    fa <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
    if (length(fa) > 0) candidate_starts <- c(candidate_starts, dirname(sub("^--file=", "", fa[1])))
    candidate_starts <- unique(c(candidate_starts, getwd()))
    for (start in candidate_starts) {
      d <- normalizePath(start, winslash = "/", mustWork = FALSE)
      while (dirname(d) != d) {
        bootstrap <- file.path(d, "scripts", "utils", "bootstrap.R")
        if (file.exists(bootstrap)) return(bootstrap)
        d <- dirname(d)
      }
    }
    stop("Unable to resolve script path for bootstrap.")
  }
  resolve_bootstrap_path()
}))

# Draws the eight explainer charts (PNG at 300 dpi and SVG, 6.5 inches wide) from the CSVs that
# 01_build_data.R writes, plus the editorial contact sheet (contact_sheet.html). Titles and subtitles quote the
# numbers in the CSVs, so a refresh updates them; the headline wording is editorial and is checked against the
# data in TRADE_FENCE_EXPLAINER_CHARTS.md.

source(file.path(repo_root, "R", "trade_fence_explainer", "explainer_data.R"))
source(file.path(repo_root, "R", "trade_fence_explainer", "explainer_charts.R"))
source(file.path(repo_root, "R", "trade_fence_explainer", "trade_overview_charts.R"))
source(file.path(repo_root, "R", "trade_fence_explainer", "regression_charts.R"))
source(file.path(repo_root, "R", "trade_fence_explainer", "neis_card.R"))
# Card mode (--cards=blue or --cards=white, or OPSI_TFE_CARD_GROUND): the same charts as NEIS Chart of the Day cards
# on that ground (neis_card.R), written to <output_dir>/neis_cards/<ground>/ with an index page; the white originals
# and the contact sheet are not touched.
card_ground <- sub("^--cards=", "", grep("^--cards=", commandArgs(trailingOnly = TRUE), value = TRUE))
card_ground <- if (length(card_ground)) card_ground[1] else Sys.getenv("OPSI_TFE_CARD_GROUND", "")
card_mode <- nzchar(card_ground)
if (card_mode) {
  card_ground <- match.arg(card_ground, c("blue", "white"))
  list2env(c(tfe_palette_explainer(card_ground), tfe_palette_overview(card_ground), tfe_palette_regression(card_ground)), globalenv())
  # the card sets titles, subtitles and notes: keep them unwrapped, one caption paragraph per line (the published
  # wrapping, tfe_labs_pub, is kept to measure each card's panel against the chart as published)
  tfe_labs_pub <- tfe_labs
  tfe_labs <- function(title, subtitle, caption, ...) ggplot2::labs(title = title, subtitle = subtitle, caption = paste(caption, collapse = "\n"))
}
config <- getOption("opportunity_security.config")
cfg <- yaml::read_yaml(Sys.getenv("OPSI_TRADE_FENCE_EXPLAINER", file.path(repo_root, "config", "trade_fence_explainer.yml")))
abs_path <- function(p) if (grepl("^([A-Za-z]:)?[/\\\\]", p)) p else file.path(repo_root, p)
out_dir <- abs_path(cfg$output_dir)
data_dir <- file.path(out_dir, "data")
fig_dir <- out_dir
rd <- function(f) utils::read.csv(file.path(data_dir, f), check.names = FALSE, stringsAsFactors = FALSE, na.strings = c("", "NA"))
has <- function(f) file.exists(file.path(data_dir, f))
info <- rd("build_info.csv")
I <- stats::setNames(info$value, info$item)

# --- fonts: Roboto (the NEIS dashboard face) when available, else Arial ---------------------------------------
font_dir <- file.path(repo_root, config$raw_data_dir, "fonts", "roboto")
roboto <- file.path(font_dir, paste0("Roboto-", c("Regular", "Bold", "Italic"), ".ttf"))
if (!all(file.exists(roboto)) && tolower(Sys.getenv("OPSI_SKIP_FETCH", "false")) != "true") {
  dir.create(font_dir, recursive = TRUE, showWarnings = FALSE)
  for (w in c("Regular", "Bold", "Italic")) {
    try(utils::download.file(sprintf("https://raw.githubusercontent.com/googlefonts/roboto/main/src/hinted/Roboto-%s.ttf", w),
                             file.path(font_dir, paste0("Roboto-", w, ".ttf")), mode = "wb", quiet = TRUE), silent = TRUE)
  }
}
fam <- "Arial"
if (all(file.exists(roboto))) {
  systemfonts::register_font("Roboto", plain = roboto[1], bold = roboto[2], italic = roboto[3], bolditalic = roboto[2])
  fam <- "Roboto"
}
fam_medium <- fam  # card headline and eyebrow face
if (fam == "Roboto" && file.exists(file.path(font_dir, "Roboto-Medium.ttf"))) {
  systemfonts::register_font("Roboto Medium", plain = file.path(font_dir, "Roboto-Medium.ttf"), bold = roboto[2])
  fam_medium <- "Roboto Medium"
}
sym <- if ("Segoe UI Symbol" %in% systemfonts::system_fonts()$family) "Segoe UI Symbol" else fam

W <- 6.5
card_items <- list()
save_chart <- function(p, name, h, svg = TRUE) {
  if (card_mode) { card_items[[name]] <<- list(p = p, h = h); return(invisible(name)) }
  ggplot2::ggsave(file.path(fig_dir, paste0(name, ".png")), p, width = W, height = h, dpi = 300, device = ragg::agg_png, bg = "#ffffff")
  if (svg) ggplot2::ggsave(file.path(fig_dir, paste0(name, ".svg")), p, width = W, height = h, device = svglite::svglite, bg = "#ffffff")
  invisible(name)
}
pc <- function(x, d = 1) formatC(x, format = "f", digits = d)
src_tri <- "Source: NEIS analysis of US Census Bureau imports for consumption and calculated duty by HTS-10 line and partner (via the Trade War Tracker, github.com/tradewartracker), Commerce AD/CVD notices in the Federal Register."
note_tri <- "Trade Restrictiveness Index (Waugh): the uniform tariff with the same welfare cost as the actual tariff structure, sqrt(sum w*t^2 / sum w) on 2024 import weights. It rises with dispersion as well as level; it is not an average tariff and should not be multiplied by imports to estimate revenue."
blocs <- "Supplier groups (NEIS posture engine): trusted = US-leaning UN-voting bloc (incl. EU, UK, Japan, Korea, Canada, Australia); coercive = China, Hong Kong, Macao, Russia and the China-leaning UN-voting bloc (incl. Vietnam and Indonesia); nonaligned = the rest (incl. Mexico, India, Taiwan, Thailand, Malaysia, Singapore, Switzerland)."
charts <- list()
reg <- function(file, title, h, svg = TRUE, section = "publication", order = 99) {
  charts[[length(charts) + 1]] <<- list(file = file, title = title, h = h, svg = svg, section = section, order = order)
}
save_grob <- function(g, name, h, dir = fig_dir) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  for (ext in c("png", "svg")) ggplot2::ggsave(file.path(dir, paste0(name, ".", ext)), g, width = W, height = h, dpi = 300,
                                               device = if (ext == "png") ragg::agg_png else svglite::svglite, bg = "#ffffff")
}
# Card mode: a multi-panel chart as one card (the panels stacked, `heights` inches; the card sets the text).
card_composite <- function(name, title, subtitle, notes, panels, heights)
  card_items[[name]] <<- list(panels = panels, heights = heights, title = title, subtitle = subtitle, notes = notes)
txt_grob <- function(x, size, face = "plain", col = TFE_INK[["primary"]], width = 98)
  grid::textGrob(paste(vapply(x, tfe_wrap, character(1), width = width), collapse = "\n"), x = 0.025, hjust = 0,
                 gp = grid::gpar(fontfamily = fam, fontface = face, fontsize = size, col = col, lineheight = 1.2))
src_trade <- "Sources: US Census Bureau imports for consumption by HTS-10 line and partner (via the Trade War Tracker); US exports by HS6 (Census data as reported to UN Comtrade); NEIS electro-industrial HS6 basket (data/reference/energy_hs6_master.csv)."


# --- chart 00a: what America trades -------------------------------------------------------------------------------
if (has("00a_trade_by_technology.csv")) {
  bt <- rd("00a_trade_by_technology.csv")
  bt <- bt[!is.na(bt$imports_2026), ]
  bs0 <- rd("00a_trade_by_stage.csv")
  ovt <- rd("00a_electro_industrial_trade_overview.csv")
  tt <- ovt[ovt$level == "total", ]
  ta <- tt[grepl("^All", tt$key), ]; tc <- tt[grepl("^Clean", tt$key), ]
  cl <- bt[bt$group == "Clean energy and grid", ]
  cl <- cl[order(-cl$imports_2026), ]
  dep <- cl[order(-cl$import_export_ratio_2026), ]
  stc <- bs0[grepl("^Clean", bs0$basket), ]
  asm <- stc$import_share_of_basket[stc$stage == "Assembly"]; cmpn <- stc$import_share_of_basket[stc$stage == "Components"]
  pa0 <- tfe_chart_00a_tech(bt, fam) + ggplot2::labs(title = "A. Imports and exports by technology, January-August 2026") +
    ggplot2::theme(plot.title = ggplot2::element_text(size = 11))
  pb0 <- tfe_chart_00a_stage(bs0, fam) + ggplot2::labs(title = "B. Imports and exports by supply-chain stage, January-August 2026") +
    ggplot2::theme(plot.title = ggplot2::element_text(size = 11))
  title0 <- "America's electro-industrial trade deficit sits in a few technologies, and mostly at assembly"
  h0 <- txt_grob(title0, 14.3, "bold", width = 58)
  sub0 <- sprintf("In January-August 2026 the US imported $%sbn of clean-energy and grid goods and exported $%sbn (%s to 1). Imports are largest in electric vehicles, grid and solar; relative to exports they are highest in batteries (%s to 1) and nuclear (%s to 1). %s%% of clean-energy and grid imports are assembled goods and %s%% components; the US is a net exporter of fuels and of raw materials.",
                         pc(tc$imports_2026 / 1e9, 0), pc(tc$exports_2026 / 1e9, 0), pc(tc$imports_2026 / tc$exports_2026, 1),
                         pc(bt$import_export_ratio_2026[bt$tech == "Batteries"], 1), pc(bt$import_export_ratio_2026[bt$tech == "Nuclear"], 1),
                         pc(100 * asm, 0), pc(100 * cmpn, 0))
  s0 <- txt_grob(sub0, 9.6, col = TFE_INK[["secondary"]])
  notes0 <- c(
    "Technology totals are attributed: a product in several technologies (static converters, switchgear, cable) counts in each, so technology rows overlap; stage totals count each HS6 product once (split equally where it sits in different stages) and exclude Deployment, which repeats Assembly. Net balance (bold) = exports - imports. Geothermal and green hydrogen have no defensible traded HS6 basket and are omitted.",
    sprintf("All technologies together: imports $%sbn (%s%% vs January-August 2024), exports $%sbn (%s%%). A trade deficit is not by itself a strategic weakness.",
            pc(ta$imports_2026 / 1e9, 0), sprintf("%+.1f", ta$imports_change_pct), pc(ta$exports_2026 / 1e9, 0), sprintf("%+.1f", ta$exports_change_pct)),
    src_trade)
  c0 <- txt_grob(notes0, 7.1, col = TFE_INK[["muted"]], width = 134)
  g0a <- gridExtra::arrangeGrob(h0, s0, ggplot2::ggplotGrob(pa0), ggplot2::ggplotGrob(pb0), c0, ncol = 1,
                                heights = grid::unit(c(0.66, 0.95, 4.5, 2.5, 1.25), "in"))
  if (card_mode) {
    card_composite("00a_electro_industrial_trade_overview", title0, sub0, notes0, list(ggplot2::ggplotGrob(pa0), ggplot2::ggplotGrob(pb0)), c(4.5, 2.5))
  } else save_grob(g0a, "00a_electro_industrial_trade_overview", 9.9)
  reg("00a_electro_industrial_trade_overview", "1. What America trades in the electro-industrial stack", 9.9, order = 1)
}

# --- chart 00b: how sourcing changed ---------------------------------------------------------------------------------
if (has("00b_trade_rewiring.csv")) {
  b0 <- rd("00b_trade_rewiring.csv")
  b0p <- b0[!b0$tech %in% c("Oil", "Gas", "Coal", "Refined copper cathodes"), ]
  cnb <- b0[b0$tech == "Batteries", ]
  n_down <- sum(b0p$china_share_change_pts < 0 & b0p$kind == "Technology")
  p0b <- tfe_chart_00b(b0p, fam) + tfe_labs(
    "US electro-industrial trade is being rewired, not simply reduced",
    sprintf("Change in US imports and in China's share of them, January-August 2024 to 2026; bubble size is 2026 imports. Imports grew in five of six clean-energy and grid technologies while China's share fell in all %d; batteries are the exception on volume, with China's share down from %s%% to %s%% as imports fell %s%%. Rare earths and magnets remain about 70%% Chinese.",
            n_down, pc(100 * cnb$china_share_2024, 0), pc(100 * cnb$china_share_2026, 0), pc(abs(cnb$imports_change_pct), 0)),
    c("A falling China share is not by itself a success: it can reflect rerouting through third countries, Chinese-owned plants abroad, or a smaller market. Technologies are their producing-stage HS6 baskets (overlapping); product groups are HS6 sets (squares). Oil, gas, coal and refined copper are left off the chart (China shares near zero; copper imports +225%) and are in 00b_trade_rewiring.csv.",
      "China = imports recorded from China; Hong Kong and Macao are not separately available and sit in the rest of world. Technology x stage detail, coercive, trusted, nonaligned, North American and Southeast Asian shares and concentration (HHI, top-three share) are in 00b_trade_diversification_metrics.csv.",
      TFE_CAUSAL_NOTE, src_trade))
  save_chart(p0b, "00b_trade_rewiring", 6.2)
  reg("00b_trade_rewiring", "2. How US electro-industrial sourcing is changing", 6.2, order = 2)
}

# --- chart 00c: policy timeline ---------------------------------------------------------------------------------------
if (has("00_policy_timeline.csv")) {
  tl0 <- rd("00_policy_timeline.csv")
  win <- list(start = c("2024-01-01", "2026-01-01"), end = c("2024-08-31", "2026-08-31"), label = c("Jan-Aug 2024", "Jan-Aug 2026"),
              latest = paste0(I[["data_month"]], "-28"))
  p0c <- tfe_chart_00c(tl0, win, fam) + tfe_labs(
    "The policy environment changed fast between the two trade windows",
    "Key US measures for the electro-industrial stack, January 2024 to the 4 December 2026 snapshot; shading marks the January-August windows compared in the trade charts. Dashed stems: after the latest Census month.",
    c(TFE_CAUSAL_NOTE, "Full list with sources (Federal Register, HTSUS; 2025 IEEPA steps from the Trade War Tracker registry): data/00_policy_timeline.csv."), ws = 100)
  save_chart(p0c, "00c_policy_timeline", 3.9)
  reg("00c_policy_timeline", "2b. Policy timeline (pairs with chart 2)", 3.9, order = 3)
}

# --- chart 00d: global export growth by technology ---------------------------------------------------------------------
if (has("00d_world_exports_index.csv")) {
  wx <- rd("00d_world_exports_index.csv")
  wp <- rd("00d_world_exports_panel.csv")
  techs9 <- unlist(cfg$techs)
  endm <- wx$end_month[1]
  lastv <- wx[wx$time == endm, ]
  lastv <- lastv[order(-lastv$index), ]
  cl <- lastv[!lastv$tech %in% c("Oil", "Gas", "Coal"), ]
  endlab <- format(as.Date(paste0(endm, "-01")), "%B %Y")
  p0d <- tfe_chart_00d(wx, techs9, fam) + tfe_labs(
    sprintf("Global exports of %s and %s have grown fastest since 2020", tolower(TFE_TECH_LABEL[cl$tech[1]]), tolower(TFE_TECH_LABEL[cl$tech[2]])),
    sprintf("Exports by the world's main reporting economies, 12-month rolling total, index: 12 months to January 2020 = 100. In the 12 months to %s: %s.",
            endlab, paste(sprintf("%s %s", TFE_TECH_LABEL[lastv$tech], round(lastv$index)), collapse = ", ")),
    c(sprintf("Current US dollars (not volumes): price swings matter, especially for fuels and metals. Balanced panel of %d economies that report every month to UN Comtrade from February 2019 to %s (%s%% of the %d candidates' clean-energy and grid exports in the base year). China's monthly reports end in December 2024; its later exports are estimated from partners' reported imports from China, scaled per technology to China's own figures over 2024. Hong Kong (re-exports) is excluded and Taiwan does not report. Russia, the UAE and Qatar stop reporting monthly, so the fuel lines cover reporting exporters only. An import-based mirror index is in the CSV (within 8%% of these values for the clean technologies).",
              wx$panel_reporters[1], endlab, round(100 * sum(wp$share_of_candidates[as.logical(wp$in_panel)])), nrow(wp)),
      "Technology baskets are the producing-stage HS6 codes of each technology (shared products count in each).",
      "Source: NEIS analysis of UN Comtrade monthly data (reporter exports to the world)."))
  save_chart(p0d, "00d_world_export_growth", 5.6)
  reg("00d_world_export_growth", "2c. Global export growth by technology since 2020", 5.6, order = 3.5)
}

# --- chart 00e: distortive policy interventions in electro-industrial sectors (GTA NIPO) ---------------------------------
if (has("00e_distortive_policies_by_family.csv")) {
  nf <- rd("00e_distortive_policies_by_family.csv")
  nj <- rd("00e_distortive_policies_by_jurisdiction.csv")
  ns <- rd("00e_distortive_policies_sensitivity.csv")
  nl <- rd("00e_reporting_lag.csv")
  nw <- rd("00e_same_window_comparison.csv")
  nsum <- rd("00e_distortive_policies_scope_summary.csv")
  nm <- rd("00e_meta.csv"); NM <- stats::setNames(nm$value, nm$item)
  nc <- cfg$nipo
  prov <- as.integer(nc$provisional_from)
  if (!length(prov) || is.na(prov)) stop("config nipo.provisional_from is missing.")
  fy <- as.integer(nc$first_year); ly <- max(nf$year)
  tot_e <- stats::aggregate(n ~ year, data = nf, FUN = sum)
  avg <- function(a, b, v = tot_e$n, y = tot_e$year) mean(v[y >= a & y <= b])
  early <- c(fy, fy + 4); recent <- c(prov - 3, prov - 1)
  mult <- avg(recent[1], recent[2]) / avg(early[1], early[2])
  mult_f <- avg(recent[1], recent[2], ns$focused, ns$year) / avg(early[1], early[2], ns$focused, ns$year)
  cur <- max(nw$year)
  wn <- function(y, col = "main") nw[[col]][nw$year == y]
  foc <- data.frame(year = ns$year, n = ns$focused)
  pa_e <- tfe_chart_00e_family(nf, fam, prov, NULL, line = foc,
                               line_label = sprintf("Stricter scope: electro-industrial goods are at least %s%% of the products named", round(100 * as.numeric(nc$focused_share)))) +
    ggplot2::labs(title = "A. By type of policy") + ggplot2::theme(plot.title = ggplot2::element_text(size = 11))
  pb_e <- tfe_chart_00e_jurisdiction(nj, fam, prov, NULL) + ggplot2::labs(title = "B. By implementing government") +
    ggplot2::theme(plot.title = ggplot2::element_text(size = 11))
  fv0 <- nc$vintages[[1]]$label
  g <- function(v, y) nl$n[nl$vintage == v & nl$year == y]
  ex_n <- function(id) { x <- nsum$Freq[nsum$reason == paste0("excluded: ", id)]; if (length(x)) x else 0L }
  title_e <- sprintf("Distortive measures touching electro-industrial goods are running at %s times their early-2010s rate",
                          formatC(mult, format = "f", digits = 1))
  h_e <- txt_grob(title_e, 14.3, "bold", width = 58)
  sub_e <- sprintf("Interventions worldwide that Global Trade Alert assesses as distortive (favouring domestic over foreign firms) and that name at least one product of the nine technologies, by year announced: %s a year on average in %d-%d, %s in %d-%d. From 1 January to %s, %d is running at %s against %s in the same months of %d.",
                          format(round(avg(early[1], early[2])), big.mark = ","), early[1], early[2], format(round(avg(recent[1], recent[2])), big.mark = ","), recent[1], recent[2],
                          trimws(format(as.Date(nc$as_of), "%e %B")), cur, format(wn(cur), big.mark = ","), format(wn(cur - 1), big.mark = ","), cur - 1)
  s_e <- txt_grob(sub_e, 9.6, col = TFE_INK[["secondary"]])
  notes_e <- c(
    sprintf("One count per GTA intervention, whatever its size: a single firm's grant, an export-credit deal or a tariff change each count once (%s%% of these entries are firm-specific). In scope: GTA's initial assessment 'Distortive'; names at least one of the %d HS6 codes of the NEIS electro-industrial basket (materials, components, finished goods and fuels); names no more than %s codes; implemented by a government or national financial institution. Left out: %s economy-wide code lists (sanction lists, tariff schedules), multilateral-bank lending, and families of entries that name a basket product for unrelated reasons: %s Chinese listed-company firm-year subsidy disclosures (documented only to 2024), %s Buy America steel conditions on transport and water grants, %s general vehicle support with no electric-vehicle reference, and chip programmes, broadband grants and aircraft engines (%s together). %d reviewed sector-targeted measures with missing or economy-wide codes are added (e.g. oil price caps, China's October 2025 rare-earth controls).",
            round(100 * as.numeric(NM[["firm_specific_share"]])), as.integer(NM[["basket_hs6_codes"]]), nc$max_hs_codes, format(nsum$Freq[grepl("^economy-wide", nsum$reason)], big.mark = ","),
            format(ex_n("china_listed_company"), big.mark = ","), format(ex_n("buy_america_steel"), big.mark = ","), format(ex_n("general_vehicles"), big.mark = ","),
            format(ex_n("semiconductors") + ex_n("broadband") + ex_n("aircraft_engines"), big.mark = ","), nsum$included_by_review[nsum$reason == "in scope"]),
    sprintf("The rise holds under every scope rule tested (about %s times on the stricter scope line). %d is provisional (shaded): the count of %d entries rose from %d in the %s extract to %d in the October 2026 extract as GTA added and re-coded entries.",
            formatC(mult_f, format = "f", digits = 1), prov, prov, g(fv0, prov), fv0, g(nc$label, prov)),
    "Counts reflect policy activity and how closely GTA monitors each economy and instrument: entries before 2023 were added to NIPO from the main GTA database, and coverage of Chinese sub-national measures has grown since 2022. They are not trade-weighted.",
    sprintf("Source: NEIS analysis of the %s.", nc$attribution))
  c_e <- txt_grob(notes_e, 7.1, col = TFE_INK[["muted"]], width = 134)
  g0e <- gridExtra::arrangeGrob(h_e, s_e, ggplot2::ggplotGrob(pa_e), ggplot2::ggplotGrob(pb_e), c_e, ncol = 1,
                                heights = grid::unit(c(0.78, 0.95, 3.8, 2.6, 1.95), "in"))
  if (card_mode) {
    card_composite("00e_global_distortive_policies", title_e, sub_e, notes_e, list(ggplot2::ggplotGrob(pa_e), ggplot2::ggplotGrob(pb_e)), c(3.8, 2.6))
  } else save_grob(g0e, "00e_global_distortive_policies", 10.2)
  reg("00e_global_distortive_policies", "2d. Distortive policies worldwide in electro-industrial sectors since 2010", 10.2, order = 3.7)
}

# --- analysis: fence change vs diversification ------------------------------------------------------------------------
if (has("fence_change_vs_diversification.csv")) {
  fv <- rd("fence_change_vs_diversification.csv")
  fc <- rd("fence_change_vs_diversification_correlation.csv")
  ov_cfg <- cfg$trade_overview
  ar <- table(fv$archetype)
  pf <- tfe_chart_fence_vs_div(fv, ov_cfg$fence_line, ov_cfg$dependence_line, fam) + tfe_labs(
    "Higher fences and lower coercive dependence rarely coincide",
    sprintf("Technology x stage cells (Deployment excluded), bubble size 2024 imports. %d cells raised the fence by %d points or more; %d of them also cut the coercive-supplier share by %d points or more. Correlation %s (unweighted), %s (import-weighted).",
            sum(fv$tri_change_pts >= ov_cfg$fence_line), ov_cfg$fence_line, sum(ar[grepl("^Higher fence \\+ lower", names(ar))]), abs(ov_cfg$dependence_line),
            pc(fc$correlation[fc$measure == "unweighted"], 2), pc(fc$correlation[fc$measure == "weighted_2024_imports"], 2)),
    c("Analytical exploration, not a publication chart. Dashed lines: the archetype cut-offs (fence change 10 points; coercive share -5 points). Fence change: all-supplier TRI at 2024 rates vs August 2026 Census duty (both excl. AD/CVD).", TFE_CAUSAL_NOTE, src_trade))
  if (card_mode) save_chart(pf, "analysis/fence_change_vs_diversification", 5.6) else {
    dir.create(file.path(out_dir, "analysis"), showWarnings = FALSE)
    ggplot2::ggsave(file.path(out_dir, "analysis", "fence_change_vs_diversification.png"), pf, width = W, height = 5.6, dpi = 300, device = ragg::agg_png, bg = "#ffffff")
  }
  reg("analysis/fence_change_vs_diversification", "Analysis: fence change vs coercive dependence", 5.6, svg = FALSE, section = "appendix", order = 30)
}

# --- chart 1 ----------------------------------------------------------------------------------------------------
d1 <- rd("01_fence_rising.csv")
g <- function(x, col) d1[[col]][d1$supplier_group == x]
mth <- format(as.Date(paste0(I[["data_month"]], "-01")), "%B %Y")
snap_txt <- sub("^0", "", format(as.Date(I[["snapshot_date"]]), "%d %B %Y"))
p1 <- tfe_chart_01(d1, fam) + tfe_labs(
  "The US raised the fence against China, and sharply raised the floor under its allies",
  paste0(sprintf("Trade Restrictiveness Index on all US goods imports, 2024 (open circle) and %s (filled). Trusted suppliers went from %s%% to %s%% (+%s points); China from %s%% to %s%% (+%s points). Trusted suppliers now face a slightly higher index than nonaligned ones.",
          mth, pc(g("Trusted", "tri_2024")), pc(g("Trusted", "tri_latest")), pc(g("Trusted", "change_points")),
          pc(g("China", "tri_2024")), pc(g("China", "tri_latest")), pc(g("China", "change_points"))),
         if ("tri_proposal_base" %in% names(d1)) sprintf(" If USTR's 25 November proposals took effect (hollow diamonds, not in force), China would reach %s%% and trusted suppliers %s%%: the gap would widen from %s to %s points.",
          pc(g("China", "tri_proposal_base")), pc(g("Trusted", "tri_proposal_base")), pc(g("China", "tri_dec4_modeled") - g("Trusted", "tri_dec4_modeled"), 0),
          pc(g("China", "tri_proposal_base") - g("Trusted", "tri_proposal_base"), 0)) else ""),
  c(if ("tri_dec4_modeled" %in% names(d1)) sprintf("Statutory regime of %s (observed rates plus statutory changes since mid-August, modelled): trusted %s%%, nonaligned %s%%, coercive %s%%, China %s%%, all suppliers %s%%.",
                                                   snap_txt, pc(g("Trusted", "tri_dec4_modeled")), pc(g("Nonaligned", "tri_dec4_modeled")), pc(g("Coercive", "tri_dec4_modeled")),
                                                   pc(g("China", "tri_dec4_modeled")), pc(g("All suppliers", "tri_dec4_modeled"))),
    if ("tri_proposal_base" %in% names(d1)) sprintf("Tick: the %s statutory regime. Diamond: USTR's 25 November 2026 Section 301 excess-capacity proposals added to it (proposed, NOT in force; duty only): nonaligned %s%%, coercive %s%%, all suppliers %s%%. Assumptions: DATA_GAPS.md rows 28-35.",
                                                    snap_txt, pc(g("Nonaligned", "tri_proposal_base")), pc(g("Coercive", "tri_proposal_base")), pc(g("All suppliers", "tri_proposal_base"))),
    paste("Observed rates are Census calculated duty / customs value; AD/CVD deposits are not in Census duty and are excluded here.", note_tri), blocs, src_tri))
save_chart(p1, "01_fence_rising", 5.6)
reg("01_fence_rising", "3. The fence has risen sharply, including against allies", 5.6, order = 4)

# --- chart 2 ----------------------------------------------------------------------------------------------------
d2 <- rd("02_tariff_map.csv")
techs <- unlist(cfg$techs)
hi <- d2[d2$in_basket %in% TRUE & d2$stage != "Deployment", ]
top <- hi[order(-hi$tri_all), ][1:3, ]
p2 <- tfe_chart_02(d2, techs, fam) + tfe_labs(
  "Where has America actually built tariff walls?",
  sprintf("Trade Restrictiveness Index by technology and supply-chain stage, all suppliers, %s Census duty plus AD/CVD cash deposits. The highest walls stand at %s; extraction and fuel refining are mostly open.",
          mth, paste(sprintf("%s %s (%s%%)", tolower(TFE_TECH_LABEL[top$tech]), tolower(top$stage), pc(top$tri_all, 0)), collapse = ", ")),
  c("* Deployment has no traded goods of its own: it is scored on the technology's Assembly basket (the goods the build-out imports), so it repeats the Assembly value.",
    "Italic value with a dot: thin cell (under $0.5bn of 2024 imports). –: no traded basket goods at this stage. AD/CVD lines are capped at 100%.",
    note_tri, src_tri))
save_chart(p2, "02_tariff_map", 5.9)
reg("02_tariff_map", "4. Where the tariff wall sits", 5.9, order = 5)

# --- chart 3 ----------------------------------------------------------------------------------------------------
d3 <- rd("03_who_gets_through_gate.csv")
g3 <- rd("03_group_rates.csv")
gr <- function(x) g3$effective_rate[g3$group == x]
cn <- d3$effective_rate[d3$iso3 == "CHN"]
gap_tn <- gr("Trusted") - gr("Nonaligned")
headline3 <- if (cn > 2 * max(gr("Trusted"), gr("Nonaligned")) && gap_tn > -3) {
  "The US has a China gate. It does not yet have a coherent trusted-partner gate"
} else "Does US tariff treatment follow strategic alignment?"
p3 <- tfe_chart_03(d3, g3, fam) + tfe_labs(
  headline3,
  sprintf("Effective tariff (duties collected / imports, all goods, June-August 2026) against each partner's position on the US-China axis of UN votes; bubble size is 2024 two-way goods trade. China pays %s%%. Trusted partners pay %s%% on average, more than nonaligned partners (%s%%).",
          pc(cn), pc(gr("Trusted")), pc(gr("Nonaligned"))),
  c(sprintf("Averages are import-weighted over the %d partners plotted (the Trade War Tracker's 30 largest suppliers less Taiwan, which has no UN vote). Coercive excluding China (Vietnam, Indonesia, Russia): %s%%. Effective rates exclude AD/CVD deposits.",
            sum(d3$plotted %in% TRUE), pc(gr("Coercive excl. China"))), blocs,
    "Sources: US Census Bureau (via the Trade War Tracker); UN Comtrade 2024 US goods trade by partner; UN General Assembly voting ideal points (Bailey, Strezhnev and Voeten), 2019-2023 sessions, as used by the NEIS alignment measure."))
save_chart(p3, "03_who_gets_through_gate", 5.5)
reg("03_who_gets_through_gate", "Sidebar: who gets through the gate (all goods, UN-voting blocs)", 5.5, section = "appendix", order = 20)

# --- chart 4 ----------------------------------------------------------------------------------------------------
d4 <- rd("04_multi_tool_fence.csv")
flags <- d4[d4$dec4_price_floor %in% TRUE, c("tech", "stage", "tool")]
p4 <- tfe_chart_04(d4, fam, flags) + tfe_labs(
  "America's new trade regime is not really just a tariff regime",
  "Relative intensity of each US policy tool at each stage of three supply chains: how often the tool falls on the stage's products compared with the same tool across all US imports (High = top 10% of traded products, Medium = next 30%, Low = the rest). At assembly, tariffs rank Low or Medium while domestic-market rules rank High in all three chains.",
  c("Bands compare each tool with itself, not tools with each other: a High public-purchasing cell means products unusually often named by procurement rules, not market closure equal to a High tariff cell. For non-tariff tools the bands count NIPO measures, not their economic restrictiveness.",
    "† The band rests on a single NIPO measure. Red triangle: from 4 December 2026 a Section 232 minimum import price and 15% tariff (Proclamation 11052) also apply to polysilicon, wafers, cells and modules; they are not in the tariff band, which uses August 2026 Census duty (excluding AD/CVD).",
    "Tariffs: rank of the stage's import-weighted applied rate. Other tools: import-weighted mean percentile of the stage's products by the number of NIPO measures in force on 31 October 2026 naming each HS6 code; measures naming over 500 codes (sanctions lists) are excluded and trade-defence scopes are checked against the orders. A measure named on a product may bite on part of its trade only (one firm, partner or end use).",
    "Not yet in the tariff band: USTR's 25 November 2026 proposed Section 301 actions on 14 economies (structural excess capacity; proposed, not in force). They are a tariff instrument, but with country-specific 'up to' rates, conditionality on bilateral agreements, product annexes of raw materials and supply-disruption goods, a carve-out for goods already under Section 232 (except for China) and supply-disruption exemptions; their effect is modelled in charts 4b, 6e and 6f.",
    "Assembly and Deployment share one basket. Sources: Global Trade Alert New Industrial Policy Observatory (October 2026 extract); US Census Bureau; NEIS US_Fence_Tools_by_Stage.xlsx."), ws = 96)
save_chart(p4, "04_multi_tool_fence", 8.3)
reg("04_multi_tool_fence", "5. The fence uses more than tariffs", 8.3, order = 6)

# --- chart 5 and 5b -----------------------------------------------------------------------------------------------
d5 <- rd("05_yards_fences_audit.csv")
d5b <- rd("05b_verdict_summary.csv")
n <- stats::setNames(d5b$cells_observed, d5b$verdict)
tot <- sum(n)
dec4_line <- if ("cells_dec4" %in% names(d5b)) {
  ch <- sum(d5$verdict_changed_dec4 %in% TRUE)
  if (ch == 0) sprintf("Re-run on the statutory regime of %s (incl. Proclamation 11052 and the new AD/CVD deposits): no verdict changes.", snap_txt)
  else sprintf("On the statutory regime of %s, %d cell(s) change verdict (outlined).", snap_txt, ch)
} else ""
thr <- if (has("05_threshold_sensitivity.csv")) rd("05_threshold_sensitivity.csv") else NULL
thr_line <- if (!is.null(thr)) paste0(" Aligned cells under other open-gate lines: ", paste(sprintf("%s%% → %d of %d", thr$open_threshold, thr$Aligned, thr$assessed_cells), collapse = "; "),
                                      ". Misalignment remains substantial, but the count depends on where “open” is drawn.") else ""
p5 <- tfe_chart_05(d5, techs, fam, sym) + tfe_labs(
  sprintf("Only %d of %d electro-industrial tariff fences match the strategic posture Yards & Fences recommends", n[["Aligned"]], tot),
  sprintf("Each cell compares the tariff fence (%s Census duty plus AD/CVD) with the recommended choice written in it: %d aligned, %d tax trusted partners, %d sit above the recommended height and %d is below it. %s",
          mth, n[["Aligned"]], n[["Taxes trusted partners"]], n[["Fence above recommendation"]], n[["Fence below recommendation / missing"]], paste0(dec4_line, thr_line)),
  c("Rules (Trade Restrictiveness Index): Secure needs 15% or more on coercive suppliers and under 5% on trusted ones. Preserve, Catch Up, Partner and Accelerate keep the gate open: trusted partners under 5%, so a cell that fences coercive suppliers is still misaligned if trusted partners pay 5% or more. Watch implies a low fence: all suppliers under 5%.",
    "Not assessed: Wind extraction (no posture) and Nuclear recovery (no trade). –: no traded basket goods. Deployment is scored on the Assembly basket.", src_tri))
save_chart(p5, "05_yards_fences_audit", 6.5)
reg("05_yards_fences_audit", "6. Does the fence match the strategy? (cells)", 6.5, order = 7)
p5b <- tfe_chart_05b(d5b, fam, sym) + tfe_labs(
  sprintf("%d of %d US electro-industrial tariff fences match the strategy", n[["Aligned"]], tot),
  "Technology x supply-chain stage cells by verdict: US tariffs (Trade Restrictiveness Index incl. AD/CVD) against the Yards & Fences posture.",
  c(sprintf("Observed %s Census duty plus AD/CVD cash deposits; open gate under 5%%, high fence 15%% and over. Unchanged on the %s statutory regime.", mth, snap_txt),
    "Source: NEIS analysis of US Census Bureau and Federal Register data."), wt = 44, ws = 80)
save_chart(p5b, "05b_verdict_summary", 4.3, svg = TRUE)
reg("05b_verdict_summary", "Social: verdict summary", 4.3, section = "appendix", order = 21)

# --- charts 05c-05e: the posture question in three lenses --------------------------------------------------------------
if (has("05c_secure_lens.csv")) {
  lc <- cfg$posture_lenses
  hf <- as.numeric(lc$high_fence)
  tri_dec4 <- "Fence: Trade Restrictiveness Index (Waugh) on the 4 December 2026 regime: observed August 2026 duty plus the modelled statutory changes to 4 December and AD/CVD deposits in force. Dashed lines: the posture engine's threshold and the audit's high fence (15%). Bubble size: 2024 US imports; colour: supply-chain stage."
  tariff_only <- "The index covers tariffs and AD/CVD only: bans, quotas, export controls and minimum import prices are not in it (chart 4 shows those tools)."
  src_lens <- "Sources: NEIS posture engine (Yards & Fences method); US Census Bureau imports and calculated duty (via the Trade War Tracker); Commerce AD/CVD notices."
  nm <- function(t, st) paste(sub("Electric vehicles", "EV", unname(TFE_TECH_LABEL[t])), tolower(st))

  # 05c Secure
  ls <- rd("05c_secure_lens.csv")
  ls$need_high <- as.logical(ls$need_high)
  ok <- !is.na(ls$tri_coercive)
  hn <- ls[ls$need_high & ok, ]
  fenced <- hn[hn$tri_coercive >= hf, ]; open_ <- hn[hn$tri_coercive < hf, ]
  sec <- ls[ls$choice %in% "Secure", ]
  latest <- "need_basis" %in% names(ls) && identical(ls$need_basis[1], "latest")
  if (latest) ls$need_high_engine <- as.logical(ls$need_high_engine)
  dropped <- if (latest) ls[ls$need_high_engine & !ls$need_high, ] else ls[0, ]
  nu_upd <- if (latest && has("05c_need_update.csv")) rd("05c_need_update.csv") else NULL
  p5c <- tfe_chart_lens(ls, "supply_chain_need", "tri_coercive", as.numeric(lc$high_need), hf,
                        if (latest) "US supply-chain need on January-August 2026 trade: vulnerability percentile among economies" else
                          "US supply-chain need (vulnerability): percentile among economies", "Fence on coercive suppliers",
                        c("Vulnerable and fenced", "Vulnerable, little fence", "Fenced, less vulnerable", "Neither"), focus = 2,
                        lab = (ls$need_high & !(ls$quadrant %in% "Vulnerable, little fence")) | ls$tri_coercive >= 45 | ls$choice %in% "Secure" |
                          (latest & ls$need_high_engine %in% TRUE & !(ls$quadrant %in% "Vulnerable, little fence")),
                        family = fam, x_from = if (latest) "supply_chain_need_engine" else NULL) +
    tfe_labs("Is the US defending where it's vulnerable?",
             paste0(sprintf("%sUS supply-chain need is high in %d producing stages%s. Where coercive suppliers sell into them, %d face a high fence (15%% or more) on those suppliers and %d do not: %s, the one stage the posture engine marks Secure (%s%%), %s.",
                            if (latest) "On January-August 2026 trade, " else "", sum(ls$need_high), if (latest) sprintf(" (%d on 2024 trade)", sum(ls$need_high_engine)) else "",
                            nrow(fenced), nrow(open_), paste0(nm(sec$tech, sec$stage), " (graphite and rare earths)"), pc(sec$tri_coercive, 1),
                            {
                              o2 <- open_[!(open_$choice %in% "Secure"), ]
                              o2 <- o2[order(o2$tri_coercive), ]
                              txt <- sprintf("%s (%s%%%s)", sub("^ev ", "EV ", tolower(nm(o2$tech, o2$stage))), pc(o2$tri_coercive, 1),
                                             ifelse(o2$tech == "Nuclear" & o2$stage == "Refining", "; Russian enriched uranium is banned instead", ""))
                              if (length(txt) > 1) paste(paste(txt[-length(txt)], collapse = ", "), "and", txt[length(txt)]) else txt
                            }),
                    if (nrow(dropped)) sprintf(" %s fell below the line as their imports diversified; their high fences now guard less exposed stages.",
                                               {x <- nm(dropped$tech, dropped$stage); x[-1] <- ifelse(grepl("^EV", x[-1]), x[-1], paste0(tolower(substr(x[-1], 1, 1)), substring(x[-1], 2)))
                                                if (length(x) > 1) paste(paste(x[-length(x)], collapse = ", "), "and", x[length(x)]) else x}) else " Most of the fencing falls where need is low."),
             c(paste("Supply-chain need: the posture engine's vulnerability measure, the percentile among economies of import dependence, supplier concentration, exposure to China and opposite-bloc suppliers, and lack of trusted alternatives; high = 0.67 or more with a need score of at least 0.10.",
                     if (latest) "Recomputed for the US on January-August 2026 trade (Census imports by partner, UN Comtrade exports and imports): each trade-based measure is the engine's 2024 value moved by its January-August 2024-2026 change, and the engine's own functions re-rank the US against other economies, which stay on 2024 trade. Arrows: moves of 0.1 or more from the engine's 2024 value (rings)." else "",
                     sprintf("Not shown: %s (no 2024 imports from coercive suppliers).", paste(nm(ls$tech[!ok], ls$stage[!ok]), collapse = ", "))),
               tri_dec4,
               paste(tariff_only, "Russian enriched uranium (nuclear refining), for example, is banned by the Prohibiting Russian Uranium Imports Act of 2024 (waivers possible until 1 January 2028)."),
               blocs, src_lens))
  save_chart(p5c, "05c_secure_lens", 7.0)
  reg("05c_secure_lens", "6a. Is the US defending where it's vulnerable?", 7.0, order = 6.5)

  # 05d Compete
  lcmp <- rd("05d_compete_lens.csv")
  lcmp$prize_high <- as.logical(lcmp$prize_high)
  hv <- lcmp[lcmp$prize_high, ]; lv <- lcmp[!lcmp$prize_high, ]
  hv_p <- hv[hv$tri_all >= hf, ]
  p5d <- tfe_chart_lens(lcmp, "strategic_industrial_value", "tri_all", as.numeric(lc$high_prize), hf,
                        "Strategic Industrial Value of the stage (the prize, 0-1)", "Fence on all suppliers",
                        c("Valuable and protected", "Valuable, little protection", "Protected, lower value", "Neither"), focus = c(1, 3),
                        lab = lcmp$tri_all >= 30 | lcmp$prize_high, family = fam, shade = FALSE) +
    tfe_labs("Is the US developing industries where it could be competitive?",
             sprintf("%d of the %d producing stages with a high Strategic Industrial Value face a high fence (15%% or more), %s where the US has a strong position (Preserve) or a credible path (Catch Up). But the fence is not selective: %d of the %d lower-value stages are fenced as high too, and in %d of the %d protected high-value stages trusted partners also pay 15%% or more.",
                     nrow(hv_p), nrow(hv), if (all(hv_p$choice %in% c("Preserve", "Catch Up"))) "all" else sprintf("%d", sum(hv_p$choice %in% c("Preserve", "Catch Up"))),
                     sum(lv$tri_all >= hf), nrow(lv), sum(hv_p$tri_trusted >= hf), nrow(hv_p)),
             c("Strategic Industrial Value: the posture engine's prize, market (world demand growth, investment, home market), industrial commons (process knowledge, workforce and suppliers, adjacent innovation) and future option, ranked across producing stages; high = 0.6 or more and not market-only. It is a property of the technology and stage, so it is nearly the same for the US and its allies. Preserve and Catch Up (subtitle): the posture engine's choices for a high-value stage where the US has a strong position or a credible path.",
               tri_dec4, tariff_only, src_lens))
  save_chart(p5d, "05d_compete_lens", 6.8)
  reg("05d_compete_lens", "6b. Is the US developing industries where it could be competitive?", 6.8, order = 6.6)

  # 05e Deploy: deployment need, or one of its families (config posture_lenses.deploy_x)
  ld <- rd("05e_deploy_lens.csv")
  ld$need_high <- as.logical(ld$need_high)
  dx <- if ("lens_x_measure" %in% names(ld)) ld$lens_x_measure[1] else "deployment_need"
  xcol <- if ("lens_x" %in% names(ld)) "lens_x" else "deployment_need"
  top <- ld[which.max(ld$tri_all), ]
  hi <- ld[ld$need_high, ]; hi <- hi[order(-hi$lens_x), ]
  hi_t <- hi[hi$tri_all >= hf, ]; hi_o <- hi[hi$tri_all < hf, ]
  lst <- function(x) { x <- tolower(TFE_TECH_LABEL[x]); if (length(x) > 1) paste(paste(x[-length(x)], collapse = ", "), "and", x[length(x)]) else x }
  if (dx == "dn_demand") {
    xlab5e <- "US demand adequacy: growth in demand for the technology, percentile among economies"
    sub5e <- sprintf("On demand adequacy alone, the US ranks in the top %s%% of economies for %s, and the equipment to deploy %s faces fences of %s%%. Only %s, with %s%%, combines strong demand with a low fence. %s equipment carries the highest fence (%s%%).",
                     round(100 * (1 - as.numeric(lc$high_deploy))), lst(hi$tech),
                     if (nrow(hi_t) == nrow(hi)) "them" else paste("all but", lst(hi_o$tech)),
                     paste(round(range(hi_t$tri_all)), collapse = "-"),
                     if (nrow(hi_o)) lst(hi_o$tech) else "none", if (nrow(hi_o)) pc(hi_o$tri_all, 0) else "",
                     TFE_TECH_LABEL[top$tech], pc(top$tri_all, 0))
    def5e <- paste("Demand adequacy: one of the three families of the posture engine's deployment need, the percentile within each technology across economies of the mean of its measure percentiles. For the US (current policies): growth in electricity demand (IEA WEO 2025 Current Policies, 1.7% a year to 2035) and the technology's own generation growth (solar 279 to 761 TWh, wind 459 to 661, gas 1,929 to 2,268, nuclear 815 to 834, coal 717 to 567; batteries read solar plus wind; grid reads demand growth alone), EV sales-share growth (10% in 2025 to 8% in 2035 under current policies, the lowest of 55 economies) and oil-use growth (2020-25).",
                   sprintf("Dashed line at %s, the line the engine uses for deployment need as a whole (Accelerate).", formatC(as.numeric(lc$high_deploy), format = "f", digits = 1)),
                   "Deployment equipment: the technology's Assembly basket (modules, turbines, batteries, vehicles, transformers, gas turbines and so on).")
  } else {
    acc <- ld[ld$choice %in% "Accelerate", ]; acc <- acc[order(-acc$deployment_need), ]
    xlab5e <- "US deployment need (demand, target gap, system need), 0-1"
    sub5e <- sprintf("US deployment need is highest for %s, the technologies where the posture engine says Accelerate, and the equipment to deploy them faces fences of %s. No technology combines high deployment need with a low fence; %s equipment carries the highest (%s%%).",
                     paste(tolower(TFE_TECH_LABEL[acc$tech]), collapse = " and "), paste0(pc(acc$tri_all, 0), "%", collapse = " and "),
                     tolower(TFE_TECH_LABEL[top$tech]), pc(top$tri_all, 0))
    def5e <- "Deployment need: the posture engine's measure for the Deployment & Use stage, the mean of three family percentiles ranked within each technology across economies: demand adequacy (current policies), the gap to national targets, and system need (imported fuel displaced, flexibility, firm capacity); Accelerate = 0.6 or more. Deployment equipment: the technology's Assembly basket (modules, turbines, batteries, vehicles, transformers, gas turbines and so on)."
  }
  p5e <- tfe_chart_lens(ld, xcol, "tri_all", as.numeric(lc$high_deploy), hf, xlab5e, "Fence on deployment equipment, all suppliers",
                        c("Demanded but taxed", "Demanded and open", "Taxed, less demanded", "Neither"), focus = 1,
                        lab = rep(TRUE, nrow(ld)), family = fam) +
    tfe_labs("Is the US encouraging deployment where it's demanded?", sub5e,
             c(def5e,
               sub("Bubble size: 2024 US imports; colour: supply-chain stage.", "Bubble size: 2024 US imports of the equipment.", tri_dec4, fixed = TRUE),
               tariff_only, sub("Sources: NEIS posture engine (Yards & Fences method)", "Sources: NEIS posture engine (Yards & Fences method; demand from IEA WEO 2025, IEA Global EV Outlook 2026 and the Energy Institute Statistical Review 2026)", src_lens, fixed = TRUE)))
  save_chart(p5e, "05e_deploy_lens", 6.7)
  reg("05e_deploy_lens", "6c. Is the US encouraging deployment where it's demanded?", 6.7, order = 6.7)
}

# --- chart 09: stated objectives of US trade interventions ------------------------------------------------------------------
if (has("09_chart_matrix.csv")) {
  m9 <- rd("09_chart_matrix.csv")
  for (v in c("instruments", "carveouts")) m9[[v]][is.na(m9[[v]])] <- ""
  p9 <- rd("09_posture_text.csv")
  io <- rd("09_intervention_objectives.csv")
  inf <- io[io$in_force %in% "yes", ]
  bym <- tapply(inf$row_id, inf$primary_objective, function(v) length(unique(v)))
  nb <- function(o) if (o %in% names(bym)) as.integer(bym[[o]]) else 0L
  short_st <- c(extraction = "ext.", refining = "ref.", components = "comp.", assembly = "asm.", recovery = "rec.", deployment = "deploy.")
  p9$text <- vapply(p9$text, function(z) { for (k in names(short_st)) z <- gsub(paste0("\\b", k, "\\b"), short_st[[k]], z, perl = TRUE); z }, character(1))
  rows9 <- c(p9$row, "All technologies (economy-wide)")
  pz9 <- rbind(p9[c("row", "text")], data.frame(row = "All technologies (economy-wide)", text = ""))
  p9c <- tfe_chart_09(m9, pz9, rows9, fam, wrap = 22) +
    tfe_labs("US trade interventions cite security or competitiveness, never affordability or deployment",
             sprintf("Stated objective of each US trade measure in force on 4 December 2026, by technology: %d cite national security (mostly Section 232), %d industrial competitiveness (AD/CVD and Section 301), %d something else (trade-deal caps, administration, retaliation, forced labour) and none affordability or deployment. Supply and deployment aims appear only as carve-outs inside other measures.",
                     nb("Security"), nb("Industrial competitiveness"), nb("Other")),
             c("Stated objective: the aim each instrument gives in its own text (proclamation, Federal Register notice or statute), read and quoted for every measure (data/09_intervention_objectives.csv). Section 232 actions rest on a national-security finding even where the text also names the industrial base (a secondary aim); AD/CVD, Section 201 and 301 remedy injury or unfair practices; clauses inside a larger measure are classified by their own aim. Measures pending, expired or not in force on 4 December are in the CSV but not shown.",
               "A measure counts for a technology when it names the technology's products (HS codes), or reaches at least 1% of the 2024 imports of one of its stages (Section 232 and AD/CVD, from the audit's line table). Economy-wide measures (all goods, or all goods from China or Brazil) are shown once, in the last row. Last column: the posture engine's choices for the US by stage (ext. extraction, ref. refining, comp. components, asm. assembly, rec. recovery).",
               "Sources: NEIS analysis of the 4 December 2026 policy snapshot; Federal Register; Public Law 118-62; NEIS posture engine."), wc = 132) +
    ggplot2::theme(plot.margin = ggplot2::margin(8, 8, 8, 4))
  save_chart(p9c, "09_stated_objectives", 9.6)
  reg("09_stated_objectives", "6d. What US trade interventions say they are for", 9.6, order = 6.8)
}

# --- charts 10a-10c: what explains US tariffs (TRI regression, scripts 10-12) ---------------------------------------------------
if (has("10a_tri_variance_explained.csv")) {
  a10 <- rd("10a_tri_variance_explained.csv"); b10 <- rd("10b_tri_explanation_tests.csv")
  s10 <- rd("10b_tri_explanation_tests_by_spec.csv"); c10 <- rd("10c_tri_effects.csv")
  t10 <- rd("10_titles.csv"); tt10 <- function(k) t10$title[t10$chart == k]
  src_reg <- "Sources: NEIS analysis. Tariffs: Trade War Tracker engine statutory rates by HTS-10 line and partner on 4 December 2026 (corrected for Section 232 metals, the expired Section 201 safeguard and China's Section 301 four-year review), on 2024 US import weights (US Census). Explanatory variables: NEIS posture engine; UN General Assembly ideal points (Bailey, Strezhnev and Voeten); UN Comtrade; WITS/TRAINS; BEA; White House and partner-government investment announcements; NEIS clean-tech FDI tracker. Plan, code and every table: outputs/trade_fence_explainer/regression."
  sample_reg <- sprintf("Sample: %d supplier x product pairs with at least $1m of 2024 US imports: %d of the 30 largest US suppliers (less Taiwan, with no UN votes or US-weighted tariff data) in %d policy units (the EU's members as one), and %d technology x stage cells. Lines shared by several products count once.",
                        a10$n_dyads[1], a10$n_partners[1], a10$n_units[1], a10$n_cells[1])
  method_reg <- "Supplier explanations compared within a product (cell fixed effects; wild cluster bootstrap by policy unit), on the part of each partner's 2025-26 increase not explained by its product mix (every partner's lines at the common, median rate); product explanations compared across products net of supplier mix (permutation test). 2025-26 increases: statutory index on 4 December 2026 minus the 2024 index."
  p10a <- tfe_chart_10a(a10, fam) +
    tfe_labs(tt10("10a"),
             "Share of the variation in the tariff index across supplier x product pairs explained by product and supplier identity (fixed effects) and by the candidate explanations; the 'of which' rows split what the explanations add over the controls (Shapley values)",
             c(sample_reg, "Controls: total trade with the US, US FTA partner, clean-tech FDI coverage of the technology, and supply-chain stage.", src_reg), wc = 132)
  save_chart(p10a, "10a_tri_variance_explained", 5.6)
  reg("10a_tri_variance_explained", "7a. What explains US tariffs: identity, not motive", 5.6, order = 7.1)

  p10b <- tfe_chart_10b(b10, s10, fam) +
    tfe_labs(tt10("10b"),
             "p-value of each explanation's test. Filled: the primary test (for supplier explanations, the partner-specific part of the 2025-26 increase, net of product mix; for product explanations, the whole increase). Grey triangle: the whole 2025-26 increase. Open: the tariff level on 4 December 2026. Ticks: robustness checks of the primary test. Verdicts apply Holm's correction and require the result to survive without China and the most influential partners",
             c(sample_reg, method_reg, "Robustness checks: other tariff measures (collected duty, August statutory, with AD/CVD, without Section 232 or 301), samples and measures of each explanation (outputs/trade_fence_explainer/regression/robustness_tests.csv).", src_reg), wc = 132)
  save_chart(p10b, "10b_tri_explanation_tests", 5.4)
  reg("10b_tri_explanation_tests", "7b. Which explanations survive", 5.4, order = 7.2)

  p10c <- tfe_chart_10c(c10, fam) +
    tfe_labs(tt10("10c"),
             "Change in the tariff index for a one-standard-deviation difference in each explanation's main measure, with its 95% interval: filled, the primary test of the 2025-26 increases; open, the 4 December 2026 level (expected sign in brackets; +/- either); orange where the interval excludes zero",
             c(sample_reg, method_reg, "Intervals: cluster-jackknife (CV3) standard errors by policy unit for supplier measures, HC3 across products for product measures.", src_reg), wc = 132)
  save_chart(p10c, "10c_tri_effects", 6.6)
  reg("10c_tri_effects", "7c. Effect sizes and their uncertainty", 6.6, order = 7.3)

  if (has("10d_instrument_decomposition.csv")) {
    d10 <- rd("10d_instrument_decomposition.csv")
    p10d <- tfe_chart_10d(d10, fam) +
      tfe_labs(tt10("10d"),
               "Average tariff added on US imports between 2024 and the 4 December 2026 regime (statutory rates, 2024 import weights): with all measures, and if the 2025-26 Section 232 or Section 301 actions had not been taken",
               c(sample_reg, "Section 232: metals and derivatives, autos and parts, polysilicon (national-security findings). Section 301: the 2026 forced-labour tiers and caps, the Brazil action and China's four-year-review increases. The forced-labour duty does not stack on Section 232 goods, so without Section 232 it applies to them; the two effects are not additive. AD/CVD not included.",
                 "Sources: NEIS analysis of Trade War Tracker engine statutory rates by HTS-10 line and partner on 4 December 2026 (corrected for Section 232 metals, the expired Section 201 safeguard and China's Section 301 four-year review) and US Census 2024 imports. Table: outputs/trade_fence_explainer/regression/instrument_decomposition.csv."), wc = 132)
    save_chart(p10d, "10d_instrument_decomposition", 8.6)
    reg("10d_instrument_decomposition", "7d. Which instruments make the differences", 8.6, order = 7.4)
  }
}

# --- chart 6 ----------------------------------------------------------------------------------------------------
d6 <- rd("06_dollar_weighted_misalignment.csv")
d6o <- d6[d6$basis == "dedup_equal_split" & grepl("^observed", d6$verdict_basis), ]
sh <- function(s, v) d6o$share[d6o$suppliers == s & d6o$verdict == v]
gross <- d6[d6$basis == "gross" & grepl("^observed", d6$verdict_basis) & d6$suppliers == "All suppliers", ]
mis_all <- 1 - sh("All suppliers", "Aligned")
mis_tr <- 1 - sh("Trusted partners", "Aligned")
cl_al <- sh("All suppliers (excl. oil, gas, coal)", "Aligned")
p6 <- tfe_chart_06(d6o, fam) + tfe_labs(
  sprintf("Outside oil, gas and coal, only %s%% of the imports behind these fences meet an aligned one", pc(100 * cl_al, 0)),
  sprintf("2024 US imports in the assessed basket by the verdict of the cells they sit in, each HS6 product counted once. Across all technologies %s%% sit behind a misaligned fence (%s%% of trusted-partner imports); the aligned dollars are mostly crude oil and refined products. In clean-energy and grid technologies %s%% sit in cells that tax trusted partners, and %s%% of what those technologies import from trusted partners.",
          pc(100 * mis_all, 0), pc(100 * mis_tr, 0), pc(100 * sh("All suppliers (excl. oil, gas, coal)", "Taxes trusted partners"), 0),
          pc(100 * sh("Trusted partners (excl. oil, gas, coal)", "Taxes trusted partners"), 0)),
  c("A product in several technology baskets is split equally across the producing-stage cells it sits in; Deployment cells, which repeat the Assembly basket, are left out of the dollar totals. 06_dollar_weighted_misalignment.csv also gives the gross cell sum, the sum without Deployment and a variant that gives Assembly goods the Deployment verdict.",
    sprintf("Gross cell-level exposure, counting overlaps and Deployment: %s. Verdicts are the observed %s fences of chart 5.", tfe_bn(sum(gross$imports_usd)), mth), src_tri))
save_chart(p6, "06_dollar_weighted_misalignment", 7.3)
reg("06_dollar_weighted_misalignment", "6b. Does the fence match the strategy? (dollars)", 7.3, order = 8)

# --- chart 7 ----------------------------------------------------------------------------------------------------
if (has("07_why_allies_pay.csv")) {
  d7 <- rd("07_why_allies_pay.csv")
  f7 <- d7[d7$scenario == "Dec 4 statutory (all measures)", ]
  dropf <- function(sc) { x <- d7[d7$scenario == sc, ]; f7$tri - x$tri[match(f7$key, x$key)] }
  half232 <- sum(dropf("Without Section 232") >= 0.5 * f7$tri)
  d338 <- dropf("Without Section 338")
  # the 25 November USTR proposal (proposed, not in force): the added points against what Section 232 explains today
  has_p7 <- "Nov 25 USTR proposal" %in% d7$scenario
  dp7 <- if (has_p7) -dropf("Nov 25 USTR proposal") else numeric(0)
  broad7 <- has_p7 && sum(dp7 >= 2) >= ceiling(nrow(f7) / 2)
  p7 <- tfe_chart_07(d7, fam) + tfe_labs(
    if (broad7) "Today, metals tariffs explain much of the allied burden. USTR's proposals would broaden the fence"
    else "Steel, aluminium and copper tariffs explain most of what trusted partners pay for clean-energy equipment",
    paste0(sprintf("Trusted-partner Trade Restrictiveness Index on the statutory regime of %s, and with one authority switched off at a time. Without the Section 232 metals, autos and polysilicon duties the index would fall by half or more in %d of %d cells. Section 338 duties on Canada add a further %s-%s points in wind, solar and grid assembly since September.",
            snap_txt, half232, nrow(f7), pc(min(d338[d338 > 1]), 0), pc(max(d338), 0)),
           if (has_p7) sprintf(" USTR's 25 November proposals (raspberry triangles, not in force) would add %s-%s points, mostly on goods outside Section 232.", pc(min(dp7), 1), pc(max(dp7), 1)) else ""),
    c("Each scenario starts from observed August 2026 duty and adds the statutory change to 4 December modelled by the Trade War Tracker tariff-action engine, re-run with every action of one authority removed (without Section 232, those goods become liable to the Section 301 forced-labour duty, as they would be). No line falls below its 2024 rate (less the Section 201 solar safeguard, which ended in February 2026). AD/CVD: all-others deposits in force on 4 December, capped at 100%. 2024 duty rates exclude AD/CVD.",
      "Grey tick: observed August 2026 (Census duty plus AD/CVD). Section 338: the tracker's Canada basket was checked line by line against HTSUS Revision 23 (2026), chapter 99 U.S. note 51(b)(3) (all 591 codes listed, incl. 7308.90 structures, 8537.10.91 switchgear, 8544.49.30 conductors); note 51(c) makes the duty stack on Section 232. The 338 effect is modelled (after the latest Census month), so it is shown as a secondary result. A pure-engine version is in the CSV.",
      "Trade Restrictiveness Index: the uniform tariff with the same welfare cost as the actual tariffs (not an average tariff). Source: NEIS analysis using the Trade War Tracker engine (github.com/tradewartracker/trade-war-redux-2025), US Census Bureau, Federal Register."))
  save_chart(p7, "07_why_allies_pay", 7.0)
  reg("07_why_allies_pay", "7. Why trusted partners are getting caught", 7.0, order = 9)
}

# --- charts of the 25 November 2026 USTR proposals (proposed, not in force) ----------------------------------------
source(file.path(repo_root, "scripts", "trade_fence_explainer", "02b_ustr_charts.R"), local = TRUE)

# --- chart 8 ----------------------------------------------------------------------------------------------------
d8a <- rd("08a_solar_trade_response.csv")
ev <- if (has("08_policy_events.csv")) rd("08_policy_events.csv") else data.frame()
ev <- ev[ev$panel == "solar", ]
ev$future <- toupper(ev$future) == "TRUE"
ev <- ev[order(ev$date), ]
pa <- tfe_chart_08a(d8a, ev, fam) + ggplot2::labs(title = "A. Solar: module imports by origin")
dd <- if (has("D_domestic_response.csv")) rd("D_domestic_response.csv") else data.frame()
cap <- dd[dd$topic %in% "solar_module_capacity_operating" & grepl("SEIA/Wood Mackenzie, US Solar Market Insight", dd$source_name) &
            !grepl("as first", dd$period), ]
cap$p <- sub(" \\(.*", "", cap$period)
cap <- cap[!duplicated(cap$p), ]
cap$label <- c(`end-2023` = "2023", `end-2024` = "2024", `end-2025` = "2025", `end-Q2 2026` = "Mid-\n2026")[cap$p]
cap <- cap[!is.na(cap$label), ]
pd <- tfe_chart_08_domestic(cap, fam) + ggplot2::labs(title = "US module factories", subtitle = "Operating capacity
at year end, GW")
d8b <- rd("08b_battery_trade_response.csv")
own <- if (has("08b_battery_ownership.csv")) rd("08b_battery_ownership.csv") else NULL
own_txt <- ""
if (!is.null(own)) {
  o <- own[own$status_group == "All projects" & own$destination_iso3 %in% c("MYS", "THA"), ]
  own_txt <- paste0("Country of origin is not ownership: ", paste(sprintf("in %s, %d of %d battery-manufacturing FDI projects have a Chinese parent (%s%% of disclosed capital)",
                           c(MYS = "Malaysia", THA = "Thailand")[o$destination_iso3], o$n_chinese_parent, o$n_projects,
                           pc(100 * o$chinese_parent_share_capital, 0)), collapse = "; "), ".")
}
pb <- tfe_chart_08b(d8b, fam) + ggplot2::labs(title = "B. Batteries: lithium-ion imports by origin", subtitle = tfe_wrap(own_txt, 100)) +
  ggplot2::theme(plot.subtitle = ggplot2::element_text(size = 8.6))
cn24 <- d8b$share_base[d8b$origin == "China"]; cn26 <- d8b$share_latest[d8b$origin == "China"]; by1 <- sub(".* ", "", d8b$base_period[1])
ytd <- function(y) d8a$value[substr(d8a$time, 1, 4) == y & substr(d8a$time, 6, 7) %in% unlist(cfg$response_months)]
mod24 <- sum(ytd("2024")); mod26 <- sum(ytd("2026"))
o26 <- stats::aggregate(value ~ origin, data = d8a[substr(d8a$time, 1, 4) == "2026", ], FUN = sum)
o26 <- o26[order(-o26$value), ]
lead26 <- paste(head(o26$origin[o26$origin != "All other"], 3), collapse = ", ")
title8 <- "The same fence can produce very different forms of diversification"
head8 <- grid::textGrob(tfe_wrap(title8, 58), x = 0.025, hjust = 0,
                        gp = grid::gpar(fontfamily = fam, fontface = "bold", fontsize = 14.3, col = TFE_INK[["primary"]], lineheight = 1.05))
sub8_txt <- sprintf("Module imports fell %s%% (January-August 2026 vs 2024) and moved from the four countries hit by the 2025 orders to new sources, led in 2026 by %s (estimated split); US module capacity (not output) rose, but almost no cells are made at home. China's share of lithium-ion imports fell from %s%% (January-August %s) to %s%%, mostly to Japan and Korea; Malaysia and Thailand, where most recent battery FDI has Chinese parents, also gained. Origin diversified more than ownership.",
                                         pc(100 * (1 - mod26 / mod24), 0), lead26, pc(100 * cn24, 0), by1, pc(100 * cn26, 0))
sub8 <- grid::textGrob(tfe_wrap(sub8_txt, 98), x = 0.025, hjust = 0,
                       gp = grid::gpar(fontfamily = fam, fontsize = 9.6, col = TFE_INK[["secondary"]], lineheight = 1.2))
evkey <- paste(sprintf("(%d) %s, %s", seq_len(nrow(ev)), gsub("\n", " ", ev$label), format(as.Date(ev$date), "%d %b %Y")), collapse = "; ")
notes8 <- c(
  paste0("Panel A events: ", evkey, " (dashed: after the latest Census month, August 2026)."),
  "Panel A: US imports for consumption of HTS 8541.43.0010 (crystalline-silicon modules) from Census; imports from countries outside the Trade War Tracker's 30 partners (Cambodia, Laos, the Philippines, Africa) are the Census remainder split by each country's monthly share of US imports of HS 8541.43 in UN Comtrade. Africa: mainly Ethiopia, Kenya and Nigeria. Capacity: operating nameplate module capacity (SEIA/Wood Mackenzie, secondary source), not output; production was about 12 GW in 2024 and 31 GW in 2025 (Wood Mackenzie via NREL); crystalline-silicon cell capacity was about 3 GW in mid-2026.",
  paste0("Panel B: HTS 8507.60, January-August ", by1, " vs 2026 (cells and packs cannot be separated in trade data). Ownership: NEIS CM-FDI project database (battery manufacturing projects, all statuses, capital weighted by project attribution); it covers projects announced since about 2017, not the whole installed base."),
  "Sources: US Census Bureau (via the Trade War Tracker); UN Comtrade; SEIA/Wood Mackenzie US Solar Market Insight; NREL Solar Industry Updates; Federal Register; NEIS CM-FDI database.")
cap8 <- grid::textGrob(paste(vapply(notes8, tfe_wrap, character(1), width = 134), collapse = "\n"),
  x = 0.025, hjust = 0, gp = grid::gpar(fontfamily = fam, fontsize = 7.1, col = TFE_INK[["muted"]], lineheight = 1.2))
top_row <- gridExtra::arrangeGrob(ggplot2::ggplotGrob(pa), ggplot2::ggplotGrob(pd), ncol = 2, widths = c(3.05, 1.2))
fig8 <- gridExtra::arrangeGrob(head8, sub8, top_row, ggplot2::ggplotGrob(pb), cap8, ncol = 1,
                               heights = grid::unit(c(0.62, 1.12, 3.9, 3.3, 2.1), "in"))
if (card_mode) {
  card_composite("08_trade_response", title8, sub8_txt, notes8, list(top_row, ggplot2::ggplotGrob(pb)), c(3.9, 3.3))
} else for (ext in c("png", "svg")) {
  ggplot2::ggsave(file.path(fig_dir, paste0("08_trade_response.", ext)), fig8, width = W, height = 11.05, dpi = 300,
                  device = if (ext == "png") ragg::agg_png else svglite::svglite, bg = "#ffffff")
}
reg("08_trade_response", "8. What happens when the fence rises", 11.05, order = 10)

# --- NEIS Chart of the Day cards (card mode) ------------------------------------------------------------------------
if (card_mode) {
  card_series <- "US trade fences across the electro-industrial stack"
  # scatter plots get a square panel (equal x and y axis lengths) so the long notes do not squeeze them
  card_square <- c("00b_trade_rewiring", "03_who_gets_through_gate", "05c_secure_lens", "05d_compete_lens", "05e_deploy_lens",
                   "analysis/fence_change_vs_diversification")
  card_root <- Sys.getenv("OPSI_TFE_CARD_DIR", file.path(out_dir, "neis_cards"))  # override for test renders
  card_dir <- file.path(card_root, card_ground)
  reg_title <- stats::setNames(vapply(charts, `[[`, "", "title"), vapply(charts, `[[`, "", "file"))
  ragg::agg_capture(width = W, height = 11, units = "in", res = 72)  # chart text is measured on a ragg device
  built <- lapply(names(card_items), function(nm) {
    it <- card_items[[nm]]
    if (!is.null(it[["p"]])) {  # [[ ]]: `$` would partially match "panels"
      lb <- it[["p"]]$labels
      cap <- if (is.null(lb$caption)) character() else strsplit(lb$caption, "\n", fixed = TRUE)[[1]]
      ref <- it[["p"]] + tfe_labs_pub(lb$title, lb$subtitle, cap)
      b <- tfe_card_body(it[["p"]], it[["h"]], p_ref = ref, square = nm %in% card_square)
      it[c("body", "body_h", "title", "subtitle", "notes")] <- list(b$grob, b$height, b$title, b$subtitle, b$caption)
    } else {
      it$body <- gridExtra::arrangeGrob(grobs = it$panels, ncol = 1, heights = grid::unit(it$heights, "in"))
      it$body_h <- sum(it$heights)
    }
    tfe_card(it$body, it$body_h, it$title, it$subtitle, it$notes, ink = TFE_INK, family = fam, family_medium = fam_medium,
             eyebrow = card_series, label = tfe_card_label(if (nm %in% names(reg_title)) reg_title[[nm]] else ""))
  })
  grDevices::dev.off()
  names(built) <- names(card_items)
  for (nm in names(built)) {
    cd <- built[[nm]]
    f <- file.path(card_dir, nm)
    dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
    ragg::agg_png(paste0(f, ".png"), width = cd$width, height = cd$height, units = "in", res = 300, background = TFE_INK[["surface"]])
    grid::grid.draw(cd$grob)
    grDevices::dev.off()
    svglite::svglite(paste0(f, ".svg"), width = cd$width, height = cd$height, bg = TFE_INK[["surface"]])
    grid::grid.draw(cd$grob)
    grDevices::dev.off()
  }
  # index page: both grounds side by side (whichever have been drawn), in the contact sheet's order
  ord <- charts[order(vapply(charts, function(x) x$section != "publication", logical(1)), vapply(charts, function(x) x$order, numeric(1)))]
  fig <- function(x) {
    img <- vapply(c("white", "blue"), function(g) {
      if (!file.exists(file.path(card_root, g, paste0(x$file, ".png")))) return("")
      sprintf('<a href="%1$s/%2$s.png"><img src="%1$s/%2$s.png" alt="%3$s (%1$s ground)" loading="lazy"></a>', g, x$file, x$title)
    }, character(1))
    links <- vapply(c("white", "blue"), function(g) sprintf('%1$s: <a href="%1$s/%2$s.png">PNG</a> <a href="%1$s/%2$s.svg">SVG</a>', g, x$file), character(1))
    sprintf('<figure><figcaption>%s</figcaption><div class="pair">%s</div><p class="links">%s</p></figure>', x$title, paste(img, collapse = ""),
            paste(links, collapse = " &middot; "))
  }
  writeLines(c('<!doctype html><html lang="en"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width, initial-scale=1">',
               '<title>Trade fence NEIS cards</title><style>',
               ':root{--ink:#111827;--ink2:#374151;--mute:#6b7280;--line:#e5e7eb;--bg:#ffffff;--card:#f9fafb}',
               '@media (prefers-color-scheme: dark){:root{--ink:#f9fafb;--ink2:#d1d5db;--mute:#9ca3af;--line:#374151;--bg:#111827;--card:#1f2937}}',
               'body{margin:0;background:var(--bg);color:var(--ink);font:15px/1.5 Roboto,system-ui,sans-serif}',
               'main{max-width:1400px;margin:0 auto;padding:24px 16px}h1{font-size:24px;margin:0 0 4px}p.lede{color:var(--ink2);margin:0 0 20px}',
               'figure{margin:0 0 28px;background:var(--card);border:1px solid var(--line);border-radius:8px;padding:12px}',
               'figcaption{font-weight:700;margin-bottom:8px}.pair{display:grid;grid-template-columns:repeat(auto-fit,minmax(min(100%,420px),1fr));gap:12px}',
               'img{width:100%;height:auto;display:block;border:1px solid var(--line)}.links{font-size:13px;color:var(--mute);margin:6px 0 0}.links a{color:inherit}',
               '</style></head><body><main>',
               '<h1>US trade fences across the electro-industrial stack: NEIS Chart of the Day cards</h1>',
               sprintf('<p class="lede">Every explainer chart as a NEIS card on a white and a navy ground (6.5 inches wide; PNG at 300 dpi and SVG). Built %s by scripts/trade_fence_explainer/02_draw_charts.R --cards=white and --cards=blue.</p>', format(Sys.Date())),
               vapply(ord, fig, character(1)), '</main></body></html>'), file.path(card_root, "index.html"), useBytes = TRUE)
  message("Drew ", length(built), " NEIS cards (", card_ground, " ground) into ", card_dir, " (font: ", fam, ").")
}

# --- contact sheet ------------------------------------------------------------------------------------------------
if (!card_mode) {
charts <- charts[order(vapply(charts, function(x) x$section != "publication", logical(1)), vapply(charts, function(x) x$order, numeric(1)))]
pub <- charts[vapply(charts, function(x) x$section == "publication", logical(1))]
app <- charts[vapply(charts, function(x) x$section != "publication", logical(1))]
card <- function(x) sprintf(
  '<figure><figcaption>%s</figcaption><img src="%s.png" alt="%s" loading="lazy"><p class="links"><a href="%s.png">PNG</a>%s<a href="data/">CSV folder</a></p></figure>',
  x$title, x$file, x$title, x$file, if (x$svg) sprintf(' <a href="%s.svg">SVG</a> ', x$file) else " ")
cards_pub <- vapply(pub, card, character(1))
cards_app <- vapply(app, card, character(1))
cards <- vapply(charts, function(x) sprintf(
  '<figure><figcaption>%s</figcaption><img src="%s.png" alt="%s" loading="lazy"><p class="links"><a href="%s.png">PNG</a>%s<a href="data/">CSV folder</a></p></figure>',
  x$title, x$file, x$title, x$file, if (x$svg) sprintf(' <a href="%s.svg">SVG</a> ', x$file) else " "), character(1))
html <- c('<!doctype html><html lang="en"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width, initial-scale=1">',
          '<title>Trade fence explainer charts</title><style>',
          ':root{--ink:#111827;--ink2:#374151;--mute:#6b7280;--line:#e5e7eb;--bg:#ffffff;--card:#f9fafb}',
          '@media (prefers-color-scheme: dark){:root:not([data-theme="light"]){--ink:#f9fafb;--ink2:#d1d5db;--mute:#9ca3af;--line:#374151;--bg:#111827;--card:#1f2937}}',
          'body{margin:0;background:var(--bg);color:var(--ink);font:15px/1.5 Roboto,system-ui,sans-serif}',
          'main{max-width:1500px;margin:0 auto;padding:24px 16px}h1{font-size:24px;margin:0 0 4px}h2{font-size:18px}p.lede{color:var(--ink2);margin:0 0 20px;max-width:900px}',
          '.grid{display:grid;grid-template-columns:repeat(auto-fill,minmax(min(100%,640px),1fr));gap:20px}',
          'figure{margin:0;background:var(--card);border:1px solid var(--line);border-radius:8px;padding:12px}',
          'figcaption{font-weight:700;margin-bottom:8px}img{width:100%;height:auto;background:#fff;border-radius:4px;display:block}',
          '.links{font-size:13px;color:var(--mute);margin:6px 0 0}.links a{color:inherit;margin-right:10px}',
          '.mobile .grid{grid-template-columns:repeat(auto-fill,375px)}</style></head><body><main>',
          '<h1>US trade fences across the electro-industrial stack: chart contact sheet</h1>',
          sprintf('<p class="lede">Editorial review copy. Observed tariffs: Census duty through %s. Statutory snapshot: %s. Built %s by scripts/trade_fence_explainer/ (see README.md and TRADE_FENCE_EXPLAINER_CHARTS.md).</p>',
                  mth, snap_txt, format(Sys.Date())),
          '<h2>Recommended publication sequence</h2><div class="grid">', cards_pub, '</div>',
          '<h2>Appendix, sidebar and social graphics</h2><div class="grid">', cards_app, '</div>',
          '<section class="mobile"><h2>At phone width (375 px)</h2><div class="grid">',
          vapply(charts, function(x) sprintf('<figure><figcaption>%s</figcaption><img src="%s.png" alt="%s" loading="lazy"></figure>', x$file, x$file, x$title), character(1)),
          '</div></section></main></body></html>')
writeLines(html, file.path(out_dir, "contact_sheet.html"), useBytes = TRUE)
message("Drew ", length(charts), " charts into ", out_dir, " (font: ", fam, ").")
}
